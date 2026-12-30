//! Native resize completion, whether returned synchronously or delivered later.

use romacs_display_protocol::px;
use super::RenderApp;
use super::frame_windows::{FrameLifecycle, GuiFrameWindowState};
use winit::window::Window;
use super::state::emacs_pixels_from_window_size;
use crate::thread_comm::{InputEvent, SizeVersion};
use winit::{dpi::PhysicalSize, window::WindowId};

impl RenderApp {
    /// Some backends deliver scale changes without a resize event. Once the
    /// callback has returned, sample the final native size before rendering or
    /// waiting. Never reinterpret our cached old size with the new scale.
    pub(super) fn complete_pending_scale_change(&mut self, window: WindowId) {
        let size = self.frame_windows.get_by_winit(window).and_then(|ws| {
            ws.pending_scale_factor?;
            ws.window().map(|window| window.surface_size())
        });
        if let Some(size) = size {
            self.apply_native_surface_resize(window, size);
        }
    }

    pub(super) fn complete_pending_scale_changes(&mut self) {
        let windows: Vec<_> = self
            .frame_windows
            .windows
            .values()
            .filter_map(|ws| {
                ws.pending_scale_factor?;
                ws.window().map(|window| window.id())
            })
            .collect();
        for window in windows {
            self.complete_pending_scale_change(window);
        }
    }

    pub(super) fn apply_native_surface_resize(
        &mut self,
        window: WindowId,
        size: PhysicalSize<u32>,
    ) {
        let emacs_fid = self
            .frame_windows
            .event_frame_for_winit(window)
            .unwrap_or(0);
        let is_primary = self.frame_windows.is_primary_winit(window);
        if let Some(gpu) = self.gpu.as_ref()
            && let Some(ws) = self.frame_windows.get_by_winit_mut(window)
        {
            ws.handle_resize(&gpu.device, &gpu.instance, size.width, size.height);
            if is_primary {
                if let Some(renderer) = &mut self.renderer {
                    renderer.set_scale_factor(px::narrow(ws.scale_factor()));
                }
                ws.render.mark_dirty();
            }
            self.comms.send_input(ws.size_report(emacs_fid));
        }
    }
}

impl GuiFrameWindowState {
    pub(super) fn size_report(&self, emacs_frame_id: u64) -> InputEvent {
        let scale_factor = self.scale_factor();
        let (w, h) = self.content_size();
        let (width, height) = emacs_pixels_from_window_size(w, h, scale_factor);
        InputEvent::WindowResize { version: self.version, width, height, scale_factor, emacs_frame_id }
    }
}

impl RenderApp {
    pub(super) fn request_size(&mut self, frame: u64, version: SizeVersion, width: Option<u32>, height: Option<u32>) {
        if frame == crate::paint_host::INITIAL_FRAME && self.frame_windows.primary_frame_id().is_none()
            && self.frame_windows.primary_window().is_some_and(|w| w.version.window == version.window) {
            self.adopt_primary_frame(frame);
        }
        let primary = self.frame_windows.is_primary_frame_id(frame);
        let Some(state) = self.frame_windows.get_mut(frame) else { return };
        if state.version.window != version.window { return; }
        state.version = version;
        let scale = state.pending_scale_factor.unwrap_or_else(|| state.scale_factor());
        let limit = self.comms.pixel_policy.surface_limit(self.gpu.as_ref());
        let physical = |n| super::state::physical_axis(n, scale, limit);
        let window = match &mut state.lifecycle {
            FrameLifecycle::Pending { width: w, height: h, .. } => {
                // During daemon startup the primary may already exist.
                let Some(startup) = self.gpu_startup.as_ref().filter(|_| primary) else {
                    if let Some(width) = width { *w = width; }
                    if let Some(height) = height { *h = height; }
                    return;
                };
                startup.pending.window()
            }
            FrameLifecycle::Active { native } => native.window.as_ref(),
        };
        let id = window.id();
        let actual = request_native(window, width.map(physical), height.map(physical),
            #[cfg(target_os = "linux")] self.xlib.as_ref());
        if !state.lifecycle.is_active() {
            if let Some(size) = actual { self.observe_pending_content(size); }
            return;
        }
        if let Some(size) = actual && self.gpu.is_some()
            && (state.pending_scale_factor.is_some() || state.native_size() != (size.width, size.height)) {
            self.apply_native_surface_resize(id, size);
        } else {
            // A silent refusal and delayed acceptance look alike. Settle
            // against the confirmed size until the next real notification.
            self.comms.send_input(state.size_report(frame));
        }
    }
}

fn request_native(window: &dyn Window, width: Option<u32>, height: Option<u32>,
    #[cfg(target_os = "linux")] xlib: Option<&x11_dl::xlib::Xlib>) -> Option<PhysicalSize<u32>> {
    #[cfg(target_os = "linux")]
    if configure_x11(window, width, height, xlib) { return None; }
    let size = window.surface_size();
    window.request_surface_size(PhysicalSize::new(width.unwrap_or(size.width), height.unwrap_or(size.height)).into())
}

#[cfg(target_os = "linux")]
#[expect(unsafe_code, reason = "winit exposes the shared Xlib connection only as a raw handle")]
fn configure_x11(window: &dyn Window, width: Option<u32>, height: Option<u32>, xlib: Option<&x11_dl::xlib::Xlib>) -> bool {
    use raw_window_handle::{HasDisplayHandle, HasWindowHandle, RawDisplayHandle, RawWindowHandle};
    use x11_dl::xlib;
    let Ok(handle) = window.window_handle() else { return false };
    let RawWindowHandle::Xlib(xid) = handle.as_raw() else { return false };
    let Ok(owner) = window.display_handle() else { return true };
    let RawDisplayHandle::Xlib(display) = owner.as_raw() else { return true };
    let Some(display) = display.display else { return true };
    let Some(x) = xlib else { return true };
    let mask = if width.is_some() { xlib::CWWidth } else { 0 }
        | if height.is_some() { xlib::CWHeight } else { 0 };
    let extent = |n: Option<u32>| i32::from(u16::try_from(n.unwrap_or(1)).unwrap_or(u16::MAX));
    let mut changes = xlib::XWindowChanges { width: extent(width), height: extent(height),
        x: 0, y: 0, border_width: 0, sibling: 0, stack_mode: 0 };
    // SAFETY: Both borrowed handles belong to this live winit window on
    // its event thread. Xlib copies the initialized fields before return.
    // UNSAFE(XConfigureWindow): winit has no axis mask and a separate
    // connection would reorder requests. Flush without awaiting a reply.
    unsafe {
        (x.XConfigureWindow)(display.as_ptr().cast(), xid.window, mask.into(), &raw mut changes);
        (x.XFlush)(display.as_ptr().cast());
    }
    true
}

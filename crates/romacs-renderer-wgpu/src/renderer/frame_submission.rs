//! One `queue.submit` per frame.
//!
//! Between [`WgpuRenderer::begin_frame_submission`] and
//! [`WgpuRenderer::finish_frame_submission`] each run of draws records its command
//! buffer here instead of submitting it, and the frame's buffers go to the
//! queue together, in recording order, as one submission. Outside a frame
//! each pass still submits as it finishes.
//!
//! Batching moves every `queue.write_*` staged during the frame in front of
//! the frame's first command buffer. So no pass may rewrite storage that an
//! earlier pass of the same frame reads: the vertex arenas reset and the
//! glyph atlas releases its page pins once per frame, not once per pass
//! ([`FrameSubmissions::is_batching`], [`FrameSubmissions::pin_epoch`]).

use std::cell::{Cell, RefCell};

use super::WgpuRenderer;

/// Keep the encoder locked up with its pass. Only after dropping the pass
/// can we recover the encoder, even though wgpu checks that lock at runtime.
pub(super) struct ColorPass {
    pub(super) pass: wgpu::RenderPass<'static>,
    encoder: wgpu::CommandEncoder,
    view: wgpu::TextureView,
}

impl ColorPass {
    /// Each child owns its projection and clip, including a light that
    /// reaches beyond the box and needs the whole attachment back.
    pub(super) fn bind(&mut self, draw: &super::draw::DrawParameters, clip: Option<super::scissor::SurfaceScissor>) {
        self.pass.set_bind_group(0, draw.binding(), &[]);
        if let Some(clip) = clip {
            clip.apply(&mut self.pass);
        } else {
            let texture = self.view.texture();
            self.pass.set_scissor_rect(0, 0, texture.width(), texture.height());
        }
    }

    pub(super) fn end(self) -> wgpu::CommandEncoder {
        drop(self.pass);
        self.encoder
    }
}

#[derive(Default)]
struct Batch {
    buffers: Vec<wgpu::CommandBuffer>,
    drawing: Option<ColorPass>,
}

impl Batch {
    fn close_pass(&mut self) {
        if let Some(drawing) = self.drawing.take() {
            self.buffers.push(drawing.end().finish());
        }
    }
}

#[derive(Default)]
pub(crate) struct FrameSubmissions {
    /// `Some` while a frame is open: its recorded, unsubmitted buffers.
    batch: RefCell<Option<Batch>>,
    epoch: Cell<u64>,
    queue_submits: Cell<u64>,
}

impl FrameSubmissions {
    pub(crate) fn is_batching(&self) -> bool {
        self.batch.borrow().is_some()
    }

    /// The atlas pin epoch for a glyph pass starting now: shared by every
    /// pass of an open frame, fresh for each pass outside one.
    pub(crate) fn pin_epoch(&self) -> u64 {
        if !self.is_batching() {
            self.epoch.set(self.epoch.get() + 1);
        }
        self.epoch.get()
    }

    fn begin(&self) {
        let mut batch = self.batch.borrow_mut();
        assert!(batch.is_none(), "frame submission already open");
        *batch = Some(Batch::default());
        self.epoch.set(self.epoch.get() + 1);
    }

    fn take_pending(&self) -> Vec<wgpu::CommandBuffer> {
        let mut batch = self.batch.borrow_mut();
        let Some(batch) = batch.as_mut() else { return Vec::new() };
        batch.close_pass();
        std::mem::take(&mut batch.buffers)
    }

    /// Submit now when no frame is open; otherwise defer to the frame's
    /// single submission.
    pub(crate) fn record(
        &self,
        queue: &wgpu::Queue,
        buffers: impl IntoIterator<Item = wgpu::CommandBuffer>,
    ) {
        if let Some(batch) = self.batch.borrow_mut().as_mut() {
            batch.close_pass();
            batch.buffers.extend(buffers);
            return;
        }
        self.submit(queue, buffers);
    }

    /// Submit the open frame's pending buffers followed by `buffers`, for a
    /// caller that needs the real submission index (GPU timing readbacks).
    pub(crate) fn submit_now(
        &self,
        queue: &wgpu::Queue,
        buffers: impl IntoIterator<Item = wgpu::CommandBuffer>,
    ) -> wgpu::SubmissionIndex {
        let pending = self.take_pending();
        self.submit(queue, pending.into_iter().chain(buffers))
    }

    fn flush(&self, queue: &wgpu::Queue) {
        let pending = self.take_pending();
        if !pending.is_empty() {
            self.submit(queue, pending);
        }
    }

    fn finish(&self, queue: &wgpu::Queue) {
        self.flush(queue);
        self.batch.borrow_mut().take();
    }

    fn submit(
        &self,
        queue: &wgpu::Queue,
        buffers: impl IntoIterator<Item = wgpu::CommandBuffer>,
    ) -> wgpu::SubmissionIndex {
        self.queue_submits.set(self.queue_submits.get() + 1);
        romacs_display_protocol::meter::spent(crate::cost::SUBMIT_INSTRUCTIONS, || {
            crate::diagnostics::submit(queue, buffers)
        })
    }
}

impl WgpuRenderer {
    /// Consecutive draws to one attachment can share a pass. A clear,
    /// another destination, a timed pass or intervening commands end it.
    pub(super) fn color_drawing(
        &self,
        view: &wgpu::TextureView,
        load: wgpu::LoadOp<wgpu::Color>,
        timestamps: Option<wgpu::RenderPassTimestampWrites<'_>>,
    ) -> ColorPass {
        if let Some(batch) = self.submissions.batch.borrow_mut().as_mut() {
            if let Some(drawing) = batch.drawing.take_if(|d|
                d.view == *view && matches!(load, wgpu::LoadOp::Load) && timestamps.is_none()
            ) {
                return drawing;
            }
            batch.close_pass();
        }
        let mut encoder = self.device.create_command_encoder(&wgpu::CommandEncoderDescriptor {
            label: Some("Frame Glyphs Encoder"),
        });
        let pass = super::paint::color_pass(&mut encoder, view, "Frame Glyphs Pass", load, timestamps);
        ColorPass { pass: pass.forget_lifetime(), encoder, view: view.clone() }
    }

    pub(super) fn record_drawing(&self, drawing: ColorPass) {
        if let Some(batch) = self.submissions.batch.borrow_mut().as_mut() {
            debug_assert!(batch.drawing.is_none());
            batch.drawing = Some(drawing);
        } else {
            self.submissions.submit(&self.queue, [drawing.end().finish()]);
        }
    }

    /// Open a frame: until [`Self::finish_frame_submission`], passes are
    /// recorded and submitted together. Panics if a frame is already open.
    pub fn begin_frame_submission(&mut self) {
        self.submissions.begin();
        self.arenas.begin_frame();
    }

    /// Submit the open frame's recorded work now and keep the frame open.
    /// Call before dropping a surface texture the recorded work draws into.
    pub fn flush_frame_submission(&self) {
        self.submissions.flush(&self.queue);
    }

    /// Submit the frame's recorded work as one `queue.submit` and close it.
    pub fn finish_frame_submission(&mut self) {
        self.submissions.finish(&self.queue);
    }

    /// `queue.submit` calls this renderer has made for its own passes.
    pub fn queue_submit_count(&self) -> u64 {
        self.submissions.queue_submits.get()
    }

    pub(crate) fn submit_commands(&self, buffers: impl IntoIterator<Item = wgpu::CommandBuffer>) {
        self.submissions.record(&self.queue, buffers);
    }

    /// Whether a pass may reset the vertex arenas: only outside an open
    /// frame. The frame reset them when it opened, and its earlier passes
    /// still read what they uploaded.
    pub(crate) fn may_reset_arenas(&self) -> bool {
        !self.submissions.is_batching()
    }
}

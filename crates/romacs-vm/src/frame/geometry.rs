//! Frame geometry and pane header parameters.
use super::Frame;
use romacs_core::window_geometry::{CellSize, Rect};

/// How tall a mini-window is: LINES of its frame's, which follow the frame's
/// font, and PIXELS more where rows of another height do not fill them.
/// A prompt keeps what it grew to while it is read in the same frame font.
#[derive(Clone, Copy, Debug, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub(crate) struct MiniHeight {
    lines: u32,
    pixels: u32,
    /// The prompt it grew in, as `Vm::open_prompt` names it.
    grew: Option<[i64; 2]>,
    /// The frame's line it was counted in.
    line: u32,
}

impl MiniHeight {
    pub const LINE: Self = Self { lines: 1, pixels: 0, grew: None, line: 0 };

    /// PIXELS, one line at least, on a frame whose line is LINE tall, for
    /// PROMPT to keep.
    pub fn new(pixels: u32, line: u32, prompt: Option<[i64; 2]>) -> Self {
        let (pixels, line) = (pixels.max(line), line.max(1));
        Self { lines: pixels / line, pixels: pixels % line, grew: prompt, line }
    }

    /// Its pixels on a frame whose line is LINE tall.
    pub fn pixels(self, line: u32) -> u32 { self.lines.saturating_mul(line).saturating_add(self.pixels) }

    /// This height once the rows shown take WANTED pixels (xdisp.c
    /// `resize_mini_window`): what it grew to in this same PROMPT stays, up
    /// to MOST, while the frame's line does. Without one it fits exactly.
    pub fn refit(self, wanted: u32, most: u32, line: u32, prompt: Option<[i64; 2]>) -> Self {
        let grown = prompt.is_some() && self.grew == prompt && self.line == line;
        let kept = if grown { self.pixels(line).min(most) } else { 0 };
        Self::new(wanted.max(kept), line, prompt)
    }
}

/// Whether a child frame hosts its top-level frame's minibuffer window, and
/// the pixels it keeps free above and below that then.
#[derive(Clone, Copy, Default, romacs_snapshot::Snapshot)]
pub(crate) struct HostedInput {
    pub hosted: bool,
    pub room: [u32; 2],
}

/// A top-level frame's native geometry: its window's as the host last said,
/// and what its last layout left. Unused on a child frame, whose size is its own.
#[derive(Clone, Copy, romacs_snapshot::Snapshot)]
pub(crate) struct TopGeometry {
    /// Device pixels per logical pixel on this root's current output.
    pub device_scale: f32,
    /// The native window's size. The host clips a layout larger than it.
    pub host: (u32, u32),
    /// Last real Lisp request per axis, local to this session.
    #[snapshot(fresh)]
    pub asked: [u64; 2],
    /// The size its windows are laid out and painted at (`window/resize.rs`).
    pub width: u32,
    pub height: u32,
    /// The native facts window.el last failed to resize its windows on.
    #[snapshot(fresh)]
    pub failed: Option<u64>,
    /// What its mini-window grew to, whoever hosts it.
    pub mini: MiniHeight,
    /// The pixels the last layout left below the root windows for the
    /// mini-window: none while a child frame hosts it.
    pub mini_reserved: u32,
    /// The text area at the last layout, tab bar included.
    pub text_area: [u32; 2],
    /// The pane headers' height as the host measured their row (0 before
    /// one did: a canonical line), one for every pane of the frame.
    pub header_height: u32,
}
impl TopGeometry {
    pub const fn laid_out(self) -> (u32, u32) { (self.width, self.height) }
}
impl Default for TopGeometry {
    fn default() -> Self {
        Self { asked: [0; 2], device_scale: 1.0, host: (640, 480), width: 640, height: 480, failed: None, mini: MiniHeight::LINE, mini_reserved: 0, text_area: [640, 480], header_height: 0 }
    }
}

/// A child frame's placement and size request, in pixels.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct ChildGeometry {
    pub left: i32,
    pub top: i32,
    /// The text area's size.
    pub width: u32,
    pub height: u32,
    pub border: u32,
    /// The pixels free above and below the minibuffer window it hosts
    /// (`romacs-input-room`), inside its height.
    pub input_room: [u32; 2],
}

impl Frame {
    /// Apply a child's text size, keeping at least one line and two columns.
    /// Fringes widen the text area (GNU `FRAME_TEXT_TO_PIXEL_WIDTH`). Its
    /// root window takes what the minibuffer, `mini_height` with its room,
    /// leaves inside the border.
    pub(super) fn place_child(
        &mut self,
        request: ChildGeometry,
        cell: CellSize,
        [left, right]: [u32; 2],
        mini_height: u32,
    ) -> Rect {
        let width = request.width.max(2 * cell.column) + left + right;
        let height = request.height.max(cell.line).max(mini_height);
        let border = request.border;
        (self.left, self.top, self.border, self.input.room) = (request.left, request.top, border, request.input_room);
        (self.width, self.height) = (width + 2 * border, height + 2 * border);
        Rect::new(border, border + mini_height, width, height - mini_height)
    }

    /// Recover the text size before changing a fringe or moving the child.
    pub(super) fn child_geometry(&self, [left, right]: [u32; 2]) -> ChildGeometry {
        ChildGeometry {
            left: self.left,
            top: self.top,
            width: self.width - 2 * self.border - left - right,
            height: self.height - 2 * self.border,
            border: self.border,
            input_room: self.input.room,
        }
    }
}

impl ChildGeometry {
    /// The pixels a hosted minibuffer HEIGHT tall takes with its room.
    pub(super) fn input_height(self, height: u32) -> u32 {
        self.input_room.iter().fold(height, |all, &room| all.saturating_add(room))
    }

    /// The hosted minibuffer starts under its room, inside the child's top
    /// border.
    pub(super) fn minibuffer_rect(self, (x, y): (i32, i32), width: u32, height: u32) -> Rect {
        let inset = |n: i32| u32::try_from(i64::from(n) + i64::from(self.border)).unwrap_or(0);
        Rect::new(inset(x), inset(y).saturating_add(self.input_room[0]), width, height)
    }
}

/// How a root frame's panes show their pane headers, as its
/// `romacs-pane-header` parameter says: `pill` (the tab a rounded pill,
/// a hairline across the room before the right side), `strip` (a flat
/// strip, the focused pane's marked by an accent bar), else none.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub(crate) enum PaneHeaderStyle { #[default] None, Pill, Strip }

impl PaneHeaderStyle {
    /// How its headers are drawn: as a strip in `Strip`, else as pills.
    pub(crate) fn shape(self) -> romacs_layout_input::HeaderShape {
        if self == Self::Strip { romacs_layout_input::HeaderShape::Strip } else { romacs_layout_input::HeaderShape::Pill }
    }
}

/// Where a root frame's pane headers put a buffer's `header-line-format`,
/// as its `romacs-pane-header-header-line` parameter says: `embed` (the
/// default) on the right of the pane's header, `below` as its own band
/// under it, `replace` in place of it, as GNU shows a header line.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub(crate) enum PaneHeaderLineMode { #[default] Embed, Below, Replace }

/// A root frame's pane header parameters: their style
/// (`romacs-pane-header`) and where a header line goes
/// (`romacs-pane-header-header-line`).
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub(crate) struct PaneHeaderParams {
    pub style: PaneHeaderStyle,
    pub header_line: PaneHeaderLineMode,
}

impl PaneHeaderParams {
    /// These parameters with the one NAME names set from VALUE, a symbol's
    /// name (none for another value); None when NAME is neither.
    pub(crate) fn with(self, name: &str, value: Option<&str>) -> Option<Self> {
        Some(match name {
            "romacs-pane-header" => Self { style: match value { Some("pill") => PaneHeaderStyle::Pill, Some("strip") => PaneHeaderStyle::Strip, _ => PaneHeaderStyle::None }, ..self },
            "romacs-pane-header-header-line" => Self { header_line: match value { Some("below") => PaneHeaderLineMode::Below, Some("replace") => PaneHeaderLineMode::Replace, _ => PaneHeaderLineMode::Embed }, ..self },
            _ => return None,
        })
    }
}

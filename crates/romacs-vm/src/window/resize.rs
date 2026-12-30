//! A top-level frame takes its native window's size. That size is a fact the
//! frame keeps as it comes (`TopGeometry::host`). Its windows are laid out at
//! it where they fit, and else keep the layout they had along that axis, which
//! the host clips (`window_geometry::fit_extent`).
use std::hash::{DefaultHasher, Hash, Hasher};

use romacs_core::window_geometry::{self, CellRoom, CellSize, Rect, SplitAxis, TopFrameChrome};

use crate::{Result, Value, Vm, frame::MiniHeight};

/// window.el's part of a resize: whether it left the root window's tree
/// prepared, `clip` where windows that keep their size leave no room, and
/// `failed` once it said that it did.
const FIT: &str = "(lambda (root delta horizontal) (and (fboundp 'window--fit-root-window)
    (condition-case err (window--fit-root-window root delta horizontal)
      (error (message \"Error resizing the windows: %S\" err) 'failed))))";

/// What window.el made of a tree's new extent along an axis.
enum Fit {
    /// The tree is prepared for it.
    Prepared,
    /// The windows divide it by their shares.
    Shares,
    /// They keep what they have: some keep their size, or it was quit.
    Keep,
    /// They keep what they have, and it said why it failed.
    Failed,
}

/// How a resize along an axis went.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Along {
    Done,
    /// window.el failed, so the windows keep what they have.
    Failed,
    /// Its Lisp changed what this rests on, so nothing was done.
    Overtaken,
}

/// The native facts a resize rests on. Lisp's data is none of them: it can be
/// anything, and window.el says what it makes of it.
#[derive(Clone, Copy, PartialEq, Eq)]
struct Facts {
    /// The native window, the layout, the cell, and which windows there are
    /// and along which axis they combine.
    frame: u64,
    /// Where these are.
    edges: u64,
}

impl Vm {
    /// The selected frame's top-level frame has a native window of WIDTH by
    /// HEIGHT pixels and canonical characters `line_height` by
    /// `column_width`: divide it among its windows by their shares.
    ///
    /// # Errors
    /// Returns an error if the frame cannot be initialized or the character
    /// cell is empty.
    pub fn set_frame_geometry(&mut self, width: u32, height: u32, line_height: u32, column_width: u32) -> Result<()> {
        self.ensure_windows()?;
        self.give_root_size(self.selected_top_frame(), (width, height), CellSize { line: line_height, column: column_width })
    }

    /// Top-level frame ROOT's native window is SIZE, its canonical characters
    /// CELL. Runs no Lisp.
    pub(crate) fn give_root_size(&mut self, root: Value, size: (u32, u32), cell: CellSize) -> Result<()> {
        self.top_geometry_mut(root)?.host = size;
        self.lay_out_root(root, size, cell)
    }

    /// The native window of the top-level frame whose id is ID is WIDTH by
    /// HEIGHT, whichever frame is selected. window.el resizes its windows,
    /// which keeps the size of those that have one of their own. It is asked
    /// again as a clipped frame, whose windows may fit by now, is laid out:
    /// the selected one at each redisplay, another once what it shows changed.
    /// After an error, which it reports, only once the native facts changed.
    ///
    /// # Errors
    /// Returns an error for an unknown or child frame, or one deleted by the
    /// Lisp this runs. A size too small for the windows is none.
    pub fn resize_root(&mut self, id: u64, width: u32, height: u32) -> Result<()> {
        // REENTRY(fit_size, clean): only native dimensions and identity
        self.fit_size(id, width, height, false)
    }

    pub(crate) fn fit_size(&mut self, id: u64, width: u32, height: u32, pretend: bool) -> Result<()> {
        let (root, host) = (self.root_of_id(id)?, (width, height));
        if pretend {
            // REENTRY(fit_root, clean): an explicit target never replaces host facts
            return self.fit_root(id, host).map(drop);
        }
        let before = std::mem::replace(&mut self.top_geometry_mut(root)?.host, host);
        // A default face refused for want of room may have it now.
        if before != host && let Some((revision, _)) = &mut self.window_state.measured { *revision = None; }
        let native = self.top_geometry(root)?;
        if native.laid_out() == host {
            self.top_geometry_mut(root)?.failed = None;
            return self.lay_out_root(root, host, self.cell_size());
        }
        if native.failed.is_some() && native.failed == Some(self.facts(root)?.frame) { return Ok(()); }
        let mini = self.shrink_mini(root)?;
        // REENTRY(fit_root, clean): the sizes are plain; the frame is found again by its id after it
        let failed = self.fit_root(id, host);
        let root = self.frame_of_id(id)?;
        if let Some(mini) = mini { self.regrow_mini(root, mini)?; }
        self.top_geometry_mut(root)?.failed = if failed? { Some(self.facts(root)?.frame) } else { None };
        Ok(())
    }

    /// Lay every top-level frame out in canonical characters CELL, and whether
    /// those that show have room for it: without, nothing changes. A hidden or
    /// clipped frame without grows its layout to the least it needs, and
    /// comes back to its native window's size as it is next drawn. Runs no
    /// Lisp.
    pub(crate) fn set_canonical_cell(&mut self, cell: CellSize) -> Result<bool> {
        let (mut showing, mut sizes) = (vec![], vec![]);
        for root in self.top_frames() {
            let native = self.top_geometry(root)?;
            let (laid_out, least) = (native.laid_out(), self.least_root_size(root, cell)?);
            if self.frame(root)?.visible { showing.push(CellRoom { host: native.host, laid_out, least }); }
            sizes.push((root, (laid_out.0.max(least.0), laid_out.1.max(least.1))));
        }
        if !window_geometry::cell_fits(&showing) { return Ok(false); }
        // Each plan reads the line height all of them were last laid out in.
        let planned = sizes.into_iter().map(|(root, size)| Ok((root, size, self.plan_top_frame(root, size, cell)?))).collect::<Result<Vec<_>>>()?;
        for (root, size, (inner, plan)) in planned { self.apply_top_frame_layout(root, size, inner, cell, plan)?; }
        Ok(true)
    }

    /// Lay ROOT out as near to WANTED as its windows fit.
    fn lay_out_root(&mut self, root: Value, wanted: (u32, u32), cell: CellSize) -> Result<()> {
        let (width, height) = self.fitted_size(root, wanted, cell)?;
        self.set_top_frame_geometry(root, width, height, cell.line, cell.column)
    }

    /// The native size ROOT's windows take in a window of WANTED.
    fn fitted_size(&self, root: Value, wanted: (u32, u32), cell: CellSize) -> Result<(u32, u32)> {
        let native = self.top_geometry(root)?;
        let least = self.least_root_size(root, cell)?;
        Ok((window_geometry::fit_extent(wanted.0, native.width, least.0),
            window_geometry::fit_extent(wanted.1, native.height, least.1)))
    }

    /// The least native size that leaves ROOT's windows, its mini-window, tab
    /// bar and border their room.
    fn least_root_size(&self, root: Value, cell: CellSize) -> Result<(u32, u32)> {
        let tree = self.build_plan_node(self.frame(root)?.root, &mut vec![])?;
        let least = |axis| window_geometry::least_extent(&tree, axis, cell);
        let chrome = self.top_frame_chrome(root, 0, 0, cell)?;
        let lines = chrome.tab_bar_lines.saturating_add(u32::from(!chrome.hosted_mini));
        let height = least(SplitAxis::Vertical).saturating_add(lines.saturating_mul(cell.line)).max(cell.line.saturating_mul(2));
        let border = self.host_border(root).saturating_mul(2);
        Ok((least(SplitAxis::Horizontal).saturating_add(border), height.saturating_add(border)))
    }

    /// ROOT's docked mini-window gives back what it grew by, so its windows
    /// have the sizes they are resized from: the height it had, if it did.
    fn shrink_mini(&mut self, root: Value) -> Result<Option<MiniHeight>> {
        let native = self.top_geometry(root)?;
        if native.mini_reserved <= self.window_state.line { return Ok(None); }
        self.top_geometry_mut(root)?.mini = MiniHeight::LINE;
        self.relayout_top_frame(root)?;
        Ok(Some(native.mini))
    }

    /// ROOT's mini-window is MINI high again, where there is room, unless
    /// Lisp grew it meanwhile.
    fn regrow_mini(&mut self, root: Value, mini: MiniHeight) -> Result<()> {
        let line = self.window_state.line;
        let native = self.top_geometry_mut(root)?;
        if native.mini.pixels(line) > line { return Ok(()); }
        native.mini = mini;
        self.relayout_top_frame(root)
    }

    /// Lay the frame whose id is ID out for its native window, HOST, one axis
    /// after the other, and whether window.el failed. It gives up if Lisp
    /// keeps changing what this rests on. A native window that changed
    /// meanwhile was laid out for as it did.
    fn fit_root(&mut self, id: u64, host: (u32, u32)) -> Result<bool> {
        let mut failed = false;
        for horizontal in [true, false] {
            // REENTRY(fit_root_along, clean): the id and axis are plain
            let mut went = self.fit_root_along(id, horizontal, host)?;
            if went == Along::Overtaken && self.host_size(id) == Some(host) {
                // REENTRY(fit_root_along, clean): the id and axis are plain
                went = self.fit_root_along(id, horizontal, host)?;
            }
            if went == Along::Overtaken { return Ok(false); }
            failed |= went == Along::Failed;
        }
        Ok(failed)
    }

    /// Lay the frame whose id is ID out at its native window's extent along
    /// one axis, or as near as its windows fit.
    fn fit_root_along(&mut self, id: u64, horizontal: bool, target: (u32, u32)) -> Result<Along> {
        let (root, cell) = (self.frame_of_id(id)?, self.cell_size());
        let native = self.top_geometry(root)?;
        let laid = native.laid_out();
        let wanted = if horizontal { (target.0, laid.1) } else { (laid.0, target.1) };
        let mut size = self.fitted_size(root, wanted, cell)?;
        let extent = self.root_window_rect(root, size, cell)?.extent(SplitAxis::from_horizontal(horizontal));
        let tree = self.frame(root)?.root;
        let w = self.window(tree)?;
        let mut went = Along::Done;
        let (delta, edge) = (i64::from(extent) - i64::from(w.extent(horizontal)), w.origin(horizontal));
        if delta != 0 && !w.live() {
            let read = self.facts(root)?;
            // REENTRY(ask_fit, clean): what this keeps is plain; the frame and its tree are found again by the id after it
            let fit = self.ask_fit(tree, delta, horizontal)?;
            let root = self.frame_of_id(id)?;
            if self.facts(root)? != read { return Ok(Along::Overtaken); }
            match fit {
                Fit::Prepared => { self.apply_prepared_size(self.frame(root)?.root, horizontal, extent, edge)?; }
                Fit::Shares => {}
                Fit::Keep => size = laid,
                Fit::Failed => (size, went) = (laid, Along::Failed),
            }
        }
        self.lay_out_root(self.frame_of_id(id)?, size, cell)?;
        Ok(went)
    }

    /// What window.el makes of DELTA more pixels for TREE along an axis. Its
    /// quit ends it alone, or waits for the command this runs in.
    fn ask_fit(&mut self, tree: Value, delta: i64, horizontal: bool) -> Result<Fit> {
        let arguments = [tree, Value::integer(delta)?, Value::from_bool(horizontal)];
        // REENTRY(call_prepared_source_raw, clean): its arguments are rooted by the call; its answer is a symbol
        let (answer, _) = self.host_lisp(|vm| vm.call_prepared_source_raw(FIT, &arguments));
        let failed = self.intern("failed");
        Ok(match answer {
            Ok(Value::NIL) => Fit::Shares,
            Ok(Value::TRUE) => Fit::Prepared,
            Ok(answer) if answer == failed => Fit::Failed,
            _ => Fit::Keep,
        })
    }

    /// Where ROOT's root window goes in a layout of SIZE, its mini-window one
    /// line high.
    fn root_window_rect(&self, root: Value, size: (u32, u32), cell: CellSize) -> Result<Rect> {
        let (width, height) = self.host_inner(root, size.0, size.1).unwrap_or((0, 0));
        let chrome = TopFrameChrome { mini_rows: cell.line, ..self.top_frame_chrome(root, width, height, cell)? };
        Ok(window_geometry::plan_top_frame_bands(chrome).root_rect)
    }

    /// The native facts a resize of ROOT rests on.
    fn facts(&self, root: Value) -> Result<Facts> {
        let native = self.top_geometry(root)?;
        let (mut frame, mut edges) = (DefaultHasher::new(), DefaultHasher::new());
        let cell = self.cell_size();
        (native.host, native.asked, native.laid_out(), cell.line, cell.column, self.host_border(root), self.tab_bar_lines(root)).hash(&mut frame);
        let mut windows = vec![self.frame(root)?.root];
        while let Some(v) = windows.pop() {
            let w = self.window(v)?;
            (w.id, w.horizontal()).hash(&mut frame);
            [w.x, w.y, w.width, w.height].hash(&mut edges);
            windows.extend(&w.children);
        }
        Ok(Facts { frame: frame.finish(), edges: edges.finish() })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Display;
    impl crate::DisplayHost for Display {
        fn window_system(&self) -> &'static str { "x" }
        fn display_name(&self) -> String { ":1".into() }
        fn list_fonts(&mut self, _: &crate::FontQuery) -> Vec<crate::FontEntity> { Vec::new() }
        fn font_families(&mut self) -> Vec<String> { Vec::new() }
        fn open_font(&mut self, _: &crate::FontEntity, _: i64) -> Option<crate::OpenedFont> { None }
        fn char_font(&mut self, _: &crate::FaceFont, _: char) -> Option<(crate::OpenedFont, u32)> { None }
    }

    /// Two stacked windows over two side by side, under a tab bar and over a
    /// mini-window of three lines, inside a border.
    fn crowded() -> (Vm, Value) {
        let mut vm = Vm::new();
        vm.set_display_host(Some(Box::new(Display)));
        assert!(vm.open_display());
        vm.set_frame_geometry(800, 600, 20, 10).unwrap();
        vm.eval_source("(progn (setq a (selected-window)) (set-window-new-pixel a 200) (setq b (split-window-internal a 380 nil 0.5))
            (set-window-new-pixel b 180) (setq c (split-window-internal b 200 nil 0.5))
            (set-window-new-pixel c 400) (split-window-internal c 400 t 0.5))").unwrap();
        let root = vm.selected_top_frame();
        let frame = vm.frame_mut(root).unwrap();
        (frame.tab_bar_lines, frame.border) = (1, 6);
        vm.top_geometry_mut(root).unwrap().mini = MiniHeight::new(60, 20, None);
        vm.relayout_top_frame(root).unwrap();
        (vm, root)
    }

    /// Whether every window of ROOT has a line and two columns.
    fn roomy(vm: &Vm, root: Value) -> bool {
        let mut windows = vec![];
        vm.build_plan_node(vm.frame(root).unwrap().root, &mut windows).unwrap();
        let (line, column) = vm.canonical_cell();
        windows.iter().all(|&w| {
            let w = vm.window(w).unwrap();
            w.extent(false) >= line && w.extent(true) >= 2 * column
        })
    }

    /// What the least counts is what a layout needs: a resize to any size is
    /// taken, from the one before and from a roomy one.
    #[test]
    fn no_size_is_refused() {
        let (mut vm, root) = crowded();
        let id = vm.selected_root_id();
        for (width, height) in (0..260).map(|n| (800, n)).chain((0..80).map(|n| (n, 600))).chain((0..260).map(|n| (n, n))) {
            for from in [None, Some((800, 600))] {
                if let Some((width, height)) = from { vm.resize_root(id, width, height).unwrap(); }
                vm.resize_root(id, width, height).unwrap_or_else(|error| panic!("{width}x{height}: {error}"));
                assert!(roomy(&vm, root), "{width}x{height}");
                assert_eq!(vm.host_size(id), Some((width, height)));
            }
        }
    }

    /// The frames that show whole decide on a cell. A hidden one and one its
    /// native window clips take what those take, at no less than they need.
    #[test]
    fn a_cell_is_for_the_frames_that_show_whole_to_refuse() {
        let (mut vm, root) = crowded();
        let buffer = vm.window(vm.frame(root).unwrap().minibuffer).unwrap().buffer;
        let cell = |line, column| CellSize { line, column };
        let [hidden, clipped] = [(); 2].map(|()| {
            let frame = vm.allocate_top_frame(buffer, None, vec![]).unwrap();
            vm.give_root_size(frame, (60, 50), cell(20, 10)).unwrap();
            frame
        });
        vm.frame_mut(hidden).unwrap().visible = false;
        let ids = [root, hidden, clipped].map(|frame| vm.frame(frame).unwrap().id);
        vm.resize_root(ids[2], 60, 30).unwrap();
        let sizes = |vm: &Vm| ids.map(|id| vm.root_size(id).unwrap());
        assert!(vm.set_canonical_cell(cell(40, 20)).unwrap());
        assert_eq!(sizes(&vm), [(800, 600), (60, 80), (60, 80)]);
        assert!([root, hidden, clipped].iter().all(|&frame| roomy(&vm, frame)));
        assert!(!vm.set_canonical_cell(cell(200, 100)).unwrap());
        assert_eq!((vm.canonical_cell(), sizes(&vm)), ((40, 20), [(800, 600), (60, 80), (60, 80)]));
        assert!(vm.set_canonical_cell(cell(15, 8)).unwrap());
        for id in ids {
            let (width, height) = vm.host_size(id).unwrap();
            vm.resize_root(id, width, height).unwrap();
        }
        assert_eq!(sizes(&vm), [(800, 600), (60, 50), (60, 30)]);
    }

    /// Windows window.el fails to resize keep their layout, and it is said.
    #[test]
    fn windows_that_cannot_be_resized_keep_their_layout() {
        let (mut vm, root) = crowded();
        let id = vm.selected_root_id();
        vm.install_lisp_prelude().unwrap();
        let sizes = |vm: &Vm| {
            let mut windows = vec![];
            vm.build_plan_node(vm.frame(root).unwrap().root, &mut windows).unwrap();
            windows.iter().map(|&w| vm.window(w).map(|w| (w.width, w.height)).unwrap()).collect::<Vec<_>>()
        };
        let before = sizes(&vm);
        vm.eval_source("(defun window--fit-root-window (&rest _) (error \"Cannot\"))").unwrap();
        vm.resize_root(id, 800, 400).unwrap();
        assert_eq!((sizes(&vm), vm.root_size(id)), (before, Some((800, 600))));
        assert_eq!(vm.eval_source("(current-message)").unwrap().display().unwrap(), "\"Error resizing the windows: (error \\\"Cannot\\\")\"");
    }

    #[test]
    fn an_empty_character_cell_is_refused() {
        let (mut vm, root) = crowded();
        for (line, column) in [(0, 10), (20, 0)] {
            assert!(vm.set_frame_geometry(700, 500, line, column).is_err());
            assert_eq!((vm.canonical_cell(), vm.top_geometry(root).unwrap().laid_out()), ((20, 10), (800, 600)));
        }
    }

    // CELL(Plain): the character it measures, and how often it was asked.
    struct Measures(std::rc::Rc<std::cell::Cell<((u32, u32), usize)>>);
    impl crate::LayoutHost for Measures {
        fn frame_cell(&mut self, _: &romacs_layout_input::Face) -> std::result::Result<Option<(u32, u32)>, String> {
            let (cell, asked) = self.0.get();
            self.0.set((cell, asked + 1));
            Ok(Some(cell))
        }
        fn measure(&mut self, _: &romacs_layout_input::MeasureInput, _: &dyn romacs_layout_input::Columns) -> std::result::Result<romacs_layout_input::Measured, String> { Err("none".into()) }
        fn lay_out(&mut self, _: &romacs_layout_input::FrameSnapshot, _: &dyn romacs_layout_input::Columns) -> std::result::Result<Vec<crate::WindowEnd>, String> { Err("none".into()) }
        fn query(&mut self, _: &dyn romacs_layout_input::TextView, _: &romacs_layout_input::WindowCtx<'_>, _: &dyn romacs_layout_input::Columns, _: romacs_layout_input::Query) -> std::result::Result<romacs_layout_input::Reply, String> { Err("none".into()) }
    }

    /// A refused face is measured once, not at every redisplay, again when a
    /// native window changes, and one after it as any other.
    #[test]
    fn a_refused_face_waits_for_other_faces_or_more_room() {
        let (mut vm, _) = crowded();
        let id = vm.selected_root_id();
        let face = std::rc::Rc::new(std::cell::Cell::new(((20, 10), 0)));
        vm.set_layout_host(Some(Box::new(Measures(face.clone()))));
        vm.follow_default_face().unwrap();
        let shown = |vm: &mut Vm, cell: Option<(u32, u32)>| {
            if let Some(cell) = cell { vm.display_state.face_revision += 1; face.set((cell, 0)); }
            for _ in 0..3 { vm.follow_default_face().unwrap(); }
            (vm.canonical_cell(), face.replace((face.get().0, 0)).1)
        };
        assert_eq!(shown(&mut vm, Some((130, 60))), ((20, 10), 1), "refused");
        vm.resize_root(id, 800, 900).unwrap();
        assert_eq!(shown(&mut vm, None), ((130, 60), 1), "it has the room now");
        assert_eq!(shown(&mut vm, Some((400, 60))), ((130, 60), 1), "refused");
        assert_eq!(shown(&mut vm, Some((25, 12))), ((25, 12), 1), "a smaller one after it");
    }
}

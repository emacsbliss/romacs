use super::{Rc, RefCell, State, TerminalBatch, Vm, eval, setup};
use romacs_vm::{TerminalImageCell, TerminalImageKey, TerminalRaster, TerminalSize};

#[derive(Default)]
struct Images {
    registered: Vec<u8>,
    released: Vec<u64>,
    resident: Vec<(u64, Vec<u8>)>,
    peak: usize,
    refusing: bool,
}

#[derive(Default)]
pub(super) struct Pgtk(Rc<RefCell<Images>>);
impl romacs_vm::DisplayHost for Pgtk {
    fn register_rgba(&mut self, width: u32, height: u32, rgba: Vec<u8>) -> Result<u64, String> {
        assert_eq!((width, height, rgba.len()), (2, 1, 8));
        let mut images = self.0.borrow_mut();
        if images.refusing { return Err("display unavailable".into()); }
        let id = 100 + u64::from(rgba[0]);
        images.registered.push(rgba[0]);
        images.resident.push((id, rgba));
        images.peak = images.peak.max(images.resident.len());
        Ok(id)
    }
    fn release_image(&mut self, id: u64) {
        let mut images = self.0.borrow_mut();
        images.resident.retain(|(image, _)| *image != id);
        images.released.push(id);
    }
    fn window_system(&self) -> &'static str { "pgtk" }
    fn display_name(&self) -> String { String::new() }
    fn list_fonts(&mut self, _: &romacs_vm::FontQuery) -> Vec<romacs_vm::FontEntity> { vec![] }
    fn font_families(&mut self) -> Vec<String> { vec![] }
    fn open_font(&mut self, _: &romacs_vm::FontEntity, _: i64) -> Option<romacs_vm::OpenedFont> { None }
    fn char_font(&mut self, _: &romacs_vm::FaceFont, _: char) -> Option<(romacs_vm::OpenedFont, u32)> { None }
}

fn graphical() -> (Vm, Rc<RefCell<State>>, Rc<RefCell<Images>>) {
    let (mut vm, state) = setup();
    let images = Rc::new(RefCell::new(Images::default()));
    vm.set_display_host(Some(Box::new(Pgtk(images.clone()))));
    assert!(vm.open_display());
    (vm, state, images)
}

fn preview(revision: u64, text: &str, bytes: &[usize]) -> TerminalBatch {
    let mut batch = TerminalBatch::full(revision, text, text.len(), 0);
    let key = TerminalImageKey(revision);
    batch.images.uploads.push(TerminalRaster { key, width: 2, height: 1, rgba: vec![u8::try_from(revision).unwrap(); 8] });
    batch.grids[0].images = bytes.iter().map(|&byte| TerminalImageCell { byte, key, source: [1, 0, 1, 1] }).collect();
    batch
}

fn apply(vm: &mut Vm, state: &RefCell<State>, batch: TerminalBatch) -> bool {
    state.borrow_mut().pending = true;
    state.borrow_mut().batch = Some(batch);
    vm.poll_terminal_output().unwrap()
}

fn visible(vm: &mut Vm) -> Vec<(usize, u32)> {
    let snapshot = vm.frame_snapshot(800, 600).unwrap().windows.remove(0).snapshot;
    snapshot.images.iter().map(|i| {
        assert!(i.fit_cell);
        assert_eq!((i.source, i.full), ((1, 0, 1, 1), (2, 1)));
        assert_eq!(snapshot.text.utf8.as_bytes()[i.byte], b' ');
        (i.byte, i.image)
    }).collect()
}

#[test]
fn invalid_pixels_or_cells_in_either_grid_leave_the_previous_batch_intact() {
    let (mut vm, state, images) = graphical();
    assert!(apply(&mut vm, &state, preview(1, "old ", &[3])));
    let mut next = preview(2, "new ", &[3]);
    let mut other = next.grids[0].clone();
    other.alternate_screen = true;
    next.grids.push(other);
    next.alternate_screen = true;
    for fault in 0..7 {
        let mut bad = next.clone();
        let cells = &mut bad.grids[1].images;
        match fault {
            0 => bad.images.uploads[0].rgba.clear(),
            1 => cells[0].source[0] = u32::MAX,
            2 => cells[0].byte = 0,
            3 => cells.push(cells[0]),
            4 => cells[0].key = TerminalImageKey(1),
            5 => bad.grids[1].alternate_screen = false,
            _ => {
                bad.base = 1;
                bad.grids[0].edits.clear();
                bad.grids[0].images[0].byte = 1;
            }
        }
        assert!(!apply(&mut vm, &state, bad), "fault {fault}");
        assert_eq!(state.borrow().published.last(), Some(&(2, false)));
        assert_eq!(eval(&mut vm, "(buffer-string)"), "\"old \"");
        assert_eq!(visible(&mut vm), [(3, 101)]);
        assert_eq!(images.borrow().registered, [1]);
        assert!(images.borrow().released.is_empty());
    }
}

#[test]
fn unchanged_text_replaces_pixels_and_releases_on_retirement_refresh_and_kill() {
    let (mut vm, state, images) = graphical();
    assert!(apply(&mut vm, &state, preview(1, "a ", &[1])));
    assert_eq!(visible(&mut vm), [(1, 101)]);
    let mut replace = preview(2, "a ", &[1]);
    replace.base = 1;
    replace.grids[0].edits.clear();
    replace.images.retired.push(TerminalImageKey(1));
    assert!(apply(&mut vm, &state, replace));
    assert_eq!(visible(&mut vm), [(1, 102)]);
    assert_eq!(images.borrow().peak, 1);
    assert_eq!(images.borrow().released, [101]);
    assert!(apply(&mut vm, &state, preview(3, "a ", &[1])));
    assert_eq!(visible(&mut vm), [(1, 103)]);
    assert_eq!(images.borrow().peak, 1);
    assert_eq!(images.borrow().released, [101, 102]);
    vm.eval_source("(kill-buffer terminal-buffer)").unwrap();
    vm.poll_terminal_output().unwrap();
    assert_eq!(state.borrow().closed, [1]);
    assert_eq!(images.borrow().released, [101, 102, 103]);
    assert!(images.borrow().resident.is_empty());
}

#[test]
fn dormant_cells_survive_prefix_rebasing_but_never_a_reset() {
    let (mut vm, state, images) = graphical();
    assert!(apply(&mut vm, &state, preview(1, "a\n  ", &[2, 3])));
    let mut alt = TerminalBatch::full(2, "alt", 3, 0);
    alt.base = 1;
    alt.alternate_screen = true;
    alt.grids[0].alternate_screen = true;
    assert!(apply(&mut vm, &state, alt.clone()));
    assert!(visible(&mut vm).is_empty());
    let mut trim = TerminalBatch::full(3, "", 2, 0);
    trim.base = 2;
    trim.alternate_screen = true;
    trim.grids[0].edits[0].bytes = 0..2;
    trim.grids[0].keep_styles = 2..4;
    trim.images.retired.push(TerminalImageKey(1));
    assert!(!apply(&mut vm, &state, trim.clone()));
    trim.images.retired.clear();
    assert!(apply(&mut vm, &state, trim));
    assert!(visible(&mut vm).is_empty());
    let mut back = TerminalBatch::full(4, "", 0, 0);
    back.base = 3;
    back.grids.clear();
    assert!(apply(&mut vm, &state, back.clone()));
    assert_eq!(visible(&mut vm), [(0, 101), (1, 101)]);
    alt.base = 0;
    alt.revision = 5;
    assert!(apply(&mut vm, &state, alt));
    assert_eq!(images.borrow().released, [101]);
    back.base = 5;
    back.revision = 6;
    assert!(apply(&mut vm, &state, back));
    assert!(visible(&mut vm).is_empty());
}

#[test]
fn display_strings_and_invisibility_only_leave_actual_placeholder_bytes() {
    let (mut vm, state, _) = graphical();
    assert!(apply(&mut vm, &state, preview(1, "λ    ", &[2, 3, 4, 5])));
    vm.eval_source("(overlay-put (make-overlay 2 3) 'before-string \"ab\")
                    (overlay-put (make-overlay 3 4) 'display \" \")
                    (setq buffer-invisibility-spec t)
                    (overlay-put (make-overlay 4 5) 'invisible t)").unwrap();
    assert_eq!(visible(&mut vm), [(4, 101), (6, 101)]);
}

#[test]
fn without_a_display_pixels_do_not_block_text() {
    let (mut vm, state) = setup();
    assert!(apply(&mut vm, &state, preview(1, "a ", &[1])));
    assert!(visible(&mut vm).is_empty());
    assert_eq!(eval(&mut vm, "(buffer-string)"), "\"a \"");
    let (mut vm, state, images) = graphical();
    images.borrow_mut().refusing = true;
    assert!(apply(&mut vm, &state, preview(1, "b ", &[1])));
    assert!(visible(&mut vm).is_empty());
    assert_eq!(eval(&mut vm, "(buffer-string)"), "\"b \"");
}

#[test]
fn resizing_only_cell_pixels_reaches_the_pty_once() {
    let (mut vm, state) = setup();
    super::publish(&mut vm);
    vm.set_frame_geometry(960, 720, 24, 12).unwrap();
    for _ in 0..2 { vm.frame_snapshot(960, 720).unwrap(); }
    assert_eq!(state.borrow().resized, [(80, 28), (80, 28)]);
    assert_eq!(state.borrow().last_size, TerminalSize { columns: 80, rows: 28, cell_width: 12, cell_height: 24 });
}

#[test]
fn an_unplaced_upload_retires_without_grid_damage() {
    let (mut vm, state, images) = graphical();
    assert!(apply(&mut vm, &state, preview(1, "x", &[])));
    let mut batch = TerminalBatch::full(2, "", 0, 0);
    batch.base = 1;
    batch.grids.clear();
    batch.images.retired.push(TerminalImageKey(1));
    assert!(apply(&mut vm, &state, batch));
    assert_eq!(images.borrow().released, [101]);
    assert_eq!(eval(&mut vm, "(buffer-string)"), "\"x\"");
}

#[test]
fn scrolled_images_rebase_retained_and_new_cells_after_two_history_drops() {
    let (mut vm, state, _) = graphical();
    assert!(apply(&mut vm, &state, preview(1, "a\nb\nc\nx \ny ", &[7])));
    let mut first = TerminalBatch::full(2, "", 9, 0);
    first.base = 1;
    first.grids[0].edits[0].bytes = 0..2;
    first.grids[0].keep_styles = 2..11;
    assert!(apply(&mut vm, &state, first));
    let mut second = preview(3, "", &[6]);
    second.base = 2;
    second.grids[0].edits[0].bytes = 0..2;
    second.grids[0].keep_styles = 2..7;
    second.grids[0].cursor_byte = 7;
    assert!(apply(&mut vm, &state, second));
    vm.eval_source("(romacs--term-follow terminal-id nil) (set-window-start (selected-window) 3)").unwrap();
    assert_eq!(visible(&mut vm), [(1, 101), (4, 103)]);
}

#[test]
fn editing_before_an_image_hides_it_until_a_full_refresh() {
    let (mut vm, state, _) = graphical();
    assert!(apply(&mut vm, &state, preview(1, "a ", &[1])));
    assert_eq!(visible(&mut vm), [(1, 101)]);
    vm.eval_source("(let ((inhibit-read-only t)) (goto-char 1) (insert \"λ\"))").unwrap();
    let snapshot = vm.frame_snapshot(800, 600).unwrap();
    assert!(snapshot.windows[0].snapshot.images.is_empty());
    romacs_layout::layout_frame(&snapshot, 1).unwrap();
    assert!(apply(&mut vm, &state, preview(2, "a ", &[1])));
    assert_eq!(visible(&mut vm), [(1, 102)]);
}

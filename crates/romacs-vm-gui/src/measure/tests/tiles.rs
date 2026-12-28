//! Check the publication itself as well as what gets painted. A cached
//! run must react to a fold in an off-screen tile and edits before it.
use super::{Hosted, hosted_with};

fn page(count: usize) -> Hosted {
    let mut h = hosted_with(Some((1212, 680)));
    h.eval(&format!(r#"(progn
      (delete-other-windows)
      (erase-buffer)
      (setq word-wrap t truncate-lines nil line-move-visual t)
      (insert "Weather station\n")
      (let ((beg (point)))
        (dotimes (n {count})
          (insert (format "Cloud %03d" n) (propertize " " 'romacs-tile-break t) "Rain later\n"))
        (put-text-property beg (point) 'romacs-tiles '(:min 18 :gap 9 :rows 2 :pad (6 . 5))))
      (insert "Forecast ends\n")
      (goto-char 1) (set-window-start nil 1))"#));
    h
}

fn columns(h: &mut Hosted) -> u16 {
    h.paint();
    let frame = h.vm.frame_snapshot(h.width, h.height).unwrap();
    frame.windows[0].snapshot.strips.first().map_or(0, |row| row.shape.columns)
}

#[test]
fn an_offscreen_fold_suspends_the_run_until_redisplay_can_show_it_all() {
    let mut h = page(80);
    let count = columns(&mut h);
    assert!(count > 1);
    let original = h.eval("(buffer-string)");
    h.eval(r#"(save-excursion (goto-char (point-max)) (search-backward "Cloud 078")
        (setq fold (make-overlay (point) (line-beginning-position 2)))
        (overlay-put fold 'invisible t))"#);
    assert_eq!(columns(&mut h), 0);
    h.eval("(delete-overlay fold)");
    assert_eq!(columns(&mut h), count);
    assert_eq!(h.eval("(buffer-string)"), original);
    h.eval("(put-text-property 17 (- (point-max) 14) 'romacs-tiles '(:min 18 :rows 300))");
    assert_eq!(columns(&mut h), 0);
}

/// Bare ASCII with no block, face, prefix, break, or substitution that
/// could disqualify direct queries for some other reason.
fn letter_rows(truncated: bool) {
    let mut h = hosted_with(Some((558, 460)));
    h.eval(r#"(progn (delete-other-windows) (erase-buffer)
        (setq truncate-lines nil truncate-partial-width-windows nil ctl-arrow t)
        (dotimes (_ 32) (insert "abc\n"))
        (put-text-property 1 (point-max) 'romacs-tiles '(:min 10 :gap 5))
        (goto-char 1))"#);
    // Force the converted path independently of the direct-view guard.
    if truncated { h.eval("(setq truncate-lines t ctl-arrow nil)"); }
    let stride = columns(&mut h);
    assert!(stride > 1);
    assert_eq!(h.eval("(vertical-motion 1)"), "1");
    assert_eq!(h.eval("(point)"), (1 + 4 * stride).to_string());
    assert_eq!(h.eval("(vertical-motion -1)"), "-1");
    assert_eq!(h.eval("(point)"), "1");
}

#[test]
fn plain_letters_move_by_strip() { letter_rows(false); }

#[test]
fn truncated_letters_move_by_strip() { letter_rows(true); }

/// A second-column, second-band hit uses both coordinates. Selecting
/// across the separator must change only ink, even after reflow.
#[test]
fn hit_the_painted_cursor_after_a_resize_and_selection() {
    let mut h = page(80);
    let cell = h.eval("(frame-char-width)").parse().unwrap();
    let line = h.eval("(frame-char-height)").parse().unwrap();
    for width in [1212, 558, 284] {
        h.width = width;
        h.vm.set_frame_geometry(width, h.height, line, cell).unwrap();
        h.eval(r#"(progn (setq mark-active nil) (goto-char 1)
            (search-forward "Cloud 001") (forward-char 3))"#);
        let before = h.paint();
        let (x, y, ..) = before.cursor.unwrap();
        let (x, y) = (super::px::truncate(x) + 1, super::px::truncate(y) + 2);
        let form = format!("(= (point) (posn-point (posn-at-x-y {x} {y})))");
        assert_eq!(h.eval(&form), "t", "cursor at {x},{y} in {width}");
        h.eval("(progn (set-mark (line-beginning-position)) (setq transient-mark-mode t mark-active t))");
        let selected = h.paint();
        assert_eq!(selected.cursor, before.cursor);
        assert_eq!(selected.glyphs, before.glyphs);
        assert_eq!(h.eval(&form), "t");
    }
}

/// A Greek word exercises the wrapped non-ASCII query path. The title
/// runs beyond the ellipsis but its source end is still the target.
#[test]
fn tile_edges_and_motion_agree_on_cut_and_short_titles() {
    let mut h = hosted_with(Some((1212, 680)));
    h.eval(r#"(progn (delete-other-windows) (erase-buffer)
        (setq noninteractive nil truncate-lines nil truncate-partial-width-windows nil
              line-move-visual t goal-column nil last-command nil this-command 'next-line)
        (dotimes (n 24) (insert (cond ((= n 1) "Άνεμος") ((= n 0) (make-string 90 ?a)) (t "Wind")) "\n"))
        (put-text-property 1 (point-max) 'romacs-tiles '(:min 20 :gap 5))
        (goto-char 1))"#);
    let stride = columns(&mut h);
    assert!(stride >= 3);
    for column in [0, 1] {
        h.eval(&format!("(progn (goto-char 1) (forward-line {column}))"));
        let start = h.eval("(point)");
        h.eval("(romacs--line-move 1 nil)");
        h.paint();
        assert_eq!(h.eval("(line-number-at-pos)"), (stride + column + 1).to_string());
        h.eval("(romacs--line-move -1 nil)");
        h.paint();
        assert_eq!(h.eval("(point)"), start);
    }
    for index in [0, stride / 2, stride - 1] {
        h.eval(&format!("(progn (goto-char 1) (forward-line {index}) (forward-char 1))"));
        let start = h.eval("(line-beginning-position)");
        let end = h.eval("(line-end-position)");
        for command in ["move-end-of-line", "move-beginning-of-line", "end-of-visual-line", "beginning-of-visual-line"] {
            let goal = if command.contains("end") { &end } else { &start };
            for _ in 0..2 {
                h.eval(&format!("({command} 1)"));
                h.paint();
                assert_eq!(&h.eval("(point)"), goal, "tile {index}: {command}");
            }
        }
        h.eval("(let ((line-move-visual nil)) (romacs--line-move 1 nil))");
        assert_eq!(h.eval("(line-number-at-pos)"), (index + 2).to_string());
    }
}

/// A fifth slot fits only if we forget one of the enclosing boxes.
/// A selection over the first character must not hide their padding.
#[test]
fn count_slots_inside_the_enclosing_boxes_and_limit_before_motion() {
    let mut h = super::windowed();
    h.eval(r#"(progn (delete-other-windows) (erase-buffer)
        (dotimes (_ 48) (insert (make-string 24 ?a) "\n"))
        (put-text-property 1 (point-max) 'romacs-block
          '((romacs-block :pad (8 . 0)) (romacs-block :gap (8 . 0))
            (romacs-block :extent tile :face highlight)))
        (overlay-put (make-overlay 1 25) 'romacs-block
          '(romacs-block :extent tile :face region :motion selection))
        (goto-char 1))"#);
    let cell: u32 = h.eval("(frame-char-width)").parse().unwrap();
    let line = h.eval("(frame-char-height)").parse().unwrap();
    let body: u32 = h.eval("(window-body-width nil t)").parse().unwrap();
    h.width = h.width - body + 5 * 24 * cell + 4 * 6 + 20;
    h.vm.set_frame_geometry(h.width, h.height, line, cell).unwrap();
    for (cap, expected) in [("", 4), (":max 3", 3), (":max 4", 4), (":max 5", 4)] {
        h.eval(&format!("(put-text-property 1 (point-max) 'romacs-tiles '(:min 24 :gap 6 {cap}))"));
        assert_eq!(columns(&mut h), expected, "{cap}");
        assert_eq!(h.eval("(progn (goto-char 1) (vertical-motion 1) (line-number-at-pos))"), (expected + 1).to_string());
    }
}

/// A folded section before a run and a picture before the fold must
/// not spend the viewport budget on hidden lines or individual cards.
fn after_fold(picture: bool) {
    let mut h = page(80);
    h.vm.set_display_host(Some(Box::new(crate::fonts::Display::new().unwrap())));
    assert!(h.vm.open_display());
    h.eval(r#"(progn (setq buffer-invisibility-spec t) (goto-char 17)
        (let ((beg (point)))
          (dotimes (_ 17) (insert "Folded\n"))
          (remove-text-properties beg (point) '(romacs-tiles nil))
          (put-text-property beg (point) 'invisible t))
        (goto-char 1) (set-window-start nil 1))"#);
    if picture {
        h.eval(r#"(put-text-property 1 4 'display
          '(image :type svg :data "<svg xmlns='http://www.w3.org/2000/svg' width='24' height='80'><rect width='24' height='80'/></svg>"))"#);
    }
    let paint = h.paint();
    let body: u32 = h.eval("(window-body-height nil t)").parse().unwrap();
    let frame = h.vm.frame_snapshot(h.width, h.height).unwrap();
    let view = &frame.windows[0].snapshot;
    assert!(!view.strips.is_empty());
    assert_eq!(!view.images.is_empty(), picture);
    let last = paint.rows.last().unwrap();
    assert!(last.y + last.height >= super::px::of(body) && last.start < view.text.utf8.len(), "{body} {last:?}");
}

#[test]
fn tiles_fill_the_body_after_a_fold() { after_fold(false); }

#[test]
fn tiles_fill_the_body_after_a_picture_and_fold() { after_fold(true); }

#[test]
fn a_text_button_keeps_its_slot_until_it_is_hidden() {
    let mut h = page(80);
    let count = columns(&mut h);
    assert!(count > 1);
    h.eval(r#"(progn (require 'button) (goto-char 20)
        (insert-text-button "More" 'romacs-tiles (get-text-property (point) 'romacs-tiles))
        (goto-char 1))"#);
    assert_eq!(columns(&mut h), count);
    h.eval("(progn (put 'folded 'invisible t) (put-text-property 80 82 'category 'folded))");
    assert_eq!(columns(&mut h), 0);
    h.eval("(remove-text-properties 80 82 '(category nil))");
    assert_eq!(columns(&mut h), count);
    h.eval("(put-text-property 20 24 'invisible t)");
    assert_eq!(columns(&mut h), 0);
}

/// Altering a separator in just one card must not leave the window
/// snapping to strip boundaries while showing ordinary rows.
#[test]
fn separator_changes_have_one_layout_for_paint_and_motion() {
    let observed = [
        r#"(put-text-property 26 27 'display "")"#,
        r#"(overlay-put (make-overlay 41 45) 'before-string "extra\n")"#,
        "(put-text-property 16 17 'invisible t)",
        r#"(put-text-property 16 17 'display "-")"#,
        r#"(overlay-put (make-overlay 1 17) 'after-string "x\n")"#,
        r#"(put-text-property 18 19 'display '((raise 0.1) "a\nb"))"#,
        r#"(put-text-property 18 19 'display '(when t "a\nb"))"#,
        "(progn (setq buffer-display-table (make-char-table 'display-table nil)) (aset buffer-display-table 10 [36]))",
    ].map(|change| {
        let mut h = page(80);
        h.eval(change);
        h.eval("(progn (goto-char 38) (set-window-start nil 38))");
        let count = columns(&mut h);
        let start = h.eval("(window-start)");
        let step = "(progn (goto-char 38) (vertical-motion 1) (point))";
        let moved = h.eval(step);
        h.eval("(remove-text-properties 1 (point-max) '(romacs-tiles nil))");
        (count, start == "38", moved == h.eval(step))
    });
    assert_eq!(observed, [(0, true, true); 8]);
}

/// Same size, tick and window, different first tiled line.
#[test]
fn vertical_motion_in_a_second_buffer_uses_its_own_run() {
    let mut h = super::hosted();
    h.eval(r#"(progn
        (setq one (get-buffer-create "*One*") two (get-buffer-create "*Two*"))
        (switch-to-buffer one)
        (dolist (buf (list one two))
          (with-current-buffer buf
            (dotimes (_ 10) (insert "abc\n"))
            (put-text-property (if (eq buf one) 1 5) (point-max) 'romacs-tiles '(:min 4 :max 3))
            (goto-char 21))))"#);
    assert_eq!(h.eval("(with-current-buffer one (buffer-modified-tick))"), h.eval("(with-current-buffer two (buffer-modified-tick))"));
    assert_eq!(h.eval("(with-current-buffer one (vertical-motion 1) (point))"), "25");
    assert_eq!(h.eval("(with-current-buffer two (vertical-motion 1) (point))"), "29");
}

/// Keep ASCII and non-ASCII direct reads eligible except for the tile
/// property. Both a wrapped and a truncated window must use the strip.
fn greek(truncated: bool, numbers: bool) -> (Hosted, String, String) {
    let mut h = hosted_with(Some((558, 460)));
    h.eval(r#"(progn (delete-other-windows) (erase-buffer)
        (setq truncate-lines nil truncate-partial-width-windows nil ctl-arrow t nobreak-char-display nil glyphless-char-display nil)
        (dotimes (_ 64) (insert "Αέρας\n"))
        (put-text-property 1 (point-max) 'romacs-tiles '(:min 8 :max 5))
        (goto-char 1) (set-window-start nil 1))"#);
    if truncated { h.eval("(setq truncate-lines t)"); }
    if numbers { h.eval("(setq display-line-numbers t)"); }
    let stride = columns(&mut h);
    assert!(stride > 2);
    h.eval(&format!("(progn (forward-line {}) (forward-char 1))", 6 * stride + 1));
    let at = h.eval("(point)");
    let paint = h.paint();
    assert_eq!(h.eval("(window-start)"), "1");
    assert_eq!(h.eval("(pos-visible-in-window-p (point))"), "t");
    let (x, y, ..) = paint.cursor.unwrap();
    let here = format!("({} . {})", super::px::truncate(x), super::px::truncate(y));
    let pos = h.eval("(posn-x-y (posn-at-point))");
    assert_eq!(pos, here);
    h.eval("(vertical-motion 1)");
    assert_eq!(h.eval("(line-number-at-pos)"), (7 * stride + 1).to_string());
    (h, at, here)
}

#[test]
fn greek_wrapped_strip_position() { greek(false, false); }

#[test]
fn greek_truncated_strip_position() { greek(true, false); }

#[test]
fn greek_strip_position_beside_numbers() {
    let (mut h, at, here) = greek(false, true);
    let _ = super::scaling::count_view(&mut h.vm, h.engine.clone(), true);
    assert_eq!(h.eval(&format!("(posn-x-y (posn-at-point {at}))")), here);
}

/// An EOL annotation belongs to the last band, including in the last
/// column where the newline itself must remain the strip separator.
#[test]
fn tile_end_strings_stay_in_their_bands() {
    let mut h = page(80);
    let stride = columns(&mut h);
    assert!(stride > 1);
    let observed = [("after-string", 0), ("before-string", stride - 1)].map(|(key, index)| {
        h.eval(&format!(r#"(progn (remove-overlays) (goto-char 17) (forward-line {index})
            (overlay-put (make-overlay (point) (+ 9 (point))) 'after-string "!")
            (let ((end (line-end-position)))
              (overlay-put (make-overlay (if (eq '{key} 'before-string) end (point)) end)
                           '{key} " [tag]"))
            (goto-char 17))"#));
        h.paint();
        let frame = h.vm.frame_snapshot(h.width, h.height).unwrap();
        let view = &frame.windows[0].snapshot;
        let strip = &view.strips[0];
        let tile = &strip.shape.tiles[usize::from(index)];
        let band = |i: usize| &view.text.utf8[strip.start + tile[i].start..strip.start + tile[i].end];
        let line = h.eval("(progn (vertical-motion 1) (line-number-at-pos))");
        (band(0).ends_with('!'), band(1).to_owned(), line)
    });
    let expected = (true, "Rain later [tag]".to_owned(), (stride + 2).to_string());
    assert_eq!(observed, [expected.clone(), expected]);
}

#[test]
fn horizontal_scroll_keeps_the_first_tile_under_its_cursor() {
    let mut h = page(80);
    h.eval("(progn (setq truncate-lines t auto-hscroll-mode nil) (goto-char 18) (set-window-hscroll nil 10))");
    let (x, y, ..) = h.paint().cursor.unwrap();
    let (x, y) = (super::px::truncate(x), super::px::truncate(y));
    assert_eq!(h.eval("(window-hscroll)"), "10");
    let here = h.eval("(posn-x-y (posn-at-point))");
    let hit = h.eval(&format!("(posn-point (posn-at-x-y {x} {y}))"));
    assert_eq!((here, hit), (format!("({x} . {y})"), h.eval("(point)")));
}

fn laid_blocks(h: &mut Hosted) -> Vec<romacs_display_protocol::frame_glyphs::TextBlock> {
    h.paint();
    let snapshot = h.vm.frame_snapshot(h.width, h.height).unwrap();
    let (frame, _) = h.engine.borrow_mut().layout_frame(&std::rc::Rc::new(snapshot), 1, None).unwrap();
    frame.blocks.as_ref().clone()
}

/// Real Lisp `(romacs-block :extent tile ... :rule (FACE . SHARE))` paints a
/// lower-edge progress bar clipped inside each tile's rounded box, preserves
/// anonymous face plists for both hairlines and shares, and rejects malformed
/// rules without painting.
#[test]
fn tile_rule_progress_light_parses_shares_plists_and_rejects_malformed() {
    let mut h = hosted_with(Some((640, 320)));
    h.eval(r##"(progn
      (delete-other-windows) (erase-buffer)
      (defface tile-card '((t :background "#20242c" :foreground "#607080")) "")
      (defface tile-accent '((t :foreground "#40a0ff")) "")
      (setq word-wrap t truncate-lines nil)
      (insert (propertize "Card A\n" 'romacs-block '(romacs-block :id a :extent tile :face tile-card :radius 10 :rule (tile-accent . 0.42))))
      (insert (propertize "Card B\n" 'romacs-block '(romacs-block :id b :extent tile :face tile-card :edge t :radius 10 :rule ((:foreground "#ff0000") . 0.75))))
      (put-text-property 1 (point-max) 'romacs-tiles '(:min 16 :gap 12 :rows 1 :pad (8 . 6)))
      (goto-char 1) (set-window-start nil 1))"##);
    let blocks = laid_blocks(&mut h);
    let (cards, bars): (Vec<_>, Vec<_>) = blocks.into_iter().partition(|b| b.depth == 0);
    assert_eq!((cards.len(), bars.len()), (2, 2));
    for ((card, bar), (share, edged)) in cards.iter().zip(&bars).zip([(0.42_f32, false), (0.75, true)]) {
        assert!((bar.bounds.width - card.bounds.width * share).abs() < 0.05, "{bar:?} vs {card:?}");
        assert!((bar.bounds.y - (card.bounds.bottom() - 3.0)).abs() < 0.05);
        assert!((bar.bounds.height - 3.0).abs() < 0.05);
        assert_eq!(bar.within, Some(romacs_display_protocol::RoundBox { bounds: card.bounds, radius: card.radius, edge: edged }));
    }
    // Anonymous face plist without a share remains a hairline rule.
    h.eval(r##"(progn (erase-buffer)
      (insert (propertize "Row\n" 'romacs-block '(romacs-block :face tile-card :rule (:foreground "#ff0000")))))"##);
    let hairline = laid_blocks(&mut h);
    assert_eq!(hairline.len(), 2);
    assert!(hairline[1].bounds.height < 0.1 && (hairline[1].bounds.width - hairline[0].bounds.width).abs() < 0.05);
    // Malformed shares draw nothing.
    for bad in ["(tile-accent . 1.5)", "(tile-accent . -0.1)", "(tile-accent . \"bad\")", "(nil . 0.5)"] {
        h.eval(&format!(r#"(progn (erase-buffer)
          (insert (propertize "Bad\n" 'romacs-block '(romacs-block :face tile-card :rule {bad}))))"#));
        assert!(laid_blocks(&mut h).is_empty(), "malformed :rule {bad} must draw nothing");
    }
}

/// On the room pass (`enclosing_sides`, `shown: None`), a padded enclosing
/// block with a malformed `:rule` must keep no room, leaving tile capacity
/// equal to the unpadded control while a valid `:rule` shrinks it.
#[test]
fn malformed_rule_keeps_no_enclosing_room() {
    let mut h = super::windowed();
    h.eval(r##"(progn (delete-other-windows) (erase-buffer)
        (defface room-rule-accent '((t :foreground "#40a0ff")) "")
        (dotimes (_ 48) (insert (make-string 24 ?a) "\n"))
        (put-text-property 1 (point-max) 'romacs-tiles '(:min 24 :gap 6))
        (goto-char 1))"##);
    let cell: u32 = h.eval("(frame-char-width)").parse().unwrap();
    let line = h.eval("(frame-char-height)").parse().unwrap();
    let body: u32 = h.eval("(window-body-width nil t)").parse().unwrap();
    h.width = h.width - body + 5 * 24 * cell + 4 * 6 + 20;
    h.vm.set_frame_geometry(h.width, h.height, line, cell).unwrap();
    let bare = columns(&mut h);
    assert_eq!(bare, 5);
    h.eval("(put-text-property 1 (point-max) 'romacs-block '((romacs-block :pad (16 . 0) :rule (room-rule-accent . 0.5)) (romacs-block :extent tile :face highlight)))");
    assert_eq!(columns(&mut h), 4, "valid :rule keeps its enclosing :pad");
    for bad in ["(room-rule-accent . 1.5)", "(room-rule-accent . -0.1)", "(room-rule-accent . \"bad\")", "(nil . 0.5)"] {
        h.eval(&format!("(put-text-property 1 (point-max) 'romacs-block '((romacs-block :pad (16 . 0) :rule {bad}) (romacs-block :extent tile :face highlight)))"));
        assert_eq!(columns(&mut h), bare, "malformed :rule {bad} must keep no enclosing room");
    }
}

fn render_frame_pixels(h: &mut Hosted, presentation: u64) -> (Vec<romacs_display_protocol::frame_glyphs::TextBlock>, Vec<u8>) {
    h.paint();
    let snapshot = h.vm.frame_snapshot(h.width, h.height).unwrap();
    let (frame, _) = h.engine.borrow_mut().layout_frame(&std::rc::Rc::new(snapshot), presentation, None).unwrap();
    let blocks = frame.blocks.as_ref().clone();
    let mut renderer = romacs_renderer_wgpu::gpu_policy::test_gpu::renderer(h.width, h.height).expect("GPU renderer required");
    let mut atlas = romacs_renderer_wgpu::WgpuGlyphAtlas::new(renderer.device());
    atlas.set_current_frame_fonts(frame.font_bindings());
    let target = renderer.device().create_texture(&wgpu::TextureDescriptor {
        label: Some("tile fallback test"),
        size: wgpu::Extent3d { width: h.width, height: h.height, depth_or_array_layers: 1 },
        mip_level_count: 1,
        sample_count: 1,
        dimension: wgpu::TextureDimension::D2,
        format: wgpu::TextureFormat::Bgra8UnormSrgb,
        usage: wgpu::TextureUsages::RENDER_ATTACHMENT | wgpu::TextureUsages::COPY_SRC,
        view_formats: &[],
    });
    let view = target.create_view(&wgpu::TextureViewDescriptor::default());
    let romacs_display_protocol::SurfaceState::Drawable(surface) =
        romacs_display_protocol::SurfaceState::from_device_size(h.width, h.height, romacs_display_protocol::DeviceScale::new(1.0).unwrap()).unwrap()
    else {
        panic!("drawable surface");
    };
    let mapping = romacs_display_protocol::PresentMapping::top_left_clip(
        surface,
        romacs_display_protocol::PresentationExtent::new(
            frame.presentation_id,
            romacs_display_protocol::GeometrySize::<romacs_display_protocol::LogicalPixels>::from_px(super::px::of(h.width), super::px::of(h.height)).unwrap(),
        ),
    );
    renderer.render_frame_glyphs(&view, &frame, &mut atlas, mapping, false);
    let pixels = romacs_renderer_wgpu::gpu_policy::test_gpu::read_texture(
        renderer.device(),
        renderer.queue(),
        &target,
        std::time::Duration::from_secs(5),
    );
    (blocks, pixels)
}

fn pixel_span(start: f32, end: f32, limit: u32) -> std::ops::Range<u32> {
    let clamp = |v: f32| u32::try_from(super::px::truncate(v.clamp(0.0, super::px::of(limit)))).unwrap_or(0).min(limit);
    let from = clamp(start.floor());
    let to = clamp(end.ceil()).max(from);
    from..to
}

fn diff_pixels_in_rect(before: &[u8], after: &[u8], (width, height): (u32, u32), rect: romacs_display_protocol::Rect) -> usize {
    let xs = pixel_span(rect.x, rect.right(), width);
    let ys = pixel_span(rect.y, rect.bottom(), height);
    let mut changed = 0;
    for y in ys {
        for x in xs.clone() {
            let at = ((y * width + x) * 4) as usize;
            if before[at..at + 4] != after[at..at + 4] { changed += 1; }
        }
    }
    changed
}

fn pixels_distinct_from(pixels: &[u8], (width, height): (u32, u32), rect: romacs_display_protocol::Rect, avoid: &[[u8; 4]]) -> usize {
    let xs = pixel_span(rect.x, rect.right(), width);
    let ys = pixel_span(rect.y, rect.bottom(), height);
    let mut painted = 0;
    for y in ys {
        for x in xs.clone() {
            let at = ((y * width + x) * 4) as usize;
            let px: [u8; 4] = pixels[at..at + 4].try_into().unwrap();
            if !avoid.contains(&px) { painted += 1; }
        }
    }
    painted
}

fn pixel_at(pixels: &[u8], (width, height): (u32, u32), x: f32, y: f32) -> [u8; 4] {
    let px = pixel_span(x, x + 1.0, width).start.min(width - 1);
    let py = pixel_span(y, y + 1.0, height).start.min(height - 1);
    let at = ((py * width + px) * 4) as usize;
    pixels[at..at + 4].try_into().unwrap()
}

fn library_page_host() -> Hosted {
    let mut h = hosted_with(Some((1212, 680)));
    h.vm.set_display_host(Some(Box::new(crate::fonts::Display::new().unwrap())));
    assert!(h.vm.open_display());
    h.eval(r##"(progn
      (require 'romacs-page)
      (require 'whitespace)
      (delete-other-windows)
      (setq mode-line-format nil)
      (set-face-attribute 'default nil :background "#1a1d24" :foreground "#e0e4ec")
      (set-face-attribute 'romacs-ui-surface nil :background "#262b36" :foreground "#4a5368")
      (set-face-attribute 'romacs-ui-surface-selected nil :background "#354460" :foreground "#7aa2f7")
      (set-face-attribute 'romacs-ui-accent nil :foreground "#7aa2f7")
      (romacs-page-mode)
      (romacs-page-show
       (list (romacs-page-section 'continue "Continue" 'cards
               (list (romacs-page-item "c1" "Handbook of Maps" :note "Chapter 4" :progress 0.6)
                     (romacs-page-item "c2" "Atlas of Rivers" :note "Chapter 2" :progress 0.25)
                     (romacs-page-item "c3" "Coastal Charts" :note "Chapter 1")))
             (romacs-page-section 'subjects "Subjects" 'links
               (list (romacs-page-item "maps" "maps" :note "12")
                     (romacs-page-item "rivers" "rivers" :note "8")
                     (romacs-page-item "coasts" "coasts" :note "5"))))))"##);
    h
}

/// Blocker A1: when `whitespace-mode` activates a display table and suspends
/// tiling on a `romacs-page` buffer (`cursor-type nil`), `:extent tile` cards,
/// progress bars and selection must still paint visibly and move pixels inside
/// both old and new selection bounds, and disabling `whitespace-mode` must
/// restore multi-column tiled layout.
#[test]
fn whitespace_mode_preserves_tile_cards_and_selection_pixels() {
    let mut h = library_page_host();
    assert_eq!(h.eval("cursor-type"), "nil");
    let tiled_cols = columns(&mut h);
    assert!(tiled_cols > 1, "expected multi-column tiled layout before whitespace-mode, got {tiled_cols}");

    h.eval("(progn (whitespace-mode 1) (romacs-list-highlight))");
    assert_eq!(columns(&mut h), 0, "whitespace-mode display table must suspend tiling");
    let (card_blocks, card_pixels) = render_frame_pixels(&mut h, 10);
    let size = (h.width, h.height);
    let bg: [u8; 4] = card_pixels[0..4].try_into().unwrap();
    let card_boxes: Vec<_> = card_blocks.iter().filter(|b| b.depth == 1 && b.selected.is_none()).collect();
    let card_selected: Vec<_> = card_blocks.iter().filter(|b| b.selected.is_some()).collect();
    let card_rules: Vec<_> = card_blocks.iter().filter(|b| b.depth == romacs_display_protocol::TextBlock::RULE_DEPTH).collect();
    assert_eq!(card_boxes.len(), 3, "all 3 Continue card boxes must paint under whitespace-mode: {card_blocks:?}");
    assert_eq!(card_selected.len(), 1, "Continue card selection must paint under whitespace-mode: {card_blocks:?}");
    assert_eq!(card_rules.len(), 3, "progress bars for c1 (card + selection) and c2 must paint: {card_blocks:?}");
    let c2_box = card_boxes[1];
    let c2_rule = card_rules.iter().find(|r| r.bounds.y >= c2_box.bounds.y && r.bounds.bottom() <= c2_box.bounds.bottom() + 1.0).expect("c2 progress bar");
    // Sample a text-free interior slice on the right half of c2 to prove card fill itself painted.
    let fill_rect = romacs_display_protocol::Rect::new(
        c2_box.bounds.x + c2_box.bounds.width * 0.6, c2_box.bounds.y + 4.0, 60.0, (c2_box.bounds.height - 10.0).max(2.0),
    );
    let card_fill = pixel_at(&card_pixels, size, fill_rect.x + 10.0, fill_rect.y + 2.0);
    assert_ne!(card_fill, bg, "text-free card interior must differ from window background");
    assert!(pixels_distinct_from(&card_pixels, size, fill_rect, &[bg]) > 0, "unselected card c2 fill must paint visible pixels");
    // Sample the interior of the progress bar strictly above the 1px bottom card outline:
    // pixels must differ from bg, card fill, and card edge, and match the rule's accent fill (#7aa2f7 -> BGRA).
    let card_edge = pixel_at(&card_pixels, size, fill_rect.x + 10.0, c2_box.bounds.bottom() - 0.5);
    let rule_interior = romacs_display_protocol::Rect::new(
        c2_rule.bounds.x + 12.0, c2_rule.bounds.y, (c2_rule.bounds.width - 24.0).max(2.0), (c2_rule.bounds.height - 1.5).max(1.0),
    );
    let above_rule = pixel_at(&card_pixels, size, fill_rect.x + 10.0, c2_rule.bounds.y - 4.0);
    assert_eq!(above_rule, card_fill, "text-free region just above rule should hold card fill");
    assert!(pixels_distinct_from(&card_pixels, size, rule_interior, &[bg, card_fill, card_edge]) > 0,
            "c2 progress bar interior must differ from window bg, card fill, and card outline");
    let rule_px = pixel_at(&card_pixels, size, rule_interior.x + 8.0, rule_interior.y + 0.5);
    let expected_bgra = [0xf7u8, 0xa2, 0x7a, 0xff];
    assert!(rule_px.iter().zip(expected_bgra).all(|(&got, want)| got.abs_diff(want) <= 2),
            "c2 progress bar interior pixel {rule_px:?} must match accent fill {expected_bgra:?}");

    h.eval("(progn (romacs-page-next 3) (romacs-list-highlight))");
    assert_eq!(h.eval("(romacs-page-selected-name)"), "(subjects \"maps\")");
    let (link_blocks, link_pixels) = render_frame_pixels(&mut h, 11);
    let link_selected: Vec<_> = link_blocks.iter().filter(|b| b.selected.is_some()).collect();
    assert_eq!(link_selected.len(), 1, "Subject link selection must paint under whitespace-mode: {link_blocks:?}");
    assert_ne!(card_selected[0].bounds, link_selected[0].bounds, "selection box must move from Continue card to Subject link");
    assert!(diff_pixels_in_rect(&card_pixels, &link_pixels, size, card_selected[0].bounds) > 0, "deselected card bounds must change pixels");
    assert!(diff_pixels_in_rect(&card_pixels, &link_pixels, size, link_selected[0].bounds) > 0, "newly selected link bounds must change pixels");

    h.eval("(progn (whitespace-mode -1) (romacs-list-highlight))");
    assert_eq!(columns(&mut h), tiled_cols, "disabling whitespace-mode must restore tiled columns");
}

/// F1 + F3: replacing a tile separator newline with `" "` via `display` joins
/// two links onto one fallback row, where each link selection must occupy its
/// own non-overlapping horizontal run and change rendered pixels inside both
/// old and new bounds; and a square (`:radius 0`) selection overlay over a
/// rounded depth-0 tile card must clip `within` the card's rounded corners.
#[test]
fn separator_replaced_links_paint_distinct_selection_and_clip_square_selection() {
    let mut h = library_page_host();
    h.paint();
    let before_strips = h.vm.frame_snapshot(h.width, h.height).unwrap().windows[0].snapshot.strips.len();
    assert!(before_strips >= 2, "expected strips for both Continue cards and Subjects links, got {before_strips}");
    h.eval(r#"(progn
      (romacs-page-goto 'subjects "maps")
      (let ((inhibit-read-only t))
        (put-text-property (line-end-position) (1+ (line-end-position)) 'display " "))
      (romacs-list-highlight))"#);
    h.paint();
    let after_strips = h.vm.frame_snapshot(h.width, h.height).unwrap().windows[0].snapshot.strips.len();
    assert!(after_strips < before_strips, "replaced separator must suspend tiling for Subjects ({after_strips} < {before_strips})");
    assert_eq!(h.eval("(romacs-page-selected-name)"), "(subjects \"maps\")");
    let size = (h.width, h.height);
    let (maps_blocks, maps_pixels) = render_frame_pixels(&mut h, 20);
    let maps_sel = maps_blocks.iter().find(|b| b.selected.is_some()).expect("maps selection");

    h.eval("(progn (romacs-page-next 1) (romacs-list-highlight))");
    assert_eq!(h.eval("(romacs-page-selected-name)"), "(subjects \"rivers\")");
    let (rivers_blocks, rivers_pixels) = render_frame_pixels(&mut h, 21);
    let rivers_sel = rivers_blocks.iter().find(|b| b.selected.is_some()).expect("rivers selection");
    assert_ne!(maps_sel.bounds, rivers_sel.bounds, "shared-row links must have distinct selection bounds");
    assert!(maps_sel.bounds.right() <= rivers_sel.bounds.x + 1.0, "maps {maps_sel:?} must not overlap rivers {rivers_sel:?}");
    assert!(diff_pixels_in_rect(&maps_pixels, &rivers_pixels, size, maps_sel.bounds) > 0, "maps bounds must change pixels");
    assert!(diff_pixels_in_rect(&maps_pixels, &rivers_pixels, size, rivers_sel.bounds) > 0, "rivers bounds must change pixels");

    // F3 overlay publication path: equal-depth `:radius 0` selection overlay over a rounded tile card.
    h.eval(r#"(progn
      (romacs-page-mode -1)
      (let ((inhibit-read-only t)) (erase-buffer))
      (remove-overlays)
      (insert (propertize "Card title\n" 'romacs-block '(romacs-block :id c :extent tile :face romacs-ui-surface :edge t :radius 10)))
      (overlay-put (make-overlay 1 11) 'romacs-block '(romacs-block :id c :extent tile :face romacs-ui-surface-selected :radius 0 :motion selection))
      (goto-char 1))"#);
    let blocks = laid_blocks(&mut h);
    let card = blocks.iter().find(|b| b.selected.is_none()).expect("rounded tile card");
    let pick = blocks.iter().find(|b| b.selected.is_some()).expect("square selection overlay");
    assert_eq!(pick.within, Some(romacs_display_protocol::RoundBox { bounds: card.bounds, radius: card.radius, edge: true }));
}

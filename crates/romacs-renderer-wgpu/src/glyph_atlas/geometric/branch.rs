//! Kitty branch nodes. Each pair is a disk then a ring with the same arms.
//! See https://github.com/kovidgoyal/kitty/pull/7681.

use super::{Canvas, StrokeMetrics, box_drawing};
use romacs_display_protocol::{Color, px};

const ARMS: [char; 16] = [
    ' ', '╶', '╴', '─', '╷', '╵', '│', '┌', '┐', '└', '┘', '├', '┤', '┬', '┴', '┼',
];

pub(super) fn draw(cp: u32, canvas: &mut Canvas) {
    let pair = ((cp - 0xF5EE) / 2) as usize;
    if pair != 0 {
        box_drawing::draw(u32::from(ARMS[pair]), canvas);
    }
    let ring = cp & 1 != 0;
    let (w, h) = (canvas.width(), canvas.height());
    let metrics = StrokeMetrics::for_cell(w, h);
    let cx = metrics.vx_light.center_f32();
    let cy = metrics.hy_light.center_f32();
    let size = px::of(w.min(h));
    let radius = size * if ring { 0.39 } else { 0.30 };
    let hole = radius * 0.58;
    for y in 0..h {
        for x in 0..w {
            let d = (px::of(x) + 0.5 - cx).hypot(px::of(y) + 0.5 - cy);
            let coverage = (radius + 0.5 - d).clamp(0.0, 1.0);
            let pixel = &mut canvas.pixels[(y * w + x) as usize];
            *pixel = (*pixel).max(Color::channel(coverage));
            if ring {
                *pixel = (*pixel).min(Color::channel((d + 0.5 - hole).clamp(0.0, 1.0)));
            }
        }
    }
}

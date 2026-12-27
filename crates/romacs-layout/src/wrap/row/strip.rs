//! A strip occupies a single visual row. Measure each band across all
//! tiles before placing anything, so missing or short notes leave no steps.
use super::{Ask, Context, Lie, Mode, Op, Pointed, Restart, Row, Started, Standing, Walk, Walked};
use crate::line::{LineText, strip::Strip};
use crate::px;
use crate::wrap::stops::BandStops;
use romacs_display_protocol::display_rows::DisplayRow;
use romacs_layout_input::{Goal, PointPlace, Room, RowCoverage, Spacing, StripShape};
use std::ops::Range;
use std::rc::Rc;
use std::sync::Arc;

#[derive(Debug)]
pub(crate) struct Tile {
    pub(crate) bytes: Range<usize>,
    pub(crate) x: f32,
    pub(crate) width: f32,
    pub(crate) below: f32,
    pub(crate) rows: Vec<(f32, Arc<DisplayRow>)>,
}

impl Tile {
    pub(crate) fn bytes(&self) -> usize {
        size_of::<Self>() + size_of_val(self.rows.as_slice()) + self.rows.iter().map(|(_, row)| row.bytes()).sum::<usize>()
    }
}

struct Grid<'a> {
    shape: &'a StripShape,
    outer: &'a Context,
    cell: f32,
    mark: f32,
}

impl Grid<'_> {
    fn edge(&self, n: usize) -> f32 {
        let body = px::cells((self.outer.width - self.outer.x0).max(0.0));
        self.outer.x0 + px::count(n * (body + usize::from(self.shape.gap)) / usize::from(self.shape.columns))
    }

    fn tile(&self, n: usize, len: usize) -> Tile {
        let x = self.edge(n);
        let width = (self.edge(n + 1) - x - f32::from(self.shape.gap)).max(0.0);
        let end = self.shape.tiles.get(n + 1).map_or(len + 1, |next| next[0].start);
        Tile { bytes: self.shape.tiles[n][0].start..end, x, width, below: self.shape.below.into(), rows: vec![] }
    }

    fn context(&self, width: f32) -> Context {
        let pad = self.shape.pad.within((width - self.cell).max(0.0));
        let width = width - f32::from(pad.right);
        Context {
            x0: pad.left.into(), width, last_x: width, shift: 0.0, dollar: 0.0,
            glyphs_mark: false, special: '…', left_glyph: '…', mode: Mode::Truncate,
            rare: self.outer.rare.as_ref().and_then(|rare| crate::wrap::Rare::of(None, rare.ghosts.clone())),
            room: Room { spacing: self.outer.room.spacing, ..Room::default() }, ..self.outer.clone()
        }
    }
}

struct Bands {
    heights: Vec<f32>,
    point: Option<(usize, Pointed)>,
    tiles: Vec<Tile>,
    stops: Option<BandStops>,
}

impl Walk<'_> {
    pub(super) fn strip_row(&mut self, strip: &Strip, from: &Standing, restart: &Restart, ask: &Ask) -> Result<Walked, String> {
        let shape = &strip.shape;
        let grid = Grid { shape, outer: self.context, mark: self.advance(0, '…'), cell: self.default_metrics().2 };
        let mut pen = *from;
        if let Some(goal) = ask.goal {
            pen.state.at = self.tile_hit(strip, &grid, goal)?;
            return Ok(Walked::At(pen));
        }
        // A cursor probe needs the band heights but never publishes a
        // new copy of the strip's glyphs. Keep those on the cached row.
        let keep = ask.keep_stops || ask.ops.is_some();
        let mut bands = self.bands(strip, &grid, ask.point.or(ask.until), keep)?;
        let mut y = f32::from(shape.pad.top);
        for height in &mut bands.heights { y += std::mem::replace(height, y); }
        let point = bands.point.map(|(i, p)| Pointed { offset: p.offset + bands.heights[i], ..p });
        if let Some(at) = ask.until {
            pen.state.at = at;
            if let Some(p) = point { pen.x = p.place.line_x; }
            return Ok(Walked::At(pen));
        }
        for tile in &mut bands.tiles {
            for ((top, _), &offset) in tile.rows.iter_mut().zip(&bands.heights) { *top = offset; }
        }
        let (above, below) = self.context.free(true, true);
        let height = above + y + f32::from(shape.pad.bottom) + f32::from(shape.below) + below;
        let lie = Lie { tiles: bands.tiles.into(), boxes: Box::default(), spans: None };
        let row = Row {
            restart: *restart, end: self.line.len(), horizon: usize::MAX, min_height: f32::INFINITY,
            height, raw_height: height, settled: None, continued: false, truncated: false, mixed: false,
            pen: self.context.width, x0: self.context.x0, stops: bands.stops.map(|s| Rc::new(s.finish())), lie: Some(Rc::new(lie)), ops: None,
        };
        Ok(Walked::Row { row, next: None, point, started: Started::Row, unsettled: false })
    }

    fn bands(&mut self, strip: &Strip, grid: &Grid, point: Option<usize>, keep: bool) -> Result<Bands, String> {
        let mut heights = vec![self.default_metrics().1; usize::from(grid.shape.rows)];
        let mut result = None;
        let mut tiles = if keep { Vec::with_capacity(grid.shape.tiles.len()) } else { vec![] };
        let mut stops = (keep && strip.reordered()).then(BandStops::default);
        let mut lines = strip.lines.iter();
        for (n, ranges) in grid.shape.tiles.iter().enumerate() {
            let mut tile = grid.tile(n, self.line.len());
            let context = grid.context(tile.width);
            for (i, (range, line)) in ranges.iter().zip(&mut lines).enumerate() {
                let end = ranges.get(i + 1).map_or(tile.bytes.end, |next| next.start);
                let at = point.filter(|p| (range.start..end).contains(p)).map(|p| p.min(range.end) - range.start);
                let mut ops = vec![];
                let ask = Ask { point: at, keep_stops: stops.is_some(), ops: keep.then_some(&mut ops), ..Ask::default() };
                let mut measured = self.band(line, &context, grid.mark, ask)?;
                // Only mixed baselines and images need glyphs to settle
                // the height of a band during a position query.
                if matches!(measured, Walked::Row { unsettled: true, .. }) {
                    let ask = Ask { point: at, ops: Some(&mut ops), ..Ask::default() };
                    measured = self.band(line, &context, grid.mark, ask)?;
                }
                let Walked::Row { row, point: cursor, .. } = measured else { unreachable!() };
                if let Some(stops) = &mut stops { stops.append(range.start, &line.text, row.stops.as_deref())?; }
                heights[i] = heights[i].max(row.height);
                if let Some(mut cursor) = cursor {
                    (cursor.offset, cursor.rect.2) = cursor.cursor(&row, &context);
                    let eol = point == Some(self.line.len());
                    result = Some((i, tile.position(cursor, grid.outer, range.start, eol)));
                }
                if keep {
                    move_bytes(&mut ops, range.start);
                    tile.rows.push((0.0, Arc::new(crate::frozen::freeze(&ops, self.line, 0).lasting())));
                }
            }
            if keep { tiles.push(tile); }
        }
        Ok(Bands { heights, point: result, tiles, stops })
    }

    /// Try the full width first. Only a band that overflows has to
    /// give up space to the ellipsis. Use that same limit for clicks.
    fn band(&mut self, line: &LineText, context: &Context, mark: f32, mut ask: Ask) -> Result<Walked, String> {
        let start = first(line);
        let mut walk = Walk { line, context, faces: self.faces, fonts: self.fonts.reborrow() };
        let from = walk.standing(&start, false);
        // Before the last column a hit cannot depend on the marker.
        if let Some(Goal::Window(x)) = ask.goal && x < context.width - mark {
            return walk.row(&from, &start, ask);
        }
        let trial = Ask { point: ask.point, keep_stops: ask.keep_stops, ops: ask.ops.as_deref_mut(), ..Ask::default() };
        let result = walk.row(&from, &start, trial)?;
        if !matches!(&result, Walked::Row { row, .. } if row.truncated) {
            return if ask.goal.is_some() { walk.row(&from, &start, ask) } else { Ok(result) };
        }
        if let Some(ops) = &mut ask.ops { ops.clear(); }
        let marked = Context { last_x: context.width - mark, glyphs_mark: true, ..context.clone() };
        Walk { context: &marked, ..walk }.row(&from, &start, ask)
    }

    fn tile_hit(&mut self, strip: &Strip, grid: &Grid, goal: Goal) -> Result<usize, String> {
        let (x, y) = match goal {
            Goal::At(x, y) => (x, Some(y - self.context.free(true, true).0 - f32::from(grid.shape.pad.top))),
            Goal::Window(x) => (x, None),
            Goal::Text(x) => (grid.outer.x0 + x, None),
        };
        let tiles = &grid.shape.tiles;
        let n = (1..tiles.len()).take_while(|&n| grid.edge(n) <= x).count();
        let tile = grid.tile(n, self.line.len());
        let mut band = 0;
        if let Some(mut y) = y && tiles[n].len() > 1 {
            for height in self.bands(strip, grid, None, false)?.heights {
                if y < height || band + 1 == tiles[n].len() { break; }
                y -= height;
                band += 1;
            }
        }
        let line = &strip.lines[tiles[..n].iter().map(Vec::len).sum::<usize>() + band];
        let context = grid.context(tile.width);
        let ask = Ask { goal: Some(Goal::Window(x - tile.x)), ..Ask::default() };
        let hit = match self.band(line, &context, grid.mark, ask)? {
            Walked::At(pen) => pen.state.at,
            Walked::Row { .. } => line.len(),
        };
        Ok(tiles[n][band].start + hit)
    }
}

fn first(line: &LineText) -> Restart {
    let (ascent, height, ..) = line.faces[0].metrics;
    Restart::start((ascent, height))
}

impl Tile {
    fn position(&self, mut p: Pointed, outer: &Context, start: usize, at_eol: bool) -> Pointed {
        // A full line leaves only the edge for its end cursor.
        let room = if p.cell.is_none() { (self.width - p.rect.0).max(1.0) } else { self.width };
        p.rect.1 = p.rect.1.min(room).min(self.width);
        let x = self.x + p.rect.0.clamp(0.0, self.width - p.rect.1);
        p.rect.0 = x;
        p.room = Spacing::default();
        p.place = PointPlace {
            x, line_x: x, left: outer.x0, right: outer.room.sides.right.into(), coverage: RowCoverage::Sides,
            truncated_left: false, truncated_right: false, rtl_width: None, at_eol,
        };
        if let Some(cell) = &mut p.cell {
            cell.x += self.x;
            cell.byte = cell.byte.and_then(|b| b.checked_add(u32::try_from(start).ok()?));
        }
        p
    }
}

fn move_bytes(ops: &mut [Op], by: usize) {
    for op in ops {
        if let Op::Char { byte, .. } | Op::Composed { byte, .. } | Op::Shaped { byte, .. } = op {
            *byte = byte.and_then(|b| b.checked_add(u32::try_from(by).ok()?));
        }
    }
}

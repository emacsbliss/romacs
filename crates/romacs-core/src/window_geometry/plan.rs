//! Planning a window tree's rectangles: what it needs at least, and each
//! window's share of a new size.
use super::{CellSize, Rect, SplitAxis};

/// Plain snapshot of a window node for proportional geometry planning.
#[derive(Clone, Debug, PartialEq)]
pub struct PlanNode {
    pub index: usize,
    pub width: u32,
    pub height: u32,
    pub axis: SplitAxis,
    pub normal_lines: Option<f64>,
    pub children: Vec<PlanNode>,
}

/// Placed rectangle produced by [`plan_subtree_geometry`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PlacedRect {
    pub index: usize,
    pub rect: Rect,
}

/// Failure when planning a window subtree into a target rectangle.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PlanError {
    BelowSafeMinimum,
}

/// Cumulative normal sizes of a vertical combination's children, or all zeros
/// (last child takes all growth) when any child has no numeric normal size.
#[must_use]
pub fn growth_shares(children: &[PlanNode]) -> Vec<f64> {
    let normals: Option<Vec<f64>> = children.iter().map(|c| c.normal_lines).collect();
    match normals {
        Some(normals) => normals
            .iter()
            .scan(0.0, |sum, &n| {
                *sum += n;
                Some(*sum)
            })
            .collect(),
        None => vec![0.0; children.len()],
    }
}

/// The least extent along `axis` that keeps every window under `node` at its
/// safe minimum.
#[must_use]
pub fn least_extent(node: &PlanNode, axis: SplitAxis, cell: CellSize) -> u32 {
    let children = node.children.iter().map(|child| least_extent(child, axis, cell));
    let within = if node.axis == axis { children.fold(0, u32::saturating_add) } else { children.max().unwrap_or(0) };
    within.max(cell.min_window_extent(axis))
}

/// The extent a frame's windows take along one axis when its host gives it
/// WANTED: that where they fit, which takes LEAST, else what they were
/// `laid_out` at. The host then clips the frame, and the windows have their
/// sizes back once it grows. A layout below LEAST itself gives way to it.
#[must_use]
pub const fn fit_extent(wanted: u32, laid_out: u32, least: u32) -> u32 {
    if wanted >= least {
        wanted
    } else if laid_out >= least {
        laid_out
    } else {
        least
    }
}

/// A frame that shows, as a new character cell finds it: its host's size, the
/// one it is laid out at and the least it needs in that cell, each a width and
/// a height.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CellRoom {
    pub host: (u32, u32),
    pub laid_out: (u32, u32),
    pub least: (u32, u32),
}

impl CellRoom {
    const fn clipped(self) -> bool { self.host.0 < self.laid_out.0 || self.host.1 < self.laid_out.1 }
    const fn holds(self) -> bool { self.least.0 <= self.laid_out.0 && self.least.1 <= self.laid_out.1 }
}

/// Whether the frames that show, SHOWING, have room for a new character cell.
/// One its host clips has none to speak for, and decides only among its like.
#[must_use]
pub fn cell_fits(showing: &[CellRoom]) -> bool {
    let all_clipped = showing.iter().all(|frame| frame.clipped());
    showing.iter().filter(|frame| all_clipped || !frame.clipped()).all(|frame| frame.holds())
}

/// Plan `node`'s subtree inside `rect`, distributing vertical mini-window
/// growth `(now, wanted)` proportionally by children's `normal_lines`. A
/// child whose share is below its least takes that from its neighbours.
///
/// # Errors
///
/// Returns [`PlanError::BelowSafeMinimum`] when `rect` is smaller than the
/// subtree's [`least_extent`] along either axis.
#[expect(clippy::cast_possible_truncation, clippy::cast_sign_loss, reason = "window pixel coordinates fit within u32 after clamping to [edge, total]")]
pub fn plan_subtree_geometry(
    node: &PlanNode,
    rect: Rect,
    growth: (i64, i64),
    cell: CellSize,
    out: &mut Vec<PlacedRect>,
) -> Result<(), PlanError> {
    if [SplitAxis::Horizontal, SplitAxis::Vertical].iter().any(|&axis| rect.extent(axis) < least_extent(node, axis, cell)) {
        return Err(PlanError::BelowSafeMinimum);
    }
    out.push(PlacedRect { index: node.index, rect });
    if node.children.is_empty() {
        return Ok(());
    }
    let horizontal = node.axis.is_horizontal();
    let shares = if horizontal { Vec::new() } else { growth_shares(&node.children) };
    let total = i64::from(rect.extent(node.axis));
    let old_total = i64::from(if horizontal { node.width } else { node.height });
    let stable = if horizontal { (old_total, total) } else { (old_total - growth.0, total - growth.1) };
    let (mut old_edge, mut edge, mut accum) = (0i64, 0i64, (0i64, 0i64));
    let count = node.children.len();
    let mut after = i64::from(least_extent(node, node.axis, cell));
    for (i, child) in node.children.iter().enumerate() {
        old_edge += i64::from(if horizontal { child.width } else { child.height });
        let (child_growth, next) = if horizontal {
            let next = if i + 1 == count { total } else { old_edge * total / old_total.max(1) };
            (growth, next)
        } else {
            step_vertical_child(i, count, &shares, old_edge, total, stable, growth, &mut accum)
        };
        let least = i64::from(least_extent(child, node.axis, cell));
        after -= least;
        let next = next.clamp(edge + least, total - after);
        let size = (next - edge) as u32;
        let child_rect = if horizontal {
            Rect::new(rect.x + edge as u32, rect.y, size, rect.height)
        } else {
            Rect::new(rect.x, rect.y + edge as u32, rect.width, size)
        };
        plan_subtree_geometry(child, child_rect, child_growth, cell, out)?;
        edge = next;
    }
    Ok(())
}

#[expect(clippy::too_many_arguments, reason = "internal step helper carrying the vertical loop scalars")]
fn step_vertical_child(
    index: usize,
    count: usize,
    shares: &[f64],
    old_edge: i64,
    total: i64,
    (stable_old, stable_new): (i64, i64),
    growth: (i64, i64),
    accum: &mut (i64, i64),
) -> ((i64, i64), i64) {
    let upto = (
        share_at(index, count, shares, growth.0),
        share_at(index, count, shares, growth.1),
    );
    let stable_edge = old_edge - upto.0;
    let next = if index + 1 == count {
        total
    } else {
        stable_edge * stable_new / stable_old.max(1) + upto.1
    };
    let delta = (upto.0 - accum.0, upto.1 - accum.1);
    *accum = upto;
    (delta, next)
}

#[expect(clippy::cast_possible_truncation, reason = "mini-window growth in pixels fits safely in f64/i64")]
fn share_at(index: usize, count: usize, shares: &[f64], growth: i64) -> i64 {
    if index + 1 == count {
        growth
    } else {
        (shares[index] * growth as f64).round() as i64
    }
}

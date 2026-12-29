//! Rearranging the windows of a combination in one step. The whole new tree
//! is read, checked and placed before any window changes, and no leaf dies.
use romacs_core::window_geometry::{self, PlanNode, Rect, SplitAxis, recombine_normal_share};

use super::{Out, WindowKind, Windows, internal};
use crate::{Result, Value, Vm, data::{LispString, Object}, prim::Fault};

/// Why a layout is not taken.
enum Refused {
    /// Its windows are too small for it: nothing is wrong with the request.
    Unfit,
    Invalid(String),
}

impl<T: Into<String>> From<T> for Refused {
    fn from(message: T) -> Self { Self::Invalid(message.into()) }
}

type Planned<T> = std::result::Result<T, Refused>;

/// A combination as SPEC asks for it, with every child in its place.
struct Combination {
    axis: SplitAxis,
    limit: Value,
    rect: Rect,
    children: Vec<(Child, Rect)>,
}

enum Child {
    /// A leaf or a whole combination, moved as it is.
    Kept(Value),
    New(Combination),
}

impl Vm {
    /// Read SPEC and place it in RECT. ROOM is how many more nodes a layout
    /// can name, which ends the walk of a circular one.
    fn plan_combination(&self, spec: Value, rect: Rect, room: &mut usize) -> Planned<Combination> {
        let malformed = |_| "A layout is (AXIS LIMIT (WEIGHT . NODE) ...)";
        let (axis, tail) = self.cons_pair(spec).map_err(malformed)?;
        let (limit, mut entries) = self.cons_pair(tail).map_err(malformed)?;
        let axis = match self.symbol_name_of(axis).as_deref() {
            Some("horizontal") => SplitAxis::Horizontal,
            Some("vertical") => SplitAxis::Vertical,
            _ => return Err("A layout's axis is horizontal or vertical".into()),
        };
        let (mut weights, mut nodes) = (vec![], vec![]);
        while let Ok((child, tail)) = self.cons_pair(entries) {
            *room = room.checked_sub(1).ok_or("A layout names each window of its combination once")?;
            let (weight, node) = self.cons_pair(child).map_err(|_| "A layout's child is (WEIGHT . NODE)")?;
            let weight = weight.integer_value().and_then(|n| u32::try_from(n).ok()).filter(|&n| n > 0);
            weights.push(weight.ok_or("A layout's weight is a positive integer")?);
            nodes.push(node);
            entries = tail;
        }
        if entries != Value::NIL || nodes.len() < 2 {
            return Err("A layout's combination has two or more children".into());
        }
        let rects = self.divide(axis, rect, &weights)?;
        let children = nodes.into_iter().zip(rects).map(|(node, rect)| {
            let child = match self.window(node) {
                Ok(w) if w.dead() => return Err("A layout names live windows only".into()),
                Ok(_) => Child::Kept(node),
                Err(_) => Child::New(self.plan_combination(node, rect, room)?),
            };
            Ok((child, rect))
        }).collect::<Planned<_>>()?;
        Ok(Combination { axis, limit, rect, children })
    }

    /// RECT cut along AXIS in proportion to WEIGHTS.
    fn divide(&self, axis: SplitAxis, rect: Rect, weights: &[u32]) -> Planned<Vec<Rect>> {
        let node = |index, extent, children| PlanNode { index, width: extent, height: extent, axis, normal_lines: None, children };
        let total = weights.iter().try_fold(0u32, |sum, &weight| sum.checked_add(weight)).ok_or("A layout's weights are too large")?;
        let children = weights.iter().enumerate().map(|(i, &weight)| node(i + 1, weight, vec![])).collect();
        let mut placed = Vec::with_capacity(weights.len() + 1);
        window_geometry::plan_subtree_geometry(&node(0, total, children), rect, (0, 0), self.cell_size(), &mut placed)
            .map_err(|_| Refused::Unfit)?;
        Ok(placed[1..].iter().map(|place| place.rect).collect())
    }

    /// Where each window COMBINATION keeps goes, with those inside it.
    fn kept_geometry(&self, combination: &Combination, out: &mut Vec<(Value, Rect)>) -> Planned<()> {
        for (child, rect) in &combination.children {
            match child {
                Child::Kept(window) => self.plan_window_geometry(*window, *rect, (0, 0), self.cell_size(), out)
                    .map_err(|_| Refused::Unfit)?,
                Child::New(nested) => self.kept_geometry(nested, out)?,
            }
        }
        Ok(())
    }

    /// The combinations under ROOT that GEOMETRY does not keep.
    fn replaced_combinations(&self, root: Value, geometry: &[(Value, Rect)]) -> Result<Vec<Value>> {
        let mut replaced = vec![];
        let mut pending = self.window(root)?.children.clone();
        while let Some(v) = pending.pop() {
            if geometry.iter().any(|&(kept, _)| kept == v) { continue; }
            pending.extend(&self.window(v)?.children);
            replaced.push(v);
        }
        Ok(replaced)
    }

    /// Make V the combination PLAN describes, in FRAME.
    fn install_combination(&mut self, v: Value, frame: Value, plan: &Combination) -> Result<()> {
        let horizontal = plan.axis.is_horizontal();
        let mut children = Vec::with_capacity(plan.children.len());
        for (child, rect) in &plan.children {
            let c = match child {
                Child::Kept(window) => *window,
                Child::New(nested) => {
                    let c = self.allocate_window(Value::NIL)?;
                    self.install_combination(c, frame, nested)?;
                    self.window_mut(c)?.combination_limit = nested.limit;
                    c
                }
            };
            let share = recombine_normal_share(rect.extent(plan.axis), plan.rect.extent(plan.axis));
            let along = self.allocate_object(Object::Float(share));
            let across = self.allocate_object(Object::Float(1.0));
            let w = self.window_mut(c)?;
            w.parent = v;
            (w.normal_cols, w.normal_lines) = if horizontal { (along, across) } else { (across, along) };
            children.push(c);
        }
        let w = self.window_mut(v)?;
        w.frame = frame;
        w.kind = if horizontal { WindowKind::Horizontal } else { WindowKind::Vertical };
        w.children.clone_from(&children);
        w.set_rect(plan.rect);
        children.into_iter().try_for_each(|c| self.keep_nested(c))
    }

    /// A combination on its parent's axis would dissolve in a later delete:
    /// limit V if it is one.
    fn keep_nested(&mut self, v: Value) -> Result<()> {
        let w = self.window(v)?;
        if w.children.is_empty() || w.parent == Value::NIL || w.combination_limit != Value::NIL { return Ok(()); }
        if self.window(w.parent)?.horizontal() == w.horizontal() {
            self.window_mut(v)?.combination_limit = Value::TRUE;
        }
        Ok(())
    }

    fn rearrange_combination(&mut self, root: Value, spec: Value) -> Planned<()> {
        let mut leaves = vec![];
        self.window_leaves(root, &mut leaves)?;
        let (rect, frame) = { let w = self.window(root)?; (w.rect(), w.frame) };
        if self.window(root)?.children.is_empty() { return Err("Only a combination of windows can be rearranged".into()); }
        let plan = self.plan_combination(spec, rect, &mut (2 * leaves.len()))?;
        let mut geometry = vec![];
        self.kept_geometry(&plan, &mut geometry)?;
        let named = geometry.iter().filter(|&&(v, _)| self.window(v).is_ok_and(super::Window::live)).count();
        if named != leaves.len() || !leaves.iter().all(|leaf| geometry.iter().any(|(v, _)| v == leaf)) {
            return Err("A layout names each window of its combination once".into());
        }
        // Everything is checked: from here on nothing fails.
        let replaced = self.replaced_combinations(root, &geometry)?;
        self.install_combination(root, frame, &plan)?;
        self.keep_nested(root)?;
        self.apply_window_geometry(geometry)?;
        for v in replaced {
            self.window_mut(v)?.children = vec![];
            self.retire_window(v)?;
        }
        self.display_state.version += 1;
        Ok(())
    }
}

impl Windows<'_> {
    /// Give combination ROOT the layout SPEC, in ROOT's own rectangle. ROOT
    /// and its leaves stay the windows they are. Only the combinations
    /// between them that SPEC spells out anew are replaced.
    pub(crate) fn rearrange_window_tree(&mut self, root: Value, spec: Value) -> Out {
        let root = self.valid(root)?;
        self.vm.rearrange_combination(root, spec).map_err(|refused| match refused {
            Refused::Unfit => {
                let message = LispString::new("The windows do not fit in that layout");
                let message = self.vm.allocate_object(Object::String(Box::new(message)));
                Fault::Signal(self.vm.intern("user-error"), self.vm.list_value(&[message]))
            }
            Refused::Invalid(message) => internal(message),
        })?;
        Ok(Value::NIL)
    }
}

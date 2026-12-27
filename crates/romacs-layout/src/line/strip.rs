//! Inner rows have their own paragraph and shaping, but use the outer
//! line's palette. The cache owns them for the life of the strip.
use super::{Arc, Direction, LineText, OnceCell, Range, Run, StripShape};
use romacs_layout_input::{InlineImage, Stretch};

#[derive(Debug)]
pub(crate) struct Strip {
    pub(crate) shape: Arc<StripShape>,
    pub(crate) lines: Box<[LineText]>,
}

impl Strip {
    pub(crate) fn reordered(&self) -> bool {
        self.lines.iter().any(|line| line.levels.is_some())
    }

    pub(super) fn bytes(&self) -> usize {
        size_of::<Self>() + size_of::<StripShape>() + size_of_val(self.shape.tiles.as_slice())
            + self.lines.len() * size_of::<Range<usize>>() + self.lines.iter().map(LineText::bytes).sum::<usize>()
    }
}

impl LineText {
    pub(super) fn split(&self, shape: &Arc<StripShape>) -> Result<Box<Strip>, String> {
        if !shape.fits(&self.text) { return Err("invalid tile boundaries".into()); }
        let lines = shape.tiles.iter().flatten().map(|row| self.inner(row)).collect::<Result<_, _>>()?;
        Ok(Box::new(Strip { shape: shape.clone(), lines }))
    }

    fn inner(&self, range: &Range<usize>) -> Result<Self, String> {
        romacs_layout_input::cancel::check()?;
        let text = &self.text[range.clone()];
        let direction = match self.direction {
            Direction::Disabled => Direction::Disabled,
            Direction::Resolve { inhibit_bpa, .. } => Direction::Resolve { inhibit_bpa, base: None },
        };
        let local = |byte: usize| range.contains(&byte).then(|| byte - range.start);
        let clip = |span: &Range<usize>| {
            let from = range.start.max(span.start);
            let to = range.end.min(span.end);
            (from < to).then(|| from - range.start..to - range.start)
        };
        let objects: Box<[_]> = self.objects.iter().filter_map(clip).collect();
        let runs = self.runs.iter().filter_map(|run| {
            let Range { start, end } = clip(&(run.start..run.end))?;
            Some(Run { start, end, slot: run.slot })
        }).collect();
        Ok(Self {
            extent: text.len(), text: text.into(), levels: direction.levels(text, &objects)?, direction, objects, runs,
            shaped: OnceCell::new(), faces: self.faces.clone(), boxed: self.boxed, ghostly: false, simple: false,
            raw: self.raw.iter().copied().filter_map(local).collect(), flips: self.flips.iter().copied().filter_map(local).collect(),
            images: self.images.iter().filter_map(|image| Some(InlineImage { byte: local(image.byte)?, ..*image })).collect(),
            stretches: self.stretches.iter().filter_map(|space| Some(Stretch { byte: local(space.byte)?, ..*space })).collect(),
            strip: None, extend: None, newline: None, prefixes: Box::default(), shows: Box::default(), films: Box::default(),
        })
    }
}

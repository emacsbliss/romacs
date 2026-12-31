//! The pixels one terminal keeps: which are named, which are shown, and the
//! one count of their bytes.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::sync::{Arc, Weak};

use romacs_vm::{TerminalImageKey, TerminalRaster};

use super::decode::Image;
use super::geometry::Fit;
use super::kitty::{MAX_IMAGES, MAX_TERMINAL_IMAGE_BYTES};

/// What a canvas was drawn from, to find it again while it is shown.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(super) struct Origin {
    pub original: u64,
    pub source: [u32; 4],
    pub fit: Fit,
}

#[derive(Debug)]
struct Kept {
    pixels: Arc<TerminalRaster>,
    opaque: bool,
    /// The id a program can place it by, or zero.
    image: u32,
    /// Placements on both screens, and one placing it now.
    holds: usize,
    origin: Option<Origin>,
}

/// A raster stays while it has a name or a hold.
#[derive(Debug, Default)]
pub(super) struct Rasters {
    kept: BTreeMap<u64, Kept>,
    names: HashMap<u32, u64>,
    canvases: HashMap<Origin, u64>,
    /// Named and not shown: the first to go, oldest first.
    spare: BTreeSet<u64>,
    bytes: usize,
    /// Dropped rasters a writer still holds.
    writing: Vec<(Weak<TerminalRaster>, usize)>,
    /// Their bytes, all of them until the next look.
    written: usize,
    last: u64,
}

impl Rasters {
    pub(super) fn get(&self, key: TerminalImageKey) -> Option<(&Arc<TerminalRaster>, bool)> {
        self.kept.get(&key.0).map(|kept| (&kept.pixels, kept.opaque))
    }

    pub(super) fn named(&self, image: u32) -> Option<TerminalImageKey> {
        self.names.get(&image).copied().map(TerminalImageKey)
    }

    pub(super) fn canvas(&self, origin: &Origin) -> Option<TerminalImageKey> {
        self.canvases.get(origin).copied().map(TerminalImageKey)
    }

    /// Keep PIXELS under the id IMAGE. With zero, a placement has to hold them.
    pub(super) fn add(&mut self, pixels: Image, image: u32) -> TerminalImageKey {
        self.last += 1;
        let key = TerminalImageKey(self.last);
        let Image { width, height, rgba, opaque } = pixels;
        self.bytes += rgba.len();
        if image != 0 {
            self.names.insert(image, key.0);
            self.spare.insert(key.0);
        }
        let pixels = Arc::new(TerminalRaster { key, width, height, rgba });
        self.kept.insert(key.0, Kept { pixels, opaque, image, holds: 0, origin: None });
        key
    }

    pub(super) fn drawn_from(&mut self, key: TerminalImageKey, origin: Origin) {
        if let Some(kept) = self.kept.get_mut(&key.0) {
            kept.origin = Some(origin);
            self.canvases.insert(origin, key.0);
        }
    }

    pub(super) fn hold(&mut self, key: TerminalImageKey) {
        if let Some(kept) = self.kept.get_mut(&key.0) {
            kept.holds += 1;
            self.spare.remove(&key.0);
        }
    }

    pub(super) fn release(&mut self, key: TerminalImageKey) {
        let Some(kept) = self.kept.get_mut(&key.0) else { return };
        kept.holds -= 1;
        self.settle(key.0);
    }

    /// Forget the id IMAGE. Placements that show its raster keep it.
    pub(super) fn unname(&mut self, image: u32) {
        let Some(key) = self.names.remove(&image) else { return };
        if let Some(kept) = self.kept.get_mut(&key) {
            kept.image = 0;
            self.settle(key);
        }
    }

    fn settle(&mut self, key: u64) {
        let Some(kept) = self.kept.get(&key).filter(|kept| kept.holds == 0) else { return };
        if kept.image == 0 {
            self.discard(key);
        } else {
            self.spare.insert(key);
        }
    }

    fn discard(&mut self, key: u64) {
        self.spare.remove(&key);
        let Some(kept) = self.kept.remove(&key) else { return };
        if let Some(origin) = kept.origin {
            self.canvases.remove(&origin);
        }
        let bytes = kept.pixels.rgba.len();
        self.bytes -= bytes;
        if Arc::strong_count(&kept.pixels) > 1 {
            self.writing.push((Arc::downgrade(&kept.pixels), bytes));
            self.written += bytes;
        }
    }

    /// Bytes and rasters in memory, with those only a writer still holds, or
    /// did at the last look.
    pub(super) fn used(&self) -> (usize, usize) {
        (self.bytes + self.written, self.kept.len() + self.writing.len())
    }

    /// See which dropped rasters a writer still holds. There may be thousands,
    /// so this is only for when there seems to be no room.
    pub(super) fn look_at_writers(&mut self) {
        self.writing.retain(|(weak, _)| weak.strong_count() > 0);
        self.written = self.writing.iter().map(|(_, bytes)| bytes).sum();
    }

    /// Whether they are over QUARTERS of their limits.
    pub(super) fn over(&self, quarters: usize) -> bool {
        let used = self.used();
        used.0 > MAX_TERMINAL_IMAGE_BYTES / 4 * quarters || used.1 > MAX_IMAGES / 4 * quarters
    }

    /// Whether COUNT more rasters of BYTES together could fit once everything
    /// but PINNED is gone.
    pub(super) fn could_fit(&mut self, bytes: usize, count: usize, pinned: &[TerminalImageKey]) -> bool {
        if fits(self.used(), bytes, count) {
            return true;
        }
        self.look_at_writers();
        let pinned_bytes = pinned.iter().filter_map(|key| self.get(*key)).map(|(pixels, _)| pixels.rgba.len());
        let least = pinned_bytes.fold((self.written, self.writing.len()), |used, bytes| (used.0 + bytes, used.1 + 1));
        if !fits(least, bytes, count) {
            return false;
        }
        let used = self.used();
        let going = self.kept.iter().filter(|(key, _)| !pinned.contains(&TerminalImageKey(**key)));
        fit_without(used, going.map(|(_, kept)| kept), bytes, count)
    }

    /// Make room for a raster of BYTES by dropping what nothing shows, oldest
    /// first. If all of that is not enough, drop nothing and return false.
    pub(super) fn spare_room(&mut self, bytes: usize) -> bool {
        if fits(self.used(), bytes, 1) {
            return true;
        }
        self.look_at_writers();
        let fits_then = fit_without(self.used(), self.spare.iter().filter_map(|key| self.kept.get(key)), bytes, 1);
        while fits_then && !fits(self.used(), bytes, 1) && self.drop_spare() {}
        fits_then
    }

    /// Drop the oldest raster nothing shows.
    pub(super) fn drop_spare(&mut self) -> bool {
        let Some(&key) = self.spare.first() else { return false };
        let image = self.kept.get(&key).map_or(0, |kept| kept.image);
        self.names.remove(&image);
        self.discard(key);
        true
    }
}

/// Whether it fits once enough of GOING is gone.
fn fit_without<'a>(used: (usize, usize), going: impl Iterator<Item = &'a Kept>, bytes: usize, count: usize) -> bool {
    // What a writer holds stays in memory when it is dropped here.
    let mut going = going.filter(|kept| Arc::strong_count(&kept.pixels) == 1);
    let least = going.try_fold(used, |left, kept| {
        let less = (left.0 - kept.pixels.rgba.len(), left.1 - 1);
        (!fits(left, bytes, count)).then_some(less)
    });
    least.is_none_or(|left| fits(left, bytes, count))
}

fn fits(used: (usize, usize), bytes: usize, count: usize) -> bool {
    used.0 + bytes <= MAX_TERMINAL_IMAGE_BYTES && used.1 + count <= MAX_IMAGES
}

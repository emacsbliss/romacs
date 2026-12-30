//! The pixels one terminal keeps, by the name its programs gave them.

use std::collections::HashMap;
use std::sync::{Arc, Weak};

use romacs_vm::{TerminalImageKey, TerminalRaster};

use super::kitty::{LIMIT, MAX_IMAGES, MAX_TERMINAL_IMAGE_BYTES, Result};

#[derive(Debug, Default)]
pub(super) struct Rasters {
    named: HashMap<u32, Arc<TerminalRaster>>,
    bytes: usize,
    writing: Vec<(Weak<TerminalRaster>, usize)>,
    serial: u64,
}

impl Rasters {
    pub(super) fn get(&self, id: u32) -> Option<&Arc<TerminalRaster>> {
        self.named.get(&id)
    }

    pub(super) fn key(&self, id: u32) -> TerminalImageKey {
        self.named[&id].key
    }

    pub(super) fn next_key(&mut self) -> Result<TerminalImageKey> {
        self.serial = self.serial.checked_add(1).ok_or(LIMIT)?;
        Ok(TerminalImageKey(self.serial))
    }

    pub(super) fn insert(&mut self, id: u32, raster: TerminalRaster) {
        self.bytes += raster.rgba.len();
        self.named.insert(id, Arc::new(raster));
    }

    /// Drop the image ID. Its bytes count until a writer lets go of them.
    pub(super) fn remove(&mut self, id: u32) -> bool {
        let Some(old) = self.named.remove(&id) else { return false };
        self.bytes -= old.rgba.len();
        if Arc::strong_count(&old) > 1 {
            self.writing.push((Arc::downgrade(&old), old.rgba.len()));
        }
        true
    }

    pub(super) fn accounted(&mut self) -> usize {
        self.writing.retain(|(weak, _)| weak.strong_count() > 0);
        let writing: usize = self.writing.iter().map(|(_, bytes)| bytes).sum();
        self.bytes + writing
    }

    /// The images to drop, oldest first and unplaced before placed, to have
    /// room for image ID with NEED bytes.
    pub(super) fn victims(&mut self, id: u32, need: usize, placed: impl Fn(u32) -> bool) -> Result<Vec<u32>> {
        let mut used = self.accounted();
        let limit = MAX_TERMINAL_IMAGE_BYTES.saturating_sub(need);
        let replacing = self.named.contains_key(&id);
        if used <= limit && (replacing || self.named.len() < MAX_IMAGES) {
            return Ok(Vec::new());
        }
        let mut victims: Vec<_> = self.named.iter().map(|(&id, r)| (placed(id), r.key.0, id)).collect();
        victims.sort_unstable();
        // A writer may still hold too much to fit this draft even after eviction.
        let last = victims
            .iter()
            .position(|&(_, _, victim)| {
                let raster = &self.named[&victim];
                if Arc::strong_count(raster) == 1 {
                    used -= raster.rgba.len();
                }
                used <= limit
            })
            .ok_or(LIMIT)?;
        Ok(victims[..=last].iter().map(|&(_, _, id)| id).collect())
    }
}

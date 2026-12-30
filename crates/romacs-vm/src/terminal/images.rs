//! What a terminal host and the VM exchange to show a program's images: the
//! pixels once, and for each covered cell which part of them it shows.

/// A terminal's size: its grid, and one cell in pixels.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub struct TerminalSize {
    pub columns: u16,
    pub rows: u16,
    pub cell_width: u16,
    pub cell_height: u16,
}

/// One transmitted image of a session. A program can send other pixels under
/// the same Kitty id: those get another key, so a key's pixels never change.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, romacs_snapshot::Snapshot)]
pub struct TerminalImageKey(pub u64);

/// An image's pixels, WIDTH * HEIGHT * 4 bytes of straight-alpha RGBA.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TerminalRaster {
    pub key: TerminalImageKey,
    pub width: u32,
    pub height: u32,
    pub rgba: Vec<u8>,
}

/// The cell whose placeholder space is at BYTE shows SOURCE (x, y, width and
/// height in image pixels, inside its raster) scaled to fill the cell.
#[derive(Clone, Copy, Debug, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub struct TerminalImageCell {
    pub byte: usize,
    pub key: TerminalImageKey,
    pub source: [u32; 4],
}

/// The images a batch brings and those no grid shows once it is applied. A
/// batch with base zero replaces every image the session had.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct TerminalImages {
    pub uploads: Vec<TerminalRaster>,
    pub retired: Vec<TerminalImageKey>,
}

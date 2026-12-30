//! Terminal helper process, Protocol v4/v5 wire framing, incremental row
//! projection, and the GUI session's `TerminalHost` implementation.

mod commands;
#[cfg_attr(not(test), expect(dead_code, reason = "the image store calls it when placements span cells"))]
mod decode;
#[cfg_attr(not(test), expect(dead_code, reason = "the image store calls it when placements span cells"))]
mod geometry;
mod images;
mod kitty;
#[cfg_attr(not(test), expect(dead_code, reason = "the image store calls it when text can show images"))]
mod placeholders;
#[cfg_attr(not(test), expect(dead_code, reason = "the image store calls it when placements span cells"))]
mod scale;
mod tap;
mod wire_images;
pub mod helper;
pub mod osc;
mod projection;
pub mod proto;
mod publication;
mod rows;
pub mod service;
mod sideband;
pub mod wire_sideband;

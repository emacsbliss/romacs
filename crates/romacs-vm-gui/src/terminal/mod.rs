//! Terminal helper process, Protocol v4/v5 wire framing, incremental row
//! projection, and the GUI session's `TerminalHost` implementation.

mod commands;
mod decode;
mod draft;
#[cfg_attr(not(test), expect(dead_code, reason = "placeholders will ask for a virtual placement"))]
mod geometry;
mod images;
mod kitty;
mod placements;
mod scale;
mod store;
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

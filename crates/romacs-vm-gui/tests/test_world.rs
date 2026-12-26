//! The `--loadup` sessions of this executable's tests, restored from a world
//! (`src/test_world.rs`, whose tests run here too: this executable builds
//! worlds of its own and restores them). A test of the boot itself takes
//! `startup::initialize_loadup` instead.
use romacs_vm::Vm;
use romacs_vm_gui::{fonts, loadup, startup};
#[path = "support/home.rs"]
mod test_home;
#[path = "../src/test_world.rs"]
mod shared;
pub(crate) use shared::{editor, session, session_with};

/// A session named NAME on the GUI's display, 1280x800 in 20x10 cells.
pub(crate) fn displayed(name: &str) -> Vm {
    session_with((1280, 800, 20, 10), name, |vm, _| {
        vm.set_display_host(Some(Box::new(fonts::Display::new().unwrap())));
    }).0
}

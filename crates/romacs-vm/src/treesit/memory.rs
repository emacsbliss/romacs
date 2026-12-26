//! What the runtime holds, counted for the thread that asked: a parse is
//! given up past a ceiling (`super::bound`), which no count of its steps
//! gives, as one step can allocate any amount. The runtime's allocator, which
//! `native` gives it, is Romacs' own with that count, so that what a freed
//! tree leaves goes back to the system: libc's keeps a hole of every size
//! between the blocks that live on. A grammar's scanner takes its blocks
//! from libc and frees them there; the runtime never sees one.

use std::cell::Cell;
use std::ffi::c_void;

use romacs_allocator::blocks;

thread_local! {
    /// The bytes the runtime took on this thread less those it freed here:
    /// only its change over a parse means anything, as a tree is freed
    /// wherever it is dropped.
    static HELD: Cell<isize> = const { Cell::new(0) };
}

/// The bytes the runtime holds, as this thread counts them.
pub(super) fn held() -> isize {
    HELD.with(Cell::get)
}

/// A block just made of WANTED bytes, counted; the process ends without
/// one, as it does under the runtime's own allocator.
fn made(at: *mut c_void, wanted: usize) -> *mut c_void {
    if at.is_null() && wanted > 0 {
        std::alloc::handle_alloc_error(std::alloc::Layout::array::<u8>(wanted).unwrap_or(std::alloc::Layout::new::<u8>()));
    }
    // SAFETY: AT is null or was just made.
    // UNSAFE(the block is known by its address alone)
    count(unsafe { blocks::size(at) }.cast_signed());
    at
}
/// BYTES more held.
fn count(bytes: isize) {
    HELD.with(|held| held.set(held.get() + bytes));
}

pub(super) extern "C" fn malloc(wanted: usize) -> *mut c_void {
    made(blocks::malloc(wanted), wanted)
}
pub(super) extern "C" fn calloc(count: usize, each: usize) -> *mut c_void {
    made(blocks::calloc(count, each), count.saturating_mul(each))
}
/// # Safety
/// AT is null or a live block of `malloc`, `calloc` or `realloc`.
// UNSAFE(the runtime calls it through a C pointer, with a block of its own)
pub(super) unsafe extern "C" fn realloc(at: *mut c_void, wanted: usize) -> *mut c_void {
    // SAFETY: the runtime passes null or a live block of `malloc`'s.
    // UNSAFE(the block is known by its address alone)
    let (before, at) = unsafe { (blocks::size(at), blocks::realloc(at, wanted)) };
    count(-before.cast_signed());
    made(at, wanted)
}
/// # Safety
/// AT is null or a live block of `malloc`, `calloc` or `realloc`.
// UNSAFE(the runtime calls it through a C pointer, with a block of its own)
pub(super) unsafe extern "C" fn free(at: *mut c_void) {
    // SAFETY: the runtime passes null or a live block of `malloc`'s.
    // UNSAFE(the block is known by its address alone)
    unsafe {
        count(-blocks::size(at).cast_signed());
        blocks::free(at);
    }
}

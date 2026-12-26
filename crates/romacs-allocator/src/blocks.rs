//! Blocks for C code that takes an allocator as four functions and frees by
//! the address alone, from the same jemalloc as everything Rust allocates.
//! C's own `malloc` stays libc's: no block of one is ever the other's.

use std::ffi::c_void;

/// A block of WANTED bytes, or null when there is no memory.
#[must_use]
pub fn malloc(wanted: usize) -> *mut c_void {
    // SAFETY: any size is jemalloc's to answer.
    // UNSAFE(no safe crate hands out blocks that are freed by address alone)
    unsafe { tikv_jemalloc_sys::malloc(wanted) }
}

/// A block of COUNT times EACH zero bytes, or null when there is no memory
/// or the product overflows.
#[must_use]
pub fn calloc(count: usize, each: usize) -> *mut c_void {
    // SAFETY: any size is jemalloc's to answer.
    // UNSAFE(no safe crate hands out blocks that are freed by address alone)
    unsafe { tikv_jemalloc_sys::calloc(count, each) }
}

/// The block AT moved to one of WANTED bytes; null, AT left alive, when
/// there is no memory.
///
/// # Safety
/// AT is null or a live block of this module's.
#[must_use]
// UNSAFE(the caller alone knows whether AT is such a block)
pub unsafe fn realloc(at: *mut c_void, wanted: usize) -> *mut c_void {
    // SAFETY: as the caller promises.
    // UNSAFE(no safe crate hands out blocks that are freed by address alone)
    unsafe { tikv_jemalloc_sys::realloc(at, wanted) }
}

/// Free the block AT.
///
/// # Safety
/// AT is null or a live block of this module's.
// UNSAFE(the caller alone knows whether AT is such a block)
pub unsafe fn free(at: *mut c_void) {
    // SAFETY: as the caller promises.
    // UNSAFE(no safe crate hands out blocks that are freed by address alone)
    unsafe { tikv_jemalloc_sys::free(at) }
}

/// The bytes the block AT can hold, 0 for null.
///
/// # Safety
/// AT is null or a live block of this module's.
#[must_use]
// UNSAFE(the caller alone knows whether AT is such a block)
pub unsafe fn size(at: *mut c_void) -> usize {
    // SAFETY: as the caller promises.
    // UNSAFE(no safe crate hands out blocks that are freed by address alone)
    unsafe { tikv_jemalloc_sys::malloc_usable_size(at) }
}

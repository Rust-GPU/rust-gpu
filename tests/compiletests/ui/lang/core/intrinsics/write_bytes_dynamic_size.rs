// Test that `write_bytes` with a run-time size does not compile.
// build-fail

#![feature(core_intrinsics)]
#![allow(internal_features)]

use core::intrinsics::write_bytes;
use spirv_std::spirv;

#[spirv(fragment)]
pub fn main(#[spirv(flat)] n: u32, o: &mut u32) {
    let mut a = [n; 4];
    unsafe { write_bytes(&raw mut a[1], 0, n as usize) };
    *o = a[1];
}

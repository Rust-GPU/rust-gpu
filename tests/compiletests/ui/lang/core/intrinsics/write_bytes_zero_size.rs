// Test `write_bytes` with a size of zero.
// build-pass

#![feature(core_intrinsics)]
#![allow(internal_features)]

use core::intrinsics::write_bytes;
use spirv_std::spirv;

#[spirv(fragment)]
pub fn main(o: &mut u32) {
    let mut unit = ();
    let mut flag = *o != 0;
    unsafe {
        write_bytes(&raw mut unit, 0xab, 1);
        write_bytes(&raw mut flag, 0, 0);
    }
    *o = flag as u32;
}

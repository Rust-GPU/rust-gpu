// Test that `write_bytes` over more than its pointee is an error.
// build-fail

#![feature(core_intrinsics)]
#![allow(internal_features)]

use core::intrinsics::write_bytes;
use spirv_std::spirv;

pub struct S {
    arr: [u32; 4],
    t: u32,
}

#[spirv(fragment)]
pub fn main(o: &mut u32) {
    let mut a = [*o; 4];
    let mut s = S {
        arr: [*o; 4],
        t: *o,
    };
    unsafe {
        write_bytes(&raw mut a[1], 0, 2);
        write_bytes(&raw mut a as *mut u32, 0, 3);
        // Past the end of `arr`
        write_bytes(&raw mut s.arr[3], 0, 2);
    }
    *o = a[1] + s.arr[3] + s.t;
}

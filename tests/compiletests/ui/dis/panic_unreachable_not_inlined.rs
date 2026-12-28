// Test that with `--abort-strategy=unreachable`, functions that may panic
// aren't forced to be inlined all the way up to the entry-points.

// build-pass
// compile-flags: -C llvm-args=--abort-strategy=unreachable
// compile-flags: -C llvm-args=--disassemble-entry=main

use spirv_std::spirv;

#[inline(never)]
fn may_panic(x: u32) -> u32 {
    if x > 10 {
        panic!();
    }
    x * 3
}

#[spirv(fragment)]
pub fn main(#[spirv(flat)] x: u32, out: &mut u32) {
    *out = may_panic(x) + may_panic(x + 1);
}

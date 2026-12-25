// Test that loops are left as soon as their condition is false. By default they are only left from the
// back-edge, with `for` loops also going through the `Option` returned from `Iterator::next()`.

// build-pass
// compile-flags: -C llvm-args=--disassemble-entry=main
// normalize-stderr-test "\n\W*OpLine .*" -> ""
// normalize-stderr-test "\n\W*OpNoLine" -> ""

use spirv_std::spirv;

#[spirv(fragment)]
pub fn main(#[spirv(flat)] count: u32, out: &mut u32) {
    let mut sum = 0u32;
    for i in 0..count {
        sum ^= i;
    }
    while sum > count {
        sum /= 2;
    }
    *out = sum;
}

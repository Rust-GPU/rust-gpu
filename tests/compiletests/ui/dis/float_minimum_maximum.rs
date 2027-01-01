// Test that `minimum`/`maximum` don't use GLSL.std.450 FMin/FMax, which leave the result undefined
// for NaN and don't order signed zeros.

// build-pass
// compile-flags: -C llvm-args=--disassemble-entry=main
// compile-flags: -C target-feature=+Float64,+Int64
// normalize-stderr-test "\n\W*OpLine .*" -> ""

#![feature(float_minimum_maximum)]

use spirv_std::spirv;

#[spirv(compute(threads(1)))]
pub fn main(
    #[spirv(storage_buffer, descriptor_set = 0, binding = 0)] a: &mut [f32; 4],
    #[spirv(storage_buffer, descriptor_set = 0, binding = 1)] b: &mut [f64; 4],
) {
    a[2] = a[0].minimum(a[1]);
    a[3] = a[0].maximum(a[1]);
    b[2] = b[0].minimum(b[1]);
    b[3] = b[0].maximum(b[1]);
}

// Test the `f16` variants of float intrinsics
// build-pass
// compile-flags: -C target-feature=+Float16,+Int16
// compile-flags: -C llvm-args=--disassemble-fn=float_intrinsics::float_intrinsics
// normalize-stderr-test "\n\W*OpLine .*" -> ""
// normalize-stderr-test "\n\W*OpNoLine" -> ""

#![allow(internal_features)]
#![feature(core_intrinsics, f16)]

use core::intrinsics::*;
use spirv_std::spirv;

fn float_intrinsics(a: f16, b: f16, c: f16, i: i32) -> [f16; 14] {
    [
        sqrtf16(a),
        powf16(a, b),
        fmaf16(a, b, c),
        minimum_number_nsz_f16(a, b),
        maximum_number_nsz_f16(a, b),
        copysignf16(a, b),
        floorf16(a),
        ceilf16(a),
        truncf16(a),
        round_ties_even_f16(a),
        roundf16(a),
        // Needs an `f16` constant.
        log10(a),
        // Converts the exponent to `f32`, `f16` can't represent all `i32` values.
        powif16(a, i),
        fabs(a),
    ]
}

#[spirv(fragment)]
pub fn main(
    #[spirv(flat)] a: f32,
    #[spirv(flat)] b: f32,
    #[spirv(flat)] c: f32,
    #[spirv(flat)] i: i32,
    #[spirv(flat)] index: u32,
    o: &mut f32,
) {
    *o = float_intrinsics(a as f16, b as f16, c as f16, i)[index as usize] as f32;
}

// Test that f32::min/max and f64::min/max lower to GLSL.std.450 NMin/NMax without NaN branches.
// build-pass
// compile-flags: -C target-feature=+Float64 -C llvm-args=--disassemble-entry=main

use spirv_std::spirv;

#[spirv(fragment)]
pub fn main(
    a: f32,
    b: f32,
    #[spirv(flat)] c: f64,
    #[spirv(flat)] d: f64,
    out_f32: &mut f32,
    out_f64: &mut f64,
) {
    *out_f32 = a.min(b) + a.max(b);
    *out_f64 = c.min(d) + c.max(d);
}

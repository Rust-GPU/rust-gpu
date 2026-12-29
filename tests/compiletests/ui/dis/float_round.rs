// Test that `round` doesn't use GLSL.std.450 Round, for which the direction of rounding half-way
// cases is chosen by the implementation, while Rust rounds them away from zero.

// build-pass
// compile-flags: -C target-feature=+Float64
// compile-flags: -C llvm-args=--disassemble-entry=main
// normalize-stderr-test "\n\W*OpLine .*" -> ""

use spirv_std::spirv;

#[spirv(compute(threads(1)))]
pub fn main(
    #[spirv(storage_buffer, descriptor_set = 0, binding = 0)] a: &mut f32,
    #[spirv(storage_buffer, descriptor_set = 0, binding = 1)] b: &mut f64,
) {
    *a = a.round();
    *b = b.round();
}

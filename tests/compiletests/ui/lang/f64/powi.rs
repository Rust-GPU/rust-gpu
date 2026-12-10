// Tests that `f64::powi`, lowered to GLSL.std.450 `Pow`, reports an error,
// instead of emitting invalid SPIR-V (see issue #712).

// build-fail
// compile-flags: -C target-feature=+Float64

use spirv_std::spirv;

#[spirv(compute(threads(1)))]
pub fn main(#[spirv(storage_buffer, descriptor_set = 0, binding = 0)] data: &mut [f64]) {
    data[0] = data[0].powi(2);
}

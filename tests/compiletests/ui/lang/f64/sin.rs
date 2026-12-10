// Tests that `sin` on `f64`, lowered to GLSL.std.450 `Sin`, reports an error,
// instead of emitting invalid SPIR-V (see issue #712).

// build-fail
// compile-flags: -C target-feature=+Float64

#![allow(internal_features)]
#![feature(core_intrinsics)]

use spirv_std::spirv;

#[spirv(compute(threads(1)))]
pub fn main(#[spirv(storage_buffer, descriptor_set = 0, binding = 0)] data: &mut [f64]) {
    data[0] = core::intrinsics::sin(data[0]);
}

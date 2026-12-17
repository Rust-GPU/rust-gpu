// Test that scalarized Vec2/Vec3/Vec4 dot products fuse into OpDot post-spirv-opt.
// build-pass
// compile-flags: -O -C llvm-args=--disassemble-entry=main

use spirv_std::glam::{Vec2, Vec3, Vec4};
use spirv_std::spirv;

#[spirv(fragment)]
pub fn main(v2a: Vec2, v2b: Vec2, v3a: Vec3, v3b: Vec3, v4a: Vec4, v4b: Vec4, out: &mut f32) {
    *out = v2a.dot(v2b) + v3a.dot(v3b) + v4a.dot(v4b);
}

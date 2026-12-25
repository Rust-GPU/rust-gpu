// Test that bounds checks are removed when it is known that they can't fail, the only comparison with
// the array length left must be the explicit one.

// build-pass
// compile-flags: -C llvm-args=--disassemble-entry=main
// normalize-stderr-test "\n\W*OpLine .*" -> ""
// normalize-stderr-test "\n\W*OpNoLine" -> ""

use spirv_std::glam::UVec3;
use spirv_std::spirv;

#[spirv(compute(threads(64)))]
pub fn main(
    #[spirv(local_invocation_id)] local_invocation_id: UVec3,
    #[spirv(storage_buffer, descriptor_set = 0, binding = 0)] input: &[u32; 32],
    #[spirv(storage_buffer, descriptor_set = 0, binding = 1)] output: &mut u32,
) {
    let id = local_invocation_id.x as usize;
    // Checked explicitly
    let mut sum = if id < input.len() { input[id] } else { 0 };
    // Range of the loop together with workgroup size
    for chunk in 0..8 {
        sum += input[chunk * 4 + id / 16];
    }
    // Modulo
    sum += input[sum as usize % input.len()];
    *output = sum;
}

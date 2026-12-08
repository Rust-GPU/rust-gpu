// Test `raw_eq` intrinsic, which `PartialEq` for arrays of integers lowers to
// build-pass
// compile-flags: -C target-feature=+Int8

#![no_std]

use spirv_std::spirv;

#[spirv(compute(threads(1)))]
pub fn main(
    #[spirv(descriptor_set = 0, binding = 0, storage_buffer)] input_a: &[u32; 16],
    #[spirv(descriptor_set = 0, binding = 1, storage_buffer)] input_b: &[u32; 16],
    #[spirv(descriptor_set = 0, binding = 2, storage_buffer)] output: &mut [u32; 4],
) {
    // Both inputs are unknown at compile time, so comparisons can't be optimized away
    let a = *input_a;
    let b = *input_b;

    let a_bytes = [a[0] as u8, a[1] as u8, a[2] as u8, a[3] as u8];
    let b_bytes = [b[0] as u8, b[1] as u8, b[2] as u8, b[3] as u8];

    let a_nested = [[a[0], a[1]], [a[2], a[3]]];
    let b_nested = [[b[0], b[1]], [b[2], b[3]]];

    output[0] = (a == b) as u32;
    output[1] = (a_bytes != b_bytes) as u32;
    output[2] = (a_nested == b_nested) as u32;
    output[3] = ([a[0] == 0, a[1] == 0] == [b[0] == 0, b[1] == 0]) as u32;
}

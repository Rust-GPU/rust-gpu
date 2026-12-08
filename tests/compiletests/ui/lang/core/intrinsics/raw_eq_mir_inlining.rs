// Test `raw_eq` intrinsic with MIR inlining, which must not let `InstSimplify` turn
// `raw_eq` on arrays with the size of an integer into comparisons of that integer
// (e.g. `u128` for `[u16; 8]`, which can't be represented in SPIR-V)
// build-pass
// compile-flags: -Zinline-mir=on -C target-feature=+Int8,+Int16

#![no_std]

use spirv_std::spirv;

#[spirv(compute(threads(1)))]
pub fn main(
    #[spirv(descriptor_set = 0, binding = 0, storage_buffer)] input_a: &[u32; 8],
    #[spirv(descriptor_set = 0, binding = 1, storage_buffer)] input_b: &[u32; 8],
    #[spirv(descriptor_set = 0, binding = 2, storage_buffer)] output: &mut [u32; 3],
) {
    // Both inputs are unknown at compile time, so comparisons can't be optimized away
    let a = *input_a;
    let b = *input_b;

    let a_bytes = [a[0] as u8, a[1] as u8, a[2] as u8, a[3] as u8];
    let b_bytes = [b[0] as u8, b[1] as u8, b[2] as u8, b[3] as u8];

    let a_halves = [
        a[0] as u16,
        a[1] as u16,
        a[2] as u16,
        a[3] as u16,
        a[4] as u16,
        a[5] as u16,
        a[6] as u16,
        a[7] as u16,
    ];
    let b_halves = [
        b[0] as u16,
        b[1] as u16,
        b[2] as u16,
        b[3] as u16,
        b[4] as u16,
        b[5] as u16,
        b[6] as u16,
        b[7] as u16,
    ];

    output[0] = (a == b) as u32;
    output[1] = (a_bytes != b_bytes) as u32;
    output[2] = (a_halves == b_halves) as u32;
}

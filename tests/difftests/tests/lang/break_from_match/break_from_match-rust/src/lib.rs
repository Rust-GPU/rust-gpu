#![no_std]
#![cfg_attr(target_arch = "spirv", feature(asm_experimental_arch))]

use spirv_std::spirv;

#[spirv(compute(threads(64)))]
pub fn main_cs(
    #[spirv(storage_buffer, descriptor_set = 0, binding = 0)] input: &[u32],
    #[spirv(storage_buffer, descriptor_set = 0, binding = 1)] output: &mut [u32],
    #[spirv(global_invocation_id)] global_id: spirv_std::glam::UVec3,
) {
    let tid = global_id.x as usize;

    if tid < input.len() && tid < output.len() {
        output[tid] = process_value(input[tid]);
    }
}

fn process_value(value: u32) -> u32 {
    let mut state = value;
    let mut steps = 0;

    for _ in 0..32 {
        match state % 5 {
            // Leaves the loop, not just the `match`
            0 => break,
            1 => state = state.wrapping_add(2),
            2 => state = state.wrapping_mul(3).wrapping_add(1),
            3 => state /= 2,
            _ => state = state.wrapping_add(3),
        }
        steps += 1;
    }

    state.wrapping_mul(64).wrapping_add(steps)
}

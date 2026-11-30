#![no_std]
#![feature(core_intrinsics)]
#![allow(internal_features)]

use core::intrinsics::write_bytes;
use spirv_std::spirv;

pub const WORDS_PER_CASE: usize = 16;

pub const TEST_DATA: [u32; 4] = [0x00, 0x01, 0x80, 0xFF];

// `repr(C)` keeps the array at offset 0
#[repr(C)]
pub struct BytesFirst {
    pub bytes: [u8; 4],
    pub tail: u32,
}

#[repr(C)]
pub struct FloatsFirst {
    pub floats: [f32; 2],
    pub tail: u32,
}

pub fn fill_bytes(s: &mut BytesFirst, byte: u8) {
    s.bytes = [byte; 4];
}

pub fn fill_floats(s: &mut FloatsFirst, byte: u8) {
    unsafe { write_bytes(&raw mut s.floats, byte, 1) };
}

pub fn fill_case(value: u32) -> [u32; WORDS_PER_CASE] {
    let byte = value as u8;

    let mut field = BytesFirst {
        bytes: [1, 2, 3, 4],
        tail: 5,
    };
    fill_bytes(&mut field, byte);

    let whole = [byte; 4];

    let mut words = [1u32, 2, 3, 4];
    unsafe { write_bytes(&raw mut words, byte, 1) };

    let mut floats = FloatsFirst {
        floats: [1.0, 2.0],
        tail: 5,
    };
    fill_floats(&mut floats, byte);

    [
        field.bytes[0] as u32,
        field.bytes[1] as u32,
        field.bytes[2] as u32,
        field.bytes[3] as u32,
        field.tail,
        whole[0] as u32,
        whole[1] as u32,
        whole[2] as u32,
        whole[3] as u32,
        words[0],
        words[1],
        words[2],
        words[3],
        floats.floats[0].to_bits(),
        floats.floats[1].to_bits(),
        floats.tail,
    ]
}

#[spirv(compute(threads(1)))]
pub fn main_cs(
    #[spirv(storage_buffer, descriptor_set = 0, binding = 0)] input: &[u32],
    #[spirv(storage_buffer, descriptor_set = 0, binding = 1)] output: &mut [u32],
    #[spirv(global_invocation_id)] global_id: spirv_std::glam::UVec3,
) {
    let tid = global_id.x as usize;

    if tid < input.len() {
        let words = fill_case(input[tid]);
        for i in 0..WORDS_PER_CASE {
            output[tid * WORDS_PER_CASE + i] = words[i];
        }
    }
}

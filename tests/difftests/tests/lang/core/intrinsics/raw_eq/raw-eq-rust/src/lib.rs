#![no_std]

use spirv_std::spirv;

pub const WORDS_PER_ARRAY: usize = 8;

pub const RESULTS_PER_CASE: usize = 8;

/// Each case is a pair of arrays, either equal or with a single bit flipped in one word
pub const NUM_CASES: usize = 1 + WORDS_PER_ARRAY * 3;

pub fn test_data() -> [[[u32; WORDS_PER_ARRAY]; 2]; NUM_CASES] {
    let base = [
        0x0123_4567,
        0x89AB_CDEF,
        0xFFFF_FFFF,
        0,
        0x8000_0000,
        1,
        0xDEAD_BEEF,
        0x0F0F_0F0F,
    ];
    let mut data = [[base; 2]; NUM_CASES];
    for (i, case) in data.iter_mut().enumerate().skip(1) {
        let word = (i - 1) % WORDS_PER_ARRAY;
        // Flip the lowest, a middle and the highest bit of a word
        let bit = [0, 15, 31][(i - 1) / WORDS_PER_ARRAY];
        case[1][word] ^= 1 << bit;
    }
    data
}

pub fn raw_eq_case(
    a: [u32; WORDS_PER_ARRAY],
    b: [u32; WORDS_PER_ARRAY],
) -> [u32; RESULTS_PER_CASE] {
    let mut a_i32 = [0i32; WORDS_PER_ARRAY];
    let mut b_i32 = [0i32; WORDS_PER_ARRAY];
    let mut a_u8 = [0u8; WORDS_PER_ARRAY];
    let mut b_u8 = [0u8; WORDS_PER_ARRAY];
    let mut a_u16 = [0u16; WORDS_PER_ARRAY];
    let mut b_u16 = [0u16; WORDS_PER_ARRAY];
    let mut a_u64 = [0u64; WORDS_PER_ARRAY / 2];
    let mut b_u64 = [0u64; WORDS_PER_ARRAY / 2];
    let mut a_nested = [[0u32; 2]; WORDS_PER_ARRAY / 2];
    let mut b_nested = [[0u32; 2]; WORDS_PER_ARRAY / 2];
    for i in 0..WORDS_PER_ARRAY {
        a_i32[i] = a[i] as i32;
        b_i32[i] = b[i] as i32;
        a_u8[i] = a[i] as u8;
        b_u8[i] = b[i] as u8;
        a_u16[i] = (a[i] >> 8) as u16;
        b_u16[i] = (b[i] >> 8) as u16;
    }
    for i in 0..WORDS_PER_ARRAY / 2 {
        a_u64[i] = u64::from(a[2 * i]) | (u64::from(a[2 * i + 1]) << 32);
        b_u64[i] = u64::from(b[2 * i]) | (u64::from(b[2 * i + 1]) << 32);
        a_nested[i] = [a[2 * i], a[2 * i + 1]];
        b_nested[i] = [b[2 * i], b[2 * i + 1]];
    }
    let a_bool = msb_bools(&a);
    let b_bool = msb_bools(&b);

    [
        (a == b) as u32,
        (a != b) as u32,
        (a_i32 == b_i32) as u32,
        (a_u8 == b_u8) as u32,
        (a_u16 == b_u16) as u32,
        (a_bool == b_bool) as u32,
        (a_u64 == b_u64) as u32,
        (a_nested == b_nested) as u32,
    ]
}

// `[false; N]` is not supported by rust-gpu, hence explicit elements
fn msb_bools(words: &[u32; WORDS_PER_ARRAY]) -> [bool; WORDS_PER_ARRAY] {
    [
        words[0] >> 31 != 0,
        words[1] >> 31 != 0,
        words[2] >> 31 != 0,
        words[3] >> 31 != 0,
        words[4] >> 31 != 0,
        words[5] >> 31 != 0,
        words[6] >> 31 != 0,
        words[7] >> 31 != 0,
    ]
}

#[spirv(compute(threads(1)))]
pub fn main_cs(
    #[spirv(storage_buffer, descriptor_set = 0, binding = 0)] input: &[u32],
    #[spirv(storage_buffer, descriptor_set = 0, binding = 1)] output: &mut [u32],
    #[spirv(global_invocation_id)] global_id: spirv_std::glam::UVec3,
) {
    let tid = global_id.x as usize;

    if tid < NUM_CASES {
        let mut a = [0; WORDS_PER_ARRAY];
        let mut b = [0; WORDS_PER_ARRAY];
        for i in 0..WORDS_PER_ARRAY {
            a[i] = input[tid * 2 * WORDS_PER_ARRAY + i];
            b[i] = input[tid * 2 * WORDS_PER_ARRAY + WORDS_PER_ARRAY + i];
        }
        let results = raw_eq_case(a, b);
        for i in 0..RESULTS_PER_CASE {
            output[tid * RESULTS_PER_CASE + i] = results[i];
        }
    }
}

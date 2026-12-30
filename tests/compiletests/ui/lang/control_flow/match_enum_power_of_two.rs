// Test that matching on enums, where all discriminants are powers of two, works with optimizations,
// in which case `rustc_codegen_ssa` treats their discriminants differently.

// build-pass
// compile-flags: -Copt-level=3 -Ctarget-feature=+Int8

use spirv_std::spirv;

#[derive(Copy, Clone)]
#[repr(u8)]
pub enum U8 {
    A = 1,
    B = 2,
    C = 4,
}

#[derive(Copy, Clone)]
#[repr(u32)]
pub enum U32 {
    A = 1,
    B = 2,
    C = 4,
}

#[derive(Copy, Clone)]
#[repr(i32)]
pub enum I32 {
    A = 1,
    B = 2,
    C = 4,
}

#[spirv(fragment)]
pub fn main(
    #[spirv(storage_buffer, descriptor_set = 0, binding = 0)] input: &(U8, U32, I32),
    output: &mut u32,
) {
    let a = match input.0 {
        U8::A => 10,
        U8::B => 20,
        U8::C => 30,
    };
    let b = match input.1 {
        U32::A => 100,
        U32::B => 200,
        U32::C => 300,
    };
    let c = match input.2 {
        I32::A => 1000,
        I32::B => 2000,
        I32::C => 3000,
    };
    *output = a + b + c;
}

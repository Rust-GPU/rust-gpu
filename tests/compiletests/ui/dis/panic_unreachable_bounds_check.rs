// Test that with `--abort-strategy=unreachable`, functions that only panic are
// still inlined, so that e.g. bounds checks can be optimized out.

// build-pass
// compile-flags: -C llvm-args=--abort-strategy=unreachable
// compile-flags: -C llvm-args=--disassemble-entry=main

use spirv_std::spirv;

#[spirv(fragment)]
pub fn main(
    #[spirv(storage_buffer, descriptor_set = 0, binding = 0)] data: &[u32; 16],
    #[spirv(flat)] index: u32,
    out: &mut u32,
) {
    *out = data[index as usize];
}

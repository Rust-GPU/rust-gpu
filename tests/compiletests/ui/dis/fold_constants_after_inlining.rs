// Test that constants which are only known after inlining are folded, and don't leave bounds checks
// that never fail and blocks with panics behind.

// build-pass
// compile-flags: -C llvm-args=--disassemble-entry=main
// normalize-stderr-test "\n\W*OpLine .*" -> ""
// normalize-stderr-test "\n\W*OpNoLine" -> ""

use spirv_std::spirv;

fn mix(state: &mut [u32; 4], a: usize, b: usize) {
    state[a] = state[a].wrapping_add(state[b]);
    state[b] ^= state[a];
}

#[spirv(fragment)]
pub fn main(#[spirv(flat)] x: u32, #[spirv(flat)] y: u32, out: &mut u32) {
    let mut state = [x, y, 1, 2];
    mix(&mut state, 0, 1);
    mix(&mut state, 2, 3);
    mix(&mut state, 1, 2);
    *out = state[1];
}

@group(0) @binding(0) var<storage, read> input: array<u32>;
@group(0) @binding(1) var<storage, read_write> output: array<u32>;

@compute @workgroup_size(64)
fn main(@builtin(global_invocation_id) global_id: vec3<u32>) {
    let tid = global_id.x;

    if (tid < arrayLength(&input) && tid < arrayLength(&output)) {
        output[tid] = process_value(input[tid]);
    }
}

fn process_value(value: u32) -> u32 {
    var state = value;
    var steps = 0u;

    // `break` inside of `switch` only leaves the `switch` in WGSL
    while (steps < 32u && state % 5u != 0u) {
        switch (state % 5u) {
            case 1u: { state = state + 2u; }
            case 2u: { state = state * 3u + 1u; }
            case 3u: { state = state / 2u; }
            default: { state = state + 3u; }
        }
        steps = steps + 1u;
    }

    return state * 64u + steps;
}

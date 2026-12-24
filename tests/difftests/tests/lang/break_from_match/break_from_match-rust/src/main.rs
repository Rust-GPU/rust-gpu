use difftest::config::Config;
use difftest::scaffold::compute::{BufferConfig, RustComputeShader, WgpuComputeTest};

fn main() {
    let config = Config::from_path(std::env::args().nth(1).unwrap()).unwrap();

    let input_data: Vec<u32> = (0..256).collect();

    let buffers = vec![
        BufferConfig::read_only(&input_data),
        BufferConfig::writeback(size_of_val(input_data.as_slice())),
    ];

    let test = WgpuComputeTest::new(RustComputeShader::default(), [4, 1, 1], buffers);

    test.run_test(&config).unwrap();
}

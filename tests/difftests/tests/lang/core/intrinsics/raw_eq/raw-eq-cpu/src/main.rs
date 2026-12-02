use difftest::config::{Config, TestMetadata};
use raw_eq_rust::{raw_eq_case, test_data};

fn main() {
    let config = Config::from_path(std::env::args().nth(1).unwrap()).unwrap();

    let output: Vec<u32> = test_data()
        .iter()
        .flat_map(|&[a, b]| raw_eq_case(a, b))
        .collect();

    config.write_result(&output).unwrap();
    config
        .write_metadata(&TestMetadata::u32())
        .expect("Failed to write metadata");
}

//! This custom build script checks whether we're compiling with the appropriate
//! Rust toolchain, and also handles patching `rustc_codegen_ssa` to work around
//! pre-`qptr`-transition limitations (search `pqp_cg_ssa` for affected places).

#![allow(clippy::string_add)]

use std::collections::VecDeque;
use std::error::Error;
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode};
use std::string::ToString;
use std::{env, fs, mem};

/// Current `rust-toolchain.toml` file
/// WARNING!!! cargo-gpu is now relying on this being a string literal! It will
/// scan `build.rs` for any line starting with `channel = "..."` to figure out
/// which toolchain version to use! This also allows backwards compat.
/// Unfortunately, directly including the actual workspace `rust-toolchain.toml` doesn't work together with
/// `cargo publish`. We need to figure out a way to do this properly, but let's hardcode it for now :/
//const REQUIRED_RUST_TOOLCHAIN: &str = include_str!("../../rust-toolchain.toml");
const REQUIRED_RUST_TOOLCHAIN: &str = r#"[toolchain]
channel = "nightly-2026-11-06"
components = ["rust-src", "rustc-dev", "llvm-tools"]
# commit_hash = 249c1e4e31111b54ad2483cfd4cea06c7020c653"#;

fn rustc_output(arg: &str) -> Result<String, Box<dyn Error>> {
    let rustc = env::var("RUSTC").unwrap_or_else(|_| "rustc".into());
    Ok(String::from_utf8(
        Command::new(rustc).arg(arg).output()?.stdout,
    )?)
}

fn get_rustc_commit_hash() -> Result<String, Box<dyn Error>> {
    rustc_output("-vV")?
        .lines()
        .find_map(|l| l.strip_prefix("commit-hash: "))
        .map(ToString::to_string)
        .ok_or_else(|| "`commit-hash` not found in `rustc -vV` output".into())
}

fn get_required_commit_hash() -> Result<String, Box<dyn Error>> {
    REQUIRED_RUST_TOOLCHAIN
        .lines()
        .find_map(|l| l.strip_prefix("# commit_hash = "))
        .map(ToString::to_string)
        .ok_or_else(|| "`commit_hash` not found in `rust-toolchain.toml`".into())
}

fn check_toolchain_version() -> Result<(), Box<dyn Error>> {
    // make sure we rebuild if RUSTGPU_SKIP_TOOLCHAIN_CHECK env var changes
    println!("cargo:rerun-if-env-changed=RUSTGPU_SKIP_TOOLCHAIN_CHECK");

    // if we're building from local source, check if REQUIRED_RUST_TOOLCHAIN matches ../../rust-toolchain.toml
    if env::current_dir()?.ends_with("crates/rustc_codegen_spirv") {
        let current_toolchain = std::fs::read_to_string("../../rust-toolchain.toml")?;
        if !current_toolchain.contains(REQUIRED_RUST_TOOLCHAIN) {
            return Err(format!(
                "error: building from local source while `REQUIRED_RUST_TOOLCHAIN` (defined in `{}`) doesn't match `{}`",
                file!(),
                Path::new("../../rust-toolchain.toml")
                    .canonicalize()?
                    .display()
            ).into());
        }
    }

    if !cfg!(feature = "skip-toolchain-check") && env::var("RUSTGPU_SKIP_TOOLCHAIN_CHECK").is_err()
    {
        // check if our current rustc's commit hash matches with what we expect it to be
        let current_hash = get_rustc_commit_hash()?;
        let required_hash = get_required_commit_hash()?;
        if current_hash != required_hash {
            let stripped_toolchain = REQUIRED_RUST_TOOLCHAIN
                .lines()
                .filter(|l| !l.trim().is_empty() && !l.starts_with("# "))
                .map(ToString::to_string)
                .reduce(|a, b| a + "\n" + &b)
                .unwrap_or_default();

            return Err(format!(
                "error: wrong toolchain detected (found commit hash `{current_hash}`, expected `{required_hash}`).
Make sure your `rust-toolchain.toml` file contains the following:
-------------
{stripped_toolchain}
-------------"
            ).into());
        }
    }

    Ok(())
}

/// Replace `from` with `to` in a file. Returns an error if the file doesn't exist or if there is nothing
/// to replace, which means that the patch is outdated and needs to be either updated or removed.
fn patch_file(path: &Path, from: &str, to: &str) -> Result<(), Box<dyn Error>> {
    let src = fs::read_to_string(path).map_err(|error| {
        format!(
            "error: outdated `rustc_codegen_ssa` patch in `build.rs`, failed to read `{}`: {error}",
            path.display()
        )
    })?;
    if !src.contains(from) {
        return Err(format!(
            "error: outdated `rustc_codegen_ssa` patch in `build.rs`, nothing to replace in `{}`:
-------------
{from}
-------------",
            path.display()
        )
        .into());
    }

    fs::write(path, src.replace(from, to))?;

    Ok(())
}

/// Copy `rustc_codegen_ssa` (from the `rustc-dev` component) and patch it to
/// produce a "pqp" ("pre-`qptr`-patched") version that maintains compatibility
/// with "legacy" Rust-GPU pointer handling (mainly typed `alloca`s).
//
// FIXME(eddyb) get rid of this as soon as it's not needed anymore.
fn generate_pqp_cg_ssa() -> Result<(), Box<dyn Error>> {
    let sysroot = rustc_output("--print=sysroot")?;
    let sysroot = Path::new(sysroot.trim());
    let cg_ssa_dir = sysroot.join("lib/rustlib/rustc-src/rust/compiler/rustc_codegen_ssa");
    if !cg_ssa_dir.is_dir() {
        return Err(format!(
            "missing `rustc-dev` component from toolchain `{}` (at {})",
            env::var("RUSTUP_TOOLCHAIN").unwrap_or_else(|_| "<unknown>".into()),
            sysroot.display(),
        )
        .into());
    }

    let mut cg_ssa_lib_rc_attrs = String::new();
    let mut cg_ssa_lib_rs_extern_crates = String::new();
    let writeln = |s: &mut String, line: &str| {
        *s += line;
        s.push('\n');
    };

    let out_dir = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    let out_pqp_cg_ssa_dir = out_dir.join("pqp_cg_ssa");
    let _ = fs::remove_dir_all(&out_pqp_cg_ssa_dir);

    let mut queue = VecDeque::new();
    queue.push_back(PathBuf::new());
    while let Some(suffix) = queue.pop_front() {
        let in_dir = cg_ssa_dir.join(&suffix);
        let out_dir = out_pqp_cg_ssa_dir.join(&suffix);
        fs::create_dir_all(&out_dir)?;

        for entry in in_dir.read_dir()? {
            let entry = entry?;
            let relative_path = suffix.join(entry.file_name());
            if entry.file_type()?.is_dir() {
                queue.push_back(relative_path);
                continue;
            }

            let in_path = entry.path();

            if in_path.ends_with(".DS_Store") {
                continue;
            }
            let out_path = out_dir.join(entry.file_name());

            let mut src = fs::read_to_string(in_path)?;

            // FIXME(eddyb) `regex` crate might be more efficient here.
            src = src.replace("crate::", "crate::maybe_pqp_cg_ssa::");

            if relative_path == Path::new("src/lib.rs") {
                // HACK(eddyb) rewrite line-by-line to comment (and copy) some lines.
                for line in mem::take(&mut src).lines() {
                    if line.starts_with("#!") {
                        src += "// ";
                        if !line.starts_with("#![doc(")
                            && line != "#![warn(unreachable_pub)]"
                            && !line.starts_with("#![cfg_attr(bootstrap,")
                        {
                            writeln(&mut cg_ssa_lib_rc_attrs, line);
                        }
                    } else if line == "#[macro_use]" || line.starts_with("extern crate ") {
                        src += "// ";
                        writeln(&mut cg_ssa_lib_rs_extern_crates, line);
                    }
                    writeln(&mut src, line);
                }
            }

            fs::write(out_path, src)?;
        }
    }

    // HACK(eddyb) remove `windows` dependency (from MSVC linker output
    // parsing, which `rustc_codegen_spirv` will never invoke anyway).
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/back/link.rs"),
        "#[cfg(not(windows))]
fn escape_linker_output(",
        "fn escape_linker_output(",
    )?;
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/back/link.rs"),
        "#[cfg(windows)]
fn escape_linker_output(",
        "#[cfg(any())]
fn escape_linker_output(",
    )?;
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/back/link.rs"),
        "#[cfg(windows)]
mod win {",
        "#[cfg(any())]
mod win {",
    )?;
    // HACK(eddyb) remove `object` dependency (for Windows `raw_dylib`
    // handling, which `rustc_codegen_spirv` will never invoke anyway).
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/back/link.rs"),
        "mod raw_dylib;",
        "// mod raw_dylib;",
    )?;
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/back/link.rs"),
        "
        for output_path in raw_dylib::",
        "
        #[cfg(any())]
        for output_path in raw_dylib::",
    )?;
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/back/link.rs"),
        "
        for (link_path, as_needed) in raw_dylib::",
        "
        #[cfg(any())]
        for (link_path, as_needed) in raw_dylib::",
    )?;
    // HACK(eddyb) remove `object` dependency.
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/back/metadata.rs"),
        "
pub(crate) fn create_object_file(sess: &Session) -> Option<write::Object<'static>> {",
        "
pub(crate) fn create_object_file(_: &Session) -> Option<write::Object<'static>> {
    None
}
#[cfg(any())]
pub(crate) fn create_object_file(sess: &Session) -> Option<write::Object<'static>> {",
    )?;
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/back/metadata.rs"),
        "
pub(super) fn elf_e_flags(architecture: Architecture, sess: &Session) -> u32 {",
        "
#[cfg(any())]
pub(super) fn elf_e_flags(architecture: Architecture, sess: &Session) -> u32 {",
    )?;

    // HACK(eddyb) "typed alloca" patches.
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/traits/builder.rs"),
        "
    fn alloca(",
        "
    fn typed_alloca(&mut self, ty: Self::Type, align: Align) -> Self::Value;
    fn alloca(",
    )?;
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/traits/builder.rs"),
        "
    fn gep(&mut self, stride: Size, ptr: Self::Value, index: Self::Value) -> Self::Value;
    fn inbounds_gep(&mut self, stride: Size, ptr: Self::Value, index: Self::Value) -> Self::Value {
        self.gep(stride, ptr, index)
    }
    fn inbounds_nuw_gep(
        &mut self,
        stride: Size,
        ptr: Self::Value,
        index: Self::Value,
    ) -> Self::Value {
        self.inbounds_gep(stride, ptr, index)
    }
    fn ptradd(&mut self, ptr: Self::Value, offset: Self::Value) -> Self::Value {
        self.gep(Size::from_bytes(1), ptr, offset)
    }
    fn inbounds_ptradd(&mut self, ptr: Self::Value, offset: Self::Value) -> Self::Value {
        self.inbounds_gep(Size::from_bytes(1), ptr, offset)
    }",
        "
    fn gep(&mut self, ty: Self::Type, ptr: Self::Value, index: Self::Value) -> Self::Value;
    fn inbounds_gep(
        &mut self,
        ty: Self::Type,
        ptr: Self::Value,
        index: Self::Value,
    ) -> Self::Value;
    fn inbounds_nuw_gep(
        &mut self,
        ty: Self::Type,
        ptr: Self::Value,
        index: Self::Value,
    ) -> Self::Value {
        self.inbounds_gep(ty, ptr, index)
    }
    fn ptradd(&mut self, ptr: Self::Value, offset: Self::Value) -> Self::Value {
        self.gep(self.cx().type_i8(), ptr, offset)
    }
    fn inbounds_ptradd(&mut self, ptr: Self::Value, offset: Self::Value) -> Self::Value {
        self.inbounds_gep(self.cx().type_i8(), ptr, offset)
    }",
    )?;

    patch_file(
        &out_pqp_cg_ssa_dir.join("src/mir/place.rs"),
        "Self::alloca_size(bx, layout.size, layout)",
        "PlaceValue::new_sized(bx.typed_alloca(bx.cx().backend_type(layout), layout.align), layout.align).with_type(layout)",
    )?;
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/mir/place.rs"),
        "bx.inbounds_nuw_gep(layout.size, self.val.llval, llindex)",
        "bx.inbounds_nuw_gep(bx.cx().backend_type(layout), self.val.llval, llindex);",
    )?;

    // Avoid `assume(ctpop(tag) == 1)` for enums, where all discriminants are powers of two.
    // It relies on integer types without signedness, and our `assume` is a noop anyway.
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/mir/operand.rs"),
        "if vals.iter().all(|val| val.is_power_of_two()) {",
        "if false && vals.iter().all(|val| val.is_power_of_two()) {",
    )?;

    // Restore direct aggregate arguments removed by https://github.com/rust-lang/rust/pull/164871.
    // Our ABI passes aggregates by value even when their operands are `Ref`s.
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/mir/block.rs"),
        "PassMode::Direct(_) => match op.val {",
        "PassMode::Direct(_) => match op.val {
                Ref(place) => {
                    llargs.push(bx.load(bx.backend_type(arg.layout), place.llval, place.align));
                }",
    )?;

    // Undo rust-lang/rust commit 87bb7c92132495b7cb0d476bc11b10ac27c2ea24
    // > codegen_ssa: pack small const aggregates into immediate stores
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/mir/rvalue.rs"),
        "
                if self.try_codegen_const_aggregate_as_immediate(bx, dest, kind, operands) {
                    return;
                }
",
        "",
    )?;
    // HACK(fee1-dead): our backend type number doesn't always match the type of the value. Should fix?
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/mir/rvalue.rs"),
        "debug_assert_eq!(bx.cx().val_ty(imm), from_backend_ty);",
        "",
    )?;
    patch_file(
        &out_pqp_cg_ssa_dir.join("src/mir/rvalue.rs"),
        "
                    if !rhs_ty.is_signed() {
                        bx.inbounds_nuw_gep(pointee_layout.size, lhs, rhs)
                    } else {
                        bx.inbounds_gep(pointee_layout.size, lhs, rhs)
                    }",
        "
                    let llty = bx.cx().backend_type(pointee_layout);
                    if !rhs_ty.is_signed() {
                        bx.inbounds_nuw_gep(llty, lhs, rhs)
                    } else {
                        bx.inbounds_gep(llty, lhs, rhs)
                    }",
    )?;

    patch_file(
        &out_pqp_cg_ssa_dir.join("src/mir/mod.rs"),
        "fx.fill_function_debug_context(&mut start_bx);",
        "",
    )?;

    patch_file(
        &out_pqp_cg_ssa_dir.join("src/mir/intrinsic.rs"),
        "OperandValue::Immediate(bx.gep(layout.size, ptr, offset))",
        "OperandValue::Immediate(bx.gep(bx.backend_type(layout), ptr, offset))",
    )?;

    // HACK(eddyb) very basic extraction of deps from original `Cargo.toml`.
    let mut all_extern_crates = cg_ssa_lib_rs_extern_crates;
    let cg_ssa_cargo_toml = fs::read_to_string(out_pqp_cg_ssa_dir.join("Cargo.toml"))?;
    let mut toml_directive = None;
    for line in cg_ssa_cargo_toml.lines() {
        let line = line.trim();
        if line.starts_with('#') || line.is_empty() {
            continue;
        }
        if line.starts_with('[') {
            toml_directive = Some(line);
        } else if toml_directive == Some("[dependencies]")
            && let Some((name, _)) = line.split_once(" = ")
        {
            // HACK(eddyb) ignore a weird edge case.
            if name == "thorin-dwp" {
                continue;
            }
            let extern_crate = format!("extern crate {};", name.replace('-', "_"));
            if !all_extern_crates.contains(&extern_crate) {
                writeln(&mut all_extern_crates, "#[allow(unused_extern_crates)]");
                writeln(&mut all_extern_crates, &extern_crate);
            }
        }
    }

    // HACK(eddyb) warn if `rustc_codegen_spirv`'s `lib.rs` lacks crate attrs.
    let expected_lib_rs_header = format!(
        "\
// HACK(eddyb) start of `rustc_codegen_ssa` crate-level attributes (see `build.rs`).
{cg_ssa_lib_rc_attrs}\
// HACK(eddyb) end of `rustc_codegen_ssa` crate-level attributes (see `build.rs`).
"
    );
    let lib_rs_path = Path::canonicalize(Path::new("src/lib.rs"))?;
    let lib_rs_src = fs::read_to_string(&lib_rs_path)?;
    let lib_rs_has_header = lib_rs_src.starts_with(&expected_lib_rs_header);
    if !lib_rs_has_header {
        println!(
            "cargo::warning={} pqp_cg_ssa header in {}",
            if lib_rs_src.starts_with(expected_lib_rs_header.lines().next().unwrap()) {
                "outdated"
            } else {
                "missing"
            },
            lib_rs_path.display(),
        );
        println!("cargo::warning=(compilation may fail if these attributes don't match)");
        println!("cargo::warning=");
        for line in expected_lib_rs_header.lines() {
            println!("cargo::warning={line}");
        }
        println!("cargo::warning=");

        // HACK(eddyb) allow the warning to be cleared after `lib.rs` is fixed.
        println!("cargo:rerun-if-changed=src/lib.rs");
    }

    // HACK(eddyb) write a file that can be `include!`d from `lib.rs`.
    let pqp_cg_ssa_top_level = all_extern_crates
        + r#"

#[allow(unused, clippy::all, clippy::pedantic, clippy::restriction)]
#[path = "pqp_cg_ssa/src/lib.rs"]
mod maybe_pqp_cg_ssa;
"#;
    fs::write(out_dir.join("pqp_cg_ssa.rs"), pqp_cg_ssa_top_level)?;

    println!("cargo::rustc-check-cfg=cfg(rustc_codegen_spirv_disable_pqp_cg_ssa)");

    // HACK(eddyb) `if cfg!(llvm_enzyme)` added upstream for autodiff support.
    println!("cargo::rustc-check-cfg=cfg(llvm_enzyme)");

    Ok(())
}

fn main() -> ExitCode {
    match check_toolchain_version().and_then(|()| generate_pqp_cg_ssa()) {
        Ok(_) => ExitCode::SUCCESS,
        Err(e) => {
            eprint!("{e}");
            ExitCode::FAILURE
        }
    }
}

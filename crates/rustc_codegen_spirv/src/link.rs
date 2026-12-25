// HACK(eddyb) avoids rewriting all of the imports (see `lib.rs` and `build.rs`).
use crate::maybe_pqp_cg_ssa as rustc_codegen_ssa;

use crate::codegen_cx::{CodegenArgs, SpirvMetadata};
use crate::linker;
use crate::naga_transpile::transpile;
use crate::target::{SpirvTarget, SpirvTargetVariant};
use ar::{Archive, GnuBuilder, Header};
use rspirv::binary::Assemble;
use rspirv::dr::Module;
use rspirv::spirv::Op;
use rustc_attr_parsing::eval_config_entry;
use rustc_codegen_spirv_types::{CompileResult, ModuleResult};
use rustc_codegen_ssa::{CompiledModules, CrateInfo, NativeLib};
use rustc_data_structures::fx::FxHashSet;
use rustc_errors::Diag;
use rustc_metadata::{EncodedMetadata, fs::METADATA_FILENAME};
use rustc_middle::middle::dependency_format::Linkage;
use rustc_session::Session;
use rustc_session::config::{DebugInfo, OptLevel, OutFileName, OutputFilenames, OutputType};
use rustc_session::output::{check_file_is_writeable, invalid_output_for_target, out_filename};
use rustc_span::Symbol;
use rustc_span::bug;
use rustc_structures::{CrateType, NativeLibKind};
use std::collections::BTreeMap;
use std::ffi::OsStr;
use std::fs::File;
use std::io::{BufWriter, Read};
use std::iter;
use std::path::{Path, PathBuf};

pub fn link(
    sess: &Session,
    compiled_modules: &CompiledModules,
    crate_info: &CrateInfo,
    metadata: &EncodedMetadata,
    outputs: &OutputFilenames,
    crate_name: &str,
) {
    let output_metadata = sess.opts.output_types.contains_key(&OutputType::Metadata);
    for &crate_type in sess.opts.crate_types.iter() {
        if (sess.opts.unstable_opts.no_codegen || !sess.opts.output_types.should_codegen())
            && !output_metadata
            && crate_type == CrateType::Executable
        {
            continue;
        }

        if invalid_output_for_target(sess, crate_type) {
            bug!(
                "invalid output type `{:?}` for target os `{}`",
                crate_type,
                sess.opts.target_triple
            );
        }

        for obj in compiled_modules
            .modules
            .iter()
            .filter_map(|m| m.object.as_ref())
        {
            check_file_is_writeable(obj, sess);
        }

        if outputs.outputs.should_codegen() {
            let out_filename = out_filename(sess, crate_type, outputs, Symbol::intern(crate_name));
            let out_filename_file_for_writing =
                out_filename.file_for_writing(outputs, OutputType::Exe, crate_name);
            match crate_type {
                CrateType::Rlib => {
                    link_rlib(
                        sess,
                        compiled_modules,
                        crate_info,
                        metadata,
                        &out_filename_file_for_writing,
                    );
                }
                CrateType::Executable | CrateType::Cdylib | CrateType::Dylib => {
                    // HACK(eddyb) there's no way way to access `outputs.filestem`,
                    // so we pay the cost of building a whole `PathBuf` instead.
                    let disambiguated_crate_name_for_dumps = outputs
                        .with_extension("")
                        .file_name()
                        .unwrap()
                        .to_os_string();

                    link_exe(
                        sess,
                        crate_type,
                        &out_filename_file_for_writing,
                        compiled_modules,
                        crate_info,
                        outputs,
                        &disambiguated_crate_name_for_dumps,
                    );
                }
                other => {
                    sess.dcx()
                        .err(format!("CrateType {other:?} not supported yet"));
                }
            }
            match out_filename {
                OutFileName::Real(_) => {
                    // Already written to, above.
                }
                OutFileName::Stdout => {
                    // HACK(eddyb) wrote a file above, time to read it back out.
                    std::io::copy(
                        &mut std::io::BufReader::new(
                            std::fs::File::open(out_filename_file_for_writing).unwrap(),
                        ),
                        &mut std::io::stdout(),
                    )
                    .unwrap();
                }
            }
        }
    }
}

fn link_rlib(
    sess: &Session,
    compiled_modules: &CompiledModules,
    crate_info: &CrateInfo,
    metadata: &EncodedMetadata,
    out_filename: &Path,
) {
    let mut file_list = Vec::<&Path>::new();
    for obj in compiled_modules
        .modules
        .iter()
        .filter_map(|m| m.object.as_ref())
    {
        file_list.push(obj);
    }
    for lib in crate_info.used_libraries.iter() {
        if let NativeLibKind::Static {
            bundle: None | Some(true),
            ..
        } = lib.kind
        {
            sess.dcx().err(format!(
                "adding native library to rlib not supported yet: {}",
                lib.name
            ));
        }
    }

    create_archive(&file_list, metadata.stub_or_full(), out_filename);
}

fn link_exe(
    sess: &Session,
    crate_type: CrateType,
    out_filename: &Path,
    compiled_modules: &CompiledModules,
    crate_info: &CrateInfo,
    outputs: &OutputFilenames,
    disambiguated_crate_name_for_dumps: &OsStr,
) {
    let mut objects = Vec::new();
    let mut rlibs = Vec::new();
    for obj in compiled_modules
        .modules
        .iter()
        .filter_map(|m| m.object.as_ref())
    {
        objects.push(obj.clone());
    }

    link_local_crate_native_libs_and_dependent_crate_libs(&mut rlibs, sess, crate_type, crate_info);

    let cg_args = CodegenArgs::from_session(sess);

    let target = SpirvTarget::parse_target(sess.opts.target_triple.tuple())
        .expect("parsing should fail earlier");
    // this removes the `.json` in `.spv.json`, from `out_filename`.
    let out_path_spv = out_filename.with_extension("");
    // this replaces the `.spv` with a target-specific file extension, like `.wgsl` for `naga-wgsl`
    let out_path_spv = out_path_spv.with_extension(target.file_extension());

    let link_result = do_link(
        sess,
        &cg_args,
        &objects,
        &rlibs,
        outputs,
        disambiguated_crate_name_for_dumps,
    );
    let compile_result = match link_result {
        linker::LinkResult::SingleModule(module) => {
            let entry_points = entry_points(&module);
            post_link_single_module(sess, &cg_args, target, *module, &out_path_spv, None);
            CompileResult {
                entry_points,
                module: ModuleResult::SingleModule(out_path_spv),
            }
        }
        linker::LinkResult::MultipleModules {
            file_stem_to_entry_name_and_module,
        } => {
            let out_dir = out_path_spv.with_extension("spvs");
            if !out_dir.is_dir() {
                std::fs::create_dir_all(&out_dir).unwrap();
            }

            let entry_name_to_file_path: BTreeMap<_, _> = file_stem_to_entry_name_and_module
                .into_iter()
                .map(|(file_stem, (entry_name, module))| {
                    let mut out_file_name = file_stem;
                    out_file_name.push(".spv");
                    let out_file_path = out_dir.join(out_file_name);
                    post_link_single_module(
                        sess,
                        &cg_args,
                        target,
                        module,
                        &out_file_path,
                        Some(disambiguated_crate_name_for_dumps),
                    );
                    (entry_name, out_file_path)
                })
                .collect();
            CompileResult {
                entry_points: entry_name_to_file_path.keys().cloned().collect(),
                module: ModuleResult::MultiModule(entry_name_to_file_path),
            }
        }
    };

    let file = File::create(out_filename).unwrap();
    // FIXME(eddyb) move this functionality into `rustc_codegen_spirv_types`.
    rustc_codegen_spirv_types::serde_json::to_writer(BufWriter::new(file), &compile_result)
        .unwrap();
}

fn entry_points(module: &rspirv::dr::Module) -> Vec<String> {
    module
        .entry_points
        .iter()
        .filter(|inst| inst.class.opcode == rspirv::spirv::Op::EntryPoint)
        .map(|inst| inst.operands[2].unwrap_literal_string().to_string())
        .collect()
}

fn post_link_single_module(
    sess: &Session,
    cg_args: &CodegenArgs,
    target: SpirvTarget,
    module: Module,
    out_filename: &Path,
    dump_prefix: Option<&OsStr>,
) {
    cg_args.do_disassemble(&module);
    let spv_binary = module.assemble();

    if let Some(dir) = &cg_args.dump_post_link {
        // FIXME(eddyb) rename `filename` with `file_path` to make this less confusing.
        let out_filename_file_name = out_filename.file_name().unwrap();
        let dump_path = match dump_prefix {
            Some(prefix) => dir.join(prefix).with_extension(out_filename_file_name),
            None => dir.join(out_filename_file_name),
        };
        std::fs::write(dump_path, spirv_tools::binary::from_binary(&spv_binary)).unwrap();
    }

    let val_options = spirv_tools::val::ValidatorOptions {
        relax_struct_store: cg_args.relax_struct_store,
        relax_logical_pointer: cg_args.relax_logical_pointer,
        before_legalization: false,
        relax_block_layout: cg_args.relax_block_layout,
        uniform_buffer_standard_layout: cg_args.uniform_buffer_standard_layout,
        scalar_block_layout: cg_args.scalar_block_layout,
        skip_block_layout: cg_args.skip_block_layout,
        max_limits: vec![],
    };
    let opt_options = spirv_tools::opt::Options {
        validator_options: Some(val_options.clone()),
        max_id_bound: None,
        preserve_bindings: cg_args.linker_opts.preserve_bindings,
        preserve_spec_constants: false,
    };

    let mut spv_binary = if sess.opts.optimize != OptLevel::No {
        if cg_args.run_spirv_opt {
            let _timer = sess.timer("link_spirv_opt");
            do_spirv_opt(sess, spv_binary, out_filename, opt_options)
        } else {
            sess.dcx().warn(format!(
                "`spirv-opt` should have ran (optlevel={:?}) but was disabled by `--no-spirv-opt`",
                sess.opts.optimize
            ));
            spv_binary
        }
    } else {
        spv_binary
    };

    if cg_args.run_spirv_val {
        do_spirv_val(sess, &spv_binary, out_filename, val_options);
    }

    // This is after both `spirv-opt` and `spirv-val`, so that they can use names in error messages.
    if sess.opts.debuginfo == DebugInfo::None && cg_args.spirv_metadata == SpirvMetadata::None {
        let _timer = sess.timer("link_strip_debug_info");
        strip_debug_info(&mut spv_binary);
    }

    let binary = {
        let _transpile_timer = sess.timer("link_transpile");
        match transpile(sess, target, cg_args, &spv_binary) {
            Ok(e) => e,
            Err(_) => return,
        }
    };

    {
        let save_modules_timer = sess.timer("link_save_modules");
        if let Err(e) = std::fs::write(out_filename, binary) {
            let mut err = sess
                .dcx()
                .struct_err("failed to serialize spirv-binary to disk");
            err.note(format!("module `{}`", out_filename.display()));
            err.note(format!("I/O error: {e:#}"));
            err.emit();
        }

        drop(save_modules_timer);
    }
}

/// Remove names, source locations and everything else that has no effect on what the module does.
fn strip_debug_info(spv_binary: &mut Vec<u32>) {
    const HEADER_LEN: usize = 5;

    fn instructions(mut words: &[u32]) -> impl Iterator<Item = (Option<Op>, &[u32])> {
        iter::from_fn(move || {
            let first_word = *words.first()?;
            let inst = words.split_off(..(first_word >> 16) as usize)?;
            Some((Op::from_u32(first_word & 0xffff), inst))
        })
    }

    let (header, words) = spv_binary.split_at(HEADER_LEN);

    // Strings can also be arguments of extended instructions, like the format string of `debugPrintf`
    let used_by_ext_insts = instructions(words)
        .filter(|&(op, _)| op == Some(Op::ExtInst))
        .flat_map(|(_, inst)| &inst[5..])
        .copied()
        .collect::<FxHashSet<_>>();

    let mut stripped = header.to_vec();
    for (op, inst) in instructions(words) {
        let keep = match op {
            Some(Op::String) => used_by_ext_insts.contains(&inst[1]),
            Some(
                Op::Source
                | Op::SourceContinued
                | Op::SourceExtension
                | Op::Name
                | Op::MemberName
                | Op::ModuleProcessed
                | Op::Line
                | Op::NoLine,
            ) => false,
            _ => true,
        };
        if keep {
            stripped.extend(inst);
        }
    }
    *spv_binary = stripped;
}

fn do_spirv_opt(
    sess: &Session,
    spv_binary: Vec<u32>,
    filename: &Path,
    options: spirv_tools::opt::Options,
) -> Vec<u32> {
    use spirv_tools::{
        error,
        opt::{self, Optimizer},
    };

    let target = SpirvTarget::parse_env(sess.target.options.env.desc()).unwrap();
    let mut optimizer = opt::create(Some(target.to_spirv_tools()));

    match sess.opts.optimize {
        OptLevel::No => {}
        OptLevel::Less | OptLevel::More | OptLevel::Aggressive => {
            optimizer.register_performance_passes();
        }
        OptLevel::Size | OptLevel::SizeMin => {
            optimizer.register_size_passes();
        }
    }

    optimizer.register_pass(opt::Passes::EliminateDeadConstant);

    let result = optimizer.optimize(
        &spv_binary,
        &mut |msg: error::Message| {
            use error::MessageLevel as Level;

            // TODO: Adds spans here? Not sure how useful with binary, but maybe?

            let mut err = match msg.level {
                // We have to manually construct this after `forget_guarantee` was removed in
                // <https://github.com/rust-lang/rust/commit/2cd14bc9394ca6675e08d02c02c5f9abfa813616>
                Level::Error | Level::Fatal | Level::InternalError => {
                    Diag::new(sess.dcx(), rustc_errors::Level::Error, msg.message)
                }
                Level::Warning => sess.dcx().struct_warn(msg.message),
                Level::Info | Level::Debug => sess.dcx().struct_note(msg.message),
            };

            err.note(format!("module `{}`", filename.display()));
            err.emit();
        },
        Some(options),
    );

    match result {
        Ok(spirv_tools::binary::Binary::OwnedU32(words)) => words,
        Ok(binary) => binary.as_words().to_vec(),
        Err(e) => {
            let mut err = sess.dcx().struct_warn(e.to_string());
            err.note("spirv-opt failed, leaving as unoptimized");
            err.note(format!("module `{}`", filename.display()));
            err.emit();
            spv_binary
        }
    }
}

fn do_spirv_val(
    sess: &Session,
    spv_binary: &[u32],
    filename: &Path,
    options: spirv_tools::val::ValidatorOptions,
) {
    use spirv_tools::val::{self, Validator};

    let target = SpirvTarget::parse_env(sess.target.options.env.desc()).unwrap();
    let validator = val::create(Some(target.to_spirv_tools()));

    if let Err(e) = validator.validate(spv_binary, Some(options)) {
        let mut err = sess.dcx().struct_err(e.to_string());
        err.note("spirv-val failed");
        err.note(format!("module `{}`", filename.display()));
        err.emit();
    }
}

fn link_local_crate_native_libs_and_dependent_crate_libs(
    rlibs: &mut Vec<PathBuf>,
    sess: &Session,
    crate_type: CrateType,
    crate_info: &CrateInfo,
) {
    if sess.opts.unstable_opts.link_native_libraries {
        add_local_native_libraries(sess, crate_info);
    }
    add_upstream_rust_crates(sess, rlibs, crate_info, crate_type);
    if sess.opts.unstable_opts.link_native_libraries {
        add_upstream_native_libraries(sess, crate_info, crate_type);
    }
}

fn add_local_native_libraries(sess: &Session, crate_info: &CrateInfo) {
    let relevant_libs = crate_info
        .used_libraries
        .iter()
        .filter(|l| relevant_lib(sess, l));
    assert_eq!(relevant_libs.count(), 0);
}

fn add_upstream_rust_crates(
    sess: &Session,
    rlibs: &mut Vec<PathBuf>,
    crate_info: &CrateInfo,
    crate_type: CrateType,
) {
    let data = crate_info
        .dependency_formats
        .get(&crate_type)
        .expect("failed to find crate type in dependency format list");
    for &cnum in &crate_info.used_crates {
        let src = &crate_info.used_crate_source[&cnum];
        match data[cnum] {
            Linkage::NotLinked | Linkage::IncludedFromDylib => {}
            Linkage::Static => rlibs.push(src.rlib.as_ref().unwrap().clone()),
            //Linkage::Dynamic => rlibs.push(src.dylib.as_ref().unwrap().0.clone()),
            Linkage::Dynamic => {
                sess.dcx().err("TODO: Linkage::Dynamic not supported yet");
            }
        }
    }
}

fn add_upstream_native_libraries(sess: &Session, crate_info: &CrateInfo, crate_type: CrateType) {
    let data = crate_info
        .dependency_formats
        .get(&crate_type)
        .expect("failed to find crate type in dependency format list");

    for &cnum in &crate_info.used_crates {
        for lib in crate_info.native_libraries[&cnum].iter() {
            if !relevant_lib(sess, lib) {
                continue;
            }
            match lib.kind {
                NativeLibKind::Static {
                    bundle: Some(false),
                    ..
                } if data[cnum] != Linkage::Static => {}

                NativeLibKind::Static {
                    bundle: None | Some(true),
                    ..
                } => {}

                _ => sess.dcx().fatal(format!(
                    "`NativeLibKind::{:?}` (name={:?}) not supported yet",
                    lib.kind, lib.name
                )),
            }
        }
    }
}

// FIXME(eddyb) upstream has code like this already, maybe we can reuse most of it?
// (see `compiler/rustc_codegen_ssa/src/back/link.rs`)
fn relevant_lib(sess: &Session, lib: &NativeLib) -> bool {
    match lib.cfg {
        Some(ref cfg) => eval_config_entry(sess, cfg).as_bool(),
        None => true,
    }
}

fn create_archive(files: &[&Path], metadata: &[u8], out_filename: &Path) {
    let files_with_names = files.iter().map(|file| {
        (
            file,
            file.file_name()
                .unwrap()
                .to_str()
                .expect("archive file names should be valid ASCII/UTF-8"),
        )
    });
    let out_file = File::create(out_filename).unwrap();
    let mut builder = GnuBuilder::new(
        out_file,
        iter::once(METADATA_FILENAME)
            .chain(files_with_names.clone().map(|(_, name)| name))
            .map(|name| name.as_bytes().to_vec())
            .collect(),
    );
    builder
        .append(
            &Header::new(METADATA_FILENAME.as_bytes().to_vec(), metadata.len() as u64),
            metadata,
        )
        .unwrap();

    let mut filenames = FxHashSet::default();
    filenames.insert(METADATA_FILENAME);
    for (file, name) in files_with_names {
        assert!(
            filenames.insert(name),
            "Duplicate filename in archive: {:?}",
            file.file_name().unwrap()
        );

        // NOTE(eddyb) we can't use `append_path` or `append_file`, as they
        // record too much metadata by default (mtime/UID/GID, at least),
        // which is determintal to reproducible build artifacts, but also
        // can misbehave in environments with high UIDs/GIDs (see #889).
        let file = File::open(file).unwrap();
        let header = Header::new(name.as_bytes().to_vec(), file.metadata().unwrap().len());
        // NOTE(eddyb) either `fs::File`, or the result of `fs::read`, could fit
        // here, but `fs::File` has specialized file->file copying on some OSes.
        builder.append(&header, file).unwrap();
    }
    builder.into_inner().unwrap();
}

// HACK(eddyb) hiding the actual implementation to avoid `rspirv::dr::Loader`
// being hardcoded (as future work may need to customize it for various reasons).
pub fn with_rspirv_loader<E>(
    f: impl FnOnce(&mut dyn rspirv::binary::Consumer) -> Result<(), E>,
) -> Result<rspirv::dr::Module, E> {
    let mut loader = rspirv::dr::Loader::new();
    f(&mut loader)?;
    Ok(loader.module())
}

/// This is the actual guts of linking: the rest of the link-related functions are just digging through rustc's
/// shenanigans to collect all the object files we need to link.
fn do_link(
    sess: &Session,
    cg_args: &CodegenArgs,
    objects: &[PathBuf],
    rlibs: &[PathBuf],
    outputs: &OutputFilenames,
    disambiguated_crate_name_for_dumps: &OsStr,
) -> linker::LinkResult {
    let load_modules_timer = sess.timer("link_load_modules");

    let mut modules = Vec::new();
    let mut add_module = |file_name: &OsStr, bytes: &[u8]| {
        let module =
            with_rspirv_loader(|loader| rspirv::binary::parse_bytes(bytes, loader)).unwrap();
        if let Some(dir) = &cg_args.dump_pre_link {
            // FIXME(eddyb) is it a good idea to re-`assemble` the `rspirv::dr`
            // module, or should this just save the original bytes?
            std::fs::write(
                dir.join(file_name).with_extension("spv"),
                spirv_tools::binary::from_binary(&module.assemble()),
            )
            .unwrap();
        }
        modules.push(module);
    };

    // `objects` are the plain obj files we need to link - usually produced by the final crate.
    for obj in objects {
        add_module(obj.file_name().unwrap(), &std::fs::read(obj).unwrap());
    }

    // `rlibs` are archive files we've created in `create_archive`, usually produced by crates that are being
    // referenced. We need to unpack them and add the modules inside.
    for rlib in rlibs {
        let mut archive = Archive::new(File::open(rlib).unwrap());
        while let Some(entry) = archive.next_entry() {
            let mut entry = entry.unwrap();
            if entry.header().identifier() != METADATA_FILENAME.as_bytes() {
                // std::fs::read adds 1 to the size, so do the same here - see comment:
                // https://github.com/rust-lang/rust/blob/72868e017bdade60603a25889e253f556305f996/library/std/src/fs.rs#L200-L202
                let mut bytes = Vec::with_capacity(entry.header().size() as usize + 1);
                entry.read_to_end(&mut bytes).unwrap();

                let file_name = std::str::from_utf8(entry.header().identifier()).unwrap();
                add_module(OsStr::new(file_name), &bytes);
            }
        }
    }

    drop(load_modules_timer);

    // Do the link...
    let link_result = linker::link(
        sess,
        modules,
        &cg_args.linker_opts,
        outputs,
        disambiguated_crate_name_for_dumps,
    );

    if let Ok(v) = link_result {
        v
    } else {
        sess.dcx().abort_if_errors();
        bug!("Linker errored, but no error reported");
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rspirv::binary::Disassemble;
    use spirv_tools::assembler::{self, Assembler};

    #[test]
    fn strip_debug_info_keeps_strings_used_by_ext_insts() {
        let spirv = r#"
            OpCapability Shader
            OpExtension "SPV_KHR_non_semantic_info"
            %1 = OpExtInstImport "NonSemantic.DebugPrintf"
            OpMemoryModel Logical GLSL450
            OpEntryPoint GLCompute %main "main"
            OpExecutionMode %main LocalSize 1 1 1
            %file = OpString "main.rs"
            %format = OpString "value: %u"
            OpSource Unknown 0 %file "fn main() {}"
            OpName %main "main"
            OpName %struct "Struct"
            OpMemberName %struct 0 "field"
            OpModuleProcessed "test"
            %void = OpTypeVoid
            %fn = OpTypeFunction %void
            %u32 = OpTypeInt 32 0
            %struct = OpTypeStruct %u32
            %value = OpConstant %u32 1
            %main = OpFunction %void None %fn
            %entry = OpLabel
            OpLine %file 1 2
            %2 = OpExtInst %void %1 1 %format %value
            OpNoLine
            OpReturn
            OpFunctionEnd"#;
        let assembled = assembler::create(None)
            .assemble(spirv, assembler::AssemblerOptions::default())
            .unwrap();

        let mut spv_binary = assembled.as_words().to_vec();
        strip_debug_info(&mut spv_binary);

        let module =
            with_rspirv_loader(|loader| rspirv::binary::parse_words(&spv_binary, loader)).unwrap();
        let [string] = &module.debug_string_source[..] else {
            panic!("one string must remain:\n{}", module.disassemble());
        };
        assert_eq!(string.operands[0].unwrap_literal_string(), "value: %u");
        assert!(module.debug_names.is_empty());
        assert!(module.debug_module_processed.is_empty());
        assert_eq!(module.types_global_values.len(), 5);
        let block = &module.functions[0].blocks[0];
        assert_eq!(
            block
                .instructions
                .iter()
                .map(|inst| inst.class.opcode)
                .collect::<Vec<_>>(),
            [Op::ExtInst, Op::Return]
        );
    }
}

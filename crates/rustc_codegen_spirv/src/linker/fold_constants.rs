//! Fold instructions with constant operands and branches with constant conditions.
//!
//! `Builder` already folds operations on constants, but a lot of constants are only discovered by
//! the linker: arguments of inlined functions and values going through variables until `mem2reg`.
//! For example, every `state[i]` in a function called with literal `i` has a bounds check comparing
//! two constants, together with a block that panics.
//!
//! This runs on unstructured control-flow, where removing a branch doesn't require dealing with
//! merge blocks, and everything after it has a lot less code to process.

use super::simple_passes::{block_ordering_pass, outgoing_edges};
use rspirv::dr::{Function, Instruction, ModuleHeader, Operand};
use rspirv::spirv::{Op, Word};
use rustc_data_structures::fx::{FxHashMap, FxHashSet};

/// Integer and boolean constants of the module.
#[derive(Default)]
pub struct Constants {
    /// Width and signedness of integer types
    int_types: FxHashMap<Word, (u32, bool)>,
    bool_types: FxHashSet<Word>,
    /// Type and zero-extended value of constants
    values: FxHashMap<Word, (Word, u64)>,
    ids: FxHashMap<(Word, u64), Word>,
    /// Subset of `values` that `mem2reg` needs for access chains
    pub u32_values: FxHashMap<Word, u32>,
    composites: FxHashMap<Word, Vec<Word>>,
    types: FxHashMap<Word, Word>,
}

impl Constants {
    pub fn collect(types_global_values: &[Instruction]) -> Self {
        let mut constants = Self::default();
        for inst in types_global_values {
            let Some(id) = inst.result_id else {
                continue;
            };
            match inst.class.opcode {
                Op::TypeInt => {
                    let width = inst.operands[0].unwrap_literal_bit32();
                    let signed = inst.operands[1].unwrap_literal_bit32() != 0;
                    if width <= 64 {
                        constants.int_types.insert(id, (width, signed));
                    }
                }
                Op::TypeBool => {
                    constants.bool_types.insert(id);
                }
                Op::Constant => {
                    let ty = inst.result_type.unwrap();
                    if let Some(&(width, _)) = constants.int_types.get(&ty) {
                        let value = match inst.operands[0] {
                            Operand::LiteralBit32(value) => u64::from(value),
                            Operand::LiteralBit64(value) => value,
                            _ => continue,
                        };
                        constants.insert(id, ty, value & mask(width));
                    }
                }
                Op::ConstantTrue => constants.insert(id, inst.result_type.unwrap(), 1),
                Op::ConstantFalse => constants.insert(id, inst.result_type.unwrap(), 0),
                Op::ConstantComposite => {
                    let components = inst.operands.iter().map(Operand::unwrap_id_ref).collect();
                    constants.composites.insert(id, components);
                }
                _ => {}
            }
            if let Some(ty) = inst.result_type {
                constants.types.insert(id, ty);
            }
        }
        constants
    }

    fn insert(&mut self, id: Word, ty: Word, value: u64) {
        self.values.insert(id, (ty, value));
        self.ids.entry((ty, value)).or_insert(id);
        if self.int_types.get(&ty) == Some(&(32, false)) {
            self.u32_values.insert(id, value as u32);
        }
    }

    /// Get the constant with a zero-extended `value`, or create one if it doesn't exist yet.
    fn get_or_insert(
        &mut self,
        header: &mut ModuleHeader,
        types_global_values: &mut Vec<Instruction>,
        ty: Word,
        value: u64,
    ) -> Word {
        if let Some(&id) = self.ids.get(&(ty, value)) {
            return id;
        }
        let id = super::id(header);
        let (op, operands) = match self.int_types.get(&ty) {
            Some(&(64, _)) => (Op::Constant, vec![Operand::LiteralBit64(value)]),
            // Literals of narrow signed integers are sign-extended to 32 bits
            Some(&(width, true)) => {
                let value = sign_extend(value, width) as u32;
                (Op::Constant, vec![Operand::LiteralBit32(value)])
            }
            Some(_) => (Op::Constant, vec![Operand::LiteralBit32(value as u32)]),
            None if value != 0 => (Op::ConstantTrue, vec![]),
            None => (Op::ConstantFalse, vec![]),
        };
        types_global_values.push(Instruction::new(op, Some(ty), Some(id), operands));
        self.insert(id, ty, value);
        self.types.insert(id, ty);
        id
    }
}

fn mask(width: u32) -> u64 {
    u64::MAX >> (64 - width)
}

fn sign_extend(value: u64, width: u32) -> i64 {
    let shift = 64 - width;
    ((value << shift) as i64) >> shift
}

enum Folded {
    /// The result is the same as another value
    Value(Word),
    /// The result is a constant of the result type
    Constant(u64),
}

/// Returns `true` if anything was changed.
pub fn fold_constants(
    header: &mut ModuleHeader,
    types_global_values: &mut Vec<Instruction>,
    constants: &mut Constants,
    func: &mut Function,
) -> bool {
    let mut any_changes = false;
    loop {
        let mut rewrites = FxHashMap::default();
        let mut types = func
            .parameters
            .iter()
            .chain(func.blocks.iter().flat_map(|block| &block.instructions))
            .filter_map(|inst| Some((inst.result_id?, inst.result_type?)))
            .collect::<FxHashMap<_, _>>();

        for block in &mut func.blocks {
            block.instructions.retain_mut(|inst| {
                rewrite_operands(&rewrites, inst);
                let (Some(result_id), Some(ty)) = (inst.result_id, inst.result_type) else {
                    return true;
                };
                let id = match fold_inst(constants, &types, inst, result_id, ty) {
                    Some(Folded::Value(id)) => id,
                    Some(Folded::Constant(value)) => {
                        let id = constants.get_or_insert(header, types_global_values, ty, value);
                        types.insert(id, ty);
                        id
                    }
                    None => return true,
                };
                rewrites.insert(result_id, id);
                false
            });
        }

        // `OpPhi`s can use values that are defined (and folded) later
        for block in &mut func.blocks {
            for inst in &mut block.instructions {
                rewrite_operands(&rewrites, inst);
            }
        }

        let cfg_changed = fold_branches(constants, func);
        if cfg_changed {
            super::inline::fuse_trivial_branches(func);
            block_ordering_pass(func);
        }
        if rewrites.is_empty() && !cfg_changed {
            break;
        }
        any_changes = true;
    }
    any_changes
}

fn rewrite_operands(rewrites: &FxHashMap<Word, Word>, inst: &mut Instruction) {
    for operand in &mut inst.operands {
        if let Some(id) = operand.id_ref_any_mut() {
            while let Some(&new_id) = rewrites.get(id) {
                *id = new_id;
            }
        }
    }
}

fn fold_inst(
    constants: &Constants,
    types: &FxHashMap<Word, Word>,
    inst: &Instruction,
    result_id: Word,
    ty: Word,
) -> Option<Folded> {
    let id = |i: usize| inst.operands.get(i)?.id_ref_any();
    let type_of = |id: Word| types.get(&id).or_else(|| constants.types.get(&id)).copied();
    // Operands with different signedness are allowed, in which case the type changes too
    let same_type = |i: usize| {
        let id = id(i)?;
        (type_of(id)? == ty).then_some(Folded::Value(id))
    };
    let value = |i: usize| Some(constants.values.get(&id(i)?)?.1);
    let bool = |value: bool| Some(Folded::Constant(u64::from(value)));

    match inst.class.opcode {
        Op::Phi => {
            let mut values = inst
                .operands
                .chunks(2)
                .map(|incoming| incoming[0].unwrap_id_ref())
                .filter(|&value| value != result_id);
            let first = values.next()?;
            return values
                .all(|value| value == first)
                .then_some(Folded::Value(first));
        }
        Op::Select => {
            if id(1)? == id(2)? {
                return Some(Folded::Value(id(1)?));
            }
            return Some(Folded::Value(id(if value(0)? != 0 { 1 } else { 2 })?));
        }
        Op::CompositeExtract => {
            let mut composite = id(0)?;
            for index in &inst.operands[1..] {
                let index = index.unwrap_literal_bit32() as usize;
                composite = *constants.composites.get(&composite)?.get(index)?;
            }
            return Some(Folded::Value(composite));
        }
        Op::LogicalNot => return bool(value(0)? == 0),
        Op::LogicalAnd | Op::LogicalOr => {
            let absorbing = u64::from(inst.class.opcode == Op::LogicalOr);
            return match (value(0), value(1)) {
                (Some(value), _) | (_, Some(value)) if value == absorbing => {
                    Some(Folded::Constant(absorbing))
                }
                (Some(_), _) => same_type(1),
                (_, Some(_)) => same_type(0),
                _ => None,
            };
        }
        Op::LogicalEqual => return bool(value(0)? == value(1)?),
        Op::LogicalNotEqual => return bool(value(0)? != value(1)?),
        _ => {}
    }

    // Everything else is only about scalar integers
    let operand_type = type_of(id(0)?)?;
    let &(width, _) = constants.int_types.get(&operand_type)?;
    let signed = |i: usize| Some(sign_extend(value(i)?, width));

    match inst.class.opcode {
        Op::IEqual if id(0) == id(1) => return bool(true),
        Op::INotEqual if id(0) == id(1) => return bool(false),
        Op::IEqual => return bool(value(0)? == value(1)?),
        Op::INotEqual => return bool(value(0)? != value(1)?),
        Op::ULessThan if value(1) == Some(0) => return bool(false),
        Op::ULessThan => return bool(value(0)? < value(1)?),
        Op::ULessThanEqual => return bool(value(0)? <= value(1)?),
        Op::UGreaterThan => return bool(value(0)? > value(1)?),
        Op::UGreaterThanEqual => return bool(value(0)? >= value(1)?),
        Op::SLessThan => return bool(signed(0)? < signed(1)?),
        Op::SLessThanEqual => return bool(signed(0)? <= signed(1)?),
        Op::SGreaterThan => return bool(signed(0)? > signed(1)?),
        Op::SGreaterThanEqual => return bool(signed(0)? >= signed(1)?),
        _ => {}
    }

    let &(result_width, _) = constants.int_types.get(&ty)?;
    let integer = |value: u64| Some(Folded::Constant(value & mask(result_width)));

    match inst.class.opcode {
        Op::Bitcast if operand_type == ty => return same_type(0),
        Op::Bitcast if width == result_width => return integer(value(0)?),
        Op::UConvert => return integer(value(0)?),
        Op::SConvert => return integer(signed(0)? as u64),
        Op::Not => return integer(!value(0)?),
        Op::SNegate => return integer(value(0)?.wrapping_neg()),
        _ => {}
    }

    match (inst.class.opcode, value(0), value(1)) {
        (Op::IAdd, Some(a), Some(b)) => integer(a.wrapping_add(b)),
        (Op::ISub, Some(a), Some(b)) => integer(a.wrapping_sub(b)),
        (Op::IMul, Some(a), Some(b)) => integer(a.wrapping_mul(b)),
        (Op::UDiv, Some(a), Some(b)) if b != 0 => integer(a / b),
        (Op::UMod, Some(a), Some(b)) if b != 0 => integer(a % b),
        (Op::BitwiseAnd, Some(a), Some(b)) => integer(a & b),
        (Op::BitwiseOr, Some(a), Some(b)) => integer(a | b),
        (Op::BitwiseXor, Some(a), Some(b)) => integer(a ^ b),
        (Op::ShiftLeftLogical, Some(a), Some(b)) if b < u64::from(width) => integer(a << b),
        (Op::ShiftRightLogical, Some(a), Some(b)) if b < u64::from(width) => integer(a >> b),
        (Op::ShiftRightArithmetic, Some(_), Some(b)) if b < u64::from(width) => {
            integer((signed(0)? >> b) as u64)
        }

        // Operations with a neutral element return the other operand
        (Op::IAdd | Op::BitwiseOr | Op::BitwiseXor, Some(0), _) | (Op::IMul, Some(1), _) => {
            same_type(1)
        }
        (
            Op::IAdd
            | Op::ISub
            | Op::BitwiseOr
            | Op::BitwiseXor
            | Op::ShiftLeftLogical
            | Op::ShiftRightLogical
            | Op::ShiftRightArithmetic,
            _,
            Some(0),
        )
        | (Op::IMul | Op::UDiv, _, Some(1)) => same_type(0),
        (Op::IMul | Op::BitwiseAnd, Some(0), _) | (Op::IMul | Op::BitwiseAnd, _, Some(0)) => {
            integer(0)
        }
        _ => None,
    }
}

/// Replace branches where only one target is possible, removing everything unreachable due to that.
fn fold_branches(constants: &Constants, func: &mut Function) -> bool {
    let mut changed = false;
    for block in &mut func.blocks {
        let terminator = block.instructions.last_mut().unwrap();
        let value = |operand: &Operand| {
            let id = operand.unwrap_id_ref();
            constants.values.get(&id).map(|&(_, value)| value)
        };
        let target = match terminator.class.opcode {
            Op::BranchConditional if terminator.operands[1] == terminator.operands[2] => {
                Some(&terminator.operands[1])
            }
            Op::BranchConditional => value(&terminator.operands[0])
                .map(|value| &terminator.operands[if value != 0 { 1 } else { 2 }]),
            Op::Switch => value(&terminator.operands[0]).map(|value| {
                terminator.operands[2..]
                    .chunks(2)
                    .find(|case| match case[0] {
                        Operand::LiteralBit32(case) => u64::from(case) == value,
                        Operand::LiteralBit64(case) => case == value,
                        _ => unreachable!(),
                    })
                    .map_or(&terminator.operands[1], |case| &case[1])
            }),
            _ => None,
        };
        if let Some(target) = target {
            *terminator = Instruction::new(Op::Branch, None, None, vec![target.clone()]);
            changed = true;
        }
    }
    if !changed {
        return false;
    }

    // Removes unreachable blocks
    block_ordering_pass(func);

    let edges = func
        .blocks
        .iter()
        .flat_map(|block| {
            let label = block.label_id().unwrap();
            outgoing_edges(block).map(move |target| (label, target))
        })
        .collect::<FxHashSet<_>>();
    for block in &mut func.blocks {
        let label = block.label_id().unwrap();
        for inst in &mut block.instructions {
            if inst.class.opcode == Op::Phi {
                inst.operands = inst
                    .operands
                    .chunks(2)
                    .filter(|incoming| edges.contains(&(incoming[1].unwrap_id_ref(), label)))
                    .flatten()
                    .cloned()
                    .collect();
            }
        }
    }
    true
}

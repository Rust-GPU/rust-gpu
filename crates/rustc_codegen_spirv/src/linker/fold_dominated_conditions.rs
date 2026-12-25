//! Fold branches with conditions that are implied by other branches or by the range of values.
//!
//! The main purpose is removing bounds checks (and other checks leading to panics) that can't fail:
//! ```ignore
//! if i < a.len() { a[i] } else { 0 }
//! for i in 0..a.len() { s += a[i]; }
//! a[i % a.len()]
//! ```
//!
//! Everything is expressed as `lhs < rhs`, which can be known in two ways:
//! * Branching on a condition means it is known in all blocks dominated by the target of the branch,
//!   see [`Analysis::fact()`]
//! * The largest possible value of `lhs` is less than `rhs`, see [`Analysis::max()`]
//!
//! This runs on unstructured control-flow, where removing a branch doesn't require dealing with
//! merge blocks.

use super::mem2reg::compute_idom;
use super::simple_passes::{block_ordering_pass, outgoing_edges};
use rspirv::dr::{Block, Function, Instruction, Module, Operand};
use rspirv::spirv::{BuiltIn, Decoration, ExecutionMode, Op, Word};
use rustc_data_structures::fx::{FxHashMap, FxHashSet};
use smallvec::SmallVec;

/// Limit for the number of steps when looking for the largest possible value.
const MAX_STEPS: usize = 256;

/// Blocks must be in reverse post-order, see `block_ordering_pass`.
///
/// Returns `true` if anything was changed.
pub fn fold_dominated_conditions(module: &mut Module) -> bool {
    let globals = Globals::collect(module);
    let mut any_changes = false;
    for func in &mut module.functions {
        // Removing blocks can make other blocks have a single predecessor, revealing more facts
        while func.blocks.len() > 1 && !has_merge_instructions(func) {
            let folded = Analysis::new(&globals, func).foldable_conditions();
            if folded.is_empty() {
                break;
            }
            fold_branches(func, folded);
            any_changes = true;
        }
    }
    any_changes
}

/// Structured control-flow at this point can only come from `asm!`, merge blocks there can be
/// unreachable while still being necessary.
fn has_merge_instructions(func: &Function) -> bool {
    func.blocks
        .iter()
        .flat_map(|block| &block.instructions)
        .any(|inst| matches!(inst.class.opcode, Op::SelectionMerge | Op::LoopMerge))
}

/// Replace conditional branches at the end of blocks with unconditional ones.
fn fold_branches(func: &mut Function, folded: Vec<(usize, bool)>) {
    for (block_idx, condition) in folded {
        let terminator = func.blocks[block_idx].instructions.last_mut().unwrap();
        let target = terminator.operands[if condition { 1 } else { 2 }].clone();
        *terminator = Instruction::new(Op::Branch, None, None, vec![target]);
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
        for phi in &mut block.instructions {
            if phi.class.opcode == Op::Phi {
                phi.operands = phi
                    .operands
                    .chunks(2)
                    .filter(|incoming| edges.contains(&(incoming[1].unwrap_id_ref(), label)))
                    .flatten()
                    .cloned()
                    .collect();
            }
        }
    }
}

#[derive(Default)]
struct Globals {
    int_widths: FxHashMap<Word, u32>,
    /// Zero-extended values of integer constants
    constants: FxHashMap<Word, u64>,
    /// `true` and `false`
    bools: FxHashMap<Word, bool>,
    composites: FxHashMap<Word, Vec<Word>>,
    types: FxHashMap<Word, Instruction>,
    /// Types of constants and variables
    type_of: FxHashMap<Word, Word>,
    undefs: FxHashSet<Word>,
    /// Workgroup size of entry-points, the largest one if there are several
    local_size: Option<[u32; 3]>,
    local_invocation_ids: FxHashSet<Word>,
}

impl Globals {
    fn collect(module: &Module) -> Self {
        let mut globals = Self::default();
        for inst in &module.types_global_values {
            let Some(id) = inst.result_id else {
                continue;
            };
            if let Some(ty) = inst.result_type {
                globals.type_of.insert(id, ty);
            } else {
                globals.types.insert(id, inst.clone());
            }
            match inst.class.opcode {
                Op::TypeInt => {
                    let width = inst.operands[0].unwrap_literal_bit32();
                    if width <= 64 {
                        globals.int_widths.insert(id, width);
                    }
                }
                Op::Constant => {
                    if let Some(&width) = globals.int_widths.get(&inst.result_type.unwrap()) {
                        let value = match inst.operands[0] {
                            Operand::LiteralBit32(value) => u64::from(value),
                            Operand::LiteralBit64(value) => value,
                            _ => continue,
                        };
                        // Literals of narrow signed integers are sign-extended
                        globals.constants.insert(id, value & type_max(width));
                    }
                }
                Op::ConstantTrue => {
                    globals.bools.insert(id, true);
                }
                Op::ConstantFalse => {
                    globals.bools.insert(id, false);
                }
                Op::ConstantComposite => {
                    let components = inst.operands.iter().map(Operand::unwrap_id_ref).collect();
                    globals.composites.insert(id, components);
                }
                Op::Undef => {
                    globals.undefs.insert(id);
                }
                _ => {}
            }
        }

        for inst in &module.annotations {
            if inst.class.opcode == Op::Decorate
                && inst.operands[1] == Operand::Decoration(Decoration::BuiltIn)
                && inst.operands[2] == Operand::BuiltIn(BuiltIn::LocalInvocationId)
            {
                globals
                    .local_invocation_ids
                    .insert(inst.operands[0].unwrap_id_ref());
            }
        }
        let local_sizes = module
            .execution_modes
            .iter()
            .filter(|inst| inst.operands[1] == Operand::ExecutionMode(ExecutionMode::LocalSize))
            .map(|inst| [2, 3, 4].map(|i| inst.operands[i].unwrap_literal_bit32()));
        // These take precedence over `LocalSize` and can depend on specialization constants
        let has_other_local_sizes = module
            .execution_modes
            .iter()
            .any(|inst| inst.operands[1] == Operand::ExecutionMode(ExecutionMode::LocalSizeId))
            || module.annotations.iter().any(|inst| {
                inst.operands.last() == Some(&Operand::BuiltIn(BuiltIn::WorkgroupSize))
            });
        if !has_other_local_sizes {
            globals.local_size =
                local_sizes.reduce(|a, b| [a[0].max(b[0]), a[1].max(b[1]), a[2].max(b[2])]);
        }

        globals
    }
}

fn type_max(width: u32) -> u64 {
    u64::MAX >> (64 - width)
}

/// Scalar value, possibly nested in a composite.
///
/// `Range` and `Option` are typically never taken apart, so this is necessary for `for` loops.
#[derive(Clone, PartialEq, Eq, Hash)]
struct Value {
    id: Word,
    indices: SmallVec<[u32; 2]>,
}

/// `lhs < rhs`, both are unsigned.
#[derive(Clone, PartialEq, Eq)]
struct LessThan {
    lhs: Value,
    rhs: Value,
}

struct Analysis<'a> {
    globals: &'a Globals,
    blocks: &'a [Block],
    /// Definitions together with the index of the block they are in
    defs: FxHashMap<Word, (usize, &'a Instruction)>,
    label_to_idx: FxHashMap<Word, usize>,
    /// Range of numbers for each block, one block dominates another if its range contains the other
    dominated: Vec<(usize, usize)>,
    /// Blocks which can only be reached if the condition has a specific value
    known_conditions: FxHashMap<Word, Vec<(usize, bool)>>,
    /// Comparisons used as conditions of branches by both of their operands
    comparisons: FxHashMap<Value, Vec<(Word, LessThan, bool)>>,
}

impl<'a> Analysis<'a> {
    /// Blocks must be in reverse post-order without unreachable blocks.
    fn new(globals: &'a Globals, func: &'a Function) -> Self {
        let blocks = &func.blocks[..];
        let label_to_idx = blocks
            .iter()
            .enumerate()
            .map(|(block_idx, block)| (block.label_id().unwrap(), block_idx))
            .collect::<FxHashMap<_, _>>();
        let defs = blocks
            .iter()
            .enumerate()
            .flat_map(|(block_idx, block)| {
                block
                    .instructions
                    .iter()
                    .filter_map(move |inst| Some((inst.result_id?, (block_idx, inst))))
            })
            // Always dominate everything, just like the first block
            .chain(
                func.parameters
                    .iter()
                    .map(|inst| (inst.result_id.unwrap(), (0, inst))),
            )
            .collect();

        let mut preds = vec![Vec::new(); blocks.len()];
        for (block_idx, block) in blocks.iter().enumerate() {
            for target in outgoing_edges(block) {
                preds[label_to_idx[&target]].push(block_idx);
            }
        }
        let idom = compute_idom(&preds, &vec![true; blocks.len()]);
        // Dominators always come before blocks they dominate, so sizes of subtrees can be calculated
        // in reverse, after which every subtree gets its own range of numbers
        let mut subtree_sizes = vec![1; blocks.len()];
        for block_idx in (1..blocks.len()).rev() {
            subtree_sizes[idom[block_idx].unwrap()] += subtree_sizes[block_idx];
        }
        let mut dominated = vec![(0, 0); blocks.len()];
        let mut next_number = vec![1; blocks.len()];
        for block_idx in 0..blocks.len() {
            let start = if block_idx == 0 {
                0
            } else {
                let parent = idom[block_idx].unwrap();
                let start = next_number[parent];
                next_number[parent] += subtree_sizes[block_idx];
                start
            };
            dominated[block_idx] = (start, start + subtree_sizes[block_idx]);
            next_number[block_idx] = start + 1;
        }

        let mut analysis = Self {
            globals,
            blocks,
            defs,
            label_to_idx,
            dominated,
            known_conditions: FxHashMap::default(),
            comparisons: FxHashMap::default(),
        };
        for (block_idx, preds) in preds.iter().enumerate() {
            let &[pred] = &preds[..] else {
                continue;
            };
            let Some([condition, if_true, if_false]) = analysis.conditional_branch(pred) else {
                continue;
            };
            if if_true == if_false {
                continue;
            }
            let is_true = analysis.label_to_idx[&if_true] == block_idx;
            let (condition, is_true) = analysis.without_negation(condition, is_true);
            let known_blocks = analysis.known_conditions.entry(condition).or_default();
            known_blocks.push((block_idx, is_true));
            if known_blocks.len() == 1
                && let Some((less_than, negated)) = analysis.comparison(condition)
            {
                for operand in [&less_than.lhs, &less_than.rhs] {
                    analysis
                        .comparisons
                        .entry(operand.clone())
                        .or_default()
                        .push((condition, less_than.clone(), negated));
                }
            }
        }
        analysis
    }

    /// Returns condition and labels of both targets if the block ends with a conditional branch.
    fn conditional_branch(&self, block_idx: usize) -> Option<[Word; 3]> {
        let terminator = self.blocks[block_idx].instructions.last().unwrap();
        (terminator.class.opcode == Op::BranchConditional)
            .then(|| [0, 1, 2].map(|i| terminator.operands[i].unwrap_id_ref()))
    }

    /// Returns indices of blocks ending with conditional branches that always go the same way.
    fn foldable_conditions(&self) -> Vec<(usize, bool)> {
        (0..self.blocks.len())
            .filter_map(|block_idx| {
                let [condition, _, _] = self.conditional_branch(block_idx)?;
                Some((block_idx, self.eval(block_idx, condition)?))
            })
            .collect()
    }

    fn dominates(&self, a: usize, b: usize) -> bool {
        let (start, end) = self.dominated[a];
        (start..end).contains(&self.dominated[b].0)
    }

    /// Value of the condition in a specific block that is known from branching on it.
    fn fact(&self, block_idx: usize, condition: Word) -> Option<bool> {
        self.known_conditions
            .get(&condition)?
            .iter()
            .find(|&&(known_block, _)| self.dominates(known_block, block_idx))
            .map(|&(_, is_true)| is_true)
    }

    fn without_negation(&self, mut condition: Word, mut is_true: bool) -> (Word, bool) {
        while let Some((_, inst)) = self.defs.get(&condition)
            && inst.class.opcode == Op::LogicalNot
        {
            condition = inst.operands[0].unwrap_id_ref();
            is_true = !is_true;
        }
        (condition, is_true)
    }

    /// Evaluate a condition in a specific block.
    fn eval(&self, block_idx: usize, condition: Word) -> Option<bool> {
        let (condition, if_true) = self.without_negation(condition, true);
        let value = self
            .globals
            .bools
            .get(&condition)
            .copied()
            .or_else(|| self.fact(block_idx, condition))
            .or_else(|| {
                let (less_than, negated) = self.comparison(condition)?;
                Some(self.eval_less_than(block_idx, &less_than)? != negated)
            })?;
        Some(value == if_true)
    }

    fn eval_less_than(&self, block_idx: usize, less_than: &LessThan) -> Option<bool> {
        let LessThan { lhs, rhs } = less_than;
        // The same comparison was already done by a different instruction
        let known = self.comparisons.get(lhs).into_iter().flatten().find_map(
            |(condition, other, negated)| {
                (other == less_than).then(|| Some(self.fact(block_idx, *condition)? != *negated))?
            },
        );
        if known.is_some() {
            return known;
        }
        if let Some(rhs) = self.constant(rhs)
            && self.max(block_idx, lhs, &mut Search::default()) < rhs
        {
            return Some(true);
        }
        if let Some(lhs) = self.constant(lhs)
            && self.max(block_idx, rhs, &mut Search::default()) <= lhs
        {
            return Some(false);
        }
        None
    }

    /// Returns the comparison and whether its result is negated.
    fn comparison(&self, condition: Word) -> Option<(LessThan, bool)> {
        let (_, inst) = self.defs.get(&condition)?;
        let (swapped, negated) = match inst.class.opcode {
            Op::ULessThan => (false, false),
            Op::UGreaterThan => (true, false),
            Op::ULessThanEqual => (true, true),
            Op::UGreaterThanEqual => (false, true),
            _ => return None,
        };
        let [lhs, rhs] = [0, 1].map(|i| self.operand(inst, i));
        let (lhs, rhs) = (lhs?, rhs?);
        let less_than = if swapped {
            LessThan { lhs: rhs, rhs: lhs }
        } else {
            LessThan { lhs, rhs }
        };
        Some((less_than, negated))
    }

    fn operand(&self, inst: &Instruction, i: usize) -> Option<Value> {
        Some(self.resolve(Value {
            id: inst.operands.get(i)?.id_ref_any()?,
            indices: SmallVec::new(),
        }))
    }

    fn constant(&self, value: &Value) -> Option<u64> {
        self.globals.constants.get(&value.id).copied()
    }

    /// Find where the value originally comes from.
    fn resolve(&self, value: Value) -> Value {
        let value = self.resolve_composites(value);
        if !self.is_phi(&value) {
            return value;
        }
        // If `OpPhi`s only ever get one value or each other, then they are always the same as that value,
        // like the end of a range that doesn't change throughout the loop
        let mut only_source = None;
        let mut visited = FxHashSet::default();
        let mut queue = vec![value.clone()];
        while let Some(phi) = queue.pop() {
            if !visited.insert(phi.clone()) {
                continue;
            }
            for (_, source) in self.phi_incoming(&phi) {
                if self.is_phi(&source) {
                    queue.push(source);
                } else if *only_source.get_or_insert_with(|| source.clone()) != source {
                    return value;
                }
            }
        }
        only_source.unwrap_or(value)
    }

    /// Look through construction of composites.
    fn resolve_composites(&self, mut value: Value) -> Value {
        while let Some((&first, rest)) = value.indices.split_first() {
            // Indices can be out of range in code that is never executed
            if let Some(components) = self.globals.composites.get(&value.id) {
                let Some(&component) = components.get(first as usize) else {
                    break;
                };
                value = Value {
                    id: component,
                    indices: rest.into(),
                };
                continue;
            }
            let Some((_, inst)) = self.defs.get(&value.id) else {
                break;
            };
            match inst.class.opcode {
                // Vectors can also be constructed from other vectors
                Op::CompositeConstruct
                    if self.globals.types[&inst.result_type.unwrap()].class.opcode
                        != Op::TypeVector =>
                {
                    let Some(component) = inst.operands.get(first as usize) else {
                        break;
                    };
                    value = Value {
                        id: component.unwrap_id_ref(),
                        indices: rest.into(),
                    };
                }
                Op::CompositeInsert => {
                    let inserted = literals(&inst.operands[2..]);
                    if inserted.len() > value.indices.len() {
                        break;
                    }
                    value = match value.indices.strip_prefix(&inserted[..]) {
                        Some(rest) => Value {
                            id: inst.operands[0].unwrap_id_ref(),
                            indices: rest.into(),
                        },
                        None => Value {
                            id: inst.operands[1].unwrap_id_ref(),
                            indices: value.indices,
                        },
                    };
                }
                Op::CompositeExtract => {
                    let mut indices = literals(&inst.operands[1..]);
                    indices.extend_from_slice(&value.indices);
                    value = Value {
                        id: inst.operands[0].unwrap_id_ref(),
                        indices,
                    };
                }
                _ => break,
            }
        }
        if value.indices.is_empty()
            && let Some((_, inst)) = self.defs.get(&value.id)
            && inst.class.opcode == Op::CompositeExtract
        {
            return self.resolve_composites(Value {
                id: inst.operands[0].unwrap_id_ref(),
                indices: literals(&inst.operands[1..]),
            });
        }
        value
    }

    fn is_phi(&self, value: &Value) -> bool {
        self.defs
            .get(&value.id)
            .is_some_and(|(_, inst)| inst.class.opcode == Op::Phi)
    }

    /// Returns indices of preceding blocks together with values that `OpPhi` has when coming from them.
    fn phi_incoming(&self, phi: &Value) -> impl Iterator<Item = (usize, Value)> {
        let (_, inst) = self.defs[&phi.id];
        inst.operands.chunks(2).map(|incoming| {
            let value = self.resolve_composites(Value {
                id: incoming[0].unwrap_id_ref(),
                indices: phi.indices.clone(),
            });
            (self.label_to_idx[&incoming[1].unwrap_id_ref()], value)
        })
    }

    fn is_undef(&self, value: &Value) -> bool {
        self.globals.undefs.contains(&value.id)
            || self
                .defs
                .get(&value.id)
                .is_some_and(|(_, inst)| inst.class.opcode == Op::Undef)
    }

    fn type_of(&self, value: &Value) -> Option<Word> {
        let mut ty = match self.defs.get(&value.id) {
            Some((_, inst)) => inst.result_type?,
            None => *self.globals.type_of.get(&value.id)?,
        };
        for &index in &value.indices {
            let inst = self.globals.types.get(&ty)?;
            ty = match inst.class.opcode {
                Op::TypeStruct => inst.operands.get(index as usize)?.unwrap_id_ref(),
                Op::TypeArray | Op::TypeVector => inst.operands[0].unwrap_id_ref(),
                _ => return None,
            };
        }
        Some(ty)
    }

    /// The largest possible value in a specific block, treating it as an unsigned integer.
    fn max(&self, block_idx: usize, value: &Value, search: &mut Search) -> u64 {
        if let Some(constant) = self.constant(value) {
            return constant;
        }
        let Some(&width) = self
            .type_of(value)
            .and_then(|ty| self.globals.int_widths.get(&ty))
        else {
            return u64::MAX;
        };
        let type_max = type_max(width);
        if search.steps == MAX_STEPS || search.visiting.contains(value) {
            return type_max;
        }
        search.steps += 1;
        search.visiting.push(value.clone());

        let mut max = self
            .max_from_def(block_idx, value, type_max, search)
            .map_or(type_max, |max| max.min(type_max));
        for (condition, LessThan { lhs, rhs }, negated) in
            self.comparisons.get(value).into_iter().flatten()
        {
            let Some(is_true) = self.fact(block_idx, *condition) else {
                continue;
            };
            let is_less_than = is_true != *negated;
            if is_less_than && lhs == value {
                max = max.min(self.max(block_idx, rhs, search).saturating_sub(1));
            } else if !is_less_than && rhs == value {
                max = max.min(self.max(block_idx, lhs, search));
            }
        }

        search.visiting.pop();
        max
    }

    /// The largest possible value based on how it is calculated.
    fn max_from_def(
        &self,
        block_idx: usize,
        value: &Value,
        type_max: u64,
        search: &mut Search,
    ) -> Option<u64> {
        let (_, inst) = self.defs.get(&value.id)?;
        match inst.class.opcode {
            Op::Phi => {
                return self
                    .phi_incoming(value)
                    // Depending on undefined values, like contents of `Option` for `None`, is not
                    // possible in Rust without causing undefined behavior, and staying the same
                    // doesn't add any new values
                    .filter(|(_, incoming)| incoming != value && !self.is_undef(incoming))
                    .map(|(pred, incoming)| self.max(pred, &self.resolve(incoming), search))
                    .max();
            }
            Op::Load
                if self
                    .globals
                    .local_invocation_ids
                    .contains(&inst.operands[0].unwrap_id_ref()) =>
            {
                let local_size = self.globals.local_size?;
                let &size = local_size.get(*value.indices.first()? as usize)?;
                return Some(u64::from(size).saturating_sub(1));
            }
            _ if !value.indices.is_empty() => return None,
            _ => {}
        }

        let constant = |i| self.constant(&self.operand(inst, i)?);
        let mut max = |i| Some(self.max(block_idx, &self.operand(inst, i)?, search));
        match inst.class.opcode {
            Op::BitwiseAnd => Some(max(0)?.min(max(1)?)),
            Op::UMod => Some(max(0)?.min(max(1)?.saturating_sub(1))),
            Op::UDiv => max(0)?.checked_div(constant(1)?),
            Op::ShiftRightLogical => max(0)?.checked_shr(u32::try_from(constant(1)?).ok()?),
            // Nothing is known if the result can wrap around
            Op::IAdd => max(0)?.checked_add(max(1)?).filter(|&max| max <= type_max),
            Op::IMul => max(0)?.checked_mul(max(1)?).filter(|&max| max <= type_max),
            Op::ShiftLeftLogical => max(0)?
                .checked_mul(1_u64.checked_shl(u32::try_from(constant(1)?).ok()?)?)
                .filter(|&max| max <= type_max),
            Op::UConvert => max(0),
            _ => None,
        }
    }
}

/// State of a search for the largest possible value.
#[derive(Default)]
struct Search {
    steps: usize,
    /// Values that are being evaluated already, nothing is assumed about those
    visiting: Vec<Value>,
}

fn literals(operands: &[Operand]) -> SmallVec<[u32; 2]> {
    operands.iter().map(Operand::unwrap_literal_bit32).collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Run `fold_dominated_conditions` on a function (taking two `u32`
    /// parameters, `%x` and `%n`) and return whether its only `OpUnreachable`
    /// block (`%panic`, standing in for a panic) was removed as unreachable.
    #[track_caller]
    fn panic_removed(body: &str) -> bool {
        let src = format!(
            "OpCapability Shader
            OpMemoryModel Logical Simple
            %void = OpTypeVoid
            %bool = OpTypeBool
            %u32 = OpTypeInt 32 0
            %fn_ty = OpTypeFunction %void %u32 %u32
            %u32_0 = OpConstant %u32 0
            %u32_1 = OpConstant %u32 1
            %u32_3 = OpConstant %u32 3
            %u32_4 = OpConstant %u32 4
            %u32_8 = OpConstant %u32 8
            %u32_16 = OpConstant %u32 16
            %u32_17 = OpConstant %u32 17
            %u32_32 = OpConstant %u32 32
            %u32_max_minus_15 = OpConstant %u32 4294967280
            %pair = OpTypeStruct %u32 %u32
            %undef_pair = OpUndef %pair
            %u32_100 = OpConstant %u32 100
            %true = OpConstantTrue %bool
            %false = OpConstantFalse %bool
            %i8 = OpTypeInt 8 1
            %i8_m1 = OpConstant %i8 -1
            %u8 = OpTypeInt 8 0
            %u8_255 = OpConstant %u8 255
            %u32_256 = OpConstant %u32 256
            %f = OpFunction %void None %fn_ty
            %x = OpFunctionParameter %u32
            %n = OpFunctionParameter %u32
            %entry = OpLabel
            {body}
            %panic = OpLabel
            OpUnreachable
            %exit = OpLabel
            OpReturn
            OpFunctionEnd"
        );
        use spirv_tools::assembler::{self, Assembler as _};
        let spv = assembler::create(None)
            .assemble(&src, assembler::AssemblerOptions::default())
            .unwrap();
        let mut module = crate::link::with_rspirv_loader(|loader| {
            rspirv::binary::parse_bytes(AsRef::<[u8]>::as_ref(&spv), loader)
        })
        .unwrap();

        let count_unreachable = |module: &Module| {
            module.functions[0]
                .blocks
                .iter()
                .filter(|b| b.instructions.last().unwrap().class.opcode == Op::Unreachable)
                .count()
        };
        assert_eq!(count_unreachable(&module), 1);
        block_ordering_pass(&mut module.functions[0]);
        fold_dominated_conditions(&mut module);
        count_unreachable(&module) == 0
    }

    /// `if x < n { if x < n { .. } else { panic } }`, i.e. a check repeated.
    #[test]
    fn repeated_check() {
        assert!(panic_removed(
            "%c = OpULessThan %bool %x %n
            OpBranchConditional %c %body %exit
            %body = OpLabel
            %c2 = OpULessThan %bool %x %n
            OpBranchConditional %c2 %exit %panic"
        ));
    }

    /// `if x >= n { return } if x < n { .. } else { panic }`.
    #[test]
    fn opposite_check() {
        assert!(panic_removed(
            "%c = OpUGreaterThanEqual %bool %x %n
            OpBranchConditional %c %exit %body
            %body = OpLabel
            %c2 = OpULessThan %bool %x %n
            OpBranchConditional %c2 %exit %panic"
        ));
    }

    /// The check isn't on every path to the second check.
    #[test]
    fn non_dominating_check() {
        assert!(!panic_removed(
            "%c = OpULessThan %bool %x %n
            OpBranchConditional %c %body %join
            %body = OpLabel
            OpBranch %join
            %join = OpLabel
            %c2 = OpULessThan %bool %x %n
            OpBranchConditional %c2 %exit %panic"
        ));
    }

    /// `if x < 4 { x < 8 } else { .. }` (upper bound from a known comparison).
    #[test]
    fn smaller_bound() {
        assert!(panic_removed(
            "%c = OpULessThan %bool %x %u32_4
            OpBranchConditional %c %body %exit
            %body = OpLabel
            %c2 = OpULessThan %bool %x %u32_8
            OpBranchConditional %c2 %exit %panic"
        ));
    }

    /// `if x <= 8 { x < 8 }` is off by one.
    #[test]
    fn off_by_one_bound() {
        assert!(!panic_removed(
            "%c = OpULessThanEqual %bool %x %u32_8
            OpBranchConditional %c %body %exit
            %body = OpLabel
            %c2 = OpULessThan %bool %x %u32_8
            OpBranchConditional %c2 %exit %panic"
        ));
    }

    /// `x & 3 < 4` and `x % 4 < 4` (upper bounds from arithmetic).
    #[test]
    fn arithmetic_bounds() {
        assert!(panic_removed(
            "%masked = OpBitwiseAnd %u32 %x %u32_3
            %c = OpULessThan %bool %masked %u32_4
            OpBranchConditional %c %body %panic
            %body = OpLabel
            %rem = OpUMod %u32 %x %u32_4
            %c2 = OpULessThan %bool %rem %u32_4
            OpBranchConditional %c2 %exit %panic"
        ));
        // `x % 8 < 4` doesn't hold.
        assert!(!panic_removed(
            "%rem = OpUMod %u32 %x %u32_8
            %c = OpULessThan %bool %rem %u32_4
            OpBranchConditional %c %exit %panic"
        ));
    }

    /// `(x % 32) + (u32::MAX - 15)` wraps around (to values below 16) sometimes.
    #[test]
    fn wrapping_add() {
        assert!(!panic_removed(
            "%rem = OpUMod %u32 %x %u32_32
            %sum = OpIAdd %u32 %rem %u32_max_minus_15
            %c = OpULessThan %bool %sum %u32_16
            OpBranchConditional %c %exit %panic"
        ));
    }

    /// The shape of `for i in 0..end { a[i] }` (with `a: [T; 16]`), using the
    /// `Option<usize>` returned by `Range::next` (as a `(discriminant, value)`
    /// pair, merged by `OpPhi`s), and the loop-invariant `end` of the `Range`.
    fn range_loop(end: &str) -> String {
        format!(
            "%init = OpCompositeConstruct %pair %u32_0 {end}
            OpBranch %header
            %header = OpLabel
            %range = OpPhi %pair %init %entry %range_next %latch
            %start = OpCompositeExtract %u32 %range 0
            %range_end = OpCompositeExtract %u32 %range 1
            %has_next = OpULessThan %bool %start %range_end
            OpBranchConditional %has_next %some %none
            %some = OpLabel
            %start_plus_1 = OpIAdd %u32 %start %u32_1
            %range_some = OpCompositeInsert %pair %start_plus_1 %range 0
            %opt_some = OpCompositeConstruct %pair %u32_1 %start
            OpBranch %join
            %none = OpLabel
            %opt_none = OpCompositeInsert %pair %u32_0 %undef_pair 0
            OpBranch %join
            %join = OpLabel
            %range_next = OpPhi %pair %range_some %some %range %none
            %opt = OpPhi %pair %opt_some %some %opt_none %none
            %discriminant = OpCompositeExtract %u32 %opt 0
            %i = OpCompositeExtract %u32 %opt 1
            %is_some = OpINotEqual %bool %discriminant %u32_0
            OpBranchConditional %is_some %check %exit
            %check = OpLabel
            %in_bounds = OpULessThan %bool %i %u32_16
            OpBranchConditional %in_bounds %latch %panic
            %latch = OpLabel
            OpBranch %header"
        )
    }

    #[test]
    fn range_loop_in_bounds() {
        assert!(panic_removed(&range_loop("%u32_16")));
    }

    #[test]
    fn range_loop_out_of_bounds() {
        assert!(!panic_removed(&range_loop("%u32_17")));
        assert!(!panic_removed(&range_loop("%n")));
    }

    /// Only the initial value is out of bounds, and it is only checked in later iterations.
    #[test]
    fn initial_value_out_of_bounds() {
        assert!(!panic_removed(
            "OpBranch %header
            %header = OpLabel
            %i = OpPhi %u32 %u32_100 %entry %i_next %latch
            %is_first = OpPhi %bool %true %entry %false %latch
            OpBranchConditional %is_first %latch %check
            %check = OpLabel
            %in_bounds = OpULessThan %bool %i %u32_16
            OpBranchConditional %in_bounds %reset %panic
            %reset = OpLabel
            %c = OpULessThan %bool %x %n
            OpBranchConditional %c %latch %exit
            %latch = OpLabel
            %i_next = OpPhi %u32 %i %header %u32_3 %reset
            OpBranch %header"
        ));
    }

    /// Values of `OpPhi`s are from the previous iteration when they're used by other `OpPhi`s.
    #[test]
    fn swapped_phis() {
        assert!(!panic_removed(
            "OpBranch %header
            %header = OpLabel
            %a = OpPhi %u32 %u32_0 %entry %b %latch
            %b = OpPhi %u32 %u32_100 %entry %u32_3 %latch
            %in_bounds = OpULessThan %bool %a %u32_16
            OpBranchConditional %in_bounds %latch %panic
            %latch = OpLabel
            %c = OpULessThan %bool %x %n
            OpBranchConditional %c %header %exit"
        ));
        assert!(panic_removed(
            "OpBranch %header
            %header = OpLabel
            %a = OpPhi %u32 %u32_0 %entry %b %latch
            %b = OpPhi %u32 %u32_1 %entry %u32_3 %latch
            %in_bounds = OpULessThan %bool %a %u32_16
            OpBranchConditional %in_bounds %latch %panic
            %latch = OpLabel
            %c = OpULessThan %bool %x %n
            OpBranchConditional %c %header %exit"
        ));
    }

    /// `x >= 256` says nothing about `x as u8`.
    #[test]
    fn truncation() {
        assert!(!panic_removed(
            "%c = OpUGreaterThanEqual %bool %x %u32_256
            OpBranchConditional %c %body %exit
            %body = OpLabel
            %truncated = OpUConvert %u8 %x
            %c2 = OpUGreaterThanEqual %bool %truncated %u8_255
            OpBranchConditional %c2 %exit %panic"
        ));
    }

    /// `x as u8 < 255` doesn't hold, even though the literal of `-1_i8` is sign-extended.
    #[test]
    fn narrow_signed_constant() {
        assert!(!panic_removed(
            "%truncated = OpUConvert %i8 %x
            %c = OpULessThan %bool %truncated %i8_m1
            OpBranchConditional %c %exit %panic"
        ));
    }

    /// A bound that is only known in one of the branches doesn't apply after them.
    #[test]
    fn bound_after_merge() {
        let source = |other: &str| {
            format!(
                "%c = OpULessThan %bool %x %u32_4
                OpBranchConditional %c %small %join
                %small = OpLabel
                OpBranch %join
                %join = OpLabel
                %i = OpPhi %u32 {other} %entry %x %small
                %c2 = OpULessThan %bool %i %u32_4
                OpBranchConditional %c2 %exit %panic"
            )
        };
        assert!(panic_removed(&source("%u32_3")));
        assert!(!panic_removed(&source("%u32_4")));
        assert!(!panic_removed(&source("%x")));
    }

    /// `if 3 < 2 { [x, n][3] }`, invalid index is fine as long as it is never used.
    #[test]
    fn invalid_index_in_dead_code() {
        assert!(panic_removed(
            "%composite = OpCompositeConstruct %pair %x %n
            %never = OpULessThan %bool %u32_3 %u32_1
            OpBranchConditional %never %dead %join
            %dead = OpLabel
            %invalid = OpCompositeExtract %u32 %composite 3
            OpBranch %join
            %join = OpLabel
            %i = OpPhi %u32 %u32_0 %entry %invalid %dead
            %c = OpULessThan %bool %i %u32_4
            OpBranchConditional %c %exit %panic"
        ));
    }
}

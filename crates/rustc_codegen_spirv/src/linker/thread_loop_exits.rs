//! Leave loops with a direct branch to the merge block, instead of going through the back-edge.
//!
//! Rust `for` loops go through `Option`: `Iterator::next()` picks `Some`/`None`, then `match` checks
//! which of them it was. SPIR-T loops can also only be left from the back-edge, so everything else
//! becomes (nested) selections. The result is that all loops look like this:
//! ```text
//! loop {
//!     let next = if i < n { (1, i) } else { (0, undef) };
//!     if next.0 != 0 { body(next.1) }
//!     if !(next.0 != 0) { break }
//! }
//! ```
//!
//! Drivers don't see through that, which prevents them from finding induction variables and trip
//! counts, and leaves the condition to be checked several times at runtime. This pass adds the exit
//! one would have written by hand:
//! ```text
//! loop {
//!     let next = if i < n { (1, i) } else { break };
//!     if next.0 != 0 { body(next.1) }
//!     if !(next.0 != 0) { break }
//! }
//! ```
//! Remaining checks are always true after that and are easy to remove for `spirv-opt` and drivers.
//!
//! This is a special case of jump threading. For every unconditional branch inside of a loop, the
//! path following it is evaluated using values which are known when arriving from that specific
//! block. When such path has no side effects and ends up in the loop's merge block, branch goes there
//! directly. Leaving a loop from arbitrarily nested selections is allowed by structured control-flow
//! rules, hence there is no need to duplicate or restructure anything.

use super::dce::instruction_is_pure;
use super::simple_passes::outgoing_edges;
use rspirv::dr::{Block, Function, Instruction, Module, ModuleHeader, Operand};
use rspirv::spirv::{Op, Word};
use rustc_data_structures::fx::{FxHashMap, FxHashSet, FxIndexMap};

pub fn thread_loop_exits(module: &mut Module) {
    let header = module.header.as_mut().unwrap();
    let globals = module
        .types_global_values
        .iter()
        .filter_map(|inst| Some((inst.result_id?, inst)))
        .collect::<FxHashMap<_, _>>();

    for func in &mut module.functions {
        // Structurization can leave unreachable merge blocks behind, values used there don't have to
        // be available, so such blocks must not be taken into account
        let entry = func.blocks[0].label_id().unwrap();
        let reachable = reachable_blocks(&blocks_by_label(func), entry, None);

        // Outer loops come before the ones nested in them. Processing inner loops first means values
        // leaving several loops are handled one loop at a time.
        let mut nested_loops = FxHashSet::default();
        for block_idx in (0..func.blocks.len()).rev() {
            let block = &func.blocks[block_idx];
            if let Some((merge, continue_target)) = loop_merge(block)
                && reachable.contains(&block.label_id().unwrap())
            {
                let body = reachable_blocks(
                    &blocks_by_label(func),
                    block.label_id().unwrap(),
                    Some(merge),
                );
                if let Some(exits) = LoopExits::find(
                    &globals,
                    func,
                    &reachable,
                    &body,
                    |label| label != continue_target && !nested_loops.contains(&label),
                    merge,
                ) {
                    exits.thread(header, func, &reachable, &body, merge);
                }
                nested_loops.extend(body);
            }
        }
    }
}

/// Returns merge block and continue target if `block` is a loop header.
fn loop_merge(block: &Block) -> Option<(Word, Word)> {
    match &block.instructions[..] {
        [.., inst, _] if inst.class.opcode == Op::LoopMerge => Some((
            inst.operands[0].unwrap_id_ref(),
            inst.operands[1].unwrap_id_ref(),
        )),
        _ => None,
    }
}

fn blocks_by_label(func: &Function) -> FxHashMap<Word, &Block> {
    func.blocks
        .iter()
        .map(|block| (block.label_id().unwrap(), block))
        .collect()
}

/// Labels of blocks reachable from the block `from` (including itself) without entering `stop`.
fn reachable_blocks(
    blocks: &FxHashMap<Word, &Block>,
    from: Word,
    stop: Option<Word>,
) -> FxHashSet<Word> {
    let mut reachable = FxHashSet::default();
    let mut queue = vec![from];
    while let Some(label) = queue.pop() {
        if Some(label) != stop && reachable.insert(label) {
            queue.extend(outgoing_edges(blocks[&label]));
        }
    }
    reachable
}

fn phi_value(phi: &Instruction, pred: Word) -> Option<Word> {
    phi.operands
        .chunks(2)
        .find(|incoming| incoming[1].unwrap_id_ref() == pred)
        .map(|incoming| incoming[0].unwrap_id_ref())
}

/// Branch that can go to the merge block of the loop directly.
struct Exit {
    /// Label of the block with the branch
    from: Word,
    /// Current target of the branch
    target: Word,
    /// Values for `LoopExits::escaping`, followed by values for existing `OpPhi`s in the merge block
    incoming: Vec<Word>,
}

struct LoopExits {
    exits: Vec<Exit>,
    /// Values defined in the loop that are used after it, together with their types.
    ///
    /// They will need `OpPhi`s in the merge block, since once there are more ways to reach the merge
    /// block, their definitions might not dominate it anymore.
    escaping: Vec<(Word, Word)>,
    merge_preds: Vec<Word>,
}

impl LoopExits {
    /// Returns `None` if there is nothing to do.
    fn find(
        globals: &FxHashMap<Word, &Instruction>,
        func: &Function,
        reachable: &FxHashSet<Word>,
        body: &FxHashSet<Word>,
        is_candidate: impl Fn(Word) -> bool,
        merge: Word,
    ) -> Option<Self> {
        let blocks = blocks_by_label(func);
        let mut defs = FxHashMap::default();
        let mut preds = FxHashMap::<_, Vec<_>>::default();
        let mut in_switch = FxHashSet::default();
        for block in &func.blocks {
            let label = block.label_id().unwrap();
            if !reachable.contains(&label) {
                continue;
            }
            for inst in &block.instructions {
                if let Some(id) = inst.result_id {
                    defs.insert(id, (label, inst));
                }
            }
            for target in outgoing_edges(block) {
                let preds = preds.entry(target).or_default();
                if preds.last() != Some(&label) {
                    preds.push(label);
                }
            }
            // TODO: Remove `in_switch` once https://github.com/gfx-rs/wgpu/issues/11163 is fixed in all
            //  supported versions of `naga`. Leaving a loop from a nested `OpSwitch` is allowed, but
            //  `naga` turns that into leaving just the switch, which is a miscompilation. Until then
            //  `break` in a `match` still goes through the back-edge.
            if let [.., merge_inst, terminator] = &block.instructions[..]
                && terminator.class.opcode == Op::Switch
                && body.contains(&label)
            {
                let switch_merge = Some(merge_inst.operands[0].unwrap_id_ref());
                for target in outgoing_edges(block) {
                    in_switch.extend(reachable_blocks(&blocks, target, switch_merge));
                }
            }
        }

        let mut escaping = FxIndexMap::default();
        for block in &func.blocks {
            let label = block.label_id().unwrap();
            if !reachable.contains(&label) || body.contains(&label) {
                continue;
            }
            for inst in &block.instructions {
                // `OpPhi`s in the merge block use values at the end of the loop, not after it
                if label == merge && inst.class.opcode == Op::Phi {
                    continue;
                }
                for id in inst.operands.iter().filter_map(Operand::id_ref_any) {
                    if let Some((def_label, def)) = defs.get(&id)
                        && body.contains(def_label)
                    {
                        escaping.insert(id, def.result_type.unwrap());
                    }
                }
            }
        }
        if !escaping.values().all(|&ty| can_be_phi(globals, ty)) {
            return None;
        }
        let escaping = Vec::from_iter(escaping);

        let mut exits = Vec::new();
        for block in &func.blocks {
            let from = block.label_id().unwrap();
            let terminator = block.instructions.last().unwrap();
            if !body.contains(&from)
                || !is_candidate(from)
                || in_switch.contains(&from)
                || terminator.class.opcode != Op::Branch
                || loop_merge(block).is_some()
            {
                continue;
            }
            let target = terminator.operands[0].unwrap_id_ref();
            // Everything has to remain reachable
            if target == merge || preds[&target].len() < 2 {
                continue;
            }

            let mut path = ExitPath {
                globals,
                defs: &defs,
                visited: FxHashSet::default(),
                phis: FxHashMap::default(),
                facts: dominating_facts(&blocks, &preds, from),
            };
            let Some(last) = path.follow(&blocks, merge, from, target) else {
                continue;
            };
            let merge_phis = blocks[&merge]
                .instructions
                .iter()
                .filter(|inst| inst.class.opcode == Op::Phi);
            let incoming = escaping
                .iter()
                .map(|&(id, _)| Some(id))
                .chain(merge_phis.map(|phi| phi_value(phi, last)))
                .map(|id| path.value_at_start(id?))
                .collect::<Option<Vec<_>>>();
            if let Some(incoming) = incoming {
                preds.get_mut(&target).unwrap().retain(|&pred| pred != from);
                exits.push(Exit {
                    from,
                    target,
                    incoming,
                });
            }
        }

        (!exits.is_empty()).then(|| Self {
            exits,
            escaping,
            merge_preds: preds.remove(&merge).unwrap_or_default(),
        })
    }

    fn thread(
        self,
        header: &mut ModuleHeader,
        func: &mut Function,
        reachable: &FxHashSet<Word>,
        body: &FxHashSet<Word>,
        merge: Word,
    ) {
        let mut replacements = FxHashMap::default();
        let mut new_phis = Vec::new();
        for (id, ty) in self.escaping {
            let phi_id = super::id(header);
            replacements.insert(id, phi_id);
            let incoming = self
                .merge_preds
                .iter()
                .flat_map(|&pred| [Operand::IdRef(id), Operand::IdRef(pred)])
                .collect();
            new_phis.push(Instruction::new(Op::Phi, Some(ty), Some(phi_id), incoming));
        }

        for block in &mut func.blocks {
            let label = block.label_id().unwrap();
            if reachable.contains(&label) && !body.contains(&label) {
                for inst in &mut block.instructions {
                    if label == merge && inst.class.opcode == Op::Phi {
                        continue;
                    }
                    for id in inst.operands.iter_mut().filter_map(Operand::id_ref_any_mut) {
                        if let Some(&replacement) = replacements.get(id) {
                            *id = replacement;
                        }
                    }
                }
            }
            if label == merge {
                block.instructions.splice(0..0, new_phis.drain(..));
            }

            for exit in &self.exits {
                if label == exit.from {
                    let terminator = block.instructions.last_mut().unwrap();
                    terminator.operands[0] = Operand::IdRef(merge);
                }
                let phis = block
                    .instructions
                    .iter_mut()
                    .filter(|inst| inst.class.opcode == Op::Phi);
                if label == exit.target {
                    for phi in phis {
                        let i = phi
                            .operands
                            .chunks(2)
                            .position(|incoming| incoming[1].unwrap_id_ref() == exit.from)
                            .unwrap();
                        phi.operands.drain(i * 2..i * 2 + 2);
                    }
                } else if label == merge {
                    for (phi, &value) in phis.zip(&exit.incoming) {
                        phi.operands
                            .extend([Operand::IdRef(value), Operand::IdRef(exit.from)]);
                    }
                }
            }
        }
    }
}

/// Pointers in `OpPhi` need variable pointers, opaque types are not allowed there at all.
fn can_be_phi(globals: &FxHashMap<Word, &Instruction>, ty: Word) -> bool {
    let ty = globals[&ty];
    match ty.class.opcode {
        Op::TypeBool | Op::TypeInt | Op::TypeFloat => true,
        Op::TypeVector | Op::TypeMatrix | Op::TypeArray => {
            can_be_phi(globals, ty.operands[0].unwrap_id_ref())
        }
        Op::TypeStruct => ty
            .operands
            .iter()
            .all(|field| can_be_phi(globals, field.unwrap_id_ref())),
        _ => false,
    }
}

/// Conditions known in the block `label` due to branches dominating it.
///
/// This is what makes `while` loops work, where the same condition is used for the back-edge.
fn dominating_facts(
    blocks: &FxHashMap<Word, &Block>,
    preds: &FxHashMap<Word, Vec<Word>>,
    mut label: Word,
) -> FxHashMap<Word, bool> {
    let mut facts = FxHashMap::default();
    // Loop headers always have several predecessors
    while let Some(&[pred]) = preds.get(&label).map(Vec::as_slice) {
        let terminator = blocks[&pred].instructions.last().unwrap();
        if terminator.class.opcode == Op::BranchConditional {
            let [condition, if_true, if_false] =
                [0, 1, 2].map(|i| terminator.operands[i].unwrap_id_ref());
            if if_true != if_false {
                facts.entry(condition).or_insert(label == if_true);
            }
        }
        label = pred;
    }
    facts
}

/// A path without side effects that starts at a specific edge and ends with leaving the loop.
struct ExitPath<'a> {
    globals: &'a FxHashMap<Word, &'a Instruction>,
    /// Definitions in the function together with labels of blocks they are in
    defs: &'a FxHashMap<Word, (Word, &'a Instruction)>,
    /// Labels of the blocks on the path
    visited: FxHashSet<Word>,
    /// Values of `OpPhi`s on the path
    phis: FxHashMap<Word, Word>,
    /// Values of conditions known at the start of the path
    facts: FxHashMap<Word, bool>,
}

impl ExitPath<'_> {
    /// Follow the edge `from -> to` until reaching the merge block, returns label of the last block.
    fn follow(
        &mut self,
        blocks: &FxHashMap<Word, &Block>,
        merge: Word,
        mut from: Word,
        mut to: Word,
    ) -> Option<Word> {
        while to != merge {
            let block = blocks[&to];
            if loop_merge(block).is_some() || !self.visited.insert(to) {
                return None;
            }

            let (terminator, instructions) = block.instructions.split_last().unwrap();
            let mut phis = Vec::new();
            for inst in instructions {
                match inst.class.opcode {
                    Op::Phi => {
                        let value = phi_value(inst, from)?;
                        // `OpPhi`s in the same block can't observe each other
                        let value = self.phis.get(&value).copied().unwrap_or(value);
                        phis.push((inst.result_id.unwrap(), value));
                    }
                    Op::Line | Op::NoLine | Op::SelectionMerge => {}
                    _ if instruction_is_pure(inst) => {}
                    _ => return None,
                }
            }
            self.phis.extend(phis);

            from = to;
            to = match terminator.class.opcode {
                Op::Branch => terminator.operands[0].unwrap_id_ref(),
                Op::BranchConditional => {
                    let condition = self.eval(terminator.operands[0].unwrap_id_ref(), &[])?;
                    terminator.operands[if condition != 0 { 1 } else { 2 }].unwrap_id_ref()
                }
                _ => return None,
            };
        }
        Some(from)
    }

    /// Returns the value `id` has after following the path, if it is available at its start.
    fn value_at_start(&self, id: Word) -> Option<Word> {
        let id = self.phis.get(&id).copied().unwrap_or(id);
        match self.defs.get(&id) {
            Some((label, _)) if self.visited.contains(label) => None,
            // Everything else that is available at the end of the path is available at its start too
            _ => Some(id),
        }
    }

    /// Evaluate a boolean or a 32-bit integer nested in the value `id` at `indices`.
    fn eval(&self, id: Word, indices: &[u32]) -> Option<u32> {
        if let Some(&value) = self.phis.get(&id) {
            return self.eval(value, indices);
        }
        if let Some(&fact) = self.facts.get(&id) {
            return Some(u32::from(fact));
        }
        let inst = match self.defs.get(&id) {
            Some((_, inst)) => inst,
            None => self.globals.get(&id)?,
        };
        let eval = |i: usize, indices| self.eval(inst.operands.get(i)?.id_ref_any()?, indices);
        let literals = |i: usize| {
            inst.operands[i..]
                .iter()
                .map(Operand::unwrap_literal_bit32)
                .collect::<Vec<_>>()
        };

        match inst.class.opcode {
            Op::ConstantTrue => Some(1),
            Op::ConstantFalse => Some(0),
            Op::Constant if indices.is_empty() => match inst.operands[0] {
                Operand::LiteralBit32(value) => Some(value),
                _ => None,
            },
            Op::CompositeConstruct | Op::ConstantComposite => {
                // Vectors can be constructed from other vectors
                let ty = self.globals.get(&inst.result_type?)?;
                let (&first, rest) = indices.split_first()?;
                (ty.class.opcode != Op::TypeVector).then(|| eval(first as usize, rest))?
            }
            Op::CompositeExtract => {
                let mut nested = literals(1);
                nested.extend(indices);
                eval(0, &nested)
            }
            Op::CompositeInsert => match indices.strip_prefix(&literals(2)[..]) {
                Some(rest) => eval(0, rest),
                None => eval(1, indices),
            },
            Op::Bitcast => eval(0, indices),
            Op::LogicalNot => Some(u32::from(eval(0, &[])? == 0)),
            Op::IEqual => Some(u32::from(eval(0, &[])? == eval(1, &[])?)),
            Op::INotEqual => Some(u32::from(eval(0, &[])? != eval(1, &[])?)),
            _ => None,
        }
    }
}

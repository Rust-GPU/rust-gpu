use super::Builder;
use crate::builder_spirv::{SpirvValue, SpirvValueExt};
use crate::custom_insts;
use crate::spirv_type::SpirvType;
use rspirv::dr::Operand;
use rspirv::spirv::{GlslStd450Op as GLOp, Word};

const GLSL_STD_450: &str = "GLSL.std.450";

/// Manager for OpExtInst/OpExtImport instructions
#[derive(Default)]
pub struct ExtInst {
    /// See `crate::custom_insts` for more details on what this entails.
    custom: Option<Word>,

    glsl: Option<Word>,
}

impl ExtInst {
    pub fn import_custom(&mut self, bx: &Builder<'_, '_>) -> Word {
        if let Some(id) = self.custom {
            id
        } else {
            let id = bx
                .emit_global()
                .ext_inst_import(custom_insts::CUSTOM_EXT_INST_SET.clone());
            self.custom = Some(id);
            id
        }
    }

    pub fn import_glsl(&mut self, bx: &Builder<'_, '_>) -> Word {
        if let Some(id) = self.glsl {
            id
        } else {
            let id = bx.emit_global().ext_inst_import(GLSL_STD_450);
            self.glsl = Some(id);
            id
        }
    }
}

impl<'a, 'tcx> Builder<'a, 'tcx> {
    pub fn custom_inst(
        &mut self,
        result_type: Word,
        inst: custom_insts::CustomInst<Operand>,
    ) -> SpirvValue {
        let custom_ext_inst_set = self.ext_inst.borrow_mut().import_custom(self);
        self.emit()
            .ext_inst(
                result_type,
                None,
                custom_ext_inst_set,
                inst.op() as u32,
                inst.into_operands(),
            )
            .unwrap()
            .with_type(result_type)
    }

    pub fn gl_op(
        &mut self,
        op: GLOp,
        result_type: Word,
        args: impl AsRef<[SpirvValue]>,
    ) -> SpirvValue {
        let args = args.as_ref();
        let glsl = self.ext_inst.borrow_mut().import_glsl(self);
        let result = self
            .emit()
            .ext_inst(
                result_type,
                None,
                glsl,
                op as u32,
                args.iter().map(|a| Operand::IdRef(a.def(self))),
            )
            .unwrap();

        if rejects_f64(op) && self.float_width(result_type) == Some(64) {
            self.zombie(
                result,
                &format!("`{op:?}` is not supported on `f64`, only on `f32` and `f16`"),
            );
        }
        result.with_type(result_type)
    }

    /// The bit width of a float scalar, or of the elements of a float vector.
    fn float_width(&self, ty: Word) -> Option<u32> {
        match self.lookup_type(ty) {
            SpirvType::Float(width) => Some(width),
            SpirvType::Vector { element, .. } => self.float_width(element),
            _ => None,
        }
    }
}

/// GLSL.std.450 ops that only accept 16 and 32-bit floats, not `f64`.
fn rejects_f64(op: GLOp) -> bool {
    use GLOp::*;
    matches!(
        op,
        Radians
            | Degrees
            | Sin
            | Cos
            | Tan
            | Asin
            | Acos
            | Atan
            | Atan2
            | Sinh
            | Cosh
            | Tanh
            | Asinh
            | Acosh
            | Atanh
            | Pow
            | Exp
            | Exp2
            | Log
            | Log2
    )
}

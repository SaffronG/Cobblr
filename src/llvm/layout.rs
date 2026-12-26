//! How Cobblr types are laid out as LLVM types.
//!
//! Tuples and structs are LLVM structs. An enum is `{ i64, [N x i8] }`: the
//! variant's index, then N bytes that hold the fields of whichever variant it
//! is, as an LLVM struct of their own. N is the size of the largest variant,
//! so the layout needs the sizes and alignments LLVM gives these types.
//!
//! The payload is bytes rather than words: LLVM tracks undefined memory byte
//! by byte, so the bytes a small variant leaves unwritten cannot spoil the
//! ones it wrote. The 8-byte tag keeps the payload aligned for any field.

use crate::analysis::typed::{Named, Type, Types};

pub struct Layout<'a> {
    types: &'a Types,
}

impl<'a> Layout<'a> {
    pub fn new(types: &'a Types) -> Self {
        Layout { types }
    }

    /// The LLVM type of a value, a parameter or a return: `void` for unit.
    pub fn llvm(&self, ty: &Type) -> String {
        match ty {
            Type::Unit => "void".to_string(),
            _ => self.member(ty),
        }
    }

    /// The LLVM type of a field. A unit field is an empty struct, so that the
    /// fields keep their indexes.
    pub fn member(&self, ty: &Type) -> String {
        match ty {
            Type::Int32 => "i32".to_string(),
            Type::Int64 => "i64".to_string(),
            Type::Float32 => "float".to_string(),
            Type::Float64 => "double".to_string(),
            Type::Bool => "i1".to_string(),
            Type::Ref(..) | Type::Future(_) | Type::Task(_) => "ptr".to_string(),
            Type::Slice(..) => "{ ptr, i64 }".to_string(),
            Type::Char => "i32".to_string(),
            Type::String | Type::Vec(_) => "{ ptr, i64, i64 }".to_string(),
            Type::BStr => "{ ptr, i64 }".to_string(),
            // The code, and the environment, which is null for a named function.
            Type::Fn(..) => "{ ptr, ptr }".to_string(),
            Type::Unit => "{}".to_string(),
            // Its only value is poison, which any type has.
            Type::Never => "i64".to_string(),
            Type::Tuple(_) | Type::Struct(..) => self.structure(&self.types.fields(ty)),
            Type::Enum(named, args) => {
                format!("{{ i64, [{} x i8] }}", self.payload_size(named, args))
            }
            Type::Param(_) | Type::Error => {
                unreachable!("codegen only sees the types of checked values")
            }
        }
    }

    /// The LLVM struct that holds a variant's fields in an enum's payload.
    pub fn variant(&self, named: &Named, args: &[Type], variant: usize) -> String {
        self.structure(&self.types.variant_fields(named, args, variant))
    }

    fn structure(&self, fields: &[Type]) -> String {
        if fields.is_empty() {
            return "{}".to_string();
        }
        let members: Vec<String> = fields.iter().map(|t| self.member(t)).collect();
        format!("{{ {} }}", members.join(", "))
    }

    fn payload_size(&self, named: &Named, args: &[Type]) -> u64 {
        (0..self.types.enums[named.id].variants.len())
            .map(|v| self.struct_size(&self.types.variant_fields(named, args, v)).0)
            .max()
            .unwrap_or(0)
    }

    /// The size in bytes of a value, as an item of a `Vec` takes it up:
    /// LLVM's allocation size, a multiple of its alignment.
    pub fn item_size(&self, ty: &Type) -> u64 {
        self.size(ty).0
    }

    /// The size and alignment in bytes, as LLVM lays it out on x86-64 and
    /// AArch64.
    fn size(&self, ty: &Type) -> (u64, u64) {
        match ty {
            Type::Bool => (1, 1),
            Type::Int32 | Type::Float32 | Type::Char => (4, 4),
            Type::Int64 | Type::Float64 | Type::Never | Type::Ref(..) | Type::Future(_) | Type::Task(_) => (8, 8),
            Type::Unit => (0, 1),
            Type::String | Type::Vec(_) => (24, 8),
            Type::BStr | Type::Slice(..) | Type::Fn(..) => (16, 8),
            Type::Tuple(_) | Type::Struct(..) => self.struct_size(&self.types.fields(ty)),
            Type::Enum(named, args) => (round_up(8 + self.payload_size(named, args), 8), 8),
            Type::Param(_) | Type::Error => unreachable!(),
        }
    }

    /// C struct layout: each field at the next offset that suits its
    /// alignment, and the whole padded to its largest alignment.
    fn struct_size(&self, fields: &[Type]) -> (u64, u64) {
        let (mut offset, mut align) = (0, 1);
        for field in fields {
            let (size, field_align) = self.size(field);
            offset = round_up(offset, field_align) + size;
            align = align.max(field_align);
        }
        (round_up(offset, align), align)
    }
}

fn round_up(n: u64, to: u64) -> u64 {
    n.div_ceil(to) * to
}

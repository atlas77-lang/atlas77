use super::Printer;
use crate::ast::node::{BindingKind, PatternId, PatternKind, VariantName};

impl Printer<'_> {
    pub(super) fn pattern(&mut self, id: PatternId) {
        let ast = self.ast;
        match &ast.patterns[id].kind {
            PatternKind::Wildcard => self.write("_"),
            PatternKind::Literal { negative, literal } => {
                if *negative {
                    self.write("-");
                }
                self.literal(*literal);
            }
            PatternKind::Bool(value) => {
                self.write(if *value { "true" } else { "false" })
            }
            PatternKind::Path(path) => self.path(path),
            PatternKind::Variant { name, bindings } => {
                match name {
                    VariantName::Shorthand(name) => {
                        self.write(".");
                        self.ident(*name);
                    }
                    VariantName::Path(path) => self.path(path),
                }
                if let Some(bindings) = bindings {
                    self.write("(");
                    self.comma_separated(bindings, |printer, binding| {
                        match binding.kind {
                            BindingKind::Wildcard => printer.write("_"),
                            BindingKind::Name(name) => printer.ident(name),
                            BindingKind::MutableReference(name) => {
                                printer.write("&mut ");
                                printer.ident(name);
                            }
                        }
                    });
                    self.write(")");
                }
            }
            PatternKind::Binding(name) => self.ident(*name),
            PatternKind::Error => self.write("<error>"),
        }
    }
}

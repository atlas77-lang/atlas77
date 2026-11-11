use super::Printer;
use crate::ast::node::{
    FunctionTypeParamKind, GenericArg, GenericArgs, Path, SegmentName,
    TypeExprId, TypeKind,
};

impl Printer<'_> {
    pub(super) fn ty(&mut self, id: TypeExprId) {
        let ast = self.ast;
        match &ast.types[id].kind {
            TypeKind::Primitive(primitive) => {
                self.write(primitive.keyword().text())
            }
            TypeKind::This => self.write("This"),
            TypeKind::Path(path) => self.path(path),
            TypeKind::Pointer { mutable, pointee } => {
                self.write(if *mutable { "*mut " } else { "*" });
                self.ty(*pointee);
            }
            TypeKind::Reference { mutable, referent } => {
                self.write(if *mutable { "&mut " } else { "&" });
                self.ty(*referent);
            }
            TypeKind::Slice { mutable, element } => {
                self.write(if *mutable { "[mut " } else { "[" });
                self.ty(*element);
                self.write("]");
            }
            TypeKind::Array { element, length } => {
                self.write("[");
                self.ty(*element);
                self.write("; ");
                self.expr(*length);
                self.write("]");
            }
            TypeKind::Function { params, result } => {
                self.write("fun(");
                self.comma_separated(params, |printer, param| {
                    match param.kind {
                        FunctionTypeParamKind::Type(ty) => printer.ty(ty),
                        FunctionTypeParamKind::Pack(pack) => {
                            printer.ident(pack);
                            printer.write("...");
                        }
                    }
                });
                self.write(")");
                if let Some(result) = result {
                    self.write(" -> ");
                    self.ty(*result);
                }
            }
            TypeKind::Never => self.write("!"),
            TypeKind::Infer => self.write("_"),
            TypeKind::Paren(inner) => {
                self.write("(");
                self.ty(*inner);
                self.write(")");
            }
            TypeKind::Error => self.write("<error>"),
        }
    }

    pub(super) fn path(&mut self, path: &Path) {
        for (index, segment) in path.segments.iter().enumerate() {
            if index > 0 {
                self.write("::");
            }
            match segment.name {
                SegmentName::Ident(ident) => self.ident(ident),
                SegmentName::This => self.write("This"),
                SegmentName::Primitive(primitive) => {
                    self.write(primitive.keyword().text())
                }
            }
            if let Some(generics) = &segment.generics {
                self.generic_args(generics);
            }
        }
    }

    pub(super) fn generic_args(&mut self, generics: &GenericArgs) {
        self.write(if generics.turbofish { "::<" } else { "<" });
        self.comma_separated(&generics.args, |printer, arg| match *arg {
            GenericArg::Type(ty) => printer.ty(ty),
            GenericArg::Const(value) => printer.expr(value),
            GenericArg::Binding { name, ty } => {
                printer.write(".");
                printer.ident(name);
                printer.write(" = ");
                printer.ty(ty);
            }
            GenericArg::Pack(pack) => {
                printer.ident(pack);
                printer.write("...");
            }
        });
        self.write(">");
    }
}

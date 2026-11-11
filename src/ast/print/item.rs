use super::Printer;
use crate::ast::node::{
    ConstAssert, Constant, DeclaredType, Enum, Function, GenericParam,
    GenericParamKind, Global, ItemId, ItemKind, MemberId, MemberKind, Name,
    Operator, Param, ParamKind, Receiver, TypeAlias, Variant, Visibility,
};

impl Printer<'_> {
    pub(super) fn item(&mut self, id: ItemId) {
        let item = &self.ast.items[id];
        if let Some(doc) = &item.doc {
            self.doc(doc);
        }
        self.attribute_lines(&item.attributes);
        self.line_start();
        if let Some((visibility, _)) = item.visibility {
            self.write(visibility_text(visibility));
            self.write(" ");
        }
        if let Some(abi) = item.extern_abi {
            self.write("extern ");
            if let Some(language) = abi.language {
                self.write("\"");
                self.symbol(language);
                self.write("\" ");
            }
        }
        self.item_kind(&item.kind);
        self.write("\n");
    }

    fn item_kind(&mut self, kind: &ItemKind) {
        match kind {
            ItemKind::Function(function) => self.function(function),
            ItemKind::Struct(body) => self.type_body("struct", body),
            ItemKind::Union(body) => self.type_body("union", body),
            ItemKind::Enum(enumeration) => self.enumeration(enumeration),
            ItemKind::Concept(concept) => self.concept(concept),
            ItemKind::Const(constant) => self.constant(constant),
            ItemKind::Global(global) => self.global(global),
            ItemKind::TypeAlias(alias) => self.type_alias(alias),
            ItemKind::Namespace(namespace) => self.namespace(namespace),
            ItemKind::Import(import) => self.import(import),
            ItemKind::ConstAssert(assertion) => self.const_assert(assertion),
            ItemKind::Primitive(block) => {
                self.write("primitive");
                self.generic_params(&block.generics);
                self.write(" ");
                self.ty(block.ty);
                self.write(" ");
                self.members(&block.members);
            }
            ItemKind::Error => self.write("<error>"),
        }
    }

    fn type_body(&mut self, keyword: &str, body: &crate::ast::node::TypeBody) {
        self.write(keyword);
        self.write(" ");
        self.ident(body.name);
        self.generic_params(&body.generics);
        self.write(" ");
        self.members(&body.members);
    }

    fn enumeration(&mut self, enumeration: &Enum) {
        self.write("enum ");
        self.ident(enumeration.name);
        self.generic_params(&enumeration.generics);
        if let Some(tag) = enumeration.tag {
            self.write(": ");
            self.ty(tag);
        }
        self.write(" {\n");
        self.indent += 1;
        for variant in &enumeration.variants {
            self.variant(variant);
        }
        for &member in &enumeration.members {
            self.member(member);
        }
        self.indent -= 1;
        self.line_start();
        self.write("}");
    }

    fn variant(&mut self, variant: &Variant) {
        if let Some(doc) = &variant.doc {
            self.doc(doc);
        }
        self.attribute_lines(&variant.attributes);
        self.line_start();
        self.ident(variant.name);
        if let Some(payload) = &variant.payload {
            self.write("(");
            self.comma_separated(payload, |printer, &ty| printer.ty(ty));
            self.write(")");
        }
        if let Some(value) = variant.discriminant {
            self.write(" = ");
            self.expr(value);
        }
        self.write(";\n");
    }

    fn concept(&mut self, concept: &crate::ast::node::Concept) {
        self.write("concept ");
        self.ident(concept.name);
        self.generic_params(&concept.generics);
        for (index, include) in concept.includes.iter().enumerate() {
            self.write(if index == 0 { ": " } else { " + " });
            self.path(include);
        }
        match &concept.requirements {
            Some(requirements) => {
                self.write(" ");
                self.members(requirements);
            }
            None => self.write(";"),
        }
    }

    fn namespace(&mut self, namespace: &crate::ast::node::Namespace) {
        self.write("namespace ");
        self.comma_free_path(&namespace.path);
        self.write(" {\n");
        self.indent += 1;
        for (index, &item) in namespace.items.iter().enumerate() {
            if index > 0 {
                self.write("\n");
            }
            self.item(item);
        }
        self.indent -= 1;
        self.line_start();
        self.write("}");
    }

    fn import(&mut self, import: &crate::ast::node::Import) {
        self.write("import ");
        self.comma_free_path(&import.path);
        if let Some(alias) = import.alias {
            self.write(" as ");
            self.ident(alias);
        }
        self.write(";");
    }

    fn comma_free_path(&mut self, path: &[crate::ast::node::Ident]) {
        for (index, &segment) in path.iter().enumerate() {
            if index > 0 {
                self.write("::");
            }
            self.ident(segment);
        }
    }

    /// `{ members }`, labels indented two spaces less than members.
    pub(super) fn members(&mut self, members: &[MemberId]) {
        if members.is_empty() {
            self.write("{}");
            return;
        }
        self.write("{\n");
        self.indent += 1;
        for &member in members {
            self.member(member);
        }
        self.indent -= 1;
        self.line_start();
        self.write("}");
    }

    fn member(&mut self, id: MemberId) {
        let member = &self.ast.members[id];
        if let MemberKind::Label(visibility) = member.kind {
            self.indent -= 1;
            self.line_start();
            self.write("  ");
            self.write(visibility_text(visibility));
            self.write(":\n");
            self.indent += 1;
            return;
        }
        if let Some(doc) = &member.doc {
            self.doc(doc);
        }
        self.attribute_lines(&member.attributes);
        self.line_start();
        self.member_kind(&member.kind);
        self.write("\n");
    }

    fn member_kind(&mut self, kind: &MemberKind) {
        match kind {
            MemberKind::Label(_) => {}
            MemberKind::Field(field) => {
                self.ident(field.name);
                self.write(": ");
                self.ty(field.ty);
                if let Some(default) = field.default {
                    self.write(" = ");
                    self.expr(default);
                }
                self.write(";");
            }
            MemberKind::Function(function) => self.function(function),
            MemberKind::Operator(operator) => self.operator(operator),
            MemberKind::Const(constant) => self.constant(constant),
            MemberKind::TypeAlias(alias) => self.type_alias(alias),
            MemberKind::ConstAssert(assertion) => self.const_assert(assertion),
            MemberKind::Error => self.write("<error>"),
        }
    }

    pub(super) fn function(&mut self, function: &Function) {
        self.write("fun ");
        self.ident(function.name);
        self.generic_params(&function.generics);
        self.signature_rest(
            &function.params,
            function.result.as_ref(),
            function.body,
        );
    }

    fn operator(&mut self, operator: &Operator) {
        self.write("operator");
        self.generic_params(&operator.generics);
        self.write(" ");
        self.ident(operator.name);
        self.signature_rest(
            &operator.params,
            operator.result.as_ref(),
            operator.body,
        );
    }

    /// `(params) -> result` then the body or `;`.
    fn signature_rest(
        &mut self,
        params: &[Param],
        result: Option<&DeclaredType>,
        body: Option<crate::ast::node::BlockId>,
    ) {
        self.write("(");
        self.comma_separated(params, |printer, param| printer.param(param));
        self.write(")");
        if let Some(result) = result {
            self.write(" -> ");
            self.declared_type(result);
        }
        match body {
            Some(block) => {
                self.write(" ");
                self.block(block);
            }
            None => self.write(";"),
        }
    }

    fn param(&mut self, param: &Param) {
        self.inline_attributes(&param.attributes);
        match param.kind {
            ParamKind::Receiver(Receiver::Value) => self.write("this"),
            ParamKind::Receiver(Receiver::Reference) => self.write("&this"),
            ParamKind::Receiver(Receiver::MutableReference) => {
                self.write("&mut this")
            }
            ParamKind::Typed { name, ty } => {
                self.name(name);
                self.write(": ");
                self.ty(ty);
            }
            ParamKind::Pack { name, pack } => {
                self.name(name);
                self.write(": ");
                self.ident(pack);
                self.write("...");
            }
            ParamKind::CVariadic => self.write("..."),
        }
    }

    pub(super) fn name(&mut self, name: Name) {
        match name {
            Name::Ident(ident) => self.ident(ident),
            Name::Wildcard(_) => self.write("_"),
        }
    }

    pub(super) fn generic_params(&mut self, params: &[GenericParam]) {
        if params.is_empty() {
            return;
        }
        self.write("<");
        self.comma_separated(params, |printer, param| {
            if let GenericParamKind::Const { .. } = param.kind {
                printer.write("const ");
            }
            printer.ident(param.name);
            match &param.kind {
                GenericParamKind::Type { constraints } => {
                    for (index, constraint) in constraints.iter().enumerate() {
                        printer.write(if index == 0 { ": " } else { " + " });
                        printer.path(constraint);
                    }
                }
                GenericParamKind::Const { ty } => {
                    printer.write(": ");
                    printer.ty(*ty);
                }
                GenericParamKind::Pack => printer.write("..."),
            }
        });
        self.write(">");
    }

    pub(super) fn declared_type(&mut self, declared: &DeclaredType) {
        match declared {
            DeclaredType::Type(ty) => self.ty(*ty),
            DeclaredType::Satisfying { constraint, .. } => {
                self.write("_: ");
                self.path(constraint);
            }
        }
    }

    pub(super) fn constant(&mut self, constant: &Constant) {
        self.write("const ");
        self.ident(constant.name);
        self.write(": ");
        self.ty(constant.ty);
        if let Some(value) = constant.value {
            self.write(" = ");
            self.expr(value);
        }
        self.write(";");
    }

    fn global(&mut self, global: &Global) {
        self.write("global ");
        self.ident(global.name);
        self.write(": ");
        self.ty(global.ty);
        if let Some(value) = global.value {
            self.write(" = ");
            self.expr(value);
        }
        self.write(";");
    }

    fn type_alias(&mut self, alias: &TypeAlias) {
        self.write("type ");
        self.ident(alias.name);
        self.generic_params(&alias.generics);
        if let Some(target) = &alias.target {
            self.write(" = ");
            self.declared_type(target);
        }
        self.write(";");
    }

    pub(super) fn const_assert(&mut self, assertion: &ConstAssert) {
        self.write("const_assert(");
        self.expr(assertion.condition);
        if let Some((message, _)) = assertion.message {
            self.write(", ");
            let text = self.interner.resolve(message).to_owned();
            self.string_literal(&text);
        }
        self.write(");");
    }
}

fn visibility_text(visibility: Visibility) -> &'static str {
    match visibility {
        Visibility::Public => "public",
        Visibility::Private => "private",
    }
}

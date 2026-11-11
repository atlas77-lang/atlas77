//! The AST's walker (CODING_GUIDELINES §3, rule 6). A pass that cares about a few node kinds
//! implements `Visitor`, overrides those `visit_*` methods, and calls the matching `walk_*`
//! function to continue into the children.

use crate::ast::node::{
    Argument, Ast, Attribute, BlockId, Body, Closure, DeclaredType, Else,
    ExprId, ExprKind, FieldInit, Function, FunctionTypeParamKind, GenericArg,
    GenericArgs, GenericParam, GenericParamKind, If, ItemId, ItemKind, Match,
    MemberId, MemberKind, Param, ParamKind, Path, PatternId, PatternKind,
    StmtId, StmtKind, TypeExprId, TypeKind, VariantName,
};

pub trait Visitor {
    fn visit_item(&mut self, ast: &Ast, id: ItemId) {
        walk_item(self, ast, id);
    }
    fn visit_member(&mut self, ast: &Ast, id: MemberId) {
        walk_member(self, ast, id);
    }
    fn visit_expr(&mut self, ast: &Ast, id: ExprId) {
        walk_expr(self, ast, id);
    }
    fn visit_stmt(&mut self, ast: &Ast, id: StmtId) {
        walk_stmt(self, ast, id);
    }
    fn visit_block(&mut self, ast: &Ast, id: BlockId) {
        walk_block(self, ast, id);
    }
    fn visit_pattern(&mut self, ast: &Ast, id: PatternId) {
        walk_pattern(self, ast, id);
    }
    fn visit_type(&mut self, ast: &Ast, id: TypeExprId) {
        walk_type(self, ast, id);
    }
}

pub fn walk_file<V: Visitor + ?Sized>(visitor: &mut V, ast: &Ast) {
    if let Some(attribute) = &ast.attribute {
        walk_attribute(visitor, ast, attribute);
    }
    for &item in &ast.top_level {
        visitor.visit_item(ast, item);
    }
}

pub fn walk_item<V: Visitor + ?Sized>(visitor: &mut V, ast: &Ast, id: ItemId) {
    let item = &ast.items[id];
    walk_attributes(visitor, ast, &item.attributes);
    match &item.kind {
        ItemKind::Function(function) => walk_function(visitor, ast, function),
        ItemKind::Struct(body) | ItemKind::Union(body) => {
            walk_generic_params(visitor, ast, &body.generics);
            walk_members(visitor, ast, &body.members);
        }
        ItemKind::Enum(enumeration) => {
            walk_generic_params(visitor, ast, &enumeration.generics);
            walk_optional_type(visitor, ast, enumeration.tag);
            for variant in &enumeration.variants {
                walk_attributes(visitor, ast, &variant.attributes);
                for &ty in variant.payload.iter().flatten() {
                    visitor.visit_type(ast, ty);
                }
                walk_optional_expr(visitor, ast, variant.discriminant);
            }
            walk_members(visitor, ast, &enumeration.members);
        }
        ItemKind::Concept(concept) => {
            walk_generic_params(visitor, ast, &concept.generics);
            for include in &concept.includes {
                walk_path(visitor, ast, include);
            }
            walk_members(
                visitor,
                ast,
                concept.requirements.as_deref().unwrap_or(&[]),
            );
        }
        ItemKind::Const(constant) => {
            visitor.visit_type(ast, constant.ty);
            walk_optional_expr(visitor, ast, constant.value);
        }
        ItemKind::Global(global) => {
            visitor.visit_type(ast, global.ty);
            walk_optional_expr(visitor, ast, global.value);
        }
        ItemKind::TypeAlias(alias) => {
            walk_generic_params(visitor, ast, &alias.generics);
            walk_optional_declared_type(visitor, ast, alias.target.as_ref());
        }
        ItemKind::Namespace(namespace) => {
            for &nested in &namespace.items {
                visitor.visit_item(ast, nested);
            }
        }
        ItemKind::Import(_) | ItemKind::Error => {}
        ItemKind::ConstAssert(assertion) => {
            visitor.visit_expr(ast, assertion.condition)
        }
        ItemKind::Primitive(block) => {
            walk_generic_params(visitor, ast, &block.generics);
            visitor.visit_type(ast, block.ty);
            walk_members(visitor, ast, &block.members);
        }
    }
}

pub fn walk_member<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    id: MemberId,
) {
    let member = &ast.members[id];
    walk_attributes(visitor, ast, &member.attributes);
    match &member.kind {
        MemberKind::Label(_) | MemberKind::Error => {}
        MemberKind::Field(field) => {
            visitor.visit_type(ast, field.ty);
            walk_optional_expr(visitor, ast, field.default);
        }
        MemberKind::Function(function) => walk_function(visitor, ast, function),
        MemberKind::Operator(operator) => {
            walk_generic_params(visitor, ast, &operator.generics);
            walk_params(visitor, ast, &operator.params);
            walk_optional_declared_type(visitor, ast, operator.result.as_ref());
            if let Some(body) = operator.body {
                visitor.visit_block(ast, body);
            }
        }
        MemberKind::Const(constant) => {
            visitor.visit_type(ast, constant.ty);
            walk_optional_expr(visitor, ast, constant.value);
        }
        MemberKind::TypeAlias(alias) => {
            walk_generic_params(visitor, ast, &alias.generics);
            walk_optional_declared_type(visitor, ast, alias.target.as_ref());
        }
        MemberKind::ConstAssert(assertion) => {
            visitor.visit_expr(ast, assertion.condition)
        }
    }
}

fn walk_members<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    members: &[MemberId],
) {
    for &member in members {
        visitor.visit_member(ast, member);
    }
}

fn walk_function<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    function: &Function,
) {
    walk_generic_params(visitor, ast, &function.generics);
    walk_params(visitor, ast, &function.params);
    walk_optional_declared_type(visitor, ast, function.result.as_ref());
    if let Some(body) = function.body {
        visitor.visit_block(ast, body);
    }
}

fn walk_params<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    params: &[Param],
) {
    for param in params {
        walk_attributes(visitor, ast, &param.attributes);
        match param.kind {
            ParamKind::Typed { ty, .. } => visitor.visit_type(ast, ty),
            ParamKind::Receiver(_)
            | ParamKind::Pack { .. }
            | ParamKind::CVariadic => {}
        }
    }
}

fn walk_generic_params<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    params: &[GenericParam],
) {
    for param in params {
        match &param.kind {
            GenericParamKind::Type { constraints } => {
                for constraint in constraints {
                    walk_path(visitor, ast, constraint);
                }
            }
            GenericParamKind::Const { ty } => visitor.visit_type(ast, *ty),
            GenericParamKind::Pack => {}
        }
    }
}

fn walk_attributes<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    attributes: &[Attribute],
) {
    for attribute in attributes {
        walk_attribute(visitor, ast, attribute);
    }
}

fn walk_attribute<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    attribute: &Attribute,
) {
    for argument in attribute.arguments.iter().flatten() {
        visitor.visit_expr(ast, argument.value);
    }
}

fn walk_optional_declared_type<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    declared: Option<&DeclaredType>,
) {
    match declared {
        Some(DeclaredType::Type(ty)) => visitor.visit_type(ast, *ty),
        Some(DeclaredType::Satisfying { constraint, .. }) => {
            walk_path(visitor, ast, constraint)
        }
        None => {}
    }
}

fn walk_optional_type<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    ty: Option<TypeExprId>,
) {
    if let Some(ty) = ty {
        visitor.visit_type(ast, ty);
    }
}

fn walk_optional_expr<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    expr: Option<ExprId>,
) {
    if let Some(expr) = expr {
        visitor.visit_expr(ast, expr);
    }
}

pub fn walk_path<V: Visitor + ?Sized>(visitor: &mut V, ast: &Ast, path: &Path) {
    for segment in &path.segments {
        if let Some(generics) = &segment.generics {
            walk_generic_args(visitor, ast, generics);
        }
    }
}

fn walk_generic_args<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    generics: &GenericArgs,
) {
    for arg in &generics.args {
        match *arg {
            GenericArg::Type(ty) | GenericArg::Binding { ty, .. } => {
                visitor.visit_type(ast, ty)
            }
            GenericArg::Const(value) => visitor.visit_expr(ast, value),
            GenericArg::Pack(_) => {}
        }
    }
}

pub fn walk_type<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    id: TypeExprId,
) {
    match &ast.types[id].kind {
        TypeKind::Primitive(_)
        | TypeKind::This
        | TypeKind::Never
        | TypeKind::Infer
        | TypeKind::Error => {}
        TypeKind::Path(path) => walk_path(visitor, ast, path),
        TypeKind::Pointer { pointee: inner, .. }
        | TypeKind::Reference {
            referent: inner, ..
        }
        | TypeKind::Slice { element: inner, .. }
        | TypeKind::Paren(inner) => visitor.visit_type(ast, *inner),
        TypeKind::Array { element, length } => {
            visitor.visit_type(ast, *element);
            visitor.visit_expr(ast, *length);
        }
        TypeKind::Function { params, result } => {
            for param in params {
                match param.kind {
                    FunctionTypeParamKind::Type(ty) => {
                        visitor.visit_type(ast, ty)
                    }
                    FunctionTypeParamKind::Pack(_) => {}
                }
            }
            walk_optional_type(visitor, ast, *result);
        }
    }
}

pub fn walk_expr<V: Visitor + ?Sized>(visitor: &mut V, ast: &Ast, id: ExprId) {
    match &ast.exprs[id].kind {
        ExprKind::Literal(_)
        | ExprKind::Bool(_)
        | ExprKind::Null
        | ExprKind::Unit
        | ExprKind::This
        | ExprKind::Variant(_)
        | ExprKind::Break
        | ExprKind::Continue
        | ExprKind::Error => {}
        ExprKind::Path(path) => walk_path(visitor, ast, path),
        ExprKind::Paren(inner)
        | ExprKind::Try(inner)
        | ExprKind::Unary { operand: inner, .. } => {
            visitor.visit_expr(ast, *inner);
        }
        ExprKind::Binary { left, right, .. }
        | ExprKind::Index {
            base: left,
            index: right,
        }
        | ExprKind::ArrayRepeat {
            value: left,
            count: right,
        } => walk_exprs(visitor, ast, &[*left, *right]),
        ExprKind::Is { scrutinee, pattern } => {
            walk_is(visitor, ast, *scrutinee, *pattern)
        }
        ExprKind::As { value, ty } => walk_as(visitor, ast, *value, *ty),
        ExprKind::Call { callee, args } => {
            walk_access(visitor, ast, *callee, None, args)
        }
        ExprKind::MethodCall {
            receiver,
            generics,
            args,
            ..
        } => {
            walk_access(visitor, ast, *receiver, generics.as_ref(), args);
        }
        ExprKind::Field { base, generics, .. } => {
            walk_access(visitor, ast, *base, generics.as_ref(), &[])
        }
        ExprKind::ObjectLiteral { ty, fields } => {
            walk_object_literal(visitor, ast, ty.as_ref(), fields)
        }
        ExprKind::BraceNew { ty, args } => {
            walk_brace_new(visitor, ast, ty.as_ref(), args)
        }
        ExprKind::Array(elements) => walk_exprs(visitor, ast, elements),
        ExprKind::If(conditional) => walk_if(visitor, ast, conditional),
        ExprKind::Match(matching) => walk_match(visitor, ast, matching),
        ExprKind::Closure(closure) => walk_closure(visitor, ast, closure),
        ExprKind::Return(value) => walk_optional_expr(visitor, ast, *value),
        ExprKind::Satisfies { ty, constraint } => {
            walk_satisfies(visitor, ast, *ty, constraint)
        }
    }
}

fn walk_exprs<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    exprs: &[ExprId],
) {
    for &expr in exprs {
        visitor.visit_expr(ast, expr);
    }
}

fn walk_is<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    scrutinee: ExprId,
    pattern: PatternId,
) {
    visitor.visit_expr(ast, scrutinee);
    visitor.visit_pattern(ast, pattern);
}

fn walk_as<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    value: ExprId,
    ty: TypeExprId,
) {
    visitor.visit_expr(ast, value);
    visitor.visit_type(ast, ty);
}

fn walk_satisfies<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    ty: TypeExprId,
    constraint: &Path,
) {
    visitor.visit_type(ast, ty);
    walk_path(visitor, ast, constraint);
}

/// A call, a method call or a field access: the base, generic arguments, then arguments.
fn walk_access<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    base: ExprId,
    generics: Option<&GenericArgs>,
    args: &[Argument],
) {
    visitor.visit_expr(ast, base);
    if let Some(generics) = generics {
        walk_generic_args(visitor, ast, generics);
    }
    walk_arguments(visitor, ast, args);
}

fn walk_object_literal<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    ty: Option<&Path>,
    fields: &[FieldInit],
) {
    if let Some(ty) = ty {
        walk_path(visitor, ast, ty);
    }
    for field in fields {
        visitor.visit_expr(ast, field.value);
    }
}

fn walk_brace_new<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    ty: Option<&Path>,
    args: &[Argument],
) {
    if let Some(ty) = ty {
        walk_path(visitor, ast, ty);
    }
    walk_arguments(visitor, ast, args);
}

fn walk_if<V: Visitor + ?Sized>(visitor: &mut V, ast: &Ast, conditional: &If) {
    visitor.visit_expr(ast, conditional.condition);
    visitor.visit_block(ast, conditional.then);
    match conditional.otherwise {
        Some(Else::Block(block)) => visitor.visit_block(ast, block),
        Some(Else::If(nested)) => visitor.visit_expr(ast, nested),
        None => {}
    }
}

fn walk_match<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    matching: &Match,
) {
    visitor.visit_expr(ast, matching.scrutinee);
    for arm in &matching.arms {
        for &pattern in &arm.patterns {
            visitor.visit_pattern(ast, pattern);
        }
        walk_body(visitor, ast, arm.body);
    }
}

fn walk_closure<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    closure: &Closure,
) {
    for param in &closure.params {
        walk_optional_type(visitor, ast, param.ty);
    }
    walk_optional_type(visitor, ast, closure.result);
    walk_body(visitor, ast, closure.body);
}

fn walk_arguments<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    args: &[Argument],
) {
    for argument in args {
        match *argument {
            Argument::Value(value) => visitor.visit_expr(ast, value),
            Argument::Expansion(_) => {}
        }
    }
}

fn walk_body<V: Visitor + ?Sized>(visitor: &mut V, ast: &Ast, body: Body) {
    match body {
        Body::Expr(expr) => visitor.visit_expr(ast, expr),
        Body::Block(block) => visitor.visit_block(ast, block),
    }
}

pub fn walk_block<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    id: BlockId,
) {
    for &stmt in &ast.blocks[id].stmts {
        visitor.visit_stmt(ast, stmt);
    }
}

pub fn walk_stmt<V: Visitor + ?Sized>(visitor: &mut V, ast: &Ast, id: StmtId) {
    match &ast.stmts[id].kind {
        StmtKind::Let { ty, value, .. } => {
            walk_optional_type(visitor, ast, *ty);
            walk_optional_expr(visitor, ast, *value);
        }
        StmtKind::Const(constant) => {
            visitor.visit_type(ast, constant.ty);
            walk_optional_expr(visitor, ast, constant.value);
        }
        StmtKind::ConstAssert(assertion) => {
            visitor.visit_expr(ast, assertion.condition)
        }
        StmtKind::Assign { place, value, .. } => {
            visitor.visit_expr(ast, *place);
            visitor.visit_expr(ast, *value);
        }
        StmtKind::Expr { expr, .. } | StmtKind::Delete(expr) => {
            visitor.visit_expr(ast, *expr)
        }
        StmtKind::While { condition, body } => {
            visitor.visit_expr(ast, *condition);
            visitor.visit_block(ast, *body);
        }
        StmtKind::For { iterable, body, .. } => {
            visitor.visit_expr(ast, *iterable);
            visitor.visit_block(ast, *body);
        }
        StmtKind::Loop(body) | StmtKind::Block(body) => {
            visitor.visit_block(ast, *body)
        }
        StmtKind::Error => {}
    }
}

pub fn walk_pattern<V: Visitor + ?Sized>(
    visitor: &mut V,
    ast: &Ast,
    id: PatternId,
) {
    match &ast.patterns[id].kind {
        PatternKind::Path(path)
        | PatternKind::Variant {
            name: VariantName::Path(path),
            ..
        } => {
            walk_path(visitor, ast, path);
        }
        PatternKind::Wildcard
        | PatternKind::Literal { .. }
        | PatternKind::Bool(_)
        | PatternKind::Variant {
            name: VariantName::Shorthand(_),
            ..
        }
        | PatternKind::Binding(_)
        | PatternKind::Error => {}
    }
}

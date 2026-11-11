use super::Printer;
use crate::ast::node::{
    Argument, Body, CaptureMode, Closure, Else, ExprId, ExprKind, FieldInit,
    GenericArgs, Ident, If, Match, Path, PatternId, TypeExprId,
};
use crate::ast::token::Literal;

impl Printer<'_> {
    pub(super) fn expr(&mut self, id: ExprId) {
        let ast = self.ast;
        match &ast.exprs[id].kind {
            ExprKind::Literal(literal) => self.literal(*literal),
            ExprKind::Bool(value) => {
                self.write(if *value { "true" } else { "false" })
            }
            ExprKind::Null => self.write("null"),
            ExprKind::Unit => self.write("()"),
            ExprKind::This => self.write("this"),
            ExprKind::Break => self.write("break"),
            ExprKind::Continue => self.write("continue"),
            ExprKind::Error => self.write("<error>"),
            ExprKind::Path(path) => self.path(path),
            ExprKind::Variant(name) => self.variant_shorthand(*name),
            ExprKind::Paren(inner) => self.parenthesized(*inner),
            ExprKind::Unary { op, operand } => self.unary(op.text(), *operand),
            ExprKind::Binary { op, left, right } => {
                self.binary(*left, op.text(), *right)
            }
            ExprKind::Is { scrutinee, pattern } => {
                self.is_expr(*scrutinee, *pattern)
            }
            ExprKind::As { value, ty } => self.as_expr(*value, *ty),
            ExprKind::Call { callee, args } => self.call(*callee, args),
            ExprKind::MethodCall {
                receiver,
                arrow,
                name,
                generics,
                args,
            } => {
                self.member_access(
                    *receiver,
                    *arrow,
                    *name,
                    generics.as_ref(),
                    Some(args),
                );
            }
            ExprKind::Field {
                base,
                arrow,
                name,
                generics,
            } => {
                self.member_access(
                    *base,
                    *arrow,
                    *name,
                    generics.as_ref(),
                    None,
                );
            }
            ExprKind::Index { base, index } => self.index(*base, *index),
            ExprKind::Try(inner) => self.try_expr(*inner),
            ExprKind::ObjectLiteral { ty, fields } => {
                self.object_literal(ty.as_ref(), fields)
            }
            ExprKind::BraceNew { ty, args } => {
                self.brace_new(ty.as_ref(), args)
            }
            ExprKind::Array(elements) => self.array(elements),
            ExprKind::ArrayRepeat { value, count } => {
                self.array_repeat(*value, *count)
            }
            ExprKind::If(conditional) => self.if_expr(conditional),
            ExprKind::Match(matching) => self.match_expr(matching),
            ExprKind::Closure(closure) => self.closure(closure),
            ExprKind::Return(value) => self.return_expr(*value),
            ExprKind::Satisfies { ty, constraint } => {
                self.satisfies(*ty, constraint)
            }
        }
    }

    fn variant_shorthand(&mut self, name: Ident) {
        self.write(".");
        self.ident(name);
    }

    fn parenthesized(&mut self, inner: ExprId) {
        self.write("(");
        self.expr(inner);
        self.write(")");
    }

    fn unary(&mut self, op: &str, operand: ExprId) {
        self.write(op);
        self.expr(operand);
    }

    fn binary(&mut self, left: ExprId, op: &str, right: ExprId) {
        self.expr(left);
        self.write(" ");
        self.write(op);
        self.write(" ");
        self.expr(right);
    }

    fn is_expr(&mut self, scrutinee: ExprId, pattern: PatternId) {
        self.expr(scrutinee);
        self.write(" is ");
        self.pattern(pattern);
    }

    fn as_expr(&mut self, value: ExprId, ty: TypeExprId) {
        self.expr(value);
        self.write(" as ");
        self.ty(ty);
    }

    fn call(&mut self, callee: ExprId, args: &[Argument]) {
        self.expr(callee);
        self.arguments(args);
    }

    /// `base.name<generics>(args)`, or `->`; a field access has no arguments.
    fn member_access(
        &mut self,
        base: ExprId,
        arrow: bool,
        name: Ident,
        generics: Option<&GenericArgs>,
        args: Option<&Vec<Argument>>,
    ) {
        self.expr(base);
        self.write(if arrow { "->" } else { "." });
        self.ident(name);
        if let Some(generics) = generics {
            self.generic_args(generics);
        }
        if let Some(args) = args {
            self.arguments(args);
        }
    }

    fn index(&mut self, base: ExprId, index: ExprId) {
        self.expr(base);
        self.write("[");
        self.expr(index);
        self.write("]");
    }

    fn try_expr(&mut self, inner: ExprId) {
        self.expr(inner);
        self.write("?");
    }

    fn array(&mut self, elements: &[ExprId]) {
        self.write("[");
        self.comma_separated(elements, |printer, &element| {
            printer.expr(element)
        });
        self.write("]");
    }

    fn array_repeat(&mut self, value: ExprId, count: ExprId) {
        self.write("[");
        self.expr(value);
        self.write("; ");
        self.expr(count);
        self.write("]");
    }

    fn return_expr(&mut self, value: Option<ExprId>) {
        self.write("return");
        if let Some(value) = value {
            self.write(" ");
            self.expr(value);
        }
    }

    fn satisfies(&mut self, ty: TypeExprId, constraint: &Path) {
        self.ty(ty);
        self.write(": ");
        self.path(constraint);
    }

    fn arguments(&mut self, args: &[Argument]) {
        self.write("(");
        self.comma_separated(args, |printer, &argument| {
            printer.argument(argument)
        });
        self.write(")");
    }

    fn argument(&mut self, argument: Argument) {
        match argument {
            Argument::Value(value) => self.expr(value),
            Argument::Expansion(pack) => {
                self.ident(pack);
                self.write("...");
            }
        }
    }

    fn object_literal(&mut self, ty: Option<&Path>, fields: &[FieldInit]) {
        if let Some(ty) = ty {
            self.path(ty);
            self.write(" ");
        }
        if fields.is_empty() {
            self.write("{}");
            return;
        }
        self.write("{ ");
        self.comma_separated(fields, |printer, field| {
            printer.write(".");
            printer.ident(field.name);
            printer.write(" = ");
            printer.expr(field.value);
        });
        self.write(" }");
    }

    fn brace_new(&mut self, ty: Option<&Path>, args: &[Argument]) {
        if let Some(ty) = ty {
            self.path(ty);
            self.write(" ");
        }
        self.write("{ ");
        self.comma_separated(args, |printer, &argument| {
            printer.argument(argument)
        });
        self.write(" }");
    }

    pub(super) fn if_expr(&mut self, conditional: &If) {
        self.write("if ");
        self.expr(conditional.condition);
        self.write(" ");
        self.block(conditional.then);
        match conditional.otherwise {
            Some(Else::Block(block)) => {
                self.write(" else ");
                self.block(block);
            }
            Some(Else::If(nested)) => {
                self.write(" else ");
                self.expr(nested);
            }
            None => {}
        }
    }

    pub(super) fn match_expr(&mut self, matching: &Match) {
        self.write("match ");
        self.expr(matching.scrutinee);
        self.write(" {\n");
        self.indent += 1;
        for arm in &matching.arms {
            self.line_start();
            self.comma_separated(&arm.patterns, |printer, &pattern| {
                printer.pattern(pattern)
            });
            self.write(" => ");
            match arm.body {
                Body::Expr(value) => {
                    self.expr(value);
                    self.write(";");
                }
                Body::Block(block) => self.block(block),
            }
            self.write("\n");
        }
        self.indent -= 1;
        self.line_start();
        self.write("}");
    }

    fn closure(&mut self, closure: &Closure) {
        self.write("fun");
        if let Some(captures) = &closure.captures {
            self.write("[");
            self.comma_separated(captures, |printer, capture| {
                printer.write(match capture.mode {
                    CaptureMode::Copy => "",
                    CaptureMode::Move => "move ",
                    CaptureMode::Reference => "&",
                    CaptureMode::MutableReference => "&mut ",
                });
                match capture.name {
                    Some(name) => printer.ident(name),
                    None => printer.write("this"),
                }
            });
            self.write("]");
        }
        self.write("(");
        self.comma_separated(&closure.params, |printer, param| {
            printer.name(param.name);
            if let Some(ty) = param.ty {
                printer.write(": ");
                printer.ty(ty);
            }
        });
        self.write(")");
        if let Some(result) = closure.result {
            self.write(" -> ");
            self.ty(result);
        }
        match closure.body {
            Body::Expr(value) => {
                self.write(" => ");
                self.expr(value);
            }
            Body::Block(block) => {
                self.write(" ");
                self.block(block);
            }
        }
    }

    pub(super) fn literal(&mut self, literal: Literal) {
        match literal {
            Literal::Integer { value, unsigned } => {
                self.write(&value.to_string());
                if unsigned {
                    self.write("u");
                }
            }
            Literal::Float { digits } => {
                let text = self.interner.resolve(digits).to_owned();
                self.write(&text);
                // `123f` keeps its digits as `123`, which alone would read as an integer.
                if !text.contains(['.', 'e', 'E']) {
                    self.write("f");
                }
            }
            Literal::Char(character) => {
                self.write("'");
                let escaped = escape(character, '\'');
                self.write(&escaped);
                self.write("'");
            }
            Literal::String(text) => {
                let text = self.interner.resolve(text).to_owned();
                self.string_literal(&text);
            }
        }
    }

    pub(super) fn string_literal(&mut self, text: &str) {
        self.write("\"");
        for character in text.chars() {
            let escaped = escape(character, '"');
            self.write(&escaped);
        }
        self.write("\"");
    }
}

/// A character as written inside quotes (§1.6.3, rule 3).
fn escape(character: char, quote: char) -> String {
    match character {
        '\n' => "\\n".to_owned(),
        '\r' => "\\r".to_owned(),
        '\t' => "\\t".to_owned(),
        '\0' => "\\0".to_owned(),
        '\\' => "\\\\".to_owned(),
        _ if character == quote => format!("\\{quote}"),
        _ if character.is_control() => {
            format!("\\u{{{:X}}}", u32::from(character))
        }
        _ => character.to_string(),
    }
}

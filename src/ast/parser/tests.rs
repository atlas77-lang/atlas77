use crate::ast::lexer::lex;
use crate::ast::node::{
    Argument, Ast, BlockId, ExprId, ExprKind, ItemId, ItemKind, MemberId,
    MemberKind, Path, PatternId, SegmentName, StmtId, StmtKind, TypeExprId,
};
use crate::ast::parser::parse;
use crate::ast::token::{Literal, symbols};
use crate::ast::walk::{self, Visitor};
use crate::base::diagnostics::DiagnosticSink;
use crate::base::intern::{Interner, Symbol};
use crate::base::source::{SourceMap, Span};
use std::path::PathBuf;

struct Parsed {
    ast: Ast,
    interner: Interner,
    errors: Vec<&'static str>,
}

fn parsed(text: &str) -> Parsed {
    let mut sources = SourceMap::default();
    let file = sources
        .add(PathBuf::from("test.atlas"), text.to_owned())
        .expect("small file");
    let mut interner = Interner::with_predefined(symbols::PREDEFINED);
    let mut sink = DiagnosticSink::default();
    let stream = lex(file, sources.file(file).text(), &mut interner, &mut sink);
    let ast = parse(file, stream, &interner, &mut sink);
    let errors = sink.iter().map(|diagnostic| diagnostic.id).collect();
    Parsed {
        ast,
        interner,
        errors,
    }
}

fn errors(text: &str) -> Vec<&'static str> {
    parsed(text).errors
}

/// The expression initializing the first `let` of the first function, as a tree:
/// `(- (- a b) c)`.
fn tree(expression: &str) -> String {
    let parsed = parsed(&format!("fun f() {{ let x = {expression}; }}"));
    assert_eq!(parsed.errors, Vec::<&str>::new(), "in {expression}");
    let ItemKind::Function(function) =
        &parsed.ast.items[parsed.ast.top_level[0]].kind
    else {
        panic!("expected a function");
    };
    let block = &parsed.ast.blocks[function.body.expect("a body")];
    let StmtKind::Let {
        value: Some(value), ..
    } = &parsed.ast.stmts[block.stmts[0]].kind
    else {
        panic!("expected a let");
    };
    render(&parsed, *value)
}

fn render(parsed: &Parsed, id: ExprId) -> String {
    let name = |symbol| parsed.interner.resolve(symbol).to_owned();
    let list = |ids: Vec<ExprId>| {
        ids.iter()
            .map(|&id| render(parsed, id))
            .collect::<Vec<_>>()
            .join(" ")
    };
    let values = |args: &[Argument]| {
        list(
            args.iter()
                .filter_map(|argument| match argument {
                    Argument::Value(value) => Some(*value),
                    Argument::Expansion(_) => None,
                })
                .collect(),
        )
    };
    match &parsed.ast.exprs[id].kind {
        ExprKind::Literal(Literal::Integer { value, .. }) => value.to_string(),
        ExprKind::Path(path) => render_path(path, name),
        ExprKind::Paren(inner) => format!("({})", render(parsed, *inner)),
        ExprKind::Unary { op, operand } => {
            format!("({} {})", op.text().trim(), render(parsed, *operand))
        }
        ExprKind::Binary { op, left, right } => {
            format!(
                "({} {} {})",
                op.text(),
                render(parsed, *left),
                render(parsed, *right)
            )
        }
        ExprKind::Is { scrutinee, .. } => {
            format!("(is {})", render(parsed, *scrutinee))
        }
        ExprKind::As { value, .. } => {
            format!("(as {})", render(parsed, *value))
        }
        ExprKind::Call { callee, args } => {
            format!("(call {} {})", render(parsed, *callee), values(args))
        }
        ExprKind::MethodCall {
            receiver,
            name: method,
            args,
            ..
        } => format!(
            "(.{} {} {})",
            name(method.name),
            render(parsed, *receiver),
            values(args)
        ),
        ExprKind::Field {
            base, name: field, ..
        } => format!("(. {} {})", render(parsed, *base), name(field.name)),
        ExprKind::Try(inner) => format!("(? {})", render(parsed, *inner)),
        ExprKind::ObjectLiteral { ty, fields } => {
            format!("(object {} {})", ty.is_some(), fields.len())
        }
        ExprKind::BraceNew { ty, args } => {
            format!("(new {} {})", ty.is_some(), values(args))
        }
        ExprKind::Closure(_) => "closure".to_owned(),
        ExprKind::Variant(variant) => format!(".{}", name(variant.name)),
        ExprKind::This => "this".to_owned(),
        other => format!("{other:?}"),
    }
}

#[inline(always)]
fn render_path(path: &Path, name: impl Fn(Symbol) -> String) -> String {
    path.segments
        .iter()
        .map(|segment| match segment.name {
            SegmentName::Ident(ident) => {
                name(ident.name)
                    + if segment.generics.is_some() { "<>" } else { "" }
            }
            SegmentName::This => "This".to_owned(),
            SegmentName::Primitive(primitive) => {
                primitive.keyword().text().to_owned()
            }
        })
        .collect::<Vec<_>>()
        .join("::")
}

/// Checks, through the walker, that every node's span lies inside its parent's.
struct SpanNesting {
    parents: Vec<Span>,
    failures: Vec<String>,
    visited: usize,
}

impl SpanNesting {
    fn enter(&mut self, kind: &str, span: Span, walk: impl FnOnce(&mut Self)) {
        self.visited += 1;
        if let Some(parent) = self.parents.last()
            && (span.start < parent.start || span.end > parent.end)
        {
            self.failures
                .push(format!("{kind} {span:?} outside {parent:?}"));
        }
        self.parents.push(span);
        walk(self);
        self.parents.pop();
    }
}

impl Visitor for SpanNesting {
    fn visit_item(&mut self, ast: &Ast, id: ItemId) {
        self.enter("item", ast.items[id].span, |this| {
            walk::walk_item(this, ast, id)
        });
    }
    fn visit_member(&mut self, ast: &Ast, id: MemberId) {
        self.enter("member", ast.members[id].span, |this| {
            walk::walk_member(this, ast, id)
        });
    }
    fn visit_expr(&mut self, ast: &Ast, id: ExprId) {
        self.enter("expression", ast.exprs[id].span, |this| {
            walk::walk_expr(this, ast, id)
        });
    }
    fn visit_stmt(&mut self, ast: &Ast, id: StmtId) {
        self.enter("statement", ast.stmts[id].span, |this| {
            walk::walk_stmt(this, ast, id)
        });
    }
    fn visit_block(&mut self, ast: &Ast, id: BlockId) {
        self.enter("block", ast.blocks[id].span, |this| {
            walk::walk_block(this, ast, id)
        });
    }
    fn visit_pattern(&mut self, ast: &Ast, id: PatternId) {
        self.enter("pattern", ast.patterns[id].span, |this| {
            walk::walk_pattern(this, ast, id)
        });
    }
    fn visit_type(&mut self, ast: &Ast, id: TypeExprId) {
        self.enter("type", ast.types[id].span, |this| {
            walk::walk_type(this, ast, id)
        });
    }
}

#[test]
fn child_spans_lie_inside_their_parents() {
    let corpus = [
        include_str!("../../../tests/corpus/parse/items.atlas"),
        include_str!("../../../tests/corpus/parse/expressions.atlas"),
        include_str!("../../../tests/corpus/parse/statements.atlas"),
    ];
    for text in corpus {
        let parsed = parsed(text);
        assert_eq!(parsed.errors, Vec::<&str>::new());
        let mut checker = SpanNesting {
            parents: Vec::new(),
            failures: Vec::new(),
            visited: 0,
        };
        walk::walk_file(&mut checker, &parsed.ast);
        assert_eq!(checker.failures, Vec::<String>::new());
        // Every node is visited once: the walker reaches all of them.
        let ast = &parsed.ast;
        let nodes = ast.items.len()
            + ast.members.len()
            + ast.exprs.len()
            + ast.stmts.len()
            + ast.blocks.len()
            + ast.patterns.len()
            + ast.types.len();
        assert_eq!(checker.visited, nodes);
    }
}

#[test]
fn binary_operators_associate_to_the_left() {
    assert_eq!(tree("a - b - c"), "(- (- a b) c)");
    assert_eq!(tree("a / b * c"), "(* (/ a b) c)");
    assert_eq!(tree("a || b || c"), "(|| (|| a b) c)");
}

#[test]
fn precedence_follows_section_5_4() {
    assert_eq!(tree("a + b * c"), "(+ a (* b c))");
    assert_eq!(tree("a || b && c"), "(|| a (&& b c))");
    assert_eq!(tree("a & b == c"), "(& a (== b c))");
    assert_eq!(tree("a == b < c"), "(== a (< b c))");
    assert_eq!(tree("a << 1 + 2"), "(<< a (+ 1 2))");
    assert_eq!(tree("x as T + 1"), "(+ (as x) 1)");
    assert_eq!(tree("-a * b"), "(* (- a) b)");
    assert_eq!(tree("-a.b"), "(- (. a b))");
    assert_eq!(tree("x is .some(v) && y"), "(&& (is x) y)");
    assert_eq!(tree("move a"), "(move a)");
}

#[test]
fn comparisons_do_not_chain() {
    assert_eq!(
        errors("fun f() { let x = a < b < c; }"),
        vec!["chained-comparison"]
    );
    assert_eq!(
        errors("fun f() { let x = a == b == c; }"),
        vec!["chained-comparison"]
    );
    assert_eq!(
        errors("fun f() { let x = a < b is c; }"),
        vec!["chained-comparison"]
    );
    assert_eq!(
        errors("fun f() { let x = (a < b) < c; }"),
        Vec::<&str>::new()
    );
}

#[test]
fn generic_arguments_in_expressions_need_a_following_token() {
    // §5.5: `a<b, c>(d)` is a generic call; `a < b, c > d` two comparisons.
    assert_eq!(tree("f(a < b, c > (d))"), "(call f (call a<> d))");
    assert_eq!(tree("f(a < b, c > d)"), "(call f (< a b) (> c d))");
    assert_eq!(tree("parse::<int32>(text)"), "(call parse<> text)");
    assert_eq!(
        tree("std::vector<int32>::new()"),
        "(call std::vector<>::new )"
    );
    assert_eq!(tree("a < b"), "(< a b)");
    assert_eq!(tree("items.map<int64>(f)"), "(.map items f)");
}

#[test]
fn closing_angles_split() {
    assert_eq!(errors("fun f(v: a<b<c>>) {}"), Vec::<&str>::new());
    assert_eq!(errors("fun f(v: a<b<c<d>>>) {}"), Vec::<&str>::new());
    assert_eq!(errors("fun f<T: c<d>>() {}"), Vec::<&str>::new());
    assert_eq!(tree("a >> 1"), "(>> a 1)");
}

#[test]
fn constant_generic_arguments() {
    assert_eq!(
        errors(
            "fun f(r: ring<T, limit * 2>, s: ring<T, (A > B)>, t: ring<int32, 16>) {}"
        ),
        Vec::<&str>::new()
    );
}

#[test]
fn brace_forms_follow_the_tokens_after_the_brace() {
    assert_eq!(tree("{}"), "(object false 0)");
    assert_eq!(tree("{ .x = 1, .y = 2 }"), "(object false 2)");
    assert_eq!(tree("geo::vec2 { .x = 1 }"), "(object true 1)");
    assert_eq!(tree("{ a, b }"), "(new false a b)");
    assert_eq!(tree("{ .some(x) }"), "(new false (call .some x))");
    assert_eq!(tree("std::string { s }"), "(new true s)");
}

#[test]
fn a_condition_never_holds_a_brace_initializer() {
    let parsed = parsed("fun f() { if a == b { return; } }");
    assert_eq!(parsed.errors, Vec::<&str>::new());
    let condition = parsed.ast.exprs.iter().find_map(|expr| match &expr.kind {
        ExprKind::If(conditional) => Some(conditional.condition),
        _ => None,
    });
    assert_eq!(render(&parsed, condition.expect("an if")), "(== a b)");
}

#[test]
fn a_closure_body_ends_with_its_argument() {
    assert_eq!(tree("f(fun(x) => x + 1, 2)"), "(call f closure 2)");
}

#[test]
fn postfix_chains() {
    assert_eq!(
        tree("config.section(1)?.port()?"),
        "(? (.port (? (.section config 1)) ))"
    );
    assert_eq!(
        tree("(this.handler)(event)"),
        "(call ((. this handler)) event)"
    );
}

#[test]
fn missing_semicolons_are_reported_and_the_statement_kept() {
    assert_eq!(errors("fun f() { let x = 1 }"), vec!["missing-semicolon"]);
    assert_eq!(
        errors("fun f() -> int32 { if x { 1 } else { 2; } }"),
        vec!["missing-semicolon"]
    );
}

#[test]
fn one_error_per_mistake_and_parsing_goes_on() {
    let parsed = parsed(
        "fun f() { let x = ; let y = 2; }\nfun g() {}\nstruct s { a: ; b: int32; }",
    );
    assert_eq!(parsed.errors, vec!["unexpected-token", "unexpected-token"]);
    assert_eq!(parsed.ast.top_level.len(), 3);
    let ItemKind::Struct(body) =
        &parsed.ast.items[parsed.ast.top_level[2]].kind
    else {
        panic!("expected a struct");
    };
    assert!(matches!(
        parsed.ast.members[body.members[1]].kind,
        MemberKind::Field(_)
    ));
}

#[test]
fn a_broken_item_does_not_hide_the_next() {
    let parsed = parsed("fun f( { }\nfun g() {}");
    assert_eq!(parsed.errors, vec!["unexpected-token"]);
    assert_eq!(parsed.ast.top_level.len(), 2);
    assert!(matches!(
        parsed.ast.items[parsed.ast.top_level[1]].kind,
        ItemKind::Function(_)
    ));
}

#[test]
fn nesting_has_a_limit() {
    let deep = format!(
        "fun f() {{ let x = {}1{}; }}",
        "(".repeat(300),
        ")".repeat(300)
    );
    assert_eq!(errors(&deep), vec!["nesting-too-deep"]);
    let shallow = format!(
        "fun f() {{ let x = {}1{}; }}",
        "(".repeat(100),
        ")".repeat(100)
    );
    assert_eq!(errors(&shallow), Vec::<&str>::new());
}

#[test]
fn documentation_attaches_or_warns() {
    let parsed =
        parsed("//! the file\n\n//! the function\nfun f() {}\n//! nothing\n");
    assert_eq!(parsed.errors, vec!["doc-comment-documents-nothing"]);
    assert_eq!(parsed.ast.doc.as_deref(), Some("the file"));
    let item = &parsed.ast.items[parsed.ast.top_level[0]];
    assert_eq!(item.doc.as_deref(), Some("the function"));
    assert_eq!(
        errors(
            "//! detached\n\nfun f() {}\nfun g() {\n    //! inside\n    let x = 1;\n}"
        ),
        vec!["doc-comment-documents-nothing"]
    );
}

#[test]
fn v1_forms_get_targeted_errors() {
    assert_eq!(errors("fun f(p: *const int32) {}"), vec!["const-pointer"]);
    assert_eq!(errors("fun f() { g(&mut x); }"), vec!["mutable-address-of"]);
    assert_eq!(errors("struct s { ~s() {} }"), vec!["tilde-destructor"]);
    assert_eq!(
        errors("struct s { public fun f() {} }"),
        vec!["member-visibility"]
    );
    assert_eq!(
        errors("fun f(r: &&int32, s: & &int32) {}"),
        vec!["reference-to-reference", "reference-to-reference"]
    );
}

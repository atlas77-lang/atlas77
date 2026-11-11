use super::Printer;
use crate::ast::node::{BlockId, StmtId, StmtKind};

impl Printer<'_> {
    /// `{ statements }`, one statement per line; `{}` when empty.
    pub(super) fn block(&mut self, id: BlockId) {
        let ast = self.ast;
        let block = &ast.blocks[id];
        if block.stmts.is_empty() {
            self.write("{}");
            return;
        }
        self.write("{\n");
        self.indent += 1;
        for &stmt in &block.stmts {
            self.line_start();
            self.stmt(stmt);
            self.write("\n");
        }
        self.indent -= 1;
        self.line_start();
        self.write("}");
    }

    fn stmt(&mut self, id: StmtId) {
        let ast = self.ast;
        match &ast.stmts[id].kind {
            StmtKind::Let { name, ty, value } => {
                self.write("let ");
                self.name(*name);
                if let Some(ty) = ty {
                    self.write(": ");
                    self.ty(*ty);
                }
                if let Some(value) = value {
                    self.write(" = ");
                    self.expr(*value);
                }
                self.write(";");
            }
            StmtKind::Const(constant) => self.constant(constant),
            StmtKind::ConstAssert(assertion) => self.const_assert(assertion),
            StmtKind::Assign { place, op, value } => {
                self.expr(*place);
                self.write(" ");
                if let Some(op) = op {
                    self.write(op.text());
                }
                self.write("= ");
                self.expr(*value);
                self.write(";");
            }
            StmtKind::Expr { expr, semicolon } => {
                self.expr(*expr);
                if *semicolon {
                    self.write(";");
                }
            }
            StmtKind::While { condition, body } => {
                self.write("while ");
                self.expr(*condition);
                self.write(" ");
                self.block(*body);
            }
            StmtKind::Loop(body) => {
                self.write("loop ");
                self.block(*body);
            }
            StmtKind::For {
                binding,
                iterable,
                body,
            } => {
                self.write("for ");
                self.name(*binding);
                self.write(" in ");
                self.expr(*iterable);
                self.write(" ");
                self.block(*body);
            }
            StmtKind::Delete(place) => {
                self.write("delete ");
                self.expr(*place);
                self.write(";");
            }
            StmtKind::Block(block) => self.block(*block),
            StmtKind::Error => self.write("<error>"),
        }
    }
}

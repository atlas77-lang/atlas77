//! The AST as canonical source: fixed layout and spacing, parentheses only where `Paren`
//! nodes are, documentation comments kept and ordinary comments dropped. `atlas77 dump ast`
//! prints it, and the round-trip test checks that printing a reparse gives the same text.

mod expr;
mod item;
mod pattern;
mod stmt;
mod ty;

use crate::ast::node::{Ast, Attribute, Ident};
use crate::base::intern::{Interner, Symbol};

pub fn print(ast: &Ast, interner: &Interner) -> String {
    let mut printer = Printer {
        ast,
        interner,
        output: String::new(),
        indent: 0,
    };
    printer.print_file();
    printer.output
}

struct Printer<'a> {
    ast: &'a Ast,
    interner: &'a Interner,
    output: String,
    indent: usize,
}

impl Printer<'_> {
    fn print_file(&mut self) {
        if let Some(doc) = &self.ast.doc {
            self.doc(doc);
            self.output.push('\n');
        }
        if let Some(attribute) = &self.ast.attribute {
            self.write("#!");
            self.attribute_body(attribute);
            self.write("\n\n");
        }
        for (index, &item) in self.ast.top_level.iter().enumerate() {
            if index > 0 {
                self.output.push('\n');
            }
            self.item(item);
        }
    }

    fn write(&mut self, text: &str) {
        self.output.push_str(text);
    }

    fn symbol(&mut self, symbol: Symbol) {
        let text = self.interner.resolve(symbol);
        self.output.push_str(text);
    }

    fn ident(&mut self, ident: Ident) {
        self.symbol(ident.name);
    }

    /// Starts a new line at the current indentation.
    fn line_start(&mut self) {
        for _ in 0..self.indent {
            self.output.push_str("    ");
        }
    }

    fn doc(&mut self, doc: &str) {
        for line in doc.split('\n') {
            self.line_start();
            if line.is_empty() {
                self.write("//!\n");
            } else {
                self.write("//! ");
                self.write(line);
                self.output.push('\n');
            }
        }
    }

    /// Attributes, each on its own line.
    fn attribute_lines(&mut self, attributes: &[Attribute]) {
        for attribute in attributes {
            self.line_start();
            self.attribute(attribute);
            self.output.push('\n');
        }
    }

    /// Attributes on one line, each followed by a space, as on parameters.
    fn inline_attributes(&mut self, attributes: &[Attribute]) {
        for attribute in attributes {
            self.attribute(attribute);
            self.write(" ");
        }
    }

    fn attribute(&mut self, attribute: &Attribute) {
        self.write("#");
        self.attribute_body(attribute);
    }

    /// `[name(arguments)]`, after `#` or `#!`.
    fn attribute_body(&mut self, attribute: &Attribute) {
        self.write("[");
        self.ident(attribute.name);
        if let Some(arguments) = &attribute.arguments {
            self.write("(");
            self.comma_separated(arguments, |printer, argument| {
                if let Some(name) = argument.name {
                    printer.write(".");
                    printer.ident(name);
                    printer.write(" = ");
                }
                printer.expr(argument.value);
            });
            self.write(")");
        }
        self.write("]");
    }

    fn comma_separated<T>(
        &mut self,
        elements: &[T],
        mut print: impl FnMut(&mut Self, &T),
    ) {
        for (index, element) in elements.iter().enumerate() {
            if index > 0 {
                self.write(", ");
            }
            print(self, element);
        }
    }
}

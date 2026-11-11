//! Attaching documentation blocks (§1.2, rules 4 to 6).

use super::{Parser, diagnostics};
use crate::ast::token::{DocId, Token, TokenKind};

/// Takes the `Doc` tokens out of the stream, recording for each remaining token the block
/// written just before it.
pub(super) fn separate(stream: Vec<Token>) -> (Vec<Token>, Vec<Option<DocId>>) {
    let mut tokens = Vec::with_capacity(stream.len());
    let mut doc_before = Vec::with_capacity(stream.len());
    let mut pending = None;
    for token in stream {
        if let TokenKind::Doc(doc) = token.kind {
            pending = Some(doc);
        } else {
            tokens.push(token);
            doc_before.push(pending.take());
        }
    }
    (tokens, doc_before)
}

impl Parser<'_> {
    /// The documentation of the declaration starting at the next token, if a block is written
    /// just before it with no blank line between (rule 4).
    pub(super) fn take_doc(&mut self) -> Option<String> {
        if self.split.is_some() {
            return None;
        }
        let doc = self.doc_before.get(self.position).copied().flatten()?;
        let block = &self.docs[doc];
        if block.blank_line_after {
            return None;
        }
        self.doc_used[doc] = true;
        Some(block.text.clone())
    }

    /// The block that starts the file and is followed by a blank line documents the file
    /// (rule 5); any other unused block documents nothing (rule 6).
    pub(super) fn report_unused_docs(&mut self) {
        let unused: Vec<DocId> = self
            .docs
            .iter_enumerated()
            .filter(|&(doc, _)| !self.doc_used[doc])
            .map(|(doc, _)| doc)
            .collect();
        for doc in unused {
            let block = &self.docs[doc];
            if block.starts_file && block.blank_line_after {
                self.ast.doc = Some(block.text.clone());
            } else {
                let span = block.span;
                self.report(diagnostics::doc_documents_nothing(span));
            }
        }
    }
}

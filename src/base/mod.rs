//! Infrastructure with no knowledge of Atlas77: typed indices, interning, source files and
//! spans, and diagnostics. Every other folder may use it.

pub mod diagnostics;
pub mod index;
pub mod intern;
pub mod source;

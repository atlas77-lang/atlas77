use super::{Outcome, report};
use crate::driver;
use std::path::Path;

pub fn run(path: &Path) -> Outcome {
    let session = driver::check(path)?;
    Ok(report(session))
}

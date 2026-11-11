# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## About committing
Claude Code SHOULD NEVER EVER commit anything to git. Even if asked for. Even less if it's doing so unprompted. Decision of committing should always rely entirely on the human programmer.

## Who writes the compiler

The human programmer writes the compiler. The AI assists; it does not write the compiler for them.

- **Proposals first, everywhere, `src/ast/` included.** The AI may propose any feature, change or refactor. It implements one only after the human accepts that proposal, and acceptance of one proposal does not carry over to the next.
- **A specific change the human asks for** is made as asked, and no further.
- **No complete pass**, unless an accepted proposal says so. Ground work for a pass is otherwise a skeleton: module layout, IR and side-table types, the entry point and signatures, with the bodies left for the human to write.
- **Review against [CODING_GUIDELINES.md](CODING_GUIDELINES.md), always.** Whenever the AI reads or changes compiler code, it checks that code against the guidelines and reports each gap it finds: the rule, the place (`file:line`), and a proposed fix, for the human to apply. It does not refactor code to follow the guidelines unless asked; this applies to existing code it happens to read as well.

## What this is

Atlas77 is an experimental, statically-typed systems programming language ("a goofy cousin to C++") implemented in Rust. The `atlas_77` crate is both the compiler and the CLI (binary name `atlas77`). Atlas77 source compiles to **C code**, which TinyCC (embedded), GCC, Clang or MSVC turns into a native binary.

The language stays small: **C with generics and constraints, plus RAII**, with enums as a safe layer over unions, and operators. Closures and `#[escapes]` are left out of the first prototype.

The compiler is **v1** (v0.9), written by hand over five years, and it is being **refactored in place**, never rewritten: [REFACTOR_PLAN.md](REFACTOR_PLAN.md) gives the phases and the rules every step follows, [ROADMAP.md](ROADMAP.md) tracks them. Every step keeps the compiler working.

> Until Phase 0 of the plan is done, `src/` holds only the new parser (`base/`, `ast/`, `cli/`, `driver/`), and v1 is at commit `93c8d49`.

- [specs/SPECIFICATIONS.md](specs/SPECIFICATIONS.md) is the only specification, and **the target, not the current behaviour**: until Phase 6, the compiler implements v1's language. A difference between the two is recorded, not fixed in passing. [specs/OVERVIEW.md](specs/OVERVIEW.md) gives the idea behind the language. Part II of the specification lists every feature left out of the core, dropped or deferred with its reason: check it before proposing a feature, and treat a deferred feature as needing a stated use before it returns. Appendix B lists what changes for v1 source.
- [CODING_GUIDELINES.md](CODING_GUIDELINES.md) is binding for every new or changed function. Existing v1 code reaches it through the plan; its known gaps are listed as `allow`s with a `TODO(refactor)` comment.

## Rules of the refactor

From REFACTOR_PLAN.md, section 3:

1. A step is either a refactor or a behaviour change, never both. A refactor leaves the test output and the generated C unchanged.
2. Snapshots that legitimately change are updated in a step of their own, with nothing else in it.
3. No new language feature lands on a structure still scheduled for refactoring. Bugs are fixed, with a test.
4. Debt is listed, not hidden: no new function over 80 lines, no new `unwrap()`; removing an existing `allow` is progress.

## Build / run / test commands

- Build: `cargo build`. Lint: `cargo clippy --all-targets -- -D warnings` (what CI runs; warnings are errors there, not through `#![deny(warnings)]`). Format: `cargo fmt`.
- Tests: `cargo test`. Unit tests are inline `#[cfg(test)]` modules. `tests/corpus.rs` runs the new parser over `tests/corpus/` and every file under `examples/`. `tests/programs.rs` (Phase 1) compiles and runs `tests/programs/run/` and checks the expected errors of `tests/programs/fail/`.
- CLI (`cargo run -- <command>`, v1's):
  - `build [path]`: compiles a project (`-r` release, `-d` debug, `-c <compiler>`, `-o <dir>`, `--c-arg <arg>`, `--no-std`).
  - `check [path]`: the same without output files.
  - `init [name]`: creates a project.
  - `to-json [file]`: prints the HIR as JSON (used for the HIR snapshots).
  - `docs`, `package <header>`: documentation, and C shims from a header.
- On Windows, prefer the PowerShell tool over the Bash tool for anything that runs a C compiler: the Bash tool's sandbox has been seen to swallow `gcc.exe` invocations silently.

Lints are configured in `Cargo.toml` (`[lints]`) and `clippy.toml` (`too-many-lines-threshold = 80`). `unwrap()` is denied in new code; `expect("...")` states the invariant. `unsafe` is denied outside the files that already use it (`tcc.rs`, `lib.rs`, `package.rs`, the type checker's `WARNINGS`).

## Architecture

**Today:** v1's parser → AST → HIR (syntax lowering) → monomorphization and type checking, in a loop of up to 128 rounds → ownership on the HIR → LIR (a CFG) → C. The HIR is mutated in place by every pass, and names are strings.

**Target** (CODING_GUIDELINES §3): AST → HIR (names resolved, type-free sugar removed) → THIR (one typed instance) → MIR (a CFG, where ownership runs) → C. Every IR is immutable once built, its nodes live in `IndexVec` arenas addressed by typed ids, and later results go in side tables. Each IR is desugared to the simplest form that still keeps its diagnostics and its semantics; a lowered node keeps an origin tag so its errors name what the user wrote.

| Folder | Holds |
| --- | --- |
| `atlas_c/atlas_frontend/` | v1's lexer (`logos`) and parser; replaced by `ast/` in Phase 6 |
| `atlas_c/atlas_hir/` | v1's HIR and its passes: `syntax_lowering_pass`, `monomorphization_pass`, `type_check_pass`, `ownership_pass` |
| `atlas_c/atlas_lir/` | v1's LIR and `hir_lowering_pass`; becomes the MIR in Phase 7 |
| `atlas_c/atlas_codegen/` | The C emitter and the runtime header |
| `base/` | Code with no Atlas77 knowledge: typed indices and `IndexVec`, the symbol interner, the source map and spans, diagnostics |
| `ast/` | The new tokens, lexer, AST, parser, printer and walker, for the specification's grammar (Appendix A) |
| `driver/` | The new parser's session, used by its corpus; merged with v1's pipeline in Phase 6 |
| `lib.rs`, `main.rs` | v1's pipeline and CLI |
| `deps.rs`, `package.rs`, `tcc.rs`, `atlas_docs/` | Dependencies, C shims, embedded TinyCC, documentation |

Phase 2 renames the v1 folders to one per IR (`hir/`, `lir/`, `c/`). The rules for folders, once they exist: a folder uses only `base/` and the IR folders before it (`ast` < `hir` < `thir` < `mir` < `c`); the driver uses everything; the CLI uses the driver.

Diagnostics: v1 reports miette errors with stable codes (`sema::invalid_list_size`); Phase 3 moves them to one `base::diagnostics::Diagnostic` type collected in a sink, keeping the codes, rendered on one line as `path:line:col: error[id]: message`.

## Projects (programs, not the compiler)

v1's manifest is `atlas.toml` with `[package]` (name, entry, compiler), `[dependencies]` (git or path), `[link]` and a `[c]` table. The target is §18 of the specification: `[package] name`, `[dependencies]` by `path` only, `[profile.debug]`/`[profile.release]`, and one `[c]` table with per-target tables such as `[c.windows]`; it arrives with milestone L5 of the roadmap. Whether v1's git dependencies and lockfile stay is undecided. `std` lives in its own repository, [atlas77-lang/std](https://github.com/atlas77-lang/std). Supported targets: Windows and Linux on x86-64, Linux on AArch64 and on 32-bit ARM.

- `examples/`: sample code written against the specification. `examples/core` sketches the `core` library, `examples/std` the standard library, `examples/project` a program. Every file must parse with the new parser; v1 cannot compile them.
- `specs/`: `OVERVIEW.md` and `SPECIFICATIONS.md`, indexed by `specs/README.md`.
- `tinycc/prebuilt/` and the `vendor/tinycc` submodule: the embedded TinyCC.

## Conventions

- Commit messages in this repo follow a light Conventional Commits style (`fix: ...`, `feat: ...`).
- Changelog: `make update-changelog TAG=<version>` runs `git cliff` to prepend `CHANGELOG.md`.
- `main` is the development branch; other branches hold version series.

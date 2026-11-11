# Refactor plan: back to v1, then refactor in place

Status: **accepted on 2026-11-11**, with these changes: everything stays on `main`, no branch; `self/` and v1's `examples/` are not restored, and the tests are written new; the parser is wired in at Phase 6, so the new AST to HIR lowering is written once. Nothing has been done yet.

The idea: restore the v1 compiler (commit `93c8d49`), keep the V2 work that does not depend on the rewrite (`base/`, the new parser, the specification, the guidelines), and turn v1 into the V2 compiler step by step. Every step leaves a compiler that builds and compiles the same programs to the same C, unless the step is explicitly a behaviour change.

This is the approach Martin Fowler calls the *strangler fig* (replace a working system piece by piece, never stop it), with Michael Feathers' rule from *Working Effectively with Legacy Code* in front of it: **put characterization tests around the code before changing it.** rustc went through the same kind of change: MIR (RFC 1211) was introduced into a working compiler, alongside the old code generator, until the old path could be deleted.

---

## 1. Where v1 stands (measured on 2026-11-10)

- `93c8d49` builds offline (`cargo build`, 30 s).
- **v1 has no tests.** CI runs `cargo test`, which runs nothing. Phase 1 exists because of this.
- 54 functions exceed 80 lines. The largest:

  | Function | Lines |
  | --- | --- |
  | `type_check_pass/mod.rs:1845` (`check_expr`) | 1,445 |
  | `hir_lowering_pass/mod.rs:773` | 751 |
  | `hir/error.rs:1571` | 639 |
  | `syntax_lowering_pass/mod.rs:2042` | 486 |
  | `atlas_codegen/mod.rs:605` | 440 |
  | `atlas_docs/mod.rs:254` | 438 |
  | `type_check_pass/mod.rs:1431` | 352 |

- 234 `unwrap()`, 16 `unsafe` (in `type_check_pass`, `lib.rs`, `package.rs`, `tcc.rs`), one `static mut` (`WARNINGS`, `type_check_pass/mod.rs:68`).
- Sizes: HIR data 2,259 lines; HIR and LIR passes 14,345; LIR and C emitter 1,763.
- The ownership pass imports `MonomorphizationPass` (guidelines §8.3: a pass uses another pass's output, not its internals).
- The type checker and the monomorphizer run in a loop of up to 128 rounds until no new instance is requested (`src/lib.rs:1145`).
- Known bugs in the type interner (`hir/arena.rs`, `hir/ty.rs`): `compute_literal_float_ty_id` ignores the literal's value, so two float literals of the same width share one interned type and the first value wins; `HirNamedTy` is interned by name only but compares and hashes its span, so the interned span is whichever came first.
- **The new parser against v1 source** (30 v1 examples, 4 files of `self/`): 7 of 34 parse unchanged; 19 of 34 after two textual rewrites (delete `import "...";`, write `*const T` as `*T`). The rest fail on `*this` receivers, `#[std::...]` attributes, `extend`, `~T()` destructors and uppercase base prefixes, all listed in Appendix B of the specification.

## 2. What it costs

| Part | Size | Risk |
| --- | --- | --- |
| Restoring v1 and bringing the V2 pieces back | an afternoon of git | none, if V2 is committed first |
| Tests around v1 (Phase 1) | small | none; it changes no compiler code |
| Splitting the giant functions (Phase 2) | medium, many small steps | low: generated C must stay identical |
| IDs, interners, one diagnostic type (Phases 3 and 4) | large: touches most of the 16,000 lines of passes | medium; done one entity at a time |
| HIR made immutable, THIR, worklist monomorphization (Phase 5) | large | medium to high: the loop at `lib.rs:1145` is the most fragile part |
| Frontend swap to the new parser (Phase 6) | medium | medium: the language changes with it |
| LIR to MIR, ownership on MIR (Phase 7) | large | high: move semantics was v1's hardest part |

The restore is easy. Converting the HIR and the LIR to IDs is most of the work, because the IDs reach into every pass. It has to be done in small steps, or it becomes the rewrite again.

## 3. Rules for the whole refactor

1. **A step is either a refactor or a behaviour change, never both** (guidelines §10.2). A refactor leaves the corpus output and the generated C unchanged.
2. **Snapshots that legitimately change** (for example, the order of emitted C functions once names become IDs) are updated in their own step, reviewed as a diff, with nothing else in it.
3. **No new language feature lands on a structure that is still scheduled for refactoring** (guidelines §10.3). Bugs are fixed, with a test.
4. **The specification is the target, not the current behaviour.** Until Phase 6, the compiler implements v1's language. A difference between v1 and the specification is recorded, not fixed in passing.
5. **Debt is listed, not hidden.** Every existing function over 80 lines and every file with `unwrap()` gets an `#[allow(...)]` with a `TODO(refactor)` comment, so that CI can run `clippy -D warnings` from day one and no *new* violation gets in. Removing an `allow` is progress you can count.

---

## Phase 0. Preserve V2, restore v1, all on `main`

The V2 work exists only in the git index today. Committing it first keeps it in `main`'s history, so the restore below loses nothing: any V2 file can be brought back later with `git checkout <that commit> -- <path>`.

```sh
git commit -m "feat: V2 rewrite up to M1 (parser)"     # V2, preserved in history
git tag v2-m1                                          # optional: a name for that commit
git checkout 93c8d49 -- src build.rs Cargo.toml        # v1's compiler, build script and dependencies
git rm -r src/cli                                      # V2's command line; v1's main.rs replaces it
```

`git checkout 93c8d49 -- src` overwrites the paths that exist in v1 and leaves the others alone, so `src/base`, `src/ast` and `src/driver` stay. `examples/` (the V2 samples), `self/`'s deletion, `specs/`, `tests/corpus/` and `tests/corpus.rs` are left as they are.

Then, by hand:

- `src/lib.rs`: add `pub mod base; pub mod ast; pub mod driver;` next to `atlas_c`. They use only each other (`ast` uses `base`; `driver` uses both), so they compile beside v1 without touching it. `driver` stays because `tests/corpus.rs` uses its `Session`; it holds nothing but parsing (274 lines).
- `Cargo.toml` (v1's, just restored): add the `[lints]` table with `unwrap_used` and `unsafe_code` at `warn`, not `deny`; Rule 5 turns them into errors file by file. Keep `[lib] doctest = false` and v1's `build = "build.rs"`.
- `.github/workflows/rust.yml`: V2's version runs `clippy -D warnings`, which fails on v1 until the `allow`s of Rule 5 are in. Add them in the same commit, or run clippy without `-D warnings` until Phase 1.4.
- `tests/corpus.rs` needs no change: `examples/` still holds the V2 samples, which the new parser must keep parsing.
- `CLAUDE.md` and `ROADMAP.md`: rewritten for the refactor (section 5 of this plan).

**Done when** `atlas77 build` works as it did at `93c8d49`, and `cargo test` runs the new parser's corpus.

## Phase 1. Characterization tests

The tests are written new, not taken from v1's `examples/` or `self/`. They are written in **v1 syntax**, because v1's parser is the one in use until Phase 6, where the codemod rewrites them. Keep them plain so that rewrite stays mechanical.

1. **A program runner** (`tests/programs.rs`) over two folders:
   - `tests/programs/run/`: each program is compiled, run, and its output compared with a `.stdout` file next to it.
   - `tests/programs/fail/`: each program states its expected errors in the file (`//~ ERROR sema::invalid_list_size`). v1 already gives its errors stable miette codes (86 in `hir/error.rs`), so no compiler change is needed.
2. **No `std` in the tests.** A test declares the C functions it needs itself, with the `extern fun printf<T>(format: *const uint8, data: T);` form v1's old `examples/empty.atlas` used, so the tests run without a network or a pinned `std`. v1 emits `int main` with no `return`, so the exit code is always 0 (C99 §5.1.2.2.3); a test that needs another one calls `extern fun exit(code: int32);`.
3. **Coverage checklist from v1's own enums**: at least one `run` test per variant of `HirExpr` (22), `HirStatement` (10) and the item kinds, and one `fail` test per error code, starting with the ones the type checker raises. The checklist lives in `tests/programs/README.md` and is ticked as tests land.
4. **Snapshots of the generated C** for every `run` program, and of the HIR through the existing `to-json` command. A refactor step must leave them byte-identical; this is the strongest check available, because it sees every change in code generation.
5. **CI** runs both corpora and `cargo clippy --all-targets -- -D warnings`, with the debt `allow`s of Rule 5.

**Done when** the checklist is complete, and a deliberate change in the type checker (flip one rule) makes the corpus fail.

## Phase 2. Mechanical refactors (no data structure changes)

The lowest risk. Generated C stays identical through every step.

1. Split `check_expr` (1,445 lines) into a dispatcher and one function per construct, in files named after the constructs (guidelines §1.2, §1.3).
2. The same for LIR lowering (751), syntax lowering (486), the C emitter (440) and `lib.rs:1455` (266).
3. Replace `static mut WARNINGS` with a diagnostics sink passed explicitly.
4. Remove the ownership pass's dependency on `MonomorphizationPass`.
5. Optional, as pure moves: rename `src/atlas_c/atlas_hir` to `src/hir`, `atlas_lir` to `src/lir`, `atlas_codegen` to `src/c` (guidelines' one folder per IR).

**Done when** no function in the type checker, the lowerings and the emitter exceeds 80 lines.

## Phase 3. Interned names and types, one diagnostic type

1. **Names**: `base::intern::Symbol` replaces `HirNameArena` and `&'hir str`. Mechanical: names are already interned, so pointer identity becomes integer identity.
2. **Types**: a `TyId` interner keyed by the type's structure replaces `&'hir HirTy` and the hash-based `HirTyId`. Spans leave the types. This fixes the two interner bugs of section 1, which is a behaviour change: fix them first, each with a test, then convert.
3. **Diagnostics**: `base::diagnostics::Diagnostic` replaces the `HirError` enum one pass at a time; the 639-line function in `hir/error.rs` disappears with the last conversion. Keep the existing codes as ids, so the corpus expectations do not change.

## Phase 4. Definitions and IDs in the HIR

1. **`DefId`s**: an item table gives every function, struct, union, enum, concept, method and constant an id. The `BTreeMap<&str, ...>` tables in `HirModuleBody` and `HirModuleSignature` become `IndexVec`s plus a name-to-`DefId` map used only by resolution.
2. **Name resolution moves into lowering**: `HirIdentExpr { name }` becomes a resolved local (`LocalId`) or definition (`DefId`). This is the step that makes the HIR more than a typed AST.
3. **Arenas**: `Box<HirExpr>` and `Vec<HirStatement>` become `ExprId` and `StmtId` in `IndexVec` arenas. Do it per node family, starting with statements (11 variants) before expressions (22).
4. **Desugarings with origin tags** (guidelines §2.1 and §4.3): `Const` statements become `Let`; integer and unsigned literals become one literal; `is_arrow` becomes a dereference plus a field; `ThisLiteral` becomes a local; `IntrinsicCall` becomes a `Call`. One construct per step.

## Phase 5. An immutable HIR and a THIR

1. **Types go to a side table** (`ExprId → TyId`) filled by the type checker. `set_ty` and the `ty` fields are deleted. After this step, nothing writes into the HIR once lowering has built it.
2. **A worklist replaces the 128-round loop**: checking a body requests an instance, the request is queued once, and each instance is checked once. This is where v1's performance most likely goes (unmeasured; measure it in Phase 1 to know).
3. **THIR**: checking one instance produces a THIR body, typed, with implicit operations explicit (guidelines §3.1). LIR lowering reads the THIR, not the HIR. The v1 HIR's shape (`ty` on every node, resolved call kinds) is close to what the THIR needs, so most of `hir/expr.rs` moves there.

**Done when** the HIR is never borrowed mutably after lowering, and the loop is gone.

## Phase 6. The new parser takes over

1. **A codemod** rewrites `tests/programs/` to the new syntax, for the mechanical items of Appendix B: imports of files, `*const T` and `*T`, receivers, attributes, destructors, base prefixes, commas between parameters. Its output is reviewed by hand once.
2. **A new syntax lowering** from `src/ast` to the HIR of Phase 4, for v1's feature set. Constructs the HIR cannot represent yet (`match`, `is`, enum payloads, references) get one diagnostic, `not-implemented-yet`, naming the construct.
3. **Delete** the v1 lexer and parser, and the `logos` dependency.
4. **The semantic items of Appendix B**, each a behaviour change with its tests: left-associative operators (v1 computes `10 - 3 - 2` as 9), the operator renames, fields destroyed in reverse declaration order, `bool` as `uint8_t`, `str` as a view, no enum-integer conversion.

The parser comes in here, not first, for two reasons. The syntax lowering is written once, against the final HIR, instead of once now and again after Phase 4. And Phases 1 to 5 keep v1-syntax programs as their safety net, which would otherwise have to be ported before the refactor could even start. Until then the new parser stays in the tree, compiled and tested by its own corpus.

## Phase 7. LIR to MIR, ownership on the MIR

1. **Flatten the LIR**: places and operands instead of nested `LirOperand` trees; one `Binary { op, .. }` instead of a variant per operator; ids instead of `String` labels, struct names and function names; a span on every statement.
2. **Layout from the target**: pointer width from the target, not the `(8, 8)` written in `layout_of_ty` (32-bit ARM is a supported target).
3. **Ownership on the MIR, same semantics first**: a dataflow over the CFG reproduces v1's move and delete checks and its destructor insertion, the generated C stays identical, and the HIR ownership pass is deleted.
4. **Then the semantics of the specification**, as behaviour changes: §11 (moves of types with destructors, every path must agree), §14.1 (overflow checks and the panic path), §19.9 (`#line`).

## Phase 8. The rest of the language

From here the work is the specification's features, in the order of `ROADMAP.md` (enums with payloads, `match` and `is`, references and derived values, concepts as the specification has them, const generics). Each one touches each stage once (guidelines §8.4). Closures and `#[escapes]` are deferred past the first prototype.

---

## 4. What V2 keeps from the rewrite

| Kept | Where it goes |
| --- | --- |
| `src/base` (indices, interner, source map, diagnostics) | used from Phase 3 |
| `src/ast` (lexer, parser, printer, walker) and its corpus | compiled from Phase 0, wired in Phase 6 |
| `src/driver` | kept for the parser's corpus runner; merged with v1's driver code in Phase 6 |
| `specs/`, `CODING_GUIDELINES.md` | the target of every phase |
| `examples/core`, `std`, `project` | stay in `examples/`, parsed by the corpus; compiled once the language reaches them |
| `src/cli` | dropped: v1's CLI (`build`, `check`, `docs`, `package`) stays; V2's `dump` is ported when needed |
| v1's `examples/` and `self/` | not restored; `tests/programs/` replaces them |

## 5. Documents to change with Phase 0

- `CLAUDE.md`: v1 is back and is refactored in place; drop "Do not port it"; the folder table describes v1's layout until Phase 2.5; the proposal rule for AI agents.
- `CODING_GUIDELINES.md`, introduction: the rules apply to every new or changed function; existing code reaches them through this plan, and Rule 5's `allow`s record what is left.
- `ROADMAP.md`: M2 to M8 are replaced by the phases above.
- `specs/OVERVIEW.md`, "Status": the compiler is v1, refactored in place, not written from zero.

## 6. Decisions

Settled on 2026-11-11: the order of the phases, with the parser wired in at Phase 6; everything on `main`; no `self/`, no v1 `examples/`, new tests instead.

Open: whether the giant functions of Phase 2 are split by you, or mechanically by an agent under the proposal rule, with the snapshots checking that nothing changed.

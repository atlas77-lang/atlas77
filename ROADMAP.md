# Atlas77 Roadmap

> NB: Names and version numbers are not final.

The compiler in this repository is **v1** (v0.8 "Reforge" and v0.9), being refactored in place into the compiler for the language of [specs/SPECIFICATIONS.md](specs/SPECIFICATIONS.md). It is not rewritten: every step keeps it working. [REFACTOR_PLAN.md](REFACTOR_PLAN.md) explains each phase, its steps and the rules they follow; this file tracks progress.

The language stays small: **C with generics and constraints, plus RAII**, with enums as a safe layer over unions, and operators. The first prototype leaves out closures and `#[escapes]`.

---

## Done

### v1 releases

**v0.8.0**
- [x] Bitwise copy-by-default, explicit move, explicit copy for types with a destructor
- [x] Remove references
- [x] Finalize syntax
- [x] Ownership pass rewrite (warn on move, error on delete)
- [x] C backend separation
- [x] Intrinsics system
- [x] Core C bridge (libc bindings)
- [x] Generic methods
- [x] Attributes system (`#[stuff]`)
- [x] `std`: `move`, `copy`, `swap`, `panic`, `assert`, `optional<T>`, `expected<T, E>`, `string`, `vector<T>`
- [x] Basic build system

**v0.9.0** (released 2026-09-19)
- [x] Git dependencies, lockfile, `std` moved to its own repository
- [x] `docs` command overhaul

Open v1 items moved below: the never type, operators, const generics and concepts are part of the language milestones; `std::array<T, N>` waits for const generics; variadic generics are undecided.

### Groundwork for the refactor
- [x] The specification, with its complete grammar (Appendix A) and what v1 code must change (Appendix B)
- [x] [CODING_GUIDELINES.md](CODING_GUIDELINES.md)
- [x] `base/`: typed indices, interner, source map, diagnostics
- [x] The new lexer and parser for the whole grammar, recovering after errors, with a printer, a walker and their corpus (`tests/corpus/`)
- [x] `examples/` rewritten against the specification (`core/`, `std/`, `project/`), all parsing

---

## The refactor

Each phase ends with every test passing. A refactor step leaves the generated C unchanged; a behaviour change is its own step, with its tests.

### Phase 0. Restore v1
- [ ] The V2 work committed, so it stays in history
- [ ] v1's `src/`, `build.rs` and `Cargo.toml` restored from `93c8d49`; `src/cli` removed
- [ ] `base`, `ast` and `driver` compiled beside v1; the parser's corpus passes
- [ ] `CLAUDE.md` rewritten for the refactor

### Phase 1. Tests
- [ ] A program runner: `tests/programs/run/` (output compared) and `tests/programs/fail/` (expected error codes)
- [ ] Tests written new, in v1 syntax, without `std`
- [ ] Coverage checklist: every `HirExpr` and `HirStatement` variant, every item kind, every error code
- [ ] Snapshots of the generated C and of the HIR (`to-json`)
- [ ] CI: both corpora, and `clippy -D warnings` with the existing debt listed as `allow`s

### Phase 2. Mechanical refactors
- [ ] `check_expr` (1,445 lines) split into one function per construct
- [ ] The same for LIR lowering, syntax lowering, the C emitter and `lib.rs`
- [ ] `static mut WARNINGS` replaced by a diagnostics sink
- [ ] The ownership pass no longer reaches into the monomorphizer
- [ ] Folders renamed to one per IR (`hir/`, `lir/`, `c/`)

### Phase 3. Interned names and types, one diagnostic type
- [ ] The two type interner bugs fixed, each with a test
- [ ] `Symbol` for names, `TyId` for types; spans out of types
- [ ] One `Diagnostic` type, keeping v1's error codes

### Phase 4. Definitions and IDs in the HIR
- [ ] `DefId`s and an item table instead of name-keyed maps
- [ ] Names resolved during lowering (`LocalId`, `DefId`)
- [ ] `ExprId` and `StmtId` arenas instead of boxes
- [ ] v1's duplicate constructs merged (`Const` into `Let`, the two integer literals, `->`, `this`, intrinsic calls)

### Phase 5. Immutable HIR, THIR
- [ ] Expression types in a side table; `set_ty` removed
- [ ] A monomorphization worklist instead of the 128-round loop
- [ ] THIR per instance; LIR lowering reads the THIR

### Phase 6. The new parser takes over
- [ ] A codemod rewrites `tests/programs/` to the new syntax
- [ ] New lowering from `src/ast` to the HIR; v1's lexer, parser and `logos` removed
- [ ] Appendix B's semantic changes, one at a time: left-associative operators, operator renames, destruction order, `bool` as `uint8_t`, `str` as a view, no enum-integer conversion

### Phase 7. MIR and ownership
- [ ] The LIR flattened into a MIR: places and operands, one binary instruction, ids, spans
- [ ] Layout from the target's pointer width
- [ ] Ownership on the MIR with v1's semantics; the HIR ownership pass removed
- [ ] The specification's ownership (§11.2, §11.5, §11.6), overflow checks and the panic path (§14.1), `#line` (§19.9)

---

## The language

After Phase 7, the compiler gains the specification's features in this order. Each one touches each stage once.

### L1. Names and items
- [ ] Imports, re-exports, visibility, `src/main.atlas` rules, one-file programs
- [ ] Enums with payloads, type aliases, constants, globals, `extern` items, primitive blocks
- [ ] `#[cfg]`, `#[c_name]`, `#[compiler]`, `#[default_variant]`, `#[lang]`, `#[intrinsic]`, `#[align]`

### L2. Non-generic type checking
- [ ] Literal typing and expected types, implicit conversions, built-in `as` (raw pointers to function types included, §17.6)
- [ ] References and binding rules, places, mutability
- [ ] Brace initialization, field defaults, variant shorthands
- [ ] Overloading by arity (§8.2), operators (§8.5)
- [ ] `if` and `match` as expressions, `is`, patterns, exhaustiveness, `?`, `for`
- [ ] The never type (§4.9)

### L3. Generics
- [ ] Checking at instantiation, with the instantiation chain in errors
- [ ] Argument deduction, constraints, duck-typed concepts, deduced concept parameters, type requirements and bindings
- [ ] Const generics and the constant evaluator, `const_assert`

### L4. References
- [ ] Derived values, returning and storing references (§11.7)
- [ ] `holds_no_references`

### L5. Libraries and projects
- [ ] `core` in Atlas77, embedded in the compiler
- [ ] `std` for the new language (`vector`, `string`, `box`, `rc`, `array`, printing, files)
- [ ] The manifest of §18 (path dependencies, profiles, the `[c]` table) and `atlas77 run`
- [ ] `examples/project` builds and runs on Windows, Linux and 32-bit ARM Linux

### L6. Hardening
- [ ] The defined-behaviour corpus run with TinyCC, GCC, Clang and MSVC, outputs compared (§19.8)
- [ ] Sanitizer runs of the generated C
- [ ] Diagnostics reviewed for every error the specification names

---

## After the first prototype

- [ ] Closures, the three callable properties, `std::function` (§10)
- [ ] `#[escapes]` (§11.8), once stores through raw pointers (as in `vector::push`) are covered

**Undecided:** packs (§9.8). Their one use in `examples/` is `std::function`.

## v1 features outside the specification

- **Language** (`extend` blocks, v1's concept forms and `std::` constraint names, the nullable markers, `~T()`, imports of files): they go when v1's parser goes, in Phase 6.
- **Tooling** (git dependencies and the lockfile, `docs`, `package`, `to-json`): v1 has them, and the specification has path dependencies only (§18.2). To decide: keep them as they are, or move them to the deferred list.

## After the core

Features deferred by the specification (Part II §B), in no fixed order. Each returns when a use needs it.

**Language:**
- [ ] User-defined attributes and run-time reflection
- [ ] Panic recovery
- [ ] `dyn`, or another form of dynamic dispatch
- [ ] Tuples, named-field variants, nested patterns, range syntax
- [ ] Compile-time function evaluation, then synthesis and expressions over const parameters in types
- [ ] Overloading by parameter types
- [ ] User conversions, as `operator as(&this) -> T`

**Stdlib:**
- [ ] Hash maps and sets, threads and synchronization, sockets, time
- [ ] Math library

**Graphics:**
> Will potentially be a separate package.
- [ ] `vec2`, `vec3`, `vec4`, matrices
- [ ] Vulkan, OpenGL or SDL bindings

**Tooling:**
- [ ] Test runner (`atlas77 test`)
- [ ] Targets beyond Windows and Linux on x86-64, Linux on AArch64 and 32-bit ARM
- [ ] Language server
- [ ] Self-hosting

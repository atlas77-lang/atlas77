# Coding guidelines for the Atlas77 compiler

These rules apply to the V2 compiler, which replaces v1 in place in this repository. The language it implements is specified in [specs/SPECIFICATIONS.md](specs/SPECIFICATIONS.md).

They exist because of what made v1 hard to change. Features were added on top of structures that no longer fit them, and the refactor each one called for was postponed, until the code became spaghetti: a type checker of more than 5,000 lines with a single `check_expr` of about 1,500, several constructs that do the same thing but each have their own checking code, an IR mutated in place by every pass, and an error type whose every variant had to be listed in three giant `match`es.

Sections 1 to 9 keep the structure able to grow. Section 10 is the one that failed in v1: refactoring at the moment it becomes necessary, not later.

---

## 1. Size

1. **A function is at most 80 lines**, enforced by Clippy (§9). Most should be under 40. A function that needs more is doing several things, and each of them gets a name.
2. **A `match` over an IR node is a dispatcher.** Each arm is one call, or a few lines at most: `ExprKind::Binary(op, left, right) => self.check_binary(id, op, left, right, expected)`. The work lives in the called function, in a module named after the construct.
3. **A file is at most about 800 lines.** Clippy cannot check this; review does. A pass is a directory, with one file per construct or concern: `thir/check/{literal, path, call, operator, brace, pattern, closure, ...}.rs`.
4. **A function has at most 6 parameters.** Beyond that, the parameters belong together in a struct, which usually turns out to be a concept the code was missing (a call site, an expectation, a span with its origin).

## 2. One construct, one implementation

This is the rule that matters most. When two constructs mean the same thing, there is one implementation, and both reach it.

1. **Canonicalize before checking.** If a construct is another construct in different syntax, and the rewrite does not depend on types, lower it in AST to HIR, with an origin tag (§4): `else if`, `while`, `e->f`, `a != b`.
2. **Route type-dependent equivalents through one shared function.** These are the families the V2 language has:

   | Shared function | Every construct that reaches it |
   | --- | --- |
   | `resolve_call(CallSite)` | function calls, method calls, `T::m(...)` calls, operators, `{ a, b }` (`new`), `as` on user types, `index`, `deref`, closure calls |
   | `coerce(expr, expected, CoercionSite)` | `let` initializers, arguments, `return`, `=`, object literal fields, array elements, branches of `if` and `match` |
   | `check_pattern(pattern, scrutinee, BindingSource)` | `match` arms, `is` |
   | `check_satisfaction(type, Constraint)` | constraints at calls, at type instantiations, in `const_assert` |
   | `instantiate(DefId, Substitution)` | generic functions, generic types, members of generic types |
   | `lookup_member(type, name)` | methods, fields, associated constants, type aliases, primitive block members |

   The site types (`CallSite`, `CoercionSite`, `BindingSource`) carry what differs, mostly for diagnostics: what is being called, from which construct, at which span. A new construct that reaches an existing family adds a site variant, never a parallel function.
3. **Before writing a new checking function, look for the family it belongs to.** Two functions with similar bodies are a missing abstraction, not a coincidence. Merge them when the second one appears, not when the fifth does.
4. **Never copy a block of code to change one line.** Extract the block, and make the difference a parameter.

## 3. Intermediate representations

1. **Four IRs, each with one job**: the AST (the syntax as written), the HIR (names resolved, type-free sugar removed), the THIR (one instance, typed, every implicit operation explicit), and the MIR (a control-flow graph). C is emitted from the MIR.
2. **An IR is never modified once built.** A pass reads one IR and produces the next, or records its results in a side table keyed by node id: types of expressions, resolutions of calls, binding modes. Mutation in place makes every pass depend on which earlier passes ran and in what order.
3. **Nodes live in arenas and refer to each other by typed index**: `ExprId`, `PatId`, `DefId`, `LocalId`, `TyId`, each a newtype over `u32`, with storage in an indexed vector. Indices are `Copy`, need no lifetime parameters, and make side tables cheap.
4. **Types and identifiers are interned.** Two equal types have the same `TyId`, so comparing types is comparing integers.
5. **Every IR enum is matched exhaustively.** No `_ =>` arm on `ExprKind`, `StmtKind`, `PatKind`, `ItemKind`, `TyKind` or MIR enums: adding a variant must break the build at every place that has to handle it. A pass that ignores most variants uses the IR's walker (rule 6) instead of a wildcard.
6. **Each IR has a walker**: one `walk_expr`, `walk_stmt` and so on that visits children, so that a pass interested in a few node kinds overrides only those. Traversal is written once per IR, not once per pass.

## 4. Diagnostics

1. **One diagnostic type** for the whole compiler: a severity, a message, a primary span with a label, secondary labels, notes and suggestions. Not one struct per error.
2. **Each pass has a `diagnostics.rs`** with one small constructor function per message: `fn mismatched_types(found: TyId, expected: TyId, site: CoercionSite) -> Diagnostic`. The text lives there, in one place per pass, so wording stays consistent and nothing has to list every error.
3. **Every node carries its origin**: written by the user, or produced by a desugaring of a named construct (`for`, `?`, `is`, `while`, a field default, an inserted destructor). A diagnostic produced on a desugared node phrases itself from the origin: "the iterator of this `for` loop", not a generated name.
4. **Errors never stop a pass.** A failed expression gets the error type, which is compatible with everything and reports nothing further, so one mistake produces one message, not a cascade. An item that has errors is skipped by later passes; the other items continue. There is no pass-wide gravity level.
5. **Every diagnostic has a test** that produces it (§7), and the specification section it enforces in a comment where it is raised.
6. **A message names what the user wrote**: types as the user can write them (`std::optional<int32>`, not `core::optional<int32>`, when the library depends on `std`), the construct by its syntax.

## 5. Errors in the compiler itself

1. **No `unwrap()`** (denied in `Cargo.toml`). `expect("...")` only where the message states the invariant that makes failure impossible.
2. **User mistakes are diagnostics, never panics.**
3. **A broken invariant is an internal compiler error**, raised through one macro that reports the span being processed and the pass, so a crash is a bug report rather than a mystery.

## 6. Naming and comments

1. **Full words.** The common compiler abbreviations are allowed: `ty`, `def`, `expr`, `stmt`, `pat`, `span`, `id`. Others are spelled out.
2. **A function is named for what it decides or produces**: `check_binary`, `lower_for_loop`, `resolve_call`, `coerce`. `handle_*`, `process_*` and `do_*` say nothing.
3. **Comments say why, and cite the specification**: `// §8.2.3, step 1: an exact non-generic candidate beats any generic one.` What the code does should be readable from the code.
4. **A behaviour change and its specification change land together.** When the code and `specs/SPECIFICATIONS.md` disagree, one of them is a bug, and the change says which.

## 7. Tests

1. **Every language feature lands with tests** in the corpus: programs that must compile (and run, once the backend exists, with their expected output), and programs that must fail, with each expected diagnostic written in the file where it occurs (`//~ ERROR mismatched types`).
2. **Pure helpers get unit tests**: the constant evaluator, the deduction table, mangling, literal parsing.
3. **The parser has a round-trip test**: printing the AST and parsing the result gives the same AST.
4. **A fixed bug gets a test** that failed before the fix.

## 8. Structure of a pass

1. **One entry point per pass**, taking its input IR and a context, returning its output IR or side tables plus diagnostics.
2. **No global or static mutable state.** What several passes share (interners, the item table, the diagnostic sink) is in a context passed explicitly.
3. **A pass does not reach into another pass's internals.** It uses the other pass's public output.
4. **Adding a language feature touches each stage once**: the parser, AST to HIR lowering, THIR checking, MIR lowering, C emission, and the tests. A feature that needs edits in several places within one stage is a sign that a family from §2 is missing.
5. **A pass either transforms or analyses, never both.** A transforming pass produces a new IR (MIR building, drop elaboration); an analysis reads an IR and produces diagnostics or side tables (control-flow checks, reference checks). Two analyses over the same IR stay separate passes even when both are dataflow: ownership and drop elaboration, which inserts drops, is one pass, and the reference checks that read its output are another.
6. **Facts needed out of order are queries**, not passes: item signatures, constant values, layouts and computed properties. A query is computed on first request and cached in a memoizing table keyed by its input (`DefId`, or `TyId` for layouts). An entry is marked in progress while it is computed, and a request that finds its own entry in progress is a cycle error naming the chain (an array length that depends on a constant whose type depends on that length), never a recursion.

## 9. Tooling

1. **Warnings are errors in CI**: `cargo clippy --all-targets -- -D warnings`, which reports rustc's warnings too. Not through `#![deny(warnings)]` in source, which turns every lint a new Rust release adds into a broken build (Rust Design Patterns, "`#![deny(warnings)]`" anti-pattern), and not through `RUSTFLAGS`, which would replace the target flags in `.cargo/config.toml`.
2. **Lints live in `Cargo.toml`'s `[lints]` table**: `clippy::unwrap_used` denied, `unsafe_code` denied (allowed only in the module that binds TinyCC), and `clippy::too_many_lines` enforcing §1 with `too-many-lines-threshold = 80` in `clippy.toml`.
3. **`cargo fmt`** formats every file; formatting is never discussed in review.
4. **A new dependency needs a reason** written in the change that adds it: what it saves, and why writing it ourselves is worse.

## 10. Refactor when it becomes necessary

A structure that fit five features rarely fits fifteen. That is normal; what is not acceptable is building the sixteenth on top of it anyway. Kent Beck's rule applies: make the change easy, then make the easy change.

1. **These are triggers, and when one fires the refactor comes first**, before the feature that fired it:
   - a second copy of a piece of logic is about to be written (§2, rule 3);
   - a function or file is about to cross a limit of §1;
   - a feature needs edits in more than one place within one stage (§8, rule 4);
   - a special case is about to be added for one construct inside code meant for all of them (`if this is the brace form, then ...`);
   - a pass needs to know how another pass works inside, rather than what it produces.
2. **The refactor is its own change**, with no change of behaviour: the test corpus passes before and after it, unchanged. Then the feature is built on the new structure, as a second change. Mixing the two makes a failure impossible to place.
3. **"Later" is not a plan.** A refactor that cannot be done now gets a `TODO(refactor)` comment naming the trigger and an entry in the roadmap, and no further feature is built on the structure it concerns until it is done.
4. **Code that no longer fits the language is replaced, not patched.** When the specification changes a construct's meaning, the code that implemented the old meaning is rewritten for the new one rather than bent to cover both.
5. **Deleting code is progress.** A refactor that merges two paths into one, or removes a special case, is worth doing for that alone.

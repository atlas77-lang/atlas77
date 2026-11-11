# V2 examples

Sample code written against [specs/SPECIFICATIONS.md](../specs/SPECIFICATIONS.md). Every file must parse with no diagnostic and print stably: `tests/corpus.rs` checks this on each `cargo test`. Checking beyond syntax arrives with the later milestones of [ROADMAP.md](../ROADMAP.md), so the code follows the specification by reading, not by compiler.

| Directory | What it shows |
| --- | --- |
| `core/` | A sketch of `core`, which ships inside the compiler: lang items and intrinsics (`lang.atlas`), `optional` and `expected` (`option.atlas`), the iteration concepts and adapters (`iter.atlas`), formatting, hashing and the common concepts (`fmt.atlas`), and primitive blocks (`primitive.atlas`) |
| `std/` | A sketch of `std` as a project: allocation through C (`memory.atlas`), `box`, `rc`, the type-erased `function`, `vector`, `string`, FNV-1a hashing, printing, and system calls chosen per target with `#![cfg]` (`sys/`) |
| `project/` | A small program, `arena`: value types with operators and a C call, an enum with payloads, errors as values with `?`, moves, references, `delete`, closures stored with `#[escapes]`, and per-target code |

## Questions the examples raised

Each is a place where the specification is silent or awkward. They are not decided yet.

1. **Arrays and slice members.** A method call never converts its receiver (§5.7.2, rule 2), so `array.slice(a, b)` finds nothing unless `[T; N]`'s primitive block declares `slice` itself (`core/primitive.atlas` does, through an annotated `let`). Either every slice member is repeated on arrays, or the receiver of a method call may convert an array place to a slice.
2. **Several primitive blocks for one type.** §3.14 does not say whether `primitive str { }` may appear twice (for example once per file of `core`). The examples keep one block per type.
3. **Variant shorthand in a deduced argument.** `option.ok_or(.missing_key)` fails: `E` is deduced from the argument, and the shorthand needs an expected type (§5.8, rule 8). The examples write `arena::game_error::missing_key`.
4. **Deduction from the expected result.** `std::function<unit, arena::event>::new(handler)` spells its arguments, because §8.7 does not say whether the expected type of a call's result takes part in deduction (`R` and `Args...` appear only in the result of `new`).
5. **Lifetime of format arguments.** `core::format_argument` holds a raw pointer, so by §11.7.2 it is not a derived value, and `[{value}]` outliving `value` is not detected. §16.3, rule 2 says it is derived; the two disagree.
6. **`min` and `max`.** `core` (§16.5) has neither; `std/sys/windows.atlas` writes the comparison by hand.
7. **Members of every integer type.** `primitive.atlas` shows `int32` only; `std/hash.atlas` assumes `wrapping_mul` exists on `uint64` as on every integer type. §16.5 lists member names without signatures.

Two earlier questions remain open as well: a closure with omitted parameter types cannot use parameters deduced from constraints (§8.7.3, steps 5 and 6; see `core/iter.atlas`), and an array literal passed to a `[T; N]` parameter has no specified deduction of `N`.

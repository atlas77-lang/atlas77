# Atlas77: overview and philosophy

Atlas77 is an experimental, statically typed systems programming language: a goofy cousin to C++. It compiles to C, which TinyCC (embedded in the compiler), GCC, Clang or MSVC turn into a native program. This page explains the idea behind the language; [SPECIFICATIONS.md](SPECIFICATIONS.md) gives the rules.

## Why it exists

Atlas77 is a hobby language, made to learn how languages and compilers work, and to be usable for its author's own projects. The concrete goal is to write, in order:

1. a game engine;
2. a game framework, with its own networking over TCP and UDP;
3. a multiplayer isometric action RPG on top of both.

Along the way, the language should have bindings to the usual graphics and platform libraries (raylib, OpenGL, Vulkan, SDL), written through its C interface.

## Principles

1. **A tiny core, everything else in libraries.** The language itself is kept small. What can be written in Atlas77 is written in `core` or `std`, not built into the compiler. Features are added when someone needs them, not in anticipation.
2. **Safety you choose, and that is easy to choose.** Unsafe tools (raw pointers, C calls, unchecked memory functions) are always available. The safe forms (references, slices, checked indexing, `optional` and `expected`) should be at least as convenient, ideally more, so that code goes to them naturally. Atlas77 does not promise Rust's level of safety: references are checked where a single function can see the problem, and otherwise trusted as in C++.
3. **No undefined behaviour outside a short, explicit list.** Integer overflow, shifts, division, conversions and evaluation order behave the same on every target and with every supported C compiler. Only raw pointer misuse, broken C contracts, data races and a few raw-memory primitives are undefined.
4. **Practical first.** The language is meant for real programs. Lessons from C++ guide its safety rules, but never at the cost of everyday features.
5. **No hidden code.** The only user code the compiler runs on its own is a destructor. Copies, conversions and moves never run user code behind the reader's back.
6. **Likely bugs are warnings, certain ones are errors.** When the compiler suspects but cannot prove a mistake, it warns rather than staying silent or refusing the program.
7. **32-bit targets count.** A 32-bit Raspberry Pi is a real target; nothing assumes 64-bit pointers.

## What it looks like

```atlas
import std::vector;

enum shape {
    circle(float32);
    rect(float32, float32);

    fun area(&this) -> float32 {
        return match this {
            .circle(r) => 3.14159 * r * r;
            .rect(w, h) => w * h;
        };
    }
}

fun main() {
    let shapes: vector<shape> = {};
    shapes.push(.circle(1.0));
    shapes.push(.rect(2.0, 3.0));

    let total: float32 = 0.0;
    for s in shapes { total += s.area(); }
    std::print("total area: {}\n", [{total}]);
}
```

## Relationship to other languages

Atlas77 borrows from the systems languages: C and C++ (value semantics, destructors, templates checked at instantiation, duck-typed concepts), Rust (moves, `optional` and `expected`, `?`, exhaustive `match`) and Zig (defined arithmetic, a C backend contract). It also takes lessons, good and bad, from Java, C#, Python and JavaScript.

## Non-goals

- Replacing an existing language.
- Becoming a standard, or being used in production by others. That would be nice, but it is not a goal.
- Backwards compatibility at any cost. When a foundation is wrong, it is fixed, and the breaking change is documented with how to update code.

## Versions and stability

Versions follow `v<MAJOR>.<MINOR>.<PATCH>`, with an optional `alpha`, `beta` or `rc_<number>` tag for versions that implement everything but are not fully tested. Before 1.0, anything may change. After 1.0, a new major version may break compatibility; a minor version may break it only for a safety fix, documented with the reason and the way to update code.

## Status

The current compiler, written in Rust, implements v1 of the language. V2 is specified in [SPECIFICATIONS.md](SPECIFICATIONS.md): it is a trimmed "core" that a new compiler, written from zero, implements first, with features added back when they are needed. Writing the compiler in Atlas77 itself remains a long-term goal.

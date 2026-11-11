# Atlas77 Specification

**Version:** V2 core, draft 2 (2026-10-24).

This document specifies the **Atlas77 core**: the language a compiler must implement so that the language runs, the `core` and `std` libraries can be written in Atlas77, and C libraries can be called through a simple foreign function interface. Part I gives the rules of the core. Part II lists every feature from the earlier V2 work that is not in the core, each marked dropped or deferred, with its reason.

It is the only specification of Atlas77. The earlier V2 design documents were removed when it was adopted (Part II §C).

---

## 0. Conventions

### 0.1 What decides membership in the core

The core is built around three pillars: **generic programming** with duck-typed concepts (§9), **ownership** with destructors and destructive moves (§11), and **the C boundary** (§17, §19). A feature is in the core when one of these holds:

1. the language cannot run without it, or `core` and `std` cannot be written without it;
2. a pillar needs it;
3. the first milestone of the game engine needs it: an OpenGL 4.6 renderer, with its windowing and platform libraries, on the targets of §18.4.

A request alone does not admit a feature. Everything else is in Part II. **A feature not listed in Part II as dropped is deferred**: it may return when someone needs it, through a proposal that states the need.

### 0.2 Normative words

| Word | Meaning |
| --- | --- |
| **must**, **must not** | a requirement on programs or on implementations |
| **error** | the program is ill-formed; the compiler rejects it with a diagnostic |
| **warning** | the program is well-formed; the compiler reports a diagnostic |
| **may** | a permission |
| **unspecified** | one of the behaviours listed, chosen by the implementation |
| **undefined** | used only for the unchecked operations of §14.8 |

Examples and notes are not normative. Diagnostic codes are left to the implementation: each rule says whether a violation is an error or a warning, and what the message must name.

### 0.3 Principles

1. **Behaviour is defined everywhere**, on every target and with every supported C compiler, except the unchecked operations of §14.8.
2. **Usable for real software first.** Safety rules come from C++ experience, and must not crowd out everyday features.
3. **No user code runs implicitly**, except the destructors (§11.6) that the compiler calls.
4. **Likely bugs that cannot be proved are warnings**; errors are reserved for certainties.
5. **Convenience syntax waits until someone asks for it.**
6. **32-bit targets are first-class**: nothing assumes 64-bit pointers.
7. **Users write `library::item`**, whatever the library's file tree.

### 0.4 Grammar notation

Grammar fragments use EBNF: `'text'` is a token, `[ A ]` optional, `{ A }` zero or more, `A | B` alternatives, `(* ... *)` a comment. They are given where the syntax is not obvious from the examples. The complete grammar is Appendix A.

---

# Part I. The core language

## 1. Lexical structure

### 1.1 Source files

1. A source file is UTF-8 text with the extension `.atlas`. Bytes that are not valid UTF-8 are an error.
2. A byte order mark at the start of a file is ignored.
3. A line ends at a line feed (U+000A); a carriage return immediately before it belongs to the line ending. Diagnostics count lines this way, and columns in Unicode scalar values.

### 1.2 Whitespace and comments

1. **Whitespace** is space, horizontal tab, line feed, form feed and carriage return. Any other character outside a token, comment or literal, other Unicode spaces included, is an error.
2. **A line comment** starts with `//` and runs to the end of the line, unless it starts with `//!`.
3. **A block comment** runs from `/*` to the first following `*/`. Block comments do not nest. One that reaches the end of the file is an error.
4. **A documentation comment** starts with `//!`. Consecutive lines form one block, which documents the declaration that follows it, attributes included: an item, a member, a field or a variant. No blank line may separate them.
5. **A block that starts the file**, with only whitespace before it, and that a blank line follows, documents the file itself.
6. **Any other block that documents nothing** is a warning.

### 1.3 Tokens

1. A file is divided into identifiers, keywords, literals and punctuation, taking at each position the longest sequence that forms a token: `>>=` is one token.
2. **The parser splits a token** only to close a generic argument list: `>>` into `>` `>`, `>=` into `>` `=`, `>>=` into `>` `>=`. So `vector<vector<int32>>` parses, and `a > > b` is never a shift.

### 1.4 Identifiers

1. An identifier starts with `_` or an ASCII letter (`a` to `z`, `A` to `Z`), followed by ASCII letters, ASCII digits and `_`. It is not a strict keyword and not `_` alone.
2. **ASCII only**: a letter or digit outside ASCII is an error wherever an identifier could stand. Text outside ASCII is written in string and character literals and in comments, which accept any Unicode scalar value.
3. **`_` alone** is the wildcard, used in patterns, in `let _ = e;`, and in constraints (§9.3).

### 1.5 Keywords

**Strict keywords**, never identifiers:

| Group | Keywords |
| --- | --- |
| declarations | `concept` `const` `const_assert` `enum` `extern` `fun` `import` `let` `namespace` `operator` `struct` `union` |
| visibility | `private` `public` |
| control flow | `break` `continue` `else` `for` `if` `in` `loop` `match` `return` `while` |
| expressions | `as` `delete` `move` `this` |
| literals | `false` `null` `true` |
| types | `This` `bool` `char` `float32` `float64` `int8` `int16` `int32` `int64` `intsz` `str` `uint8` `uint16` `uint32` `uint64` `uintsz` `unit` |
| reserved, no meaning in the core | `__atomic` `auto` `catch` `class` `comptime` `extend` `implicit` `sealed` `then` `throw` `try` `where` |

**Contextual keywords**, identifiers except in these positions:

| Word | Keyword when |
| --- | --- |
| `global` | it starts an item (§3.10) |
| `is` | it follows a complete expression (§5.15) |
| `mut` | it follows `*`, `&` or `[` in a type, `&` in a receiver, a capture or a pattern |
| `type` | it starts an item or a member: a type alias (§3.11) |
| `primitive` | it starts an item in `core` (§3.14) |

### 1.6 Literals

#### 1.6.1 Integers

```atlas
let a = 1_000_000;          // decimal, with separators
let b = 0xFF;               // hexadecimal; also 0o17 (octal) and 0b1010 (binary)
let c = 42u;                // the `u` suffix makes it unsigned
```

1. One `_` may separate two digits; a leading, trailing, doubled `_`, or one right after the base prefix, is an error. Prefixes (`0x`, `0o`, `0b`) and the suffix `u` are lowercase; hexadecimal digits may be either case. `u` applies to based literals too: `0xFFu`.
2. A leading zero means nothing: `007` is seven.
3. The value must fit in 64 bits unsigned, or it is an error.
4. There is no minus sign in a literal: `-5` is negation applied to `5`, and §5.2 makes `-128` a valid `int8`.

#### 1.6.2 Floating point

`1.5`, `6.674_30e-11`, `1e9`, `2.5E+3`, `123f`. Both sides of the point need digits (`.5` and `5.` are not literals), so `{ .x = 1 }` stays unambiguous. The exponent is `e` or `E` with an optional sign. `123f` is `123.0`; the suffix `f`, lowercase, makes a decimal literal floating point and does not choose `float32`. There are no hexadecimal floating-point literals. Appendix A.1 gives the exact forms.

#### 1.6.3 Characters and strings

1. **A character literal** `'a'` holds exactly one Unicode scalar value and has type `char`. Empty or longer literals are errors, and so is an unknown escape in one.
2. **A string literal** `"text"` holds UTF-8 text and has type `str`, or `*uint8` where that type is expected (§5.2). It may span lines; a line ending inside it is always one line feed, whatever the file uses. Its bytes are stored once, read-only, followed by a NUL byte that is not part of its length.
3. **Escapes**: `\n`, `\r`, `\t`, `\0`, `\\`, `\'`, `\"`, `\x` with two hex digits from `00` to `7F`, and `\u{...}` with one to six hex digits naming a scalar value (no surrogates, at most `10FFFF`). A malformed escape is an error. An unknown escape in a string is a warning and keeps both characters: `"C:\path"` contains a backslash.

#### 1.6.4 Others

`true` and `false` are `bool`; `null` is the null pointer (§4.13); `()` is the `unit` value.

### 1.7 Punctuation

| Group | Tokens |
| --- | --- |
| grouping | `(` `)` `[` `]` `{` `}` |
| separators | `,` `;` `:` `::` `.` `...` |
| arrows | `->` `=>` |
| arithmetic | `+` `-` `*` `/` `%` |
| bitwise | `&` `\|` `^` `~` `<<` `>>` |
| logical | `&&` `\|\|` `!` |
| comparison | `==` `!=` `<` `<=` `>` `>=` |
| assignment | `=` `+=` `-=` `*=` `/=` `%=` `&=` `\|=` `^=` `<<=` `>>=` |
| other | `#` `?` |
| reserved, no meaning in the core | `..` `..=` `<-` |

Any other character outside a literal or comment, such as `@`, `$` or a backtick, is an error. A reserved token is an error that names the deferred feature it belongs to (ranges, initialization). Longest match applies to them too: `x<-1` is the reserved `<-`, and the error suggests `x < -1`.

---

## 2. Libraries, files and names

### 2.1 Libraries

1. **A library** is a named set of source files compiled together: all the `.atlas` files under its `src/` directory, at any depth. A program is a **root library**, the project being built, plus its dependencies, transitively. The order in which files are read has no effect.
2. **Its name** is the `[package] name` of its manifest (§18.1), an identifier unique in the program.
3. **`src/main.atlas`**:
   - in the root library, it is compiled with the other files and must declare `fun main` (§3.2.3);
   - in any other library, it is not read;
   - its items are visible only in that file; marking one `public` is an error.
4. **A single file outside every project's `src/`** is compiled as a one-file program, named after the file's stem with every character that cannot appear in an identifier replaced by `_`, and a leading `_` added before a digit.
5. **Dependencies have no cycles.**

### 2.2 Namespaces

1. **Every library is a namespace with its name.** A top-level item of any of its files is a member of it: an item `vector` in library `std` is `std::vector`, whatever folder its file is in.
2. **Namespace blocks** add a level: `namespace ffi { ... }` in `core` declares members of `core::ffi`, and `namespace a::b { }` is `namespace a { namespace b { } }`. Blocks with one path, in one file or several, contribute to one namespace. A namespace has no visibility of its own.
3. **A library may not open a top-level namespace with its own name**: `namespace std { }` inside `std` is an error.
4. **One name, one meaning per scope**: two items with one name in one namespace are an error, unless all are functions, which then form an overload set (§8.2).
5. **Declaration order is irrelevant** within a library.

### 2.3 Names in scope

1. **Lookup** goes from the innermost scope outward: block scopes (locals and pattern, closure and `for` bindings), the function's parameters, the generic parameters of the function and then of its enclosing type or concept, the enclosing namespace blocks with their imports, the file (its `private` items and top-level imports), the library (its non-`private` top-level items), and finally library names (its own, its direct dependencies, and `core`).
2. **Members of a type are never in unqualified scope**; they are reached through `this`, `This` or a path.
3. **There is no prelude.** Primitive types and `This` are keywords; everything else needs an item, an import or a path.
4. **An inner declaration shadows an outer one.** A name found nowhere is an error. A name that exists only in declarations a `cfg` made inactive is an error naming the targets where it exists (§2.6).
5. **Conflicts are reported at the declaration**: an import that conflicts with another name in its scope; a top-level item named like a library in scope (`core`, `std`, a dependency, the library itself); two `private` items of one file, or a `private` item and a library-wide one, with one name (functions excepted).
6. **Qualified paths** `a::b::c`: the first segment is looked up as above, skipping locals and parameters; each following one among the members of what the path names so far: a library's or namespace's items; a type's static members, associated constants, type aliases and enum variants; a generic parameter's members, resolved at instantiation (§9.6). A path may begin with a primitive type: `int32::maximum`. A segment that exists but is not visible is an error that names its visibility.

### 2.4 Dependencies in scope

1. **Only direct dependencies** are in scope. Naming a library reached only through another is an error that suggests declaring it. Values of types from indirect dependencies may still be used without naming them.
2. **`core` is always in scope.** **`std`** is a dependency like any other, listed in the manifest (§18.2).

### 2.5 Visibility

| Written on an item | Visible in |
| --- | --- |
| `private` | its file |
| nothing | every file of its library |
| `public` | every library that can name its library, as `library::item` |

1. **A `public` item's signature may mention only `public` types**: parameter, return and public field types, the target of a public alias, and constraints. Otherwise it is an error.
2. **Members** take `public:` and `private:` labels in the type's body, each applying to the members after it until the next label. Before the first label, members are `private`. A member carries no visibility keyword of its own: `public fun f()` in a type body is an error that suggests a label. A `private` member is visible in its type's body only; a `public` member wherever its type is.

### 2.6 Imports and conditional compilation

```atlas
import std::vector;                         // `vector<T>` in this file means `std::vector<T>`
import std::io;                             // a namespace: `io::file`
import long_library_name as lib;
public import core::optional;               // a re-export: `mylib::optional` is `core::optional`
```

1. **An import only shortens a name.** It binds its last segment, or the `as` name, and never makes visible what was not. At a file's top level it applies to the file; in a namespace block, to that block.
2. **What may be imported**: a library (only with `as`; without `as` it is an error, since the library is already in scope), a namespace, or an item of a library or namespace. Importing a function imports its whole overload set. Members of types cannot be imported. An unused import is a warning.
3. **There is no wildcard import.**
4. **`public import`** re-exports: the item becomes a member of the importing namespace too, and both names denote one item. It cannot widen visibility. Diagnostics name an item by the path the current library can write.
5. **`#[cfg(predicate)]`** on an item, member, field or variant keeps it only for the targets and builds where the predicate holds; `#![cfg(predicate)]` before the first item of a file applies to the whole file. Several must all hold. The predicates are a closed set:

   | Group | Predicates |
   | --- | --- |
   | operating system | `windows` `linux` |
   | family | `unix` (Linux) |
   | architecture | `arch(x86_64)` `arch(arm64)` `arch(arm32)` |
   | C environment | `msvc` `gnu` |
   | profile | `debug` `release` |
   | build | `no_std`: no library of the program depends on `std` (§18.2) |
   | combinators | `not(p)`, `all(p, ...)`, `any(p, ...)` |

   An unknown or malformed predicate is an error. `cfg` is evaluated after parsing and before name lookup; inactive code is parsed but not checked.

---

## 3. Items

### 3.1 Items in general

```ebnf
Item = { Attribute } [ 'public' | 'private' ] ItemKind ;
ItemKind = Function | Struct | Union | Enum | Concept | Constant | Global | TypeAlias
         | Namespace | Import | ExternItem | ConstAssert | PrimitiveBlock ;
```

1. Attributes (§15) come before the visibility. Visibility may be written on every item except a namespace, a `const_assert` and a primitive block; an import takes only `public`.
2. Items appear at the top level of a file or in a namespace block. Functions, types and concepts are never declared inside a function body; closures (§10) serve as local functions.

### 3.2 Functions

#### 3.2.1 Declaration

```atlas
fun area(width: float32, height: float32) -> float32 { return width * height; }
fun log(message: str) { ... }                                  // returns unit
fun fail(message: str) -> ! { core::panic(message); }           // never returns
fun count<C: core::iterable<int32>>(items: &C) -> uintsz { ... }
fun forward<R, Args...>(f: fun(Args...) -> R, arguments: Args...) -> R { return f(arguments...); }
```

1. Parameters are separated by commas, with a trailing comma allowed, and have distinct names; a parameter named `_` is not bound.
2. **An omitted return type is `unit`.** `!` means the function never returns (§4.9).
3. **The body is a block.** `;` instead of a body is allowed only for a concept requirement (§3.7), an `extern` function (§3.12), and an `#[intrinsic]` function or primitive block member in `core` (§3.14, §16), which the compiler implements: `#[intrinsic] public fun size_of<T>() -> uintsz;`. An intrinsic is never `extern`, so it may be generic.
4. **Parameters have no default values**; overloads (§8.2) serve that need.
5. **A pack parameter** (`arguments: Args...`) may only be the last parameter of a function that declares the pack `Args...` (§9.8).

#### 3.2.2 Generic parameters

```ebnf
GenericParameters = '<' GenericParameter { ',' GenericParameter } [ ',' ] '>' ;
GenericParameter  = Ident [ ':' Constraint { '+' Constraint } ]   (* a type parameter *)
                  | 'const' Ident ':' Type                         (* a const parameter, §9.7 *)
                  | Ident '...' ;                                  (* a type pack, §9.8 *)
Constraint        = Path [ '<' ConstraintArgument { ',' ConstraintArgument } [ ',' ] '>' ] ;
                                                                   (* a concept or a property, with its arguments *)
ConstraintArgument= Type | ConstantExpression | '_'
                  | '.' Ident '=' Type ;                           (* a binding, after the positional arguments, §9.3.2 *)
```

1. **A const parameter's type** is an integer type, `bool` or `char`.
2. **At most one pack parameter**, last in the list. It takes no constraints.
3. **Type parameters have no defaults.**
4. **Constraints** name concepts (§9.1) or compiler-computed properties (§11.3), with arguments: `T: core::equatable<T> + core::hashable`.

#### 3.2.3 The entry point

The root library of an executable declares `main` in `src/main.atlas`:

| Signature | Exit status |
| --- | --- |
| `fun main()` | 0 |
| `fun main() -> int32` | the returned value |
| `fun main() -> core::expected<unit, E>` | 0 on `.ok`; 1 on `.error`, after printing `error: ` and the error to standard error, through its `format` member when `E` satisfies `core::formattable` (§16.3), or the type's name otherwise |

Any other signature, or a missing `main`, is an error. A panic ends the process as §13.4 specifies. Command-line arguments come from `std`.

### 3.3 Structs

```atlas
public struct buffer {
  public:
    length: uintsz = 0;
    fun is_empty(&this) -> bool { return this.length == 0; }
    fun destroy(&mut this) { if this.data != null { std::free(this.data); } }
  private:
    data: *mut uint8 = null;
    capacity: uintsz = 0;
}
```

1. **A struct body** holds fields, methods, operators, associated constants (§3.6), type aliases (§3.11), `const_assert` items and visibility labels, in any order.
2. **Fields** are stored in declaration order (§4.11). Their names are distinct from each other and from every member.
3. **A field default** is an expression checked once, in the scope of the type, so it may use the type's private members. It is evaluated each time a value is built without naming that field (§5.8).
4. **A struct with no fields** is allowed.
5. **A struct may not contain itself by value**, directly or through other fields; through a pointer it may.
6. **`fun destroy(&mut this)`** is the destructor (§11.6).

### 3.4 Unions

```atlas
extern union clear_value { color: [float32; 4]; depth: float32; }
```

1. **A union** has at least one field, no field defaults, and every field trivially destructible (§11.3). It may declare members after its fields, as a struct does, except `destroy`.
2. All fields start at the same address. Reading a field other than the one last written reinterprets the bytes (§14.5).

### 3.5 Enums

```atlas
public enum color: int32 { red; green; blue = 10; }

public enum shape {
    circle(float32);
    rect(float32, float32);
    empty;
    fun area(&this) -> float32 {
        return match this {
            .circle(r) => 3.14159 * r * r;
            .rect(w, h) => w * h;
            .empty => 0.0;
        };
    }
}

public enum optional<T> {
    #[default_variant]
    none;
    some(T);
}
```

1. **A variant** has no payload, or a positional payload of one or more types: `rect(float32, float32)`. Variants have no named fields.
2. **Variant names** are distinct from each other and from the enum's other members.
3. **Members**: an enum body may hold methods, operators, associated constants, type aliases, `const_assert` items, `destroy` and visibility labels after its variants. Labels apply only to these members; variants have the enum's visibility.
4. **The tag type** `: T`, on any enum, sets the type of the discriminant; `T` must be an integer type.

   | | Without `: T` | With `: T` |
   | --- | --- | --- |
   | **No variant has a payload** | The tag type is the implementation's choice. Values are 0, 1, 2 in declaration order, and `e as int32` is allowed. No implicit conversion. | The tag is `T`. Values default to the previous one plus one, starting at 0, and may be set with `= value`. Implicit conversion to `T` and to wider integer types of the same signedness. |
   | **Some variant has a payload** | Tag type and layout unspecified. No integer conversion. | The tag is `T` and the layout is C-compatible (§4.11). `= value` allowed. No integer conversion. |

5. **Explicit values** require `: T`, must fit `T`, must be distinct, and are constant expressions.
6. **`#[default_variant]`** marks the variant `{}` builds (§5.8). At most one variant carries it, and it has no payload.
7. **An enum with no variants** has no values; a `match` on it needs no arm.

### 3.6 Members

1. **A receiver** is the first parameter of a method:

   | Receiver | The method receives |
   | --- | --- |
   | `this` | the value itself, taking ownership of it (§11) |
   | `&this` | a read-only reference |
   | `&mut this` | a mutable reference |
   | none | nothing: a static member, called as `Type::name(...)` |

   `this` anywhere else is an error.
2. **`This`** names the enclosing type, or, in a concept, the type being checked.
3. **Operators** are members with a reserved name from the closed set of §8.5; another name is an error. User conversions with `operator as` are not in the core (§8.6).
4. **Associated constants**: `const capacity: uintsz = 16;` in a type body, read as `ring::capacity` or `This::capacity`. The value is a constant expression; in a generic type it may use the type's parameters, and is evaluated per instantiation.
5. **Overloading**: members with one name form an overload set when their parameter counts differ, the receiver included (§8.2); operators, when their right operand types differ (§8.5). Members that would differ only in parameter types or reference kinds take names of their own (§8.3).
6. **`destroy` is reserved**: a member named `destroy` must have exactly the form `fun destroy(&mut this)`, with no generic parameters and no result. Any other member with that name is an error.

### 3.7 Concepts

```atlas
public concept iterator<T> {
    fun next(&mut this) -> core::optional<T>;
}

public concept iterable<T> {
    type iterator = _: core::iterator<T>;           // a type requirement: an alias that is an iterator of T
    fun iter(&this) -> This::iterator;
}

public concept game_types {
    type effect = _: protocol::encodable;
    type resource = _: core::hashable;
    type refusal;                                   // must exist; any type
}

public concept comparable<R>: core::equatable<R> {
    operator compare(&this, other: &R) -> int32;
}

public concept default_constructible {
    fun new() -> This;                              // a static requirement
}

#[lang("trivially_copyable")]
public concept trivially_copyable;                  // core only: a compiler-computed property, §11.3
```

1. **A concept lists requirements**: methods, operators and static functions declared with `;` instead of a body, and type requirements (rule 4). A requirement with a body is an error: concepts have no default members.
2. **`: C1 + C2`** includes other concepts: the concept requires everything they require.
3. **A result written `_: C<...>`** requires a member whose result type, whatever it is, satisfies `C<...>` (§9.2).
4. **A type requirement** has one of two forms:
   - `type name;` requires the type to have a member alias `name` (§3.11), whatever its target;
   - `type name = _: C<...>;` requires the alias, and that its target satisfy `C<...>`.

   Any other form, such as `type name = int32;` or `type name = _;`, is an error. Other requirements refer to the alias as `This::name`, in their signatures and in the arguments of another type requirement's concept: `type sequence = _: ser::sequence<This::error>;`. Constraints fix an alias's target from outside with a binding, `C<.name = U>` (§9.3.2). §9.3.3 says when to use a type requirement rather than a concept parameter.
5. **A requirement may not be generic**, and concepts require no constants.
6. **A concept with no requirements**, its own or included, is a warning, since every type satisfies it. The exception is a property declared in `core` with `;` instead of a body and bound to a lang item (§11.3, §16.2): the compiler computes it.
7. Concept bodies have no visibility labels.

### 3.8 Constants

```atlas
const limit: uintsz = 64;
```

A constant names a value computed at compile time (§5.18). The type is required. A constant may be used wherever a constant expression is required: array lengths, const generic arguments, discriminants, attribute arguments.

### 3.9 `const_assert`

```atlas
const_assert(geo::point: core::hashable);
const_assert(core::size_of<header>() == 16, "the header must match the wire format");

struct ring<T, const N: uintsz> {
    const_assert(N > 0, "a ring needs at least one slot");
    items: [T; N];
}

fun spawn<F: core::consuming_callable<fun()>>(work: F) {
    const_assert(F: core::holds_no_references);
    ...
}
```

1. **`const_assert(condition)` and `const_assert(condition, "message")`** check a constant `bool` expression (§5.18) at compile time. It may appear as an item at library or namespace level, as a member of a struct, union or enum body, and as a statement in a function body.
2. **The condition** may contain **satisfaction tests** `T: C<...>` (§9.2), combined with `&&`, `||`, `!` and parentheses. A satisfaction test is allowed only in a `const_assert` condition.
3. **When it is checked**: where it is declared, when the condition mentions no generic parameter; otherwise once per instantiation of the enclosing generic function or type (§9.6).
4. **A false condition is an error** that shows the message, or the condition when there is none. For a failed satisfaction test, it also lists the requirements that are missing or mismatched.
5. **It has no other effect.** Under duck typing (§9.2), asserting that a type satisfies a concept never changes whether it does.

### 3.10 Globals

```atlas
global frame_count: uint64 = 0;
global settings: app::settings = {};              // every field takes its constant default
```

1. **A global is a mutable variable** with one instance in the program. The type is required.
2. **It is initialized from a constant expression** as part of the program's data, before any code runs. No code runs to initialize a global, so the order of libraries never matters.
3. **A global is never destroyed.** Its type may have a destructor, which never runs for it.
4. **Access is not synchronized**: two threads accessing one global, one of them writing, without synchronization, is a data race (§14.8).
5. A reference to a global is valid for the whole program.

### 3.11 Type aliases

```atlas
public type handle = uint64;
public type byte_vector = std::vector<uint8>;
public type pair_of<T> = geo::pair<T, T>;

public struct game_types {
    type effect = game::effect;                    // a type alias inside a type: game_types::effect
    type resource = game::resource;
}
```

1. **An alias is another name for a type**, never a new type.
2. **Generic aliases substitute positionally**; their parameters take no constraints.
3. **An alias may not refer to itself**, directly or through others.
4. **Inside a struct, union or enum body**, an alias is a member: named `T::name` or `This::name`, following the visibility labels. In a generic type it may use the type's parameters. In generic code, `G::effect` for a type parameter `G` is resolved at instantiation (§9.6). A concept may require one (§3.7, rule 4); §9.3.3 gives the meaning `core` fixes for common names.
5. **A `public` alias may name only `public` types.**

### 3.12 `extern` items

```atlas
extern fun printf(format: *uint8, ...) -> int32;

#[c_name("glfwCreateWindow")]
extern fun create_window(width: int32, height: int32, title: *uint8) -> *mut glfw::window;

extern struct timespec { tv_sec: int64; tv_nsec: int64; }
extern struct window {}                            // opaque: used only behind pointers
extern global errno_value: int32;
extern const max_path: int32;
```

1. **An `extern` item is defined by C**: functions, structs, unions, enums with `: T`, constants and globals. `extern "C"` names the language; `"C"` is the only one and the default.
2. **`...`** is C's untyped variadic list, only in `extern` functions.
3. **An `extern` function is never generic.** `core`'s generic intrinsics are not `extern` (§3.2.1, rule 3).
4. **`#[c_name("...")]`** gives the C symbol; otherwise the item's own name is used.

§17 specifies the boundary.

### 3.13 Namespaces and imports

Specified in §2.2 and §2.6.

### 3.14 Primitive blocks

```atlas
// in `core` only
primitive int32 {
  public:
    const minimum: int32 = -2147483648;
    const maximum: int32 = 2147483647;
    fun wrapping_add(this, other: int32) -> int32 { ... }
    fun checked_add(this, other: int32) -> core::optional<int32> { ... }
    fun hash(&this, state: &mut core::hasher) { ... }
    fun format(&this, out: &mut core::formatter) { ... }
}

primitive<T> [T] {
  public:
    #[intrinsic] fun len(&this) -> uintsz;
    fun slice(&this, start: uintsz, end: uintsz) -> [T] { ... }
    fun iter(&this) -> core::slice_iterator<T> { ... }
}
```

1. **A primitive block declares members of a type that has no declaration of its own**: a primitive type, `str`, a slice `[T]` or `[mut T]`, or an array `[T; N]`. It is written `primitive Type { members }`, with a header `primitive<T, const N: uintsz>` declaring the parameters the type mentions.
2. **Only `core` may write one.** Anywhere else it is an error.
3. **It may declare** methods, static members, associated constants, type aliases and visibility labels, but no fields, operators or `destroy`: the operators of these types are built in (§8.5).
4. **A member marked `#[intrinsic]`** has `;` instead of a body, and the compiler implements it.
5. Its members are the type's own members everywhere: method calls find them, and they count toward concept satisfaction (§9.2).

---

## 4. Types

### 4.1 Forms

```ebnf
Type = PrimitiveType | 'This' | Path
     | '*' [ 'mut' ] Type                 (* raw pointer, §4.4 *)
     | '&' [ 'mut' ] Type                 (* reference, §4.5 *)
     | '[' [ 'mut' ] Type ']'             (* slice, §4.6 *)
     | '[' Type ';' ConstantExpression ']'  (* array, §4.6 *)
     | 'fun' '(' [ { Attribute } Type { ',' { Attribute } Type } ] ')' [ '->' Type ]   (* function type, §4.7 *)
     | '!'                                (* never, §4.9 *)
     | '(' Type ')' ;
```

A type path names a struct, union, enum, alias or generic parameter, with generic arguments where it is generic: `std::vector<int32>`, `T`, `game_types::effect`.

### 4.2 Primitive types

| Type | Values | Size and alignment |
| --- | --- | --- |
| `int8` `int16` `int32` `int64` | two's complement integers | 1, 2, 4, 8 bytes |
| `uint8` `uint16` `uint32` `uint64` | unsigned integers | 1, 2, 4, 8 bytes |
| `intsz` `uintsz` | integers as wide as a pointer | 4 bytes on 32-bit targets, 8 on 64-bit |
| `float32` `float64` | IEEE 754 binary32 and binary64 | 4, 8 bytes |
| `bool` | `true`, `false` | 1 byte holding 1 or 0 |
| `char` | a Unicode scalar value: `0` to `10FFFF`, surrogates excluded | 4 bytes |
| `unit` | the single value `()` | empty (§4.11.4) |

1. **`intsz` and `uintsz` are distinct types**, even where they have the width of another integer type. They are the types of sizes, lengths, indices and pointer-sized integers.
2. **Every integer type `T` has `T::minimum` and `T::maximum`**; `char::minimum` is U+0000 and `char::maximum` U+10FFFF. They are associated constants declared in `core`'s primitive blocks.
3. Arithmetic, overflow included, is specified in §14; none of it is undefined.

### 4.3 `str`

1. **`str` is a read-only view of UTF-8 text**: the address of its first byte and its length in bytes. It owns nothing. It is two words, and trivially copyable.
2. **Its bytes are always valid UTF-8.** Building a `str` from bytes without checking them is an unchecked operation (§14.8).
3. **Built-in operations**: `s.len()` (bytes, as `uintsz`); `s.as_ptr()` (`*uint8`); `s[i]` (the byte at `i`, a `uint8`, which panics when `i >= s.len()`); `s.slice(start, end)` (the sub-view of bytes `start` to `end` excluded, which panics when out of bounds or not on character boundaries); `==`, `!=`, `<`, `<=`, `>`, `>=` (the bytes, lexicographically).
4. Decoding into `char`s and other text operations are library functions.

### 4.4 Raw pointers

1. **`*T` is a read-only pointer and `*mut T` a mutable one.** A pointer may be null, and nothing tracks what it points to.
2. **Operations**: `*p` is the place `p` points to; `p->field` and `p->method()` access through it; `p[i]` is the place `i` elements further; `p + n` and `p - n` move by `n` elements; `p - q` counts the elements between two pointers; comparisons compare addresses. Using a pointer that does not point to a live object of its type is unchecked (§14.8); computing, comparing and converting pointers is always defined (§14.4).
3. **Writing through a pointer** requires `*mut T`.
4. **Conversions**: `*mut T` converts implicitly to `*T`. `as` converts between any two pointer types, and between pointers and `uintsz`. `p as &T` and `p as &mut T` (from `*mut T` only) give a reference and panic on null; `p as core::optional<&T>` gives `.none` instead.
5. **`*uint8` and `*mut uint8`** serve as untyped pointers, in the role of C's `void *`.

### 4.5 References

1. **`&T` is a read-only reference and `&mut T` a mutable one.** A reference is another name for an existing object: never null, and designating a live object when formed. §11.7 specifies how long it stays valid.
2. **A reference is formed only by binding**, never by an operator. A place of type `T` binds to `&T` wherever one is expected: a parameter, a receiver, a `let` annotated with a reference type, a `return` from a function returning one, a field in an object literal, a variant payload. `&x` as an expression takes the address and gives a pointer (§5.10).
3. **`&mut T` binds only to a mutable place** (§5.1), and converts implicitly to `&T`. The receiver of a `&mut this` method is the one exception: it accepts a value held in a temporary (§8.1).
4. **A reference is used as the object itself**: `r.field`, `r.method()`, `r + 1`, `r == s` (values, not addresses). There is no dereference operator for references, and `->` does not apply to them.
5. **A reference cannot be reseated**: `r = v` assigns `v` to the object `r` designates, and requires `&mut T`.
6. **No reference designates a reference**: `& &T` is an error.
7. **References may be stored** in fields, variant payloads and generic arguments (`core::optional<&T>`), subject to §11.7.
8. A reference is one pointer.

### 4.6 Arrays and slices

1. **`[T; N]` holds exactly `N` values** contiguously, as one value, copied, moved and destroyed element by element. `N` is a constant expression of type `uintsz`, possibly 0. `a[i]` panics when `i >= N`; `a.len()` is `N`.
2. **An array place converts implicitly to a slice** of its elements: `[T]`, and `[mut T]` when the place is mutable.
3. **`[T]` is a read-only view of a sequence, and `[mut T]` a mutable one**: an address and a count, two words, trivially copyable, owning nothing. `s.len()`, `s.as_ptr()`, `s.as_mut_ptr()` on `[mut T]`, `s[i]` (a place, which panics when out of bounds), and `s.slice(start, end)`, which panics when out of bounds.
4. **The address and length are not fields**, so a slice's length always matches memory it may index. Building one from a pointer and a length is unchecked (§14.8).
5. **`[mut T]` converts implicitly to `[T]`.** An empty slice is written `[]`.

### 4.7 Function types

1. **A value of type `fun(A, B) -> R` is a pointer to a function**; an omitted result is `unit`. It is never null.
2. **Its values** are: a free function or static member, named; a member with a receiver, named through its type (`geo::vec2::length`), whose function type takes the receiver first (`fun(&geo::vec2) -> float32`); a closure that captures nothing (§10.3); a raw pointer converted with `as`, such as a function C loaded at run time (§17.6).
3. **A generic function** used as a value needs every generic argument, written or deduced from the expected function type.
4. **`f(a, b)` calls it**; `==` compares function values by identity.
5. **Function types carry no attributes**: whether a function stores its arguments (`#[escapes]`, §11.8) is not part of its type.
6. Function types are never variadic.

### 4.8 Nominal types

1. **A struct, union or enum declaration introduces a type**, distinct from every other.
2. **A generic declaration introduces one type per argument list**: `std::vector<int32>` and `std::vector<str>` are different types; two instantiations are the same type when their arguments are the same types and values (§4.12).
3. **Variants are not types.** `shape::circle` is a constructor and a pattern.

### 4.9 The never type

1. **`!` is the type of expressions that never produce a value**: a call to a function returning `!`, `return`, `break`, `continue`, a `loop` with no `break` that leaves it, and an `if` or `match` whose every branch is one of these.
2. **An expression of type `!` converts to every type**, so `let x: int32 = if ok { 1; } else { core::panic("unreachable"); };` type-checks.
3. **`!` may be written only as a result type** of a function or a function type.

### 4.10 Atomic types

Not in the core (Part II). C atomics are reached through `extern` functions meanwhile.

### 4.11 Layout

#### 4.11.1 Sizes and alignment

1. Primitive types have the sizes of §4.2 and alignment equal to their size, as the target's C ABI defines. Every supported target aligns `int64` and `float64` to 8 bytes.
2. Pointers, references and function values are one pointer. Slices and `str` are two words.
3. **`core::size_of<T>()` is at least 1** for every type, and `core::align_of<T>()` a power of two.

#### 4.11.2 Structs and unions

1. **A struct is laid out as C lays out a struct with the same fields in the same order**; fields are never reordered.
2. **A union** is laid out as the C union of its fields.
3. **`#[align(N)]`** on a struct or union raises its alignment to at least `N`, and so its size to a multiple of `N`; on a field, it raises that field's alignment, so padding comes before the field. `N` is a constant expression of type `uintsz`, a power of two from 1 to 4096. An `N` below the natural alignment changes nothing: packing is not in the core.

   ```atlas
   struct light_block {                       // a std140 uniform block
       #[align(16)] position: [float32; 3];
       intensity: float32;                    // the fourth float of the 16-byte slot
       #[align(16)] color: [float32; 3];
   }
   ```

4. **A type aligned beyond C's `max_align_t`** needs heap memory allocated with `core::align_of<T>()`; `std`'s containers and boxes request it.

#### 4.11.3 Enums

1. **Without `: T`**, the tag type, the tag values of variants with payloads, and the arrangement of tag and payload are unspecified. Such an enum must not cross the C boundary by value.
2. **With `: T`**, the enum is exactly the C struct `{ T tag; union { P0 v0; P1 v1; ... } payload; }`, where a variant with several payload types contributes a struct of them in order, and a variant without one contributes nothing. A payload-free enum with `: T` is exactly a `T`.
3. **The null niche.** A type has a null niche if it is a reference, a function type, or a struct with a field that has one. An enum without `: T` with exactly two variants, one without payload and one whose single payload type has a null niche, stores the payload-free variant as null and has no separate tag. So `core::optional<&T>` and `core::optional<fun(int32)>` are one pointer, laid out as a nullable C pointer. A raw pointer has no niche, since null is one of its values.

#### 4.11.4 Empty types

1. **An empty type** is `unit`, a struct with no fields or whose fields are all empty, or a closure that captures nothing.
2. **On its own** (a local, a global, an allocation, an array element) a value of an empty type takes 1 byte and has its own address.
3. **As a field or a payload element** it takes no space.

### 4.12 Type identity

Two types are the same when, after aliases are replaced: they are the same primitive type; or they are built by the same form (pointer, reference, slice, array, function type) with the same mutability, the same component types, and arrays of the same length; or they are instantiations of the same declaration with the same type arguments and the same constant values. Values never change type implicitly, except through §5.7's conversions and literal typing (§5.2).

### 4.13 `null`

`null` is a value of every raw pointer type, and of no other type: not of references, function types, slices or `str`. Writing it where no raw pointer type is expected is an error.

---

## 5. Expressions

### 5.1 Places, values and evaluation order

1. **A place** designates storage: a local variable or parameter; `this` in a member with a receiver; a global; a field of a place (`a.b`); an element of an array or slice place (`a[i]`); what a pointer points to (`*p`, `p->field`, `p[i]`); the object a reference designates, whether the reference is a variable, a field or a call's result (`index`, `deref`, any function returning a reference).
2. **Every other expression is a value**: a literal, the result of an operator on primitive types, a call returning a non-reference type, a constructor.
3. **A mutable place** may be written: a `let` variable and a by-value parameter; `this` under a `this` or `&mut this` receiver; a global; a field or element of a mutable place; `*p`, `p->field`, `p[i]` for `p: *mut T`; the object of a `&mut` reference, including the results of `index_mut` and `deref_mut`. A `const` and the object of a `&T` are not mutable.
4. **A value used where a place is needed** (bound to a `&T`, or as the receiver of a `&this` or `&mut this` method) is held in a **temporary**, which lives until the end of the enclosing statement (§11.6.3). A value never binds to a `&mut T` parameter (§8.1).
5. **Evaluation is left to right**: the operands of a binary operator, left first; the receiver of a call, then its arguments in order; elements of array literals and entries of brace initializers in source order; the base of an index, then the index; in `place = value` and `place op= value`, the place, then the value. `&&` and `||` evaluate their right operand only when needed. Nothing else is skipped or reordered.

### 5.2 Literals and their types

1. **The expected type** at a position is: the declared type of a `let`, a field in an object literal, a parameter, or the function's result in `return`; the type of the place in an assignment; for an operand of a built-in binary operator, the other operand's type when it has one of its own (and, when neither has, the expected type of the whole for arithmetic, bitwise and shift operators); the element type of an expected array or slice type; the type of a whole `if` or `match` for each branch; `bool` for a condition.
2. **Literal types:**

   | Literal | Expected type | Type |
   | --- | --- | --- |
   | integer | an integer type | that type |
   | | none | `int64` |
   | integer with `u` | an unsigned integer type | that type |
   | | none | `uint64` |
   | floating point | `float32` or `float64` | that type, rounded to nearest |
   | | none | `float64` |
   | character | any | `char` |
   | string | `*uint8` | a pointer to its bytes, followed by a NUL |
   | | otherwise | `str` |
   | `true`, `false` | any | `bool` |
   | `null` | a raw pointer type | that type |
   | `()` | any | `unit` |

3. **The value must fit the type.** A `-` applied directly to an integer literal is checked as the negative value, so `let x: int8 = -128;` is valid. An integer literal never becomes a floating-point value: `let x: float32 = 1;` is an error. A `u` literal where a signed type is expected is an error.
4. **A literal expression** is an integer or floating-point literal, or a unary `-` or `~` or a built-in arithmetic, bitwise or shift operator applied to literal expressions. It has no type of its own: it takes its expected type, otherwise its literals' default types, and is computed in that type as a constant expression, so `let y: int8 = 100 + 28;` is an error. Deduction and operator selection treat it as a literal (§8.7, §8.5.2).

### 5.3 Names in expressions

| A path naming | Is |
| --- | --- |
| a local variable, a parameter or a global | that place |
| a constant or an associated constant | its value |
| a function, a static member, or a member through its type | a function value, or an overload set that a call or the expected type resolves (§8) |
| a variant without a payload | that enum value: `color::red` |
| a variant with a payload | its constructor, called like a function: `shape::circle(2.0)`, `shape::rect(1.0, 2.0)` |

### 5.4 Operators and precedence

From the loosest to the tightest:

| Level | Operators | Associativity |
| --- | --- | --- |
| 1 | `\|\|` | left |
| 2 | `&&` | left |
| 3 | `\|` | left |
| 4 | `^` | left |
| 5 | `&` | left |
| 6 | `==` `!=` | none |
| 7 | `<` `<=` `>` `>=` `is` | none |
| 8 | `<<` `>>` | left |
| 9 | `+` `-` | left |
| 10 | `*` `/` `%` | left |
| 11 | `as` | left |
| 12 | prefix `-` `!` `~` `*` `&` | prefix |
| 13 | postfix: call, index, `.`, `->`, `?` | left |

1. `10 - 3 - 2` is `(10 - 3) - 2`.
2. **Comparisons do not chain**: `a < b < c` and `a == b == c` are errors.
3. **Bitwise operators bind looser than comparisons**, as in C. A comparison written as an operand of `&`, `|` or `^` without parentheses is a warning that suggests them.
4. **`is`** takes a pattern on its right (§5.15), and **`as`** a type.
5. **Assignment is a statement**, not an expression (§6.3).

### 5.5 Generic arguments in expressions

1. After a path segment, or after a name in `.name` or `->name`, `<` begins a generic argument list when the tokens after it form a balanced list and the token after the closing `>` is one of `(`, `::`, `{`, `)`, `]`, `}`, `,`, `;`, or the end of input. Otherwise it is the comparison operator.
2. **`::<`** always begins a generic argument list: `parse::<int32>(text)`.

### 5.6 Operators on primitive types

1. **`+ - * / %`** apply to two integers or two floating-point numbers; `%` takes the sign of the left operand. **Unary `-`** applies to signed integers and floating-point numbers; on an unsigned integer it is an error.
2. **Mixed operands**: within one family (signed integers, unsigned integers, floating point), the narrower operand converts to the wider type: `int8 + int32` is an `int32`. Across families it is an error, fixed with an explicit `as`. `intsz` and `uintsz` never convert implicitly to or from the fixed-width types.
3. **`& | ^`** apply to two integers and to two `bool`s, without short-circuit; **`~`** inverts the bits of an integer. **`<<` and `>>`** shift an integer by a count of any integer type; the result has the left operand's type; `>>` is arithmetic on signed types and logical on unsigned ones.
4. **`==` `!=`** compare numbers, `bool`, `char`, pointers (addresses), function values (identity) and `str` (bytes). **`< <= > >=`** compare numbers, `char` (scalar value), `bool` (`false < true`), pointers and `str` (lexicographically). Floating-point comparisons follow IEEE 754.
5. **`&& || !`** apply to `bool` and are never overloaded.
6. Overflow, division by zero and every edge case behave as §14 specifies.

### 5.7 Conversions

#### 5.7.1 `as`

| From | To | Result |
| --- | --- | --- |
| an integer | an integer | widened by sign or zero extension, narrowed by keeping the low bits (§14.4) |
| an integer | a floating-point type | nearest value, ties to even |
| a floating-point type | an integer | rounded toward zero, saturated; NaN gives 0 |
| `float64` | `float32` | rounded to nearest; out of range gives an infinity |
| `float32` | `float64` | exact |
| `bool` | an integer | 0 or 1 |
| `char` | an integer | its scalar value, narrowed like any integer |
| `uint8` | `char` | the character with that value |
| an enum without payloads | an integer | its discriminant |
| a pointer | another pointer type, or `uintsz` | the same address |
| `uintsz` | a pointer type | that address |
| `*T`, `*mut T` | `&T`; from `*mut T`, `&mut T` | a reference; panics on null |
| `*T`, `*mut T` | `core::optional<&T>`, and the `mut` form | `.none` on null |
| `*T`, `*mut T` | a function type `F` | a function value at that address; panics on null (§17.6) |
| `*T`, `*mut T` | `core::optional<F>` for a function type `F` | `.none` on null |
| a function value | `*uint8` | its address |

Any other pair is an error; user types declare no conversions in the core (§8.6). Other integer types reach `char` through `char::from_code_point`, which checks the value.

#### 5.7.2 Implicit conversions

A value converts implicitly to its expected type only in these ways:

| Conversion | Example |
| --- | --- |
| a mutable pointer, reference or slice to its read-only form | `*mut T` to `*T`; `&mut T` to `&T`; `[mut T]` to `[T]` |
| an array place, or as an argument an array value held in a temporary, to a slice of it | `[int32; 4]` to `[int32]` |
| an integer to a wider integer type of the same signedness; `float32` to `float64` | `int16` to `int32` |
| a payload-free enum with `: T` to `T`, or to a wider integer type of `T`'s signedness | `color` to `int32` |
| a closure that captures nothing, to a function type with its signature (§10.3) | `fun(x: int32) -> int32 => x * 2` to `fun(int32) -> int32` |
| an expression of type `!`, to any type | |

1. **User types never convert**, implicitly or with `as` (§8.6).
2. **Implicit conversions apply only where a declaration gives the expected type**: an argument (§8.2.2), the initializer of an annotated `let`, a `return` value, the right side of `=`, a field of an object literal, an element of an array literal with an expected element type, a branch of an `if` or `match` with an expected type. Never to a condition, a receiver, the left operand of an operator, or the operand of `as`, `is` or `match`.
3. **At most one conversion applies to a value**, and conversions never chain.
4. **Binding a place to a reference is not a conversion.**
5. An expression that neither has its expected type nor converts to it is an error naming both types, and suggesting `as` when it would convert.

### 5.8 Brace initialization

| Written, with target type `T` | Is |
| --- | --- |
| `{}` | an object literal naming no field: every field takes its default; on an enum, the `#[default_variant]` |
| `{ .x = 1, .y = 2 }` | an object literal |
| `{ a, b }` | a call to `T::new(a, b)`, resolved by its argument count (§8.2) |

```atlas
let origin: geo::vec2 = {};                          // every field takes its default
let p: geo::vec2 = { .x = 1.0, .y = 2.0 };
let name: std::string = { "player" };                // std::string::new("player")
let v = geo::vec2 { .x = 1.0 };                      // the type written before the brace
```

1. **The target type** is the type written immediately before the brace, or else the expected type. With neither, the brace is an error. A brace inside a brace has its own target.
2. **The parser decides the form from the tokens after `{`**: `}`, or `.` followed by an identifier and `=`, gives an object literal; anything else is a call to `new`. So `{ .some(x) }` is a call to `new` with a variant as argument. A field is always named with `=`.
3. **No brace initializer in a condition**: in the condition of `if` or `while`, the scrutinee of `match` and the expression after `in`, a `{` outside parentheses or brackets always opens the block, so `if a == b { return; }` compares `a` and `b`. A brace initializer there, typed or not, is parenthesized: `if p == (geo::vec2 { .x = 1.0 }) { ... }`.
4. **Only methods named `new`** take part in the positional form.
5. **Completeness**: every field not named must have a default, or it is an error.
6. **Privacy**: naming a field requires it to be visible. `{}` names nothing, so it is valid wherever the type is.
7. **Evaluation**: named entries left to right, then the defaults of the others in declaration order.
8. **On an enum**, an object literal is an error except `{}`. A variant is built through its constructor (§5.3) or its shorthand: where the expected type is an enum, `.circle(2.0)`, `.rect(1.0, 2.0)` and `.red` name its variants. The shorthand needs an expected type: `let x = .none;` is an error.
9. **On a primitive type or an array**, an object literal is an error except `{}`, which builds the type's zero value: 0, 0.0, `false`, U+0000, `()`, the empty `str`, or an array of zero values. Pointers, references and function types have no `{}`.
10. **On a type parameter**, `{}` is checked at each instantiation with the actual type (§9.6).

### 5.9 Calls

1. **A call** applies a function value, an overload set, a method or a callable value to its arguments (§8). Method calls are `receiver.method(arguments)`; a method is reached through its type as `T::method(receiver, arguments)`.
2. **A callable held in a field is called with parentheses around the field**: `(this.handler)(event)`. `this.handler(event)` always calls a method named `handler`.
3. Arguments have no names and no defaults.
4. **`arguments...`** expands a pack in an argument list (§9.8).

### 5.10 Member access, `->`, `*` and `&`

1. **`e.field`** designates a field of a struct or union `e`, or of the object a reference designates. It is a place when `e` is. The field must be visible.
2. **`e->field` and `e->method()`**: on a raw pointer, `(*e).field`; on a type declaring `operator deref`, the value it owns (§8.9); otherwise an error. A reference is used with `.`.
3. **`*e`**: on a raw pointer, the place it points to; on a type declaring `deref`, the place `deref` or `deref_mut` returns; otherwise, references included, an error.
4. **`&e`** takes the address of a place: a `*mut T` for a mutable place, `*T` otherwise. On a reference variable, it gives the address of the object. `&` on a value that is not a place is an error.

### 5.11 Indexing

1. **Arrays, slices and `str`** index with a `uintsz`, checked (§4.3, §4.6). An integer literal index takes `uintsz`.
2. **Raw pointers** index with an integer, unchecked: `p[i]` is `*(p + i)`.
3. **Other types** index through `index` and `index_mut` (§8.5). Which one depends only on where the expression stands:

   | `v[i]` is | Operator |
   | --- | --- |
   | the target of `=` or of a compound assignment | `index_mut` |
   | bound to a `&mut` position, or the receiver of a `&mut this` method | `index_mut` |
   | anywhere else | `index` |

   The rule applies at every level of a chain: in `v[i][j] = x`, both are `index_mut`. `delete` never applies to the result of `index_mut`.

### 5.12 Array literals

1. **`[a, b, c]`** is an array of three elements, of the expected element type when there is one (the element type of an expected array or slice type), otherwise of the first element's type; each element converts to it.
2. **`[value; N]`** repeats one value `N` times; its type must be trivially copyable.
3. **`[]`** needs an expected type.

### 5.13 `if` and `match` expressions

```atlas
let sign = if x < 0 { -1; } else if x == 0 { 0; } else { 1; };
let name = match key {
    .up, .w => "up";
    .down => "down";
    _ => "other";
};
```

1. **Both are expressions and statements.** As statements they need no `;`; `match` has no fallthrough.
2. **A branch's value** is its single expression, or the last statement of its block, which must then be an expression; semicolons never decide it, since every expression statement ends with one: `{ -1; }`, and `{ -1 }` is a syntax error. A `match` arm is `pattern => expression;` or `pattern => { ... }`, with no `;` after the block. A branch ending in `return`, `break`, `continue` or another `!` expression has type `!`.
3. **Only branches of `if` and `match` have values.** A free-standing `{ ... }` is a block statement.
4. **Typing**: with an expected type, every branch converts to it. Otherwise every branch has the same type, the type of the first branch whose type is not `!`.
5. **An `if` used as a value must have an `else`**, and a value-producing branch must end with an expression; otherwise it is an error.
6. **`return` in a branch** returns from the enclosing function.
7. **A `match`** runs the first arm whose pattern matches. It must be exhaustive (§7).

### 5.14 `?`

```atlas
fun read_port(config: &app::config) -> core::expected<uint16, app::config_error> {
    let text = config.get("port").ok_or(app::config_error::missing)?;
    let port = app::parse_uint16(text).map_error(app::config_error::from_parse)?;
    return .ok(port);
}
```

1. **`e?` on a `core::optional<T>`** gives the `T` of `.some`, or returns `.none` from the enclosing function. The function's result type must be a `core::optional<U>`.
2. **`e?` on a `core::expected<T, E>`** gives the `T` of `.ok`, or returns `.error(e)`. The function's result type must be a `core::expected<U, E>` with the same `E`.
3. **Anything else is an error**: `?` on another type, a mismatched result type, or a different error type. The message suggests `map_error` to convert an error, or `ok_or` to turn an `optional` into an `expected`. No conversion is ever inserted.
4. **Inside a closure**, `?` returns from the closure, whose result type must then follow rules 1 and 2.
5. **`?` chains**: `config.section("net")?.port()?`.
6. `?` is built into the compiler for these two types only; users cannot extend it (Part II).

### 5.15 `is`

```atlas
if lookup(id) is .some(entity) { entity.wake(); }
while queue.pop() is .some(job) { job.run(); }
if command is .move_to(x, y) && x >= 0 && y >= 0 { walk(x, y); }
```

1. **`e is pattern`** has type `bool`: whether `e` matches. The pattern follows §7.
2. **Its bindings** are visible in later operands of the same `&&` chain and in the block the condition guards, and nowhere else: not through `||` or `!`, and not in an `else`.

### 5.16 `move`

**`move x`** moves the value out of `x`, even when its type would otherwise be copied: a local variable, a by-value parameter, or `this` in a member with a `this` receiver (`match move this { ... }`). Afterwards `x` holds no value (§11.2). Any other operand is an error.

### 5.17 Closures

Specified in §10.

### 5.18 Constant expressions

**A constant expression** is evaluated by the compiler. It is required for constants, globals, array lengths, const generic arguments, discriminants, associated constants, attribute arguments and `const_assert` conditions. It is built only from:

- literals, `null`, `()`;
- constants, associated constants, const generic parameters, and variants without payloads;
- the operators of §5.6 on constant operands, and `as` between primitive types;
- object literals, `{}` included, of types whose used field defaults are themselves constant;
- variant constructors and array literals of constant expressions;
- `core::size_of<T>()` and `core::align_of<T>()`;
- in a `const_assert` condition only, satisfaction tests `T: C<...>` (§9.2).

1. **Function calls are not constant expressions**, the positional brace form included.
2. **Evaluation follows the run-time rules of §14**, except that overflow, division by zero and an out-of-range index are always compile-time errors.
3. An expression that mentions a const generic parameter is evaluated per instantiation (§9.7).

---

## 6. Statements

### 6.1 Blocks

1. **A block is a scope.** Its variables are visible from their declaration to its end, and are destroyed at its end in reverse order of declaration (§11.6).
2. **A block statement has no value**; only branches of `if` and `match` do.
3. **Items are not declared in blocks**, except `const_assert` statements.

### 6.2 Local variables

```atlas
let count = 0;                          // int64
let ratio: float32 = 0.5;
let buffer: std::vector<uint8>;         // declared, holds no value yet
let _ = make_report();                  // evaluated, then destroyed at once
const limit: uintsz = 64;
```

1. **`let name [: Type] = expression;`** declares a variable. Its type is the annotation, or the initializer's type.
2. **`let name: Type;` without an initializer** requires the type. The variable holds no value until an assignment fills it; using it before is an error (§11.5).
3. **`let _ = expression;`** evaluates the expression and destroys its value at the end of the statement: the deliberate way to discard a value.
4. **A `let` binds a name or `_`**; destructuring patterns are not in the core.
5. **`let` variables are mutable places.** `const` declares an immutable compile-time value.
6. **Redeclaring a name in the same block** is an error; a nested block may shadow an outer name.

### 6.3 Assignment

1. **`place = value;`**: the place must be a mutable place, evaluated first, then the value.
2. **When the place holds a value**, it is destroyed after the new value is evaluated, then the new value is stored. Through a reference, this assigns to the referred object.
3. **When the place definitely holds no value** (declared without one, moved from, deleted), nothing is destroyed; the place holds a value again.
4. **When it holds a value on some paths only**, the assignment is an error (§11.5).
5. Assignment has no value and cannot be chained.

### 6.4 Compound assignment

1. **`place op= value;`**, for `+= -= *= /= %= &= |= ^= <<= >>=`, modifies a mutable place that holds a value.
2. **On primitive types**, it computes `place op value` by §5.6 and stores the result in the place's type. The right operand may be narrower in the same family, not wider.
3. **On other types**, it calls the operator `add_assign`, `sub_assign`, and so on (§8.5), with the place as `&mut this` receiver and the value bound to a reference. Neither operand is moved. A type with `add` but no `add_assign` does not support `+=`.

### 6.5 Expression statements

1. **`expression;`** evaluates the expression; its value, if any, is destroyed at the end of the statement.
2. **`if` and `match` as statements** need no `;`.
3. **Discarding a `core::expected`** this way is a warning; `let _ = e;` discards it deliberately.

### 6.6 Loops

1. **`while condition { }`** evaluates its `bool` condition before each iteration. Bindings made by `is` in the condition are fresh each iteration.
2. **`loop { }`** repeats its block until a `break`, a `return` or a panic leaves it.
3. **`for name in expression { }`** iterates (§12). The name may be `_`.
4. The condition of `while` and the expression after `in` contain no brace initializer outside parentheses (§5.8, rule 3).
5. **A loop runs until it ends**, however long; an implementation never assumes that a loop terminates (§14.7).

### 6.7 `break`, `continue`, `return`

1. **`break`** leaves the innermost loop; **`continue`** goes to its next iteration. Outside a loop, both are errors. Loops have no labels.
2. **`return [expression];`** leaves the function with a value of its result type; `return;` alone only in a function returning `unit`. Inside a closure, it leaves the closure.
3. Each has type `!` where a value is expected.
4. Leaving scopes this way destroys their variables, as reaching their end would.

### 6.8 `delete`

1. **`delete place;`** ends the lifetime of the value in the place: it runs its destructor, if its type has one, and the place holds no value afterwards.
2. **The place must be** a local variable or by-value parameter that holds a value, or a place reached through a raw pointer, whose value is destroyed without any check and whose memory is not freed. Any other place (a field of a variable, the object of a reference, the result of `index_mut` or `deref_mut`) is an error: something else will destroy it.
3. `delete` on a value without a destructor runs no code; the place still holds no value afterwards.

### 6.9 Paths that never complete

1. **A function whose result is neither `unit` nor `!`** must not reach the end of its body; every path ends in `return` or a `!` expression. Otherwise it is an error.
2. **A function returning `!`** contains no `return`, and no path reaches the end of its body.
3. **A `loop` without a `break` that leaves it**, and a `while` whose condition is a constant `true` without one, never complete: code after them is unreachable, and a function may end with them whatever its result type.
4. **Code that can never run** is a warning.

---

## 7. Patterns

### 7.1 Forms

```ebnf
Pattern     = '_'
            | [ '-' ] IntegerLiteral | CharLiteral | StringLiteral | 'true' | 'false'
            | Path                                               (* a constant, or a variant without payload *)
            | '.' Ident                                          (* a variant without payload *)
            | ( '.' Ident | Path ) '(' Binding { ',' Binding } ')'   (* a variant with its payload *)
            | Ident ;                                            (* a binding *)
Binding     = '_' | Ident | '&' 'mut' Ident ;
```

```atlas
match command {
    .quit => stop();
    .move_to(x, y) => walk(x, y);
    .rename(&mut name) => name.clear();      // modifies the payload in place
    .north, .south => turn();                // alternatives
}
```

1. **Patterns are one level deep.** A variant's payload is matched by bindings only: a name, `_`, or `&mut name`. Nested patterns, field patterns, tuple patterns, range patterns and guards are not in the core.
2. **`_`** matches anything and binds nothing.
3. **A literal** matches an equal value. Literal patterns apply to integers, `char`, `bool` and `str`; floating-point values are never matched against literals.
4. **A path naming a constant** matches a value equal to it; its type must be an integer, `char`, `bool` or `str`.
5. **A variant pattern** matches a value of that variant. A variant with a payload must be written with one binding per payload element: `.circle(r)`, `.rect(w, _)`, or `.circle(_)` to ignore it. `.circle` alone, for a variant with a payload, is an error. A leading-dot variant needs the scrutinee to be an enum.
6. **An identifier is always a binding**: it matches anything. It never refers to a constant or a variant, so a misspelt variant becomes a binding, and the arms after it are reported unreachable.
7. **`&mut name`** binds a mutable reference to that part of the scrutinee, which must then be a mutable place.

### 7.2 Where patterns appear

Patterns appear in `match` arms and after `is`. `let` and `for` bind only a name or `_` (§6.2, §12.2).

### 7.3 Arms and bindings

1. **Arms are tried in order**; the first that matches runs.
2. **Alternatives** `p1, p2 => ...` match when either does. Every alternative must bind the same names with the same types.
3. **What a binding holds** depends on the scrutinee:

   | Scrutinee | Bindings | The scrutinee afterwards |
   | --- | --- | --- |
   | a place: `match option { ... }` | read-only references to its parts; `&mut name` gives a mutable reference | unchanged |
   | a temporary: `match make() { ... }` | values, moved out | the parts not bound are destroyed at the end of the arm |
   | `move x`: `match move option { ... }` | values, moved out of `x` | `x` holds no value afterwards, in every arm |

   A reference binding is used as the value itself (§4.5), so for trivially copyable payloads the three rows read alike.
4. **A reference binding stays valid for the whole arm.**

### 7.4 Exhaustiveness

1. **A `match` must be exhaustive**: every value of the scrutinee's type must match some arm. Otherwise it is an error that lists the missing variants.
2. **Integers, `char` and `str`** need a `_` arm or a binding. `bool` is covered by `true` and `false`.
3. **A `_` arm on an already exhaustive match** is allowed without warning.
4. **An arm that can never be reached** is a warning.
5. **An enum with no variants** needs no arm.

### 7.5 Scrutinee types

Enums, integers, `char`, `bool`, `str`, and references to them. A `match` on a floating-point value is an error. Structs are not matched in the core.

---

## 8. Functions, methods and calls

### 8.1 Calls and arguments

| Written | Calls |
| --- | --- |
| `f(arguments)`, `geo::area(arguments)` | the overload set a path names (§8.2) |
| `T::m(receiver, arguments)` | the members of `T` named `m`; the receiver is an ordinary first argument |
| `e.m(arguments)` | a method of `e`'s type (§8.4) |
| `e(arguments)`, `e` of a function type | that function |
| `e(arguments)`, `e` a closure | the closure (§10.4) |

1. **Generic arguments** may follow the name: `parse::<int32>(text)`. Those not written are deduced (§8.7).
2. **Argument passing:**

   | Parameter | Argument | The callee receives |
   | --- | --- | --- |
   | `T` | an expression of type `T`, or converting to it | the value, converted if needed. A place is copied or moved (§11.2); a value is moved |
   | `&T` | a place of type `T` | a reference to that place |
   | | a value of type `T`, or converting to `T` | a reference to a temporary, destroyed at the end of the statement |
   | `&mut T` | a mutable place of type `T` | a reference to that place |
   | `Args...` | the remaining arguments | each by value (§9.8) |
   | C's `...` | the remaining arguments | §17.4 |

3. **A `&mut T` parameter accepts only a mutable place of type `T`**, never a temporary, and so never a converted value: writes through it would vanish with the temporary. C++ forbids binding a non-`const` reference to a temporary for the same reason.
4. **Arguments may alias.** Two reference parameters may designate overlapping objects.
5. **Receivers**: `&this` accepts any place or value (a value goes in a temporary); `&mut this` accepts a mutable place or a value (in a temporary, so that `request::new().header("a", "b").send()` works); `this` takes the receiver by value. The receiver is never converted, and calling a `&mut this` method on a place that is not mutable is an error.
6. **A call has the function's result type.** When that is a reference, the call is a place, mutable for `&mut`.
7. **Function values**: a path naming one non-generic function is a value of its function type. A path naming an overload set is resolved by its expected function type: exactly one member must have that type; otherwise it is an error. Operators are never values.

### 8.2 Overloading by arity

#### 8.2.1 Overload sets

```atlas
fun assert(condition: bool) { ... }
fun assert(condition: bool, message: str) { ... }              // two parameters: a second member

fun new(text: str) -> std::string { ... }
fun new(capacity: uintsz) -> std::string { ... }               // error: `new` already takes one parameter
fun with_capacity(capacity: uintsz) -> std::string { ... }     // a name of its own
```

1. **Functions with one name in one namespace form an overload set**, and so do members with one name of one type. A method call finds the members of the receiver's type only.
2. **The innermost scope that declares a name supplies the whole set**; enclosing namespaces' functions of that name are hidden.
3. **There is no argument-dependent lookup.**
4. **The members of a set differ in their parameter count**, a receiver counting as a first parameter. A member whose count is already in the set is an error at its declaration, which suggests a name of its own (§8.3).
5. **A function with a pack parameter** (§9.8) is the only member of its set.
6. **Operators** overload by the type of their right operand instead (§8.5).

#### 8.2.2 Resolving a call

1. **The callee is the member whose parameter count equals the argument count**, or the member with a pack parameter when its other parameters are no more than the arguments. With none, the call is an error naming the counts the set accepts.
2. **Its generic arguments are deduced** (§8.7). Each argument is then checked against its parameter by §8.1: it has the parameter's type, converts to it (§5.7.2), or binds to it as a reference. A mismatch is an error naming the argument, the parameter and both types.
3. **An argument typed only by its position** (a literal expression, `null`, `[]`, a brace initializer, a variant shorthand, a closure with omitted parameter types) takes its parameter's type, with the deduced generic arguments substituted.
4. **The callee's constraints are then checked** (§9.4); an unsatisfied one is an error.
5. **Only the number of arguments chooses.** The result type and how the result is used, the properties of the argument types (§11.3), constraints and function bodies are never consulted.

Choosing among members with one parameter count by their parameter types is deferred (Part II §B.2).

### 8.3 Names instead of overloads

Functions that would differ only in their parameter types, or in the reference kind of a parameter or of the receiver, take names of their own: `get` and `get_mut`, `iter` and `into_iter`, `new` and `with_capacity`. The call then says what it does.

### 8.4 Method lookup

1. **The candidates for `e.m(arguments)`** are the members named `m`, with a receiver, of `R`, the type of `e` or of the object `e` designates when `e` is a reference: those declared in `R`'s body, or in `core`'s primitive block for `R` (§3.14). They form one overload set, resolved by §8.2 with the receiver counted as the first argument. The receiver is not checked as an argument: §8.1, rule 5 applies to it, and calling a `&mut this` member on a place that is not mutable is an error.
2. **On a value of a type parameter**, the call is resolved at each instantiation, with the actual type's members (§9.6).
3. **On a raw pointer**, `.` finds the pointer type's own members (from a primitive block) and `->` the members of the object it points to. On a type declaring `deref`, `.` finds its own members and `->` its target's.
4. **No member named `m`** is an error; when a field is named `m`, it suggests `(e.m)(arguments)`.
5. **`T::m`** names the members of `T` called `m`, with and without a receiver; a member with a receiver then takes it as an ordinary first argument.
6. **`e.name` without a call** designates a field; when `name` is a method, it is an error that suggests `e.name()` or `T::name`.

### 8.5 Operators

#### 8.5.1 The operators

| Written | Operator | Declared as |
| --- | --- | --- |
| `a + b`, `a - b`, `a * b`, `a / b`, `a % b` | `add` `sub` `mul` `div` `mod` | `operator add(&this, other: &Rhs) -> Output` |
| `a & b`, `a \| b`, `a ^ b`, `a << b`, `a >> b` | `bitand` `bitor` `bitxor` `shl` `shr` | `operator bitand(&this, other: &Rhs) -> Output` |
| `-a`, `!a`, `~a` | `neg` `not` `bitnot` | `operator neg(&this) -> Output` |
| `a == b`, `a != b` | `equal` | `operator equal(&this, other: &Rhs) -> bool` |
| `a < b`, `a <= b`, `a > b`, `a >= b` | `compare` | `operator compare(&this, other: &Rhs) -> int32` |
| `a += b` and the nine other compound assignments | `add_assign` `sub_assign` `mul_assign` `div_assign` `mod_assign` `bitand_assign` `bitor_assign` `bitxor_assign` `shl_assign` `shr_assign` | `operator add_assign(&mut this, other: &Rhs)` |
| `a[i]` | `index` | `operator index(&this, i: Index) -> &Item` |
| `a[i]` where a mutable place is needed | `index_mut` | `operator index_mut(&mut this, i: Index) -> &mut Item` |
| `*a`, `a->m` | `deref` | `operator deref(&this) -> &Target` |
| `*a`, `a->m` where a mutable place is needed | `deref_mut` | `operator deref_mut(&mut this) -> &mut Target` |

1. **The set is closed.** Another operator name is an error, and so is `operator as` (§8.6).
2. **Every receiver is a reference, and binary operators take their right operand as `&Rhs`**, so an operator never moves its operands: `a + b` and `a += b` leave `b` as it was.
3. **A declaration must have the form the table gives**: its receiver; one parameter for binary operators, compound assignments and `index`, none for unary operators and `deref`; a read-only reference for the right operand; the fixed results (`bool` for `equal`, `int32` for `compare`, `unit` for compound assignments, a reference for `index`, `index_mut`, `deref`, `deref_mut`). `index` takes its index by value or by reference, as declared. Otherwise it is an error.
4. **`compare`** returns a negative value when `this` orders before `other`, zero when they are equivalent, and a positive value after.
5. **Operators overload by the type of their right operand**, references removed: one `mul` for `&float32` and one for `&vec2`. Two operators of one name with the same right operand type, or two generic ones of one name, are an error at the second declaration. Unary operators, `deref` and `deref_mut` are declared once each.
6. **Operators may be generic** only when their parameters can be deduced from the right operand's type.
7. **Pairs**: a type that declares `index_mut` for an index type must also declare `index` for it, with `&X` and `&mut X` results over the same `X`; the same holds for `deref_mut` and `deref`. Otherwise it is an error.
8. **Operators are declared in the body of their left operand's type.** The operators of primitive types, `str`, raw pointers and function values are built in; declaring one whose left operand is one of these is an error, so `int32 + uint32` and `p + n` mean the same in every library. An expression such as `2.0 * v`, whose left operand is a primitive, therefore has no user-defined meaning in the core: write `v * 2.0`.
9. **Not overloadable**: `&&`, `||`, `=`, `.`, unary `&`, `as` (§8.6), `is`, `?`, `for` (through the iteration concepts) and `delete` (through `destroy`).

#### 8.5.2 Resolving an operator expression

1. **When both operands have built-in operators** (or are literal expressions), §5.6 applies, its errors included.
2. **Otherwise `a op b` calls an operator declared on `a`'s type**, chosen among its operators of that name by `b`, in this order:
   1. the one whose right operand type is `b`'s type;
   2. for a literal expression `b`, the one whose right operand type the literal can take (§5.2), when exactly one can;
   3. the generic one, its parameters deduced from `b`'s type (§8.7).

   No conversion applies to `b`. With no match, or with several literal matches, it is an error that lists the right operand types the operator accepts and, for a literal, asks for its type to be written. A unary operator is found on its operand.
3. **Derived forms**: `a != b` is `!(a == b)`; `a < b`, `a <= b`, `a > b` and `a >= b` compare the result of `compare` with 0 by the same operator; `a op= b` calls only `op_assign`.
4. **An operator's name is reserved for its syntax**: `a.add(b)` calls a method named `add`, never `operator add`.

### 8.6 Conversions of user types

```atlas
public struct celsius {
  public:
    value: float64;
    fun to_kelvin(&this) -> kelvin { return { .value = this.value + 273.15 }; }
    fun into_bytes(this) -> std::vector<uint8> { ... }
}
```

1. **User types declare no conversions in the core.** `as` applies only to the pairs of §5.7.1; `operator as` in a type body is an error that names the deferred feature (Part II §B.2) and suggests a method.
2. **A conversion is a named method**, by convention `to_` and the target's name when it takes `&this`, and `into_` when it consumes its receiver.

### 8.7 Generic argument deduction

#### 8.7.1 Explicit arguments

1. **Generic arguments written at a call** bind the parameters in order; a pack takes the rest. Writing them on a callee that is not generic is an error.
2. **Parameters not written are deduced** from the arguments, then from constraints (§9.3). One still unknown is an error that suggests writing it.

#### 8.7.2 Matching a parameter type against an argument type

An argument never has a reference type: a reference designates its object, whose type is used.

| Declared | Argument type | Result |
| --- | --- | --- |
| `T`, being deduced | `A` | `T` is `A` |
| `&P`, `&mut P` | `A` | `P` against `A` |
| `*P` | `*A`, or `*mut A` by conversion | `P` against `A` |
| `*mut P` | `*mut A` | `P` against `A` |
| `[P]` | `[A]`; `[mut A]` or `[A; N]` by conversion | `P` against `A` |
| `[mut P]` | `[mut A]`; a mutable `[A; N]` place by conversion | `P` against `A` |
| `[P; N]` | `[A; M]` | `P` against `A`; a bare const parameter `N` is `M` |
| `fun(P1, ..., Pn) -> Q` | a function type | parameter by parameter, then `Q`; `fun(Args...) -> Q` takes every parameter |
| `X<P1, ...>` | `X<A1, ...>`, the same declaration | argument by argument; a pack takes the rest |
| a type mentioning no parameter being deduced | any | nothing |
| any other pair | | deduction fails |

1. **A parameter bound to two different types** makes deduction fail, naming both arguments; no conversion reconciles them.
2. **The only conversions deduction looks through** are those marked: to read-only forms and from arrays to slices, so `fun sum<T>(values: [T]) -> T` called with an `int32` array deduces `T = int32`.
3. **A const parameter is deduced from its occurrence** in `[T; N]` or `ring<T, N>`, the only form a type may give it (§9.7).
4. **A trailing pack parameter** takes one element per remaining argument.
5. **A generic function used as a value** is deduced from its expected function type with the same table.

#### 8.7.3 Order

1. explicit arguments;
2. arguments that have a type of their own, left to right;
3. closures with every parameter type written, and function values;
4. literal expressions whose parameter is a bare `T` or `&T`: if `T` is known, the literal must be able to take it; otherwise `T` becomes the literal's default type;
5. closures with omitted parameter types (§8.7.4);
6. constraints and their bindings, left to right (§9.3); a parameter still unknown is an error.

`null`, `[]`, brace initializers and variant shorthands deduce nothing.

```atlas
fun max<T: core::comparable<T>>(a: T, b: T) -> T { ... }
max(count, 0);        // `count: int32` gives T = int32; the literal then takes int32
max(1, 2);            // T = int64, the literals' default type
```

#### 8.7.4 Closure arguments

When a parameter's type is a type parameter `F` constrained by `core::callable<S>`, `core::mutable_callable<S>` or `core::consuming_callable<S>` (§10.4), and its argument is a closure:

1. **`F` is the closure's type.**
2. **A closure with omitted parameter types** takes them from `S`, with the parameters known so far substituted; if one is still unknown, the closure is an error.
3. **`S` is matched against the closure's signature**, which binds the parameters that appear only in `S`, such as `U` in `fun(T) -> U`. A closure's result type is the type written, otherwise the type of its `=> expression` body, otherwise `unit` for a block body.

```atlas
let lengths = core::iter::map(names.iter(), fun(name) => name.len());    // U = uintsz
```

#### 8.7.5 Static members of generic types

1. A path naming a static member or a variant constructor of a generic type without its arguments deduces the type's parameters with the member's own: `std::box::new(value)`, `core::optional::some(3)`.
2. With the type's arguments written, `std::vector<int32>::new()`, only the member's own parameters are deduced.
3. **The expected type of a call is never used**: `let v: std::vector<int32> = std::vector::new();` is an error suggesting `std::vector<int32>::new()` or `{}`.

### 8.8 Source locations

There is no `#[caller_location]` in the core. A panic raised by `core::panic` or `core::assert` reports the location of that call; a check the compiler inserts (indexing, division, overflow, pointer-to-reference conversion, `value()` of an empty `optional`) reports the location of its own expression: the `[` of an index, the operator, the `as`, the method name.

### 8.9 `deref` and `->`

```atlas
let b: std::box<geo::circle> = std::box::new(geo::circle { .r = 2.0 });
let area = b->area();          // deref: `area` takes &this
b->r = 3.0;                    // deref_mut: the target of `=`
let copy = *b;                 // deref, then a copy: geo::circle is trivially copyable
b.release();                   // `.` reaches the box's own members
```

1. **`*e`** on a type declaring `deref` designates the object `deref` returns a reference to, or `deref_mut` where a mutable place is needed, by the table of §5.11.
2. **`e->m` is `(*e).m`**, so `*` and `->` reach the same object.
3. **One level**: `->` is not applied again to the result.
4. **`.` never forwards** to the target.
5. **`delete` never applies to `*e` through `deref_mut`**: the object belongs to `e`.

---

## 9. Concepts and generics

### 9.1 What a concept is

A concept (§3.7) is a named list of member requirements. **Concepts are duck-typed**: a type satisfies a concept when it has the required members, and nothing declares that it does. C++20 concepts work the same way. A concept is used:

1. as a **constraint** on a generic parameter, checked where the generic is used (§9.4);
2. in a **`const_assert`**, to check a type on purpose (§3.9);
3. to **deduce** types from a type's members (§9.3).

### 9.2 Satisfaction

A type `X` **satisfies** `C<A1, ..., An>` when, with `C`'s parameters replaced by `A1` to `An` and `This` by `X`:

1. **For each requirement**, its own and those of the concepts it includes, `X` has a member with the same name, the same receiver form (or none, for a static requirement), the same parameter types and the same result type. Receivers match exactly: a `&this` member does not satisfy a `&mut this` requirement.
2. **A requirement whose result is `_: D<B...>`** is met by a member whose result type, whatever it is, satisfies `D<B...>`.
3. **A type requirement `type name;`** is met when `X` has a member alias `name`; **`type name = _: D<B...>;`** when, also, the alias's target satisfies `D<B...>`. In the other requirements, `This::name` stands for that target.
4. **Attributes are not compared**: whether a parameter is `#[escapes]` does not affect satisfaction (§11.8, rule 3).
5. **The members that count** are `X`'s own members, type aliases included, declared in its body or in `core`'s primitive block for `X`, that are visible from the library whose code states the requirement. A `std` container never relies on a `private` member of a user's type. Free functions never count.
6. **Built-in operators count as members.** Each primitive type `P` with a built-in operator has it as a member with both operands of type `P`: `int32` has `operator add(&this, other: &int32) -> int32`, `operator equal(&this, other: &int32) -> bool`, `operator compare(&this, other: &int32) -> int32`, and so on; `str` has `equal` and `compare`. Mixed-type built-in operations (`int8 + int32`) do not count.

```atlas
public concept hashable { fun hash(&this, state: &mut core::hasher); }

public struct point {
  public:
    x: int32;
    y: int32;
    fun hash(&this, state: &mut core::hasher) { this.x.hash(state); this.y.hash(state); }
}

const_assert(point: core::hashable);       // holds: `point` has the member
const_assert(int32: core::hashable);       // holds: `core`'s primitive block declares it
```

### 9.3 Concept parameters, type requirements and deduction

#### 9.3.1 Concept parameters

```atlas
public concept iterator<T> { fun next(&mut this) -> core::optional<T>; }
public concept indexable<K, V> { operator index(&this, key: K) -> &V; }
public concept writer<E> { fun write(&mut this, bytes: [uint8]) -> core::expected<uintsz, E>; }

fun count_spaces<I: core::iterator<char>>(it: I) -> uintsz { ... }                  // an iterator of char
fun sum<I: core::iterator<T>, T: core::addable<T, T>>(it: I) -> T { ... }           // T read from I's `next`
fun skip<I: core::iterator<_>>(it: &mut I, count: uintsz) { ... }                  // an iterator of anything
fun first_key<M: core::indexable<str, _>>(map: &M) { ... }                          // V read for K = str
fun save<W: io::writer<E>, E>(out: &mut W) -> core::expected<unit, E> { ... }       // the error type flows out
fun twice<F: core::callable<fun(int32) -> _>>(f: F) { ... }
```

1. **A concept parameter is written by the constraint**: each argument, or a generic parameter of the constrained function that its arguments do not determine, or `_`.
2. **An unknown argument** (such a generic parameter, or `_`) **is deduced from the type's members**: each requirement is matched against the type's members of the same name, receiver form and parameter count, unifying the requirement's parameter and result types with the member's by the table of §8.7.2, with no conversions. A `_: D<...>` result, and a type requirement `type name = _: D<...>;`, deduce through `D`'s own requirements, applied to the member's result type or to the alias's target.
3. **Exactly one member must match each requirement.** With none, the type does not satisfy the concept. With several that give different bindings, the constraint is ambiguous, an error that names the members and asks for the argument to be written: a type with `index` overloads for `uintsz` and for `str` cannot satisfy `indexable<_, V>`, only `indexable<uintsz, V>` or `indexable<str, V>`.
4. **Bindings must agree** across requirements and across constraints.
5. **An argument used by no requirement** can never be deduced; leaving it unknown is an error.
6. **`_` is anonymous**: it cannot be named. To use the deduced type, give a named generic parameter instead (`I: core::iterator<T>, T`).
7. **Order**: constraints are processed left to right, after the arguments (§8.7.3). A constraint on a parameter not yet known waits until it is; one that never becomes known is an error.

#### 9.3.2 Type requirements and bindings

```atlas
public concept container {
    type item;
    fun len(&this) -> uintsz;
}

public struct byte_buffer {
  public:
    type item = uint8;
    fun len(&this) -> uintsz { ... }
}

fun count_zeros<C: container<.item = uint8>>(c: &C) -> uintsz { ... }           // only byte containers
fun first<C: container<.item = T>, T>(c: &C) -> core::optional<&T> { ... }     // T read from C::item
fun size<C: container>(c: &C) -> uintsz { return c.len(); }                     // any container
fun apply<G: game_types<.effect = E>, E: protocol::encodable>(effect: E) { ... }

struct peekable<C: core::iterable<T>, T> {
    source: C::iterator;                    // the type `c.iter()` returns, named through the requirement
    next_item: core::optional<T>;
}
```

| Constraint | Check | Result |
| --- | --- | --- |
| `byte_buffer: container<.item = uint8>` | `byte_buffer::item` is `uint8` | satisfied |
| `byte_buffer: container<.item = char>` | `byte_buffer::item` is `uint8`, not `char` | not satisfied: the error names both types |
| `C: container<.item = T>`, `T` unknown | `T` is deduced from `C::item` | `T = uint8` for `byte_buffer` |
| `C: container` | `C` has some alias `item`, and `len` | satisfied by `byte_buffer` |

1. **A binding `.name = U`** follows the positional arguments of a constraint or of a satisfaction test. `name` must be a type requirement of the concept, or of a concept it includes; another name, or one name bound twice, is an error.
2. **A binding holds when the alias's target is the same type as `U`** (§4.12). When `U` mentions unknown generic parameters, they are deduced from the target by the table of §8.7.2, as rule 2 of §9.3.1 does for members.
3. **To constrain the target further**, bind it to a generic parameter and constrain that parameter: `G: game_types<.effect = E>, E: protocol::encodable`.
4. **Bindings appear only in constraints and satisfaction tests.** In a type, such as `std::vector<.item = int32>`, a binding is an error.
5. **In generic code, `C::name`** is resolved at instantiation like any member alias (§9.6), so a binding never needs to be proved before then.

#### 9.3.3 Choosing between a parameter and a type requirement

Under duck typing a type has one alias of a given name, so two concepts that give one name different meanings cannot both be satisfied by one type. The same holds for methods: two concepts may require `fun len(&this) -> uintsz` meaning bytes in one and elements in the other. These rules keep such collisions rare:

1. **A type that a member signature exposes is a concept parameter**, read from that signature: `iterator<T>` with `fun next(&mut this) -> core::optional<T>`, not a `type item` that every iterator would have to restate.
2. **A type requirement is for a type that no signature exposes**, such as a bundle of a game's types, a storage policy or a unit tag, **or for a type generic code must name to store**, such as `C::iterator`.
3. **`core` fixes the meaning of two names**: `item` is an element type, and `iterator` is the type of a borrowing iterator over the elements, as `core::iterable` requires (§12.1). A library concept that needs another meaning uses another name: `ui::list_model` requires `type row_widget`, not `type item`.
4. **When two libraries collide anyway**, a wrapper type gives the second meaning:

   ```atlas
   struct playlist_rows {
     public:
       source: &media::playlist;
       type row_widget = ui::song_row;
       fun row_count(&this) -> uintsz { return this.source.len(); }
   }
   ```

   Scoping a member to one concept, as C#'s explicit interface implementation does, is not in the core (Part II).

Note: Rust names every output type with an associated type (`Iterator<Item = char>`). Atlas77 reads a type from the member signature that already states it when one does, and uses a type requirement with a binding for the others: Rust's `Iterator<Item = char>` is `core::iterator<char>`, and a bundle's `G: Types<Effect = E>` is `G: game_types<.effect = E>`.

### 9.4 Where satisfaction is checked

| Requirement | Checked |
| --- | --- |
| a constraint on a function's generic parameter | at each call, once the callee is chosen (§8.2) and its arguments deduced |
| a constraint on a generic type's parameter | at each instantiation of the type: `std::hash_map<geo::point, int32>` checks `geo::point` |
| a constraint mentioning another type parameter | at each instantiation of the enclosing generic |
| a satisfaction test in `const_assert` | as §3.9 specifies |
| a compiler-computed property (§11.3) | against the property the compiler computes |

**An unsatisfied constraint is an error** at the call or instantiation, which lists each missing or mismatched requirement and the members that came closest.

### 9.5 Constraints never select

Constraints are checked after the argument count has chosen the callee (§8.2.2) and after the right operand has chosen an operator (§8.5.2); a failed constraint is an error, never a reason to try another member. Choosing between candidates by their constraints, as C++20 does, is not in the core.

### 9.6 Generic code is checked at instantiation

```atlas
fun largest<T>(values: [T]) -> uintsz {
    let best: uintsz = 0;
    let i: uintsz = 1;
    while i < values.len() {
        if values[i] > values[best] { best = i; }      // checked for each T the function is used with
        i += 1;
    }
    return best;
}
```

1. **At the declaration**, a generic function or type is parsed, and every name that does not depend on a type parameter is resolved: types, functions, constants, and the overload set a call's name denotes. An unresolved name is an error there.
2. **At each instantiation**, the body is checked in full with the actual arguments: member lookups, operators, calls and their overload resolution, conversions, `{}` on a type parameter, `G::name` paths, `const_assert`s. An error is reported at the template's line, with the chain of instantiations that led to it.
3. **A call in a generic body is checked in each instantiation** with the actual types. The member it calls is chosen by its argument count (§8.2), which instantiation never changes. An operator on a value of a type parameter is chosen in each instantiation, by its operand types (§8.5.2).
4. **Constraints do not limit what the body may do.** They are checked at the call (§9.4); the body is checked against the actual type. A constraint documents the requirement and moves its error from the body to the call.
5. **Warnings inside a generic body** are reported once per template, not per instantiation, and only for the root library (§18.6).

### 9.7 Const generics

```atlas
public struct ring<T, const N: uintsz> {
    const_assert(N > 0);
    items: [T; N];
    head: uintsz = 0;
    fun capacity(&this) -> uintsz { return N; }
}

fun sum<const N: uintsz>(values: [int32; N]) -> int32 { ... }     // N deduced from the array's length

let r: ring<int32, 16> = { .items = [0; 16] };
```

1. **A const parameter** has an integer type, `bool` or `char`. Its argument is a constant expression of that type.
2. **Inside the generic**, the parameter is a constant expression: usable bare as an array length or a generic argument, and in `const_assert` and ordinary expressions.
3. **In a type, a const parameter appears bare**: `[T; N]`, `ring<T, N>`. An expression that mentions one, such as `[T; N + 1]` or `ring<T, N * 2>`, is an error that names the deferred feature (Part II §B.1). A constant expression that mentions no parameter, such as `[T; limit * 2]`, is allowed.
4. **Type identity** compares const arguments by value: `ring<int32, 4>` and `ring<int32, 2 * 2>` are one type.
5. **Deduction** reads a const parameter only from a bare occurrence (§8.7.2, rule 3).
6. Values of other types (enums, structs) as const arguments are not in the core.

### 9.8 Packs

```atlas
public struct function<R, Args...> {
    data: *mut uint8;
    invoke: fun(*mut uint8, Args...) -> R;
    release: fun(*mut uint8);
  public:
    fun call(&mut this, arguments: Args...) -> R { return (this.invoke)(this.data, arguments...); }
}

let on_hit: std::function<unit, int32> = std::function::new(fun[move log](damage: int32) { log.write(damage); });
```

1. **A pack parameter** `Args...` stands for zero or more types. It is the last generic parameter of a function or a type, at most one per declaration, and takes no constraints.
2. **A pack is expanded by writing its name followed by `...`**, in exactly four positions: a generic argument list (`function<R, Args...>`), a function type's parameter list (`fun(*mut uint8, Args...) -> R`), a function's last parameter (`arguments: Args...`), and a call's argument list (`f(arguments...)`). An expansion is the pack's name alone: `transform(arguments)...` is not in the core.
3. **A pack parameter of a function** (`arguments: Args...`) is not a value. It can only be expanded in an argument list, which passes each element by value, moved or copied by its type (§11.2).
4. **Deduction**: a trailing pack parameter takes one element per remaining argument; `fun(Args...) -> R` against a function type takes every parameter; an explicit argument list gives the pack the remaining arguments.
5. **A pack used elsewhere**, or `...` after something that is not a pack, is an error.

### 9.9 Instantiation

1. **A generic item is instantiated once for each argument list** the program uses, shared by every library.
2. **Only what is used is instantiated**: a generic function when it is called or named as a value, a member of a generic type when it is used. An unused member whose body would fail for some arguments causes no error.
3. **Instantiations may nest**, as in `fun f<T>(x: T) { f(core::optional::some(x)); }`. An implementation supports chains of at least 64; a longer one is an error that shows the chain.
4. **Non-generic items are checked whether or not they are used**: every function, every member of a non-generic type, every constant and every global, in every library. Only generic bodies wait for an instantiation (rule 2). A member of a generic type is generic, even when it declares no parameters of its own.

---

## 10. Closures

### 10.1 Syntax

```atlas
names.sort_by(fun(a, b) => a.len() < b.len());              // parameter types from `sort_by`'s constraint

let square = fun(x: int32) -> int32 => x * x;                // no expected signature: types written
let classify = fun(n: int32) -> str {
    if n < 0 { return "negative"; }                         // `return` leaves the closure
    return "non-negative";
};

let factor = 3;
let scaled = core::iter::map(values.iter(), fun[factor](v) => v * factor);   // copies `factor`
let total = 0;
core::iter::for_each(values.iter(), fun[&mut total](v) { total += v; });     // writes the caller's `total`
jobs.submit(fun[move job]() { job.run(); });                                 // moves `job` in
```

```ebnf
Closure = 'fun' [ '[' Capture { ',' Capture } [ ',' ] ']' ]
          '(' [ Param { ',' Param } [ ',' ] ] ')' [ '->' Type ] ( '=>' Expression | Block ) ;
Capture = Name | 'move' Name | '&' [ 'mut' ] Name ;      (* Name is an identifier or `this` *)
Param   = ( Ident | '_' ) [ ':' Type ] ;
```

1. **`fun` at the start of an expression begins a closure.**
2. **A `=> expression` body extends as far as an expression can**; in an argument list it ends at the `,` or `)` that ends the argument.
3. **In a capture list, `&x` means capture by reference**, not the address-of operator.

### 10.2 Captures

| Capture | Inside the closure | The captured variable afterwards |
| --- | --- | --- |
| `x` | a copy of `x` | unchanged |
| `move x` | `x`'s value, moved in | holds no value (§11.2) |
| `&x` | a read-only reference to `x` | unchanged; the closure is derived from it (§10.6) |
| `&mut x` | a mutable reference to `x` | unchanged; the closure is derived from it |

1. **Captures are listed.** Using a local variable or parameter of an enclosing function without capturing it is an error that names it and suggests a capture. Globals and constants need no capture.
2. **A capture by copy requires a trivially copyable type**; otherwise it is an error suggesting `move x` or `&x`, so that a copy that allocates is never hidden.
3. **`&mut x`** requires a mutable place.
4. **Captures are evaluated when the closure expression is**, left to right.
5. **`this`** may be captured in a member. Under a `&this` or `&mut this` receiver, `this` is a reference, so capturing it copies the reference and the closure is derived from the object. Under a `this` receiver, every form of the table applies.

### 10.3 Types and signatures

1. **Each closure expression has its own anonymous type**, a struct whose fields are its captures. It cannot be named: a closure is held in an unannotated `let`, passed to a generic parameter, or stored through a library type such as `std::function` (§10.5).
2. **Its properties follow its captures** (§11.3): it is trivially copyable when every capture is (references are), and holds no references when it captures nothing by reference and every capture holds none.
3. **A closure that captures nothing** is an empty type, and converts implicitly to a function type with its signature, so it can be passed to C as a callback.
4. **Parameter and result types come from the expected signature** when there is one: an expected function type, or a parameter constrained by a callable property (§8.7.4). Types written in the closure must agree with it.
5. **Otherwise every parameter type must be written.** An omitted result type is the type of the `=> expression` body, or `unit` for a block body.
6. **A closure inside a generic function** is part of its body, instantiated with it. A closure has no generic parameters of its own.
7. **`return`** returns from the closure, and **`?`** returns its failure from the closure.

### 10.4 Calling a closure

| Property (§11.3) | The closure is called | It is the closure's strongest form when the body |
| --- | --- | --- |
| `core::callable<fun(A, B) -> R>` | through `&this`, any number of times | neither modifies nor moves out a by-value capture |
| `core::mutable_callable<fun(A, B) -> R>` | through `&mut this`, any number of times | modifies a by-value capture, and moves none out |
| `core::consuming_callable<fun(A, B) -> R>` | by value, once, consuming it | moves a by-value capture out |

1. **The compiler computes these properties** from the closure's signature and body. Modifying an object through a `&mut` capture does not modify the closure, since the reference itself is unchanged, as with C++ lambdas.
2. **The stronger implies the weaker**: a `callable` closure is also `mutable_callable` and `consuming_callable`, and a `mutable_callable` one is also `consuming_callable`.
3. **Function values are `callable`** for their own signature.
4. **`f(arguments)`** on a closure uses the least demanding form it supports: through `&this` if it is `callable`; through `&mut this` if only `mutable_callable`, which requires `f` to be a mutable place or a value; by value if only `consuming_callable`, which consumes `f` (§11.2).
5. **A closure held in a field** is called with parentheses around the field: `(this.handler)(event)`.
6. **No other type is callable**: user types cannot declare call operators in the core.

### 10.5 Storing closures

A closure stored where its type cannot be named, such as a field, goes through a library type that erases it. `std::function<R, Args...>` (§9.8) holds a pointer to the closure, moved to the heap, and two thunk function values, instantiated for the closure's type, that call and destroy it. Its constructor stores its argument beyond the call, so it declares the parameter `#[escapes]` (§11.8); an API that must reject every reference, such as a thread or a job queue, also requires `core::holds_no_references` (§11.3).

### 10.6 Closures that capture by reference

1. **A closure that captures by reference is derived from each place it captures that way** (§11.7.2).
2. **Returning a closure** that captures a local of the returning function by reference is an error, as returning a reference to a local is (§11.7.3).
3. **Storing such a closure beyond the call** follows `#[escapes]` (§11.8).

### 10.7 Not in the core

Init captures (`fun[count = 0]`), default capture modes (`[&]`, `[=]`), generic closures, and named local functions are not in the core (Part II).

---

## 11. Ownership, moves and references

### 11.1 Places and their states

1. **Ownership is tracked for local variables and by-value parameters**, `this` under a `this` receiver included: the **tracked places**.
2. **At each point of a function, a tracked place** holds a value on every path; holds no value on every path, because it was declared without one, moved from, or deleted; or holds a value on some paths only.
3. **A place reached through a reference** always holds a value as far as the language is concerned. **A place reached through a raw pointer** is not tracked.
4. **A temporary** holds a value from its creation until the end of its statement, unless its value is moved out first.

### 11.2 Copies and moves

1. **A by-value use** of a place gives its value to a new owner: passing it to a by-value parameter or `this` receiver, returning it, initializing a variable with it, assigning it with `=`, storing it in an object literal, an array literal or a variant payload, or capturing it with `move`.

   | The type is | A by-value use of a place | The place afterwards |
   | --- | --- | --- |
   | trivially copyable (§11.3) | copies its bytes | still holds its value |
   | otherwise | **moves** the value | holds no value |

2. **`move x`** moves even a trivially copyable value, so that a handle stored in an integer can be handed over explicitly. A type that should always move is declared `#[compiler(.trivially_copyable = false)]`.
3. **A by-value use of a value** (a temporary or a call's result) always moves it.
4. **A move copies the value's bytes** to its new place; the old place holds no value and is not destroyed. Nothing else runs: there is no user-defined move, and a move never fails.
5. **What can be moved from**: a whole tracked place; a temporary or a call's result, and any of its parts (the parts not moved are destroyed at the end of the statement). **Not** a part of a place: moving out a field or element whose type is not trivially copyable is an error that suggests `.copy()`, `core::mem::replace` or `core::mem::take`. **Not** through a reference, a pointer, `index` or `deref`: an error, since the object belongs to someone else; `core::ptr::read` copies bytes out of raw memory explicitly. **Not** a global.
6. **An explicit copy** is a `copy` method, by convention `fun copy(&this) -> This`; `core::copyable` names that requirement. The compiler never inserts one.

### 11.3 Compiler-computed properties

The compiler computes these properties for every type. `core` declares them as body-less concepts bound to lang items (§3.7, rule 5), so constraints and `const_assert` can name them; nothing else establishes them.

| Property | True when | `#[compiler(...)]` |
| --- | --- | --- |
| `core::trivially_destructible` | the type has no `destroy`, and no field, element or payload needs destroying | cannot be set |
| `core::trivially_copyable` | the type is trivially destructible and every field, element or payload is trivially copyable | `false` withholds it; `true` asserts it, checked |
| `core::holds_no_references` | no field, element, payload or capture is a reference, a slice or a `str`, or holds one; raw pointers and function values do not count | cannot be set |
| `core::callable<F>`, `core::mutable_callable<F>`, `core::consuming_callable<F>` | for a closure or a function value with signature `F`, as §10.4 specifies | cannot be set |

1. **Withholding a property is always sound**: `#[compiler(.trivially_copyable = false)] struct file { handle: int32; }` makes `file` move instead of copy.
2. **Asserting `trivially_copyable = true`** must hold as computed, or it is an error: it fails the build the day someone adds a destructor.
3. **On a generic type**, properties are computed per instantiation.
4. **Arrays, enums and closures** take their properties from their elements, payloads and captures, as structs do from their fields.

### 11.4 What each operation does, by state

| Operation on a tracked place | It holds a value | It holds no value | On some paths only |
| --- | --- | --- | --- |
| reading it, binding a reference to it, calling a method on it | allowed | error | error |
| a by-value use | copies or moves | error | error |
| `place = value` | destroys the old value after evaluating the new one, then stores it | stores it, destroying nothing | error |
| `delete place` | destroys the value; the place then holds none | error | error |
| the end of its scope | destroys the value | nothing | error |

The diagnostics name what emptied the place, and where: "`buffer` was moved here, when it was passed to `consume`".

### 11.5 Every path must agree

```atlas
fun update(mutex: &std::mutex<state>, fast_path: bool) {
    let guard = mutex.lock();
    if fast_path {
        delete guard;                 // releases the lock early on this path
    }
    work();
}                                     // error: `guard` still holds a value here only when `fast_path` is false
                                      //   help: add `delete guard;` to the path that did not delete it
```

1. **Wherever the program needs to know whether a tracked place holds a value** (a use, an assignment, a `delete`, a move, the end of its scope), a place that holds one on some paths and not on others is an error.
2. **The error suggests `delete place;`** on the paths that left it full. It is never inserted silently: running a destructor earlier would, for a lock guard, release the lock while later code still relies on it.
3. **Loops**: a place emptied in a loop body must be filled again before the body's end.
4. **No run-time flag** records whether a place holds a value: every destruction the compiler inserts is known at compile time.

### 11.6 Destructors

#### 11.6.1 Declaring one

```atlas
public struct file {
    handle: int32;
    fun destroy(&mut this) { std::sys::close(this.handle); }
}
```

1. **A struct or enum has a destructor when its body declares `fun destroy(&mut this)`**, exactly that form (§3.6, rule 6).
2. **`destroy` is the hook, not the whole destructor**: after it returns, the compiler destroys the fields.
3. **Source code never calls `destroy`**, directly or as a function value; it is an error. `delete place` ends a lifetime early, and `core::destroy_at` destroys a value in raw memory.

#### 11.6.2 Destroying a value

Destroying a value of type `T` runs `T`'s `destroy` when it has one, then destroys its fields in reverse declaration order; for an enum, the payload of the variant it holds, last element first; for an array, its elements from last to first; for a closure, its captures in reverse order. A trivially destructible value is destroyed by doing nothing, though its lifetime still ends.

#### 11.6.3 When values are destroyed

| Value | Destroyed |
| --- | --- |
| a local variable | at the end of its block, if it holds a value, in reverse order of declaration; also when `return`, `break`, `continue` or `?` leaves the block |
| a by-value parameter | at the end of the function, after its locals, in reverse order of the parameters |
| a temporary | at the end of the statement that created it, in reverse order of creation, unless a `let` extends it (§11.7.1) |
| the old value of a place | by `=`, after the new value is evaluated and before it is stored |
| a value ended early | by `delete` |
| a value in raw memory | only by `core::destroy_at(p)` |
| a value given to `core::mem::forget` | never |
| a global | never |

1. **A panic destroys nothing**: it reports and aborts the process (§13.4).
2. **Never destroying a value is not an error**; it keeps its resources until the process ends.

#### 11.6.4 Raw memory

1. **`core::construct_at(p: *mut T, value: T)`** moves a value into raw memory without destroying what was there.
2. **`core::destroy_at(p: *mut T)`** destroys the value at `p` without freeing its memory; for a trivially destructible type it does nothing.
3. **`core::mem::forget(value: T)`** ends a value's lifetime without running its destructor: after `let copy = core::ptr::read(p);` has duplicated an object its owner will still destroy, `core::mem::forget(move copy);` prevents a second destruction.
4. Misusing them (destroying one object twice, constructing over a live value that needed destroying) is unchecked (§14.8).

### 11.7 References and derived values

#### 11.7.1 `let` and references

1. **`let x = expression;`** gives `x` the expression's type and value. When the expression designates an object through a reference, such as `v.at(0)` returning `&T`, `x` receives a copy of it, or, for a type that is not trivially copyable, it is the error of §11.2, rule 5. An unannotated `let` never holds a reference.
2. **`let x: &T = place;`** binds a reference to the place.
3. **`let x: &T = value;`**, where the value is a temporary, keeps the temporary alive until the end of `x`'s block. Only the temporary bound directly is extended: in `let x: &int32 = make_vector().at(0);`, the vector is destroyed at the end of the statement, and using `x` afterwards is an error (§11.7.2).

#### 11.7.2 Derived values

1. **A derived value** is a reference, a slice, a `str`, or a value that contains them: a `core::optional<&T>`, an iterator holding a slice, a closure that captures by reference.
2. **A value bound directly from a place is derived from that place.**
3. **A call whose result contains references or slices is derived from every argument**, the receiver included, whose type is or contains a reference, a pointer or a slice, read from the callee's signature alone. So `v.iter()`, `v.first()` and `v.at(i)` are derived from `v`. This is the default of the C++ Core Guidelines' lifetime profile (P1179).
4. **When a source's value ends** (moved, deleted, at the end of its scope or of its statement), using a value derived from that source alone is an error. Derived from several sources of which only some ended, it is not reported in the core.

#### 11.7.3 Returning and storing references

1. **Returning a reference to a local variable or a by-value parameter**, or a value derived from one, is an error. Returning a value derived from a reference or pointer parameter is allowed, and the caller treats the result as derived from that argument.
2. **Storing a reference to a local**, or a value derived from one, in a place that outlives the local (a field of a value that outlives it, a variable of an enclosing block) is an error.
3. **Storing a reference-holding parameter beyond the call** follows §11.8.

### 11.8 Escaping parameters: `#[escapes]`

```atlas
struct button {
    on_click: std::function<unit, ui::event>;
    fun set_handler<F: core::mutable_callable<fun(ui::event)>>(&mut this, #[escapes] handler: F) {
        this.on_click = std::function::new(handler);       // stores the handler beyond the call
    }
}

let clicks = 0;
b.set_handler(fun[&mut clicks](e) { clicks += 1; });  // warning: the closure refers to the local `clicks`
b.set_handler(fun[move log](e) { log.write(e); });     // no warning: nothing refers to a local
```

1. **In the callee**: storing a parameter whose type holds references (a reference, a slice, a `str`, a closure that captures by reference, or a type parameter that may be one) into a place reachable from another parameter, from `this` or from a global, requires that parameter to be declared `#[escapes]`. Without it, the store is an error that suggests the attribute.
2. **At the call**: passing a value derived from a local to an `#[escapes]` parameter is a warning naming the local and the parameter. It is a warning because the local often does outlive the object it is registered with, which the compiler cannot see.
3. **The attribute is not part of the function's type** (§4.7, rule 5), and does not affect concept satisfaction (§9.2, rule 4).
4. **An `extern` function** is treated as escaping every parameter whose type holds references.
5. **`core::holds_no_references` is the stricter check**, for APIs where any reference is a bug: a thread or a job queue declares `F: core::holds_no_references`, and a closure that captures by reference is then an error at the call, not a warning.
6. Laundering a reference through a raw pointer stays unchecked, as every pointer is.
7. **What the warning of rule 2 does not see**: a call through a function value, whose type does not say whether its callee stores its arguments; and a call inside a dependency's code, generic code included, since warnings there are not shown (§18.5). Neither weakens anything beyond §14.8, item 7: rule 1 still binds every callee, and references stay trusted where §11.7 cannot prove a misuse.

### 11.9 Construction in place

An implementation may construct a brace initializer's value, or a function's returned local, directly in its destination instead of moving it there. No program can observe the difference, since a move runs no code (§11.2, rule 4).

---

## 12. Iteration

### 12.1 The concepts

```atlas
#[lang("iterator")]
public concept iterator<T> { fun next(&mut this) -> core::optional<T>; }

#[lang("iterable")]
public concept iterable<T> {
    type iterator = _: core::iterator<T>;
    fun iter(&this) -> This::iterator;
}

public concept mutable_iterable<T> { fun iter_mut(&mut this) -> _: core::iterator<T>; }

#[lang("consuming_iterable")]
public concept consuming_iterable<T> { fun into_iter(this) -> _: core::iterator<T>; }
```

1. **An iterator** yields its elements one by one: `next` returns `.some(element)`, or `.none` when there are no more. After `.none`, `for` never calls `next` again.
2. **A collection offers up to three ways to iterate**: a `std::vector<T>` is `iterable<&T>`, `mutable_iterable<&mut T>` and `consuming_iterable<T>`. `T` says what each element is, so whether iteration borrows or consumes.
3. **`T` appears only in results**, so a type satisfies each concept for at most one `T`, which deduction finds from its members (§9.3): `fun append<I: core::iterator<T>, T>(source: I)`.
4. **`iterable` also requires the alias `iterator`**, the type `iter` returns, so that generic code can store a collection's iterator (`source: C::iterator`, §9.3.2). Every borrowing collection declares it: `std::vector<T>` has `type iterator = std::vector_iterator<T>;`. `mutable_iterable` and `consuming_iterable` require no alias, since generic code that stores those iterators is rare; their results are only required to be iterators.

### 12.2 The `for` loop

```atlas
for name in names { print(name); }                     // borrows `names`; `name` is a &std::string
for name in names.iter_mut() { name.clear(); }         // `name` is a &mut std::string
for name in move names { consume(name); }              // consumes `names`; `name` is a std::string
for line in read_lines(file) { ... }                   // a temporary: consumed
for i in core::range::new(0, count) { ... }            // 0 to count - 1
```

The expression after `in` is classified in this order:

| The expression | Its type | The loop iterates | Each element |
| --- | --- | --- | --- |
| a place | an iterator | the place itself, advanced in place | the iterator's `T` |
| a value | an iterator | a hidden variable holding it | the iterator's `T` |
| a place | `iterable` | `place.iter()` | its `T`: `&E` for a container of `E` |
| a value, or `move x` | `consuming_iterable` | `value.into_iter()` | its `T`: `E` |
| a value | only `iterable` | `.iter()` on a hidden variable that keeps the value alive for the loop | its `T` |

1. **A place whose type is only `consuming_iterable`** is an error that suggests `move x`.
2. **A type that is none of these** is an error that names the concepts. For `str`, which is deliberately not iterable, it suggests `s.bytes()` or `s.chars()`.
3. **An iterator place must be mutable**, since `next` takes `&mut this`.
4. **Mutable iteration is a method call**, `v.iter_mut()`, because `&v` takes an address.

### 12.3 What the loop does

```atlas
// for name in v { BODY }, where `v` is an iterable place:
{
    let iterator = v.iter();                 // a hidden variable, which no code can name
    while iterator.next() is .some(name) { BODY }
}
```

1. **The name binds each element as a value**: for a borrowing iterator those values are references, so nothing is copied.
2. **`break` and `continue`** leave the loop or move to the next element; both, and `return`, destroy the hidden variable as the end of the loop does. A consuming iterator then destroys the elements it has not yielded.
3. **An iterator place stays usable after the loop**, at the position where the loop stopped.
4. **A reference element is used as the object itself**; copying it out follows §11.7.1.

### 12.4 Counting loops

1. **`core::range<T>`** is a struct of a `start` and an `end`, built by `core::range::new(start, end)`, for an integer type `T`. It is an iterator: `next` yields `start` and moves it up, until `start` reaches `end`, which is excluded. When `start >= end` it yields nothing.
2. **It never computes past `end`**, so a range ending at the type's largest value cannot overflow.

### 12.5 What `core` provides

1. **Slices and arrays**: `[T]` is `iterable<&T>`; `[mut T]` and arrays are also `mutable_iterable<&mut T>`; arrays are also `consuming_iterable<T>`. Their `iter`, `iter_mut` and `into_iter` members, and the alias `type iterator = core::slice_iterator<T>;`, are declared in `core`'s primitive blocks.
2. **`str`** is not iterable: `s.bytes()` and `s.chars()` are iterators.
3. **Adapters** (`map`, `filter`, `enumerate`, `zip`, `fold`, `any`, `all`, `find`, `for_each` and others) are generic free functions in `core::iter`, since concepts have no default members: `core::iter::map(v.iter(), fun(x) => x * 2)`. Their exact set and signatures are library design, not language.

---

## 13. Errors and panics

### 13.1 Two kinds of failure

| | Example | Mechanism |
| --- | --- | --- |
| **An error** | a missing file, malformed input, a refused connection | the function returns `core::expected<T, E>`, or `core::optional<T>` when absence is the only failure |
| **A bug, or exhaustion** | an index out of range, division by zero, `.value()` on `.none`, a failed assertion, allocation failure | the program panics |

An error is part of what a function does, and its caller may react to it: it appears in the result type, and every point where it leaves a function is marked by `?` or a `return`. A panic means the program is wrong, or the machine lacks something it cannot do without: the program stops.

Where input may legitimately be bad, a panicking operation comes with a checked one: `v[i]` with `v.get(i)`, `a / b` with `a.checked_div(b)`.

### 13.2 Errors as values

```atlas
public enum expected<T, E> { ok(T); error(E); }                   // in `core`
public enum optional<T> { #[default_variant] none; some(T); }       // in `core`

public enum config_error: uint8 { missing; malformed; }
```

1. **An error type is any type**; the usual shape is one enum per area.
2. **`core::expected` and `core::optional`** are ordinary enums of `core`, matched like any other, with `map`, `map_error`, `ok_or`, `value`, `value_or` and similar members taking closures where useful (§16.4).
3. **Discarding a `core::expected`** as a statement's value is a warning; `let _ = f();` discards it deliberately.
4. **`?`** propagates as §5.14 specifies.
5. **There are no exceptions**: `throw`, `try` and `catch` are reserved words with no meaning.

### 13.3 What panics

1. **The faults the language raises**, each with a fixed message:

   | Fault | Raised by | Message |
   | --- | --- | --- |
   | bounds violation | indexing an array, a slice or a `str` out of range; a `slice` out of range | `index {i} out of range for length {n}` |
   | division by zero | `/` or `%` by zero (§14.3) | `division by zero` |
   | arithmetic overflow | overflow, with overflow checks on (§14.1) | `arithmetic overflow` |
   | invalid unwrap | `.value()` on `.none` or `.error`; a null pointer converted to a reference | `called value() on an empty value`, `null pointer converted to a reference` |
   | invalid discriminant | an enum whose tag names no variant (§14.5) | `invalid enum discriminant {d}` |
   | failed assertion | `core::assert` | `assertion failed`, or the given message |
   | allocation failure | an allocation that cannot be satisfied, in `std` | `allocation of {size} bytes failed` |

2. **`core::panic(message: str) -> !`** raises a panic with a message. **`core::panic(format: str, arguments: [core::format_argument]) -> !`** formats it first (§16.3): `core::panic("entity {} lost its transform", [{id}])`.
3. **`core::assert(condition: bool)`** and **`core::assert(condition: bool, message: str)`** panic when the condition is false.
4. **A stack overflow is not a panic**: it terminates the process (§14.9).

### 13.4 What a panic does

1. **It formats its message** into a buffer of 512 bytes per thread; a longer message is cut and ends with `...`. Raising a panic allocates nothing, so an allocation failure can be reported.
2. **It writes `panic at FILE:LINE:COLUMN: MESSAGE`** and a line feed to standard error, through the C runtime header the compiler embeds (§19.7), with the location of §8.8.
3. **It terminates the process** as C's `abort()` does. Nothing is destroyed, and no code of the program runs after the report.
4. This holds on every thread, and in a function called from C.

Recovery from a panic is not in the core (Part II).

---

## 14. Defined behaviour

**Every operation has the same behaviour on every supported target and with every supported C compiler**, except those listed in §14.9, which are defined but depend on the target, and the unchecked operations of §14.8. C11 lists nearly two hundred undefined behaviours (Annex J.2); §19 specifies how the C backend keeps every one of them out of the code it emits.

### 14.1 Integer overflow

| Operation | Overflow checks on (the `debug` default) | Overflow checks off (the `release` default) |
| --- | --- | --- |
| `a + b`, `a - b`, `a * b`, `-a` | panics | wraps modulo 2<sup>N</sup> |
| `a << n`, `a >> n` with `n` at least the width N | panics | `n` is taken modulo N |
| `a / b`, `a % b` with `b == 0` | panics | panics |
| `MIN / -1`, `MIN % -1` | panics | gives `MIN`, and `0` |

1. **N is the type's width**: 8 to 64, or the target's pointer width for `intsz` and `uintsz`.
2. **The switch is per profile**: `overflow_checks` (§18.3).
3. **Overflow is never undefined**: it is a choice between two defined outcomes.
4. **Code that means to wrap says so**: every integer type has `wrapping_add`, `wrapping_sub`, `wrapping_mul`, `wrapping_neg`, `wrapping_shl` and `wrapping_shr`, which never panic, and `checked_add`, `checked_sub`, `checked_mul`, `checked_div` and `checked_rem`, which return `.none` instead of overflowing or dividing by zero.
5. **In a constant expression**, overflow and division by zero are compile-time errors in every profile.

Release builds wrap because an overflow in a shipped program usually produces a wrong value, not a crash; debug builds panic so that the bug is found where it is cheapest to fix. Rust makes the same split.

### 14.2 Shifts

`>>` is arithmetic on signed types and logical on unsigned ones. `<<` shifts bits, negative values included; only the count is checked. The count is read as unsigned, so a negative count is at least the width.

### 14.3 Division

Division or remainder by zero always panics, in every profile: processors disagree on it (x86-64 traps, AArch64 returns 0, RISC-V returns all ones). `MIN / -1` is an overflow (§14.1). `%` takes the sign of its left operand. A division by a constant other than `0` and `-1` needs no check.

### 14.4 Conversions and pointers

1. **`as` between numbers**: widening sign-extends from a signed type and zero-extends from an unsigned one; narrowing keeps the low bits; signed and unsigned of one width reinterpret the bits; floating point to integer rounds toward zero and saturates, with NaN giving 0; integer to floating point rounds to nearest, ties to even; `float64` to `float32` rounds to nearest, out of range gives an infinity.
2. **Pointer arithmetic is address arithmetic**: `p + n` moves by `n * core::size_of<T>()` bytes, wrapping; `p - q` is the difference of the addresses divided by the size, as an `intsz`; comparisons compare addresses. All are defined for any pair of pointers, including pointers into unrelated objects.
3. **Computing or converting a pointer is always defined**; using one is unchecked (§14.8).

### 14.5 Values only unchecked code can make invalid

1. **A `bool` byte other than 0 or 1** tests as `true`, and `==` compares the bytes. A `bool` received from C is normalized.
2. **A `char` above `10FFFF` or a surrogate** is handled as the number it is; only `char`'s own functions can give wrong answers for it.
3. **An enum tag that names no variant** reaches a case the compiler adds to every `match`, which panics.
4. **A null reference** can only come from unchecked code.
5. **Padding bytes hold unspecified values.**
6. **Reading a union field other than the one last written** reinterprets the bytes, as C11 §6.5.2.3 allows.

### 14.6 Floating point

1. **`float32` and `float64` are IEEE 754 binary32 and binary64.** `+`, `-`, `*`, `/` and square root are correctly rounded, to nearest, ties to even. The rounding mode is never changed.
2. **No contraction**: `a * b + c` rounds twice. A fused operation is written `core::fused_multiply_add(a, b, c)`.
3. **No reassociation**, and no other transformation that changes results. Subnormal numbers are kept.
4. **Comparisons follow IEEE 754**: every comparison with NaN is false except `!=`, and `-0.0 == 0.0`.
5. **The bits of a NaN's payload are unspecified**, the one part that may differ between targets. Formatting prints every NaN as `NaN`.
6. **A target that cannot meet these rules**, such as 32-bit x86 with the x87 unit, is not supported.

### 14.7 Evaluation order and termination

Evaluation is left to right everywhere (§5.1): `a[i()] = f()` calls `i` before `f`. **A loop runs until it ends**, however long; no loop or recursion is assumed to terminate, whether or not it has side effects.

### 14.8 Unchecked operations

This is the complete list. Misusing one is **undefined behaviour**.

1. Dereferencing a raw pointer that does not point to a live object of its type: null, dangling, out of bounds or misaligned.
2. Reading memory that was never written, through a raw pointer.
3. Writing through a pointer into read-only data, such as a string literal, after converting `*T` to `*mut T`.
4. Calling an `extern` function whose declaration does not match its C definition, or breaking its C contract, including an `extern` function declared `-> !` that returns.
5. A data race: two threads accessing one location, at least one writing, without synchronization.
6. Breaking a precondition of a raw-memory primitive: overlapping ranges given to `core::ptr::copy_nonoverlapping`; destroying one object twice; freeing memory twice; building a slice or a `str` from a pointer and length that do not describe valid memory, or from bytes that are not UTF-8.
7. Using a reference, a slice, or a value holding them, after what it designates has been destroyed, moved or reallocated, in the cases §11.7 cannot prove.
8. Calling a function value converted from a raw pointer (§17.6) that does not point to a function with exactly its C signature.

Items 1 to 6 and 8 need a raw pointer, an `extern` declaration or a second thread: searching for `*T`, `*mut T` and `extern` finds every place an audit must look. Item 7 is where references stay at C++'s level.

### 14.9 Defined, but different between targets

| Difference | Why it stays |
| --- | --- |
| the size of pointers, and of types holding them | 4 bytes on 32-bit targets, 8 elsewhere; every target aligns `int64` and `float64` to 8, so nothing else in a layout differs |
| where `intsz` and `uintsz` overflow | at their width |
| the bits of NaN payloads | §14.6, rule 5 |
| the last bits of C library mathematics (`sin`, `exp`, `pow`) | C libraries round differently; `std`'s mathematics may move to Atlas77 one function at a time |
| how deep calls can nest | the platform sets the stack size; exceeding it terminates the process |
| when allocation fails | the memory available |
| the exit status of an aborted process | what C's `abort()` gives on the platform |

Every supported target is little-endian.

### 14.10 C compiler flags

A C compiler flag that would break this chapter's guarantees, such as `-ffast-math`, is refused when given through `--c-arg` or the manifest, with an error naming the guarantee it breaks (§19.2). Waivers, which would accept such flags or remove checks on request, are not in the core.

---

## 15. Attributes

### 15.1 Syntax

```atlas
#[c_name("glfwCreateWindow")]                         // a positional argument
#[compiler(.trivially_copyable = false)]              // named arguments
#![cfg(windows)]                                      // a whole file
```

1. **An attribute** is `#[name]` or `#[name(arguments)]` before a declaration, and `#![cfg(...)]` at the top of a file, at most once; `all(...)` combines predicates.
2. **What may carry one**: items, members, struct fields, enum variants and parameters. Statements, expressions and the parameters of a function type carry none.
3. **Each directive appears at most once** on a declaration.
4. **The directives are a closed set** in the core, named by a single identifier that is never looked up. Any other name is an error; user-defined attributes are not in the core.

### 15.2 Directives

| Directive | Written on | Meaning |
| --- | --- | --- |
| `cfg(predicate)` | items, members, fields, variants; a file with `#!` | the declaration exists only where the predicate holds (§2.6) |
| `c_name("symbol")` | `extern` items, and functions exported to C | the C symbol's name (§17) |
| `intrinsic` | functions and primitive block members in `core` declared with `;` instead of a body, never `extern` ones | the compiler implements the function (§16) |
| `lang("key")` | declarations in `core` | binds the declaration to a lang item (§16.2) |
| `default_variant` | enum variants | the variant `{}` builds (§3.5) |
| `compiler(.trivially_copyable = bool)` | structs, unions, enums | withholds or asserts the property (§11.3) |
| `escapes` | parameters | the function may store the argument beyond the call (§11.8) |
| `align(N)` | structs, unions, fields | raises the alignment to at least `N` (§4.11.2) |

1. **A directive written where the table does not allow it** is an error, and so are arguments that do not fit it.
2. **`lang` and `intrinsic` outside `core`** are errors.
3. **Directives are recognized from their written form**, before types are known. `cfg` is evaluated after parsing and before name lookup.

---

## 16. The `core` library

### 16.1 What `core` is

1. **Anything the compiler refers to by name belongs to `core`**; `std` is what the compiler never mentions. `for` needs the iteration concepts, `?` needs `optional` and `expected`, a bounds check needs the panic path: all are in `core`.
2. **`core` is ordinary Atlas77 source that ships inside the compiler**, part of every compilation, never fetched, never listed as a dependency, and in scope in every library.
3. **`core` allocates nothing.** Its only use of the operating system is the panic path (§13.4), which goes through C's standard library in the runtime header (§19.7). So every program links C's standard library.
4. **`std` re-exports `core`'s public names**: `std::optional<int32>` and `core::optional<int32>` are one type.
5. **This chapter lists what `core` must provide.** `core` may contain more, as library code.

### 16.2 Lang items

A lang item is a declaration of `core` that the compiler refers to, bound by `#[lang("key")]`. The keys are a closed set:

| Key | Declaration | Used for |
| --- | --- | --- |
| `optional`, `expected` | the enums of §13.2 | `?`, `main`, `p as core::optional<&T>`, the iteration protocol |
| `range` | `core::range<T>` | counted loops (§12.4) |
| `iterator`, `iterable`, `consuming_iterable` | §12.1 | `for` |
| `callable`, `mutable_callable`, `consuming_callable` | properties (§10.4) | calling closures |
| `trivially_copyable`, `trivially_destructible`, `holds_no_references` | properties (§11.3) | copies, moves, destruction, constraints |
| `formattable` | §16.3 | printing the error `main` returns |
| `panic` | the function the compiler calls for a fault (§13.3) | inserted checks |

A key bound twice, or one the compiler needs and finds unbound, is an error naming the key.

### 16.3 Concepts, formatting and hashing

```atlas
public concept copyable { fun copy(&this) -> This; }
public concept equatable<R> { operator equal(&this, other: &R) -> bool; }
public concept comparable<R>: core::equatable<R> { operator compare(&this, other: &R) -> int32; }
public concept addable<R, O> { operator add(&this, other: &R) -> O; }      // and one per arithmetic and bitwise operator

public concept hashable { fun hash(&this, state: &mut core::hasher); }
#[lang("formattable")]
public concept formattable { fun format(&this, out: &mut core::formatter); }

public struct formatter {
    sink: *mut uint8;
    write_text: fun(*mut uint8, str);
  public:
    fun new(sink: *mut uint8, write_text: fun(*mut uint8, str)) -> core::formatter { ... }
    fun write(&mut this, text: str) { (this.write_text)(this.sink, text); }
}

public struct format_argument {
    value: *uint8;
    write: fun(*uint8, &mut core::formatter);
  public:
    fun new<T: core::formattable>(value: &T) -> core::format_argument { ... }
    fun format(&this, out: &mut core::formatter) { (this.write)(this.value, out); }
}

public fun format(out: &mut core::formatter, text: str, arguments: [core::format_argument]) { ... }
```

1. **`core::formatter`** writes text to a sink chosen by whoever creates it (a buffer, a string, a file), through a data pointer and a function value, so formatting needs no `dyn`. `std` builds formatters over its strings and streams.
2. **`core::format_argument`** erases one value that satisfies `core::formattable`: it holds the value's address and a thunk instantiated for its type. It refers to the value, so it is derived from it (§11.7.2) and lives only as long as the call it is passed to. Brace construction makes call sites short: `std::print("{} took {} damage", [{name}, {amount}])` builds each element with `format_argument::new`, the value bound by reference.
3. **A format string** writes its text, with each `{}` replaced by the next argument's `format`, and `{{` and `}}` written as single braces. A `{}` with no argument left is written as it is; arguments left over are ignored. Width, precision and other specifications are `std`'s design.
4. **`core` formats its own types**: integers in decimal; floating-point numbers as the shortest decimal that reads back as the same value (`NaN`, `inf`, `-inf` otherwise); `bool` as `true` or `false`; `char` as the character; `str` as its text; pointers as `0x` and the address in hexadecimal.
5. **`core::hasher`** is a struct of a data pointer and a function value that receives bytes, as `formatter` is, so hashing needs no generic requirement. Integers feed their bytes in little-endian order. The hash function itself is `std`'s.
6. **Primitive types satisfy** `copyable`, `equatable<P>` and, where ordered, `comparable<P>` for their own type `P`, the arithmetic concepts, `hashable` and `formattable`, through their primitive blocks and built-in operators (§9.2, rule 6).

### 16.4 Types

| Type | Declaration |
| --- | --- |
| `optional<T>` | `enum optional<T> { #[default_variant] none; some(T); }` |
| `expected<T, E>` | `enum expected<T, E> { ok(T); error(E); }` |
| `range<T>` | a struct of `start` and `end`, built by `range::new(start, end)` (§12.4) |
| `formatter`, `format_argument`, `hasher` | §16.3 |
| `slice_iterator<T>`, `slice_mutable_iterator<T>`, `array_iterator<T, const N: uintsz>` | the iterators of slices and arrays (§12.5) |

1. **`core::optional<T>`** has, among others, `fun is_some(&this) -> bool`, `fun value(this) -> T` (which panics on `.none`), `fun value_or(this, fallback: T) -> T`, `fun ok_or<E>(this, error: E) -> core::expected<T, E>`, and `fun map<U, F: core::consuming_callable<fun(T) -> U>>(this, f: F) -> core::optional<U>`.
2. **`core::expected<T, E>`** has `fun is_ok(&this) -> bool`, `fun value(this) -> T` and `fun error(this) -> E` (which panic on the other variant), `fun value_or(this, fallback: T) -> T`, `map`, and `fun map_error<G, F: core::consuming_callable<fun(E) -> G>>(this, f: F) -> core::expected<T, G>`.
3. **`core::ffi`** names C's types that depend on the target: `c_char`, `c_short`, `c_int`, `c_long`, `c_longlong`, their unsigned forms, and `c_size_t = uintsz`, each an alias chosen per target with `#[cfg]`. Code that passes an `int64` where a `core::ffi::c_long` is expected compiles on 64-bit Linux and fails on Windows, where `c_long` is `int32`: the portability problem shows on the target where it exists.

### 16.5 Functions

| Function | Does |
| --- | --- |
| `panic(message: str) -> !`, `panic(format: str, arguments: [format_argument]) -> !` | §13.3 |
| `assert(condition: bool)`, `assert(condition: bool, message: str)` | §13.3 |
| `size_of<T>() -> uintsz`, `align_of<T>() -> uintsz` | the size and alignment of a type, as constant expressions; intrinsics |
| `construct_at<T>(p: *mut T, value: T)` | moves a value into raw memory without destroying what was there; unchecked |
| `destroy_at<T>(p: *mut T)` | destroys the value at `p` without freeing its memory; unchecked |
| `ptr::read<T>(p: *T) -> T` | copies a value's bytes out, leaving the original; unchecked |
| `ptr::copy<T>(source: *T, destination: *mut T, count: uintsz)` | copies `count` values' bytes; the ranges may overlap |
| `ptr::copy_nonoverlapping<T>(source: *T, destination: *mut T, count: uintsz)` | the same for ranges that must not overlap; unchecked |
| `slice::from_raw_parts<T>(p: *T, length: uintsz) -> [T]`, and `from_raw_parts_mut` | builds a slice; unchecked |
| `str::from_utf8(bytes: [uint8]) -> optional<str>`, and `from_utf8_unchecked` | static members of `primitive str`: a checked view of bytes as text; the second is unchecked |
| `mem::forget<T>(value: T)` | ends a lifetime without destroying the value |
| `mem::swap<T>(a: &mut T, b: &mut T)`, `mem::replace<T>(place: &mut T, value: T) -> T`, `mem::take<T>(place: &mut T) -> T` | exchange values in places; `take` leaves `{}` behind, checked at instantiation |
| `fused_multiply_add(a, b, c)` for `float32` and `float64` | `a * b + c` with one rounding |
| `char::from_code_point(value: uint32) -> optional<char>` | `.none` for surrogates and values above `10FFFF` |
| `iter::map`, `iter::filter`, `iter::for_each` and the other adapters | §12.5 |

The members of primitive types (`len`, `slice`, `iter`, `wrapping_add`, `checked_add`, `minimum`, `maximum`, `hash`, `format`, `copy`, `bytes`, `chars` and others) are declared in `core`'s primitive blocks (§3.14).

---

## 17. Foreign functions

### 17.1 Declaring C items

1. **An `extern` item is defined by C** and declared with §3.12's syntax. The name used in Atlas77 is the item's own; the C symbol is that name, or `#[c_name("...")]`.
2. **Nothing checks a declaration against its C definition.** A mismatch is unchecked (§14.8, item 4).
3. **An opaque C type** is declared as an `extern struct` with no fields and used only behind pointers. Its Atlas77 size is not C's, so it must not be used by value.

### 17.2 Types at the boundary

The parameter and result types of `extern` and exported functions, and the types of `extern` globals, must be among these; any other is an error:

| Atlas77 | C | Notes |
| --- | --- | --- |
| `int8` to `int64`, `uint8` to `uint64` | `int8_t` to `uint64_t` | |
| `intsz`, `uintsz` | `intptr_t`, `uintptr_t` | `core::ffi::c_size_t` is `uintsz` |
| `float32`, `float64` | `float`, `double` | |
| `bool` | `uint8_t` holding 0 or 1 | normalized when received from C |
| `char` | `uint32_t` | |
| `unit`, as a result | `void` | |
| `!`, as a result | a function that does not return | one that returns is unchecked |
| `*T`, `*mut T` | `const T *`, `T *` | |
| `&T`, `&mut T` | `const T *`, `T *`, never null | a null received from C is unchecked |
| a function type | a function pointer with the corresponding C signature, never null | its own types must be in this table |
| `core::optional<&T>`, `core::optional<F>` for a function type `F` | a pointer that may be null | null is `.none` (§4.11.3) |
| `*uint8`, as the result of an `extern` function | any C function pointer type, converted | §17.6 |
| an `extern` struct or union, or one whose fields are all of these types | the C struct or union with the same fields in order | §4.11 |
| an enum with `: T` | `T`, or `struct { T tag; union { ... } payload; }` | §4.11.3 |

Not allowed: `str` and slices (two words, no C equivalent), arrays by value, enums without `: T`, types with an empty field, closures that capture (a captureless closure converts to a function type), and generic parameters. C's target-dependent types are named in `core::ffi` (§16.4).

### 17.3 Strings

A `str` is not a C string: it has a length and no terminator. A string literal has type `*uint8` where that type is expected, pointing to its bytes and a NUL, so `printf("total: %d\n", total)` needs nothing more. Any other text goes to C through `std`, which copies it with a terminator; text from C comes back through `str::from_utf8`.

### 17.4 Calling C

1. **A call to an `extern` function** passes its arguments as C passes the corresponding types, with the C compiler's default calling convention.
2. **Arguments that match C's `...`** follow C's default promotions: integers narrower than 32 bits and `bool` as `int32`, `float32` as `float64`. Only integers, floating-point numbers, `bool`, `char` and pointers may be passed there.
3. **An `extern` function is treated as storing every reference it receives** (§11.8).
4. **`extern` globals** are C variables, with no synchronization.

### 17.5 Calling Atlas77 from C

```atlas
#[c_name("game_update")]
public fun update(world: *mut app::world, delta: float32) { ... }    // callable from C as `game_update`
```

1. **A function with `#[c_name]` that is not `extern` is exported** under that symbol. It must not be generic, and its signature must use §17.2's types.
2. **A function value passed to C** becomes a C function pointer.
3. **A panic in a function called from C** reports and aborts as anywhere else (§13.4).

### 17.6 Functions loaded at run time

```atlas
type gl_buffer_storage = fun(uint32, intsz, *uint8, uint32);

#[c_name("glfwGetProcAddress")]
extern fun get_proc_address(name: *uint8) -> *uint8;

let buffer_storage = get_proc_address("glBufferStorage") as core::optional<gl_buffer_storage>;
```

1. **A C function that returns a function pointer** whose type Atlas77 does not spell, such as GLFW's `GLFWglproc`, Windows' `PROC` or Vulkan's `PFN_vkVoidFunction`, is declared with the result `*uint8`; the backend converts the pointer (§19.5).
2. **`p as F`**, for a function type `F`, gives a function value at that address and panics on null; `p as core::optional<F>` gives `.none` on null (§5.7.1). Calling it is unchecked when the address is not a function with exactly `F`'s C signature (§14.8, item 8).
3. **`F`'s C signature** follows §17.2, called with the C compiler's default calling convention. On every target of §18.4 that is the convention of OpenGL's `APIENTRY` and Vulkan's `VKAPI_CALL`.
4. **A function value converts to `*uint8`** with `as`, for C APIs that store one as a plain pointer.

---

## 18. Projects and builds

### 18.1 Manifests

```toml
[package]
name = "game"                                   # the library's name: an identifier

[dependencies]
std            = { path = "../std" }            # a clone of atlas77-lang/std
linear_algebra = { path = "../linear_algebra" }

[profile.release]
overflow_checks = false

[c]
compiler = "tinycc"                             # the default C compiler (§18.6)
headers = ["raylib.h"]
include_dirs = ["vendor/include"]
sources = ["vendor/src"]
lib_dirs = ["vendor/lib"]
libs = ["raylib"]

[c.windows]
libs = ["winmm", "gdi32"]
```

1. **A project** is a directory holding `atlas.toml` and `src/`. It builds one library, and an executable when it has `src/main.atlas`.
2. **The compiler finds a project** from any of its files through the nearest `atlas.toml` above it. Paths in the manifest are relative to its directory.
3. **`[package]`** has one key, `name`. **A dependency is listed under its own name**; a key that differs from the name the project at its path declares is an error.
4. **Unknown keys** are a warning. Every key has one spelling.

### 18.2 Dependencies

1. **A dependency is a project on disk**, given by `path`, relative to the manifest's directory. Fetching dependencies from git is deferred (Part II §B.4).
2. **Dependencies are resolved recursively**; two different directories for one name are an error.
3. **A dependency's `[c]` settings** are merged into the build, dependencies before the projects that use them, so a dependency's headers are included first. Its `compiler` key is ignored: only the root project's counts.
4. **`std` is a dependency like any other**, listed with the path of a clone of its repository. A root project whose sources mention `std` without listing it is an error that suggests the entry.
5. **`core` is always present.** A program none of whose libraries depends on `std` satisfies `cfg(no_std)`.

### 18.3 Profiles

A build uses `debug` (the default) or `release` (`-r`), configured under `[profile.debug]` and `[profile.release]`:

| Key | `debug` default | `release` default |
| --- | --- | --- |
| `overflow_checks` | `true` | `false` |
| `optimize` | `false` | `true` |
| `debug_info` | `true` | `false` |

Only the root project's profiles count, for the whole program. The profile is visible to code through `cfg(debug)` and `cfg(release)`.

### 18.4 Targets

1. **A build is for one target**, named by a target triple with `--target`; the default is the machine the compiler runs on.
2. **Supported targets** are little-endian, with a 32-bit C `int`, IEEE 754 floating point without excess precision, and 32- or 64-bit pointers:

   | Architecture | Operating systems |
   | --- | --- |
   | x86-64 | Windows (`msvc`, `gnu`), Linux (`gnu`) |
   | AArch64 | Linux (`gnu`) |
   | 32-bit ARM with hardware floating point | Linux (`gnu`; a 32-bit Raspberry Pi, for example) |

   Other targets are deferred (Part II §B.4).

3. **The target decides** the `cfg` predicates, the width of `intsz` and `uintsz`, and the aliases of `core::ffi`.
4. **`atlas77 check --target <triple>`** checks a program for another target without building it.

### 18.5 Warnings

Warnings are reported for the root project's code only; warnings inside dependencies, `std` included, are not shown, since their users cannot act on them. Errors always are. Configuring warnings (`[lints]`, `#[allow]`) is not in the core.

### 18.6 The C toolchain and the command line

1. **The compiler emits C** (§19), compiled by TinyCC, which ships inside the compiler and is the default, or by GCC, Clang or MSVC. `-c` or `[c] compiler` chooses one by name (`tinycc`, `gcc`, `clang`, `msvc`) or by the path of an executable whose file name shows its family, such as a cross compiler: `-c /usr/bin/arm-linux-gnueabihf-gcc`. §14's guarantees are made for these four.
2. **`optimize = true`** compiles with the C compiler's usual optimization (`-O2` or `/O2`); TinyCC does not optimize.
3. **`--c-arg <argument>`**, repeatable, and `[c] args` pass arguments to the C compiler, except flags that break §14 (§14.10).
4. **`[c]`** gives the C compiler (`compiler`), the headers to include in order (`headers`), the directories to search (`include_dirs`, `lib_dirs`), the C sources to compile (`sources`: files, or directories whose `.c` files below them all count), the libraries to link (`libs`) and extra arguments (`args`).
5. **Per-target tables** `[c.<name>]`, named by an operating-system, family or C-environment predicate of §2.6 (`[c.windows]`, `[c.unix]`, `[c.msvc]`), apply when the build's target satisfies the predicate. Their lists are appended to `[c]`'s; their `compiler` replaces it.
6. **The compiler checks its C configuration first**, by compiling a file that only includes the configured headers, so a missing header is reported as such.

| Command | Does |
| --- | --- |
| `atlas77 new <path>` | creates a project: `atlas.toml` and `src/main.atlas` |
| `atlas77 build [path]` | builds the project containing `path`, or a one-file program |
| `atlas77 run [path] [-- arguments]` | builds it, then runs the executable with the arguments |
| `atlas77 check [path]` | checks it without generating code or running a C compiler |
| `atlas77 dump <stage> <path>` | prints an intermediate form for compiler development: `tokens`, `ast`, `hir`, `thir`, `mir`, `c` |

`build`, `run` and `check` take `-r`, `--target`, `-c` and `--c-arg`; `build` and `run` also take `-o <directory>`, by default the project's `build/`. A path defaults to the current directory. The exit status is 0 on success, 1 when the program has errors, and 2 when the command line is wrong.

---

## 19. Requirements on the C backend

This chapter binds an implementation that compiles Atlas77 to C. It specifies what the generated C must and must not contain so that a C compiler produces exactly the behaviour of the earlier chapters.

### 19.1 The vocabulary of generated C

C optimizers delete code on the assumption that no undefined behaviour occurs. The generated C therefore uses a fixed vocabulary in which none can occur outside the unchecked operations of §14.8:

| C hazard | C11 (N1570) | The generated C |
| --- | --- | --- |
| signed overflow | §6.5p5 | arithmetic on the unsigned type of the same width, converted back without implementation-defined behaviour |
| integer promotion (`uint16 * uint16` becomes `int * int`) | §6.3.1.1p2 | operands of 8 and 16 bits widened to `uint32_t`, the result truncated |
| a shift count negative or not less than the width; a left shift of a negative value | §6.5.7p3, p4 | unsigned shifts, the count masked or checked |
| a right shift of a negative value | §6.5.7p5 | an unsigned shift with the sign filled in explicitly |
| division by zero, `MIN / -1` | §6.5.5p5, p6 | checked before every division by a non-constant |
| an out-of-range conversion to a signed type | §6.3.1.3p3 | an explicit conversion |
| an out-of-range floating-point to integer conversion | §6.3.1.4p1 | checks for NaN and range |
| loops without side effects assumed to terminate | §6.8.5p6 | loops as labels and `goto`, never `while`, `for` or `do` |
| type-based aliasing | §6.5p7 | compiled with aliasing analysis off (§19.2) |
| pointer arithmetic outside an array; comparing unrelated pointers | §6.5.6p8, p9; §6.5.8p5 | computed on `uintptr_t` |
| calling a function through a pointer of another type | §6.3.2.3p8 | never: every thunk has its exact type; a function value converted from a raw pointer is unchecked (§14.8, item 8) |
| names C reserves, its keywords, its library's macros | §7.1.3p2 | every generated name is prefixed (§19.4) |
| a struct with no members, an array of length zero | §6.7.2.1p8; §6.7.6.2p1 | empty fields omitted; an empty value alone gets one `uint8_t` member |
| `memcpy`, `memmove`, `memset` with a null pointer and a length of zero | §7.24.1p2 | skipped when the length is zero |
| copies between overlapping objects | §7.24.2.1p2; §6.5.16.1p3 | `memcpy` only between distinct objects; `core::ptr::copy` uses `memmove` |
| writing to an object declared `const` | §6.7.3p6 | nothing is declared `const` except string literals and read-only tables |
| `restrict` violated | §6.7.3.1 | `restrict` is never written |
| reaching `__builtin_unreachable()` or `__assume(0)` | compiler documentation | never written; code proven unreachable calls the panic path |
| a `_Bool` holding a value other than 0 or 1 | §6.2.6.1 | `bool` is `uint8_t` |
| the signedness of plain `char` | §6.2.5p15 | plain `char` holds no data; text is `uint8_t` |
| the integer type behind a C `enum` | §6.7.2.2p4 | enums are stored as their tag type |
| bit-field layout | §6.7.2.1p11 | bit-fields are never written |
| a `_Noreturn` function that returns | §6.7.4p8 | only functions returning `!` whose bodies are checked never to return are marked |
| data races | §5.1.2.4p25 | unchecked (§14.8) |

Arithmetic is written as calls to `static inline` helper functions of the runtime header, as Zig's C backend does with `zig.h`. With overflow checks on, the helpers use `__builtin_add_overflow` and its family on GCC and Clang, and portable C elsewhere.

### 19.2 The C compiler's configuration

1. **Required flags**, written after every flag the user gives:

   | Compiler | Flags |
   | --- | --- |
   | GCC, Clang | `-fno-strict-aliasing -fno-delete-null-pointer-checks -ffp-contract=off -fstack-clash-protection` |
   | MSVC | `/fp:precise`, and `#pragma fp_contract(off)` in the runtime header |
   | TinyCC | none, to be confirmed by §19.8's tests |

2. **The runtime header checks the environment** and refuses to compile when `CHAR_BIT` is not 8, `int` is not 32 bits, `FLT_EVAL_METHOD` is not 0, the floating-point formats are not binary32 and binary64, or pointers do not have the target's size. It uses arrays of negative size for these checks, which older compilers accept.
3. **Flags that break §14**, such as `-ffast-math`, `-Ofast`, `-ffinite-math-only`, `-funsafe-math-optimizations`, `-ffp-contract=fast` or `=on`, `-fstrict-aliasing`, `-fdelete-null-pointer-checks` and `/fp:fast`, are refused (§14.10).

### 19.3 Types in C

| Atlas77 | C |
| --- | --- |
| `int8` to `uint64` | `int8_t` to `uint64_t` |
| `intsz`, `uintsz` | `intptr_t`, `uintptr_t` |
| `float32`, `float64` | `float`, `double` |
| `bool` | `uint8_t` |
| `char` | `uint32_t` |
| a struct, a variant's payload | a C struct with the fields in order, empty fields omitted |
| a union | a C union |
| an enum with `: T` | `T`, or `struct { T tag; union { ... } payload; }` |
| an enum without `: T` | any layout §4.11.3 allows; one with the null niche is its payload's pointer |
| a pointer, a reference, a function value | a C pointer |
| a slice, `str` | a struct of a pointer and a `uintptr_t` |
| a closure | a C struct of its captures |
| `#[align(N)]` | `_Alignas(N)` on the field, or on the first member of the struct or union; on a compiler without `_Alignas`, `__attribute__((aligned(N)))` or `__declspec(align(N))`. Which one each compiler gets is decided by §19.8's tests |

### 19.4 Names

1. **Every generated name is unique and prefixed.** Items carry their library and namespaces through an injective encoding with segments prefixed by their lengths, as in the Itanium C++ ABI: `std::vector::push` becomes `at_3std6vector4push`. Instantiations encode their arguments the same way. Identifiers outside ASCII are encoded as Rust's v0 mangling does (RFC 2603). Locals are prefixed `l_`. No generated name begins with `_`.
2. **`extern` items and functions with `#[c_name]`** keep their exact C names, and the root project's `main` is C's `main`.
3. **Two declarations that claim one C symbol** are an error, rather than a C or linker error.

### 19.5 Functions

1. **`extern` functions are declared by the C headers the build includes**, and called as they declare them.
2. **A function returning `!`** is marked as not returning only when its body is checked never to return.
3. **A pack is expanded** into one C parameter or argument per element, in each instantiation.
4. **Function pointers received as `*uint8`** (§17.6), and `*uint8` values converted to a function type, go through a C cast between object and function pointers. C11 leaves that cast to the implementation (Annex J.5.7); every compiler of §18.6 supports it.

### 19.6 Closures

A closure is a C struct of its captures, and each of its call forms is a C function taking a pointer to that struct (or the struct itself, for the consuming form) followed by the closure's parameters. A captureless closure converted to a function type is a C function with the closure's parameters only.

### 19.7 The runtime header and panics

1. **The runtime header** (`atlas77_runtime.h`) ships inside the compiler. It holds the arithmetic helpers, the environment checks, and the panic path.
2. **The panic path** writes `panic at FILE:LINE:COLUMN: MESSAGE` and a line feed to standard error with C's standard I/O, then calls `abort()` (§13.4). The 512-byte message buffer is thread-local (`_Thread_local`, or `__declspec(thread)` with MSVC).

### 19.8 Verification

Note: the contract is meant to be checked mechanically. A conformance corpus is compiled with TinyCC, GCC at `-O0` and `-O2`, Clang at `-O2` and MSVC at `/O2`, run on x86-64, AArch64 and 32-bit ARM, and every output compared byte for byte, apart from programs that print the size of pointer-holding types. The same C is compiled with `-fsanitize=undefined` and `-fsanitize=address`, where any report from a program without unchecked operations is a backend bug. The generated C is searched for anything outside §19.1's vocabulary: `while (`, `for (`, `restrict`, `__builtin_unreachable`, `_Bool`, and arithmetic operators on signed operands outside the helpers.

### 19.9 Source locations for debuggers

1. **The generated C maps back to Atlas77 source** with `#line` directives (C11 §6.10.4): every statement carries the file and line it comes from, so a C debugger steps through Atlas77 source and the C compiler's own messages name Atlas77 lines.
2. **Code with no line of its own**, such as the destructor calls at the end of a scope, carries the line of what caused it: the closing brace of the scope, or the `return`, `break` or `?` that leaves it.
3. **Locals keep their names** behind the `l_` prefix (§19.4), so a debugger shows `l_count` for `count`.
4. **With `debug_info`** (§18.3), the C compiler is given its debug-information flag: `-g` for GCC, Clang and TinyCC, `/Zi` for MSVC.

---

# Part II. Outside the core

"Dropped" means the feature does not come back without a new argument that answers the reason given. "Deferred" means it may come back when someone needs it, through a proposal that states the need. Every feature of the earlier V2 work that Part I does not specify is deferred unless §A lists it. Each entry describes the feature itself, so that this part can be read without the earlier documents (§C).

## A. Dropped

### A.1 `extend` blocks

**What it was.** A block that added members to a type outside its body, possibly from another library (`extend geo::vec2 { fun length(&this) -> float32 { ... } }`); that declared a type's conformance to a concept (`extend geo::point with core::hashable {}`); and that applied to every type matching a pattern (`extend<T> std::vector<*mut T> { ... }`).

**Why.** C++ does without it. Each form raises questions of its own (which library may write a block, what happens when two libraries add the same member) that need a design. It returns only through a proposal from someone who needs it.

**Instead.** Members are declared in the type's body. A destructor is `fun destroy(&mut this)` there (§11.6), and the members of primitive types are declared in `core`'s primitive blocks (§3.14).

### A.2 Synthesis

**What it was.** An empty conformance block, `extend T with C {}`, for one of a closed set of `core` concepts, made the compiler write the members field by field: the default value, `copy`, `==`, ordering, hashing and printing.

**Why.** It depended on `extend`, and a list built into the compiler cannot grow. It returns only with a compile-time metaprogramming design in which a synthesizer can be written as library code. A `derive`-style attribute list is not the intended form.

**Instead.** These members are written by hand.

### A.3 Generic specialization

**What it was.** A second declaration of a generic type, function or member for particular arguments, or patterns of arguments, used in place of the general one for those arguments: `fun describe<bool>(value: &bool)`, `struct vector<bool, A> { ... }`. Among several matching declarations, the most specific was chosen, by C++'s partial ordering.

**Why.** A generic's meaning then depends on declarations far from it, and choosing the most specific pattern is an intricate rule.

**Instead.** A function with a name of its own for the particular case (§8.3).

### A.4 Concept default members, `sealed` concepts, explicit conformance

**What it was.** Concept members with a body, which conforming types received unless they defined their own; `sealed` concepts, satisfied only by a declared conformance; and the declaration of a conformance, `extend T with C`.

**Why.** All three need a declaration that a type conforms to a concept. Concepts are duck-typed (§9): satisfying one is having its members.

**Instead.** `const_assert(T: C)` checks a conformance on purpose (§3.9). Behaviour shared by every type of a concept is a generic free function, as the iterator adapters of `core::iter` are (§12.5).

### A.5 Associated types bound per conformance

**What it was.** Types that a concept declared and that each conformance block bound (`type iterator_t = vector_iter<T>;` inside `extend vector<T> with iterable<&T>`), so that one type could bind a name differently for each concept.

**Why.** Without conformance blocks a binding has nowhere to live.

**Instead.** Concept parameters deduced from member signatures (§9.3.1), and type requirements on a type's own member aliases, fixed from outside with bindings `C<.name = U>` (§9.3.2).

### A.6 Coherence rules

**What it was.** Rules on which library could declare which conformance (only the library of the type or of the concept), so that two libraries could not give one type conflicting conformances.

**Why.** Without conformance declarations there is nothing to keep coherent. Name collisions between duck-typed concepts are handled by §9.3.3.

### A.7 Extension members

**What it was.** Methods added to another library's type, found by method calls in the libraries that could see them, with lookup levels, a warning when the type's own member shadowed one, and qualified calls `value.library::method()` to choose between two libraries' members.

**Why.** A free function does the same through ordinary lookup.

### A.8 Immovable types and relocation fix-ups

**What it was.** Types marked as never movable (a mutex, an object registered elsewhere by its address); types with a fix-up method that the compiler called after every move, to repair pointers into the value itself; and the property `trivially_relocatable`, with `core::ptr::relocate` to move one value by hand.

**Why.** They turn every move into a possible call or error, and require construction in place to be part of the language. A value that needs a fixed address lives in a heap allocation.

**Instead.** A move copies bytes and runs no code (§11.2).

### A.9 `<-` and guaranteed construction in place

**What it was.** `place <- value`, which built a value in storage that held none with a guarantee that nothing was moved, and the rule that a function returning an immovable type built its result in the caller's destination.

**Why.** Only immovable types needed the guarantee.

**Instead.** `core::construct_at` fills raw memory (§11.6.4), and construction in place stays an optimization (§11.9). The token `<-` is reserved.

### A.10 `#[panics]`

**What it was.** An attribute declaring which panics a function may raise (`#[panics(never)]`, `#[panics(a, b)]`, `#[panics]`), checked against a set the compiler inferred over every call in the program.

**Why.** The inference runs over the whole program, and nothing in the core needs a proof that a function cannot panic.

### A.11 Exceptions

**What it was.** `throws` clauses, `throw`, and `try`/`catch`.

**Why.** Errors are values (§13.2), propagated by `?` at points the reader can see; exceptions would be a second, invisible channel. `throw`, `try` and `catch` stay reserved words.

### A.12 Backends other than C

**What it was.** QBE as the only, the main or a second backend, with Cranelift as a fallback.

**Why.** QBE targets amd64, arm64 and riscv64 only, so it cannot reach 32-bit ARM, a supported target. One backend, C, reaches every target through the C compilers of §18.6.

### A.13 v1's built-in constraint names

**What it was.** Constraint names such as `std::trivially_copyable`, which v1's compiler recognized by their spelling.

**Instead.** `core` concepts (§16.3) and compiler-computed properties declared in `core` (§11.3).

## B. Deferred

### B.1 Types, patterns and syntax

| Feature | Note |
| --- | --- |
| Standalone tuple types `(A, B)`, elements `t.0`, and expanding a tuple into arguments | Unnamed structs with numbered fields; easy to add later. Variant payloads are already positional. |
| Variants with named fields, `rect { width: float32; height: float32; }` | Positional payloads cover the core; named fields return if they prove needed. |
| Nested patterns, struct and tuple patterns, range patterns (`0..10 =>`), guards (`p if condition =>`), destructuring `let` and `for` | Patterns are one level deep in the core (§7). |
| Range syntax `a..b`, `a..=b`, open ranges `a..`, `..b`, and slicing with them | `core::range::new(a, b)` and `.slice(start, end)` meanwhile (§12.4). |
| Ranges of `char` | Integer ranges only in the core. |
| Full variadic generics: expansion patterns such as `transform(x)...`, loops over a pack's elements at compile time, the length of a pack, constraints on packs | The core has the minimal packs of §9.8. |
| Enum and struct values as const generic arguments | Integer, `bool` and `char` values only in the core (§9.7). |
| Expressions over const parameters in types: `[T; N + 1]`, `ring<T, N * 2>` | Const parameters appear bare in types (§9.7). They return with compile-time evaluation (§B.3), which would compute such types at instantiation and compare them by value. |
| Default generic arguments, `struct vector<T, A = heap>` | Syntax sugar the compiler can add later without breaking code. |
| Anonymous generic parameters `x: auto C`, and `where` clauses that list constraints after the signature | Constraints are written in the parameter list meanwhile. |
| Generic requirements in concepts, and required constants | `core::hasher` and `core::formatter` avoid the need (§16.3). |
| Atomic types `__atomic T` and `core::atomic` operations with C11 memory orders | No threads in the core; C atomics through `extern` meanwhile. |
| A dedicated declaration for opaque C types, and calling conventions other than C's default | `extern struct name {}` behind pointers meanwhile. |
| A marker such as `unsafe` on unchecked operations | The unchecked operations are found by searching for raw pointers and `extern` (§14.8). |

### B.2 Dispatch, conversions and generics

| Feature | Note |
| --- | --- |
| `dyn C`: a value of any type satisfying `C`, held behind a pointer with a table of its members; conversions between `dyn` forms, `downcast`, `type_id` | Closed sets use enums, open sets a generic parameter, stored callbacks `std::function`. If it returns, it may be a construct of its own rather than built on concepts. |
| Concept-scoped members, such as `type ui::list_model::item = ui::song_row;` in a type's body, used only when checking that concept, as C#'s explicit interface implementation does | Resolves a name collision between two concepts (§9.3.3); a wrapper type serves meanwhile. |
| Overloading by parameter types: members with one parameter count, chosen in four steps (exact non-generic, exact generic, non-generic by conversion, generic by conversion), preferring candidates without packs and literals at their default type, and rejecting members that differ only in reference kind | Arity alone chooses in the core (§8.2). These steps are the starting point if it returns. |
| User conversions with `as`. When they return, a conversion names its target as its result, `operator as(&this) -> kelvin`: one per target type, found by exact target, with no angle brackets, no families of targets and no generic conversions | Named methods meanwhile (§8.6). The earlier form, `operator as<U>`, read as generic specialization (§A.3), and its families of targets, `operator<T: C> as<T>`, were specialization. Implicit user conversions stay out: they change what a call means. |
| `#[escapes]` as part of function types, so that calls through function values warn and concept satisfaction compares it | The attribute binds the callee and warns at direct calls (§11.8). |
| A `?` that user types can support, with conversion of the error at each `?` | `?` works on `optional` and `expected` only (§5.14). |
| Variant constructors as function values, `map_error(load_error::io)` | A closure or a static function meanwhile. |
| Implicitly copyable types: copies the compiler inserts by calling `copy` | Copies are explicit in the core (§11.2). |
| User-declared call operators, making any type callable | Only closures and function values are callable (§10.4). |
| Closure captures initialized in the list (`fun[count = 0]`), default capture modes (`[&]`, `[=]`), generic closures, named local functions | |
| Operators declared for another library's type, such as `2.0 * v` for a `vec2` | Write `v * 2.0`. |
| Checking generic bodies at their declaration against their constraints, with warnings for uses beyond them | Bodies are checked at instantiation (§9.6), as C++, Zig and Odin do. |
| Allocators: an allocator concept, allocator parameters on containers, a program-wide allocator | `std` calls C's `malloc` and `free` directly. A program-wide allocator and default allocator parameters can be added later without breaking callers. |

### B.3 Panics, attributes and diagnostics

| Feature | Note |
| --- | --- |
| Panic recovery: a build mode where a panic unwinds, destroying values, to a boundary function that returns it as an error | A panic aborts in the core (§13.4). A way to recover will be added later. |
| Panic payloads: values attached to a panic and read at the recovery boundary | Only code that recovers reads a payload. |
| `#[caller_location]`: a function's panics report the location of its caller, as for `v[i]` on a container | Panics report their own call or check (§8.8). |
| User-defined attributes `#[name(arguments)]`, and run-time reflection that reads them | The next feature after the core. |
| Compile-time function evaluation | Prerequisite of synthesis and of checked format strings. |
| Diagnostics for references invalidated within a function (mutating a container while iterating it, using a reference after the container may have reallocated), and the attribute promising that a method keeps references valid | Warnings only; they can land without changing any program. |
| Waivers: explicit, reported options that remove a check, or accept a C flag that breaks §14, for one build | No check is yet expensive enough to need removing. |
| Configuring warnings: `[lints]` in the manifest, `#[allow]` on a function | |
| v1's `#[std::nullable]` attribute and the method attributes that went with it | `core::optional<T>` expresses a value that may be absent. |

### B.4 Builds, tooling and the library

| Feature | Note |
| --- | --- |
| `[features]` in the manifest, and `cfg(feature(name))` | Targets and profiles cover `std`'s needs. |
| `#[thread_local]` globals, and threads, mutexes and condition variables in `std` | Library work once the core runs. |
| `atlas77 package`: `extern` declarations generated from C headers | Simple FFI is written by hand. |
| Freestanding targets, and `core` without C's standard library | `core` uses the C library for its panic path (§16.1). |
| Self-hosting: the compiler written in Atlas77 (`self/`), and the rule against Rust crates in the compiler that served it | The Rust compiler is the implementation until the core and `std` are stable. |
| A test runner (`#[test]`, `atlas77 test`), and a conformance corpus for §19.8 | |
| Targets beyond §18.4: macOS, FreeBSD, AArch64 Windows and macOS, Linux with musl, RISC-V 64, wasm32 with WASI | Each adds a column to §19.8's tests. A target returns when there is a use for it and a machine to test it on. |
| Dependencies fetched from git with `version` (a tag) or `commit`, into `build/libs/<name>/`, recorded in `atlas-lock.toml`; the official `std` added implicitly when sources mention it, and `--no-std` to refuse it | Path dependencies meanwhile (§18.2). |
| Features a game engine and framework will need: shared libraries and hot reload, arrays in `extern` structs, one C file per library, a field visitor for serialization, sockets, deterministic mathematics, a monotonic clock and file watching, SIMD types, thread-safety checking, labeled `break`, embedding files at compile time | Each waits until the game or the framework needs it. |

## C. Earlier documents

Before this specification, V2 was described by a draft specification in twenty chapters, eight design documents, a first proposal with its review, a refactor plan for the v1 compiler, an audit of that compiler, a concept system document, and fifteen numbered documents covering the language's philosophy, the compiler's internals (pipeline, intermediate representations, type checking, monomorphization, ownership), backends, the runtime, bootstrapping and a game-driven scope review. They were removed on 2026-10-23.

Part I carries every rule kept from them, adapted to the decisions of this specification, and §A and §B list every feature that was not kept. The compiler-internal designs were not carried over: the V2 compiler is written from zero against this specification.

---

# Appendix A. Grammar

This appendix is the complete grammar of the core, in the notation of §0.4. The fragments in the chapters are excerpts, sometimes simplified; where one differs from this appendix, the appendix decides. A program that this grammar rejects is a syntax error; one that it accepts may still be rejected by the rules of the chapters, which the grammar does not repeat (`!` outside a result type, a binding outside a constraint, a field in an enum).

## A.1 Lexical grammar

Tokens are formed as chapter 1 describes, longest match first. Whitespace and comments separate tokens and are otherwise ignored, except documentation comments (§1.2, rules 4 to 6).

```ebnf
Ident          = IdentStart { IdentContinue } ;          (* not a strict keyword, not '_' alone, §1.4 *)
IdentStart     = '_' | 'a'..'z' | 'A'..'Z' ;
IdentContinue  = IdentStart | '0'..'9' ;

IntegerLiteral = ( Decimal | '0x' Hex | '0o' Octal | '0b' Binary ) [ 'u' ] ;
FloatLiteral   = Decimal '.' Decimal [ Exponent ] [ 'f' ]
               | Decimal Exponent [ 'f' ]
               | Decimal 'f' ;
Decimal        = Digit { [ '_' ] Digit } ;
Hex            = HexDigit { [ '_' ] HexDigit } ;          (* digits in either case *)
Octal          = OctalDigit { [ '_' ] OctalDigit } ;
Binary         = BinaryDigit { [ '_' ] BinaryDigit } ;
Exponent       = ( 'e' | 'E' ) [ '+' | '-' ] Decimal ;

CharLiteral    = "'" ( (* any scalar value but ', \ and a line feed *) | Escape ) "'" ;
StringLiteral  = '"' { (* any scalar value but " and \ *) | Escape } '"' ;
Escape         = '\n' | '\r' | '\t' | '\0' | '\\' | "\'" | '\"'
               | '\x' OctalDigit HexDigit                  (* 00 to 7F *)
               | '\u{' HexDigit [ HexDigit [ HexDigit [ HexDigit [ HexDigit [ HexDigit ] ] ] ] ] '}' ;
```

1. **Prefixes and suffixes are lowercase**: `0X1F`, `1U` and `2F` are errors. The suffix `u` applies to every integer literal, based or not; `f` only to decimal ones.
2. **A literal followed directly by an identifier character** is an error naming the suffix: `12px`, `0xFFg`.
3. **A `.` after a decimal literal belongs to the literal only when a digit follows it**: `1.max(2)` is `1` `.` `max` `(` `2` `)`.

## A.2 Files and attributes

```ebnf
File           = [ FileAttribute ] { Item } ;
FileAttribute  = '#' '!' '[' Ident '(' AttributeArgument ')' ']' ;   (* only cfg, §15.1 *)
Attribute      = '#' '[' Ident [ '(' [ AttributeArgument { ',' AttributeArgument } [ ',' ] ] ')' ] ']' ;
AttributeArgument = Expression | '.' Ident '=' Expression ;
```

A `cfg` predicate is written as an expression: a name (`windows`), or a name applied to arguments (`arch(x86_64)`, `not(p)`, `all(p, q)`). §2.6 lists the predicates; a file has at most one `#![cfg(...)]`, and `all(...)` combines predicates.

## A.3 Items

```ebnf
Item           = { Attribute } [ Visibility ] ItemKind ;
Visibility     = 'public' | 'private' ;
ItemKind       = Function | Struct | Union | Enum | Concept | Constant | Global | TypeAlias
               | Namespace | Import | ConstAssert | PrimitiveBlock
               | 'extern' [ StringLiteral ] ExternItem ;
ExternItem     = Function | Struct | Union | Enum
               | 'const' Ident ':' Type ';'
               | 'global' Ident ':' Type ';' ;

Function       = 'fun' Ident [ GenericParameters ] Parameters [ '->' ResultType ] ( Block | ';' ) ;
Parameters     = '(' [ Parameter { ',' Parameter } [ ',' ] ] ')' ;
Parameter      = { Attribute } ( Receiver | ( Ident | '_' ) ':' ( Type | Ident '...' ) | '...' ) ;
Receiver       = 'this' | '&' 'this' | '&' 'mut' 'this' ;
ResultType     = Type | '_' ':' Constraint ;

GenericParameters = '<' GenericParameter { ',' GenericParameter } [ ',' ] '>' ;
GenericParameter  = Ident [ ':' Constraint { '+' Constraint } ]
                  | 'const' Ident ':' Type
                  | Ident '...' ;
Constraint     = TypePath ;

Struct         = 'struct' Ident [ GenericParameters ] '{' { Member } '}' ;
Union          = 'union' Ident [ GenericParameters ] '{' { Member } '}' ;
Enum           = 'enum' Ident [ GenericParameters ] [ ':' Type ] '{' { Variant } { Member } '}' ;
Variant        = { Attribute } Ident [ '(' Type { ',' Type } [ ',' ] ')' ] [ '=' Expression ] ';' ;

Member         = ( 'public' | 'private' ) ':'
               | { Attribute } ( Field | Function | Operator | Constant | TypeAlias | ConstAssert ) ;
Field          = Ident ':' Type [ '=' Expression ] ';' ;
Operator       = 'operator' [ GenericParameters ] Ident        (* `operator as` is deferred, §8.6 *)
                 Parameters [ '->' ResultType ] ( Block | ';' ) ;

Concept        = 'concept' Ident [ GenericParameters ] [ ':' Constraint { '+' Constraint } ]
                 ( '{' { { Attribute } ( Function | Operator | TypeAlias ) } '}' | ';' ) ;

Constant       = 'const' Ident ':' Type '=' Expression ';' ;
Global         = 'global' Ident ':' Type '=' Expression ';' ;
TypeAlias      = 'type' Ident [ GenericParameters ] [ '=' ( Type | '_' ':' Constraint ) ] ';' ;
Namespace      = 'namespace' Ident { '::' Ident } '{' { Item } '}' ;
Import         = 'import' ImportPath [ 'as' Ident ] ';' ;
ImportPath     = Ident { '::' Ident } ;
ConstAssert    = 'const_assert' '(' Expression [ ',' StringLiteral ] ')' ';' ;
PrimitiveBlock = 'primitive' [ GenericParameters ] Type '{' { Member } '}' ;
```

1. **`global`, `type` and `primitive`** are keywords only where this grammar uses them (§1.5). `public` and `private` before a member are labels, followed by `:`; a member carries no visibility of its own.
2. **An enum's variants come before its members.**
3. **`...` as a parameter** is C's variadic list, last in an `extern` function. `name: Args...` is a pack parameter.
4. **A body of `;`** is allowed by the grammar everywhere and by §3.2.1, rule 3, only in concept requirements, `extern` functions and `#[intrinsic]` functions of `core`.

## A.4 Types and paths

```ebnf
Type           = PrimitiveType | 'This' | TypePath
               | '*' [ 'mut' ] Type | '&' [ 'mut' ] Type
               | '[' [ 'mut' ] Type ']' | '[' Type ';' Expression ']'
               | 'fun' '(' [ FunctionTypeParameter { ',' FunctionTypeParameter } [ ',' ] ] ')' [ '->' Type ]
               | '!' | '_' | '(' Type ')' ;
FunctionTypeParameter = Type | Ident '...' ;                       (* no attributes, §4.7 rule 5 *)
PrimitiveType  = 'bool' | 'char' | 'float32' | 'float64' | 'int8' | 'int16' | 'int32' | 'int64'
               | 'intsz' | 'str' | 'uint8' | 'uint16' | 'uint32' | 'uint64' | 'uintsz' | 'unit' ;

TypePath       = PathStart [ GenericArguments ] { '::' Ident [ GenericArguments ] } ;
PathStart      = Ident | 'This' | PrimitiveType ;            (* 'This' and a primitive type need a following '::' *)
GenericArguments = '<' [ GenericArgument { ',' GenericArgument } [ ',' ] ] '>' ;
GenericArgument  = Type | Expression | '.' Ident '=' Type | Ident '...' ;
```

1. **In a type, `<` always begins generic arguments.** `x as T < y` is therefore an error; write `(x as T) < y`.
2. **A generic argument is read as a type** when it parses as one and is followed by `,` or the closing `>`; otherwise it is read as a constant expression: `ring<T, limit * 2>`. A constant argument containing `>` or `>>` must be parenthesized, `ring<T, (A > B)>`, as in C++.
3. **Closing a generic list splits a token** (§1.3): `>>`, `>=` and `>>=` give up their first `>`.
4. **`_` as a type** appears only inside the arguments of a constraint (§9.3); `& &T` is an error, and so is `&&T`, which is one token.

## A.5 Expressions

```ebnf
Expression     = Closure | Operation ;
Operation      = Unary { BinaryOperator Unary | 'as' Type | 'is' Pattern } ;   (* precedence: §5.4 *)
BinaryOperator = '||' | '&&' | '|' | '^' | '&' | '==' | '!=' | '<' | '<=' | '>' | '>='
               | '<<' | '>>' | '+' | '-' | '*' | '/' | '%' ;
Unary          = { '-' | '!' | '~' | '*' | '&' | 'move' } Postfix ;
Postfix        = Primary { '(' Arguments ')' | '[' Expression ']' | '?'
                         | ( '.' | '->' ) Ident [ [ '::' ] GenericArguments ] } ;
Arguments      = [ Argument { ',' Argument } [ ',' ] ] ;
Argument       = Expression | Ident '...' ;

Primary        = IntegerLiteral | FloatLiteral | CharLiteral | StringLiteral
               | 'true' | 'false' | 'null' | '(' ')' | 'this'
               | ExpressionPath [ BraceInitializer ]
               | BraceInitializer
               | '.' Ident
               | '(' Expression ')'
               | '[' [ Expression { ',' Expression } [ ',' ] ] ']'
               | '[' Expression ';' Expression ']'
               | If | Match
               | 'return' [ Expression ] | 'break' | 'continue'
               | Type ':' Constraint ;                       (* a satisfaction test, in a const_assert condition *)
ExpressionPath = PathStart [ [ '::' ] GenericArguments ] { '::' Ident [ [ '::' ] GenericArguments ] } ;
BraceInitializer = '{' '}'
               | '{' '.' Ident '=' Expression { ',' '.' Ident '=' Expression } [ ',' ] '}'
               | '{' Argument { ',' Argument } [ ',' ] '}' ;

If             = 'if' Expression Block [ 'else' ( Block | If ) ] ;
Match          = 'match' Expression '{' { Arm } '}' ;
Arm            = Pattern { ',' Pattern } '=>' ( Block | Expression ';' ) ;

Closure        = 'fun' [ '[' [ Capture { ',' Capture } [ ',' ] ] ']' ]
                 '(' [ ClosureParameter { ',' ClosureParameter } [ ',' ] ] ')' [ '->' Type ]
                 ( '=>' Expression | Block ) ;
Capture        = [ 'move' | '&' [ 'mut' ] ] ( Ident | 'this' ) ;
ClosureParameter = ( Ident | '_' ) [ ':' Type ] ;
```

1. **Generic arguments in an expression** (§5.5): after a path segment, or after the name in `.name` or `->name`, `<` begins generic arguments when they parse completely and the token after the closing `>` is one of `(`, `::`, `{`, `)`, `]`, `}`, `,`, `;`, or the end of the file. Otherwise `<` is the comparison. So `f(a < b, c > (d))` passes one argument, `a::<b, c>(d)`. `::<` always begins generic arguments.
2. **The brace form is chosen from the tokens after `{`** (§5.8, rule 2): `}`, or `.` followed by an identifier and `=`, give an object literal; anything else gives a call to `new`.
3. **No brace initializer in a condition**: in the condition of `if` and `while`, the scrutinee of `match` and the expression after `in`, a `{` never begins a brace initializer, typed or not, outside parentheses or brackets. `if a == b { return; }` compares `a` and `b`; `if a == (geo::vec2 { .x = 1.0 }) { }` needs the parentheses.
4. **Comparisons do not chain** (§5.4): a second operator of level 6 or 7 directly after one of the same level is an error.
5. **`fun` at the start of an expression** begins a closure; a `=>` body extends as far as an expression can.
6. **`&mut e` is not an expression**: references are formed by binding (§4.5). The parser reports it as such.
7. **A satisfaction test** `T: C<...>` is recognized only in the condition of `const_assert`: a type followed by a single `:`.
8. **Nesting** of expressions, types, patterns and blocks is limited to 256 levels; deeper nesting is an error.

## A.6 Statements and patterns

```ebnf
Block          = '{' { Statement } '}' ;
Statement      = 'let' ( Ident | '_' ) [ ':' Type ] [ '=' Expression ] ';'
               | Constant | ConstAssert
               | 'while' Expression Block
               | 'loop' Block
               | 'for' ( Ident | '_' ) 'in' Expression Block
               | 'delete' Expression ';'
               | Block
               | If | Match
               | Expression [ AssignmentOperator Expression ] ';' ;
AssignmentOperator = '=' | '+=' | '-=' | '*=' | '/=' | '%=' | '&=' | '|=' | '^=' | '<<=' | '>>=' ;

Pattern        = '_'
               | [ '-' ] IntegerLiteral | CharLiteral | StringLiteral | 'true' | 'false'
               | ExpressionPath                               (* two segments or more *)
               | '.' Ident
               | ( '.' Ident | ExpressionPath ) '(' [ Binding { ',' Binding } [ ',' ] ] ')'
               | Ident ;
Binding        = '_' | Ident | '&' 'mut' Ident ;
```

1. **Every expression statement ends with `;`**, the last one of a block included: a branch is written `{ -1; }`, and `{ -1 }` is an error. `if` and `match` written as statements take no `;`, and neither does an arm whose body is a block.
2. **A `;` with no statement** is a warning.
3. **An `if` or `match` at the start of a statement** is the statement form; it cannot be followed by an operator or a postfix operation. Write `let x = match ...;` or wrap it in parentheses.

---

# Appendix B. Porting from v1

For existing Atlas77 source (`std`, and programs written for v1):

1. **Pointer mutability is inverted**: v1's `*T` (writable) is now `*mut T`, and v1's `*const T` is `*T`. Every `extern` parameter that C writes through must be respelled; the compiler cannot detect one that still says `*T`.
2. **Slices likewise**: v1's mutable `[T]` is now `[mut T]`.
3. **`str` is a length-carrying view**, no longer a NUL-terminated `*uint8`. String literals still pass to C unchanged; other text goes through `std`.
4. **Destructors**: `~T() { ... }` becomes `fun destroy(&mut this) { ... }` in the type's body. Fields are destroyed in reverse declaration order (v1 used alphabetical order by accident).
5. **Receivers**: `*const this` becomes `&this`, and `*this` becomes `&mut this`.
6. **`std::move(x)`** becomes `move x`, needed only where the value would be copied. A by-value use of a type with a destructor now moves it, where v1 rejected it.
7. **Operators** are renamed: `equal` stays (`!=` derives from it); `less`, `less_equal`, `greater`, `greater_equal` become one `compare` returning `int32`; `bin_and`, `bin_or`, `bin_xor` become `bitand`, `bitor`, `bitxor`; `and`, `or` and `asref` are removed. Operators take `&this` and their right operand as `&R`.
8. **Binary operators are left-associative**: v1 computed `10 - 3 - 2` as 9.
9. **Overloading is real, by arity**: v1 silently kept the last of two functions with one name; now two with different parameter counts form an overload set, and two with the same count are an error.
10. **Commas between parameters are required.**
11. **Imports of files disappear**: other files of a library are visible without imports, and `std::vector` resolves with none. Namespace wrappers named after the library are removed.
12. **Attributes**: `#[std::trivially_copyable]` and `#[std::non_copyable]` become `#[compiler(.trivially_copyable = true)]` and `= false`; `#[core::intrinsic]` becomes `#[intrinsic]`, on a function declared with `;` and without `extern`; `#[std::copyable]`, `#[std::default]` and `#[std::hashable]` did nothing and are removed. v1 kept only one attribute per declaration; now each counts.
13. **`bool` is a `uint8_t`** and enums are their tag type, no longer C's `_Bool` and `enum`. Integer arithmetic no longer inherits C's undefined behaviour (§14).
14. **No implicit conversion between enums and integers** unless the enum declares `: T`.
15. **`break` and `continue` work**, `for` loops exist, and `if` and `match` are expressions.

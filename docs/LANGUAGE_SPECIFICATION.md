# SKALP Language Specification
*Sankalpana (संकल्पना) - Intent-Driven Hardware Synthesis*

This document specifies the SKALP language **as implemented by the SKALP
compiler**. The compiler is the source of truth: every syntax form described
here is either exercised by the example corpus (`examples/`, `tests/`) or has
been verified to compile with `skalp build`. Constructs that are planned but
not implemented are collected in [Section 21](#21-future--not-implemented)
and are clearly marked; they must not be used in designs.

The formal grammar lives in [GRAMMAR.ebnf](GRAMMAR.ebnf).

## Table of Contents

1. [Introduction](#1-introduction)
2. [Lexical Structure](#2-lexical-structure)
3. [Type System](#3-type-system)
4. [Clock Domains](#4-clock-domains)
5. [Entities](#5-entities)
6. [Implementations, Signals, and Assignment](#6-implementations-signals-and-assignment)
7. [Sequential Logic: on-Blocks](#7-sequential-logic-on-blocks)
8. [Instantiation and Hierarchy](#8-instantiation-and-hierarchy)
9. [Expressions and Operators](#9-expressions-and-operators)
10. [Pattern Matching](#10-pattern-matching)
11. [Loops and Generate Constructs](#11-loops-and-generate-constructs)
12. [Functions and Tuples](#12-functions-and-tuples)
13. [Traits and Generics](#13-traits-and-generics)
14. [Numeric Types and the Standard Library](#14-numeric-types-and-the-standard-library)
15. [The Intent System](#15-the-intent-system)
16. [Attributes](#16-attributes)
17. [Physical Constraints](#17-physical-constraints)
18. [Power Domains](#18-power-domains)
19. [Asynchronous (NCL) Entities](#19-asynchronous-ncl-entities)
20. [Safety and Verification](#20-safety-and-verification)
21. [Future / Not Implemented](#21-future--not-implemented)

Appendix A: [Operator Precedence](#appendix-a-operator-precedence)
Appendix B: [Name Mangling of Flattened Composites](#appendix-b-name-mangling-of-flattened-composites)

## 1. Introduction

SKALP is a strongly-typed hardware description language with a modern type
system (generics, traits, pattern matching, tuples), compile-time clock-domain
tracking, and design-intent annotations that guide synthesis.

### 1.1 Design Goals

- **Safety**: Eliminate entire classes of hardware bugs at compile time
- **Expressiveness**: From high-level algorithms to cycle-accurate descriptions
- **Intent Preservation**: Design decisions are explicit and maintained
- **Composability**: Build complex systems from verified components

### 1.2 One Assignment Operator

SKALP deliberately has **one** assignment operator: `=`. Its hardware
semantics are inferred from context:

| Context | Meaning of `=` |
|---------|----------------|
| Inside an `on(event)` block | Registered (non-blocking) assignment — the target becomes a register |
| At `impl` level (outside `on`) | Continuous (combinational) assignment |
| `let name = expr` | Immutable combinational binding |

There is **no** `<=` assignment and **no** `:=` assignment. `<=` is always
the less-than-or-equal comparison. See
[Section 6.4](#64-the--comparison-pitfall) for the pitfall this implies for
users arriving from Verilog or VHDL.

### 1.3 Notation

- `monospace` for code and keywords
- [brackets] for optional elements in prose grammar sketches
- Complete examples in this document compile with the current compiler
  (they are checked by `tools/doc-check.sh`, which runs
  `tools/doc_snippet_check.py` over the full corpus — repo docs plus the
  published tutorial; the checker itself refuses to run on an empty file
  list and reports how many blocks it actually checked)

## 2. Lexical Structure

### 2.1 Reserved Keywords

The following words are reserved by the lexer and cannot be used as ordinary
identifiers (they *can* still be used as **port names**, which the parser
accepts specially — e.g. `in reset: reset`):

```text
Core:          entity impl signal var const in input out output inout port
               on if else assign let inst mut fn return
Types:         bit bool string nat int logic clock reset type stream
               struct enum union distinct
Literals:      true false
Traits:        trait protocol where self Self
Events:        rise fall active inactive
Control flow:  match for while generate step as
Intent/flow:   intent flow requirement with
Async/NCL:     async await barrier
Modules:       use mod pub
Verification:  assert assume cover expect property sequence always
               eventually until strong weak throughout covergroup
               coverpoint bins ignore_bins illegal_bins cross invariant
               safety liveness bounded formal prove
Safety (ISO 26262): asil safety_req safety_goal safety_entity safety_trait
               fmea fmeda fmeda_library psm lsm hsr dhsr hsi covers ftti
               traces_to implements decomposes verification detection_time
               dc lc interval spfm lfm pmhf failure_mode severity component
               library exclude max_latency power_domain isolation
               diagnostic_coverage
Physical:      constraint physical pins pin_p pin_n io_standard slew pull
               diff_term schmitt floorplan instances boundary keep_together
               preferred_region io_defaults medium none keeper
```

### 2.2 Contextual Keywords

Many words that look like keywords lex as **plain identifiers** and are
recognized by text only in the contexts that need them. This keeps everyday
RTL names usable. Contextual (non-reserved) words include:

`area`, `bank`, `pin`, `voltage`, `target`, `fast`, `slow`, `up`, `down`,
`drive`, `frequency`, `region`, `device`, `open`, `active_high`,
`active_low`, `mux_style`, `pipeline_style`, `impl_style`, and the
power-domain declaration words `external`, `regulated`, `switched`,
`states`, `macro`, `on_when`, `ack_on` (recognized only inside a
`power_domain` declaration — see [Section 18](#18-power-domains)).

For example, `signal area: bit[16]` and `in up: bit` are legal.

`fp16`, `fp32`, and `fp64` are **not** keywords either — they are ordinary
types defined by the standard library (see [Section 14](#14-numeric-types-and-the-standard-library)).

### 2.3 Identifiers

```text
identifier = [a-zA-Z_][a-zA-Z0-9_]*
```

### 2.4 Comments

```text
// Line comment
/* Block comment */
/// Documentation comment (a line comment; picked up by tooling)
```

### 2.5 Literals

```text
// Boolean
true false

// Integers (underscores allowed as separators; there is NO octal form)
42            // Decimal
1_000_000     // Decimal with separators
0x2A          // Hexadecimal
0b1010_1010   // Binary

// Verilog-style sized literals (bases b, h, d)
4'b1010       // 4-bit binary
16'hDEAD      // 16-bit hex
4'd15         // 4-bit decimal

// Floating point (optional suffix: f, f16, f32, f64, fp16, fp32, fp64)
1.0  3.14  1.5e-10  2.5fp32

// Strings (escapes: \" \\ \n \t)
"hello\n"
```

There are no character literals and no time/frequency literals in
expressions. A frequency such as `100MHz` appears only as a bound on a
clock-domain generic parameter (`<'clk: 100MHz>`, Section 4), and a time
such as `2ns` only in a timing constraint (Section 17.2).

### 2.6 Clock-Domain Lifetimes

A lifetime token names a clock domain: `'a`, `'clk`, `'src`. Lifetimes
appear in generic parameter lists and as domain qualifiers on types
(`bit[8]<'a>`).

## 3. Type System

### 3.1 Primitive Types

```text
bit          // Single bit (2-state: 0 or 1)
bit[N]       // N-bit vector
nat[N]       // N-bit unsigned integer
int[N]       // N-bit signed integer
logic[N]     // Accepted as a synonym vector type
bool         // Boolean; for control flow and comparisons
string       // Simulation/testbench only; not synthesizable state
clock        // Clock; enables .rise/.fall event triggers
clock<'d>    // Clock in named domain 'd
reset        // Reset signal
reset(active_high) | reset(active_low)   // Explicit polarity
reset<'d>    // Reset of named domain 'd; after the polarity when both are given
```

Notes:

- SKALP is 2-state; there is no `X`/`Z` in the value model.
- Width expressions may be any const-evaluable expression:
  `bit[WIDTH+1]`, `nat[clog2(DEPTH)]`.
- An angle-bracket width form also parses: `bit<WIDTH>`.
- `bool` and `bit` are distinct; convert explicitly with `as`.

### 3.2 Arrays

```text
[T; N]       // Array of N elements of T   e.g. signal mem: [bit[8]; 256]
T[N]         // Postfix form               e.g. signal mem: bit[8][256]
```

Both forms are accepted. Indexing is `mem[addr]`; arrays of registers used
inside `on` blocks infer memories.

### 3.3 Tuples

```text
(bit[8], bit)            // Tuple type
(a, b)                   // Tuple expression
let (q, r) = divmod(x);  // Destructuring
```

See [Section 12](#12-functions-and-tuples).

### 3.4 Structs

Structs group related data. When used as an entity port type, all fields
inherit the port's direction, and the port is flattened to per-field scalars
in the generated netlist (see [Appendix B](#appendix-b-name-mangling-of-flattened-composites)).

```skalp
struct Pair {
    hi: bit[4],
    lo: bit[4]
}

entity UsesPair {
    in d: Pair
    out q: bit[4]
}

impl UsesPair {
    q = d.hi
}
```

Struct values are built with struct literals: `Pair { hi: a, lo: b }`.

### 3.5 Enums

Enumerations provide named constants for state machines and opcodes.
Variants may carry explicit values.

```skalp
enum Op { Add = 0, Sub = 1 }

entity MiniAlu {
    in op: Op
    in a: bit[8]
    in b: bit[8]
    out q: bit[8]
}

impl MiniAlu {
    q = match op {
        Op::Add => a + b,
        Op::Sub => a - b
    }
}
```

Matching on an enum must cover every variant (or use `_`); see
[Section 10](#10-pattern-matching).

### 3.6 Unions, Type Aliases, Distinct Types

```text
union Raw { f: fp32, i: bit[32] }     // Type punning over one storage
type Word = bit[32]                    // Alias (no new type)
distinct type Celsius = bit[16]        // New nominal type over bit[16]
```

Inline (anonymous) `struct { ... }`, `enum { ... }`, and `union { ... }`
types are accepted in type position.

### 3.7 `stream<T>`: Channels Between Self-Timed Blocks

A `stream<T>` port is one end of a two-phase bundled-data channel. Streams
join `async entity` blocks (self-timed blocks, each stepping as soon as the
channels its next step uses are ready) and, through clocked endpoints, clocked
logic. A parent connects one stream output to one stream input of sibling
instances (`inst c = Consumer { i: p.o }`); the compiler adds the phase-bit
wiring both ways (`skalp_frontend::ncl_streams` has the full rules).

In an `async entity`, inside its one `on()` block:

- `s.send(v)` sends `v` (the step waits until the receiver took the last value);
- `let v = s.recv()` receives (the step waits until a value is there);
- `ready(s)` is 1 while `s` can be used without waiting;
- `match arbitrate(a, b, ..) { 0 => .., 1 => .., _ if cond => .. }` takes
  whichever input arrives first (a mutual-exclusion element decides),
  `match exclusive(a, b, ..)` the one input the design promises holds a value,
  and `taken(s)` is 1 in the step that took `s`.

**Clocked endpoints.** A clocked (not `async`) entity may also have stream
ports, which is how clocked logic such as a memory controller exchanges values
with self-timed blocks. In its clocked block (`on(clk.rise)`, one block per
entity):

- `ready(s)` is 1 while `s` can be used this clock;
- `s.send(v)` and `s.recv()` are allowed only under an `if` with `ready(s)` as
  one of its `&&` terms (a compile error otherwise), once per stream;
- reading an input `s` gives the waiting value while `ready(s)`.

The other side's phase bit reaches `ready(s)` through a two-register
synchronizer (its first register is a `#[cdc]` timing exception), so a value
from a self-timed sender is seen two to three clocks after it was sent, long
after it settled. A clocked `send` writes the value register and toggles the
phase bit one clock later, so the value has a whole clock period to reach the
self-timed receiver before its request. `arbitrate`, `exclusive` and `taken`
are for self-timed blocks only. The phase and synchronizer registers start at
0 and, in a block with a reset trigger (`on(clk.rise, rst.active)`), return to
0 while the reset is active; reset the self-timed blocks at the same time.

```skalp
entity Source {
    in clk: clock
    out o: stream<bit[8]>
}
impl Source {
    signal next: bit[8] = 0
    on(clk.rise) {
        if ready(o) {
            o.send(next)
            next = next + 1
        }
    }
}
```

## 4. Clock Domains

### 4.1 Domain Lifetimes on Types

Clock domains are expressed as lifetimes. A signal or port type may carry a
domain qualifier after its width:

```skalp
entity DomainDemo {
    in clk_a: clock<'a>
    in clk_b: clock<'b>
    in d: bit[8]<'a>
    out q: bit[8]<'b>
}

impl DomainDemo {
    signal s1: bit[8]<'b> = 0
    signal s2: bit[8]<'b> = 0

    on(clk_b.rise) {
        s1 = d
        s2 = s1
    }

    q = s2
}
```

Named domains participate in the compiler's CDC analysis: assignments that
cross from one named domain to another are detected, and the analysis
reports unsynchronized crossings. A two-stage synchronizer written as above
(two registers in the destination domain) is the canonical single-bit
crossing.

### 4.2 Domain Parameters on Entities

Entities may take domain lifetimes as generic parameters. A bound after
the lifetime says what its clock is:

```text
entity Fifo<'wr, 'rd> { ... }                       // two clocks, nothing known of either
entity Serdes<'clk: 100MHz> { ... }                 // a 100 MHz clock
entity Link<'fast: 200MHz, 'slow: 'fast / 2> { ... } // 'slow is made from 'fast
```

- **A frequency** (`'clk: 100MHz`, `'ref: 12.5MHz`): a number with a unit
  of `Hz`, `kHz`, `MHz` or `GHz` (a number alone is in hertz). It is the
  clock's constraint: the logic is mapped to fit it, and the clock port of
  that domain gets a `create_clock` of that period in the generated SDC
  file (Section 17.2).
- **The clock it is made from** (`'slow: 'fast / 2`, `'vco: 'ref * 16`,
  or `'copy: 'fast`): a domain declared earlier in the list, divided or
  multiplied by a whole number. The two clocks keep a fixed phase, so they
  are *related*: paths between them are timed rather than treated as a
  crossing, the CDC analysis takes them as one domain, and the new clock's
  frequency follows from its source's.

Domains with no such relation are asynchronous to one another: timing
analysis is told not to time paths between them (`set_clock_groups
-asynchronous`), and the CDC analysis checks every crossing.

A bound belongs to the entity that declares it. Timing constraints are
written from the top entity's.

### 4.3 The `#[cdc]` Attribute

`#[cdc]` on a signal declaration is a **verification annotation**: it marks
a signal as an intentional clock-domain crossing for the CDC analysis. It
does **not** synthesize a synchronizer — write the synchronizer registers
yourself:

```skalp
entity CdcMark {
    in clk: clock
    in d: bit
    out q: bit
}

impl CdcMark {
    #[cdc]
    signal s: bit = 0

    on(clk.rise) { s = d }
    q = s
}
```

Accepted arguments (`#[cdc(sync_stages = 3)]`, `#[cdc(cdc_type = gray)]`)
are recorded for the analysis but generate no hardware.

### 4.4 Design Decision: Domain Lifetimes Are Clock-Only

**Decided 2026-08-07.** The lifetime syntax (`bit[8]<'a>`) is reserved for
clock domains and will not be extended to other domain systems (power
domains in particular). This is a deliberate decision, not an accident of
implementation order.

The tick syntax pays for itself when a property is **value-granular,
propagates through expressions, and is mostly inferred**. Clock domain is
exactly that shape: it varies signal-by-signal within a single entity (a
synchronizer inherently holds values from two domains), the hazard lives at
expression joins (`a + b` across domains is the bug CDC analysis exists to
catch), and the compiler infers domains from drivers with annotations
needed only at boundaries. This is the same algebra as Rust borrows — a tag
riding on values, checked where values meet — which is why the borrowed
syntax reads correctly.

Power domain has a different algebra: it is a **regional containment
property**. A rail powers a block of logic; essentially every signal in an
instance inherits the instance's domain, and the event that matters is a
*net crossing an island boundary*, checkable at instance ports from
structural binding alone. A type-level tag that 99% of signals inherit
unchanged is noise, "power domain of an expression" has no meaningful
answer, and IEEE 1801 (UPF) — which the power model must ultimately emit —
is itself containment-based, so signal-level tags would have to be
collapsed back into regions anyway.

Overloading `<'...>` with a second tag kind would also cost real
readability: two tick-kinds distinguishable only by naming convention,
ordering/default questions, and two inference systems sharing one
syntactic position. Rust's lifetimes stay readable because there is exactly
one kind of them; this specification preserves that property. Power
domains bind structurally via attributes instead — see Section 18 for the
implemented model and Section 21.1 for the parts that remain future
work. Signal-level power *exceptions* (retention registers,
always-on straps in a gated block) are expressed as attributes on the
specific declarations, which is the natural syntax for exceptions to a
regional default.

## 5. Entities

### 5.1 Entity Declaration

An entity declares an interface: a name, optional generics, and a port list.

```skalp
entity Fifo<const WIDTH: nat = 8, const DEPTH: nat = 16> {
    in clk: clock
    in rst: reset(active_high)
    in wr_en: bit
    in wr_data: bit[WIDTH]
    out full: bit
    in rd_en: bit
    out rd_data: bit[WIDTH]
    out empty: bit
}

impl Fifo {
    signal memory: [bit[WIDTH]; DEPTH]
    signal wr_ptr: nat[clog2(DEPTH)]
    signal rd_ptr: nat[clog2(DEPTH)]
    signal count: nat[clog2(DEPTH+1)]

    empty = (count == 0)
    full = (count == DEPTH)
    rd_data = memory[rd_ptr]

    on(clk.rise) {
        if rst {
            wr_ptr = 0
            rd_ptr = 0
            count = 0
        } else {
            if wr_en && !full {
                memory[wr_ptr] = wr_data
                wr_ptr = (wr_ptr + 1) % DEPTH
            }
            if rd_en && !empty {
                rd_ptr = (rd_ptr + 1) % DEPTH
            }
            if wr_en && !rd_en && !full {
                count = count + 1
            } else if !wr_en && rd_en && !empty {
                count = count - 1
            }
        }
    }
}
```

Port directions are `in`, `out`, and `inout`. Separators between ports are
optional (newline, comma, or semicolon all work). One name per declaration:
write `in a: bit[8]` and `in b: bit[8]` on separate lines.

Keywords may be used as port names: `in reset: reset` is legal.

### 5.2 Generic Parameters

The generic parameter list accepts, in any order:

| Form | Meaning |
|------|---------|
| `const N: nat = 8` | Const value parameter with optional default |
| `T: SomeTrait` | Type parameter with trait bound |
| `'clk` / `'clk: 100MHz` | Clock-domain lifetime (optional frequency bound) |
| `intent I: Intent = DEFAULT_INTENT` | Intent parameter (used by the stdlib for implementation selection) |

A `where` clause may follow the parameter list.

### 5.3 Async Entities

`async entity` declares a clockless NCL entity — see
[Section 19](#19-asynchronous-ncl-entities).

## 6. Implementations, Signals, and Assignment

### 6.1 Impl Blocks

Every entity gets its behavior from an `impl` block. Items allowed in an
impl body:

- `signal` / `var` / `const` declarations
- `let` bindings (immutable combinational values, including tuple
  destructuring)
- continuous assignments (`port_or_signal = expr`)
- `on(event) { ... }` blocks
- `inst` entity instantiations
- `fn` / `const fn` function definitions
- local `struct` / `enum` / `union` declarations
- `if` / `match` / `for` / `generate` statements
- `with intent::name { ... }` blocks
- verification statements (`assert`, `assume`, `cover`, `covergroup`,
  `formal`, `invariant`, `prove`)
- anonymous `{ ... }` scope blocks for grouping related logic

### 6.2 Signals, Variables, Constants

```skalp
entity Decl {
    in clk: clock
    out q: bit[8]
}

impl Decl {
    signal counter: bit[8] = 0      // Hardware state (register or wire)
    const LIMIT: nat[8] = 200       // Compile-time constant
    let doubled = counter << 1      // Immutable combinational binding

    on(clk.rise) {
        counter = if counter == LIMIT { 0 } else { counter + 1 }
    }

    q = doubled
}
```

- **`signal`** declares hardware. A signal assigned inside an `on` block
  becomes a register; a signal assigned at impl level is combinational.
  The optional initializer is the register's reset/initial value.
- **`let`** binds a name to an expression. Bindings are immutable and
  combinational, and may carry a type annotation: `let r: bit[9] = a +: b`.
- **`var`** declares a procedural variable (mutable within statement
  context). Prefer `signal` and `let` in synthesizable code.
- **`const`** declares a compile-time constant, usable in widths, ranges,
  and generate conditions.

### 6.3 Assignment Semantics

The single `=` operator is context-inferred:

```skalp
entity Ctx {
    in clk: clock
    in d: bit[8]
    out q: bit[8]
    out comb: bit[8]
}

impl Ctx {
    signal r: bit[8] = 0

    // Continuous assignment at impl level: combinational
    comb = d + 1

    // Registered assignment inside on(): non-blocking, register semantics
    on(clk.rise) {
        r = d
    }

    q = r
}
```

Within one `on` block, all `=` assignments have non-blocking (registered)
semantics — reads see the *previous* cycle's value, and the last write to a
given target wins, exactly as in well-formed Verilog `always_ff` blocks.

Bit- and slice-targets are allowed on the left-hand side:
`word[7:0] = lo`, `mem[addr] = wr_data`, `s.field = x`.

The `assign` keyword form (`assign q = d`) is accepted as an explicit
continuous assignment; the bare form is idiomatic.

### 6.4 The `<=` Comparison Pitfall

`<=` is **only** the less-or-equal comparison. It is *never* an assignment.

Because an expression is a legal statement, Verilog-style code like this
**compiles silently and does nothing**:

```text
// WRONG — this is a comparison expression, evaluated and discarded.
// r keeps its initial value; the always_ff block is empty.
on(clk.rise) {
    r <= d
}
```

Write `r = d`. The documentation snippet checker
(`tools/doc_snippet_check.py`) and the linter flag `<=`-as-assignment
patterns for exactly this reason.

There is also no `:=` operator in the language.

## 7. Sequential Logic: on-Blocks

### 7.1 Event Triggers

An `on` block lists the events that trigger it:

```text
on(clk.rise)              { ... }   // Rising edge
on(clk.fall)              { ... }   // Falling edge
on(rst.active)            { ... }   // Reset asserted (respects polarity)
on(rst.inactive)          { ... }   // Reset deasserted
on(clk.rise | rst.active) { ... }   // Multiple triggers (| or ,)
on()                      { ... }   // Async/NCL entities only
```

Edge selectors are `.rise`, `.fall`, `.active`, `.inactive`. `.active` /
`.inactive` are for `reset`-typed signals and respect the declared polarity
(`reset(active_low)` asserts at 0).

### 7.2 Synchronous Reset

Sample the reset inside the clocked block:

```skalp
entity SyncReset {
    in clk: clock
    in rst: reset
    out count: nat[8]
}

impl SyncReset {
    signal counter: nat[8] = 0

    on(clk.rise) {
        if (rst) {
            counter = 0
        } else {
            counter = counter + 1
        }
    }

    count = counter
}
```

### 7.3 Asynchronous Reset

Give the reset its own `on` block:

```skalp
entity AsyncReset {
    in clk: clock
    in rst: reset
    in en: bit
    out count: bit[8]
}

impl AsyncReset {
    signal r: bit[8] = 0

    on(clk.rise) {
        if (en) { r = r + 1 }
    }

    on(rst.active) {
        r = 0
    }

    count = r
}
```

Or add the reset to the clocked block's triggers and test it first:

```skalp
entity AsyncResetLow {
    in clk: clock
    in rst_n: reset(active_low)
    in d: bit[8]
    out q: bit[8]
}

impl AsyncResetLow {
    signal r: bit[8]

    on(clk.rise, rst_n.active) {
        if (!rst_n) {
            r = 0
        } else {
            r = d
        }
    }

    q = r
}
```

A reset used in a condition reads as its raw level: `if (rst_n)` holds while
the wire is high, whatever polarity the port declares. Only `.active` and
`.inactive` follow the declared polarity, so `if (rst_n.active)` is another
way to write the test above. The reset branch has to test the level its
trigger fires on: under `rst_n.active` on a `reset(active_low)` port,
`if (rst_n)` is a compile error, because that branch would run while the
reset is released.

### 7.4 Multiple Clock Domains

Each `on` block belongs to the domain of its triggering clock; a design may
contain any number of independently-clocked blocks. Cross-domain reads are
subject to CDC analysis (Section 4).

### 7.5 Memories

An array signal written under a clock and indexed by a signal infers a
memory:

```skalp
entity Ram {
    in clk: clock
    in addr: bit[4]
    in wd: bit[8]
    in we: bit
    out rd: bit[8]
}

impl Ram {
    signal mem: bit[8][16]

    on(clk.rise) {
        if (we) { mem[addr] = wd }
    }

    rd = mem[addr]
}
```

## 8. Instantiation and Hierarchy

### 8.1 The `inst` Statement

Entities are instantiated with `inst`. The port map connects **inputs
only**; outputs are read with dot access on the instance name.

```skalp
entity Adder {
    in a: bit[8]
    in b: bit[8]
    out sum: bit[8]
    out carry: bit
}

impl Adder {
    signal wide: bit[9]
    wide = a +: b
    sum = wide[7:0]
    carry = wide[8]
}

entity Top {
    in x: bit[8]
    in y: bit[8]
    out s: bit[8]
}

impl Top {
    inst add0 = Adder {
        a: x,
        b: y,
    }

    s = add0.sum        // Read an instance output with dot access
}
```

Rules:

- **Inputs must all be connected.** A missing input is a compile error:
  `input port 'en' of entity 'A' is not connected in 'inst a'`.
- **Outputs never appear in the port map** — read them via `name.port`.
  To document an intentionally unused output, you may list it connected to
  `open` (or `_`), which simply omits the connection:

  ```text
  inst a = A { x: x, unused_out: open }
  ```
- Generic arguments use angle brackets, with optional turbofish:
  `inst f = Fifo<16, 32> { ... }` or `inst f = Fifo::<16, 32> { ... }`.
- Connection expressions may be arbitrary expressions
  (`b: ~b`, `a: x[7:4]`).

### 8.2 `let` Instantiation Is Removed

The historical `let name = Entity { ... }` form is a **hard error**:

```text
entity instantiation with `let` was removed — use
`inst a = A { inputs... }` and read outputs via `a.<port>`
```

### 8.3 Instance Outputs and Auto-Wires

Reading `add0.sum` creates an auto-wire named `add0_sum` in the netlist;
see [Appendix B](#appendix-b-name-mangling-of-flattened-composites) for the
normative naming rules.

## 9. Expressions and Operators

### 9.1 Operator Set

```text
Arithmetic:   +  -  *  /  %        (width-preserving)
Widening add: a +: b               (bit[N] +: bit[N] -> bit[N+1])
Comparison:   ==  !=  <  >  <=  >= (result: bool/bit)
Logical:      &&  ||  !
Bitwise:      &  |  ^  ~  <<  >>
Reduction:    &x (AND-reduce)  ^x (XOR-reduce; parity)   [unary prefix]
Ternary:      cond ? a : b
Cast:         expr as Type
Concatenation: {a, b, c}   or   a ++ b ++ c   (same construct)
Replication:  {N{x}}
Index/slice:  v[i]   v[hi:lo]
Field/method: s.field   x.sqrt()
```

`a ++ b` lowers to exactly the same node as `{a, b}`; use whichever reads
better. `++` binds loosest of all operators.

A bare integer, or an `if`/`match` whose every result is a bare integer, has
no width of its own. In a concatenation it takes the fewest bits that hold
every value it can have (`0` and `if c { 1 } else { 0 }` are one bit, `5` is
three); in a concatenation a function returns, a single such part takes the
width the return type leaves it instead. Write a sized literal when you mean
another width.

There is no `**` power operator, no `<<<`/`>>>`, and no `|x` OR-reduction
(write `x != 0`).

### 9.2 Worked Example

```skalp
entity Ops {
    in a: bit[4]
    in b: bit[4]
    in d: bit[8]
    out cat1: bit[8]
    out cat2: bit[8]
    out rep: bit[8]
    out allb: bit
    out par: bit
    out sized: bit[8]
}

impl Ops {
    cat1 = {a, b}          // Concatenation, brace form
    cat2 = a ++ b          // Concatenation, operator form (same hardware)
    rep = {2{a}}           // Replication
    allb = &d              // AND-reduction
    par = ^d               // XOR-reduction (parity)
    sized = 8'hFF          // Sized literal
}
```

### 9.3 If and Match as Expressions

`if`/`else` and `match` are expressions and are the idiomatic mux forms:

```skalp
entity Mux {
    in op: bit[3]
    in a: bit[32]
    in b: bit[32]
    out result: bit[32]
    out zero: bit
}

impl Mux {
    result = match op {
        0b000 => a + b,
        0b001 => a - b,
        0b010 => a & b,
        0b011 => a | b,
        0b100 => a ^ b,
        0b101 => a << b[4:0],
        0b110 => a >> b[4:0],
        0b111 => if a < b { 1 } else { 0 },
        _ => 0
    };

    zero = if result == 0 { 1 } else { 0 };
}
```

Block bodies in expression position yield their final expression:
`match v { 0 => 0, _ => { let (x, y) = split(v); x } }`.

### 9.4 Casts

Conversions are explicit: `true as bit`, `q as bit[32]`, `x as fp32`.
Casting between `bool` and `bit`, and between differently-sized vectors,
requires `as`.

## 10. Pattern Matching

### 10.1 Patterns

| Pattern | Example |
|---------|---------|
| Literal | `0`, `0b101`, `8'hFF`, `true` |
| Wildcard | `_` |
| Enum path | `State::Idle` |
| Tuple-struct | `State::Data(n)` |
| Tuple | `(0, x)` |
| Binding | `n` (binds the scrutinee) |

Arms use `=>` (preferred; `->` is also accepted). Arms may have guards:
`n if n > 3 => ...`.

### 10.2 Exhaustiveness Is Required

Every `match` must cover its scrutinee completely:

- An N-bit scrutinee must cover all 2^N values or include a `_` arm.
- An enum scrutinee must cover every variant or include a `_` arm.
- **Guarded arms do not count toward coverage** — a guard can fail, so an
  arm with `if` cannot complete a match.

A non-exhaustive match is a compile error:

```text
non-exhaustive match on a 2-bit value: 3 of 4 value(s) covered —
add the missing arm(s) or a `_` arm
```

## 11. Loops and Generate Constructs

### 11.1 `for` Loops and `#[unroll]`

`for` iterates over a compile-time range (`0..8` exclusive, `0..=7`
inclusive). The `#[unroll]` attribute expands the loop into parallel
hardware; `#[unroll(N)]` unrolls by factor N:

```skalp
entity Parity {
    in d: bit[8]
    out p: bit
}

impl Parity {
    signal parity: bit = 0

    #[unroll]
    for i in 0..8 {
        parity = parity ^ d[i]
    }

    p = parity
}
```

There is no `while`/`loop`/`break`/`continue` iteration in synthesizable
code.

### 11.2 Generate Constructs

`generate if`, `generate for`, and `generate match` elaborate hardware at
compile time. They are valid at impl level **and inside `on` blocks**.
Conditions, ranges, and scrutinees must be const-evaluable — const generics
and `const` declarations resolve.

```skalp
entity GenDemo<const N: nat = 4> {
    in clk: clock
    in d: bit[8]
    out q: bit[8]
}

impl GenDemo {
    signal acc: bit[8] = 0
    signal comb: bit[8] = 0

    generate if N > 2 {
        comb = d + 1
    } else {
        comb = d
    }

    on(clk.rise) {
        generate for i in 0..N {
            acc = acc + d
        }
    }

    q = comb
}
```

`generate for` supports an optional step: `generate for i in 0..16 step 2`.
Generate bodies may declare per-iteration `signal`s and `const`s.

`generate match` selects an implementation from a const value:

```skalp
entity GenMatch<const MODE: nat = 2> {
    in a: bit[8]
    in b: bit[8]
    out q: bit[8]
}

impl GenMatch {
    signal r: bit[8] = 0

    generate match MODE {
        0 => { r = a }
        1 => { r = b }
        _ => { r = a + b }
    }

    q = r
}
```

**Current restriction:** drive an internal `signal` inside generate bodies
and assign the output port outside (as above). Driving an output port
directly from inside a generate branch is not currently recognized by the
undriven-output check.

## 12. Functions and Tuples

### 12.1 Functions

Functions are defined with `fn` (top-level or inside an impl), take typed
parameters, and may return values with `return`:

```text
fn clamp(x: bit[8], lo: bit[8], hi: bit[8]) -> bit[8] {
    if x < lo { return lo; }
    if x > hi { return hi; }
    return x;
}
```

Functions are combinational descriptions. Small functions are inlined at
call sites; functions whose bodies contain many nested calls are
automatically synthesized as separate modules and instantiated — this is an
implementation detail and does not change semantics. `const fn` declares a
compile-time-evaluable function.

### 12.2 Tuple Returns and Destructuring

Functions may return tuples; `let` destructures them, including at impl
level:

```skalp
entity Split {
    in a: bit[8]
    out hi: bit[4]
    out lo: bit[4]
}

impl Split {
    fn split(x: bit[8]) -> (bit[4], bit[4]) {
        return (x[7:4], x[3:0]);
    }

    let (h, l) = split(a);
    hi = h
    lo = l
}
```

Tuple types annotate bindings: `let t: (bit[32], bit[8]) = (x, y);`.

## 13. Traits and Generics

### 13.1 Trait Definitions

Traits declare interfaces of functions, associated types, and associated
constants:

```text
pub trait Add {
    fn add(a: Self, b: Self) -> Self;
}

pub trait PartialOrd {
    fn lt(a: Self, b: Self) -> bit;
    fn le(a: Self, b: Self) -> bit;
    fn gt(a: Self, b: Self) -> bit;
    fn ge(a: Self, b: Self) -> bit;
}
```

### 13.2 Trait Implementations and Operator Resolution

`impl Trait for Type { ... }` provides an implementation. The standard
library implements the operator traits `Add`, `Sub`, `Mul`, `Div`, `Neg`,
`Sqrt`, `Abs`, `PartialOrd`, `PartialEq` for the floating-point types; this
is what makes `a + b` work on `fp32` operands (Section 14). Trait method
bodies may instantiate entities — the stdlib's `Add for fp32` instantiates
the `FpAdd<IEEE754_32>` entity.

### 13.3 Generic Entities with Trait Bounds

Type parameters may carry trait bounds, checked at monomorphization:

```text
entity Accum<T: Add, const N: nat> {
    in xs: [T; N]
    out sum: T
}
```

Trait-based generic programming is primarily exercised through the standard
library's numeric layer; user-defined trait hierarchies beyond that pattern
are supported but less traveled.

## 14. Numeric Types and the Standard Library

### 14.1 Floating Point

Floating-point support comes from the standard library, not from keywords:

```skalp
use skalp::numeric::fp::*;

entity FpDemo {
    in a: fp32
    in b: fp32
    out s: fp32
    out d: fp32
    out m: fp32
}

impl FpDemo {
    s = a + b
    d = a - b
    m = a * b
}
```

- `fp16`, `fp32`, `fp64` are stdlib types (IEEE 754 half/single/double).
- The generic type is `fp<F>` where `F` is a `FloatFormat` constant
  (`IEEE754_16`, `IEEE754_32`, `IEEE754_64`); `fp32` is `fp<IEEE754_32>`.
- Operators `+ - * / == != < <= > >=` and unary `-` resolve through the
  operator traits to hardware entities (`FpAdd`, `FpMul`, ...).
- Square root is the `.sqrt()` method (`Sqrt` trait); absolute value is
  `.abs()`:

```text
fn fp_sqrt(x: fp32) -> fp32 {
    return x.sqrt()
}
```

- Float literals may be cast to fp types: `let four: fp32 = 4.0 as fp32;`.

The stdlib fp entities take an `intent` generic parameter and select among
implementations (fast / small / balanced) based on it; `DEFAULT_INTENT`
applies when unspecified.

### 14.2 Other Stdlib Components

`crates/skalp-stdlib` also provides reusable components (adders,
multipliers, barrel shifters, shift registers, bit operations) as ordinary
SKALP entities, plus `clog2` and similar const helpers usable in width
expressions. Consult the stdlib sources for the current inventory; the
stdlib is compiled with every build (set `SKALP_STDLIB_PATH` when running a
non-installed compiler).

## 15. The Intent System

Design intent influences *how* logic is implemented without changing *what*
it computes.

### 15.1 What Is Implemented

The implemented intent properties are:

| Property | Values | Effect |
|----------|--------|--------|
| `mux_style` | `parallel`, `priority` | Mux tree shape for match/select logic |
| `pipeline_style` | implementation-defined set | Pipelining strategy |
| `impl_style` | `auto`, `parallel`, `tree`, `sequential` | Operator implementation shape |

plus the `#[unroll]` / `#[unroll(N)]` loop attribute (Section 11.1).

Anything beyond this — intent as a first-class type, hierarchical intent
propagation, intent profiles, latency/area/power constraint solving — is
**future work** (Section 21). Unknown intent property names parse but have
no synthesis effect.

### 15.2 Intent Declarations

```text
intent fast = mux_style::parallel;                  // Single-line form
intent low_power { mux_style: priority }            // Block form
intent fast_decode = fast + critical;               // Composition
```

### 15.3 Applying Intents

`with intent::name` attaches an intent to a `let`-bound expression, an
entity declaration, or a block of impl items:

```skalp
intent fast = mux_style::parallel;

entity IntentDemo {
    in s: bit[2]
    in a: bit[8]
    in b: bit[8]
    out q: bit[8]
}

impl IntentDemo {
    let tmp = match s {
        0 => a,
        1 => b,
        _ => 0
    } with intent::fast;

    q = tmp
}
```

On an entity header:

```text
entity Decoder with intent::fast { ... }
```

Intents compose with `+`: `expr with intent::fast + intent::critical`.
An intent declaration may also be referenced as an attribute
(`#[fast] entity Decoder { ... }`).

### 15.4 Intent Generic Parameters

Entities may declare `intent I: Intent = DEFAULT_INTENT` generic
parameters. The standard library uses these to select among
implementations of the same operation (e.g. fast vs. small square root).
This mechanism is currently a stdlib-facing feature; the queryable-intent
surface available to user code is limited to what Section 15.1 lists.

## 16. Attributes

Attributes use Rust-like `#[...]` syntax and may precede entities, ports,
signals, functions, and `for` loops. Attributes with defined semantics:

| Attribute | Where | Effect |
|-----------|-------|--------|
| `#[unroll]`, `#[unroll(N)]` | `for` loops | Full / partial loop unrolling (Section 11.1) |
| `#[cdc(...)]` | signals | CDC verification annotation; no hardware (Section 4.3) |
| `#[safety_mechanism(...)]` | entities | Marks a safety mechanism for FMEA/FMEDA (Section 20) |
| `#[implements(GoalPath)]` | entities | Links a mechanism to a safety goal/requirement |
| `#[power_domain(name)]` | entities | Binds the entity's instance subtree to a declared power domain; checked reference when any `power_domain` declarations exist (Section 18) |
| `#[power_domain(name, allow_shared_supply)]` | entities | Same binding; downgrades the dependent-failure error to a documented warning (Section 18.4) |
| `#[detection_signal]` | output ports | Marks a fault-detection output for diagnostic-coverage measurement |
| `#[intent_name]` | entities, functions | Applies a declared intent (Section 15.3) |

The compiler accepts other attribute names (they parse and are carried as
annotations), but only the attributes above have specified behavior. Do not
rely on undocumented attributes for synthesis results.

## 17. Physical Constraints

Pin and I/O constraints attach inline to ports with `@ { ... }`:

```skalp
entity Blink {
    in clk: clock @ { pin: "A1", io_standard: "LVCMOS33" }
    out led: bit @ { pin: "B2", io_standard: "LVCMOS33" }
}

impl Blink {
    signal c: bit = 0
    on(clk.rise) { c = !c }
    led = c
}
```

Recognized constraint keys include `pin`, `pins` (array form for buses),
`pin_p`/`pin_n` (differential pairs), `io_standard`, `pull`, `slew`,
`drive`, `schmitt`, `diff_term`, `bank`, `odt`, and `vref`/`vref_code` (below). Constraints flow into the
iCE40 synthesis and place-and-route flow (`skalp synth`).

A global `constraint physical { ... }` block (device selection, bank
voltages, `io_defaults`, floorplan regions) is parsed at top level.

#### Floorplan regions

A `floorplan` block in the global constraint block keeps parts of the
design inside rectangles of the die:

```skalp
constraint physical {
    floorplan {
        region "west" {
            area: (0%, 10%, 15%, 40%)
            instances: [ring, core, core.acc]
        }
    }
}
```

- `area` is `(x0, y0, x1, y1)` in percent of the die's width (x, from its
  first column) and height (y, from its first row), corners included. Each
  value needs its `%`. Being relative, a floorplan carries over to any
  device or die size: the backend turns it into its own grid, rounding
  the low corner down and the high corner up.
- `instances` names what goes in the region: an instance of the top entity
  (all of its cells), a signal or port of the top entity (the registers
  and latches built for it, and any cell driving a net of its name), or
  either of those below the top by hierarchical path (`core.acc`).
- A name the design does not have is an error, and so is one whose logic
  leaves no cells of its own to place (it was merged into other logic or
  removed).
- The place-and-route constraint file (`--constraints`) can also pin cells
  to regions in device tiles (`set_region`, `set_cell_region`), for
  floorplans that do not belong in the source; its regions win where both
  name a cell.

#### Input reference levels

Some I/O standards compare an input against an internal reference rather
than a fixed threshold: LVSTL (LPDDR4) inputs compare against a level the
I/O bank generates. One generator serves a whole bank, and an input with
no generator in use reads 1 whatever its pin does, so the backend refuses
such a design on devices that have one. There are two vendor-neutral ways
to set the level:

- **A fixed level**, as a port constraint: `vref: "<value>"`, a share of
  the bank's I/O supply (`"22%"`, the unit JEDEC gives DRAM reference
  levels in) or a voltage (`"245mV"`, `"0.245V"`). A bare number is
  refused, since it has no unit. The backend converts the value to the
  nearest level the generator of the pin's bank has, using the device
  data's scale for that family, and puts the generator in use. Ports of
  one bank must come to the same level. On a family whose scale is not
  known, a measured value is refused; one whose scale is not yet verified
  on silicon builds with a warning.

  ```skalp
  inout dq: bit[16] @ { pins: [...], io_standard: "LVSTL_I", vref: "22%" }
  ```

  `vref_code: <code>` gives the device's own generator code instead (0 to
  127 on Lattice Nexus). It does not carry over to another device, so it
  is for bring-up and for devices without a known scale.

- **A level the design drives** (to train it, as a DRAM controller's read
  reference training does): SKALP's `INPUT_REFERENCE` primitive, whose
  `LEVEL` input is the generator's code (the device data's scale gives
  its level in mV, so training can report what it chose). It is placed on the bank of the pin
  its `PIN` names (any pin of the bank), or on the bank its `LOC` names
  (`BANK<n>`); with neither, on a bank whose inputs need one.

  ```skalp
  #[vendor_ip(name = "INPUT_REFERENCE", PIN = "AA6")]
  entity InputReference {
      in LEVEL: bit[7]
  }
  ```

A bank takes its level from one of these, not both. The width and meaning
of the level code are the device's; each backend maps the primitive to
its own block (on Lattice Nexus, the bank's IVREF_CORE, which Lattice's
own `DQSBUF_IVREF` primitive also reaches) and refuses it on a device
that has none.

#### On-die termination

`odt: "<ohms>ohm"` terminates a pad's input on the die, for I/O standards
that do (LVSTL terminates to ground). The backend picks the device's setting
of that value and refuses one it does not have, an output-only pad, or a
standard without on-die termination (only LVSTL inputs so far on Lattice
Nexus, which has 40, 48, 60, 80 and 120 ohm).

```skalp
in dq: bit @ { pin: "Y6", io_standard: "LVSTL_I", vref: "22%", odt: "60ohm" }
```

#### ADC (Lattice Nexus)

The `ADC` primitive places the device's ADC block (two 12-bit converters, A
and B, each with a 4-bit channel select). Its analog inputs are not logic
ports: the instance names the pins it measures in its `ADC_PINS` parameter
(comma-separated), and the backend switches those pads onto the converters'
inputs. `CLKDCLK` (the converters' clock) must come from the `CLKOS4` output
of the PLL whose output reaches the ADC (the lower right one on
CertusPro-NX), and `CLKFAB` (which times the control and status pins) from
any clock. The settings are Lattice's (`CLK_DIV`, `VREFASEL`/`VREFBSEL`,
`VREFACFG`/`VREFBCFG`, `OMA`/`OMB`, `DF`, ...), with Lattice's defaults.

There is no CLI flag for merging external constraint files (PCF/XDC);
inline constraints are the mechanism.

### 17.1 Boards

A board declares what each of its FPGA's pins is wired to, in named
groups. A design binds its ports to those groups by name, so its top level
names no balls or I/O standards:

```skalp
board DemoBoard {
    device: "LFCPNX-100"
    in clk_25: clock @ { pin: "C1", io_standard: "LVCMOS33" }
    out led: bit[4] @ { pins: ["A1", "A2", "A3", "A4"], io_standard: "LVCMOS33" }
    in button: bit[2] @ { pins: ["B1", "B2"], io_standard: "LVCMOS33", pull: up }
    inout gpio: bit[2] @ { pins: ["D1", "D2"], io_standard: "LVCMOS18H" }
    reserved dram: bit[2] @ { pins: ["E1", "E2"], connected: "DRAM address" }
}

entity Top {
    in clk: clock @ DemoBoard.clk_25
    in buttons: bit[2] @ DemoBoard.button
    out lights: bit[2] @ DemoBoard.led[3:2]
}
```

`board` is a contextual keyword at top level. Each group's direction is
from the FPGA's side: `in` pins are driven by the board (switches,
clocks), `out` pins may be driven by the FPGA (LEDs), `inout` pins either
way, and `reserved` pins are wired to parts a design must leave alone;
`connected:` says what, for messages. `pins` lists bit 0 first.

A port bound with `@ Board.group`, `@ Board.group[bit]` or
`@ Board.group[hi:lo]` takes the group's pins and I/O settings. The
compiler refuses, naming the port and the board pin:

- a port whose direction the group does not allow (an output on a
  switch, an input on an LED);
- a port whose width differs from the pins bound;
- a reserved group;
- a pin used by two ports;
- in an entity bound to a board, a port given raw `pin`/`pins` that are a
  reserved pin of that board, a pin of the wrong direction, or at another
  I/O standard than the board's.

A design that binds no port to a board is not checked against any board.
Reference boards live in the standard library (`use
skalp::boards::CertusProVersa;`); a custom board is declared the same way
in the design's own files.

### 17.2 Timing Constraints

What the design needs of its timing is declared in the source, and the
constraint files of the tools downstream (SDC) are generated from it. There
is no separate constraint file to keep in step with the design.

```skalp
entity Link<'fast: 200MHz, 'slow: 'fast / 2, 'aux: 12.5MHz> {
    in clk: clock<'fast>
    in clk_div: clock<'slow>
    in aux_clk: clock<'aux>
    in d: bit[8]<'fast> @ { input_delay: 0.5ns..2ns }
    in mode: bit[2] @ { static }
    in a: bit<'aux>
    out q: bit[8]<'slow> @ { output_delay: 3ns }
    out flag: bit<'aux>

    constraint timing { io_delay: 25% }
}
```

**Clocks** come from the domains (Section 4.2): each clock port is a clock
of its domain's frequency, clocks made from one another are timed
together, and all others are asynchronous.

**Ports** say how much of the clock period is spent outside the design, in
the same `@ { ... }` block as their pins:

| Setting | On | Meaning |
|---------|----|---------|
| `input_delay: <delay>` | `in`, `inout` | The value arrives this long after the clock edge |
| `output_delay: <delay>` | `out`, `inout` | Whatever reads the value needs it this long before the clock edge |
| `input_transition: <time>` | `in`, `inout` | The value's edge takes this long at the port (from 20% to 80% of the swing, or whatever thresholds the cell library measures transitions between), however much the port has to drive |
| `static` | `in`, `out` | The port does not change while the design runs (a mode strap, a configuration value): no path through it is timed (it is written as a false path, with a delay of zero so that no port is left unconstrained) |

A delay is a time (`2ns`, `500ps`; units `ps`, `ns`, `us`, `ms`) or a
share of the clock period (`20%`), and may be negative. A range,
`0.5ns..3ns`, gives the earliest and the latest the delay can be, for the
hold and the setup check; one value stands for both.

The delay is measured against **the clock of the port's domain**: the
clock port that carries the same lifetime (`bit[8]<'fast>` against
`clock<'fast>`). In an entity with a single clock port, a port that names
no domain is measured against that clock.

**The entity's default**, `constraint timing { io_delay: <delay> }` among
its ports, is the delay of every data port that declares none (as its
input delay or its output delay, by direction). Without it, such ports get
a fifth of their clock's period, the default of the open ASIC flows: a
port with no delay at all is a path no tool checks.

**How sharp an input is.** Without `input_transition` an input is a
perfect source: a clean step at the port, whatever wire and pins hang on
it. Real inputs come from a pad or another block's cell, and their edges
are slower the more they drive. `input_transition` states the edge of one
port; `constraint timing { input_transition: <time> }` states it for
every input that does not (the two settings of the entity can stand
together: `{ io_delay: 25%, input_transition: 200ps }`). It is a time
above zero, not a share of the period and not a range. The alternative
belongs to the cell library and so to the command line, not the source:
`skalp build --driving-cell <cell>` names the library cell taken to drive
every input that states no transition (see the CLI reference).

What cannot be honoured is refused when the design is compiled, rather
than dropped: an `input_delay` on an output (or the reverse), an
`input_transition` on an output, a delay on a
clock port or beside `static`, a delay whose port names a domain the
entity has no clock port of, a delay on a port of no domain when the
entity has several clocks, a range that runs backwards, a number without
a unit.

For `skalp build -t gates --library <file.lib>` this becomes `design.sdc`:

```text
create_clock -name {aux_clk} -period 80 [get_ports {aux_clk}]
create_clock -name {clk} -period 5 [get_ports {clk}]
create_clock -name {clk_div} -period 10 [get_ports {clk_div}]
set_clock_groups -asynchronous -group {aux_clk} -group {clk clk_div}
set_input_delay 20 -clock {aux_clk} [get_ports {a}]
set_input_delay -min 0.5 -clock {clk} [get_ports {d[0] ... d[7]}]
set_input_delay -max 2 -clock {clk} [get_ports {d[0] ... d[7]}]
set_input_delay 0 -clock {clk} [get_ports {mode[0] mode[1]}]
set_false_path -from [get_ports {mode[0] mode[1]}]
set_output_delay 3 -clock {clk_div} [get_ports {q[0] ... q[7]}]
set_output_delay 20 -clock {aux_clk} [get_ports {flag}]
```

**Exceptions** are attributes on the declaration of the register the
paths end at:

```skalp
impl Filter {
    #[multicycle(2)]            // loaded every other cycle: two periods to arrive
    signal product: bit[32] = 0

    #[false_path]               // no timed path ends here
    signal config_seen: bit[4] = 0

    #[max_delay(3.5ns)]         // this long, whatever the clock
    signal captured: bit[8] = 0
    ...
}
```

| Attribute | Paths into the register |
|-----------|-------------------------|
| `#[multicycle(N)]` | Have `N` clock periods (`N` of 2 or more). The hold check stays at the edge that launched the data |
| `#[false_path]` | Are not timed |
| `#[max_delay(<time>)]` | Have the given time (`ps`, `ns`, `us`, `ms`) |

A `#[cdc]` register needs none of these: the first register of a
synchronizer is not timed into, and a quasi-static one is not timed from.
An input port that does not change is `@ { static }`.

The attribute travels with the register through synthesis, in entities
below the top one as well, and is written on the pins of the flip-flops
built for it:

```text
set_multicycle_path 2 -setup -to [get_pins {U6/D U13/D ...}]
set_multicycle_path 1 -hold -to [get_pins {U6/D U13/D ...}]
set_false_path -to [get_pins {U355/D U357/D U359/D U361/D}]
set_max_delay 3.5 -to [get_pins {U363/D ... U397/D}]
```

An exception that would change nothing is refused: on a signal no clocked
block assigns (it is not a register, so no timed path ends at it), on a
port or an instance, with `N` below 2, or with a time that has no unit.
So is one on a register of an `async` entity: it has no clock, and loads
when its block's matched delay has covered every path into it, so there
is no period to relax and no path that may be left out.
Registers with an exception are not moved by retiming.

Technology mapping for a Liberty library fits the logic before each
register to the time that register's paths have, and takes the smallest
cells that meet it: the logic before a `#[multicycle(4)]` register is
built as for a clock four times slower, and the logic before a
`#[false_path]` register for area alone. (A 16 by 16 multiply-accumulate
on sky130 at 250 MHz: 23,983 um2 as written, 16,771 with
`#[multicycle(4)]` on the accumulator.)

The FPGA flows read the same exceptions from the netlist. Their timing
analysis after routing gives the paths into a `#[multicycle(N)]` register
`N` periods and those into a `#[max_delay(T)]` register the time `T`,
leaves out the paths into a `#[false_path]` register, and reports a
clock's highest frequency from what each path allows (a two-period path
of 9 ns allows 4.5 ns). Hold is checked at the edge that launched the
data in every case. Timing-driven placement weighs connections by the
same budgets.

A clock made inside the design by a register (a divider: `half = toggle
as clock`, with `toggle` assigned in a clocked block, or `slow = count[2]
as clock`) is declared at that register's output, from the clock on its
clock pin, under the name of the clock signal:

```text
create_clock -name {clk} -period 5 [get_ports {clk}]
create_generated_clock -name {half} -source [get_pins {U1/CLK}] -divide_by 2 [get_pins {U1/Q}]
```

The ratio is counted on the divider itself: its registers are run from
reset until their states repeat, and the periods between rising edges of
the clock are the ratio (2 for a register that toggles, 8 for bit 2 of a
counter). A domain that declares another ratio (`<'fast: 200MHz, 'slow:
'fast / 4>` with `signal half: clock<'slow>` on a register that toggles)
is a compile error: a made clock declared slower than it is would let
every path on it pass a check it fails in the circuit. Only a divider
that cannot be counted, because it reads a port or a register of another
clock, takes the declared ratio as given, and two, the most one register
can do, where nothing is declared.

The made clock is grouped with the clock it divides, the ports whose
registers it clocks are measured against it, and a divider of a divider
is declared after the one it divides. Its domain has to be declared as
made from the other (`'slow: 'fast / 2`): a domain with a frequency of
its own is asynchronous to `'fast`, and driving its clock from a `'fast`
register is a clock-domain crossing error.

The constraints leave clocks ideal, as they are before a clock tree
exists. A made clock really arrives one clock-to-output delay of its
divider after the clock it divides, so a register on the made clock that
samples a register on the dividing clock directly has no hold margin
until the clock tree is built and its delays are counted
(`set_propagated_clock`); place and route tools repair such paths.

The FPGA flows count a declared ratio the same way and refuse one the
divider does not have. Their timing analysis after routing relates the
made clock to the clock it divides: a path that stays on the made clock
has its period (`N` periods of the dividing clock), a path between the
two, either way, has one period of the faster clock, and the made clock
is taken to arrive a clock-to-output delay of its divider late, for
setup and for hold. Placement and retiming, which weigh all paths into a
register together, give registers on a made clock the period of the
clock it divides.

Not yet covered: a clock made by a PLL or by gating (an FPGA's PLL
outputs are followed by the FPGA flows, each timed on its own); and the FPGA
flows' clock frequencies, which still come from the board and the
command line.

## 18. Power Domains

Power domains are modeled **in-language**: the supply tree is declared at
top level, entities bind to domains by attribute, and the compiler checks
the result on every `skalp build` — the ISO 26262 dependent-failure
(supply-independence) check and a domain-crossing check run on the
instance tree, and IEEE 1801 (UPF) power intent is emitted from the
checked model. UPF is an *export backend* of the in-compiler model; the
native flow consumes the model directly and never re-imports the UPF.

See [Section 4.4](#44-design-decision-domain-lifetimes-are-clock-only) for
why power domains bind structurally via attributes instead of the clock
lifetime syntax, and [Section 21.1](#211-power-domains-remaining-future-work)
for the parts of the recorded design that are **not** yet implemented
(pin-level supply compatibility, port-granular isolation/level-shifter
strategies, `#[retention]` semantics, and multi-step sequencing
constraints).

### 18.1 Supply-Tree Declarations

A top-level `power_domain` declaration names a rail and records **how it
is derived** — independence for the safety checks is a property of the
supply tree, so naming a domain is not enough:

```text
power_domain NAME : external [, states = { ... }] ;
power_domain NAME = regulated( PARENT [, macro = IDENT]
                               [, states = { ... }] ) ;
power_domain NAME = switched( PARENT [, on_when = [!] PATH]
                              [, ack_on = [!] PATH]
                              [, states = { ... }] ) ;
```

- `external` — a chip supply port. Regulation is the board/PMIC's concern
  and out of scope.
- `regulated(parent, macro = ...)` — a new voltage level produced by an
  on-die analog block (LDO, buck). The regulator is a **black-box
  hard-macro instance** referenced by name; the language never models its
  analog behavior.
- `switched(parent, on_when = ..., ack_on = ...)` — the same voltage,
  gated by power-switch cells. `on_when` (switch enable) and `ack_on`
  (acknowledge) each take an **optionally-negated hierarchical path**
  (`!pmu_gpu_sleep`, `pmu.gpu_ack`): active-low polarity is expressed by
  the `!`, never by a separate flag.

`states = { ... }` lists the domain's supply states: a state is a name
with an optional voltage, e.g. `on: 0.9V`, `ret: 600mV`, `off`. Voltages
accept both volt (`0.9V`) and millivolt (`900mV`) forms and are stored in
millivolts. `on` is accepted as a state name even though it is a keyword
elsewhere.

`external`, `regulated`, `switched`, `states`, `macro`, `on_when`, and
`ack_on` are **contextual identifiers, not keywords**
([Section 2.2](#22-contextual-keywords)): `in external: bit` and
`signal states: bit[4]` remain legal everywhere else.

Declarations are validated at build time. Each of the following is a hard
error: a duplicate domain name, an unknown parent domain, a cycle in the
supply tree, and a duplicate state name within a domain.

### 18.2 Binding by Containment

`#[power_domain(name)]` on an entity binds that entity — and its **whole
instance subtree** — to the named domain. A child entity carrying its own
`#[power_domain]` attribute rebinds its subtree; everything else
inherits. (Rebinding an individual *instance* at the `inst` site is not
yet implemented — see Section 21.1.)

When any `power_domain` declarations exist in the design, the attribute
argument is a **checked reference**: naming an undeclared domain fails
the build with a fix-it:

```text
error: entity `Foo`: #[power_domain(vdd_cor)] references an undeclared
power domain — declare it with `power_domain vdd_cor: ...;`
```

The legacy string form `#[power_domain("name")]` still parses and is
checked against the declarations in exactly the same way. In a design
with **no** `power_domain` declarations, both forms degrade to the legacy
annotation-only behavior: no checking, no UPF emission.

`#[power_domain(name, allow_shared_supply)]` is the justified
shared-supply escape hatch for the dependent-failure check
(Section 18.4).

### 18.3 A Complete Example

The following design (see `examples/power_domains.sk`) declares a supply
tree and binds a safety mechanism to an independent rail:

```skalp
// power_domains.sk
power_domain vreg_main: external;
power_domain vdd_core = regulated(vreg_main, macro = u_ldo_core,
                                  states = { on: 0.9V, ret: 0.6V, off });
power_domain vdd_gpu  = switched(vdd_core, on_when = !pmu_gpu_sleep,
                                 ack_on = pmu_gpu_ack,
                                 states = { on: 0.9V, off });
power_domain vdd_mon: external;

#[power_domain(vdd_mon)]
#[safety_mechanism(type = watchdog)]
entity Watchdog {
    in clk: clock
    in kick: bit
    out timeout: bit
}

impl Watchdog {
    signal cnt: bit[8] = 0
    on(clk.rise) {
        if kick {
            cnt = 0
        } else {
            cnt = cnt + 1
        }
    }
    timeout = cnt == 255
}

#[power_domain(vdd_core)]
entity Controller {
    in clk: clock
    in kick: bit
    out wd_timeout: bit
}

impl Controller {
    inst wd = Watchdog { clk: clk, kick: kick }
    wd_timeout = wd.timeout
}
```

`Watchdog` is bound to `vdd_mon` (a separate supply path), so the
dependent-failure check passes. The `vdd_core` → `vdd_mon` instantiation
edge draws the domain-crossing warning of Section 18.5 unless one side
declares an `#[isolation]` signal.

### 18.4 The Dependent-Failure (CCF) Check

ISO 26262 dependent-failure analysis requires a safety mechanism to be
*supply-independent* of the element it monitors — a mechanism sharing a
rail with its monitored function dies with it (common-cause failure).
Because the supply tree is in-language, this check runs in the build
pipeline instead of degenerating to manual UPF review.

**Independence is ancestry**: two domains are independent iff their
supply-ancestor chains are disjoint. Two rails regulated off one
`vreg_main` are **not** independent of each other — an LDO filters its
parent, it does not survive it — and derivation kind does not affect
independence.

The check: a `#[safety_mechanism]` entity whose effective domain shares a
supply ancestor with its instantiating context's domain **fails the
build**. Binding `Watchdog` above to a domain under `vreg_main` produces:

```text
Error: Failed to compile HIR to MIR with CDC analysis: power-domain
dependent-failure check failed with 1 error(s):
  safety mechanism `Watchdog` (instance `wd` in `Controller`) is in power
  domain `vdd_periph`, which shares a supply ancestor with its context's
  domain `vdd_core` — not supply-independent from the logic it monitors
  (common-cause failure) — bind it to an independent supply, or justify
  with #[power_domain(vdd_periph, allow_shared_supply)]
```

Where the standard permits a justified shared supply,
`#[power_domain(name, allow_shared_supply)]` downgrades the error to a
documented warning:

```text
PDC warning: safety mechanism `Watchdog` (instance `wd` in `Controller`)
is in power domain `vdd_periph`, which shares a supply ancestor with its
context's domain `vdd_core` — not supply-independent from the logic it
monitors (common-cause failure) [downgraded: allow_shared_supply]
```

### 18.5 The Domain-Crossing Warning

Nets crossing an instantiation edge between two different domains may
need an isolation cell, a level shifter, or both. The analysis is
**per port** and direction-aware — an output leaving a domain that can be
de-energized is not the same as an input arriving from one — and it never
fails the build; every finding is a warning:

```text
PDC warning: port `g.result` crosses from power domain `vdd_gpu` (which can be off)
  into `vdd_aon` (which can be on) with no #[isolation] strategy — an un-clamped net
  from a de-energized domain floats
PDC warning: port `p.d` needs a level shifter (up): `vdd_aon` operates at 0.90 V,
  `vdd_io` at 1.80 V
```

Declaring `#[isolation(clamp = ...)]` on the port (or on either side of
the edge) records that the crossing is handled and suppresses the
isolation warning. Level-shifter requirements follow from the declared
state voltages and need no annotation.

Section 18.11 gives the full rules, including how a declared
`power_states` table makes the isolation requirement precise instead of
conservative.

### 18.6 UPF Emission

Whenever `power_domain` declarations exist, `skalp build` writes
`design.upf` next to `design.sv` (reported as `📄 Power intent: ...`).
The file contains, per declaration and binding:

- `create_supply_port` / `create_supply_net` (ports only for `external`
  rails; a `regulated` net is annotated with its driving macro instance),
- `create_power_domain` with `-elements` listing the **bound instance
  roots** only — containment makes listing the subtree redundant,
- `create_supply_set` per domain,
- `create_power_switch` for each `switched` domain, with `on_state` /
  `off_state` Boolean expressions derived from `on_when` and an
  `-ack_port` from `ack_on`,
- `add_power_state` per declared supply state (voltages from the
  declaration, `OFF` for voltage-less `off` states).

For the example above, the switch and state-table portion is:

```text
create_power_switch SW_vdd_gpu -domain PD_vdd_gpu\
    -input_supply_port {sw_in VDD_CORE}\
    -output_supply_port {sw_out VDD_GPU}\
    -control_port {sw_ctrl pmu_gpu_sleep}\
    -on_state {on_s sw_in {!pmu_gpu_sleep}}\
    -off_state {off_s {pmu_gpu_sleep}}\
    -ack_port {sw_ack pmu_gpu_ack {pmu_gpu_ack}}

add_power_state SS_vdd_core -state on {-supply_expr {power == `{FULL_ON, 0.90}`}}
add_power_state SS_vdd_core -state ret {-supply_expr {power == `{FULL_ON, 0.60}`}}
add_power_state SS_vdd_core -state off {-supply_expr {power == `{OFF}`}}
```

The emitted UPF carries a header marking it generated; the checked
in-language model is authoritative and the file must not be hand-edited.

### 18.7 FPGA Targets: Bank/VCCIO Check and Power Stubbing

Commodity FPGA fabric has no user-partitionable power islands — VCCINT is
one grid. The FPGA leg of the power model therefore consists of the two
things that ARE real on FPGAs:

**Bank/VCCIO compatibility.** Each I/O bank has its own rail. When a
`constraint physical` block declares bank voltages and a port names a bank,
the port's `io_standard` must match the bank's rail — checked at compile
time for every build:

```skalp
constraint physical {
    bank 0 { voltage: 1.8, io_standard: "LVCMOS18" }
    bank 1 { voltage: 3.3, io_standard: "LVCMOS33" }
}

entity Blink {
    in clk: clock @ { pin: "A1", io_standard: "LVCMOS18", bank: 0 }
    out led: bit @ { pin: "B2", io_standard: "LVCMOS33", bank: 1 }
}

impl Blink {
    signal c: bit = 0
    on(clk.rise) { c = !c }
    led = c
}
```

An `LVCMOS33` pin on the 1.8 V bank fails the build:

```text
bank/VCCIO compatibility check failed with 1 error(s):
  port `clk` of `Blink`: io_standard LVCMOS33 requires a 3.3 V rail, but bank 0 declares 1.8 V (VCCIO mismatch)
```

Known standards cover the LVCMOS/LVTTL/SSTL/HSTL/LVDS families; unknown
standards are skipped rather than flagged.

A bank's rail may also be fed by a **declared power domain** instead of a
literal voltage — `bank 0 { domain: vddio_a }` takes the rail voltage from
`vddio_a`'s `on` state, unifying the bank system with the supply tree.
Referencing an undeclared domain, a domain with no usable rail voltage, or
declaring a literal `voltage:` that disagrees with the named domain's rail
are all build errors.

**Power stubbing for ASIC prototyping.** `switched(...)` and
`regulated(...)` domains are unimplementable in fabric. `skalp synth` on an
FPGA device refuses such designs by default:

```text
Error: design declares power domains that FPGA fabric cannot implement:
`vdd_core` (regulated), `vdd_gpu` (switched). ... re-run with --power-stub
```

`--power-stub` requests prototyping semantics, and every stubbed element is
reported — never silent:

```text
⚡ FPGA power-stub report (ASIC power intent prototyped as always-on):
   `vdd_core`: regulator `u_ldo_core` on `vreg_main` NOT instantiated — rail assumed externally supplied at its `on` voltage
   `vdd_gpu`: power switch from `vdd_core` STUBBED — always-on; no isolation clamps, no retention loss, off/retention states unreachable
   NOTE: all fabric logic shares VCCINT — safety mechanisms on this FPGA are NOT supply-independent from what they monitor, regardless of declared domains.
```

The NOTE is the dependent-failure reality on FPGAs: a same-fabric safety
mechanism can claim other independence classes (timing, design diversity),
but never supply independence. External-only supply trees need no stubbing.

### 18.8 Control-Cone Checks for Switched Domains

The `on_when` / `ack_on` paths of a `switched(...)` domain are resolved
against the hierarchy root: the first path segment names an instance in
the top entity (the control's domain is that instance's effective domain)
or a signal of the top itself. Two checks run on the resolved domain:

- **No-self-power (error).** The control/ack driver must not live in the
  switched domain or any of its descendants — a domain cannot switch its
  own supply back on:

  ```text
  power_domain `vdd_gpu`: on_when control `!pmu.gpu_sleep` is driven from domain `vdd_gpu`, which is `vdd_gpu` itself or a descendant — a domain cannot switch its own supply (no-self-power)
  ```

- **Controller liveness (warning, simplified).** The controller should be
  always-on. If the resolved domain is itself switched or declares an
  `off` state, the build warns that the controller may be down exactly
  when the target needs switching, and recommends an always-on domain.
  (Per-state PST-liveness analysis is future work — Section 21.1.)

Control paths resolve **deeply**: each leading segment that names an
instance is followed through the hierarchy (`soc.pmu.gpu_sleep` walks
Top → `soc` → `pmu`), with containment inheritance at every hop;
resolution stops at the first segment that is not an instance — the
remainder is a signal or port of the entity reached. A path whose first
segment resolves to nothing produces a warning: the cone cannot be
checked, but the design may resolve at a different top.

### 18.9 The System Power State Table

A `power_states { ... }` block declares the LEGAL cross-domain state
combinations — the power state table (PST):

```text
power_states {
    run   = { vdd_aon: on, vdd_core: on,  vdd_gpu: on },
    idle  = { vdd_aon: on, vdd_core: on,  vdd_gpu: off },
    sleep = { vdd_aon: on, vdd_core: ret, vdd_gpu: off },
};
```

Validation (build errors): referenced domains and states must be declared;
every domain that declares states must be assigned in **every** system
state; duplicate system-state names are rejected. Two semantic checks run
on a declared PST:

- **Ancestry legality.** In every system state, a powered domain (any
  state but `off`) must not have a supply ancestor assigned `off`:

  ```text
  system power state `sleep`: domain `vdd_gpu` is `on` while its supply ancestor `vdd_core` is `off` — a rail cannot be up while its source is down
  ```

- **Full PST-liveness.** With a PST declared, the simplified controller
  warning of Section 18.8 is replaced by a precise, build-failing check:
  a switched domain's resolved controller domain must be `on` in every
  declared system state (no transition graph is modeled, so the
  conservative rule applies — a switch may need to operate entering or
  leaving any state):

  ```text
  power_domain `vdd_gpu`: on_when control `!pmu.gpu_sleep` is driven from domain `vdd_core`, which is `ret` in system power state `sleep` — the controller must be on in every declared state (PST-liveness)
  ```

**The transition graph.** A `transitions = { ... }` entry declares the
legal moves between system states, sharpening liveness from per-state to
**per-edge**:

```text
power_states {
    run   = { vdd_aon: on, vdd_core: on,  vdd_gpu: on },
    idle  = { vdd_aon: on, vdd_core: on,  vdd_gpu: off },
    sleep = { vdd_aon: on, vdd_core: ret, vdd_gpu: off },
    transitions = { run -> idle, idle -> run, idle -> sleep, sleep -> idle },
};
```

With a graph declared, a switched domain's controller must be `on` at
**both endpoints of every transition that switches it** — and only those.
This accepts designs the conservative rule rejects: a controller in
`vdd_core` (which drops to `ret` in `sleep`) is fine above, because
`vdd_gpu` only switches on the run↔idle edges, where `vdd_core` is on. A
switching edge with a dead controller fails:

```text
power_domain `vdd_gpu`: transition `run -> sleep` switches it, but its on_when controller domain `vdd_core` is `ret` in state `sleep` — the controller must be on at both endpoints of a switching transition (PST-liveness)
```

Unknown endpoints and self-loops are validation errors; a system state
appearing in no transition warns (unreachable, or the graph is
incomplete). Transitions export to UPF as `describe_state_transition`
commands.

The table is exported to UPF as a legacy PST alongside the per-domain
`add_power_state` entries:

```text
create_pst SYSTEM_PST -supplies {VDD_AON VDD_CORE VDD_GPU}
add_pst_state run -pst SYSTEM_PST -state {on on on}
add_pst_state sleep -pst SYSTEM_PST -state {on ret off}
```

### 18.10 Power-Fault Injection: Domain Loss

The safety flow (`skalp safety`, Section 20) extends its gate-level
fault-injection campaign with a **domain-loss fault class** when the
design declares power domains. For each domain, every gate attributed to
that domain (by containment, Section 18.2) is killed *simultaneously* —
outputs forced to `0`, modeling a switch stuck-off or regulator output
collapse — and the simulation is compared against a golden run:

```text
⚡ Power-fault campaign (domain loss):
   `vdd_core` (31 primitives killed): outputs corrupt, loss NOT detected ✗
   `vdd_mon`  (39 primitives killed): no observable effect
```

Three verdicts are possible per domain: the loss is **detected** (a
`#[detection_signal]` fires — the FMEDA's supply-independence claim is
*evidenced*, not just asserted from the declaration tree), the loss
corrupts outputs **undetected** (a safety gap: whatever monitors this
domain shares its supply or does not observe it), or the loss has **no
observable effect** on the monitored outputs.

Detection is observed at the mechanism's *own* domain boundary: a
`#[detection_signal]` port on an entity bound to an independent domain
keeps firing when the monitored domain dies, while a detection path
routed *through* the dead domain is correctly reported as lost — the
campaign reproduces exactly the dependent-failure the CCF check
(Section 18.4) exists to prevent.

Still future in this class: switch stuck-*on*, partial regulator
droop (brown-out), and overvoltage models (Section 21.1).

### 18.11 Port-Granular Isolation and Level Shifters

The crossing check is **per port**, and it distinguishes the two things a
domain boundary can require.

**Isolation** is needed when the *source* of a net can be de-energized
while its *sink* is still up — an un-clamped output of a dead domain
floats, and floating inputs burn current and propagate garbage. Direction
therefore decides the rule: an output of a gated domain crossing into an
always-on one needs a clamp; an input arriving *from* an always-on rail
into a gated domain does not, because there is nothing to clamp.

```skalp
power_domain vbat: external;
power_domain vdd_aon = regulated(vbat, macro = u_aon, states = { on: 0.9V });
power_domain vdd_gpu = switched(vdd_aon, on_when = !gpu_sleep,
                                states = { on: 0.9V, off });
```

```text
PDC warning: port `g.result` crosses from power domain `vdd_gpu` (which can be off)
  into `vdd_aon` (which can be on) with no #[isolation] strategy — an un-clamped net
  from a de-energized domain floats
```

`#[isolation(clamp = low | high | hold)]` on the port satisfies the check.
A domain "can be off" if it, or any supply ancestor, is `switched` or
declares a state with no voltage.

An `enable` on the strategy is checked for liveness, because a clamp is
useless if the signal that asserts it dies with the rail being clamped:

```text
error: isolation on `Gpu.result`: enable `local_iso` is driven from `vdd_gpu`,
  which is inside `vdd_gpu` — the clamp control dies with the domain it is
  meant to clamp
```

With a `power_states` table, a state in which the clamped domain and the
enable's domain are both `off` is reported the same way — in that state
nothing can assert the clamp.

When a `power_states` table is declared (§18.9) the requirement becomes
**precise** rather than conservative: isolation is required only if some
declared system state actually has the source `off` while the sink is not.
A domain that is gated in principle but never off while its consumer runs
needs no isolation cells, and the compiler says so by staying quiet.

**Level shifters** need no annotation at all — they follow from the
declared state voltages. Any port whose two sides operate at different
voltages is reported with the required direction:

```text
PDC warning: port `p.d` needs a level shifter (up): `vdd_aon` operates at 0.90 V,
  `vdd_io` at 1.80 V
PDC warning: port `p.q` needs a level shifter (down): `vdd_io` operates at 1.80 V,
  `vdd_aon` at 0.90 V
```

A domain's operating voltage is the highest voltage among its powered
states. A domain that declares no voltages reports nothing — the
requirement is *unknown*, not absent.

Both strategies export to UPF. Isolation asserts while the domain is off,
which is the inverse sense of the switch's `on_when` expression:

```text
set_isolation ISO_vdd_gpu -domain PD_vdd_gpu -clamp_value 0 -applies_to outputs
set_isolation_control ISO_vdd_gpu -domain PD_vdd_gpu -isolation_signal gpu_sleep \
    -isolation_sense high -location parent
set_level_shifter LS_vdd_io -domain PD_vdd_io -applies_to both -rule both -location self
```

Level shifters follow the **crossings**, not the supply tree: two rails
that are siblings under one source still need shifters between them if
their voltages differ, and a parent/child supply pair at equal voltage
needs none.

Still future: automatic *insertion* of the cells (the compiler reports the
requirement; the implementation flow places them), clamp-value checking
against a receiver's reset expectations, and `-applies_to` narrowing per
port group.

### 18.12 Retention

`#[retention]` on a register (or a port) declares that its state survives a
power-down of its own domain, held on an always-on retention supply:

```skalp
#[retention(strategy = shadow, save = pmu_save, restore = pmu_restore)]
signal state: bit[8] = 0
```

`strategy` is `auto` (default), `balloon`, or `shadow`. `save` and
`restore` name the control signals and accept a hierarchical path
(`pmu.save_req`), the same shape `on_when` and `ack_on` take.

Three things are checked.

**Retention that preserves nothing.** A retained element in a domain that
can never be de-energized costs area and leakage and buys nothing:

```text
PDC warning: `Soc.housekeeping` is #[retention]-annotated in power domain
  `vdd_aon`, which never powers off — retention cells cost area and leakage
  but preserve nothing here
```

**A retention state nothing implements.** A domain that declares a
reduced-voltage state (a powered state below its top operating voltage —
the classic `ret: 0.6V`) is promising state retention. If no element in
that domain is annotated, the state table and the design disagree:

```text
PDC warning: power domain `vdd_cpu` declares a reduced-voltage state but no
  element in it is #[retention]-annotated — the state table promises state
  retention the design does not implement
```

**A control that dies with the state it preserves.** The save/restore
controls sequence a power-down, so they must outlive it. A control driven
from inside the very domain being retained is a build **error** — the same
argument as the no-self-power rule for switch controls (§18.8):

```text
error: power domain `vdd_cpu`: retention save control `c.local_save` is driven
  from `vdd_cpu`, which is inside the domain being retained — the control dies
  with the state it is meant to preserve
```

A control from a *different* domain that can itself power off is a
warning rather than an error: it may be legitimate if the system state
table keeps that domain up during the transition, which the sequencing
checks (§21.1) do not yet verify.

The strategy exports to UPF:

```text
set_retention RET_vdd_cpu -domain PD_vdd_cpu -elements {Cpu/state}
set_retention_control RET_vdd_cpu -domain PD_vdd_cpu \
    -save_signal {pmu_save high} -restore_signal {pmu_restore low}
```

Still future: retention *cell* selection and insertion, save/restore
ordering relative to isolation within a transition (§21.1), and
PST-driven inference of which registers must be retained for a declared
state to be re-enterable.

## 19. Asynchronous (NCL) Entities

`async entity` declares a clockless Null Convention Logic circuit. Logic is
synthesized to dual-rail encoding with threshold gates and is
delay-insensitive.

```skalp
async entity NclStage {
    in a: bit[8]
    in b: bit[8]
    out y: bit[8]
}

impl NclStage {
    let s1 = a & b

    barrier      // Pipeline stage boundary with completion detection

    y = s1 | a
}
```

- `barrier` marks an NCL pipeline stage boundary; completion-detection
  logic is inserted there.
- `on()` with an empty trigger list is permitted inside async entities.
- NCL synthesis maps operations to threshold-gate networks (e.g. `a & b` →
  TH22/TH12 pairs, `~a` → rail swap); arithmetic lowers to NCL adder
  structures. See `examples/ncl/` and NCL_ASYNC_CIRCUITS.md.
- Async timing analysis runs during build (disable with `--no-async-sta`).

## 20. Safety and Verification

### 20.1 Safety Annotations and FMEA

Safety mechanisms are ordinary entities marked with attributes; the safety
flow (`skalp build --safety`, `skalp safety`) uses them for fault-injection
FMEA/FMEDA and diagnostic-coverage measurement:

```skalp
#[safety_mechanism(type=tmr)]
entity TmrVoter {
    in a: bit[8]
    in b: bit[8]
    in c: bit[8]
    out voted: bit[8]
    #[detection_signal]
    out fault_detected: bit
}

impl TmrVoter {
    signal ab: bit = if a == b { 1 } else { 0 }
    signal bc: bit = if b == c { 1 } else { 0 }
    signal ac: bit = if a == c { 1 } else { 0 }

    voted = if ab { a } else if bc { b } else { a }
    fault_detected = if ab && bc && ac { 0 } else { 1 }
}
```

`#[implements(SG001::TmrVoting)]` links a mechanism to a declared safety
goal. `requirement NAME { key: value, ... }` blocks declare requirements
and safety goals; see `examples/safety/` for complete, compiling designs
and the ISO 26262 work-product generation options on `skalp build`.

### 20.2 Assertions

Immediate assertions compile in designs and are checked in simulation /
formal flows:

```skalp
entity Checked {
    in clk: clock
    in v: bit
    in r: bit
    out q: bit
}

impl Checked {
    signal s: bit = 0
    on(clk.rise) { s = v && r }
    q = s

    assert(!(v && !r), "protocol violation");
}
```

`assume!(...)` and `cover!(...)` take the same form. At the top level of an
`impl` they check the combinational logic: SystemVerilog output gets deferred
immediate assertions (`assert final (c) else $error("msg");`), VHDL output
gets concurrent `assert` statements. Inside `on(...)` they are procedural
checks in the clocked block.

### 20.3 Temporal and Formal Layer

Concurrent assertions check properties over clock cycles. They go at the
top level of an `impl` or inside a `formal` block; inside `on(...)`,
functions and generate bodies, use `assert(condition)`. All of them, and
covergroups, are emitted to SystemVerilog Assertions inside
`` `ifndef SYNTHESIS `` and are ignored by synthesis.

```skalp
impl Handshake {
    sequence handshake { req ##[1:3] ack }
    property served { @(posedge clk) disable iff (rst) handshake |=> !req }

    assert property (served, "request not served");
    assert property (req && !ack |-> ##1 req[*2] ##[1:$] ack);
    assume property (@(clk.rise) not (req and ack));
    cover property (req ##1 ack[->2]);
    expect property (always eventually ack);   // `expect` asserts
}
```

**Clocks.** A property samples on its clocking event: `@(posedge clk)`,
`@(negedge clk)`, `@(clk.rise)`, `@(clk.fall)`, or `@(clk)` for both edges,
optionally followed by `disable iff (condition)`. With no clocking event it
samples on the rising edge of the entity's only clock port. An entity with
several clock ports must name one; a property has one clock (multi-clock
sequences are an error).

In an entity with **no** clock port, an unclocked `assert property`,
`assume property`, `cover property` or `expect` whose property is decided
in one evaluation (a boolean, or `a |-> b` of booleans, which checks
`!a || b`) is an immediate check of the combinational logic, as in 20.2.
Any other property there needs an explicit clock.

**Sequences**, tightest first:

| Form | Meaning |
|------|---------|
| `b` | the boolean `b` holds (`&&`, `\|\|`, `!` are boolean operators) |
| `s[*n]`, `s[*m:n]`, `s[*]`, `s[+]` | `s` repeated in consecutive cycles (`[*]` is `[*0:$]`, `[+]` is `[*1:$]`) |
| `b[->n]`, `b[->m:n]` | goto repetition: up to and ending at the `n`th cycle where `b` holds |
| `b[=n]`, `b[=m:n]` | `b` holds in `n` cycles, not necessarily consecutive |
| `a ##n b`, `a ##[m:n] b`, `a ##[m:$] b`, `##n b` | `b` starts `n` (or `m` to `n`, or `m` or more) cycles after `a` ends |
| `c throughout s` | `c` holds in every cycle of `s` |
| `a intersect b` | both match, starting and ending together |

**Properties**, tightest first: `not p`, `strong(p until q)` /
`weak(p until q)` and `( p )`; then `p and q`; `p or q`; `p until q` and
`p s_until q`; `s |-> p` (overlapping implication) and `s |=> p` (the
consequent starts the cycle after); and loosest the prefixes `always p`,
`eventually p` (strong: emitted as `s_eventually`) and the clocking event.
Implication and `until` associate to the right.

**Named declarations.** `sequence name { s }` and `property name { p }`
declare a sequence or property, expanded wherever an assertion or another
declaration names it. A declaration may not name itself, and a name may
not be both a declaration and a signal.

**Formal blocks** group properties for formal tools, with a class and an
optional label:

```skalp
formal handshake_rules {
    invariant reset_clears: reset |=> count == 0
    safety no_overflow: count != 255 |-> ##1 count != 0;
    liveness served: req |-> eventually ack
    bounded[50] quick: req |-> ##[1:10] ack;
    prove ordered: strong(req until ack) bounded[10];
    assume property (!reset || !req);
    assume!(!(req && reset), "no request in reset");
}
```

`invariant`, `safety`, `liveness` and `prove` assert their property; the
class records what it is meant to establish. `bounded[max]` or
`bounded[min:max]`, before the property or after it, gives a depth for
bounded model checking. `assume!(c)` in a formal block assumes `c` in every
cycle. Labels of properties and covergroups in one `impl` must differ;
labelled properties are emitted as `label: assert property (...)`.
Assertions written directly in the `impl` form an unnamed block.

### 20.3.1 Functional Coverage

```skalp
covergroup mem_cg @(posedge clk) {
    coverpoint addr {
        bins low = [0:63];
        bins high = {[64:239], 255};
        bins each[] = [240:249];       // a bin for each value
        bins quarters[4] = [0:255];    // values spread over 4 bins
        ignore_bins reserved = {240, 241, 242};
        illegal_bins rest = default;
    }
    coverpoint access: valid && write  // a labelled expression
    cross addr_x_access = addr, access;
}
```

A covergroup samples on its clocking event, or the rising edge of the
entity's only clock. A coverpoint with no bins gets one bin for each value.
Bins values are values, `[low:high]` ranges, sets `{...}` of both, or
`default` (every value no other bin counts; not in an array of bins).
`ignore_bins` cannot be an array. A cross names two or more coverpoints
declared before it; bins of a cross are not supported. The SystemVerilog
output declares `covergroup NAME_cg` and one instance `NAME`. VHDL has no
covergroups, and its output says so in a comment; VHDL output carries
concurrent assertions as PSL comments.

The SAT-based formal backend (`skalp ec`, bounded model checking) does not
yet check these properties itself; use the SystemVerilog output with an SVA
formal tool or simulator.

### 20.4 Testbenches

Testbenches are written in **Rust** against the `skalp-testing` `Testbench`
API (two-language approach): SKALP for synthesizable hardware, Rust
async/await for stimulus and checking, with CPU or GPU (Metal) simulation.
See `examples/testbench_guide/`. There is no SKALP-language `#[testbench]`
construct.

## 21. Future / Not Implemented

The following appear in older drafts of this specification or remain
reserved in the grammar, but are **not implemented**. Using them is either
a hard error or has no effect. They must not appear in designs.

| Construct | Status |
|-----------|--------|
| `<=` / `:=` assignment operators | Removed; `=` only. `<=` is comparison (Section 6.4) |
| `let x = Entity { ... }` instantiation | Removed; **hard error** — use `inst` (Section 8.2) |
| `protocol` definitions (`.master`/`.slave`, direction arrows, `~Protocol` flipping) | Keyword reserved; no protocol semantics. Declare explicit ports |
| `flow { }` pipeline blocks and the `|>` operator | Parsed; no dataflow synthesis. Write explicit stages |
| Intent as a first-class type; intent propagation, profiles, and constraint solving | Future work; implemented subset is Section 15.1 |
| Clock frequency types (`clock<100MHz>`), `clock_group`, adaptive clocks | Not implemented. A clock's frequency and the clock it is made from are bounds on its domain (Section 4.2) |
| Inline timing constraint blocks (`with timing`, `path(...)`, `timing_budget`) | Not implemented. Port delays, the entity default and exceptions (`#[multicycle]`, `#[false_path]`, `#[max_delay]`) are in Section 17.2 |
| External constraint file merging (`--constraints board.pcf`) | No such CLI option; use inline constraints (Section 17) |
| `process` / `always` blocks, sensitivity lists | Never part of this dialect; use `on(event)` |
| `ncl<N>` explicit dual-rail types | Rejected with a parse error; `async entity` handles encoding (Section 19). (Until 2026-08-11 this resolved to an unknown named type and silently produced a **1-bit** port.) |
| Vendor-IP attributes | Parse-accepted annotations only; no defined synthesis behavior |
| `#[memory]` | Emits a `reg [ELEM-1:0] name [0:DEPTH-1]` array with the requested `ram_style` synthesis attribute, and drives BRAM inference in the LIR/synthesis path. |
| `#[trace]` | Presentation only: `group`/`display_name`/`radix` are carried into the exported `.skw` waveform. No synthesis effect. |
| `#[breakpoint]` | Emits an SVA-style `$error`/`$stop` block in the generated SystemVerilog. SKALP's own behavioral testbench does not evaluate it. |
| `#[retention]` / `#[isolation]` semantics | Checked against the supply tree, not merely parsed: see Sections 18.11 (per-port isolation and level shifters) and 18.12 (retention). Both export to UPF. Cell *insertion* is still future. |
| `while` loops in synthesizable code | Unrolled at compile time when the condition is analyzable (a `let`-bound counter against a constant bound). Anything else is a build error — it used to drop the loop body and emit an empty block. Prefer bounded `for`. |
| Entity aliases (`entity Fast = Foo::<N>;`) | Parsed and stored, but an alias cannot yet be instantiated (`unknown entity in instantiation`) |
| Octal literals (`0o52`) | Rejected with a parse error; use decimal/hex/binary. (Until 2026-08-09 this lexed as `0` followed by an identifier and silently assigned 0.) |

### 21.1 Power Domains: Remaining Future Work

The core of the recorded power-domain design (decision 2026-08-07) is now
implemented and specified in [Section 18](#18-power-domains): supply-tree
declarations with derivation kinds and states, checked containment
binding, the dependent-failure (CCF) check with `allow_shared_supply`,
per-port isolation and level-shifter analysis, retention checking,
domain-loss fault injection, and UPF emission from the checked model. The following recorded pieces remain **future work** and must not
be relied on:

1. *Sequencing-order checks.* The control checks, PST legality, and the
   transition graph with per-edge liveness are all implemented
   (Sections 18.8, 18.9), as is **isolation-enable liveness**: an
   `#[isolation(enable = ...)]` signal driven from inside the domain it
   clamps is a build error, and with a declared `power_states` table any
   state where the clamped domain and the enable's domain are both `off`
   is reported — nothing could assert the clamp there. That is the
   necessary condition for "isolate before switch-off" that does not
   require a temporal model. Still future: the ORDER itself (isolate
   strictly before the switch opens, restore before de-isolating on
   wake), which needs a sequencing model beyond states and edges.

2. *Pin-level supply compatibility.* Comparing a control driver's domain
   voltage against each switch/macro pin's related supply (Liberty
   `related_power_pin`) in every shared power state. Dependency: the
   `.sklib` technology-library format does not yet carry per-pin
   related-supply data.

3. *Isolation and level-shifter cell INSERTION.* Per-port crossing
   analysis, the direction-aware isolation requirement, PST-precise
   scoping, voltage-derived level-shifter inference, and UPF
   `set_isolation`/`set_level_shifter` export are implemented
   (Section 18.11). Still future: emitting the cells into the netlist
   rather than reporting the requirement, and clamp-value checking
   against what the receiving logic expects during power-down.

4. *Retention cell selection and PST-driven inference.* The
   `#[retention]` attribute is checked and exported (Section 18.12):
   pointless retention, an unimplemented retention state, and a
   save/restore control that dies with the state it preserves are all
   diagnosed, and `set_retention`/`set_retention_control` are emitted.
   Still future: choosing and inserting the retention cells, and
   inferring from the PST which registers a declared state requires.

5. *Power-fault injection classes.* Whole-domain loss (switch
   stuck-off / regulator collapse) is implemented (Section 18.10) and
   runs in every `skalp safety` campaign on designs with power
   domains. Still future: switch stuck-*on*, partial regulator droop
   (brown-out), and overvoltage models.

6. *(Merged into item 1.)* The PST legality layer AND the transition
   graph with per-edge liveness are implemented (Section 18.9).

7. *Instance-level rebinding.* Binding is per-entity; rebinding one
   `inst` of an entity to a different domain is not implemented.

8. *Implicit device supply trees.* Bank/VCCIO checking, `--power-stub`,
   and domain-named bank rails (`bank 0 { domain: vddio_a }`) are
   implemented (Section 18.7), and the stub report now NAMES each
   `#[safety_mechanism]` whose declared supply independence collapses on
   fabric rather than stating a blanket caveat. Still future: modeling
   VCCINT as an implicit external domain in the supply tree itself, so
   the CCF check fails the build on an FPGA target instead of reporting
   it at synth time.

**Vocabulary note.** `intent` declarations (Section 15) are *advisory*
to synthesis. `#[cdc]`, the safety attributes, and power-domain binding
are *checked constraints* that can fail the build. Both use the same
attribute surface syntax, but they belong to different enforcement
classes, and documentation should not conflate them.

## Appendix A: Operator Precedence

From loosest to tightest binding:

| Level | Operators | Associativity |
|-------|-----------|---------------|
| 1 | `++` (concatenation) | Left |
| 2 | `? :` (ternary) | Right |
| 3 | `\|\|` | Left |
| 4 | `&&` | Left |
| 5 | `==` `!=` | Left |
| 6 | `<` `<=` `>` `>=` (comparisons) | Left |
| 7 | `\|` | Left |
| 8 | `^` | Left |
| 9 | `&` | Left |
| 10 | `<<` `>>` | Left |
| 11 | `+` `-` `+:` | Left |
| 12 | `*` `/` `%` | Left |
| 13 | unary `!` `~` `-` `&` `^` | Right |
| 14 | `as` (cast) | — |
| 15 | call `()`, index/slice `[]`, field/method `.` | Left |

A postfix `with intent::name` may follow a complete expression (Section 15.3).

## Appendix B: Name Mangling of Flattened Composites

Struct-typed ports and signals are flattened to per-field scalars in the
generated netlist. The mangling rules (normative — testbenches and external
tooling may rely on them):

- **Struct fields** join with a DOUBLE underscore: `insn.opcode` becomes
  `insn__opcode`; nested fields chain (`vertex.pos.x` → `vertex__pos__x`).
  The double underscore keeps the mapping unambiguous even when field or
  signal names themselves contain underscores.
- **Instance output auto-wires** are named `{instance}_{port}` (single
  underscore): `inst pwm = Pwm {...}` with output `counter` creates
  `pwm_counter`. If that name collides with an existing port, signal, or
  variable, the compiler renames the auto-wire to `{instance}__{port}`
  (all internal references follow the rename).
- A struct-typed instance output combines both rules:
  `geometry.output`'s field `x` lives on the wire `geometry_output__x`.

---

*End of SKALP Language Specification*

*संकल्पना - From conception to silicon*

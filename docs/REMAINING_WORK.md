# SKALP Remaining Work

**Updated**: 2026-12-09. This list replaces the October 2025 version, which
predated the Nexus backend, LPDDR4, self-timed blocks and the package work.
For what has been done since v0.2.0, see the `[Unreleased]` section of
[CHANGELOG.md](../CHANGELOG.md). Older status documents in `docs/`
(`IMPLEMENTATION_STATUS.md`, the dated session summaries) are historical
snapshots.

## Compiler

- **Delete the MIR SystemVerilog emitter (#24).** `-t sv` emits from HIR.
  MIR SV remains only as the fallback for designs with hardware only a MIR
  pass adds, which is `sqrt` through `FpSqrt`'s generic helpers
  (`fast_sqrt<F>` and `cordic_sqrt_fp<F>`, chosen by intent). Fixing that
  needs, on HIR: function-local `const`s (dropped by the HIR builder today,
  which is also why that MIR SV fails lint), const generic arguments to
  functions (`fast_sqrt<F>` arrives as `bit[8]`), intent queries
  (`is_latency_optimized(I)`), and inlining generic functions that
  instantiate entities. Then the fallback and the MIR emitter can go.
- **Known bugs**
  - `y = a; y = b` at impl level silently keeps one assignment instead of
    reporting two drivers.
  - A signal driven both continuously and inside `on(...)` produces
    illegal SystemVerilog instead of a compile error.
  - Duplicate `FpCompare` instances in MIR.
  - Field access on an instance's struct output (`inst.q.hi`) fails.
  - Signals named after SystemVerilog keywords (e.g. `force`) are emitted
    unescaped.
- Many `TODO` comments are stale (tuple patterns, for example, work).
  Build a case before trusting one.

## Standard library

- 19 of the 43 `.sk` files under `crates/skalp-stdlib` do not build on
  their own. Some are fragments meant to be imported, but others use
  removed syntax (`uart.sk` uses `<=` assignments, `axi4_lite.sk` and
  `shift_register.sk` fail to parse, `counter.sk` has a multi-cycle
  property in a clockless entity). Each needs triage: port it, or mark it
  as a fragment and test it through an importer.

## Verification

- Sampled-value functions `$past`, `$rose`, `$fell` and `$stable`.
- Labels on impl-level concurrent assertions (`name: assert property ...`).
- Cross coverage (`cross`) in covergroups.
- Checking properties natively in `skalp-formal` instead of only emitting
  them as SVA. (Verilator 5.020 ignores most SVA; slang accepts the output.)

## Packages

- There is no package registry server; registry dependencies and
  `skalp search` have nothing to talk to (the registry client tests are
  `#[ignore]`d for that reason).
- `skalp add` and `skalp remove` re-serialize `skalp.toml`, dropping
  comments and formatting. Editing it with a format-preserving TOML
  writer would fix that.
- Workspace members are parsed but not resolved together.

## ASIC flow

- Synthesis onto sky130 Liberty cells, checked by the open tools
  (OpenSTA, SymbiYosys, LibreLane to GDS), is in review on PR #122.
  Area on arithmetic designs is still behind Yosys (e.g. the ALU example
  is about 40% larger), mainly from pre-mapping: shared add/sub/compare
  and some 3-input cuts.
- After synthesis: native placement through LEF/DEF, checked by OpenROAD.
- `crates/skalp-asic` predates this plan; its cells, shapes and rules are
  hand-written approximations, so its output cannot pass real DRC/LVS. It
  is not used by the CLI.

## FPGA flow

- Lattice Nexus (CertusPro-NX) is the device verified on silicon. ECP5
  and Xilinx 7-series have device models for place and route but no
  bitstream writer.

# GitHub Actions CI/CD Workflows

This directory contains GitHub Actions workflows for automated testing, building, and releasing SKALP.

## Workflows

### `ci.yml` - Continuous Integration

**Triggers:** Push to main/master/develop, pull requests

Runs comprehensive test suite and quality checks:

- **Test Suite Jobs** (`test-suite.yml`, Linux, stable Rust)
  - The tests, split over parallel jobs ("shards", see below), built at
    opt-level 3 (`CARGO_PROFILE_TEST_OPT_LEVEL`)
  - On a pull request only the tests the change can affect run, as picked by
    `scripts/select_tests.py` (see below). Add the `full-tests` label to a pull
    request to run everything. Pushes to master always run everything.
  - A new push to a pull request cancels the run still going for the previous
    one

- **Clippy Job**
  - Clippy on beta (its full test runs happen in `full-test-matrix.yml`
    before every release and on demand)
  - macOS runners are the slowest, so no job here runs on macOS: its clippy,
    build and full tests run only before a release (`full-test-matrix.yml`,
    `release.yml`) and on demand

- **Lint Job**
  - Formatting check (`cargo fmt`)
  - Clippy lints with warnings as errors (the only stable clippy run; the
    test jobs no longer repeat it)

- **Build Job**
  - Builds on Linux and Windows (macOS builds in `release.yml`)
  - Uploads the binaries as artifacts

- **Security Job**
  - Security audit using `cargo audit`
  - Checks for known vulnerabilities in dependencies

- **Documentation Job**
  - Builds API documentation
  - Uploads as artifact

### `nightly.yml` - Gate-Level Simulations

**Triggers:** Daily at 03:00 UTC, manual dispatch

Runs the LPDDR4 gate-level simulations, which are too slow for every pull
request (see Test shards below).

### `release.yml` - Release Automation

**Triggers:** Version tags (v*), manual dispatch

Automates release process:

1. Creates GitHub release from tag
2. Builds release binaries for all platforms
3. Uploads binaries to release
4. Publishes to crates.io (if configured)

### Affected-test selection

`scripts/select_tests.py` maps the changed files to tests:

- a crate's own tests run when that crate or a workspace crate it depends on
  changed (a place-and-route change does not run the frontend's tests);
- a module of the integration suite (`tests/suite/<module>.rs`) runs when a
  crate it uses changed, when the module itself changed, or when a fixture or
  library source file it names changed;
- documentation changes run nothing;
- changes to `Cargo.toml`, the lockfile, CI, scripts or any path the script
  does not recognise run everything.

Every file in `tests/suite/` must be declared in `tests/suite/main.rs`, or the
script fails, so no test can drop out of the selection unnoticed.

### Test shards

Most of the suite's time goes to LPDDR4 simulations, so CI runs the tests in
parallel jobs: `SHARDS` in `scripts/select_tests.py` gives the simulations
jobs of their own (the behavioural Nexus ones split by test name) and puts
every other test, doc tests included, in `main`. Each test runs in exactly one
shard, whether the run is selective or full; the `main` job checks that
(`--check-shards`), so a new test in a module split by name fails CI until it
is given a shard. The workflow takes the shard list from the script.

The two gate-level LPDDR4 simulations (the PHY and controller as synthesized
for the Nexus device, 20 to 30 minutes each) run in `nightly.yml` (daily, and
on demand from the Actions tab), with the `full-tests` label, and before a
release, not on every pull request. Every pull request instead checks those
same two netlists against their RTL with the equivalence checker
(`tests/suite/test_lpddr4_formal.rs`, the `lpddr4-formal` shard, 5 to 10
minutes each): a synthesis change that alters what they compute fails there.

```bash
scripts/select_tests.py --list-shards               # shards of every run
scripts/select_tests.py --list-shards --nightly     # nightly-only shards
scripts/select_tests.py --all --shard main          # print a shard's commands
scripts/select_tests.py --shard lpddr4 --run        # run its part of a selection
scripts/select_tests.py --check-shards              # every test in one shard?
```

The simulations compile each design to a C++ library, cached by a hash of its
source in `~/.cache/skalp/compiled`. CI keeps that cache between runs (per
shard), so a design a change leaves alone is not compiled again; a gate-level
LPDDR4 design takes g++ over 15 minutes.

## Usage

### Running Tests Locally

```bash
# Run only the tests your change can affect (compared with origin/master)
scripts/select_tests.py          # print the commands
scripts/select_tests.py --run    # run them

# Run all tests
cargo test --workspace

# Run specific test suites
cargo test -p skalp-frontend --test parser_regression
cargo test -p skalp-frontend --test hir_builder_regression
cargo test --test golden_file_tests

# Update golden files
SKALP_UPDATE_GOLDEN=1 cargo test --test golden_file_tests

# Run with coverage
cargo tarpaulin --all-features --workspace
```

### Creating a Release

1. Update version in `Cargo.toml`
2. Update `CHANGELOG.md`
3. Commit changes
4. Create and push tag:
   ```bash
   git tag -a v0.2.0 -m "Release v0.2.0"
   git push origin v0.2.0
   ```
5. GitHub Actions will automatically:
   - Run all tests
   - Build binaries for all platforms
   - Create GitHub release
   - Upload binaries

### Badges

Add these to your README.md:

```markdown
![CI](https://github.com/YOUR_ORG/skalp/workflows/CI/badge.svg)
[![codecov](https://codecov.io/gh/YOUR_ORG/skalp/branch/main/graph/badge.svg)](https://codecov.io/gh/YOUR_ORG/skalp)
```

## Configuration

### Secrets Required

- `GITHUB_TOKEN` - Automatically provided by GitHub Actions
- `CARGO_TOKEN` - (Optional) For publishing to crates.io
- `CODECOV_TOKEN` - (Optional) For Codecov upload

### Caching

All workflows use caching to speed up builds:

- Cargo registry cache
- Cargo git cache
- Build target cache

Caches are keyed by `Cargo.lock` hash and OS.

## Test Suite Overview

### Parser Regression Tests
- **156 tests** covering all expression types
- Tests the exact parser bug that was fixed
- Located: `crates/skalp-frontend/tests/parser_regression.rs`

### HIR Builder Regression Tests
- **53 tests** covering entity declarations, implementations, expressions
- Located: `crates/skalp-frontend/tests/hir_builder_regression.rs`

### Golden File Tests
- **11 tests** with stored expected outputs
- Easy update via `SKALP_UPDATE_GOLDEN=1`
- Located: `tests/golden_file_tests.rs`

### End-to-End Tests
- **30 tests** covering all examples and stdlib components
- Full pipeline: Parse → HIR → MIR → Verilog
- Located: `tests/e2e_examples_test.rs`

## Troubleshooting

### Tests Failing in CI but Passing Locally

Check:
- Rust version (CI uses stable + beta)
- Environment differences
- File paths (use absolute paths in tests)

### Slow CI Builds

- Check if caches are working (cargo, and the compiled simulations)
- Look at which shard is the longest, and give its slowest tests a shard of
  their own (`SHARDS` in `scripts/select_tests.py`)

### Release Failures

- Ensure version tags follow `v*` format
- Check secrets are configured
- Verify `Cargo.toml` versions match tag

## Contributing

When adding new tests:

1. Add to appropriate test file (parser, HIR, golden, e2e)
2. Ensure tests pass locally: `cargo test --workspace`
3. Run format and clippy: `cargo fmt && cargo clippy`
4. Push and verify CI passes

## Maintenance

### Weekly Tasks
- Check for failed builds
- Review security audit results
- Update dependencies: `cargo update`

### Monthly Tasks
- Review coverage reports
- Update Rust version if needed
- Check for outdated actions versions

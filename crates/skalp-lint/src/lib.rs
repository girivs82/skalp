//! SKALP Linter - static checks for SKALP designs
//!
//! The lints read the HIR (High-level Intermediate Representation) of a
//! design, where every signal, port and variable still has its name and,
//! for declarations, its place in the source.
//!
//! | Lint | Default | Reports |
//! |---|---|---|
//! | `multiple_drivers` | deny | a signal or output driven from two places (two continuous assignments, or a continuous assignment and a clocked block) |
//! | `undriven_signal` | warn | a signal that is read but never written and has no initial value |
//! | `unused_signal` | warn | a signal that is never read |
//! | `unused_variable` | warn | a `let` that is never read |
//! | `unused_input` | warn | an input port the implementation never reads |
//! | `unused_function` | warn | a function nothing calls |
//! | `unused_parameter` | warn | a function parameter the body never reads |
//! | `implicit_truncation` | warn | an assignment that silently drops the high bits of a wider value |
//! | `deep_combinational` | warn | a register input or output reached through more than [`lints::hardware::MAX_COMBINATIONAL_DEPTH`] levels of logic |
//!
//! Names starting with `_` are exempt from the `unused_*` lints, as are
//! names the compiler generates (containing `__`). Clock-domain crossings
//! are checked by every build, not here.
//!
//! # Example
//!
//! ```no_run
//! use skalp_lint::{lint_file, LintContext};
//!
//! # fn main() -> anyhow::Result<()> {
//! let mut ctx = LintContext::new();
//! lint_file(std::path::Path::new("design.sk"), &mut ctx)?;
//! for diagnostic in ctx.diagnostics() {
//!     eprintln!("{diagnostic}");
//! }
//! # Ok(())
//! # }
//! ```

use indexmap::IndexMap;
use skalp_frontend::hir::{EntityId, Hir, HirEntity, HirImplementation};
use skalp_frontend::SourceSpan;
use std::collections::HashSet;
use std::fmt;
use std::path::{Path, PathBuf};

pub mod lints;
pub mod walk;

// ============================================================================
// Core Types
// ============================================================================

/// Lint severity level
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum LintLevel {
    /// Lint is disabled
    Allow,
    /// Emit warning but continue compilation
    Warn,
    /// Emit error and fail compilation
    Deny,
}

impl fmt::Display for LintLevel {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            LintLevel::Allow => write!(f, "allow"),
            LintLevel::Warn => write!(f, "warn"),
            LintLevel::Deny => write!(f, "deny"),
        }
    }
}

/// Individual lint definition
#[derive(Debug, Clone)]
pub struct Lint {
    /// Unique identifier for this lint (e.g., "unused_variable")
    pub name: &'static str,
    /// Human-readable description
    pub description: &'static str,
    /// Default severity level
    pub default_level: LintLevel,
}

impl Lint {
    pub const fn new(
        name: &'static str,
        description: &'static str,
        default_level: LintLevel,
    ) -> Self {
        Self {
            name,
            description,
            default_level,
        }
    }
}

/// Every lint, in the order `skalp lint --list` shows them
pub static ALL_LINTS: [&Lint; 9] = [
    &lints::drivers::MULTIPLE_DRIVERS,
    &lints::unused::UNDRIVEN_SIGNAL,
    &lints::unused::UNUSED_SIGNAL,
    &lints::unused::UNUSED_VARIABLE,
    &lints::unused::UNUSED_INPUT,
    &lints::unused::UNUSED_FUNCTION,
    &lints::unused::UNUSED_PARAMETER,
    &lints::types::IMPLICIT_TRUNCATION,
    &lints::hardware::DEEP_COMBINATIONAL,
];

/// Every lint, in the order `skalp lint --list` shows them
pub fn all_lints() -> &'static [&'static Lint] {
    &ALL_LINTS
}

/// The lint named `name`
pub fn find_lint(name: &str) -> Option<&'static Lint> {
    all_lints().iter().copied().find(|l| l.name == name)
}

/// Source location for diagnostics
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Span {
    pub file: String,
    pub line: usize,
    pub column: usize,
}

impl Span {
    /// The location of a HIR span, if it has a file
    pub fn from_source(span: &SourceSpan) -> Option<Self> {
        span.file.as_ref().map(|f| Span {
            file: f.display().to_string(),
            line: span.line,
            column: span.column,
        })
    }
}

impl fmt::Display for Span {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}:{}:{}", self.file, self.line, self.column)
    }
}

/// Lint diagnostic message
#[derive(Debug, Clone)]
pub struct Diagnostic {
    pub lint: &'static Lint,
    pub level: LintLevel,
    pub span: Option<Span>,
    pub message: String,
    pub suggestion: Option<String>,
}

impl fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let level_str = match self.level {
            LintLevel::Allow => return Ok(()), // Don't display allowed lints
            LintLevel::Warn => "warning",
            LintLevel::Deny => "error",
        };

        write!(f, "{}: {}", level_str, self.message)?;
        if let Some(ref span) = self.span {
            write!(f, "\n  --> {}", span)?;
        }
        if let Some(ref suggestion) = self.suggestion {
            write!(f, "\n  help: {}", suggestion)?;
        }
        write!(f, "\n  lint: {}", self.lint.name)?;

        Ok(())
    }
}

// ============================================================================
// Lint Context
// ============================================================================

/// Context for running lints
///
/// Manages lint configuration and collects diagnostics.
pub struct LintContext {
    /// Lint name -> severity level mapping
    lint_levels: IndexMap<String, LintLevel>,
    /// Collected diagnostics
    diagnostics: Vec<Diagnostic>,
}

impl LintContext {
    /// Create a new lint context with default configuration
    pub fn new() -> Self {
        Self {
            lint_levels: IndexMap::new(),
            diagnostics: Vec::new(),
        }
    }

    /// Set the level for a specific lint
    pub fn set_lint_level(&mut self, lint_name: String, level: LintLevel) {
        self.lint_levels.insert(lint_name, level);
    }

    /// Get the effective level for a lint
    pub fn get_lint_level(&self, lint: &Lint) -> LintLevel {
        self.lint_levels
            .get(lint.name)
            .copied()
            .unwrap_or(lint.default_level)
    }

    /// Emit a lint diagnostic
    pub fn emit_lint(&mut self, lint: &'static Lint, span: Option<Span>, message: String) {
        self.push(lint, span, message, None);
    }

    /// Emit a lint diagnostic with suggestion
    pub fn emit_lint_with_suggestion(
        &mut self,
        lint: &'static Lint,
        span: Option<Span>,
        message: String,
        suggestion: String,
    ) {
        self.push(lint, span, message, Some(suggestion));
    }

    fn push(
        &mut self,
        lint: &'static Lint,
        span: Option<Span>,
        message: String,
        suggestion: Option<String>,
    ) {
        let level = self.get_lint_level(lint);
        if level == LintLevel::Allow {
            return;
        }
        self.diagnostics.push(Diagnostic {
            lint,
            level,
            span,
            message,
            suggestion,
        });
    }

    /// Get all collected diagnostics
    pub fn diagnostics(&self) -> &[Diagnostic] {
        &self.diagnostics
    }

    /// Check if any errors were emitted
    pub fn has_errors(&self) -> bool {
        self.diagnostics.iter().any(|d| d.level == LintLevel::Deny)
    }

    /// Get count of warnings
    pub fn warning_count(&self) -> usize {
        self.diagnostics
            .iter()
            .filter(|d| d.level == LintLevel::Warn)
            .count()
    }

    /// Get count of errors
    pub fn error_count(&self) -> usize {
        self.diagnostics
            .iter()
            .filter(|d| d.level == LintLevel::Deny)
            .count()
    }

    /// Sort diagnostics by file, line and column, those without a location
    /// last
    pub fn sort(&mut self) {
        self.diagnostics.sort_by(|a, b| match (&a.span, &b.span) {
            (Some(x), Some(y)) => (&x.file, x.line, x.column).cmp(&(&y.file, y.line, y.column)),
            (Some(_), None) => std::cmp::Ordering::Less,
            (None, Some(_)) => std::cmp::Ordering::Greater,
            (None, None) => std::cmp::Ordering::Equal,
        });
    }
}

impl Default for LintContext {
    fn default() -> Self {
        Self::new()
    }
}

// ============================================================================
// Running the lints
// ============================================================================

/// Which parts of a design to lint
#[derive(Debug, Clone, Default)]
pub struct LintOptions {
    /// Lint only what is declared in this file (a design's HIR also holds
    /// the entities and functions it imports). `None` lints everything.
    pub file: Option<PathBuf>,
}

impl LintOptions {
    /// Lint only what `file` declares
    pub fn for_file(file: &Path) -> Self {
        Self {
            file: Some(file.to_path_buf()),
        }
    }

    /// Whether something declared at `span` is linted
    pub fn includes(&self, span: Option<&SourceSpan>) -> bool {
        let Some(wanted) = &self.file else {
            return true;
        };
        match span.and_then(|s| s.file.as_ref()) {
            Some(file) => same_file(file, wanted),
            // No location: generated by the compiler, not the user's to fix
            None => false,
        }
    }
}

fn same_file(a: &Path, b: &Path) -> bool {
    if a == b {
        return true;
    }
    match (a.canonicalize(), b.canonicalize()) {
        (Ok(x), Ok(y)) => x == y,
        _ => a.file_name() == b.file_name() && (a.ends_with(b) || b.ends_with(a)),
    }
}

/// An implementation to lint with its entity
pub struct Unit<'a> {
    pub entity: &'a HirEntity,
    pub imp: &'a HirImplementation,
}

/// The implementations `options` asks to lint. A generic entity is linted
/// once: as written if the design still holds it, otherwise through its
/// first specialization.
pub fn units<'a>(hir: &'a Hir, options: &LintOptions) -> Vec<Unit<'a>> {
    let by_id: std::collections::HashMap<EntityId, &HirEntity> =
        hir.entities.iter().map(|e| (e.id, e)).collect();
    let names: HashSet<&str> = hir.entities.iter().map(|e| e.name.as_str()).collect();
    let mut specialized_seen = HashSet::new();
    let mut out = Vec::new();
    for imp in &hir.implementations {
        let Some(entity) = by_id.get(&imp.entity).copied() else {
            continue;
        };
        if !options.includes(entity.span.as_ref()) {
            continue;
        }
        if let Some(original) = &entity.specialized_from {
            if names.contains(original.as_str()) || !specialized_seen.insert(original.clone()) {
                continue;
            }
        }
        out.push(Unit { entity, imp });
    }
    out
}

/// Run all lints on `hir`
pub fn run_lints(hir: &Hir, options: &LintOptions, ctx: &mut LintContext) {
    let units = units(hir, options);
    lints::drivers::check(hir, &units, ctx);
    lints::unused::check(hir, &units, options, ctx);
    lints::types::check(hir, &units, ctx);
    lints::hardware::check(hir, &units, ctx);
    ctx.sort();
}

/// Lint the design in `path`, with what it imports, linting only `path`'s
/// own declarations
pub fn lint_file(path: &Path, ctx: &mut LintContext) -> anyhow::Result<()> {
    let context = skalp_frontend::parse_and_build_compilation_context(path)?;
    run_lints(&context.main_hir, &LintOptions::for_file(path), ctx);
    Ok(())
}

// ============================================================================
// Tests
// ============================================================================

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_lint_context_creation() {
        let ctx = LintContext::new();
        assert_eq!(ctx.diagnostics().len(), 0);
        assert!(!ctx.has_errors());
    }

    static TEST_LINT: Lint = Lint {
        name: "test_lint",
        description: "test lint",
        default_level: LintLevel::Warn,
    };

    #[test]
    fn test_lint_level_configuration() {
        let mut ctx = LintContext::new();
        ctx.set_lint_level("unused_variable".to_string(), LintLevel::Deny);

        assert_eq!(
            ctx.get_lint_level(&lints::unused::UNUSED_VARIABLE),
            LintLevel::Deny
        );
    }

    #[test]
    fn test_emit_lint() {
        let mut ctx = LintContext::new();

        ctx.emit_lint(&TEST_LINT, None, "test message".to_string());

        assert_eq!(ctx.diagnostics().len(), 1);
        assert_eq!(ctx.warning_count(), 1);
        assert_eq!(ctx.error_count(), 0);
    }

    #[test]
    fn every_lint_is_listed_once() {
        let mut names = HashSet::new();
        for lint in all_lints() {
            assert!(names.insert(lint.name), "{} listed twice", lint.name);
            assert_eq!(find_lint(lint.name).unwrap().name, lint.name);
        }
    }
}

//! Package management for SKALP
//!
//! This crate provides dependency resolution, package downloading, and caching
//! for the SKALP hardware description language.

pub mod cache;
pub mod error;
pub mod git;
pub mod lockfile;
pub mod project;
pub mod registry;
pub mod resolver;
pub mod source;

pub use cache::CachedPackageInfo;
pub use error::{PackageError, Result};
pub use lockfile::Lockfile;
pub use project::{
    has_dependencies, resolve_project, ResolveOptions, ResolvedPackage, ResolvedProject, Update,
};
pub use registry::{PackageMetadata, RegistryClient, VersionInfo};
pub use resolver::Resolver;
pub use source::{PackageSource, SourceKind};

use std::path::PathBuf;

/// Package registry configuration
#[derive(Debug, Clone)]
pub struct RegistryConfig {
    /// Registry URL
    pub url: String,
    /// Cache directory
    pub cache_dir: PathBuf,
}

impl Default for RegistryConfig {
    fn default() -> Self {
        let cache_dir = dirs::cache_dir()
            .unwrap_or_else(|| PathBuf::from(".skalp-cache"))
            .join("skalp");

        Self {
            url: "https://registry.skalp.dev".to_string(),
            cache_dir,
        }
    }
}

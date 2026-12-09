//! Dependency resolution algorithm

use crate::cache::Cache;
use crate::error::{PackageError, Result};
use crate::git::GitFetcher;
use crate::lockfile::Lockfile;
use crate::project::{resolve_graph, PackageManifest, ResolveOptions};
use crate::registry::RegistryClient;
use crate::source::{PackageSource, SourceKind};
use crate::RegistryConfig;
use skalp_manifest::Manifest;
use std::path::PathBuf;

/// Dependency resolver
pub struct Resolver {
    /// Registry configuration
    registry: RegistryConfig,
    /// Package cache
    cache: Cache,
    /// Registry client
    registry_client: Option<RegistryClient>,
    /// Root manifest being resolved
    root_manifest: Option<Manifest>,
    /// Directory of the root manifest
    root: Option<PathBuf>,
}

impl Resolver {
    /// Create a new resolver with the given configuration
    pub fn new(registry: RegistryConfig) -> Self {
        let cache = Cache::new(registry.cache_dir.clone());
        let registry_client = RegistryClient::new(registry.url.clone()).ok();
        Self {
            registry,
            cache,
            registry_client,
            root_manifest: None,
            root: None,
        }
    }

    /// Set the root manifest
    pub fn with_manifest(mut self, manifest: Manifest) -> Self {
        self.root_manifest = Some(manifest);
        self
    }

    /// Set the directory the root manifest is in: relative path
    /// dependencies start there (default: the current directory)
    pub fn with_root(mut self, root: PathBuf) -> Self {
        self.root = Some(root);
        self
    }

    /// Resolve the dependency graph of the root manifest, fetching packages
    /// the cache does not hold, and return its lockfile
    pub fn resolve(&self) -> Result<Lockfile> {
        let manifest = self
            .root_manifest
            .as_ref()
            .ok_or_else(|| PackageError::ResolutionFailed("No manifest provided".to_string()))?;
        let root = match &self.root {
            Some(root) => root.clone(),
            None => std::env::current_dir()?,
        };
        let options = ResolveOptions {
            cache_dir: Some(self.registry.cache_dir.clone()),
            ..ResolveOptions::from_env()
        };
        let (_, lock) = resolve_graph(&root, &PackageManifest::from(manifest), &options, None)?;
        lock.validate()?;
        Ok(lock)
    }

    /// Check if the cache has a package
    pub fn is_cached(&self, source: &PackageSource) -> bool {
        self.cache.is_cached(source)
    }

    /// Get the cache directory
    pub fn cache_dir(&self) -> &PathBuf {
        &self.registry.cache_dir
    }

    /// Download and cache a package if needed
    pub fn ensure_package(&self, source: &PackageSource) -> Result<PathBuf> {
        // Check if already cached
        if self.cache.is_cached(source) {
            return Ok(self.cache.package_dir(source));
        }

        // Download based on source type
        match &source.kind {
            SourceKind::Registry { version } => self.download_from_registry(&source.name, version),
            SourceKind::Git { url, commit, .. } => {
                let git = GitFetcher::new(&self.registry.cache_dir, false);
                let commit = match commit {
                    Some(commit) => commit.clone(),
                    None => git.resolve(
                        url,
                        &source
                            .git_reference()
                            .expect("a git source has a git reference"),
                    )?,
                };
                git.checkout(url, &commit)
            }
            SourceKind::Path { path } => {
                // Just use the local path
                Ok(path.clone())
            }
        }
    }

    /// Download a package from the registry
    fn download_from_registry(&self, name: &str, version: &str) -> Result<PathBuf> {
        let client = self.registry_client.as_ref().ok_or_else(|| {
            PackageError::DownloadFailed("Registry client not initialized".to_string())
        })?;

        // Parse version requirement
        let version_req = semver::VersionReq::parse(version).map_err(|e| {
            PackageError::InvalidSource(format!("Invalid version requirement: {}", e))
        })?;

        // Resolve to specific version
        let version_info = client.resolve_version(name, &version_req)?;

        // Download to temporary directory first
        let temp_dir = tempfile::tempdir().map_err(|e| {
            PackageError::DownloadFailed(format!("Failed to create temp directory: {}", e))
        })?;

        let result = client.download_package(&version_info, temp_dir.path())?;

        // Create package source for caching
        let source = PackageSource::registry(name, &version_info.version);

        // Store in cache
        self.cache.store(&source, &result.path)?;

        Ok(self.cache.package_dir(&source))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source::SourceKind;
    use semver::Version;
    use skalp_manifest::{Dependency, DependencySpec, Package};
    use std::collections::HashMap;

    fn create_test_manifest() -> Manifest {
        Manifest {
            package: Package {
                name: "test-project".to_string(),
                version: Version::new(1, 0, 0),
                authors: vec![],
                description: None,
                documentation: None,
                homepage: None,
                repository: None,
                license: None,
                keywords: vec![],
                categories: vec![],
                skalp: None,
                edition: None,
            },
            dependencies: HashMap::new(),
            dev_dependencies: HashMap::new(),
            lib: None,
            build: None,
            features: HashMap::new(),
            workspace: None,
            patch: HashMap::new(),
            replace: HashMap::new(),
        }
    }

    #[test]
    fn test_resolver_creation() {
        let config = RegistryConfig::default();
        let resolver = Resolver::new(config);

        assert!(resolver.root_manifest.is_none());
    }

    #[test]
    fn test_resolve_empty_manifest() {
        let config = RegistryConfig::default();
        let manifest = create_test_manifest();
        let resolver = Resolver::new(config).with_manifest(manifest);

        let lockfile = resolver.resolve().unwrap();
        assert_eq!(lockfile.packages.len(), 0);
    }

    #[test]
    fn test_resolve_path_dependency() {
        let temp = tempfile::TempDir::new().unwrap();
        let lib = temp.path().join("lib");
        std::fs::create_dir_all(lib.join("src")).unwrap();
        std::fs::write(
            lib.join("skalp.toml"),
            "[package]\nname = \"local-lib\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        let app = temp.path().join("app");
        std::fs::create_dir_all(&app).unwrap();

        let mut manifest = create_test_manifest();
        manifest.dependencies.insert(
            "local-lib".to_string(),
            DependencySpec::Detailed(Dependency {
                version: None,
                git: None,
                branch: None,
                tag: None,
                revision: None,
                path: Some("../lib".to_string()),
                registry: None,
                features: vec![],
                default_features: true,
                optional: false,
                package: None,
            }),
        );

        let config = RegistryConfig {
            cache_dir: temp.path().join("cache"),
            ..RegistryConfig::default()
        };
        let resolver = Resolver::new(config).with_manifest(manifest).with_root(app);
        let lockfile = resolver.resolve().unwrap();

        assert_eq!(lockfile.packages.len(), 1);
        let locked = lockfile.get_package("local-lib").unwrap();
        assert!(matches!(
            &locked.source_kind,
            SourceKind::Path { path } if path == std::path::Path::new("../lib")
        ));
    }
}

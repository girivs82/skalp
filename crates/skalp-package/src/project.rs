//! Resolving a project's dependency graph to packages on disk
//!
//! [`resolve_project`] reads `skalp.toml` at a project root, follows its
//! dependencies (and theirs) to local paths, git repositories and the
//! registry, fetches what the cache does not hold, and records the result
//! in `skalp.lock` beside the manifest. A git dependency stays at the
//! commit the lockfile records until it is updated (`skalp update`), so a
//! branch that moves on does not change a build by itself.
//!
//! Each package is known by its package name. Code imports a dependency by
//! its *import name*: the `[lib] name` of the dependency's manifest, else
//! the dependency's key in `[dependencies]`, with `-` read as `_`; a
//! dependency renamed with `package = "..."` is imported by its key.

use crate::cache::Cache;
use crate::error::{PackageError, Result};
use crate::git::GitFetcher;
use crate::lockfile::{LockedPackage, Lockfile, LockfileMetadata};
use crate::registry::RegistryClient;
use crate::source::{GitReference, PackageSource, SourceKind};
use crate::RegistryConfig;
use indexmap::IndexMap;
use skalp_manifest::DependencySpec;
use std::collections::{HashMap, VecDeque};
use std::path::{Path, PathBuf};

/// The manifest of a project or package
pub const MANIFEST_FILE: &str = "skalp.toml";
/// The lockfile beside it
pub const LOCKFILE_FILE: &str = "skalp.lock";

/// Which locked git and registry packages to resolve again
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub enum Update {
    /// Keep what the lockfile records
    #[default]
    None,
    /// Resolve every package again
    All,
    /// Resolve these packages again (by package name)
    Packages(Vec<String>),
}

/// How to resolve a project
#[derive(Debug, Clone, Default)]
pub struct ResolveOptions {
    /// Never use the network: everything must be in the cache
    pub offline: bool,
    /// Packages to resolve again rather than take from the lockfile
    pub update: Update,
    /// The package cache (default: the user's cache directory, or
    /// `SKALP_CACHE_DIR`)
    pub cache_dir: Option<PathBuf>,
}

impl ResolveOptions {
    /// Options from the environment: `SKALP_OFFLINE=1` works offline and
    /// `SKALP_CACHE_DIR` moves the package cache
    pub fn from_env() -> Self {
        Self {
            offline: std::env::var("SKALP_OFFLINE")
                .map(|v| !v.is_empty() && v != "0")
                .unwrap_or(false),
            update: Update::None,
            cache_dir: std::env::var_os("SKALP_CACHE_DIR").map(PathBuf::from),
        }
    }
}

/// A project with its dependency graph resolved to directories
#[derive(Debug, Clone)]
pub struct ResolvedProject {
    /// The project root (where `skalp.toml` is)
    pub root: PathBuf,
    /// The project's direct dependencies: import name to package name
    pub dependencies: IndexMap<String, String>,
    /// Every package of the graph, by package name
    pub packages: IndexMap<String, ResolvedPackage>,
}

/// A dependency package on disk
#[derive(Debug, Clone)]
pub struct ResolvedPackage {
    /// Package name
    pub name: String,
    /// Where it came from, with a git commit or registry version resolved
    pub source: PackageSource,
    /// Its root directory
    pub root: PathBuf,
    /// The directory its modules resolve in: the directory of its library
    /// file (`[lib] path`, default `src/lib.sk`), or its root when it has
    /// no `src` directory
    pub module_dir: PathBuf,
    /// Its library file, if it has one: what `use dep::Name` reads
    pub lib_file: Option<PathBuf>,
    /// Extra source directories (`[build] src_dirs`)
    pub src_dirs: Vec<PathBuf>,
    /// Its `[lib] name`, if its manifest gives one
    pub lib_name: Option<String>,
    /// Its own dependencies: import name to package name
    pub dependencies: IndexMap<String, String>,
}

impl ResolvedProject {
    /// The package whose root holds `file`, if a dependency's does (the
    /// deepest one, for packages inside others)
    pub fn package_containing(&self, file: &Path) -> Option<&ResolvedPackage> {
        let file = canonical(file);
        self.packages
            .values()
            .filter(|p| file.starts_with(&p.root))
            .max_by_key(|p| p.root.components().count())
    }
}

/// What a `skalp.toml` says that resolution needs. Read leniently: a
/// manifest need not be a full package manifest (projects may use
/// `[project]` rather than `[package]`)
#[derive(Debug, Clone, Default)]
pub(crate) struct PackageManifest {
    name: Option<String>,
    lib_name: Option<String>,
    lib_path: Option<String>,
    src_dirs: Vec<String>,
    /// Dependencies enabled by default (optional ones only when a default
    /// feature names them)
    dependencies: Vec<(String, DependencySpec)>,
    /// `[replace]`: name to replacement (honoured at the root only)
    replace: HashMap<String, DependencySpec>,
    /// `[patch."<git url>"]`: url to name to replacement (root only)
    patch: HashMap<String, HashMap<String, DependencySpec>>,
}

impl From<&skalp_manifest::Manifest> for PackageManifest {
    fn from(manifest: &skalp_manifest::Manifest) -> Self {
        let default_features = manifest
            .features
            .get("default")
            .cloned()
            .unwrap_or_default();
        let mut dependencies: Vec<(String, DependencySpec)> = manifest
            .get_dependencies_with_features(&default_features)
            .into_iter()
            .map(|(name, spec)| (name, spec.clone()))
            .collect();
        // HashMap order is arbitrary; resolve in a stable one
        dependencies.sort_by(|a, b| a.0.cmp(&b.0));
        Self {
            name: Some(manifest.package.name.clone()),
            lib_name: manifest.lib.as_ref().and_then(|l| l.name.clone()),
            lib_path: manifest.lib.as_ref().and_then(|l| l.path.clone()),
            src_dirs: manifest
                .build
                .as_ref()
                .map(|b| b.src_dirs.clone())
                .unwrap_or_default(),
            dependencies,
            replace: manifest.replace.clone(),
            patch: manifest.patch.clone(),
        }
    }
}

impl PackageManifest {
    /// Read the manifest in `dir`, if there is one
    fn load(dir: &Path) -> Result<Option<Self>> {
        let path = dir.join(MANIFEST_FILE);
        if !path.exists() {
            return Ok(None);
        }
        let text = std::fs::read_to_string(&path)?;
        let value: toml::Value = toml::from_str(&text)
            .map_err(|e| PackageError::Parse(format!("{}: {e}", path.display())))?;
        let table = |key: &str| value.get(key).and_then(toml::Value::as_table);
        let string = |section: &str, key: &str| {
            table(section)
                .and_then(|t| t.get(key))
                .and_then(toml::Value::as_str)
                .map(str::to_string)
        };
        let specs = |t: Option<&toml::value::Table>| -> Result<Vec<(String, DependencySpec)>> {
            let mut out = Vec::new();
            for (name, spec) in t.into_iter().flatten() {
                let spec: DependencySpec = spec.clone().try_into().map_err(|e| {
                    PackageError::Parse(format!("{}: dependency `{name}`: {e}", path.display()))
                })?;
                spec.validate(name)?;
                out.push((name.clone(), spec));
            }
            Ok(out)
        };

        let default_features: Vec<String> = table("features")
            .and_then(|f| f.get("default"))
            .and_then(toml::Value::as_array)
            .map(|a| {
                a.iter()
                    .filter_map(toml::Value::as_str)
                    .map(str::to_string)
                    .collect()
            })
            .unwrap_or_default();
        let dependencies = specs(table("dependencies"))?
            .into_iter()
            .filter(|(name, spec)| !spec.is_optional() || default_features.contains(name))
            .collect();
        let replace = specs(table("replace"))?.into_iter().collect();
        let mut patch = HashMap::new();
        for (url, entries) in table("patch").into_iter().flatten() {
            let entries = specs(entries.as_table())?.into_iter().collect();
            patch.insert(url.clone(), entries);
        }

        Ok(Some(Self {
            name: string("package", "name").or_else(|| string("project", "name")),
            lib_name: string("lib", "name"),
            lib_path: string("lib", "path"),
            src_dirs: table("build")
                .and_then(|b| b.get("src_dirs"))
                .and_then(toml::Value::as_array)
                .map(|a| {
                    a.iter()
                        .filter_map(toml::Value::as_str)
                        .map(str::to_string)
                        .collect()
                })
                .unwrap_or_default(),
            dependencies,
            replace,
            patch,
        }))
    }

    /// `spec` for the dependency `name`, after the root's `[replace]` and
    /// `[patch]` sections
    fn override_of(&self, name: &str, spec: &DependencySpec) -> DependencySpec {
        if let Some(replacement) = self.replace.get(name) {
            return replacement.clone();
        }
        if let DependencySpec::Detailed(dep) = spec {
            if let Some(patched) = dep
                .git
                .as_ref()
                .and_then(|url| self.patch.get(url))
                .and_then(|entries| entries.get(name))
            {
                return patched.clone();
            }
        }
        spec.clone()
    }
}

/// Whether `root` has a manifest that declares dependencies
pub fn has_dependencies(root: &Path) -> Result<bool> {
    Ok(PackageManifest::load(root)?
        .map(|m| !m.dependencies.is_empty())
        .unwrap_or(false))
}

/// Resolve the dependencies of the project at `root`, fetching what is
/// missing, and write `skalp.lock` when it changes
pub fn resolve_project(root: &Path, options: &ResolveOptions) -> Result<ResolvedProject> {
    let root = canonical(root);
    let manifest = PackageManifest::load(&root)?.ok_or_else(|| {
        PackageError::ResolutionFailed(format!("no {MANIFEST_FILE} in {}", root.display()))
    })?;
    let lock_path = root.join(LOCKFILE_FILE);
    let old_lock = if lock_path.exists() {
        Some(Lockfile::load(&lock_path)?)
    } else {
        None
    };
    let (project, lock) = resolve_graph(&root, &manifest, options, old_lock.as_ref())?;
    let unchanged = old_lock
        .as_ref()
        .is_some_and(|old| same_packages(old, &lock));
    if !unchanged {
        lock.save(&lock_path)?;
    }
    Ok(project)
}

/// Resolve the dependency graph of the package at `root` described by
/// `manifest`, keeping what `old_lock` records unless updating; returns the
/// graph and its lockfile
pub(crate) fn resolve_graph(
    root: &Path,
    manifest: &PackageManifest,
    options: &ResolveOptions,
    old_lock: Option<&Lockfile>,
) -> Result<(ResolvedProject, Lockfile)> {
    let root = canonical(root);
    let cache_dir = options
        .cache_dir
        .clone()
        .unwrap_or_else(|| RegistryConfig::default().cache_dir);
    let mut graph = Graph {
        project_root: root.clone(),
        options,
        old_lock,
        git: GitFetcher::new(&cache_dir, options.offline),
        cache_dir,
        packages: IndexMap::new(),
        requested: HashMap::new(),
    };

    // Breadth first: each entry is (who asks, their key for it, the spec,
    // the directory a relative path starts from)
    let mut queue: VecDeque<(Option<String>, String, DependencySpec, PathBuf)> = manifest
        .dependencies
        .iter()
        .map(|(key, spec)| {
            (
                None,
                key.clone(),
                manifest.override_of(key, spec),
                root.clone(),
            )
        })
        .collect();
    let mut root_dependencies = IndexMap::new();
    while let Some((parent, key, spec, base)) = queue.pop_front() {
        let (name, import_name, newly_added) = graph.add(&key, &spec, &base)?;
        match &parent {
            None => {
                root_dependencies.insert(import_name, name.clone());
            }
            Some(parent) => {
                graph.packages[parent]
                    .dependencies
                    .insert(import_name, name.clone());
            }
        }
        if let Some(package_manifest) = newly_added {
            let package_root = graph.packages[&name].root.clone();
            for (dep_key, dep_spec) in &package_manifest.dependencies {
                // Overrides come from the root manifest alone
                queue.push_back((
                    Some(name.clone()),
                    dep_key.clone(),
                    manifest.override_of(dep_key, dep_spec),
                    package_root.clone(),
                ));
            }
        }
    }
    check_cycles(&graph.packages)?;

    let lock = graph.lockfile(manifest.name.clone());
    Ok((
        ResolvedProject {
            root,
            dependencies: root_dependencies,
            packages: graph.packages,
        },
        lock,
    ))
}

/// The dependency graph being built
struct Graph<'a> {
    project_root: PathBuf,
    options: &'a ResolveOptions,
    old_lock: Option<&'a Lockfile>,
    git: GitFetcher,
    cache_dir: PathBuf,
    packages: IndexMap<String, ResolvedPackage>,
    /// The source each package was first asked for, before resolution, to
    /// catch a package asked for from two different places
    requested: HashMap<String, PackageSource>,
}

impl Graph<'_> {
    /// Add the dependency `key` with `spec`, a path in which starts at
    /// `base`. Returns its package name, its import name, and its manifest
    /// when the package is new to the graph
    fn add(
        &mut self,
        key: &str,
        spec: &DependencySpec,
        base: &Path,
    ) -> Result<(String, String, Option<PackageManifest>)> {
        let (name, renamed, request) = requested_source(key, spec, base)?;
        if let Some(earlier) = self.requested.get(&name) {
            if *earlier != request {
                return Err(PackageError::ResolutionFailed(format!(
                    "package `{name}` is required from two sources: {} and {}",
                    describe_source(earlier),
                    describe_source(&request)
                )));
            }
            let lib_name = self.packages[&name].lib_name.clone();
            let import = import_name(key, renamed, lib_name.as_deref());
            return Ok((name, import, None));
        }

        let (source, root) = self.materialize(&name, &request)?;
        let root = canonical(&root);
        let manifest = PackageManifest::load(&root)?.unwrap_or_default();
        if let Some(declared) = &manifest.name {
            if *declared != name {
                return Err(PackageError::ResolutionFailed(format!(
                    "dependency `{key}` at {} is package `{declared}`, not `{name}`{}",
                    describe_source(&request),
                    if renamed {
                        ""
                    } else {
                        " (to use it under another name, write `package = \"...\"`)"
                    }
                )));
            }
        }

        let module_dir = match &manifest.lib_path {
            Some(lib) => root
                .join(lib)
                .parent()
                .map(Path::to_path_buf)
                .unwrap_or_else(|| root.clone()),
            None if root.join("src").is_dir() => root.join("src"),
            None => root.clone(),
        };
        let lib_file = match &manifest.lib_path {
            Some(lib) => Some(root.join(lib)).filter(|p| p.exists()),
            None => ["lib.sk", "lib.skh"]
                .iter()
                .map(|f| module_dir.join(f))
                .find(|p| p.exists()),
        };
        let import = import_name(key, renamed, manifest.lib_name.as_deref());
        self.packages.insert(
            name.clone(),
            ResolvedPackage {
                name: name.clone(),
                source,
                src_dirs: manifest.src_dirs.iter().map(|d| root.join(d)).collect(),
                lib_name: manifest.lib_name.clone(),
                root,
                module_dir,
                lib_file,
                dependencies: IndexMap::new(),
            },
        );
        self.requested.insert(name.clone(), request);
        Ok((name, import, Some(manifest)))
    }

    /// Fetch or locate the package `name` from `request`; returns the
    /// resolved source and its directory
    fn materialize(&self, name: &str, request: &PackageSource) -> Result<(PackageSource, PathBuf)> {
        match &request.kind {
            SourceKind::Path { path } => {
                if !path.is_dir() {
                    return Err(PackageError::ResolutionFailed(format!(
                        "path dependency `{name}`: {} is not a directory",
                        path.display()
                    )));
                }
                // Lock the path relative to the project, so the lockfile
                // reads the same on every machine
                let locked = path
                    .strip_prefix(&self.project_root)
                    .map(Path::to_path_buf)
                    .unwrap_or_else(|_| relative_to(path, &self.project_root));
                Ok((PackageSource::path(name, locked), path.clone()))
            }
            SourceKind::Git { url, .. } => {
                let reference = request
                    .git_reference()
                    .expect("a git source has a git reference");
                let commit = match self.locked(name, request) {
                    Some(SourceKind::Git {
                        commit: Some(commit),
                        ..
                    }) => commit,
                    _ => self.git.resolve(url, &reference)?,
                };
                let dir = self.git.checkout(url, &commit)?;
                let mut source = request.clone();
                if let SourceKind::Git { commit: c, .. } = &mut source.kind {
                    *c = Some(commit);
                }
                Ok((source, dir))
            }
            SourceKind::Registry { version } => {
                let requirement = match self.locked(name, request) {
                    Some(SourceKind::Registry { version: exact }) => format!("={exact}"),
                    _ => version.clone(),
                };
                let (exact, dir) = self.fetch_registry(name, &requirement)?;
                Ok((PackageSource::registry(name, exact), dir))
            }
        }
    }

    /// What the lockfile records for `name`, if it was locked from the same
    /// request and is not being updated
    fn locked(&self, name: &str, request: &PackageSource) -> Option<SourceKind> {
        let updating = match &self.options.update {
            Update::None => false,
            Update::All => true,
            Update::Packages(names) => names.iter().any(|n| n == name),
        };
        if updating {
            return None;
        }
        let locked = self.old_lock?.get_package(name)?;
        let same_request = match (&locked.source_kind, &request.kind) {
            (
                SourceKind::Git {
                    url: lu,
                    branch: lb,
                    tag: lt,
                    rev: lr,
                    ..
                },
                SourceKind::Git {
                    url,
                    branch,
                    tag,
                    rev,
                    ..
                },
            ) => lu == url && lb == branch && lt == tag && lr == rev,
            (SourceKind::Registry { version: exact }, SourceKind::Registry { version: req }) => {
                let exact = semver::Version::parse(exact).ok();
                let req = semver::VersionReq::parse(req).ok();
                matches!((exact, req), (Some(v), Some(r)) if r.matches(&v))
            }
            _ => false,
        };
        same_request.then(|| locked.source_kind.clone())
    }

    /// Download `name` matching `requirement` from the registry, unless the
    /// cache holds it; returns the exact version and its directory
    fn fetch_registry(&self, name: &str, requirement: &str) -> Result<(String, PathBuf)> {
        let cache = Cache::new(self.cache_dir.clone());
        // An exact requirement the cache already satisfies needs no network
        if let Some(exact) = requirement.strip_prefix('=') {
            let source = PackageSource::registry(name, exact);
            if cache.is_cached(&source) {
                return Ok((exact.to_string(), cache.package_dir(&source)));
            }
        }
        if self.options.offline {
            return Err(PackageError::DownloadFailed(format!(
                "`{name}` {requirement} is not in the cache, and fetching is off (offline)"
            )));
        }
        let url = RegistryConfig::default().url;
        let name = name.to_string();
        let requirement = requirement.to_string();
        // The blocking HTTP client must not run on an async runtime's
        // thread (the language server's), so it gets a thread of its own
        std::thread::scope(|scope| {
            scope
                .spawn(|| -> Result<(String, PathBuf)> {
                    let client = RegistryClient::new(url)?;
                    let req = semver::VersionReq::parse(&requirement).map_err(|e| {
                        PackageError::InvalidSource(format!(
                            "`{name}`: invalid version requirement `{requirement}`: {e}"
                        ))
                    })?;
                    let info = client.resolve_version(&name, &req)?;
                    let source = PackageSource::registry(&name, &info.version);
                    if !cache.is_cached(&source) {
                        let staging = tempfile::tempdir()?;
                        let downloaded = client.download_package(&info, staging.path())?;
                        cache.store(&source, &downloaded.path)?;
                    }
                    Ok((info.version.clone(), cache.package_dir(&source)))
                })
                .join()
                .map_err(|_| PackageError::DownloadFailed("registry download panicked".into()))?
        })
    }

    /// The lockfile for the graph
    fn lockfile(&self, root_name: Option<String>) -> Lockfile {
        let mut lock = Lockfile::new();
        let mut names: Vec<&String> = self.packages.keys().collect();
        names.sort();
        for name in names {
            let package = &self.packages[name];
            let mut dependencies: Vec<String> = package.dependencies.values().cloned().collect();
            dependencies.sort();
            dependencies.dedup();
            lock.add_package(LockedPackage::new(
                package.source.clone(),
                dependencies,
                None,
            ));
        }
        lock.metadata = Some(LockfileMetadata {
            generated: chrono::Utc::now().to_rfc3339(),
            root: root_name.unwrap_or_default(),
        });
        lock
    }
}

/// The package name a dependency asks for, whether it renames it, and its
/// source before resolution
fn requested_source(
    key: &str,
    spec: &DependencySpec,
    base: &Path,
) -> Result<(String, bool, PackageSource)> {
    match spec {
        DependencySpec::Simple(version) => Ok((
            key.to_string(),
            false,
            PackageSource::registry(key, version),
        )),
        DependencySpec::Detailed(dep) => {
            let renamed = dep.package.is_some();
            let name = dep.package.clone().unwrap_or_else(|| key.to_string());
            // `DependencySpec::validate` has checked there is one source
            let source = if let Some(path) = &dep.path {
                PackageSource::path(&name, canonical(&base.join(path)))
            } else if let Some(url) = &dep.git {
                let reference = if let Some(b) = &dep.branch {
                    GitReference::Branch(b.clone())
                } else if let Some(t) = &dep.tag {
                    GitReference::Tag(t.clone())
                } else if let Some(r) = &dep.revision {
                    GitReference::Rev(r.clone())
                } else {
                    GitReference::DefaultBranch
                };
                // A relative URL is a local repository, relative to the
                // manifest that names it
                let url = if is_relative_local_url(url) {
                    canonical(&base.join(url)).display().to_string()
                } else {
                    url.clone()
                };
                PackageSource::git(&name, url, reference)
            } else if let Some(version) = &dep.version {
                PackageSource::registry(&name, version)
            } else {
                return Err(PackageError::InvalidSource(format!(
                    "dependency `{key}` must give `version`, `git` or `path`"
                )));
            };
            Ok((name, renamed, source))
        }
    }
}

/// The name code imports a dependency by
fn import_name(key: &str, renamed: bool, lib_name: Option<&str>) -> String {
    match lib_name {
        Some(lib) if !renamed => lib,
        _ => key,
    }
    .replace('-', "_")
}

/// Whether a git URL is a relative path to a local repository
fn is_relative_local_url(url: &str) -> bool {
    !url.contains("://") && !url.contains('@') && !Path::new(url).is_absolute()
}

fn describe_source(source: &PackageSource) -> String {
    match &source.kind {
        SourceKind::Path { path } => format!("path {}", path.display()),
        SourceKind::Registry { version } => format!("registry version {version}"),
        SourceKind::Git {
            url,
            branch,
            tag,
            rev,
            ..
        } => {
            let at = branch
                .as_ref()
                .map(|b| format!(" branch {b}"))
                .or_else(|| tag.as_ref().map(|t| format!(" tag {t}")))
                .or_else(|| rev.as_ref().map(|r| format!(" rev {r}")))
                .unwrap_or_default();
            format!("git {url}{at}")
        }
    }
}

/// Packages may not depend on each other in a cycle
fn check_cycles(packages: &IndexMap<String, ResolvedPackage>) -> Result<()> {
    #[derive(Clone, Copy, PartialEq)]
    enum Mark {
        Visiting,
        Done,
    }
    fn visit(
        name: &str,
        packages: &IndexMap<String, ResolvedPackage>,
        marks: &mut HashMap<String, Mark>,
        path: &mut Vec<String>,
    ) -> Result<()> {
        match marks.get(name) {
            Some(Mark::Done) => return Ok(()),
            Some(Mark::Visiting) => {
                let start = path.iter().position(|p| p == name).unwrap_or(0);
                let mut cycle = path[start..].to_vec();
                cycle.push(name.to_string());
                return Err(PackageError::CircularDependency(cycle.join(" -> ")));
            }
            None => {}
        }
        marks.insert(name.to_string(), Mark::Visiting);
        path.push(name.to_string());
        for dep in packages[name].dependencies.values() {
            visit(dep, packages, marks, path)?;
        }
        path.pop();
        marks.insert(name.to_string(), Mark::Done);
        Ok(())
    }
    let mut marks = HashMap::new();
    for name in packages.keys() {
        visit(name, packages, &mut marks, &mut Vec::new())?;
    }
    Ok(())
}

/// Whether two lockfiles lock the same packages (their metadata aside)
fn same_packages(a: &Lockfile, b: &Lockfile) -> bool {
    let key = |p: &LockedPackage| {
        (
            p.name.clone(),
            toml::to_string(&p.source_kind).unwrap_or_default(),
            p.dependencies.clone(),
        )
    };
    let mut ka: Vec<_> = a.packages.iter().map(key).collect();
    let mut kb: Vec<_> = b.packages.iter().map(key).collect();
    ka.sort();
    kb.sort();
    ka == kb
}

/// `path` made canonical when it exists
fn canonical(path: &Path) -> PathBuf {
    path.canonicalize().unwrap_or_else(|_| path.to_path_buf())
}

/// `path` relative to `base`, both absolute
fn relative_to(path: &Path, base: &Path) -> PathBuf {
    let path: Vec<_> = path.components().collect();
    let base: Vec<_> = base.components().collect();
    let common = path.iter().zip(&base).take_while(|(a, b)| a == b).count();
    let mut relative = PathBuf::new();
    for _ in common..base.len() {
        relative.push("..");
    }
    for component in &path[common..] {
        relative.push(component);
    }
    relative
}

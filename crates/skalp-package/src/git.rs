//! Git dependencies, fetched with the `git` command-line client
//!
//! Each repository is fetched once into a bare database under
//! `<cache>/git/db/<hash of url>`; a commit of it is exported, without the
//! `.git` directory, into `<cache>/git/checkouts/<hash of url>/<commit>`.
//! A checkout is complete once its `.skalp-checkout-ok` marker exists, so an
//! interrupted export is redone rather than used.
//!
//! Using the `git` client (as Cargo's `net.git-fetch-with-cli` does) means
//! the user's credentials, SSH keys and proxy settings apply unchanged.

use crate::error::{PackageError, Result};
use crate::source::GitReference;
use sha2::{Digest, Sha256};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

/// Marker written into a checkout once it is complete
const CHECKOUT_MARKER: &str = ".skalp-checkout-ok";

/// Fetches git repositories into the package cache
pub struct GitFetcher {
    /// `<cache>/git`
    root: PathBuf,
    /// Never touch the network: only use what the cache already holds
    offline: bool,
}

impl GitFetcher {
    /// A fetcher keeping its repositories under `cache_root/git`
    pub fn new(cache_root: &Path, offline: bool) -> Self {
        Self {
            root: cache_root.join("git"),
            offline,
        }
    }

    /// The bare database holding the objects fetched from `url`
    fn db_dir(&self, url: &str) -> PathBuf {
        self.root.join("db").join(short_hash(url))
    }

    /// The directory a commit of `url` is exported to
    pub fn checkout_dir(&self, url: &str, commit: &str) -> PathBuf {
        self.root
            .join("checkouts")
            .join(short_hash(url))
            .join(commit)
    }

    /// Resolve `reference` of the repository at `url` to a full commit id,
    /// fetching from the network
    pub fn resolve(&self, url: &str, reference: &GitReference) -> Result<String> {
        if self.offline {
            // A full commit id already in the database resolves offline
            if let GitReference::Rev(rev) = reference {
                if let Some(commit) = self.local_commit(url, rev)? {
                    return Ok(commit);
                }
            }
            return Err(PackageError::DownloadFailed(format!(
                "cannot resolve {} of {url} while offline",
                describe(reference)
            )));
        }
        let db = self.init_db(url)?;
        let refspecs: Vec<String> = match reference {
            GitReference::DefaultBranch => vec!["+HEAD:refs/remotes/origin/HEAD".to_string()],
            GitReference::Branch(branch) => {
                vec![format!("+refs/heads/{branch}:refs/remotes/origin/{branch}")]
            }
            GitReference::Tag(tag) => vec![format!("+refs/tags/{tag}:refs/tags/{tag}")],
            // A revision may be any commit: fetch every branch and tag, then
            // look it up
            GitReference::Rev(_) => vec![
                "+refs/heads/*:refs/remotes/origin/*".to_string(),
                "+refs/tags/*:refs/tags/*".to_string(),
            ],
        };
        let mut args = vec!["fetch", "--force", "--quiet", url];
        args.extend(refspecs.iter().map(String::as_str));
        let fetched = run_git(Some(&db), &args)?;
        if !fetched.status.success() {
            return Err(PackageError::DownloadFailed(format!(
                "failed to fetch {} of {url}: {}",
                describe(reference),
                stderr(&fetched)
            )));
        }
        let local_ref = match reference {
            GitReference::DefaultBranch => "refs/remotes/origin/HEAD".to_string(),
            GitReference::Branch(branch) => format!("refs/remotes/origin/{branch}"),
            GitReference::Tag(tag) => format!("refs/tags/{tag}"),
            GitReference::Rev(rev) => {
                if let Some(commit) = self.local_commit(url, rev)? {
                    return Ok(commit);
                }
                // A commit no branch or tag reaches: ask for it by id
                let by_id = run_git(Some(&db), &["fetch", "--force", "--quiet", url, rev])?;
                if !by_id.status.success() {
                    return Err(PackageError::DownloadFailed(format!(
                        "revision {rev} not found in {url}: {}",
                        stderr(&by_id)
                    )));
                }
                rev.clone()
            }
        };
        self.local_commit(url, &local_ref)?.ok_or_else(|| {
            PackageError::DownloadFailed(format!("{} not found in {url}", describe(reference)))
        })
    }

    /// The commit `name` (a ref or a commit id) names in the local database
    /// of `url`, if it has one
    fn local_commit(&self, url: &str, name: &str) -> Result<Option<String>> {
        let db = self.db_dir(url);
        if !db.exists() {
            return Ok(None);
        }
        let spec = format!("{name}^{{commit}}");
        let parsed = run_git(Some(&db), &["rev-parse", "--verify", "--quiet", &spec])?;
        if !parsed.status.success() {
            return Ok(None);
        }
        let commit = String::from_utf8_lossy(&parsed.stdout).trim().to_string();
        Ok((!commit.is_empty()).then_some(commit))
    }

    /// The checkout of `commit` of `url`, exporting it first when the cache
    /// does not hold it
    pub fn checkout(&self, url: &str, commit: &str) -> Result<PathBuf> {
        let dest = self.checkout_dir(url, commit);
        if dest.join(CHECKOUT_MARKER).exists() {
            return Ok(dest);
        }
        if self.local_commit(url, commit)?.is_none() {
            if self.offline {
                return Err(PackageError::DownloadFailed(format!(
                    "commit {commit} of {url} is not in the cache, and fetching is off (offline)"
                )));
            }
            let db = self.init_db(url)?;
            let fetched = run_git(Some(&db), &["fetch", "--force", "--quiet", url, commit])?;
            if !fetched.status.success() || self.local_commit(url, commit)?.is_none() {
                return Err(PackageError::DownloadFailed(format!(
                    "commit {commit} not found in {url}: {}",
                    stderr(&fetched)
                )));
            }
        }

        // Export into a fresh directory beside the destination, then move it
        // into place, so a half-written checkout is never seen as complete
        let parent = dest
            .parent()
            .ok_or_else(|| PackageError::Cache(format!("bad checkout path {}", dest.display())))?;
        fs::create_dir_all(parent)?;
        let staging = tempfile::Builder::new()
            .prefix(".partial-")
            .tempdir_in(parent)
            .map_err(|e| PackageError::Cache(format!("failed to create a checkout: {e}")))?;
        let archive = run_git(
            Some(&self.db_dir(url)),
            &["archive", "--format=tar", commit],
        )?;
        if !archive.status.success() {
            return Err(PackageError::DownloadFailed(format!(
                "failed to export commit {commit} of {url}: {}",
                stderr(&archive)
            )));
        }
        tar::Archive::new(archive.stdout.as_slice())
            .unpack(staging.path())
            .map_err(|e| PackageError::Cache(format!("failed to unpack {url}@{commit}: {e}")))?;
        fs::write(staging.path().join(CHECKOUT_MARKER), commit)?;
        if dest.exists() {
            // An earlier, interrupted export
            fs::remove_dir_all(&dest)?;
        }
        let staged = staging.keep();
        fs::rename(&staged, &dest).map_err(|e| {
            PackageError::Cache(format!(
                "failed to move checkout into {}: {e}",
                dest.display()
            ))
        })?;
        Ok(dest)
    }

    /// The bare database for `url`, created when missing
    fn init_db(&self, url: &str) -> Result<PathBuf> {
        let db = self.db_dir(url);
        if db.join("HEAD").exists() {
            return Ok(db);
        }
        fs::create_dir_all(&db)?;
        let init = run_git(Some(&db), &["init", "--bare", "--quiet"])?;
        if !init.status.success() {
            return Err(PackageError::Cache(format!(
                "failed to create git database {}: {}",
                db.display(),
                stderr(&init)
            )));
        }
        Ok(db)
    }
}

/// Run `git` with `args`, in the bare database `git_dir` when given
fn run_git(git_dir: Option<&Path>, args: &[&str]) -> Result<Output> {
    let mut command = Command::new("git");
    if let Some(dir) = git_dir {
        command.arg("--git-dir").arg(dir);
    }
    command
        .args(args)
        // Never stop to ask for credentials: fail instead
        .env("GIT_TERMINAL_PROMPT", "0")
        .output()
        .map_err(|e| {
            PackageError::DownloadFailed(format!(
                "could not run `git` ({e}); git dependencies need the git command-line client"
            ))
        })
}

fn stderr(output: &Output) -> String {
    String::from_utf8_lossy(&output.stderr).trim().to_string()
}

fn describe(reference: &GitReference) -> String {
    match reference {
        GitReference::DefaultBranch => "the default branch".to_string(),
        GitReference::Branch(b) => format!("branch `{b}`"),
        GitReference::Tag(t) => format!("tag `{t}`"),
        GitReference::Rev(r) => format!("revision `{r}`"),
    }
}

/// A short, stable directory name for `url`
fn short_hash(url: &str) -> String {
    let digest = Sha256::digest(url.trim_end_matches('/').as_bytes());
    format!("{digest:x}")[..16].to_string()
}

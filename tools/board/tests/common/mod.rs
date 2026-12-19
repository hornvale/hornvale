//! Scaffolding shared by the integration tests.

use std::path::{Path, PathBuf};

/// A scratch directory that is removed, contents and all, when this guard
/// drops — including when the test panics.
///
/// Each test file's `temp_repo` used to hand back a bare `PathBuf` that
/// nothing ever removed, so every run left its repositories in the temp dir.
/// Bind the guard to a NAMED pattern (`_d`, never `_`): `_` drops it on the
/// spot.
pub struct TempDir(PathBuf);

impl TempDir {
    /// Take ownership of `path`, clearing anything a dead run left there: it
    /// is removed again when the guard drops.
    pub fn fresh(path: PathBuf) -> TempDir {
        let _ = std::fs::remove_dir_all(&path);
        std::fs::create_dir_all(&path).expect("temp dir");
        TempDir(path)
    }
}

impl std::ops::Deref for TempDir {
    type Target = Path;
    fn deref(&self) -> &Path {
        &self.0
    }
}

impl AsRef<Path> for TempDir {
    fn as_ref(&self) -> &Path {
        &self.0
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

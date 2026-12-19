//! Test-only scratch directories that clean up after themselves.

use std::path::{Path, PathBuf};

/// A directory under the temp dir, removed with its contents when the guard
/// drops — including when the test panics — so a run leaves nothing behind.
/// Bind it to a NAMED pattern (`dir`, `_dir`), never `_`, which drops it on
/// the spot.
pub(crate) struct Scratch(PathBuf);

impl Scratch {
    /// A fresh, empty `<temp>/<prefix>-<pid>`: anything a killed run left at
    /// that path is cleared first. `prefix` must be unique within the process.
    pub(crate) fn fresh(prefix: &str) -> Scratch {
        let dir = std::env::temp_dir().join(format!("{prefix}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("scratch dir");
        Scratch(dir)
    }
}

impl std::ops::Deref for Scratch {
    type Target = Path;
    fn deref(&self) -> &Path {
        &self.0
    }
}

impl AsRef<Path> for Scratch {
    fn as_ref(&self) -> &Path {
        &self.0
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

#[test]
fn a_scratch_directory_is_removed_when_its_guard_drops() {
    let path = {
        let dir = Scratch::fresh("hornvale-scratch-test");
        std::fs::write(dir.join("f"), "x").expect("write");
        dir.to_path_buf()
    };
    assert!(
        !path.exists(),
        "scratch survived its guard: {}",
        path.display()
    );
}

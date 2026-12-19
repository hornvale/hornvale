//! Temp paths that clean up after themselves.
//!
//! A test that writes under `std::env::temp_dir()` and never removes what it
//! wrote leaves it there for every run, forever; on the canonical box that is
//! how `/tmp` accumulated hundreds of thousands of test directories.

use std::path::{Path, PathBuf};

/// A file or directory under the temp dir, removed when the guard drops —
/// including when the test panics. Bind it to a NAMED pattern (`world`,
/// `_dir`), never `_`, which drops it on the spot.
pub struct TempPath(PathBuf);

impl TempPath {
    /// `<temp>/<prefix>-<pid><suffix>`, not yet created: the test (or the
    /// CLI it drives) writes it. `prefix` must be unique within the process.
    pub fn file(prefix: &str, suffix: &str) -> TempPath {
        TempPath(std::env::temp_dir().join(format!("{prefix}-{}{suffix}", std::process::id())))
    }

    /// Adopt a directory the caller names (it must already be unique) and
    /// create it.
    pub fn dir(path: PathBuf) -> TempPath {
        std::fs::create_dir_all(&path).expect("scratch dir");
        TempPath(path)
    }
}

impl std::ops::Deref for TempPath {
    type Target = Path;
    fn deref(&self) -> &Path {
        &self.0
    }
}

impl Drop for TempPath {
    fn drop(&mut self) {
        if self.0.is_dir() {
            let _ = std::fs::remove_dir_all(&self.0);
        } else {
            let _ = std::fs::remove_file(&self.0);
        }
    }
}

#[test]
fn a_temp_path_is_removed_when_its_guard_drops() {
    let (file, dir) = {
        let file = TempPath::file("hv-scratch-guard-test", ".txt");
        std::fs::write(&*file, "x").expect("write file");
        let dir = TempPath::dir(
            std::env::temp_dir().join(format!("hv-scratch-guard-test-dir-{}", std::process::id())),
        );
        std::fs::write(dir.join("f"), "x").expect("write into dir");
        (file.to_path_buf(), dir.to_path_buf())
    };
    assert!(
        !file.exists(),
        "file survived its guard: {}",
        file.display()
    );
    assert!(!dir.exists(), "dir survived its guard: {}", dir.display());
}

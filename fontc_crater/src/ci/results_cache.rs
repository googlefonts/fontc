//! Caching fontmake's output between runs

use std::path::{Path, PathBuf};

use sha2::{Digest, Sha256};

use crate::{
    RunResult, Target,
    ttx_diff_runner::{DiffError, DiffOutput},
};

static CACHE_DIR_NAME: &str = "crater_cached_results";

// the files that we cache for each target. The font is all that is required;
// other files are derived from it.
static FONT_FILE: &str = "fontmake.ttf";
static DERIVED_FILES: [&str; 2] = ["fontmake.ttx", "fontmake.markkern.txt"];
// what ttx_diff leaves in place of the font when fontmake fails; keep in sync
// with core.py
static FAILURE_FILE: &str = "fontmake.failure.json";
// the previous run's result, and what it was produced from
static RESULT_FILE: &str = "result.json";

/// What fontmake left in a build directory: a font, or a record of how it
/// failed. Either is enough to skip building it again.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum FontmakeOutput {
    Font,
    Failure,
}

impl FontmakeOutput {
    fn in_dir(dir: &Path) -> Option<Self> {
        if dir.join(FONT_FILE).exists() {
            Some(Self::Font)
        } else if dir.join(FAILURE_FILE).exists() {
            Some(Self::Failure)
        } else {
            None
        }
    }

    fn files(self) -> Vec<&'static str> {
        match self {
            Self::Font => std::iter::once(FONT_FILE).chain(DERIVED_FILES).collect(),
            Self::Failure => vec![FAILURE_FILE],
        }
    }
}

/// What a target's result depends on, besides what is fixed for a cache entry.
///
/// The source is fixed by the revision in the cache path, fontmake's output
/// comes from the same entry, and the whole cache is cleared when python
/// dependencies, ttx_diff or otl-normalizer change. Anything else that can
/// change a result between two runs belongs here.
#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) struct ResultKey {
    /// sha256 of the fontc binary
    pub(crate) fontc: String,
    /// sha256 of the otl-normalizer binary
    pub(crate) normalizer: String,
    /// sha256 of the config, in gftools mode
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) config: Option<String>,
    /// ttx_diff's arguments, minus per-run paths and `--expected_fontc_ttf_hash`
    pub(crate) ttx_diff_args: Vec<String>,
}

/// A previous run's result, and what it was produced from.
///
/// If the key is unchanged, so is the result. Otherwise the diff is still a
/// function of the two compiled fonts, so if fontc produces a font with the
/// same hash and fontmake's side still comes from this cache, the result
/// stands.
#[derive(Debug, serde::Serialize, serde::Deserialize)]
pub(crate) struct CachedRun {
    /// sha256 of the font fontc produced, if it produced one
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) fontc_ttf_hash: Option<String>,
    /// absent in entries written before keys were recorded
    #[serde(default, skip_serializing_if = "Option::is_none")]
    key: Option<ResultKey>,
    result: CachedResult,
}

#[derive(Debug, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
enum CachedResult {
    Success(DiffOutput),
    Failure(DiffError),
}

impl CachedRun {
    /// Whether this result was produced from the same inputs.
    pub(crate) fn has_key(&self, key: &ResultKey) -> bool {
        self.key.as_ref() == Some(key)
    }

    pub(crate) fn into_result(self) -> RunResult<DiffOutput, DiffError> {
        match self.result {
            CachedResult::Success(output) => RunResult::Success(output),
            CachedResult::Failure(err) => RunResult::Fail(err),
        }
    }
}

/// Manages a cache of files on disk
pub(crate) struct ResultsCache {
    base_results_cache_dir: PathBuf,
}

impl ResultsCache {
    /// argument is the directory that will contain the cache dir.
    ///
    /// By convention this is the same directory where we checkout git repos.
    pub fn in_dir(path: &Path) -> Self {
        Self {
            base_results_cache_dir: path.join(CACHE_DIR_NAME),
        }
    }

    /// Delete any cache contents
    pub fn delete_all(&self) {
        if self.base_results_cache_dir.exists() {
            std::fs::remove_dir_all(&self.base_results_cache_dir).expect("failed to remove cache")
        }
    }

    /// What fontmake left in the cache for this target, if anything.
    pub fn fontmake_output(&self, target: &Target) -> Option<FontmakeOutput> {
        FontmakeOutput::in_dir(&target.cache_dir(&self.base_results_cache_dir))
    }

    /// if we have cached files for this target, copy them into the build directory.
    ///
    /// Returns which of fontmake's outputs came from the cache, and so will
    /// not be rebuilt.
    pub fn copy_cached_files_to_build_dir(
        &self,
        target: &Target,
        build_dir: &Path,
    ) -> Option<FontmakeOutput> {
        let target_cache_dir = target.cache_dir(&self.base_results_cache_dir);
        if !target_cache_dir.exists() {
            log::trace!("no cached files for {target}");
            return None;
        }

        let copied = copy_cache_files(&target_cache_dir, build_dir).unwrap();
        if copied.is_some() {
            log::trace!("reused cached files for {target}",);
        }
        copied
    }

    /// The previous run's result for this target, if we have one.
    pub fn load_result(&self, target: &Target) -> Option<CachedRun> {
        let path = target
            .cache_dir(&self.base_results_cache_dir)
            .join(RESULT_FILE);
        if !path.exists() {
            return None;
        }
        match crate::try_read_json(&path) {
            Ok(run) => Some(run),
            Err(e) => {
                log::warn!("failed to load cached result for {target}: '{e}'");
                None
            }
        }
    }

    /// Record this run's result so the next run can reuse it if its inputs, or
    /// the font fontc produces, are unchanged.
    pub fn save_result(
        &self,
        target: &Target,
        key: ResultKey,
        fontc_ttf_hash: Option<String>,
        result: &RunResult<DiffOutput, DiffError>,
    ) {
        let result = match result {
            RunResult::Success(output) => CachedResult::Success(output.clone()),
            RunResult::Fail(DiffError::CompileFailed(err)) => {
                CachedResult::Failure(DiffError::CompileFailed(err.clone()))
            }
            // a runtime error says nothing about these two binaries; retry next time
            RunResult::Fail(DiffError::Other(_)) => return,
        };
        let target_cache_dir = target.cache_dir(&self.base_results_cache_dir);
        if !target_cache_dir.exists() {
            std::fs::create_dir_all(&target_cache_dir).unwrap();
        }
        let run = CachedRun {
            fontc_ttf_hash,
            key: Some(key),
            result,
        };
        if let Err(e) = crate::try_write_json(&run, &target_cache_dir.join(RESULT_FILE)) {
            log::warn!("failed to save cached result for {target}: '{e}'");
        }
    }

    /// Move the results cached for a checkout that moved (see `moves`).
    ///
    /// Both are paths relative to `source_cache`. The keys of the moved
    /// results name the checkout in ttx_diff's arguments, so they are updated
    /// too; otherwise none of them would match again.
    pub fn move_repo(&self, source_cache: &Path, from: &Path, to: &Path) {
        let (from_dir, to_dir) = (
            self.base_results_cache_dir.join(from),
            self.base_results_cache_dir.join(to),
        );
        if !from_dir.is_dir() || to_dir.exists() {
            return;
        }
        if let Err(e) = super::moves::rename(&from_dir, &to_dir) {
            log::warn!(
                "failed to move cached results for {}: '{e}'",
                from.display()
            );
            return;
        }
        let (old, new) = (source_cache.join(from), source_cache.join(to));
        let mut n_moved = 0;
        for path in files_named(&to_dir, RESULT_FILE) {
            let Ok(mut run) = crate::try_read_json::<CachedRun>(&path) else {
                continue;
            };
            if let Some(key) = &mut run.key {
                for arg in &mut key.ttx_diff_args {
                    if let Ok(rest) = Path::new(arg.as_str()).strip_prefix(&old) {
                        *arg = new.join(rest).to_string_lossy().into_owned();
                    }
                }
            }
            match crate::try_write_json(&run, &path) {
                Ok(()) => n_moved += 1,
                Err(e) => log::warn!("failed to update {}: '{e}'", path.display()),
            }
        }
        log::info!("moved {n_moved} cached results to {}", to.display());
    }

    /// Copy files generated from a previous run into the permanent cache.
    pub fn save_built_files_to_cache(&self, target: &Target, build_dir: &Path) {
        let target_cache_dir = target.cache_dir(&self.base_results_cache_dir);
        if !target_cache_dir.exists() {
            std::fs::create_dir_all(&target_cache_dir).unwrap();
        }
        if copy_cache_files(build_dir, &target_cache_dir)
            .unwrap()
            .is_some()
        {
            log::trace!("saved cached files for {target}");
        }
    }
}

/// The sha256 of a file, as lowercase hex.
pub(crate) fn sha256_file(path: &Path) -> std::io::Result<String> {
    let mut hasher = Sha256::new();
    std::io::copy(&mut std::fs::File::open(path)?, &mut hasher)?;
    Ok(format!("{:x}", hasher.finalize()))
}

/// Every file called `name` in `dir` or below it.
fn files_named(dir: &Path, name: &str) -> Vec<PathBuf> {
    let mut found = Vec::new();
    let mut to_visit = vec![dir.to_path_buf()];
    while let Some(dir) = to_visit.pop() {
        let Ok(entries) = std::fs::read_dir(&dir) else {
            continue;
        };
        for path in entries.flatten().map(|entry| entry.path()) {
            if path.is_dir() {
                to_visit.push(path);
            } else if path.file_name().is_some_and(|file| file == name) {
                found.push(path);
            }
        }
    }
    found
}

/// Copy whatever fontmake left in `from_dir`, skipping any files the
/// destination already has.
fn copy_cache_files(from_dir: &Path, to_dir: &Path) -> std::io::Result<Option<FontmakeOutput>> {
    let Some(output) = FontmakeOutput::in_dir(from_dir) else {
        return Ok(None);
    };
    if !to_dir.exists() {
        std::fs::create_dir_all(to_dir)?;
    }
    for name in output.files() {
        let (from, to) = (from_dir.join(name), to_dir.join(name));
        if from.exists() && !to.exists() {
            std::fs::copy(from, to)?;
        }
    }
    Ok(Some(output))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ttx_diff_runner::{CompileFailed, CompilerFailure, DiffValue};

    fn test_target() -> Target {
        Target::new(
            "org/repo",
            "deadbeefc0ffee",
            "sources/config.yaml",
            false,
            "Font.glyphs",
        )
    }

    fn test_key() -> ResultKey {
        ResultKey {
            fontc: "f00d".into(),
            normalizer: "beef".into(),
            config: Some("c0ffee".into()),
            ttx_diff_args: ["--compare", "gftools", "Font.glyphs"]
                .map(Into::into)
                .into(),
        }
    }

    #[test]
    fn result_round_trip() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        assert!(cache.load_result(&target).is_none());

        let diffs = [("GPOS".to_string(), DiffValue::Ratio(0.5))]
            .into_iter()
            .collect();
        cache.save_result(
            &target,
            test_key(),
            Some("abc123".into()),
            &RunResult::Success(DiffOutput::Diffs(diffs)),
        );

        let loaded = cache.load_result(&target).expect("just saved it");
        assert_eq!(loaded.fontc_ttf_hash.as_deref(), Some("abc123"));
        assert!(loaded.has_key(&test_key()));
        let RunResult::Success(DiffOutput::Diffs(diffs)) = loaded.into_result() else {
            panic!("expected diffs");
        };
        assert_eq!(diffs.get("GPOS"), Some(&DiffValue::Ratio(0.5)));
    }

    #[test]
    fn compile_failures_are_cached() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        cache.save_result(
            &target,
            test_key(),
            Some("abc123".into()),
            &RunResult::Fail(DiffError::CompileFailed(CompileFailed {
                fontc: None,
                fontmake: Some(CompilerFailure {
                    command: "fontmake -o variable".into(),
                    stderr: "oh no".into(),
                }),
            })),
        );

        let loaded = cache.load_result(&target).expect("just saved it");
        let RunResult::Fail(DiffError::CompileFailed(failed)) = loaded.into_result() else {
            panic!("expected a compile failure");
        };
        assert!(failed.fontc.is_none());
        assert_eq!(failed.fontmake.unwrap().stderr, "oh no");
    }

    #[test]
    fn fontc_failures_are_cached_without_a_font_hash() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        cache.save_result(
            &target,
            test_key(),
            None,
            &RunResult::Fail(DiffError::CompileFailed(CompileFailed {
                fontc: Some(CompilerFailure {
                    command: "fontc".into(),
                    stderr: "oh no".into(),
                }),
                fontmake: None,
            })),
        );

        let loaded = cache.load_result(&target).expect("just saved it");
        assert!(loaded.fontc_ttf_hash.is_none());
        assert!(loaded.has_key(&test_key()));
        let RunResult::Fail(DiffError::CompileFailed(failed)) = loaded.into_result() else {
            panic!("expected a compile failure");
        };
        assert_eq!(failed.fontc.unwrap().stderr, "oh no");
    }

    #[test]
    fn any_changed_input_is_a_miss() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        cache.save_result(
            &target,
            test_key(),
            Some("abc123".into()),
            &RunResult::Success(DiffOutput::Identical),
        );
        let loaded = cache.load_result(&target).expect("just saved it");

        let changes: [fn(&mut ResultKey); 5] = [
            |key| key.fontc = "f00f".into(),
            |key| key.normalizer = "beer".into(),
            |key| key.config = Some("c0c0a".into()),
            |key| key.config = None,
            |key| key.ttx_diff_args.insert(0, "--keep_direction".into()),
        ];
        for change in changes {
            let mut key = test_key();
            change(&mut key);
            assert!(!loaded.has_key(&key), "{key:?}");
        }
    }

    #[test]
    fn entries_without_a_key_are_a_miss() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        let dir = target.cache_dir(&cache.base_results_cache_dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(
            dir.join(RESULT_FILE),
            r#"{ "fontc_ttf_hash": "abc123", "result": { "success": "identical" } }"#,
        )
        .unwrap();

        let loaded = cache.load_result(&target).expect("still readable");
        assert_eq!(loaded.fontc_ttf_hash.as_deref(), Some("abc123"));
        assert!(!loaded.has_key(&test_key()));
        assert!(matches!(
            loaded.into_result(),
            RunResult::Success(DiffOutput::Identical)
        ));
    }

    #[test]
    fn sha256_file_is_hex() {
        let tempdir = tempfile::tempdir().unwrap();
        let path = tempdir.path().join("hi.txt");
        std::fs::write(&path, "hi\n").unwrap();
        assert_eq!(
            sha256_file(&path).unwrap(),
            "98ea6e4f216f2fb4b69fff9b3a44842c38686ca685f3f55dc48c5d3fb1107be4"
        );
    }

    #[test]
    fn runtime_failures_are_not_cached() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        cache.save_result(
            &target,
            test_key(),
            Some("abc123".into()),
            &RunResult::Fail(DiffError::Other("ttx_diff timed out".into())),
        );
        assert!(cache.load_result(&target).is_none());
    }

    fn write_files(dir: &Path, names: &[&str]) {
        std::fs::create_dir_all(dir).unwrap();
        for name in names {
            std::fs::write(dir.join(name), name).unwrap();
        }
    }

    fn file_names(dir: &Path) -> Vec<String> {
        let mut names = std::fs::read_dir(dir)
            .unwrap()
            .map(|e| e.unwrap().file_name().into_string().unwrap())
            .collect::<Vec<_>>();
        names.sort();
        names
    }

    #[test]
    fn font_alone_is_enough_to_cache() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        let build_dir = tempdir.path().join("build");
        write_files(&build_dir, &[FONT_FILE]);
        cache.save_built_files_to_cache(&target, &build_dir);

        let next_build_dir = tempdir.path().join("next_build");
        assert_eq!(
            cache.copy_cached_files_to_build_dir(&target, &next_build_dir),
            Some(FontmakeOutput::Font)
        );
        assert_eq!(file_names(&next_build_dir), [FONT_FILE]);
    }

    #[test]
    fn derived_files_are_added_to_an_existing_entry() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        let build_dir = tempdir.path().join("build");
        write_files(&build_dir, &[FONT_FILE]);
        cache.save_built_files_to_cache(&target, &build_dir);

        write_files(&build_dir, &DERIVED_FILES);
        cache.save_built_files_to_cache(&target, &build_dir);

        let next_build_dir = tempdir.path().join("next_build");
        assert_eq!(
            cache.copy_cached_files_to_build_dir(&target, &next_build_dir),
            Some(FontmakeOutput::Font)
        );
        assert_eq!(
            file_names(&next_build_dir),
            ["fontmake.markkern.txt", "fontmake.ttf", "fontmake.ttx"]
        );
    }

    #[test]
    fn nothing_is_cached_without_the_font() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        let build_dir = tempdir.path().join("build");
        write_files(&build_dir, &DERIVED_FILES);
        cache.save_built_files_to_cache(&target, &build_dir);

        let next_build_dir = tempdir.path().join("next_build");
        assert_eq!(
            cache.copy_cached_files_to_build_dir(&target, &next_build_dir),
            None
        );
    }

    #[test]
    fn failure_is_cached_in_place_of_the_font() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        let build_dir = tempdir.path().join("build");
        write_files(&build_dir, &[FAILURE_FILE]);
        cache.save_built_files_to_cache(&target, &build_dir);

        let next_build_dir = tempdir.path().join("next_build");
        assert_eq!(
            cache.copy_cached_files_to_build_dir(&target, &next_build_dir),
            Some(FontmakeOutput::Failure)
        );
        assert_eq!(file_names(&next_build_dir), [FAILURE_FILE]);
    }

    #[test]
    fn font_takes_precedence_over_failure() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        write_files(
            &target.cache_dir(&cache.base_results_cache_dir),
            &[FONT_FILE, FAILURE_FILE],
        );

        let next_build_dir = tempdir.path().join("next_build");
        assert_eq!(
            cache.copy_cached_files_to_build_dir(&target, &next_build_dir),
            Some(FontmakeOutput::Font)
        );
        assert_eq!(file_names(&next_build_dir), [FONT_FILE]);
    }

    #[test]
    fn delete_all_clears_results() {
        let tempdir = tempfile::tempdir().unwrap();
        let cache = ResultsCache::in_dir(tempdir.path());
        let target = test_target();
        cache.save_result(
            &target,
            test_key(),
            Some("abc123".into()),
            &RunResult::Success(DiffOutput::Identical),
        );
        assert!(cache.load_result(&target).is_some());
        cache.delete_all();
        assert!(cache.load_result(&target).is_none());
    }

    #[test]
    fn moved_repo_keeps_its_results() {
        let tempdir = tempfile::tempdir().unwrap();
        let source_cache = tempdir.path();
        let cache = ResultsCache::in_dir(source_cache);
        let at = |repo| {
            Target::new(
                repo,
                "0123456789",
                "sources/config.yaml",
                false,
                "Font.glyphs",
            )
        };
        let key_at = |target: &Target| ResultKey {
            ttx_diff_args: vec![
                "--compare".into(),
                "default".into(),
                target
                    .source_path(source_cache)
                    .to_string_lossy()
                    .into_owned(),
            ],
            ..test_key()
        };
        let (old, new) = (at("designer/derp"), at("googlefonts/derp"));
        let build_dir = tempdir.path().join("build");
        std::fs::create_dir_all(&build_dir).unwrap();
        std::fs::write(build_dir.join(FONT_FILE), b"font").unwrap();
        cache.save_built_files_to_cache(&old, &build_dir);
        cache.save_result(
            &old,
            key_at(&old),
            Some("abc123".into()),
            &RunResult::Success(DiffOutput::Identical),
        );

        cache.move_repo(source_cache, &old.repo_dir(), &new.repo_dir());

        assert!(cache.load_result(&old).is_none());
        assert_eq!(cache.fontmake_output(&new), Some(FontmakeOutput::Font));
        let loaded = cache.load_result(&new).expect("moved with its repo");
        assert!(loaded.has_key(&key_at(&new)));
    }
}

//! Reusing a source repo's checkout when the repo moves.
//!
//! A repo moves when its URL changes but the revision we build does not, for
//! instance when it is forked into another organization. Its checkout, and the
//! results cached for its targets, are still valid, but both live in
//! directories named after the repo (`{org}/{name}_{sha}`), so unless we move
//! them they would be downloaded and rebuilt.

use std::{
    collections::{BTreeMap, HashMap, HashSet},
    path::{Path, PathBuf},
};

use google_fonts_sources::FontSource;

use super::ResultsCache;

/// A checkout that a source now reaches through another URL, as paths
/// relative to the cache dir.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) struct Move {
    pub(crate) from: PathBuf,
    pub(crate) to: PathBuf,
}

/// The repos that moved since the last run.
///
/// `prev_sources` maps each checkout the last run used to its repo URL (it is
/// what we write to sources.json). A checkout that the current sources need
/// and the cache does not have is a move of a previous checkout when that one
/// is at the same revision, is in the cache, is needed by no current source,
/// and is the only such checkout.
pub(crate) fn find(
    cache_dir: &Path,
    prev_sources: &BTreeMap<PathBuf, String>,
    sources: &[FontSource],
) -> Vec<Move> {
    let current: HashSet<PathBuf> = sources
        .iter()
        .map(|src| src.repo_path(Path::new("")))
        .collect();
    let mut unused: HashMap<&str, Vec<&Path>> = HashMap::new();
    for dir in prev_sources.keys() {
        if !current.contains(dir)
            && cache_dir.join(dir).is_dir()
            && let Some(rev) = rev_of(dir)
        {
            unused.entry(rev).or_default().push(dir);
        }
    }
    let mut missing: HashMap<&str, Vec<&Path>> = HashMap::new();
    for dir in &current {
        if !cache_dir.join(dir).exists()
            && let Some(rev) = rev_of(dir)
        {
            missing.entry(rev).or_default().push(dir);
        }
    }
    let mut moves = missing
        .into_iter()
        .filter_map(
            |(rev, to)| match (to.as_slice(), unused.get(rev)?.as_slice()) {
                ([to], [from]) => Some(Move {
                    from: from.to_path_buf(),
                    to: to.to_path_buf(),
                }),
                _ => None,
            },
        )
        .collect::<Vec<_>>();
    moves.sort();
    moves
}

/// Move each checkout, and the results cached for it, to its new name.
pub(crate) fn apply(cache_dir: &Path, moves: &[Move], results_cache: Option<&ResultsCache>) {
    for Move { from, to } in moves {
        if let Err(e) = rename(&cache_dir.join(from), &cache_dir.join(to)) {
            log::warn!(
                "failed to move {} to {}: '{e}'",
                from.display(),
                to.display()
            );
            continue;
        }
        log::info!(
            "{} moved to {}, reusing its checkout",
            from.display(),
            to.display()
        );
        if let Some(results_cache) = results_cache {
            results_cache.move_repo(cache_dir, from, to);
        }
    }
}

/// Rename `from` to `to`, creating `to`'s parent if needed, and removing
/// `from`'s parent (the old organization) if that leaves it empty.
pub(super) fn rename(from: &Path, to: &Path) -> std::io::Result<()> {
    if let Some(parent) = to.parent() {
        std::fs::create_dir_all(parent)?;
    }
    std::fs::rename(from, to)?;
    if let Some(parent) = from.parent() {
        // fails, as it should, while the directory has other repos in it
        let _ = std::fs::remove_dir(parent);
    }
    Ok(())
}

/// The revision in a checkout's directory name, `{name}_{sha}`.
fn rev_of(dir: &Path) -> Option<&str> {
    let (_, rev) = dir.file_name()?.to_str()?.rsplit_once('_')?;
    Some(rev)
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::*;

    const REV: &str = "0123456789abcdef0123456789abcdef01234567";

    fn source(url: &str, rev: &str) -> FontSource {
        serde_json::from_value(json!({
            "repo_url": url,
            "rev": rev,
            "config": "sources/config.yaml",
        }))
        .unwrap()
    }

    /// A cache dir holding a checkout of each of `dirs`, and the previous
    /// run's sources.json listing them.
    fn cache_with(dirs: &[&str]) -> (tempfile::TempDir, BTreeMap<PathBuf, String>) {
        let cache = tempfile::tempdir().unwrap();
        let mut prev = BTreeMap::new();
        for dir in dirs {
            std::fs::create_dir_all(cache.path().join(dir).join("sources")).unwrap();
            let (org, name) = dir.split_once('/').unwrap();
            let name = name.rsplit_once('_').unwrap().0;
            prev.insert(dir.into(), format!("https://github.com/{org}/{name}"));
        }
        (cache, prev)
    }

    #[test]
    fn forked_repo_reuses_checkout() {
        let (cache, prev) = cache_with(&["designer/derp_0123456789"]);
        let sources = [source("https://github.com/googlefonts/derp", REV)];
        let moves = find(cache.path(), &prev, &sources);
        assert_eq!(
            moves,
            [Move {
                from: "designer/derp_0123456789".into(),
                to: "googlefonts/derp_0123456789".into(),
            }]
        );

        apply(cache.path(), &moves, None);
        assert!(!cache.path().join("designer").exists());
        assert!(
            cache
                .path()
                .join("googlefonts/derp_0123456789/sources")
                .is_dir()
        );
    }

    #[test]
    fn renamed_fork_reuses_checkout() {
        let (cache, prev) = cache_with(&["calcom/sans_0123456789"]);
        let sources = [source("https://github.com/googlefonts/calsans", REV)];
        assert_eq!(find(cache.path(), &prev, &sources).len(), 1);
    }

    #[test]
    fn checkout_still_in_use_is_left_alone() {
        let (cache, prev) = cache_with(&["designer/derp_0123456789"]);
        let sources = [
            source("https://github.com/designer/derp", REV),
            source("https://github.com/googlefonts/derp", REV),
        ];
        assert!(find(cache.path(), &prev, &sources).is_empty());
    }

    #[test]
    fn ambiguous_move_is_left_alone() {
        let (cache, prev) = cache_with(&["one/derp_0123456789", "two/derp_0123456789"]);
        let sources = [source("https://github.com/googlefonts/derp", REV)];
        assert!(find(cache.path(), &prev, &sources).is_empty());
    }

    #[test]
    fn other_revision_is_not_a_move() {
        let (cache, prev) = cache_with(&["designer/derp_0123456789"]);
        let sources = [source(
            "https://github.com/googlefonts/derp",
            "abcdef0123456789abcdef0123456789abcdef01",
        )];
        assert!(find(cache.path(), &prev, &sources).is_empty());
    }

    #[test]
    fn existing_checkout_is_not_replaced() {
        let (cache, prev) =
            cache_with(&["designer/derp_0123456789", "googlefonts/derp_0123456789"]);
        let sources = [source("https://github.com/googlefonts/derp", REV)];
        assert!(find(cache.path(), &prev, &sources).is_empty());
    }
}

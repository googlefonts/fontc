//! Errors from merging per-master compilations.

use std::fmt;

use smol_str::SmolStr;
use write_fonts::{tables::gdef::GlyphClassDef, types::GlyphId16};

use super::super::FeatureKey;

/// An error encountered while merging per-master compilations.
///
/// `master` is the index into the input at which the problem was found; the
/// master at index 0 is the default, and every other master is compared
/// against it.
#[derive(Debug, Clone, PartialEq, thiserror::Error)]
#[non_exhaustive]
#[allow(missing_docs)]
pub enum MergeError {
    #[error("no masters to merge")]
    NoMasters,
    #[error("masters {first} and {second} have the same location")]
    DuplicateLocation { first: usize, second: usize },
    #[error("master {master}: languagesystem statements differ from the default master")]
    LanguageSystems { master: usize },
    #[error("master {master}: '# Automatic Code' markers differ from the default master")]
    InsertMarkers { master: usize },
    #[error("master {master}: conditionset definitions differ from the default master")]
    ConditionSets { master: usize },
    #[error("master {master}: compilation options differ from the default master")]
    Options { master: usize },
    #[error("master {master}: mark filtering sets differ from the default master")]
    MarkFilterSets { master: usize },
    #[error("master {master}: mark attachment classes differ from the default master")]
    MarkAttachClasses { master: usize },
    #[error("master {master}: named lookups differ from the default master")]
    NamedLookups { master: usize },
    #[error("master {master}: GSUB lookups differ from the default master")]
    Gsub { master: usize },
    #[error("master {master}: feature definitions differ from the default master")]
    Features { master: usize },
    #[error("master {master}: GDEF Attach statements differ from the default master")]
    GdefAttach { master: usize },
    #[error(
        "master {master}: glyph {glyph} has GDEF class {found:?}, but {expected:?} in another master"
    )]
    GlyphClassConflict {
        master: usize,
        glyph: GlyphId16,
        expected: GlyphClassDef,
        found: GlyphClassDef,
    },
    #[error(
        "master {master}: {lookup}: marks {glyph} and {other} are in the same mark class in one \
         master but in different classes in another"
    )]
    MarkClassMismatch {
        master: usize,
        lookup: LookupRef,
        glyph: GlyphId16,
        other: GlyphId16,
    },
    #[error(
        "master {master}: {found} GPOS lookups, but the default master has {expected}. \
         Inline values in contextual rules create anonymous lookups, so this can be \
         caused by values that differ between masters"
    )]
    LookupCount {
        master: usize,
        expected: usize,
        found: usize,
    },
    #[error("master {master}: {lookup} is a different kind of lookup than in the default master")]
    LookupType { master: usize, lookup: LookupRef },
    #[error("master {master}: {lookup} has different lookupflags than in the default master")]
    LookupFlags { master: usize, lookup: LookupRef },
    #[error(
        "master {master}: {lookup} does not use extension lookups the way the default master does"
    )]
    Extension { master: usize, lookup: LookupRef },
    #[error(
        "master {master}: {lookup} has {found} subtables, but the default master has {expected}"
    )]
    SubtableCount {
        master: usize,
        lookup: LookupRef,
        expected: usize,
        found: usize,
    },
    #[error(
        "master {master}: {lookup} is a contextual lookup that differs from the default master"
    )]
    ContextualDiffers { master: usize, lookup: LookupRef },
    #[error("{lookup}: a value is present in some masters but missing at the default master")]
    MissingAtDefault { lookup: LookupRef },
    #[error(
        "{lookup}: an explicit device table differs between masters; device tables cannot be interpolated"
    )]
    DeviceDiffers { lookup: LookupRef },
    #[error(
        "{lookup}: an anchor with a contour point differs between masters; such anchors cannot vary"
    )]
    AnchorPoint { lookup: LookupRef },
    #[error("{lookup}: failed to compute deltas: {message}")]
    Deltas { lookup: LookupRef, message: String },
    #[error(
        "master {master}: {lookup} positions the second glyph of pairs differently from the \
         default master (in one they are adjusted, in the other not); masters must agree"
    )]
    SecondGlyphPositioning { master: usize, lookup: LookupRef },
    #[error(
        "master {master}: {lookup}: ligature {glyph} has a different number of components than in another master"
    )]
    LigatureComponents {
        master: usize,
        lookup: LookupRef,
        glyph: GlyphId16,
    },
    #[error("master {master}: carets differ between masters for glyph {glyph}")]
    LigatureCarets { master: usize, glyph: GlyphId16 },
    #[error("ligature glyph {glyph} has carets in some masters but not in the default master")]
    LigatureCaretsMissingAtDefault { glyph: GlyphId16 },
    #[error("ligature glyph {glyph}: failed to compute caret deltas: {message}")]
    LigatureCaretDeltas { glyph: GlyphId16, message: String },
}

impl MergeError {
    /// The input positions of the masters this error identifies.
    ///
    /// The positions refer to the masters passed to [`merge`](super::merge),
    /// where index 0 is the default master.
    pub fn master_indices(&self) -> impl Iterator<Item = usize> {
        let indices = match *self {
            Self::DuplicateLocation { first, second } => [Some(first), Some(second)],
            Self::LanguageSystems { master }
            | Self::InsertMarkers { master }
            | Self::ConditionSets { master }
            | Self::Options { master }
            | Self::MarkFilterSets { master }
            | Self::MarkAttachClasses { master }
            | Self::NamedLookups { master }
            | Self::Gsub { master }
            | Self::Features { master }
            | Self::GdefAttach { master }
            | Self::LookupCount { master, .. }
            | Self::LookupType { master, .. }
            | Self::LookupFlags { master, .. }
            | Self::Extension { master, .. }
            | Self::SubtableCount { master, .. }
            | Self::ContextualDiffers { master, .. }
            | Self::SecondGlyphPositioning { master, .. }
            | Self::LigatureCarets { master, .. } => [Some(master), Some(0)],
            Self::GlyphClassConflict { master, .. }
            | Self::MarkClassMismatch { master, .. }
            | Self::LigatureComponents { master, .. } => [Some(master), None],
            Self::MissingAtDefault { .. } | Self::LigatureCaretsMissingAtDefault { .. } => {
                [Some(0), None]
            }
            Self::NoMasters
            | Self::DeviceDiffers { .. }
            | Self::AnchorPoint { .. }
            | Self::Deltas { .. }
            | Self::LigatureCaretDeltas { .. } => [None, None],
        };
        indices.into_iter().flatten()
    }
}

/// Identifies a lookup in a [`MergeError`].
#[derive(Debug, Clone, PartialEq)]
pub struct LookupRef {
    /// The position in the GPOS lookup list.
    pub index: usize,
    /// The lookup's name, if it came from a named lookup block.
    pub name: Option<SmolStr>,
    /// A feature that references this lookup, if any does.
    pub feature: Option<FeatureKey>,
}

impl fmt::Display for LookupRef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "GPOS lookup {}", self.index)?;
        if let Some(name) = &self.name {
            write!(f, " ('{name}')")?;
        }
        if let Some(feature) = &self.feature {
            write!(f, " in feature {feature:?}")?;
        }
        Ok(())
    }
}

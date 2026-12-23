use std::{
    fmt::{self, Display},
    io,
    path::PathBuf,
};

use fea_rs::compile::{
    MergeError,
    error::{CompilerError, GlyphOrderError},
};
use fontdrasil::{
    coords::NormalizedLocation,
    types::GlyphName,
    variations::{DeltaError, VariationModelError},
};
use fontir::{
    ir::{Color, KernPair},
    orchestration::WorkId as FeWorkId,
};
use smol_str::SmolStr;
use thiserror::Error;
use write_fonts::{
    read::ReadError,
    tables::{
        cmap::CmapConflict, glyf::MalformedPath, gvar::iup::IupError, name::NameRecord,
        variations::TupleVariationStoreInputError,
    },
    types::{GlyphId, Tag},
};

#[derive(Debug, Error)]
#[non_exhaustive]
pub enum Error {
    #[error("IO failure")]
    IoError(#[from] io::Error),
    #[error(transparent)]
    FeaCompileError(#[from] CompilerError),
    #[error(transparent)]
    FontIrError(#[from] fontir::error::Error),
    #[error("failed to merge the masters' features: {0}")]
    FeaMergeError(#[from] MergeError),
    #[error(
        "failed to merge the masters' features: {error}{}",
        display_master_sources(.master_sources)
    )]
    FeaMergeErrorWithSources {
        #[source]
        error: MergeError,
        /// Master indices paired with the feature source used to compile them.
        master_sources: Vec<(usize, String)>,
    },
    #[error(
        "the masters have {0} distinct feature files but none belongs to the default master; \
         merging needs the default master's features"
    )]
    VariableFeaNoDefaultMaster(usize),
    #[error("feature source '{0}' is not associated with any master")]
    VariableFeaSourceWithoutMaster(String),
    #[error("could not normalize the location of feature source '{fea}': {error}")]
    VariableFeaBadLocation {
        fea: String,
        error: fontdrasil::error::Error,
    },
    #[error(transparent)]
    GlyphOrderError(#[from] GlyphOrderError),
    #[error("'{0}' {1}")]
    GlyphError(GlyphName, GlyphProblem),
    #[error("'{glyph_name}' {kurbo_problem:?} {context}")]
    KurboError {
        glyph_name: GlyphName,
        kurbo_problem: MalformedPath,
        context: String,
    },
    #[error("'{glyph}' references {referenced_glyph}, {problem}")]
    ComponentError {
        glyph: GlyphName,
        referenced_glyph: GlyphName,
        problem: GlyphProblem,
    },
    #[error("'{glyph}' {errors:?}")]
    ComponentErrors {
        glyph: GlyphName,
        errors: Vec<Error>,
    },
    #[error("Generating bytes for {context} failed: {e}")]
    DumpTableError {
        e: write_fonts::error::Error,
        context: String,
    },
    #[error("{what} out of bounds: {value}")]
    OutOfBounds { what: String, value: String },
    #[error("Unable to compute deltas for {0}: {1}")]
    GlyphDeltaError(GlyphName, DeltaError),
    #[error("Unable to compute deltas for MVAR {0}: {1}")]
    MvarDeltaError(Tag, DeltaError),
    #[error("Unable to compute deltas for anchor on '{0}': '{1}'")]
    AnchorDeltaError(GlyphName, DeltaError),
    #[error("Unable to compute deltas for kern pair '{}/{}': '{error}'", .pair.0, .pair.1)]
    KernDeltaError { pair: KernPair, error: DeltaError },
    #[error("Unable to assemble gvar")]
    GvarError(#[from] TupleVariationStoreInputError<GlyphId>),
    #[error("Unable to read")]
    ReadFontsReadError(#[from] ReadError),
    #[error("IUP error for {0}: {1:?}")]
    IupError(GlyphName, IupError),
    #[error("Unable to interpret bytes as {0}")]
    InvalidTableBytes(Tag),
    #[error("Missing directory:{0}")]
    MissingDirectory(PathBuf),
    #[error("Variation model error in '{0}': {1}")]
    VariationModelError(GlyphName, VariationModelError),
    #[error("Missing file:{0}")]
    FileExpected(PathBuf),
    #[error("Missing {0}")]
    MissingTable(Tag),
    #[error("Expected an anchor, got {0:?}")]
    ExpectedAnchor(FeWorkId),
    #[error("No glyph class '{0}'")]
    MissingGlyphClass(GlyphName),
    #[error("Mark glyph '{glyph}' in conflicting classes '{old_class}' and '{new_class}'")]
    //FIXME: this can be deleted eventually, we will manually ensure classes are disjoint
    PreviouslyAssignedMarkClass {
        old_class: SmolStr,
        new_class: SmolStr,
        glyph: GlyphName,
    },
    #[error("No variation model for '{0:?}'")]
    NoVariationModel(NormalizedLocation),
    #[error("Delta error '{0:?}'")]
    DeltaError(DeltaError),
    #[error("Duplicate axis mapping input {0:?}")]
    DuplicateAxisMapping(NormalizedLocation),
    #[error("No glyph id for '{0}'")]
    MissingGlyphId(GlyphName),
    #[error("Unable to store VARC deltas for '{0}': {1}")]
    VarcDeltaStoreError(GlyphName, write_fonts::error::Error),
    #[error("Error making CMap: {0}")]
    CmapConflict(#[from] CmapConflict),
    #[error("Progress stalled computing composite bbox: {0:?}")]
    CompositesStalled(Vec<GlyphName>),
    #[error("Inconsistent palette lengths observed: {0:?}")]
    InconsistentPaletteLength(Vec<usize>),
    #[error("No metrics instance for '{0:?}'")]
    NoGlobalMetricsInstance(NormalizedLocation),
    #[error("No palette entry for '{0:?}'")]
    MissingPaletteEntry(Color),
    #[error("Variable component axis '{tag}' of glyph '{glyph}' is not a font axis")]
    VariableComponentUnknownAxis { glyph: GlyphName, tag: Tag },
    #[error("'{glyph}' references non-export glyph '{base}' as a variable component")]
    VariableComponentBaseNotInGlyphOrder { glyph: GlyphName, base: GlyphName },
    #[error("Invalid COLR glyph '{0}': {1}")]
    InvalidColorGlyph(GlyphName, String),
    #[error(
        "name ID {} (platform {}, encoding {}, language {}) {problem}: {:?}",
        .record.name_id.to_u16(), .record.platform_id, .record.encoding_id, .record.language_id, .record.string.as_str()
    )]
    BadNameEncoding {
        record: NameRecord,
        problem: NameRecordProblem,
    },
    #[error("Missing axis '{axis}' in variation region for '{glyph}'")]
    MissingRegionAxis { glyph: GlyphName, axis: Tag },
}

fn display_master_sources(sources: &[(usize, String)]) -> impl Display + '_ {
    fmt::from_fn(move |f| {
        for (index, source) in sources {
            let default = if *index == 0 { " (default)" } else { "" };
            write!(f, "\n  master {index}{default} feature source: {source}")?;
        }
        Ok(())
    })
}

/// Why a name record cannot be written
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum NameRecordProblem {
    /// Only Unicode (UTF-16) and Mac Roman encodings can be written
    UnsupportedEncoding,
    /// A Mac Roman record contains a character Mac Roman cannot encode
    NotMacRoman(char),
}

impl Display for NameRecordProblem {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            NameRecordProblem::UnsupportedEncoding => {
                write!(f, "uses an unsupported platform/encoding")
            }
            NameRecordProblem::NotMacRoman(c) => {
                write!(
                    f,
                    "has a character not in Mac Roman, {c:?} (U+{:04X})",
                    *c as u32
                )
            }
        }
    }
}

#[derive(Debug)]
#[non_exhaustive]
pub enum GlyphProblem {
    InconsistentComponents,
    InconsistentPathElements,
    HasComponentsAndPath,
    MissingDefault,
    NoComponents,
    NotInGlyphOrder,
    NotInColorPalette(Color),
}

impl Display for GlyphProblem {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut _alloc: Option<String> = None; // keep-alive for format! strings
        let message = match self {
            GlyphProblem::HasComponentsAndPath => "has components *and* paths",
            GlyphProblem::InconsistentComponents => {
                "has different components at different points in designspace"
            }
            GlyphProblem::InconsistentPathElements => "has interpolation-incompatible paths",
            GlyphProblem::MissingDefault => "has no default master",
            GlyphProblem::NoComponents => "has no components",
            GlyphProblem::NotInGlyphOrder => "has no entry in glyph order",
            GlyphProblem::NotInColorPalette(color) => {
                _alloc = Some(format!("{color:?} has no entry in color palette"));
                _alloc.as_ref().unwrap().as_str()
            }
        };
        f.write_str(message)
    }
}

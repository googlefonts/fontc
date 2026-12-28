//! Compiling OpenType Layout tables

use crate::{DiagnosticSet, GlyphMap, parse::ParseTree};
use fontdrasil::types::GlyphName;
use write_fonts::{tables::layout::builders::CaretValueBuilder as CaretValue, types::GlyphId16};

use self::{
    compile_ctx::CompilationCtx,
    error::{FontGlyphOrderError, GlyphOrderError},
};

#[cfg(feature = "norad")]
use self::error::UfoGlyphOrderError;

pub use compiler::Compiler;
pub use error::{BinaryBuildError, DuplicateFeatureVariations};
pub use feature_writer::{
    FeatureBuilder, FeatureProvider, InsertionPoint, NopFeatureProvider, PendingLookup,
};
pub use glyphsapp_syntax_ext::GlyphPredicateInfo;
pub use language_system::LanguageSystem;
pub use lookups::{FeatureKey, LookupId};
pub use merge::{MergeError, merge};
pub use opts::Opts;
pub use output::{Compilation, PendingCompilation};
pub use tables::Os2Builder;
pub use variations::{AxisLocation, NopVariationInfo, VariationInfo};

#[cfg(any(test, feature = "test", feature = "cli"))]
pub use variations::MockVariationInfo;

mod compile_ctx;
mod compiler;
pub mod error;
mod feature_writer;
mod features;
mod glyph_range;
pub(crate) mod glyphsapp_syntax_ext;
mod language_system;
mod lookups;
mod merge;
mod opts;
mod output;
mod tables;
mod tags;
mod validate;
mod variations;

/// Run the validation pass, returning any diagnostics.
pub fn validate<V: VariationInfo>(
    node: &ParseTree,
    glyph_map: &GlyphMap,
    fvar: Option<&V>,
) -> DiagnosticSet {
    let mut ctx = validate::ValidationCtx::new(node.source_map(), glyph_map, fvar);
    ctx.validate_root(&node.typed_root());
    DiagnosticSet::new(ctx.errors, node, usize::MAX)
}

/// Run the compilation pass.
///
/// If successful, returns the [`Compilation`] result, and any warnings.
pub fn compile<V: VariationInfo, T: FeatureProvider>(
    tree: &ParseTree,
    glyph_map: &GlyphMap,
    var_info: Option<&V>,
    extra_features: Option<&T>,
    opts: Opts,
) -> Result<(Compilation, DiagnosticSet), DiagnosticSet> {
    let mut ctx = CompilationCtx::new(glyph_map, tree, var_info, extra_features, opts);
    ctx.compile(&tree.typed_root());
    match ctx.build() {
        Ok((compilation, warnings)) => {
            let warnings = DiagnosticSet::new(warnings, tree, usize::MAX);
            Ok((compilation, warnings))
        }
        Err(errors) => {
            let errors = DiagnosticSet::new(errors, tree, usize::MAX);
            Err(errors)
        }
    }
}

/// Compile one master's (non-variable) FEA into the intermediate state used for merging.
///
/// A designspace may have a different `features.fea` per master. To combine
/// them, compile each one with this function, [`merge()`] the results into a
/// single variable [`PendingCompilation`], and call [`PendingCompilation::finish`]
/// once; the feature writer therefore runs once, on the merged result.
///
/// Unlike [`compile`] this takes no [`VariationInfo`]: a master's FEA is by
/// definition not variable, so variable metrics, conditionsets and glyphsapp
/// number values are rejected, as they would be when compiling a static font.
///
/// If successful, returns the [`PendingCompilation`], and any warnings. The
/// warnings are removed from the returned state, so they are not reported
/// again by [`PendingCompilation::finish`].
pub fn compile_for_merge(
    tree: &ParseTree,
    glyph_map: &GlyphMap,
    opts: Opts,
) -> Result<(PendingCompilation, DiagnosticSet), DiagnosticSet> {
    let mut ctx = CompilationCtx::<NopFeatureProvider, NopVariationInfo>::new(
        glyph_map, tree, None, None, opts,
    );
    ctx.compile(&tree.typed_root());
    let mut pending = ctx.get_pending_compilation();
    if pending.has_errors() {
        return Err(DiagnosticSet::new(pending.errors, tree, usize::MAX));
    }
    let warnings = std::mem::take(&mut pending.errors);
    Ok((pending, DiagnosticSet::new(warnings, tree, usize::MAX)))
}

/// A helper function for extracting the glyph order from a UFO
///
/// If the public.glyphOrder key is missing, or the glyphOrder is malformed,
/// this will return `None`.
#[cfg(feature = "norad")]
pub fn get_ufo_glyph_order(font: &norad::Font) -> Result<GlyphMap, UfoGlyphOrderError> {
    static GLYPH_ORDER_KEY: &str = "public.glyphOrder";

    font.lib
        .get(GLYPH_ORDER_KEY)
        .ok_or(UfoGlyphOrderError::KeyNotSet)?
        .as_array()
        .and_then(|name_array| {
            name_array
                .iter()
                .map(|val| val.as_string().map(GlyphName::new))
                .collect::<Option<Vec<_>>>()
        })
        .ok_or(UfoGlyphOrderError::Malformed)
        .and_then(|names| GlyphMap::new(names).map_err(Into::into))
}

/// A helper function for extracting glyph order from a font with a 'post' table
///
/// If 'post' is missing or malformed, this will return `None`.
pub fn get_post_glyph_order(font_data: &[u8]) -> Result<GlyphMap, FontGlyphOrderError> {
    use write_fonts::{
        from_obj::ToOwnedTable,
        read::{FontRef, TableProvider, tables::post::DEFAULT_GLYPH_NAMES},
        tables::post::Post,
    };
    let post: Post = FontRef::new(font_data)?.post()?.to_owned_table();
    post.glyph_name_index
        .as_ref()
        .and_then(|items| {
            items
                .iter()
                .map(|name_idx| match *name_idx {
                    i @ 0..=257 => Some(GlyphName::new(DEFAULT_GLYPH_NAMES[i as usize])),
                    i => post
                        .string_data
                        .as_ref()
                        .unwrap()
                        .get((i - 258) as usize)
                        .map(GlyphName::new),
                })
                .collect::<Option<Vec<_>>>()
        })
        .ok_or(FontGlyphOrderError::MissingNames)
        .and_then(|names| GlyphMap::new(names).map_err(Into::into))
}

/// Extract a glyph order from an ordered list of glyph names.
///
/// Input must contain one glyph per line.
pub fn parse_glyph_order(glyphs: &str) -> Result<GlyphMap, GlyphOrderError> {
    let map: GlyphMap = glyphs
        .lines()
        .filter(|l| !l.is_empty() && !l.starts_with('#'))
        .map(|line| {
            if line.bytes().any(|b| b.is_ascii_whitespace()) {
                Err(GlyphOrderError::NameError { name: line.into() })
            } else {
                Ok(GlyphName::new(line))
            }
        })
        .collect::<Result<Vec<_>, _>>()
        .and_then(GlyphMap::new)?;
    if map.get(".notdef") != Some(GlyphId16::NOTDEF) {
        Err(GlyphOrderError::MissingNotDef)
    } else {
        Ok(map)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn load_glyph_map() {
        let raw = std::fs::read_to_string("./test-data/simple_glyph_order.txt").unwrap();
        let glyph_map = parse_glyph_order(&raw).unwrap();
        assert_eq!(glyph_map.len(), 222);
        assert_eq!(glyph_map.get("space"), Some(GlyphId16::new(1)));
        assert_eq!(glyph_map.get("e.fina"), Some(GlyphId16::new(214)));
        assert!(!glyph_map.contains("e.nada"));
    }

    #[test]
    fn validate_and_compile_reject_incomplete_language_system() {
        // Arrange
        let (tree, _parse_errors) = crate::parse::parse_string("languagesystem DFLT ;");
        let glyph_map = GlyphMap::new([".notdef", "a", "b"]).unwrap();

        // Act
        let validation = validate::<NopVariationInfo>(&tree, &glyph_map, None);
        let compilation = compile::<NopVariationInfo, NopFeatureProvider>(
            &tree,
            &glyph_map,
            None,
            None,
            Opts::default(),
        );

        // Assert
        assert!(validation.has_errors());
        assert!(compilation.is_err());
    }

    #[test]
    fn validate_and_compile_reject_incomplete_feature() {
        // Arrange
        let (tree, _parse_errors) = crate::parse::parse_string("feature { sub a by b; } liga;");
        let glyph_map = GlyphMap::new([".notdef", "a", "b"]).unwrap();

        // Act
        let validation = validate::<NopVariationInfo>(&tree, &glyph_map, None);
        let compilation = compile::<NopVariationInfo, NopFeatureProvider>(
            &tree,
            &glyph_map,
            None,
            None,
            Opts::default(),
        );

        // Assert
        assert!(validation.has_errors());
        assert!(compilation.is_err());
    }
}

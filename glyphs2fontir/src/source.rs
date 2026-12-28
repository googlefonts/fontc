use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet, HashMap, HashSet},
    path::{Path, PathBuf},
    sync::Arc,
};

use chrono::DateTime;
use log::{debug, trace, warn};

use fontdrasil::{
    coords::{DesignCoord, NormalizedCoord, NormalizedLocation},
    orchestration::{Access, AccessBuilder, Work},
    types::{Axes, GlyphName},
};
use fontir::{
    error::{BadGlyph, BadGlyphKind, BadSource, Error},
    feature_variations::{NBox, overlay_feature_variations},
    ir::{
        self, AnchorBuilder, ColorGlyphs, ColorPalettes, Condition, ConditionSet,
        DEFAULT_VENDOR_ID, FEATURE_WRITERS_LIB_KEY, FeatureWriterOptionValue, FeatureWriterSpec,
        FilterScope, GlobalMetric, GlobalMetrics, GlobalMetricsBuilder, GlyphAnchors,
        GlyphInstance, GlyphOrder, KernGroup, KernSide, KerningInstance, KerningLocations,
        MetaTableValues, MiscMetadata, NameBuilder, NameKey, NamedInstance, Paint, PaintGlyph,
        PostscriptNames, PreliminaryGdefCategories, Rule, StaticMetadata, Substitution,
        VariableFeature, reject_duplicate_writers, validate_feature_writer,
    },
    orchestration::{Context, Flags, IrWork, WorkId},
    source::Source,
};
use glyphs_reader::{
    Font, FontMaster, Instance, InstanceType, Layer, Plist,
    glyphdata::{Category, GlyphData, Subcategory},
};
use indexmap::IndexMap;
use kurbo::Affine;
use ordered_float::OrderedFloat;
use smol_str::{SmolStr, format_smolstr};
use write_fonts::{
    tables::{
        gasp::{GaspRange, GaspRangeBehavior},
        gdef::GlyphClassDef,
        head,
        os2::SelectionFlags,
    },
    types::{NameId, Tag},
};

use crate::stat::to_stat_axes;
use crate::toir::{
    FontInfo, design_location, static_instances, to_ir_color, to_ir_contours_and_components,
    to_ir_features, to_ir_paint,
};

const UFO2FT_FILTERS: &str = "com.github.googlei18n.ufo2ft.filters";

#[derive(Debug, Clone)]
pub struct GlyphsIrSource {
    font_info: Arc<FontInfo>,
    source_path: Option<Arc<Path>>,
}

impl GlyphsIrSource {
    fn create_work_for_one_glyph(
        &self,
        glyph_name: GlyphName,
        base_name: Option<GlyphName>,
    ) -> Result<GlyphIrWork, Error> {
        Ok(GlyphIrWork {
            glyph_name,
            font_info: self.font_info.clone(),
            bracket_glyph_parent: base_name,
        })
    }
}

impl GlyphsIrSource {
    /// Load a .glyphs file or .glyphspackage.
    ///
    /// Builds the static instance with the given full name, if any, and
    /// applies the user-provided GlyphData files in `glyph_data` on top of the
    /// bundled data, later ones taking precedence.
    ///
    /// The full name is the instance's family name (else the font's) and its
    /// name, joined by a space, as glyphsLib names the instances fontmake `-i`
    /// matches. It must equal exactly one active static instance.
    ///
    /// If the source would build a variable font, the instance must be at the
    /// location of one of its masters, and only that master is built: fontc
    /// doesn't interpolate static instances. That also builds the static
    /// fonts of sources whose masters aren't compatible ("bag of statics",
    /// <https://github.com/googlefonts/fontc/issues/1288>).
    pub fn new(
        glyphs_file: &Path,
        instance: Option<&str>,
        glyph_data: &[PathBuf],
    ) -> Result<Self, Error> {
        let glyph_data = if glyph_data.is_empty() {
            GlyphData::default()
        } else {
            GlyphData::with_override_files(glyph_data).map_err(|e| {
                BadSource::custom(
                    glyphs_file.to_path_buf(),
                    format!("Unable to load glyph data from {glyph_data:?}: {e}"),
                )
            })?
        };
        // We have to read the glyphs file then shred it to figure out if anything changed
        let font_info = FontInfo::new(
            Font::load_with_glyph_data(glyphs_file, &glyph_data).map_err(|e| {
                BadSource::custom(
                    glyphs_file.to_path_buf(),
                    format!("Unable to read glyphs file: {e}"),
                )
            })?,
            instance,
        )
        // FontInfo doesn't know the path; put it on the --instance errors,
        // keeping their kind (and so the error chain)
        .map_err(|error| match error {
            Error::BadSource(error) => BadSource::new(glyphs_file, error.kind).into(),
            other => other,
        })?;

        Ok(Self {
            font_info: Arc::new(font_info),
            source_path: Some(glyphs_file.into()),
        })
    }
}

impl Source for GlyphsIrSource {
    fn create_static_metadata_work(&self) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(StaticMetadataWork(self.clone())))
    }

    fn create_global_metric_work(&self) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(GlobalMetricWork(self.font_info.clone())))
    }

    fn create_glyph_ir_work(&self) -> Result<Vec<Box<IrWork>>, fontir::error::Error> {
        let mut work: Vec<Box<IrWork>> = Vec::new();
        for glyph_name in self.font_info.font.glyph_order.iter() {
            work.push(Box::new(
                self.create_work_for_one_glyph(glyph_name.clone().into(), None)?,
            ));

            let glyph = self.font_info.font.glyphs.get(glyph_name.as_str()).unwrap();
            for bracket_name in bracket_glyph_names(glyph, &self.font_info.axes) {
                work.push(Box::new(self.create_work_for_one_glyph(
                    bracket_name.0,
                    Some(glyph_name.clone().into()),
                )?))
            }
        }
        Ok(work)
    }

    fn create_feature_ir_work(&self) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(FeatureWork {
            font_info: self.font_info.clone(),
            font_file_path: self.source_path.clone(),
        }))
    }

    fn create_kerning_locations_ir_work(&self) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(KerningLocationsWork(self.font_info.clone())))
    }

    fn create_kerning_instance_ir_work(
        &self,
        at: NormalizedLocation,
    ) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(KerningInstanceWork {
            font_info: self.font_info.clone(),
            location: at,
        }))
    }

    fn create_color_palette_work(
        &self,
    ) -> Result<Box<fontir::orchestration::IrWork>, fontir::error::Error> {
        Ok(Box::new(ColorPaletteWork {
            font_info: self.font_info.clone(),
        }))
    }

    fn create_color_glyphs_work(
        &self,
    ) -> Result<Box<fontir::orchestration::IrWork>, fontir::error::Error> {
        Ok(Box::new(ColorGlyphsWork {
            font_info: self.font_info.clone(),
        }))
    }

    fn compilation_flags(&self) -> Flags {
        let mut flags = Flags::empty();

        let Some(master) = self.font_info.font.default_master() else {
            // UNREACHABLE: FontInfo construction rejects fonts without a valid default master.
            log::error!("font has no default master; returning empty compilation flags");
            return flags;
        };
        if let Some(filters) = master
            .user_data
            .get(UFO2FT_FILTERS)
            .and_then(|pl| pl.as_array())
        {
            // ufo2ft filters explicitly defined in the default master's userData -
            // only set flags for filters that are present. This handles the case
            // where a .glyphs source was converted from DS+UFOs with an older version
            // of glyphsLib which didn't include certain filters, or the author
            // deliberately opted out of certain filters.
            for item in filters.iter().filter_map(Plist::as_dict) {
                let Some(name) = item.get("name").and_then(Plist::as_str) else {
                    continue;
                };
                match name {
                    "flattenComponents" => flags.set(Flags::FLATTEN_COMPONENTS, true),
                    "eraseOpenCorners" => flags.set(Flags::ERASE_OPEN_CORNERS, true),
                    // Glyphs sources handle this as a font transformation; the
                    // custom parameter below is authoritative.
                    "propagateAnchors" => (),
                    "decomposeTransformedComponents" => {
                        flags.set(Flags::DECOMPOSE_TRANSFORMED_COMPONENTS, true)
                    }
                    "decomposeComponents" => (),
                    other => log::info!("unhandled ufo2ft filter '{other}'"),
                }
            }
        } else {
            // No ufo2ft filters defined - use Glyphs native defaults
            flags.set(Flags::ERASE_OPEN_CORNERS, true);
        }
        if self
            .font_info
            .font
            .custom_parameters
            .propagate_anchors
            .unwrap_or(true)
        {
            flags.set(Flags::PROPAGATE_ANCHORS, true);
        }
        flags
    }

    /// The full names (`"{family} {name}"`) of the active static instances.
    fn instances(&self) -> Vec<String> {
        static_instances(&self.font_info.font)
            .into_iter()
            .map(|(_, name)| name)
            .collect()
    }
}

impl GlyphsIrSource {
    /// Load a Glyphs source from memory.
    ///
    /// Builds the static instance with the given full name, if any; see
    /// [`Self::new`] for how it is chosen.
    pub fn new_from_memory(data: &str, instance: Option<&str>) -> Result<Self, Error> {
        let font = Font::load_from_string(data).map_err(|e| {
            BadSource::custom(
                "<memory>".to_string(),
                format!("Unable to read glyphs file: {e}"),
            )
        })?;
        Ok(Self {
            font_info: Arc::new(FontInfo::new(font, instance)?),
            source_path: None,
        })
    }
}

/// Map a Glyphs name property key (such as `"familyNames"` or `"copyrights"`)
/// to its corresponding OpenType [`NameId`].
///
/// Returns `None` for keys that are handled separately (such as `"vendorID"`
/// and style-map keys) or unrecognized.
pub fn try_name_id(name: &str) -> Option<NameId> {
    match name {
        "copyrights" => Some(NameId::COPYRIGHT_NOTICE),
        "familyNames" => Some(NameId::FAMILY_NAME),
        "uniqueID" => Some(NameId::UNIQUE_ID),
        // Python appears to *only* use this for CFF topDict construction, not name
        // "postscriptFullName" => Some(NameId::FULL_NAME),
        "versionString" => Some(NameId::VERSION_STRING),
        "postscriptFontName" => Some(NameId::POSTSCRIPT_NAME),
        "trademarks" => Some(NameId::TRADEMARK),
        "manufacturers" => Some(NameId::MANUFACTURER),
        "designers" => Some(NameId::DESIGNER),
        "descriptions" => Some(NameId::DESCRIPTION),
        "manufacturerURL" => Some(NameId::VENDOR_URL),
        "designerURL" => Some(NameId::DESIGNER_URL),
        "licenses" => Some(NameId::LICENSE_DESCRIPTION),
        "licenseURL" => Some(NameId::LICENSE_URL),
        // ttx_diff suggests python doesn't care about this one
        //"compatibleFullNames" => Some(NameId::COMPATIBLE_FULL_NAME),
        "sampleTexts" => Some(NameId::SAMPLE_TEXT),
        "WWSSubfamilyName" => Some(NameId::WWS_SUBFAMILY_NAME),
        "WWSFamilyName" => Some(NameId::WWS_FAMILY_NAME),
        "preferredFamilyNames" => Some(NameId::TYPOGRAPHIC_FAMILY_NAME),
        "preferredSubfamilyNames" => Some(NameId::TYPOGRAPHIC_SUBFAMILY_NAME),
        "variationsPostScriptNamePrefix" => Some(NameId::VARIATIONS_POSTSCRIPT_NAME_PREFIX),
        "vendorID" => None, // handled separately
        // instance style names: styleMapFamilyNames is read by names() for
        // ID 1 alone, the others have no name record of their own
        "styleNames" | "styleMapFamilyNames" | "styleMapStyleNames" => None,
        _ => {
            warn!("Unknown 'name' entry {name}");
            None
        }
    }
}

fn try_language_id(lang: &str) -> Option<u16> {
    let lang_id = glyphs_reader::glyphs_to_opentype_lang_id(lang);
    if lang_id.is_none() {
        warn!("Unknown language code: {}", lang);
    }
    lang_id
}

/// The static export's style, and how it links to a family in ID 1.
///
/// Without an export, the default master's name stands in for the instance
/// name in IDs 1 and 17, as in glyphsLib.
struct ExportStyle<'a> {
    /// The instance name: ID 17's fallback and the source of ID 1's suffix
    style_name: &'a str,
    /// The export's linkStyle, ID 1's suffix
    link_style: Option<&'a str>,
}

impl<'a> ExportStyle<'a> {
    fn new(font: &'a Font, export: Option<&'a glyphs_reader::Instance>) -> Self {
        Self {
            style_name: export.map_or_else(
                || {
                    font.default_master()
                        .map(|m| m.name.as_str())
                        .unwrap_or_else(|| {
                            // UNREACHABLE: validated fonts always have a default master.
                            log::error!("font has no default master; using empty style name");
                            ""
                        })
                },
                |instance| instance.name.as_str(),
            ),
            link_style: export
                .and_then(|instance| instance.link_style.as_deref())
                .filter(|name| !name.is_empty() && *name != "Regular"),
        }
    }

    /// ID 1 for a family name: the family with the link style, else with
    /// what the flags leave of the style name.
    fn style_linked_family(&self, family: &str, flags: SelectionFlags) -> String {
        match self.link_style {
            Some(link) => format!("{family} {link}"),
            None => NameBuilder::style_map_family_name(family, self.style_name, flags),
        }
    }
}

/// Glyphs name property keys derived from the family name that are skipped when
/// a family name override is supplied so `NameBuilder` regenerates them.
const FAMILY_DERIVED_NAME_KEYS: [&str; 5] = [
    "postscriptFontName",
    "preferredFamilyNames",
    "uniqueID",
    "variationsPostScriptNamePrefix",
    "WWSFamilyName",
];

/// OpenType `NameId`s derived from the family name that are skipped from
/// `Name Table Entry` custom parameters when a family name override is supplied.
const FAMILY_DERIVED_NAME_IDS: [NameId; 7] = [
    NameId::FAMILY_NAME,
    NameId::UNIQUE_ID,
    NameId::FULL_NAME,
    NameId::POSTSCRIPT_NAME,
    NameId::TYPOGRAPHIC_FAMILY_NAME,
    NameId::WWS_FAMILY_NAME,
    NameId::VARIATIONS_POSTSCRIPT_NAME_PREFIX,
];

/// Build the OpenType `name` table records for a Glyphs font.
///
/// Combines the font's default-language names, those of the static `export`
/// instance (if any), localized names from both, style-linked and typographic
/// family/subfamily names derived from `flags`, and explicit `Name Table Entry`
/// custom parameters.
// TODO(anthrotype): accept the Variable Font Settings being built too.
pub fn names(
    font: &Font,
    export: Option<&Instance>,
    flags: SelectionFlags,
) -> HashMap<NameKey, String> {
    names_with_family_override(font, export, flags, None)
}

/// Build the OpenType `name` table records for a Glyphs font, optionally
/// overriding the family name.
///
/// When `family_name` is `None`, this is identical to [`names`].
///
/// When `family_name` is `Some(name)`:
/// - `name` is used as the family name instead of the font's (or `export`'s)
///   default or localized `familyNames` (and `export` style-map family /
///   PostScript names).
/// - Family-derived Glyphs name properties (`postscriptFontName`,
///   `preferredFamilyNames`, `uniqueID`, `variationsPostScriptNamePrefix`,
///   `WWSFamilyName`) and family-derived `Name Table Entry` custom parameters
///   (`FAMILY_NAME`, `UNIQUE_ID`, `FULL_NAME`, `POSTSCRIPT_NAME`,
///   `TYPOGRAPHIC_FAMILY_NAME`, `WWS_FAMILY_NAME`,
///   `VARIATIONS_POSTSCRIPT_NAME_PREFIX`) are skipped so [`NameBuilder`]
///   derives them consistently from `name`.
/// - All non-family name records and custom parameters are preserved.
pub fn names_with_family_override(
    font: &Font,
    export: Option<&Instance>,
    flags: SelectionFlags,
    family_name: Option<&str>,
) -> HashMap<NameKey, String> {
    let mut builder = NameBuilder::default();
    builder.set_version(font.version_major, font.version_minor);

    let export_names = export
        .into_iter()
        .flat_map(|instance| instance.default_names());
    for (name, value) in font.default_names().chain(export_names) {
        if family_name.is_some()
            && (name == "familyNames" || FAMILY_DERIVED_NAME_KEYS.contains(&name))
        {
            continue;
        }
        if let Some(name_id) = try_name_id(name) {
            builder.add(name_id, value.to_string());
        }
    }
    if let Some(family_name) = family_name {
        builder.add(NameId::FAMILY_NAME, family_name.to_string());
    }

    // An export's property replaces the font's property of the same key in
    // every language, as in Glyphs 3.5.
    let localized: Vec<_> = font
        .localized_names()
        .filter(|(key, _, _)| !export.is_some_and(|instance| instance.has_property(key)))
        .chain(
            export
                .into_iter()
                .flat_map(|instance| instance.localized_names()),
        )
        .filter(|(_, _, value)| !value.is_empty())
        .filter(|(key, _, _)| {
            family_name.is_none()
                || (*key != "familyNames"
                    && *key != "styleMapFamilyNames"
                    && !FAMILY_DERIVED_NAME_KEYS.contains(key))
        })
        .collect();
    let has_localized = |key: &str| localized.iter().any(|(k, _, _)| *k == key);
    // Preferred names stand in for the family and style names in IDs 16/17
    let has_preferred_family = builder.get(NameId::TYPOGRAPHIC_FAMILY_NAME).is_some()
        || has_localized("preferredFamilyNames");
    let has_preferred_subfamily = builder.get(NameId::TYPOGRAPHIC_SUBFAMILY_NAME).is_some()
        || has_localized("preferredSubfamilyNames");

    // ID 2 from the flags, which the export's isBold/isItalic already set
    let subfamily = if flags.contains(SelectionFlags::BOLD | SelectionFlags::ITALIC) {
        "Bold Italic"
    } else if flags.contains(SelectionFlags::BOLD) {
        "Bold"
    } else if flags.contains(SelectionFlags::ITALIC) {
        "Italic"
    } else {
        "Regular"
    };
    builder.add(NameId::SUBFAMILY_NAME, subfamily.to_string());
    let export_style = ExportStyle::new(font, export);
    // The export's styleMapFamilyName parameter (property in Glyphs 3) is the
    // style-linked family as written, ahead of the one its linkStyle builds:
    // glyphsLib applies the parameter after build_stylemap_names, and Glyphs
    // 3.5 agrees.
    let style_map_family = if family_name.is_some() {
        None
    } else {
        export
            .and_then(|instance| instance.get_default_name("styleMapFamilyNames"))
            .filter(|name| !name.is_empty())
    };
    let original_family = builder
        .get(NameId::FAMILY_NAME)
        .map(|s| s.to_string())
        .unwrap_or_default();
    builder.add(
        NameId::FAMILY_NAME,
        style_map_family.map_or_else(
            || export_style.style_linked_family(&original_family, flags),
            str::to_string,
        ),
    );
    // IDs 4, 6, 16 and 17 keep the family and style names
    if builder.get(NameId::TYPOGRAPHIC_FAMILY_NAME).is_none() {
        builder.add(NameId::TYPOGRAPHIC_FAMILY_NAME, original_family);
    }
    if builder.get(NameId::TYPOGRAPHIC_SUBFAMILY_NAME).is_none() {
        builder.add(
            NameId::TYPOGRAPHIC_SUBFAMILY_NAME,
            export_style.style_name.to_string(),
        );
    }

    if let Some(instance) = export {
        if family_name.is_none()
            && let Some(ps) = instance.postscript_name()
        {
            builder.add(NameId::POSTSCRIPT_NAME, ps.to_string());
        }
        if instance.get_default_name("versionString").is_none()
            && let Some(version) = &instance.custom_parameters.version_string
        {
            builder.add(NameId::VERSION_STRING, version.clone());
        }
    }

    let vendor = export
        .and_then(|instance| instance.custom_parameters.vendor_id.as_deref())
        .or(font.vendor_id())
        .unwrap_or(DEFAULT_VENDOR_ID);

    // The builder drops the typographic pair when it matches IDs 1 and 2
    let keep_typographic = builder.get(NameId::FAMILY_NAME)
        != builder.get(NameId::TYPOGRAPHIC_FAMILY_NAME)
        || builder.get(NameId::SUBFAMILY_NAME) != builder.get(NameId::TYPOGRAPHIC_SUBFAMILY_NAME);

    // For an export, family and style names feed IDs 1, 16 and 17 per language
    // as above: ID 1 takes the style map family, else the family with the
    // default-language style suffix (Glyphs 3.5 does the same); 16 and 17
    // take the family and style names unless preferred names stand in for
    // them, or the typographic pair is dropped (Glyphs keeps the pair whatever
    // its value). The other keys feed their own name ID. Glyphs also copies
    // the default-language value of IDs 2 and 4 under each family language;
    // that is left out.
    for (key, lang, value) in localized {
        let Some(lang_id) = try_language_id(lang) else {
            continue;
        };
        let record = match (key, export.is_some()) {
            ("familyNames", true) => {
                // A style map family, in any language, stands in for the
                // family in ID 1
                if style_map_family.is_none() {
                    builder.add_record(
                        NameKey::new_with_lang(NameId::FAMILY_NAME, lang_id),
                        export_style.style_linked_family(value, flags),
                    );
                }
                (keep_typographic && !has_preferred_family)
                    .then_some(NameId::TYPOGRAPHIC_FAMILY_NAME)
            }
            ("styleNames", true) => (keep_typographic && !has_preferred_subfamily)
                .then_some(NameId::TYPOGRAPHIC_SUBFAMILY_NAME),
            ("styleMapFamilyNames", true) => Some(NameId::FAMILY_NAME),
            (key, _) => try_name_id(key),
        };
        if let Some(name_id) = record {
            builder.add_record(NameKey::new_with_lang(name_id, lang_id), value.to_string());
        }
    }

    add_name_table_entries_filtered(&mut builder, font, export, family_name.is_some());

    builder.build(vendor)
}

/// Append `Name Table Entry` custom parameters from `font` (and `export`, if
/// any) to `builder`, last so explicit records win over derived ones.
pub fn add_name_table_entries(builder: &mut NameBuilder, font: &Font, export: Option<&Instance>) {
    add_name_table_entries_filtered(builder, font, export, false);
}

fn add_name_table_entries_filtered(
    builder: &mut NameBuilder,
    font: &Font,
    export: Option<&Instance>,
    skip_family_names: bool,
) {
    let export_entries = export
        .into_iter()
        .flat_map(|instance| &instance.custom_parameters.name_table_entries);
    for entry in font
        .custom_parameters
        .name_table_entries
        .iter()
        .chain(export_entries)
    {
        let name_id = NameId::new(entry.name_id);
        if skip_family_names && FAMILY_DERIVED_NAME_IDS.contains(&name_id) {
            continue;
        }
        let key = NameKey {
            name_id,
            platform_id: entry.platform_id,
            encoding_id: entry.encoding_id,
            lang_id: entry.lang_id,
        };
        builder.add_record(key, entry.value.clone());
    }
}

/// Read the `com.github.googlei18n.ufo2ft.featureWriters` config from font userData.
///
/// glyphsLib round-trips the key at the font level, so this mirrors ufo2fontir's
/// designspace-lib read but against the glyphs plist types. `None` means the key is
/// absent (use the defaults); `Some` (including an empty list, or one where every
/// entry was dropped) fully replaces them. Malformed entries warn and drop; a
/// malformed key or module and duplicate writers are hard errors.
fn feature_writers_from_user_data(
    user_data: &BTreeMap<SmolStr, Plist>,
) -> Result<Option<Vec<FeatureWriterSpec>>, Error> {
    let Some(value) = user_data.get(FEATURE_WRITERS_LIB_KEY) else {
        return Ok(None);
    };
    let Some(entries) = value.as_array() else {
        // ufo2ft iterates whatever it finds and drops every element, silently
        // building a font with no automatic features. A non-list value is always
        // an authoring mistake; refusing loudly beats shipping a featureless font.
        return Err(Error::UnsupportedFeatureWriters(
            "featureWriters userData key is not a list".into(),
        ));
    };
    let mut specs = Vec::new();
    for entry in entries {
        let Some(dict) = entry.as_dict() else {
            warn!("featureWriters entry is not a dict; dropping");
            continue;
        };
        let Some(class) = dict.get("class").and_then(Plist::as_str) else {
            warn!("featureWriters entry has no 'class'; dropping");
            continue;
        };
        let module = match dict.get("module") {
            None => None,
            Some(value) => match value.as_str() {
                Some(module) => Some(module),
                // ufo2ft would fail the import and drop the entry; a non-string
                // module is always an authoring mistake, so refuse loudly.
                None => {
                    return Err(Error::UnsupportedFeatureWriters(
                        "featureWriters 'module' is not a string".into(),
                    ));
                }
            },
        };
        let options = match dict.get("options") {
            None => Vec::new(),
            Some(Plist::Dictionary(opts)) => opts
                .iter()
                .map(|(k, v)| (k.to_string(), plist_to_feature_writer_option(k, v)))
                .collect(),
            Some(_) => {
                warn!("featureWriters 'options' is not a dict; dropping");
                continue;
            }
        };
        if let Some(spec) = validate_feature_writer(class, module, &options)? {
            specs.push(spec);
        }
    }
    reject_duplicate_writers(&specs)?;
    Ok(Some(specs))
}

/// Read the `decomposeComponents` entry of the ufo2ft filter list in the
/// default master's userData, if any.
fn decompose_components_from_user_data(
    user_data: &BTreeMap<SmolStr, Plist>,
) -> Option<FilterScope> {
    let filter = user_data
        .get(UFO2FT_FILTERS)?
        .as_array()?
        .iter()
        .filter_map(Plist::as_dict)
        .find(|f| f.get("name").and_then(Plist::as_str) == Some("decomposeComponents"))?;
    let scope = FilterScope::from_lists(filter.get("include"), filter.get("exclude"), |v| {
        v.as_array()?
            .iter()
            .map(|v| v.as_str().map(GlyphName::from))
            .collect()
    });
    if scope.is_none() {
        warn!(
            "ignoring decomposeComponents filter: include and exclude are mutually exclusive and must be lists of glyph names"
        );
    }
    scope
}

fn plist_to_feature_writer_option(key: &str, value: &Plist) -> FeatureWriterOptionValue {
    match value {
        // glyphs plist has no boolean type: booleans round-trip as integers. The
        // bool-valued options must map back to Boolean so the shared validator can
        // hard-error on their non-default values instead of silently dropping them.
        Plist::Integer(i @ (0 | 1)) if matches!(key, "ignoreMarks" | "groupMarkClasses") => {
            FeatureWriterOptionValue::Boolean(*i == 1)
        }
        Plist::Integer(i) => FeatureWriterOptionValue::Integer(*i),
        Plist::String(s) => FeatureWriterOptionValue::String(s.clone()),
        Plist::Array(items) => items
            .iter()
            .map(|v| v.as_str().map(str::to_string))
            .collect::<Option<Vec<_>>>()
            .map(FeatureWriterOptionValue::Array)
            .unwrap_or(FeatureWriterOptionValue::Other),
        _ => FeatureWriterOptionValue::Other,
    }
}

/// The OS/2 `achVendID` for a vendorID, keeping at most its first four bytes.
///
/// Glyphs.app and fontmake truncate a longer ID the same way. Name ID 3 is
/// built from the untruncated string.
pub fn vendor_id_tag(vendor_id: &str) -> Result<Tag, Error> {
    let bytes = vendor_id.as_bytes();
    let tag =
        Tag::new_checked(&bytes[..bytes.len().min(4)]).map_err(|cause| Error::InvalidTag {
            raw_tag: vendor_id.to_owned(),
            cause,
        })?;
    if bytes.len() > 4 {
        warn!("vendorID '{vendor_id}' is longer than four bytes, truncating to '{tag}'");
    }
    Ok(tag)
}

/// Compute OpenType OS/2 `fsSelection` flags for a Glyphs font and default master.
///
/// If `export` is provided, its `is_bold`, `is_italic`, `use_typo_metrics`, and
/// `has_wws_names` settings override those derived from `font` and `default_master`.
pub fn selection_flags(
    font: &Font,
    default_master: &FontMaster,
    export: Option<&Instance>,
) -> SelectionFlags {
    let italic_angle = default_master.italic_angle().map(|v| -v).unwrap_or(0.0);
    let master_name = &default_master.name;
    let mut flags = match font.custom_parameters.use_typo_metrics.unwrap_or_default() {
        true => SelectionFlags::USE_TYPO_METRICS,
        false => SelectionFlags::empty(),
    } | match font.custom_parameters.has_wws_names.unwrap_or_default() {
        true => SelectionFlags::WWS,
        false => SelectionFlags::empty(),
    } |
    // if there is an italic angle, or the master is named e.g. "Thin Italic", we're italic
    // <https://github.com/googlefonts/glyphsLib/pull/1178>
    match italic_angle != 0.0
        || master_name
            .split_ascii_whitespace()
            .any(|word| matches!(word, "Italic" | "Oblique"))
    {
        true => SelectionFlags::ITALIC,
        false => SelectionFlags::empty(),
    } |
    // https://github.com/googlefonts/glyphsLib/blob/87da5926/Lib/glyphsLib/builder/names.py#L39
    match master_name.as_str() {
        "Bold" | "Bold Italic" | "Bold Oblique" => SelectionFlags::BOLD,
        _ => SelectionFlags::empty(),
    };
    if let Some(instance) = export {
        flags.remove(SelectionFlags::ITALIC | SelectionFlags::BOLD);
        if instance.is_bold {
            flags.insert(SelectionFlags::BOLD);
        }
        if instance.is_italic {
            flags.insert(SelectionFlags::ITALIC);
        }
        if let Some(value) = instance.custom_parameters.use_typo_metrics {
            if value {
                flags.insert(SelectionFlags::USE_TYPO_METRICS);
            } else {
                flags.remove(SelectionFlags::USE_TYPO_METRICS);
            }
        }
        if let Some(value) = instance.custom_parameters.has_wws_names {
            if value {
                flags.insert(SelectionFlags::WWS);
            } else {
                flags.remove(SelectionFlags::WWS);
            }
        }
    }
    if flags.intersection(SelectionFlags::ITALIC | SelectionFlags::BOLD) == SelectionFlags::empty()
    {
        flags |= SelectionFlags::REGULAR;
    }
    flags
}

fn head_flags_from_bit_indices(bit_indices: &[i64]) -> head::Flags {
    head::Flags::from_bits_truncate(
        bit_indices
            .iter()
            .filter_map(|bit| u32::try_from(*bit).ok().and_then(|s| 1u16.checked_shl(s)))
            .fold(0u16, |acc, mask| acc | mask),
    )
}

/// Populate [`MiscMetadata`] fields from a Glyphs `font`, `default_master`,
/// optional static `export` instance, and precomputed `selection_flags`.
///
/// This mirrors the metadata extraction performed by [`GlyphsIrSource`] (vendor
/// ID, OS/2 flags and ranges, PANOSE, version, `head` flags, creation date,
/// `meta`, `gasp`, feature-writer and component-decomposition userData, Unicode
/// variation sequences, and variable font filename hints).
pub fn populate_misc_metadata(
    misc: &mut MiscMetadata,
    font: &Font,
    default_master: &FontMaster,
    export: Option<&Instance>,
    selection_flags: SelectionFlags,
) -> Result<(), Error> {
    misc.selection_flags = selection_flags;
    misc.feature_generation = feature_writers_from_user_data(&font.user_data)?;
    misc.decompose_components = decompose_components_from_user_data(&default_master.user_data);

    // treat empty string or all spaces as equivalent to no value; it means
    // 'null', per the spec
    if let Some(vendor_id) = font.vendor_id().filter(|id| !id.trim().is_empty()) {
        misc.vendor_id = vendor_id_tag(vendor_id)?;
    }

    // Default per <https://github.com/googlefonts/glyphsLib/blob/cb8a4a914b0a33431f0a77f474bf57eec2f19bcc/Lib/glyphsLib/builder/custom_params.py#L1117-L1119>
    misc.fs_type = font.custom_parameters.fs_type.or(Some(1 << 3));

    misc.is_fixed_pitch = font.custom_parameters.is_fixed_pitch;

    misc.unicode_range_bits = font
        .custom_parameters
        .unicode_range_bits
        .as_ref()
        .map(|bits| bits.iter().copied().collect());
    misc.codepage_range_bits = font
        .custom_parameters
        .codepage_range_bits
        .as_ref()
        .map(|bits| bits.iter().copied().collect());

    // PANOSE and meta also come from the Variable Font Settings named like
    // the default master, if there's no static export.
    let export_settings = export.or_else(|| font.variable_export_settings(default_master));
    if let Some(raw_panose) = export_settings
        .and_then(|di| di.custom_parameters.panose.as_ref())
        .or(default_master.custom_parameters.panose.as_ref())
        .or(font.custom_parameters.panose.as_ref())
    {
        let mut bytes = [0u8; 10];
        bytes
            .iter_mut()
            .zip(raw_panose)
            .for_each(|(dst, src)| *dst = *src as u8);
        misc.panose = Some(bytes.into());
    }

    misc.version_major = font.version_major;
    misc.version_minor = font.version_minor;
    if let Some(lowest_rec_ppm) = font.custom_parameters.lowest_rec_ppem {
        misc.lowest_rec_ppm = lowest_rec_ppm as _;
    }

    if let Some(bit_indices) = &font.custom_parameters.head_flags {
        misc.head_flags = head_flags_from_bit_indices(bit_indices);
    }

    misc.created = font
        .date
        .as_ref()
        .and_then(|raw_date| {
            let parsed =
                DateTime::parse_from_str(raw_date, "%Y-%m-%d %H:%M:%S %z").map(|nd| nd.into());
            if let Err(e) = parsed {
                warn!("Invalid creation date: {raw_date}: {e:?}");
            }
            parsed.ok()
        })
        .or(misc.created);

    if let Some(meta_table) = export_settings
        .and_then(|di| di.custom_parameters.meta_table.as_ref())
        .or(default_master.custom_parameters.meta_table.as_ref())
        .or(font.custom_parameters.meta_table.as_ref())
    {
        misc.meta_table = Some(MetaTableValues {
            dlng: meta_table.dlng.clone(),
            slng: meta_table.slng.clone(),
        });
    }

    if let Some(gasp) = export
        .and_then(|instance| instance.custom_parameters.gasp_table.as_ref())
        .or(font.custom_parameters.gasp_table.as_ref())
    {
        for (max_ppem, behavior) in gasp.iter() {
            let Ok(range_max_ppem) = (*max_ppem).try_into() else {
                warn!("Invalid gasp entry, rangeMaxPPEM {max_ppem} out of bounds, ignoring range");
                continue;
            };
            let range_gasp_behavior = GaspRangeBehavior::from_bits_truncate(*behavior as u16);
            if range_gasp_behavior == GaspRangeBehavior::empty() {
                warn!(
                    "Invalid gasp entry at rangeMaxPPEM {max_ppem}, no behavior bits set by {behavior}, ignoring range"
                );
                continue;
            }
            misc.gasp.push(GaspRange {
                range_max_ppem,
                range_gasp_behavior,
            });
        }
    }

    if let Some(instance) = export {
        let cp = &instance.custom_parameters;
        // Classes remain meaningful after StaticMetadata removes point axes.
        // Glyphs.app exports the instance's own classes, whatever its
        // location and the axis mappings; glyphsLib derives them from
        // the instance's user location.
        misc.us_weight_class = Some(instance.weight_class.unwrap_or(400).clamp(1, 1000));
        misc.us_width_class = Some(instance.width_class.unwrap_or(5));
        misc.fs_type = cp.fs_type.or(misc.fs_type);
        misc.is_fixed_pitch = cp.is_fixed_pitch.or(misc.is_fixed_pitch);
        if let Some(bits) = &cp.unicode_range_bits {
            misc.unicode_range_bits = Some(bits.iter().copied().collect());
        }
        if let Some(bits) = &cp.codepage_range_bits {
            misc.codepage_range_bits = Some(bits.iter().copied().collect());
        }
        if let Some(ppem) = cp.lowest_rec_ppem {
            misc.lowest_rec_ppm = ppem as _;
        }
        if let Some(bits) = &cp.head_flags {
            misc.head_flags = head_flags_from_bit_indices(bits);
        }
        if let Some(vendor) = cp.vendor_id.as_deref().or(font.vendor_id()) {
            misc.vendor_id = if vendor.trim().is_empty() {
                Tag::new(b"    ")
            } else {
                vendor_id_tag(vendor)?
            };
        }
    }

    misc.unicode_variation_sequences = unicode_variation_sequences(font);

    // If we are exporting a variable font, try to set its filename
    if export.is_none() && font.masters.len() > 1 {
        misc.requested_filename = font.custom_parameters.variable_font_file_name.clone();
    }

    Ok(())
}

/// Populate global metrics in `metrics` for a single Glyphs `master` at `pos`.
///
/// Applies Glyphs/glyphsLib fallback defaults, master and font custom
/// parameters (with optional static `export` overrides), clockwise-to-counter-clockwise
/// italic angle conversion, and [`GlobalMetricsBuilder::populate_defaults`].
pub fn populate_master_global_metrics(
    metrics: &mut GlobalMetricsBuilder,
    pos: &NormalizedLocation,
    font: &Font,
    master: &FontMaster,
    export: Option<&Instance>,
) {
    let export_cp = export.map(|e| &e.custom_parameters);

    // glyphsLib <https://github.com/googlefonts/glyphsLib/blob/1cb4fc5ae2/Lib/glyphsLib/classes.py#L1590-L1601>
    let cap_height = master.cap_height().unwrap_or(700.0);
    let x_height = master.x_height().unwrap_or(500.0);
    let ascender = master.ascender().unwrap_or(800.0);
    let descender = master.descender().unwrap_or(-200.0);

    metrics.set_if_some(GlobalMetric::CapHeight, pos.clone(), Some(cap_height));
    metrics.set_if_some(GlobalMetric::XHeight, pos.clone(), Some(x_height));

    // Some .glyphs files have a negative win descent so abs()
    // we don't use the macro here because of the special abs() logic
    metrics.set_if_some(
        GlobalMetric::Os2WinDescent,
        pos.clone(),
        export_cp
            .and_then(|cp| cp.win_descent)
            .or(master.custom_parameters.win_descent)
            .or(font.custom_parameters.win_descent)
            .map(|v| v.abs() as f64),
    );

    macro_rules! set_metric {
        // the most common pattern
        ($variant:ident, $field_name:ident) => {
            set_metric!(
                $variant,
                export_cp
                    .and_then(|cp| cp.$field_name)
                    .or(master.custom_parameters.$field_name)
                    .or(font.custom_parameters.$field_name)
                    .map(|v| v as f64)
            )
        };
        // a few fields have a manual default though
        ($variant:ident, $field_name:ident, $fallback:literal) => {
            set_metric!(
                $variant,
                export_cp
                    .and_then(|cp| cp.$field_name)
                    .or(master.custom_parameters.$field_name)
                    .or(font.custom_parameters.$field_name)
                    .or(Some($fallback.into()))
            )
        };
        // base case, both branches above resolve to this
        ($variant:ident, $getter:expr_2021 ) => {
            metrics.set_if_some(GlobalMetric::$variant, pos.clone(), $getter)
        };
    }
    set_metric!(Os2TypoAscender, typo_ascender);
    set_metric!(Os2TypoDescender, typo_descender);
    set_metric!(Os2TypoLineGap, typo_line_gap);
    set_metric!(Os2WinAscent, win_ascent);
    set_metric!(StrikeoutPosition, strikeout_position);
    set_metric!(StrikeoutSize, strikeout_size);
    set_metric!(SubscriptXOffset, subscript_x_offset);
    set_metric!(SubscriptXSize, subscript_x_size);
    set_metric!(SubscriptYOffset, subscript_y_offset);
    set_metric!(SubscriptYSize, subscript_y_size);
    set_metric!(SuperscriptXOffset, superscript_x_offset);
    set_metric!(SuperscriptXSize, superscript_x_size);
    set_metric!(SuperscriptYOffset, superscript_y_offset);
    set_metric!(SuperscriptYSize, superscript_y_size);
    set_metric!(HheaAscender, hhea_ascender);
    set_metric!(HheaDescender, hhea_descender);
    set_metric!(HheaLineGap, hhea_line_gap);
    set_metric!(CaretSlopeRun, hhea_caret_slope_run);
    set_metric!(CaretSlopeRise, hhea_caret_slope_rise);
    set_metric!(CaretOffset, hhea_caret_offset);
    // 50.0 is the Glyphs default <https://github.com/googlefonts/glyphsLib/blob/9d5828d874110c42dfc5f542db8eb84f88641eb5/Lib/glyphsLib/builder/custom_params.py#L1136-L1156>
    set_metric!(UnderlineThickness, underline_thickness, 50.0);
    // -100.0 is the Glyphs default <https://github.com/googlefonts/glyphsLib/blob/9d5828d874110c42dfc5f542db8eb84f88641eb5/Lib/glyphsLib/builder/custom_params.py#L1136-L1156>
    set_metric!(UnderlinePosition, underline_position, -100.0);
    set_metric!(VheaCaretSlopeRise, vhea_caret_slope_rise);
    set_metric!(VheaCaretSlopeRun, vhea_caret_slope_run);
    set_metric!(VheaCaretOffset, vhea_caret_offset);

    // https://github.com/googlefonts/glyphsLib/blob/c4db6b981d577f456d64ebe9993818770e170454/Lib/glyphsLib/builder/masters.py#L74-L92
    metrics.set(
        GlobalMetric::VheaAscender,
        pos.clone(),
        export_cp
            .and_then(|cp| cp.vhea_ascender)
            .or(master.custom_parameters.vhea_ascender)
            .or(font.custom_parameters.vhea_ascender)
            .map(|v| v as f64)
            .unwrap_or(font.units_per_em as f64 / 2.0),
    );
    metrics.set(
        GlobalMetric::VheaDescender,
        pos.clone(),
        export_cp
            .and_then(|cp| cp.vhea_descender)
            .or(master.custom_parameters.vhea_descender)
            .or(font.custom_parameters.vhea_descender)
            .map(|v| v as f64)
            .unwrap_or(-(font.units_per_em as f64 / 2.0)),
    );
    metrics.set(
        GlobalMetric::VheaLineGap,
        pos.clone(),
        export_cp
            .and_then(|cp| cp.vhea_line_gap)
            .or(master.custom_parameters.vhea_line_gap)
            .or(font.custom_parameters.vhea_line_gap)
            .map(|v| v as f64)
            .unwrap_or(font.units_per_em as f64),
    );

    metrics.populate_defaults(
        pos,
        font.units_per_em,
        Some(x_height),
        Some(ascender),
        Some(descender),
        // turn clockwise angle counter-clockwise
        master.italic_angle().map(|v| -v),
    );
}

#[derive(Debug)]
struct StaticMetadataWork(GlyphsIrSource);

impl Work<Context, WorkId, Error> for StaticMetadataWork {
    fn id(&self) -> WorkId {
        WorkId::StaticMetadata
    }

    fn also_completes(&self) -> Vec<WorkId> {
        vec![
            WorkId::PreliminaryGlyphOrder,
            WorkId::PreliminaryGdefCategories,
        ]
    }

    #[tracing::instrument(name = "glyphs2fontir::StaticMetadataWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        let font_info = self.0.font_info.as_ref();
        let font = &font_info.font;
        debug!(
            "Static metadata for {}",
            font.get_default_name("familyNames")
                .unwrap_or("<nameless family>")
        );
        let export = font_info.export();
        let axes = font_info.axes.clone();
        let named_instances = font
            .instances
            .iter()
            .filter_map(|inst| {
                if inst.type_ != InstanceType::Single || !inst.active {
                    return None;
                }
                // like fontmake, leave out instances outside the axis, which
                // would need extrapolating. Compare in user space like fontTools'
                // designspaceLib.split: the axis ends need not map to the extreme
                // design values, e.g. with a decreasing or non-monotonic mapping
                if let Some((axis, pos)) = axes.iter().zip(&inst.axes_values).find(|(axis, pos)| {
                    let pos = DesignCoord::new(**pos).to_user(&axis.converter);
                    !axis.is_point() && (pos < axis.min || pos > axis.max)
                }) {
                    warn!(
                        "Instance {}: {} {pos} is outside the axis, it can't be \
                         interpolated",
                        inst.name, axis.name
                    );
                    return None;
                }
                Some(NamedInstance {
                    name: inst.name.clone(),
                    postscript_name: inst.postscript_name().map(str::to_string),
                    location: font_info
                        .locations
                        .get(&inst.axes_values)
                        .map(|nc| nc.to_user(&axes).unwrap())
                        .unwrap(),
                })
            })
            .collect();
        let global_locations = font
            .masters
            .iter()
            .map(|m| font_info.locations.get(&m.axes_values).cloned().unwrap())
            .collect();

        let number_values = get_number_values(font_info, font);
        let stat_axes = to_stat_axes(font, &axes);

        let default_master = font
            .default_master()
            .ok_or_else(|| BadSource::custom("", "Font has no default master"))?;

        // negate the italic angle because it's clockwise in Glyphs.app whereas it's
        // counter-clockwise in UFO/OpenType and our GlobalMetrics follow the latter
        // https://github.com/googlefonts/glyphsLib/blob/f162e7/Lib/glyphsLib/builder/masters.py#L36
        let italic_angle = default_master.italic_angle().map(|v| -v).unwrap_or(0.0);

        warn_master_font_custom_param_mismatch(font);

        let selection_flags = selection_flags(font, default_master, export);

        // GDEF categories for .glyphs sources are now computed using a two-phase approach:
        // - Preliminary categories (without anchor inspection) computed here.
        // - Final categories (with anchor inspection) computed after anchor propagation
        //   in fontir/src/glyph.rs
        let preliminary_gdef_categories = make_preliminary_glyph_categories(font_info);

        // Build vertical metrics if:
        // 1. At least one glyph defines a vertical attribute (vertWidth/vertOrigin), OR
        // 2. All three vhea custom parameters are explicitly defined (at font or master level)
        //
        // To match ufo2ft, require all three vhea params (ascender, descender, lineGap):
        // https://github.com/googlefonts/ufo2ft/blob/28acf8870487/Lib/ufo2ft/outlineCompiler.py#L154-L163
        // https://github.com/googlefonts/fontc/issues/1859
        let has_all_vhea_params = |cp: &glyphs_reader::CustomParameters| {
            cp.vhea_ascender.is_some() && cp.vhea_descender.is_some() && cp.vhea_line_gap.is_some()
        };
        let has_vhea_params = has_all_vhea_params(&font.custom_parameters)
            || font
                .masters
                .iter()
                .any(|m| has_all_vhea_params(&m.custom_parameters));
        let has_glyph_vertical_attrs = font
            .glyphs
            .values()
            .flat_map(|glyph| glyph.layers.iter())
            .any(|layer| layer.vert_width.is_some() || layer.vert_origin.is_some());
        let build_vertical = has_vhea_params
            || has_glyph_vertical_attrs
            || export.is_some_and(|instance| has_all_vhea_params(&instance.custom_parameters));

        let dont_use_prod_names = export
            .and_then(|instance| instance.custom_parameters.dont_use_production_names)
            .or(font.custom_parameters.dont_use_production_names)
            .unwrap_or(false);

        let postscript_names =
            if context.flags.contains(Flags::PRODUCTION_NAMES) && !dont_use_prod_names {
                let mut postscript_names = PostscriptNames::default();
                for glyph in font.glyphs.values() {
                    if let Some(production_name) = glyph.production_name.as_ref() {
                        postscript_names
                            .insert(glyph.name.clone().into(), production_name.clone().into());

                        for (bracket_name, _) in bracket_glyph_names(glyph, &axes) {
                            let bracket_suffix = bracket_name
                                .as_str()
                                .strip_prefix(glyph.name.as_str())
                                .expect("glyph name always a prefix of bracket glyph name");
                            let bracket_prod_name =
                                smol_str::format_smolstr!("{production_name}{bracket_suffix}");
                            postscript_names.insert(bracket_name, bracket_prod_name.into());
                        }
                    }
                }
                Some(postscript_names)
            } else {
                None
            };

        let variations = make_feature_variations(font_info);
        let mut static_metadata = StaticMetadata::new(
            font.units_per_em,
            names(font, export, selection_flags),
            axes.into_inner(),
            named_instances,
            global_locations,
            postscript_names,
            italic_angle,
            number_values,
            build_vertical,
        )
        .map_err(Error::VariationModelError)?;
        if let Some(stat_axes) = stat_axes {
            // glyphsLib's fixed elided fallback name
            static_metadata.set_stat(stat_axes, Some("Regular".to_string()))?;
        }
        static_metadata.variations = variations;
        populate_misc_metadata(
            &mut static_metadata.misc,
            font,
            default_master,
            export,
            selection_flags,
        )?;

        // Bracket and color glyphs are absent from public.glyphOrder, so ufo2ft
        // appends them together in sorted order.
        // <https://github.com/googlefonts/ufo2ft/blob/9b9ced585/Lib/ufo2ft/util.py#L32-L54>
        let color_glyphs: HashSet<&SmolStr> = font_info.color_glyphs.values().flatten().collect();
        let mut glyph_order: GlyphOrder = font
            .glyph_order
            .iter()
            .filter(|name| !color_glyphs.contains(name))
            .cloned()
            .map(Into::into)
            .collect();

        let mut generated_glyphs = font
            .glyphs
            .values()
            .filter(|g| g.export)
            .flat_map(|g| {
                bracket_glyph_names(g, &static_metadata.axes).map(|(bracket_name, _)| bracket_name)
            })
            .chain(
                color_glyphs
                    .iter()
                    .map(|name| GlyphName::from(name.as_str())),
            )
            .collect::<Vec<_>>();
        generated_glyphs.sort();
        glyph_order.extend(generated_glyphs);

        context.static_metadata.set(static_metadata);
        context.preliminary_glyph_order.set(glyph_order);
        context
            .preliminary_gdef_categories
            .set(preliminary_gdef_categories);
        Ok(())
    }
}

/// The variation selector a `.uvNNN` glyph name suffix stands for, if any.
///
/// <https://github.com/googlefonts/glyphsLib/blob/bb60aebe/Lib/glyphsLib/builder/glyph.py#L53-L69>
fn variation_selector_for_suffix(suffix: &str) -> Option<u32> {
    let digits = suffix.strip_prefix("uv")?;
    if digits.len() != 3 || !digits.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    match digits.parse::<u32>().ok()? {
        n @ 1..=16 => Some(0xFE00 + n - 1),
        n @ 17..=256 => Some(0xE0100 + n - 17),
        _ => None,
    }
}

/// <https://github.com/googlefonts/glyphsLib/blob/bb60aebe/Lib/glyphsLib/builder/glyph.py#L96-L106>
fn unicode_variation_sequences(font: &Font) -> BTreeMap<u32, BTreeMap<u32, GlyphName>> {
    let mut sequences: BTreeMap<u32, BTreeMap<u32, GlyphName>> = BTreeMap::new();
    for glyph in font.glyphs.values().filter(|g| g.export) {
        let Some((base_name, suffix)) = glyph.name.rsplit_once('.') else {
            continue;
        };
        let Some(selector) = variation_selector_for_suffix(suffix) else {
            continue;
        };
        let Some(codepoint) = font
            .glyphs
            .get(base_name)
            .and_then(|base| base.unicode.first().copied())
        else {
            continue;
        };
        sequences
            .entry(selector)
            .or_default()
            .insert(codepoint, glyph.name.clone().into());
    }
    sequences
}

fn make_feature_variations(fontinfo: &FontInfo) -> Option<VariableFeature> {
    // by default, glyphs registers feature variations under 'rlig'
    // https://glyphsapp.com/learn/switching-shapes#g-1-alternate-layers-bracket-layers__feature-variations
    // but glyphsLib uses rvrn, so we go with that?
    // https://github.com/googlefonts/glyphsLib/blob/c4db6b981d/Lib/glyphsLib/builder/bracket_layers.py#L63
    const DEFAULT_FEATURE: Tag = Tag::new(b"rvrn");
    let mut rules = Vec::new();
    for glyph_name in &fontinfo.font.glyph_order {
        let glyph = fontinfo.font.glyphs.get(glyph_name).unwrap();
        if !glyph.export {
            continue;
        }
        for (condset, (sub_name, _layers)) in bracket_glyphs(glyph, &fontinfo.axes) {
            let nbox = condset_to_nbox(condset, &fontinfo.axes);
            rules.push((
                vec![nbox].into(),
                BTreeMap::from([(glyph.name.clone().into(), sub_name)]),
            ));
        }
    }
    if rules.is_empty() {
        return None;
    }

    //https://github.com/googlefonts/glyphsLib/blob/bb17c74be/Lib/glyphsLib/builder/bracket_layers.py#L52
    let overlayed = overlay_feature_variations(rules);

    let raw_feature = fontinfo
        .font
        .custom_parameters
        .feature_for_feature_variations
        .as_ref();
    let feature = raw_feature.and_then(|s| s.parse::<Tag>().ok());
    if feature.is_none() {
        log::warn!("invalid or missing param 'Feature for Feature Variations': {raw_feature:?}");
    }
    let features = vec![feature.unwrap_or(DEFAULT_FEATURE)];
    let rules = overlayed
        .into_iter()
        .map(|(condset, substitutions)| Rule {
            conditions: vec![nbox_to_condset(condset, &fontinfo.axes)],
            substitutions: substitutions
                .into_iter()
                .flatten()
                .map(|(replace, with)| Substitution { replace, with })
                .collect(),
        })
        .collect();

    Some(VariableFeature { features, rules })
}

fn nbox_to_condset(nbox: NBox, axes: &Axes) -> ConditionSet {
    nbox.iter()
        .map(|(tag, (min, max))| {
            let axis = axes.get(&tag).unwrap();
            let min = min.to_design(&axis.converter);
            let max = max.to_design(&axis.converter);

            Condition::new(tag, Some(min.min(max)), Some(min.max(max)))
        })
        .collect()
}

fn condset_to_nbox(condset: ConditionSet, axes: &Axes) -> NBox {
    condset
        .iter()
        .filter_map(|cond| {
            let axis = axes.get(&cond.axis)?;
            let axis_min = axis.min.to_design(&axis.converter);
            let axis_max = axis.max.to_design(&axis.converter);
            let (axis_min, axis_max) = (axis_min.min(axis_max), axis_min.max(axis_max));
            // we can filter out conditions with no min/max, or when min/max are
            // equal to the axis defaults: these are equivalent and lead to us
            // generating unnecessary conditions (since by default a missing
            // axis is treated as fully matching)
            let cond_min = cond.min.as_ref().unwrap_or(&axis_min);
            let cond_max = cond.max.as_ref().unwrap_or(&axis_max);

            if (cond_min, cond_max) == (&axis_min, &axis_max) {
                return None;
            }
            let min = cond_min.to_normalized(&axis.converter);
            let max = cond_max.to_normalized(&axis.converter);
            Some((cond.axis, (min.min(max), min.max(max))))
        })
        .collect()
}

pub(crate) fn bracket_glyph_names<'a>(
    glyph: &'a glyphs_reader::Glyph,
    axes: &Axes,
) -> impl Iterator<Item = (GlyphName, Vec<&'a Layer>)> + use<'a> {
    bracket_glyphs(glyph, axes).map(|x| x.1)
}

fn bracket_glyphs<'a>(
    glyph: &'a glyphs_reader::Glyph,
    axes: &Axes,
) -> impl Iterator<Item = (ConditionSet, (GlyphName, Vec<&'a Layer>))> + use<'a> {
    let mut seen_sets = IndexMap::new();
    for layer in &glyph.bracket_layers {
        let condition_set = get_bracket_info(layer, axes);
        let next_alt = seen_sets.len() + 1;
        seen_sets
            .entry(condition_set)
            .or_insert_with(|| {
                (
                    //https://github.com/googlefonts/glyphsLib/blob/c4db6b981d577f/Lib/glyphsLib/builder/bracket_layers.py#L127
                    smol_str::format_smolstr!("{}.BRACKET.varAlt{next_alt:02}", glyph.name,).into(),
                    Vec::new(),
                )
            })
            .1
            .push(layer);
    }
    seen_sets.into_iter()
}

// https://github.com/googlefonts/glyphsLib/blob/c4db6b981d/Lib/glyphsLib/classes.py#L3947
fn get_bracket_info(layer: &Layer, axes: &Axes) -> ConditionSet {
    assert!(
        !layer.attributes.axis_rules.is_empty(),
        "all bracket layers have axis rules"
    );

    axes.iter()
        .filter(|ax| !ax.is_point())
        .zip(&layer.attributes.axis_rules)
        .map(|(axis, rule)| {
            let axis_min = axis.min.to_design(&axis.converter);
            let axis_max = axis.max.to_design(&axis.converter);
            let min = rule
                .min
                .map(DesignCoord::new)
                .unwrap_or(axis_min.min(axis_max));
            let max = rule
                .max
                .map(DesignCoord::new)
                .unwrap_or(axis_min.max(axis_max));
            Condition::new(axis.tag, min.into(), max.into())
        })
        .collect()
}

/// Compute GDEF glyph categories using only category and subcategory, no anchor inspection.
fn make_preliminary_glyph_categories(font_info: &FontInfo) -> PreliminaryGdefCategories {
    let font = &font_info.font;
    let axes = &font_info.axes;
    // glyphsLib computes categories before it splits color layers into glyphs
    // <https://github.com/googlefonts/glyphsLib/blob/bb60aebe/Lib/glyphsLib/builder/builders.py#L255-L258>
    let color_glyphs: HashSet<&SmolStr> = font_info.color_glyphs.values().flatten().collect();
    let glyphs = || {
        font.glyphs
            .values()
            .filter(|glyph| !color_glyphs.contains(&glyph.name))
    };
    let mark_category_glyphs = glyphs()
        .filter(|glyph| glyph.category == Some(Category::Mark))
        .flat_map(|glyph| {
            std::iter::once(glyph.name.clone().into())
                .chain(bracket_glyph_names(glyph, axes).map(|(name, _)| name))
        })
        .collect();
    let categories = glyphs()
        .flat_map(|glyph| {
            let main = category_for_glyph_preliminary(glyph.category, glyph.sub_category)
                .map(|cat| (glyph.name.clone().into(), cat));

            // Also handle bracket glyphs
            main.into_iter()
                .chain(
                    bracket_glyph_names(glyph, axes).filter_map(|(name, _layers)| {
                        category_for_glyph_preliminary(glyph.category, glyph.sub_category)
                            .map(|cat| (name, cat))
                    }),
                )
        })
        .collect();
    let excluded = color_glyphs
        .iter()
        .map(|name| (*name).clone().into())
        .collect();

    PreliminaryGdefCategories {
        categories,
        infer_from_anchors: true,
        mark_category_glyphs,
        excluded,
    }
}

fn get_number_values(
    fontinfo: &FontInfo,
    font: &Font,
) -> Option<HashMap<NormalizedLocation, BTreeMap<SmolStr, OrderedFloat<f64>>>> {
    let Some(default_master) = font.default_master() else {
        // UNREACHABLE: StaticMetadataWork requires a valid default master.
        log::error!("font has no default master; skipping number values");
        return None;
    };
    if default_master.number_values.is_empty() {
        return None;
    }
    let values = font
        .masters
        .iter()
        .map(|m| {
            let location = fontinfo.locations.get(&m.axes_values).cloned().unwrap();
            (location, m.number_values.clone())
        })
        .collect();
    Some(values)
}

/// Compute preliminary GDEF glyph category WITHOUT anchor inspection.
///
/// Returns only Mark and Ligature; Base entries will be added later after anchor propagation.
fn category_for_glyph_preliminary(
    category: Option<Category>,
    sub_category: Option<Subcategory>,
) -> Option<GlyphClassDef> {
    match (category, sub_category) {
        (
            Some(Category::Mark),
            Some(Subcategory::Nonspacing) | Some(Subcategory::SpacingCombining),
        ) => Some(GlyphClassDef::Mark),
        (_, Some(Subcategory::Ligature)) => Some(GlyphClassDef::Ligature),
        // Don't determine Base yet, requires anchor inspection.
        // GlyphClassDef::Component is unused
        _ => None,
    }
}

#[derive(Debug)]
struct GlobalMetricWork(Arc<FontInfo>);

impl Work<Context, WorkId, Error> for GlobalMetricWork {
    fn id(&self) -> WorkId {
        WorkId::GlobalMetrics
    }

    fn read_access(&self) -> Access<WorkId> {
        Access::Variant(WorkId::StaticMetadata)
    }

    #[tracing::instrument(name = "glyphs2fontir::GlobalMetricWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        let font_info = self.0.as_ref();
        let font = &font_info.font;
        debug!(
            "Global metrics for {}",
            font.get_default_name("familyNames")
                .unwrap_or("<nameless family>")
        );

        let static_metadata = context.static_metadata.get();
        let mut metrics = GlobalMetricsBuilder::new();
        let export = font_info.export();

        for master in font.masters.iter() {
            let pos = font_info.locations.get(&master.axes_values).unwrap();
            populate_master_global_metrics(&mut metrics, pos, font, master, export);
        }

        context
            .global_metrics
            .set(metrics.build(&static_metadata.axes)?);
        Ok(())
    }
}

#[derive(Debug)]
struct FeatureWork {
    font_info: Arc<FontInfo>,
    font_file_path: Option<Arc<Path>>,
}

impl Work<Context, WorkId, Error> for FeatureWork {
    fn id(&self) -> WorkId {
        WorkId::Features
    }

    #[tracing::instrument(name = "glyphs2fontir::FeatureWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        trace!("Generate features");
        let font_info = self.font_info.as_ref();
        let font = &font_info.font;

        context.features.set(to_ir_features(
            &font.features,
            self.font_file_path.as_deref().map(Path::to_path_buf),
            self.font_file_path.as_ref().map(|path| {
                path.canonicalize()
                    .expect("path cannot be canonicalized")
                    .parent()
                    .expect("the path must be in a directory")
                    .to_path_buf()
            }),
        )?);
        Ok(())
    }
}

fn parse_kern_group(name: &str) -> Option<KernGroup> {
    name.strip_prefix(SIDE1_PREFIX)
        .map(|name| KernGroup::Side1(name.into()))
        .or_else(|| {
            name.strip_prefix(SIDE2_PREFIX)
                .map(|name| KernGroup::Side2(name.into()))
        })
}

const SIDE1_PREFIX: &str = "@MMK_L_";
const SIDE2_PREFIX: &str = "@MMK_R_";

#[derive(Debug)]
struct KerningLocationsWork(Arc<FontInfo>);

#[derive(Debug)]
struct KerningInstanceWork {
    font_info: Arc<FontInfo>,
    location: NormalizedLocation,
}

/// See <https://github.com/googlefonts/glyphsLib/blob/42bc1db912fd4b66f130fb3bdc63a0c1e774eb38/Lib/glyphsLib/builder/kerning.py#L53-L72>
fn kern_participant(
    glyph_order: &GlyphOrder,
    groups: &BTreeMap<KernGroup, BTreeSet<GlyphName>>,
    expect_prefix: &str,
    raw_side: &str,
) -> Option<KernSide> {
    if let Some(group) = parse_kern_group(raw_side) {
        if !raw_side.starts_with(expect_prefix) {
            warn!("Invalid kern side: {raw_side}, should have prefix {expect_prefix}",);
            return None;
        }
        if groups.contains_key(&group) {
            Some(KernSide::Group(group))
        } else {
            warn!("Invalid kern side: {raw_side}, no group {group:?}");
            None
        }
    } else {
        let name = GlyphName::from(raw_side);
        if glyph_order.contains(&name) {
            Some(KernSide::Glyph(name))
        } else {
            warn!("Invalid kern side: {raw_side}, no such glyph");
            None
        }
    }
}

impl Work<Context, WorkId, Error> for KerningLocationsWork {
    fn id(&self) -> WorkId {
        WorkId::KerningLocations
    }

    fn read_access(&self) -> Access<WorkId> {
        Access::None
    }

    #[tracing::instrument(name = "glyphs2fontir::KerningLocationsWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        trace!("Generate IR for kerning");
        let font_info = self.0.as_ref();
        let font = &font_info.font;

        let mut kerning_locations = KerningLocations::default();

        // ufo2ft#995: keep the default master (it anchors the variation model)
        // and any master that actually kerns; drop non-default masters with no
        // kerning so the kern interpolates across them instead of being pinned
        // toward 0. Check both LTR and RTL kerning -- a master that kerns only
        // RTL is not kernless (fontc#1857 was exactly that miss).
        let default_master_id = font
            .default_master()
            .ok_or_else(|| BadSource::custom("", "Font has no default master"))?
            .id
            .clone();
        kerning_locations.locations = font_info
            .master_positions
            .iter()
            .filter_map(|(master_id, pos)| {
                let keep = master_id.as_str() == default_master_id.as_str()
                    || font.has_kerns_for_master(font.kerning_source_id(master_id));
                keep.then(|| pos.clone())
            })
            .collect();

        context.kerning_locations.set(kerning_locations);
        Ok(())
    }
}

impl FontInfo {
    /// The export whose metadata applies on top of the font's: the static
    /// export, if there is one.
    // TODO(anthrotype): fall back to the Variable Font Settings being built. Only
    // PANOSE, meta and the names merged at load time use them so far, and they
    // pick one in two different ways.
    fn export(&self) -> Option<&glyphs_reader::Instance> {
        self.export_index.map(|index| &self.font.instances[index])
    }

    /// The kern-group partition, from the font's per-glyph kern attributes.
    ///
    /// Glyphs kerning groups are per-glyph properties, so unlike UFO sources
    /// every instance shares one partition: it is derived once and cached.
    fn kern_groups(&self) -> &BTreeMap<KernGroup, BTreeSet<GlyphName>> {
        self.kern_groups.get_or_init(|| derive_kern_groups(self))
    }
}

//https://github.com/googlefonts/glyphsLib/blob/682ff4b177/Lib/glyphsLib/builder/groups.py#L114
fn derive_kern_groups(font_info: &FontInfo) -> BTreeMap<KernGroup, BTreeSet<GlyphName>> {
    let font = &font_info.font;
    let mut groups: BTreeMap<KernGroup, BTreeSet<GlyphName>> = Default::default();
    let rtl_glyphs = get_glyphs_with_rtl_kerning(font);
    // build up the kern groups; a glyph may belong to a group on either or
    // both 'side'.
    for (name, glyph) in font
        .glyphs
        .iter()
        // ignore non-export glyphs
        .filter(|x| x.1.export)
    {
        let is_rtl = rtl_glyphs.contains(name.as_str());
        // if there are bracket layers for this glyph, make sure the
        // generated glyphs are assigned the same groups as the parent
        let bracket_names = bracket_glyph_names(glyph, &font_info.axes)
            .map(|(name, _)| name)
            .collect::<Vec<_>>();
        let right = glyph.right_kern.clone().map(KernGroup::Side1);
        let left = glyph.left_kern.clone().map(KernGroup::Side2);
        let (side1, side2) = if is_rtl {
            (right.map(KernGroup::flip), left.map(KernGroup::flip))
        } else {
            (right, left)
        };
        for group in [side1, side2].into_iter().flatten() {
            groups.entry(group).or_default().extend(
                bracket_names
                    .iter()
                    .cloned()
                    .chain(Some(name.clone().into())),
            );
        }
    }
    groups
}

// https://github.com/googlefonts/glyphsLib/blob/682ff4b177115a/Lib/glyphsLib/builder/groups.py#L28
fn get_glyphs_with_rtl_kerning(font: &Font) -> HashSet<GlyphName> {
    let mut rtl_glyphs = HashSet::new();
    let mut rtl_groups = HashSet::new();

    let groups = just_ltr_groups(font);

    for participant in font
        .kerning_rtl
        .iter()
        .flat_map(|x| x.1.keys().flat_map(|k| [&k.0, &k.1]))
    {
        match parse_kern_group(participant) {
            Some(group) => rtl_groups.insert(group),
            None => rtl_glyphs.insert(GlyphName::from(participant.clone())),
        };
    }

    for group in rtl_groups {
        rtl_glyphs.extend(
            groups
                .get(&group)
                .into_iter()
                .flat_map(|x| x.iter().cloned()),
        )
    }

    rtl_glyphs
}

// we need to know the ltr groups in order to figure out the rtl glyphs
fn just_ltr_groups(font: &Font) -> BTreeMap<KernGroup, BTreeSet<GlyphName>> {
    let mut groups: BTreeMap<KernGroup, BTreeSet<GlyphName>> = Default::default();
    for (name, glyph) in font
        .glyphs
        .iter()
        // ignore non-export glyphs
        .filter(|x| x.1.export)
    {
        let right = glyph.right_kern.clone().map(KernGroup::Side1);
        let left = glyph.left_kern.clone().map(KernGroup::Side2);
        for group in [right, left].into_iter().flatten() {
            groups.entry(group).or_default().insert(name.clone().into());
        }
    }
    groups
}

impl Work<Context, WorkId, Error> for KerningInstanceWork {
    fn id(&self) -> WorkId {
        WorkId::KernInstance(self.location.clone())
    }

    fn read_access(&self) -> Access<WorkId> {
        // No KerningLocations dependency: instances share the partition
        // derived once on FontInfo. Instances are still only spawned once
        // KerningLocationsWork completes -- workload.rs reacts to its success by
        // creating one KernInstance work per participating location.
        AccessBuilder::new().variant(WorkId::GlyphOrder).build()
    }

    #[tracing::instrument(name = "glyphs2fontir::KerningInstanceWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        trace!("Generate IR for kerning at {:?}", self.location);
        let groups = self.font_info.kern_groups();
        let arc_glyph_order = context.glyph_order.get();
        let glyph_order = arc_glyph_order.as_ref();
        let font_info = self.font_info.as_ref();

        let mut kerning = KerningInstance {
            location: self.location.clone(),
            ..Default::default()
        };

        let bracket_glyph_map = make_bracket_glyph_map(glyph_order);

        if let Some(kern_pairs) = kerning_at_location(font_info, &self.location) {
            kern_pairs
                .iter()
                .filter_map(|((side1, side2), pos_adjust)| {
                    let side1 = kern_participant(glyph_order, groups, SIDE1_PREFIX, side1);
                    let side2 = kern_participant(glyph_order, groups, SIDE2_PREFIX, side2);
                    side1.zip(side2).map(|side| (side, *pos_adjust))
                })
                .flat_map(|(participants, value)| {
                    expand_kerning_to_brackets(&bracket_glyph_map, participants, value)
                })
                .for_each(|(participants, value)| {
                    *kerning.kerns.entry(participants).or_default() = value;
                });
        }
        // Glyphs kerning groups are per-glyph and so shared across all masters;
        // every instance carries the same partition and the BE reconciliation is
        // a no-op. See <https://github.com/googlefonts/fontc/issues/339>.
        kerning.groups = groups.clone();

        context.kerning_at.set(kerning);
        Ok(())
    }
}

type Kerns = BTreeMap<(SmolStr, SmolStr), OrderedFloat<f64>>;

/// get the combined LTR & RTL kerns at the given location.
///
/// If only LTR exists, it can be borrowed directly. If RTL exists, it has to
/// be converted into LTR.
///
/// see <https://github.com/googlefonts/glyphsLib/blob/682ff4b17711/Lib/glyphsLib/builder/kerning.py#L41>
fn kerning_at_location<'a>(
    font_info: &'a FontInfo,
    location: &NormalizedLocation,
) -> Option<Cow<'a, Kerns>> {
    let our_id = font_info
        .master_positions
        .iter()
        .find_map(|(id, pos)| (pos == location).then_some(id))?;

    let source_id = font_info.font.kerning_source_id(our_id);

    let ltr = font_info.font.kerning_ltr.get(source_id);
    let rtl = font_info.font.kerning_rtl.get(source_id);
    // if there's no RTL, just return LTR, unchanged.
    let Some(rtl) = rtl else {
        // if there's no rtl we can just return ltr,
        return ltr.map(Cow::Borrowed);
    };

    // else we need to convert rtl to ltr.
    // https://github.com/googlefonts/glyphsLib/blob/1d1b0be2a/Lib/glyphsLib/builder/kerning.py#L46-L54
    let mut combined_kerns = ltr.cloned().unwrap_or_default();
    for ((kern1, kern2), value) in rtl {
        let kern1 = flip_class_side(kern1);
        let kern2 = flip_class_side(kern2);
        combined_kerns.insert((kern1, kern2), *value);
    }

    Some(Cow::Owned(combined_kerns))
}

fn flip_class_side(s: &str) -> SmolStr {
    if let Some(ident) = s.strip_prefix(SIDE1_PREFIX) {
        format_smolstr!("{SIDE2_PREFIX}{ident}")
    } else if let Some(ident) = s.strip_prefix(SIDE2_PREFIX) {
        format_smolstr!("{SIDE1_PREFIX}{ident}")
    } else {
        s.into()
    }
}

// map from base glyph to bracket glyphs
fn make_bracket_glyph_map(glyphs: &GlyphOrder) -> HashMap<&str, Vec<&GlyphName>> {
    let mut result = HashMap::new();
    for name in glyphs.names() {
        if let Some((base, _)) = name.as_str().split_once(".BRACKET") {
            result.entry(base).or_insert(Vec::new()).push(name);
        }
    }
    result
}

fn expand_kerning_to_brackets(
    bracket_glyph_map: &HashMap<&str, Vec<&GlyphName>>,
    participants: (KernSide, KernSide),
    value: OrderedFloat<f64>,
) -> impl Iterator<Item = ((KernSide, KernSide), OrderedFloat<f64>)> + use<> {
    let first_match = participants
        .0
        .glyph_name()
        .and_then(|name| bracket_glyph_map.get(name.as_str()));

    let second_match = participants
        .1
        .glyph_name()
        .and_then(|name| bracket_glyph_map.get(name.as_str()));

    let bracket_kerns: Vec<_> = match (first_match, second_match) {
        (Some(left), None) => left
            .iter()
            .copied()
            .map(|gn| (KernSide::Glyph(gn.clone()), participants.1.clone()))
            .collect(),
        (None, Some(right)) => right
            .iter()
            .copied()
            .map(|gn| (participants.0.clone(), gn.clone().into()))
            .collect(),
        (Some(left), Some(_)) if participants.0 == participants.1 => left
            .iter()
            .copied()
            .map(|gn| (KernSide::Glyph(gn.clone()), KernSide::Glyph(gn.clone())))
            .collect(),
        (Some(left), Some(right)) => left
            .iter()
            .copied()
            .chain(participants.0.glyph_name())
            .flat_map(|left| {
                right
                    .iter()
                    .copied()
                    .chain(participants.1.glyph_name())
                    .map(|right| (left.clone().into(), right.clone().into()))
            })
            .collect(),
        (None, None) => Vec::new(),
    };

    bracket_kerns
        .into_iter()
        .chain(Some(participants))
        .map(move |participants| (participants, value))
}

#[derive(Debug)]
struct GlyphIrWork {
    glyph_name: GlyphName,
    // If present, we are building a bracket glyph.
    bracket_glyph_parent: Option<GlyphName>,
    font_info: Arc<FontInfo>,
}

impl GlyphIrWork {
    fn is_bracket_glyph(&self) -> bool {
        self.bracket_glyph_parent.is_some()
    }
}

fn check_pos(
    glyph_name: &GlyphName,
    positions: &HashSet<NormalizedCoord>,
    axis: &fontdrasil::types::Axis,
    pos: &NormalizedCoord,
) -> Result<(), BadGlyph> {
    if !positions.contains(pos) {
        return Err(BadGlyph::new(
            glyph_name.clone(),
            BadGlyphKind::UndefinedAtNormalizedPosition {
                axis: axis.tag,
                pos: pos.to_owned(),
            },
        ));
    }
    Ok(())
}

impl Work<Context, WorkId, Error> for GlyphIrWork {
    fn id(&self) -> WorkId {
        WorkId::Glyph(self.glyph_name.clone())
    }

    fn read_access(&self) -> Access<WorkId> {
        AccessBuilder::new()
            .variant(WorkId::StaticMetadata)
            .variant(WorkId::GlobalMetrics)
            .build()
    }

    fn write_access(&self) -> Access<WorkId> {
        AccessBuilder::new()
            .specific_instance(WorkId::Glyph(self.glyph_name.clone()))
            .specific_instance(WorkId::Anchor(self.glyph_name.clone()))
            .build()
    }

    fn also_completes(&self) -> Vec<WorkId> {
        vec![WorkId::Anchor(self.glyph_name.clone())]
    }

    #[tracing::instrument(name = "glyphs2fontir::GlyphIrWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        trace!("Generate IR for '{}'", self.glyph_name.as_str());
        let font_info = self.font_info.as_ref();
        let font = &font_info.font;
        let static_metadata = context.static_metadata.get();
        let axes = &static_metadata.all_source_axes;
        let global_metrics = context.global_metrics.get();
        let erase_open_corners = context.flags.contains(Flags::ERASE_OPEN_CORNERS);

        let glyph = font
            .glyphs
            .get(
                self.bracket_glyph_parent
                    .as_ref()
                    .unwrap_or(&self.glyph_name)
                    .as_str(),
            )
            .ok_or_else(|| Error::NoGlyphForName(self.glyph_name.clone()))?;

        let mut ir_glyph = ir::GlyphBuilder::new(self.glyph_name.clone());
        ir_glyph.emit_to_binary = glyph.export;
        // Generated color glyphs supply painting outlines; attachment anchors
        // belong to the base glyph. Skip component-anchor propagation for all
        // their sources, including brace layers, but keep explicitly supplied anchors.
        ir_glyph.skip_anchor_propagation = font_info
            .color_glyphs
            .values()
            .flatten()
            .any(|name| name.as_str() == self.glyph_name.as_str());
        // only non-bracket glyphs get codepoints
        ir_glyph.codepoints = if !self.is_bracket_glyph() {
            glyph.unicode.iter().copied().collect()
        } else {
            Default::default()
        };

        let mut ir_anchors = AnchorBuilder::new(self.glyph_name.clone());
        let layers = if self.is_bracket_glyph() {
            bracket_glyph_names(glyph, axes)
                .find(|(name, _layers)| *name == self.glyph_name)
                .ok_or_else(|| Error::NoGlyphForName(self.glyph_name.clone()))?
                .1
        } else {
            glyph
                .layers
                .iter()
                .filter(|l| l.is_master() || l.is_intermediate())
                .collect()
        };

        // Glyphs have layers that match up with masters, and masters have locations
        let mut axis_positions: HashMap<Tag, HashSet<NormalizedCoord>> = HashMap::new();
        let mut seen_master_ids = HashSet::new();
        for layer in layers.iter() {
            seen_master_ids.insert(layer.master_id());

            let (location, instance) =
                process_layer(glyph, layer, font_info, &global_metrics, erase_open_corners)?;

            for (tag, coord) in location.iter() {
                axis_positions.entry(*tag).or_default().insert(*coord);
            }
            ir_glyph.try_add_source(&location, instance).map_err(|_| {
                // It's a duplicate location, but we have more context so pass it on to user
                BadGlyph::new(
                    &self.glyph_name,
                    BadGlyphKind::FrontendSpecific(format!(
                        "layer {} provided outline at {} but an outline for this location was already defined",
                        layer.layer_id,
                        location
                            .to_design(&font_info.axes)
                            .unwrap()
                            .iter()
                            .map(|(t, v)| format!("{}={}", t, v.to_f64()))
                            .collect::<Vec<_>>()
                            .join(", "),
                    )),
                )
            })?;

            // Collect anchors from all glyphs (including non-exporting) so that
            // anchor propagation can copy them into composites. Non-exporting glyphs
            // may have invalid anchors (issue #1397) so we handle errors gracefully.
            let origin = layer_origin_shift(layer);
            for anchor in layer.anchors.iter() {
                if anchor.name == GLYPHS_ORIGIN_ANCHOR {
                    continue;
                }
                let pos = anchor.pos - origin;
                if let Err(e) = ir_anchors.add(anchor.name.clone(), location.clone(), pos) {
                    if glyph.export {
                        return Err(e.into());
                    }
                    // Non-exporting glyph with invalid anchor - skip it
                    log::debug!(
                        "Skipping invalid anchor '{}' on non-exporting glyph '{}': {}",
                        anchor.name,
                        glyph.name,
                        e
                    );
                }
            }
        }

        // special logic, if this was a bracket layer:
        if self.is_bracket_glyph() {
            // If any master locations don't have a bracket layer, reuse the
            // base layer for that location. See "Switching Only One Master" at
            // https://glyphsapp.com/tutorials/alternating-glyph-shapes.
            //
            // - see also https://github.com/googlefonts/glyphsLib/blob/c4db6b981d5/Lib/glyphsLib/builder/bracket_layers.py#L78

            for missing_master_id in font
                .masters
                .iter()
                .map(|m| m.id.as_str())
                .filter(|id| !seen_master_ids.contains(id))
            {
                // we use ids instead of locations because in glyphs2 you can
                // have the funny default axes in the instances
                if let Some(layer) = glyph
                    .layers
                    .iter()
                    .find(|l| l.master_id() == missing_master_id)
                {
                    let (loc, instance) = process_layer(
                        glyph,
                        layer,
                        font_info,
                        &global_metrics,
                        erase_open_corners,
                    )?;
                    ir_glyph.try_add_source(&loc, instance)?;
                    for (tag, coord) in loc.iter() {
                        axis_positions.entry(*tag).or_default().insert(*coord);
                    }
                    // See comment above about handling non-exporting glyphs
                    let origin = layer_origin_shift(layer);
                    for anchor in layer.anchors.iter() {
                        if anchor.name == GLYPHS_ORIGIN_ANCHOR {
                            continue;
                        }
                        let pos = anchor.pos - origin;
                        if let Err(e) = ir_anchors.add(anchor.name.clone(), loc.clone(), pos) {
                            if glyph.export {
                                return Err(e.into());
                            }
                            log::debug!(
                                "Skipping invalid anchor '{}' on non-exporting glyph '{}': {}",
                                anchor.name,
                                glyph.name,
                                e
                            );
                        }
                    }
                }
            }
        }
        let mut ir_glyph = ir_glyph.build()?;
        if self.is_bracket_glyph() {
            let box_ = bracket_glyphs(glyph, axes)
                .find(|x| x.1.0 == ir_glyph.name)
                .unwrap()
                .0;
            update_bracket_glyph_components(&mut ir_glyph, font, axes, &box_);
        }

        // Build anchors. For non-exporting glyphs, handle build errors gracefully
        // (they may have anchors missing at default location, see issue #1397).
        let anchors = match ir_anchors.build() {
            Ok(a) => a,
            Err(e) if !glyph.export => {
                log::debug!(
                    "Using empty anchors for non-exporting glyph '{}': {}",
                    glyph.name,
                    e
                );
                GlyphAnchors::new(self.glyph_name.clone(), Vec::new())
            }
            Err(e) => return Err(e.into()),
        };

        // It's helpful if glyphs are defined at default
        for axis in axes.iter() {
            let default = axis.default.to_normalized(&axis.converter);
            let positions = axis_positions.get(&axis.tag).ok_or_else(|| {
                BadGlyph::new(&self.glyph_name, BadGlyphKind::NoAxisPosition(axis.tag))
            })?;
            check_pos(&self.glyph_name, positions, axis, &default)?;
        }

        //TODO: expand kerning to brackets

        context.anchors.set(anchors);
        context.glyphs.set(ir_glyph);
        Ok(())
    }
}

/// A special anchor Glyphs.app uses to shift a layer's geometry and ordinary anchors.
///
/// The layer is drawn as if the origin anchor were at (0, 0), so contours,
/// components and every other anchor are translated by -origin. Advance
/// width and metrics are unaffected.
///
/// See <https://github.com/googlefonts/glyphsLib/pull/1155> for a reference
/// implementation (glyphsLib applies this before anchor propagation).
const GLYPHS_ORIGIN_ANCHOR: &str = "*origin";

/// The `*origin` anchor's position, if the layer has one.
fn layer_origin(layer: &Layer) -> Option<kurbo::Point> {
    layer
        .anchors
        .iter()
        .find(|a| a.name == GLYPHS_ORIGIN_ANCHOR)
        .map(|a| a.pos)
}

/// The shift to apply to everything else on the layer, or zero if unset.
fn layer_origin_shift(layer: &Layer) -> kurbo::Vec2 {
    layer_origin(layer).map(|p| p.to_vec2()).unwrap_or_default()
}

fn process_layer(
    glyph: &glyphs_reader::Glyph,
    instance: &Layer,
    font_info: &FontInfo,
    global_metrics: &GlobalMetrics,
    erase_open_corners: bool,
) -> Result<(NormalizedLocation, GlyphInstance), Error> {
    // skip not-yet-supported types of layers (e.g. alternate, color, etc.)
    let master_id = instance.master_id();
    let master_idx = font_info.master_indices.get(master_id).ok_or_else(|| {
        BadGlyph::new(
            glyph.name.clone(),
            BadGlyphKind::MissingMaster(master_id.to_owned()),
        )
    })?;
    let master = &font_info.font.masters[*master_idx];
    let master_location = font_info.locations.get(&master.axes_values).unwrap();

    let mut location = master_location.clone();
    // intermediate (aka 'brace') layers can override axis values from their
    // associated master
    if !instance.attributes.coordinates.is_empty() {
        for (tag, coord) in design_location(&font_info.axes, &instance.attributes.coordinates)
            .to_normalized(&font_info.axes)
            .unwrap()
            .iter()
        {
            location.insert(*tag, *coord);
        }
    }

    // Check if this master has linked metrics via "Link Metrics With Master" or
    // "Link Metrics With First Master" custom parameters.
    // See https://github.com/googlefonts/glyphsLib/blob/a045b482/Lib/glyphsLib/builder/glyph.py#L261-L278
    //
    // Important: only apply Link Metrics for master layers, NOT intermediate layers.
    // glyphsLib's effective_width() uses layer.layerId to look up the master, which
    // returns None for special (e.g. intermediate) layers since their layerId is not
    // a master ID, so Link Metrics should not be applied to them.
    let is_master_layer = instance.layer_id == master.id;
    let metrics_layer = if is_master_layer {
        master.metrics_source_id.as_deref().and_then(|source_id| {
            font_info
                .font
                .glyphs
                .get(&glyph.name)
                .and_then(|g| g.layers.iter().find(|l| l.layer_id == source_id))
        })
    } else {
        None
    };
    // Use metrics from the source layer if linked, otherwise from the instance's own layer
    let horiz_width = metrics_layer.map(|l| l.width).unwrap_or(instance.width);
    let vert_width = metrics_layer
        .and_then(|l| l.vert_width)
        .or(instance.vert_width);
    let vert_origin = metrics_layer
        .and_then(|l| l.vert_origin)
        .or(instance.vert_origin);

    // See https://github.com/googlefonts/glyphsLib/blob/c4db6b98/Lib/glyphsLib/builder/glyph.py#L359-L389
    let local_metrics = global_metrics.at(master_location);
    let height = vert_width
        .unwrap_or_else(|| local_metrics.os2_typo_ascender - local_metrics.os2_typo_descender)
        .into_inner();
    let vertical_origin = vert_origin
        .map(|origin| local_metrics.os2_typo_ascender - origin)
        .unwrap_or(local_metrics.os2_typo_ascender)
        .into_inner();

    // TODO populate width and height properly
    let (mut contours, mut components) = match to_ir_contours_and_components(
        glyph.name.clone().into(),
        &instance.shapes,
        erase_open_corners && !instance.open_corners_erased,
    ) {
        Ok(result) => result,
        // fontmake only draws a non-exporting glyph if something uses it as a
        // component, so a bad outline in an unreferenced one is not an error
        Err(e) if !glyph.export && !font_info.font.is_used_as_component(&glyph.name) => {
            log::warn!(
                "Ignoring shapes in layer {} of non-exporting glyph: {e}",
                instance.layer_id
            );
            Default::default()
        }
        Err(e) => return Err(e.into()),
    };

    // See GLYPHS_ORIGIN_ANCHOR. Anchors are shifted where layer.anchors is read.
    if let Some(origin) = layer_origin(instance) {
        let shift = Affine::translate(-origin.to_vec2());
        for contour in contours.iter_mut() {
            contour.apply_affine(shift);
        }
        for component in components.iter_mut() {
            // left-multiply: apply the component's own transform first, then shift
            component.transform = ir::ComponentTransform::Affine(shift * component.affine());
        }
    }

    let glyph_instance = GlyphInstance {
        // https://github.com/googlefonts/fontmake-rs/issues/285 glyphs non-spacing marks are 0-width
        width: if glyph.is_nonspacing_mark() {
            0.0
        } else {
            horiz_width.into_inner()
        },
        height: Some(height),
        vertical_origin: Some(vertical_origin),
        contours,
        components,
    };
    Ok((location, glyph_instance))
}

/// If a bracket glyph has components and they also have bracket layers,
/// we need to update the components to point to them.
fn update_bracket_glyph_components(
    glyph: &mut ir::Glyph,
    font: &Font,
    axes: &Axes,
    our_region: &ConditionSet,
) {
    if !glyph.name.as_str().contains("BRACKET") {
        return;
    }
    let Some(instance) = glyph.default_instance() else {
        // UNREACHABLE: IR glyphs are always constructed with an instance at default_location.
        log::error!(
            "glyph '{}' has no default instance; skipping bracket component update",
            glyph.name
        );
        return;
    };
    let comp_map = instance
        .components
        .iter()
        .flat_map(|comp| {
            let raw_glyph = font.glyphs.get(comp.base.as_str())?;
            for (box_, (component_bracket_name, _)) in bracket_glyphs(raw_glyph, axes) {
                if &box_ == our_region {
                    return Some((comp.base.clone(), component_bracket_name));
                }
            }
            None
        })
        .collect::<HashMap<_, _>>();

    glyph
        .sources_mut()
        .values_mut()
        .flat_map(|src| src.components.iter_mut())
        .for_each(|comp| {
            if let Some(new_name) = comp_map.get(&comp.base) {
                comp.base = new_name.clone();
            }
        });
}

#[derive(Debug)]
struct ColorPaletteWork {
    font_info: Arc<FontInfo>,
}

impl Work<Context, WorkId, Error> for ColorPaletteWork {
    fn id(&self) -> WorkId {
        WorkId::ColorPalettes
    }

    fn read_access(&self) -> Access<WorkId> {
        Access::None
    }

    fn write_access(&self) -> Access<WorkId> {
        Access::Variant(WorkId::ColorPalettes)
    }

    #[tracing::instrument(name = "glyphs2fontir::ColorPaletteWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        // Directly declared palette(s), preferring master to global
        let mut palettes = if let Some(declared_palettes) = self.font_info.font.color_palettes() {
            declared_palettes
                .iter()
                .map(|raw_palette| {
                    raw_palette
                        .iter()
                        .map(|c| to_ir_color(*c))
                        .collect::<Vec<_>>()
                })
                .collect::<Vec<_>>()
        } else {
            Vec::new()
        };

        if palettes.is_empty() {
            palettes.push(Vec::new());
        }

        // Plus any colors declared directly on COLRv1 glyphs
        // Glue them onto all palettes to keep size even, duplication will be resolved later
        let glyph_colors = self
            .font_info
            .font
            .glyphs
            .values()
            .flat_map(|g| {
                g.layers
                    .iter()
                    .filter(|l| l.attributes.color)
                    .flat_map(|l| l.shapes.iter())
                    .flat_map(|s| s.attributes().colors())
            })
            .map(|c| to_ir_color(*c))
            .collect::<Vec<_>>();
        for palette in palettes.iter_mut() {
            palette.extend(&glyph_colors);
        }

        debug!(
            "{:?} color palette sizes",
            palettes.iter().map(|p| p.len()).collect::<Vec<_>>()
        );
        match ColorPalettes::new(palettes) {
            Ok(Some(palettes)) => {
                context.colors.set(palettes);
                Ok(())
            }
            Ok(None) => Ok(()),
            Err(e) => Err(e),
        }
    }
}

#[derive(Debug)]
struct ColorGlyphsWork {
    font_info: Arc<FontInfo>,
}

impl ColorGlyphsWork {
    fn get_glyph(&self, glyph_name: &SmolStr) -> &glyphs_reader::Glyph {
        self.font_info
            .font
            .glyphs
            .get(glyph_name)
            .unwrap_or_else(|| panic!("No glyph for name {glyph_name}"))
    }
}

/// Creates a [PaintGlyph] for a split glyph, that is one that is known to have 1..N shapes with the same paint
fn create_paint_glyph(
    palette: Option<&[glyphs_reader::Color]>,
    default_master_id: &str,
    color_glyph: &glyphs_reader::Glyph,
) -> Result<PaintGlyph, Error> {
    // TODO: create a location=>paint structure, similar to Glyph=>GlyphInstance to support variation
    let Some(default_layer) = color_glyph
        .layers
        .iter()
        .find(|l| l.layer_id == default_master_id)
    else {
        return Err(Error::BadGlyph(BadGlyph::new(
            color_glyph.name.clone(),
            BadGlyphKind::MissingMaster(default_master_id.to_string()),
        )));
    };
    let Some(first_shape) = default_layer.shapes.first() else {
        return Err(Error::BadGlyph(BadGlyph::new(
            color_glyph.name.clone(),
            BadGlyphKind::FrontendSpecific(format!(
                "Color glyph has no shapes in default layer (layer_id: {})",
                default_layer.layer_id
            )),
        )));
    };
    Ok(PaintGlyph {
        name: color_glyph.name.clone().into(),
        paint: to_ir_paint(
            palette,
            color_glyph.name.clone(),
            default_layer,
            first_shape.attributes(),
        )?,
    })
}

impl Work<Context, WorkId, Error> for ColorGlyphsWork {
    fn id(&self) -> WorkId {
        WorkId::PaintGraph
    }

    fn read_access(&self) -> Access<WorkId> {
        Access::None
    }

    fn write_access(&self) -> Access<WorkId> {
        Access::Variant(WorkId::PaintGraph)
    }

    #[tracing::instrument(name = "glyphs2fontir::ColorGlyphsWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        let default_master_id = self
            .font_info
            .font
            .default_master()
            .ok_or_else(|| BadSource::custom("", "Font has no default master"))?
            .id
            .as_str();

        if self.font_info.color_glyphs.is_empty() {
            return Ok(());
        }
        let mut graph = ColorGlyphs {
            base_glyphs: IndexMap::with_capacity(self.font_info.color_glyphs.len()),
            clip_boxes: BTreeMap::new(),
        };
        let palette = self.font_info.font.default_palette();
        for (glyph_name, split_glyph_names) in self.font_info.color_glyphs.iter() {
            let color_glyph = self.get_glyph(glyph_name);

            // Both single glyphs and split glyphs have 1..N shapes with the same paint
            let paint = if split_glyph_names.is_empty() {
                Paint::Glyph(create_paint_glyph(palette, default_master_id, color_glyph)?.into())
            } else if let [glyph_name] = split_glyph_names.as_slice() {
                Paint::Glyph(
                    create_paint_glyph(palette, default_master_id, self.get_glyph(glyph_name))?
                        .into(),
                )
            } else {
                let mut layers = Vec::with_capacity(split_glyph_names.len());
                for glyph_name in split_glyph_names {
                    layers.push(Paint::Glyph(
                        create_paint_glyph(palette, default_master_id, self.get_glyph(glyph_name))?
                            .into(),
                    ));
                }
                Paint::Layers(layers.into())
            };
            graph
                .base_glyphs
                .insert(color_glyph.name.clone().into(), paint);
        }
        context.paint_graph.set(graph);
        Ok(())
    }
}

/// Warn when the default master has font-wide customParameters that differ from font-level values.
///
/// fontc uses font-level values; fontmake/glyphsLib would use the default master's
/// (because master-level handlers happen to run after font-level ones).
/// <https://github.com/googlefonts/fontc/issues/1856>
fn warn_master_font_custom_param_mismatch(font: &Font) {
    let Some(default_master) = font.default_master() else {
        // UNREACHABLE: StaticMetadataWork::exec already verified default_master() is Some.
        log::error!("font has no default master; skipping custom parameter mismatch check");
        return;
    };
    let fc = &font.custom_parameters;
    let mc = &default_master.custom_parameters;

    macro_rules! check {
        ($field:ident, $name:expr) => {
            if mc.$field.is_some() && mc.$field != fc.$field {
                warn!(
                    "Default master '{}' has customParameter '{}' that differs from \
                     font-level value; fontc uses the font-level value \
                     (fontmake/glyphsLib would use the master's). \
                     Consider removing the master-level parameter or aligning it \
                     with the font-level value.",
                    default_master.name, $name
                );
            }
        };
    }

    check!(use_typo_metrics, "Use Typo Metrics");
    check!(has_wws_names, "Has WWS Names");
    check!(fs_type, "fsType");
    check!(is_fixed_pitch, "isFixedPitch");
    check!(unicode_range_bits, "unicodeRanges");
    check!(codepage_range_bits, "codePageRanges");
    check!(head_flags, "headFlags");
    check!(lowest_rec_ppem, "lowestRecPPEM");
    check!(dont_use_production_names, "Don't use Production Names");
    check!(gasp_table, "GASP Table");
    check!(panose, "panose");
}

#[cfg(test)]
mod tests {
    use std::{
        collections::HashSet,
        path::{Path, PathBuf},
    };

    use fontdrasil::{
        coords::{
            Coord, CoordConverter, DesignCoord, NormalizedCoord, NormalizedLocation, UserCoord,
            UserLocation,
        },
        orchestration::{Access, AccessBuilder},
        types::{Axis, GlyphName},
    };
    use fontir::{
        error::Error,
        ir::{
            AnchorKind, Color, FeatureWriterMode, GlobalMetricsInstance, Glyph, GlyphOrder,
            KnownFeatureWriter, NameKey,
        },
        orchestration::{Context, Flags, WorkId},
        source::Source,
    };
    use glyphs_reader::{AxisRule, Font, glyphdata::Category};

    use crate::stat::assert_labels;

    use ir::{Panose, test_helpers::Round2};
    use kurbo::{Rect, Shape};
    use write_fonts::types::{Fixed, NameId, Tag};

    use crate::source::names;

    use pretty_assertions::assert_eq;

    use super::*;

    fn testdata_dir() -> PathBuf {
        let dir = Path::new("../resources/testdata");
        assert!(dir.is_dir());
        dir.to_path_buf()
    }

    fn glyphs2_dir() -> PathBuf {
        testdata_dir().join("glyphs2")
    }

    fn glyphs3_dir() -> PathBuf {
        testdata_dir().join("glyphs3")
    }

    fn glyphs_of(glyphs_file: PathBuf) -> HashSet<GlyphName> {
        let font = Font::load(&glyphs_file).unwrap();
        font.glyph_order.iter().map(|s| s.as_str().into()).collect()
    }

    #[test]
    fn find_wght_var_glyphs() {
        assert_eq!(
            HashSet::from([
                GlyphName::new("space"),
                "hyphen".into(),
                "exclam".into(),
                "bracketleft".into(),
                "bracketright".into(),
                "manual-component".into()
            ]),
            glyphs_of(glyphs3_dir().join("WghtVar.glyphs"))
        );
    }

    #[test]
    fn find_wght_var_heavy_hyphen_glyphs() {
        assert_eq!(
            HashSet::from([GlyphName::new("space"), "hyphen".into(), "exclam".into()]),
            glyphs_of(glyphs3_dir().join("WghtVar_HeavyHyphen.glyphs"))
        );
    }

    fn context_for(glyphs_file: &Path) -> (impl Source + use<>, Context) {
        let source = GlyphsIrSource::new(glyphs_file, None, &[]).unwrap();
        (source, Context::new_root(Flags::default()))
    }

    #[test]
    fn static_metadata_ir() {
        let (source, context) = context_for(&glyphs3_dir().join("WghtVar.glyphs"));
        let task_context = context.copy_for_work(
            Access::None,
            AccessBuilder::new()
                .variant(WorkId::StaticMetadata)
                .variant(WorkId::PreliminaryGlyphOrder)
                .variant(WorkId::PreliminaryGdefCategories)
                .build(),
        );
        source
            .create_static_metadata_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();

        assert_eq!(
            vec![Tag::new(b"wght")],
            context
                .static_metadata
                .get()
                .all_source_axes
                .iter()
                .map(|a| a.tag)
                .collect::<Vec<_>>()
        );
        let expected: GlyphOrder = [
            "space",
            "exclam",
            "hyphen",
            "bracketleft",
            "bracketright",
            "manual-component",
        ]
        .iter()
        .map(|s| (*s).into())
        .collect();
        assert_eq!(expected, *context.preliminary_glyph_order.get());
    }

    #[test]
    fn features_are_named_for_the_glyphs_file() {
        let glyphs_file = glyphs3_dir().join("WghtVar.glyphs");
        let (source, context) = context_for(&glyphs_file);
        let task_context = context.copy_for_work(Access::None, Access::Variant(WorkId::Features));
        source
            .create_feature_ir_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
        assert_eq!(
            glyphs_file.display().to_string(),
            context.features.get().default_source().to_string()
        );
    }

    #[test]
    fn static_metadata_ir_multi_axis() {
        // Caused index out of bounds due to transposed master and value indices
        let (source, context) = context_for(&glyphs2_dir().join("BadIndexing.glyphs"));
        let task_context = context.copy_for_work(
            Access::None,
            AccessBuilder::new()
                .variant(WorkId::StaticMetadata)
                .variant(WorkId::PreliminaryGlyphOrder)
                .variant(WorkId::PreliminaryGdefCategories)
                .build(),
        );
        source
            .create_static_metadata_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
    }

    #[test]
    fn extends_instance_mapping_to_masters() {
        // The instances' mapping, 400:80 700:200, doesn't reach the master at 30:
        // its first segment is extended out to it
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("InstanceMappingMissesMaster.glyphs"));
        let static_metadata = context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        assert_eq!(
            (wght.min, wght.default, wght.max),
            (
                UserCoord::new(275.0),
                UserCoord::new(400.0),
                UserCoord::new(700.0)
            )
        );
        assert_eq!(
            DesignCoord::new(30.0).to_user(&wght.converter),
            UserCoord::new(275.0)
        );
    }

    #[test]
    fn extends_decreasing_instance_mapping_to_masters() {
        // The instances' decreasing mapping, 400:80 300:200, doesn't reach the
        // master at 30: its first segment is extended out to it, and both
        // instances are kept
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("InstanceMappingDecreasing.glyphs"));
        let static_metadata = context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        assert_eq!(
            (wght.min, wght.default, wght.max),
            (
                UserCoord::new(300.0),
                UserCoord::new(400.0),
                UserCoord::new(441.6666717529297)
            )
        );
        assert_eq!(
            static_metadata
                .named_instances
                .iter()
                .map(|ni| ni.name.as_str())
                .collect::<Vec<_>>(),
            ["Regular", "Light"]
        );
    }

    #[test]
    fn ignores_instance_mapping_not_extendable_to_masters() {
        // Extending the instances' steep mapping, 400:80 900:100, out to the
        // master at 200 would go beyond weight 1000, so the axis is unmapped
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("InstanceMappingNotExtendable.glyphs"));
        let static_metadata = context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        assert_eq!(
            (wght.min, wght.default, wght.max),
            (
                UserCoord::new(80.0),
                UserCoord::new(80.0),
                UserCoord::new(200.0)
            )
        );
        // unmapped: the Black instance, at design 100, is at user 100 not 900
        assert_eq!(
            DesignCoord::new(100.0).to_user(&wght.converter),
            UserCoord::new(100.0)
        );
    }

    #[test]
    fn instance_mapping_beyond_masters() {
        // The instances' mapping, 300:30 400:80 600:150 900:250, goes beyond the
        // masters at 80 and 200: the axis only spans them, the Bold master gets
        // the user location it interpolates to, and Light and Black are left out
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("InstanceMappingBeyondMasters.glyphs"));
        let static_metadata = context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        assert_eq!(
            (wght.min, wght.default, wght.max),
            (
                UserCoord::new(400.0),
                UserCoord::new(400.0),
                UserCoord::new(750.0)
            )
        );
        assert_eq!(
            DesignCoord::new(150.0).to_user(&wght.converter),
            UserCoord::new(600.0)
        );
        assert_eq!(
            static_metadata
                .named_instances
                .iter()
                .map(|ni| ni.name.as_str())
                .collect::<Vec<_>>(),
            ["Regular", "SemiBold"]
        );
    }

    #[test]
    fn axis_location_beyond_masters() {
        // The Black instance's Axis Location, 900 at design 250, goes beyond the
        // masters at 400:80 and 700:200: the axis only spans them, and Black is
        // left out
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("AxisLocationBeyondMasters.glyphs"));
        let static_metadata = context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        assert_eq!(
            wght.converter
                .iter()
                .map(|(user, design, _)| (user, design))
                .collect::<Vec<_>>(),
            [
                (UserCoord::new(400.0), DesignCoord::new(80.0)),
                (UserCoord::new(700.0), DesignCoord::new(200.0))
            ]
        );
        assert_eq!(
            static_metadata
                .named_instances
                .iter()
                .map(|ni| ni.name.as_str())
                .collect::<Vec<_>>(),
            ["Regular", "Bold"]
        );
    }

    #[test]
    fn axis_location_overrides_master() {
        // The Black instance's Axis Location, 700 at design 250, overrides the
        // Bold master's 700 at 200 and goes beyond the masters: the axis only
        // spans them, and the Bold master gets the user location it
        // interpolates to
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("AxisLocationOverridesMaster.glyphs"));
        let static_metadata = context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        assert_eq!(
            wght.converter
                .iter()
                .map(|(user, design, _)| (user, design))
                .collect::<Vec<_>>(),
            [
                (UserCoord::new(400.0), DesignCoord::new(80.0)),
                (UserCoord::new(611.7647094726562), DesignCoord::new(200.0))
            ]
        );
        assert_eq!(
            static_metadata
                .named_instances
                .iter()
                .map(|ni| ni.name.as_str())
                .collect::<Vec<_>>(),
            ["Regular", "Bold"]
        );
    }

    #[test]
    fn axis_location_non_monotonic() {
        // Like Barlow: the Semi Condensed instance's Axis Location, 85 at design
        // 400, makes the mapping 85:400 300:300 500:500. The axis is 85..500, like
        // in glyphsLib, and the Condensed instance at design 300 stays on it even
        // though the axis min maps to design 400
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("AxisLocationNonMonotonic.glyphs"));
        let static_metadata = context.static_metadata.get();
        let wdth = static_metadata.axes.get(&Tag::new(b"wdth")).unwrap();
        assert_eq!(
            (wdth.min, wdth.default, wdth.max),
            (
                UserCoord::new(85.0),
                UserCoord::new(300.0),
                UserCoord::new(500.0)
            )
        );
        assert_eq!(
            static_metadata
                .named_instances
                .iter()
                .map(|ni| ni.name.as_str())
                .collect::<Vec<_>>(),
            ["Condensed", "Semi Condensed", "Normal"]
        );
    }

    #[test]
    fn axis_location_ignores_instances_without_it() {
        // The masters have Axis Location, opsz 16 at design 1 and 36 at 2: the
        // Display instance at design 2, without one, doesn't add a 2:2 point
        // that would stretch the axis down to 2
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("AxisLocationInstanceWithout.glyphs"));
        let static_metadata = context.static_metadata.get();
        let opsz = static_metadata.axes.get(&Tag::new(b"opsz")).unwrap();
        assert_eq!(
            opsz.converter
                .iter()
                .map(|(user, design, _)| (user, design))
                .collect::<Vec<_>>(),
            [
                (UserCoord::new(16.0), DesignCoord::new(1.0)),
                (UserCoord::new(36.0), DesignCoord::new(2.0))
            ]
        );
        assert_eq!(
            (opsz.min, opsz.max),
            (UserCoord::new(16.0), UserCoord::new(36.0))
        );
    }

    #[test]
    fn axis_mappings_beyond_masters() {
        // An explicit Axis Mappings, 300:30 400:80 700:200 900:250, defines the
        // axis beyond the masters at 80 and 200: Light and Black are kept
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("AxisMappingsBeyondMasters.glyphs"));
        let static_metadata = context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        assert_eq!(
            (wght.min, wght.default, wght.max),
            (
                UserCoord::new(300.0),
                UserCoord::new(400.0),
                UserCoord::new(900.0)
            )
        );
        assert_eq!(
            static_metadata
                .named_instances
                .iter()
                .map(|ni| ni.name.as_str())
                .collect::<Vec<_>>(),
            ["Light", "Regular", "Bold", "Black"]
        );
    }

    #[test]
    fn interpolates_default_master_between_instances() {
        // No instance is at the default master, at 80 between Book (400:70) and
        // Medium (500:100): it maps to the interpolated user location
        let (_, context) = build_static_metadata(
            glyphs2_dir().join("InstanceMappingDefaultBetweenInstances.glyphs"),
        );
        let static_metadata = context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        let default = Fixed::from_f64(400.0 + 100.0 / 3.0).to_f64();
        assert_eq!(
            (wght.min, wght.default, wght.max),
            (
                UserCoord::new(300.0),
                UserCoord::new(default),
                UserCoord::new(700.0)
            )
        );
        assert_eq!(
            DesignCoord::new(80.0).to_user(&wght.converter),
            UserCoord::new(default)
        );
    }

    #[test]
    fn default_master_overrides_stray_instance_mapping() {
        // A stray last Regular instance at 200 redefines user 400 from 400 to
        // 200; the default master at 400 interpolates to user 400 between Light
        // (300:300) and ExtraBold (800:800), and takes it back like glyphsLib,
        // so the axis is unmapped
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("InstanceMappingStrayDefault.glyphs"));
        let static_metadata = context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        assert_eq!(
            (wght.min, wght.default, wght.max),
            (
                UserCoord::new(200.0),
                UserCoord::new(400.0),
                UserCoord::new(800.0)
            )
        );
        assert_eq!(
            wght.converter
                .iter()
                .map(|(user, design, _)| (user, design))
                .collect::<Vec<_>>(),
            [200.0, 400.0, 800.0].map(|v| (UserCoord::new(v), DesignCoord::new(v)))
        );
    }

    #[test]
    fn loads_axis_mappings_from_glyphs2() {
        let (source, context) = context_for(&glyphs2_dir().join("OpszWghtVar_AxisMappings.glyphs"));
        let task_context = context.copy_for_work(
            Access::None,
            AccessBuilder::new()
                .variant(WorkId::StaticMetadata)
                .variant(WorkId::PreliminaryGlyphOrder)
                .variant(WorkId::PreliminaryGdefCategories)
                .build(),
        );
        source
            .create_static_metadata_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
        let static_metadata = context.static_metadata.get();

        // Did you load the mappings? DID YOU?!
        assert_eq!(
            vec![
                fontdrasil::types::Axis {
                    name: "Weight".into(),
                    tag: Tag::new(b"wght"),
                    min: UserCoord::new(100.0),
                    default: UserCoord::new(500.0),
                    max: UserCoord::new(700.0),
                    hidden: false,
                    converter: CoordConverter::new(
                        vec![
                            (UserCoord::new(100.0), DesignCoord::new(40.0)),
                            (UserCoord::new(200.0), DesignCoord::new(46.0)),
                            (UserCoord::new(300.0), DesignCoord::new(51.0)),
                            (UserCoord::new(400.0), DesignCoord::new(57.0)),
                            (UserCoord::new(450.0), DesignCoord::new(57.0)), // duplicate value
                            (UserCoord::new(500.0), DesignCoord::new(62.0)), // default
                            (UserCoord::new(600.0), DesignCoord::new(68.0)),
                            (UserCoord::new(700.0), DesignCoord::new(73.0)),
                        ],
                        5
                    )
                    .unwrap(),
                    localized_names: Default::default(),
                },
                fontdrasil::types::Axis {
                    name: "Optical Size".into(),
                    tag: Tag::new(b"opsz"),
                    min: UserCoord::new(12.0),
                    default: UserCoord::new(12.0),
                    max: UserCoord::new(72.0),
                    hidden: false,
                    converter: CoordConverter::new(
                        vec![
                            (UserCoord::new(12.0), DesignCoord::new(12.0)), // default
                            (UserCoord::new(72.0), DesignCoord::new(72.0)),
                        ],
                        0
                    )
                    .unwrap(),
                    localized_names: Default::default(),
                },
            ],
            static_metadata.all_source_axes.clone().into_inner()
        );
    }

    // Single-master font with an instance at a different design coord on wght.
    // The instance-derived mapping (User 400 => Design 100) doesn't cover the
    // master's design coord (400). The axis should be treated as unmapped since
    // min == max (degenerate).
    #[test]
    fn single_master_with_instance_derived_mapping() {
        let (source, context) = context_for(&glyphs3_dir().join("SingleMasterWght.glyphs"));
        let task_context = context.copy_for_work(
            Access::None,
            AccessBuilder::new()
                .variant(WorkId::StaticMetadata)
                .variant(WorkId::PreliminaryGlyphOrder)
                .variant(WorkId::PreliminaryGdefCategories)
                .build(),
        );
        source
            .create_static_metadata_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
        let static_metadata = context.static_metadata.get();

        assert_eq!(
            vec![Axis {
                name: "Weight".into(),
                tag: Tag::new(b"wght"),
                min: UserCoord::new(400.0),
                default: UserCoord::new(400.0),
                max: UserCoord::new(400.0),
                hidden: false,
                converter: CoordConverter::unmapped(
                    UserCoord::new(400.0),
                    UserCoord::new(400.0),
                    UserCoord::new(400.0),
                ),
                localized_names: Default::default(),
            }],
            static_metadata.all_source_axes.clone().into_inner()
        );
    }

    fn build_static_metadata(glyphs_file: PathBuf) -> (impl Source, Context) {
        let (source, context) = context_for(&glyphs_file);
        build_static_metadata_from(source, context)
    }

    fn build_static_metadata_from<S: Source>(source: S, context: Context) -> (S, Context) {
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();
        let task_context = context.copy_for_work(
            Access::None,
            AccessBuilder::new()
                .variant(WorkId::StaticMetadata)
                .variant(WorkId::PreliminaryGlyphOrder)
                .variant(WorkId::PreliminaryGdefCategories)
                .build(),
        );
        source
            .create_static_metadata_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
        (source, context)
    }

    fn build_global_metrics(glyphs_file: PathBuf) -> (impl Source, Context) {
        let (source, context) = build_static_metadata(glyphs_file);
        build_global_metrics_from(source, context)
    }

    fn build_global_metrics_from<S: Source>(source: S, context: Context) -> (S, Context) {
        let task_context = context.copy_for_work(
            Access::Variant(WorkId::StaticMetadata),
            Access::Variant(WorkId::GlobalMetrics),
        );
        source
            .create_global_metric_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
        (source, context)
    }

    fn build_color_palettes(glyphs_file: PathBuf) -> (impl Source, Context) {
        let (source, context) = build_static_metadata(glyphs_file);
        let task_context = context.copy_for_work(
            Access::Variant(WorkId::StaticMetadata),
            Access::Variant(WorkId::ColorPalettes),
        );
        source
            .create_color_palette_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
        (source, context)
    }

    fn build_kerning(glyphs_file: PathBuf) -> (impl Source, Context) {
        let (source, context) = build_static_metadata(glyphs_file);

        // static metadata includes preliminary glyph order; just copy it to be the final one
        context
            .copy_for_work(
                Access::Variant(WorkId::PreliminaryGlyphOrder),
                Access::Variant(WorkId::GlyphOrder),
            )
            .glyph_order
            .set((*context.preliminary_glyph_order.get()).clone());

        let work = source.create_kerning_locations_ir_work().unwrap();
        work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
            .unwrap();

        for location in context.kerning_locations.get().locations.iter() {
            let work = source
                .create_kerning_instance_ir_work(location.clone())
                .unwrap();
            work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
                .unwrap();
        }

        (source, context)
    }

    /// Build the glyph IR of `source`, with what it needs.
    fn build_glyphs_from(source: GlyphsIrSource) -> Context {
        let (source, context) =
            build_static_metadata_from(source, Context::new_root(Flags::default()));
        let (source, context) = build_global_metrics_from(source, context);
        build_glyphs(&source, &context).unwrap();
        context
    }

    fn build_glyphs(source: &impl Source, context: &Context) -> Result<(), Error> {
        let work_items = source.create_glyph_ir_work().unwrap();
        for work in work_items.iter() {
            let task_context = context.copy_for_work(work.read_access(), work.write_access());
            work.exec(&task_context)?;
        }
        Ok(())
    }

    #[test]
    fn glyph_user_locations() {
        let glyph_name: GlyphName = "space".into();
        let (source, context) =
            build_global_metrics(glyphs2_dir().join("OpszWghtVar_AxisMappings.glyphs"));
        build_glyphs(&source, &context).unwrap(); // we dont' care about geometry

        let static_metadata = context.static_metadata.get();

        let mut expected_locations = HashSet::new();
        for (opsz, wght) in &[
            (12.0, 100.0),
            (12.0, 500.0),
            (12.0, 700.0),
            (72.0, 100.0),
            (72.0, 500.0),
            (72.0, 700.0),
        ] {
            let mut loc = UserLocation::new();
            loc.insert(Tag::new(b"opsz"), UserCoord::new(*opsz));
            loc.insert(Tag::new(b"wght"), UserCoord::new(*wght));
            let loc = loc;
            expected_locations.insert(loc);
        }
        let actual_locations = context
            .get_glyph(glyph_name)
            .sources()
            .keys()
            .map(|c| c.to_user(&static_metadata.axes).unwrap())
            .collect::<HashSet<_>>();

        assert_eq!(expected_locations, actual_locations);
    }

    #[test]
    fn glyph_normalized_locations() {
        let glyph_name: GlyphName = "space".into();
        let (source, context) =
            build_global_metrics(glyphs2_dir().join("OpszWghtVar_AxisMappings.glyphs"));
        build_glyphs(&source, &context).unwrap();

        let mut expected_locations = HashSet::new();
        for (opsz, wght) in &[
            (0.0, -1.0),
            (0.0, 0.0),
            (0.0, 1.0),
            (1.0, -1.0),
            (1.0, 0.0),
            (1.0, 1.0),
        ] {
            let mut loc = NormalizedLocation::new();
            loc.insert(Tag::new(b"opsz"), NormalizedCoord::new(*opsz));
            loc.insert(Tag::new(b"wght"), NormalizedCoord::new(*wght));
            let loc = loc;
            expected_locations.insert(loc);
        }
        let actual_locations = context
            .get_glyph(glyph_name)
            .sources()
            .keys()
            .cloned()
            .collect::<HashSet<_>>();

        assert_eq!(expected_locations, actual_locations);
    }

    #[test]
    fn read_axis_location() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("WghtVar_AxisLocation.glyphs"));
        let wght = &context.static_metadata.get().all_source_axes;
        assert_eq!(1, wght.len());
        let wght = wght.iter().next().unwrap();

        for (design, user) in &[
            (0.0, 400.0),
            (4.0, 450.0),
            (8.0, 500.0),
            (8.5, 600.0),
            (10.0, 700.0),
        ] {
            assert_eq!(
                DesignCoord::new(*design),
                UserCoord::new(*user).to_design(&wght.converter),
                "{:#?}",
                wght.converter
            );
        }
    }

    #[test]
    fn captures_single_codepoints() {
        let (source, context) = build_global_metrics(glyphs2_dir().join("WghtVar.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let glyph = context.glyphs.get(&WorkId::Glyph("hyphen".into()));
        assert_eq!(HashSet::from([0x002d]), glyph.codepoints);
    }

    #[test]
    fn captures_single_codepoints_unquoted_dec() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("Unicode-UnquotedDec.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let glyph = context.glyphs.get(&WorkId::Glyph("name".into()));
        assert_eq!(HashSet::from([182]), glyph.codepoints);
    }

    #[test]
    fn captures_multiple_codepoints_unquoted_dec() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("Unicode-UnquotedDecSequence.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let glyph = context.glyphs.get(&WorkId::Glyph("name".into()));
        assert_eq!(HashSet::from([1619, 1764]), glyph.codepoints);
    }

    // check that we're correctly parsing the 'optional 'category' field of glyphs
    #[test]
    fn includes_glyph_category_overrides() {
        let font = Font::load(&glyphs3_dir().join("Oswald-glyph-categories.glyphs")).unwrap();
        assert_eq!(font.glyphs["b"].category, Some(Category::Number));
    }

    #[test]
    fn category_can_be_none() {
        let font = Font::load(&glyphs3_dir().join("Oswald-glyph-categories.glyphs")).unwrap();
        let glyph = &font.glyphs["U1C82"];
        assert!(glyph.category.is_none());

        // With the two-phase approach, a glyph with no source category will have None in
        // preliminary categories, but will get classified as Base in final categories after
        // anchor propagation: see fontc::tests::glyphs_app_ir_categories.
        assert_eq!(
            category_for_glyph_preliminary(glyph.category, glyph.sub_category),
            None
        );
    }

    // Glyphs split from color layers never get a GDEF class, even though their layers
    // carry the same attaching anchors as the glyph they came from.
    // https://github.com/googlefonts/fontc/issues/1870
    #[test]
    fn color_layer_glyphs_are_excluded_from_gdef() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("COLRv0-2layers.glyphs"));
        let preliminary = context.preliminary_gdef_categories.get();
        assert_eq!(
            BTreeSet::from([GlyphName::new("A.color0"), GlyphName::new("A.color1")]),
            preliminary.excluded
        );
        assert!(!preliminary.excluded.contains(&GlyphName::new("A")));
    }

    // An explicit `subCategory` of `Ligature` yields a preliminary Ligature, but the
    // non-ligature subcategories used to mark Indic conjuncts (`Other`, `Conjunct`) must
    // NOT: they defer to anchor inspection and become Base, so marks attach to the whole
    // glyph. https://github.com/googlefonts/fontc/issues/2055
    #[test]
    fn non_ligature_subcategory_is_not_a_preliminary_ligature() {
        assert_eq!(
            category_for_glyph_preliminary(Some(Category::Letter), Some(Subcategory::Ligature)),
            Some(GlyphClassDef::Ligature)
        );
        assert_eq!(
            category_for_glyph_preliminary(Some(Category::Letter), Some(Subcategory::Other)),
            None
        );
        assert_eq!(
            category_for_glyph_preliminary(Some(Category::Letter), Some(Subcategory::Conjunct)),
            None
        );
    }

    // It's so minimal it's a good test
    #[test]
    fn loads_minimal() {
        let (_, context) = build_static_metadata(glyphs2_dir().join("NotDef.glyphs"));
        assert_eq!(1000, context.static_metadata.get().units_per_em);
    }

    fn the_best_names() -> Vec<(NameKey, String)> {
        vec![
            (
                NameKey::new(NameId::COPYRIGHT_NOTICE),
                String::from("Copy!"),
            ),
            (
                NameKey::new(NameId::FAMILY_NAME),
                String::from("FamilyName"),
            ),
            (NameKey::new(NameId::SUBFAMILY_NAME), String::from("Bold")),
            (
                NameKey::new(NameId::UNIQUE_ID),
                String::from("We are all unique"),
            ),
            (
                NameKey::new(NameId::FULL_NAME),
                String::from("FamilyName Bold"),
            ),
            (
                NameKey::new(NameId::VERSION_STRING),
                String::from("New Value"),
            ),
            (
                NameKey::new(NameId::POSTSCRIPT_NAME),
                String::from("Postscript Name"),
            ),
            (
                NameKey::new(NameId::TRADEMARK),
                String::from("A trade in marks"),
            ),
            (
                NameKey::new(NameId::MANUFACTURER),
                String::from("Who made you?!"),
            ),
            (
                NameKey::new(NameId::DESIGNER),
                String::from("Designed by me!"),
            ),
            (
                NameKey::new(NameId::DESCRIPTION),
                String::from("The greatest weight var"),
            ),
            (
                NameKey::new(NameId::VENDOR_URL),
                String::from("https://example.com/manufacturer"),
            ),
            (
                NameKey::new(NameId::DESIGNER_URL),
                String::from("https://example.com/designer"),
            ),
            (
                NameKey::new(NameId::LICENSE_DESCRIPTION),
                String::from("Licensed to thrill"),
            ),
            (
                NameKey::new(NameId::LICENSE_URL),
                String::from("https://example.com/my/font/license"),
            ),
            (
                NameKey::new(NameId::SAMPLE_TEXT),
                String::from("Sam pull text"),
            ),
            (
                NameKey::new(NameId::WWS_FAMILY_NAME),
                String::from("We Will Slant you"),
            ),
        ]
    }

    fn update_expected_names(names: &mut Vec<(NameKey, String)>, updates: Vec<(NameKey, String)>) {
        names.retain(|(k, _)| !updates.iter().any(|(k2, _)| k == k2));
        names.extend(updates);
        names.sort_by_key(|(k, _)| k.name_id.to_u16());
    }

    #[test]
    fn name_table() {
        let font = Font::load(&glyphs3_dir().join("TheBestNames.glyphs")).unwrap();
        let mut names: Vec<_> = names(&font, None, SelectionFlags::BOLD)
            .into_iter()
            .collect();
        names.sort_by_key(|(id, v)| (id.name_id, v.clone()));
        // typographic family name == family name and should NOT be present
        assert_eq!(the_best_names(), names);
    }

    #[test]
    fn name_table_with_basic_names_light_origin() {
        let font = Font::load(&glyphs3_dir().join("LightOriginNames.glyphs")).unwrap();
        let mut names: Vec<_> = names(&font, None, SelectionFlags::REGULAR)
            .into_iter()
            .collect();
        names.sort_by_key(|(id, v)| (id.name_id, v.clone()));

        // Expected taken from fontmake output
        assert_eq!(
            vec![
                (
                    NameKey::new(NameId::FAMILY_NAME),
                    String::from("FamilyName Light"),
                ),
                (
                    NameKey::new(NameId::SUBFAMILY_NAME),
                    String::from("Regular"),
                ),
                (
                    NameKey::new(NameId::UNIQUE_ID),
                    String::from("42.042;    ;FamilyName-Light"),
                ),
                (
                    NameKey::new(NameId::FULL_NAME),
                    String::from("FamilyName Light"),
                ),
                (
                    NameKey::new(NameId::VERSION_STRING),
                    String::from("Version 42.042"),
                ),
                (
                    NameKey::new(NameId::POSTSCRIPT_NAME),
                    String::from("FamilyName-Light"),
                ),
                (
                    NameKey::new(NameId::TYPOGRAPHIC_FAMILY_NAME),
                    String::from("FamilyName"),
                ),
                (
                    NameKey::new(NameId::TYPOGRAPHIC_SUBFAMILY_NAME),
                    String::from("Light"),
                ),
            ],
            names
        )
    }

    #[test]
    fn name_table_with_preferred_names() {
        let font = Font::load(&glyphs3_dir().join("PreferableNames.glyphs")).unwrap();
        let mut names: Vec<_> = names(&font, None, SelectionFlags::BOLD)
            .into_iter()
            .collect();
        names.sort_by_key(|(id, v)| (id.name_id, v.clone()));
        // typographic family and subfamily should be present now
        let mut expected_names = the_best_names();
        update_expected_names(
            &mut expected_names,
            vec![
                (NameKey::new(NameId::FAMILY_NAME), "FamilyName".to_string()),
                (
                    NameKey::new(NameId::FULL_NAME),
                    "Pref Family Name Pref Regular".to_string(),
                ),
                (
                    NameKey::new(NameId::TYPOGRAPHIC_FAMILY_NAME),
                    "Pref Family Name".to_string(),
                ),
                (
                    NameKey::new(NameId::TYPOGRAPHIC_SUBFAMILY_NAME),
                    "Pref Regular".to_string(),
                ),
                (
                    NameKey::new(NameId::VARIATIONS_POSTSCRIPT_NAME_PREFIX),
                    "Name 25?!".to_string(),
                ),
            ],
        );
        assert_eq!(expected_names, names);
    }

    // <https://github.com/googlefonts/fontc/issues/1815>
    #[test]
    fn family_name_keeps_style_parts_the_flags_do_not_account_for() {
        let font = Font::load(&glyphs3_dir().join("StaticBoldItalic.glyphs")).unwrap();
        let family_name = |flags| {
            names(&font, None, flags)
                .remove(&NameKey::new(NameId::FAMILY_NAME))
                .unwrap()
        };
        assert_eq!(
            "WghtVar",
            family_name(SelectionFlags::BOLD | SelectionFlags::ITALIC)
        );
        assert_eq!("WghtVar Italic", family_name(SelectionFlags::BOLD));
        assert_eq!("WghtVar Bold Italic", family_name(SelectionFlags::REGULAR));
    }

    #[test]
    fn name_table_with_localized_properties() {
        let font = Font::load(&glyphs3_dir().join("LocalizedNames.glyphs")).unwrap();
        let names = names(&font, None, SelectionFlags::REGULAR);

        assert_eq!(
            "Copyright Default",
            names.get(&NameKey::new(NameId::COPYRIGHT_NOTICE)).unwrap()
        );
        assert_eq!(
            "Droit d'auteur",
            names
                .get(&NameKey::new_with_lang(NameId::COPYRIGHT_NOTICE, 0x040C))
                .unwrap()
        );
        assert_eq!(
            "Urheberrecht",
            names
                .get(&NameKey::new_with_lang(NameId::COPYRIGHT_NOTICE, 0x0407))
                .unwrap()
        );

        assert_eq!(
            "Designer Name",
            names.get(&NameKey::new(NameId::DESIGNER)).unwrap()
        );
        assert_eq!(
            "デザイナー名",
            names
                .get(&NameKey::new_with_lang(NameId::DESIGNER, 0x0411))
                .unwrap()
        );

        // Test manufacturers with duplicate FRA entries - should pick the last occurrence
        assert_eq!(
            "Manufacturer Name",
            names.get(&NameKey::new(NameId::MANUFACTURER)).unwrap()
        );
        // Verify that the SECOND FRA value wins (last occurrence after dedup)
        // Note: NameKey doesn't include the value, so we can only verify the correct value exists
        assert_eq!(
            "Fabricant",
            names
                .get(&NameKey::new_with_lang(NameId::MANUFACTURER, 0x040C))
                .unwrap()
        );
        assert_eq!(
            "Hersteller",
            names
                .get(&NameKey::new_with_lang(NameId::MANUFACTURER, 0x0407))
                .unwrap()
        );

        assert_eq!(
            "A test font with localized properties",
            names.get(&NameKey::new(NameId::DESCRIPTION)).unwrap()
        );
        assert_eq!(
            "Une police de test avec des propriétés localisées",
            names
                .get(&NameKey::new_with_lang(NameId::DESCRIPTION, 0x040C))
                .unwrap()
        );
        assert_eq!(
            "ローカライズされたプロパティを持つテストフォント",
            names
                .get(&NameKey::new_with_lang(NameId::DESCRIPTION, 0x0411))
                .unwrap()
        );

        assert_eq!(
            "Licensed under the SIL Open Font License",
            names
                .get(&NameKey::new(NameId::LICENSE_DESCRIPTION))
                .unwrap()
        );
        assert_eq!(
            "Sous licence SIL Open Font License",
            names
                .get(&NameKey::new_with_lang(NameId::LICENSE_DESCRIPTION, 0x040C))
                .unwrap()
        );
        assert_eq!(
            "Lizenziert unter der SIL Open Font License",
            names
                .get(&NameKey::new_with_lang(NameId::LICENSE_DESCRIPTION, 0x0407))
                .unwrap()
        );

        assert_eq!(
            "LocalizedFont is a trademark",
            names.get(&NameKey::new(NameId::TRADEMARK)).unwrap()
        );
        assert_eq!(
            "LocalizedFont est une marque déposée",
            names
                .get(&NameKey::new_with_lang(NameId::TRADEMARK, 0x040C))
                .unwrap()
        );

        assert_eq!(
            "The quick brown fox",
            names.get(&NameKey::new(NameId::SAMPLE_TEXT)).unwrap()
        );
        assert_eq!(
            "Portez ce vieux whisky",
            names
                .get(&NameKey::new_with_lang(NameId::SAMPLE_TEXT, 0x040C))
                .unwrap()
        );
        assert_eq!(
            "Zwölf Boxkämpfer",
            names
                .get(&NameKey::new_with_lang(NameId::SAMPLE_TEXT, 0x0407))
                .unwrap()
        );
        assert_eq!(
            "いろはにほへと",
            names
                .get(&NameKey::new_with_lang(NameId::SAMPLE_TEXT, 0x0411))
                .unwrap()
        );

        assert_eq!(
            "LocalizedFont",
            names.get(&NameKey::new(NameId::FAMILY_NAME)).unwrap()
        );
        assert_eq!(
            "PoliceLocalisée",
            names
                .get(&NameKey::new_with_lang(NameId::FAMILY_NAME, 0x040C))
                .unwrap()
        );
        assert_eq!(
            "LokalisierteSchrift",
            names
                .get(&NameKey::new_with_lang(NameId::FAMILY_NAME, 0x0407))
                .unwrap()
        );
        assert_eq!(
            "ローカライズフォント",
            names
                .get(&NameKey::new_with_lang(NameId::FAMILY_NAME, 0x0411))
                .unwrap()
        );
    }

    // A static export's localized names, checked against Glyphs 3.5: an
    // export property replaces the font's property of the same key in every
    // language, family and style names feed IDs 1, 16 and 17 per language
    // (ID 1 keeps the default-language style suffix), the other keys feed
    // their own name ID, and a language missing from a key gets no record.
    #[test]
    fn static_export_localized_names() {
        let font = Font::load(&glyphs3_dir().join("StaticExportLocalizedNames.glyphs")).unwrap();
        let export = font
            .instances
            .iter()
            .find(|instance| instance.name == "Display")
            .unwrap();
        let names = names(&font, Some(export), SelectionFlags::REGULAR);
        let name = |id: NameId, lang: u16| {
            names
                .get(&NameKey::new_with_lang(id, lang))
                .map(|s| s.as_str())
        };
        let (en, de, fr, it, ja) = (0x0409, 0x0407, 0x040C, 0x0410, 0x0411);
        assert_eq!(
            [
                name(NameId::FAMILY_NAME, en),
                name(NameId::FAMILY_NAME, de),
                name(NameId::FAMILY_NAME, ja),
                name(NameId::TYPOGRAPHIC_FAMILY_NAME, en),
                name(NameId::TYPOGRAPHIC_FAMILY_NAME, de),
                name(NameId::TYPOGRAPHIC_FAMILY_NAME, ja),
                name(NameId::TYPOGRAPHIC_SUBFAMILY_NAME, en),
                name(NameId::TYPOGRAPHIC_SUBFAMILY_NAME, de),
                name(NameId::TYPOGRAPHIC_SUBFAMILY_NAME, ja),
                name(NameId::DESIGNER, en),
                name(NameId::DESIGNER, fr),
                name(NameId::COPYRIGHT_NOTICE, en),
                name(NameId::COPYRIGHT_NOTICE, it),
                name(NameId::LICENSE_DESCRIPTION, en),
                name(NameId::LICENSE_DESCRIPTION, de),
                name(NameId::SUBFAMILY_NAME, de),
                name(NameId::FULL_NAME, de),
            ],
            [
                Some("Export Family Display"),
                Some("Export Familie Display"),
                Some("エクスポート Display"),
                Some("Export Family"),
                Some("Export Familie"),
                Some("エクスポート"),
                Some("Display"),
                Some("Anzeige"),
                None,
                Some("Export Designer"),
                Some("Export Designeur"),
                Some("Export Copyright"),
                Some("Copyright esportazione"),
                Some("License"),
                Some("Lizenz"),
                None,
                None,
            ]
        );

        // The Regular instance inherits the font's localized names; its RIBBI
        // name drops the typographic pair, so only ID 1 is localized
        let regular = font
            .instances
            .iter()
            .find(|instance| instance.name == "Regular")
            .unwrap();
        let regular_names = super::names(&font, Some(regular), SelectionFlags::REGULAR);
        let name = |id: NameId, lang: u16| {
            regular_names
                .get(&NameKey::new_with_lang(id, lang))
                .map(|s| s.as_str())
        };
        assert_eq!(
            [
                name(NameId::FAMILY_NAME, en),
                name(NameId::FAMILY_NAME, de),
                name(NameId::TYPOGRAPHIC_FAMILY_NAME, en),
                name(NameId::TYPOGRAPHIC_FAMILY_NAME, de),
                name(NameId::TYPOGRAPHIC_SUBFAMILY_NAME, de),
                name(NameId::DESIGNER, fr),
                name(NameId::LICENSE_DESCRIPTION, de),
            ],
            [
                Some("Master Family"),
                Some("Master Familie"),
                None,
                None,
                None,
                Some("Designeur"),
                Some("Lizenz"),
            ]
        );
    }

    // glyphsLib writes localized names as Windows Unicode BMP records whatever
    // their content, and so does Glyphs.app; a supplementary-plane character
    // must not move the record to encoding 10.
    // https://github.com/googlefonts/glyphsLib/blob/d4939d02/Lib/glyphsLib/builder/font.py#L113-L122
    #[test]
    fn localized_name_outside_bmp_keeps_windows_bmp_encoding() {
        let font = Font::load(&glyphs3_dir().join("LocalizedNames.glyphs")).unwrap();
        let names = names(&font, None, SelectionFlags::REGULAR);
        let key = NameKey {
            name_id: NameId::FAMILY_NAME,
            platform_id: 3,
            encoding_id: 1,
            lang_id: 0x0412,
        };
        assert_eq!(
            Some(&"로컬라이즈드\u{20000}폰트".to_string()),
            names.get(&key)
        );
    }

    #[test]
    fn version_with_version_string() {
        let font = Font::load(&glyphs3_dir().join("TheBestNames.glyphs")).unwrap();
        assert_eq!(
            "New Value",
            names(&font, None, SelectionFlags::empty())
                .get(&NameKey::new(NameId::VERSION_STRING))
                .unwrap()
        );
    }

    #[test]
    fn version_from_major_minor() {
        let font = Font::load(&glyphs3_dir().join("VersionMajorMinor.glyphs")).unwrap();
        assert_eq!(
            "Version 42.043",
            names(&font, None, SelectionFlags::empty())
                .get(&NameKey::new(NameId::VERSION_STRING))
                .unwrap()
        );
    }

    #[test]
    fn version_default() {
        let font = Font::load(&glyphs3_dir().join("infinity.glyphs")).unwrap();
        assert_eq!(
            "Version 1.000",
            names(&font, None, SelectionFlags::empty())
                .get(&NameKey::new(NameId::VERSION_STRING))
                .unwrap()
        );
    }

    #[test]
    fn ignore_empty_name() {
        let font = Font::load(&glyphs3_dir().join("EmptyName.glyphs")).unwrap();

        let names = names(&font, None, SelectionFlags::empty());
        assert!(!names.contains_key(&NameKey::new(NameId::TRADEMARK)));
    }

    #[test]
    fn reads_name_table_entry_custom_param() {
        let font = Font::load(&glyphs3_dir().join("NameTableEntry.glyphs")).unwrap();

        let names = names(&font, None, SelectionFlags::empty());
        let key_ch_tw = NameKey {
            name_id: NameId::new(16),
            platform_id: 3,
            encoding_id: 1,
            lang_id: 0x404,
        };
        assert_eq!(names.get(&key_ch_tw).map(|s| s.as_str()), Some("粉圓"));
        let key_en_us = NameKey {
            lang_id: 0x409,
            ..key_ch_tw
        };
        assert_eq!(names.get(&key_en_us).map(|s| s.as_str()), Some("Derp"));
    }

    #[test]
    fn names_with_family_override_none_matches_names() {
        let font = Font::load(&glyphs3_dir().join("NameTableEntry.glyphs")).unwrap();
        let flags = SelectionFlags::REGULAR;
        assert_eq!(
            names_with_family_override(&font, None, flags, None),
            names(&font, None, flags)
        );
    }

    #[test]
    fn names_with_family_override_replaces_family_and_strips_derived() {
        let mut font = Font::load(&glyphs3_dir().join("NameTableEntry.glyphs")).unwrap();
        font.all_names.insert(
            "familyNames".to_owned(),
            vec![
                ("dflt".to_owned(), "Original Family".to_owned()),
                ("JPN".to_owned(), "元のファミリー".to_owned()),
            ],
        );
        font.all_names.insert(
            "copyrights".to_owned(),
            vec![("dflt".to_owned(), "Copyright Test".to_owned())],
        );
        for (key, value) in [
            ("postscriptFontName", "OriginalFamily-Regular"),
            ("preferredFamilyNames", "Original Preferred"),
            ("uniqueID", "1.000;ORIG;OriginalFamily-Regular"),
            ("variationsPostScriptNamePrefix", "OriginalPrefix"),
            ("WWSFamilyName", "Original WWS"),
        ] {
            font.all_names
                .insert(key.to_owned(), vec![("dflt".to_owned(), value.to_owned())]);
        }
        // Add both family-derived and non-family Name Table Entry custom parameters.
        let mut full_entry = font.custom_parameters.name_table_entries[0].clone();
        full_entry.name_id = NameId::FULL_NAME.to_u16();
        full_entry.lang_id = 0x409;
        full_entry.value = "Original Full Entry".to_owned();
        let mut trademark_entry = full_entry.clone();
        trademark_entry.name_id = NameId::TRADEMARK.to_u16();
        trademark_entry.value = "Kept Trademark".to_owned();
        font.custom_parameters
            .name_table_entries
            .extend([full_entry, trademark_entry]);

        let flags = SelectionFlags::REGULAR;
        let result = names_with_family_override(&font, None, flags, Some("Custom Family"));

        assert_eq!(
            result
                .get(&NameKey::new(NameId::FAMILY_NAME))
                .map(String::as_str),
            Some("Custom Family")
        );
        assert_eq!(
            result
                .get(&NameKey::new(NameId::FULL_NAME))
                .map(String::as_str),
            Some("Custom Family Regular")
        );
        assert_eq!(
            result
                .get(&NameKey::new(NameId::POSTSCRIPT_NAME))
                .map(String::as_str),
            Some("CustomFamily-Regular")
        );
        let unique_id = result
            .get(&NameKey::new(NameId::UNIQUE_ID))
            .expect("unique ID should be derived");
        assert!(
            unique_id.contains("CustomFamily-Regular"),
            "expected derived unique ID to contain overridden PS name, got {unique_id:?}"
        );
        // Conflicting family-derived entries (including localized ones) are stripped.
        assert!(!result.contains_key(&NameKey::new(NameId::TYPOGRAPHIC_FAMILY_NAME)));
        assert!(!result.contains_key(&NameKey::new(NameId::WWS_FAMILY_NAME)));
        assert!(!result.contains_key(&NameKey::new(NameId::VARIATIONS_POSTSCRIPT_NAME_PREFIX)));
        assert!(!result.contains_key(&NameKey {
            name_id: NameId::TYPOGRAPHIC_FAMILY_NAME,
            platform_id: 3,
            encoding_id: 1,
            lang_id: 0x404,
        }));
        assert!(
            !result.values().any(|v| v.contains("Original")
                || v == "Derp"
                || v == "粉圓"
                || v == "元のファミリー"),
            "unexpected leftover original family name in {result:?}"
        );
        // Non-family names and Name Table Entry custom parameters remain intact.
        assert_eq!(
            result
                .get(&NameKey::new(NameId::COPYRIGHT_NOTICE))
                .map(String::as_str),
            Some("Copyright Test")
        );
        assert_eq!(
            result
                .get(&NameKey::new(NameId::TRADEMARK))
                .map(String::as_str),
            Some("Kept Trademark")
        );
    }

    #[test]
    fn captures_global_metrics() {
        let (_, context) = build_global_metrics(glyphs3_dir().join("WghtVar.glyphs"));
        let static_metadata = &context.static_metadata.get();
        let default_metrics = context
            .global_metrics
            .get()
            .at(static_metadata.default_location());
        assert_eq!(
            GlobalMetricsInstance {
                pos: static_metadata.default_location().clone(),
                ascender: 737.0.into(),
                descender: (-42.0).into(),
                caret_slope_rise: 1000.0.into(),
                cap_height: 702.0.into(),
                x_height: 501.0.into(),
                subscript_x_size: 650.0.into(),
                subscript_y_size: 600.0.into(),
                subscript_y_offset: 75.0.into(),
                superscript_x_size: 650.0.into(),
                superscript_y_size: 600.0.into(),
                superscript_y_offset: 350.0.into(),
                strikeout_position: 301.0.into(), // rounded from 300.6 at source location as fontmake does
                strikeout_size: 50.0.into(),
                os2_typo_ascender: 737.0.into(),
                os2_typo_descender: (-42.0).into(),
                os2_typo_line_gap: 421.0.into(),
                os2_win_ascent: 1158.0.into(),
                os2_win_descent: 42.0.into(),
                hhea_ascender: 1158.0.into(),
                hhea_descender: (-42.0).into(),
                hhea_line_gap: 0.0.into(),
                vhea_ascender: 500.0.into(),
                vhea_descender: (-500.0).into(),
                vhea_line_gap: 1000.0.into(),
                vhea_caret_slope_run: 1.0.into(),
                underline_thickness: 50.0.into(),
                underline_position: (-100.0).into(),
                ..Default::default()
            },
            default_metrics.round2()
        );
    }

    #[test]
    fn captures_abs_of_win_descent() {
        let (_, context) = build_global_metrics(glyphs3_dir().join("MVAR.glyphs"));
        let static_metadata = &context.static_metadata.get();
        let default_metrics = context
            .global_metrics
            .get()
            .at(static_metadata.default_location());
        assert_eq!(200.0, default_metrics.os2_win_descent.0);
    }

    #[test]
    fn captures_vendor_id() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("TheBestNames.glyphs"));
        assert_eq!(
            Tag::new(b"RODS"),
            context.static_metadata.get().misc.vendor_id
        );
    }

    #[test]
    fn build_glyph_contour_ir_containing_qcurves() {
        let glyph_name = "i";
        let expected = "M302,584 Q328,584 346,602 Q364,620 364,645 Q364,670 346,687.5 Q328,705 302,705 Q276,705 257.5,687.5 Q239,670 239,645 Q239,620 257.5,602 Q276,584 302,584 Z";
        for test_dir in &[glyphs2_dir(), glyphs3_dir()] {
            let (source, context) = build_global_metrics(test_dir.join("QCurve.glyphs"));
            build_glyphs(&source, &context).unwrap();
            let glyph = context.get_glyph(glyph_name);
            let default_instance = glyph
                .sources()
                .get(context.static_metadata.get().default_location())
                .unwrap();
            let first_contour = default_instance.contours.first().unwrap();
            assert_eq!(first_contour.to_svg(), expected);
        }
    }

    // .glyphs v2 defaults to Weight, Width, Custom if no axes are specified
    // Avoid ending up with kerning for locations like {XXXX: 0.00, wdth: 0.00, wght: 1.00}
    // when XXXX and wdth are point axes that won't be in fvar. Oswald was hitting this.
    #[test]
    fn kern_positions_on_live_axes() {
        let (_, context) = build_kerning(glyphs2_dir().join("KernImplicitAxes.glyphs"));
        let kerns = context.kerning_at.all();
        assert!(!kerns.is_empty());

        let bad_kerns: Vec<_> = kerns
            .iter()
            .map(|(_, kern_at)| &kern_at.location)
            .filter(|pos| !pos.axis_tags().all(|tag| *tag == Tag::new(b"wght")))
            .collect();
        assert!(bad_kerns.is_empty(), "{bad_kerns:#?}");
    }

    // helpers:
    fn parse_side(raw: &str) -> KernSide {
        if let Some(name) = raw.strip_prefix("@side1.") {
            KernSide::Group(KernGroup::Side1(name.into()))
        } else if let Some(name) = raw.strip_prefix("@side2.") {
            KernSide::Group(KernGroup::Side2(name.into()))
        } else {
            KernSide::Glyph(raw.into())
        }
    }

    fn make_kerning(
        items: &[(&str, &str, i32)],
    ) -> BTreeMap<(KernSide, KernSide), OrderedFloat<f64>> {
        items
            .iter()
            .map(|(side1, side2, val)| {
                ((parse_side(side1), parse_side(side2)), (*val as f64).into())
            })
            .collect()
    }

    //https://github.com/googlefonts/glyphsLib/blob/c4db6b981d/tests/builder/builder_test.py#L2360
    #[test]
    fn expand_kerning_to_brackets() {
        // actual test:
        let (_, context) = build_kerning(glyphs2_dir().join("BracketTestFontKerning.glyphs"));
        let light_location = NormalizedLocation::for_pos(&[("wdth", 0.0), ("wght", 0.0)]);
        let all_kerns = context.kerning_at.all();
        let light_kerns = &all_kerns
            .iter()
            .find(|thingie| thingie.1.location == light_location)
            .unwrap()
            .1;
        assert_eq!(
            light_kerns
                .groups
                .iter()
                .map(|(name, glyphs)| (
                    name.to_string(),
                    glyphs.iter().map(GlyphName::as_str).collect::<Vec<_>>()
                ))
                .collect::<Vec<_>>(),
            vec![
                (
                    "side1.foo".to_string(),
                    vec!["x", "x.BRACKET.varAlt01", "x.BRACKET.varAlt02"]
                ),
                ("side2.foo".to_string(), vec!["a", "a.BRACKET.varAlt01"]),
            ]
        );
        assert_eq!(
            light_kerns.kerns,
            make_kerning(&[
                ("@side1.foo", "@side2.foo", -200),
                ("a", "x", -100),
                ("a.BRACKET.varAlt01", "x", -100),
                ("a", "x.BRACKET.varAlt01", -100),
                ("a.BRACKET.varAlt01", "x.BRACKET.varAlt01", -100),
                ("a", "x.BRACKET.varAlt02", -100),
                ("a.BRACKET.varAlt01", "x.BRACKET.varAlt02", -100),
                ("x", "x", -50),
                ("x.BRACKET.varAlt01", "x.BRACKET.varAlt01", -50),
                ("x.BRACKET.varAlt02", "x.BRACKET.varAlt02", -50),
            ])
        );
    }

    #[test]
    fn flip_side() {
        assert_eq!(flip_class_side("@MMK_L_hi"), "@MMK_R_hi");
        assert_eq!(flip_class_side("@MMK_R_hi"), "@MMK_L_hi");
        assert_eq!(flip_class_side("not a class"), "not a class");
    }

    #[test]
    fn combine_ltr_and_rtl_kerning() {
        let (_, context) = build_kerning(glyphs3_dir().join("kerning_ltr_and_rtl.glyphs"));
        let kerns = context.kerning_at.all()[0].1.clone();

        assert_eq!(
            kerns.kerns,
            make_kerning(&[
                ("@side1.A", "@side2.B", 13),
                ("B", "A", 19),
                ("alef-hb", "bet-hb", 3),
                ("@side1.bet", "@side2.alef", 29)
            ])
        )
    }

    #[test]
    fn non_default_empty_kerning_master_is_skipped() {
        // ufo2ft#995: a non-default master with no kerning must NOT become a
        // variation location, else the kern hollows toward 0 there instead of
        // interpolating across. In KerningEmptyMaster.glyphs master01 (Regular,
        // the default) kerns and master02 (Bold) is empty, so only the default's
        // location survives and the kern stays constant across the axis.
        //
        // This reverses fontc#2013's expectation for the Geom-like empty-master
        // case, realigning fontc with ufo2ft main after ufo2ft#997. It does NOT
        // regress fontc#1857 (NotoSansHebrew): that font's masters all carry RTL
        // kerning, so they are not kernless -- see combine_ltr_and_rtl_kerning
        // and the kerning_ltr/kerning_rtl check in KerningLocationsWork.
        let (_, context) = build_kerning(glyphs3_dir().join("KerningEmptyMaster.glyphs"));

        let kerning = context.kerning_locations.get();
        assert_eq!(
            kerning.locations.len(),
            1,
            "the empty non-default master should be skipped"
        );

        let all_kerns = context.kerning_at.all();
        assert_eq!(
            all_kerns.len(),
            1,
            "only the kerning (default) master gets an instance"
        );
        assert_eq!(
            all_kerns[0].1.kerns,
            make_kerning(&[("@side1.A", "@side2.B", -50)])
        );
    }

    #[test]
    fn non_default_rtl_only_kerning_master_is_kept() {
        // fontc#1857 guard: a non-default master with ONLY RTL kerning (no LTR)
        // still kerns, so it must keep its variation location. master02 (Bold,
        // non-default) has only RTL kerning here; a kernless check that looked at
        // kerning_ltr alone -- the original #1857 miss -- would wrongly skip it.
        let (_, context) = build_kerning(glyphs3_dir().join("KerningRtlOnlyMaster.glyphs"));
        let kerning = context.kerning_locations.get();
        assert_eq!(
            kerning.locations.len(),
            2,
            "the RTL-only non-default master must be kept"
        );
    }

    #[test]
    fn non_default_master_with_linked_kerning_is_kept() {
        // AR One Sans: a master with no kerning of its own but a "Link Metrics
        // With Master" link to one that kerns is not kernless, so it keeps its
        // location and carries the linked master's pairs. In
        // KerningLinkedMaster.glyphs m02 (Bold, wght 0.5) links to m04 (Black).
        let (_, context) = build_kerning(glyphs3_dir().join("KerningLinkedMaster.glyphs"));

        let bold = NormalizedLocation::for_pos(&[("wght", 0.5)]);
        assert!(
            context.kerning_locations.get().locations.contains(&bold),
            "the master inheriting kerning through the link must be kept"
        );
        assert_eq!(
            context.kerning_at.get(&WorkId::KernInstance(bold)).kerns,
            make_kerning(&[("@side1.A", "@side2.B", -40)])
        );
    }

    #[test]
    fn master_linked_to_kernless_master_is_skipped() {
        // the link supplies the master's kerning *instead of* its own, so a
        // master linked to a kernless one is itself kernless however much it
        // kerns directly. m03 (Heavy, wght 0.75) kerns but links to m02.
        let (_, context) = build_kerning(glyphs3_dir().join("KerningLinkedMaster.glyphs"));

        let heavy = NormalizedLocation::for_pos(&[("wght", 0.75)]);
        assert!(!context.kerning_locations.get().locations.contains(&heavy));
    }

    #[test]
    fn captures_anchors() {
        let base_name = "A".into();
        let mark_name = "macroncomb".into();
        let (source, context) = build_global_metrics(glyphs3_dir().join("WghtVar_Anchors.glyphs"));
        build_glyphs(&source, &context).unwrap();

        let base = context.anchors.get(&WorkId::Anchor(base_name));
        let mark = context.anchors.get(&WorkId::Anchor(mark_name));

        assert_eq!(
            vec![AnchorKind::Base("top".into())],
            base.anchors
                .iter()
                .map(|a| a.kind.clone())
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![AnchorKind::Mark("top".into())],
            mark.anchors
                .iter()
                .map(|a| a.kind.clone())
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn reads_skip_export_glyphs() {
        let (source, context) = build_global_metrics(glyphs3_dir().join("WghtVar_NoExport.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let is_export = |name: &str| {
            context
                .glyphs
                .get(&WorkId::Glyph(name.into()))
                .emit_to_binary
        };
        assert_eq!(
            vec![true, false, true],
            vec![
                is_export("manual-component"),
                is_export("hyphen"),
                is_export("space"),
            ]
        );
    }

    #[test]
    fn ignores_bad_contour_in_unreferenced_non_export_glyph() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("NoExportBadContour.glyphs"));
        build_glyphs(&source, &context).unwrap();
    }

    #[test]
    fn reads_fs_type_0x0000() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("fstype_0x0000.glyphs"));
        assert_eq!(Some(0), context.static_metadata.get().misc.fs_type);
    }

    #[test]
    fn unicode_variation_sequences_from_glyph_names() {
        let (_, context) =
            build_static_metadata(glyphs3_dir().join("UnicodeVariationSequences.glyphs"));
        let static_metadata = context.static_metadata.get();
        let sequences = static_metadata
            .misc
            .unicode_variation_sequences
            .iter()
            .flat_map(|(selector, mappings)| {
                mappings
                    .iter()
                    .map(|(codepoint, name)| (*selector, *codepoint, name.as_str()))
            })
            .collect::<Vec<_>>();
        // b.uv002 isn't exported, c.uv003 has no base glyph, d has no unicode
        // and a.uv999 and a.uv001.ss01 don't end in .uvNNN
        assert_eq!(
            sequences,
            vec![
                (0xFE00, 0x61, "a.uv001"),
                (0xFE0F, 0x62, "b.uv016"),
                (0xE0100, 0x61, "a.uv017"),
            ]
        );
    }

    #[test]
    fn variation_selector_suffixes() {
        assert_eq!(super::variation_selector_for_suffix("uv001"), Some(0xFE00));
        assert_eq!(super::variation_selector_for_suffix("uv016"), Some(0xFE0F));
        assert_eq!(super::variation_selector_for_suffix("uv017"), Some(0xE0100));
        assert_eq!(super::variation_selector_for_suffix("uv256"), Some(0xE01EF));
        for bad in ["uv000", "uv257", "uv1", "uv0001", "uv01a", "uvs001", "ss01"] {
            assert_eq!(super::variation_selector_for_suffix(bad), None, "{bad}");
        }
    }

    // Some fonts use the long UFO name "openTypeOS2Type" instead of the Glyphs-native "fsType"
    #[test]
    fn reads_fs_type_0x0000_long_name() {
        // this has an explicit entry (but with a null value) for this flag.
        // This needs t obe treated as a default value, e.g. an explicit 0.
        // if this is _missing_ we will calculate a default value that is non-zero.
        let (_, context) =
            build_static_metadata(glyphs3_dir().join("fstype_0x0000_long_name.glyphs"));
        assert_eq!(Some(0), context.static_metadata.get().misc.fs_type);
    }

    #[test]
    fn reads_fs_type_0x0104() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("fstype_0x0104.glyphs"));
        assert_eq!(Some(0x104), context.static_metadata.get().misc.fs_type);
    }

    // When font-level and default master customParameters disagree, fontc uses
    // font-level values (and warns). fontmake/glyphsLib would use the master's.
    // https://github.com/googlefonts/fontc/issues/1856
    #[test]
    fn font_level_custom_params_take_precedence_over_master() {
        let (_, context) =
            build_static_metadata(glyphs3_dir().join("master_custom_params_override.glyphs"));
        let static_metadata = context.static_metadata.get();

        // font-level unicodeRanges has 14 bits; master has 9 => font wins
        assert_eq!(
            Some(HashSet::from([
                0u32, 1, 2, 3, 5, 6, 15, 16, 29, 31, 33, 35, 38, 45
            ])),
            static_metadata.misc.unicode_range_bits
        );
        // font-level Use Typo Metrics = 1 => flag set (master has 0)
        assert!(
            static_metadata
                .misc
                .selection_flags
                .contains(SelectionFlags::USE_TYPO_METRICS),
        );
    }

    #[test]
    fn captures_global_metrics_from_font() {
        let (_, context) =
            build_global_metrics(glyphs3_dir().join("GlobalMetrics_font_customParameters.glyphs"));
        let static_metadata = &context.static_metadata.get();
        let default_metrics = context
            .global_metrics
            .get()
            .at(static_metadata.default_location());
        assert_eq!(
            (
                NormalizedLocation::for_pos(&[("wght", 0.0)]),
                GlobalMetricsInstance {
                    pos: static_metadata.default_location().clone(),
                    ascender: 800.0.into(),
                    descender: (-200.0).into(),
                    caret_slope_rise: 1000.0.into(),
                    cap_height: 660.0.into(),
                    x_height: 478.0.into(),
                    subscript_x_size: 650.0.into(),
                    subscript_y_size: 600.0.into(),
                    subscript_y_offset: 75.0.into(),
                    superscript_x_size: 650.0.into(),
                    superscript_y_size: 600.0.into(),
                    superscript_y_offset: 350.0.into(),
                    strikeout_position: 287.0.into(), // rounded from 286.8 at source location as fontmake does
                    strikeout_size: 40.0.into(),      // fallback to underline thickness
                    os2_typo_ascender: 950.0.into(),
                    os2_typo_descender: (-350.0).into(),
                    os2_typo_line_gap: 0.0.into(),
                    os2_win_ascent: 1185.0.into(),
                    os2_win_descent: 420.0.into(),
                    hhea_ascender: 950.0.into(),
                    hhea_descender: (-350.0).into(),
                    hhea_line_gap: 0.0.into(),
                    vhea_ascender: 500.0.into(),
                    vhea_descender: (-500.0).into(),
                    vhea_line_gap: 1000.0.into(),
                    vhea_caret_slope_run: 1.0.into(),
                    underline_thickness: 40.0.into(), // overridden from global value
                    underline_position: (-300.0).into(),
                    ..Default::default()
                }
            ),
            (static_metadata.default_location().clone(), default_metrics)
        );
        let black = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        let black_metrics = context.global_metrics.get().at(&black);
        assert_eq!(
            GlobalMetricsInstance {
                pos: black.clone(),
                ascender: 800.0.into(),
                descender: (-200.0).into(),
                caret_slope_rise: 1000.0.into(),
                cap_height: 650.0.into(),
                x_height: 500.0.into(),
                subscript_x_size: 650.0.into(),
                subscript_y_size: 600.0.into(),
                subscript_y_offset: 75.0.into(),
                superscript_x_size: 650.0.into(),
                superscript_y_size: 600.0.into(),
                superscript_y_offset: 350.0.into(),
                strikeout_position: 300.0.into(),
                strikeout_size: 42.0.into(), // fallback to underline thickness
                os2_typo_ascender: 1000.0.into(),
                os2_typo_descender: (-400.0).into(),
                os2_typo_line_gap: 0.0.into(),
                os2_win_ascent: 1185.0.into(),
                os2_win_descent: 420.0.into(),
                hhea_ascender: 1000.0.into(),
                hhea_descender: (-400.0).into(),
                hhea_line_gap: 0.0.into(),
                vhea_ascender: 500.0.into(),
                vhea_descender: (-500.0).into(),
                vhea_line_gap: 1000.0.into(),
                vhea_caret_slope_run: 1.0.into(),
                underline_thickness: 42.0.into(), // global value
                underline_position: (-300.0).into(),
                ..Default::default()
            },
            black_metrics
        );
    }

    fn unique_value(metrics: &GlobalMetrics, metric: GlobalMetric) -> f64 {
        // Assert that there is no variation, outside of the default being defined.
        let deltas = metrics.deltas(metric).unwrap();
        let [(region, _)] = deltas.as_slice() else {
            panic!("Too many {metric:?} deltas: {deltas:?}")
        };
        assert!(region.is_default());

        metrics
            .get(metric, &NormalizedLocation::default())
            .into_inner()
    }

    #[test]
    fn glyphs_specific_default_underline_metrics() {
        // 1290 upem in honor of soft-type-jacquard/sources/Jacquard24Charted.glyphs which used to not match fontmake
        let (_, context) = build_global_metrics(glyphs3_dir().join("WghtVar1290upem.glyphs"));
        let metrics = context.global_metrics.get();
        let underline_pos = unique_value(&metrics, GlobalMetric::UnderlinePosition);
        let underline_thickness = unique_value(&metrics, GlobalMetric::UnderlineThickness);
        assert_eq!((-100.0, 50.0), (underline_pos, underline_thickness));
    }

    #[test]
    fn glyphs_specific_default_height_metrics() {
        let (_, context) = build_global_metrics(glyphs3_dir().join("WghtVar1290upem.glyphs"));
        let metrics = context.global_metrics.get();
        let x_height = unique_value(&metrics, GlobalMetric::XHeight);
        let cap_height = unique_value(&metrics, GlobalMetric::CapHeight);
        let ascender = unique_value(&metrics, GlobalMetric::Ascender);
        let descender = unique_value(&metrics, GlobalMetric::Descender);
        assert_eq!(
            (500.0, 700.0, 800.0, -200.0),
            (x_height, cap_height, ascender, descender)
        );
    }

    #[test]
    fn captures_panose() {
        // short parameter name
        let (_, context) = build_static_metadata(glyphs3_dir().join("WghtVarPanose.glyphs"));
        assert_eq!(
            Some([2, 0, 5, 3, 6, 0, 0, 2, 0, 3].into()),
            context.static_metadata.get().misc.panose
        );
    }

    #[test]
    fn captures_panose_long() {
        // long parameter name
        let (_, context) = build_static_metadata(glyphs3_dir().join("WghtVarPanoseLong.glyphs"));
        assert_eq!(
            Some([2, 0, 5, 3, 6, 0, 0, 2, 0, 3].into()),
            context.static_metadata.get().misc.panose
        );
    }

    #[test]
    fn captures_panose_precedence() {
        // both parameters; value under short name should be preferred
        let (_, context) = build_static_metadata(glyphs3_dir().join("WghtVarPanoseBoth.glyphs"));
        assert_eq!(
            Some([2, 0, 5, 3, 6, 0, 0, 2, 0, 3].into()),
            context.static_metadata.get().misc.panose
        );
    }

    #[test]
    fn capture_unsual_params() {
        // both parameters; value under short name should be preferred
        let (_, context) = build_static_metadata(glyphs3_dir().join("UnusualCustomParams.glyphs"));
        let meta = context.static_metadata.get();
        assert_eq!(meta.misc.lowest_rec_ppm, 7);
        assert_eq!(
            meta.misc.head_flags,
            head::Flags::BASELINE_AT_Y_0
                | head::Flags::LSB_AT_X_0
                | head::Flags::FORCE_INTEGER_PPEM
        );

        // some of these end up as metrics:
        let (_, context) = build_global_metrics(glyphs3_dir().join("UnusualCustomParams.glyphs"));
        let metrics = context.global_metrics.get();
        assert_eq!(unique_value(&metrics, GlobalMetric::CaretOffset), 2.);
        assert_eq!(unique_value(&metrics, GlobalMetric::CaretSlopeRise), 1.);
        assert_eq!(unique_value(&metrics, GlobalMetric::CaretSlopeRun), 5.);
    }

    // <https://github.com/googlefonts/fontc/issues/1157>
    #[test]
    fn identifies_italicness() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("An-Italic.glyphs"));
        let static_metadata = context.static_metadata.get();
        let selection_flags = static_metadata.misc.selection_flags;
        let name = |id: NameId| {
            static_metadata
                .names
                .get(&NameKey::new(id))
                .map(|s| s.as_str())
                .unwrap_or_default()
        };

        // Correct values taken from fontmake
        assert_eq!(
            (
                name(NameId::FAMILY_NAME),
                name(NameId::SUBFAMILY_NAME),
                name(NameId::UNIQUE_ID),
                name(NameId::FULL_NAME),
                name(NameId::POSTSCRIPT_NAME),
                name(NameId::TYPOGRAPHIC_FAMILY_NAME),
                name(NameId::TYPOGRAPHIC_SUBFAMILY_NAME),
                name(NameId::new(256)),
                selection_flags
            ),
            (
                "An Light",
                "Italic",
                "1.000;    ;An-LightItalic",
                "An Light Italic",
                "An-LightItalic",
                "An",
                "Light Italic",
                "Weight",
                SelectionFlags::ITALIC
            )
        );
    }

    #[test]
    fn italic_from_master_name_without_angle() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("StaticThinItalic.glyphs"));
        let static_metadata = context.static_metadata.get();
        let name = |id: NameId| {
            static_metadata
                .names
                .get(&NameKey::new(id))
                .map(|s| s.as_str())
                .unwrap_or_default()
        };

        assert_eq!(
            (
                name(NameId::FAMILY_NAME),
                name(NameId::SUBFAMILY_NAME),
                static_metadata.misc.selection_flags
            ),
            ("Family Thin", "Italic", SelectionFlags::ITALIC)
        );
    }

    #[test]
    fn bold_oblique_master_is_bold_italic() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("StaticBoldOblique.glyphs"));
        let static_metadata = context.static_metadata.get();
        let name = |id: NameId| {
            static_metadata
                .names
                .get(&NameKey::new(id))
                .map(|s| s.as_str())
                .unwrap_or_default()
        };

        assert_eq!(
            (
                name(NameId::FAMILY_NAME),
                name(NameId::SUBFAMILY_NAME),
                static_metadata.misc.selection_flags
            ),
            (
                "Family",
                "Bold Italic",
                SelectionFlags::BOLD | SelectionFlags::ITALIC
            )
        );
    }

    #[test]
    fn prefers_last_if_defined_repeatedly() {
        let (_, context) =
            build_static_metadata(glyphs3_dir().join("CustomParamRedefinition.glyphs"));
        let static_metadata = context.static_metadata.get();
        let name = |id: NameId| {
            static_metadata
                .names
                .get(&NameKey::new(id))
                .map(|s| s.as_str())
                .unwrap_or_default()
        };

        // Correct value taken from fontmake side of ttx_diff
        assert_eq!((name(NameId::DESIGNER),), ("Third Definition",));
    }

    #[test]
    fn prefer_vendorid_in_properties() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("MultipleVendorIDs.glyphs"));
        let static_metadata = context.static_metadata.get();
        assert_eq!(Tag::new(b"RGHT"), static_metadata.misc.vendor_id);
    }

    #[test]
    fn prefer_default_master_panose() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("MultiplePanose.glyphs"));
        let static_metadata = context.static_metadata.get();
        assert_eq!(
            Some(Panose::from([2u8, 3, 4, 5, 6, 7, 8, 9, 10, 11])),
            static_metadata.misc.panose
        );
    }

    fn fixed_pitch_of(glyphs_file: PathBuf) -> Option<bool> {
        let (_, context) = build_static_metadata(glyphs_file);
        let static_metadata = context.static_metadata.get();
        static_metadata.misc.is_fixed_pitch
    }

    #[test]
    fn fixed_pitch_on() {
        assert_eq!(
            Some(true),
            fixed_pitch_of(glyphs3_dir().join("FixedPitch.glyphs"))
        );
    }

    #[test]
    fn fixed_pitch_on_name2() {
        assert_eq!(
            Some(true),
            fixed_pitch_of(glyphs3_dir().join("FixedPitch2.glyphs"))
        );
    }

    #[test]
    fn fixed_pitch_off() {
        assert_eq!(None, fixed_pitch_of(glyphs3_dir().join("WghtVar.glyphs")));
    }

    #[test]
    fn invalid_vendor_id_no_crashy() {
        let (_, context) = build_static_metadata(glyphs3_dir().join("InvalidVendorID.glyphs"));
        let static_metadata = context.static_metadata.get();
        assert_eq!(Tag::new(b"    "), static_metadata.misc.vendor_id);
    }

    #[test]
    fn vendor_id_tag_truncates_to_four_bytes() {
        assert_eq!(vendor_id_tag("XMIND").unwrap(), Tag::new(b"XMIN"));
        assert_eq!(vendor_id_tag("XMINDY").unwrap(), Tag::new(b"XMIN"));
        assert_eq!(vendor_id_tag("XMI").unwrap(), Tag::new(b"XMI "));
        assert!(vendor_id_tag(" ABCD").is_err());
        assert!(vendor_id_tag("XMÏND").is_err());
    }

    fn vendor_id_and_unique_id(data: &str, instance: Option<&str>) -> (Tag, String) {
        let source = GlyphsIrSource::new_from_memory(data, instance).unwrap();
        let (_, context) = build_static_metadata_from(source, Context::new_root(Flags::default()));
        let static_metadata = context.static_metadata.get();
        (
            static_metadata.misc.vendor_id,
            static_metadata.names[&NameKey::new(NameId::UNIQUE_ID)].clone(),
        )
    }

    #[test]
    fn long_font_vendor_id_truncated() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
properties = ({ key = vendorID; value = XMIND; });
unitsPerEm = 1000;
}"#;
        assert_eq!(
            vendor_id_and_unique_id(data, None),
            (Tag::new(b"XMIN"), "1.000;XMIND;Example-Regular".to_string())
        );
    }

    #[test]
    fn long_instance_vendor_id_truncated() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
instances = ({ name = Regular; customParameters = ({ name = vendorID; value = XMIND; }); });
unitsPerEm = 1000;
}"#;
        assert_eq!(
            vendor_id_and_unique_id(data, Some("Example Regular")),
            (Tag::new(b"XMIN"), "1.000;XMIND;Example-Regular".to_string())
        );
    }

    #[test]
    fn which_panose_shall_i_get() {
        // Learned from GSC that panose can live in instances
        let (_, context) =
            build_static_metadata(glyphs3_dir().join("WghtVarInstancePanose.glyphs"));
        let static_metadata = context.static_metadata.get();
        assert_eq!(
            Some(Panose::from([4, 5, 6, 7, 8, 9, 10, 11, 12, 13])),
            static_metadata.misc.panose
        );
    }

    #[test]
    fn mark_width_zeroing() {
        let (source, context) = build_global_metrics(glyphs3_dir().join("SpacingMark.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let glyph = context.get_glyph("descender-cy");
        // this is a spacing-combining mark, so we shouldn't zero it's width
        assert!(glyph.default_instance().unwrap().width != 0.0);
    }

    fn make_glyph_order<'a>(raw: impl IntoIterator<Item = &'a str>) -> GlyphOrder {
        raw.into_iter().map(GlyphName::from).collect()
    }

    #[test]
    fn bracket_glyph_names_v2() {
        let (source, context) =
            build_global_metrics(glyphs2_dir().join("WorkSans-minimal-bracketlayer.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let prelim_order = context.preliminary_glyph_order.get();
        assert_eq!(
            prelim_order.as_ref(),
            &make_glyph_order(["colonsign", "colonsign.BRACKET.varAlt01"])
        );
    }

    #[test]
    fn bracket_glyph_names_v3() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("LibreFranklin-bracketlayer.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let prelim_order = context.preliminary_glyph_order.get();
        assert_eq!(
            prelim_order.as_ref(),
            &make_glyph_order([
                "peso",
                "yen",
                "peso.BRACKET.varAlt01",
                "yen.BRACKET.varAlt01"
            ])
        );
    }

    // brackets in the glyph order should be sorted lexicographically
    #[test]
    fn bracket_layer_sort_order() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("bracket-glyph-order.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let prelim_order = context.preliminary_glyph_order.get();

        assert_eq!(
            prelim_order.as_ref(),
            &make_glyph_order([
                "peso",
                "peso.001",
                "peso.001.BRACKET.varAlt01",
                "peso.BRACKET.varAlt01",
            ])
        );
    }

    // color and bracket glyphs are sorted together, not as two separate runs
    #[test]
    fn color_and_bracket_glyph_sort_order() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("color-and-bracket-glyph-order.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let prelim_order = context.preliminary_glyph_order.get();

        assert_eq!(
            prelim_order.as_ref(),
            &make_glyph_order([
                "A",
                "B",
                "A.BRACKET.varAlt01",
                "B.color0",
                "B.color1",
                "B.color10",
                "B.color2",
                "B.color3",
                "B.color4",
                "B.color5",
                "B.color6",
                "B.color7",
                "B.color8",
                "B.color9",
            ])
        );
    }

    fn get_components(glyph: &Glyph) -> Vec<&str> {
        glyph
            .default_instance()
            .unwrap()
            .components
            .iter()
            .map(|c| c.base.as_str())
            .collect()
    }

    #[test]
    fn bracket_glyph_components() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("LibreFranklin-bracketlayer.glyphs"));
        build_glyphs(&source, &context).unwrap();

        let yen = context.get_glyph("yen");
        assert_eq!(get_components(&yen), ["peso"]);

        let yen_bracket = context.get_glyph("yen.BRACKET.varAlt01");
        assert_eq!(get_components(&yen_bracket), ["peso.BRACKET.varAlt01"]);
    }

    // if a glyph does not have bracket layers but a component does, we make
    // fake bracket layers on the glyph.
    #[test]
    fn non_bracket_glyph_with_bracket_component() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("glyph-with-bracket-component.glyphs"));
        build_glyphs(&source, &context).unwrap();
        let yen = context.get_glyph("yen");
        assert_eq!(get_components(&yen), ["peso"]);

        let yen_bracket = context.get_glyph("yen.BRACKET.varAlt01");
        assert_eq!(get_components(&yen_bracket), ["peso.BRACKET.varAlt01"]);
    }

    #[test]
    fn bracket_glyph_anchors() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("LibreFranklin-bracketlayer.glyphs"));
        build_glyphs(&source, &context).unwrap();

        let peso_anchors = context.get_anchor("peso");

        // non-bracket layer anchor x-positions are all even numbers
        assert!(
            peso_anchors
                .anchors
                .iter()
                .all(|a| (a.default_pos().unwrap().x as u32).is_multiple_of(2))
        );

        // bracket anchor x positions are odd numbers
        let peso_bracket_anchors = context.get_anchor("peso.BRACKET.varAlt01");
        assert!(
            peso_bracket_anchors
                .anchors
                .iter()
                .all(|a| a.default_pos().unwrap().x as u32 % 2 == 1)
        );
    }

    #[test]
    fn bracket_glyphs_to_dspace_rules() {
        // this is taken from a real world font that didn't compile correctly
        // unless we did overlay_feature_variations as part of generating the dspace rules.
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("Alexandria-bracketglyphs.glyphs"));
        let feat_vars = context.static_metadata.get().variations.clone().unwrap();

        assert_eq!(
            feat_vars.rules,
            vec![
                Rule::for_test(
                    &[&[("wght", (130., 215.))]],
                    &[
                        ("Udieresis.alt", "Udieresis.alt.BRACKET.varAlt01"),
                        ("Udieresis.ss01.alt", "Udieresis.ss01.alt.BRACKET.varAlt01"),
                        ("naira", "naira.BRACKET.varAlt01"),
                        ("peso", "peso.BRACKET.varAlt01"),
                        ("won", "won.BRACKET.varAlt01")
                    ]
                ),
                Rule::for_test(
                    &[&[("wght", (125., 130.))]],
                    &[
                        ("Udieresis.alt", "Udieresis.alt.BRACKET.varAlt01"),
                        ("Udieresis.ss01.alt", "Udieresis.ss01.alt.BRACKET.varAlt01"),
                        ("naira", "naira.BRACKET.varAlt01"),
                        ("peso", "peso.BRACKET.varAlt01"),
                    ]
                ),
                Rule::for_test(
                    &[&[("wght", (120., 130.))]],
                    &[
                        ("naira", "naira.BRACKET.varAlt01"),
                        ("peso", "peso.BRACKET.varAlt01"),
                    ]
                ),
            ]
        )
    }

    #[test]
    fn bracket_rules_in_glyph_order() {
        // when converting bracket glyphs into designspace rules, we want to
        // process glyphs in the same order as the glyph order, or we get
        // results that are different from fonttools.
        //
        // in this font, 'hbar' appears before 'c_t' in the glyph order, and
        // should be handled first.

        let (_, context) = build_static_metadata(
            glyphs3_dir().join("bracket-rules-processed-in-glyph-order.glyphs"),
        );
        let feat_vars = context.static_metadata.get().variations.clone().unwrap();

        assert_eq!(
            feat_vars.rules,
            vec![
                Rule::for_test(
                    &[&[("wght", (165., 193.))]],
                    &[
                        ("hbar", "hbar.BRACKET.varAlt01"),
                        ("c_t", "c_t.BRACKET.varAlt01"),
                    ]
                ),
                Rule::for_test(
                    &[&[("wght", (155., 165.))]],
                    &[("hbar", "hbar.BRACKET.varAlt01"),]
                ),
            ]
        )
    }

    const WGHT: Tag = Tag::new(b"wght");
    // when min==default then the normalized min value is 0, not -1.0
    #[test]
    fn condset_when_axis_min_is_also_default() {
        let min = Coord::new(400.0);
        let default = Coord::new(400.0);
        let max = Coord::new(800.0);

        let axis = Axis {
            name: "weight".into(),
            tag: WGHT,
            min,
            default,
            max,
            hidden: false,
            converter: CoordConverter::unmapped(min, default, max),
            localized_names: Default::default(),
        };
        let axes = Axes::new(vec![axis]);
        let cond = Condition::new(WGHT, None, Some(Coord::new(500.)));

        let condset = [cond].into_iter().collect();
        let box_ = condset_to_nbox(condset, &axes);
        let readable = box_
            .iter()
            .map(|x| (x.0, x.1.0.to_f64(), x.1.1.to_f64()))
            .collect::<Vec<_>>();

        assert_eq!(readable, [(WGHT, 0.0, 0.25)])
    }

    #[test]
    fn condset_skip_empty_axis() {
        let axes = Axes::for_test(&["wght"]);
        let wdth = Condition::new(Tag::new(b"wdth"), None, None);
        let wght = Condition::new(WGHT, Some(Coord::new(400.)), None);
        let condset = [wdth, wght].into_iter().collect();
        let box_ = condset_to_nbox(condset, &axes);
        let readable = box_
            .iter()
            .map(|x| (x.0, x.1.0.to_f64(), x.1.1.to_f64()))
            .collect::<Vec<_>>();

        assert_eq!(readable, [(WGHT, 0.0, 1.0)])
    }

    #[test]
    fn glyph_has_manual_bracket_layer_but_also_a_component_with_a_bracket_layer() {
        // an edge case:
        // 'e' has a bracket layer defined at 600..900
        // 'estroke' has a bracket layer defined at 700..900
        // the NON-BRACKET 'estroke' uses 'e' as a component
        // this means we generate an extra bracket for estroke at 600..700
        // this bracket glyph should use the e.BRACKET at 600..900 as its component, instead of
        // plain 'e'.

        let (source, context) = build_global_metrics(
            glyphs3_dir().join("manual_bracket_layer_and_component_has_one_too.glyphs"),
        );
        build_glyphs(&source, &context).unwrap();

        let estroke_bracket1 = context.get_glyph("estroke.BRACKET.varAlt01");
        // the manual bracket glyph only has a single contour
        assert_eq!(
            estroke_bracket1
                .default_instance()
                .unwrap()
                .components
                .len(),
            0
        );
        assert_eq!(
            estroke_bracket1.default_instance().unwrap().contours.len(),
            1
        );

        let estroke_bracket2 = context.get_glyph("estroke.BRACKET.varAlt02");
        // but the one that is generated because of the component's bracket layer
        // has a component as well as a contour
        assert_eq!(
            estroke_bracket2
                .default_instance()
                .unwrap()
                .components
                .len(),
            1
        );
        assert_eq!(
            estroke_bracket2.default_instance().unwrap().contours.len(),
            1
        );

        assert_eq!(
            estroke_bracket2.default_instance().unwrap().components[0]
                .base
                .as_str(),
            "e.BRACKET.varAlt01"
        );
    }

    #[test]
    fn bracket_info_include_unspecified_layers() {
        let axes = Axes::for_test(&["wght", "wdth"]);
        let mut layer = Layer::default();
        layer.attributes.axis_rules = vec![
            AxisRule {
                min: Some(OrderedFloat(42.0)),
                max: None,
            },
            Default::default(),
        ];

        // even though we don't specify anything for the second axis, it should still
        // be included in the condition set
        let result = get_bracket_info(&layer, &axes);

        assert_eq!(
            result,
            ConditionSet::from_iter([
                Condition::new(
                    WGHT,
                    Some(DesignCoord::new(42.)),
                    Some(DesignCoord::new(700.))
                ),
                Condition::new(
                    Tag::new(b"wdth"),
                    // these are the default values defined in the mock axis
                    Some(DesignCoord::new(75.)),
                    Some(DesignCoord::new(125.))
                )
            ])
        )
    }

    #[test]
    fn bracket_info_fractional_axis_rules() {
        let axes = Axes::for_test(&["wght"]);
        let mut layer = Layer::default();
        layer.attributes.axis_rules = vec![AxisRule {
            min: Some(OrderedFloat(39.6)),
            max: Some(OrderedFloat(39.99)),
        }];

        let result = get_bracket_info(&layer, &axes);

        assert_eq!(
            result,
            ConditionSet::from_iter([Condition::new(
                WGHT,
                Some(DesignCoord::new(39.6)),
                Some(DesignCoord::new(39.99))
            )])
        )
    }

    // A static font is built at one location, where each alternate layer either
    // applies or doesn't: the one that applies replaces the master layer, and no
    // bracket glyphs or feature variations are built.
    #[test]
    fn static_source_applies_alternate_layers() {
        // with one master the outlines are the same wherever the instance sits, but
        // the alternate layer rules are checked at its location: the alternate
        // applies at the instance (300), not at the master (400)
        for (instance, width) in [("", 610.0), ("exports = 0;", 500.0)] {
            let data = format!(
                r#"{{
.formatVersion = 3;
familyName = Example;
axes = ({{ name = Weight; tag = wght; }});
fontMaster = ({{ id = m01; axesValues = (400); }});
glyphs = ({{ glyphname = a; layers = (
{{ layerId = m01; width = 500; }},
{{ associatedMasterId = m01; attr = {{ axisRules = ({{ max = 350; }}); }}; layerId = alt; width = 610; }}
); }});
instances = ({{ name = Light; axesValues = (300); {instance} }});
unitsPerEm = 1000;
}}"#
            );
            let source = GlyphsIrSource::new_from_memory(&data, None).unwrap();
            let glyph = &source.font_info.font.glyphs["a"];
            assert!(glyph.bracket_layers.is_empty(), "{instance}");
            assert_eq!(glyph.layers[0].width, width, "{instance}");
        }
    }

    // 'b' has 'a' as a component and an alternate of its own. At wght 400 both
    // a's alternate (min 350) and b's (min 380) apply: Glyphs 3.5 exports 'b'
    // from its own alternate.
    #[test]
    fn static_source_composite_uses_its_own_alternate_layer() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; });
fontMaster = ({ id = m01; axesValues = (400); });
glyphs = (
{ glyphname = a; layers = (
{ layerId = m01; width = 500; },
{ associatedMasterId = m01; attr = { axisRules = ({ min = 350; }); }; layerId = a1; width = 600; }
); },
{ glyphname = b; layers = (
{ layerId = m01; width = 500; shapes = ({ ref = a; }); },
{ associatedMasterId = m01; attr = { axisRules = ({ min = 380; }); }; layerId = b1; width = 700; }
); }
);
instances = ({ name = Regular; axesValues = (400); });
unitsPerEm = 1000;
}"#;
        let source = GlyphsIrSource::new_from_memory(data, None).unwrap();
        let glyphs = &source.font_info.font.glyphs;
        assert_eq!(glyphs["a"].layers[0].width, 600.0);
        assert_eq!(glyphs["b"].layers[0].width, 700.0);
    }

    #[test]
    fn glyphs2_delete_default_point_axes() {
        // in old glyphs sources, if the Axes custom parameter is not used, we
        // assume that there are three variable axes, 'wght', 'wdth', and 'XXXX'.
        //
        // If any of these axes are not actually used, we want to make sure that
        // they are not passed through to fontir.
        let (_, context) =
            build_static_metadata(glyphs2_dir().join("WghtVar_Instances_implied_axes.glyphs"));
        let static_metadata = context.static_metadata.get();
        assert_eq!(
            static_metadata.named_instances[0]
                .location
                .axis_tags()
                .copied()
                .collect::<Vec<_>>(),
            [Tag::new(b"wght")]
        );
    }

    #[test]
    fn unique_colors_in_source_order() {
        // we used to sort and end up with different ordering than fontmake
        let (_, context) = build_color_palettes(glyphs3_dir().join("COLRv1-gradient.glyphs"));
        let colors = context.colors.get();
        assert_eq!(
            vec![vec![
                Color {
                    r: 255,
                    g: 0,
                    b: 0,
                    a: 255,
                },
                Color {
                    r: 0,
                    g: 0,
                    b: 255,
                    a: 255,
                }
            ]],
            colors.palettes
        );
    }

    #[test]
    fn link_metrics_width_with_first_master() {
        // Test that "Link Metrics With First Master" correctly overrides glyph widths
        // https://github.com/googlefonts/fontc/issues/1716
        //
        // The test file defines two masters along a wght axis: min=400 [default], max=700:
        // - Master m01 (Regular, wght=400, normalized=0.0): A.width=600, B.width=650
        // - Master m02 (Bold, wght=700, normalized=1.0): A.width=800, B.width=850
        // BUT m02 also has "Link Metrics With First Master", so glyphs in both masters
        // should have the same widths (from Regular).

        let (source, context) =
            build_global_metrics(glyphs3_dir().join("LinkMetricsWithFirstMaster.glyphs"));
        build_glyphs(&source, &context).unwrap();

        let glyph_a = context.get_glyph("A");
        let sources_a = glyph_a.sources();

        assert_eq!(sources_a.len(), 2);

        let regular = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let bold = NormalizedLocation::for_pos(&[("wght", 1.0)]);

        assert_eq!(
            sources_a[&regular].width, 600.0,
            "Regular should have width 600"
        );
        assert_eq!(
            sources_a[&bold].width, 600.0,
            "Bold should have width 600 from Regular (first master)"
        );

        let glyph_b = context.get_glyph("B");
        let sources_b = glyph_b.sources();

        assert_eq!(
            sources_b[&regular].width, 650.0,
            "Regular should have width 650"
        );
        assert_eq!(
            sources_b[&bold].width, 650.0,
            "Bold should have width 650 from Regular (first master)"
        );
    }

    #[test]
    fn link_metrics_width_with_master_by_id() {
        // Test that "Link Metrics With Master" (by ID) correctly overrides glyph widths
        // https://github.com/googlefonts/fontc/issues/1716
        //
        // The test file defines three masters along a wght axis: min=400 [default], max=1000:
        // - Master m01 (Regular, wght=400, normalized=0.0): A.width=600
        // - Master m02 (Bold, wght=700, normalized=0.5): A.width=800
        // - Master m03 (Black, wght=1000, normalized=1.0): A.width=1000
        // The latter has "Link Metrics With Master" = "Bold".
        // Therefore, A.width for Black should be 800 (same as Bold), not 1000.

        let (source, context) =
            build_global_metrics(glyphs3_dir().join("LinkMetricsWithMaster.glyphs"));
        build_glyphs(&source, &context).unwrap();

        let glyph = context.get_glyph("A");
        let sources = glyph.sources();

        assert_eq!(sources.len(), 3);

        let regular = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let bold = NormalizedLocation::for_pos(&[("wght", 0.5)]);
        let black = NormalizedLocation::for_pos(&[("wght", 1.0)]);

        assert_eq!(
            sources[&regular].width, 600.0,
            "Regular 'A' should have width 600"
        );

        assert_eq!(
            sources[&bold].width, 800.0,
            "Bold 'A' should have width 800"
        );

        assert_eq!(
            sources[&black].width, 800.0,
            "Black 'A' should have width from Bold master (800), not its own (1000)"
        );
    }

    #[test]
    fn link_metrics_with_missing_master_fallback() {
        // Test that when linking to a missing master, the original metrics are used.
        //
        // Test file defines two masters along a wght axis: min=400 (default), max=700:
        // - Master m01 (Regular, wght=400, normalized=0.0): A.width=600
        // - Master m02 (Bold, wght=700, normalized=1.0): A.width=800
        // The latter has "Link Metrics With Master" = "NonExistent" pointing to a missing master,
        // so glyph 'A' should use its own metrics for Bold (800).

        let (source, context) =
            build_global_metrics(glyphs3_dir().join("LinkMetricsWithMissingMaster.glyphs"));
        build_glyphs(&source, &context).unwrap();

        let glyph = context.get_glyph("A");
        let sources = glyph.sources();

        assert_eq!(sources.len(), 2);

        let regular_loc = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let bold_loc = NormalizedLocation::for_pos(&[("wght", 1.0)]);

        assert_eq!(sources[&regular_loc].width, 600.0);
        assert_eq!(
            sources[&bold_loc].width, 800.0,
            "Bold master should use its own width when linked master doesn't exist"
        );
    }

    #[test]
    fn link_metrics_kerning_with_first_master() {
        // Test that "Link Metrics With First Master" correctly uses kerning from first master
        //
        // Test file defines two masters along the wght axis:
        // - Master m01 (default) has kerning @MMK_L_A / @MMK_R_B = 10
        // - Master m02 has kerning @MMK_L_A / @MMK_R_B = 20 BUT also has "Link Metrics With First Master"
        // So both locations should have the same kerning value (10, from first master)
        let (_, context) = build_kerning(glyphs3_dir().join("LinkMetricsWithFirstMaster.glyphs"));
        let kerns = context.kerning_at.all();

        assert_eq!(kerns.len(), 2, "Should have exactly 2 kerning instances");
        // Check that the kerning value is 10 for all, not 20
        for (_, kerning_instance) in &kerns {
            for ((left, right), value) in &kerning_instance.kerns {
                if left.is_group() && right.is_group() {
                    assert_eq!(
                        value.into_inner(),
                        10.0,
                        "Kerning should be from first master (10), got {:?}",
                        value
                    );
                }
            }
        }
    }

    #[test]
    fn link_metrics_kerning_with_master() {
        // Test that "Link Metrics With Master" correctly uses kerning from the specified master
        //
        // The test file defines three masters along a wght axis:
        // - Regular (m01): wght=400 (normalized 0.0), kerning @MMK_L_A / @MMK_R_B = 10
        // - Bold (m02): wght=700 (normalized 0.5), kerning @MMK_L_A / @MMK_R_B = 20
        // - Black (m03): wght=1000 (normalized 1.0), kerning @MMK_L_A / @MMK_R_B = 30
        // The latter has "Link Metrics With Master" = "Bold", so Black should use kerning
        // from Bold (20), not its own (30)
        let (_, context) = build_kerning(glyphs3_dir().join("LinkMetricsWithMaster.glyphs"));

        let regular = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let bold = NormalizedLocation::for_pos(&[("wght", 0.5)]);
        let black = NormalizedLocation::for_pos(&[("wght", 1.0)]);

        let regular_kerns = context
            .kerning_at
            .get(&WorkId::KernInstance(regular.clone()));
        let bold_kerns = context.kerning_at.get(&WorkId::KernInstance(bold.clone()));
        let black_kerns = context.kerning_at.get(&WorkId::KernInstance(black.clone()));

        let get_first_group_kern = |kerning_instance: &fontir::ir::KerningInstance| -> f64 {
            for ((left, right), value) in &kerning_instance.kerns {
                if left.is_group() && right.is_group() {
                    return value.into_inner();
                }
            }
            panic!("No group-to-group kerning found");
        };

        assert_eq!(
            get_first_group_kern(&regular_kerns),
            10.0,
            "Regular should have its own kerning (10)"
        );
        assert_eq!(
            get_first_group_kern(&bold_kerns),
            20.0,
            "Bold should have its own kerning (20)"
        );
        assert_eq!(
            get_first_group_kern(&black_kerns),
            20.0,
            "Black should use kerning from Bold (20), not its own (30)"
        );
    }

    #[test]
    fn link_metrics_not_applied_to_intermediate_layers() {
        // Test that "Link Metrics With First Master" does NOT apply to intermediate layers.
        // This matches glyphsLib's behavior where effective_width() uses layer.layerId to
        // look up the master, which returns None for intermediate layers (their layerId
        // is not a master ID).
        // https://github.com/googlefonts/glyphsLib/blob/a045b482/Lib/glyphsLib/builder/glyph.py#L261-L278
        //
        // The test file defines:
        // - Master m01 (Regular, wght=400): A.width=600
        // - Master m02 (Bold, wght=700): A.width=800, with "Link Metrics With First Master"
        // - Intermediate layer at wght=550, associated with m02: A.width=750
        //
        // The intermediate layer should use its own width (750), NOT the linked master's (600).

        let (source, context) =
            build_global_metrics(glyphs3_dir().join("LinkMetricsWithIntermediateLayer.glyphs"));
        build_glyphs(&source, &context).unwrap();

        let glyph_a = context.get_glyph("A");
        let sources_a = glyph_a.sources();

        // Should have 3 sources: Regular, Bold, and the intermediate layer
        assert_eq!(
            sources_a.len(),
            3,
            "Should have 3 sources (2 masters + 1 intermediate)"
        );

        let regular = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let bold = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        // Intermediate is at wght=550, normalized = (550-400)/(700-400) = 0.5
        let intermediate = NormalizedLocation::for_pos(&[("wght", 0.5)]);

        assert_eq!(
            sources_a[&regular].width, 600.0,
            "Regular should have width 600"
        );
        assert_eq!(
            sources_a[&bold].width, 600.0,
            "Bold should have width 600 from Regular (first master) due to Link Metrics"
        );
        assert_eq!(
            sources_a[&intermediate].width, 750.0,
            "Intermediate layer should use its own width (750), NOT the linked master's width (600)"
        );
    }

    #[test]
    fn vhea_params_trigger_build_vertical() {
        // https://github.com/googlefonts/fontc/issues/1859
        let (_, context) = build_static_metadata(glyphs3_dir().join("VheaParams.glyphs"));
        assert!(context.static_metadata.get().build_vertical);
    }

    // https://github.com/googlefonts/fontc/issues/1900
    #[test]
    fn decompose_transformed_components_filter_sets_flag() {
        let source = GlyphsIrSource::new_from_memory(
            r#"{
.appVersion = "3227";
.formatVersion = 3;
fontMaster = (
{
id = "master01";
userData = {
com.github.googlei18n.ufo2ft.filters = (
{
name = decomposeTransformedComponents;
}
);
};
}
);
unitsPerEm = 1000;
}"#,
            None,
        )
        .unwrap();
        assert!(
            source
                .compilation_flags()
                .contains(Flags::DECOMPOSE_TRANSFORMED_COMPONENTS),
            "decomposeTransformedComponents in userData should set DECOMPOSE_TRANSFORMED_COMPONENTS flag"
        );
    }

    #[test]
    fn propagate_anchors_governed_by_custom_param_not_filters() {
        let flags = |file: &str| {
            GlyphsIrSource::new(&glyphs3_dir().join(file), None, &[])
                .unwrap()
                .compilation_flags()
        };
        assert!(
            flags("UfoFiltersWithoutPropagateAnchors.glyphs").contains(Flags::PROPAGATE_ANCHORS)
        );
        assert!(!flags("UfoFiltersDontPropagateAnchors.glyphs").contains(Flags::PROPAGATE_ANCHORS));
    }

    fn decompose_components_scope(filter: &str) -> Option<FilterScope> {
        let source = GlyphsIrSource::new_from_memory(
            &format!(
                r#"{{
.appVersion = "3227";
.formatVersion = 3;
fontMaster = (
{{
id = "master01";
userData = {{
com.github.googlei18n.ufo2ft.filters = (
{{
name = flattenComponents;
}},
{{
{filter}
}}
);
}};
}}
);
unitsPerEm = 1000;
}}"#
            ),
            None,
        )
        .unwrap();
        decompose_components_from_user_data(
            &source.font_info.font.default_master().unwrap().user_data,
        )
    }

    #[test]
    fn decompose_components_filter_scope() {
        assert_eq!(
            decompose_components_scope("name = decomposeComponents;"),
            Some(FilterScope::All)
        );
        assert_eq!(
            decompose_components_scope(
                "name = decomposeComponents;\npre = 1;\ninclude = (Aacute, Agrave);"
            ),
            Some(FilterScope::Include(
                ["Aacute", "Agrave"].map(GlyphName::from).into()
            ))
        );
        assert_eq!(
            decompose_components_scope("name = decomposeComponents;\nexclude = (Aacute);"),
            Some(FilterScope::Exclude(["Aacute"].map(GlyphName::from).into()))
        );
    }

    #[test]
    fn malformed_decompose_components_filter_is_ignored() {
        assert_eq!(decompose_components_scope("name = propagateAnchors;"), None);
        assert_eq!(
            decompose_components_scope(
                "name = decomposeComponents;\ninclude = (Aacute);\nexclude = (Agrave);"
            ),
            None
        );
        assert_eq!(
            decompose_components_scope("name = decomposeComponents;\ninclude = Aacute;"),
            None
        );
    }

    trait ExecForTest {
        fn try_create_static_metadata(
            &self,
            source: &impl Source,
        ) -> Result<Arc<StaticMetadata>, Error>;
        fn create_static_metadata(&self, source: &impl Source) -> Arc<StaticMetadata>;
    }

    impl ExecForTest for Context {
        fn try_create_static_metadata(
            &self,
            source: &impl Source,
        ) -> Result<Arc<StaticMetadata>, Error> {
            let work = source
                .create_static_metadata_work()
                .expect("To create static metadata work");
            let task_context = self.copy_for_work(work.read_access(), work.write_access());
            work.exec(&task_context).map(|_| self.static_metadata.get())
        }

        fn create_static_metadata(&self, source: &impl Source) -> Arc<StaticMetadata> {
            self.try_create_static_metadata(source).unwrap()
        }
    }

    #[test]
    fn static_export_counts_active_single_instances_of_static_sources() {
        // The export each shape of source picks, if any.
        for (case, parameters, instances, expected) in [
            // Nothing to pick: the master is built as before
            ("no_instances", "", "", None),
            // Several to pick from: the master is built as before
            (
                "several_static_instances",
                "",
                "{ name = Regular; axesValues = (100); }, { name = Bold; axesValues = (100); }",
                None,
            ),
            // Disabled instances and Variable Font Settings don't count
            (
                "inactive_and_variable_ignored",
                "",
                "{ name = Disabled; active = 0; axesValues = (100); }, { name = VF; type = variable; axesValues = (100); }, { name = Regular; axesValues = (100); }",
                Some(2),
            ),
            // A Virtual Master widens the axis derived from the masters, so the
            // source is variable and its two instances aren't ambiguous
            (
                "virtual_master_keeps_it_variable",
                "customParameters = ({ name = \"Virtual Master\"; value = ({ Axis = Weight; Location = 200; }); });",
                "{ name = Regular; axesValues = (100); }, { name = Bold; axesValues = (200); }",
                None,
            ),
        ] {
            let data = format!(
                "{{ .formatVersion = 3; familyName = Example; axes = ({{ name = Weight; tag = wght; }}); fontMaster = ({{ id = m01; axesValues = (100); }}); unitsPerEm = 1000; {parameters} instances = ({instances}); }}"
            );
            let source = GlyphsIrSource::new_from_memory(&data, None)
                .unwrap_or_else(|error| panic!("{case}: {error}"));
            assert_eq!(source.font_info.export_index, expected, "{case}");
        }
    }

    const MULTIPLE_STATIC_INSTANCES: &str = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
unitsPerEm = 1000;
instances = (
{ name = Regular; },
{ name = Bold; },
{ name = Regular; properties = ({ key = familyNames; values = ({ language = dflt; value = "Example B1"; }); }); },
{ name = Black; active = 0; },
{ name = Light; type = variable; }
);
}"#;

    fn select_instance(data: &str, instance: &str) -> Result<GlyphsIrSource, Error> {
        GlyphsIrSource::new_from_memory(data, Some(instance))
    }

    fn selected_index(data: &str, instance: &str) -> Option<usize> {
        select_instance(data, instance)
            .unwrap_or_else(|error| panic!("{instance}: {error}"))
            .font_info
            .export_index
    }

    #[test]
    fn instance_selected_by_full_name() {
        // The family is the instance's familyNames property (a Glyphs 2
        // familyName parameter becomes one), else the font's.
        for (name, index) in [
            ("Example Regular", 0),
            ("Example Bold", 1),
            ("Example B1 Regular", 2),
        ] {
            assert_eq!(
                selected_index(MULTIPLE_STATIC_INSTANCES, name),
                Some(index),
                "{name}"
            );
        }
    }

    #[test]
    fn instances_are_the_active_static_instances() {
        let expected = ["Example Regular", "Example Bold", "Example B1 Regular"];
        let source = GlyphsIrSource::new_from_memory(MULTIPLE_STATIC_INSTANCES, None).unwrap();
        assert_eq!(source.instances(), expected);
        // selecting one doesn't change what's available
        assert_eq!(
            select_instance(MULTIPLE_STATIC_INSTANCES, "Example Bold")
                .unwrap()
                .instances(),
            expected
        );
    }

    #[test]
    fn instance_selection_is_exact() {
        for name in [
            "Regular",
            "Bold",
            "example bold",
            "Example Bold ",
            "Example.*",
        ] {
            let message = select_instance(MULTIPLE_STATIC_INSTANCES, name)
                .err()
                .unwrap_or_else(|| panic!("{name:?} must not match"))
                .to_string();
            // the error lists what could have been selected
            for candidate in ["Example Regular", "Example Bold", "Example B1 Regular"] {
                assert!(message.contains(candidate), "{message}");
            }
        }
    }

    #[test]
    fn instance_selection_skips_inactive_and_variable_instances() {
        for (name, reason) in [("Example Black", "inactive"), ("Example Light", "variable")] {
            let message = select_instance(MULTIPLE_STATIC_INSTANCES, name)
                .err()
                .unwrap_or_else(|| panic!("{name:?} must not match"))
                .to_string();
            assert!(
                message.contains(name)
                    && message.contains(reason)
                    && message.contains("available: \"Example Regular\""),
                "{message}"
            );
        }
        // an inactive duplicate does not make the active one ambiguous
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
unitsPerEm = 1000;
instances = ({ name = Regular; active = 0; }, { name = Regular; });
}"#;
        assert_eq!(selected_index(data, "Example Regular"), Some(1));
    }

    #[test]
    fn instance_selection_rejects_duplicate_full_names() {
        // Two instances can share a full name when one names its family
        // explicitly; there would be no way to pick either.
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
unitsPerEm = 1000;
instances = (
{ name = Regular; },
{ name = Regular; properties = ({ key = familyNames; values = ({ language = dflt; value = Example; }); }); },
{ name = Bold; }
);
}"#;
        let message = select_instance(data, "Example Regular")
            .expect_err("duplicate full names must not silently select one")
            .to_string();
        assert!(message.contains("Example Regular"), "{message}");
        // the other instance can still be selected
        assert_eq!(selected_index(data, "Example Bold"), Some(2));
    }

    #[test]
    fn instance_selection_with_one_static_instance() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
unitsPerEm = 1000;
instances = ({ name = Bold; });
}"#;
        assert_eq!(selected_index(data, "Example Bold"), Some(0));
        assert!(select_instance(data, "Example Regular").is_err());
        // no static instances at all
        let data = data.replace("instances = ({ name = Bold; });", "");
        assert!(select_instance(&data, "Example Bold").is_err());
    }

    // As Glyphs documents the parameter, a codepoint moves from any glyph that
    // has it, an entry can list several and an empty value clears them. As in
    // Glyphs 3.5 and 4.1.1, a glyph the font doesn't have is skipped and the
    // first entry for a glyph wins.
    #[test]
    fn instance_applies_reencode_glyphs() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
glyphs = (
{ glyphname = a; layers = ({ layerId = m01; width = 500; }); unicode = 97; },
{ glyphname = b; layers = ({ layerId = m01; width = 500; }); unicode = 98; },
{ glyphname = c; layers = ({ layerId = m01; width = 500; }); unicode = 99; },
{ glyphname = d; layers = ({ layerId = m01; width = 500; }); unicode = 100; },
{ glyphname = e; layers = ({ layerId = m01; width = 500; }); unicode = 101; }
);
unitsPerEm = 1000;
instances = (
{ name = Regular; customParameters = ({ name = "Reencode Glyphs"; value = (
"a=0062", "c=", "d=E004", "d=E005", "e=E002,E003", "zzz=E001"
); }); },
{ name = Bold; }
);
}"#;
        let codepoints = |instance| {
            let font = &select_instance(data, instance).unwrap().font_info.font;
            ["a", "b", "c", "d", "e"].map(|name| font.glyphs[name].unicode.clone())
        };
        assert_eq!(
            codepoints("Example Regular"),
            [
                vec![0x62],
                vec![],
                vec![],
                vec![0xE004],
                vec![0xE002, 0xE003]
            ]
        );
        assert_eq!(
            codepoints("Example Bold"),
            [vec![97], vec![98], vec![99], vec![100], vec![101]]
        );
    }

    // Glyphs swaps the drawings and categories, and keeps the names,
    // codepoints, export flags and production names. Like glyphsLib, we skip
    // an entry for a missing glyph and apply the entries in turn, so "c=a"
    // swaps with the drawing "a" has by then.
    #[test]
    fn instance_applies_rename_glyphs() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
glyphs = (
{ glyphname = a; layers = ({ layerId = m01; width = 100; anchors = ({ name = top; pos = (50,500); }); }); unicode = 97; },
{ glyphname = b; export = 0; category = Mark; production = bmark; layers = ({ layerId = m01; width = 200; }); unicode = 98; },
{ glyphname = c; layers = ({ layerId = m01; width = 300; }); unicode = 99; }
);
unitsPerEm = 1000;
instances = (
{ name = Regular; customParameters = ({ name = "Rename Glyphs"; value = ("a=b", "c=a", "b=zzz"); }); },
{ name = Bold; }
);
}"#;
        let glyphs = |instance| {
            let font = select_instance(data, instance)
                .unwrap()
                .font_info
                .font
                .clone();
            ["a", "b", "c"].map(|name| {
                let glyph = &font.glyphs[name];
                let layer = &glyph.layers[0];
                let anchors: Vec<_> = layer.anchors.iter().map(|a| a.name.clone()).collect();
                let is_mark = glyph.category == Some(Category::Mark);
                let production_name = glyph.production_name.clone();
                (
                    layer.width.0,
                    anchors,
                    is_mark,
                    glyph.unicode.clone(),
                    glyph.export,
                    production_name,
                )
            })
        };
        let top = || vec![SmolStr::new("top")];
        let bmark = || Some(SmolStr::new("bmark"));
        assert_eq!(
            glyphs("Example Regular"),
            [
                (300.0, vec![], false, vec![97], true, None),
                (100.0, top(), false, vec![98], false, bmark()),
                (200.0, vec![], true, vec![99], true, None),
            ]
        );
        assert_eq!(
            glyphs("Example Bold"),
            [
                (100.0, top(), false, vec![97], true, None),
                (200.0, vec![], true, vec![98], false, bmark()),
                (300.0, vec![], false, vec![99], true, None),
            ]
        );
    }

    // The swapped glyphs' components are renamed with them, and other glyphs
    // keep theirs, as in Glyphs.
    #[test]
    fn instance_rename_glyphs_components() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
glyphs = (
{ glyphname = a; layers = ({ layerId = m01; width = 500; shapes = ({ closed = 1; nodes = ((0,0,l),(0,100,l),(100,100,l)); }); }); },
{ glyphname = a.sc; layers = ({ layerId = m01; width = 500; shapes = ({ ref = a; pos = (0,-130); }); }); },
{ glyphname = x; layers = ({ layerId = m01; width = 500; shapes = ({ ref = a; }); }); },
{ glyphname = b; layers = ({ layerId = m01; width = 500; }); },
{ glyphname = b.ss01; layers = ({ layerId = m01; width = 500; }); },
{ glyphname = bb; layers = ({ layerId = m01; width = 500; shapes = ({ ref = b; }); }); },
{ glyphname = c; layers = ({ layerId = m01; width = 500; }); }
);
unitsPerEm = 1000;
instances = (
{ name = Regular; customParameters = ({ name = "Rename Glyphs"; value = ("a.sc=a", "bb=c", "b=b.ss01"); }); }
);
}"#;
        let font = select_instance(data, "Example Regular")
            .unwrap()
            .font_info
            .font
            .clone();
        let shapes = |name: &str| {
            font.glyphs[name].layers[0]
                .shapes
                .iter()
                .map(|shape| match shape {
                    glyphs_reader::Shape::Path(_) => ("path".into(), Affine::IDENTITY),
                    glyphs_reader::Shape::Component(c) => (c.name.clone(), c.transform),
                })
                .collect::<Vec<(SmolStr, _)>>()
        };
        let path = || vec![("path".into(), Affine::IDENTITY)];
        // "a" has the drawing of "a.sc", whose component follows the swap to
        // "a.sc", which has the outline: no cycle
        assert_eq!(
            shapes("a"),
            [("a.sc".into(), Affine::translate((0.0, -130.0)))]
        );
        assert_eq!(shapes("a.sc"), path());
        // "x" isn't swapped: it keeps "a", and so shows the drawing from "a.sc"
        assert_eq!(shapes("x"), [("a".into(), Affine::IDENTITY)]);
        // "c" has the drawing of "bb", whose component goes through the other swap
        assert_eq!(shapes("c"), [("b.ss01".into(), Affine::IDENTITY)]);
        assert_eq!(shapes("bb"), []);
    }

    // Glyphs moves the kerning groups and kerning exceptions with the drawing.
    #[test]
    fn instance_rename_glyphs_kerning() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
glyphs = (
{ glyphname = T; kernRight = T; layers = ({ layerId = m01; width = 500; }); },
{ glyphname = V; layers = ({ layerId = m01; width = 500; }); },
{ glyphname = a; kernLeft = a; kernRight = a; layers = ({ layerId = m01; width = 500; }); },
{ glyphname = a.ss01; kernLeft = aalt; kernRight = aalt; layers = ({ layerId = m01; width = 500; }); }
);
kerningLTR = { m01 = {
"@MMK_L_T" = { "@MMK_R_a" = -80; "@MMK_R_aalt" = -20; a = -33; };
T = { a.ss01 = -55; };
a.ss01 = { V = -44; };
}; };
unitsPerEm = 1000;
instances = (
{ name = Regular; customParameters = ({ name = "Rename Glyphs"; value = ("a=a.ss01"); }); }
);
}"#;
        let font = select_instance(data, "Example Regular")
            .unwrap()
            .font_info
            .font
            .clone();
        let groups = |name: &str| {
            let glyph = &font.glyphs[name];
            (glyph.left_kern.clone(), glyph.right_kern.clone())
        };
        assert_eq!(groups("a"), (Some("aalt".into()), Some("aalt".into())));
        assert_eq!(groups("a.ss01"), (Some("a".into()), Some("a".into())));
        assert_eq!(groups("T"), (None, Some("T".into())));
        let expected: BTreeMap<_, _> = [
            ("@MMK_L_T", "@MMK_R_a", -80.0),
            ("@MMK_L_T", "@MMK_R_aalt", -20.0),
            ("@MMK_L_T", "a.ss01", -33.0),
            ("T", "a", -55.0),
            ("a", "V", -44.0),
        ]
        .into_iter()
        .map(|(left, right, value)| ((left.into(), right.into()), OrderedFloat(value)))
        .collect();
        assert_eq!(font.kerning_ltr.get("m01"), Some(&expected));
    }

    // Only the first feature with the tag gets the new code, every prefix
    // with the name does, and a tag or name the font doesn't have is ignored.
    #[test]
    fn instance_applies_replace_feature_and_prefix() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
fontMaster = ({ id = m01; });
featurePrefixes = (
{ name = Lookups; code = "lookup A { sub a by b; } A;"; },
{ name = Lookups; code = "lookup B { sub b by c; } B;"; }
);
features = (
{ automatic = 1; tag = liga; code = "sub f i by f_i;"; },
{ tag = liga; code = "sub f l by f_l;"; },
{ tag = smcp; code = "sub a by a.sc;"; }
);
unitsPerEm = 1000;
instances = (
{ name = Regular; customParameters = (
{ name = "Replace Feature"; value = "liga ; sub f f by f_f;"; },
{ name = "Replace Feature"; value = "smcp;\012sub b by b.sc;\012"; },
{ name = "Replace Feature"; value = "c2sc; sub B by b.sc;"; },
{ name = "Replace Prefix"; value = "Lookups; lookup C { sub c by d; } C;"; },
{ name = "Replace Prefix"; value = "Other; lookup D { sub d by e; } D;"; }
); },
{ name = Bold; }
);
}"#;
        let features = |instance| {
            let font = &select_instance(data, instance).unwrap().font_info.font;
            font.features
                .iter()
                .map(|f| f.content.clone())
                .collect::<Vec<_>>()
        };
        assert_eq!(
            features("Example Regular"),
            [
                "# Prefix: Lookups\nlookup C { sub c by d; } C;",
                "# Prefix: Lookups\nlookup C { sub c by d; } C;",
                "feature liga {\nsub f f by f_f;\n} liga;",
                "feature liga {\nsub f l by f_l;\n} liga;",
                "feature smcp {\nsub b by b.sc;\n} smcp;",
            ]
        );
        assert_eq!(
            features("Example Bold"),
            [
                "# Prefix: Lookups\nlookup A { sub a by b; } A;",
                "# Prefix: Lookups\nlookup B { sub b by c; } B;",
                "feature liga {\n# automatic\nsub f i by f_i;\n} liga;",
                "feature liga {\nsub f l by f_l;\n} liga;",
                "feature smcp {\nsub a by a.sc;\n} smcp;",
            ]
        );
    }

    #[test]
    fn instance_selection_on_a_variable_source_builds_its_master() {
        // fontc can't tell a variable source from a "bag of statics" (#1288):
        // gftools' buildVariable isn't in the source. An instance on a master
        // builds that master as a static font; one between masters would need
        // interpolation.
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; });
fontMaster = ({ id = m01; axesValues = (400); }, { id = m02; axesValues = (700); });
unitsPerEm = 1000;
instances = (
{ name = Regular; axesValues = (400); },
{ name = Medium; axesValues = (550); },
{ name = Bold; axesValues = (700); }
);
}"#;
        let source = select_instance(data, "Example Bold").unwrap();
        let font_info = &source.font_info;
        assert_eq!(font_info.export_index, Some(2));
        assert_eq!(
            font_info
                .font
                .masters
                .iter()
                .map(|m| m.id.as_str())
                .collect::<Vec<_>>(),
            ["m02"]
        );
        assert!(font_info.axes.iter().all(|axis| axis.is_point()));

        let message = select_instance(data, "Example Medium")
            .expect_err("an instance between masters can't be built from one")
            .to_string();
        assert!(message.contains("Example Medium"), "{message}");
        // without --instance it still builds a variable font
        let source = GlyphsIrSource::new_from_memory(data, None).unwrap();
        assert_eq!(source.font_info.export_index, None);
        assert_eq!(source.font_info.font.masters.len(), 2);
    }

    fn bag_of_statics(instance: &str) -> Result<GlyphsIrSource, Error> {
        GlyphsIrSource::new(
            &glyphs3_dir().join("BagOfStatics.glyphs"),
            Some(instance),
            &[],
        )
    }

    #[test]
    fn bag_of_statics_keeps_only_the_instance_master() {
        // what the reduction keeps is tested with Font::retain_master; here,
        // that the instance's master is the one kept and the font is static
        for (instance, index, kept, x_height) in [
            ("Bag Of Statics Regular", 0, "m01", 500.0),
            ("Bag Of Statics Bold", 1, "m02", 540.0),
        ] {
            let font_info = bag_of_statics(instance)
                .unwrap_or_else(|error| panic!("{instance}: {error}"))
                .font_info;
            let font = &font_info.font;
            assert_eq!(font_info.export_index, Some(index), "{instance}");
            assert!(
                font_info.axes.iter().all(|axis| axis.is_point()),
                "{instance}"
            );
            assert_eq!(
                font.masters
                    .iter()
                    .map(|m| m.id.as_str())
                    .collect::<Vec<_>>(),
                [kept],
                "{instance}"
            );
            assert_eq!(font.masters[0].x_height(), Some(x_height), "{instance}");
        }
    }

    #[test]
    fn bag_of_statics_instance_between_masters_is_an_error() {
        let message = bag_of_statics("Bag Of Statics Medium")
            .expect_err("incompatible masters can't be interpolated")
            .to_string();
        for expected in ["Bag Of Statics Medium", "550", "Regular", "Bold"] {
            assert!(message.contains(expected), "{expected}: {message}");
        }
    }

    #[test]
    fn bag_of_statics_axis_without_variation_matches_any_instance_location() {
        // Fuzzy Bubbles: both masters are at width 5, the Regular instance at
        // 100. Along an axis where the masters don't vary there is nothing to
        // interpolate, so the instance is built from the master at its weight.
        // (fontmake builds nothing for such an instance, glyphsLib #1197
        // notwithstanding.)
        let font_info = bag_of_statics("Bag Of Statics Regular").unwrap().font_info;
        assert_eq!(font_info.font.masters[0].id, "m01");
        // the instance keeps its own location
        assert_eq!(
            font_info.font.instances[0].axes_values,
            [OrderedFloat(400.0), OrderedFloat(100.0)]
        );
        // but an axis along which the masters do vary must match exactly
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; }, { name = Width; tag = wdth; });
fontMaster = ({ id = m01; axesValues = (400, 5); }, { id = m02; axesValues = (700, 10); });
unitsPerEm = 1000;
instances = ({ name = Regular; axesValues = (400, 100); }, { name = Bold; axesValues = (700, 10); });
}"#;
        assert!(select_instance(data, "Example Regular").is_err());
        assert_eq!(
            select_instance(data, "Example Bold")
                .unwrap()
                .font_info
                .font
                .masters[0]
                .id,
            "m02"
        );
    }

    #[test]
    fn bag_of_statics_applies_the_master_alternate_layers() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; });
fontMaster = ({ id = m01; axesValues = (400); }, { id = m02; axesValues = (700); });
glyphs = ({ glyphname = a; layers = (
{ layerId = m01; width = 500; },
{ layerId = m02; width = 600; },
{ associatedMasterId = m01; attr = { axisRules = ({ min = 300; }); }; layerId = alt01; width = 510; },
{ associatedMasterId = m02; attr = { axisRules = ({ min = 300; }); }; layerId = alt02; width = 610; }
); });
unitsPerEm = 1000;
instances = ({ name = Regular; axesValues = (400); }, { name = Bold; axesValues = (700); });
}"#;
        // each instance gets the alternate layer of its own master
        for (instance, width) in [("Example Regular", 510.0), ("Example Bold", 610.0)] {
            let glyph = &select_instance(data, instance)
                .unwrap()
                .font_info
                .font
                .glyphs["a"];
            assert!(glyph.bracket_layers.is_empty(), "{instance}");
            assert_eq!(glyph.layers.len(), 1, "{instance}");
            assert_eq!(glyph.layers[0].width, width, "{instance}");
        }
    }

    // An alternate layer sits at its master's location: at Bold, where the rule
    // applies, Glyphs 3.5 exports Bold's master layer, not Regular's alternate.
    #[test]
    fn bag_of_statics_ignores_the_alternate_layers_of_other_masters() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; });
fontMaster = ({ id = m01; axesValues = (400); }, { id = m02; axesValues = (700); });
glyphs = ({ glyphname = a; layers = (
{ layerId = m01; width = 500; },
{ layerId = m02; width = 600; },
{ associatedMasterId = m01; attr = { axisRules = ({ min = 600; }); }; layerId = alt01; width = 511; }
); });
unitsPerEm = 1000;
instances = ({ name = Regular; axesValues = (400); }, { name = Bold; axesValues = (700); });
}"#;
        let glyph = &select_instance(data, "Example Bold")
            .unwrap()
            .font_info
            .font
            .glyphs["a"];
        assert!(glyph.bracket_layers.is_empty());
        assert_eq!(glyph.layers.len(), 1);
        assert_eq!(glyph.layers[0].width, 600.0);
    }

    // Alternate layers apply at the instance's own location, also on an axis
    // the masters don't vary along: Glyphs 3.5 exports Regular (width 100,
    // masters at 5) with the alternate for width 50 and up.
    #[test]
    fn bag_of_statics_alternate_layers_apply_at_the_instance_location() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; }, { name = Width; tag = wdth; });
fontMaster = ({ id = m01; axesValues = (400, 5); }, { id = m02; axesValues = (700, 5); });
glyphs = ({ glyphname = a; layers = (
{ layerId = m01; width = 500; },
{ layerId = m02; width = 600; },
{ associatedMasterId = m01; attr = { axisRules = ({}, { min = 50; }); }; layerId = alt01; width = 777; }
); });
unitsPerEm = 1000;
instances = ({ name = Regular; axesValues = (400, 100); }, { name = Bold; axesValues = (700, 5); });
}"#;
        let glyph = &select_instance(data, "Example Regular")
            .unwrap()
            .font_info
            .font
            .glyphs["a"];
        assert_eq!(glyph.layers[0].width, 777.0);
    }

    #[test]
    fn bag_of_statics_drops_virtual_masters() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; }, { name = Optical; tag = opsz; });
customParameters = ({ name = "Virtual Master"; value = ({ Axis = Weight; Location = 400; }, { Axis = Optical; Location = 72; }); });
fontMaster = ({ id = m01; axesValues = (400, 12); }, { id = m02; axesValues = (700, 12); });
unitsPerEm = 1000;
instances = ({ name = Regular; axesValues = (400, 12); }, { name = Display; axesValues = (400, 72); });
}"#;
        let font_info = select_instance(data, "Example Regular").unwrap().font_info;
        assert!(font_info.font.virtual_masters.is_empty());
        assert!(font_info.axes.iter().all(|axis| axis.is_point()));
        // the virtual master makes Optical vary, so it must match exactly
        assert!(select_instance(data, "Example Display").is_err());
    }

    // An instance on the only master needs no interpolation, even when a
    // virtual master's location has no axis mapping (DM Serif Display Italic).
    #[test]
    fn instance_on_master_ignores_unmapped_virtual_master() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; });
customParameters = (
{ name = "Axis Mappings"; value = { wght = { 400 = 723; }; }; },
{ name = "Virtual Master"; value = ({ Axis = Weight; Location = 150; }); }
);
fontMaster = ({ id = m01; axesValues = (723); });
unitsPerEm = 1000;
instances = ({ name = Regular; axesValues = (723); });
}"#;
        let font_info = select_instance(data, "Example Regular").unwrap().font_info;
        assert!(font_info.font.virtual_masters.is_empty());
        assert!(font_info.axes.iter().all(|axis| axis.is_point()));
    }

    #[test]
    fn bag_of_statics_keeps_linked_metrics() {
        // "Link Metrics With Master" takes the widths and kerning from another
        // master, which must survive even though that master is dropped.
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; });
fontMaster = (
{ id = m01; name = Regular; axesValues = (400); },
{ id = m02; name = Bold; axesValues = (700); customParameters = ({ name = "Link Metrics With Master"; value = m01; }); }
);
glyphs = ({ glyphname = a; layers = ({ layerId = m01; width = 500; }, { layerId = m02; width = 600; }); });
kerningLTR = { m01 = { a = { a = -10; }; }; };
unitsPerEm = 1000;
instances = ({ name = Regular; axesValues = (400); }, { name = Bold; axesValues = (700); });
}"#;
        let source = select_instance(data, "Example Bold").unwrap();
        let font = &source.font_info.font;
        assert_eq!(
            font.kerning_ltr
                .get(font.kerning_source_id("m02"))
                .and_then(|kerns| kerns.get(&("a".into(), "a".into()))),
            Some(&OrderedFloat(-10.0))
        );
        let context = build_glyphs_from(source);
        let glyph = context.get_glyph("a");
        let widths: Vec<_> = glyph.sources().values().map(|i| i.width).collect();
        assert_eq!(widths, [500.0]);
    }

    #[test]
    fn bag_of_statics_glyph_without_a_layer_for_the_master_is_an_error() {
        let data = r#"{
.formatVersion = 3;
familyName = Example;
axes = ({ name = Weight; tag = wght; });
fontMaster = ({ id = m01; name = Regular; axesValues = (400); }, { id = m02; name = Bold; axesValues = (700); });
glyphs = (
{ glyphname = a; layers = ({ layerId = m01; width = 500; }, { layerId = m02; width = 600; }); },
{ glyphname = b; layers = ({ layerId = m01; width = 520; }); }
);
unitsPerEm = 1000;
instances = ({ name = Regular; axesValues = (400); }, { name = Bold; axesValues = (700); });
}"#;
        assert!(select_instance(data, "Example Regular").is_ok());
        let message = select_instance(data, "Example Bold")
            .expect_err("'b' has nothing to build Bold from")
            .to_string();
        for expected in ["Example Bold", "\"Bold\"", "'b'"] {
            assert!(message.contains(expected), "{expected}: {message}");
        }
        assert!(!message.contains("'a'"), "{message}");
    }

    #[test]
    fn reads_feature_writers_from_font_user_data() {
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();
        // NotoMusic-shaped config: curs+kern appended, mark skipped, no Gdef writer.
        let source = GlyphsIrSource::new_from_memory(
            r#"{
.formatVersion = 3;
fontMaster = (
{
id = "m01";
}
);
unitsPerEm = 1000;
userData = {
com.github.googlei18n.ufo2ft.featureWriters = (
{
class = CursFeatureWriter;
options = {
mode = append;
};
},
{
class = KernFeatureWriter;
options = {
mode = append;
};
},
{
class = MarkFeatureWriter;
options = {
mode = skip;
};
}
);
};
}"#,
            None,
        )
        .unwrap();
        let context = Context::new_root(Flags::default());
        let static_metadata = context.create_static_metadata(&source);
        assert_eq!(
            static_metadata.misc.feature_generation,
            Some(vec![
                FeatureWriterSpec {
                    writer: KnownFeatureWriter::Curs,
                    mode: FeatureWriterMode::Append,
                    features: None,
                },
                FeatureWriterSpec {
                    writer: KnownFeatureWriter::Kern,
                    mode: FeatureWriterMode::Append,
                    features: None,
                },
                FeatureWriterSpec {
                    writer: KnownFeatureWriter::Mark,
                    mode: FeatureWriterMode::Skip,
                    features: None,
                },
            ])
        );
    }

    fn stat_labels_from_glyphs_source(glyphs_file: &Path) -> Vec<fontir::ir::StatAxis> {
        let source = GlyphsIrSource::new(glyphs_file, None, &[]).unwrap();
        let context = Context::new_root(Flags::default());
        let task_context = context.copy_for_work(
            Access::None,
            AccessBuilder::new()
                .variant(WorkId::StaticMetadata)
                .variant(WorkId::PreliminaryGlyphOrder)
                .variant(WorkId::PreliminaryGdefCategories)
                .build(),
        );
        source
            .create_static_metadata_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
        context.static_metadata.get().misc.stat_axes.clone()
    }

    #[test]
    fn static_metadata_installs_glyphs_stat_labels() {
        let stat = stat_labels_from_glyphs_source(&glyphs3_dir().join("StatLabels.glyphs"));
        // Black lies outside the variable font's user region and gets no label
        assert_labels(
            &stat,
            "wght",
            &[
                ("Regular", 400.0, true, Some(700.0)),
                ("Bold", 700.0, false, None),
            ],
        );
    }

    #[test]
    fn glyphs_stat_labels_sit_at_the_mapped_user_locations() {
        // Axis Mappings puts the masters at user 300 and 800; the instances'
        // weightClass values (400, 500, 700) do not match and must be ignored
        let stat = stat_labels_from_glyphs_source(&glyphs3_dir().join("StatAxisMappings.glyphs"));
        assert_labels(
            &stat,
            "wght",
            &[
                ("Regular", 300.0, true, Some(800.0)),
                ("Medium", 550.0, false, None),
                ("Bold", 800.0, false, None),
            ],
        );
    }

    fn feature_writers_error_from_glyphs_source(source: &str) -> Error {
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();
        let source = GlyphsIrSource::new_from_memory(source, None).unwrap();
        let context = Context::new_root(Flags::default());
        context.try_create_static_metadata(&source).unwrap_err()
    }

    #[test]
    fn unsupported_feature_writer_option_is_error() {
        // glyphs stores the bool as an integer; ignoreMarks=false is honoured by
        // ufo2ft but fontc can't match it, so it must be a hard error not a drop.
        let error = feature_writers_error_from_glyphs_source(
            r#"{
.formatVersion = 3;
fontMaster = ( { id = "m01"; } );
unitsPerEm = 1000;
userData = {
com.github.googlei18n.ufo2ft.featureWriters = (
{
class = KernFeatureWriter;
options = {
ignoreMarks = 0;
};
}
);
};
}"#,
        );
        assert!(matches!(error, Error::UnsupportedFeatureWriters(_)));
    }

    fn feature_writers_from_glyphs_source(source: &str) -> Option<Vec<FeatureWriterSpec>> {
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();
        let source = GlyphsIrSource::new_from_memory(source, None).unwrap();
        let context = Context::new_root(Flags::default());
        context
            .create_static_metadata(&source)
            .misc
            .feature_generation
            .clone()
    }

    #[test]
    fn absent_feature_writers_key_is_none_from_user_data() {
        let writers = feature_writers_from_glyphs_source(
            r#"{
.formatVersion = 3;
fontMaster = ( { id = "m01"; } );
unitsPerEm = 1000;
}"#,
        );
        assert_eq!(writers, None);
    }

    /// Glyphs.app treats a "*origin" anchor as a layer-wide coordinate shift:
    /// everything else on that layer (contours, components, other anchors) is
    /// drawn as if "*origin" were at (0, 0), then translated back by -origin.
    ///
    /// The "a" glyph in this fixture has different "*origin" positions on its
    /// two masters, so this also guards that the shift is applied per-source
    /// rather than e.g. only at the default location.
    #[test]
    fn origin_anchor_shifts_glyph_geometry_and_anchors() {
        let (source, context) =
            build_global_metrics(glyphs3_dir().join("PropagateAnchorsTest.glyphs"));
        build_glyphs(&source, &context).unwrap();

        let glyph = context.get_glyph("a");
        let static_metadata = context.static_metadata.get();
        let default_loc = static_metadata.default_location();

        let sources = glyph.sources();
        assert_eq!(sources.len(), 2, "glyph 'a' should have exactly 2 masters");

        // default master: *origin = (-20, 0); unshifted contour bounds were 47..448
        let default_instance = sources.get(default_loc).unwrap();
        let default_contour = default_instance.contours.first().unwrap();
        assert_eq!(
            default_contour.bounding_box(),
            Rect::new(67.0, 0.0, 468.0, 517.0),
            "contour should be shifted by -(-20, 0) = (20, 0), matching Glyphs.app's native export"
        );
        assert_eq!(
            default_instance.width, 500.0,
            "advance width must not be affected by the origin shift"
        );

        // the other master: *origin = (-10, 0); unshifted contour bounds were 47..508
        let (other_loc, other_instance) = sources
            .iter()
            .find(|(loc, _)| *loc != default_loc)
            .expect("should have a non-default source");
        let other_contour = other_instance.contours.first().unwrap();
        assert_eq!(
            other_contour.bounding_box(),
            Rect::new(57.0, 0.0, 518.0, 517.0),
            "the other master has a different origin (-10, 0) and must be shifted independently"
        );

        let anchors = context.anchors.get(&WorkId::Anchor("a".into()));
        assert!(
            anchors.anchors.iter().all(|a| a.original_name != "*origin"),
            "the *origin pseudo-anchor must never surface as a real anchor"
        );

        let anchor_pos = |name: &str| {
            anchors
                .anchors
                .iter()
                .find(|a| a.original_name == name)
                .unwrap_or_else(|| panic!("no anchor named '{name}'"))
        };

        // one anchor is enough; they all take the same code path
        let top = anchor_pos("top");
        assert_eq!(top.default_pos(), Some((266.0, 548.0).into()));
        assert_eq!(
            *top.positions.get(other_loc).unwrap(),
            (287.0, 559.0).into()
        );
    }

    /// The component transform shift must be `shift * component.transform`
    /// (apply the component's own transform first, then the layer shift) --
    /// getting this backwards is invisible for pure-translation transforms, so
    /// this uses a transform with non-uniform scale to catch the reversed
    /// composition.
    #[test]
    fn origin_anchor_shifts_component_transform_with_correct_multiplication_order() {
        let source = GlyphsIrSource::new_from_memory(
            r#"{
.appVersion = "3227";
.formatVersion = 3;
fontMaster = (
{
id = "m01";
}
);
glyphs = (
{
glyphname = base;
layers = (
{
layerId = "m01";
shapes = (
{
closed = 1;
nodes = (
(0,0,l),
(0,10,l),
(10,10,l),
(10,0,l)
);
}
);
width = 10;
}
);
},
{
glyphname = composite;
layers = (
{
layerId = "m01";
anchors = (
{
name = "*origin";
pos = (-20,10);
},
{
name = top;
pos = (30,40);
}
);
shapes = (
{
closed = 1;
nodes = (
(0,0,l),
(0,10,l),
(10,10,l),
(10,0,l)
);
},
{
ref = base;
pos = (100,50);
scale = (2,3);
}
);
width = 200;
}
);
}
);
unitsPerEm = 1000;
}"#,
            None,
        )
        .unwrap();

        let context = Context::new_root(Flags::default());

        let static_metadata = context.create_static_metadata(&source);

        let task_context = context.copy_for_work(
            Access::Variant(WorkId::StaticMetadata),
            Access::Variant(WorkId::GlobalMetrics),
        );
        source
            .create_global_metric_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();

        build_glyphs(&source, &context).unwrap();

        let glyph = context.get_glyph("composite");
        let default_loc = static_metadata.default_location();
        let instance = glyph.sources().get(default_loc).unwrap();

        let shift = Affine::translate((20.0, -10.0)); // -(-20, 10)
        let base_transform = Affine::new([2.0, 0.0, 0.0, 3.0, 100.0, 50.0]);
        let expected = shift * base_transform;
        let component = instance.components.first().unwrap();
        assert_eq!(
            component.affine(),
            expected,
            "component transform must be shift * transform (left-multiply), not the reverse"
        );
    }

    #[test]
    fn head_flags_ignores_out_of_range_bit_indices() {
        let data = r#"{
.appVersion = "3260";
.formatVersion = 3;
customParameters = (
{
name = openTypeHeadFlags;
value = (-1, 0, 1, 16, 64);
}
);
familyName = Example;
fontMaster = ({ id = m01; name = Regular; });
instances = (
{
name = Regular;
customParameters = (
{
name = openTypeHeadFlags;
value = (-5, 3, 16, 100);
}
);
},
{
name = Bold;
customParameters = (
{
name = openTypeHeadFlags;
value = (-1, 16, 32);
}
);
}
);
unitsPerEm = 1000;
}"#;

        // Variable / font-level path (no static export override)
        let source = GlyphsIrSource::new_from_memory(data, None).unwrap();
        let context = Context::new_root(Flags::default());
        let meta = context.create_static_metadata(&source);
        assert_eq!(
            meta.misc.head_flags,
            head::Flags::BASELINE_AT_Y_0 | head::Flags::LSB_AT_X_0
        );

        // Static export override path with mixed valid and out-of-range indices
        let source = GlyphsIrSource::new_from_memory(data, Some("Example Regular")).unwrap();
        let context = Context::new_root(Flags::default());
        let meta = context.create_static_metadata(&source);
        assert_eq!(meta.misc.head_flags, head::Flags::FORCE_INTEGER_PPEM);

        // Static export override path with only out-of-range indices
        let source = GlyphsIrSource::new_from_memory(data, Some("Example Bold")).unwrap();
        let context = Context::new_root(Flags::default());
        let meta = context.create_static_metadata(&source);
        assert_eq!(meta.misc.head_flags, head::Flags::empty());

        // Extreme i64 bounds never panic or wrap
        assert_eq!(
            head_flags_from_bit_indices(&[i64::MIN, -1, 0, 16, 64, i64::MAX]),
            head::Flags::BASELINE_AT_Y_0
        );
    }
}

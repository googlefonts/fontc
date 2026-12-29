//! Global font metadata

use std::{
    collections::{BTreeMap, BTreeSet, HashMap, HashSet},
    fmt::Debug,
};

use chrono::{DateTime, Utc};
use ordered_float::OrderedFloat;
use serde::{Deserialize, Serialize};
use smol_str::SmolStr;
use write_fonts::{
    tables::{gasp::GaspRange, gdef::GlyphClassDef, head, os2::SelectionFlags},
    types::{NameId, Tag},
};

use fontdrasil::{
    coords::{DesignCoord, NormalizedCoord, NormalizedLocation, UserLocation},
    types::{Axes, Axis, GlyphName},
    variations::{VariationModel, VariationModelError},
};

use super::feature_writers::FeatureWriterSpec;
use crate::error::Error;
/// Glyph names mapped to postscript names
pub type PostscriptNames = HashMap<GlyphName, GlyphName>;

/// Global font info that cannot vary across the design space.
///
/// For example, upem, axis definitions, etc, as distinct from
/// metadata that varies across design space such as ascender/descender.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct StaticMetadata {
    /// See <https://learn.microsoft.com/en-us/typography/opentype/spec/head>.
    pub units_per_em: u16,

    /// Every axis used by the font being compiled, including point axes.
    ///
    /// This is relatively rarely what you want.
    pub all_source_axes: Axes,

    /// Every variable (non-point) axis used by the font being compiled.
    ///
    /// If empty this is a static font.
    pub axes: Axes,

    /// The avar version 2 axis mappings.
    pub axis_mappings: Vec<AxisMapping>,

    /// The glyph-local axes.
    pub glyph_axes: BTreeMap<GlyphName, Axes>,

    /// Named locations in variation space
    pub named_instances: Vec<NamedInstance>,

    /// A model of how variation space is split into regions that have deltas.
    ///
    /// This copy includes all locations used in the entire font. That is, every
    /// location any glyph has an instance. Use of a location not in the global model
    /// is an error. This model enforces the no delta at the default location constraint
    /// used in things like gvar.
    pub variation_model: VariationModel,
    /// Glyphsapp only; named numbers defined per-master
    pub number_values: HashMap<NormalizedLocation, BTreeMap<SmolStr, OrderedFloat<f64>>>,
    default_location: NormalizedLocation,

    /// See <https://learn.microsoft.com/en-us/typography/opentype/spec/name>.
    pub names: HashMap<NameKey, String>,

    /// See <https://learn.microsoft.com/en-us/typography/opentype/spec/post> and
    /// <https://github.com/adobe-type-tools/agl-specification>
    pub postscript_names: Option<PostscriptNames>,

    /// Italic angle in counter-clockwise degrees from the vertical. Zero for
    /// upright fonts, negative for right-leaning fonts.
    /// See <https://learn.microsoft.com/en-us/typography/opentype/spec/post>.
    pub italic_angle: OrderedFloat<f64>,

    /// Records whether this font contains sufficient non-default vertical data
    /// to warrant building a vhea and vmtx table. (The criteria for Glyphs and
    /// UFO sources is different.)
    pub build_vertical: bool,

    /// Miscellaneous font-wide data that didn't seem worthy of top billing
    pub misc: MiscMetadata,

    /// Feature variation rules
    pub variations: Option<VariableFeature>,

    /// Per-glyph metadata used to evaluate Glyphs.app `$[...]` FEA predicates.
    #[serde(default)]
    pub glyph_predicate_info: BTreeMap<GlyphName, GlyphPredicateMetadata>,
}

/// Per-glyph metadata carried for Glyphs.app `$[...]` FEA predicate evaluation.
#[derive(Serialize, Deserialize, Debug, Default, Clone, PartialEq, Eq)]
pub struct GlyphPredicateMetadata {
    pub category: Option<SmolStr>,
    pub sub_category: Option<SmolStr>,
    pub case: Option<SmolStr>,
    /// The first codepoint, where the source knows it up front.
    ///
    /// If `None`, the codepoints of the glyph itself are used.
    pub unicode: Option<u32>,
}

/// IR for a named position in variation space
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct NamedInstance {
    pub name: String,
    pub postscript_name: Option<String>,
    pub location: UserLocation,
}

/// See <https://learn.microsoft.com/en-us/typography/opentype/spec/name>
#[derive(Serialize, Deserialize, Debug, Copy, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct NameKey {
    pub name_id: NameId,
    pub platform_id: u16,
    pub encoding_id: u16,
    pub lang_id: u16,
}

impl NameKey {
    /// A Windows-platform key for a name localized to `lang_id`.
    ///
    /// Always Unicode BMP (encoding 1), whatever the value contains. Windows name
    /// strings are UTF-16BE, so supplementary-plane characters fit as surrogate
    /// pairs, and the spec ties name encoding IDs to the cmap's, which is (3, 1)
    /// for the format 4 subtable fontc always writes. Lookups that hardcode a key
    /// only find (3, 1). glyphsLib, Glyphs.app and ufo2ft (since
    /// googlefonts/ufo2ft#1012) all write names this way.
    /// <https://learn.microsoft.com/en-us/typography/opentype/spec/name#windows-encoding-ids>
    pub fn new_with_lang(name_id: NameId, lang_id: u16) -> NameKey {
        NameKey {
            platform_id: 3, // Windows
            encoding_id: 1, // Unicode BMP
            lang_id,
            name_id,
        }
    }

    /// The key of an English name, the one every name fontc derives uses:
    /// Windows platform, Unicode BMP encoding, US English.
    ///
    /// The spec offers a Unicode platform but fontmake uses Windows because that's more widely supported.
    /// Match that. <https://github.com/googlefonts/ufo2ft/blob/fca66fe3ea1ea88ffb36f8264b21ce042d3afd05/Lib/ufo2ft/outlineCompiler.py#L430-L432>.
    pub fn new(name_id: NameId) -> NameKey {
        // https://learn.microsoft.com/en-us/typography/opentype/spec/name#windows-language-ids
        Self::new_with_lang(name_id, 0x409) // English, United States.
    }
}

/// GDEF categories derived from source before anchor propagation.
#[derive(Serialize, Deserialize, Default, Debug, Clone, PartialEq, Eq)]
pub struct PreliminaryGdefCategories {
    /// A map of glyphs to categories from source.
    pub categories: BTreeMap<GlyphName, GlyphClassDef>,
    /// Controls whether final GDEF categories should be inferred from the presence
    /// of anchors (similarly to how glyphsLib does) or used as-is as defined in
    /// the source (as standard in DS+UFO workflows).
    pub infer_from_anchors: bool,
    /// All glyphs whose source category is Mark (any subCategory)
    ///
    /// Used during anchor propagation. Glyphs.app skips component anchor
    /// propagation for any Mark-category glyph that already has anchors,
    /// regardless of subCategory. This differs from `categories` which only
    /// contains GDEF Mark (Nonspacing/SpacingCombining); glyphs like "tilde"
    /// (Mark, Spacing) are not GDEF marks but still need to opt out of
    /// component propagation.
    #[serde(default)]
    pub mark_category_glyphs: BTreeSet<GlyphName>,
    /// Glyphs that never get a GDEF class, even if `categories` or anchors
    /// would assign one; e.g. the glyphs split from Glyphs.app color layers,
    /// which glyphsLib only creates after it has computed categories.
    #[serde(default)]
    pub excluded: BTreeSet<GlyphName>,
}

/// Final GDEF categories after anchor propagation has been applied.
#[derive(Serialize, Deserialize, Default, Debug, Clone, PartialEq, Eq)]
pub struct GdefCategories {
    /// A map of glyphs to categories.
    pub categories: BTreeMap<GlyphName, GlyphClassDef>,
}

/// A STAT axis value label.
///
/// The values are in user coordinates.
///
/// <https://learn.microsoft.com/en-us/typography/opentype/spec/stat#axis-value-tables>
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct AxisValueLabel {
    pub name: String,
    pub value: OrderedFloat<f64>,
    pub min_value: Option<OrderedFloat<f64>>,
    pub max_value: Option<OrderedFloat<f64>>,
    pub linked_value: Option<OrderedFloat<f64>>,
    pub elidable: bool,
    pub older_sibling: bool,
}

/// A STAT design axis and its axis value labels.
///
/// This mirrors a designspace v5 axis with its `<labels>`, as fontTools'
/// `getStatAxes` turns them into STAT axis records: every source axis gets
/// a record, fvar axis or not, in source order. Explicit `axisOrdering`,
/// localized label names and format 4 location labels are not modelled yet.
///
/// <https://learn.microsoft.com/en-us/typography/opentype/spec/stat#axis-records>
/// <https://fonttools.readthedocs.io/en/latest/designspaceLib/xml.html#labels-element-axis>
/// <https://github.com/fonttools/fonttools/blob/7af8bf5cbf/Lib/fontTools/varLib/stat.py#L52-L84>
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct StatAxis {
    pub tag: Tag,
    pub name: String,
    pub labels: Vec<AxisValueLabel>,
}

impl StatAxis {
    /// A STAT design axis for an fvar axis, with no labels.
    pub fn from_axis(axis: &Axis) -> Self {
        StatAxis {
            tag: axis.tag,
            name: axis.ui_label_name().to_string(),
            labels: Vec::new(),
        }
    }
}

/// An avar version 2 axis mapping.
///
/// <https://github.com/harfbuzz/boring-expansion-spec/blob/main/avar2.md#processing>
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct AxisMapping {
    pub input: NormalizedLocation,
    pub output: NormalizedLocation,
}

/// Metadata primarily feeding the OS/2 table.
///
/// <https://learn.microsoft.com/en-us/typography/opentype/spec/os2>
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct MiscMetadata {
    /// See <https://learn.microsoft.com/en-us/typography/opentype/spec/os2#fstype>
    pub fs_type: Option<u16>,

    /// If set, the value the source file specifically stated. Otherwise compiler can choose.
    ///
    /// See <https://learn.microsoft.com/en-us/typography/opentype/spec/post#header>
    pub is_fixed_pitch: Option<bool>,

    /// See <https://learn.microsoft.com/en-us/typography/opentype/spec/os2#fsselection>
    pub selection_flags: SelectionFlags,

    /// See <https://learn.microsoft.com/en-us/typography/opentype/spec/os2#achvendid>
    pub vendor_id: Tag,

    /// UFO appears to allow negative major versions.
    ///
    /// See <https://unifiedfontobject.org/versions/ufo3/fontinfo.plist/#generic-identification-information>
    pub version_major: i32,
    pub version_minor: u32,

    pub head_flags: head::Flags,
    pub lowest_rec_ppm: u16,

    pub created: Option<DateTime<Utc>>,

    // <https://learn.microsoft.com/en-us/typography/opentype/spec/os2#sfamilyclass>
    pub family_class: Option<i16>,

    pub panose: Option<Panose>,

    // Allows source to explicitly control bits. <https://github.com/googlefonts/fontc/issues/1027>
    pub unicode_range_bits: Option<HashSet<u32>>,

    // Allows source to explicitly control bits. <https://github.com/googlefonts/fontc/issues/1027>
    pub codepage_range_bits: Option<HashSet<u32>>,
    pub meta_table: Option<MetaTableValues>,

    /// <https://learn.microsoft.com/en-us/typography/opentype/spec/os2#usweightclass>
    ///
    /// If empty and there is a weight axis OS/2 will use the weight default
    pub us_weight_class: Option<u16>,
    /// <https://learn.microsoft.com/en-us/typography/opentype/spec/os2#uswidthclass>
    ///
    /// If empty and there is a width axis OS/2 will use the width default
    pub us_width_class: Option<u16>,

    // <https://learn.microsoft.com/en-us/typography/opentype/spec/gasp>
    pub gasp: Vec<GaspRange>,

    /// The `com.github.googlei18n.ufo2ft.featureWriters` config.
    ///
    /// `None` means the key was absent (use the built-in defaults); `Some` fully
    /// replaces the defaults (an empty list disables all automatic features).
    pub feature_generation: Option<Vec<FeatureWriterSpec>>,

    /// STAT design axes, in order, with their axis value labels.
    ///
    /// [`StaticMetadata::new`] seeds this with the fvar axes and no labels;
    /// [`StaticMetadata::set_stat`] replaces the whole list, which is how a
    /// frontend emits axes that have no fvar counterpart, such as point axes
    /// pruned from fvar or the STAT-only `ital` axis glyphsLib synthesizes.
    pub stat_axes: Vec<StatAxis>,

    /// STAT elided fallback name.
    pub elided_fallback_name: Option<String>,

    /// Unicode Variation Sequences: variation selector => base codepoint => glyph name.
    ///
    /// The shape of <https://unifiedfontobject.org/versions/ufo3/lib.plist/#publicunicodevariationsequences>.
    pub unicode_variation_sequences: BTreeMap<u32, BTreeMap<u32, GlyphName>>,

    /// The `decomposeComponents` ufo2ft filter, if the source lists it.
    pub decompose_components: Option<FilterScope>,

    /// The font's requested file name for this output, if any.
    pub requested_filename: Option<String>,
}

/// The glyphs a ufo2ft filter applies to: all of them, or an `include` or
/// `exclude` list of glyph names.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub enum FilterScope {
    All,
    Include(BTreeSet<GlyphName>),
    Exclude(BTreeSet<GlyphName>),
}

impl FilterScope {
    /// Build from a filter entry's `include` and `exclude` values.
    ///
    /// ufo2ft rejects an entry that has both, and treats each as a list of glyph
    /// names; `names` converts the source's list type, returning `None` for
    /// anything else. `None` means the entry is malformed and should be ignored.
    pub fn from_lists<T>(
        include: Option<&T>,
        exclude: Option<&T>,
        names: impl Fn(&T) -> Option<BTreeSet<GlyphName>>,
    ) -> Option<FilterScope> {
        match (include, exclude) {
            (None, None) => Some(FilterScope::All),
            (Some(include), None) => names(include).map(FilterScope::Include),
            (None, Some(exclude)) => names(exclude).map(FilterScope::Exclude),
            (Some(_), Some(_)) => None,
        }
    }

    pub fn contains(&self, glyph_name: &GlyphName) -> bool {
        match self {
            FilterScope::All => true,
            FilterScope::Include(names) => names.contains(glyph_name),
            FilterScope::Exclude(names) => !names.contains(glyph_name),
        }
    }
}

/// Records that will go in the '[meta]' table.
///
/// This can be used to specify explicit languages a font is designed for,
/// as well as languages it is capable of supporting.
///
/// See [design and supported languages][dlng slng].
///
/// [meta]: https://learn.microsoft.com/en-us/typography/opentype/spec/meta
/// [dlng slng]: https://learn.microsoft.com/en-us/typography/opentype/spec/meta#dlng-and-slng-design-and-supported-languages
#[derive(Serialize, Deserialize, Default, Debug, Clone, PartialEq, Eq)]
pub struct MetaTableValues {
    /// ScriptLangTags for the design languages
    pub dlng: Vec<SmolStr>,
    /// ScriptLangTags for the supported languages
    pub slng: Vec<SmolStr>,
}

/// PANOSE bytes
///
/// <https://learn.microsoft.com/en-us/typography/opentype/spec/os2#panose>
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct Panose {
    pub family_type: u8,
    pub serif_style: u8,
    pub weight: u8,
    pub proportion: u8,
    pub contrast: u8,
    pub stroke_variation: u8,
    pub arm_style: u8,
    pub letterform: u8,
    pub midline: u8,
    pub x_height: u8,
}

/// A series of substitution rules to be applied to layout features
/// at specific points in design space.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct VariableFeature {
    /// The features that for which these rules should apply, as part of a
    /// [`FeatureVariations`] table.
    ///
    /// [`FeatureVariations`]: write_fonts::tables::layout::FeatureVariations
    pub features: Vec<Tag>,
    pub rules: Vec<Rule>,
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct Rule {
    /// sets of conditions that trigger this rule.
    ///
    /// Only one of these needs to be true for the substitutions to be applied.
    pub conditions: Vec<ConditionSet>,
    /// Substitutions to be applied if a condition matches.
    pub substitutions: Vec<Substitution>,
}

/// A glyph substitution
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct Substitution {
    /// The glyph to be substituted
    pub replace: GlyphName,
    /// The substitute glyph
    pub with: GlyphName,
}

/// A series of [`Condition`]s.
///
/// All conditions in the set must be true for it to to be applied.
///
/// This type can be constructed with `collect()` from an iterator of `Condition`.
/// The inner conditions are always sorted.
#[derive(Serialize, Deserialize, Debug, Clone, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub struct ConditionSet(Vec<Condition>);

/// A range on an axis.
///
/// One of `min` or `max` must be set.
#[derive(Serialize, Deserialize, Debug, Clone, Copy, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub struct Condition {
    pub axis: Tag,
    /// The minimum position for this condition, in design space coordinates.
    pub min: Option<DesignCoord>,
    /// The maximum position for this condition, in design space coordinates.
    pub max: Option<DesignCoord>,
}

impl Condition {
    pub fn new(axis: Tag, min: Option<DesignCoord>, max: Option<DesignCoord>) -> Self {
        Self { axis, min, max }
    }
}

impl Rule {
    /// `condition_sets` is a slice of slices of (axis, (min, max))
    #[doc(hidden)]
    pub fn for_test(condition_sets: &[&[(&str, (f64, f64))]], subs: &[(&str, &str)]) -> Rule {
        Rule {
            conditions: condition_sets
                .iter()
                .map(|cond_set| {
                    cond_set
                        .iter()
                        .map(|(tag, (min, max))| Condition {
                            axis: std::str::FromStr::from_str(tag).unwrap(),
                            min: Some(DesignCoord::new(*min)),
                            max: Some(DesignCoord::new(*max)),
                        })
                        .collect()
                })
                .collect(),
            substitutions: subs
                .iter()
                .map(|(a, b)| Substitution {
                    replace: GlyphName::new(a),
                    with: GlyphName::new(b),
                })
                .collect(),
        }
    }
}

impl FromIterator<Condition> for ConditionSet {
    fn from_iter<T: IntoIterator<Item = Condition>>(iter: T) -> Self {
        let mut inner: Vec<_> = iter.into_iter().collect();
        inner.sort();
        Self(inner)
    }
}

impl<'a> IntoIterator for &'a ConditionSet {
    type Item = &'a Condition;

    type IntoIter = std::slice::Iter<'a, Condition>;

    fn into_iter(self) -> Self::IntoIter {
        self.0.as_slice().iter()
    }
}

impl std::ops::Deref for ConditionSet {
    type Target = [Condition];
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl StaticMetadata {
    const DEFAULT_VENDOR_ID_TAG: Tag = Tag::new(b"    ");
    // TODO: we could consider a builder or something for this?
    #[allow(clippy::too_many_arguments)]
    pub fn new(
        units_per_em: u16,
        names: HashMap<NameKey, String>,
        axes: Vec<Axis>,
        mut named_instances: Vec<NamedInstance>,
        global_locations: HashSet<NormalizedLocation>,
        postscript_names: Option<PostscriptNames>,
        italic_angle: f64,
        glyphsapp_number_values: Option<
            HashMap<NormalizedLocation, BTreeMap<SmolStr, OrderedFloat<f64>>>,
        >,
        build_vertical: bool,
    ) -> Result<StaticMetadata, VariationModelError> {
        // Point axes are less exciting than ranged ones
        let variable_axes: Axes = axes.iter().filter(|a| !a.is_point()).cloned().collect();

        // Named instances of static fonts are unhelpful <https://github.com/googlefonts/fontc/issues/1008>
        if !variable_axes.is_empty() {
            for instance in &mut named_instances {
                instance.location = instance.location.subset_axes(&variable_axes);
            }
        } else {
            named_instances.clear();
        };

        // Claim names for axes and named instances
        let mut name_id_gen = 255;
        // Spec-reserved names (<= 255) are not allowed in the set of unique reusable strings,
        // with the exception of the default instance's subfamily name which can reuse the
        // existing nameID 2 or 17:
        // https://github.com/googlefonts/fontc/issues/1502
        let mut reusable_names: HashMap<String, NameKey> = names
            .iter()
            .filter(|&(k, _)| k.name_id > 255.into())
            .map(|(k, v)| (v.clone(), *k))
            .collect();

        let default_instance_location: UserLocation =
            variable_axes.iter().map(|a| (a.tag, a.default)).collect();

        let mut register_if_new = |name: &str| {
            reusable_names.entry(name.to_owned()).or_insert_with(|| {
                name_id_gen += 1;
                NameKey::new(name_id_gen.into())
            });
        };

        for axes in variable_axes.iter() {
            register_if_new(axes.ui_label_name());
        }

        for ni in named_instances.iter() {
            let instance_name = ni.name.as_str();
            if ni.location == default_instance_location
                && names
                    .iter()
                    .find_map(|(key, string)| (*string == instance_name).then_some(key.name_id))
                    .is_some_and(|name_id| {
                        name_id == NameId::SUBFAMILY_NAME
                            || name_id == NameId::TYPOGRAPHIC_SUBFAMILY_NAME
                    })
            {
                log::debug!(
                    "Reuse existing subfamily name '{instance_name}' for default instance at {default_instance_location:?}",
                );
            } else {
                register_if_new(instance_name);
            }

            if let Some(ps_name) = ni.postscript_name.as_deref() {
                register_if_new(ps_name);
            }
        }

        let mut names = names;
        names.extend(
            reusable_names
                .into_iter()
                .map(|(string, key)| (key, string)),
        );

        let stat_axes = variable_axes.iter().map(StatAxis::from_axis).collect();
        let variation_model = VariationModel::new(global_locations, variable_axes.axis_order());

        let default_location = axes
            .iter()
            .map(|a| (a.tag, NormalizedCoord::new(0.0)))
            .collect();

        Ok(StaticMetadata {
            units_per_em,
            names,
            all_source_axes: Axes::new(axes),
            axes: variable_axes,
            axis_mappings: Default::default(),
            glyph_axes: Default::default(),
            named_instances,
            variation_model,
            default_location,
            postscript_names,
            italic_angle: italic_angle.into(),
            number_values: glyphsapp_number_values.unwrap_or_default(),
            build_vertical,
            misc: MiscMetadata {
                fs_type: None, // default is, sigh, inconsistent across source formats
                is_fixed_pitch: None,
                selection_flags: Default::default(),
                vendor_id: Self::DEFAULT_VENDOR_ID_TAG,
                // https://github.com/googlefonts/ufo2ft/blob/0d2688cd847d003b41104534d16973f72ef26c40/Lib/ufo2ft/fontInfoData.py#L353-L354
                version_major: 0,
                version_minor: 0,
                // <https://github.com/googlefonts/ufo2ft/blob/0d2688cd847d003b41104534d16973f72ef26c40/Lib/ufo2ft/fontInfoData.py#L364>
                lowest_rec_ppm: 6,
                // <https://github.com/googlefonts/ufo2ft/blob/0d2688cd847/Lib/ufo2ft/fontInfoData.py#L365>
                head_flags: head::Flags::LSB_AT_X_0 | head::Flags::BASELINE_AT_Y_0,
                created: None,
                family_class: None,
                panose: None,
                unicode_range_bits: None,
                codepage_range_bits: None,
                meta_table: None,
                us_weight_class: None,
                us_width_class: None,
                gasp: Vec::new(),
                feature_generation: None,
                stat_axes,
                elided_fallback_name: None,
                unicode_variation_sequences: Default::default(),
                decompose_components: None,
                requested_filename: None,
            },
            variations: None,
            glyph_predicate_info: BTreeMap::new(),
        })
    }

    /// Set the STAT design axes with their axis value labels and the elided
    /// fallback name, and register their names in the name map.
    ///
    /// Names are registered in the order fontTools' `buildStatTable` visits
    /// them, the elided fallback then each axis name followed by its value
    /// names, so that name IDs match fontmake's. The fallback and the value
    /// names reuse the lowest existing record with the same string, which is
    /// how "Regular" ends up on name ID 2 or 17 as the STAT spec suggests.
    /// An axis name only reuses a font-specific record (ID >= 256): the STAT
    /// spec originally required axis name IDs above 255 (fontTools #1985,
    /// fixed in #1986; OTS still warns on IDs 26..255), and fontc already
    /// registers fvar axis names there (#1502), which STAT then shares.
    /// <https://github.com/fonttools/fonttools/blob/7af8bf5cbf/Lib/fontTools/otlLib/builder.py#L3044-L3050>
    /// <https://github.com/fonttools/fonttools/blob/7af8bf5cbf/Lib/fontTools/otlLib/builder.py#L3156-L3160>
    pub fn set_stat(
        &mut self,
        stat_axes: Vec<StatAxis>,
        elided_fallback_name: Option<String>,
    ) -> Result<(), Error> {
        let mut name_id_gen = self
            .names
            .keys()
            .map(|key| key.name_id.to_u16())
            .max()
            .unwrap_or(255)
            .max(255);
        let mut reusable_names: HashMap<String, BTreeSet<NameId>> = self
            .reverse_names()
            .into_iter()
            .map(|(name, ids)| (name.to_owned(), ids))
            .collect();
        let mut new_names = Vec::new();
        let mut register_if_new = |name: &str, min_name_id: NameId| -> Result<(), Error> {
            if reusable_names
                .get(name)
                .is_some_and(|ids| ids.last().is_some_and(|id| *id >= min_name_id))
            {
                return Ok(());
            }
            name_id_gen = name_id_gen
                .checked_add(1)
                .ok_or_else(|| Error::InvalidEntry("name", "name ID overflow".to_string()))?;
            let name_id = NameId::new(name_id_gen);
            reusable_names
                .entry(name.to_owned())
                .or_default()
                .insert(name_id);
            new_names.push((NameKey::new(name_id), name.to_owned()));
            Ok(())
        };
        let any_name_id = NameId::new(0);
        let font_specific_name_id = NameId::new(256);
        if let Some(name) = elided_fallback_name
            .as_deref()
            .filter(|_| !stat_axes.is_empty())
        {
            register_if_new(name, any_name_id)?;
        }
        for axis in stat_axes.iter() {
            register_if_new(&axis.name, font_specific_name_id)?;
            for label in axis.labels.iter() {
                register_if_new(&label.name, any_name_id)?;
            }
        }
        self.names.extend(new_names);
        self.misc.stat_axes = stat_axes;
        self.misc.elided_fallback_name = elided_fallback_name;
        Ok(())
    }

    /// The default on every source axis, point axes included.
    ///
    /// Subset to [`Self::axes`] before comparing with a location in the
    /// variation model.
    pub fn default_location(&self) -> &NormalizedLocation {
        &self.default_location
    }

    pub fn axis(&self, tag: &Tag) -> Option<&Axis> {
        self.axes.iter().find(|a| &a.tag == tag)
    }

    /// Calculate a mapping of existing name text to the sorted set of name ID(s) that provide it.
    pub fn reverse_names(&self) -> HashMap<&str, BTreeSet<NameId>> {
        // https://github.com/fonttools/fonttools/blob/d5aec1b9/Lib/fontTools/ttLib/tables/_n_a_m_e.py#L326-L329
        self.names
            .iter()
            .fold(HashMap::new(), |mut accum, (key, name)| {
                accum.entry(name).or_default().insert(key.name_id);
                accum
            })
    }
}

impl From<[u8; 10]> for Panose {
    fn from(value: [u8; 10]) -> Self {
        Self {
            family_type: value[0],
            serif_style: value[1],
            weight: value[2],
            proportion: value[3],
            contrast: value[4],
            stroke_variation: value[5],
            arm_style: value[6],
            letterform: value[7],
            midline: value[8],
            x_height: value[9],
        }
    }
}

impl Panose {
    pub fn to_bytes(&self) -> [u8; 10] {
        [
            self.family_type,
            self.serif_style,
            self.weight,
            self.proportion,
            self.contrast,
            self.stroke_variation,
            self.arm_style,
            self.letterform,
            self.midline,
            self.x_height,
        ]
    }
}

#[cfg(test)]
mod tests {
    use fontdrasil::coords::UserCoord;

    use crate::ir::{FeatureWriterMode, KnownFeatureWriter};

    use super::*;

    fn test_static_metadata() -> StaticMetadata {
        let axis = Axis::for_test("wght");
        let mut point_axis = axis.clone();
        point_axis.min = point_axis.default;
        point_axis.max = point_axis.default;

        StaticMetadata {
            units_per_em: 1000,
            all_source_axes: vec![axis.clone(), point_axis].into(),
            axes: Axes::new(vec![axis.clone()]),
            axis_mappings: Default::default(),
            glyph_axes: Default::default(),
            named_instances: vec![NamedInstance {
                name: "Nobody".to_string(),
                postscript_name: None,
                location: vec![(WGHT, UserCoord::new(100.0))].into(),
            }],
            variation_model: VariationModel::new(
                HashSet::from([
                    vec![(WGHT, NormalizedCoord::new(-1.0))].into(),
                    vec![(WGHT, NormalizedCoord::new(0.0))].into(),
                    vec![(WGHT, NormalizedCoord::new(1.0))].into(),
                ]),
                vec![axis.tag],
            ),
            default_location: vec![(WGHT, NormalizedCoord::new(0.0))].into(),
            names: HashMap::from([
                (NameKey::new(NameId::FAMILY_NAME), "Fam".to_string()),
                (
                    NameKey::new(NameId::TYPOGRAPHIC_FAMILY_NAME),
                    "Fam".to_string(),
                ),
                (NameKey::new(NameId::new(256)), "Weight".to_string()),
                (NameKey::new(NameId::new(257)), "Nobody".to_string()),
            ]),
            postscript_names: Some(HashMap::from([("lhs".into(), "rhs".into())])),
            italic_angle: 0.0.into(),
            misc: MiscMetadata {
                fs_type: None,
                is_fixed_pitch: None,
                selection_flags: SelectionFlags::default(),
                vendor_id: Tag::from_be_bytes(*b"DUCK"),
                version_major: 42,
                version_minor: 24,
                head_flags: head::Flags::empty(),
                lowest_rec_ppm: 42,
                created: None,
                family_class: None,
                panose: None,
                unicode_range_bits: None,
                codepage_range_bits: None,
                meta_table: None,
                us_weight_class: None,
                us_width_class: None,
                gasp: Vec::new(),
                feature_generation: Some(vec![FeatureWriterSpec {
                    writer: KnownFeatureWriter::Kern,
                    mode: FeatureWriterMode::Append,
                    features: None,
                }]),
                stat_axes: Vec::new(),
                elided_fallback_name: None,
                unicode_variation_sequences: Default::default(),
                decompose_components: None,
                requested_filename: None,
            },
            number_values: Default::default(),
            variations: None,
            build_vertical: false,
            glyph_predicate_info: BTreeMap::new(),
        }
    }

    const WGHT: Tag = Tag::from_be_bytes(*b"wght");

    fn assert_yml_round_trip<T>(thing: T)
    where
        for<'a> T: Serialize + Deserialize<'a> + PartialEq + Debug,
    {
        let yml = serde_yaml::to_string(&thing).unwrap();
        assert_eq!(thing, serde_yaml::from_str(&yml).unwrap());
    }

    fn assert_bincode_round_trip<T>(thing: T)
    where
        for<'a> T: Serialize + Deserialize<'a> + PartialEq + Debug,
    {
        let bin = bincode::serialize(&thing).unwrap();
        assert_eq!(thing, bincode::deserialize(&bin).unwrap());
    }

    #[test]
    fn axis_yaml() {
        assert_yml_round_trip(Axis::for_test("wght"));
    }

    #[test]
    fn axis_bincode() {
        assert_bincode_round_trip(Axis::for_test("wght"));
    }

    #[test]
    fn static_metadata_yaml() {
        assert_yml_round_trip(test_static_metadata());
    }

    #[test]
    fn static_metadata_bincode() {
        assert_bincode_round_trip(test_static_metadata());
    }

    #[test]
    fn static_metadata_smallest_id() {
        let static_metadata = test_static_metadata();
        let reverse_names = static_metadata.reverse_names();
        // in a sorted BTreeSet, the first is always the smallest
        assert_eq!(
            reverse_names.get("Fam").unwrap().iter().next().unwrap(),
            &NameId::FAMILY_NAME
        );
    }

    #[test]
    fn no_fallback_name_without_stat_axes() {
        let mut static_metadata = test_static_metadata();
        let before = static_metadata.names.len();

        static_metadata
            .set_stat(Vec::new(), Some("Regular".to_string()))
            .unwrap();

        assert_eq!(before, static_metadata.names.len());
    }

    #[test]
    fn label_names_reuse_the_subfamily_name() {
        let mut static_metadata = test_static_metadata();
        static_metadata
            .names
            .insert(NameKey::new(NameId::SUBFAMILY_NAME), "Regular".to_string());
        let before = static_metadata.names.len();
        let stat_axes = vec![StatAxis {
            labels: vec![AxisValueLabel {
                elidable: true,
                ..label("Regular", 400.0)
            }],
            ..StatAxis::from_axis(static_metadata.axes.iter().next().unwrap())
        }];

        static_metadata
            .set_stat(stat_axes, Some("Regular".to_string()))
            .unwrap();

        assert_eq!(before, static_metadata.names.len());
        assert_eq!(
            BTreeSet::from([NameId::SUBFAMILY_NAME]),
            static_metadata.reverse_names()["Regular"]
        );
    }

    fn label(name: &str, value: f64) -> AxisValueLabel {
        AxisValueLabel {
            name: name.to_string(),
            value: value.into(),
            min_value: None,
            max_value: None,
            linked_value: None,
            elidable: false,
            older_sibling: false,
        }
    }

    #[test]
    fn new_seeds_stat_axes_from_fvar_axes() {
        let static_metadata = StaticMetadata::new(
            1000,
            Default::default(),
            vec![Axis::for_test("wght"), Axis::for_test("wdth")],
            Default::default(),
            Default::default(),
            Default::default(),
            Default::default(),
            None,
            false,
        )
        .unwrap();
        assert_eq!(
            vec![(WGHT, "Weight", 0), (Tag::new(b"wdth"), "Width", 0)],
            static_metadata
                .misc
                .stat_axes
                .iter()
                .map(|axis| (axis.tag, axis.name.as_str(), axis.labels.len()))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn stat_axes_register_names_in_fonttools_order() {
        let mut static_metadata = test_static_metadata();
        static_metadata
            .names
            .insert(NameKey::new(NameId::SUBFAMILY_NAME), "Italic".to_string());
        let stat_axes = vec![
            StatAxis {
                tag: WGHT,
                name: "Weight".to_string(),
                labels: vec![label("Regular", 400.0)],
            },
            StatAxis {
                tag: Tag::new(b"ital"),
                name: "Italic".to_string(),
                labels: vec![label("Italic", 1.0)],
            },
        ];

        static_metadata
            .set_stat(stat_axes.clone(), Some("Regular".to_string()))
            .unwrap();

        let reverse_names = static_metadata.reverse_names();
        // The fallback comes first and is new; the wght label reuses it
        assert_eq!(BTreeSet::from([NameId::new(258)]), reverse_names["Regular"]);
        // The fvar axis name was already registered
        assert_eq!(BTreeSet::from([NameId::new(256)]), reverse_names["Weight"]);
        // The STAT-only axis name must not reuse the subfamily name (ID < 256),
        // but its value label does
        assert_eq!(
            BTreeSet::from([NameId::SUBFAMILY_NAME, NameId::new(259)]),
            reverse_names["Italic"]
        );
        assert_eq!(stat_axes, static_metadata.misc.stat_axes);

        // Setting the same STAT again registers nothing new
        let before = static_metadata.names.len();
        static_metadata
            .set_stat(stat_axes, Some("Regular".to_string()))
            .unwrap();
        assert_eq!(before, static_metadata.names.len());
    }

    #[test]
    fn stat_axes_register_names_without_fvar_axes() {
        let mut static_metadata = test_static_metadata();
        static_metadata.axes = Axes::new(Vec::new());
        let before = static_metadata.names.len();
        let stat_axes = vec![StatAxis {
            tag: WGHT,
            name: "Weight".to_string(),
            labels: vec![label("Wide", 200.0)],
        }];

        static_metadata
            .set_stat(stat_axes, Some("Regular".to_string()))
            .unwrap();

        assert_eq!(before + 2, static_metadata.names.len());
        let reverse_names = static_metadata.reverse_names();
        assert!(reverse_names.contains_key("Regular"));
        assert!(reverse_names.contains_key("Wide"));
    }

    #[test]
    fn condition_set_sorted() {
        let one = Condition::new(Tag::new(b"test"), None, None);
        let two = Condition::new(Tag::new(b"blah"), None, None);
        let tre = Condition::new(Tag::new(b"derp"), None, None);

        assert_eq!(
            [one, two, tre].into_iter().collect::<ConditionSet>(),
            [two, tre, one].into_iter().collect()
        );
    }

    #[test]
    fn set_stat_returns_err_without_mutating_on_name_id_overflow() {
        let mut static_metadata = test_static_metadata();
        static_metadata
            .names
            .insert(NameKey::new(NameId::new(u16::MAX)), "MaxName".to_string());
        let names_before = static_metadata.names.clone();
        let stat_axes_before = static_metadata.misc.stat_axes.clone();
        let stat_axes = vec![StatAxis {
            tag: Tag::new(b"opsz"),
            name: "Optical Size".to_string(),
            labels: Vec::new(),
        }];

        let result = static_metadata.set_stat(stat_axes, None);

        assert!(matches!(result, Err(Error::InvalidEntry("name", _))));
        assert_eq!(static_metadata.names, names_before);
        assert_eq!(static_metadata.misc.stat_axes, stat_axes_before);
    }
}

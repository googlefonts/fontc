//! Integration tests verifying that external callers can build FontIR
//! metadata, names, and global metrics from a [`glyphs_reader::Font`] using
//! the public helpers in `glyphs2fontir::source` and `fontir::ir`.

use std::path::Path;

use fontdrasil::coords::{NormalizedCoord, NormalizedLocation};
use fontir::{
    ir::{GlobalMetricsBuilder, NameBuilder, NameKey, StaticMetadata, normalize_for_postscript},
    orchestration::{Context, Flags},
    source::Source,
};
use glyphs_reader::Font;
use glyphs2fontir::source::{
    GlyphsIrSource, add_name_table_entries, names, populate_master_global_metrics,
    populate_misc_metadata, selection_flags, try_name_id, vendor_id_tag,
};
use pretty_assertions::assert_eq;
use write_fonts::{
    tables::os2::SelectionFlags,
    types::{NameId, Tag},
};

#[test]
fn try_name_id_maps_known_and_ignores_special_keys() {
    assert_eq!(try_name_id("familyNames"), Some(NameId::FAMILY_NAME));
    assert_eq!(try_name_id("copyrights"), Some(NameId::COPYRIGHT_NOTICE));
    assert_eq!(
        try_name_id("preferredFamilyNames"),
        Some(NameId::TYPOGRAPHIC_FAMILY_NAME)
    );
    assert_eq!(
        try_name_id("variationsPostScriptNamePrefix"),
        Some(NameId::VARIATIONS_POSTSCRIPT_NAME_PREFIX)
    );
    assert_eq!(try_name_id("vendorID"), None);
    assert_eq!(try_name_id("styleMapFamilyNames"), None);
    assert_eq!(try_name_id("notARealKey"), None);
}

#[test]
fn vendor_id_tag_truncates_to_four_bytes() {
    assert_eq!(vendor_id_tag("GOOG").unwrap(), Tag::new(b"GOOG"));
    assert_eq!(vendor_id_tag("GOOGLE").unwrap(), Tag::new(b"GOOG"));
}

#[test]
fn normalize_for_postscript_strips_delimiters_and_whitespace() {
    let mut name = "Material Symbols (Outlined) [2026]/%!".to_string();
    normalize_for_postscript(&mut name, false);
    assert_eq!(name, "MaterialSymbolsOutlined2026!");
}

#[test]
fn public_helpers_match_glyphs_ir_source_on_wght_var() {
    let glyphs_path = Path::new("../resources/testdata/glyphs3/WghtVar.glyphs");
    let font = Font::load(glyphs_path).unwrap();

    // Run GlyphsIrSource to obtain the canonical StaticMetadata and GlobalMetrics.
    let source = GlyphsIrSource::new(glyphs_path, None, &[]).unwrap();
    let context = Context::new_root(Flags::default());
    let static_meta_work = source.create_static_metadata_work().unwrap();
    static_meta_work
        .exec(&context.copy_for_work(
            static_meta_work.read_access(),
            static_meta_work.write_access(),
        ))
        .unwrap();
    let global_metric_work = source.create_global_metric_work().unwrap();
    global_metric_work
        .exec(&context.copy_for_work(
            global_metric_work.read_access(),
            global_metric_work.write_access(),
        ))
        .unwrap();
    let read_ctx = context.copy_for_work(
        fontdrasil::orchestration::Access::All,
        fontdrasil::orchestration::Access::None,
    );
    let expected_meta = read_ctx.static_metadata.get();
    let expected_metrics = read_ctx.global_metrics.get();

    // Reconstruct names, selection flags, misc metadata, and global metrics
    // using only the public helpers.
    let default_master = font.default_master().unwrap();
    let flags = selection_flags(&font, default_master, None);
    assert_eq!(flags, expected_meta.misc.selection_flags);
    assert!(flags.contains(SelectionFlags::REGULAR));

    let built_names = names(&font, None, flags);

    let italic_angle = default_master.italic_angle().map(|v| -v).unwrap_or(0.0);
    let mut manual_meta = StaticMetadata::new(
        font.units_per_em,
        built_names,
        expected_meta.axes.clone().into_inner(),
        expected_meta.named_instances.clone(),
        expected_meta.variation_model.locations().cloned().collect(),
        expected_meta.postscript_names.clone(),
        italic_angle,
        Some(expected_meta.number_values.clone()),
        expected_meta.build_vertical,
    )
    .unwrap();
    assert_eq!(manual_meta.names, expected_meta.names);
    populate_misc_metadata(&mut manual_meta.misc, &font, default_master, None, flags).unwrap();

    // Compare all misc fields populated by populate_misc_metadata.
    assert_eq!(
        manual_meta.misc.selection_flags,
        expected_meta.misc.selection_flags
    );
    assert_eq!(manual_meta.misc.vendor_id, expected_meta.misc.vendor_id);
    assert_eq!(manual_meta.misc.fs_type, expected_meta.misc.fs_type);
    assert_eq!(
        manual_meta.misc.is_fixed_pitch,
        expected_meta.misc.is_fixed_pitch
    );
    assert_eq!(
        manual_meta.misc.unicode_range_bits,
        expected_meta.misc.unicode_range_bits
    );
    assert_eq!(
        manual_meta.misc.codepage_range_bits,
        expected_meta.misc.codepage_range_bits
    );
    assert_eq!(manual_meta.misc.panose, expected_meta.misc.panose);
    assert_eq!(
        manual_meta.misc.version_major,
        expected_meta.misc.version_major
    );
    assert_eq!(
        manual_meta.misc.version_minor,
        expected_meta.misc.version_minor
    );
    assert_eq!(
        manual_meta.misc.lowest_rec_ppm,
        expected_meta.misc.lowest_rec_ppm
    );
    assert_eq!(manual_meta.misc.head_flags, expected_meta.misc.head_flags);
    assert_eq!(manual_meta.misc.created, expected_meta.misc.created);
    assert_eq!(manual_meta.misc.meta_table, expected_meta.misc.meta_table);
    assert_eq!(manual_meta.misc.gasp, expected_meta.misc.gasp);
    assert_eq!(
        manual_meta.misc.feature_generation,
        expected_meta.misc.feature_generation
    );
    assert_eq!(
        manual_meta.misc.decompose_components,
        expected_meta.misc.decompose_components
    );
    assert_eq!(
        manual_meta.misc.unicode_variation_sequences,
        expected_meta.misc.unicode_variation_sequences
    );
    assert_eq!(
        manual_meta.misc.requested_filename,
        expected_meta.misc.requested_filename
    );

    // Build global metrics for each master using populate_master_global_metrics.
    let wght_axis = expected_meta.axes.get(&Tag::new(b"wght")).unwrap();
    let mut metrics_builder = GlobalMetricsBuilder::new();
    for master in &font.masters {
        let design = fontdrasil::coords::DesignCoord::new(master.axes_values[0]);
        let norm: NormalizedCoord = design.to_normalized(&wght_axis.converter);
        let pos: NormalizedLocation = [(wght_axis.tag, norm)].into_iter().collect();
        populate_master_global_metrics(&mut metrics_builder, &pos, &font, master, None);
    }
    let manual_metrics = metrics_builder.build(&expected_meta.axes).unwrap();
    assert_eq!(manual_metrics, *expected_metrics);
}

#[test]
fn add_name_table_entries_appends_explicit_records() {
    let glyphs_src = r#"{
.formatVersion = 3;
familyName = "Example";
unitsPerEm = 1000;
customParameters = (
{
name = "Name Table Entry";
value = "16; Custom Family";
}
);
fontMaster = (
{
id = "m01";
name = "Regular";
}
);
}"#;
    let font = Font::load_from_string(glyphs_src).unwrap();
    let mut builder = NameBuilder::default();
    builder.add(NameId::FAMILY_NAME, "Example".to_string());
    builder.add(NameId::SUBFAMILY_NAME, "Regular".to_string());
    add_name_table_entries(&mut builder, &font, None);
    let built = builder.build("NONE");
    assert_eq!(
        built.get(&NameKey::new(NameId::TYPOGRAPHIC_FAMILY_NAME)),
        Some(&"Custom Family".to_string())
    );
}

#[test]
fn selection_flags_handles_bold_italic_and_export_overrides() {
    let glyphs_src = r#"{
.formatVersion = 3;
familyName = "Example";
unitsPerEm = 1000;
customParameters = (
{
name = "Use Typo Metrics";
value = 1;
}
);
fontMaster = (
{
id = "m01";
name = "Bold Italic";
}
);
instances = (
{
name = "Regular";
isBold = 0;
isItalic = 0;
customParameters = (
{
name = "Use Typo Metrics";
value = 0;
},
{
name = "Has WWS Names";
value = 1;
}
);
}
);
}"#;
    let font = Font::load_from_string(glyphs_src).unwrap();
    let master_flags = selection_flags(&font, font.default_master().unwrap(), None);
    assert!(master_flags.contains(SelectionFlags::BOLD));
    assert!(master_flags.contains(SelectionFlags::ITALIC));
    assert!(master_flags.contains(SelectionFlags::USE_TYPO_METRICS));
    assert!(!master_flags.contains(SelectionFlags::REGULAR));

    let export = &font.instances[0];
    let export_flags = selection_flags(&font, font.default_master().unwrap(), Some(export));
    assert!(export_flags.contains(SelectionFlags::REGULAR));
    assert!(export_flags.contains(SelectionFlags::WWS));
    assert!(!export_flags.contains(SelectionFlags::BOLD));
    assert!(!export_flags.contains(SelectionFlags::ITALIC));
    assert!(!export_flags.contains(SelectionFlags::USE_TYPO_METRICS));
}

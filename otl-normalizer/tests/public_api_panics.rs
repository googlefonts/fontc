use fontdrasil::types::GlyphName;
use otl_normalizer::{NameMap, print_gdef, print_glyf, print_gpos, print_gvar};
use write_fonts::{
    FontBuilder,
    read::{
        FontData, FontRead, FontRef,
        tables::{gdef::Gdef, gpos::Gpos},
    },
    types::{GlyphId, Tag},
};

fn names_for(count: usize) -> NameMap {
    (0..count)
        .map(|i| GlyphName::from(format!("g{i}")))
        .collect()
}

fn build_font(tables: &[(&[u8; 4], &[u8])]) -> Vec<u8> {
    let mut builder = FontBuilder::new();
    for (tag, data) in tables {
        builder.add_raw(Tag::new(tag), data.to_vec());
    }
    builder.build()
}

/// Minimal `maxp` v0.5 table (6 bytes).
fn maxp_bytes(num_glyphs: u16) -> Vec<u8> {
    let mut b = Vec::new();
    b.extend_from_slice(&0x0000_5000u32.to_be_bytes()); // version 0.5
    b.extend_from_slice(&num_glyphs.to_be_bytes());
    b
}

/// Minimal `head` table (54 bytes) with `indexToLocFormat = 1` (long loca).
fn head_bytes() -> Vec<u8> {
    let mut b = vec![0u8; 54];
    b[0..4].copy_from_slice(&0x0001_0000u32.to_be_bytes()); // major 1, minor 0
    b[12..16].copy_from_slice(&0x5F0F_3CF5u32.to_be_bytes()); // magic
    b[18..20].copy_from_slice(&1000u16.to_be_bytes()); // unitsPerEm
    b[50..52].copy_from_slice(&1i16.to_be_bytes()); // indexToLocFormat = 1 (long)
    b
}

/// Minimal `fvar` table with 1 axis (`wght`).
fn fvar_bytes() -> Vec<u8> {
    let mut b = Vec::new();
    b.extend_from_slice(&1u16.to_be_bytes()); // majorVersion
    b.extend_from_slice(&0u16.to_be_bytes()); // minorVersion
    b.extend_from_slice(&16u16.to_be_bytes()); // axesArrayOffset
    b.extend_from_slice(&2u16.to_be_bytes()); // reserved
    b.extend_from_slice(&1u16.to_be_bytes()); // axisCount
    b.extend_from_slice(&20u16.to_be_bytes()); // axisSize
    b.extend_from_slice(&0u16.to_be_bytes()); // instanceCount
    b.extend_from_slice(&4u16.to_be_bytes()); // instanceSize
    // VariationAxisRecord (20 bytes)
    b.extend_from_slice(b"wght");
    b.extend_from_slice(&(100i32 << 16).to_be_bytes()); // minValue
    b.extend_from_slice(&(400i32 << 16).to_be_bytes()); // defaultValue
    b.extend_from_slice(&(900i32 << 16).to_be_bytes()); // maxValue
    b.extend_from_slice(&0u16.to_be_bytes()); // flags
    b.extend_from_slice(&256u16.to_be_bytes()); // axisNameID
    b
}

/// Build a `SimpleGlyph` with the given `end_pts_of_contours` and `n_points` points at (0, 0).
fn simple_glyph_bytes(end_pts: &[u16], n_points: usize) -> Vec<u8> {
    let mut b = Vec::new();
    b.extend_from_slice(&(end_pts.len() as i16).to_be_bytes()); // numberOfContours
    b.extend_from_slice(&0i16.to_be_bytes()); // xMin
    b.extend_from_slice(&0i16.to_be_bytes()); // yMin
    b.extend_from_slice(&0i16.to_be_bytes()); // xMax
    b.extend_from_slice(&0i16.to_be_bytes()); // yMax
    for &end in end_pts {
        b.extend_from_slice(&end.to_be_bytes());
    }
    b.extend_from_slice(&0u16.to_be_bytes()); // instructionLength
    // Flags: 0x30 = X_SAME_OR_POSITIVE_X_SHORT_VECTOR | Y_SAME_OR_POSITIVE_Y_SHORT_VECTOR (delta 0,0, off-curve)
    b.extend(std::iter::repeat_n(0x30u8, n_points));
    // Pad to even length
    if b.len() % 2 != 0 {
        b.push(0);
    }
    b
}

/// Minimal `gvar` table for 1 glyph, 1 axis, 1 tuple at peak 1.0 with empty serialized deltas.
fn gvar_bytes_single_glyph() -> Vec<u8> {
    // GlyphVariationData for glyph 0:
    // tupleVariationCount = 1 (0x0001), dataOffset = 10 (header 4 + tupleHeader 6)
    // TupleVariationHeader: variationDataSize = 2, tupleIndex = 0x8000 (EMBEDDED_PEAK_TUPLE), peakTuple = [0x4000 (1.0)]
    // Serialized data: 0x00 (all points), 0x80 (zero run of 1), wait - even simpler: 0x00 (all points) + zero deltas
    // Actually: tupleVariationCount = 1, dataOffset = 10, variationDataSize = 1, data = [0x00] (empty deltas)
    let gvd: Vec<u8> = vec![
        0x00, 0x01, // tupleVariationCount = 1
        0x00, 0x0A, // dataOffset = 10
        0x00, 0x02, // variationDataSize = 2
        0x80, 0x00, // tupleIndex = EMBEDDED_PEAK_TUPLE
        0x40, 0x00, // peakTuple[0] = 1.0 (F2Dot14)
        0x00, 0x00, // serialized data (point numbers = all, 0 bytes of deltas)
    ];

    let mut b = Vec::new();
    b.extend_from_slice(&1u16.to_be_bytes()); // majorVersion
    b.extend_from_slice(&0u16.to_be_bytes()); // minorVersion
    b.extend_from_slice(&1u16.to_be_bytes()); // axisCount
    b.extend_from_slice(&0u16.to_be_bytes()); // sharedTupleCount
    b.extend_from_slice(&28u32.to_be_bytes()); // sharedTuplesOffset
    b.extend_from_slice(&1u16.to_be_bytes()); // glyphCount
    b.extend_from_slice(&1u16.to_be_bytes()); // flags = 1 (32-bit offsets)
    b.extend_from_slice(&28u32.to_be_bytes()); // glyphVariationDataArrayOffset (header 20 + 2*4 offsets = 28)
    // glyphVariationDataOffsets (glyphCount + 1 = 2 u32s)
    b.extend_from_slice(&0u32.to_be_bytes());
    b.extend_from_slice(&(gvd.len() as u32).to_be_bytes());
    b.extend_from_slice(&gvd);
    b
}

/// Build a minimal GPOS table containing a single lookup with the given type, flags, optional
/// mark_filtering_set, and raw subtable bytes, referenced by a DFLT/dflt `kern` feature.
fn gpos_with_single_lookup(
    lookup_type: u16,
    lookup_flag: u16,
    mark_filtering_set: Option<u16>,
    subtable: &[u8],
) -> Vec<u8> {
    // GPOS v1.0 header: 10 bytes
    // ScriptList at 10: 2 (count=1) + 6 (ScriptRecord DFLT -> 8) + 4 (Script: dflt=4, langCount=0) + 8 (LangSys: 0, 0xFFFF, count=1, [0]) = 20 bytes -> ends at 30
    // FeatureList at 30: 2 (count=1) + 6 (FeatureRecord kern -> 8) + 6 (Feature: params=0, count=1, [0]) = 14 bytes -> ends at 44
    // LookupList at 44: 2 (count=1) + 2 (offset=4) + Lookup
    let mut b = Vec::new();
    // Header (10 bytes)
    b.extend_from_slice(&1u16.to_be_bytes()); // majorVersion
    b.extend_from_slice(&0u16.to_be_bytes()); // minorVersion
    b.extend_from_slice(&10u16.to_be_bytes()); // scriptListOffset
    b.extend_from_slice(&30u16.to_be_bytes()); // featureListOffset
    b.extend_from_slice(&44u16.to_be_bytes()); // lookupListOffset

    // ScriptList at 10 (20 bytes)
    b.extend_from_slice(&1u16.to_be_bytes()); // scriptCount
    b.extend_from_slice(b"DFLT");
    b.extend_from_slice(&8u16.to_be_bytes()); // scriptOffset (rel to ScriptList)
    // Script at 18
    b.extend_from_slice(&4u16.to_be_bytes()); // defaultLangSysOffset (rel to Script)
    b.extend_from_slice(&0u16.to_be_bytes()); // langSysCount
    // LangSys at 22
    b.extend_from_slice(&0u16.to_be_bytes()); // lookupOrderOffset
    b.extend_from_slice(&0xFFFFu16.to_be_bytes()); // requiredFeatureIndex
    b.extend_from_slice(&1u16.to_be_bytes()); // featureIndexCount
    b.extend_from_slice(&0u16.to_be_bytes()); // featureIndices[0]

    // FeatureList at 30 (14 bytes)
    b.extend_from_slice(&1u16.to_be_bytes()); // featureCount
    b.extend_from_slice(b"kern");
    b.extend_from_slice(&8u16.to_be_bytes()); // featureOffset (rel to FeatureList)
    // Feature at 38
    b.extend_from_slice(&0u16.to_be_bytes()); // featureParamsOffset
    b.extend_from_slice(&1u16.to_be_bytes()); // lookupIndexCount
    b.extend_from_slice(&0u16.to_be_bytes()); // lookupListIndices[0]

    // LookupList at 44
    b.extend_from_slice(&1u16.to_be_bytes()); // lookupCount
    b.extend_from_slice(&4u16.to_be_bytes()); // lookupOffsets[0] (rel to LookupList)

    // Lookup at 48
    let subtable_offset: u16 = if mark_filtering_set.is_some() { 10 } else { 8 };
    b.extend_from_slice(&lookup_type.to_be_bytes());
    b.extend_from_slice(&lookup_flag.to_be_bytes());
    b.extend_from_slice(&1u16.to_be_bytes()); // subTableCount
    b.extend_from_slice(&subtable_offset.to_be_bytes()); // subtableOffsets[0]
    if let Some(mfs) = mark_filtering_set {
        b.extend_from_slice(&mfs.to_be_bytes());
    }
    b.extend_from_slice(subtable);
    b
}

// ============================================================================
// glyph_names.rs
// ============================================================================

// otl-normalizer/src/glyph_names.rs:71 - NameMap::get unwraps missing GlyphId
#[test]
fn name_map_get_panics_on_missing_gid() {
    let names = NameMap::default();
    let _ = names.get(GlyphId::new(0));
}

// otl-normalizer/src/glyph_names.rs:106 - reverse_cmap unwraps out-of-bounds cmap subtable offset
#[test]
fn name_map_from_font_panics_on_invalid_cmap_subtable_offset() {
    let mut cmap = Vec::new();
    cmap.extend_from_slice(&0u16.to_be_bytes()); // version
    cmap.extend_from_slice(&1u16.to_be_bytes()); // numTables
    cmap.extend_from_slice(&0u16.to_be_bytes()); // platformID = Unicode
    cmap.extend_from_slice(&3u16.to_be_bytes()); // encodingID
    cmap.extend_from_slice(&0xFFFFu32.to_be_bytes()); // out-of-bounds subtableOffset

    let font_bytes = build_font(&[(b"maxp", &maxp_bytes(1)), (b"cmap", &cmap)]);
    let font = FontRef::new(&font_bytes).unwrap();
    let _ = NameMap::from_font(&font);
}

// ============================================================================
// gdef.rs & common.rs (DeviceOrDeltas)
// ============================================================================

// otl-normalizer/src/gdef.rs:17 - collect_caret_subtables unwraps invalid lig_caret_list_offset when item_var_store is present
#[test]
fn print_gdef_panics_in_collect_caret_subtables_on_invalid_lig_caret_offset() {
    let mut gdef = Vec::new();
    gdef.extend_from_slice(&1u16.to_be_bytes()); // majorVersion
    gdef.extend_from_slice(&3u16.to_be_bytes()); // minorVersion = 3 (has itemVarStoreOffset)
    gdef.extend_from_slice(&0u16.to_be_bytes()); // glyphClassDefOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // attachListOffset
    gdef.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid ligCaretListOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // markAttachClassDefOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // markGlyphSetsDefOffset
    gdef.extend_from_slice(&18u32.to_be_bytes()); // non-zero itemVarStoreOffset

    let table = Gdef::read(FontData::new(&gdef)).unwrap();
    let _ = print_gdef(&mut Vec::new(), &table, &names_for(1));
}

// otl-normalizer/src/gdef.rs:41 - gdef::print unwraps invalid item_var_store_offset
#[test]
fn print_gdef_panics_on_invalid_item_var_store_offset() {
    let mut gdef = Vec::new();
    gdef.extend_from_slice(&1u16.to_be_bytes()); // majorVersion
    gdef.extend_from_slice(&3u16.to_be_bytes()); // minorVersion = 3
    gdef.extend_from_slice(&0u16.to_be_bytes()); // glyphClassDefOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // attachListOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // ligCaretListOffset = null
    gdef.extend_from_slice(&0u16.to_be_bytes()); // markAttachClassDefOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // markGlyphSetsDefOffset
    gdef.extend_from_slice(&0xFFFFu32.to_be_bytes()); // invalid itemVarStoreOffset

    let table = Gdef::read(FontData::new(&gdef)).unwrap();
    let _ = print_gdef(&mut Vec::new(), &table, &names_for(1));
}

// otl-normalizer/src/gdef.rs:50 - gdef::print unwraps invalid lig_caret_list_offset when no item_var_store
#[test]
fn print_gdef_panics_on_invalid_lig_caret_list_offset() {
    let mut gdef = Vec::new();
    gdef.extend_from_slice(&1u16.to_be_bytes()); // majorVersion
    gdef.extend_from_slice(&0u16.to_be_bytes()); // minorVersion = 0 (no IVS)
    gdef.extend_from_slice(&0u16.to_be_bytes()); // glyphClassDefOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // attachListOffset
    gdef.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid ligCaretListOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // markAttachClassDefOffset

    let table = Gdef::read(FontData::new(&gdef)).unwrap();
    let _ = print_gdef(&mut Vec::new(), &table, &names_for(1));
}

// otl-normalizer/src/common.rs:104 - DeviceOrDeltas::new unwraps None ivs when VariationIndex is present
#[test]
fn print_gdef_panics_on_variation_index_without_ivs() {
    let mut gdef = Vec::new();
    // GDEF v1.0 header (12 bytes) -> LigCaretList at offset 12
    gdef.extend_from_slice(&1u16.to_be_bytes()); // majorVersion
    gdef.extend_from_slice(&0u16.to_be_bytes()); // minorVersion = 0 (no IVS)
    gdef.extend_from_slice(&0u16.to_be_bytes()); // glyphClassDefOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // attachListOffset
    gdef.extend_from_slice(&12u16.to_be_bytes()); // ligCaretListOffset
    gdef.extend_from_slice(&0u16.to_be_bytes()); // markAttachClassDefOffset

    // LigCaretList at 12 (6 bytes): coverageOffset = 6, ligGlyphCount = 1, ligGlyphOffsets[0] = 12
    gdef.extend_from_slice(&6u16.to_be_bytes()); // coverageOffset (rel to 12 -> 18)
    gdef.extend_from_slice(&1u16.to_be_bytes()); // ligGlyphCount
    gdef.extend_from_slice(&12u16.to_be_bytes()); // ligGlyphOffsets[0] (rel to 12 -> 24)

    // Coverage Format1 at 18 (6 bytes): format=1, glyphCount=1, glyphArray=[0]
    gdef.extend_from_slice(&1u16.to_be_bytes());
    gdef.extend_from_slice(&1u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());

    // LigGlyph at 24 (4 bytes): caretCount=1, caretValueOffsets[0]=4 (rel to 24 -> 28)
    gdef.extend_from_slice(&1u16.to_be_bytes());
    gdef.extend_from_slice(&4u16.to_be_bytes());

    // CaretValueFormat3 at 28 (6 bytes): format=3, coordinate=100, deviceOffset=6 (rel to 28 -> 34)
    gdef.extend_from_slice(&3u16.to_be_bytes());
    gdef.extend_from_slice(&100i16.to_be_bytes());
    gdef.extend_from_slice(&6u16.to_be_bytes());

    // VariationIndex table at 34 (6 bytes): outer=0, inner=0, deltaFormat=0x8000
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0x8000u16.to_be_bytes());

    let table = Gdef::read(FontData::new(&gdef)).unwrap();
    let _ = print_gdef(&mut Vec::new(), &table, &names_for(1));
}

// ============================================================================
// common.rs (get_lang_systems) via print_gpos
// ============================================================================

// otl-normalizer/src/common.rs:177 - get_lang_systems unwraps invalid script_offset
#[test]
fn print_gpos_panics_on_invalid_script_offset() {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes()); // major
    gpos.extend_from_slice(&0u16.to_be_bytes()); // minor
    gpos.extend_from_slice(&10u16.to_be_bytes()); // scriptListOffset
    gpos.extend_from_slice(&18u16.to_be_bytes()); // featureListOffset
    gpos.extend_from_slice(&20u16.to_be_bytes()); // lookupListOffset
    // ScriptList at 10 (8 bytes): 1 ScriptRecord with out-of-bounds scriptOffset
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(b"DFLT");
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes());
    // FeatureList at 18 (2 bytes)
    gpos.extend_from_slice(&0u16.to_be_bytes());
    // LookupList at 20 (2 bytes)
    gpos.extend_from_slice(&0u16.to_be_bytes());

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/common.rs:181 - get_lang_systems unwraps invalid default_lang_sys_offset
#[test]
fn print_gpos_panics_on_invalid_default_lang_sys_offset() {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes()); // scriptListOffset
    gpos.extend_from_slice(&22u16.to_be_bytes()); // featureListOffset
    gpos.extend_from_slice(&24u16.to_be_bytes()); // lookupListOffset
    // ScriptList at 10: 1 ScriptRecord -> Script at rel 8 (abs 18)
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(b"DFLT");
    gpos.extend_from_slice(&8u16.to_be_bytes());
    // Script at 18 (4 bytes): invalid defaultLangSysOffset
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    // FeatureList at 22
    gpos.extend_from_slice(&0u16.to_be_bytes());
    // LookupList at 24
    gpos.extend_from_slice(&0u16.to_be_bytes());

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/common.rs:185 - get_lang_systems unwraps invalid lang_sys_offset
#[test]
fn print_gpos_panics_on_invalid_lang_sys_offset() {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes()); // scriptListOffset
    gpos.extend_from_slice(&28u16.to_be_bytes()); // featureListOffset
    gpos.extend_from_slice(&30u16.to_be_bytes()); // lookupListOffset
    // ScriptList at 10
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(b"DFLT");
    gpos.extend_from_slice(&8u16.to_be_bytes());
    // Script at 18 (10 bytes): defaultLangSys=0, 1 LangSysRecord with invalid offset
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(b"ENG ");
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes());
    // FeatureList at 28
    gpos.extend_from_slice(&0u16.to_be_bytes());
    // LookupList at 30
    gpos.extend_from_slice(&0u16.to_be_bytes());

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/common.rs:196 - get_lang_systems unwraps out-of-bounds feature index
#[test]
fn print_gpos_panics_on_out_of_bounds_feature_index() {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes()); // scriptListOffset
    gpos.extend_from_slice(&30u16.to_be_bytes()); // featureListOffset
    gpos.extend_from_slice(&32u16.to_be_bytes()); // lookupListOffset
    // ScriptList at 10 (20 bytes): DFLT/dflt references feature index 0
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(b"DFLT");
    gpos.extend_from_slice(&8u16.to_be_bytes());
    gpos.extend_from_slice(&4u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes());
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes()); // feature index 0 (out of bounds)
    // FeatureList at 30: 0 features
    gpos.extend_from_slice(&0u16.to_be_bytes());
    // LookupList at 32
    gpos.extend_from_slice(&0u16.to_be_bytes());

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/common.rs:197 - get_lang_systems unwraps invalid feature_offset
#[test]
fn print_gpos_panics_on_invalid_feature_offset() {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes()); // scriptListOffset
    gpos.extend_from_slice(&30u16.to_be_bytes()); // featureListOffset
    gpos.extend_from_slice(&38u16.to_be_bytes()); // lookupListOffset
    // ScriptList at 10 (20 bytes)
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(b"DFLT");
    gpos.extend_from_slice(&8u16.to_be_bytes());
    gpos.extend_from_slice(&4u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes());
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    // FeatureList at 30 (8 bytes): 1 FeatureRecord with invalid featureOffset
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(b"kern");
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes());
    // LookupList at 38
    gpos.extend_from_slice(&0u16.to_be_bytes());

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// ============================================================================
// gpos.rs
// ============================================================================

fn minimal_empty_gpos() -> Vec<u8> {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes()); // scriptListOffset
    gpos.extend_from_slice(&12u16.to_be_bytes()); // featureListOffset
    gpos.extend_from_slice(&14u16.to_be_bytes()); // lookupListOffset
    gpos.extend_from_slice(&0u16.to_be_bytes()); // empty ScriptList
    gpos.extend_from_slice(&0u16.to_be_bytes()); // empty FeatureList
    gpos.extend_from_slice(&0u16.to_be_bytes()); // empty LookupList
    gpos
}

// otl-normalizer/src/gpos.rs:54 - gpos::print unwraps invalid GDEF item_var_store_offset
#[test]
fn print_gpos_panics_on_invalid_gdef_item_var_store_offset() {
    let mut gdef = Vec::new();
    gdef.extend_from_slice(&1u16.to_be_bytes());
    gdef.extend_from_slice(&3u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0xFFFFu32.to_be_bytes()); // invalid itemVarStoreOffset

    let gpos_bytes = minimal_empty_gpos();
    let gpos = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let gdef = Gdef::read(FontData::new(&gdef)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &gpos, Some(&gdef), &names_for(1));
}

// otl-normalizer/src/gpos.rs:58 - gpos::print unwraps invalid GDEF mark_glyph_sets_def_offset
#[test]
fn print_gpos_panics_on_invalid_gdef_mark_glyph_sets_offset() {
    let mut gdef = Vec::new();
    gdef.extend_from_slice(&1u16.to_be_bytes());
    gdef.extend_from_slice(&2u16.to_be_bytes()); // v1.2 (no IVS, has markGlyphSetsDef)
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0u16.to_be_bytes());
    gdef.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid markGlyphSetsDefOffset

    let gpos_bytes = minimal_empty_gpos();
    let gpos = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let gdef = Gdef::read(FontData::new(&gdef)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &gpos, Some(&gdef), &names_for(1));
}

// otl-normalizer/src/gpos.rs:60 - gpos::print unwraps invalid script_list_offset
#[test]
fn print_gpos_panics_on_invalid_script_list_offset() {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid scriptListOffset
    gpos.extend_from_slice(&10u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos.rs:61 - gpos::print unwraps invalid feature_list_offset
#[test]
fn print_gpos_panics_on_invalid_feature_list_offset() {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes()); // valid scriptListOffset
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid featureListOffset
    gpos.extend_from_slice(&10u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos.rs:63 - gpos::print unwraps invalid lookup_list_offset
#[test]
fn print_gpos_panics_on_invalid_lookup_list_offset() {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes());
    gpos.extend_from_slice(&12u16.to_be_bytes());
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid lookupListOffset
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos.rs:116 - print_rules unwraps out-of-bounds mark_filtering_set index
#[test]
fn print_gpos_panics_on_out_of_bounds_mark_filtering_set() {
    // Valid CursivePosFormat1 subtable with 1 glyph (gid 0) and null entry/exit anchors
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&10u16.to_be_bytes()); // coverageOffset (rel to sub)
    sub.extend_from_slice(&1u16.to_be_bytes()); // entryExitCount = 1
    sub.extend_from_slice(&0u16.to_be_bytes()); // entryAnchorOffset = null
    sub.extend_from_slice(&0u16.to_be_bytes()); // exitAnchorOffset = null
    // Coverage Format1 at rel 10: 1 glyph [0]
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());

    // LookupType 3 (Cursive), LookupFlag::USE_MARK_FILTERING_SET (0x0010), markFilteringSet = 0
    let gpos_bytes = gpos_with_single_lookup(3, 0x0010, Some(0), &sub);

    // GDEF v1.2 with empty MarkGlyphSets (0 coverages)
    let mut gdef_bytes = Vec::new();
    gdef_bytes.extend_from_slice(&1u16.to_be_bytes());
    gdef_bytes.extend_from_slice(&2u16.to_be_bytes());
    gdef_bytes.extend_from_slice(&0u16.to_be_bytes());
    gdef_bytes.extend_from_slice(&0u16.to_be_bytes());
    gdef_bytes.extend_from_slice(&0u16.to_be_bytes());
    gdef_bytes.extend_from_slice(&0u16.to_be_bytes());
    gdef_bytes.extend_from_slice(&14u16.to_be_bytes()); // markGlyphSetsDefOffset
    // MarkGlyphSetsTable at 14: format = 1, markGlyphSetCount = 0
    gdef_bytes.extend_from_slice(&1u16.to_be_bytes());
    gdef_bytes.extend_from_slice(&0u16.to_be_bytes());

    let gpos = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let gdef = Gdef::read(FontData::new(&gdef_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &gpos, Some(&gdef), &names_for(1));
}

// otl-normalizer/src/gpos.rs:231 - ResolvedValue::add_in_place overflows i16 when merging overlapping PairPos lookups
#[test]
fn print_gpos_panics_on_pairpos_value_addition_overflow() {
    // Build a PairPosFormat1 subtable with pair (0, 0) having x_advance = 20000
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&12u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&0x0004u16.to_be_bytes()); // valueFormat1 = X_ADVANCE
    sub.extend_from_slice(&0x0000u16.to_be_bytes()); // valueFormat2 = empty
    sub.extend_from_slice(&1u16.to_be_bytes()); // pairSetCount = 1
    sub.extend_from_slice(&18u16.to_be_bytes()); // pairSetOffsets[0]
    // Coverage Format1 at 12 (6 bytes): [0]
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // PairSet at 18 (6 bytes): count=1, secondGlyph=0, xAdvance=20000
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&20000i16.to_be_bytes());

    // GPOS with 2 lookups referencing the same PairPosFormat1 subtable data
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes()); // scriptListOffset
    gpos.extend_from_slice(&30u16.to_be_bytes()); // featureListOffset
    gpos.extend_from_slice(&46u16.to_be_bytes()); // lookupListOffset
    // ScriptList at 10 (20 bytes)
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(b"DFLT");
    gpos.extend_from_slice(&8u16.to_be_bytes());
    gpos.extend_from_slice(&4u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes());
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    // FeatureList at 30 (16 bytes): kern references lookups [0, 1]
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(b"kern");
    gpos.extend_from_slice(&8u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&2u16.to_be_bytes()); // lookupIndexCount = 2
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&1u16.to_be_bytes());
    // LookupList at 46: 2 lookups pointing to the same Lookup at rel 6
    gpos.extend_from_slice(&2u16.to_be_bytes()); // lookupCount = 2
    gpos.extend_from_slice(&6u16.to_be_bytes()); // lookupOffsets[0]
    gpos.extend_from_slice(&6u16.to_be_bytes()); // lookupOffsets[1]
    // Lookup at 52: type 2 (PairPos), flag 0, 1 subtable at rel 8
    gpos.extend_from_slice(&2u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&8u16.to_be_bytes());
    gpos.extend_from_slice(&sub);

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos.rs:419 - get_lookup_rules unwraps out-of-bounds lookup offset
#[test]
fn print_gpos_panics_on_invalid_lookup_offset() {
    let mut gpos = Vec::new();
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes());
    gpos.extend_from_slice(&10u16.to_be_bytes());
    gpos.extend_from_slice(&12u16.to_be_bytes());
    gpos.extend_from_slice(&14u16.to_be_bytes());
    gpos.extend_from_slice(&0u16.to_be_bytes()); // empty ScriptList
    gpos.extend_from_slice(&0u16.to_be_bytes()); // empty FeatureList
    // LookupList at 14: 1 lookup with invalid offset
    gpos.extend_from_slice(&1u16.to_be_bytes());
    gpos.extend_from_slice(&0xFFFFu16.to_be_bytes());

    let table = Gpos::read(FontData::new(&gpos)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos.rs:425 - get_lookup_rules unwraps Err from lookup.subtables() on invalid extension lookup subtable
#[test]
fn print_gpos_panics_on_invalid_extension_subtable() {
    // LookupType 9 (ExtensionPos): posFormat=1, extensionLookupType=99 (invalid), extensionOffset=0
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&99u16.to_be_bytes());
    sub.extend_from_slice(&0u32.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(9, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos.rs:441 - get_lookup_rules unwraps Err from marks::get_mark_base_rules
#[test]
fn print_gpos_panics_on_invalid_mark_base_subtable() {
    // MarkBasePosFormat1 (lookup type 4) with out-of-bounds baseArrayOffset
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // markCoverageOffset
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // baseCoverageOffset
    sub.extend_from_slice(&1u16.to_be_bytes()); // markClassCount
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // markArrayOffset
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // baseArrayOffset

    let gpos_bytes = gpos_with_single_lookup(4, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos.rs:455 - get_lookup_rules unwraps Err from marks::get_mark_mark_rules
#[test]
fn print_gpos_panics_on_invalid_mark_mark_subtable() {
    // MarkMarkPosFormat1 (lookup type 6) with out-of-bounds mark2ArrayOffset
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // mark1CoverageOffset
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // mark2CoverageOffset
    sub.extend_from_slice(&1u16.to_be_bytes()); // markClassCount
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // mark1ArrayOffset
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // mark2ArrayOffset

    let gpos_bytes = gpos_with_single_lookup(6, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos.rs:469 - get_lookup_rules unwraps Err from marks::get_mark_liga_rules
#[test]
fn print_gpos_panics_on_invalid_mark_liga_subtable() {
    // MarkLigPosFormat1 (lookup type 5) with out-of-bounds ligatureArrayOffset
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // markCoverageOffset
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // ligatureCoverageOffset
    sub.extend_from_slice(&1u16.to_be_bytes()); // markClassCount
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // markArrayOffset
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // ligatureArrayOffset

    let gpos_bytes = gpos_with_single_lookup(5, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos.rs:483 - get_lookup_rules unwraps Err from cursive::get_cursive_rules
#[test]
fn print_gpos_panics_on_invalid_cursive_anchor_offset() {
    // CursivePosFormat1 (lookup type 3) with valid coverage and out-of-bounds entryAnchorOffset
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&10u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&1u16.to_be_bytes()); // entryExitCount = 1
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid entryAnchorOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // exitAnchorOffset = null
    // Coverage Format1 at 10: [0]
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(3, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// ============================================================================
// gpos/cursive.rs & gpos/marks.rs
// ============================================================================

// otl-normalizer/src/gpos/cursive.rs:47 - get_cursive_rules unwraps invalid coverage_offset
#[test]
fn print_gpos_panics_on_invalid_cursive_coverage_offset() {
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid coverageOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // entryExitCount = 0

    let gpos_bytes = gpos_with_single_lookup(3, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/marks.rs:280 - append_mark_mark_rules unwraps out-of-bounds mark2_records.get(base_ix)
#[test]
fn print_gpos_panics_on_mark_mark_missing_mark2_record() {
    // MarkMarkPosFormat1 (lookup type 6):
    // header = 12 bytes
    // mark1Coverage at 12 (4 bytes): format=1, count=0
    // mark2Coverage at 16 (6 bytes): format=1, count=1, [0]
    // mark1Array at 22 (2 bytes): markCount=0
    // mark2Array at 24 (2 bytes): mark2Count=0 (< mark2Coverage count!)
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&12u16.to_be_bytes()); // mark1CoverageOffset
    sub.extend_from_slice(&16u16.to_be_bytes()); // mark2CoverageOffset
    sub.extend_from_slice(&1u16.to_be_bytes()); // markClassCount
    sub.extend_from_slice(&22u16.to_be_bytes()); // mark1ArrayOffset
    sub.extend_from_slice(&24u16.to_be_bytes()); // mark2ArrayOffset
    // mark1Coverage at 12
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // mark2Coverage at 16
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // mark1Array at 22
    sub.extend_from_slice(&0u16.to_be_bytes());
    // mark2Array at 24
    sub.extend_from_slice(&0u16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(6, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// ============================================================================
// gpos/pairpos.rs
// ============================================================================

// otl-normalizer/src/gpos/pairpos.rs:84 - append_pairpos_f1_rules unwraps invalid coverage_offset
#[test]
fn print_gpos_panics_on_pairpos_f1_invalid_coverage_offset() {
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid coverageOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat1
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat2
    sub.extend_from_slice(&0u16.to_be_bytes()); // pairSetCount

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/pairpos.rs:87 - append_pairpos_f1_rules unwraps invalid pair_set_offset
#[test]
fn print_gpos_panics_on_pairpos_f1_invalid_pair_set_offset() {
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&12u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat1
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat2
    sub.extend_from_slice(&1u16.to_be_bytes()); // pairSetCount = 1
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid pairSetOffsets[0]
    // Coverage Format1 at 12: [0]
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/pairpos.rs:95 - append_pairpos_f1_rules unwraps invalid value_record1 device offset
#[test]
fn print_gpos_panics_on_pairpos_f1_invalid_value_record1_device() {
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&12u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&0x0040u16.to_be_bytes()); // valueFormat1 = X_ADVANCE_DEVICE
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat2 = 0
    sub.extend_from_slice(&1u16.to_be_bytes()); // pairSetCount = 1
    sub.extend_from_slice(&18u16.to_be_bytes()); // pairSetOffsets[0]
    // Coverage Format1 at 12: [0]
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // PairSet at 18: count=1, secondGlyph=0, xAdvanceDeviceOffset=0xFFFF
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/pairpos.rs:96 - append_pairpos_f1_rules unwraps invalid value_record2 device offset
#[test]
fn print_gpos_panics_on_pairpos_f1_invalid_value_record2_device() {
    let mut sub = Vec::new();
    sub.extend_from_slice(&1u16.to_be_bytes()); // posFormat = 1
    sub.extend_from_slice(&12u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat1 = 0
    sub.extend_from_slice(&0x0040u16.to_be_bytes()); // valueFormat2 = X_ADVANCE_DEVICE
    sub.extend_from_slice(&1u16.to_be_bytes()); // pairSetCount = 1
    sub.extend_from_slice(&18u16.to_be_bytes()); // pairSetOffsets[0]
    // Coverage Format1 at 12: [0]
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // PairSet at 18: count=1, secondGlyph=0, xAdvanceDeviceOffset=0xFFFF
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/pairpos.rs:124 - append_pairpos_f2_rules unwraps invalid coverage_offset
#[test]
fn print_gpos_panics_on_pairpos_f2_invalid_coverage_offset() {
    let mut sub = Vec::new();
    sub.extend_from_slice(&2u16.to_be_bytes()); // posFormat = 2
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid coverageOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat1
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat2
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // classDef1Offset
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // classDef2Offset
    sub.extend_from_slice(&0u16.to_be_bytes()); // class1Count
    sub.extend_from_slice(&0u16.to_be_bytes()); // class2Count

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/pairpos.rs:125 - append_pairpos_f2_rules unwraps invalid class_def1_offset
#[test]
fn print_gpos_panics_on_pairpos_f2_invalid_class_def1_offset() {
    let mut sub = Vec::new();
    sub.extend_from_slice(&2u16.to_be_bytes()); // posFormat = 2
    sub.extend_from_slice(&16u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat1
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat2
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid classDef1Offset
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // classDef2Offset
    sub.extend_from_slice(&0u16.to_be_bytes()); // class1Count
    sub.extend_from_slice(&0u16.to_be_bytes()); // class2Count
    // Coverage Format1 at 16: empty
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/pairpos.rs:126 - append_pairpos_f2_rules unwraps invalid class_def2_offset
#[test]
fn print_gpos_panics_on_pairpos_f2_invalid_class_def2_offset() {
    let mut sub = Vec::new();
    sub.extend_from_slice(&2u16.to_be_bytes()); // posFormat = 2
    sub.extend_from_slice(&16u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat1
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat2
    sub.extend_from_slice(&20u16.to_be_bytes()); // classDef1Offset
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes()); // invalid classDef2Offset
    sub.extend_from_slice(&0u16.to_be_bytes()); // class1Count
    sub.extend_from_slice(&0u16.to_be_bytes()); // class2Count
    // Coverage Format1 at 16 (4 bytes): empty
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // ClassDef Format1 at 20 (6 bytes): format=1, startGlyphID=0, glyphCount=0
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/pairpos.rs:135 - append_pairpos_f2_rules unwraps out-of-bounds class1 index
#[test]
fn print_gpos_panics_on_pairpos_f2_out_of_bounds_class1() {
    // PairPosFormat2 header = 16 bytes, class1Count = 1, class2Count = 0 -> 0 bytes of class1Records
    let mut sub = Vec::new();
    sub.extend_from_slice(&2u16.to_be_bytes()); // posFormat = 2
    sub.extend_from_slice(&16u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat1
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat2
    sub.extend_from_slice(&22u16.to_be_bytes()); // classDef1Offset
    sub.extend_from_slice(&30u16.to_be_bytes()); // classDef2Offset
    sub.extend_from_slice(&1u16.to_be_bytes()); // class1Count = 1 (valid classes: [0])
    sub.extend_from_slice(&0u16.to_be_bytes()); // class2Count = 0
    // Coverage Format1 at 16 (6 bytes): [0]
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // ClassDef1 Format1 at 22 (8 bytes): gid 0 -> class 1 (out of bounds for class1Count=1!)
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    // ClassDef2 Format1 at 30 (6 bytes): empty
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/pairpos.rs:152 - append_pairpos_f2_rules unwraps invalid record1 device offset
#[test]
fn print_gpos_panics_on_pairpos_f2_invalid_record1_device() {
    // PairPosFormat2: header 16 + class1Records (1*2*2 = 4 bytes, at 16..20)
    // class1=0, class2=1 -> xAdvanceDeviceOffset = 0xFFFF
    let mut sub = Vec::new();
    sub.extend_from_slice(&2u16.to_be_bytes()); // posFormat = 2
    sub.extend_from_slice(&20u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&0x0040u16.to_be_bytes()); // valueFormat1 = X_ADVANCE_DEVICE
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat2 = 0
    sub.extend_from_slice(&26u16.to_be_bytes()); // classDef1Offset
    sub.extend_from_slice(&32u16.to_be_bytes()); // classDef2Offset
    sub.extend_from_slice(&1u16.to_be_bytes()); // class1Count = 1
    sub.extend_from_slice(&2u16.to_be_bytes()); // class2Count = 2
    // Class1Record[0]: Class2Record[0] (null device), Class2Record[1] (invalid device 0xFFFF)
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes());
    // Coverage Format1 at 20 (6 bytes): [0]
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // ClassDef1 Format1 at 26 (6 bytes): empty (gid 0 -> class 0)
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // ClassDef2 Format1 at 32 (8 bytes): gid 0 -> class 1
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// otl-normalizer/src/gpos/pairpos.rs:153 - append_pairpos_f2_rules unwraps invalid record2 device offset
#[test]
fn print_gpos_panics_on_pairpos_f2_invalid_record2_device() {
    let mut sub = Vec::new();
    sub.extend_from_slice(&2u16.to_be_bytes()); // posFormat = 2
    sub.extend_from_slice(&20u16.to_be_bytes()); // coverageOffset
    sub.extend_from_slice(&0u16.to_be_bytes()); // valueFormat1 = 0
    sub.extend_from_slice(&0x0040u16.to_be_bytes()); // valueFormat2 = X_ADVANCE_DEVICE
    sub.extend_from_slice(&26u16.to_be_bytes()); // classDef1Offset
    sub.extend_from_slice(&32u16.to_be_bytes()); // classDef2Offset
    sub.extend_from_slice(&1u16.to_be_bytes()); // class1Count = 1
    sub.extend_from_slice(&2u16.to_be_bytes()); // class2Count = 2
    // Class1Record[0]: Class2Record[0] (null device), Class2Record[1] (invalid device 0xFFFF)
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&0xFFFFu16.to_be_bytes());
    // Coverage Format1 at 20 (6 bytes): [0]
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // ClassDef1 Format1 at 26 (6 bytes): empty (gid 0 -> class 0)
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    // ClassDef2 Format1 at 32 (8 bytes): gid 0 -> class 1
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&0u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());
    sub.extend_from_slice(&1u16.to_be_bytes());

    let gpos_bytes = gpos_with_single_lookup(2, 0, None, &sub);
    let table = Gpos::read(FontData::new(&gpos_bytes)).unwrap();
    let _ = print_gpos(&mut Vec::new(), &table, None, &names_for(1));
}

// ============================================================================
// glyf.rs & glyf/iup.rs
// ============================================================================

// otl-normalizer/src/glyf.rs:206 - Outline::contours slices out of bounds when end_pts_of_contours is non-monotonic
#[test]
fn print_glyf_panics_on_non_monotonic_end_pts_of_contours() {
    let glyf = simple_glyph_bytes(&[2, 1], 2);
    let mut loca = Vec::new();
    loca.extend_from_slice(&0u32.to_be_bytes());
    loca.extend_from_slice(&(glyf.len() as u32).to_be_bytes());

    let font_bytes = build_font(&[
        (b"head", &head_bytes()),
        (b"maxp", &maxp_bytes(1)),
        (b"loca", &loca),
        (b"glyf", &glyf),
    ]);
    let font = FontRef::new(&font_bytes).unwrap();
    let _ = print_glyf(&mut Vec::new(), &font, &names_for(1));
}

// otl-normalizer/src/glyf.rs:309 - normalize_contour unwraps None on empty contour slice when end_pts_of_contours repeats
#[test]
fn print_glyf_panics_on_duplicate_end_pts_of_contours() {
    let glyf = simple_glyph_bytes(&[0, 0], 1);
    let mut loca = Vec::new();
    loca.extend_from_slice(&0u32.to_be_bytes());
    loca.extend_from_slice(&(glyf.len() as u32).to_be_bytes());

    let font_bytes = build_font(&[
        (b"head", &head_bytes()),
        (b"maxp", &maxp_bytes(1)),
        (b"loca", &loca),
        (b"glyf", &glyf),
    ]);
    let font = FontRef::new(&font_bytes).unwrap();
    let _ = print_glyf(&mut Vec::new(), &font, &names_for(1));
}

// otl-normalizer/src/glyf/iup.rs:17 - iup_delta slices out of bounds when end_pts_of_contours is non-monotonic
#[test]
fn print_gvar_panics_on_non_monotonic_end_pts_of_contours() {
    let glyf = simple_glyph_bytes(&[2, 1], 2);
    let mut loca = Vec::new();
    loca.extend_from_slice(&0u32.to_be_bytes());
    loca.extend_from_slice(&(glyf.len() as u32).to_be_bytes());

    let font_bytes = build_font(&[
        (b"head", &head_bytes()),
        (b"maxp", &maxp_bytes(1)),
        (b"loca", &loca),
        (b"glyf", &glyf),
        (b"fvar", &fvar_bytes()),
        (b"gvar", &gvar_bytes_single_glyph()),
    ]);
    let font = FontRef::new(&font_bytes).unwrap();
    let _ = print_gvar(&mut Vec::new(), &font, &names_for(1));
}

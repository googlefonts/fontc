//! Integration tests exposing reachable panics in `fea-rs`'s public API.
//!
//! Each test intentionally omits `#[should_panic]` so that running
//! `cargo test -p fea-rs --test public_api_panics` reports every reachable panic
//! as a failure, and tests will turn green once the corresponding panic site is
//! hardened.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use fea_rs::compile::{
    FeatureBuilder, FeatureProvider, NopFeatureProvider, NopVariationInfo, PendingLookup,
};
use fea_rs::parse::{FileSystemResolver, SourceLoadError, SourceResolver, parse_string};
use fea_rs::typed::{self, AstNode};
use fea_rs::{Compiler, Diagnostic, DiagnosticSet, GlyphMap, Level};
use write_fonts::tables::gpos::builders::PairPosBuilder;
use write_fonts::tables::layout::LookupFlag;
use write_fonts::types::Tag;

fn simple_glyph_map() -> GlyphMap {
    GlyphMap::new([".notdef", "a", "b", "c"]).unwrap()
}

fn compile_fea(fea: &'static str) {
    let glyphs = simple_glyph_map();
    let _ = Compiler::<NopFeatureProvider, NopVariationInfo>::new("root.fea", &glyphs)
        .with_resolver(move |path: &Path| {
            if path == Path::new("root.fea") {
                Ok(Arc::from(fea))
            } else {
                Err(SourceLoadError::new(path.to_path_buf(), "not found"))
            }
        })
        .compile();
}

// parse/grammar/table.rs:110 — `unknown_table` asserts `parser.eat(Kind::Ident)` when closing
// an unknown table whose tag is a keyword (e.g. `mark`).
#[test]
fn parse_unknown_table_with_keyword_tag() {
    let _ = parse_string("table mark { } mark;");
}

// diagnostic.rs:73 — `Diagnostic::new` unwraps `range.start.try_into()` into `u32`.
#[test]
fn diagnostic_new_range_exceeds_u32() {
    let (_tree, diags) = parse_string("feature kern { sub a by ; } kern;");
    let file_id = diags.diagnostics()[0].message.file;
    let start = u32::MAX as usize + 1;
    let _ = Diagnostic::new(Level::Error, file_id, start..start + 1, "overflow");
}

// parse/source.rs:362 — `SourceList::format_diagnostic` unwraps `self.get(&err.message.file)`
// when a `Diagnostic` from another `ParseTree` is formatted with a different `DiagnosticSet`.
#[test]
fn diagnostic_set_format_mismatched_file_id() {
    let (_tree1, diags1) = parse_string("feature kern { sub a by ; } kern;");
    let (tree2, _) = parse_string("");
    let foreign_diag = diags1.diagnostics()[0].clone();
    let mismatched = DiagnosticSet::new(vec![foreign_diag], &tree2, usize::MAX);
    let _ = mismatched.display().to_string();
}

// util/highlighting.rs:74 — `write_diagnostic` slices a long line (>100 bytes) at byte offsets
// without rounding to UTF-8 char boundaries.
#[test]
fn diagnostic_display_long_utf8_line_char_boundary() {
    // Error is near the start of the line, so `trim_start == 0` and the slice ends at byte 100.
    // Prefix is 37 bytes (odd), followed by 2-byte `'é'` chars, so byte 100 splits an `'é'`.
    let mut err_line = String::from("feature kern { sub a by ; } kern; #  ");
    for _ in 0..50 {
        err_line.push('é');
    }
    let (_tree, diags) = parse_string(err_line);
    let _ = diags.display().to_string();
}

// util/paths.rs:42 — `rebase_path` hits `unreachable!()` when `..` components pop past `RootDir`.
#[test]
fn filesystem_resolver_rebase_past_root_dir() {
    let resolver = FileSystemResolver::new(PathBuf::from("/tmp"));
    let _ = resolver.resolve_raw_path(Path::new("../../etc"), None);
}

// token_tree/typed.rs:539 — `LanguageSystem::script` unwraps `find_map(Tag::cast)` on an
// error-recovered `LanguageSystemNode` missing its script tag.
#[test]
fn typed_language_system_missing_script() {
    let (tree, _) = parse_string("languagesystem ;");
    let root = tree.typed_root();
    let stmt = root.statements().next().unwrap();
    let ls = typed::LanguageSystem::cast(stmt).unwrap();
    let _ = ls.script();
}

// token_tree/typed.rs:549 — `LanguageSystem::language` unwraps `.nth(1)` on an
// error-recovered `LanguageSystemNode` missing its language tag.
#[test]
fn typed_language_system_missing_language() {
    let (tree, _) = parse_string("languagesystem DFLT ;");
    let root = tree.typed_root();
    let stmt = root.statements().next().unwrap();
    let ls = typed::LanguageSystem::cast(stmt).unwrap();
    let _ = ls.language();
}

// token_tree/typed.rs:744 — `Feature::tag` unwraps `find_map(Tag::cast)` on an
// error-recovered `FeatureNode` missing its tag.
#[test]
fn typed_feature_missing_tag() {
    let (tree, _) = parse_string("feature { } ;");
    let root = tree.typed_root();
    let stmt = root.statements().next().unwrap();
    let feat = typed::Feature::cast(stmt).unwrap();
    let _ = feat.tag();
}

// token_tree/typed.rs:602 — `Cid::parse` calls `.parse::<u16>().expect("cid is already validated")`
// when a CID token exceeds `u16::MAX`.
#[test]
fn compile_cid_exceeds_u16() {
    compile_fea("feature liga { sub \\99999 by a; } liga;");
}

// compile/glyph_range.rs:15 — `glyph_range::cid` unwraps `start.text.parse::<u16>()`
// when a CID range exceeds `u16::MAX`.
#[test]
fn compile_cid_range_exceeds_u16() {
    compile_fea("@c = [\\99999 - \\100000];");
}

// token_tree/typed.rs:1235 — `Device::compile` panics on negative ppem size
// (`ppem.parse_unsigned().expect("validated before now")`).
#[test]
fn compile_device_negative_ppem() {
    compile_fea(
        "feature kern { pos a <0 0 0 0 <device -1 1> <device NULL> <device NULL> <device NULL>>; } kern;",
    );
}

// token_tree/typed.rs:1250 — `Device::compile` panics on pixel delta outside `i8` range
// (`i8::try_from(pix).expect("validated before now")`).
#[test]
fn compile_device_delta_overflows_i8() {
    compile_fea(
        "feature kern { pos a <0 0 0 0 <device 12 200> <device NULL> <device NULL> <device NULL>>; } kern;",
    );
}

// compile/compile_ctx.rs:925 — `add_mark_to_base` expects non-null anchor on mark class
// (`expect("no null anchors in mark-to-base (check validation)")`).
#[test]
fn compile_mark_to_base_null_mark_anchor() {
    compile_fea(
        "markClass a <anchor NULL> @M; feature mark { pos base b <anchor 0 0> mark @M; } mark;",
    );
}

// compile/compile_ctx.rs:936 — `add_mark_to_base` expects non-null base anchor
// (`expect("no null anchors in mark-to-base")`).
#[test]
fn compile_mark_to_base_null_base_anchor() {
    compile_fea(
        "markClass a <anchor 0 0> @M; feature mark { pos base b <anchor NULL> mark @M; } mark;",
    );
}

// compile/compile_ctx.rs:971 — `add_mark_to_lig` unwraps `component_anchor` when a ligature
// component has `<anchor NULL> mark @M`.
#[test]
fn compile_mark_to_lig_null_component_anchor() {
    compile_fea(
        "markClass a <anchor 0 0> @M; feature mark { pos ligature b <anchor NULL> mark @M; } mark;",
    );
}

// compile/compile_ctx.rs:992 — `add_mark_to_lig` expects non-null anchor on mark class
// (`expect("no null anchors on marks (check validation)")`).
#[test]
fn compile_mark_to_lig_null_mark_anchor() {
    compile_fea(
        "markClass a <anchor NULL> @M; feature mark { pos ligature b <anchor 0 0> mark @M; } mark;",
    );
}

// compile/compile_ctx.rs:1040 — `add_mark_to_mark` expects non-null anchor on mark class
// (`expect("no null anchors in mark-to-mark (check validation)")`).
#[test]
fn compile_mark_to_mark_null_mark_anchor() {
    compile_fea(
        "markClass a <anchor NULL> @M; feature mkmk { pos mark b <anchor 0 0> mark @M; } mkmk;",
    );
}

// compile/compile_ctx.rs:1051 — `add_mark_to_mark` expects non-null base anchor
// (`expect("no null anchors in mark-to-mark")`).
#[test]
fn compile_mark_to_mark_null_base_anchor() {
    compile_fea(
        "markClass a <anchor 0 0> @M; feature mkmk { pos mark b <anchor NULL> mark @M; } mkmk;",
    );
}

// compile/compile_ctx.rs:1188 — `resolve_value_record_raw` expects named value record to exist,
// but `validate_gpos_contextual_rule` does not validate `trailing_value_record`.
#[test]
fn compile_contextual_pos_undefined_trailing_value_record() {
    compile_fea("feature kern { pos a' b <UndefinedVR>; } kern;");
}

// compile/compile_ctx.rs:1492 — `resolve_cv_params` unwraps `parse_char()` on an out-of-range
// Unicode scalar value in `cvParameters { Character ...; }`.
#[test]
fn compile_cv_parameters_invalid_unicode_char() {
    compile_fea("feature cv01 { cvParameters { Character 0x110000; }; } cv01;");
}

// compile/compile_ctx.rs:1508 — `resolve_size_feature` expects non-negative design size in
// `resolve_decipoint`.
#[test]
fn compile_size_feature_negative_design_size() {
    compile_fea("feature size { parameters -10.0 0; } size;");
}

// compile/compile_ctx.rs:1517 — `resolve_size_feature` unwraps `subfamily().parse_unsigned()`
// on negative subfamily identifier.
#[test]
fn compile_size_feature_negative_subfamily() {
    compile_fea("feature size { parameters 10.0 -1; } size;");
}

// compile/compile_ctx.rs:1519 — `resolve_size_feature` unwraps `range_start()` when subfamily
// is non-zero without range arguments.
#[test]
fn compile_size_feature_nonzero_subfamily_missing_range() {
    compile_fea("feature size { parameters 10.0 1; } size;");
}

// compile/compile_ctx.rs:1610 — `resolve_os2` expects simple metric on `TypoAscender`, which
// `validate_os2` does not check for variable metrics.
#[test]
fn compile_os2_variable_typo_ascender() {
    compile_fea("table OS/2 { TypoAscender (wght=400:100); } OS/2;");
}

// compile/compile_ctx.rs:1669 — `resolve_stat` unwraps `id.parse_unsigned()` on negative
// `ElidedFallbackNameID`.
#[test]
fn compile_stat_negative_elided_fallback_name_id() {
    compile_fea("table STAT { ElidedFallbackNameID -1; } STAT;");
}

// compile/compile_ctx.rs:1681 — `resolve_stat` unwraps `ordering().parse_unsigned()` on
// negative `DesignAxis` ordering.
#[test]
fn compile_stat_negative_design_axis_ordering() {
    compile_fea(
        "table STAT { ElidedFallbackName { name \"Foo\"; }; DesignAxis wght -1 { name \"Weight\"; }; } STAT;",
    );
}

// compile/compile_ctx.rs:1750 — `resolve_stat_axis_value` unwraps `location` when an
// `AxisValue` block has no `location` statement.
#[test]
fn compile_stat_axis_value_missing_location() {
    compile_fea(
        "table STAT { ElidedFallbackName { name \"Foo\"; }; AxisValue { name \"Foo\"; }; } STAT;",
    );
}

// compile/compile_ctx.rs:1876 — `resolve_head` unwraps `table.statements().last()` on an
// empty `table head` block.
#[test]
fn compile_head_table_empty() {
    compile_fea("table head { } head;");
}

// compile/compile_ctx.rs:1887 — `resolve_name_spec` unwraps `n.parse()` on an out-of-range
// platform ID in an unvalidated `NameSpec` inside `table STAT`.
#[test]
fn compile_stat_name_platform_id_overflow() {
    compile_fea("table STAT { ElidedFallbackName { name 99999 \"Foo\"; }; } STAT;");
}

// compile/compile_ctx.rs:1891 — `resolve_name_spec` unwraps `platform.parse()` on an out-of-range
// encoding ID in an unvalidated `NameSpec` inside `table STAT`.
#[test]
fn compile_stat_name_encoding_id_overflow() {
    compile_fea("table STAT { ElidedFallbackName { name 3 99999 0 \"Foo\"; }; } STAT;");
}

// compile/compile_ctx.rs:1895 — `resolve_name_spec` panics with `"missed validation"` on an
// invalid platform ID in an unvalidated `NameSpec` inside `table STAT`.
#[test]
fn compile_stat_invalid_name_platform_id() {
    compile_fea("table STAT { ElidedFallbackName { name 99 \"Foo\"; }; } STAT;");
}

// compile/compile_ctx.rs:2064 — `resolve_anchor` panics on negative `contourpoint`.
#[test]
fn compile_anchor_negative_contourpoint() {
    compile_fea("feature curs { pos cursive a <anchor 0 0 contourpoint -1> <anchor NULL>; } curs;");
}

// compile/tables/name.rs:132 — `parse_win` unwraps `String::from_utf16` on an unpaired UTF-16
// surrogate escape sequence (`\D800`) that passes `validate_name_string_encoding`.
#[test]
fn compile_name_table_unpaired_utf16_surrogate() {
    compile_fea("table name { nameid 256 \"\\D800\"; } name;");
}

// compile/tables/name.rs:124 — `parse_win` unwraps `u16::from_str_radix` on an invalid escape
// sequence in an unvalidated `NameSpec` inside `table STAT`.
#[test]
fn compile_stat_invalid_win_escape_in_name() {
    compile_fea("table STAT { ElidedFallbackName { name \"\\zzzz\"; }; } STAT;");
}

// compile/tables/name.rs:143 — `parse_mac` unwraps `u8::from_str_radix` on an invalid escape
// sequence in an unvalidated Mac `NameSpec` inside `table STAT`.
#[test]
fn compile_stat_invalid_mac_escape_in_name() {
    compile_fea("table STAT { ElidedFallbackName { name 1 \"\\zz\"; }; } STAT;");
}

// compile/tables/stat.rs:64 — `StatBuilder::build` panics when `ElidedFallbackNameID` does
// not exist in the `name` table.
#[test]
fn compile_stat_missing_elided_fallback_name_id() {
    compile_fea("table STAT { ElidedFallbackNameID 999; } STAT;");
}

// compile/tables/stat.rs:145 — `StatBuilder::build` expects every axis tag in a format 4
// `AxisValue` to exist in `design_axes`.
#[test]
fn compile_stat_format4_undeclared_axis() {
    compile_fea(
        "table STAT { ElidedFallbackName { name \"Foo\"; }; AxisValue { location wght 400; location wdth 100; name \"Reg\"; }; } STAT;",
    );
}

// compile/output.rs:486 — `Compilation::to_binary` unwraps `glyph_map.len().try_into()` into
// `u16`, which overflows when `GlyphMap` contains 65,536 glyphs (GIDs 0..=65535).
#[test]
fn compilation_to_binary_65536_glyphs() {
    let glyphs = GlyphMap::new(0u16..=u16::MAX).unwrap();
    let compilation = Compiler::<NopFeatureProvider, NopVariationInfo>::new("root.fea", &glyphs)
        .with_resolver(|path: &Path| {
            if path == Path::new("root.fea") {
                Ok(Arc::from(""))
            } else {
                Err(SourceLoadError::new(path.to_path_buf(), "not found"))
            }
        })
        .compile()
        .unwrap();
    let _ = compilation.to_binary(&glyphs);
}

// compile/feature_writer.rs:227 — `FeatureBuilder::add_feature_variations` asserts
// `self.feature_variations.is_none()` when called more than once.
#[test]
fn feature_builder_add_feature_variations_twice() {
    struct DoubleVariations;
    impl FeatureProvider for DoubleVariations {
        fn add_features(&self, builder: &mut FeatureBuilder) {
            builder.add_feature_variations(vec![Tag::new(b"rvrn")], vec![]);
            builder.add_feature_variations(vec![Tag::new(b"rvrn")], vec![]);
        }
    }

    let glyphs = simple_glyph_map();
    let provider = DoubleVariations;
    let _ = Compiler::<DoubleVariations, NopVariationInfo>::new("root.fea", &glyphs)
        .with_feature_writer(&provider)
        .with_resolver(|_: &Path| Ok(Arc::from("")))
        .compile();
}

// compile/feature_writer.rs:695 — `take_lookups_for_features` unwraps `ext_pos_lookups.remove(&id)`
// when the same GPOS `LookupId` is added to both `abvm` and `blwm`.
#[test]
fn feature_builder_shared_gpos_lookup_across_mark_features() {
    struct SharedLookup;
    impl FeatureProvider for SharedLookup {
        fn add_features(&self, builder: &mut FeatureBuilder) {
            let lookup = PendingLookup::new(vec![PairPosBuilder::default()], LookupFlag::empty(), None);
            let id = builder.add_lookup(lookup);
            builder.add_to_default_language_systems(Tag::new(b"abvm"), &[id]);
            builder.add_to_default_language_systems(Tag::new(b"blwm"), &[id]);
        }
    }

    let glyphs = simple_glyph_map();
    let provider = SharedLookup;
    let _ = Compiler::<SharedLookup, NopVariationInfo>::new("root.fea", &glyphs)
        .with_feature_writer(&provider)
        .with_resolver(|_: &Path| Ok(Arc::from("")))
        .compile();
}

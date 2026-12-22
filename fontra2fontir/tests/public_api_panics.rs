use std::fs;
use std::path::Path;

use fontdrasil::orchestration::Access;
use fontir::{
    orchestration::{Context, Flags},
    source::Source,
};
use fontra2fontir::source::FontraIrSource;
use tempfile::TempDir;

fn write_minimal_fontra(dir: &Path, font_data_json: &str, glyph_info_csv: &str) {
    fs::write(dir.join("font-data.json"), font_data_json).unwrap();
    fs::write(dir.join("glyph-info.csv"), glyph_info_csv).unwrap();
    fs::create_dir_all(dir.join("glyphs")).unwrap();
}

// fontra2fontir/src/toir.rs:89 — `local_axis_tag` panics with `.expect("index fits in three digits")`
// when a glyph defines more than 1000 glyph-local axes (index 1000 formats to "V1000", 5 bytes).
#[test]
fn local_axis_tag_panics_with_over_1000_glyph_axes() {
    let dir = TempDir::new().unwrap();
    write_minimal_fontra(dir.path(), "{}", "glyph name;code points\n.notdef;\n");

    let axes: Vec<String> = (0..1001)
        .map(|i| format!(r#"{{"name":"a{i}","minValue":0,"defaultValue":0,"maxValue":1}}"#))
        .collect();
    let glyph_json = format!(
        r#"{{"name":".notdef","axes":[{}],"sources":[],"layers":{{}}}}"#,
        axes.join(",")
    );
    fs::write(dir.path().join("glyphs/%2Enotdef.json"), glyph_json).unwrap();

    let source = FontraIrSource::new(dir.path()).unwrap();
    let context = Context::new_root(Flags::empty()).copy_for_work(Access::All, Access::All);
    let _ = source.create_static_metadata_work().unwrap().exec(&context);
}

// fontra2fontir/src/toir.rs:1010 — `normalize_glyph_axis_value` calls `value.clamp(min, max)`
// which panics when a glyph axis shadows a font axis and has `minValue > maxValue`
// (`glyph_axes()` skips range validation for glyph axes sharing a font axis name).
#[test]
fn shadowing_glyph_axis_with_min_above_max_panics_in_clamp() {
    let dir = TempDir::new().unwrap();
    let font_data = r#"{
        "axes": {
            "axes": [{
                "name": "Weight",
                "label": "Weight",
                "tag": "wght",
                "minValue": 100,
                "defaultValue": 400,
                "maxValue": 900
            }]
        }
    }"#;
    write_minimal_fontra(dir.path(), font_data, "glyph name;code points\n.notdef;\n");

    let glyph_json = r#"{
        "name": ".notdef",
        "axes": [{"name": "Weight", "minValue": 100, "defaultValue": 50, "maxValue": 0}],
        "sources": [{"name": "default", "layerName": "fg", "location": {"Weight": 50}}],
        "layers": {"fg": {"glyph": {"xAdvance": 500}}}
    }"#;
    fs::write(dir.path().join("glyphs/%2Enotdef.json"), glyph_json).unwrap();

    let source = FontraIrSource::new(dir.path()).unwrap();
    let context = Context::new_root(Flags::empty()).copy_for_work(Access::All, Access::All);
    source
        .create_static_metadata_work()
        .unwrap()
        .exec(&context)
        .unwrap();
    source
        .create_global_metric_work()
        .unwrap()
        .exec(&context)
        .unwrap();
    for work in source.create_glyph_ir_work().unwrap() {
        let _ = work.exec(&context);
    }
}

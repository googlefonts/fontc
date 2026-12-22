use std::fs;
use std::path::Path;

use fontdrasil::{
    coords::{NormalizedCoord, NormalizedLocation},
    orchestration::Access,
    types::Axes,
};
use fontir::{
    orchestration::{Context, Flags},
    source::Source,
};
use norad::designspace;
use tempfile::TempDir;
use ufo2fontir::{
    source::DesignSpaceIrSource,
    toir::{master_locations, to_ir_axis},
};
use write_fonts::types::Tag;

fn write_minimal_ufo(ufo_dir: &Path, fontinfo_plist: &str, glyph_a_glif: &str) {
    fs::create_dir_all(ufo_dir.join("glyphs")).unwrap();
    fs::write(
        ufo_dir.join("metainfo.plist"),
        r#"<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
    <key>creator</key><string>test</string>
    <key>formatVersion</key><integer>3</integer>
</dict></plist>"#,
    )
    .unwrap();
    fs::write(
        ufo_dir.join("layercontents.plist"),
        r#"<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><array>
    <array><string>public.default</string><string>glyphs</string></array>
</array></plist>"#,
    )
    .unwrap();
    fs::write(ufo_dir.join("fontinfo.plist"), fontinfo_plist).unwrap();
    fs::write(
        ufo_dir.join("glyphs/contents.plist"),
        r#"<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
    <key>a</key><string>a.glif</string>
</dict></plist>"#,
    )
    .unwrap();
    fs::write(ufo_dir.join("glyphs/a.glif"), glyph_a_glif).unwrap();
}

const MINIMAL_FONTINFO: &str = r#"<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
    <key>unitsPerEm</key><integer>1000</integer>
</dict></plist>"#;

const MINIMAL_GLIF: &str = r#"<?xml version="1.0" encoding="UTF-8"?>
<glyph name="a" format="2">
    <advance width="500"/>
</glyph>"#;

// ufo2fontir/src/toir.rs:251 — `master_locations` calls `s.name.clone().unwrap()`,
// panicking when a `designspace::Source` has `name: None`.
#[test]
fn master_locations_panics_on_unnamed_source() {
    let axes = Axes::new(vec![]);
    let source = designspace::Source {
        name: None,
        ..Default::default()
    };
    let _ = master_locations(&axes, [&source]);
}

// ufo2fontir/src/toir.rs:269 — `to_ir_axis` calls `axis.minimum.unwrap()`,
// panicking when a `designspace::Axis` omits `minimum` (e.g., discrete axis).
#[test]
fn to_ir_axis_panics_when_minimum_is_none() {
    let axis = designspace::Axis {
        name: "Weight".into(),
        tag: "wght".into(),
        minimum: None,
        default: 400.0,
        maximum: Some(900.0),
        ..Default::default()
    };
    let _ = to_ir_axis(&axis);
}

// ufo2fontir/src/toir.rs:271 — `to_ir_axis` calls `axis.maximum.unwrap()`,
// panicking when a `designspace::Axis` omits `maximum`.
#[test]
fn to_ir_axis_panics_when_maximum_is_none() {
    let axis = designspace::Axis {
        name: "Weight".into(),
        tag: "wght".into(),
        minimum: Some(100.0),
        default: 400.0,
        maximum: None,
        ..Default::default()
    };
    let _ = to_ir_axis(&axis);
}

// ufo2fontir/src/toir.rs:341 — `to_ir_glyph` calls `anchor.name.as_ref().unwrap()`,
// panicking when a UFO glyph contains an unnamed `<anchor>` element.
#[test]
fn unnamed_anchor_in_ufo_glyph_panics() {
    let dir = TempDir::new().unwrap();
    let ufo = dir.path().join("Test.ufo");
    let glif_with_unnamed_anchor = r#"<?xml version="1.0" encoding="UTF-8"?>
<glyph name="a" format="2">
    <advance width="500"/>
    <anchor x="100" y="200"/>
</glyph>"#;
    write_minimal_ufo(&ufo, MINIMAL_FONTINFO, glif_with_unnamed_anchor);

    let source = DesignSpaceIrSource::new(&ufo, None).unwrap();
    let context = Context::new_root(Flags::empty()).copy_for_work(Access::All, Access::All);
    source
        .create_static_metadata_work()
        .unwrap()
        .exec(&context)
        .unwrap();
    for work in source.create_glyph_ir_work().unwrap() {
        let _ = work.exec(&context);
    }
}

// ufo2fontir/src/source.rs:241 — `load_designspace` calls
// `designspace_or_ufo.file_name().and_then(OsStr::to_str).unwrap()`,
// panicking on a non-UTF-8 path with a `.ufo` extension.
#[cfg(unix)]
#[test]
fn non_utf8_ufo_path_panics_in_load_designspace() {
    use std::ffi::OsStr;
    use std::os::unix::ffi::OsStrExt;

    let path = Path::new(OsStr::from_bytes(b"\xff.ufo"));
    let _ = DesignSpaceIrSource::new(path, None);
}

// ufo2fontir/src/source.rs:1218 — `names()` calls `nr.name_id.try_into().unwrap()` (also lines 1221-1223
// for platform/encoding/language IDs), panicking when `openTypeNameRecords` contains an ID > `u16::MAX`.
#[test]
fn open_type_name_record_id_overflow_panics() {
    let dir = TempDir::new().unwrap();
    let ufo = dir.path().join("Test.ufo");
    let fontinfo = r#"<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
    <key>unitsPerEm</key><integer>1000</integer>
    <key>openTypeNameRecords</key>
    <array><dict>
        <key>nameID</key><integer>70000</integer>
        <key>platformID</key><integer>3</integer>
        <key>encodingID</key><integer>1</integer>
        <key>languageID</key><integer>1033</integer>
        <key>string</key><string>overflow</string>
    </dict></array>
</dict></plist>"#;
    write_minimal_ufo(&ufo, fontinfo, MINIMAL_GLIF);

    let source = DesignSpaceIrSource::new(&ufo, None).unwrap();
    let context = Context::new_root(Flags::empty()).copy_for_work(Access::All, Access::All);
    let _ = source.create_static_metadata_work().unwrap().exec(&context);
}

// ufo2fontir/src/source.rs:1366 — `StaticMetadataWork::exec` computes `1 << e` on `u16`,
// panicking with shift overflow when `openTypeOS2Selection` contains a bit index >= 16.
#[test]
fn os2_selection_bit_out_of_range_panics_with_shift_overflow() {
    let dir = TempDir::new().unwrap();
    let ufo = dir.path().join("Test.ufo");
    let fontinfo = r#"<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
    <key>unitsPerEm</key><integer>1000</integer>
    <key>openTypeOS2Selection</key>
    <array><integer>16</integer></array>
</dict></plist>"#;
    write_minimal_ufo(&ufo, fontinfo, MINIMAL_GLIF);

    let source = DesignSpaceIrSource::new(&ufo, None).unwrap();
    let context = Context::new_root(Flags::empty()).copy_for_work(Access::All, Access::All);
    let _ = source.create_static_metadata_work().unwrap().exec(&context);
}

// ufo2fontir/src/source.rs:1437 — `StaticMetadataWork::exec` computes `1_u16 << *e`,
// panicking with shift overflow when `openTypeOS2Type` contains a bit index >= 16.
#[test]
fn os2_type_bit_out_of_range_panics_with_shift_overflow() {
    let dir = TempDir::new().unwrap();
    let ufo = dir.path().join("Test.ufo");
    let fontinfo = r#"<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
    <key>unitsPerEm</key><integer>1000</integer>
    <key>openTypeOS2Type</key>
    <array><integer>16</integer></array>
</dict></plist>"#;
    write_minimal_ufo(&ufo, fontinfo, MINIMAL_GLIF);

    let source = DesignSpaceIrSource::new(&ufo, None).unwrap();
    let context = Context::new_root(Flags::empty()).copy_for_work(Access::All, Access::All);
    let _ = source.create_static_metadata_work().unwrap().exec(&context);
}

// ufo2fontir/src/source.rs:1482 — `StaticMetadataWork::exec` computes `1 << i` on `u16`,
// panicking with shift overflow when `openTypeHeadFlags` contains a bit index >= 16.
#[test]
fn head_flags_bit_out_of_range_panics_with_shift_overflow() {
    let dir = TempDir::new().unwrap();
    let ufo = dir.path().join("Test.ufo");
    let fontinfo = r#"<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
    <key>unitsPerEm</key><integer>1000</integer>
    <key>openTypeHeadFlags</key>
    <array><integer>16</integer></array>
</dict></plist>"#;
    write_minimal_ufo(&ufo, fontinfo, MINIMAL_GLIF);

    let source = DesignSpaceIrSource::new(&ufo, None).unwrap();
    let context = Context::new_root(Flags::empty()).copy_for_work(Access::All, Access::All);
    let _ = source.create_static_metadata_work().unwrap().exec(&context);
}

// ufo2fontir/src/source.rs:2172 — `KerningInstanceWork::exec` calls `.find(...).unwrap()`,
// panicking when invoked with a `NormalizedLocation` that does not match any source.
#[test]
fn kerning_instance_work_panics_for_unknown_location() {
    let dir = TempDir::new().unwrap();
    let ufo = dir.path().join("Test.ufo");
    write_minimal_ufo(&ufo, MINIMAL_FONTINFO, MINIMAL_GLIF);

    let source = DesignSpaceIrSource::new(&ufo, None).unwrap();
    let context = Context::new_root(Flags::empty()).copy_for_work(Access::All, Access::All);
    source
        .create_static_metadata_work()
        .unwrap()
        .exec(&context)
        .unwrap();
    let glyph_order = context.preliminary_glyph_order.get().as_ref().clone();
    context.glyph_order.set(glyph_order);

    let mut unknown_loc = NormalizedLocation::new();
    unknown_loc.insert(Tag::new(b"wght"), NormalizedCoord::new(0.5));
    let _ = source
        .create_kerning_instance_ir_work(unknown_loc)
        .unwrap()
        .exec(&context);
}

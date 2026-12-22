use fontir::{
    orchestration::{Context, Flags},
    source::Source,
};
use glyphs_reader::Font;
use glyphs2fontir::source::{GlyphsIrSource, names};
use write_fonts::tables::os2::SelectionFlags;

// glyphs2fontir/src/toir.rs:195 — to_ir_axis unwraps axis_values.iter().min()
// when a font defines axes but has no masters.
#[test]
fn ir_axis_empty_masters() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        axes = ({ name = Weight; tag = wght; });
    }"#;
    let _ = GlyphsIrSource::new_from_memory(glyphs, None);
}

// glyphs2fontir/src/toir.rs:412 — varying_axes indexes font.masters[0]
// without checking that masters is non-empty when an instance name is requested.
#[test]
fn varying_axes_empty_masters_with_instance() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        axes = ({ name = Weight; tag = wght; });
    }"#;
    let _ = GlyphsIrSource::new_from_memory(glyphs, Some("Regular"));
}

// glyphs2fontir/src/toir.rs:413 — varying_axes indexes m.axes_values[idx]
// without bounds checking when a master has fewer axesValues than axes.
#[test]
fn varying_axes_short_master_axes_values() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        axes = ({ name = Weight; tag = wght; });
        fontMaster = (
            { id = "m01"; name = Regular; axesValues = (100); },
            { id = "m02"; name = Bold; axesValues = (); }
        );
    }"#;
    let _ = GlyphsIrSource::new_from_memory(glyphs, Some("Regular"));
}

// glyphs2fontir/src/toir.rs:590 — FontInfo::new calls font.default_master()
// when a static font (no axes) has no masters.
#[test]
fn font_info_no_masters_no_axes() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
    }"#;
    let _ = GlyphsIrSource::new_from_memory(glyphs, None);
}

// glyphs2fontir/src/toir.rs:1036 — split_colrv1_glyph slices old_layer.shapes[run.start..run.end]
// without checking that non-default layers have as many shapes as the default layer.
#[test]
fn colrv1_mismatched_layer_shape_counts() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        axes = ({ name = Weight; tag = wght; });
        fontMaster = (
            { id = "m01"; name = Regular; axesValues = (100); },
            { id = "m02"; name = Bold; axesValues = (700); }
        );
        glyphs = ({
            glyphname = a;
            layers = (
                {
                    layerId = "m01";
                    width = 500;
                    attr = { color = 1; };
                    shapes = (
                        {
                            closed = 1;
                            nodes = ((0,0,l),(100,0,l),(100,100,l));
                            attr = { fillColor = (255, 0, 0, 255); };
                        },
                        {
                            closed = 1;
                            nodes = ((0,0,l),(50,0,l),(50,50,l));
                            attr = { fillColor = (0, 255, 0, 255); };
                        }
                    );
                },
                {
                    layerId = "m02";
                    width = 500;
                    attr = { color = 1; };
                    shapes = ();
                }
            );
        });
    }"#;
    let _ = GlyphsIrSource::new_from_memory(glyphs, None);
}

// glyphs2fontir/src/toir.rs:1218 — paint_from_attributes indexes gradient.start[0] / [1]
// without checking length.
#[test]
fn colrv1_gradient_missing_start() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({
                layerId = "m01";
                width = 500;
                attr = { color = 1; };
                shapes = ({
                    closed = 1;
                    nodes = ((0,0,l),(100,0,l),(100,100,l));
                    attr = {
                        gradient = {
                            colors = (
                                ((255, 0, 0, 255), 0),
                                ((0, 0, 255, 255), 1)
                            );
                            start = ();
                            end = (1, 1);
                        };
                    };
                });
            });
        });
    }"#;
    let source = GlyphsIrSource::new_from_memory(glyphs, None).unwrap();
    let context = Context::new_root(Flags::default());
    let work = source.create_color_glyphs_work().unwrap();
    let _ = work.exec(&context);
}

// glyphs2fontir/src/toir.rs:1219 — paint_from_attributes indexes gradient.end[0] / [1]
// without checking length.
#[test]
fn colrv1_gradient_missing_end() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({
                layerId = "m01";
                width = 500;
                attr = { color = 1; };
                shapes = ({
                    closed = 1;
                    nodes = ((0,0,l),(100,0,l),(100,100,l));
                    attr = {
                        gradient = {
                            colors = (
                                ((255, 0, 0, 255), 0),
                                ((0, 0, 255, 255), 1)
                            );
                            start = (0, 0);
                            end = ();
                        };
                    };
                });
            });
        });
    }"#;
    let source = GlyphsIrSource::new_from_memory(glyphs, None).unwrap();
    let context = Context::new_root(Flags::default());
    let work = source.create_color_glyphs_work().unwrap();
    let _ = work.exec(&context);
}

// glyphs2fontir/src/source.rs:334 — ExportStyle::new eagerly evaluates font.default_master()
// in Option::map_or even when an export Instance is provided, panicking if font.masters is empty.
#[test]
fn names_with_empty_masters() {
    let mut font = Font::load_from_string(
        r#"{
            .formatVersion = 3;
            unitsPerEm = 1000;
            fontMaster = ({ id = "m01"; name = Regular; });
            instances = ({ name = Regular; });
        }"#,
    )
    .unwrap();
    font.masters.clear();
    let instance = font.instances[0].clone();
    let _ = names(&font, Some(&instance), SelectionFlags::REGULAR);
}

// glyphs2fontir/src/source.rs:1536 — FeatureWork::exec calls path.canonicalize().expect(...)
// which panics if the source file no longer exists when feature work executes.
#[test]
fn feature_work_deleted_source_file() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("temp.glyphs");
    std::fs::write(
        &path,
        r#"{
            .formatVersion = 3;
            unitsPerEm = 1000;
            fontMaster = ({ id = "m01"; name = Regular; });
        }"#,
    )
    .unwrap();
    let source = GlyphsIrSource::new(&path, None, &[]).unwrap();
    std::fs::remove_file(&path).unwrap();
    let context = Context::new_root(Flags::default());
    let work = source.create_feature_ir_work().unwrap();
    let _ = work.exec(&context);
}

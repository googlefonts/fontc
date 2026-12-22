use glyphs_reader::Font;

#[test]
#[should_panic]
fn default_master_panics_without_font_master() {
    let glyphs = r#"{
.appVersion = "3188";
.formatVersion = 3;
unitsPerEm = 1000;
glyphs = (
{
glyphname = a;
}
);
}"#;
    let font = Font::load_from_string(glyphs).expect("font without fontMaster loads");
    let _ = font.default_master();
}

// Note: `Font::align_bracket_layers()` cannot be made to panic on a dangling/missing
// component glyph via `Font::load_from_string`: `depth_sorted_composite_glyphs()`
// delegates to `fontdrasil::util::depth_sort`, which places any glyph whose
// `layers` or `bracket_layers` reference a missing component into `unresolved` and
// omits it from `todo`, so the `self.glyphs.get(&comp.name).unwrap()` in
// `align_bracket_layers()` is skipped.

#[test]
#[should_panic(expected = "only 99 axes supported!")]
fn smart_component_panics_with_more_than_100_axes() {
    let mut parts_settings = String::new();
    for i in 0..101 {
        parts_settings.push_str(&format!(
            "{{ name = a{i:03}; bottomValue = 0; topValue = 100; }},\n"
        ));
    }
    let glyphs = format!(
        r#"{{
.appVersion = "3188";
.formatVersion = 3;
unitsPerEm = 1000;
fontMaster = (
{{
id = m01;
}}
);
glyphs = (
{{
glyphname = _part.smart;
partsSettings = (
{parts_settings}
);
layers = (
{{
layerId = m01;
partSelection = {{
a000 = 1;
}};
width = 500;
}},
{{
associatedMasterId = m01;
layerId = m01_alt;
partSelection = {{
a000 = 2;
}};
width = 500;
}}
);
}},
{{
glyphname = a;
layers = (
{{
layerId = m01;
shapes = (
{{
ref = _part.smart;
}}
);
width = 500;
}}
);
}}
);
}}"#
    );
    let _ = Font::load_from_string(&glyphs);
}

#[test]
#[should_panic]
fn smart_component_panics_with_inverted_axis_range() {
    let glyphs = r#"{
.appVersion = "3188";
.formatVersion = 3;
unitsPerEm = 1000;
fontMaster = (
{
id = m01;
}
);
glyphs = (
{
glyphname = _part.smart;
partsSettings = (
{
name = width;
bottomValue = 100;
topValue = 0;
}
);
layers = (
{
layerId = m01;
partSelection = {
width = 1;
};
width = 500;
},
{
associatedMasterId = m01;
layerId = m01_alt;
partSelection = {
width = 2;
};
width = 500;
}
);
},
{
glyphname = a;
layers = (
{
layerId = m01;
shapes = (
{
ref = _part.smart;
}
);
width = 500;
}
);
}
);
}"#;
    let _ = Font::load_from_string(glyphs);
}

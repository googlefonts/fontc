use glyphs_reader::{Font, Path};

// glyphs-reader/src/plist.rs:940 — FromPlist for Affine slices &raw[1..raw.len() - 1]
// without checking raw.len() >= 2, panicking on short transform strings.
#[test]
fn affine_transform_too_short() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = (
            { glyphname = a; layers = ({ layerId = "m01"; width = 500; }); },
            {
                glyphname = b;
                layers = ({
                    layerId = "m01";
                    width = 500;
                    components = ({ name = a; transform = ""; });
                });
            }
        );
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/plist.rs:941 — FromPlist for Affine calls `.parse().unwrap()`
// on transform coordinates, panicking on non-numeric values.
#[test]
fn affine_transform_invalid_float() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = (
            { glyphname = a; layers = ({ layerId = "m01"; width = 500; }); },
            {
                glyphname = b;
                layers = ({
                    layerId = "m01";
                    width = 500;
                    components = ({ name = a; transform = "{bad, 0, 0, 1, 0, 0}"; });
                });
            }
        );
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/plist.rs:943 — FromPlist for Affine indexes coords[0..6]
// without checking length, panicking when fewer than 6 numbers are present.
#[test]
fn affine_transform_too_few_coords() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = (
            { glyphname = a; layers = ({ layerId = "m01"; width = 500; }); },
            {
                glyphname = b;
                layers = ({
                    layerId = "m01";
                    width = 500;
                    components = ({ name = a; transform = "{1, 0}"; });
                });
            }
        );
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:1921 — RawLayer::v2_to_v3_attributes slices
// &self.name[start..=end] without checking start <= end, panicking if '}' precedes '{'.
#[test]
fn v2_layer_name_reversed_braces() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({ layerId = "m01"; name = "a}b{"; width = 500; });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:2374 — parse_node_from_string unwraps parsing x coordinate.
#[test]
fn v2_node_invalid_x() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({
                layerId = "m01";
                width = 500;
                paths = ({ closed = 1; nodes = ("bad 0 LINE"); });
            });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:2375 — parse_node_from_string unwraps y coordinate.
#[test]
fn v2_node_missing_y() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({
                layerId = "m01";
                width = 500;
                paths = ({ closed = 1; nodes = ("0"); });
            });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:2377 — parse_node_from_string unwraps missing node type.
#[test]
fn v2_node_missing_type() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({
                layerId = "m01";
                width = 500;
                paths = ({ closed = 1; nodes = ("0 0"); });
            });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:2382 — parse_node_from_string unwraps parsing node type.
#[test]
fn v2_node_invalid_type() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({
                layerId = "m01";
                width = 500;
                paths = ({ closed = 1; nodes = ("0 0 INVALID"); });
            });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:2468 — Path::rotate_left panics when delta > nodes.len().
#[test]
fn path_rotate_left_out_of_bounds() {
    let mut path = Path::new(true);
    path.rotate_left(1);
}

// glyphs-reader/src/font.rs:3154 — parse_codepoint_str unwraps u32::from_str_radix.
#[test]
fn glyph_invalid_unicode() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            unicode = "ZZZZ";
            layers = ({ layerId = "m01"; width = 500; });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:3292 — user_to_design_from_axis_location indexes
// master.axes_values[idx] without bounds checking when axesValues is shorter than axes.
#[test]
fn master_axis_location_missing_axes_values() {
    let glyphs = r#"{
        .formatVersion = 3;
        axes = ({ name = Weight; tag = wght; });
        fontMaster = ({
            id = "m01";
            name = Regular;
            customParameters = ({
                name = "Axis Location";
                value = ({ Axis = Weight; Location = 400; });
            });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:3622 — TryFrom<RawShape> asserts !glyph_name.is_empty().
#[test]
fn component_empty_glyph_name() {
    let glyphs = r#"{
        .formatVersion = 3;
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({
                layerId = "m01";
                width = 500;
                shapes = ({ ref = ""; });
            });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:3742 — RawLayer::try_into unwraps Point::parse_plist on v2 anchor position.
#[test]
fn v2_anchor_invalid_position() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({
                layerId = "m01";
                width = 500;
                anchors = ({ name = top; position = "bad"; });
            });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:3755 — RawLayer::try_into asserts attributes.axis_rules.is_empty()
// for a v2 bracket layer when attr.axisRules is also present.
#[test]
fn v2_bracket_layer_with_axis_rules_attr() {
    let glyphs = r#"{
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({
                layerId = "l01";
                associatedMasterId = "m01";
                name = "Regular [100]";
                width = 500;
                attr = { axisRules = ({ min = 50; }); };
            });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:4202 — Instance::new indexes value.axes_values[axis_index]
// without bounds checking when an instance has Axis Location but fewer axesValues than axes.
#[test]
fn instance_axis_location_missing_axes_values() {
    let glyphs = r#"{
        .formatVersion = 3;
        axes = ({ name = Weight; tag = wght; });
        fontMaster = ({ id = "m01"; name = Regular; axesValues = (100); });
        instances = ({
            name = Regular;
            customParameters = ({
                name = "Axis Location";
                value = ({ Axis = Weight; Location = 400; });
            });
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:4260 — Instance::new unwraps u16::from_str on widthClass
// after normalize_instance_classes only validated f64::from_str.
#[test]
fn instance_non_u16_width_class() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        axes = ({ name = Width; tag = wdth; });
        fontMaster = ({ id = "m01"; name = Regular; axesValues = (100); });
        instances = ({
            name = Regular;
            axesValues = (100);
            widthClass = "5.5";
        });
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/font.rs:4663 — Font::default_palette indexes p[0] when color_palettes is empty.
#[test]
fn font_default_palette_empty() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        fontMaster = ({ id = "m01"; name = Regular; });
        customParameters = ({ name = "Color Palettes"; value = (); });
    }"#;
    let font = Font::load_from_string(glyphs).unwrap();
    let _ = font.default_palette();
}

// glyphs-reader/src/font.rs:666 — Layer::bracket_info asserts !axis_rules.is_empty(),
// panicking when Font::align_bracket_layers encounters a bracket layer with empty axis_rules.
#[test]
fn align_bracket_layers_empty_axis_rules() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = ({
            glyphname = a;
            layers = ({ layerId = "m01"; width = 500; });
        });
    }"#;
    let mut font = Font::load_from_string(glyphs).unwrap();
    font.glyphs
        .get_mut("a")
        .unwrap()
        .bracket_layers
        .push(glyphs_reader::Layer::default());
    font.align_bracket_layers();
}

// glyphs-reader/src/font.rs:4932 — Font::default_master indexes self.masters[self.default_master_idx]
// without checking that masters is non-empty.
#[test]
fn font_default_master_empty() {
    let font = Font::default();
    let _ = font.default_master();
}

// glyphs-reader/src/font.rs:4983 — Font::apply_instance_parameters indexes self.instances[index]
// without bounds checking.
#[test]
fn font_apply_instance_parameters_out_of_bounds() {
    let mut font = Font::default();
    font.apply_instance_parameters(0);
}

// glyphs-reader/src/smart_components.rs:247 — axes_for_glyph panics with
// "only 99 axes supported!" when a smart component defines > 100 partsSettings axes.
#[test]
fn smart_component_too_many_axes() {
    let mut parts_settings = String::new();
    for i in 0..101 {
        parts_settings.push_str(&format!(
            "{{ bottomName = Min; bottomValue = 0; name = ax{i}; topName = Max; topValue = 100; }},"
        ));
    }
    let glyphs = format!(
        r#"{{
        .formatVersion = 3;
        unitsPerEm = 1000;
        fontMaster = ({{ id = "m01"; name = Regular; }});
        glyphs = (
            {{
                glyphname = _part.smart;
                partsSettings = ({parts_settings});
                layers = (
                    {{
                        layerId = "m01";
                        width = 500;
                        partSelection = {{ ax0 = 1; }};
                        shapes = ({{ closed = 1; nodes = ((0,0,l),(100,0,l),(100,100,l)); }});
                    }},
                    {{
                        layerId = "l02";
                        associatedMasterId = "m01";
                        width = 500;
                        partSelection = {{ ax0 = 2; }};
                        shapes = ({{ closed = 1; nodes = ((0,0,l),(200,0,l),(200,200,l)); }});
                    }}
                );
            }},
            {{
                glyphname = a;
                layers = ({{
                    layerId = "m01";
                    width = 500;
                    shapes = ({{ ref = _part.smart; piece = {{ ax0 = 50; }}; }});
                }});
            }}
        );
    }}"#
    );
    let _ = Font::load_from_string(&glyphs);
}

// glyphs-reader/src/smart_components.rs:351 — normalize_value_with_extrapolation asserts
// lower <= default, panicking when bottomValue > topValue and default pole is Max.
#[test]
fn smart_component_inverted_axis_range_max_default() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = (
            {
                glyphname = _part.smart;
                partsSettings = ({
                    bottomName = Min; bottomValue = 100;
                    name = width;
                    topName = Max; topValue = 0;
                });
                layers = (
                    {
                        layerId = "m01";
                        width = 500;
                        partSelection = { width = 2; };
                        shapes = ({ closed = 1; nodes = ((0,0,l),(100,0,l),(100,100,l)); });
                    },
                    {
                        layerId = "l02";
                        associatedMasterId = "m01";
                        width = 500;
                        partSelection = { width = 1; };
                        shapes = ({ closed = 1; nodes = ((0,0,l),(200,0,l),(200,200,l)); });
                    }
                );
            },
            {
                glyphname = a;
                layers = ({
                    layerId = "m01";
                    width = 500;
                    shapes = ({ ref = _part.smart; piece = { width = 50; }; });
                });
            }
        );
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/smart_components.rs:352 — normalize_value_with_extrapolation asserts
// default <= upper, panicking when bottomValue > topValue and default pole is Min.
#[test]
fn smart_component_inverted_axis_range_min_default() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = (
            {
                glyphname = _part.smart;
                partsSettings = ({
                    bottomName = Min; bottomValue = 100;
                    name = width;
                    topName = Max; topValue = 0;
                });
                layers = (
                    {
                        layerId = "m01";
                        width = 500;
                        partSelection = { width = 1; };
                        shapes = ({ closed = 1; nodes = ((0,0,l),(100,0,l),(100,100,l)); });
                    },
                    {
                        layerId = "l02";
                        associatedMasterId = "m01";
                        width = 500;
                        partSelection = { width = 2; };
                        shapes = ({ closed = 1; nodes = ((0,0,l),(200,0,l),(200,200,l)); });
                    }
                );
            },
            {
                glyphname = a;
                layers = ({
                    layerId = "m01";
                    width = 500;
                    shapes = ({ ref = _part.smart; piece = { width = 50; }; });
                });
            }
        );
    }"#;
    let _ = Font::load_from_string(glyphs);
}

// glyphs-reader/src/corner_components.rs:451 — Path::reverse_direction calls
// self.nodes.rotate_left(1) on an empty closed path inside a flipped corner component.
#[test]
fn flipped_corner_component_empty_closed_path() {
    let glyphs = r#"{
        .formatVersion = 3;
        unitsPerEm = 1000;
        fontMaster = ({ id = "m01"; name = Regular; });
        glyphs = (
            {
                glyphname = _corner.empty;
                layers = ({
                    layerId = "m01";
                    width = 500;
                    shapes = (
                        { closed = 0; nodes = ((0,0,l),(50,0,l),(50,50,l)); },
                        { closed = 1; nodes = (); }
                    );
                });
            },
            {
                glyphname = a;
                layers = ({
                    layerId = "m01";
                    width = 500;
                    shapes = ({
                        closed = 1;
                        nodes = ((0,0,l),(200,0,l),(200,200,l),(0,200,l));
                    });
                    hints = ({
                        name = _corner.empty;
                        origin = (0, 0);
                        scale = (-1, 1);
                        type = Corner;
                    });
                });
            }
        );
    }"#;
    let _ = Font::load_from_string(glyphs);
}

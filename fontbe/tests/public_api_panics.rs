//! Integration tests exposing reachable panics in `fontbe`'s public API.
//!
//! Each test intentionally omits `#[should_panic]` so that panics surface as
//! test failures and turn green once the corresponding panic site is hardened.

use std::collections::{BTreeMap, HashMap, HashSet};

use fea_rs::compile::{FeatureKey, PendingLookup};
use fontbe::cmap::create_cmap_work;
use fontbe::cpal::create_cpal_work;
use fontbe::features::{
    FeatureCompilationWork, FeatureFirstPassWork, FeatureVariationsProvider,
    create_kern_segment_work, create_mark_work,
};
use fontbe::fvar::create_fvar_work;
use fontbe::glyphs::{create_glyf_loca_work, create_glyf_work};
use fontbe::hvar::create_hvar_work;
use fontbe::metrics_and_limits::create_metric_and_limit_work;
use fontbe::orchestration::{
    AllKerningPairs, Context as BeContext, FeaFirstPassOutput, FeaRsKerns, FeaRsMarks, Glyph,
    GvarFragment,
};
use fontbe::os2::create_os2_work;
use fontbe::stat::create_stat_work;
use fontbe::varc::create_varc_work;
use fontdrasil::coords::{
    CoordConverter, DesignCoord, DesignLocation, NormalizedCoord, NormalizedLocation, UserCoord,
};
use fontdrasil::orchestration::Access;
use fontdrasil::types::{Axis, GlyphName};
use fontdrasil::variations::{Tent, VariationRegion};
use fontir::ir::{
    Anchor, AnchorKind, ColorPalettes, ComponentTransform, Condition, ConditionSet, FeatureSources,
    FeaturesSource, GdefCategories, GlobalMetrics, GlobalMetricsBuilder, Glyph as IrGlyph,
    GlyphAnchors, GlyphInstance, GlyphLowering, GlyphOrder, KernSide as IrKernSide,
    MasterFeaSource, NameKey, Rule, StatAxis, StaticMetadata, Substitution, VariableFeature,
};
use fontir::orchestration::{Context as FeContext, Flags};
use kurbo::{Affine, BezPath, Point};
use ordered_float::OrderedFloat;
use smol_str::SmolStr;
use write_fonts::tables::glyf::{
    Anchor as GlyfAnchor, Bbox, Component, ComponentFlags, CompositeGlyph, Glyph as RawGlyph,
    Transform,
};
use write_fonts::tables::gvar::GlyphDelta;
use write_fonts::tables::head::Head;
use write_fonts::tables::hhea::Hhea;
use write_fonts::tables::hmtx::{Hmtx, LongMetric};
use write_fonts::types::{GlyphId16, NameId, Tag};

const WGHT: Tag = Tag::new(b"wght");
const WDTH: Tag = Tag::new(b"wdth");

fn make_axis(tag: Tag, name: &str, min: f64, default: f64, max: f64) -> Axis {
    let mut mappings = Vec::new();
    if min < default {
        mappings.push((UserCoord::new(min), DesignCoord::new(min)));
    }
    mappings.push((UserCoord::new(default), DesignCoord::new(default)));
    if max > default {
        mappings.push((UserCoord::new(max), DesignCoord::new(max)));
    }
    let default_idx = usize::from(min < default);
    Axis {
        name: name.to_string(),
        tag,
        min: UserCoord::new(min),
        default: UserCoord::new(default),
        max: UserCoord::new(max),
        hidden: false,
        converter: CoordConverter::new(mappings, default_idx).unwrap(),
        localized_names: Default::default(),
    }
}

fn make_static_metadata(axes: Vec<Axis>, names: HashMap<NameKey, String>) -> StaticMetadata {
    let default_loc: NormalizedLocation = axes
        .iter()
        .map(|a| (a.tag, NormalizedCoord::new(0.0)))
        .collect();
    let mut locations = HashSet::new();
    locations.insert(default_loc);
    StaticMetadata::new(
        1000,
        names,
        axes,
        vec![],
        locations,
        None,
        0.0,
        None,
        false,
    )
    .unwrap()
}

fn make_rw_fe_context() -> FeContext {
    FeContext::new_root(Flags::empty()).copy_for_work(Access::All, Access::All)
}

fn make_rw_be_context(fe: &FeContext) -> BeContext {
    BeContext::new_root(Flags::empty(), None, None, false, fe)
        .copy_for_work(Access::All, Access::All)
}

fn make_glyph_order(names: &[&str]) -> GlyphOrder {
    let mut order = GlyphOrder::new();
    for name in names {
        order.insert(GlyphName::new(*name));
    }
    order
}

fn make_simple_ir_glyph(name: &str, codepoints: HashSet<u32>, width: f64) -> IrGlyph {
    let mut instances = HashMap::new();
    instances.insert(
        NormalizedLocation::new(),
        GlyphInstance {
            width,
            ..Default::default()
        },
    );
    IrGlyph::new(GlyphName::new(name), true, codepoints, instances).unwrap()
}

fn make_global_metrics(metadata: &StaticMetadata) -> GlobalMetrics {
    let mut builder = GlobalMetricsBuilder::new();
    builder.populate_defaults(metadata.default_location(), 1000, None, None, None, None);
    builder.build(&metadata.axes).unwrap()
}

fn make_empty_fea_first_pass(idx: usize) -> FeaFirstPassOutput {
    let glyph_map = fea_rs::GlyphMap::new([".notdef"]).unwrap();
    let (ast, _) = fea_rs::parse::parse_string("");
    let (compilation, _) = fea_rs::compile::compile::<
        fea_rs::compile::NopVariationInfo,
        fea_rs::compile::NopFeatureProvider,
    >(
        &ast,
        &glyph_map,
        None,
        None,
        fea_rs::Opts::new().compile_gpos(false),
    )
    .unwrap();
    FeaFirstPassOutput::new(idx, ast, compilation).unwrap()
}

// fontbe/src/cmap.rs:134 — `char::from_u32(*codepoint).expect(...)` panics on invalid Unicode scalar value.
#[test]
fn cmap_invalid_codepoint_panics() {
    let fe = make_rw_fe_context();
    fe.static_metadata
        .set(make_static_metadata(vec![], HashMap::new()));
    fe.glyph_order.set(make_glyph_order(&[".notdef", "bad"]));
    fe.glyphs
        .set(make_simple_ir_glyph(".notdef", HashSet::new(), 500.0));
    fe.glyphs
        .set(make_simple_ir_glyph("bad", HashSet::from([0xD800]), 500.0));
    let be = make_rw_be_context(&fe);

    let _ = create_cmap_work().exec(&be);
}

// fontbe/src/cpal.rs:59 — `colors.palettes[0].len()` panics with index out of bounds on empty palettes.
#[test]
fn cpal_empty_palettes_panics() {
    let fe = make_rw_fe_context();
    fe.colors.set(ColorPalettes { palettes: vec![] });
    let be = make_rw_be_context(&fe);

    let _ = create_cpal_work().exec(&be);
}

// fontbe/src/fvar.rs:44 — `reverse_names.get(name).unwrap()` panics when axis name is missing from static_metadata.names.
#[test]
fn fvar_missing_axis_name_panics() {
    let fe = make_rw_fe_context();
    let axis = make_axis(WGHT, "Weight", 400.0, 400.0, 700.0);
    let mut metadata = make_static_metadata(vec![axis], HashMap::new());
    metadata.names.clear();
    fe.static_metadata.set(metadata);
    let be = make_rw_be_context(&fe);

    let _ = create_fvar_work().exec(&be);
}

// fontbe/src/fvar.rs:48 — `.find(...).cloned().unwrap()` panics when axis name only exists under a reserved NameId (< 256).
#[test]
fn fvar_axis_name_only_reserved_id_panics() {
    let fe = make_rw_fe_context();
    let axis = make_axis(WGHT, "Weight", 400.0, 400.0, 700.0);
    let mut metadata = make_static_metadata(vec![axis], HashMap::new());
    metadata.names.clear();
    metadata
        .names
        .insert(NameKey::new(NameId::FAMILY_NAME), "Weight".to_string());
    fe.static_metadata.set(metadata);
    let be = make_rw_be_context(&fe);

    let _ = create_fvar_work().exec(&be);
}

// fontbe/src/stat.rs:144 — `reusable_names.get(axis.name.as_str()).expect(...)` panics when STAT axis name is not registered in names (>= 256).
#[test]
fn stat_missing_axis_name_panics() {
    let fe = make_rw_fe_context();
    let mut metadata = make_static_metadata(vec![], HashMap::new());
    metadata.misc.stat_axes.push(StatAxis {
        tag: WGHT,
        name: "Weight".to_string(),
        labels: vec![],
    });
    fe.static_metadata.set(metadata);
    let be = make_rw_be_context(&fe);

    let _ = create_stat_work().exec(&be);
}

// fontbe/src/os2.rs:320 — `unicode_range[idx as usize]` panics with index out of bounds when unicode_range_bits contains bit >= 128.
#[test]
fn os2_unicode_range_bit_out_of_bounds_panics() {
    let fe = make_rw_fe_context();
    let mut metadata = make_static_metadata(vec![], HashMap::new());
    metadata.misc.unicode_range_bits = Some(HashSet::from([128]));
    let metrics = make_global_metrics(&metadata);
    fe.static_metadata.set(metadata);
    fe.global_metrics.set(metrics);
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));
    fe.glyphs
        .set(make_simple_ir_glyph(".notdef", HashSet::new(), 500.0));
    let be = make_rw_be_context(&fe);
    be.hhea.set(Hhea {
        number_of_h_metrics: 1,
        ..Default::default()
    });
    be.hmtx.set(
        write_fonts::dump_table(&Hmtx::new(vec![LongMetric::new(500, 0)], vec![])).unwrap(),
    );

    let _ = create_os2_work().exec(&be);
}

// fontbe/src/os2.rs:473 — `codepage_range[idx as usize]` panics with index out of bounds when codepage_range_bits contains bit >= 64.
#[test]
fn os2_codepage_range_bit_out_of_bounds_panics() {
    let fe = make_rw_fe_context();
    let mut metadata = make_static_metadata(vec![], HashMap::new());
    metadata.misc.codepage_range_bits = Some(HashSet::from([64]));
    let metrics = make_global_metrics(&metadata);
    fe.static_metadata.set(metadata);
    fe.global_metrics.set(metrics);
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));
    fe.glyphs
        .set(make_simple_ir_glyph(".notdef", HashSet::new(), 500.0));
    let be = make_rw_be_context(&fe);
    be.hhea.set(Hhea {
        number_of_h_metrics: 1,
        ..Default::default()
    });
    be.hmtx.set(
        write_fonts::dump_table(&Hmtx::new(vec![LongMetric::new(500, 0)], vec![])).unwrap(),
    );

    let _ = create_os2_work().exec(&be);
}

// fontbe/src/metric_variations.rs:120 — `assert!(advances.keys().next().unwrap().is_default())` panics when a glyph has only a single non-default source.
#[test]
fn hvar_single_non_default_glyph_source_panics() {
    let fe = make_rw_fe_context();
    let axis = make_axis(WGHT, "Weight", 400.0, 400.0, 700.0);
    let metadata = make_static_metadata(vec![axis], HashMap::new());
    let metrics = make_global_metrics(&metadata);
    fe.static_metadata.set(metadata);
    fe.global_metrics.set(metrics);
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));

    let mut glyph = make_simple_ir_glyph(".notdef", HashSet::new(), 500.0);
    glyph.sources_mut().clear();
    let non_default: NormalizedLocation = [(WGHT, NormalizedCoord::new(1.0))].into_iter().collect();
    glyph.sources_mut().insert(
        non_default,
        GlyphInstance {
            width: 600.0,
            ..Default::default()
        },
    );
    fe.glyphs.set(glyph);
    let be = make_rw_be_context(&fe);

    let _ = create_hvar_work().exec(&be);
}

// fontbe/src/metrics_and_limits.rs:248 — `self.glyph_info.get(gid).unwrap()` panics when a composite glyph references a component GID absent from glyph_order.
#[test]
fn metrics_and_limits_missing_component_gid_panics() {
    let fe = make_rw_fe_context();
    let metadata = make_static_metadata(vec![], HashMap::new());
    let metrics = make_global_metrics(&metadata);
    fe.static_metadata.set(metadata);
    fe.global_metrics.set(metrics);
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));
    fe.glyphs
        .set(make_simple_ir_glyph(".notdef", HashSet::new(), 500.0));

    let be = make_rw_be_context(&fe);
    be.head.set(Head::default());
    let comp = Component::new(
        GlyphId16::new(99).into(),
        GlyfAnchor::Offset { x: 0, y: 0 },
        Transform::default(),
        ComponentFlags::default(),
    );
    let composite = CompositeGlyph::new(comp, Bbox::default());
    be.glyphs.set_unconditionally(Glyph {
        name: GlyphName::new(".notdef"),
        data: RawGlyph::Composite(composite),
    });

    let _ = create_metric_and_limit_work().exec(&be);
}

// fontbe/src/metrics_and_limits.rs:269 — `assert!(pending.len() < size_before, ...)` panics on cyclic composite glyph references.
#[test]
fn metrics_and_limits_cyclic_composite_panics() {
    let fe = make_rw_fe_context();
    let metadata = make_static_metadata(vec![], HashMap::new());
    let metrics = make_global_metrics(&metadata);
    fe.static_metadata.set(metadata);
    fe.global_metrics.set(metrics);
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));
    fe.glyphs
        .set(make_simple_ir_glyph(".notdef", HashSet::new(), 500.0));

    let be = make_rw_be_context(&fe);
    be.head.set(Head::default());
    // Self-referencing composite at GID 0
    let comp = Component::new(
        GlyphId16::new(0).into(),
        GlyfAnchor::Offset { x: 0, y: 0 },
        Transform::default(),
        ComponentFlags::default(),
    );
    let composite = CompositeGlyph::new(comp, Bbox::default());
    be.glyphs.set_unconditionally(Glyph {
        name: GlyphName::new(".notdef"),
        data: RawGlyph::Composite(composite),
    });

    let _ = create_metric_and_limit_work().exec(&be);
}

// fontbe/src/glyphs.rs:565 — `panic!("'{name}': unable to convert to quadratic ...")` panics when cubic-to-quadratic conversion fails (e.g. units_per_em == 0).
#[test]
fn glyphs_cubic_to_quadratic_failure_panics() {
    let fe = make_rw_fe_context();
    let mut metadata = make_static_metadata(vec![], HashMap::new());
    metadata.units_per_em = 0;
    let metrics = make_global_metrics(&metadata);
    fe.static_metadata.set(metadata);
    fe.global_metrics.set(metrics);
    fe.glyph_order.set(make_glyph_order(&["a"]));

    let mut path = BezPath::new();
    path.move_to((0.0, 0.0));
    path.curve_to((100.0, 300.0), (200.0, -300.0), (300.0, 0.0));
    path.close_path();
    let mut instances = HashMap::new();
    instances.insert(
        NormalizedLocation::new(),
        GlyphInstance {
            width: 500.0,
            contours: vec![path],
            ..Default::default()
        },
    );
    fe.glyphs
        .set(IrGlyph::new(GlyphName::new("a"), true, HashSet::new(), instances).unwrap());
    let be = make_rw_be_context(&fe);

    let _ = create_glyf_work(GlyphName::new("a")).exec(&be);
}

// fontbe/src/glyphs.rs:762 — `panic!("Only offset anchor is supported")` panics when a composite component uses a point anchor.
#[test]
fn glyf_loca_point_anchor_component_panics() {
    let fe = make_rw_fe_context();
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));
    let be = make_rw_be_context(&fe);
    let comp = Component::new(
        GlyphId16::new(0).into(),
        GlyfAnchor::Point {
            base: 0,
            component: 0,
        },
        Transform::default(),
        ComponentFlags::default(),
    );
    be.glyphs.set_unconditionally(Glyph {
        name: GlyphName::new(".notdef"),
        data: RawGlyph::Composite(CompositeGlyph::new(comp, Bbox::default())),
    });

    let _ = create_glyf_loca_work().exec(&be);
}

// fontbe/src/glyphs.rs:800 — `glyph_order.glyph_name(...).unwrap()` panics when a composite component GID is out of range of glyph_order.
#[test]
fn glyf_loca_component_gid_out_of_range_panics() {
    let fe = make_rw_fe_context();
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));
    let be = make_rw_be_context(&fe);
    let comp = Component::new(
        GlyphId16::new(99).into(),
        GlyfAnchor::Offset { x: 0, y: 0 },
        Transform::default(),
        ComponentFlags::default(),
    );
    be.glyphs.set_unconditionally(Glyph {
        name: GlyphName::new(".notdef"),
        data: RawGlyph::Composite(CompositeGlyph::new(comp, Bbox::default())),
    });

    let _ = create_glyf_loca_work().exec(&be);
}

// fontbe/src/orchestration.rs:324 — `region.get(axis).unwrap()` panics when GvarFragment::to_deltas is given an axis tag absent from the region.
#[test]
fn gvar_fragment_to_deltas_missing_axis_panics() {
    let mut region = VariationRegion::default();
    region.insert(
        WGHT,
        Tent::new(
            NormalizedCoord::new(0.0),
            NormalizedCoord::new(1.0),
            NormalizedCoord::new(1.0),
        ),
    );
    let fragment = GvarFragment {
        glyph_name: GlyphName::new("a"),
        deltas: vec![(region, vec![GlyphDelta::required(10, 0)])],
    };

    let _ = fragment.to_deltas(&[WGHT, WDTH]);
}

// fontbe/src/features.rs:578 — `all_features.get(self.idx).unwrap_or_else(|| panic!(...))` panics when FeatureFirstPassWork index is out of bounds.
#[test]
fn feature_first_pass_invalid_source_idx_panics() {
    let fe = make_rw_fe_context();
    fe.features
        .set(FeatureSources::single(FeaturesSource::Empty));
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));
    fe.static_metadata
        .set(make_static_metadata(vec![], HashMap::new()));
    let be = make_rw_be_context(&fe);

    let _ = FeatureFirstPassWork::create(5).exec(&be);
}

// fontbe/src/features.rs:494 — `asts.get(&idx).unwrap_or_else(|| panic!(...))` panics when per-master FEA sources lack a matching FeaFirstPassOutput.
#[test]
fn feature_compilation_missing_master_fea_ast_panics() {
    let fe = make_rw_fe_context();
    let axis = make_axis(WGHT, "Weight", 400.0, 400.0, 700.0);
    fe.static_metadata
        .set(make_static_metadata(vec![axis], HashMap::new()));
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));
    fe.gdef_categories.set(GdefCategories::default());
    fe.features.set(FeatureSources::new(vec![
        MasterFeaSource {
            source: FeaturesSource::Empty,
            locations: vec![DesignLocation::from(vec![(WGHT, DesignCoord::new(400.0))])],
        },
        MasterFeaSource {
            source: FeaturesSource::Empty,
            locations: vec![DesignLocation::from(vec![(WGHT, DesignCoord::new(700.0))])],
        },
    ]));

    let be = make_rw_be_context(&fe);
    // Provide AST 0 only; AST 1 is missing.
    be.fea_asts.set(make_empty_fea_first_pass(0));
    be.fea_rs_kerns.set(FeaRsKerns::default());
    be.fea_rs_marks.set(FeaRsMarks::default());

    let _ = FeatureCompilationWork::create().exec(&be);
}

// fontbe/src/features/feature_variations.rs:45 — `static_metadata.axis(&condition.axis).expect("checked already")` panics on unknown axis tag.
#[test]
fn feature_variations_unknown_axis_panics() {
    let metadata = make_static_metadata(vec![], HashMap::new());
    let glyph_order = make_glyph_order(&["a", "b"]);
    let var_feature = VariableFeature {
        features: vec![Tag::new(b"rvrn")],
        rules: vec![Rule {
            conditions: vec![ConditionSet::from_iter([Condition::new(
                WGHT,
                Some(DesignCoord::new(500.0)),
                None,
            )])],
            substitutions: vec![Substitution {
                replace: GlyphName::new("a"),
                with: GlyphName::new("b"),
            }],
        }],
    };

    let _ = FeatureVariationsProvider::new(&var_feature, &metadata, &glyph_order);
}

// fontbe/src/features/feature_variations.rs:107 — `glyph_order.glyph_id(target).unwrap()` panics when substitution target glyph is missing from glyph_order.
#[test]
fn feature_variations_missing_target_glyph_panics() {
    let axis = make_axis(WGHT, "Weight", 400.0, 400.0, 700.0);
    let metadata = make_static_metadata(vec![axis], HashMap::new());
    let glyph_order = make_glyph_order(&["b"]);
    let var_feature = VariableFeature {
        features: vec![Tag::new(b"rvrn")],
        rules: vec![Rule {
            conditions: vec![ConditionSet::from_iter([Condition::new(
                WGHT,
                Some(DesignCoord::new(500.0)),
                None,
            )])],
            substitutions: vec![Substitution {
                replace: GlyphName::new("missing_target"),
                with: GlyphName::new("b"),
            }],
        }],
    };

    let _ = FeatureVariationsProvider::new(&var_feature, &metadata, &glyph_order);
}

// fontbe/src/features/feature_variations.rs:108 — `glyph_order.glyph_id(replacement).unwrap()` panics when substitution replacement glyph is missing from glyph_order.
#[test]
fn feature_variations_missing_replacement_glyph_panics() {
    let axis = make_axis(WGHT, "Weight", 400.0, 400.0, 700.0);
    let metadata = make_static_metadata(vec![axis], HashMap::new());
    let glyph_order = make_glyph_order(&["a"]);
    let var_feature = VariableFeature {
        features: vec![Tag::new(b"rvrn")],
        rules: vec![Rule {
            conditions: vec![ConditionSet::from_iter([Condition::new(
                WGHT,
                Some(DesignCoord::new(500.0)),
                None,
            )])],
            substitutions: vec![Substitution {
                replace: GlyphName::new("a"),
                with: GlyphName::new("missing_replacement"),
            }],
        }],
    };

    let _ = FeatureVariationsProvider::new(&var_feature, &metadata, &glyph_order);
}

// fontbe/src/features/marks.rs:573 — `component_anchors[*index - 1]` panics (underflow / OOB) when a ligature anchor has index 0.
#[test]
fn marks_ligature_anchor_index_zero_panics() {
    let fe = make_rw_fe_context();
    fe.static_metadata
        .set(make_static_metadata(vec![], HashMap::new()));
    fe.glyph_order
        .set(make_glyph_order(&[".notdef", "f_i", "acutecomb"]));
    fe.gdef_categories.set(GdefCategories::default());
    fe.glyphs
        .set(make_simple_ir_glyph(".notdef", HashSet::new(), 500.0));
    fe.glyphs
        .set(make_simple_ir_glyph("f_i", HashSet::new(), 500.0));
    fe.glyphs
        .set(make_simple_ir_glyph("acutecomb", HashSet::new(), 0.0));
    fe.anchors.set(GlyphAnchors::new(
        GlyphName::new("f_i"),
        vec![Anchor {
            kind: AnchorKind::Ligature {
                group_name: SmolStr::new("top"),
                index: 0,
            },
            original_name: SmolStr::new("top_0"),
            positions: HashMap::from([(NormalizedLocation::new(), Point::new(100.0, 200.0))]),
        }],
    ));
    fe.anchors.set(GlyphAnchors::new(
        GlyphName::new("acutecomb"),
        vec![Anchor {
            kind: AnchorKind::Mark(SmolStr::new("top")),
            original_name: SmolStr::new("_top"),
            positions: HashMap::from([(NormalizedLocation::new(), Point::new(0.0, 200.0))]),
        }],
    ));

    let be = make_rw_be_context(&fe);
    be.fea_asts.set(make_empty_fea_first_pass(0));

    let _ = create_mark_work().exec(&be);
}

// fontbe/src/features/kern.rs:787 — `assert!(start <= end, ...)` panics when a kern segment work item's start exceeds all_kerning_pairs.adjustments.len().
#[test]
fn kern_segment_start_out_of_range_panics() {
    let mut big_pairs = AllKerningPairs::default();
    for i in 0..300 {
        big_pairs.adjustments.push((
            (
                IrKernSide::Glyph(GlyphName::new(format!("g{i}"))),
                IrKernSide::Glyph(GlyphName::new("a")),
            ),
            BTreeMap::from([(NormalizedLocation::new(), OrderedFloat(-10.0))]),
        ));
    }
    let segments = create_kern_segment_work(&big_pairs);
    assert!(segments.len() >= 2);

    let fe = make_rw_fe_context();
    fe.static_metadata
        .set(make_static_metadata(vec![], HashMap::new()));
    fe.glyph_order.set(make_glyph_order(&["a"]));
    let be = make_rw_be_context(&fe);
    be.all_kerning_pairs.set(AllKerningPairs::default());

    let _ = segments[1].exec(&be);
}

// fontbe/src/features/kern.rs:806 — `KernSide::from_ir_side(side1, ...).unwrap()` panics when side1 is not in glyph_order or kerning groups.
#[test]
fn kern_segment_unknown_side1_panics() {
    let mut pairs = AllKerningPairs::default();
    pairs.adjustments.push((
        (
            IrKernSide::Glyph(GlyphName::new("missing_side1")),
            IrKernSide::Glyph(GlyphName::new("a")),
        ),
        BTreeMap::from([(NormalizedLocation::new(), OrderedFloat(-10.0))]),
    ));
    let segments = create_kern_segment_work(&pairs);

    let fe = make_rw_fe_context();
    fe.static_metadata
        .set(make_static_metadata(vec![], HashMap::new()));
    fe.glyph_order.set(make_glyph_order(&["a"]));
    let be = make_rw_be_context(&fe);
    be.all_kerning_pairs.set(pairs);

    let _ = segments[0].exec(&be);
}

// fontbe/src/features/kern.rs:807 — `KernSide::from_ir_side(side2, ...).unwrap()` panics when side2 is not in glyph_order or kerning groups.
#[test]
fn kern_segment_unknown_side2_panics() {
    let mut pairs = AllKerningPairs::default();
    pairs.adjustments.push((
        (
            IrKernSide::Glyph(GlyphName::new("a")),
            IrKernSide::Glyph(GlyphName::new("missing_side2")),
        ),
        BTreeMap::from([(NormalizedLocation::new(), OrderedFloat(-10.0))]),
    ));
    let segments = create_kern_segment_work(&pairs);

    let fe = make_rw_fe_context();
    fe.static_metadata
        .set(make_static_metadata(vec![], HashMap::new()));
    fe.glyph_order.set(make_glyph_order(&["a"]));
    let be = make_rw_be_context(&fe);
    be.all_kerning_pairs.set(pairs);

    let _ = segments[0].exec(&be);
}

// fontbe/src/features/kern.rs:1534 — `lookup_ids[*idx]` panics with index out of bounds when FeaRsKerns.features references a lookup index >= lookups.len().
#[test]
fn feature_compilation_kern_lookup_index_out_of_bounds_panics() {
    let fe = make_rw_fe_context();
    fe.static_metadata
        .set(make_static_metadata(vec![], HashMap::new()));
    fe.glyph_order.set(make_glyph_order(&[".notdef"]));
    fe.gdef_categories.set(GdefCategories::default());
    fe.features
        .set(FeatureSources::single(FeaturesSource::Empty));

    let be = make_rw_be_context(&fe);
    be.fea_asts.set(make_empty_fea_first_pass(0));
    be.fea_rs_marks.set(FeaRsMarks::default());
    be.fea_rs_kerns.set(FeaRsKerns {
        lookups: vec![PendingLookup::new(vec![], Default::default(), None)],
        features: BTreeMap::from([(
            FeatureKey::new(Tag::new(b"kern"), Tag::new(b"dflt"), Tag::new(b"DFLT")),
            vec![1],
        )]),
    });

    let _ = FeatureCompilationWork::create().exec(&be);
}

// fontbe/src/varc.rs:393 (debug) / 424 (release) — inconsistent component counts across sources in a VARC glyph panics.
#[test]
fn varc_inconsistent_component_counts_panics() {
    let fe = make_rw_fe_context();
    let axis = make_axis(WGHT, "Weight", 400.0, 400.0, 700.0);
    fe.static_metadata
        .set(make_static_metadata(vec![axis], HashMap::new()));
    fe.glyph_order.set(make_glyph_order(&[".notdef", "base", "comp"]));
    fe.glyphs
        .set(make_simple_ir_glyph(".notdef", HashSet::new(), 500.0));
    fe.glyphs
        .set(make_simple_ir_glyph("base", HashSet::new(), 500.0));

    let default_loc: NormalizedLocation = [(WGHT, NormalizedCoord::new(0.0))].into_iter().collect();
    let bold_loc: NormalizedLocation = [(WGHT, NormalizedCoord::new(1.0))].into_iter().collect();
    let mut instances = HashMap::new();
    instances.insert(
        default_loc,
        GlyphInstance {
            width: 500.0,
            components: vec![fontir::ir::Component {
                base: GlyphName::new("base"),
                transform: ComponentTransform::Affine(Affine::IDENTITY),
                anchor: None,
                location: NormalizedLocation::new(),
                reset_unspecified_axes: false,
            }],
            ..Default::default()
        },
    );
    instances.insert(
        bold_loc,
        GlyphInstance {
            width: 500.0,
            components: vec![],
            ..Default::default()
        },
    );
    let mut glyph = IrGlyph::new(GlyphName::new("comp"), true, HashSet::new(), instances).unwrap();
    glyph.set_lowering(GlyphLowering::Varc);
    fe.glyphs.set(glyph);

    let be = make_rw_be_context(&fe);
    let _ = create_varc_work().exec(&be);
}



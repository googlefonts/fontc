//! Integration tests exposing reachable panics in `fontir`'s public API.
//!
//! Each test intentionally omits `#[should_panic]` so that running this test
//! target exposes every panic as a failure and turns green once hardened.

use std::collections::{BTreeMap, HashMap, HashSet};

use fontdrasil::{
    coords::{NormalizedCoord, NormalizedLocation},
    orchestration::Access,
    types::{Axes, Axis, GlyphName},
};
use fontir::{
    feature_variations::{NBox, Region, overlay_feature_variations},
    ir::{
        Anchor, AnchorBuilder, AnchorKind, Component, FeatureSources, GlobalMetric,
        GlobalMetricsBuilder, Glyph, GlyphInstance, GlyphPathBuilder, NameKey,
        PreliminaryGdefCategories, StatAxis, StaticMetadata, erase_open_corners,
    },
    orchestration::{Context, Flags},
    propagate_anchors::propagate_all_anchors,
};
use kurbo::{Affine, BezPath, Point};
use write_fonts::{
    tables::gdef::GlyphClassDef,
    types::{NameId, Tag},
};

fn minimal_static_metadata(axes: Vec<Axis>, locations: HashSet<NormalizedLocation>) -> StaticMetadata {
    StaticMetadata::new(
        1000,
        HashMap::new(),
        axes,
        Vec::new(),
        locations,
        None,
        0.0,
        None,
        false,
    )
    .unwrap()
}

// fontir/src/feature_variations.rs:57
// `NBox::to_condition_set` calls `.expect("should be checked before now")` when
// the box references an axis tag not present in `StaticMetadata::axes`.
#[test]
fn nbox_to_condition_set_unknown_axis() {
    let meta = minimal_static_metadata(Vec::new(), HashSet::new());
    let mut nbox = NBox::default();
    nbox.insert(
        Tag::new(b"wght"),
        Some(NormalizedCoord::new(0.0)),
        Some(NormalizedCoord::new(1.0)),
    );
    let _ = nbox.to_condition_set(&meta);
}

// fontir/src/feature_variations.rs:317
// `overlay_feature_variations` panics with index out of bounds on
// `conditional_subs[i]` because `Rank::bitor_assign` (lines 255-261) aligns
// words from index 0 instead of the least-significant end when ORing a shorter
// `Rank` into a longer `Rank`, shifting low bits past `conditional_subs.len()`.
#[test]
fn overlay_feature_variations_rank_bitor_assign_oob() {
    let wght = Tag::new(b"wght");
    let mut rules: Vec<(Region, BTreeMap<GlyphName, GlyphName>)> = Vec::new();

    // Rules 0..64: distinct non-overlapping boxes and distinct substitutions
    // so merge_same_sub_rules / merge_same_region_rules keep all 65 rules.
    for i in 0..64usize {
        let mut b = NBox::default();
        let lo = -1.0 + (i as f64) * 0.02;
        let hi = lo + 0.015;
        b.insert(
            wght,
            Some(NormalizedCoord::new(lo)),
            Some(NormalizedCoord::new(hi)),
        );
        let mut subs = BTreeMap::new();
        subs.insert(GlyphName::from(format!("g{i}")), GlyphName::from("alt"));
        rules.push((Region::from(vec![b]), subs));
    }

    // Rule 64 (index 64 => 2-word Rank([1, 0])) has two boxes:
    // the first overlaps rule 1's box (creating an entry with a 2-word Rank),
    // and the second leaves the exact same box as a remainder with rule 1's
    // 1-word Rank, triggering the misaligned BitOrAssign and setting bit 65.
    let mut overlap_box = NBox::default();
    overlap_box.insert(
        wght,
        Some(NormalizedCoord::new(-0.98)),
        Some(NormalizedCoord::new(-0.965)),
    );
    let mut disjoint_box = NBox::default();
    disjoint_box.insert(
        wght,
        Some(NormalizedCoord::new(0.8)),
        Some(NormalizedCoord::new(0.9)),
    );
    let mut subs64 = BTreeMap::new();
    subs64.insert(GlyphName::from("g64"), GlyphName::from("alt"));
    rules.push((Region::from(vec![overlap_box, disjoint_box]), subs64));

    let _ = overlay_feature_variations(rules);
}

// fontir/src/ir/erase_open_corners.rs:127
// `erase_open_corners` calls `self.els[second_last].end_point().unwrap()` after
// erasing a corner on a closed path, which panics if the second-to-last element
// is `PathEl::ClosePath` (which has no end point).
#[test]
fn erase_open_corners_double_close_path() {
    let mut path = BezPath::new();
    path.move_to((20.0, 0.0));
    path.line_to((179.0, 0.0));
    path.line_to((60.0, 353.0));
    path.line_to((198.0, 360.0));
    path.line_to((20.0, 0.0));
    path.close_path();
    path.close_path();
    let _ = erase_open_corners(&path);
}

// fontir/src/ir/path_builder.rs:48
// `GlyphPathBuilder::new` calls `estimated_num_elements.next_power_of_two()`,
// which panics on overflow for values > usize::MAX / 2 + 1.
#[test]
fn glyph_path_builder_new_capacity_overflow() {
    let _ = GlyphPathBuilder::new(usize::MAX);
}

// fontir/src/ir/static_metadata.rs:663
// `StaticMetadata::set_stat` increments `name_id_gen: u16` without checked
// arithmetic, panicking on overflow if `names` already contains `u16::MAX`.
#[test]
fn static_metadata_set_stat_name_id_overflow() {
    let mut meta = minimal_static_metadata(Vec::new(), HashSet::new());
    meta.names
        .insert(NameKey::new(NameId::new(u16::MAX)), "Existing".to_string());
    let stat_axes = vec![StatAxis {
        tag: Tag::new(b"wght"),
        name: "Weight".to_string(),
        labels: Vec::new(),
    }];
    meta.set_stat(stat_axes, None);
}

// fontir/src/ir.rs:651
// `GlobalMetrics::deltas` calls `self.0.get(&metric).unwrap()`, panicking when
// `GlobalMetrics` is built without populating all `GlobalMetric` variants.
#[test]
fn global_metrics_deltas_missing_metric() {
    let metrics = GlobalMetricsBuilder::new().build(&Axes::default()).unwrap();
    let _ = metrics.deltas(GlobalMetric::Ascender);
}

// fontir/src/ir.rs:1221
// `FeatureSources::new` panics via `assert!(!sources.is_empty())` on an empty vec.
#[test]
fn feature_sources_new_empty() {
    let _ = FeatureSources::new(Vec::new());
}

// fontir/src/ir.rs:1230
// `FeatureSources::default_source` indexes `&self.sources[0].source`, panicking
// if deserialized with an empty `sources` list.
#[test]
fn feature_sources_default_source_empty_after_deserialize() {
    let sources: FeatureSources = serde_yaml::from_str("sources: []").unwrap();
    let _ = sources.default_source();
}

// fontir/src/ir.rs:1461
// `Anchor::default_pos` calls `.unwrap()` when `positions` has no default location.
#[test]
fn anchor_default_pos_missing_default_location() {
    let anchor = Anchor {
        kind: AnchorKind::Base("top".into()),
        original_name: "top".into(),
        positions: HashMap::new(),
    };
    let _ = anchor.default_pos();
}

// fontir/src/ir.rs:1719
// `Glyph::default_instance` calls `self.sources.get(&self.default_location).unwrap()`,
// panicking if the default location was removed via `sources_mut()`.
#[test]
fn glyph_default_instance_after_clearing_sources() {
    let loc = NormalizedLocation::new();
    let mut glyph = Glyph::new(
        GlyphName::from("a"),
        true,
        HashSet::new(),
        HashMap::from([(loc, GlyphInstance::default())]),
    )
    .unwrap();
    glyph.sources_mut().clear();
    let _ = glyph.default_instance();
}

// fontir/src/orchestration.rs:85
// `ContextItem::get` panics when the item has not been populated.
#[test]
#[allow(deprecated)]
fn context_item_get_unset() {
    let ctx = Context::new_root(Flags::default());
    let _ = ctx.static_metadata.get();
}

// fontir/src/orchestration.rs:178
// `ContextMap::get` panics when the requested key is not present.
#[test]
#[allow(deprecated)]
fn context_map_get_missing_glyph() {
    let ctx = Context::new_root(Flags::default());
    let _ = ctx.get_glyph("missing");
}

fn propagation_context(axes: Vec<Axis>, locations: HashSet<NormalizedLocation>) -> Context {
    let ctx = Context::new_root(Flags::default()).copy_for_work(Access::All, Access::All);
    ctx.static_metadata
        .set(minimal_static_metadata(axes, locations));
    ctx.preliminary_gdef_categories
        .set(PreliminaryGdefCategories::default());
    ctx
}

// fontir/src/propagate_anchors.rs:197
// `interpolate_component_anchors` calls `.expect("component should have a default source")`
// when a component glyph has no source at the default location (e.g. removed via
// `sources_mut()`) and a composite references it at another location.
#[test]
fn propagate_anchors_component_missing_default_source() {
    let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0)]);
    let loc1 = NormalizedLocation::for_pos(&[("wght", 1.0)]);
    let ctx = propagation_context(
        vec![Axis::for_test("wght")],
        HashSet::from([loc0.clone(), loc1.clone()]),
    );

    let mut base = Glyph::new(
        GlyphName::from("base"),
        true,
        HashSet::new(),
        HashMap::from([
            (loc0.clone(), GlyphInstance::default()),
            (loc1.clone(), GlyphInstance::default()),
        ]),
    )
    .unwrap();
    base.sources_mut().remove(&loc0);
    ctx.glyphs.set(base);

    let comp_inst = GlyphInstance {
        components: vec![Component::new("base", Affine::IDENTITY)],
        ..Default::default()
    };
    let composite = Glyph::new(
        GlyphName::from("comp"),
        true,
        HashSet::new(),
        HashMap::from([(loc0, comp_inst)]),
    )
    .unwrap();
    ctx.glyphs.set(composite);

    let _ = propagate_all_anchors(&ctx);
}

// fontir/src/propagate_anchors.rs:414
// `anchors_traversing_components` computes `number_of_base_glyphs += component_number_of_base_glyphs`
// without checked arithmetic, panicking on `usize` overflow.
#[test]
fn propagate_anchors_base_glyph_count_overflow() {
    let loc = NormalizedLocation::new();
    let ctx = propagation_context(Vec::new(), HashSet::from([loc.clone()]));

    let base1 = Glyph::new(
        GlyphName::from("base1"),
        true,
        HashSet::new(),
        HashMap::from([(loc.clone(), GlyphInstance::default())]),
    )
    .unwrap();
    let base2 = Glyph::new(
        GlyphName::from("base2"),
        true,
        HashSet::new(),
        HashMap::from([(loc.clone(), GlyphInstance::default())]),
    )
    .unwrap();
    let comp = Glyph::new(
        GlyphName::from("comp"),
        true,
        HashSet::new(),
        HashMap::from([(
            loc.clone(),
            GlyphInstance {
                components: vec![
                    Component::new("base1", Affine::IDENTITY),
                    Component::new("base2", Affine::IDENTITY),
                ],
                ..Default::default()
            },
        )]),
    )
    .unwrap();
    ctx.glyphs.set(base1);
    ctx.glyphs.set(base2);
    ctx.glyphs.set(comp);

    let mut ab1 = AnchorBuilder::new("base1".into());
    ab1.add(
        format!("top_{}", usize::MAX).into(),
        loc.clone(),
        Point::new(0.0, 0.0),
    )
    .unwrap();
    ctx.anchors.set(ab1.build().unwrap());

    let mut ab2 = AnchorBuilder::new("base2".into());
    ab2.add("top".into(), loc, Point::new(0.0, 0.0)).unwrap();
    ctx.anchors.set(ab2.build().unwrap());

    let _ = propagate_all_anchors(&ctx);
}

// fontir/src/propagate_anchors.rs:448
// `anchors_traversing_components` computes `parsed_suffix.unwrap_or(0) + maybe_add_one`
// without checked arithmetic, overflowing for a `caret_{usize::MAX}` anchor.
#[test]
fn propagate_anchors_caret_suffix_overflow() {
    let loc = NormalizedLocation::new();
    let ctx = propagation_context(Vec::new(), HashSet::from([loc.clone()]));

    let base = Glyph::new(
        GlyphName::from("base"),
        true,
        HashSet::new(),
        HashMap::from([(loc.clone(), GlyphInstance::default())]),
    )
    .unwrap();
    ctx.glyphs.set(base);

    let mut ab = AnchorBuilder::new("base".into());
    ab.add(
        format!("caret_{}", usize::MAX).into(),
        loc,
        Point::new(0.0, 0.0),
    )
    .unwrap();
    ctx.anchors.set(ab.build().unwrap());

    let _ = propagate_all_anchors(&ctx);
}

// fontir/src/propagate_anchors.rs:539
// `make_liga_anchor_name` computes `base_number + parsed_suffix.unwrap_or(1)`
// without checked arithmetic, overflowing when a ligature component has a
// numbered anchor with suffix `usize::MAX`.
#[test]
fn propagate_anchors_liga_numbered_suffix_overflow() {
    let loc = NormalizedLocation::new();
    let ctx = propagation_context(Vec::new(), HashSet::from([loc.clone()]));
    let mut gdef = PreliminaryGdefCategories::default();
    gdef.categories
        .insert(GlyphName::from("liga"), GlyphClassDef::Ligature);
    ctx.preliminary_gdef_categories.set(gdef);

    for name in ["base1", "base2"] {
        let g = Glyph::new(
            GlyphName::from(name),
            true,
            HashSet::new(),
            HashMap::from([(loc.clone(), GlyphInstance::default())]),
        )
        .unwrap();
        ctx.glyphs.set(g);
    }
    let liga = Glyph::new(
        GlyphName::from("liga"),
        true,
        HashSet::new(),
        HashMap::from([(
            loc.clone(),
            GlyphInstance {
                components: vec![
                    Component::new("base1", Affine::IDENTITY),
                    Component::new("base2", Affine::IDENTITY),
                ],
                ..Default::default()
            },
        )]),
    )
    .unwrap();
    ctx.glyphs.set(liga);

    let mut ab1 = AnchorBuilder::new("base1".into());
    ab1.add("top".into(), loc.clone(), Point::new(0.0, 0.0))
        .unwrap();
    ctx.anchors.set(ab1.build().unwrap());

    let mut ab2 = AnchorBuilder::new("base2".into());
    ab2.add(
        format!("top_{}", usize::MAX).into(),
        loc,
        Point::new(0.0, 0.0),
    )
    .unwrap();
    ctx.anchors.set(ab2.build().unwrap());

    let _ = propagate_all_anchors(&ctx);
}

// fontir/src/propagate_anchors.rs:543
// `make_liga_anchor_name` computes `base_number + 1` without checked arithmetic,
// overflowing when a ligature already has `usize::MAX` base glyphs and a later
// component has an unnumbered anchor.
#[test]
fn propagate_anchors_liga_unnumbered_suffix_overflow() {
    let loc = NormalizedLocation::new();
    let ctx = propagation_context(Vec::new(), HashSet::from([loc.clone()]));
    let mut gdef = PreliminaryGdefCategories::default();
    gdef.categories
        .insert(GlyphName::from("liga"), GlyphClassDef::Ligature);
    ctx.preliminary_gdef_categories.set(gdef);

    for name in ["base1", "base2"] {
        let g = Glyph::new(
            GlyphName::from(name),
            true,
            HashSet::new(),
            HashMap::from([(loc.clone(), GlyphInstance::default())]),
        )
        .unwrap();
        ctx.glyphs.set(g);
    }
    let liga = Glyph::new(
        GlyphName::from("liga"),
        true,
        HashSet::new(),
        HashMap::from([(
            loc.clone(),
            GlyphInstance {
                components: vec![
                    Component::new("base1", Affine::IDENTITY),
                    Component::new("base2", Affine::IDENTITY),
                ],
                ..Default::default()
            },
        )]),
    )
    .unwrap();
    ctx.glyphs.set(liga);

    let mut ab1 = AnchorBuilder::new("base1".into());
    ab1.add(
        format!("top_{}", usize::MAX).into(),
        loc.clone(),
        Point::new(0.0, 0.0),
    )
    .unwrap();
    ctx.anchors.set(ab1.build().unwrap());

    let mut ab2 = AnchorBuilder::new("base2".into());
    ab2.add("top".into(), loc, Point::new(0.0, 0.0)).unwrap();
    ctx.anchors.set(ab2.build().unwrap());

    let _ = propagate_all_anchors(&ctx);
}

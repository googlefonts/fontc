//! IR glyph processing.
//!
//! Notably includes splitting glyphs with contours and components into one new glyph with
//! the contours and one updated glyph with no contours that references the new gyph as a component.

use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque},
    sync::Arc,
};

use fontdrasil::{
    coords::NormalizedLocation,
    orchestration::{Access, AccessBuilder, Work},
    types::GlyphName,
    variations::{RoundingBehaviour, VariationModel},
};
use kurbo::{Affine, BezPath};
use log::{debug, log_enabled, trace};
use ordered_float::OrderedFloat;
use write_fonts::{
    OtRound,
    types::{GlyphId16, Tag},
};

use crate::{
    error::{BadGlyph, BadGlyphKind, Error},
    ir::{
        Component, ComponentTransform, Glyph, GlyphAnchors, GlyphBuilder, GlyphInstance,
        GlyphLowering, GlyphOrder, StaticMetadata,
    },
    orchestration::{Context, Flags, IrWork, WorkId},
    propagate_anchors::propagate_all_anchors,
};

pub fn create_glyph_order_work() -> Box<IrWork> {
    Box::new(GlyphOrderWork {})
}

#[derive(Debug)]
struct GlyphOrderWork {}

fn name_for_derivative(base_name: &GlyphName, names_in_use: &GlyphOrder) -> GlyphName {
    let mut i = 0;
    let base_name = base_name.as_str();
    loop {
        let new_name: GlyphName = format!("{base_name}.{i}").into();
        if !names_in_use.contains(&new_name) {
            return new_name;
        }
        i += 1;
    }
}

/// Returns a tuple of (simple glyph, composite glyph).
///
/// The former contains all the contours, the latter contains all the components.
fn split_glyph(glyph_order: &GlyphOrder, original: &Glyph) -> Result<(Glyph, Glyph), BadGlyph> {
    // Make a simple glyph by erasing the components from it
    let mut simple_glyph = GlyphBuilder::from(original.clone());
    simple_glyph.clear_components();
    simple_glyph.codepoints.clear();

    // Find a free name for the contour glyph
    let simple_glyph_name = name_for_derivative(&original.name, glyph_order);
    simple_glyph.name = simple_glyph_name.clone();

    // Use the contour glyph as a component in the original glyph and erase it's contours
    let mut composite_glyph = GlyphBuilder::from(original.clone());
    composite_glyph.sources.iter_mut().for_each(|(_, inst)| {
        inst.contours.clear();
        inst.components
            .push(Component::new(simple_glyph_name.clone(), Affine::IDENTITY));
    });

    Ok((simple_glyph.build()?, composite_glyph.build()?))
}

/// Component with full transform.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct HashableComponent {
    base: GlyphName,
    transform: [OrderedFloat<f64>; 6],
    // <https://github.com/googlefonts/fontc/issues/1115> permit multiple identical instantiations
    index: usize,
}

impl HashableComponent {
    fn affine(&self) -> Affine {
        Affine::new([
            self.transform[0].0,
            self.transform[1].0,
            self.transform[2].0,
            self.transform[3].0,
            self.transform[4].0,
            self.transform[5].0,
        ])
    }
}

/// Every distinct sequence of component glyph names used at some position in
/// designspace, with the locations that use it.
///
/// Only the glyph name is considered for uniqueness.
fn distinct_component_glyph_seqs(
    glyph: &Glyph,
) -> BTreeMap<Vec<GlyphName>, BTreeSet<NormalizedLocation>> {
    let mut seqs: BTreeMap<_, BTreeSet<_>> = BTreeMap::new();
    for (loc, inst) in glyph.sources() {
        let names = inst.components.iter().map(|c| c.base.clone()).collect();
        seqs.entry(names).or_default().insert(loc.clone());
    }
    seqs
}

/// Returns components transformed by the input transform
///
/// Errors if the sequence of glyphs used as components (ignoring transform) is
/// different at any point in design space.
fn components(
    glyph: &Glyph,
    transform: Affine,
) -> Result<VecDeque<(NormalizedLocation, HashableComponent)>, BadGlyph> {
    if glyph.sources().is_empty() {
        return Ok(Default::default());
    }

    let component_glyph_seqs = distinct_component_glyph_seqs(glyph);
    if component_glyph_seqs.len() != 1 {
        return Err(BadGlyph::new(
            &glyph.name,
            BadGlyphKind::InconsistentComponents(component_glyph_seqs),
        ));
    }

    Ok(glyph
        .sources()
        .iter()
        .flat_map(|(loc, inst)| inst.components.iter().map(|c| (loc.clone(), c)))
        .enumerate()
        .map(|(index, (loc, component))| {
            let coeffs = (transform * component.affine()).as_coeffs();
            let mut transform = [OrderedFloat(0f64); 6];
            transform
                .iter_mut()
                .zip(coeffs)
                .for_each(|(t, c)| *t = OrderedFloat(c));
            (
                loc,
                HashableComponent {
                    base: component.base.clone(),
                    transform,
                    index,
                },
            )
        })
        .collect())
}

// Operations performed on glyphs with mixed contours/components
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum GlyphOp {
    // convert comonents in this mixed glyph into contours
    ConvertToContour,
    // move contours in this mixed glyph into components
    MoveContoursToComponent,
}

/// Fix glyphs with mixed components/contours.
///
/// Component cycles must have been rejected already, see [`check_component_cycles`]
fn resolve_inconsistencies(
    context: &Context,
    mut todo: VecDeque<(GlyphOp, Arc<Glyph>)>,
    order: &mut GlyphOrder,
    mut apply_fix: impl FnMut(GlyphOp, &Glyph, &mut GlyphOrder) -> Result<(), BadGlyph>,
) -> Result<(), BadGlyph> {
    let mut pending = todo
        .iter()
        .map(|(_, g)| g.name.clone())
        .collect::<HashSet<_>>();
    let mut curr_components = Vec::with_capacity(8); // avoid inner reallocs
    'next_todo: while let Some((op, glyph)) = todo.pop_front() {
        // Only fix curr if nothing else that needs fixing is reachable
        curr_components.clear();
        curr_components.extend(glyph.component_names().cloned());
        while let Some(component_name) = curr_components.pop() {
            if pending.contains(&component_name) {
                // We can't got yet
                todo.push_back((op, glyph));
                continue 'next_todo;
            }
            let glyph = context.glyphs.get(&WorkId::Glyph(component_name));
            curr_components.extend(glyph.component_names().cloned());
        }

        // Our component graph doesn't reach any pending component, we are a go!
        debug!("{op:?} {}", glyph.name);
        apply_fix(op, &glyph, order)?;

        // I ain't a-gonna pend no more
        pending.remove(&glyph.name);
    }

    Ok(())
}

impl fontdrasil::util::CompositeLike for &Glyph {
    fn name(&self) -> smol_str::SmolStr {
        self.name.clone().into_inner()
    }

    fn has_components(&self) -> bool {
        Glyph::component_names(self).next().is_some()
    }

    fn component_names(&self) -> impl Iterator<Item = smol_str::SmolStr> {
        Glyph::component_names(self).map(|name| name.clone().into_inner())
    }
}

/// Drop component references pointing at glyphs that don't exist.
///
/// fontmake skips such components (with a warning) and builds anyway; we match
/// that. Run as a preflight before any other glyph processing: otherwise a
/// single missing component decomposes the *whole* glyph, inlining its valid
/// siblings (<https://github.com/googlefonts/fontc/issues/1858>). We only warn,
/// like fontmake (<https://github.com/googlefonts/fontc/issues/2032>).
fn prune_missing_components(context: &Context) {
    for (_, glyph) in context.glyphs.all() {
        // collect once, deduped, so we warn at most once per missing base and
        // can strip every reference to it across all of the glyph's sources.
        let missing: BTreeSet<GlyphName> = glyph
            .sources()
            .values()
            .flat_map(|inst| inst.components.iter().map(|component| &component.base))
            .filter(|base| context.try_get_glyph(base.as_str()).is_none())
            .cloned()
            .collect();
        if missing.is_empty() {
            continue;
        }
        for base in &missing {
            log::warn!(
                "glyph '{}' references non-existent component '{base}'; dropping it",
                glyph.name
            );
        }
        let mut new_glyph = (*glyph).clone();
        for instance in new_glyph.sources_mut().values_mut() {
            instance.components.retain(|c| !missing.contains(&c.base));
        }
        context.glyphs.set(new_glyph);
    }
}

/// Fail if any glyph is part of a component cycle.
///
/// Everything after this point that walks the component graph assumes there
/// are no cycles, and would otherwise loop forever or overflow the stack.
/// fontmake also refuses to build such fonts.
/// See <https://github.com/googlefonts/fontc/issues/1062>
fn check_component_cycles(context: &Context) -> Result<(), Error> {
    let glyphs = context.glyphs.all();
    let glyphs = glyphs
        .iter()
        .map(|g| (g.1.name.clone().into_inner(), g.1.as_ref()))
        .collect();
    let cycles = fontdrasil::util::component_cycles(&glyphs);
    if !cycles.is_empty() {
        return Err(Error::ComponentCycle(
            cycles.into_iter().map(GlyphName::from).collect(),
        ));
    }
    Ok(())
}

/// Equivalent to 'SkipExportGlyphsFilter' in pythonland:
///
// See <https://github.com/googlefonts/ufo2ft/blob/98e8916a/Lib/ufo2ft/filters/skipExportGlyphs.py#L29>
///
/// in python this is handled via the decomposeCompositeGlyph filter, which takes
/// a bunch of options.
///
/// It seemed simpler to me to just have this be a little standalone fn with
/// limited scope.
fn flatten_all_non_export_components(context: &Context) -> Result<(), BadGlyph> {
    let glyphs = context.glyphs.all();
    // Resolve variable components from the original glyphs. A glyph flattened
    // earlier in the loop has its variable components converted to contours
    // at its own locations, so a reset component under it would sample the
    // wrong location.
    let originals: HashMap<GlyphName, Arc<Glyph>> = glyphs
        .iter()
        .filter(|(_, g)| glyph_has_non_export_components(g, context))
        .map(|(_, g)| (g.name.clone(), g.clone()))
        .collect();
    let glyphs = glyphs
        .iter()
        .map(|g| (g.1.name.clone().into_inner(), g.1.as_ref()))
        .collect();

    // instead of tracking a chain of affines, we will just process the glyphs
    // in composite order.
    let depth_first = fontdrasil::util::depth_sorted_composite_glyphs(&glyphs);

    for glyph_name in depth_first {
        let glyph = glyphs.get(&glyph_name).unwrap();
        if glyph_has_non_export_components(glyph, context) {
            let new_glyph = flatten_non_export_components_for_glyph(context, glyph, &originals)?;
            context.glyphs.set(new_glyph);
        }
    }
    Ok(())
}

/// Return a new glyph with any non-export components inlined.
fn flatten_non_export_components_for_glyph(
    context: &Context,
    glyph: &Glyph,
    originals: &HashMap<GlyphName, Arc<Glyph>>,
) -> Result<Glyph, BadGlyph> {
    let expanded = ensure_composite_defined_at_component_locations(context, glyph)?;
    let mut new_sources = HashMap::with_capacity(expanded.sources().len());

    log::debug!("flattening non-export components of '{}'", glyph.name);
    for (loc, instance) in expanded.sources() {
        let mut new_instance = GlyphInstance {
            width: instance.width,
            height: instance.height,
            vertical_origin: instance.vertical_origin,
            contours: instance.contours.clone(),
            components: Vec::with_capacity(instance.components.len()),
        };

        let mut non_export_has_location = false;
        for component in &instance.components {
            let id = WorkId::Glyph(component.base.clone());
            let referenced_glyph = context.glyphs.get(&id);
            // Only an ordinary component composes as an affine. A variable one
            // on a non-export base was already decomposed to contours, or
            // errors in fontbe when the VARC table is emitted.
            if referenced_glyph.emit_to_binary || component.is_variable() {
                new_instance.components.push(component.clone());
                continue;
            }

            // okay so now we have a component that is not going to be exported,
            // and we need to flatten.
            non_export_has_location |= referenced_glyph.sources().contains_key(loc);
            let xform = component.affine();
            let referenced_instance = get_or_instantiate_instance(&referenced_glyph, loc, context)?;

            for mut referenced_component in referenced_instance.components.iter().cloned() {
                if referenced_component.is_variable() {
                    continue;
                }
                referenced_component.transform =
                    ComponentTransform::Affine(xform * referenced_component.affine());
                new_instance.components.push(referenced_component);
            }

            for mut contour in referenced_instance.contours.iter().cloned() {
                contour.apply_affine(xform);

                // See https://github.com/googlefonts/ufo2ft/blob/dd738cdc/Lib/ufo2ft/util.py#L205
                if xform.determinant() < 0.0 {
                    contour = contour.reverse_subpaths();
                }
                new_instance.contours.push(contour);
            }

            // A non-export glyph can also draw variable components. Resolve
            // them to contours, the glyph carrying them is dropped.
            for vc in referenced_instance.components.iter() {
                if !vc.is_variable() {
                    continue;
                }
                let Some(vc_base) = original_glyph(&vc.base, originals, context) else {
                    log::warn!(
                        "skipping missing variable component '{}' of glyph '{}'",
                        vc.base,
                        referenced_glyph.name
                    );
                    continue;
                };
                let at = vc.location_at(loc, loc);
                let mut stack = vec![referenced_glyph.name.clone()];
                new_instance.contours.extend(resolve_instance_to_contours(
                    context,
                    originals,
                    &vc_base,
                    loc,
                    &at,
                    xform * vc.affine(),
                    &mut stack,
                )?);
            }
        }
        // Keep sources at the glyph's original locations, plus any locations
        // where a non-export component being flattened has its own source.
        // Drop the other virtual sources added by
        // ensure_composite_defined_at_component_locations — they would leak
        // into gvar as superfluous intermediate tuples.
        // https://github.com/googlefonts/fontc/issues/1840
        if glyph.sources().contains_key(loc) || non_export_has_location {
            new_sources.insert(loc.clone(), new_instance);
        }
    }
    Glyph::new(
        expanded.name,
        expanded.emit_to_binary,
        expanded.codepoints,
        new_sources,
    )
}

fn glyph_has_non_export_components(glyph: &Glyph, context: &Context) -> bool {
    glyph
        .component_names()
        .any(|name| !context.get_glyph(name.as_str()).emit_to_binary)
}

fn ensure_composite_defined_at_component_locations(
    context: &Context,
    composite: &Glyph,
) -> Result<Glyph, BadGlyph> {
    let mut glyph = composite.to_owned();
    let child_locations = collect_component_locations_nested(context, &glyph);
    batch_interpolate_missing(&mut glyph, child_locations.iter(), context)?;
    Ok(glyph)
}

/// Interpolate instances at all `locations` missing from `glyph`, in batch.
///
/// All interpolations are computed from the glyph's *original* source set before
/// any new instances are inserted. This is critical for determinism: inserting
/// incrementally would mutate the VariationModel between iterations, and
/// non-deterministic HashMap iteration order would produce different results.
/// See <https://github.com/googlefonts/fontc/issues/1873>.
fn batch_interpolate_missing<'a>(
    glyph: &mut Glyph,
    locations: impl IntoIterator<Item = &'a NormalizedLocation>,
    context: &Context,
) -> Result<(), BadGlyph> {
    let new_instances: Vec<_> = locations
        .into_iter()
        .filter(|loc| !glyph.sources().contains_key(*loc))
        .map(|loc| {
            let instance = instantiate_instance(glyph, loc, context);
            (loc.clone(), instance)
        })
        .collect();
    for (loc, instance) in new_instances {
        glyph.sources_mut().insert(loc, instance?);
    }
    Ok(())
}

fn collect_component_locations_nested(
    context: &Context,
    glyph: &Glyph,
) -> HashSet<NormalizedLocation> {
    let mut out: HashSet<_> = glyph.sources().keys().cloned().collect();
    let mut seen = HashSet::new();
    let mut todo = glyph.component_names().cloned().collect::<Vec<_>>();

    while let Some(next) = todo.pop() {
        if seen.insert(next.clone()) {
            let Some(nextg) = context.try_get_glyph(next) else {
                // component is missing, we log this elsewhere
                continue;
            };
            out.extend(nextg.sources().keys().cloned());
            todo.extend(nextg.component_names().cloned());
        }
    }
    out
}

/// Convert a glyph with contours and components to a contour-only, aka simple, glyph
///
/// At time of writing we only support this if every instance uses the same set of components.
///
/// <https://github.com/googlefonts/ufo2ft/blob/dd738cdcd/Lib/ufo2ft/util.py#L165>
fn convert_components_to_contours(context: &Context, original: &Glyph) -> Result<(), BadGlyph> {
    debug_assert!(
        !has_variable_components(original),
        "'{}' has variable components, callers must skip such glyphs",
        original.name
    );
    let original = ensure_composite_defined_at_component_locations(context, original)?;
    // Component until you can't component no more
    let mut frontier: VecDeque<_> = components(&original, Affine::IDENTITY)?;

    let mut simple = GlyphBuilder::from(original.clone());
    simple.clear_components();

    // Note that here we care about the entire component transform
    let mut visited: HashSet<(NormalizedLocation, HashableComponent)> = HashSet::new();
    while let Some((loc, component)) = frontier.pop_front() {
        let component_base = component.base.clone();
        let component_affine = component.affine();
        if !visited.insert((loc.clone(), component)) {
            continue;
        }

        let Some(referenced_glyph) = context.try_get_glyph(component_base.clone()) else {
            log::warn!(
                "skipping missing component '{component_base}' of glyph '{}'",
                original.name
            );
            //https://github.com/fonttools/fonttools/blob/03a3c8ed9e/Lib/fontTools/pens/ttGlyphPen.py#L101
            continue;
        };
        // ensure referenced glyph has any required intermediate locations
        let referenced_glyph =
            ensure_component_has_consistent_layers(&original, &referenced_glyph, context)?;
        frontier.extend(
            components(&referenced_glyph, component_affine)?
                .iter()
                .filter(|(component_loc, _)| *component_loc == loc)
                .cloned(),
        );

        trace!(
            "'{}' retains {} {component_affine:?} at {loc:?}",
            original.name, referenced_glyph.name
        );
        let inst = simple
            .sources
            .get_mut(&loc)
            .expect("only instances at known locations are added to queue above");
        // unwrap fine because of 'ensure_component_has_consistent_layers' above
        let ref_inst = referenced_glyph.sources().get(&loc).unwrap();

        for contour in ref_inst.contours.iter() {
            let mut contour = contour.clone();
            contour.apply_affine(component_affine);

            // See https://github.com/googlefonts/ufo2ft/blob/dd738cdcddf61cce2a744d1cafab5c9b33e92dd4/Lib/ufo2ft/util.py#L205
            if component_affine.determinant() < 0.0 {
                inst.contours.push(contour.reverse_subpaths());
            } else {
                inst.contours.push(contour);
            }
        }
    }

    let simple: Glyph = simple.build()?;
    assert_eq!(simple.name, original.name,);
    context.glyphs.set(simple);
    Ok(())
}

/// Decompose variable components into contours.
fn decompose_all_variable_components(context: &Context) -> Result<(), BadGlyph> {
    // Resolve every composite from the original glyphs. A flattened glyph has
    // lost its variable components, so a reset component under it would sample
    // the wrong location.
    let glyph_order = context.preliminary_glyph_order.get();
    let originals: HashMap<GlyphName, Arc<Glyph>> = glyph_order
        .names()
        .filter_map(|name| {
            context
                .try_get_glyph(name.clone())
                .map(|g| (name.clone(), g))
        })
        .filter(|(_, g)| has_variable_components(g))
        .collect();
    for name in glyph_order.names() {
        if let Some(glyph) = originals.get(name) {
            decompose_variable_components_for_glyph(context, glyph, &originals)?;
        }
    }
    Ok(())
}

fn drop_glyph_axes(context: &Context) -> Result<(), BadGlyph> {
    let glyph_order = context.preliminary_glyph_order.get();
    for name in glyph_order.names() {
        let Some(glyph) = context.try_get_glyph(name.clone()) else {
            continue;
        };
        let local: Vec<Tag> = glyph.axes().iter().map(|axis| axis.tag).collect();
        if local.is_empty() {
            continue;
        }
        let at_local_default =
            |location: &NormalizedLocation| !local.iter().any(|tag| location.has_non_zero(*tag));
        let without_local = |mut location: NormalizedLocation| {
            for tag in &local {
                location.remove(*tag);
            }
            location
        };
        let mut builder = GlyphBuilder::from((*glyph).clone());
        builder.sources = builder
            .sources
            .into_iter()
            .filter(|(location, _)| at_local_default(location))
            .map(|(location, instance)| (without_local(location), instance))
            .collect();
        builder.axes = Default::default();
        context.glyphs.set(builder.build()?);
        if let Some(anchors) = context.anchors.try_get(&WorkId::Anchor(name.clone())) {
            let anchors = anchors
                .anchors
                .iter()
                .cloned()
                .map(|mut anchor| {
                    anchor.positions = anchor
                        .positions
                        .into_iter()
                        .filter(|(location, _)| at_local_default(location))
                        .map(|(location, point)| (without_local(location), point))
                        .collect();
                    anchor
                })
                .collect();
            context
                .anchors
                .set(GlyphAnchors::new(name.clone(), anchors));
        }
    }
    Ok(())
}

fn has_variable_components(glyph: &Glyph) -> bool {
    glyph
        .sources()
        .values()
        .any(|inst| inst.components.iter().any(Component::is_variable))
}

/// Every source of a variable composite must have the same component sequence,
/// each with the same base, kind, reset flag, transform form, and location
/// axes. Transform field values and axis values may vary freely.
fn validate_variable_composites(
    context: &Context,
    glyph_order: &GlyphOrder,
) -> Result<(), BadGlyph> {
    for name in glyph_order.names() {
        let Some(glyph) = context.try_get_glyph(name.clone()) else {
            continue;
        };
        if !has_variable_components(&glyph) {
            continue;
        }
        validate_composite_consistency(&glyph)?;
    }
    Ok(())
}

/// Interpolation and the VARC table pair glyph components across sources by
/// index.
fn validate_composite_consistency(glyph: &Glyph) -> Result<(), BadGlyph> {
    let bad = |detail: String| {
        BadGlyph::new(
            glyph.name.clone(),
            BadGlyphKind::InconsistentVariableComponents(detail),
        )
    };
    let default = &glyph
        .default_instance()
        .ok_or_else(|| BadGlyph::new(glyph.name.clone(), BadGlyphKind::NoDefaultLocation))?
        .components;
    let mut locations: Vec<_> = glyph.sources().keys().collect();
    locations.sort();
    for loc in locations {
        let components = &glyph.sources()[loc].components;
        if components.len() != default.len() {
            return Err(bad(format!(
                "source {loc:?} has {} components, the default has {}",
                components.len(),
                default.len()
            )));
        }
        for (idx, (d, c)) in default.iter().zip(components).enumerate() {
            if d.base != c.base {
                return Err(bad(format!(
                    "component {idx} at source {loc:?} has base '{}', the default has '{}'",
                    c.base, d.base
                )));
            }
            if d.is_variable() != c.is_variable() {
                return Err(bad(format!(
                    "component {idx} at source {loc:?} differs from the default in kind (ordinary or variable)"
                )));
            }
            if d.reset_unspecified_axes != c.reset_unspecified_axes {
                return Err(bad(format!(
                    "component {idx} at source {loc:?} differs from the default in reset_unspecified_axes"
                )));
            }
            if std::mem::discriminant(&d.transform) != std::mem::discriminant(&c.transform) {
                return Err(bad(format!(
                    "component {idx} at source {loc:?} differs from the default in transform form (affine or decomposed)"
                )));
            }
            if !d.location.axis_tags().eq(c.location.axis_tags()) {
                return Err(bad(format!(
                    "component {idx} at source {loc:?} differs from the default in location axes"
                )));
            }
        }
    }
    Ok(())
}

/// An affine component of a VARC glyph must keep its 2x2 constant across
/// sources, like a glyf composite.
///
/// The VARC table varies the decomposed transform fields, and decomposing
/// each source's matrix separately gives fields that may not interpolate:
/// rotations of 45 and 135 degrees decompose to scale 1 and -1, so the
/// component collapses midway.
fn validate_constant_affine_2x2(glyph: &Glyph) -> Result<(), BadGlyph> {
    let default = &glyph
        .default_instance()
        .ok_or_else(|| BadGlyph::new(glyph.name.clone(), BadGlyphKind::NoDefaultLocation))?
        .components;
    let mut locations: Vec<_> = glyph.sources().keys().collect();
    locations.sort();
    for loc in locations {
        let components = &glyph.sources()[loc].components;
        for (idx, (d, c)) in default.iter().zip(components).enumerate() {
            let (ComponentTransform::Affine(d_affine), ComponentTransform::Affine(c_affine)) =
                (&d.transform, &c.transform)
            else {
                continue;
            };
            if d_affine.as_coeffs()[..4] != c_affine.as_coeffs()[..4] {
                return Err(BadGlyph::new(
                    glyph.name.clone(),
                    BadGlyphKind::InconsistentVariableComponents(format!(
                        "component {idx} at source {loc:?} has an affine transform whose 2x2 differs from the default"
                    )),
                ));
            }
        }
    }
    Ok(())
}

/// Names of glyphs that draw variable components, directly or through other
/// composites.
///
/// These lower to VARC records, so the glyf passes must not decompose or
/// restructure them.
fn variable_composite_closure(context: &Context, glyph_order: &GlyphOrder) -> HashSet<GlyphName> {
    let glyphs: Vec<Arc<Glyph>> = glyph_order
        .names()
        .filter_map(|name| context.try_get_glyph(name.clone()))
        .collect();
    let mut closure: HashSet<GlyphName> = glyphs
        .iter()
        .filter(|g| has_variable_components(g))
        .map(|g| g.name.clone())
        .collect();
    if closure.is_empty() {
        return closure;
    }
    loop {
        let mut changed = false;
        for glyph in &glyphs {
            if closure.contains(&glyph.name) {
                continue;
            }
            if glyph.component_names().any(|name| closure.contains(name)) {
                closure.insert(glyph.name.clone());
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    closure
}

/// The glyph as it was before this pass flattened anything.
fn original_glyph(
    name: &GlyphName,
    originals: &HashMap<GlyphName, Arc<Glyph>>,
    context: &Context,
) -> Option<Arc<Glyph>> {
    originals
        .get(name)
        .cloned()
        .or_else(|| context.try_get_glyph(name.clone()))
}

/// Locations where a composite must have sources so that decomposing it keeps
/// the base glyphs' own masters in its variation model.
///
/// The variable-component counterpart of
/// [`collect_component_locations_nested`]. Returns every combination of the
/// master coordinates of the composite and its base glyphs, on all axes except
/// the glyph axes of the composite.
fn collect_variable_component_locations(
    context: &Context,
    originals: &HashMap<GlyphName, Arc<Glyph>>,
    glyph: &Glyph,
) -> HashSet<NormalizedLocation> {
    let mut sources: Vec<NormalizedLocation> = glyph.sources().keys().cloned().collect();
    let mut seen = HashSet::new();
    let mut todo: Vec<GlyphName> = glyph
        .default_instance()
        .into_iter()
        .flat_map(|inst| inst.components.iter())
        .filter(|c| c.is_variable())
        .map(|c| c.base.clone())
        .collect();
    while let Some(name) = todo.pop() {
        if !seen.insert(name.clone()) {
            continue;
        }
        let Some(referenced) = original_glyph(&name, originals, context) else {
            continue;
        };
        sources.extend(referenced.sources().keys().cloned());
        todo.extend(
            referenced
                .default_instance()
                .into_iter()
                .flat_map(|inst| inst.components.iter())
                .map(|c| c.base.clone()),
        );
    }
    let local: HashSet<Tag> = glyph.axes().iter().map(|axis| axis.tag).collect();
    let default = glyph.default_location();
    let mut grid = vec![default.clone()];
    for tag in default.axis_tags().filter(|tag| !local.contains(*tag)) {
        let coords: BTreeSet<_> = sources.iter().filter_map(|loc| loc.get(*tag)).collect();
        grid = grid
            .into_iter()
            .flat_map(|loc| {
                coords.iter().map(move |coord| {
                    let mut loc = loc.clone();
                    loc.insert(*tag, *coord);
                    loc
                })
            })
            .collect();
    }
    grid.into_iter().collect()
}

fn decompose_variable_components_for_glyph(
    context: &Context,
    original: &Glyph,
    originals: &HashMap<GlyphName, Arc<Glyph>>,
) -> Result<(), BadGlyph> {
    // Without sources at the referenced glyphs' master locations, gvar
    // interpolates across those masters.
    let mut original = original.clone();
    let child_locations = collect_variable_component_locations(context, originals, &original);
    batch_interpolate_missing(&mut original, child_locations.iter(), context)?;

    let mut simple = GlyphBuilder::from(original.clone());
    for (loc, instance) in original.sources().iter() {
        let mut new_contours = Vec::new();
        let mut kept = Vec::with_capacity(instance.components.len());
        for component in instance.components.iter() {
            if !component.is_variable() {
                kept.push(component.clone());
                continue;
            }
            let Some(referenced) = original_glyph(&component.base, originals, context) else {
                log::warn!(
                    "skipping missing variable component '{}' of glyph '{}'",
                    component.base,
                    original.name
                );
                continue;
            };
            // Resolve the referenced glyph into contours and place them with the
            // component transform. Seed the stack with this glyph so a
            // self-reference is treated as a cycle.
            let at = component.location_at(loc, loc);
            let mut stack = vec![original.name.clone()];
            new_contours.extend(resolve_instance_to_contours(
                context,
                originals,
                &referenced,
                loc,
                &at,
                component.affine(),
                &mut stack,
            )?);
        }
        let inst = simple
            .sources
            .get_mut(loc)
            .expect("simple is cloned from original, so shares its locations");
        inst.contours.extend(new_contours);
        inst.components = kept;
    }
    let simple = simple.build()?;
    context.glyphs.set(simple);
    Ok(())
}

/// Resolve a glyph instance at `loc` into contours, following both ordinary and
/// variable components
///
/// The variable-component counterpart of [`convert_components_to_contours`]. A
/// component may sample the referenced glyph at its own location, and component
/// cycles are skipped with a warning.
///
/// <https://github.com/googlefonts/ufo2ft/blob/dd738cdcddf/Lib/ufo2ft/util.py#L205>
fn resolve_instance_to_contours(
    context: &Context,
    originals: &HashMap<GlyphName, Arc<Glyph>>,
    glyph: &Glyph,
    font_location: &NormalizedLocation,
    loc: &NormalizedLocation,
    xform: Affine,
    stack: &mut Vec<GlyphName>,
) -> Result<Vec<BezPath>, BadGlyph> {
    if stack.contains(&glyph.name) {
        log::warn!(
            "skipping component cycle through '{}' while decomposing variable components",
            glyph.name
        );
        return Ok(Vec::new());
    }
    stack.push(glyph.name.clone());

    let inst = get_or_instantiate_instance(glyph, loc, context)?;
    let mut out = Vec::new();

    for contour in inst.contours.iter() {
        let mut contour = contour.clone();
        contour.apply_affine(xform);
        if xform.determinant() < 0.0 {
            out.push(contour.reverse_subpaths());
        } else {
            out.push(contour);
        }
    }

    for component in inst.components.iter() {
        let Some(referenced) = original_glyph(&component.base, originals, context) else {
            log::warn!(
                "skipping missing component '{}' of glyph '{}'",
                component.base,
                glyph.name
            );
            continue;
        };
        let at = component.location_at(font_location, loc);
        out.extend(resolve_instance_to_contours(
            context,
            originals,
            &referenced,
            font_location,
            &at,
            xform * component.affine(),
            stack,
        )?);
    }

    stack.pop();
    Ok(out)
}

// if any locations in base are missing in component, instantiate them.
fn ensure_component_has_consistent_layers<'a>(
    base: &Glyph,
    component: &'a Glyph,
    context: &Context,
) -> Result<Cow<'a, Glyph>, BadGlyph> {
    // same sources: great!
    if base.sources().len() == component.sources().len()
        && component
            .sources()
            .keys()
            .all(|k| base.sources().contains_key(k))
    {
        return Ok(Cow::Borrowed(component));
    }

    let mut component = component.to_owned();
    batch_interpolate_missing(&mut component, base.sources().keys(), context)?;
    Ok(Cow::Owned(component))
}

/// Return the instance at this location, or instantiate one via interpolation.
fn get_or_instantiate_instance<'a>(
    glyph: &'a Glyph,
    loc: &NormalizedLocation,
    context: &Context,
) -> Result<Cow<'a, GlyphInstance>, BadGlyph> {
    if let Some(instance) = glyph.sources().get(loc) {
        return Ok(Cow::Borrowed(instance));
    }
    instantiate_instance(glyph, loc, context).map(Cow::Owned)
}

fn instantiate_instance(
    glyph: &Glyph,
    loc: &NormalizedLocation,
    context: &Context,
) -> Result<GlyphInstance, BadGlyph> {
    log::debug!("instantiating '{}' at {loc:?}", glyph.name);
    let meta = context.static_metadata.get();
    let model = variation_model_for_glyph(glyph, &meta);
    let point_seqs = glyph
        .sources()
        .iter()
        .map(|(loc, instance)| (loc.clone(), instance.values_for_interpolation()))
        .collect();
    // when instantiating intermediates we don't want to do rounding (this is
    // a significant problem if we round some component transformations, where
    // the fractional bits can be very important).
    // This matches fonttools, see https://github.com/googlefonts/ufo2ft/blob/01d3faee/Lib/ufo2ft/_compilers/baseCompiler.py#L266
    let deltas = model
        .deltas_with_rounding(&point_seqs, RoundingBehaviour::None)
        .map_err(|e| BadGlyph::new(&glyph.name, e))?;
    let points = model.interpolate_from_deltas(loc, &deltas);
    Ok(interpolation_template(glyph)?.new_with_interpolated_values(&points))
}

/// The default instance, with a decomposed transform field set if any source
/// sets it.
///
/// [`GlyphInstance::new_with_interpolated_values`] keeps only fields set in
/// the template, which would drop the interpolated value of a field another
/// source sets. The VARC table stores such a field too, with the identity for
/// sources that do not set it.
fn interpolation_template(glyph: &Glyph) -> Result<GlyphInstance, BadGlyph> {
    let mut template = glyph
        .default_instance()
        .ok_or_else(|| BadGlyph::new(&glyph.name, BadGlyphKind::NoDefaultLocation))?
        .clone();
    for (idx, component) in template.components.iter_mut().enumerate() {
        let ComponentTransform::Decomposed(t) = &mut component.transform else {
            continue;
        };
        for inst in glyph.sources().values() {
            let Some(ComponentTransform::Decomposed(other)) =
                inst.components.get(idx).map(|c| &c.transform)
            else {
                continue;
            };
            t.translate_x = t.translate_x.or(other.translate_x);
            t.translate_y = t.translate_y.or(other.translate_y);
            t.rotation = t.rotation.or(other.rotation);
            t.scale_x = t.scale_x.or(other.scale_x);
            t.scale_y = t.scale_y.or(other.scale_y);
            t.skew_x = t.skew_x.or(other.skew_x);
            t.skew_y = t.skew_y.or(other.skew_y);
            t.center_x = t.center_x.or(other.center_x);
            t.center_y = t.center_y.or(other.center_y);
        }
    }
    Ok(template)
}

fn variation_model_for_glyph<'a>(
    glyph: &Glyph,
    meta: &'a StaticMetadata,
) -> Cow<'a, VariationModel> {
    if meta
        .variation_model
        .locations()
        .all(|loc| glyph.sources().contains_key(loc))
        && meta.variation_model.num_locations() == glyph.sources().len()
    {
        // great, we have the same model
        return Cow::Borrowed(&meta.variation_model);
    }

    // otherwise we need a special model for this glyph.
    // This code is duplicated in various places (hvar, e.g.)
    // and maybe we can share it? or cache these models more globally?
    let mut axis_order: Vec<_> = meta.axes.iter().map(|ax| ax.tag).collect();
    for tag in glyph.axes().axis_order() {
        if !axis_order.contains(&tag) {
            axis_order.push(tag);
        }
    }
    Cow::Owned(VariationModel::new(
        glyph.sources().keys().cloned().collect(),
        axis_order,
    ))
}

fn move_contours_to_new_component(
    context: &Context,
    new_glyph_order: &mut GlyphOrder,
    glyph: &Glyph,
) -> Result<(), BadGlyph> {
    debug!(
        "Hoisting the contours from '{0}' into a new component",
        glyph.name
    );
    let (simple, composite) = split_glyph(new_glyph_order, glyph)?;

    // Capture the updated/new IR and update glyph order
    debug_assert!(composite.name == glyph.name);
    debug_assert!(simple.name != glyph.name);

    new_glyph_order.insert(simple.name.clone());
    context.glyphs.set(simple);
    context.glyphs.set(composite);
    Ok(())
}

/// Make sure components only reference simple (contour) glyphs.
///
/// Assumed to run after component consistency is checked/fixed so we can assume
/// that no mixed contour+component glyphs exist.
///
/// See <https://github.com/googlefonts/ufo2ft/blob/main/Lib/ufo2ft/filters/flattenComponents.py>
fn flatten_glyph(context: &Context, glyph: &Glyph) -> Result<(), BadGlyph> {
    // Guard: nothing to see here folks
    let Some(default_inst) = glyph.default_instance() else {
        // UNREACHABLE: IR glyphs are always constructed with an instance at default_location.
        log::error!(
            "glyph '{}' has no default instance; skipping flatten",
            glyph.name
        );
        return Ok(());
    };
    if default_inst.components.is_empty() {
        return Ok(());
    }
    log::trace!(
        "Flattening {} (components: {:?})",
        glyph.name,
        default_inst.components
    );
    let mut glyph = glyph.clone();
    for (loc, inst) in glyph.sources_mut() {
        let mut simple = Vec::new();
        let mut frontier = VecDeque::new();
        frontier.extend(inst.components.split_off(0));
        while let Some(component) = frontier.pop_front() {
            let ref_glyph = context.get_glyph(component.base.clone());
            let ref_inst = get_or_instantiate_instance(&ref_glyph, loc, context)?;
            // Only ordinary components compose as affines. Keep anything else as is.
            if component.is_variable()
                || ref_inst.components.is_empty()
                || ref_inst.components.iter().any(Component::is_variable)
            {
                simple.push(component.clone());
            } else {
                for ref_component in ref_inst.components.iter().rev() {
                    frontier.push_front(Component {
                        anchor: ref_component.anchor.clone(),
                        ..Component::new(
                            ref_component.base.clone(),
                            component.affine() * ref_component.affine(),
                        )
                    });
                }
            }
        }
        inst.components = simple;
    }
    context.glyphs.set(glyph);
    Ok(())
}

/// Decompose the glyphs the `--decompose-components` flag or the source's
/// `decomposeComponents` filter asks for.
///
/// ufo2ft runs this as a pre filter, ahead of the consistency checks and
/// flattening below, so a composite that references a decomposed glyph
/// sees a simple glyph.
fn decompose_components(
    context: &Context,
    varc_glyphs: &HashSet<GlyphName>,
) -> Result<(), BadGlyph> {
    let static_metadata = context.static_metadata.get();
    let decompose_all = context.flags.contains(Flags::DECOMPOSE_COMPONENTS);
    let scope = static_metadata.misc.decompose_components.as_ref();
    if !decompose_all && scope.is_none() {
        return Ok(());
    }
    for glyph_name in context.preliminary_glyph_order.get().names() {
        let glyph = context.get_glyph(glyph_name.clone());
        if glyph.emit_to_binary
            && glyph
                .default_instance()
                .is_some_and(|inst| !inst.components.is_empty())
            && !varc_glyphs.contains(glyph_name)
            && (decompose_all || scope.is_some_and(|scope| scope.contains(glyph_name)))
        {
            convert_components_to_contours(context, &glyph)?;
        }
    }
    Ok(())
}

/// Run some optional transformations on the glyphs listed.
///
/// This includes decomposing components with non-identity 2x2 transforms, and
/// flattening nested composite glyphs so that they all have depth 1 (no
/// components that reference components).
fn apply_optional_transformations(
    context: &Context,
    glyph_order: &GlyphOrder,
    varc_glyphs: &HashSet<GlyphName>,
) -> Result<(), BadGlyph> {
    // If both --flatten-components and --decompose-transformed-components flags
    // are set, we want to decompose any transformed components first and *then*
    // flatten the rest. That's how fontmake (ufo2ft) does, and also tends to
    // keep more components, which usually means smaller glyf size.
    // https://github.com/googlefonts/fontc/issues/929
    if context
        .flags
        .contains(Flags::DECOMPOSE_TRANSFORMED_COMPONENTS)
    {
        for glyph_name in glyph_order.names() {
            let glyph = context.get_glyph(glyph_name.clone());
            if glyph.has_nonidentity_2x2() && !varc_glyphs.contains(glyph_name) {
                convert_components_to_contours(context, &glyph)?;
            }
        }
    }

    if context.flags.contains(Flags::FLATTEN_COMPONENTS) {
        for glyph_name in glyph_order.names() {
            if varc_glyphs.contains(glyph_name) {
                continue;
            }
            let glyph = context.get_glyph(glyph_name.clone());
            flatten_glyph(context, &glyph)?;
        }
    }

    Ok(())
}

fn ensure_notdef_exists_and_is_gid_0(
    context: &Context,
    glyph_order: &mut GlyphOrder,
) -> Result<(), BadGlyph> {
    // Make sure we have a .notdef and that it's gid 0
    match glyph_order.glyph_id(&GlyphName::NOTDEF) {
        Some(GlyphId16::NOTDEF) => (), // .notdef is gid 0; life is good
        Some(..) => {
            trace!("Move {} to gid 0", GlyphName::NOTDEF);
            glyph_order.set_glyph_id(&GlyphName::NOTDEF, 0);
        }
        None => {
            trace!("Generate {} and make it gid 0", GlyphName::NOTDEF);
            glyph_order.set_glyph_id(&GlyphName::NOTDEF, 0);
            let notdef = synthesize_notdef(context)?;
            context.glyphs.set(notdef);
        }
    }
    Ok(())
}

/// Create a (possibly variable) .notdef glyph
///
/// * see <https://github.com/googlefonts/ufo2ft/blob/b3895a96ca/Lib/ufo2ft/outlineCompiler.py#L1666-L1694>
/// * and <https://github.com/googlefonts/fontc/issues/1262>
fn synthesize_notdef(context: &Context) -> Result<Glyph, BadGlyph> {
    let static_metadata = context.static_metadata.get();
    let global_metrics = context.global_metrics.get();

    let mut builder = GlyphBuilder::new(GlyphName::NOTDEF);
    let upem = static_metadata.units_per_em;
    let width = (upem as f64 * 0.5).ot_round();
    let default = global_metrics.at(static_metadata.default_location());
    let default_outline = make_notdef_outline(upem, default.ascender.0, default.descender.0);
    // NOTE: Most glyphs have `None` heights, but here we are just matching ufo2ft:
    // See https://github.com/googlefonts/ufo2ft/blob/b3895a96/Lib/ufo2ft/outlineCompiler.py#L1656-L1
    let height = Some(default.ascender.0 - default.descender.0);

    builder.try_add_source(
        static_metadata.default_location(),
        GlyphInstance {
            width,
            height,
            contours: vec![default_outline],
            ..Default::default()
        },
    )?;
    if static_metadata.axes.is_empty() {
        return builder.build();
    }

    for location in static_metadata.variation_model.locations() {
        if location.is_default() {
            continue;
        }
        let metrics = global_metrics.at(location);
        if (
            metrics.ascender,
            metrics.descender,
            metrics.os2_typo_ascender,
            metrics.os2_typo_descender,
        ) == (
            default.ascender,
            default.descender,
            default.os2_typo_ascender,
            default.os2_typo_descender,
        ) {
            continue;
        }
        let outline = make_notdef_outline(upem, metrics.ascender.0, metrics.descender.0);

        let instance = GlyphInstance {
            width,
            height: Some(metrics.ascender.0 - metrics.descender.0),
            contours: vec![outline],
            ..Default::default()
        };
        builder.try_add_source(location, instance)?;
    }

    builder.build()
}

/// Make a tofu outline: a rectangle sized based on the provided metrics
fn make_notdef_outline(upm: u16, ascender: f64, descender: f64) -> BezPath {
    let upm = upm as f64;
    let width = OtRound::<u16>::ot_round(upm * 0.5) as f64;
    let stroke = OtRound::<u16>::ot_round(upm * 0.05) as f64;

    let mut path = BezPath::new();

    // outer box
    let x_min = stroke;
    let x_max = width - stroke;
    let y_max = ascender;
    let y_min = descender;
    path.move_to((x_min, y_min));
    path.line_to((x_max, y_min));
    path.line_to((x_max, y_max));
    path.line_to((x_min, y_max));
    path.line_to((x_min, y_min));
    path.close_path();

    // inner, cut out, box
    let x_min = x_min + stroke;
    let x_max = x_max - stroke;
    let y_max = y_max - stroke;
    let y_min = y_min + stroke;
    path.move_to((x_min, y_min));
    path.line_to((x_min, y_max));
    path.line_to((x_max, y_max));
    path.line_to((x_max, y_min));
    path.line_to((x_min, y_min));
    path.close_path();
    path
}

impl Work<Context, WorkId, Error> for GlyphOrderWork {
    fn id(&self) -> WorkId {
        WorkId::GlyphOrder
    }

    fn read_access(&self) -> Access<WorkId> {
        AccessBuilder::new()
            .variant(WorkId::StaticMetadata)
            .variant(WorkId::PreliminaryGlyphOrder)
            .variant(WorkId::PreliminaryGdefCategories)
            .variant(WorkId::GlobalMetrics)
            .variant(WorkId::ALL_GLYPHS)
            .variant(WorkId::ALL_ANCHORS)
            .build()
    }

    fn write_access(&self) -> Access<WorkId> {
        AccessBuilder::new()
            .variant(WorkId::StaticMetadata)
            .variant(WorkId::GlyphOrder)
            .variant(WorkId::GdefCategories)
            .variant(WorkId::ALL_GLYPHS)
            .variant(WorkId::ALL_ANCHORS)
            .build()
    }

    #[tracing::instrument(name = "fontir::GlyphOrderWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        // We should now have access to *all* the glyph IR
        // Some of it may need to be massaged to produce BE glyphs
        // In particular, glyphs with both paths and components need to push the path into a component

        // Drop references to non-existent components before anything else, so a
        // missing component can't cause its glyph (or its siblings) to be
        // decomposed. See https://github.com/googlefonts/fontc/issues/1858
        prune_missing_components(context);
        check_component_cycles(context)?;

        // Reject structurally inconsistent variable composites before any pass
        // pairs their components across sources.
        validate_variable_composites(context, &context.preliminary_glyph_order.get())?;

        // Propagate anchors from components to composites (if enabled)
        // This must happen BEFORE flattening non-export components, because after
        // flattening the component references are gone and we can't propagate from them.
        if context.flags.contains(Flags::PROPAGATE_ANCHORS) {
            propagate_all_anchors(context)?;
        }

        // Decompose variable composites into contours so they compile as
        // glyf/gvar glyphs.
        if !context.flags.contains(Flags::EMIT_VARC_TABLE) {
            decompose_all_variable_components(context)?;
            drop_glyph_axes(context)?;
        }

        flatten_all_non_export_components(context)?;

        // Compute final GDEF categories. When infer_from_anchors=true (glyphsLib), this
        // infers Base from anchors and prunes Ligature without anchors. When false (ufo2ft),
        // it just copies preliminary categories as-is.
        recompute_gdef_categories(context)?;

        let varc_glyphs = if context.flags.contains(Flags::EMIT_VARC_TABLE) {
            variable_composite_closure(context, &context.preliminary_glyph_order.get())
        } else {
            Default::default()
        };

        decompose_components(context, &varc_glyphs)?;

        // then generate the final glyph order and do final glyph processing
        let arc_current = context.preliminary_glyph_order.get();
        let current_glyph_order = &*arc_current;
        let original_glyphs: HashMap<_, _> = current_glyph_order
            .names()
            .map(|gn| (gn, context.get_glyph(gn.clone())))
            .collect();

        // Anything the source specifically said not to retain shouldn't end up in the final font
        let mut new_glyph_order = current_glyph_order.clone();
        for glyph_name in current_glyph_order.names() {
            let glyph = original_glyphs.get(glyph_name).unwrap();
            if !glyph.emit_to_binary {
                new_glyph_order.remove(glyph_name);
            }
        }

        // A closure member lowers to a VARC record, which also pairs its
        // ordinary components across sources by index. Flattening non-export
        // components may have changed the lists since the validation after
        // pruning.
        for name in new_glyph_order.names() {
            if varc_glyphs.contains(name) {
                let glyph = context.get_glyph(name.clone());
                validate_composite_consistency(&glyph)?;
                validate_constant_affine_2x2(&glyph)?;
            }
        }

        // Resolve component references to glyphs that are not retained by conversion to contours
        // Glyphs have to have consistent components at this point so it's safe to just check the default
        // See https://github.com/googlefonts/fontc/issues/532
        for glyph_name in new_glyph_order.names() {
            // We are only int
            let glyph = context.get_glyph(glyph_name.clone());
            if varc_glyphs.contains(glyph_name) {
                continue;
            }
            if let Some(default_inst) = glyph.default_instance() {
                for component in default_inst.components.iter() {
                    if !new_glyph_order.contains(&component.base) {
                        convert_components_to_contours(context, &glyph)?;
                    }
                }
            }
        }

        // Glyphs with paths and components, and glyphs whose component 2x2
        // transforms vary over designspace are not directly supported in fonts.
        // To resolve we must do one of:
        // 1) need to push their paths to a new glyph that is a component
        // 2) collapse such glyphs into a simple (contour-only) glyph
        //    fontmake (Python) prefers option 2.
        let mut todo = VecDeque::new();
        for glyph_name in new_glyph_order.names() {
            let glyph = original_glyphs.get(glyph_name).unwrap();
            if varc_glyphs.contains(glyph_name) {
                continue;
            }
            if !glyph.has_consistent_components() {
                log::debug!(
                    "Coalescing '{glyph_name}' into a simple glyph: \
                        component 2x2s vary across the designspace"
                );
                todo.push_back((GlyphOp::ConvertToContour, glyph.clone()));
            } else if glyph.has_overflowing_component_transforms() {
                log::debug!(
                    "Decomposing '{glyph_name}' into a simple glyph: \
                        component transforms overflow F2Dot14 [-2.0, 2.0] range"
                );
                todo.push_back((GlyphOp::ConvertToContour, glyph.clone()));
            } else if glyph.has_mixed_contours_and_components() {
                if context.flags.contains(Flags::PREFER_SIMPLE_GLYPHS) {
                    todo.push_back((GlyphOp::ConvertToContour, glyph.clone()));
                    log::debug!(
                        "Coalescing '{glyph_name}' into a simple glyph: 'prefer simple glyphs' is set."
                    );
                } else {
                    log::debug!("Moving contours of {glyph_name} to components");
                    todo.push_back((GlyphOp::MoveContoursToComponent, glyph.clone()));
                }
            }
        }
        resolve_inconsistencies(
            context,
            todo,
            &mut new_glyph_order,
            |op, glyph, order| match op {
                GlyphOp::ConvertToContour => convert_components_to_contours(context, glyph),
                GlyphOp::MoveContoursToComponent => {
                    move_contours_to_new_component(context, order, glyph)
                }
            },
        )?;
        drop(original_glyphs); // lets not accidentally use that from here on

        apply_optional_transformations(context, &new_glyph_order, &varc_glyphs)?;

        ensure_notdef_exists_and_is_gid_0(context, &mut new_glyph_order)?;

        // We now have the final static metadata
        // If the glyph order changed try not to forget about it
        if *current_glyph_order != new_glyph_order {
            if log_enabled!(log::Level::Trace) {
                let mut new_glyphs: Vec<_> =
                    new_glyph_order.difference(current_glyph_order).collect();
                new_glyphs.sort();
                trace!(
                    "Added {} additional glyphs: {new_glyphs:?}",
                    new_glyphs.len()
                )
            }
        } else {
            trace!("No new glyphs, final glyph order == preliminary glyph order");
        }

        // This must run after every pass that rebuilds glyphs.
        assign_lowerings(context, &new_glyph_order, &varc_glyphs);

        context.glyph_order.set(new_glyph_order);
        Ok(())
    }
}

/// Record how each glyph lowers to the binary.
fn assign_lowerings(context: &Context, glyph_order: &GlyphOrder, varc_glyphs: &HashSet<GlyphName>) {
    for name in glyph_order.names() {
        let glyph = context.get_glyph(name.clone());
        let lowering = if varc_glyphs.contains(name) {
            GlyphLowering::Varc
        } else if glyph.has_components() {
            GlyphLowering::GlyfComposite
        } else {
            GlyphLowering::GlyfContours
        };
        if glyph.lowering() != lowering {
            let mut glyph = (*glyph).clone();
            glyph.set_lowering(lowering);
            context.glyphs.set(glyph);
        }
    }
}

/// Recompute GDEF categories after anchor propagation.
///
/// Takes preliminary categories (Mark/Ligature/Base from source) and optionally
/// infers Base or prunes Ligature by inspecting propagated anchors, depending on
/// the source type (controlled by `infer_from_anchors` flag):
///
/// - **glyphsLib behavior** (`infer_from_anchors=true`): Infer Base from attaching
///   anchors; require attaching anchors for Ligature to be kept.
/// - **ufo2ft behavior** (`infer_from_anchors=false`): Use source categories as-is;
///   don't infer or prune based on anchors.
///
/// This breaks the circular dependency:
/// - Preliminary categories for ligatures and marks don't need anchors, and are used
///   by the anchor propagation algorithm;
/// - Final categories may include Base inferred from propagated anchors (glyphsLib).
fn recompute_gdef_categories(context: &Context) -> Result<(), Error> {
    use crate::ir::{AnchorKind, GdefCategories};
    use std::collections::BTreeMap;
    use write_fonts::tables::gdef::GlyphClassDef;

    let preliminary = context.preliminary_gdef_categories.get();

    // For sources with explicit categories, just clone preliminary->final directly
    if !preliminary.infer_from_anchors {
        context.gdef_categories.set(GdefCategories {
            categories: preliminary.categories.clone(),
        });
        return Ok(());
    }

    let mut final_categories = BTreeMap::new();

    for (_work_id, glyph) in context.glyphs.all() {
        let glyph_name = glyph.name.clone();
        if preliminary.excluded.contains(&glyph_name) {
            continue;
        }

        // Check if this glyph has attaching anchors (non-underscore) in any location.
        // Attaching anchors are anything that is not Mark (e.g. Base, Ligature,
        // CursiveEntry/Exit, even Caret). AnchorKind is parsed from name where
        // underscore prefix indicates marks.
        let has_attaching_anchor = context
            .anchors
            .try_get(&WorkId::Anchor(glyph_name.clone()))
            .is_some_and(|glyph_anchors| {
                glyph_anchors.anchors.iter().any(|anchor| {
                    // Glyphs.app (3.5) doesn't infer Base from anchors that
                    // only align components, such as `2top`
                    !matches!(&anchor.kind, AnchorKind::Mark(_)) && !anchor.kind.is_ignorable()
                })
            });

        // glyphsLib behavior: infer Base from anchors, require anchors for Ligature
        // <https://github.com/googlefonts/glyphsLib/blob/de5b4e34/Lib/glyphsLib/builder/features.py#L260-L270>
        let final_cat = match preliminary.categories.get(&glyph_name) {
            Some(GlyphClassDef::Mark) => Some(GlyphClassDef::Mark),
            Some(GlyphClassDef::Ligature) if has_attaching_anchor => Some(GlyphClassDef::Ligature),
            Some(GlyphClassDef::Ligature) => None, // Ligature without anchors is dropped
            Some(GlyphClassDef::Base) => Some(GlyphClassDef::Base),
            Some(GlyphClassDef::Component) => Some(GlyphClassDef::Component),
            _ if has_attaching_anchor => Some(GlyphClassDef::Base), // Infer Base from anchors
            _ => None,
        };

        if let Some(cat) = final_cat {
            final_categories.insert(glyph_name, cat);
        }
    }

    // Write final categories directly to context (no StaticMetadata cloning!)
    context.gdef_categories.set(GdefCategories {
        categories: final_categories,
    });

    Ok(())
}

#[cfg(test)]
mod tests {
    use std::collections::{BTreeSet, HashSet};

    use fontdrasil::{
        orchestration::Access,
        types::{Axes, Axis, GlyphName},
    };
    use kurbo::{Affine, BezPath, Rect, Shape};
    use rstest::rstest;

    use crate::{
        ir::{
            AnchorBuilder, Component, DecomposedTransform, FilterScope, GdefCategories,
            GlobalMetric, GlobalMetricsBuilder, Glyph, GlyphBuilder, GlyphInstance, GlyphOrder,
            PreliminaryGdefCategories, StaticMetadata,
        },
        orchestration::{Context, Flags, WorkId},
    };
    use write_fonts::tables::gdef::GlyphClassDef;

    use super::*;

    fn component_instance() -> GlyphInstance {
        GlyphInstance {
            components: vec![Component::new("component", Affine::translate((3.0, 3.0)))],
            ..Default::default()
        }
    }

    fn contour() -> BezPath {
        let mut path = BezPath::new();
        path.move_to((1.0, 1.0));
        path.line_to((2.0, 1.0));
        path.line_to((2.0, 2.0));
        path.close_path();
        path
    }

    fn contour_instance() -> GlyphInstance {
        GlyphInstance {
            contours: vec![contour()],
            ..Default::default()
        }
    }

    fn contour_and_component_instance() -> GlyphInstance {
        GlyphInstance {
            contours: contour_instance().contours,
            components: component_instance().components,
            ..Default::default()
        }
    }

    fn test_context() -> Context {
        let loc = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        test_context_with_locations(vec![loc])
    }

    // make a new `Context` that includes a variation model based on the
    // provided locations
    fn test_context_with_locations(locations: Vec<NormalizedLocation>) -> Context {
        let axes = locations
            .iter()
            .flat_map(|loc| loc.axis_tags())
            .collect::<BTreeSet<_>>();
        let axes = axes
            .into_iter()
            .map(|tag| Axis::for_test(&tag.to_string()))
            .collect::<Vec<_>>();
        let meta = StaticMetadata::new(
            1000,
            Default::default(),
            axes,
            Vec::new(),
            locations.into_iter().collect(),
            None,
            1.0,
            None,
            false,
        )
        .unwrap();
        let ctx = Context::new_root(Flags::default()).copy_for_work(Access::All, Access::All);
        ctx.static_metadata.set(meta);
        ctx
    }

    struct DeepComponent {
        simple_glyph: Glyph,
        // Reuses simple_glyph
        shallow_component: Glyph,
        // Reuses shallow_component
        deep_component: Glyph,
    }

    impl DeepComponent {
        fn write_to(&self, context: &Context) {
            context.glyphs.set(self.simple_glyph.clone());
            context.glyphs.set(self.shallow_component.clone());
            context.glyphs.set(self.deep_component.clone());
        }

        fn glyph_order(&self) -> GlyphOrder {
            let mut order = GlyphOrder::new();
            order.insert(self.simple_glyph.name.clone());
            order.insert(self.shallow_component.name.clone());
            order.insert(self.deep_component.name.clone());
            order
        }
    }

    fn deep_component() -> DeepComponent {
        let simple_glyph_name = "shape";
        let shallow_component_name = "c1";
        DeepComponent {
            // base shape
            simple_glyph: static_contour_glyph(simple_glyph_name),
            // add c1, reusing shape w/90 degrees ccw rotation: x-basis 0,1 y-basis -1,0
            shallow_component: static_component_glyph(
                shallow_component_name,
                simple_glyph_name.into(),
                Affine::new([0.0, -1.0, 1.0, 0.0, 0.0, 0.0]),
            ),
            // add c2, reusing c1 w/translation
            deep_component: static_component_glyph(
                "c2",
                shallow_component_name.into(),
                Affine::translate((5.0, 0.0)),
            ),
        }
    }

    fn make_notdef_with_ascenders(ascender: &[(&NormalizedLocation, f64)]) -> Glyph {
        let context = test_context_with_locations(ascender.iter().map(|x| x.0.clone()).collect());
        let mut global_metrics = GlobalMetricsBuilder::new();
        for (loc, val) in ascender {
            global_metrics.populate_defaults(loc, 1000, None, Some(*val), Some(0.0), None);
        }
        let global_metrics = global_metrics
            .build(&context.static_metadata.get().axes)
            .unwrap();
        context.global_metrics.set(global_metrics);
        synthesize_notdef(&context).unwrap()
    }

    #[test]
    fn variable_notdef() {
        let [loc0, loc1] = make_wght_locations([0.0, 1.0]);
        let notdef = make_notdef_with_ascenders(&[(&loc0, 600.), (&loc1, 700.)]);
        assert_eq!(notdef.sources()[&loc0].height, Some(600.));
        assert_eq!(notdef.sources()[&loc1].height, Some(700.));
    }

    #[test]
    fn non_variable_notdef() {
        let [loc0, loc1] = make_wght_locations([0.0, 1.0]);
        let notdef = make_notdef_with_ascenders(&[(&loc0, 600.), (&loc1, 600.)]);
        assert_eq!(notdef.sources().len(), 1);
        assert_eq!(notdef.sources()[&loc0].height, Some(600.));
    }

    /// When os2_typo_ascender varies across masters but the outline ascender/descender
    /// are constant, the .notdef should still have sources at all locations so that
    /// the vertical phantom point deltas are captured in gvar.
    #[test]
    fn variable_notdef_from_typo_metrics() {
        let [loc0, loc1] = make_wght_locations([0.0, 1.0]);
        let context = test_context_with_locations(vec![loc0.clone(), loc1.clone()]);
        let mut global_metrics = GlobalMetricsBuilder::new();
        // Pre-set varying Os2TypoAscender before populate_defaults
        global_metrics.set(GlobalMetric::Os2TypoAscender, loc0.clone(), 1000.0);
        global_metrics.set(GlobalMetric::Os2TypoAscender, loc1.clone(), 1050.0);
        // Constant outline ascender/descender across both locations
        for loc in [&loc0, &loc1] {
            global_metrics.populate_defaults(loc, 1000, None, Some(800.0), Some(-200.0), None);
        }
        let global_metrics = global_metrics
            .build(&context.static_metadata.get().axes)
            .unwrap();
        context.global_metrics.set(global_metrics);
        let notdef = synthesize_notdef(&context).unwrap();

        // Both locations have sources; phantom points pick up varying
        // os2_typo_ascender via the fallback in GlyphInstance::vertical_origin()
        assert_eq!(notdef.sources().len(), 2);
    }

    #[test]
    fn has_components_and_contours_false() {
        let mut glyph = GlyphBuilder::new("duck".into());
        glyph
            .try_add_source(
                &NormalizedLocation::for_pos(&[("wght", 0.0)]),
                component_instance(),
            )
            .unwrap();
        glyph
            .try_add_source(
                &NormalizedLocation::for_pos(&[("wght", 1.0)]),
                contour_instance(),
            )
            .unwrap();
        let glyph = glyph.build().unwrap();
        assert!(!glyph.has_mixed_contours_and_components());
    }

    #[test]
    fn has_components_and_contours_true() {
        let mut glyph = GlyphBuilder::new("duck".into());
        glyph
            .try_add_source(
                &NormalizedLocation::for_pos(&[("wght", 0.0)]),
                contour_and_component_instance(),
            )
            .unwrap();
        let glyph = glyph.build().unwrap();
        assert!(glyph.has_mixed_contours_and_components());
    }

    #[test]
    fn names_for_derivatives() {
        let mut names = GlyphOrder::new();
        assert_eq!(
            GlyphName::from("duck.0"),
            name_for_derivative(&"duck".into(), &names)
        );

        names.insert(GlyphName::from("mallard"));
        names.insert(GlyphName::from("duck.2"));
        names.insert(GlyphName::from("duck.0"));
        assert_eq!(
            GlyphName::from("duck.1"),
            name_for_derivative(&"duck".into(), &names)
        );
    }

    fn static_contour_glyph(name: &str) -> Glyph {
        let mut glyph = TestGlyph::new(name);
        glyph.add_contour(contour());
        glyph.0
    }

    fn variable_contour_glyph(name: &str) -> Glyph {
        let [loc1, loc2] = make_wght_locations([0.0, 1.0]);
        let mut glyph = TestGlyph::new(name);
        glyph.add_var_contour(&[(&loc1, contour()), (&loc2, contour())]);
        glyph.0
    }

    fn static_component_glyph(name: &str, base: GlyphName, transform: Affine) -> Glyph {
        let mut glyph = TestGlyph::new(name);
        glyph.add_component(base.as_str(), transform);
        glyph.0
    }

    fn contour_and_component_weight_glyph(name: &str) -> Glyph {
        let mut glyph = GlyphBuilder::new(name.into());
        glyph
            .try_add_source(
                &NormalizedLocation::for_pos(&[("wght", 0.0)]),
                contour_and_component_instance(),
            )
            .unwrap();
        glyph
            .try_add_source(
                &NormalizedLocation::for_pos(&[("wght", 1.0)]),
                contour_and_component_instance(),
            )
            .unwrap();
        glyph.build().unwrap()
    }

    fn assert_simple(glyph: &Glyph) {
        assert!(glyph.sources().values().all(|gi| gi.components.is_empty()));
        assert!(glyph.sources().values().all(|gi| !gi.contours.is_empty()));
    }

    #[test]
    fn split_a_glyph() {
        let split_me = contour_and_component_weight_glyph("glyphname");
        let (simple, composite) = split_glyph(&GlyphOrder::new(), &split_me).unwrap();

        let expected_locs = split_me.sources().keys().collect::<HashSet<_>>();
        assert_eq!(
            expected_locs,
            simple.sources().keys().collect::<HashSet<_>>()
        );
        assert_eq!(
            expected_locs,
            composite.sources().keys().collect::<HashSet<_>>()
        );

        assert_simple(&simple);
        assert!(
            composite
                .sources()
                .values()
                .all(|gi| gi.contours.is_empty())
        );
        assert!(
            composite
                .sources()
                .values()
                .all(|gi| !gi.components.is_empty())
        );
    }

    #[test]
    fn components_to_contours_shallow() {
        let coalesce_me = contour_and_component_weight_glyph("coalesce_me");

        let context = test_context();
        context.glyphs.set(variable_contour_glyph("component"));

        convert_components_to_contours(&context, &coalesce_me).unwrap();
        let simple = context.get_glyph(coalesce_me.name.clone());
        assert_simple(&simple);

        // Our sample is unimaginative; both weights are identical
        for (loc, inst) in simple.sources().iter() {
            assert_eq!(
                // The original contour, and the component w/transform
                vec!["M1,1 L2,1 L2,2 Z", "M4,4 L5,4 L5,5 Z",],
                inst.contours
                    .iter()
                    .map(|bez| bez.to_svg())
                    .collect::<Vec<_>>(),
                "At {loc:?}"
            );
        }
    }

    #[test]
    fn interpolates_variable_components() {
        let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let loc1 = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        let context = test_context_with_locations(vec![loc0.clone(), loc1.clone()]);

        let vc = |translate_x: f64| {
            Component::new_variable(
                "base",
                DecomposedTransform {
                    translate_x: Some(translate_x),
                    ..Default::default()
                },
                NormalizedLocation::for_pos(&[("wght", 0.0)]),
                false,
            )
        };
        let mut composite = GlyphBuilder::new("composite".into());
        composite
            .try_add_source(
                &loc0,
                GlyphInstance {
                    components: vec![vc(0.0)],
                    ..Default::default()
                },
            )
            .unwrap();
        composite
            .try_add_source(
                &loc1,
                GlyphInstance {
                    components: vec![vc(100.0)],
                    ..Default::default()
                },
            )
            .unwrap();
        let composite = composite.build().unwrap();

        // A synthesized mid instance carries the interpolated variable component.
        let mid = NormalizedLocation::for_pos(&[("wght", 0.5)]);
        let inst = instantiate_instance(&composite, &mid, &context).unwrap();
        assert_eq!(1, inst.components.len());
        assert_eq!("base", inst.components[0].base.as_str());
        let ComponentTransform::Decomposed(transform) = &inst.components[0].transform else {
            panic!(
                "expected a decomposed transform, got {:?}",
                inst.components[0].transform
            );
        };
        assert_eq!(Some(50.0), transform.translate_x);
    }

    #[test]
    fn interpolation_keeps_fields_set_in_any_source() {
        let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let loc1 = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        let context = test_context_with_locations(vec![loc0.clone(), loc1.clone()]);

        let vc = |transform: DecomposedTransform| {
            Component::new_variable(
                "base",
                transform,
                NormalizedLocation::for_pos(&[("wght", 0.0)]),
                false,
            )
        };
        // translate_y is only set in the non-default source.
        let mut composite = GlyphBuilder::new("composite".into());
        composite
            .try_add_source(
                &loc0,
                GlyphInstance {
                    components: vec![vc(DecomposedTransform::default())],
                    ..Default::default()
                },
            )
            .unwrap();
        composite
            .try_add_source(
                &loc1,
                GlyphInstance {
                    components: vec![vc(DecomposedTransform {
                        translate_y: Some(100.0),
                        ..Default::default()
                    })],
                    ..Default::default()
                },
            )
            .unwrap();
        let composite = composite.build().unwrap();

        let mid = NormalizedLocation::for_pos(&[("wght", 0.5)]);
        let inst = instantiate_instance(&composite, &mid, &context).unwrap();
        let ComponentTransform::Decomposed(transform) = &inst.components[0].transform else {
            panic!(
                "expected a decomposed transform, got {:?}",
                inst.components[0].transform
            );
        };
        assert_eq!(Some(50.0), transform.translate_y);
    }

    #[test]
    fn interpolates_glyph_local_axes() {
        // `foo` is an axis of the glyph, not of the font.
        let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0), ("foo", 0.0)]);
        let loc1 = NormalizedLocation::for_pos(&[("wght", 0.0), ("foo", 1.0)]);
        let context =
            test_context_with_locations(vec![NormalizedLocation::for_pos(&[("wght", 0.0)])]);

        let square_at = |x: f64| {
            let mut path = BezPath::new();
            path.move_to((x, 0.0));
            path.line_to((x + 1.0, 0.0));
            path.line_to((x + 1.0, 1.0));
            path.close_path();
            GlyphInstance {
                contours: vec![path],
                ..Default::default()
            }
        };
        let mut glyph = GlyphBuilder::new("base".into());
        glyph.try_add_source(&loc0, square_at(0.0)).unwrap();
        glyph.try_add_source(&loc1, square_at(100.0)).unwrap();
        let mut glyph = glyph.build().unwrap();
        glyph.set_axes(Axes::for_test(&["foo"]));

        let mid = NormalizedLocation::for_pos(&[("wght", 0.0), ("foo", 0.5)]);
        let inst = instantiate_instance(&glyph, &mid, &context).unwrap();
        assert_eq!(
            vec!["M50,0 L51,0 L51,1 Z"],
            inst.contours.iter().map(|b| b.to_svg()).collect::<Vec<_>>(),
        );
    }

    #[test]
    fn decomposed_transform_to_affine() {
        // A translate composes to a plain translation.
        let t = DecomposedTransform {
            translate_x: Some(10.0),
            translate_y: Some(-5.0),
            ..Default::default()
        };
        assert_eq!(t.to_affine(), Affine::translate((10.0, -5.0)));
        // The all-absent transform is the identity.
        assert_eq!(DecomposedTransform::default().to_affine(), Affine::IDENTITY);
        // A 90° (counter-clockwise) rotation sends (1, 0) to (0, 1).
        let r = DecomposedTransform {
            rotation: Some(90.0),
            ..Default::default()
        };
        let p = r.to_affine() * kurbo::Point::new(1.0, 0.0);
        assert!(
            (p.x - 0.0).abs() < 1e-9 && (p.y - 1.0).abs() < 1e-9,
            "expected ~(0, 1), got {p:?}"
        );
        let ss = DecomposedTransform {
            scale_x: Some(2.0),
            scale_y: Some(1.0),
            skew_x: Some(45.0),
            ..Default::default()
        };
        let coeffs = ss.to_affine().as_coeffs();
        let expected = [2.0, 0.0, 2.0, 1.0, 0.0, 0.0];
        assert!(
            coeffs
                .iter()
                .zip(expected)
                .all(|(a, b)| (a - b).abs() < 1e-9),
            "expected ~{expected:?}, got {coeffs:?}"
        );
    }

    #[test]
    fn decompose_variable_component() {
        let context = test_context();
        // A plain contour glyph, referenced by the composite below.
        let mut base = GlyphBuilder::new("base".into());
        base.try_add_source(
            &NormalizedLocation::for_pos(&[("wght", 0.0)]),
            contour_instance(),
        )
        .unwrap();
        context.glyphs.set(base.build().unwrap());

        // A composite that places `base` with a translation, pinned at wght 0.
        let mut composite = GlyphBuilder::new("composite".into());
        composite
            .try_add_source(
                &NormalizedLocation::for_pos(&[("wght", 0.0)]),
                GlyphInstance {
                    components: vec![Component::new_variable(
                        "base",
                        DecomposedTransform {
                            translate_x: Some(10.0),
                            translate_y: Some(20.0),
                            ..Default::default()
                        },
                        NormalizedLocation::for_pos(&[("wght", 0.0)]),
                        false,
                    )],
                    ..Default::default()
                },
            )
            .unwrap();
        let composite = composite.build().unwrap();

        decompose_variable_components_for_glyph(&context, &composite, &Default::default()).unwrap();

        let simple = context.get_glyph("composite");
        assert_simple(&simple);
        for (loc, inst) in simple.sources().iter() {
            assert!(inst.components.is_empty(), "At {loc:?}");
            assert_eq!(
                // `base`'s contour, translated by (10, 20).
                vec!["M11,21 L12,21 L12,22 Z"],
                inst.contours.iter().map(|b| b.to_svg()).collect::<Vec<_>>(),
                "At {loc:?}"
            );
        }
    }

    #[test]
    fn decompose_variable_component_with_composite_base() {
        // The base is itself a plain glyf composite.
        let context = test_context();
        let loc = NormalizedLocation::for_pos(&[("wght", 0.0)]);

        let mut base = GlyphBuilder::new("base".into());
        base.try_add_source(&loc, contour_instance()).unwrap();
        context.glyphs.set(base.build().unwrap());

        // `boxed` draws `base` through an ordinary component, no contours of its own.
        let mut boxed = GlyphBuilder::new("boxed".into());
        boxed
            .try_add_source(
                &loc,
                GlyphInstance {
                    components: vec![Component::new("base", Affine::translate((0.0, 5.0)))],
                    ..Default::default()
                },
            )
            .unwrap();
        context.glyphs.set(boxed.build().unwrap());

        // `composite` places `boxed` with a translation via a variable component.
        let mut composite = GlyphBuilder::new("composite".into());
        composite
            .try_add_source(
                &loc,
                GlyphInstance {
                    components: vec![Component::new_variable(
                        "boxed",
                        DecomposedTransform {
                            translate_x: Some(10.0),
                            translate_y: Some(20.0),
                            ..Default::default()
                        },
                        NormalizedLocation::for_pos(&[("wght", 0.0)]),
                        false,
                    )],
                    ..Default::default()
                },
            )
            .unwrap();
        let composite = composite.build().unwrap();

        decompose_variable_components_for_glyph(&context, &composite, &Default::default()).unwrap();

        let simple = context.get_glyph("composite");
        assert_simple(&simple);
        // `base`'s contour, translated by (10, 20) then by (0, 5).
        assert_eq!(
            vec!["M11,26 L12,26 L12,27 Z"],
            simple
                .default_instance()
                .unwrap()
                .contours
                .iter()
                .map(|b| b.to_svg())
                .collect::<Vec<_>>(),
        );
    }

    #[test]
    fn decompose_nested_reset_uses_font_location() {
        // parent pins mid at wght 1. mid references base with
        // reset_unspecified_axes and no wght of its own, so base follows the
        // font location (wght 0), not the pin.
        let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let loc1 = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        let context = test_context_with_locations(vec![loc0.clone(), loc1.clone()]);

        let square_at = |x: f64| {
            let mut path = BezPath::new();
            path.move_to((x, 0.0));
            path.line_to((x + 1.0, 0.0));
            path.line_to((x + 1.0, 1.0));
            path.close_path();
            GlyphInstance {
                contours: vec![path],
                ..Default::default()
            }
        };
        let mut base = GlyphBuilder::new("base".into());
        base.try_add_source(&loc0, square_at(100.0)).unwrap();
        base.try_add_source(&loc1, square_at(200.0)).unwrap();
        context.glyphs.set(base.build().unwrap());

        let reset_vc = Component::new_variable(
            "base",
            DecomposedTransform::default(),
            NormalizedLocation::new(),
            true,
        );
        let mut mid = GlyphBuilder::new("mid".into());
        for loc in [&loc0, &loc1] {
            mid.try_add_source(
                loc,
                GlyphInstance {
                    components: vec![reset_vc.clone()],
                    ..Default::default()
                },
            )
            .unwrap();
        }
        let mid = mid.build().unwrap();
        context.glyphs.set(mid.clone());

        let mut parent = GlyphBuilder::new("parent".into());
        parent
            .try_add_source(
                &loc0,
                GlyphInstance {
                    components: vec![Component::new_variable(
                        "mid",
                        DecomposedTransform::default(),
                        NormalizedLocation::for_pos(&[("wght", 1.0)]),
                        false,
                    )],
                    ..Default::default()
                },
            )
            .unwrap();
        let parent = parent.build().unwrap();
        context.glyphs.set(parent.clone());

        let originals: HashMap<GlyphName, Arc<Glyph>> = [&mid, &parent]
            .into_iter()
            .map(|g| (g.name.clone(), Arc::new(g.clone())))
            .collect();
        decompose_variable_components_for_glyph(&context, &parent, &originals).unwrap();

        assert_eq!(
            vec!["M100,0 L101,0 L101,1 Z"],
            context
                .get_glyph("parent")
                .default_instance()
                .unwrap()
                .contours
                .iter()
                .map(|b| b.to_svg())
                .collect::<Vec<_>>(),
        );
    }

    #[test]
    fn decompose_keeps_referenced_glyph_intermediate_masters() {
        // base has an intermediate master the composite lacks. The decomposed
        // composite must gain a source there so gvar does not interpolate
        // across it.
        let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let loc_mid = NormalizedLocation::for_pos(&[("wght", 0.5)]);
        let loc1 = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        let context =
            test_context_with_locations(vec![loc0.clone(), loc_mid.clone(), loc1.clone()]);

        let square_at = |x: f64| {
            let mut path = BezPath::new();
            path.move_to((x, 0.0));
            path.line_to((x + 1.0, 0.0));
            path.line_to((x + 1.0, 1.0));
            path.close_path();
            GlyphInstance {
                contours: vec![path],
                ..Default::default()
            }
        };
        let mut base = GlyphBuilder::new("base".into());
        base.try_add_source(&loc0, square_at(0.0)).unwrap();
        base.try_add_source(&loc_mid, square_at(500.0)).unwrap();
        base.try_add_source(&loc1, square_at(100.0)).unwrap();
        context.glyphs.set(base.build().unwrap());

        let vc = Component::new_variable(
            "base",
            DecomposedTransform::default(),
            NormalizedLocation::new(),
            true,
        );
        let mut composite = GlyphBuilder::new("composite".into());
        for loc in [&loc0, &loc1] {
            composite
                .try_add_source(
                    loc,
                    GlyphInstance {
                        components: vec![vc.clone()],
                        ..Default::default()
                    },
                )
                .unwrap();
        }
        let composite = composite.build().unwrap();

        decompose_variable_components_for_glyph(&context, &composite, &Default::default()).unwrap();

        let simple = context.get_glyph("composite");
        assert_simple(&simple);
        let inst = simple
            .sources()
            .get(&loc_mid)
            .expect("intermediate master kept");
        assert_eq!(
            vec!["M500,0 L501,0 L501,1 Z"],
            inst.contours.iter().map(|b| b.to_svg()).collect::<Vec<_>>(),
        );
    }

    #[test]
    fn decompose_keeps_intermediate_masters_under_nested_reset() {
        // parent pins mid at wght 1, but mid reaches base through a reset
        // component, which samples base at the font location. base's wght 0.5
        // master must still map back onto parent.
        let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let loc_mid = NormalizedLocation::for_pos(&[("wght", 0.5)]);
        let loc1 = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        let context =
            test_context_with_locations(vec![loc0.clone(), loc_mid.clone(), loc1.clone()]);

        let square_at = |x: f64| {
            let mut path = BezPath::new();
            path.move_to((x, 0.0));
            path.line_to((x + 1.0, 0.0));
            path.line_to((x + 1.0, 1.0));
            path.close_path();
            GlyphInstance {
                contours: vec![path],
                ..Default::default()
            }
        };
        let mut base = GlyphBuilder::new("base".into());
        base.try_add_source(&loc0, square_at(0.0)).unwrap();
        base.try_add_source(&loc_mid, square_at(500.0)).unwrap();
        base.try_add_source(&loc1, square_at(100.0)).unwrap();
        context.glyphs.set(base.build().unwrap());

        let reset_vc = Component::new_variable(
            "base",
            DecomposedTransform::default(),
            NormalizedLocation::new(),
            true,
        );
        let mut mid = GlyphBuilder::new("mid".into());
        for loc in [&loc0, &loc1] {
            mid.try_add_source(
                loc,
                GlyphInstance {
                    components: vec![reset_vc.clone()],
                    ..Default::default()
                },
            )
            .unwrap();
        }
        let mid = mid.build().unwrap();
        context.glyphs.set(mid.clone());

        let mut parent = GlyphBuilder::new("parent".into());
        for loc in [&loc0, &loc1] {
            parent
                .try_add_source(
                    loc,
                    GlyphInstance {
                        components: vec![Component::new_variable(
                            "mid",
                            DecomposedTransform::default(),
                            NormalizedLocation::for_pos(&[("wght", 1.0)]),
                            false,
                        )],
                        ..Default::default()
                    },
                )
                .unwrap();
        }
        let parent = parent.build().unwrap();

        let originals: HashMap<GlyphName, Arc<Glyph>> = [("mid".into(), Arc::new(mid))].into();
        decompose_variable_components_for_glyph(&context, &parent, &originals).unwrap();

        let inst = context.get_glyph("parent");
        let inst = inst
            .sources()
            .get(&loc_mid)
            .expect("intermediate master kept");
        assert_eq!(
            vec!["M500,0 L501,0 L501,1 Z"],
            inst.contours.iter().map(|b| b.to_svg()).collect::<Vec<_>>(),
        );
    }

    #[test]
    fn decompose_keeps_referenced_glyph_corner_masters() {
        // composite has masters at wght=0 and wght=1. base also has a master at
        // wght=1 wdth=1. The decomposed composite needs a source at wght=1 wdth=1.
        let loc =
            |wght: f64, wdth: f64| NormalizedLocation::for_pos(&[("wght", wght), ("wdth", wdth)]);
        let context = test_context_with_locations(vec![
            loc(0.0, 0.0),
            loc(1.0, 0.0),
            loc(0.0, 1.0),
            loc(1.0, 1.0),
        ]);

        let square_at = |x: f64| {
            let mut path = BezPath::new();
            path.move_to((x, 0.0));
            path.line_to((x + 1.0, 0.0));
            path.line_to((x + 1.0, 1.0));
            path.close_path();
            GlyphInstance {
                contours: vec![path],
                ..Default::default()
            }
        };
        let mut base = GlyphBuilder::new("base".into());
        for (wght, wdth, x) in [
            (0.0, 0.0, 0.0),
            (1.0, 0.0, 100.0),
            (0.0, 1.0, 10.0),
            (1.0, 1.0, 500.0),
        ] {
            base.try_add_source(&loc(wght, wdth), square_at(x)).unwrap();
        }
        context.glyphs.set(base.build().unwrap());

        let mut composite = GlyphBuilder::new("composite".into());
        for wght in [0.0, 1.0] {
            composite
                .try_add_source(
                    &loc(wght, 0.0),
                    GlyphInstance {
                        components: vec![Component::new_variable(
                            "base",
                            DecomposedTransform::default(),
                            NormalizedLocation::for_pos(&[("wght", wght)]),
                            false,
                        )],
                        ..Default::default()
                    },
                )
                .unwrap();
        }
        let composite = composite.build().unwrap();

        decompose_variable_components_for_glyph(&context, &composite, &Default::default()).unwrap();

        let simple = context.get_glyph("composite");
        assert_simple(&simple);
        let inst = simple
            .sources()
            .get(&loc(1.0, 1.0))
            .expect("corner master kept");
        assert_eq!(
            vec!["M500,0 L501,0 L501,1 Z"],
            inst.contours.iter().map(|b| b.to_svg()).collect::<Vec<_>>(),
        );
    }

    #[test]
    fn decompose_variable_component_self_reference_is_skipped() {
        // A component pointing back at its own glyph is skipped as a cycle.
        let context = test_context();
        let loc = NormalizedLocation::for_pos(&[("wght", 0.0)]);

        let mut selfref = GlyphBuilder::new("selfref".into());
        selfref
            .try_add_source(
                &loc,
                GlyphInstance {
                    contours: vec![contour()],
                    components: vec![Component::new_variable(
                        "selfref",
                        DecomposedTransform {
                            translate_x: Some(10.0),
                            translate_y: Some(20.0),
                            ..Default::default()
                        },
                        NormalizedLocation::for_pos(&[("wght", 0.0)]),
                        false,
                    )],
                    ..Default::default()
                },
            )
            .unwrap();
        let selfref = selfref.build().unwrap();
        context.glyphs.set(selfref.clone());

        decompose_variable_components_for_glyph(&context, &selfref, &Default::default()).unwrap();

        let simple = context.get_glyph("selfref");
        assert_simple(&simple);
        // Only the original contour survives.
        assert_eq!(
            vec!["M1,1 L2,1 L2,2 Z"],
            simple
                .default_instance()
                .unwrap()
                .contours
                .iter()
                .map(|b| b.to_svg())
                .collect::<Vec<_>>(),
        );
    }

    #[test]
    fn components_to_contours_deep() {
        let test_data = deep_component();
        let context = test_context();
        test_data.write_to(&context);

        let mut nested_components = TestGlyph::new("g");
        nested_components
            .add_contour(contour())
            .add_component(test_data.shallow_component.name.as_str(), Affine::IDENTITY)
            .add_component(
                test_data.shallow_component.name.as_str(),
                Affine::translate((0.0, 2.0)),
            )
            .add_component(
                test_data.deep_component.name.as_str(),
                Affine::translate((0.0, 5.0)),
            );

        convert_components_to_contours(&context, &nested_components.0).unwrap();
        let simple = context.get_glyph("g");
        assert_simple(&simple);
        assert_eq!(1, simple.sources().len());
        let inst = simple.default_instance().unwrap();

        assert_eq!(
            vec![
                // The original shape
                "M1,1 L2,1 L2,2 Z",
                // c1: shape rotated 90 degrees ccw
                "M1,-1 L1,-2 L2,-2 Z",
                // c1 moved by (0, 2)
                "M1,1 L1,0 L2,0 Z",
                // c2 moved by (0,5), c2 is c1 moved by (5,0)
                "M6,4 L6,3 L7,3 Z",
            ],
            inst.contours
                .iter()
                .map(|bez| bez.to_svg())
                .collect::<Vec<_>>(),
        );
    }

    #[test]
    fn components_to_contours_retains_direction() {
        // A transform with a negative determinant changes contour direction
        // Our contour conversion should reverse the contour when this occurs
        let the_neg = Affine::new([1.0, 2.0, 2.0, 1.0, 0.0, 0.0]);
        assert!(the_neg.determinant() < 0.0);

        // base shape
        let mut reuse_me = TestGlyph::new("shape");
        reuse_me.add_contour(contour());
        let mut glyph = TestGlyph::new("g");
        glyph.add_component("shape", the_neg);

        let context = test_context();
        context.glyphs.set(reuse_me.0);

        convert_components_to_contours(&context, &glyph.0).unwrap();
        let simple = context.get_glyph("g");
        assert_simple(&simple);
        assert_eq!(1, simple.sources().len());
        let inst = simple.sources().values().next().unwrap();

        // what we should get back is the contour with the_neg applied, reversed because
        // the_neg is notoriously negative in determinant
        let expected = the_neg * contour();
        let expected = expected.reverse_subpaths().to_svg();

        assert_eq!(
            vec![expected],
            inst.contours
                .iter()
                .map(|bez| bez.to_svg())
                .collect::<Vec<_>>(),
        );
    }

    #[test]
    fn components_to_contours_inconsistent_components_is_error() {
        let [loc0, loc1, loc2] = make_wght_locations([0.0, 0.5, 1.0]);
        let context = test_context_with_locations(vec![loc0.clone(), loc1.clone(), loc2.clone()]);
        context.glyphs.set(static_contour_glyph("a"));
        context.glyphs.set(static_contour_glyph("b"));

        // same components, but in a different order at one location
        let instance = |names: &[&str]| GlyphInstance {
            components: names
                .iter()
                .map(|name| Component::new(*name, Affine::IDENTITY))
                .collect(),
            ..Default::default()
        };
        let glyph = Glyph::new(
            "g".into(),
            true,
            Default::default(),
            HashMap::from([
                (loc0, instance(&["a", "b"])),
                (loc1, instance(&["b", "a"])),
                (loc2, instance(&["a", "b"])),
            ]),
        )
        .unwrap();

        let err = convert_components_to_contours(&context, &glyph).unwrap_err();
        assert_eq!(
            err.to_string(),
            "Invalid source glyph 'g': 'components differ between sources: \
             [a, b] at Normalized {wght: 0.00}, Normalized {wght: 1.00}; \
             [b, a] at Normalized {wght: 0.50}'"
        );
    }

    #[test]
    fn components_to_contours_inconsistent_nested_components_is_error() {
        let [loc0, loc1] = make_wght_locations([0.0, 1.0]);
        let context = test_context_with_locations(vec![loc0.clone(), loc1.clone()]);
        context.glyphs.set(static_contour_glyph("slash"));

        // 'backslash' is a component in one master and contours in the other
        let mut backslash = TestGlyph::new("backslash");
        backslash
            .add_var_component("slash", &[(&loc0, Affine::IDENTITY)])
            .add_var_contour(&[(&loc1, contour())]);
        context.glyphs.set(backslash.0);

        let mut glyph = TestGlyph::new("g");
        glyph.add_var_component(
            "backslash",
            &[(&loc0, Affine::IDENTITY), (&loc1, Affine::IDENTITY)],
        );

        // the error names the inconsistent component, not the composite
        let err = convert_components_to_contours(&context, &glyph.0).unwrap_err();
        assert_eq!(
            err.to_string(),
            "Invalid source glyph 'backslash': 'components differ between sources: \
             [] at Normalized {wght: 1.00}; [slash] at Normalized {wght: 0.00}'"
        );
    }

    fn adjust_transform_for_each_instance(
        glyph: &Glyph,
        adjust_nth: impl Fn(usize) -> Affine,
    ) -> Glyph {
        assert!(
            glyph.sources().len() > 1,
            "this operation is meaningless w/o multiple sources"
        );
        let mut glyph = GlyphBuilder::from(glyph.clone());
        glyph
            .sources
            .values_mut()
            .enumerate()
            .for_each(|(i, inst)| {
                inst.components.iter_mut().for_each(|c| {
                    c.transform = ComponentTransform::Affine(c.affine() * adjust_nth(i))
                });
            });
        glyph.build().unwrap()
    }

    #[test]
    fn component_with_varied_transform() {
        let glyph = contour_and_component_weight_glyph("nameless");
        let mut glyph: GlyphBuilder = glyph.into();
        glyph
            .sources
            .values_mut()
            .for_each(|inst| inst.contours.clear());
        let glyph = adjust_transform_for_each_instance(&glyph.build().unwrap(), |i| {
            Affine::scale(i as f64)
        });

        let context = test_context();
        context.glyphs.set(variable_contour_glyph("component"));

        convert_components_to_contours(&context, &glyph).unwrap();
        let simple = context.get_glyph(glyph.name.clone());
        assert_simple(&simple);
    }

    #[test]
    fn contour_and_component_with_varied_transform() {
        let glyph = contour_and_component_weight_glyph("nameless");
        let glyph = adjust_transform_for_each_instance(&glyph, |i| Affine::scale(i as f64));

        let context = test_context();
        context.glyphs.set(variable_contour_glyph("component"));

        convert_components_to_contours(&context, &glyph).unwrap();
        let simple = context.get_glyph(glyph.name.clone());
        assert_simple(&simple);
    }

    #[test]
    fn varied_translation_is_ok() {
        let glyph = contour_and_component_weight_glyph("nameless");
        let glyph =
            adjust_transform_for_each_instance(&glyph, |i| Affine::translate((i as f64, i as f64)));
        assert!(glyph.has_consistent_components());
    }

    fn assert_is_simple_glyph(context: &Context, glyph_name: GlyphName) {
        let glyph = context.get_glyph(glyph_name);
        assert!(
            glyph
                .sources()
                .values()
                .all(|inst| !inst.contours.is_empty() && inst.components.is_empty())
        );
    }

    fn assert_is_flattened_component(context: &Context, glyph_name: GlyphName) {
        let glyph = context.get_glyph(glyph_name);
        for (loc, inst) in glyph.sources().iter() {
            assert!(!inst.components.is_empty());
            for component in inst.components.iter() {
                assert!(
                    context
                        .glyphs
                        .get(&WorkId::Glyph(component.base.clone()))
                        .sources()
                        .get(loc)
                        .unwrap()
                        .components
                        .is_empty()
                );
            }
        }
    }

    #[test]
    fn flatten_shallow_component() {
        let test_data = deep_component();
        let context = test_context();
        test_data.write_to(&context);
        flatten_glyph(&context, &test_data.shallow_component).unwrap();
        assert_is_flattened_component(&context, test_data.shallow_component.name);
    }

    #[test]
    fn flatten_deep_component() {
        let test_data = deep_component();
        let context = test_context();
        test_data.write_to(&context);
        flatten_glyph(&context, &test_data.deep_component).unwrap();
        assert_is_flattened_component(&context, test_data.deep_component.name);
    }

    #[test]
    fn flatten_components_with_flag() {
        let test_data = deep_component();
        let mut context = test_context();
        context.flags.set(Flags::FLATTEN_COMPONENTS, true);

        test_data.write_to(&context);
        apply_optional_transformations(&context, &test_data.glyph_order(), &Default::default())
            .unwrap();
        assert_is_flattened_component(&context, test_data.deep_component.name);
    }

    #[test]
    fn decompose_transformed_and_flatten_components() {
        // when both flags are set, the flattening should happen last, after
        // the decomposition of the transformed components
        // https://github.com/googlefonts/fontc/issues/929
        let test_data = deep_component();
        let mut context = test_context();
        context
            .flags
            .set(Flags::DECOMPOSE_TRANSFORMED_COMPONENTS, true);
        context.flags.set(Flags::FLATTEN_COMPONENTS, true);
        test_data.write_to(&context);

        apply_optional_transformations(&context, &test_data.glyph_order(), &Default::default())
            .unwrap();

        // the shallow_component had a non-identity 2x2 transform so it was
        // converted to a simple glyph
        assert_is_simple_glyph(&context, test_data.shallow_component.name);
        // the deep_component glyph should still be a composite but no longer nested;
        // if flattening happened first, it would have been converted to a simple glyph,
        // because the non-id 2x2 transform of the shallow_component would have
        // infected the deep_component and caused it to be decomposed.
        assert_is_flattened_component(&context, test_data.deep_component.name);
    }

    #[test]
    fn decompose_components_filter_before_flattening() {
        let test_data = deep_component();
        let mut context = test_context();
        context.flags.set(Flags::FLATTEN_COMPONENTS, true);
        let mut meta = (*context.static_metadata.get()).clone();
        meta.misc.decompose_components = Some(FilterScope::Include(
            [test_data.shallow_component.name.clone()].into(),
        ));
        context.static_metadata.set(meta);
        context.preliminary_glyph_order.set(test_data.glyph_order());
        test_data.write_to(&context);

        decompose_components(&context, &Default::default()).unwrap();
        apply_optional_transformations(&context, &test_data.glyph_order(), &Default::default())
            .unwrap();

        // the shallow_component is listed so it was converted to a simple glyph
        assert_is_simple_glyph(&context, test_data.shallow_component.name.clone());
        // the deep_component is not listed, and since the shallow_component is
        // now simple, flattening leaves it referencing that rather than the
        // shape the shallow_component used to reference
        assert_is_flattened_component(&context, test_data.deep_component.name.clone());
        let deep_component = context.get_glyph(test_data.deep_component.name);
        assert_eq!(
            deep_component.component_names().collect::<Vec<_>>(),
            vec![&test_data.shallow_component.name]
        );
    }

    trait AffineLike {
        fn to_affine(self) -> Affine;
    }

    impl AffineLike for Affine {
        fn to_affine(self) -> Affine {
            self
        }
    }

    impl AffineLike for (i16, i16) {
        fn to_affine(self) -> Affine {
            Affine::translate((self.0 as f64, self.1 as f64))
        }
    }

    #[derive(Default)]
    struct GlyphOrderBuilder(Vec<Glyph>);

    #[derive(Debug)]
    struct TestGlyph(Glyph);

    impl TestGlyph {
        fn new(name: &str) -> TestGlyph {
            let glyph = Glyph::new(
                name.into(),
                true,
                Default::default(),
                [(
                    NormalizedLocation::for_pos(&[("wght", 0.0)]),
                    GlyphInstance::default(),
                )]
                .into(),
            )
            .unwrap();
            TestGlyph(glyph)
        }

        fn emit_to_binary(&mut self, emit: bool) -> &mut Self {
            self.0.emit_to_binary = emit;
            self
        }

        fn variable_width(&mut self, width: &[f64]) -> &mut Self {
            for (inst, val) in self.0.sources_mut().values_mut().zip(width) {
                inst.width = *val;
            }
            self
        }

        fn variable_vertical_origin(&mut self, vals: &[f64]) -> &mut Self {
            for (inst, val) in self.0.sources_mut().values_mut().zip(vals) {
                inst.vertical_origin = Some(*val);
            }
            self
        }

        fn default_instance_mut(&mut self) -> &mut GlyphInstance {
            self.0.default_instance_mut()
        }

        fn add_contour(&mut self, path: BezPath) -> &mut Self {
            assert_eq!(self.0.sources().len(), 1, "expects non-variable glyph");
            self.default_instance_mut().contours.push(path);
            self
        }

        fn add_component(&mut self, name: &str, xform: impl AffineLike) -> &mut Self {
            assert_eq!(self.0.sources().len(), 1, "expects non-variable glyph");
            self.default_instance_mut()
                .components
                .push(Component::new(name, xform.to_affine()));
            self
        }

        fn add_var_contour(&mut self, instances: &[(&NormalizedLocation, BezPath)]) -> &mut Self {
            for (loc, contour) in instances {
                self.0
                    .sources_mut()
                    .entry((*loc).clone())
                    .or_default()
                    .contours
                    .push(contour.clone());
            }
            self
        }

        /// Add a component at multiple locations
        fn add_var_component(
            &mut self,
            name: &str,
            instances: &[(&NormalizedLocation, Affine)],
        ) -> &mut Self {
            for (loc, xform) in instances {
                self.0
                    .sources_mut()
                    .entry((*loc).clone())
                    .or_default()
                    .components
                    .push(Component::new(name, *xform));
            }
            self
        }
    }

    impl GlyphOrderBuilder {
        fn add_glyph<const N: usize>(&mut self, name: &str, components: [&str; N]) {
            let instance = GlyphInstance {
                components: components
                    .into_iter()
                    .map(|name| Component::new(name, Default::default()))
                    .collect(),
                ..Default::default()
            };
            let loc = NormalizedLocation::for_pos(&[("axis", 0.0)]);
            let glyph = Glyph::new(
                name.into(),
                true,
                Default::default(),
                HashMap::from([(loc, instance)]),
            )
            .unwrap();
            self.0.push(glyph)
        }

        // gives more control over things like component transforms
        fn add_glyph_fancy(&mut self, name: &str, mut build_fn: impl FnMut(&mut TestGlyph)) {
            let pos = NormalizedLocation::for_pos(&[("axis", 0.0)]);
            let instance = GlyphInstance::default();
            let glyph = Glyph::new(
                name.into(),
                true,
                Default::default(),
                [(pos, instance)].into(),
            )
            .unwrap();
            let mut gbuilder = TestGlyph(glyph);
            build_fn(&mut gbuilder);
            self.0.push(gbuilder.0);
        }

        /// Make a `Context` containing these glyphs.
        ///
        /// This assumes that all referenced glyphs exist etc.
        fn into_context(self) -> Context {
            let context = test_context();
            for glyph in self.0 {
                context.glyphs.set(glyph);
            }
            context
        }
    }

    #[test]
    fn component_sorting() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph("a", ["b", "c"]);
        builder.add_glyph("b", ["z"]);
        builder.add_glyph("c", ["d"]);
        builder.add_glyph("d", ["x", "y"]);
        builder.add_glyph("e", ["z"]);

        let mut order: GlyphOrder = builder.0.iter().map(|g| g.name.clone()).collect();
        let context = test_context();
        for glyph in builder.0.iter() {
            context.glyphs.set(glyph.clone());
            for component_name in glyph.component_names() {
                if order.contains(component_name) {
                    continue;
                }
                context
                    .glyphs
                    .set(variable_contour_glyph(component_name.as_str()));
                order.insert(component_name.clone());
            }
        }
        let todo = builder
            .0
            .into_iter()
            .map(|g| (GlyphOp::ConvertToContour, g.into()))
            .collect();

        let mut fix_order = Vec::new();

        resolve_inconsistencies(&context, todo, &mut order, |_op, glyph, _order| {
            fix_order.push(glyph.name.clone());
            Ok(())
        })
        .unwrap();

        assert_eq!(fix_order, ["b", "d", "e", "c", "a"]);
    }

    fn simple_square_path() -> BezPath {
        let mut path = BezPath::new();
        path.move_to((-5., -5.));
        path.line_to((-5., 5.));
        path.line_to((5., 5.));
        path.line_to((5., -5.));
        path.line_to((-5., -5.));
        path
    }

    #[test]
    fn missing_component_no_crashy() {
        // make sure we don't crash in this fn if a component is missing
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph("a", ["b", "missing"]);
        builder.add_glyph("b", []);
        let context = builder.into_context();
        let glyph = context.get_glyph("a");
        convert_components_to_contours(&context, &glyph).unwrap();
    }

    #[test]
    fn prune_missing_components_keeps_valid_siblings() {
        // 'a' references 'b' (present) and 'missing' (absent). Pruning should
        // drop only 'missing', leaving 'a' a composite referencing 'b'.
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph("a", ["b", "missing"]);
        builder.add_glyph("b", []);
        let context = builder.into_context();

        prune_missing_components(&context);

        let a = context.get_glyph("a");
        let bases: Vec<_> = a
            .default_instance()
            .unwrap()
            .components
            .iter()
            .map(|c| c.base.as_str())
            .collect();
        assert_eq!(bases, ["b"]);
    }

    #[test]
    fn prune_missing_components_drops_sole_missing() {
        // 'a' references only 'missing'; pruning leaves it an empty glyph
        // (no components, no contours), matching fontmake. See #2032.
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph("a", ["missing"]);
        let context = builder.into_context();

        prune_missing_components(&context);

        let a = context.get_glyph("a");
        assert!(a.default_instance().unwrap().components.is_empty());
        assert!(a.default_instance().unwrap().contours.is_empty());
    }

    #[test]
    fn prune_missing_components_prunes_variable_components() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph_fancy("a", |a| {
            a.add_contour(simple_square_path());
        });
        builder.add_glyph_fancy("g", |g| {
            let vc = |base: &str| {
                Component::new_variable(
                    base,
                    DecomposedTransform::default(),
                    NormalizedLocation::for_pos(&[("wght", 0.0)]),
                    false,
                )
            };
            g.default_instance_mut().components.push(vc("a"));
            g.default_instance_mut().components.push(vc("missing"));
        });
        let context = builder.into_context();

        prune_missing_components(&context);

        let g = context.get_glyph("g");
        let vcs = &g.default_instance().unwrap().components;
        assert_eq!(1, vcs.len());
        assert_eq!("a", vcs[0].base.as_str());
    }

    #[test]
    fn variable_composite_closure_follows_ordinary_components() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph_fancy("c", |c| {
            c.add_contour(simple_square_path());
        });
        builder.add_glyph_fancy("b", |b| {
            b.default_instance_mut()
                .components
                .push(Component::new_variable(
                    "c",
                    DecomposedTransform::default(),
                    NormalizedLocation::for_pos(&[("wght", 1.0)]),
                    false,
                ));
        });
        builder.add_glyph_fancy("g", |g| {
            g.add_component("b", (0, 0));
        });
        builder.add_glyph_fancy("x", |x| {
            x.add_component("c", (0, 0));
        });
        let context = builder.into_context();

        let mut order = GlyphOrder::new();
        for name in ["c", "b", "g", "x"] {
            order.insert(name.into());
        }
        // `g` draws `b`'s variable component through an ordinary component.
        let varc_glyphs = variable_composite_closure(&context, &order);
        assert_eq!(
            HashSet::from([GlyphName::new("b"), GlyphName::new("g")]),
            varc_glyphs
        );

        assign_lowerings(&context, &order, &varc_glyphs);
        assert_eq!(
            vec![
                GlyphLowering::GlyfContours,
                GlyphLowering::Varc,
                GlyphLowering::Varc,
                GlyphLowering::GlyfComposite,
            ],
            ["c", "b", "g", "x"]
                .map(|name| context.get_glyph(name).lowering())
                .to_vec()
        );
    }

    #[test]
    fn flatten_skips_variable_composites() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph_fancy("d", |d| {
            d.add_contour(simple_square_path());
        });
        builder.add_glyph_fancy("c", |c| {
            c.default_instance_mut()
                .components
                .push(Component::new_variable(
                    "d",
                    DecomposedTransform::default(),
                    NormalizedLocation::for_pos(&[("wght", 0.0)]),
                    false,
                ));
        });
        builder.add_glyph_fancy("b", |b| {
            b.add_contour(simple_square_path());
            b.add_component("c", (0, 0));
        });
        builder.add_glyph_fancy("a", |a| {
            a.add_component("b", (0, 0));
        });
        let mut context = builder.into_context();
        context.flags.set(Flags::FLATTEN_COMPONENTS, true);

        let mut order = GlyphOrder::new();
        for name in ["d", "c", "b", "a"] {
            order.insert(name.into());
        }
        let varc_glyphs = variable_composite_closure(&context, &order);
        apply_optional_transformations(&context, &order, &varc_glyphs).unwrap();

        // `b` draws its contours through its VARC record. Flattening `a` would
        // inline `b`'s components and lose them.
        let a = context.get_glyph("a");
        assert_eq!(1, a.default_instance().unwrap().components.len());
        assert_eq!(
            "b",
            a.default_instance().unwrap().components[0].base.as_str()
        );
    }

    #[test]
    fn validates_variable_composite_consistency() {
        let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let loc1 = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        let wght0 = || NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let vc = |location: NormalizedLocation, reset: bool| {
            Component::new_variable("base", DecomposedTransform::default(), location, reset)
        };
        let validate = |c0: Vec<Component>, c1: Vec<Component>| {
            let mut glyph = GlyphBuilder::new("composite".into());
            glyph
                .try_add_source(
                    &loc0,
                    GlyphInstance {
                        components: c0,
                        ..Default::default()
                    },
                )
                .unwrap();
            glyph
                .try_add_source(
                    &loc1,
                    GlyphInstance {
                        components: c1,
                        ..Default::default()
                    },
                )
                .unwrap();
            let context = test_context_with_locations(vec![loc0.clone(), loc1.clone()]);
            context.glyphs.set(glyph.build().unwrap());
            let mut order = GlyphOrder::new();
            order.insert("composite".into());
            validate_variable_composites(&context, &order)
        };

        // The same shape at each source, only values differ: consistent.
        assert!(
            validate(
                vec![vc(wght0(), false)],
                vec![vc(NormalizedLocation::for_pos(&[("wght", 1.0)]), false)]
            )
            .is_ok()
        );

        // Component count differs.
        assert!(validate(vec![vc(wght0(), false)], vec![]).is_err());

        // Base differs.
        assert!(
            validate(
                vec![vc(wght0(), false)],
                vec![Component::new_variable(
                    "other",
                    DecomposedTransform::default(),
                    wght0(),
                    false
                )]
            )
            .is_err()
        );

        // Ordinary at one source, variable at the other.
        assert!(
            validate(
                vec![vc(wght0(), false)],
                vec![Component::new("base", Affine::IDENTITY)]
            )
            .is_err()
        );

        // Reset flag differs.
        assert!(validate(vec![vc(wght0(), false)], vec![vc(wght0(), true)]).is_err());

        // Transform form differs.
        let mut affine_form = vc(wght0(), false);
        affine_form.transform = ComponentTransform::Affine(Affine::IDENTITY);
        assert!(validate(vec![vc(wght0(), false)], vec![affine_form]).is_err());

        // Location axes differ.
        assert!(
            validate(
                vec![vc(wght0(), false)],
                vec![vc(NormalizedLocation::for_pos(&[("wdth", 0.0)]), false)]
            )
            .is_err()
        );

        // Ordinary composites may be inconsistent, they are converted to
        // contours later.
        assert!(validate(vec![Component::new("base", Affine::IDENTITY)], vec![]).is_ok());
    }

    #[test]
    fn rejects_varying_affine_2x2_in_variable_composites() {
        let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let loc1 = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        let glyph_with = |c1: Component| {
            let mut glyph = GlyphBuilder::new("composite".into());
            glyph
                .try_add_source(
                    &loc0,
                    GlyphInstance {
                        components: vec![Component::new("base", Affine::IDENTITY)],
                        ..Default::default()
                    },
                )
                .unwrap();
            glyph
                .try_add_source(
                    &loc1,
                    GlyphInstance {
                        components: vec![c1],
                        ..Default::default()
                    },
                )
                .unwrap();
            glyph.build().unwrap()
        };

        // Translation may vary.
        let translated = glyph_with(Component::new("base", Affine::translate((5.0, 0.0))));
        assert!(validate_constant_affine_2x2(&translated).is_ok());

        // A varying 2x2 is rejected.
        let rotated = glyph_with(Component::new("base", Affine::rotate(0.5)));
        assert!(validate_constant_affine_2x2(&rotated).is_err());
    }

    #[test]
    fn component_cycles_are_an_error() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph_fancy("a", |a| {
            a.add_contour(simple_square_path());
        });
        builder.add_glyph_fancy("b", |b| {
            b.add_component("c", (0, 0));
        });
        builder.add_glyph_fancy("c", |c| {
            c.add_contour(simple_square_path());
            c.add_component("b", (0, 0));
        });
        builder.add_glyph_fancy("d", |d| {
            d.add_component("a", (0, 0));
            d.add_component("b", (0, 0));
        });
        builder.add_glyph_fancy("e", |e| {
            e.add_component("e", (10, 0));
        });

        let context = builder.into_context();
        let Err(Error::ComponentCycle(glyphs)) = check_component_cycles(&context) else {
            panic!("expected a component cycle error");
        };
        // 'd' uses a glyph in a cycle but isn't in one itself
        assert_eq!(glyphs, ["b", "c", "e"].map(GlyphName::from));
    }

    #[test]
    fn no_component_cycles() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph_fancy("a", |a| {
            a.add_contour(simple_square_path());
        });
        builder.add_glyph_fancy("b", |b| {
            b.add_component("a", (0, 0));
        });
        builder.add_glyph_fancy("c", |c| {
            c.add_component("b", (0, 0));
            c.add_component("a", (0, 0));
        });

        let context = builder.into_context();
        check_component_cycles(&context).unwrap();
    }

    #[test]
    fn non_export_component_simple() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph_fancy("a", |a| {
            a.emit_to_binary(false);
            a.add_contour(simple_square_path());
        });
        builder.add_glyph_fancy("b", |b| {
            b.add_component("a", (20, 20));
        });

        let context = builder.into_context();
        flatten_all_non_export_components(&context).unwrap();

        let b = context.get_glyph("b");

        let instance = b.default_instance().unwrap();
        assert!(instance.components.is_empty());

        assert_eq!(instance.contours.len(), 1);
        let contour = &instance.contours[0];
        // simple square path, transformed by (20x, 20y)
        assert_eq!(contour.bounding_box(), Rect::new(15., 15., 25., 25.));
    }

    #[test]
    fn non_export_component_with_variable_component() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph_fancy("a", |a| {
            a.add_contour(simple_square_path());
        });
        builder.add_glyph_fancy("b", |b| {
            b.emit_to_binary(false);
            b.default_instance_mut()
                .components
                .push(Component::new_variable(
                    "a",
                    DecomposedTransform {
                        translate_x: Some(20.0),
                        translate_y: Some(20.0),
                        ..Default::default()
                    },
                    NormalizedLocation::for_pos(&[("wght", 0.0)]),
                    false,
                ));
        });
        builder.add_glyph_fancy("c", |c| {
            c.add_component("b", (9, -7));
        });

        let context = builder.into_context();
        flatten_all_non_export_components(&context).unwrap();

        let c = context.get_glyph("c");
        let instance = c.default_instance().unwrap();
        assert!(instance.components.is_empty());
        // a's square through b's variable component (20, 20) and c's (9, -7).
        assert_eq!(instance.contours.len(), 1);
        assert_eq!(
            instance.contours[0].bounding_box(),
            Rect::new(24., 8., 34., 18.)
        );
    }

    #[test]
    fn flatten_resolves_variable_components_from_original_glyphs() {
        // v is flattened before e, which converts the reset component under
        // it to contours at v's own locations. Resolving e's pinned component
        // to v must see the original v, so the reset component still samples
        // base at the font location.
        let loc0 = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let loc1 = NormalizedLocation::for_pos(&[("wght", 1.0)]);
        let context = test_context_with_locations(vec![loc0.clone(), loc1.clone()]);

        let square_at = |x: f64| {
            let mut path = BezPath::new();
            path.move_to((x, 0.0));
            path.line_to((x + 1.0, 0.0));
            path.line_to((x + 1.0, 1.0));
            path.close_path();
            GlyphInstance {
                contours: vec![path],
                ..Default::default()
            }
        };
        let mut base = GlyphBuilder::new("base".into());
        base.try_add_source(&loc0, square_at(100.0)).unwrap();
        base.try_add_source(&loc1, square_at(200.0)).unwrap();
        context.glyphs.set(base.build().unwrap());

        let reset_vc = Component::new_variable(
            "base",
            DecomposedTransform::default(),
            NormalizedLocation::new(),
            true,
        );
        let mut m = GlyphBuilder::new("m".into());
        m.emit_to_binary = false;
        for loc in [&loc0, &loc1] {
            m.try_add_source(
                loc,
                GlyphInstance {
                    components: vec![reset_vc.clone()],
                    ..Default::default()
                },
            )
            .unwrap();
        }
        context.glyphs.set(m.build().unwrap());

        let mut v = GlyphBuilder::new("v".into());
        for loc in [&loc0, &loc1] {
            v.try_add_source(
                loc,
                GlyphInstance {
                    components: vec![Component::new("m", Affine::IDENTITY)],
                    ..Default::default()
                },
            )
            .unwrap();
        }
        context.glyphs.set(v.build().unwrap());

        let pinned_vc = Component::new_variable(
            "v",
            DecomposedTransform::default(),
            NormalizedLocation::for_pos(&[("wght", 1.0)]),
            false,
        );
        let mut n = GlyphBuilder::new("n".into());
        n.emit_to_binary = false;
        for loc in [&loc0, &loc1] {
            n.try_add_source(
                loc,
                GlyphInstance {
                    components: vec![pinned_vc.clone()],
                    ..Default::default()
                },
            )
            .unwrap();
        }
        context.glyphs.set(n.build().unwrap());

        let mut e = GlyphBuilder::new("e".into());
        for loc in [&loc0, &loc1] {
            e.try_add_source(
                loc,
                GlyphInstance {
                    components: vec![Component::new("n", Affine::IDENTITY)],
                    ..Default::default()
                },
            )
            .unwrap();
        }
        context.glyphs.set(e.build().unwrap());

        flatten_all_non_export_components(&context).unwrap();

        let e = context.get_glyph("e");
        for (loc, expected) in [
            (&loc0, "M100,0 L101,0 L101,1 Z"),
            (&loc1, "M200,0 L201,0 L201,1 Z"),
        ] {
            let inst = e.sources().get(loc).unwrap();
            assert!(inst.components.is_empty(), "at {loc:?}");
            assert_eq!(
                vec![expected],
                inst.contours.iter().map(|b| b.to_svg()).collect::<Vec<_>>(),
                "at {loc:?}"
            );
        }
    }

    #[test]
    fn non_export_component_nested() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph_fancy("a", |a| {
            a.add_contour(simple_square_path());
        });
        builder.add_glyph_fancy("b", |b| {
            b.add_component("a", (20, 20));
            b.emit_to_binary(false);
        });
        builder.add_glyph_fancy("c", |b| {
            b.add_component("b", (9, -7));
        });

        let context = builder.into_context();
        flatten_all_non_export_components(&context).unwrap();
        let c = context.get_glyph("c");

        let instance = c.default_instance().unwrap();
        assert!(instance.contours.is_empty());
        assert_eq!(instance.components.len(), 1);

        let comp = &instance.components[0];

        assert_eq!(comp.base, "a");
        assert_eq!(comp.affine(), Affine::translate((29., 13.)));
    }

    #[test]
    fn non_export_needs_reverse_contour() {
        let mut builder = GlyphOrderBuilder::default();
        builder.add_glyph_fancy("a", |a| {
            a.emit_to_binary(false);
            a.add_contour(simple_square_path());
        });
        builder.add_glyph_fancy("b", |b| {
            b.add_component("a", Affine::scale_non_uniform(-1.0, 1.0));
        });

        let context = builder.into_context();
        flatten_all_non_export_components(&context).unwrap();

        let b = context.get_glyph("b");

        let instance = b.default_instance().unwrap();
        assert!(instance.components.is_empty());

        assert_eq!(instance.contours.len(), 1);
        let contour = &instance.contours[0];
        let expected =
            (Affine::scale_non_uniform(-1., 1.) * simple_square_path()).reverse_subpaths();

        assert_eq!(contour, &expected);
    }

    #[test]
    fn flatten_when_leaf_component_has_extra_layer() {
        // in this case we don't need to have a matching layer in the component
        let [loc1, loc2] = make_wght_locations([0.0, 1.0]);

        let mut composite = TestGlyph::new("a");
        composite.add_var_component("b", &[(&loc1, Affine::IDENTITY)]);
        let mut comp1 = TestGlyph::new("b");
        comp1.add_var_component("c", &[(&loc1, Affine::IDENTITY)]);
        let mut comp2 = TestGlyph::new("c");

        comp2.add_var_contour(&[
            (&loc1, simple_square_path()),
            (&loc2, Affine::translate((0.0, 10.0)) * simple_square_path()),
        ]);

        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(composite.0.clone());
        context.glyphs.set(comp1.0);
        context.glyphs.set(comp2.0);

        flatten_glyph(&context, &composite.0).unwrap();
        let after = context.get_glyph("a");
        assert_eq!(after.sources().len(), 1);
        assert_eq!(
            after
                .component_names()
                .map(|g| g.to_string())
                .collect::<Vec<_>>(),
            ["c"]
        );
    }

    #[test]
    fn instantiation_smoke_test() {
        let [loc1, intermediate, loc2] = make_wght_locations([0.0, 0.5, 1.0]);
        let mut glyph = TestGlyph::new("glyphie");
        glyph
            .add_var_contour(&[
                (&loc1, simple_square_path()),
                (&loc2, Affine::translate((10., 0.)) * simple_square_path()),
            ])
            .add_var_component(
                "derp",
                &[
                    (&loc1, Affine::translate((14.0, 14.0))),
                    (&loc2, Affine::translate((20.0, 20.0))),
                ],
            )
            .variable_width(&[400., 600.])
            .variable_vertical_origin(&[100., 200.]);

        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(glyph.0.clone());

        let inst = instantiate_instance(&glyph.0, &intermediate, &context).unwrap();

        assert_eq!(
            inst.contours[0],
            Affine::translate((5.0, 0.)) * simple_square_path()
        );
        assert_eq!(inst.components[0].affine(), Affine::translate((17.0, 17.0)));
        assert_eq!(inst.width, 500.);
        assert!(inst.height.is_none());
        assert_eq!(inst.vertical_origin, Some(150.));
    }

    fn interpolate_transform_at_midpoint(one: Affine, two: Affine) -> Affine {
        let [loc1, intermediate, loc2] = make_wght_locations([0.0, 0.5, 1.0]);
        let mut glyph = TestGlyph::new("glyphie");
        glyph.add_var_component("derp", &[(&loc1, one), (&loc2, two)]);

        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(glyph.0.clone());

        let inst = instantiate_instance(&glyph.0, &intermediate, &context).unwrap();
        inst.components[0].affine()
    }

    #[test]
    fn interpolate_transform_with_rotation() {
        const ROT_180: Affine = Affine::new([-1.0, 0.0, 0.0, -1.0, 0.0, 0.0]);
        let one = Affine::translate((100.0, 100.0)) * ROT_180;
        let two = Affine::translate((200.0, 200.0)) * ROT_180;
        assert_eq!(
            interpolate_transform_at_midpoint(one, two),
            Affine::new([-1., 0., 0., -1., 150., 150.])
        );
    }

    #[test]
    fn interpolate_transform_with_scale() {
        assert_eq!(
            interpolate_transform_at_midpoint(Affine::IDENTITY, Affine::scale(1.6)),
            // this was failing before we stopped rounding deltas.
            Affine::scale(1.3)
        );
    }

    #[test]
    fn non_export_component_has_intermediate_layer() {
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();
        // https://github.com/googlefonts/fontc/issues/1592
        let [loc1, intermediate, loc2] = make_wght_locations([0.0, 0.5, 1.0]);

        let mut aogonek = TestGlyph::new("Aogonek");
        aogonek
            .add_var_component(
                "A.ogonekAccent",
                &[(&loc1, Affine::IDENTITY), (&loc2, Affine::IDENTITY)],
            )
            .add_var_component(
                "ogonekcomb.case",
                &[(&loc1, Affine::IDENTITY), (&loc2, Affine::IDENTITY)],
            );

        let mut aogonek_accent = TestGlyph::new("A.ogonekAccent");
        aogonek_accent
            .add_var_contour(&[(&loc1, simple_square_path()), (&loc2, simple_square_path())])
            .emit_to_binary(false);

        let mut ogonekcomb_case = TestGlyph::new("ogonekcomb.case");
        ogonekcomb_case.add_var_component(
            "ogonek",
            &[(&loc1, Affine::IDENTITY), (&loc2, Affine::IDENTITY)],
        );
        let mut ogonek = TestGlyph::new("ogonek");
        ogonek.add_var_contour(&[
            (&loc1, simple_square_path()),
            (
                &intermediate,
                Affine::translate((0.0, 10.0)) * simple_square_path(),
            ),
            (
                &loc2,
                Affine::translate((0.0, 100.0)) * simple_square_path(),
            ),
        ]);

        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(aogonek.0.clone());
        context.glyphs.set(aogonek_accent.0);
        context.glyphs.set(ogonekcomb_case.0);
        context.glyphs.set(ogonek.0);

        flatten_all_non_export_components(&context).unwrap();
        let after = context.get_glyph("Aogonek");
        // The intermediate at wght=0.5 comes from ogonek (a sub-component of the
        // *export* component ogonekcomb.case), not from the non-export A.ogonekAccent.
        // Since no non-export component has a source at the intermediate, the virtual
        // source is not kept here. It gets added later by convert_components_to_contours
        // (see fontc::non_export_flatten_plus_decompose_adds_brace_intermediate).
        assert_eq!(after.sources().len(), 2);
    }

    fn make_wght_locations<const N: usize>(positions: [f64; N]) -> [NormalizedLocation; N] {
        positions
            .iter()
            .map(|pos| NormalizedLocation::for_pos(&[("wght", *pos)]))
            .collect::<Vec<_>>()
            .try_into()
            .unwrap()
    }

    // in this case we need to interpolate an instance for the component
    // at the missing location.
    #[test]
    fn composite_with_intermediate_layer_not_present_in_component() {
        let [loc1, intermediate, loc2] = make_wght_locations([0.0, 0.5, 1.0]);

        let mut composite = TestGlyph::new("a");
        composite.add_var_component(
            "b",
            &[
                (&loc1, Affine::translate((0., 0.))),
                (&intermediate, Affine::translate((10., 0.))),
                (&loc2, Affine::translate((30., 0.))),
            ],
        );
        let mut component = TestGlyph::new("b");
        component.add_var_contour(&[
            (&loc1, simple_square_path()),
            (&loc2, Affine::translate((0.0, 10.0)) * simple_square_path()),
        ]);

        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(composite.0.clone());
        context.glyphs.set(component.0);

        convert_components_to_contours(&context, &composite.0).unwrap();
        let after = context.get_glyph("a");
        assert_eq!(after.sources().len(), 3);

        let interm = after.sources().get(&intermediate).unwrap();
        // 10.0 is the component xform at the intermediate location,
        // 5.0 is interpolated from the contour itself
        let expected_contour = Affine::translate((10.0, 5.0)) * simple_square_path();
        assert_eq!(&expected_contour, &interm.contours[0]);
    }

    // this tests that we also interpolate the component transform.
    #[test]
    fn nested_composite_with_intermediate_layer_not_present_in_component() {
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();
        let [loc1, intermediate, loc2] = make_wght_locations([0.0, 0.5, 1.0]);

        let mut composite = TestGlyph::new("a");
        composite.add_var_component(
            "b",
            &[
                (&loc1, Affine::translate((0., 0.))),
                (&intermediate, Affine::translate((10., 0.))),
                (&loc2, Affine::translate((30., 0.))),
            ],
        );
        let mut component1 = TestGlyph::new("b");
        component1.add_var_component(
            "z",
            &[
                (&loc1, Affine::translate((0.0, 0.0))),
                (&loc2, Affine::translate((0.0, 10.0))),
            ],
        );
        let mut component2 = TestGlyph::new("z");
        component2.add_var_contour(&[
            (
                &loc1,
                Affine::translate((100., 100.)) * simple_square_path(),
            ),
            (
                &loc2,
                Affine::translate((100., 100.)) * simple_square_path(),
            ),
        ]);

        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(composite.0.clone());
        context.glyphs.set(component1.0);
        context.glyphs.set(component2.0);

        convert_components_to_contours(&context, &composite.0).unwrap();
        let after = context.get_glyph("a");
        assert_eq!(after.sources().len(), 3);

        let interm = after.sources().get(&intermediate).unwrap();
        // 100, 100 is the translation of component 2
        // 10.0, 0. is the component xform at the intermediate location,
        // 5.0, 0. is interpolated from the contour itself
        let expected_contour = Affine::translate((110.0, 105.0)) * simple_square_path();
        assert_eq!(&expected_contour, &interm.contours[0]);
    }

    #[test]
    fn composite_with_intermediate_component_layer_and_another_nested_compoonent_without_intermediates()
     {
        // based on ecaron in Savate.glyphs
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();

        let [loc1, intermediate, loc2] = make_wght_locations([0.0, 0.5, 1.0]);
        let mut ecaron = TestGlyph::new("ecaron");
        ecaron
            .add_var_component("e", &[(&loc1, Affine::IDENTITY), (&loc2, Affine::IDENTITY)])
            .add_var_component(
                "caroncomb",
                &[
                    (&loc1, Affine::IDENTITY),
                    (&loc2, Affine::translate((36., 0.))),
                ],
            );

        // has intermediate layer
        let mut e = TestGlyph::new("e");
        e.add_var_contour(&[
            (&loc1, simple_square_path()),
            (
                &intermediate,
                Affine::translate((0.0, 10.0)) * simple_square_path(),
            ),
            (
                &loc2,
                Affine::translate((0.0, 100.0)) * simple_square_path(),
            ),
        ]);

        // has no intermediate
        let mut caroncomb = TestGlyph::new("caroncomb");
        // NOTE: in the real font this has a complex transform, which will likely
        // also cause problems; but for now let's just test that we end up with
        // all the right locations defined
        caroncomb.add_var_component(
            "circumflexcomb",
            &[(&loc1, Affine::IDENTITY), (&loc2, Affine::IDENTITY)],
        );
        let mut circumflexcomb = TestGlyph::new("circumflexcomb");
        circumflexcomb.add_var_contour(&[
            (&loc1, contour()),
            (&loc2, Affine::translate((3., 3.)) * contour()),
        ]);
        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(ecaron.0.clone());
        context.glyphs.set(e.0);
        context.glyphs.set(caroncomb.0);
        context.glyphs.set(circumflexcomb.0);

        convert_components_to_contours(&context, &ecaron.0).unwrap();
        let after = context.get_glyph("ecaron");
        assert_eq!(after.sources().len(), 3);
    }

    #[test]
    fn one_component_with_intermediates_but_not_the_other() {
        let [loc1, intermediate, loc2] = make_wght_locations([0.0, 0.5, 1.0]);
        let mut composite = TestGlyph::new("a");
        composite
            .add_var_component(
                "b",
                &[
                    (&loc1, Affine::translate((0., 0.))),
                    (&intermediate, Affine::translate((6.0, 0.))),
                    (&loc2, Affine::translate((10., 0.))),
                ],
            )
            .add_var_component(
                "c",
                &[
                    (&loc1, Affine::translate((100., 0.))),
                    (&intermediate, Affine::translate((120., 0.))),
                    (&loc2, Affine::translate((200., 0.))),
                ],
            );

        let mut component1 = TestGlyph::new("b");
        component1.add_var_contour(&[
            (&loc1, simple_square_path()),
            (
                &intermediate,
                Affine::translate((0.0, 10.0)) * simple_square_path(),
            ),
            (
                &loc2,
                Affine::translate((0.0, 100.0)) * simple_square_path(),
            ),
        ]);
        let mut component2 = TestGlyph::new("c");
        component2.add_var_contour(&[
            (&loc1, simple_square_path()),
            (
                &loc2,
                Affine::translate((0.0, 100.0)) * simple_square_path(),
            ),
        ]);
        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(composite.0.clone());
        context.glyphs.set(component1.0);
        context.glyphs.set(component2.0);

        convert_components_to_contours(&context, &composite.0).unwrap();
        let after = context.get_glyph("a");
        assert_eq!(after.sources().len(), 3);
        let inst = after.sources().get(&intermediate).unwrap();

        // 6, 10 are explicit intermediate positions
        let expected1 = Affine::translate((6.0, 10.0)) * simple_square_path();
        // 120 is explicit (componnet pos) and 50 is interpolated (half the xform we applied)
        let expected2 = Affine::translate((120.0, 50.0)) * simple_square_path();
        assert_eq!([expected1, expected2], inst.contours.as_slice());
    }

    // we had a crash here because when updating instances on the component
    // we would end up in a state where the component had one intermediate layer,
    // and then trying to interpolate the second would crash the master var model
    // because it wasn't expecting the first intermediate.
    #[test]
    fn multiple_intermediates() {
        let [loc1, interm1, interm2, loc2] = make_wght_locations([0.0, 0.2, 0.5, 1.0]);

        let mut composite = TestGlyph::new("a");
        composite.add_var_component(
            "b",
            &[
                (&loc1, Affine::translate((0., 0.))),
                (&interm1, Affine::translate((10., 0.))),
                (&interm2, Affine::translate((30., 0.))),
                (&loc2, Affine::translate((100., 0.))),
            ],
        );
        let mut component = TestGlyph::new("b");
        component.add_var_contour(&[
            (&loc1, simple_square_path()),
            (&loc2, Affine::translate((0.0, 10.0)) * simple_square_path()),
        ]);

        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(composite.0.clone());
        context.glyphs.set(component.0);

        // just don't crash
        convert_components_to_contours(&context, &composite.0).unwrap();
    }

    #[test]
    fn decompose_component_has_intermediate_layer() {
        // https://github.com/googlefonts/fontc/issues/552
        let [loc1, intermediate, loc2] = make_wght_locations([0.0, 0.5, 1.0]);

        let mut mixed_glyph = TestGlyph::new("a");
        mixed_glyph
            .add_var_component(
                "b",
                &[
                    (&loc1, Affine::translate((0., 0.))),
                    (&loc2, Affine::translate((10., 0.))),
                ],
            )
            .add_var_contour(&[
                (&loc1, simple_square_path()),
                (&loc2, Affine::translate((100., 0.)) * simple_square_path()),
            ]);
        let mut component = TestGlyph::new("b");
        component.add_var_contour(&[
            (&loc1, simple_square_path()),
            (
                &intermediate,
                Affine::translate((0.0, 10.0)) * simple_square_path(),
            ),
            (
                &loc2,
                Affine::translate((0.0, 100.0)) * simple_square_path(),
            ),
        ]);

        let context = test_context_with_locations(vec![loc1.clone(), loc2.clone()]);
        context.glyphs.set(mixed_glyph.0.clone());
        context.glyphs.set(component.0);

        convert_components_to_contours(&context, &mixed_glyph.0).unwrap();
        let after = context.get_glyph("a");
        assert_eq!(after.sources().len(), 3);
        assert!(after.sources().contains_key(&intermediate));
        let interm = after.sources().get(&intermediate).unwrap();
        assert_eq!(
            interm.contours,
            vec![
                Affine::translate((50., 0.)) * simple_square_path(),
                Affine::translate((5., 10.)) * simple_square_path()
            ]
        );
    }

    #[rstest]
    #[case::normal_scale(1.5, false)]
    #[case::near_positive_edge(1.999999, false)]
    #[case::near_negative_edge(-1.999999, false)]
    #[case::exactly_minus_2(-2.0, false)]
    #[case::exactly_2(2.0, false)]
    #[case::positive_just_over_2(2.000001, true)]
    #[case::negative_just_under_minus_2(-2.000001, true)]
    #[case::positive_over_2(2.5, true)]
    #[case::negative_under_minus_2(-2.5, true)]
    fn glyph_has_overflowing_transforms(#[case] scale: f64, #[case] expected_overflow: bool) {
        let mut instance = GlyphInstance::default();
        instance
            .components
            .push(Component::new("base", Affine::scale(scale)));
        let mut sources = HashMap::new();
        sources.insert(NormalizedLocation::default(), instance);

        let glyph = Glyph::new("test".into(), true, Default::default(), sources).unwrap();

        assert_eq!(
            glyph.has_overflowing_component_transforms(),
            expected_overflow
        );
    }

    /// Test that recompute_gdef_categories assigns Base to glyphs with pre-existing anchors
    /// even when anchor propagation is disabled.
    ///
    /// Before the fix, recompute_gdef_categories was only called when PROPAGATE_ANCHORS was set.
    /// This test ensures that glyphs with pre-existing attaching anchors (like "top") get
    /// classified as Base regardless of the propagation flag.
    #[test]
    fn base_category_from_preexisting_anchor_without_propagation() {
        let ctx = test_context();

        // Create a simple glyph "A" with a pre-existing attaching anchor
        let loc = ctx
            .static_metadata
            .get()
            .variation_model
            .locations()
            .next()
            .unwrap()
            .clone();

        let glyph = Glyph::new(
            "A".into(),
            true,
            Default::default(),
            [(loc.clone(), GlyphInstance::default())].into(),
        )
        .unwrap();
        ctx.glyphs.set(glyph);

        // Create an attaching anchor "top" (no underscore = not a mark anchor)
        let mut anchor_builder = AnchorBuilder::new("A".into());
        anchor_builder
            .add("top".into(), loc, kurbo::Point::new(100.0, 500.0))
            .unwrap();
        let anchors = anchor_builder.build().unwrap();
        ctx.anchors.set(anchors);

        // Set preliminary GDEF categories with infer_from_anchors=true (glyphsLib behavior)
        // The glyph has NO explicit category - it should be inferred from anchors
        ctx.preliminary_gdef_categories
            .set(PreliminaryGdefCategories {
                categories: Default::default(),
                infer_from_anchors: true,
                mark_category_glyphs: Default::default(),
                excluded: Default::default(),
            });
        ctx.gdef_categories.set(GdefCategories::default());

        // Call recompute_gdef_categories directly (NOT propagate_all_anchors)
        // This simulates what happens when PROPAGATE_ANCHORS is OFF but we still
        // want to infer GDEF categories from existing anchors
        recompute_gdef_categories(&ctx).unwrap();

        // The glyph should be classified as Base because it has an attaching anchor
        let final_categories = ctx.gdef_categories.get();
        let glyph_name: GlyphName = "A".into();
        assert_eq!(
            final_categories.categories.get(&glyph_name),
            Some(&GlyphClassDef::Base),
            "Glyph with pre-existing attaching anchor should be classified as Base"
        );
    }

    // Anchors like `2top` only align components: Glyphs.app (3.5) doesn't
    // classify a glyph whose only attaching anchor is one of them as Base
    #[test]
    fn no_base_category_from_ignorable_anchor() {
        let ctx = test_context();
        let loc = ctx
            .static_metadata
            .get()
            .variation_model
            .locations()
            .next()
            .unwrap()
            .clone();
        // a contextual anchor counts as the anchor it wraps
        for (name, anchor) in [("A", "top"), ("X", "2top"), ("Q", "*top")] {
            let glyph = Glyph::new(
                name.into(),
                true,
                Default::default(),
                [(loc.clone(), GlyphInstance::default())].into(),
            )
            .unwrap();
            ctx.glyphs.set(glyph);
            let mut anchor_builder = AnchorBuilder::new(name.into());
            anchor_builder
                .add(anchor.into(), loc.clone(), kurbo::Point::new(100.0, 500.0))
                .unwrap();
            ctx.anchors.set(anchor_builder.build().unwrap());
        }
        ctx.preliminary_gdef_categories
            .set(PreliminaryGdefCategories {
                categories: Default::default(),
                infer_from_anchors: true,
                mark_category_glyphs: Default::default(),
                excluded: Default::default(),
            });
        ctx.gdef_categories.set(GdefCategories::default());

        recompute_gdef_categories(&ctx).unwrap();

        let categories = &ctx.gdef_categories.get().categories;
        assert_eq!(
            categories.get(&GlyphName::from("A")),
            Some(&GlyphClassDef::Base)
        );
        assert_eq!(categories.get(&GlyphName::from("X")), None);
        assert_eq!(
            categories.get(&GlyphName::from("Q")),
            Some(&GlyphClassDef::Base)
        );
    }

    /// Regression test for <https://github.com/googlefonts/fontc/issues/1873>.
    ///
    /// `ensure_composite_defined_at_component_locations` must compute all
    /// interpolations from the original source set, not incrementally mutate
    /// the map. We verify the invariant: for each missing location, the result
    /// matches an independent `instantiate_instance` call on the unmodified glyph.
    ///
    /// Derived from Georama's `uni03060300` (breve + grave combining mark).
    /// The composite has 4 corner masters; its component `uni0306` has 5
    /// additional intermediate layers (4 on-axis + 1 interior), so 5 instances
    /// must be interpolated. The interior point at (wght=0.5, wdth=0.4) is
    /// critical: when edge intermediates are inserted first (incrementally),
    /// they change the VariationModel's support regions, causing the interior
    /// interpolation to produce a *mathematically different* result (up to
    /// ~19 units off). With batch interpolation from the original 4-master
    /// model, all results are deterministic.
    #[test]
    fn interpolated_instances_depend_only_on_original_sources() {
        // Georama design-space locations (wght x wdth), normalized to [0, 1].
        // 4 corner masters
        let m_00 = NormalizedLocation::for_pos(&[("wght", 0.0), ("wdth", 0.0)]);
        let m_01 = NormalizedLocation::for_pos(&[("wght", 0.0), ("wdth", 1.0)]);
        let m_10 = NormalizedLocation::for_pos(&[("wght", 1.0), ("wdth", 0.0)]);
        let m_11 = NormalizedLocation::for_pos(&[("wght", 1.0), ("wdth", 1.0)]);

        // 5 intermediate locations from uni0306's brace layers:
        // 4 on-axis (edges of the rectangle)
        let i_0_04 = NormalizedLocation::for_pos(&[("wght", 0.0), ("wdth", 0.4)]);
        let i_1_04 = NormalizedLocation::for_pos(&[("wght", 1.0), ("wdth", 0.4)]);
        let i_05_0 = NormalizedLocation::for_pos(&[("wght", 0.5), ("wdth", 0.0)]);
        let i_05_1 = NormalizedLocation::for_pos(&[("wght", 0.5), ("wdth", 1.0)]);
        // 1 interior (both axes non-zero) — this is the trigger for the bug
        let i_05_04 = NormalizedLocation::for_pos(&[("wght", 0.5), ("wdth", 0.4)]);

        // Composite uni03060300: components uni0306 + gravecomb.case.
        // Real transforms from Georama source (4 corner masters only).
        let composite = Glyph::new(
            "uni03060300".into(),
            true,
            Default::default(),
            [
                // (wght=0, wdth=0): identity + translate(24, -4)
                (
                    &m_00,
                    vec![
                        Component::new("uni0306", Affine::IDENTITY),
                        Component::new("gravecomb.case", Affine::translate((24.0, -4.0))),
                    ],
                ),
                // (wght=0, wdth=1): identity + translate(173, 27)
                (
                    &m_01,
                    vec![
                        Component::new("uni0306", Affine::IDENTITY),
                        Component::new("gravecomb.case", Affine::translate((173.0, 27.0))),
                    ],
                ),
                // (wght=1, wdth=0): identity + [0.9, 0, 0, 0.9, -21, 132]
                (
                    &m_10,
                    vec![
                        Component::new("uni0306", Affine::IDENTITY),
                        Component::new(
                            "gravecomb.case",
                            Affine::new([0.9, 0.0, 0.0, 0.9, -21.0, 132.0]),
                        ),
                    ],
                ),
                // (wght=1, wdth=1): identity + [0.9, 0, 0, 0.9, 81, 142]
                (
                    &m_11,
                    vec![
                        Component::new("uni0306", Affine::IDENTITY),
                        Component::new(
                            "gravecomb.case",
                            Affine::new([0.9, 0.0, 0.0, 0.9, 81.0, 142.0]),
                        ),
                    ],
                ),
            ]
            .into_iter()
            .map(|(loc, components)| {
                (
                    loc.clone(),
                    GlyphInstance {
                        components,
                        ..Default::default()
                    },
                )
            })
            .collect(),
        )
        .unwrap();

        // Component uni0306: simple glyph at 4 corners + 5 intermediates.
        // Actual contour data doesn't affect the composite's interpolation;
        // we just need the glyph to exist at the right locations so that
        // collect_component_locations_nested returns all 9 locations.
        let uni0306 = Glyph::new(
            "uni0306".into(),
            true,
            Default::default(),
            [
                &m_00, &m_01, &m_10, &m_11, &i_0_04, &i_1_04, &i_05_0, &i_05_1, &i_05_04,
            ]
            .into_iter()
            .map(|loc| {
                (
                    loc.clone(),
                    GlyphInstance {
                        contours: vec![simple_square_path()],
                        ..Default::default()
                    },
                )
            })
            .collect(),
        )
        .unwrap();

        // Component gravecomb.case: only at the 4 corners (no intermediates).
        let gravecomb_case = Glyph::new(
            "gravecomb.case".into(),
            true,
            Default::default(),
            [&m_00, &m_01, &m_10, &m_11]
                .into_iter()
                .map(|loc| {
                    (
                        loc.clone(),
                        GlyphInstance {
                            contours: vec![simple_square_path()],
                            ..Default::default()
                        },
                    )
                })
                .collect(),
        )
        .unwrap();

        // Context with the 4 corner master locations (the global model)
        let context = test_context_with_locations(vec![
            m_00.clone(),
            m_01.clone(),
            m_10.clone(),
            m_11.clone(),
        ]);
        context.glyphs.set(uni0306);
        context.glyphs.set(gravecomb_case);
        context.glyphs.set(composite.clone());

        // Without the fix, the function incrementally inserts edge intermediates
        // (in non-deterministic HashSet order), which changes the VariationModel's
        // support regions before the interior point is interpolated.
        // NOTE: this test may randomly PASS without the fix if the interior point is processed first
        let result = ensure_composite_defined_at_component_locations(&context, &composite).unwrap();
        assert_eq!(result.sources().len(), 9);
        for loc in [&i_0_04, &i_1_04, &i_05_0, &i_05_1, &i_05_04] {
            let expected = instantiate_instance(&composite, loc, &context).unwrap();
            assert_eq!(
                result.sources().get(loc).unwrap(),
                &expected,
                "instance at {loc:?} differs from independent interpolation on the original glyph"
            );
        }
    }

    /// Same bug mechanism as `interpolated_instances_depend_only_on_original_sources`,
    /// but for `ensure_component_has_consistent_layers` which interpolates a
    /// *component's contour coordinates* (not a composite's transforms).
    ///
    /// In `convert_components_to_contours`, after the composite gets all 9
    /// locations, each component is padded to match via
    /// `ensure_component_has_consistent_layers`. For `gravecomb.case` (4 corner
    /// sources), 5 intermediates must be interpolated — same edge+interior
    /// layout, same non-determinism risk.
    ///
    /// Uses real Georama contour coordinates for `gravecomb.case`.
    #[test]
    fn component_consistent_layers_independent_of_insertion_order() {
        // Same Georama locations as the composite test
        let m_00 = NormalizedLocation::for_pos(&[("wght", 0.0), ("wdth", 0.0)]);
        let m_01 = NormalizedLocation::for_pos(&[("wght", 0.0), ("wdth", 1.0)]);
        let m_10 = NormalizedLocation::for_pos(&[("wght", 1.0), ("wdth", 0.0)]);
        let m_11 = NormalizedLocation::for_pos(&[("wght", 1.0), ("wdth", 1.0)]);
        let i_0_04 = NormalizedLocation::for_pos(&[("wght", 0.0), ("wdth", 0.4)]);
        let i_1_04 = NormalizedLocation::for_pos(&[("wght", 1.0), ("wdth", 0.4)]);
        let i_05_0 = NormalizedLocation::for_pos(&[("wght", 0.5), ("wdth", 0.0)]);
        let i_05_1 = NormalizedLocation::for_pos(&[("wght", 0.5), ("wdth", 1.0)]);
        let i_05_04 = NormalizedLocation::for_pos(&[("wght", 0.5), ("wdth", 0.4)]);

        // Real Georama contour data for gravecomb.case (one contour, 4 points).
        fn gc_instance(points: [(f64, f64); 4]) -> GlyphInstance {
            let mut path = BezPath::new();
            path.move_to(points[0]);
            path.line_to(points[1]);
            path.line_to(points[2]);
            path.line_to(points[3]);
            path.close_path();
            GlyphInstance {
                contours: vec![path],
                ..Default::default()
            }
        }
        let component = Glyph::new(
            "gravecomb.case".into(),
            true,
            Default::default(),
            [
                (
                    m_00.clone(),
                    gc_instance([(-156., 736.), (-138., 736.), (-200., 885.), (-221., 885.)]),
                ),
                (
                    m_01.clone(),
                    gc_instance([(-644., 756.), (-615., 756.), (-837., 950.), (-867., 950.)]),
                ),
                (
                    m_10.clone(),
                    gc_instance([(-285., 745.), (-144., 745.), (-194., 939.), (-377., 939.)]),
                ),
                (
                    m_11.clone(),
                    gc_instance([(-694., 746.), (-465., 746.), (-570., 940.), (-864., 940.)]),
                ),
            ]
            .into(),
        )
        .unwrap();

        // This glyph represents the composite after
        // ensure_composite_defined_at_component_locations: it has all 9
        // locations. Contents don't matter, only the key set.
        let composite = Glyph::new(
            "composite".into(),
            true,
            Default::default(),
            [
                &m_00, &m_01, &m_10, &m_11, &i_0_04, &i_1_04, &i_05_0, &i_05_1, &i_05_04,
            ]
            .into_iter()
            .map(|loc| (loc.clone(), GlyphInstance::default()))
            .collect(),
        )
        .unwrap();

        let context = test_context_with_locations(vec![
            m_00.clone(),
            m_01.clone(),
            m_10.clone(),
            m_11.clone(),
        ]);

        let result = ensure_component_has_consistent_layers(&composite, &component, &context)
            .unwrap()
            .into_owned();
        assert_eq!(result.sources().len(), 9);

        for loc in [&i_0_04, &i_1_04, &i_05_0, &i_05_1, &i_05_04] {
            let expected = instantiate_instance(&component, loc, &context).unwrap();
            assert_eq!(
                result.sources().get(loc).unwrap(),
                &expected,
                "instance at {loc:?} differs from independent interpolation on the original component"
            );
        }
    }
}

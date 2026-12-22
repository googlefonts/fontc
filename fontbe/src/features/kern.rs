//! Generates an [FeaRsKerns] datastructure to be fed to fea-rs

use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet, HashMap, HashSet, btree_map},
};

use fea_rs::{
    GlyphSet, ParseTree,
    compile::{FeatureKey, FeatureProvider},
};
use fontdrasil::{
    coords::NormalizedLocation,
    orchestration::{Access, AccessBuilder, Work},
    types::GlyphName,
};
use fontir::{
    ir::{
        self, GdefCategories, GlyphOrder, KernGroup, KerningInstance, KerningLocations,
        StaticMetadata,
    },
    orchestration::WorkId as FeWorkId,
};
use icu_properties::props::BidiClass;
use log::debug;
use ordered_float::OrderedFloat;
use write_fonts::{
    read::{ReadError, collections::IntSet, tables::gsub::Gsub},
    tables::{
        gdef::GlyphClassDef,
        gpos::builders::{PairPosBuilder, ValueRecordBuilder},
        layout::LookupFlag,
    },
    types::{GlyphId16, Tag},
};

use crate::{
    error::Error,
    features::{
        properties::{
            COMMON_SCRIPT, ExtraSubstitutions, INHERITED_SCRIPT, ScriptDirection, UnicodeShortName,
        },
        resolve_variable_metric,
    },
    orchestration::{
        AllKerningPairs, AnyWorkId, BeWork, Context, FeaFirstPassOutput, FeaRsKerns,
        KernAdjustments, KernFragment, KernPair, KernSide, WorkId,
    },
};

use super::{DFLT_LANG, DFLT_SCRIPT, PendingLookup, properties::CharMap};

/// On Linux it took ~0.01 ms per loop, try to get enough to make fan out worthwhile
/// based on empirical testing
const KERNS_PER_BLOCK: usize = 256;
const KERN: Tag = Tag::new(b"kern");
// we don't currently compile this feature, but we will, and it is referenced
// in places because our impl is based on fonttools.
const DIST: Tag = Tag::new(b"dist");

/// Accumulation of all the kerning from IR
#[derive(Debug)]
struct GatherIrKerningWork;

/// A fragment of the kerning from IR that can run in parallel with other fragments
#[derive(Debug)]
struct KerningFragmentWork {
    segment: usize,
}

/// Accumulate the result of fragment processing so we can feed it to fea-rs
#[derive(Debug)]
struct KerningGatherWork;

/// Whether or not a given mark glyph is a spacing mark, e.g. has width
#[derive(Clone, Copy, Debug)]
enum MarkSpacing {
    Spacing,
    NonSpacing,
}

pub fn create_gather_ir_kerning_work() -> Box<BeWork> {
    Box::new(GatherIrKerningWork {})
}

pub fn create_kern_segment_work(kern_pairs: &AllKerningPairs) -> Vec<Box<BeWork>> {
    let segments = kern_pairs.adjustments.len().div_ceil(KERNS_PER_BLOCK);
    let mut work: Vec<Box<BeWork>> = Vec::with_capacity(segments);
    debug!(
        "Process {} kerning adjustments in {} chunks",
        kern_pairs.adjustments.len(),
        segments
    );
    for segment in 0..segments {
        work.push(Box::new(KerningFragmentWork { segment }));
    }
    work
}

pub fn create_kerns_work() -> Box<BeWork> {
    Box::new(KerningGatherWork {})
}

impl Work<Context, AnyWorkId, Error> for GatherIrKerningWork {
    fn id(&self) -> AnyWorkId {
        WorkId::GatherIrKerning.into()
    }

    fn read_access(&self) -> Access<AnyWorkId> {
        // Blocks execution until workload.rs handle_success figures out what we will read, e.g. IR kerning instances is done.
        // Updated when success for IR kerning groups is received. See https://github.com/googlefonts/fontc/pull/655.
        Access::Unknown
    }

    fn write_access(&self) -> Access<AnyWorkId> {
        Access::Variant(WorkId::GatherIrKerning.into())
    }

    /// Generate kerning data structures.
    #[tracing::instrument(name = "fontbe::GatherIrKerningWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        let glyph_order = context.ir.glyph_order.get();
        let ir_groups = context.ir.kerning_locations.get();
        let ir_kerns = context.ir.kerning_at.all();

        // Add IR kerns to builder. IR kerns are split by location so put them back together again.
        let kern_by_pos: HashMap<_, _> = ir_kerns
            .iter()
            .map(|(_, ki)| (ki.location.clone(), ki.as_ref().to_owned()))
            .collect();

        // Resolve every pair at every location, reconciling sources whose
        // kerning groups disagree. `refined_groups` is the reconciled output
        // class partition (see build_variable_kern_adjustments).
        let (refined_groups, adjustments) =
            build_variable_kern_adjustments(&ir_groups, &kern_by_pos);

        // convert the refined groups into the glyph classes expected by fea-rs:
        let groups = refined_groups
            .iter()
            .filter_map(|(class_name, glyph_set)| {
                let glyph_class: GlyphSet = glyph_set
                    .iter()
                    // drop any unknown glyphs
                    .filter_map(|name| {
                        let r = glyph_order.glyph_id(name);
                        if r.is_none() {
                            log::warn!(
                                "Skipping unknown glyph '{name}' in kern group '{class_name}'"
                            );
                        }
                        r
                    })
                    .collect();
                if glyph_class.is_empty() {
                    log::warn!("Dropping empty kern group '{class_name}");
                    None
                } else {
                    Some((class_name.clone(), glyph_class))
                }
            })
            .collect::<BTreeMap<_, _>>();

        let adjustments: Vec<_> = adjustments
            .into_iter()
            // drop any rule that references a non-existent group or glyph:
            .filter(|((left, right), _)| {
                for side in [left, right] {
                    match side {
                        ir::KernSide::Group(name) if !groups.contains_key(name) => {
                            log::warn!("Unknown kern class '{name}' will be skipped");
                            return false;
                        }
                        ir::KernSide::Glyph(name) if glyph_order.glyph_id(name).is_none() => {
                            log::warn!("Unknown kern glyph '{name}' will be skipped");
                            return false;
                        }
                        _ => (),
                    }
                }
                true
            })
            .collect();
        debug!(
            "{} ir kerns became {} classes and {} adjustments",
            ir_kerns.len(),
            groups.len(),
            adjustments.len()
        );
        context.all_kerning_pairs.set(AllKerningPairs {
            groups,
            adjustments,
        });
        Ok(())
    }
}

/// Which logical side of a kern pair a glyph or group sits on.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Side {
    First,
    Second,
}

/// Per-source kerning state for the variable cascade.
///
/// Each source resolves its kerning against its *own* groups, so we keep the
/// per-side glyph -> group maps alongside that source's raw kern values.
struct KernSource<'a> {
    location: &'a NormalizedLocation,
    kerns: &'a BTreeMap<ir::KernPair, OrderedFloat<f64>>,
    side1: HashMap<&'a GlyphName, &'a KernGroup>,
    side2: HashMap<&'a GlyphName, &'a KernGroup>,
}

impl<'a> KernSource<'a> {
    fn new(instance: &'a KerningInstance) -> Self {
        let mut side1 = HashMap::new();
        let mut side2 = HashMap::new();
        for (group, members) in &instance.groups {
            let map = match group {
                KernGroup::Side1(_) => &mut side1,
                KernGroup::Side2(_) => &mut side2,
            };
            for member in members {
                map.insert(member, group);
            }
        }
        KernSource {
            location: &instance.location,
            kerns: &instance.kerns,
            side1,
            side2,
        }
    }

    fn map_for(&self, side: Side) -> &HashMap<&'a GlyphName, &'a KernGroup> {
        match side {
            Side::First => &self.side1,
            Side::Second => &self.side2,
        }
    }

    fn group_of(&self, side: Side, glyph: &GlyphName) -> Option<&'a KernGroup> {
        self.map_for(side).get(glyph).copied()
    }

    /// The groups referenced by this source's kerning on one side.
    fn kerned_names(&self, side: Side) -> HashSet<&'a KernGroup> {
        self.kerns
            .keys()
            .filter_map(|(first, second)| {
                let name = match side {
                    Side::First => first,
                    Side::Second => second,
                };
                match name {
                    ir::KernSide::Group(group) => Some(group),
                    ir::KernSide::Glyph(_) => None,
                }
            })
            .collect()
    }
}

/// A glyph "diverges" on a side when its containing group there is not the same
/// across every source -- a different group, or grouped in some and
/// ungrouped/absent in others. Such a glyph cannot stay whole in a shared
/// output class; the class is refined around it (see
/// [`refine_divergent_groups`]).
fn is_divergent(sources: &[KernSource], glyph: &GlyphName, side: Side) -> bool {
    let mut groups = sources.iter().map(|src| src.group_of(side, glyph));
    match groups.next() {
        Some(first) => groups.any(|group| group != first),
        None => false,
    }
}

/// Resolve a pair to a value at every source location, each against that
/// source's own groups (see [`lookup_kerning_value`]).
fn resolve_pair(sources: &[KernSource], pair: &ir::KernPair) -> KernAdjustments {
    sources
        .iter()
        .map(|src| {
            (
                src.location.clone(),
                lookup_kerning_value(pair, src.kerns, &src.side1, &src.side2),
            )
        })
        .collect()
}

/// One refined output class: a maximal set of a divergent group's members
/// sharing the same kerned group in every source.
struct RefinedClass<'a> {
    /// The output class name. Synthesized, never surfaces in the compiled font.
    name: KernGroup,
    members: BTreeSet<&'a GlyphName>,
    /// The class's kerned group in each source; `None` means its members are
    /// in no kerned group there and the class resolves to 0 (varLib.merger's
    /// implicit class 0).
    signature: Vec<Option<&'a KernGroup>>,
}

/// The per-source lookup names for one side of a refined pair.
enum Names<'a> {
    /// One name, looked up in every source: a bare glyph, for which
    /// [`lookup_kerning_value`] falls back to each source's own groups, or a
    /// consistent class, named the same in every source.
    Uniform(ir::KernSide),
    /// A refined class's kerned group in each source; `None` resolves to 0.
    PerSource(&'a [Option<&'a KernGroup>]),
}

impl Names<'_> {
    fn at(&self, source_idx: usize) -> Option<ir::KernSide> {
        match self {
            Names::Uniform(side) => Some(side.clone()),
            Names::PerSource(signature) => {
                signature[source_idx].map(|group| ir::KernSide::Group(group.clone()))
            }
        }
    }
}

/// One participant of a refined output pair: the per-source names that resolve
/// its value, and the glyph or class it is emitted as.
struct Unit<'a> {
    names: Names<'a>,
    emit: ir::KernSide,
}

/// Per-side reconciliation state.
///
/// The full group maps carry what the sources declare, the kerned maps what
/// reaches the compiled ClassDefs that varLib.merger partitions: divergence is
/// detected on the former (so mere differences in kern coverage don't count),
/// the refined partition computed on the latter (so distinctions carrying no
/// kerning don't split).
struct SideState<'a> {
    /// Union of each group's membership across every source.
    ///
    /// Inverted from the per-source maps rather than the declared groups so
    /// membership stays consistent with value resolution: a glyph in two
    /// same-side groups of one source (invalid per UFO3) resolves to the
    /// lexicographically-last one.
    all_members: BTreeMap<&'a KernGroup, BTreeSet<&'a GlyphName>>,
    /// Glyphs whose group assignment differs between sources.
    divergent_glyphs: HashSet<&'a GlyphName>,
    /// The refined classes of the divergent groups.
    refined_classes: Vec<RefinedClass<'a>>,
    /// Each divergent group's partition, as indices into `refined_classes`. A refined
    /// class two groups refine to (same members, hence same signature) is
    /// shared, so it emits as one output class no matter which group's key
    /// produced it.
    refined_by_group: BTreeMap<&'a KernGroup, Vec<usize>>,
}

/// Each source's kerned glyph -> group map: only the groups that source's
/// kerning references. Unkerned groups don't exist in compiled ClassDefs, so
/// treating their members as ungrouped matches varLib.merger.
fn kerned_maps<'a>(
    sources: &[KernSource<'a>],
    side: Side,
) -> Vec<HashMap<&'a GlyphName, &'a KernGroup>> {
    sources
        .iter()
        .map(|source| {
            let kerned = source.kerned_names(side);
            source
                .map_for(side)
                .iter()
                .filter(|(_, group)| kerned.contains(*group))
                .map(|(glyph, group)| (*glyph, *group))
                .collect()
        })
        .collect()
}

/// Partition each divergent group's members into refined classes by
/// per-source kerned-group signature: the coarsest common refinement, the
/// same partition varLib's merger derives with classifyTools.classify on the
/// compiled per-master ClassDefs.
///
/// Returns the refined classes and each divergent group's partition as
/// indices into them; a class two groups refine to (same members, hence same
/// signature) is shared.
fn refine_divergent_groups<'a>(
    all_members: &BTreeMap<&'a KernGroup, BTreeSet<&'a GlyphName>>,
    divergent_glyphs: &HashSet<&'a GlyphName>,
    kerned_maps: &[HashMap<&'a GlyphName, &'a KernGroup>],
) -> (Vec<RefinedClass<'a>>, BTreeMap<&'a KernGroup, Vec<usize>>) {
    let mut refined_classes: Vec<RefinedClass> = Vec::new();
    let mut refined_by_group: BTreeMap<&KernGroup, Vec<usize>> = Default::default();
    let mut ids_by_members: HashMap<BTreeSet<&GlyphName>, usize> = HashMap::new();
    // Names claimed by output classes: every group name up front (a
    // consistent group keeps its name; a divergent group's is reserved for
    // its own refined classes), plus refined-class names as assigned.
    let mut taken: HashSet<KernGroup> = all_members.keys().map(|group| (*group).clone()).collect();
    for (group, members) in all_members {
        if !members
            .iter()
            .any(|member| divergent_glyphs.contains(*member))
        {
            continue; // consistent: stays whole under its own name
        }
        let mut partition: BTreeMap<Vec<Option<&KernGroup>>, BTreeSet<&GlyphName>> =
            Default::default();
        for member in members {
            let signature = kerned_maps
                .iter()
                .map(|map| map.get(member).copied())
                .collect();
            partition.entry(signature).or_default().insert(member);
        }
        let mut group_classes: Vec<(BTreeSet<&GlyphName>, Vec<Option<&KernGroup>>)> = partition
            .into_iter()
            .map(|(sig, members)| (members, sig))
            .collect();
        group_classes.sort();
        // Naming (cosmetic; class names never reach the compiled font): the
        // refined class of members the group holds in every source keeps the
        // group's name -- failing that, the first new one does -- and the
        // rest get numeric suffixes in member order.
        let is_loyal =
            |signature: &[Option<&KernGroup>]| signature.iter().all(|found| *found == Some(*group));
        let mut base_name_free = !group_classes
            .iter()
            .any(|(_, signature)| is_loyal(signature));
        let mut ids = Vec::new();
        for (members, signature) in group_classes {
            if let Some(&id) = ids_by_members.get(&members) {
                ids.push(id); // shared with an earlier group's refinement
                continue;
            }
            let name = if is_loyal(&signature) || base_name_free {
                base_name_free = false;
                (*group).clone()
            } else {
                synthesize_class_name(group, &taken)
            };
            taken.insert(name.clone());
            ids_by_members.insert(members.clone(), refined_classes.len());
            ids.push(refined_classes.len());
            refined_classes.push(RefinedClass {
                name,
                members,
                signature,
            });
        }
        refined_by_group.insert(*group, ids);
    }
    (refined_classes, refined_by_group)
}

impl<'a> SideState<'a> {
    fn new(sources: &[KernSource<'a>], side: Side) -> Self {
        let kerned_maps = kerned_maps(sources, side);

        let mut all_members: BTreeMap<&KernGroup, BTreeSet<&GlyphName>> = Default::default();
        for source in sources {
            for (glyph, group) in source.map_for(side) {
                all_members.entry(group).or_default().insert(glyph);
            }
        }

        let divergent_glyphs: HashSet<&GlyphName> = all_members
            .values()
            .flatten()
            .filter(|glyph| is_divergent(sources, glyph, side))
            .copied()
            .collect();

        let (refined_classes, refined_by_group) =
            refine_divergent_groups(&all_members, &divergent_glyphs, &kerned_maps);

        SideState {
            all_members,
            divergent_glyphs,
            refined_classes,
            refined_by_group,
        }
    }

    /// Expand one side of a kern key into its pairing units.
    ///
    /// A glyph or a consistent class is a single unit. A divergent class
    /// expands to its precomputed refined classes, each emitted as a class --
    /// singletons included, so class-level kerns stay in class-based
    /// (PairPos format 2) subtables the way the varLib.merge path compiles
    /// them.
    fn units_for(&self, side: &ir::KernSide) -> Vec<Unit<'_>> {
        let group = match side {
            ir::KernSide::Glyph(_) => {
                return vec![Unit {
                    names: Names::Uniform(side.clone()),
                    emit: side.clone(),
                }];
            }
            ir::KernSide::Group(group) => group,
        };
        match self.refined_by_group.get(group) {
            None if self.all_members.contains_key(group) => vec![Unit {
                names: Names::Uniform(side.clone()),
                emit: side.clone(),
            }],
            // a group unknown to every source; the FE validates against this
            None => vec![],
            Some(ids) => ids
                .iter()
                .map(|&id| {
                    let refined_class = &self.refined_classes[id];
                    Unit {
                        names: Names::PerSource(&refined_class.signature),
                        emit: ir::KernSide::Group(refined_class.name.clone()),
                    }
                })
                .collect(),
        }
    }
}

/// A fresh name for a refined class: the group's name plus the first free
/// numeric suffix.
fn synthesize_class_name(group: &KernGroup, taken: &HashSet<KernGroup>) -> KernGroup {
    (1usize..)
        .map(|n| match group {
            KernGroup::Side1(name) => KernGroup::Side1(format!("{name}_{n}").into()),
            KernGroup::Side2(name) => KernGroup::Side2(format!("{name}_{n}").into()),
        })
        .find(|name| !taken.contains(name))
        .unwrap()
}

/// Resolve a refined pair to a value at every source location.
fn resolve_units(sources: &[KernSource], unit1: &Unit, unit2: &Unit) -> KernAdjustments {
    // the common case: one pair, resolved with each source's own cascade
    if let (Names::Uniform(side1), Names::Uniform(side2)) = (&unit1.names, &unit2.names) {
        return resolve_pair(sources, &(side1.clone(), side2.clone()));
    }
    sources
        .iter()
        .enumerate()
        .map(|(idx, source)| {
            let value = match (unit1.names.at(idx), unit2.names.at(idx)) {
                (Some(side1), Some(side2)) => lookup_kerning_value(
                    &(side1, side2),
                    source.kerns,
                    &source.side1,
                    &source.side2,
                ),
                // no kerned group in that source: varLib.merger's implicit class 0
                _ => 0.0.into(),
            };
            (source.location.clone(), value)
        })
        .collect()
}

/// The most divergent glyph names quoted in the reconciliation log record.
const MAX_LOGGED_DIVERGENT_GLYPHS: usize = 10;

/// Resolve every kern pair defined in any master to a value at every location,
/// reconciling sources whose kerning groups disagree.
///
/// Sources in a designspace can partition glyphs into kerning groups
/// differently. Each source's cascade is therefore resolved against its own
/// groups (the missing-pair fill follows the UFO kerning value lookup
/// algorithm:
/// <https://unifiedfontobject.org/versions/ufo3/kerning.plist/#kerning-value-lookup-algorithm>),
/// and the output classes are the *common refinement* of the per-source
/// partitions: members that share a kerned group in every source stay
/// together, the rest split into refined classes resolved at class level per
/// source (see [`SideState`]). This is the partition varLib's merger computes when
/// aligning the per-master ClassDefs, so class kerning compiles the way the
/// merge path would. See <https://github.com/googlefonts/fontc/issues/339>;
/// mirrors the equivalent reconciliation in ufo2ft
/// (<https://github.com/googlefonts/ufo2ft/issues/992>).
///
/// A glyph-to-class kern is instead a per-glyph override: it is resolved cell
/// by cell over the class's members and emitted per glyph, so a partial-master
/// exception can't backfill the class-to-class value, which would shadow
/// competing class-to-glyph exceptions. See
/// <https://github.com/googlefonts/fontc/issues/2035> and
/// <https://github.com/googlefonts/ufo2ft/issues/988>.
///
/// Returns the refined group partition (the output classes) alongside the
/// resolved adjustments.
fn build_variable_kern_adjustments(
    ir_groups: &KerningLocations,
    kern_by_pos: &HashMap<NormalizedLocation, KerningInstance>,
) -> (
    BTreeMap<KernGroup, BTreeSet<GlyphName>>,
    BTreeMap<ir::KernPair, KernAdjustments>,
) {
    // resolve at the locations kerning is defined at
    let instances: Vec<&KerningInstance> = ir_groups
        .locations
        .iter()
        .filter_map(|pos| kern_by_pos.get(pos))
        .collect();
    let sources: Vec<KernSource> = instances.iter().map(|i| KernSource::new(i)).collect();

    let side1 = SideState::new(&sources, Side::First);
    let side2 = SideState::new(&sources, Side::Second);

    let divergent_glyphs: BTreeSet<&GlyphName> = side1
        .divergent_glyphs
        .iter()
        .chain(&side2.divergent_glyphs)
        .copied()
        .collect();
    if !divergent_glyphs.is_empty() {
        let mut shown = divergent_glyphs
            .iter()
            .take(MAX_LOGGED_DIVERGENT_GLYPHS)
            .map(|glyph| glyph.as_str())
            .collect::<Vec<_>>()
            .join(", ");
        if divergent_glyphs.len() > MAX_LOGGED_DIVERGENT_GLYPHS {
            shown.push_str(&format!(
                ", ... ({} more)",
                divergent_glyphs.len() - MAX_LOGGED_DIVERGENT_GLYPHS
            ));
        }
        log::info!(
            "Reconciling kerning groups that differ across masters for {} glyph(s): {shown}",
            divergent_glyphs.len(),
        );
    }

    // the output classes: consistent groups keep their union membership, the
    // refined classes replace the divergent groups
    let mut refined_groups: BTreeMap<KernGroup, BTreeSet<GlyphName>> = Default::default();
    for state in [&side1, &side2] {
        for (group, members) in &state.all_members {
            if !state.refined_by_group.contains_key(*group) {
                refined_groups.insert(
                    (*group).clone(),
                    members.iter().map(|member| (*member).clone()).collect(),
                );
            }
        }
        for refined_class in &state.refined_classes {
            refined_groups.insert(
                refined_class.name.clone(),
                refined_class
                    .members
                    .iter()
                    .map(|member| (*member).clone())
                    .collect(),
            );
        }
    }

    // all pairs defined in at least one master
    let all_pairs = kern_by_pos
        .values()
        .flat_map(|instance| instance.kerns.keys())
        .cloned()
        .collect::<HashSet<_>>();

    let mut adjustments: BTreeMap<ir::KernPair, KernAdjustments> = Default::default();
    for key in all_pairs {
        // glyph-to-class: a per-glyph override, not divergence -- resolve each
        // member's own cell with the cascade and emit it as its own pair (the
        // builder enumerates mixed glyph/class pairs to per-glyph rules anyway)
        if let (ir::KernSide::Glyph(first), ir::KernSide::Group(second_group)) = &key {
            for member in side2.all_members.get(second_group).into_iter().flatten() {
                let pair = (first.clone().into(), (*member).clone().into());
                let values = resolve_pair(&sources, &pair);
                insert_resolved(&mut adjustments, pair, values);
            }
            continue;
        }
        let class_to_class = matches!(&key, (ir::KernSide::Group(_), ir::KernSide::Group(_)));
        for unit1 in side1.units_for(&key.0) {
            for unit2 in side2.units_for(&key.1) {
                let values = resolve_units(&sources, &unit1, &unit2);
                // zero class-to-class pairs override nothing, even refined ones
                if class_to_class && values.values().all(|value| value.0 == 0.0) {
                    continue;
                }
                insert_resolved(
                    &mut adjustments,
                    (unit1.emit.clone(), unit2.emit.clone()),
                    values,
                );
            }
        }
    }
    (refined_groups, adjustments)
}

/// Insert a resolved pair; colliding pairs always carry equal values.
///
/// Distinct keys can produce the same pair: the cell-level split of a
/// glyph-to-class exception emits glyph-glyph pairs, and one of those may
/// also be defined explicitly or emitted by the split of another class key
/// containing the same member; two group keys refining to a shared class
/// likewise emit the same class pair. Colliding inserts resolve the same
/// cell against the same unmodified sources, so the values cannot differ
/// and the overwrite is benign. The debug_assert cannot fire; it documents
/// that invariant and is compiled out of release builds.
fn insert_resolved(
    adjustments: &mut BTreeMap<ir::KernPair, KernAdjustments>,
    pair: ir::KernPair,
    values: KernAdjustments,
) {
    debug_assert!(
        adjustments
            .get(&pair)
            .is_none_or(|previous| previous == &values),
        "conflicting variable kern values for {pair:?}"
    );
    adjustments.insert(pair, values);
}

// <https://github.com/fonttools/fonttools/blob/a3b9eddcafca/Lib/fontTools/ufoLib/kerning.py#L1>
fn lookup_kerning_value(
    pair: &ir::KernPair,
    kerning: &BTreeMap<ir::KernPair, OrderedFloat<f64>>,
    side1_glyphs: &HashMap<&GlyphName, &KernGroup>,
    side2_glyphs: &HashMap<&GlyphName, &KernGroup>,
) -> OrderedFloat<f64> {
    // the exact pair wins outright when the source defines it
    if let Some(value) = kerning.get(pair) {
        return *value;
    }

    // if already a group, return it, else look for group for glyph
    fn get_group_if_glyph(
        side: &ir::KernSide,
        map: &HashMap<&GlyphName, &KernGroup>,
    ) -> Option<ir::KernSide> {
        match side {
            ir::KernSide::Glyph(glyph) => map
                .get(&glyph)
                .map(|group| ir::KernSide::Group((*group).clone())),
            ir::KernSide::Group(_) => Some(side.to_owned()),
        }
    }

    let (first, second) = pair;
    // for each side: if it's a group, we only check the group.
    // if it's a glyph, we check both the glyph as well as the group containing that glyph.
    let first_group = get_group_if_glyph(first, side1_glyphs);
    let second_group = get_group_if_glyph(second, side2_glyphs);
    let first = Some(first).filter(|side| side.is_glyph());
    let second = Some(second).filter(|side| side.is_glyph());

    for (first, second) in [
        (first.cloned(), second_group.clone()),
        (first_group.clone(), second.cloned()),
        (first_group.clone(), second_group.clone()),
    ] {
        if let Some(pair) = first.zip(second)
            && let Some(value) = kerning.get(&pair)
        {
            return *value;
        }
    }

    // then fallback to zero
    0.0.into()
}

impl Work<Context, AnyWorkId, Error> for KerningFragmentWork {
    fn id(&self) -> AnyWorkId {
        WorkId::KernFragment(self.segment).into()
    }

    fn read_access(&self) -> Access<AnyWorkId> {
        AccessBuilder::new()
            .variant(FeWorkId::StaticMetadata)
            .variant(WorkId::GatherIrKerning)
            .build()
    }

    #[tracing::instrument(name = "fontbe::KernSegmentWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        let static_metadata = context.ir.static_metadata.get();
        let glyph_order = context.ir.glyph_order.get();
        let kerning = context.all_kerning_pairs.get();
        let start = self.segment * KERNS_PER_BLOCK;
        let end = (start + KERNS_PER_BLOCK).min(kerning.adjustments.len());
        if start > end {
            return Err(Error::OutOfBounds {
                what: "kern segment range".into(),
                value: format!("{start}..{end}"),
            });
        }

        // now for each kerning entry, directly add a rule to a builder:
        let our_kerns = &kerning.adjustments[start..end];

        let mut kerns = Vec::with_capacity(our_kerns.len());
        for ((side1, side2), values) in our_kerns {
            let (default_value, deltas) = resolve_variable_metric(&static_metadata, values.iter())
                .map_err(|error| Error::KernDeltaError {
                    pair: (side1.clone(), side2.clone()),
                    error,
                })?;

            let mut value = ValueRecordBuilder::new().with_x_advance(default_value);
            // only encode deltas if they aren't all zeros
            if deltas.iter().any(|v| v.1 != 0) {
                value = value.with_x_advance_device(deltas);
            }
            let side1 = KernSide::from_ir_side(side1, &glyph_order, &kerning.groups)
                .ok_or_else(|| Error::InvalidKernSide(side1.clone()))?;
            let side2 = KernSide::from_ir_side(side2, &glyph_order, &kerning.groups)
                .ok_or_else(|| Error::InvalidKernSide(side2.clone()))?;
            kerns.push(KernPair {
                side1,
                side2,
                value,
            })
        }

        context.kern_fragments.set(KernFragment {
            segment: self.segment,
            kerns,
        });

        Ok(())
    }
}

impl Work<Context, AnyWorkId, Error> for KerningGatherWork {
    fn id(&self) -> AnyWorkId {
        WorkId::GatherBeKerning.into()
    }

    fn read_access(&self) -> Access<AnyWorkId> {
        Access::Unknown // https://github.com/googlefonts/fontc/issues/647: don't enable until KernFragment's spawn
    }

    #[tracing::instrument(name = "fontbe::KernsWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        debug!("Gather be kerning");
        let arc_fragments = context.kern_fragments.all();
        let ast = context.default_fea_ast();
        let glyph_order = context.ir.glyph_order.get();
        let gdef_categories = context.ir.gdef_categories.get();
        let static_metadata = context.ir.static_metadata.get();
        let mut pairs: Vec<_> = arc_fragments
            .iter()
            .flat_map(|(_, fragment)| fragment.kerns.iter())
            .collect();
        pairs.sort();

        let glyphs = glyph_order
            .names()
            .map(|glyphname| context.ir.get_glyph(glyphname.clone()))
            .collect::<Vec<_>>();

        let char_map = glyphs
            .iter()
            .flat_map(|g| {
                let id = glyph_order.glyph_id(&g.name).unwrap();
                g.codepoints.iter().map(move |cp| (*cp, id))
            })
            .collect::<HashMap<_, _>>();
        let non_spacing_glyphs = glyphs
            .iter()
            .filter(|g| g.sources().values().all(|instance| instance.width == 0.0))
            .map(|g| glyph_order.glyph_id(&g.name).unwrap())
            .collect::<HashSet<_>>();

        let lookups = finalize_kerning(
            &pairs,
            &ast,
            &gdef_categories,
            &glyph_order,
            &static_metadata,
            char_map,
            non_spacing_glyphs,
        )?;
        context.fea_rs_kerns.set(lookups);
        Ok(())
    }
}

//. take the kerning fragments and generate the kerning lookups.
//
// This includes much of the logic from the ufo2ft KernFeatureWriter
fn finalize_kerning(
    pairs: &[&KernPair],
    ast: &FeaFirstPassOutput,
    gdef_categories: &GdefCategories,
    glyph_order: &GlyphOrder,
    static_metadata: &StaticMetadata,
    char_map: HashMap<u32, GlyphId16>,
    non_spacing_glyphs: HashSet<GlyphId16>,
) -> Result<FeaRsKerns, Error> {
    let plan = ir::resolve_feature_generation(&static_metadata.misc.feature_generation);
    let todo = super::feature_writer_todo_list(&[KERN, DIST], plan.kern.as_ref(), &ast.ast);
    if pairs.is_empty() || todo.is_empty() {
        log::info!("no kerning work to do");
        return Ok(Default::default());
    }
    let known_scripts = guess_font_scripts(&ast.ast, &char_map);
    let glyph_classes = super::get_gdef_classes(gdef_categories, ast, glyph_order);

    let mark_glyphs = glyph_order
        .iter()
        .filter_map(|(gid, _)| {
            let is_mark = glyph_classes.get(&gid) == Some(&GlyphClassDef::Mark);
            is_mark.then(|| {
                let spacing = if non_spacing_glyphs.contains(&gid) {
                    MarkSpacing::NonSpacing
                } else {
                    MarkSpacing::Spacing
                };
                (gid, spacing)
            })
        })
        .collect();

    let extra_substitutions = super::properties::extra_substitutions(static_metadata, glyph_order);
    let split_ctx = KernSplitContext::new(
        &char_map,
        &known_scripts,
        ast.gsub(),
        &extra_substitutions,
        mark_glyphs,
    )?;

    let lookups = split_ctx.make_lookups(pairs);
    let (lookups_by_script, lookups) = split_lookups_by_script(lookups);

    let kern_features = todo
        .contains_key(&KERN)
        .then(|| assign_lookups_to_scripts(lookups_by_script.clone(), &ast.ast, KERN));
    let dist_features = todo
        .contains_key(&DIST)
        .then(|| assign_lookups_to_scripts(lookups_by_script, &ast.ast, DIST));
    let features = kern_features
        .into_iter()
        .flatten()
        .chain(dist_features.into_iter().flatten())
        .collect();
    let (lookups, features) = prune_unreferenced_lookups(lookups, features);
    debug_ordered_lookups(&features, &lookups);
    Ok(FeaRsKerns { lookups, features })
}

/// Drop any lookup no feature refers to, renumbering those that remain.
///
/// A tag in our todo list can end up with no features: `kern` is dropped when
/// the FEA declares it without an insertion marker, and `dist` only gets
/// features for the scripts that use it. Lookups built for a tag that produced
/// nothing are dead weight, and their mark filtering sets would still land in
/// GDEF.
// <https://github.com/googlefonts/ufo2ft/blob/9b9ced585437/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L305>
fn prune_unreferenced_lookups(
    lookups: Vec<PendingLookup<PairPosBuilder>>,
    mut features: BTreeMap<FeatureKey, Vec<usize>>,
) -> (
    Vec<PendingLookup<PairPosBuilder>>,
    BTreeMap<FeatureKey, Vec<usize>>,
) {
    let referenced = features
        .values()
        .flatten()
        .copied()
        .collect::<BTreeSet<_>>();
    if referenced.len() == lookups.len() {
        return (lookups, features);
    }

    let remap = referenced
        .iter()
        .enumerate()
        .map(|(new_idx, old_idx)| (*old_idx, new_idx))
        .collect::<HashMap<_, _>>();
    let lookups = lookups
        .into_iter()
        .enumerate()
        .filter_map(|(idx, lookup)| remap.contains_key(&idx).then_some(lookup))
        .collect();
    for idx in features.values_mut().flatten() {
        *idx = remap[idx];
    }
    (lookups, features)
}

/// Given a map of `[scripts] -> [lookups]`, convert it into a map of
/// `script -> [lookup index]`.
///
/// Also returns the ordered lookups.
fn split_lookups_by_script(
    lookups: BTreeMap<BTreeSet<UnicodeShortName>, Vec<PendingLookup<PairPosBuilder>>>,
) -> (
    BTreeMap<UnicodeShortName, Vec<usize>>,
    Vec<PendingLookup<PairPosBuilder>>,
) {
    let mut lookups_by_script = BTreeMap::new();
    let mut ordered_lookups = Vec::new();

    for (scripts, lookups) in lookups {
        for lookup in lookups {
            let idx = ordered_lookups.len();
            ordered_lookups.push(lookup);
            for script in &scripts {
                lookups_by_script
                    .entry(script.to_owned())
                    .or_insert(Vec::new())
                    .push(idx);
            }
        }
    }
    (lookups_by_script, ordered_lookups)
}

/// returns a vec of lookups (as a vec of subtables), along with a map of features -> lookups
/// (by order in the first vec)
///
/// this based on
/// <https://github.com/googlefonts/ufo2ft/blob/f6b4f42460b/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L772>
fn assign_lookups_to_scripts(
    mut lookups_by_script: BTreeMap<UnicodeShortName, Vec<usize>>,
    ast: &ParseTree,
    // one of 'kern' or 'dist'
    current_feature: Tag,
) -> BTreeMap<FeatureKey, Vec<usize>> {
    let dflt_langs = vec![DFLT_LANG];
    let dist_enabled_scripts = super::properties::dist_feature_enabled_scripts();
    let is_kern_feature = current_feature == KERN;
    assert!(is_kern_feature || current_feature == DIST);

    let fea_langs_by_script = super::get_fea_language_systems(ast);

    let mut default_lookups = Vec::new();
    if let Some(common_lookups) = lookups_by_script
        .get(&COMMON_SCRIPT)
        .filter(|_| is_kern_feature)
    {
        log::debug!("found {} default lookups", common_lookups.len());
        default_lookups.extend(common_lookups.iter().copied());
    }

    //inDesign bugfix:
    // <https://github.com/googlefonts/ufo2ft/blob/f6b4f42460b/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L785>
    if is_kern_feature {
        let (mut ltr_lookups, mut rtl_lookups) = (Vec::new(), Vec::new());
        for (script, lookups) in lookups_by_script
            .iter()
            .filter(|(script, _)| !dist_enabled_scripts.contains(*script))
        {
            match ScriptDirection::for_script(script) {
                ScriptDirection::LeftToRight => ltr_lookups.extend(lookups.iter().copied()),
                ScriptDirection::RightToLeft => rtl_lookups.extend(lookups.iter().copied()),
                ScriptDirection::Auto => (),
            }
        }

        // if we have any LTR lookups, we add those to defaults, otherwise add RTL lookups
        if !ltr_lookups.is_empty() {
            default_lookups.extend(ltr_lookups);
        } else {
            default_lookups.extend(rtl_lookups);
        }
        default_lookups.sort_unstable();
    }

    let mut features = BTreeMap::new();
    if !default_lookups.is_empty() {
        let languages = fea_langs_by_script.get(&DFLT_SCRIPT).unwrap_or(&dflt_langs);
        for lang in languages {
            features.insert(
                FeatureKey::new(current_feature, *lang, DFLT_SCRIPT),
                default_lookups.clone(),
            );
        }
    }

    // remove these, which need to get added to all other languagesystems
    // in python this is handled by skipping these keys during iteration.
    let common_lookups = lookups_by_script.remove(&COMMON_SCRIPT);
    let inherited_lookups = lookups_by_script.remove(&INHERITED_SCRIPT);

    let dflt_lookups = match (common_lookups, inherited_lookups) {
        (Some(mut a), Some(b)) => {
            a.extend(b);
            a.sort_unstable();
            a.dedup();
            a
        }
        (Some(a), None) | (None, Some(a)) => a,
        (None, None) => Vec::new(),
    };

    for (script, mut lookups) in lookups_by_script
        .into_iter()
        .filter(|(script, _)| dist_enabled_scripts.contains(script) != is_kern_feature)
    {
        lookups.extend(dflt_lookups.iter().copied());
        lookups.sort_unstable();
        lookups.dedup();

        for tag in super::properties::script_to_ot_tags(&script) {
            let languages = fea_langs_by_script.get(&tag).unwrap_or(&dflt_langs);
            for lang in languages {
                let key = FeatureKey::new(current_feature, *lang, tag);
                match features.entry(key) {
                    btree_map::Entry::Vacant(entry) => {
                        entry.insert(lookups.clone());
                    }
                    btree_map::Entry::Occupied(entry) => {
                        entry.into_mut().extend_from_slice(&lookups)
                    }
                }
            }
        }
    }
    features
}

fn debug_ordered_lookups(
    features: &BTreeMap<FeatureKey, Vec<usize>>,
    lookups: &[PendingLookup<PairPosBuilder>],
) {
    for (i, lookup) in lookups.iter().enumerate() {
        let total_rules = lookup.subtables().iter().map(|x| x.len()).sum::<usize>();
        log::trace!("lookup {i}, {total_rules} rules");
    }

    let mut feature_keys = features.keys().collect::<Vec<_>>();
    feature_keys.sort();
    for feature in feature_keys {
        let indices = features.get(feature).unwrap();
        log::trace!("feature {feature:?}, lookups {indices:?}");
    }
}

/// All the state needed for splitting kern pairs by script & writing direction
struct KernSplitContext {
    /// map of all mark glyphs + whether they are spacing or not
    mark_glyphs: HashMap<GlyphId16, MarkSpacing>,
    glyph_scripts: HashMap<GlyphId16, HashSet<UnicodeShortName>>,
    bidi_glyphs: BTreeMap<BidiClass, IntSet<GlyphId16>>,
    opts: KernSplitOptions,
    dflt_scripts: HashSet<UnicodeShortName>,
    common_scripts: HashSet<UnicodeShortName>,
}

// unused for now, but included so that our impl can more closely follow fonttools
struct KernSplitOptions {
    ignore_marks: bool,
}

impl Default for KernSplitOptions {
    fn default() -> Self {
        Self { ignore_marks: true }
    }
}

impl KernSplitContext {
    fn new(
        char_map: &HashMap<u32, GlyphId16>,
        known_scripts: &HashSet<UnicodeShortName>,
        gsub: Option<Gsub>,
        extra_substitutions: &ExtraSubstitutions,
        mark_glyphs: HashMap<GlyphId16, MarkSpacing>,
    ) -> Result<Self, ReadError> {
        let glyph_scripts = super::properties::scripts_by_glyph(
            char_map,
            known_scripts,
            gsub.as_ref(),
            extra_substitutions,
        )?;
        let bidi_glyphs =
            super::properties::glyphs_by_bidi_class(char_map, gsub.as_ref(), extra_substitutions)?;

        Ok(Self {
            mark_glyphs,
            glyph_scripts,
            bidi_glyphs,
            opts: KernSplitOptions::default(),
            dflt_scripts: HashSet::from([COMMON_SCRIPT, INHERITED_SCRIPT]),
            common_scripts: HashSet::from([COMMON_SCRIPT]),
        })
    }

    // <https://github.com/googlefonts/ufo2ft/blob/cea60d71/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L422>
    fn make_lookups(
        &self,
        pairs: &[&KernPair],
    ) -> BTreeMap<BTreeSet<UnicodeShortName>, Vec<PendingLookup<PairPosBuilder>>> {
        if !self.opts.ignore_marks {
            let pairs = pairs.iter().map(|x| Cow::Borrowed(*x)).collect::<Vec<_>>();
            return self.make_split_script_kern_lookups(&pairs, false);
        }

        let (base_pairs, mark_pairs) = self.split_base_and_mark_pairs(pairs);
        let mut result = BTreeMap::new();
        if !base_pairs.is_empty() {
            result = self.make_split_script_kern_lookups(&base_pairs, false);
        }
        if !mark_pairs.is_empty() {
            for (scripts, lookups) in self.make_split_script_kern_lookups(&mark_pairs, true) {
                result.entry(scripts).or_default().extend(lookups);
            }
        }
        result
    }

    /// Split these pairpos rules into lookups based on script.
    ///
    /// Returns a map of scripts: `[lookup]`, where 'scripts' is a set of scripts
    /// referencing the lookups.
    ///
    // <https://github.com/googlefonts/ufo2ft/blob/f6b4f42460b/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L694>
    fn make_split_script_kern_lookups(
        &self,
        pairs: &[Cow<KernPair>],
        are_marks: bool,
    ) -> BTreeMap<BTreeSet<UnicodeShortName>, Vec<PendingLookup<PairPosBuilder>>> {
        let mut lookups_by_script = BTreeMap::new();
        let kerning_per_script = self.split_kerns(pairs);
        let mut bidi_buf = BTreeSet::new(); // we can reuse this for each pair
        for (scripts, pairs) in kerning_per_script {
            let mut builder = PairPosBuilder::default();
            for mut pair in pairs {
                bidi_buf.clear();
                for (direction, glyphs) in &self.bidi_glyphs {
                    if !pair.glyphs_are_disjoint(glyphs) {
                        bidi_buf.insert(*direction);
                    }
                }
                if bidi_buf.contains(&BidiClass::LeftToRight)
                    && bidi_buf.contains(&BidiClass::RightToLeft)
                {
                    log::warn!(
                        "skipping kern pair with ambigous direction: {}/{}",
                        pair.side1,
                        pair.side2,
                    );
                    continue;
                }

                let script_direction = ScriptDirection::for_script(scripts.first().unwrap());
                assert!(
                    scripts
                        .iter()
                        .all(|x| ScriptDirection::for_script(x) == script_direction)
                );
                let script_is_rtl = matches!(script_direction, ScriptDirection::RightToLeft);
                let pair_is_rtl = script_is_rtl && !bidi_buf.contains(&BidiClass::LeftToRight);
                if pair_is_rtl {
                    pair.make_rtl_compatible();
                }
                pair.add_to(&mut builder);
            }
            let lookup = self.make_lookup(builder, !are_marks);
            lookups_by_script.insert(scripts, vec![lookup]);
        }
        lookups_by_script
    }

    // logic from
    // <https://github.com/googlefonts/ufo2ft/blob/cea60d71dfc/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L385>
    fn make_lookup(
        &self,
        builder: PairPosBuilder,
        ignore_marks: bool,
    ) -> PendingLookup<PairPosBuilder> {
        let mut flags = LookupFlag::empty();
        let mut filter_class = None;
        if ignore_marks && self.opts.ignore_marks {
            let spacing_marks: GlyphSet = self
                .mark_glyphs
                .iter()
                .filter_map(|(gid, spacing)| {
                    matches!(spacing, MarkSpacing::Spacing).then_some(*gid)
                })
                .collect();
            if spacing_marks.is_empty() {
                flags |= LookupFlag::IGNORE_MARKS;
            } else {
                filter_class = Some(spacing_marks);
                flags |= LookupFlag::USE_MARK_FILTERING_SET;
            }
        }
        PendingLookup::new(vec![builder], flags, filter_class)
    }

    // <https://github.com/googlefonts/ufo2ft/blob/f6b4f42460b/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L842>
    fn split_kerns(
        &self,
        pairs: &[Cow<KernPair>],
    ) -> HashMap<BTreeSet<UnicodeShortName>, Vec<KernPair>> {
        let mut kerning_per_script = HashMap::new();
        for pair in pairs {
            // filter out zero-value class pairs:
            // https://github.com/googlefonts/ufo2ft/blob/5a606b7884bb6d/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L431
            if pair.side1.is_group() && pair.side2.is_group() && pair.value.is_all_zeros() {
                continue;
            }
            for (scripts, pair) in self.partition_by_script(pair) {
                kerning_per_script
                    .entry(scripts)
                    .or_insert(Vec::new())
                    .push(pair);
            }
        }

        kerning_per_script = merge_scripts(kerning_per_script);
        for scripts in kerning_per_script.keys().filter(|x| x.len() > 1) {
            log::debug!("merged kerning lookups for {scripts:?}");
        }

        kerning_per_script
    }

    // <https://github.com/googlefonts/ufo2ft/blob/f6b4f42460b340c/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L865>
    fn partition_by_script<'b>(
        &self,
        pair: &'b KernPair,
    ) -> impl Iterator<Item = (BTreeSet<UnicodeShortName>, KernPair)> + 'b + use<'b> {
        //TODO: we could definitely make a reusable context and save all this
        //reallocation
        let mut resolved_scripts = HashMap::new();
        let mut side1_directions = HashMap::new();
        let mut side2_directions = HashMap::new();
        for glyph in pair.first_glyphs() {
            let mut scripts = self.glyph_scripts.get(&glyph).unwrap_or(&self.dflt_scripts);
            if !scripts.is_disjoint(&self.dflt_scripts) {
                // if has any dflt script, just treat it as common
                scripts = &self.common_scripts;
            }
            resolved_scripts.insert(glyph, scripts.to_owned());
            for direction in scripts.iter().map(ScriptDirection::for_script) {
                side1_directions
                    .entry(direction)
                    .or_insert(HashSet::new())
                    .insert(glyph);
            }
        }

        for glyph in pair.second_glyphs() {
            let mut scripts = self.glyph_scripts.get(&glyph).unwrap_or(&self.dflt_scripts);
            if !scripts.is_disjoint(&self.dflt_scripts) {
                scripts = &self.common_scripts;
            }
            resolved_scripts.insert(glyph, scripts.to_owned());
            for direction in scripts.iter().map(ScriptDirection::for_script) {
                side2_directions
                    .entry(direction)
                    .or_insert(HashSet::new())
                    .insert(glyph);
            }
        }

        let mut product = side1_directions.into_iter().flat_map(move |s1d| {
            side2_directions
                .clone()
                .into_iter()
                .map(move |s2d| (s1d.clone(), s2d))
        });

        std::iter::from_fn(move || {
            loop {
                // we need to loop here so that we can skip some items

                let ((side1_dir, side1_glyphs), (side2_dir, side2_glyphs)) = product.next()?;

                let side1: GlyphSet = side1_glyphs.iter().copied().collect();
                let side1_scripts = side1
                    .iter()
                    .flat_map(|gid| resolved_scripts.get(&gid).unwrap().iter().copied())
                    .collect::<HashSet<_>>();
                let side2: GlyphSet = side2_glyphs.iter().copied().collect();
                let side2_scripts = side2
                    .iter()
                    .flat_map(|gid| resolved_scripts.get(&gid).unwrap().iter().copied())
                    .collect::<HashSet<_>>();

                if !side1_dir.plays_nicely_with(&side2_dir) {
                    log::warn!(
                        "skipping kerning pair {side1:?}/{side2:?} with mixed direction {side1_dir:?}/{side2_dir:?}"
                    );
                    continue;
                }

                let mut scripts = side1_scripts
                    .iter()
                    .copied()
                    .chain(side2_scripts.iter().copied())
                    .collect::<BTreeSet<_>>();
                if ![side1_scripts, side2_scripts]
                    .iter()
                    .all(|x| x.contains(&COMMON_SCRIPT))
                {
                    scripts.remove(&COMMON_SCRIPT);
                }
                return Some((scripts, pair.with_new_glyphs(side1, side2)));
            }
        })
    }

    /// returns vecs of base and mark pairs.
    ///
    /// Where possible the input items will be reused, but if a given entry contains
    /// mixed items we will need to allocate new entries.
    ///
    /// see
    /// <https://github.com/googlefonts/ufo2ft/blob/cea60d71dfc/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L441>
    fn split_base_and_mark_pairs<'b>(
        &self,
        pairs: &[&'b KernPair],
    ) -> (Vec<Cow<'b, KernPair>>, Vec<Cow<'b, KernPair>>) {
        enum GlyphSetContent {
            Empty,
            BasesOnly,
            MarksOnly,
            Mixed,
        }

        // little helper to tell us what's in a glyphset
        fn classify_kernside_contents(
            side: &KernSide,
            marks: &HashMap<GlyphId16, MarkSpacing>,
        ) -> GlyphSetContent {
            side.iter().fold(GlyphSetContent::Empty, |val, gid| {
                match (val, marks.contains_key(&gid)) {
                    (GlyphSetContent::Empty, true) => GlyphSetContent::MarksOnly,
                    (GlyphSetContent::Empty, false) => GlyphSetContent::BasesOnly,
                    (GlyphSetContent::MarksOnly, true) => GlyphSetContent::MarksOnly,
                    (GlyphSetContent::BasesOnly, false) => GlyphSetContent::BasesOnly,
                    _ => GlyphSetContent::Mixed,
                }
            })
        }

        /// split a glyphset into (bases, marks)
        fn split_glyphs(
            glyphs: &KernSide,
            marks: &HashMap<GlyphId16, MarkSpacing>,
        ) -> (KernSide, KernSide) {
            match glyphs {
                KernSide::Glyph(gid) if !marks.contains_key(gid) => {
                    (KernSide::Glyph(*gid), KernSide::empty())
                }
                KernSide::Glyph(gid) => (KernSide::empty(), KernSide::Glyph(*gid)),
                KernSide::Group(glyphs) => {
                    let (x, y): (IntSet<_>, IntSet<_>) =
                        glyphs.iter().partition(|gid| !marks.contains_key(gid));
                    (KernSide::Group(x), KernSide::Group(y))
                }
            }
        }

        if self.mark_glyphs.is_empty() {
            return (
                pairs.iter().map(|x| Cow::Borrowed(*x)).collect(),
                Vec::new(),
            );
        }

        let (mut base_pairs, mut mark_pairs) = (Vec::new(), Vec::new());

        for pair in pairs {
            match (&pair.side1, &pair.side2) {
                (KernSide::Glyph(side1), KernSide::Glyph(side2))
                    if !self.mark_glyphs.contains_key(side1)
                        && !self.mark_glyphs.contains_key(side2) =>
                {
                    base_pairs.push(Cow::Borrowed(*pair))
                }
                (KernSide::Glyph(_), KernSide::Glyph(_)) => mark_pairs.push(Cow::Borrowed(*pair)),

                // handle the case where all are marks or bases, first:
                (side1, side2) => {
                    let side1_cls = classify_kernside_contents(side1, &self.mark_glyphs);
                    let side2_cls = classify_kernside_contents(side2, &self.mark_glyphs);

                    match (side1_cls, side2_cls) {
                        (GlyphSetContent::Empty, _) | (_, GlyphSetContent::Empty) => continue,
                        (GlyphSetContent::BasesOnly, GlyphSetContent::BasesOnly) => {
                            base_pairs.push(Cow::Borrowed(*pair));
                            continue;
                        }
                        (GlyphSetContent::BasesOnly, GlyphSetContent::MarksOnly)
                        | (GlyphSetContent::MarksOnly, GlyphSetContent::BasesOnly)
                        | (GlyphSetContent::MarksOnly, GlyphSetContent::MarksOnly) => {
                            mark_pairs.push(Cow::Borrowed(*pair));
                            continue;
                        }
                        (GlyphSetContent::Mixed, _) | (_, GlyphSetContent::Mixed) => {
                            let (side1_bases, side1_marks) = split_glyphs(side1, &self.mark_glyphs);
                            let (side2_bases, side2_marks) = split_glyphs(side2, &self.mark_glyphs);

                            if !side1_bases.is_empty() && !side2_bases.is_empty() {
                                base_pairs.push(Cow::Owned(KernPair {
                                    side1: side1_bases.clone(),
                                    value: pair.value.clone(),
                                    side2: side2_bases.clone(),
                                }));
                            }
                            // these various combos all go in the marks group
                            for (side1, side2) in [
                                (&side1_bases, &side2_marks),
                                (&side1_marks, &side2_bases),
                                (&side1_marks, &side2_marks),
                            ] {
                                if !side1.is_empty() && !side2.is_empty() {
                                    mark_pairs.push(Cow::Owned(KernPair {
                                        side1: side1.clone(),
                                        value: pair.value.clone(),
                                        side2: side2.clone(),
                                    }));
                                }
                            }
                        }
                    }
                }
            }
        }
        (base_pairs, mark_pairs)
    }
}

impl FeatureProvider for FeaRsKerns {
    fn add_features(&self, builder: &mut fea_rs::compile::FeatureBuilder) {
        if self.is_empty() {
            return;
        }
        // convert the lookups into lookup ids
        let lookup_ids = self
            .lookups
            .iter()
            .map(|lookup| builder.add_lookup(lookup.clone()))
            .collect::<Vec<_>>();

        for (feature, ids) in &self.features {
            // get the generated lookup ids based on the stored lookup indices
            let ids = ids.iter().map(|idx| lookup_ids[*idx]).collect();
            builder.add_feature(*feature, ids);
        }
    }
}

// <https://github.com/googlefonts/ufo2ft/blob/cea60d71dfcf0b1c/Lib/ufo2ft/featureWriters/baseFeatureWriter.py#L401>
fn guess_font_scripts(
    ast: &ParseTree,
    glyphs: &HashMap<u32, GlyphId16>,
) -> HashSet<UnicodeShortName> {
    let mut scripts = scripts_for_chars(glyphs);
    // add scripts explicitly defined in fea
    scripts.extend(super::get_script_language_systems(ast).keys().cloned());
    scripts
}

/// return the set of scripts (based on unicode data) that use this set of glyphs
// see https://github.com/googlefonts/ufo2ft/blob/01d3faee/Lib/ufo2ft/featureWriters/baseFeatureWriter.py#L404
fn scripts_for_chars(glyphs: &HashMap<u32, GlyphId16>) -> HashSet<UnicodeShortName> {
    glyphs
        .iter_glyphs()
        .filter_map(|(_, codepoint)| {
            let mut iter = super::properties::unicode_script_extensions(codepoint);
            match (iter.next(), iter.next()) {
                (Some(script), None) => Some(script),
                _ => None,
            }
        })
        .collect()
}

// <https://github.com/googlefonts/ufo2ft/blob/f6b4f42460b340c/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L946>
fn merge_scripts(
    kerning_per_script: HashMap<BTreeSet<UnicodeShortName>, Vec<KernPair>>,
) -> HashMap<BTreeSet<UnicodeShortName>, Vec<KernPair>> {
    let mut sets = kerning_per_script.keys().cloned().collect::<Vec<_>>();
    let mut buf = Vec::with_capacity(sets.len());
    let mut did_merge = true;

    while did_merge {
        did_merge = false;
        while let Some(mut common) = sets.pop() {
            sets.retain(|scripts| {
                if scripts.is_disjoint(&common) {
                    true
                } else {
                    common.extend(scripts.iter().copied());
                    did_merge = true;
                    false
                }
            });
            buf.push(common);
        }
        // all items from sets were moved into buf; now move them back
        std::mem::swap(&mut sets, &mut buf);
        assert!(buf.is_empty());
    }

    let mut result = sets
        .iter()
        .map(|set| (set.clone(), Vec::new()))
        .collect::<HashMap<_, _>>();

    for (scripts, pairs) in kerning_per_script {
        let merged_script = sets
            .iter()
            .find(|merged| !merged.is_disjoint(&scripts))
            .unwrap();
        result.get_mut(merged_script).unwrap().extend(pairs);
    }

    // sort all the pairs; fonttools does that after returning but here works?
    result.values_mut().for_each(|pairs| pairs.sort_unstable());
    result
}

#[cfg(test)]
mod tests {
    use fea_rs::compile::Compilation;
    use fontir::ir::{Rule, VariableFeature};
    use write_fonts::read::FontRead;

    use crate::features::test_helpers::LayoutOutputBuilder;

    use super::*;

    const IJ_ACUTE: char = '\u{E132}';
    // just a helper so we can use the same names as fonttools does in their tests
    fn glyph_name_for_char(c: char) -> GlyphName {
        static EXTRA_GLYPH_NAMES: &[(char, &str)] = &[
            ('\u{302}', "circumflexcomb"),
            ('\u{0430}', "a-cy"),
            ('\u{0431}', "be-cy"),
            ('\u{60C}', "comma-ar"),
            ('\u{627}', "alef-ar"),
            ('\u{631}', "reh-ar"),
            ('\u{632}', "zain-ar"),
            ('\u{644}', "lam-ar"),
            ('\u{64E}', "fatha-ar"),
            ('\u{661}', "one-ar"),
            ('\u{664}', "four-ar"),
            ('\u{667}', "seven-ar"),
            ('\u{7DC}', "gba-nko"),
            ('\u{B05}', "a-orya"),
            ('\u{B86}', "aa-tamil"),
            ('\u{BB5}', "va-tamil"),
            ('\u{BD7}', "aulengthmark-tamil"),
            ('\u{CBE}', "aaMatra_kannada"),
            ('\u{CD6}', "ailength_kannada"),
            ('\u{3042}', "a-hira"),
            ('\u{30A2}', "a-kana"),
            (IJ_ACUTE, "ijacute"),
            ('\u{10A06}', "u10A06"),
            ('\u{10A1E}', "u10A1E"),
        ];
        EXTRA_GLYPH_NAMES
            .binary_search_by(|probe| probe.0.cmp(&c))
            .map(|idx| EXTRA_GLYPH_NAMES[idx].1.into())
            .ok()
            .or_else(|| fontdrasil::agl::agl_name_for_char(c).map(Into::into))
            .unwrap_or_else(|| {
                // Fallback to uni{:04X} or naming for characters without standard names
                let codepoint = c as u32;
                format!("uni{codepoint:04X}").into()
            })
    }

    struct KernInput {
        charmap: HashMap<u32, GlyphId16>,
        pairs: Vec<KernPair>,
        non_spacing: HashSet<GlyphId16>,
        opentype_categories: BTreeMap<GlyphName, GlyphClassDef>,
        glyph_order: GlyphOrder,
        user_fea: &'static str,
        rule_substitutions: Vec<(&'static str, &'static str)>,
    }

    trait ToKernSide {
        fn to_kern_side(&self, input: &KernInput) -> KernSide;
    }

    impl ToKernSide for char {
        fn to_kern_side(&self, input: &KernInput) -> KernSide {
            KernSide::Glyph(*input.charmap.get(&(*self as u32)).unwrap())
        }
    }

    impl ToKernSide for &str {
        fn to_kern_side(&self, input: &KernInput) -> KernSide {
            KernSide::Glyph(input.glyph_order.glyph_id(*self).unwrap())
        }
    }

    impl<const N: usize> ToKernSide for [char; N] {
        fn to_kern_side(&self, input: &KernInput) -> KernSide {
            KernSide::Group(
                self.iter()
                    .map(|c| *input.charmap.get(&(*c as u32)).unwrap())
                    .collect(),
            )
        }
    }

    impl<const N: usize> ToKernSide for [&'static str; N] {
        fn to_kern_side(&self, input: &KernInput) -> KernSide {
            KernSide::Group(
                self.iter()
                    .map(|c| input.glyph_order.glyph_id(*c).unwrap())
                    .collect(),
            )
        }
    }

    impl KernInput {
        fn new(chars: &[char]) -> Self {
            let charmap = chars
                .iter()
                .enumerate()
                .map(|(i, chr)| {
                    let gid = GlyphId16::new((i + 1) as _);
                    (*chr as u32, gid)
                })
                .collect();

            let glyph_order = std::iter::once(GlyphName::NOTDEF)
                .chain(chars.iter().map(|c| glyph_name_for_char(*c)))
                .collect();

            Self {
                charmap,
                glyph_order,
                pairs: Default::default(),
                non_spacing: Default::default(),
                user_fea: "",
                opentype_categories: Default::default(),
                rule_substitutions: Default::default(),
            }
        }

        fn with_user_fea(mut self, fea: &'static str) -> Self {
            self.user_fea = fea;
            self
        }

        fn with_opentype_category_marks(mut self, mark_glyphs: &[char]) -> Self {
            self.opentype_categories = mark_glyphs
                .iter()
                .map(|c| {
                    (
                        self.glyph_order
                            .glyph_name(self.charmap.get(&(*c as u32)).copied().unwrap().into())
                            .unwrap()
                            .to_owned(),
                        GlyphClassDef::Mark,
                    )
                })
                .collect();
            self
        }

        // manually indicate some glyphs are 'nonspacing'. In real code, this is
        // determined by checking the glyphs' advance widths.
        fn with_nonspacing_glyphs(mut self, glyphs: &[char]) -> Self {
            self.non_spacing.extend(
                glyphs
                    .iter()
                    .map(|c| self.charmap.get(&(*c as u32)).unwrap()),
            );
            self
        }

        /// Adds glyph names that don't have unicode values associated
        ///
        /// used to test that we figure out BIDI & script correctly
        fn with_unmapped_glyphs<const N: usize>(mut self, names: [&str; N]) -> Self {
            self.glyph_order
                .extend(names.into_iter().map(GlyphName::new));
            self
        }

        /// Add designspace rule (or bracket layer) substitutions
        fn with_rule_substitutions(mut self, subs: &[(&'static str, &'static str)]) -> Self {
            self.rule_substitutions.extend_from_slice(subs);
            self
        }

        fn with_rule(mut self, side1: impl ToKernSide, side2: impl ToKernSide, val: i16) -> Self {
            let side1 = side1.to_kern_side(&self);
            let side2 = side2.to_kern_side(&self);
            self.pairs.push(KernPair {
                side1,
                side2,
                value: ValueRecordBuilder::new().with_x_advance(val),
            });
            self
        }

        /// Returns the raw lookups/features as well as the compiled tables
        fn compile(self) -> (FeaRsKerns, Compilation, GlyphOrder) {
            let pairs = self.pairs.iter().collect::<Vec<_>>();
            let categories = GdefCategories {
                categories: self.opentype_categories,
            };
            let mut builder = LayoutOutputBuilder::new();
            builder
                .with_categories(categories)
                .with_user_fea(self.user_fea)
                .with_glyph_order(self.glyph_order.clone());
            if !self.rule_substitutions.is_empty() {
                builder.with_variations(VariableFeature {
                    features: vec![Tag::new(b"rvrn")],
                    rules: vec![Rule::for_test(&[], &self.rule_substitutions)],
                });
            }
            let layout_output = builder.build();
            let kerns = finalize_kerning(
                &pairs,
                &layout_output.first_pass_fea,
                &layout_output.gdef_categories,
                &self.glyph_order,
                &layout_output.static_metadata,
                self.charmap,
                self.non_spacing,
            )
            .unwrap();

            let comp = layout_output.compile(&kerns);
            (kerns, comp, self.glyph_order)
        }

        /// Returns the raw lookups/features as well as otl-normalizer output
        fn build(self) -> (FeaRsKerns, String) {
            let (kerns, comp, glyph_order) = self.compile();
            let gpos_bytes = write_fonts::dump_table(comp.gpos.as_ref().unwrap()).unwrap();
            let gpos =
                write_fonts::read::tables::gpos::Gpos::read(gpos_bytes.as_slice().into()).unwrap();
            let mut buf = Vec::new();
            let names = glyph_order.names().cloned().collect();
            otl_normalizer::print_gpos(&mut buf, &gpos, None, &names).unwrap();
            let norm_out = String::from_utf8(buf).unwrap();
            (kerns, norm_out)
        }
    }

    // does some cleanup so that we don't need to worry about indentation when comparing strings
    fn normalize_layout_repr(s: &str) -> String {
        s.trim().chars().filter(|c| *c != ' ').collect()
    }

    macro_rules! assert_eq_ignoring_ws {
        ($left:expr_2021, $right:expr_2021) => {
            let left = normalize_layout_repr(&$left);
            let right = normalize_layout_repr(&$right);
            pretty_assertions::assert_str_eq!(left, right)
        };
    }

    const ACUTE_COMB: char = '\u{0301}';
    const CIRCUM_COMB: char = '\u{302}';
    const A_CY: char = 'а';
    const KERN_DFLT_DFLT: FeatureKey = FeatureKey::new(KERN, DFLT_LANG, DFLT_SCRIPT);
    const KERN_LATN_DFLT: FeatureKey = FeatureKey::new(KERN, DFLT_LANG, Tag::new(b"latn"));
    const KERN_CYRL_DFLT: FeatureKey = FeatureKey::new(KERN, DFLT_LANG, Tag::new(b"cyrl"));

    #[test]
    fn split_latin_and_cyrillic() {
        const BE_CY: char = 'б';
        let kerns = KernInput::new(&['a', 'b', A_CY, BE_CY])
            .with_rule('a', 'b', 5)
            .with_rule('a', 'a', 7)
            .with_rule(A_CY, BE_CY, 12)
            .build()
            .0;

        assert_eq!(
            kerns.features.keys().cloned().collect::<Vec<_>>(),
            [KERN_DFLT_DFLT, KERN_CYRL_DFLT, KERN_LATN_DFLT]
        );

        assert_eq!(
            kerns
                .lookups_for_feature(&KERN_LATN_DFLT)
                .iter()
                .map(|lk| flags_and_rule_count(lk).1)
                .sum::<usize>(),
            2
        );
        assert_eq!(
            kerns
                .lookups_for_feature(&KERN_CYRL_DFLT)
                .iter()
                .map(|lk| flags_and_rule_count(lk).1)
                .sum::<usize>(),
            1
        );
    }

    fn flags_and_rule_count(lookup: &PendingLookup<PairPosBuilder>) -> (LookupFlag, usize) {
        (
            lookup.flags(),
            lookup
                .subtables()
                .iter()
                .map(|sub| sub.len())
                .sum::<usize>(),
        )
    }

    #[test]
    fn mark_to_base_kern() {
        let kerns = KernInput::new(&['A', 'B', 'C', ACUTE_COMB])
            .with_nonspacing_glyphs(&[ACUTE_COMB])
            //FIXME: there's no way this should only work with explicit FEA
            .with_user_fea("table GDEF { GlyphClassDef [A B C], , [acutecomb], ; } GDEF;")
            .with_rule('A', ACUTE_COMB, -55)
            .with_rule('B', 'C', -30)
            .with_rule('A', 'C', -30)
            .build()
            .0;
        assert_eq!(
            kerns.features.keys().cloned().collect::<Vec<_>>(),
            [KERN_DFLT_DFLT, KERN_LATN_DFLT]
        );

        assert_eq!(kerns.lookups.len(), 2);

        let bases = &kerns.lookups[0];
        let marks = &kerns.lookups[1];

        assert_eq!(
            (flags_and_rule_count(bases), flags_and_rule_count(marks)),
            ((LookupFlag::IGNORE_MARKS, 2), (LookupFlag::empty(), 1)),
        );
    }

    #[test]
    fn mark_to_base_kern_no_fea() {
        let kerns = KernInput::new(&['A', 'B', 'C', ACUTE_COMB])
            .with_nonspacing_glyphs(&[ACUTE_COMB])
            .with_opentype_category_marks(&[ACUTE_COMB])
            .with_rule('A', ACUTE_COMB, -55)
            .with_rule('B', 'C', -30)
            .with_rule('A', 'C', -30)
            .build()
            .0;
        assert_eq!(
            kerns.features.keys().cloned().collect::<Vec<_>>(),
            [KERN_DFLT_DFLT, KERN_LATN_DFLT]
        );

        assert_eq!(kerns.lookups.len(), 2);

        let bases = &kerns.lookups[0];
        let marks = &kerns.lookups[1];

        assert_eq!(
            (flags_and_rule_count(bases), flags_and_rule_count(marks)),
            ((LookupFlag::IGNORE_MARKS, 2), (LookupFlag::empty(), 1)),
        );
    }

    #[test]
    fn mark_to_base_only() {
        let kerns = KernInput::new(&['A', 'B', 'C', ACUTE_COMB])
            .with_nonspacing_glyphs(&[ACUTE_COMB])
            .with_user_fea("table GDEF { GlyphClassDef [A B C], , [acutecomb], ; } GDEF;")
            .with_rule('A', ACUTE_COMB, -55)
            .build()
            .0;

        let lookups = kerns.lookups_for_feature(&KERN_LATN_DFLT);
        assert_eq!(lookups.len(), 1);
        assert_eq!(flags_and_rule_count(lookups[0]), (LookupFlag::empty(), 1));
    }

    #[test]
    fn mark_to_base_mixed_class() {
        let kerns = KernInput::new(&['A', 'B', 'C', ACUTE_COMB, CIRCUM_COMB])
            .with_nonspacing_glyphs(&[ACUTE_COMB, CIRCUM_COMB])
            .with_user_fea(
                "table GDEF { GlyphClassDef [A B C], , [acutecomb, circumflexcomb], ; } GDEF;",
            )
            .with_rule('A', 'A', 12)
            .with_rule(['A', 'B'], [ACUTE_COMB, CIRCUM_COMB, 'C'], -55)
            .build()
            .0;

        let lookups = kerns.lookups_for_feature(&KERN_LATN_DFLT);
        assert_eq!(kerns.lookups.len(), 2);

        let bases = &lookups[0];
        let marks = &lookups[1];

        assert_eq!(
            (flags_and_rule_count(bases), flags_and_rule_count(marks)),
            ((LookupFlag::IGNORE_MARKS, 2), (LookupFlag::empty(), 1)),
        );
    }

    #[test]
    fn mark_to_base_mixed_class_no_fea() {
        let kerns = KernInput::new(&['A', 'B', 'C', ACUTE_COMB, CIRCUM_COMB])
            .with_nonspacing_glyphs(&[ACUTE_COMB, CIRCUM_COMB])
            .with_opentype_category_marks(&[ACUTE_COMB, CIRCUM_COMB])
            .with_rule('A', 'A', 12)
            .with_rule(['A', 'B'], [ACUTE_COMB, CIRCUM_COMB, 'C'], -55)
            .build()
            .0;

        let lookups = kerns.lookups_for_feature(&KERN_LATN_DFLT);
        assert_eq!(kerns.lookups.len(), 2);

        let bases = &lookups[0];
        let marks = &lookups[1];

        assert_eq!(
            (flags_and_rule_count(bases), flags_and_rule_count(marks)),
            ((LookupFlag::IGNORE_MARKS, 2), (LookupFlag::empty(), 1)),
        );
    }

    const FOUR_AR: char = '\u{0664}';
    const SEVEN_AR: char = '\u{0667}';
    const ALEF_AR: char = '\u{00627}';

    //https://github.com/googlefonts/ufo2ft/blob/d82816873ed/tests/featureWriters/kernFeatureWriter_test.py#L548
    #[test]
    fn arabic_numerals_1() {
        let kerns = KernInput::new(&[FOUR_AR, SEVEN_AR])
            .with_rule(FOUR_AR, SEVEN_AR, -30)
            .build()
            .0;

        assert_eq!(kerns.features.len(), 1);
        assert_eq!(kerns.lookups.len(), 1);

        let lookups = kerns.lookups_for_feature(&KERN_DFLT_DFLT);
        assert_eq!(
            flags_and_rule_count(lookups[0]),
            (LookupFlag::IGNORE_MARKS, 1)
        );
    }

    const KERN_ARAB_DFLT: FeatureKey = FeatureKey::new(KERN, DFLT_LANG, Tag::new(b"arab"));
    // in fonttools, part of the same test as arabic_numerals_1, but we
    // split it up for legibility
    #[test]
    fn arabic_numerals_2() {
        let kerns = KernInput::new(&[FOUR_AR, SEVEN_AR, ALEF_AR])
            .with_rule(FOUR_AR, SEVEN_AR, -30)
            .build()
            .0;
        assert_eq!(kerns.lookups.len(), 1);
        assert_eq!(
            kerns.lookups_for_feature(&KERN_DFLT_DFLT),
            kerns.lookups_for_feature(&KERN_ARAB_DFLT)
        );
    }

    // ensure the lookup gets registered for all languagesystems
    #[test]
    fn arabic_numerals_3() {
        const KERN_THAA_DFLT: FeatureKey = FeatureKey::new(KERN, DFLT_LANG, Tag::new(b"thaa"));
        let kerns = KernInput::new(&[FOUR_AR, SEVEN_AR, ALEF_AR])
            .with_user_fea("languagesystem DFLT dflt; languagesystem Thaa dflt;")
            .with_rule(FOUR_AR, SEVEN_AR, -30)
            .build()
            .0;
        assert_eq!(kerns.lookups.len(), 1);
        assert_eq!(
            kerns.features.keys().collect::<Vec<_>>(),
            [&KERN_DFLT_DFLT, &KERN_ARAB_DFLT, &KERN_THAA_DFLT]
        );
    }

    //https://github.com/googlefonts/ufo2ft/blob/d82816873/tests/featureWriters/kernFeatureWriter_test.py#L659
    #[test]
    fn skip_zero_class_kerns() {
        let kerns = KernInput::new(&['A', 'B', 'C', 'D', 'E', 'F', 'G', 'H'])
            .with_rule(['A', 'B'], ['C', 'D'], 10)
            .with_rule(['E', 'F'], ['C', 'D'], -10)
            .with_rule(['A', 'B'], 'D', 15)
            .with_rule('A', ['C', 'D'], 5)
            .with_rule('G', 'H', -5)
            .with_rule(['A', 'B'], ['G', 'H'], 0)
            .build()
            .1;

        assert_eq_ignoring_ws!(
            kerns,
            r#"
            # kern: DFLT/dflt, latn/dflt
            # 6 PairPos rules
            # lookupflag LookupFlag(8)
            A 5 [C,D]
            B 10 C
            B 15 D
            E -10 [C,D]
            F -10 [C,D]
            G -5 H
            "#
        );
    }

    #[test]
    fn skip_zero_class_kerns_actually_though() {
        let (kerns, normalized) = KernInput::new(&['A', 'B', 'C', 'D', 'E', 'F'])
            .with_rule('A', 'B', 10)
            .with_rule(['C', 'D'], ['E', 'F'], 0)
            .build();

        // we can't just use normalizer because it erases the difference
        // (since it's a noop)
        assert_eq!(kerns.lookups.len(), 1);
        let lookup = &kerns.lookups[0];
        assert_eq!(lookup.subtables().len(), 1);
        let subtable = &lookup.subtables()[0];
        assert_eq!(subtable.len(), 1);

        assert_eq_ignoring_ws!(
            normalized,
            r#"
        # kern: DFLT/dflt, latn/dflt
        # 1 PairPos rules
        # lookupflag LookupFlag(8)
        A 10 B
        "#
        );
    }

    //https://github.com/googlefonts/ufo2ft/blob/d82816873ed40a8/tests/featureWriters/kernFeatureWriter_test.py#L717
    #[test]
    fn kern_uniqueness() {
        const QUESTION_DOWN: char = '\u{BF}';

        let kerns = KernInput::new(&[QUESTION_DOWN, 'y'])
            .with_rule([QUESTION_DOWN], ['y'], 15)
            .with_rule([QUESTION_DOWN], 'y', 35)
            .with_rule(QUESTION_DOWN, ['y'], -35)
            .with_rule(QUESTION_DOWN, 'y', 10)
            .build()
            .1;

        assert_eq_ignoring_ws!(
            kerns,
            r#"
            # kern: DFLT/dflt, latn/dflt
            # 1 PairPos rules
            # lookupflag LookupFlag(8)
            questiondown 10 y
            "#
        );
    }

    const AACUTE: char = '\u{C1}';
    const REH_AR: char = '\u{631}';
    const ZAIN_AR: char = '\u{632}';
    const LAM_AR: char = '\u{644}';

    //https://github.com/googlefonts/ufo2ft/blob/d82816873ed40a801515/tests/featureWriters/kernFeatureWriter_test.py#L765
    #[test]
    fn kern_ltr_and_rtl() {
        let (_kerns, normalized) = KernInput::new(&[
            '4', '7', 'A', 'V', AACUTE, ALEF_AR, REH_AR, ZAIN_AR, LAM_AR, FOUR_AR, SEVEN_AR,
        ])
        .with_unmapped_glyphs(["alef-ar.isol", "lam-ar.init", "reh-ar.fina"])
        .with_user_fea(
            "
            languagesystem DFLT dflt;
            languagesystem latn dflt;
            languagesystem latn TRK;
            languagesystem arab dflt;
            languagesystem arab URD;

            feature init {
                script arab;
                sub lam-ar by lam-ar.init;
                language URD;
            } init;

            feature fina {
                script arab;
                sub reh-ar by reh-ar.fina;
                language URD;
            } fina;

            feature isol {
                script arab;
                sub alef-ar by alef-ar.isol;
            } isol;
                ",
        )
        .with_rule(['A', AACUTE], 'V', -40)
        .with_rule('7', '4', -25)
        .with_rule("reh-ar.fina", "lam-ar.init", -80)
        .with_rule(
            ["reh-ar", "zain-ar", "reh-ar.fina"],
            ["alef-ar", "alef-ar.isol"],
            -100,
        )
        .with_rule(FOUR_AR, SEVEN_AR, -30)
        .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt, latn/dflt, latn/TRK
            # 3 PairPos rules
            # lookupflag LookupFlag(8)
            seven -25 four
            A -40 V
            Aacute -40 V

            # kern: arab/dflt, arab/URD
            # 6 PairPos rules
            # lookupflag LookupFlag(8)
            seven -25 four
            reh-ar <-100 0 -100 0> [alef-ar, alef-ar.isol]
            zain-ar <-100 0 -100 0> [alef-ar, alef-ar.isol]
            four-ar -30 seven-ar
            reh-ar.fina <-100 0 -100 0> [alef-ar, alef-ar.isol]
            reh-ar.fina <-80 0 -80 0> lam-ar.init
            "#
        );
    }

    const FATHA_AR: char = '\u{064E}';

    //https://github.com/googlefonts/ufo2ft/blob/d82816873ed40a801515/tests/featureWriters/kernFeatureWriter_test.py#L869
    #[test]
    fn kern_ltr_and_rtl_with_marks() {
        let (_kerns, normalized) = KernInput::new(&[
            '4', '7', 'A', 'V', AACUTE, ACUTE_COMB, ALEF_AR, REH_AR, ZAIN_AR, LAM_AR, FOUR_AR,
            SEVEN_AR, FATHA_AR,
        ])
        .with_unmapped_glyphs(["alef-ar.isol", "lam-ar.init", "reh-ar.fina"])
        .with_user_fea(
            "
            languagesystem DFLT dflt;
            languagesystem latn dflt;
            languagesystem latn TRK;
            languagesystem arab dflt;
            languagesystem arab URD;

            feature init {
                script arab;
                sub lam-ar by lam-ar.init;
                language URD;
            } init;

            feature fina {
                script arab;
                sub reh-ar by reh-ar.fina;
                language URD;
            } fina;

            feature isol {
                script arab;
                sub alef-ar by alef-ar.isol;
            } isol;

            @Bases = [A V Aacute alef-ar reh-ar zain-ar lam-ar
                      alef-ar.isol lam-ar.init reh-ar.fina];
            @Marks = [acutecomb fatha-ar];
            table GDEF {
                GlyphClassDef @Bases, [], @Marks, ;
            } GDEF;
                ",
        )
        .with_nonspacing_glyphs(&[ACUTE_COMB, FATHA_AR])
        .with_rule(['A', AACUTE], 'V', -40)
        .with_rule('7', '4', -25)
        .with_rule("reh-ar.fina", "lam-ar.init", -80)
        .with_rule(
            ["reh-ar", "zain-ar", "reh-ar.fina"],
            ["alef-ar", "alef-ar.isol"],
            -100,
        )
        .with_rule(FOUR_AR, SEVEN_AR, -30)
        .with_rule('V', ACUTE_COMB, 70)
        .with_rule("reh-ar", "fatha-ar", 80)
        .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt, latn/dflt, latn/TRK
            # 4 PairPos rules
            # lookupflag LookupFlag(8)
            seven -25 four
            A -40 V
            # lookupflag LookupFlag(0)
            V 70 acutecomb
            # lookupflag LookupFlag(8)
            Aacute -40 V

            # kern: arab/dflt, arab/URD
            # 7 PairPos rules
            # lookupflag LookupFlag(8)
            seven -25 four
            reh-ar <-100 0 -100 0> [alef-ar, alef-ar.isol]
            # lookupflag LookupFlag(0)
            reh-ar <80 0 80 0> fatha-ar
            # lookupflag LookupFlag(8)
            zain-ar <-100 0 -100 0> [alef-ar, alef-ar.isol]
            four-ar -30 seven-ar
            reh-ar.fina <-100 0 -100 0> [alef-ar, alef-ar.isol]
            reh-ar.fina <-80 0 -80 0> lam-ar.init
            "#
        );
    }

    const AAMATRA_KANNADA: char = '\u{0CBE}';
    const AILENGTH_KANNADA: char = '\u{0CD6}';

    #[test]
    fn dist_ltr() {
        let (_kerns, normalized) = KernInput::new(&[AAMATRA_KANNADA, AILENGTH_KANNADA])
            .with_user_fea(
                "
            languagesystem DFLT dflt;
            languagesystem latn dflt;
            languagesystem knda dflt;
            languagesystem knd2 dflt;
                ",
            )
            .with_rule([AAMATRA_KANNADA], [AILENGTH_KANNADA], 34)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # dist: knd2/dflt, knda/dflt
            # 1 PairPos rules
            # lookupflag LookupFlag(8)
            aaMatra_kannada 34 ailength_kannada
            "#
        );
    }

    const U10A1E: char = '\u{10A1E}';
    const U10A06: char = '\u{10A06}';
    #[test]
    fn dist_rtl() {
        let (_kerns, normalized) = KernInput::new(&[U10A06, U10A1E])
            .with_user_fea(
                "
            languagesystem DFLT dflt;
            languagesystem arab dflt;
            languagesystem khar dflt;
                ",
            )
            .with_rule(U10A1E, U10A06, 117)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # dist: khar/dflt
            # 1 PairPos rules
            # lookupflag LookupFlag(8)
            u10A1E <117 0 117 0> u10A06
            "#
        );
    }

    #[test]
    fn dist_ltr_and_rtl() {
        let (_kerns, normalized) =
            KernInput::new(&[AAMATRA_KANNADA, AILENGTH_KANNADA, U10A06, U10A1E])
                .with_user_fea(
                    "
            languagesystem DFLT dflt;
            languagesystem knda dflt;
            languagesystem knd2 dflt;
            languagesystem khar dflt;
                ",
                )
                .with_rule([AAMATRA_KANNADA], [AILENGTH_KANNADA], 34)
                .with_rule(U10A1E, U10A06, 117)
                .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # dist: khar/dflt
            # 1 PairPos rules
            # lookupflag LookupFlag(8)
            u10A1E <117 0 117 0> u10A06

            # dist: knd2/dflt, knda/dflt
            # 1 PairPos rules
            # lookupflag LookupFlag(8)
            aaMatra_kannada 34 ailength_kannada
            "#
        );
    }

    fn mark_filter_set_count(comp: &Compilation) -> usize {
        comp.gdef
            .as_ref()
            .and_then(|gdef| gdef.mark_glyph_sets_def.as_ref())
            .map(|sets| sets.coverages.len())
            .unwrap_or_default()
    }

    const TONOS: char = '\u{0384}';

    #[test]
    fn no_mark_filter_set_when_kern_is_declared_in_fea() {
        let input = || {
            KernInput::new(&['A', 'B', TONOS])
                // a mark with an advance: makes the lookups use a filtering
                // set instead of IgnoreMarks
                .with_opentype_category_marks(&[TONOS])
                .with_rule('A', 'B', -30)
        };

        let (kerns, comp, _) = input()
            .with_user_fea("languagesystem DFLT dflt; feature kern { pos A B -40; } kern;")
            .compile();

        assert!(kerns.features.is_empty());
        assert!(kerns.lookups.is_empty());
        assert_eq!(mark_filter_set_count(&comp), 0);

        // control: with no 'kern' block in the FEA we do generate the lookups,
        // and they do want a filtering set
        let (kerns, comp, _) = input().compile();
        assert_eq!(kerns.lookups.len(), 1);
        assert_eq!(
            flags_and_rule_count(&kerns.lookups[0]).0,
            LookupFlag::USE_MARK_FILTERING_SET
        );
        assert_eq!(mark_filter_set_count(&comp), 1);
    }

    #[test]
    fn prune_lookups_that_no_feature_uses() {
        let (kerns, _, _) = KernInput::new(&[AAMATRA_KANNADA, AILENGTH_KANNADA, 'A', 'B'])
            .with_user_fea(
                "
            languagesystem DFLT dflt;
            languagesystem latn dflt;
            languagesystem knda dflt;
            languagesystem knd2 dflt;
            feature kern { pos A B -40; } kern;
                ",
            )
            .with_rule([AAMATRA_KANNADA], [AILENGTH_KANNADA], 34)
            .with_rule('A', 'B', -30)
            .compile();

        // only 'dist' is generated, so the latin lookup belongs to nothing
        assert_eq!(
            kerns.features.keys().cloned().collect::<Vec<_>>(),
            [
                FeatureKey::new(DIST, DFLT_LANG, Tag::new(b"knd2")),
                FeatureKey::new(DIST, DFLT_LANG, Tag::new(b"knda")),
            ]
        );
        assert_eq!(kerns.lookups.len(), 1);
        assert!(
            kerns
                .features
                .values()
                .flatten()
                .all(|idx| *idx < kerns.lookups.len())
        );
    }

    #[test]
    fn prefer_user_fea() {
        let (_kerns, normalized) = KernInput::new(&['a', 'b', 'c', 'd'])
            .with_user_fea(
                r#"
                feature kern {
                    lookupflag IgnoreMarks;
                    pos a b 20;
                    pos a c 22;
                } kern;
                "#,
            )
            .with_rule('c', 'd', -5)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt
            # 2 PairPos rules
            # lookupflag LookupFlag(8)
            a 20 b
            a 22 c
            "#
        );
    }

    // https://unifiedfontobject.org/versions/ufo3/kerning.plist/#kerning-value-lookup-algorithm
    #[test]
    fn lookup_kerning_value_cascade() {
        let g1 = GlyphName::new("a");
        let g2 = GlyphName::new("b");
        let side1 = ir::KernGroup::Side1("aa".into());
        let side2 = ir::KernGroup::Side2("bb".into());
        let side1_glyphs = HashMap::from([(&g1, &side1)]);
        let side2_glyphs = HashMap::from([(&g2, &side2)]);

        let glyph_glyph: ir::KernPair = (g1.clone().into(), g2.clone().into());
        let glyph_group: ir::KernPair = (g1.clone().into(), side2.clone().into());
        let group_glyph: ir::KernPair = (side1.clone().into(), g2.clone().into());
        let group_group: ir::KernPair = (side1.clone().into(), side2.clone().into());

        // all the candidate pairs for (a, b), most specific first
        let mut kerning = BTreeMap::from([
            (glyph_glyph.clone(), OrderedFloat(1.0)),
            (glyph_group.clone(), OrderedFloat(2.0)),
            (group_glyph.clone(), OrderedFloat(3.0)),
            (group_group.clone(), OrderedFloat(4.0)),
        ]);

        let lookup = |kerning: &BTreeMap<_, _>| {
            lookup_kerning_value(&glyph_glyph, kerning, &side1_glyphs, &side2_glyphs).0
        };

        // each candidate wins once the more specific ones are removed
        assert_eq!(lookup(&kerning), 1.0); // the exact pair itself
        kerning.remove(&glyph_glyph);
        assert_eq!(lookup(&kerning), 2.0); // (glyph, group)
        kerning.remove(&glyph_group);
        assert_eq!(lookup(&kerning), 3.0); // (group, glyph)
        kerning.remove(&group_glyph);
        assert_eq!(lookup(&kerning), 4.0); // (group, group)
        kerning.remove(&group_group);
        assert_eq!(lookup(&kerning), 0.0); // fallback
    }

    #[test]
    // https://github.com/googlefonts/fontc/issues/1121
    fn default_language_systems() {
        let fea = "\
            languagesystem DFLT dflt;
            languagesystem DFLT MAH;";
        let (ast, errs) = fea_rs::parse::parse_string(fea);
        assert!(errs.is_empty());
        // make one dummy lookup
        let script = UnicodeShortName::try_from_str("Latn").unwrap();
        let lookups = BTreeMap::from([(script, vec![1])]);
        let features = assign_lookups_to_scripts(lookups, &ast, KERN);
        let dflt_mah = FeatureKey::new(KERN, Tag::new(b"MAH "), DFLT_SCRIPT);
        // ensure that the feature was registered for the DFLT/Mah language system
        assert!(features.contains_key(&dflt_mah));
    }

    //https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L1531
    #[test]
    fn kern_split_and_drop() {
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();
        const ALPHA: char = 'α';
        const A_ORYA: char = '\u{B05}';

        const FOO: [char; 3] = ['a', ALPHA, A_ORYA];
        const BAR: [char; 3] = [A_CY, ALEF_AR, '.'];

        let builder = KernInput::new(&['a', ALPHA, A_ORYA, A_CY, ALEF_AR, '.'])
            .with_rule(FOO, BAR, 20)
            .with_rule(BAR, FOO, 20);

        let (_, normalized) = builder.build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # dist: ory2/dflt, orya/dflt
            # 5 PairPos rules
            # lookupflag LookupFlag(8)
            a 20 [a-cy,period]
            alpha 20 [a-cy,period]
            a-orya 20 [a-cy, period]
            a-cy 20 [a,alpha,a-orya]
            period 20 [a, alpha,a-orya]

            # kern: DFLT/dflt, cyrl/dflt, grek/dflt, latn/dflt
            # 5 PairPos rules
            # lookupflag LookupFlag(8)
            a 20 [a-cy,period]
            alpha 20 [a-cy, period]
            a-orya 20 [a-cy, period]
            a-cy 20 [a, alpha, a-orya]
            period 20 [a, alpha, a-orya]
            "#
        );
    }

    const GBA_NKO: char = '\u{07DC}';
    /// Test that mixed script pairs don't go anywhere.
    // https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L1609
    #[test]
    fn kern_split_and_drop_mixed() {
        let (_kerns, normalized) = KernInput::new(&['V', 'W', GBA_NKO])
            .with_rule(['V', 'W'], [GBA_NKO, 'W'], -20)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt, latn/dflt
            # 2 PairPos rules
            # lookupflag LookupFlag(8)
            V -20 W
            W -20 W
            "#
        );
    }

    /// Test that that everyone gets common-script glyphs, but they get it per-script
    ///
    // https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L1645
    #[test]
    fn kern_split_and_mix_common() {
        let (_kerns, normalized) = KernInput::new(&['V', 'W', GBA_NKO, '.'])
            .with_rule(['V', GBA_NKO, 'W'], '.', -20)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # dist: nko/dflt
            # 1 PairPos rules
            # lookupflag LookupFlag(8)
            gba-nko <-20 0 -20 0> period

            # kern: DFLT/dflt, latn/dflt
            # 2 PairPos rules
            # lookupflag LookupFlag(8)
            V -20 period
            W -20 period
            "#
        );
    }

    /// Test that if both sides are common, the output is common
    //https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L1679
    #[test]
    fn kern_keep_common() {
        let (_kerns, normalized) = KernInput::new(&['.']).with_rule('.', '.', -20).build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt
            # 1 PairPos rules
            # lookupflag LookupFlag(8)
            period -20 period
            "#
        );
    }

    // https://github.com/googlefonts/ufo2ft/blob/b4890b5bb5bf88ebf5256b442031eae83a6d6dd1/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L260-L265
    #[test]
    fn kern_rule_substitute_gets_script_of_its_source() {
        let (_kerns, normalized) = KernInput::new(&['V', A_CY, '.'])
            .with_unmapped_glyphs(["a-cy.alt"])
            .with_rule_substitutions(&[("a-cy", "a-cy.alt")])
            .with_rule('.', "a-cy.alt", -20)
            .with_rule('V', '.', -10)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt
            # 2 PairPos rules
            # lookupflag LookupFlag(8)
            V -10 period
            period -20 a-cy.alt

            # kern: cyrl/dflt
            # 1 PairPos rules
            # lookupflag LookupFlag(8)
            period -20 a-cy.alt

            # kern: latn/dflt
            # 1 PairPos rules
            # lookupflag LookupFlag(8)
            V -10 period
            "#
        );
    }

    const COMMA_AR: char = '\u{060C}';
    const ONE_AR: char = '\u{661}';

    /// Test that glyphs with more than one script get associated with all of
    /// the relevant scripts in the pair
    //https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L1696
    #[test]
    fn kern_multi_script() {
        let (_kerns, normalized) = KernInput::new(&[GBA_NKO, COMMA_AR, LAM_AR])
            .with_rule([LAM_AR, GBA_NKO], COMMA_AR, -20)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # dist: nko/dflt
            # 2 PairPos rules
            # lookupflag LookupFlag(8)
            gba-nko <-20 0 -20 0> comma-ar
            lam-ar <-20 0 -20 0> comma-ar

            # kern: DFLT/dflt, arab/dflt
            # 2 PairPos rules
            # lookupflag LookupFlag(8)
            gba-nko <-20 0 -20 0> comma-ar
            lam-ar <-20 0 -20 0> comma-ar
            "#
        );
    }

    /// Test that BiDi types for pairs are respected
    //https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L1730
    #[test]
    fn kern_mixed_bidis() {
        let (_kerns, normalized) = KernInput::new(&['a', ',', ALEF_AR, COMMA_AR, ONE_AR])
            // Undetermined: LTR
            .with_rule(',', ',', -1)
            // LTR
            .with_rule('a', 'a', 1)
            .with_rule('a', ',', 2)
            .with_rule(',', 'a', 3)
            // RTL
            .with_rule(ALEF_AR, ALEF_AR, 4)
            .with_rule(ALEF_AR, COMMA_AR, 5)
            .with_rule(COMMA_AR, ALEF_AR, 6)
            // Mixed: should be dropped
            .with_rule(ALEF_AR, ONE_AR, 7)
            .with_rule(ONE_AR, ALEF_AR, 8)
            // LTR despite being an RTL script
            .with_rule(ONE_AR, ONE_AR, 9)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt, latn/dflt
            # 4 PairPos rules
            # lookupflag LookupFlag(8)
            a 1 a
            a 2 comma
            comma 3 a
            comma -1 comma

            # kern: arab/dflt
            # 5 PairPos rules
            # lookupflag LookupFlag(8)
            comma -1 comma
            alef-ar <4 0 4 0> alef-ar
            alef-ar <5 0 5 0> comma-ar
            comma-ar <6 0 6 0> alef-ar
            one-ar 9 one-ar
            "#
        );
    }

    // based on the helper at,
    //https://github.com/googlefonts/ufo2ft/blob/01d3faee6b/tests/featureWriters/kernFeatureWriter_test.py#L1828
    fn unicode_script(cp: u32) -> UnicodeShortName {
        use super::super::properties;
        let s = icu_properties::script::ScriptWithExtensions::new().get_script_val32(cp);
        let name = fontdrasil::unicode18::script_short_name(s).unwrap();
        if name == properties::HIRA || name == properties::KANA {
            properties::HRKT
        } else {
            name
        }
    }

    /// Test that a sampling of glyphs with a common or inherited script, but a
    /// disjoint set of explicit script extensions end up in the correct lookups
    //https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L1840
    #[test]
    fn kern_zyyy_zinh() {
        use super::super::properties;
        // Find glyphs where script is not in script_extensions
        let mut glyphs = Vec::new();
        for i in (0..0x110000).step_by(0x10) {
            if let Some(c) = char::from_u32(i) {
                let script = unicode_script(i);
                let script_extensions =
                    super::super::properties::unicode_script_extensions(i).collect::<HashSet<_>>();

                // Check if script is Common or Inherited and not in extensions
                if (script == properties::COMMON_SCRIPT || script == properties::INHERITED_SCRIPT)
                    && !script_extensions.contains(&script)
                {
                    glyphs.push(c);
                }
            }
        }

        // Build the test with all the found glyphs
        let mut input = KernInput::new(&glyphs);
        for (idx, glyph) in glyphs.iter().enumerate() {
            input = input.with_rule(*glyph, *glyph, idx as i16);
        }

        let (_kerns, normalized) = input.build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # dist: dev2/dflt, deva/dflt
            # 17 PairPos rules
            # lookupflag LookupFlag(8)
            uni0310 1 uni0310
            uni0330 2 uni0330
            uni0640 3 uni0640
            uni0650 4 uni0650
            uni0670 5 uni0670
            uni1CD0 6 uni1CD0
            uni1CE0 7 uni1CE0
            uni1CF0 8 uni1CF0
            uni20F0 10 uni20F0
            uni2E30 11 uni2E30
            uniA830 33 uniA830
            uni10100 35 uni10100
            uni10110 36 uni10110
            uni10120 37 uni10120
            uni10130 38 uni10130
            uni102E0 39 uni102E0
            uni102F0 40 uni102F0

            # dist: dupl/dflt
            # 13 PairPos rules
            # lookupflag LookupFlag(8)
            uni0310 1 uni0310
            uni0330 2 uni0330
            uni0640 3 uni0640
            uni0650 4 uni0650
            uni0670 5 uni0670
            uni2E30 11 uni2E30
            uni10100 35 uni10100
            uni10110 36 uni10110
            uni10120 37 uni10120
            uni10130 38 uni10130
            uni102E0 39 uni102E0
            uni102F0 40 uni102F0
            uni1BCA0 41 uni1BCA0

            # kern: DFLT/dflt
            # 39 PairPos rules
            # lookupflag LookupFlag(8)
            gravecomb  gravecomb
            uni0310 1 uni0310
            uni0330 2 uni0330
            uni0640 3 uni0640
            uni0650 4 uni0650
            uni0670 5 uni0670
            uni1DC0 9 uni1DC0
            uni2E30 11 uni2E30
            uni2FF0 12 uni2FF0
            uni3010 13 uni3010
            uni3030 14 uni3030
            uni30A0 15 uni30A0
            uni3190 16 uni3190
            uni31C0 17 uni31C0
            uni31D0 18 uni31D0
            uni31E0 19 uni31E0
            uni3220 20 uni3220
            uni3230 21 uni3230
            uni3240 22 uni3240
            uni3280 23 uni3280
            uni3290 24 uni3290
            uni32A0 25 uni32A0
            uni32B0 26 uni32B0
            uni32C0 27 uni32C0
            uni3360 28 uni3360
            uni3370 29 uni3370
            uni33E0 30 uni33E0
            uni33F0 31 uni33F0
            uniA700 32 uniA700
            uniFF70 34 uniFF70
            uni10100 35 uni10100
            uni10110 36 uni10110
            uni10120 37 uni10120
            uni10130 38 uni10130
            uni102E0 39 uni102E0
            uni102F0 40 uni102F0
            uni1D360 42 uni1D360
            uni1D370 43 uni1D370
            uni1F250 44 uni1F250

            # kern: grek/dflt
            # 14 PairPos rules
            # lookupflag LookupFlag(8)
            gravecomb  gravecomb
            uni0310 1 uni0310
            uni0330 2 uni0330
            uni0640 3 uni0640
            uni0650 4 uni0650
            uni0670 5 uni0670
            uni1DC0 9 uni1DC0
            uni2E30 11 uni2E30
            uni10100 35 uni10100
            uni10110 36 uni10110
            uni10120 37 uni10120
            uni10130 38 uni10130
            uni102E0 39 uni102E0
            uni102F0 40 uni102F0

            # kern: hani/dflt, kana/dflt
            # 37 PairPos rules
            # lookupflag LookupFlag(8)
            uni0310 1 uni0310
            uni0330 2 uni0330
            uni0640 3 uni0640
            uni0650 4 uni0650
            uni0670 5 uni0670
            uni2E30 11 uni2E30
            uni2FF0 12 uni2FF0
            uni3010 13 uni3010
            uni3030 14 uni3030
            uni30A0 15 uni30A0
            uni3190 16 uni3190
            uni31C0 17 uni31C0
            uni31D0 18 uni31D0
            uni31E0 19 uni31E0
            uni3220 20 uni3220
            uni3230 21 uni3230
            uni3240 22 uni3240
            uni3280 23 uni3280
            uni3290 24 uni3290
            uni32A0 25 uni32A0
            uni32B0 26 uni32B0
            uni32C0 27 uni32C0
            uni3360 28 uni3360
            uni3370 29 uni3370
            uni33E0 30 uni33E0
            uni33F0 31 uni33F0
            uniA700 32 uniA700
            uniFF70 34 uniFF70
            uni10100 35 uni10100
            uni10110 36 uni10110
            uni10120 37 uni10120
            uni10130 38 uni10130
            uni102E0 39 uni102E0
            uni102F0 40 uni102F0
            uni1D360 42 uni1D360
            uni1D370 43 uni1D370
            uni1F250 44 uni1F250
            "#
        );
    }

    const A_HIRA: char = '\u{3042}';
    const A_KANA: char = '\u{30A2}';

    /// Test that Hiragana and Katakana land in the same lookup and can be
    /// kerned against each other and common glyphs are kerned just once
    //https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L1969
    #[test]
    fn kern_hira_kana_hrkt() {
        let (_kerns, normalized) = KernInput::new(&[A_HIRA, A_KANA, '.'])
            .with_rule(A_HIRA, A_HIRA, 1)
            .with_rule(A_HIRA, A_KANA, 2)
            .with_rule(A_KANA, A_HIRA, 3)
            .with_rule(A_KANA, A_KANA, 4)
            .with_rule('.', '.', 5)
            .with_rule(A_HIRA, '.', 6)
            .with_rule('.', A_HIRA, 7)
            .with_rule(A_KANA, '.', 8)
            .with_rule('.', A_KANA, 9)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt, kana/dflt
            # 9 PairPos rules
            # lookupflag LookupFlag(8)
            a-hira 1 a-hira
            a-hira 2 a-kana
            a-hira 6 period
            a-kana 3 a-hira
            a-kana 4 a-kana
            a-kana 8 period
            period 7 a-hira
            period 9 a-kana
            period 5 period
            "#
        );
    }

    const AA_TAMIL: char = '\u{0B86}';
    const VA_TAMIL: char = '\u{0BB5}';
    const AULENGTHMARK_TAMIL: char = '\u{0BD7}';

    /// Check that kerning of bases against marks is correctly split into
    /// base-only and mixed-mark-and-base lookups, to preserve the semantics of
    /// kerning exceptions (pairs modifying the effect of other pairs)
    //https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L2129
    #[test]
    fn mark_base_kerning() {
        const E_TAMIL_GROUP: [char; 2] = [AULENGTHMARK_TAMIL, VA_TAMIL];
        let (_kerns, normalized) = KernInput::new(&[AA_TAMIL, VA_TAMIL, AULENGTHMARK_TAMIL])
            .with_opentype_category_marks(&[AULENGTHMARK_TAMIL])
            .with_nonspacing_glyphs(&[AULENGTHMARK_TAMIL])
            .with_rule(AA_TAMIL, VA_TAMIL, -20)
            .with_rule(AA_TAMIL, E_TAMIL_GROUP, -35)
            .with_rule(VA_TAMIL, AA_TAMIL, -20)
            .with_rule(E_TAMIL_GROUP, AA_TAMIL, -35)
            .with_rule(AULENGTHMARK_TAMIL, AULENGTHMARK_TAMIL, -200)
            .with_rule(E_TAMIL_GROUP, E_TAMIL_GROUP, -100)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # dist: taml/dflt, tml2/dflt
            # 8 PairPos rules
            # lookupflag LookupFlag(8)
            aa-tamil -20 va-tamil
            # lookupflag LookupFlag(0)
            aa-tamil -35 aulengthmark-tamil
            # lookupflag LookupFlag(8)
            va-tamil -20 aa-tamil
            va-tamil -100 va-tamil
            # lookupflag LookupFlag(0)
            va-tamil -100 aulengthmark-tamil
            aulengthmark-tamil -35 aa-tamil
            aulengthmark-tamil -100 va-tamil
            aulengthmark-tamil -200 aulengthmark-tamil
            "#
        );
    }

    /// Check that languages defined for the special DFLT script are registered as well
    //https://github.com/googlefonts/ufo2ft/blob/01d3faee/tests/featureWriters/kernFeatureWriter_test.py#L2237
    #[test]
    fn test_dflt_language() {
        let (_kerns, normalized) = KernInput::new(&['a', ','])
            .with_user_fea(
                "
                languagesystem DFLT dflt;
                languagesystem DFLT ZND;
                languagesystem latn dflt;
                languagesystem latn ANG;
                ",
            )
            .with_rule('a', 'a', 1)
            .with_rule(',', ',', 2)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt, DFLT/ZND , latn/dflt, latn/ANG
            # 2 PairPos rules
            # lookupflag LookupFlag(8)
            a 1 a
            comma 2 comma
            "#
        );
    }

    #[test]
    fn an_especially_inscrutable_test() {
        // this is reduced from a real issue encountered in AndadaPro.
        // hitting this requires us to end up with pairs assigned to both the
        // Common ('Zyyy') and the 'unknown' category Zzzz; both of these
        // categories are mapped to the DFLT opentype tag. The bug was that
        // the lookups from one of these categories would end up overwriting
        // the lookups from the other category. Now we make sure that the lookups
        // are combined.
        let (_, normalized) = KernInput::new(&[ACUTE_COMB, IJ_ACUTE, 'c'])
            .with_unmapped_glyphs(["W.i", "ijdotless"])
            .with_nonspacing_glyphs(&[ACUTE_COMB])
            .with_opentype_category_marks(&[ACUTE_COMB])
            .with_rule(["W.i"], [ACUTE_COMB], -30)
            .with_rule(["W.i"], ["W.i"], -40)
            .with_rule(["W.i"], ["ijacute", "ijdotless"], -40)
            .build();

        assert_eq_ignoring_ws!(
            normalized,
            r#"
            # kern: DFLT/dflt
            # 2 PairPos rules
            # lookupflag LookupFlag(0)
            W.i -30 acutecomb
            # lookupflag LookupFlag(8)
            W.i -40 [ijacute,W.i,ijdotless]

            # kern: latn/dflt
            # 2 PairPos rules
            # lookupflag LookupFlag(0)
            W.i -30 acutecomb
            # lookupflag LookupFlag(8)
            W.i -40 [W.i,ijdotless]
            "#
        );
    }
}

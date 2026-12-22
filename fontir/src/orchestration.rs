//! Helps coordinate the graph execution for IR

use std::{collections::HashMap, fmt::Debug, hash::Hash, sync::Arc};

use crate::{error::Error, ir};
use bitflags::bitflags;
use fontdrasil::{
    coords::NormalizedLocation,
    orchestration::{Access, AccessControlList, Identifier, IdentifierDiscriminant, Work},
    types::GlyphName,
};
use parking_lot::RwLock;

bitflags! {
    #[derive(Clone, Copy, Debug)]
    pub struct Flags: u32 {
        // If set, a glyph with contours and components will be converted to a simple (contour) glyph
        const PREFER_SIMPLE_GLYPHS = 0b00000100;
        // If set, a composite that references another composite will replace that composite with the
        // glyph(s) it references until only simple (contour) glyphs are referenced
        const FLATTEN_COMPONENTS = 0b00001000;
        const DECOMPOSE_TRANSFORMED_COMPONENTS = 0b00010000;
        // If set, the direction of contours will NOT be reversed
        const KEEP_DIRECTION = 0b01000000;
        // If set, production names are read & used
        const PRODUCTION_NAMES = 0b10000000;
        // If set, all the composite glyphs will be decomposed to simple glyphs
        const DECOMPOSE_COMPONENTS = 0b100000000;
        // If set, open corners will be erased (Glyphs-native feature)
        const ERASE_OPEN_CORNERS = 0b1000000000;
        // If set, anchors will be propagated from components to composites
        const PROPAGATE_ANCHORS = 0b10000000000;
        // If set, variable composites are emitted as a VARC table, otherwise
        // they are decomposed into contours.
        const EMIT_VARC_TABLE = 0b100000000000;
    }
}

impl Default for Flags {
    fn default() -> Self {
        Flags::PREFER_SIMPLE_GLYPHS | Flags::PRODUCTION_NAMES
    }
}

/// Clones are cheap and reference the same wrapped item courtesy of Arc
///
/// Courtesy of Arc this is Clone even if T isn't
#[derive(Default)]
pub struct ContextItem<I, T>
where
    I: Identifier,
{
    id: I,
    acl: Arc<AccessControlList<I>>,
    value: Arc<RwLock<Option<Arc<T>>>>,
}

impl<I, T> ContextItem<I, T>
where
    I: Identifier,
{
    pub fn new(id: I, acl: Arc<AccessControlList<I>>) -> Self {
        ContextItem {
            id,
            acl,
            value: Default::default(),
        }
    }

    pub fn clone_with_acl(&self, acl: Arc<AccessControlList<I>>) -> Self {
        ContextItem {
            id: self.id.clone(),
            acl,
            value: self.value.clone(),
        }
    }

    /// Read item that you are sure must exist. Panic if not.
    ///
    /// Intended for use in [Work] to access items present in
    /// [Work::read_access]. If these are missing something is horribly
    /// wrong and we should kerplode.
    #[deprecated(note = "use `ContextItem::try_get` instead")]
    pub fn get(&self) -> Arc<T> {
        self.try_get()
            .unwrap_or_else(|| panic!("{:?} is not available", self.id))
    }

    /// Read an item that might not exist
    pub fn try_get(&self) -> Option<Arc<T>> {
        self.acl.assert_read_access(&self.id);
        self.value.read().as_ref().cloned()
    }
}

impl<I, T> ContextItem<I, T>
where
    I: Identifier,
    T: PartialEq,
{
    /// Update the value if it has changed.
    ///
    /// Change logging and dependent task execution will only fire if the value changed.
    pub fn set(&self, value: T) {
        self.acl.assert_write_access(&self.id);

        // nop?
        if self
            .value
            .read()
            .as_ref()
            .map(|arc| **arc == value)
            .unwrap_or(false)
        {
            return;
        }

        *self.value.write() = Some(Arc::from(value));
    }
}

/// Clones are cheap and reference the same wrapped item courtesy of Arc
///
/// Courtesy of Arc this is Clone even if T isn't
#[derive(Default)]
pub struct ContextMap<I, T>
where
    I: Identifier,
    T: IdAware<I>,
{
    acl: Arc<AccessControlList<I>>,
    value: Arc<RwLock<HashMap<I, Arc<T>>>>,
}

impl<I, T> ContextMap<I, T>
where
    I: Identifier,
    T: IdAware<I>,
{
    pub fn new(acl: Arc<AccessControlList<I>>) -> Self {
        ContextMap {
            acl,
            value: Default::default(),
        }
    }

    pub fn clone_with_acl(&self, acl: Arc<AccessControlList<I>>) -> Self {
        ContextMap {
            acl,
            value: self.value.clone(),
        }
    }

    /// Read an item that might not exist
    pub fn try_get(&self, id: &I) -> Option<Arc<T>> {
        self.acl.assert_read_access(id);
        self.value.read().get(id).cloned()
    }

    /// A copy of all the entries in the map. Values are arc'd so they are cheap, though not free, copies.
    pub fn all(&self) -> Vec<(I, Arc<T>)> {
        self.value
            .read()
            .iter()
            .map(|(id, v)| {
                self.acl.assert_read_access(id);
                (id.clone(), v.clone())
            })
            .collect()
    }

    /// Read item that you are sure must exist. Panic if not.
    ///
    /// Intended for use in [Work] to access items present in
    /// [Work::read_access]. If these are missing something is horribly
    /// wrong and we should kerplode.
    #[deprecated(note = "use `ContextMap::try_get` instead")]
    pub fn get(&self, id: &I) -> Arc<T> {
        self.try_get(id)
            .unwrap_or_else(|| panic!("{id:?} is not available"))
    }

    pub fn set_unconditionally(&self, value: T) {
        let key = value.id();
        self.acl.assert_write_access(&key);
        self.value.write().insert(key, Arc::from(value));
    }
}

impl<I, T> ContextMap<I, T>
where
    I: Identifier,
    T: IdAware<I> + PartialEq,
{
    pub fn set(&self, value: T) {
        let key = value.id();
        self.acl.assert_write_access(&key);

        // nop?
        if self
            .value
            .read()
            .get(&key)
            .map(|arc| **arc == value)
            .unwrap_or(false)
        {
            return;
        }

        self.set_unconditionally(value);
    }
}

pub trait IdAware<I> {
    fn id(&self) -> I;
}

// Unique identifier of work. If there are no fields work is unique.
// Meant to be small and cheap to copy around.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum WorkId {
    /// Build the initial static metadata.
    ///
    /// Contains all names, axes, etc. Does NOT contain the final glyph order.
    StaticMetadata,
    /// Build potentially variable font-wide metrics.
    GlobalMetrics,
    Glyph(GlyphName),
    /// Glyph order from source, prior to adjustment
    ///
    /// Typically whatever2ir would populate this and then
    /// it would be used to produce GlyphOrder.
    ///
    /// Most things should use GlyphOrder not this.
    PreliminaryGlyphOrder,
    /// The final glyph order. Most things that need glyph order should rely on this.
    GlyphOrder,
    /// GDEF categories from source, without anchor inspection.
    ///
    /// Can be used by anchor propagation to determine is_mark/is_ligature flags.
    PreliminaryGdefCategories,
    /// The final GDEF categories. Most things that need GDEF categories should rely on this.
    ///
    /// Computed after anchor propagation, entries updated based on anchor presence.
    GdefCategories,
    Features,
    KerningLocations,
    KernInstance(NormalizedLocation),
    Anchor(GlyphName),
    /// CPAL data
    ColorPalettes,
    /// COLR data
    PaintGraph,
}

impl WorkId {
    /// An id representing access to all glyphs
    pub const ALL_GLYPHS: Self = WorkId::Glyph(GlyphName::NOTDEF);
    /// an id representing access to all anchors
    pub const ALL_ANCHORS: Self = WorkId::Anchor(GlyphName::NOTDEF);
}

impl Identifier for WorkId {
    fn discriminant(&self) -> IdentifierDiscriminant {
        match self {
            WorkId::StaticMetadata => "IrStaticMetadata",
            WorkId::GlobalMetrics => "IrGlobalMetrics",
            WorkId::Glyph(..) => "IrGlyph",
            WorkId::PreliminaryGlyphOrder => "IrPreliminaryGlyphOrder",
            WorkId::GlyphOrder => "IrGlyphOrder",
            WorkId::PreliminaryGdefCategories => "IrPreliminaryGdefCategories",
            WorkId::GdefCategories => "IrGdefCategories",
            WorkId::Features => "IrFeatures",
            WorkId::KerningLocations => "IrKerningLocations",
            WorkId::KernInstance(..) => "IrKernInstance",
            WorkId::Anchor(..) => "IrAnchor",
            WorkId::ColorPalettes => "IrPalettes",
            WorkId::PaintGraph => "IrPaints",
        }
    }
}

pub type IrWork = dyn Work<Context, WorkId, Error> + Send;

type FeContextItem<T> = ContextItem<WorkId, T>;
type FeContextMap<T> = ContextMap<WorkId, T>;

/// Read/write access to data for async work.
///
/// Intent is a root orchestrator creates a context and share copies with restricted
/// access with spawned tasks. Copies with access control are created to detect bad
/// execution order / mistakes, not to block actual bad actors.
pub struct Context {
    pub flags: Flags,

    // work results we've completed
    // We create individual caches so we can return typed results from get fns
    pub static_metadata: FeContextItem<ir::StaticMetadata>,
    pub preliminary_glyph_order: FeContextItem<ir::GlyphOrder>,
    pub glyph_order: FeContextItem<ir::GlyphOrder>,
    pub preliminary_gdef_categories: FeContextItem<ir::PreliminaryGdefCategories>,
    pub gdef_categories: FeContextItem<ir::GdefCategories>,
    pub global_metrics: FeContextItem<ir::GlobalMetrics>,
    pub glyphs: FeContextMap<ir::Glyph>,
    pub features: FeContextItem<ir::FeatureSources>,
    pub kerning_locations: FeContextItem<ir::KerningLocations>,
    pub kerning_at: FeContextMap<ir::KerningInstance>,
    pub anchors: FeContextMap<ir::GlyphAnchors>,
    pub colors: FeContextItem<ir::ColorPalettes>,
    pub paint_graph: FeContextItem<ir::ColorGlyphs>,
}

pub fn set_cached<T>(lock: &Arc<RwLock<Option<Arc<T>>>>, value: T) {
    let mut wl = lock.write();
    *wl = Some(Arc::from(value));
}

impl Context {
    fn copy(&self, acl: AccessControlList<WorkId>) -> Context {
        let acl = Arc::from(acl);
        Context {
            flags: self.flags,
            static_metadata: self.static_metadata.clone_with_acl(acl.clone()),
            preliminary_glyph_order: self.preliminary_glyph_order.clone_with_acl(acl.clone()),
            glyph_order: self.glyph_order.clone_with_acl(acl.clone()),
            preliminary_gdef_categories: self
                .preliminary_gdef_categories
                .clone_with_acl(acl.clone()),
            gdef_categories: self.gdef_categories.clone_with_acl(acl.clone()),
            global_metrics: self.global_metrics.clone_with_acl(acl.clone()),
            glyphs: self.glyphs.clone_with_acl(acl.clone()),
            features: self.features.clone_with_acl(acl.clone()),
            kerning_locations: self.kerning_locations.clone_with_acl(acl.clone()),
            kerning_at: self.kerning_at.clone_with_acl(acl.clone()),
            anchors: self.anchors.clone_with_acl(acl.clone()),
            colors: self.colors.clone_with_acl(acl.clone()),
            paint_graph: self.paint_graph.clone_with_acl(acl),
        }
    }

    pub fn new_root(flags: Flags) -> Context {
        let acl = Arc::from(AccessControlList::read_only());
        Context {
            flags,
            static_metadata: ContextItem::new(WorkId::StaticMetadata, acl.clone()),
            preliminary_glyph_order: ContextItem::new(WorkId::PreliminaryGlyphOrder, acl.clone()),
            glyph_order: ContextItem::new(WorkId::GlyphOrder, acl.clone()),
            preliminary_gdef_categories: ContextItem::new(
                WorkId::PreliminaryGdefCategories,
                acl.clone(),
            ),
            gdef_categories: ContextItem::new(WorkId::GdefCategories, acl.clone()),
            global_metrics: ContextItem::new(WorkId::GlobalMetrics, acl.clone()),
            glyphs: ContextMap::new(acl.clone()),
            features: ContextItem::new(WorkId::Features, acl.clone()),
            kerning_locations: ContextItem::new(WorkId::KerningLocations, acl.clone()),
            kerning_at: ContextMap::new(acl.clone()),
            anchors: ContextMap::new(acl.clone()),
            colors: ContextItem::new(WorkId::ColorPalettes, acl.clone()),
            paint_graph: ContextItem::new(WorkId::PaintGraph, acl),
        }
    }

    pub fn copy_for_work(
        &self,
        read_access: Access<WorkId>,
        write_access: Access<WorkId>,
    ) -> Context {
        self.copy(AccessControlList::read_write(read_access, write_access))
    }

    pub fn read_only(&self) -> Context {
        self.copy(AccessControlList::read_only())
    }

    #[deprecated(note = "use `Context::try_get_glyph` instead")]
    pub fn get_glyph(&self, name: impl Into<GlyphName>) -> Arc<ir::Glyph> {
        let id = WorkId::Glyph(name.into());
        #[allow(deprecated)]
        self.glyphs.get(&id)
    }

    pub fn try_get_glyph(&self, name: impl Into<GlyphName>) -> Option<Arc<ir::Glyph>> {
        let id = WorkId::Glyph(name.into());
        self.glyphs.try_get(&id)
    }

    pub fn get_anchor(&self, name: impl Into<GlyphName>) -> Arc<ir::GlyphAnchors> {
        let id = WorkId::Anchor(name.into());
        #[allow(deprecated)]
        self.anchors.get(&id)
    }
}

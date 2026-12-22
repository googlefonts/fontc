use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet, HashMap, HashSet},
    ffi::OsStr,
    path::{Path, PathBuf},
    str::FromStr,
    sync::Arc,
};

use chrono::{DateTime, NaiveDateTime, Utc};
use fea_rs::{
    Kind, ParseTree,
    parse::{FileSystemResolver, SourceResolver, parse_string},
};
use fontdrasil::{
    coords::{DesignCoord, DesignLocation, NormalizedLocation, UserCoord},
    orchestration::{Access, AccessBuilder, Work},
    types::GlyphName,
};
use fontir::{
    error::{BadSource, BadSourceKind, Error},
    ir::{
        AnchorBuilder, ColorPalettes, Condition, ConditionSet, DEFAULT_VENDOR_ID,
        FEATURE_WRITERS_LIB_KEY, FeatureSources, FeatureWriterOptionValue, FeatureWriterSpec,
        FeaturesSource, FilterScope, GlobalMetric, GlobalMetricsBuilder, GlyphOrder, KernGroup,
        KernSide, KerningInstance, KerningLocations, MasterFeaSource, MetaTableValues, NameBuilder,
        NameKey, NamedInstance, Panose, PostscriptNames, PreliminaryGdefCategories, Rule,
        StaticMetadata, Substitution, VariableFeature, reject_duplicate_writers,
        validate_feature_writer,
    },
    orchestration::{Context, Flags, IrWork, WorkId},
    source::Source,
};
use log::{Level, debug, log_enabled, trace, warn};
use norad::{
    DataRequest, FontReader, LayerReader,
    designspace::{self, DesignSpaceDocument},
    fontinfo::StyleMapStyle,
};
use plist::{Dictionary, Value};
use write_fonts::{
    OtRound,
    read::tables::gasp::GaspRangeBehavior,
    tables::{gasp::GaspRange, gdef::GlyphClassDef, head, os2::SelectionFlags},
    types::{NameId, Tag},
};

use crate::color::{
    UFO2FT_COLOR_LAYERS, UFO2FT_COLOR_PALETTES, UFO2FT_COLR_CLIP_BOXES, parse_color_layers,
    parse_color_palettes,
};
use crate::instance::{
    SelectedInstance, apply_instance_info, instance_names, layer_font_info, select_instance,
};
use crate::toir::{
    master_locations, to_design_location, to_instance_design_location, to_ir_axes, to_ir_glyph,
    within_axis_ranges,
};

const UFO_KERN1_PREFIX: &str = "public.kern1.";
const UFO_KERN2_PREFIX: &str = "public.kern2.";
const UFO2FT_FILTERS: &str = "com.github.googlei18n.ufo2ft.filters";
// TODO: Implement colorLayerMapping (requires exploding composites).
// See https://github.com/googlefonts/fontc/issues/1903
#[allow(dead_code)]
const UFO2FT_COLOR_LAYER_MAPPING: &str = "com.github.googlei18n.ufo2ft.colorLayerMapping";

#[derive(Clone, Debug)]
pub struct DesignSpaceIrSource {
    designspace_or_ufo: Arc<PathBuf>,
    designspace: Arc<DesignSpaceDocument>,
    ufos: Ufos,
    glyphs: Arc<HashMap<GlyphName, HashMap<UfoLayer, Vec<DesignLocation>>>>,
    /// The features.fea of each master that has one, default master first
    fea_files: Arc<Vec<(DesignLocation, FeaturesSource)>>,
    /// The instance to build as a static font, if one was selected
    instance: Option<Arc<SelectedInstance>>,
    /// The default source's layer, when the instance sits on another source
    default_ufo_layer: Option<UfoLayer>,
    /// The names of all the instances, before one is selected
    instance_names: Arc<Vec<String>>,
}

/// The UFOs of the designspace, keyed by `source.filename`
type Ufos = Arc<HashMap<String, Ufo>>;

/// Whether `path` names a UFO in ufoLib2's JSON format, as written by
/// `fontmake --ufo-structure=json`.
pub fn is_ufo_json(path: &Path) -> bool {
    path.file_name()
        .and_then(OsStr::to_str)
        .is_some_and(|name| name.to_ascii_lowercase().ends_with(".ufo.json"))
}

#[derive(Debug)]
struct Ufo {
    /// The path the designspace refers to, dir, zip or JSON; used for messages
    path: PathBuf,
    reader: FontReader,
}

impl Ufo {
    /// Open a UFO, indexing only the `layers` the designspace refers to
    /// (`None` being the default layer); others may be malformed, and are
    /// left alone as fontmake does.
    ///
    /// A JSON UFO is loaded whole, so all its layers must be valid.
    fn open(path: PathBuf, layers: &HashSet<Option<&str>>) -> Result<Self, BadSource> {
        let request = DataRequest::all()
            .data(false)
            .images(false)
            .filter_layers(|name, dir| {
                layers.contains(&Some(name))
                    || (dir == Path::new("glyphs") && layers.contains(&None))
            });
        let reader =
            FontReader::open_requested(&path, &request).map_err(|e| BadSource::wrap(&path, e))?;
        Ok(Ufo { path, reader })
    }

    fn load(&self, request: &DataRequest) -> Result<norad::Font, BadSource> {
        self.reader
            .load(request)
            .map_err(|e| BadSource::wrap(&self.path, e))
    }
}

/// A specific layer in a specific UFO.
///
/// Multiple designspace sources can reference the same layer.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct UfoLayer {
    /// `source.filename` in the designspace, the key in [`Ufos`]
    ufo: String,
    layer: String,
}

impl UfoLayer {
    fn new(ufo: &Ufo, source: &designspace::Source) -> Result<Self, Error> {
        let layer = match &source.layer {
            Some(name) => ufo.reader.layer(name),
            None => ufo.reader.default_layer(),
        }
        .ok_or_else(|| {
            Error::NoSuchLayer(format!(
                "{} in {}",
                source.layer.as_deref().unwrap_or("<default>"),
                source.filename
            ))
        })?;
        Ok(UfoLayer {
            ufo: source.filename.clone(),
            layer: layer.name().to_string(),
        })
    }

    fn resolve<'a>(&self, ufos: &'a HashMap<String, Ufo>) -> Result<Glif<'a>, Error> {
        let ufo = ufos
            .get(&self.ufo)
            .ok_or_else(|| BadSource::new(&self.ufo, BadSourceKind::ExpectedFile))?;
        let layer = ufo
            .reader
            .layer(&self.layer)
            .ok_or_else(|| Error::NoSuchLayer(format!("{} in {}", self.layer, self.ufo)))?;
        Ok(Glif {
            layer_dir: ufo.path.join(layer.path()),
            layer,
        })
    }
}

/// A layer to read glifs from on demand
pub(crate) struct Glif<'a> {
    pub(crate) layer: LayerReader<'a>,
    /// Where the layer lives, for messages; a virtual path for a zipped or JSON UFO
    pub(crate) layer_dir: PathBuf,
}

impl Glif<'_> {
    /// Read the glif for `glyph_name`, returning its path along with it for use in messages
    pub(crate) fn load(&self, glyph_name: &GlyphName) -> Result<(norad::Glyph, PathBuf), Error> {
        let path = self.layer_dir.join(
            self.layer
                .glyph_path(glyph_name.as_str())
                .unwrap_or(Path::new(glyph_name.as_str())),
        );
        let glyph = self
            .layer
            .load_glyph(glyph_name.as_str())
            .ok_or_else(|| BadSource::new(&path, BadSourceKind::ExpectedFile))?
            .map_err(|e| BadSource::wrap(&path, e))?;
        Ok((glyph, path))
    }
}

impl DesignSpaceIrSource {
    fn create_work_for_one_glyph(
        &self,
        glyph_name: &GlyphName,
        export: bool,
    ) -> Result<GlyphIrWork, Error> {
        // A single glif could be used by many source blocks that use the same layer
        // *gasp*
        // So resolve each file to 1..N locations in designspace
        let Some(ufo_layers) = self.glyphs.get(glyph_name) else {
            return Err(Error::NoLocationsForGlyph(glyph_name.clone()));
        };

        Ok(GlyphIrWork {
            glyph_name: glyph_name.clone(),
            export,
            ufo_layers: ufo_layers.clone(),
            ufos: self.ufos.clone(),
            default_ufo_layer: self.default_ufo_layer.clone(),
        })
    }
}

fn load_designspace(
    designspace_or_ufo: &Path,
) -> Result<(PathBuf, DesignSpaceDocument), BadSourceKind> {
    let designspace_dir = designspace_or_ufo
        .parent()
        .ok_or(BadSourceKind::ExpectedParent)?;

    let ext = designspace_or_ufo
        .extension()
        .map(|s| s.to_ascii_lowercase())
        .ok_or(BadSourceKind::UnrecognizedExtension)?;
    let designspace = match ext.to_str() {
        Some("designspace") => {
            DesignSpaceDocument::load(designspace_or_ufo).map_err(|e| match e {
                norad::error::DesignSpaceLoadError::Io(e) => BadSourceKind::Io(e),
                other => BadSourceKind::Error(Box::new(other)),
            })?
        }
        Some(ext) if matches!(ext, "ufo" | "ufoz") || is_ufo_json(designspace_or_ufo) => {
            let filename = designspace_or_ufo
                .file_name()
                .and_then(OsStr::to_str)
                .ok_or_else(|| {
                    BadSourceKind::Custom("UFO filename is not valid UTF-8".to_string())
                })?;
            DesignSpaceDocument {
                format: 4.1,
                sources: vec![norad::designspace::Source {
                    filename: filename.to_owned(),
                    ..Default::default()
                }],
                ..Default::default()
            }
        }
        _ => return Err(BadSourceKind::UnrecognizedExtension),
    };
    debug!("Loaded {ext:?} from {designspace_or_ufo:?}");
    Ok((designspace_dir.into(), designspace))
}

impl DesignSpaceIrSource {
    /// Load a .designspace, or a single .ufo, .ufoz or .ufo.json.
    ///
    /// When `requested` is given, the source builds the static instance of that
    /// name: an instance's `name` attribute, else its `"{family} {style}"`,
    /// the family defaulting to the default source's. The instance must sit
    /// on a source, or anywhere when the source is the only one, and gets that
    /// source's outlines, metrics and kerning, and the default source's glyph
    /// set, features and groups, with its own metadata, like `fontmake -i`;
    /// see the `instance` module.
    pub fn new(designspace_or_ufo_file: &Path, requested: Option<&str>) -> Result<Self, Error> {
        let (designspace_dir, mut designspace) = load_designspace(designspace_or_ufo_file)
            .map_err(|kind| Error::BadSource(BadSource::new(designspace_or_ufo_file, kind)))?;

        let instance_names = instance_names(&designspace);
        let instance = requested
            .map(|name| select_instance(&mut designspace, name))
            .transpose()?;

        for (i, source) in designspace.sources.iter_mut().enumerate() {
            if source.name.is_none() {
                source.name = Some(format!("unnamed_source_{i}"));
            }
        }

        for (i, instance) in designspace.instances.iter_mut().enumerate() {
            if instance.name.is_none() {
                instance.name = Some(format!("unnamed_instance_{i}"))
            }
        }

        let axis_tags_by_name = designspace
            .axes
            .iter()
            .map(|a| {
                Tag::from_str(&a.tag)
                    .map(|tag| (a.name.as_str(), tag))
                    .map_err(|cause| Error::InvalidTag {
                        cause,
                        raw_tag: a.tag.clone(),
                    })
            })
            .collect::<Result<HashMap<&str, Tag>, _>>()?;

        // The default source, when the instance sits on another one
        let base = instance.as_ref().and_then(|i| i.base.as_ref());

        let mut layers_by_ufo: HashMap<&String, HashSet<Option<&str>>> = HashMap::new();
        for source in designspace.sources.iter().chain(base) {
            layers_by_ufo
                .entry(&source.filename)
                .or_default()
                .insert(source.layer.as_deref());
        }
        let ufos = layers_by_ufo
            .into_iter()
            .map(|(filename, layers)| {
                Ufo::open(designspace_dir.join(filename), &layers)
                    .map(|ufo| (filename.clone(), ufo))
            })
            .collect::<Result<HashMap<_, _>, _>>()?;

        let mut glyphs = HashMap::<GlyphName, HashMap<UfoLayer, Vec<DesignLocation>>>::new();

        let (default_master_idx, default_master) = default_master(&designspace)?;
        let mut sources_indices_default_first = (0..designspace.sources.len()).collect::<Vec<_>>();
        sources_indices_default_first.swap(0, default_master_idx);

        // some important stuff can live in the lib of the individual ufos,
        // particularly when a glyphs.app file is converted to ufo/designspace.
        // In this case the individual source libs should be consistent, so
        // we will just look at the lib for the default master.
        let default_master_lib = ufos[&base.unwrap_or(default_master).filename]
            .load(&DataRequest::none().lib(true))?
            .lib;

        for source_idx in sources_indices_default_first {
            let source = &designspace.sources[source_idx];
            let ufo = &ufos[&source.filename];
            let ufo_layer = UfoLayer::new(ufo, source)?;
            let layer = ufo.reader.layer(&ufo_layer.layer).unwrap();
            if layer.is_empty() {
                warn!("layer {} of {} is empty", ufo_layer.layer, source.filename);
            }

            let location = to_design_location(&axis_tags_by_name, &source.location)?;
            for glyph_name in layer.glyph_names() {
                let glyph_name = GlyphName::from(glyph_name.as_str());
                // Default master went first, so if we've never seen this glyph before that's weird
                if source_idx != default_master_idx && !glyphs.contains_key(&glyph_name) {
                    warn!(
                        "The glyph name '{:?}' exists in {} but not in the default master and will be ignored",
                        glyph_name, source.filename
                    );
                    continue;
                }

                glyphs
                    .entry(glyph_name)
                    .or_default()
                    .entry(ufo_layer.clone())
                    .or_default()
                    .push(location.clone());
            }
        }

        let default_ufo_layer = base
            .map(|base| UfoLayer::new(&ufos[&base.filename], base))
            .transpose()?;
        if let Some(base_layer) = &default_ufo_layer {
            // The glyph set is the default source's. fontc doesn't
            // interpolate, so the instance's source must have all of it.
            let base_names: HashSet<GlyphName> = ufos[&base_layer.ufo]
                .reader
                .layer(&base_layer.layer)
                .unwrap()
                .glyph_names()
                .map(|name| GlyphName::from(name.as_str()))
                .collect();
            let mut missing: Vec<_> = base_names
                .iter()
                .filter(|name| !glyphs.contains_key(*name))
                .map(|name| name.as_str())
                .collect();
            if !missing.is_empty() {
                missing.sort_unstable();
                let source = &designspace.sources[0];
                return Err(Error::InvalidInstance {
                    name: requested.unwrap_or_default().to_string(),
                    reason: format!(
                        "its source \"{}\" lacks {} of the default source's glyphs \
                         ({}) and fontc doesn't interpolate",
                        source.name.as_deref().unwrap_or_default(),
                        missing.len(),
                        missing.join(", ")
                    ),
                });
            }
            glyphs.retain(|name, _| {
                let in_default = base_names.contains(name);
                if !in_default {
                    warn!(
                        "The glyph name '{name:?}' exists in {} but not in the default \
                         master and will be ignored",
                        designspace.sources[0].filename
                    );
                }
                in_default
            });
        }

        if glyphs.is_empty() {
            warn!("No glyphs identified");
        } else {
            debug!("{} glyphs identified", glyphs.len());
        }

        // For compilation purposes we start from ufo dir / features.fea.
        // The default master comes first; it is the source of anything we
        // don't (yet) compile per-master.
        let mut fea_source_indices = (0..designspace.sources.len()).collect::<Vec<_>>();
        fea_source_indices.swap(0, default_master_idx);
        let mut fea_files: Vec<(DesignLocation, FeaturesSource)> = Vec::new();
        for idx in fea_source_indices {
            let source = &designspace.sources[idx];
            if let Some(features) = features_source(&ufos[&base.unwrap_or(source).filename])? {
                let location = to_design_location(&axis_tags_by_name, &source.location)?;
                fea_files.push((location, features));
            }
        }

        // if source was a designspace we don't want to copy over keys like
        // public.skipExportGlyphs, but we do if it was a UFO. (we assume that
        // these keys are correct, if we were passed a designspace directly)
        let skip_public_keys =
            designspace_or_ufo_file.extension().and_then(OsStr::to_str) == Some("designspace");
        merge_default_master_lib_into_designspace_lib(
            &mut designspace.lib,
            default_master_lib,
            skip_public_keys,
        );

        Ok(DesignSpaceIrSource {
            designspace_or_ufo: Arc::new(designspace_or_ufo_file.to_path_buf()),
            designspace: Arc::new(designspace),
            ufos: Arc::new(ufos),
            glyphs: Arc::new(glyphs),
            fea_files: Arc::new(fea_files),
            instance,
            default_ufo_layer,
            instance_names: Arc::new(instance_names),
        })
    }
}

impl Source for DesignSpaceIrSource {
    fn create_static_metadata_work(&self) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(StaticMetadataWork {
            designspace_or_ufo: self.designspace_or_ufo.clone(),
            ufos: self.ufos.clone(),
            designspace: self.designspace.clone(),
            glyph_names: Arc::new(self.glyphs.keys().cloned().collect()),
            instance: self.instance.clone(),
        }))
    }

    fn create_global_metric_work(&self) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(GlobalMetricsWork {
            designspace_or_ufo: self.designspace_or_ufo.clone(),
            ufos: self.ufos.clone(),
            designspace: self.designspace.clone(),
            instance: self.instance.clone(),
        }))
    }

    fn create_feature_ir_work(&self) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(FeatureWork {
            designspace_or_ufo: self.designspace_or_ufo.clone(),
            fea_files: self.fea_files.clone(),
        }))
    }

    fn create_kerning_locations_ir_work(&self) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(KerningLocationsWork {
            designspace_or_ufo: self.designspace_or_ufo.clone(),
            ufos: self.ufos.clone(),
            designspace: self.designspace.clone(),
        }))
    }

    fn create_kerning_instance_ir_work(
        &self,
        at: NormalizedLocation,
    ) -> Result<Box<IrWork>, Error> {
        Ok(Box::new(KerningInstanceWork {
            designspace_or_ufo: self.designspace_or_ufo.clone(),
            ufos: self.ufos.clone(),
            designspace: self.designspace.clone(),
            location: at,
            instance: self.instance.clone(),
        }))
    }

    fn create_glyph_ir_work(&self) -> Result<Vec<Box<IrWork>>, Error> {
        let no_export: HashSet<GlyphName> = if let Some(plist::Value::Array(no_export)) =
            self.designspace.lib.get("public.skipExportGlyphs")
        {
            no_export
                .iter()
                .filter_map(|e| e.as_string())
                .map(|e| e.into())
                .collect()
        } else {
            HashSet::new()
        };

        // A single glif could be used by many source blocks that use the same layer
        // *gasp*
        // So resolve each file to 1..N locations in designspace
        let mut work: Vec<Box<IrWork>> = Vec::new();

        for glyph_name in self.glyphs.keys() {
            work.push(Box::new(self.create_work_for_one_glyph(
                glyph_name,
                !no_export.contains(glyph_name),
            )?));
        }

        Ok(work)
    }

    fn create_color_palette_work(
        &self,
    ) -> Result<Box<fontir::orchestration::IrWork>, fontir::error::Error> {
        Ok(Box::new(ColorPaletteWork {
            lib: self.designspace.lib.clone(),
        }))
    }

    fn create_color_glyphs_work(
        &self,
    ) -> Result<Box<fontir::orchestration::IrWork>, fontir::error::Error> {
        Ok(Box::new(PaintGraphWork {
            lib: self.designspace.lib.clone(),
        }))
    }

    fn compilation_flags(&self) -> Flags {
        let mut flags = Flags::empty();

        // ufo2ft filters are stored in the masters' lib.plist rather than the
        // designspace; however, the default master's lib was already merged
        // into the designspace.lib in the constructor above.
        // https://github.com/googlefonts/ufo2ft/issues/933
        if let Some(filters) = self
            .designspace
            .lib
            .get(UFO2FT_FILTERS)
            .and_then(Value::as_array)
        {
            for item in filters.iter().filter_map(Value::as_dictionary) {
                let Some(name) = item.get("name").and_then(Value::as_string) else {
                    continue;
                };
                match name {
                    "flattenComponents" => flags.set(Flags::FLATTEN_COMPONENTS, true),
                    "eraseOpenCorners" => flags.set(Flags::ERASE_OPEN_CORNERS, true),
                    "propagateAnchors" => flags.set(Flags::PROPAGATE_ANCHORS, true),
                    "decomposeTransformedComponents" => {
                        flags.set(Flags::DECOMPOSE_TRANSFORMED_COMPONENTS, true)
                    }
                    "decomposeComponents" => (),
                    other => log::info!("unhandled ufo2ft filter '{other}'"),
                }
            }
        }
        flags
    }

    /// The names of the designspace instances.
    ///
    /// An instance's `name` attribute, else its `"{family} {style}"`, the
    /// family defaulting to the default source's.
    fn instances(&self) -> Vec<String> {
        self.instance_names.to_vec()
    }
}

/// Update a plist Dictionary, merging in any values from the child that are not present.
///
/// Will recurse for dictionaries only. Base values are preserved on conflict.
fn merge_default_master_lib_into_designspace_lib(
    base: &mut Dictionary,
    child: Dictionary,
    // if we were passed a designspace directly, we don't want to copy over
    // the public. keys, and trust that the designer has set or not set them
    // as required.
    skip_public_keys: bool,
) {
    if base == &child {
        return;
    }
    for (key, value) in child {
        if skip_public_keys && key.starts_with("public.") {
            continue;
        }
        match (base.get_mut(&key), value) {
            (None, value) => {
                log::debug!(
                    "moving value for '{key}' from ufo lib to designspace lib: '{value:?}'"
                );
                base.insert(key, value);
            }
            (Some(a), b) if a != &b => {
                log::warn!(
                    "conflicting lib key '{key}' will not be merged. Designspace is '{a:?}', ufo is '{b:?}'"
                );
            }
            _ => (),
        }
    }
}

#[derive(Debug)]
struct StaticMetadataWork {
    designspace_or_ufo: Arc<PathBuf>,
    ufos: Ufos,
    designspace: Arc<DesignSpaceDocument>,
    glyph_names: Arc<HashSet<GlyphName>>,
    instance: Option<Arc<SelectedInstance>>,
}

#[derive(Debug)]
struct GlobalMetricsWork {
    designspace_or_ufo: Arc<PathBuf>,
    ufos: Ufos,
    designspace: Arc<DesignSpaceDocument>,
    instance: Option<Arc<SelectedInstance>>,
}

#[derive(Debug)]
struct FeatureWork {
    designspace_or_ufo: Arc<PathBuf>,
    fea_files: Arc<Vec<(DesignLocation, FeaturesSource)>>,
}

#[derive(Debug)]
struct KerningLocationsWork {
    designspace_or_ufo: Arc<PathBuf>,
    ufos: Ufos,
    designspace: Arc<DesignSpaceDocument>,
}

#[derive(Debug)]
struct KerningInstanceWork {
    designspace_or_ufo: Arc<PathBuf>,
    ufos: Ufos,
    designspace: Arc<DesignSpaceDocument>,
    location: NormalizedLocation,
    instance: Option<Arc<SelectedInstance>>,
}

#[derive(Debug)]
struct ColorPaletteWork {
    lib: plist::Dictionary,
}

#[derive(Debug)]
struct PaintGraphWork {
    lib: plist::Dictionary,
}

pub(crate) fn default_master(
    designspace: &DesignSpaceDocument,
) -> Result<(usize, &designspace::Source), Error> {
    let ds_axes = to_ir_axes(&designspace.axes)?;
    let tags_by_name: HashMap<_, _> = ds_axes.iter().map(|a| (a.name.as_str(), a.tag)).collect();
    let axes: HashMap<_, _> = ds_axes.iter().map(|a| (a.tag, a)).collect();

    let default_location = designspace
        .axes
        .iter()
        .map(|a| {
            let tag = Tag::from_str(&a.tag).unwrap();
            let converter = &axes.get(&tag).unwrap().converter;
            (tag, UserCoord::new(a.default).to_design(converter))
        })
        .collect();
    for (idx, source) in designspace.sources.iter().enumerate() {
        if to_design_location(&tags_by_name, &source.location)? == default_location {
            return Ok((idx, source));
        }
    }
    Err(Error::NoDefaultMaster)
}

// Per https://github.com/googlefonts/fontmake-rs/pull/43/files#r1044596662
fn glyph_order(
    lib_plist: &plist::Dictionary,
    glyph_names: &HashSet<GlyphName>,
) -> Result<GlyphOrder, Error> {
    // The UFO at the default master *may* elect to specify a glyph order
    // That glyph order *may* deign to overlap with the actual glyph set
    let mut glyph_order = GlyphOrder::new();
    let mut pending_add: HashSet<_> = glyph_names.clone();
    if let Some(plist::Value::Array(ufo_order)) = lib_plist.get("public.glyphOrder") {
        // Add names from ufo glyph order union glyph_names in ufo glyph order
        ufo_order
            .iter()
            .filter_map(|v| v.as_string().map(GlyphName::new))
            .filter(|name| glyph_names.contains(name))
            .for_each(|name| {
                pending_add.remove(&name);
                glyph_order.insert(name);
            });
    }
    // Add anything leftover in sorted order
    let mut pending_add: Vec<_> = pending_add.into_iter().collect();
    pending_add.sort();
    glyph_order.extend(pending_add);
    if glyph_order.is_empty() {
        let notdef = ".notdef".into();
        if glyph_names.contains(&notdef) {
            glyph_order.insert(notdef);
        }
        glyph_names
            .iter()
            .filter(|name| name.as_str() != ".notdef")
            .for_each(|name| {
                glyph_order.insert(name.clone());
            });
    }
    Ok(glyph_order)
}

fn glyph_categories(
    lib: &plist::Dictionary,
) -> Result<BTreeMap<GlyphName, GlyphClassDef>, BadSource> {
    const OPENTYPE_CATEGORIES: &str = "public.openTypeCategories";

    let categories = match lib.get(OPENTYPE_CATEGORIES) {
        Some(plist::Value::Dictionary(categories)) => categories,
        Some(_other) => {
            return Err(BadSource::custom(
                OPENTYPE_CATEGORIES,
                "value is not a dictionary",
            ));
        }
        None => return Ok(Default::default()),
    };

    let categories = categories
        .iter()
        .filter_map(|(name, raw_cat)| match raw_cat.as_string() {
            Some("base") => Some((GlyphName::new(name), GlyphClassDef::Base)),
            Some("ligature") => Some((GlyphName::new(name), GlyphClassDef::Ligature)),
            Some("mark") => Some((GlyphName::new(name), GlyphClassDef::Mark)),
            Some("component") => Some((GlyphName::new(name), GlyphClassDef::Component)),
            // this is explicitly allowed, although it doesn't mean anything?
            // https://unifiedfontobject.org/versions/ufo3/lib.plist/#publicopentypecategories
            Some("unassigned") => None,
            Some(_) | None => {
                log::warn!("unknown value in public.openTypeCategories for glyph '{name}'");
                None
            }
        })
        .collect();
    Ok(categories)
}

/// Read the `com.github.googlei18n.ufo2ft.featureWriters` config from a lib dict.
///
/// The default master's UFO lib is already merged into `designspace.lib`, so this
/// single lookup implements fontmake's precedence (designspace lib beats the
/// default-master UFO lib). `None` means the key is absent (use the defaults);
/// `Some` (including an empty list, or one where every entry was dropped) fully
/// replaces them. Malformed entries warn and drop, mirroring fontmake; a
/// malformed key or module and duplicate writers are hard errors.
fn feature_writers_from_lib(lib: &Dictionary) -> Result<Option<Vec<FeatureWriterSpec>>, Error> {
    let Some(value) = lib.get(FEATURE_WRITERS_LIB_KEY) else {
        return Ok(None);
    };
    let Some(entries) = value.as_array() else {
        // ufo2ft iterates whatever it finds and drops every element, silently
        // building a font with no automatic features. A non-list value is always
        // an authoring mistake; refusing loudly beats shipping a featureless font.
        return Err(Error::UnsupportedFeatureWriters(
            "featureWriters lib key is not a list".into(),
        ));
    };
    let mut specs = Vec::new();
    for entry in entries {
        let Some(dict) = entry.as_dictionary() else {
            warn!("featureWriters entry is not a dict; dropping");
            continue;
        };
        let Some(class) = dict.get("class").and_then(Value::as_string) else {
            warn!("featureWriters entry has no 'class'; dropping");
            continue;
        };
        let module = match dict.get("module") {
            None => None,
            Some(value) => match value.as_string() {
                Some(module) => Some(module),
                // ufo2ft would fail the import and drop the entry; a non-string
                // module is always an authoring mistake, so refuse loudly.
                None => {
                    return Err(Error::UnsupportedFeatureWriters(
                        "featureWriters 'module' is not a string".into(),
                    ));
                }
            },
        };
        let options = match dict.get("options") {
            None => Vec::new(),
            Some(Value::Dictionary(opts)) => opts
                .iter()
                .map(|(k, v)| (k.clone(), plist_to_feature_writer_option(v)))
                .collect(),
            Some(_) => {
                warn!("featureWriters 'options' is not a dict; dropping");
                continue;
            }
        };
        if let Some(spec) = validate_feature_writer(class, module, &options)? {
            specs.push(spec);
        }
    }
    reject_duplicate_writers(&specs)?;
    Ok(Some(specs))
}

/// Read the `decomposeComponents` entry of the ufo2ft filter list, if any.
fn decompose_components_from_lib(lib: &Dictionary) -> Option<FilterScope> {
    let filter = lib
        .get(UFO2FT_FILTERS)?
        .as_array()?
        .iter()
        .filter_map(Value::as_dictionary)
        .find(|f| f.get("name").and_then(Value::as_string) == Some("decomposeComponents"))?;
    let scope = FilterScope::from_lists(filter.get("include"), filter.get("exclude"), |v| {
        v.as_array()?
            .iter()
            .map(|v| v.as_string().map(GlyphName::from))
            .collect()
    });
    if scope.is_none() {
        warn!(
            "ignoring decomposeComponents filter: include and exclude are mutually exclusive and must be lists of glyph names"
        );
    }
    scope
}

fn plist_to_feature_writer_option(value: &Value) -> FeatureWriterOptionValue {
    if let Some(b) = value.as_boolean() {
        FeatureWriterOptionValue::Boolean(b)
    } else if let Some(i) = value.as_signed_integer() {
        FeatureWriterOptionValue::Integer(i)
    } else if let Some(s) = value.as_string() {
        FeatureWriterOptionValue::String(s.to_string())
    } else if let Some(items) = value.as_array() {
        items
            .iter()
            .map(|v| v.as_string().map(str::to_string))
            .collect::<Option<Vec<_>>>()
            .map(FeatureWriterOptionValue::Array)
            .unwrap_or(FeatureWriterOptionValue::Other)
    } else {
        FeatureWriterOptionValue::Other
    }
}

/// Generate preliminary GDEF categories from GlyphData.xml for UFO sources
/// without explicit `public.openTypeCategories`.
///
/// Only marks and ligatures are assigned here; bases are inferred after anchor
/// propagation by `recompute_gdef_categories` (with `infer_from_anchors: true`).
fn preliminary_gdef_categories_from_glyphdata(
    glyph_names: &HashSet<GlyphName>,
) -> PreliminaryGdefCategories {
    use glyphs_reader::glyphdata::{Category, GlyphData, Subcategory};

    let glyph_data = GlyphData::new(None);
    let mut categories = BTreeMap::new();
    let mut mark_category_glyphs = BTreeSet::new();
    let mut num_mark = 0;
    let mut num_ligature = 0;

    for name in glyph_names {
        // TODO(anthrotype): pass codepoints for better resolution
        // https://github.com/googlefonts/fontc/issues/2022
        let Some(result) = glyph_data.query(name.as_str(), None) else {
            continue;
        };
        if result.category == Category::Mark {
            mark_category_glyphs.insert(name.clone());
        }
        match (result.category, result.subcategory) {
            (Category::Mark, Some(Subcategory::Nonspacing | Subcategory::SpacingCombining)) => {
                categories.insert(name.clone(), GlyphClassDef::Mark);
                num_mark += 1;
            }
            (_, Some(Subcategory::Ligature)) => {
                categories.insert(name.clone(), GlyphClassDef::Ligature);
                num_ligature += 1;
            }
            _ => {}
        }
    }

    log::info!(
        "Inferred preliminary GDEF categories from GlyphData.xml: {num_mark} mark, {num_ligature} ligature",
    );

    PreliminaryGdefCategories {
        categories,
        infer_from_anchors: true,
        mark_category_glyphs,
        excluded: Default::default(),
    }
}

fn postscript_names(lib_plist: &plist::Dictionary) -> Result<Option<PostscriptNames>, BadSource> {
    let Some(raw_postscript_names) = lib_plist.get("public.postscriptNames") else {
        // absence of 'public.postscriptNames' signals intention to keep original 'nice' names
        // https://github.com/googlefonts/fontc/issues/1505
        return Ok(None);
    };

    let postscript_names_lib = raw_postscript_names.as_dictionary().ok_or_else(|| {
        BadSource::custom("lib.plist", "public.postscriptNames isn't a dictionary")
    })?;
    if postscript_names_lib.is_empty() {
        return Ok(None);
    }

    let postscript_names: HashMap<GlyphName, GlyphName> = postscript_names_lib
        .iter()
        .filter_map(|(glyph_name, ps_name)| match ps_name.as_string() {
            Some(ps_name) => Some((
                GlyphName::from(glyph_name.as_str()),
                GlyphName::from(ps_name),
            )),
            None => {
                log::warn!("public.postscriptNames: \"{glyph_name}\" has a non-string entry");
                None
            }
        })
        .collect();
    // Warn about duplicate public.postscriptNames values
    // Allocate space ahead of time for speed, and because in the happy path the set length will be
    // the same as the map len
    if log_enabled!(Level::Warn) {
        let mut seen_values = HashSet::with_capacity(postscript_names.len());
        let duplicate_values = postscript_names
            .values()
            .filter(|ps_name| !seen_values.insert((*ps_name).clone()))
            .collect::<BTreeSet<_>>();
        if !duplicate_values.is_empty() {
            warn!(
                "public.postscriptNames: the following production names are used by multiple glyphs: {duplicate_values:?}"
            );
        }
    }
    Ok(Some(postscript_names))
}

pub(crate) fn vertical_origin(
    glyph: &norad::Glyph,
    path: &PathBuf,
) -> Result<Option<f64>, BadSource> {
    glyph
        .lib
        .get("public.verticalOrigin")
        .map(|value| {
            value
                .as_real()
                .or(value.as_signed_integer().map(|int| int as f64))
                .ok_or(BadSource::custom(
                    path,
                    "'public.verticalOrigin' must be a number",
                ))
        })
        .transpose()
}

fn units_per_em<'a>(font_infos: impl Iterator<Item = &'a norad::FontInfo>) -> Result<u16, Error> {
    const MIN_UPEM: f64 = 16.0;
    const MAX_UPEM: f64 = 16384.0;

    let mut upems: Vec<_> = font_infos
        .filter_map(|fi| match fi.units_per_em.map(|x| x.as_f64()) {
            None => None,
            // Per <https://learn.microsoft.com/en-us/typography/opentype/spec/head>, 16..16384
            Some(val) if (MIN_UPEM..=MAX_UPEM).contains(&val) => Some(Ok(val.ot_round())),
            Some(bad_val) => Some(Err(Error::InvalidUpem(bad_val))),
        })
        .collect::<Result<_, _>>()?;

    upems.sort_unstable();
    upems.dedup();
    // https://github.com/googlefonts/ufo2ft/blob/fca66fe3ea1ea88ffb36f8264b21ce042d3afd05/Lib/ufo2ft/fontInfoData.py#L359
    match upems.as_slice() {
        [] => Ok(1000),
        [one] => Ok(*one),
        _multiple => Err(Error::InconsistentUpem(upems)),
    }
}

/// The features.fea of a UFO, if it has one.
///
/// A UFO on disk is referenced by path so includes resolve as they always have;
/// the contents of a zipped or JSON UFO are read now. Either way, per the UFO
/// spec, includes resolve against the directory the UFO lives in.
fn features_source(ufo: &Ufo) -> Result<Option<FeaturesSource>, BadSource> {
    const FEATURES_FILE: &str = "features.fea";
    let include_dir = ufo
        .path
        .parent()
        .map(Path::to_path_buf)
        .ok_or_else(|| BadSource::new(&ufo.path, BadSourceKind::ExpectedParent))?;
    let Some(content) = ufo.reader.source().try_read(Path::new(FEATURES_FILE)) else {
        return Ok(None);
    };
    let fea_file = ufo.path.join(FEATURES_FILE);
    let content = content.map_err(|e| BadSource::new(&fea_file, BadSourceKind::Io(e)))?;
    Ok(Some(match ufo.reader.path() {
        Some(_) => FeaturesSource::from_file(fea_file, Some(include_dir)),
        None => FeaturesSource::Memory {
            fea_content: String::from_utf8(content).map_err(|e| BadSource::custom(&fea_file, e))?,
            path: Some(fea_file),
            include_dir: Some(include_dir),
        },
    }))
}

/// The text of a features source, along with the path it is (notionally) at and
/// the directory its includes resolve against.
fn fea_content(source: &FeaturesSource) -> Result<(Cow<'_, str>, PathBuf, PathBuf), BadSource> {
    match source {
        FeaturesSource::File {
            fea_file,
            include_dir,
        } => {
            let content = std::fs::read_to_string(fea_file)
                .map_err(|e| BadSource::new(fea_file, BadSourceKind::Io(e)))?;
            let include_dir = include_dir
                .clone()
                .or_else(|| fea_file.parent().map(Path::to_path_buf))
                .unwrap_or_default();
            Ok((Cow::Owned(content), fea_file.clone(), include_dir))
        }
        FeaturesSource::Memory {
            fea_content,
            path,
            include_dir,
        } => Ok((
            Cow::Borrowed(fea_content),
            path.clone().unwrap_or_default(),
            include_dir.clone().unwrap_or_default(),
        )),
        FeaturesSource::Empty => Ok((Cow::Borrowed(""), PathBuf::new(), PathBuf::new())),
    }
}

fn fea_files_identical(f1: &FeaturesSource, f2: &FeaturesSource) -> Result<bool, BadSource> {
    let (c1, p1, d1) = fea_content(f1)?;
    let (c2, p2, d2) = fea_content(f2)?;
    let (ast1, _) = parse_string(c1.into_owned());
    let (ast2, _) = parse_string(c2.into_owned());
    let resolver1 = FileSystemResolver::new(d1);
    let resolver2 = FileSystemResolver::new(d2);
    // Compare the significant tokens -- include paths canonicalized, whitespace
    // and comments ignored -- rather than the raw text, matching how ufo2ft
    // decides feature compatibility. This tolerates trailing-newline,
    // reformatting and comment-only differences, and different relative include
    // paths that point at the same file, while still erroring on real changes.
    // `Iterator::eq` walks both streams lazily and stops at the first mismatch,
    // and only the (canonicalized) include paths allocate.
    Ok(significant_fea_tokens(&ast1, &p1, &resolver1)
        .eq(significant_fea_tokens(&ast2, &p2, &resolver2)))
}

/// Iterate the significant tokens of a features.fea for compatibility comparison:
/// whitespace and comments are dropped (as ufo2ft does), and each `include()`
/// path is canonicalized so that include paths resolving to the same file
/// compare equal even when the masters spell them differently (e.g. relative
/// paths that differ because the master UFOs sit at different directory depths).
///
/// Paths are resolved with fea-rs's own [`FileSystemResolver`], the same
/// machinery used when the features are compiled for real, so the compatibility
/// check and the compile agree on what each include points to.
fn significant_fea_tokens<'a>(
    ast: &'a ParseTree,
    fea_path: &'a Path,
    resolver: &'a FileSystemResolver,
) -> impl Iterator<Item = (Kind, Cow<'a, str>)> + 'a {
    ast.root()
        .iter_tokens()
        .filter_map(move |token| match token.kind {
            // ignore trivia, matching ufo2ft (which excludes comments and whitespace)
            Kind::Whitespace | Kind::Comment => None,
            // the Path token text is the raw include path, including any whitespace
            // inside the parens; trim before resolving.
            Kind::Path => {
                let raw_path = Path::new(token.as_str().trim());
                let resolved = resolver.resolve_raw_path(raw_path, Some(fea_path));
                let canonical = std::fs::canonicalize(&resolved)
                    .unwrap_or(resolved)
                    .display()
                    .to_string();
                Some((Kind::Path, Cow::Owned(canonical)))
            }
            kind => Some((kind, Cow::Borrowed(token.as_str()))),
        })
}

/// Creates a map from UFO directory name => fontinfo.
///
/// That is, source.filename => fontinfo.
///
/// With an instance selected, its source (the only one left) carries the
/// instance's metadata.
fn font_infos<'a>(
    path: &Path,
    ufos: &HashMap<String, Ufo>,
    designspace: &'a DesignSpaceDocument,
    instance: Option<&SelectedInstance>,
) -> Result<HashMap<&'a String, norad::FontInfo>, Error> {
    let mut results = HashMap::new();
    for source in designspace.sources.iter() {
        let mut font_info = ufos[&source.filename].load(&DataRequest::none())?.font_info;
        if let Some(instance) = instance {
            if let Some(base) = &instance.base {
                // the default source's info, with what is interpolated from
                // the source the instance sits on
                let base_info = ufos[&base.filename].load(&DataRequest::none())?.font_info;
                font_info = layer_font_info(path, &base_info, &font_info)?;
            }
            apply_instance_info(path, &mut font_info, designspace, instance)?;
        }
        results.insert(&source.filename, font_info);
    }
    Ok(results)
}

fn names(font_info: &norad::FontInfo) -> Result<HashMap<NameKey, String>, Error> {
    let mut builder = NameBuilder::default();

    builder.set_version(
        font_info.version_major.unwrap_or_default(),
        font_info.version_minor.unwrap_or_default(),
    );

    // Name's that get individual fields
    builder.add_if_present(NameId::COPYRIGHT_NOTICE, &font_info.copyright);
    builder.add_if_present(NameId::FAMILY_NAME, &font_info.style_map_family_name);
    builder.add_if_present(
        NameId::SUBFAMILY_NAME,
        &font_info.style_map_style_name.as_ref().map(|s| {
            match s {
                norad::fontinfo::StyleMapStyle::Regular => "Regular",
                norad::fontinfo::StyleMapStyle::Italic => "Italic",
                norad::fontinfo::StyleMapStyle::Bold => "Bold",
                norad::fontinfo::StyleMapStyle::BoldItalic => "Bold Italic",
            }
            .into()
        }),
    );

    builder.add_if_present(NameId::UNIQUE_ID, &font_info.open_type_name_unique_id);
    builder.add_if_present(NameId::VERSION_STRING, &font_info.open_type_name_version);
    builder.add_if_present(NameId::POSTSCRIPT_NAME, &font_info.postscript_font_name);
    builder.add_if_present(NameId::TRADEMARK, &font_info.trademark);
    builder.add_if_present(NameId::MANUFACTURER, &font_info.open_type_name_manufacturer);
    builder.add_if_present(NameId::DESIGNER, &font_info.open_type_name_designer);
    builder.add_if_present(NameId::DESCRIPTION, &font_info.open_type_name_description);
    builder.add_if_present(
        NameId::VENDOR_URL,
        &font_info.open_type_name_manufacturer_url,
    );
    builder.add_if_present(NameId::DESIGNER_URL, &font_info.open_type_name_designer_url);
    builder.add_if_present(
        NameId::LICENSE_DESCRIPTION,
        &font_info.open_type_name_license,
    );
    builder.add_if_present(NameId::LICENSE_URL, &font_info.open_type_name_license_url);
    builder.add_if_present(
        NameId::TYPOGRAPHIC_FAMILY_NAME,
        &font_info
            .open_type_name_preferred_family_name
            .as_ref()
            .or(font_info.family_name.as_ref())
            .cloned(),
    );
    builder.add_if_present(
        NameId::TYPOGRAPHIC_SUBFAMILY_NAME,
        &font_info
            .open_type_name_preferred_subfamily_name
            .as_ref()
            .or(font_info.style_name.as_ref())
            .cloned(),
    );
    builder.add_if_present(
        NameId::COMPATIBLE_FULL_NAME,
        &font_info.open_type_name_compatible_full_name,
    );
    builder.add_if_present(NameId::SAMPLE_TEXT, &font_info.open_type_name_sample_text);
    builder.add_if_present(
        NameId::WWS_FAMILY_NAME,
        &font_info.open_type_name_wws_family_name,
    );
    builder.add_if_present(
        NameId::WWS_SUBFAMILY_NAME,
        &font_info.open_type_name_wws_subfamily_name,
    );

    // Name records keep their own platform, encoding and language ids.
    if let Some(name_records) = font_info.open_type_name_records.as_ref() {
        for nr in name_records.iter() {
            let to_u16 = |field: &str, value: u32| -> Result<u16, Error> {
                u16::try_from(value).map_err(|_| {
                    Error::InvalidEntry(
                        "openTypeNameRecords",
                        format!("{field} {value} out of u16 range"),
                    )
                })
            };
            let name_id = to_u16("nameID", nr.name_id)?;
            let key = NameKey {
                name_id: name_id.into(),
                platform_id: to_u16("platformID", nr.platform_id)?,
                encoding_id: to_u16("encodingID", nr.encoding_id)?,
                lang_id: to_u16("languageID", nr.language_id)?,
            };
            // plist doesn't normalize line endings, see NameBuilder::add
            builder.add_record(key, NameBuilder::normalize_line_endings(nr.string.clone()));
        }
    }

    // After our first pass at getting values, apply fallbacks
    let vendor = font_info
        .open_type_os2_vendor_id
        .as_deref()
        .unwrap_or(DEFAULT_VENDOR_ID);
    Ok(builder.build(vendor))
}

/// <https://unifiedfontobject.org/versions/ufo3/fontinfo.plist/#opentype-head-table-fields>
fn try_parse_date(raw_date: Option<&String>) -> Option<DateTime<Utc>> {
    let raw_date = raw_date?;
    let parse_result =
        NaiveDateTime::parse_from_str(raw_date, "%Y/%m/%d %H:%M:%S").map(|nd| nd.and_utc());
    if let Err(e) = parse_result {
        warn!("Invalid date string {raw_date}: {e}");
    }
    parse_result.ok()
}

impl Work<Context, WorkId, Error> for StaticMetadataWork {
    fn id(&self) -> WorkId {
        WorkId::StaticMetadata
    }

    fn also_completes(&self) -> Vec<WorkId> {
        vec![
            WorkId::PreliminaryGlyphOrder,
            WorkId::PreliminaryGdefCategories,
        ]
    }

    #[tracing::instrument(name = "ufo2fontir::StaticMetadataWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        debug!("Static metadata for {:#?}", self.designspace_or_ufo);
        let (_, default_master) = default_master(&self.designspace)?;
        let default_ufo = &self.ufos[&default_master.filename];
        // An instance on another source has the lib of the default source
        let lib_ufo = match self.instance.as_ref().and_then(|i| i.base.as_ref()) {
            Some(base) => &self.ufos[&base.filename],
            None => default_ufo,
        };
        let font_infos = font_infos(
            &self.designspace_or_ufo,
            &self.ufos,
            &self.designspace,
            self.instance.as_deref(),
        )?;
        let font_info_at_default = font_infos
            .get(&default_master.filename)
            .ok_or_else(|| BadSource::new(&default_ufo.path, BadSourceKind::ExpectedFile))?;

        let units_per_em = units_per_em(font_infos.values())?;
        let names = names(font_info_at_default)?;
        let axes = to_ir_axes(&self.designspace.axes)?;

        let tags_by_name = axes.iter().map(|a| (a.name.as_str(), a.tag)).collect();
        let variations = to_ir_variations(
            &self.designspace.rules,
            &self.designspace.lib,
            &axes,
            &tags_by_name,
        )?;

        let family_prefix = names
            .get(&NameKey::new(NameId::FAMILY_NAME))
            .map(|name| name.clone() + " ")
            .unwrap_or_default();
        let mut named_instances = Vec::with_capacity(self.designspace.instances.len());
        for inst in &self.designspace.instances {
            let location = to_instance_design_location(&axes, &tags_by_name, &inst.location)?
                .to_user(&axes)?;
            // fontmake silently drops instances outside the axis ranges; do the same
            if !within_axis_ranges(&axes, &location) {
                continue;
            }
            // TODO: Also support localised names, and names inferred from axis labels
            // (also used to build STAT table)
            named_instances.push(NamedInstance {
                name: inst.stylename.clone().unwrap_or_else(|| {
                    match inst
                        .name
                        .as_ref()
                        .unwrap()
                        .strip_prefix(family_prefix.as_str())
                    {
                        Some(tail) => tail.to_string(),
                        None => inst.name.clone().unwrap(),
                    }
                }),
                postscript_name: inst.postscriptfontname.clone(),
                location,
            });
        }

        let global_locations = master_locations(
            &axes,
            self.designspace
                .sources
                .iter()
                .filter(|s| !is_glyph_only(s)),
        )?
        .into_values()
        .collect();

        let lib_plist = lib_ufo.load(&DataRequest::none().lib(true))?.lib;
        let glyph_order = glyph_order(&lib_plist, &self.glyph_names)?;

        // Check the designspace lib first (canonical location), fall back to the default
        // master's UFO lib (legacy location).
        // <https://github.com/googlefonts/ufo2ft/blob/46196892e8/Lib/ufo2ft/util.py#L696-L704>
        let mut categories = glyph_categories(&self.designspace.lib)?;
        if categories.is_empty() {
            categories = glyph_categories(&lib_plist)?;
        }
        let preliminary_gdef_categories =
            if categories.is_empty() && context.flags.contains(Flags::PROPAGATE_ANCHORS) {
                // No explicit categories but propagateAnchors is enabled: infer from
                // GlyphData.xml, matching fontmake's build-time category generation.
                preliminary_gdef_categories_from_glyphdata(&self.glyph_names)
            } else {
                // Explicit categories or no propagateAnchors: use as-is
                PreliminaryGdefCategories {
                    categories,
                    infer_from_anchors: false,
                    mark_category_glyphs: Default::default(),
                    excluded: Default::default(),
                }
            };

        // https://unifiedfontobject.org/versions/ufo3/fontinfo.plist/#opentype-os2-table-fields
        // Start with the bits from selection flags
        let selection_flags_explicit = font_info_at_default
            .open_type_os2_selection
            .as_ref()
            .map(|flags| {
                flags.iter().fold(SelectionFlags::empty(), |acc, e| {
                    match 1_u16.checked_shl(u32::from(*e)) {
                        Some(bit) => acc | SelectionFlags::from_bits_truncate(bit),
                        None => {
                            warn!("ignoring out of range openTypeOS2Selection bit {e}");
                            acc
                        }
                    }
                })
            })
            .unwrap_or_default();
        // Also set any bits implied by the style map style name
        let selection_flags_implicit = selection_flags_implicit(font_info_at_default);
        let selection_flags = selection_flags_explicit | selection_flags_implicit;

        let use_production_names = lib_plist
            .get("com.github.googlei18n.ufo2ft.useProductionNames")
            .and_then(|v| v.as_boolean())
            .is_none_or(|v| v); // true if None or Some(true)

        let postscript_names = (context.flags.contains(Flags::PRODUCTION_NAMES)
            && use_production_names)
            .then(|| postscript_names(&lib_plist))
            .transpose()?
            .flatten();

        // https://github.com/googlefonts/ufo2ft/blob/0d2688cd847d003b41104534d16973f72ef26c40/Lib/ufo2ft/fontInfoData.py#L360
        let italic_angle = font_info_at_default.italic_angle.unwrap_or(0.0);

        // Only build vertical metrics if all vhea metrics are defined.
        // https://github.com/googlefonts/ufo2ft/blob/16ed156bd/Lib/ufo2ft/outlineCompiler.py#L154-L163
        let build_vertical = [
            font_info_at_default.open_type_vhea_vert_typo_ascender,
            font_info_at_default.open_type_vhea_vert_typo_descender,
            font_info_at_default.open_type_vhea_vert_typo_line_gap,
        ]
        .into_iter()
        .all(|metric| metric.is_some());

        let mut static_metadata = StaticMetadata::new(
            units_per_em,
            names,
            axes.into_inner(),
            named_instances,
            global_locations,
            postscript_names,
            italic_angle,
            None,
            build_vertical,
        )
        .map_err(Error::VariationModelError)?;
        static_metadata.misc.selection_flags = selection_flags;
        if let Some(vendor_id) = font_info_at_default
            .open_type_os2_vendor_id
            .as_ref()
            // treat empty string or all spaces equivalent to no value; it means
            // 'null', per the spec
            .filter(|id| !id.trim().is_empty())
        {
            static_metadata.misc.vendor_id =
                Tag::from_str(vendor_id).map_err(|cause| Error::InvalidTag {
                    raw_tag: vendor_id.to_owned(),
                    cause,
                })?;
        }

        static_metadata.misc.us_weight_class = font_info_at_default
            .open_type_os2_weight_class
            .map(|v| v as u16);
        static_metadata.misc.us_width_class = font_info_at_default
            .open_type_os2_width_class
            .map(|v| v as u16);

        // <https://github.com/googlefonts/glyphsLib/blob/cb8a4a914b0a33431f0a77f474bf57eec2f19bcc/Lib/glyphsLib/builder/custom_params.py#L1117-L1119>
        static_metadata.misc.fs_type = Some(
            font_info_at_default
                .open_type_os2_type
                .as_ref()
                .map(|flags| {
                    flags.iter().fold(0_u16, |acc, e| {
                        match 1_u16.checked_shl(u32::from(*e)) {
                            Some(bit) => acc | bit,
                            None => {
                                warn!("ignoring out of range openTypeOS2Type bit {e}");
                                acc
                            }
                        }
                    })
                })
                .unwrap_or(1_u16 << 2),
        );

        static_metadata.misc.is_fixed_pitch = font_info_at_default.postscript_is_fixed_pitch;

        static_metadata.misc.unicode_range_bits = font_info_at_default
            .open_type_os2_unicode_ranges
            .as_ref()
            .map(|bits| bits.iter().map(|b| *b as u32).collect());
        static_metadata.misc.codepage_range_bits = font_info_at_default
            .open_type_os2_code_page_ranges
            .as_ref()
            .map(|bits| bits.iter().map(|b| *b as u32).collect());

        if let Some(ot_panose) = &font_info_at_default.open_type_os2_panose {
            static_metadata.misc.panose = Some(Panose {
                family_type: ot_panose.family_type as u8,
                serif_style: ot_panose.serif_style as u8,
                weight: ot_panose.weight as u8,
                proportion: ot_panose.proportion as u8,
                contrast: ot_panose.contrast as u8,
                stroke_variation: ot_panose.stroke_variation as u8,
                arm_style: ot_panose.arm_style as u8,
                letterform: ot_panose.letterform as u8,
                midline: ot_panose.midline as u8,
                x_height: ot_panose.x_height as u8,
            });
        }

        static_metadata.misc.version_major = font_info_at_default
            .version_major
            .unwrap_or(static_metadata.misc.version_major);
        static_metadata.misc.version_minor = font_info_at_default
            .version_minor
            .unwrap_or(static_metadata.misc.version_minor);
        static_metadata.misc.lowest_rec_ppm = font_info_at_default
            .open_type_head_lowest_rec_ppem
            .map(|v| v as u16)
            .unwrap_or(static_metadata.misc.lowest_rec_ppm);
        static_metadata.misc.head_flags = font_info_at_default
            .open_type_head_flags
            .as_ref()
            .map(|bit_indices| {
                head::Flags::from_bits_truncate(bit_indices.iter().fold(0_u16, |acc, i| {
                    match 1_u16.checked_shl(u32::from(*i)) {
                        Some(bit) => acc | bit,
                        None => {
                            warn!("ignoring out of range openTypeHeadFlags bit {i}");
                            acc
                        }
                    }
                }))
            })
            .unwrap_or(static_metadata.misc.head_flags);

        static_metadata.misc.family_class = font_info_at_default
            .open_type_os2_family_class
            .as_ref()
            .map(|v| ((v.class_id as i16) << 8) | v.subclass_id as i16);

        static_metadata.misc.created =
            try_parse_date(font_info_at_default.open_type_head_created.as_ref())
                .or(static_metadata.misc.created);

        static_metadata.misc.meta_table = lib_plist
            .get("public.openTypeMeta")
            .and_then(parse_meta_table_values);

        static_metadata.misc.unicode_variation_sequences = unicode_variation_sequences(&lib_plist)?;

        static_metadata.misc.feature_generation = feature_writers_from_lib(&self.designspace.lib)?;
        static_metadata.misc.decompose_components =
            decompose_components_from_lib(&self.designspace.lib);

        if let Some(gasp_records) = font_info_at_default.open_type_gasp_range_records.as_ref() {
            static_metadata.misc.gasp = gasp_records
                .iter()
                .map(|g| GaspRange {
                    range_max_ppem: g.range_max_ppem as u16,
                    range_gasp_behavior: GaspRangeBehavior::from_bits_truncate(
                        g.range_gasp_behavior
                            .iter()
                            .map(|b| 1u16 << (*b as u8))
                            .fold(0u16, |acc, e| acc | e),
                    ),
                })
                .collect();
        }
        static_metadata.variations = variations;

        context.preliminary_glyph_order.set(glyph_order);
        context.static_metadata.set(static_metadata);
        context
            .preliminary_gdef_categories
            .set(preliminary_gdef_categories);
        Ok(())
    }
}

fn selection_flags_implicit(font_info_at_default: &norad::FontInfo) -> SelectionFlags {
    // Implement ufo2ft's fallback mechanism:
    // 1. Fallback to `openTypeNamePreferredSubfamilyName` if it is one of
    //    `regular`, `bold`, `italic`, `bold italic`, otherwise fallback to
    //    `regular`.
    //    https://github.com/googlefonts/ufo2ft/blob/2f11b0ff84ef1f2494e54d1a7a15d92806d8337b/Lib/ufo2ft/fontInfoData.py#L76
    // 2. `openTypeNamePreferredSubfamilyName` has its own fallback to `styleName`.
    //    https://github.com/googlefonts/ufo2ft/blob/2f11b0ff84ef1f2494e54d1a7a15d92806d8337b/Lib/ufo2ft/fontInfoData.py#L192
    // FIXME: there are many other ufo2ft fallback mechanisms in that file,
    // should any other be implemented? Should there be a more general system to
    // implement the fallbacks?
    if let Some(style_map_style) = font_info_at_default.style_map_style_name.as_ref() {
        return match style_map_style {
            StyleMapStyle::Regular => SelectionFlags::REGULAR,
            StyleMapStyle::Bold => SelectionFlags::BOLD,
            StyleMapStyle::Italic => SelectionFlags::ITALIC,
            StyleMapStyle::BoldItalic => SelectionFlags::BOLD | SelectionFlags::ITALIC,
        };
    }
    match font_info_at_default
        .open_type_name_preferred_subfamily_name
        .as_deref()
        .or(font_info_at_default.style_name.as_deref())
        .map(str::trim)
        .map(str::to_lowercase)
        .as_deref()
    {
        Some("regular") => SelectionFlags::REGULAR,
        Some("italic") => SelectionFlags::ITALIC,
        Some("bold") => SelectionFlags::BOLD,
        Some("bold italic") => SelectionFlags::BOLD | SelectionFlags::ITALIC,
        _ => SelectionFlags::REGULAR,
    }
}

fn is_glyph_only(source: &norad::designspace::Source) -> bool {
    // Sources that use layer= specifically should not contribute metrics, only glyphs
    source.layer.is_some()
}

/// Whether a source declares any kerning at all (mirrors ufo2ft's
/// `not source.font.kerning`). Reads only the UFO's kerning, no glyphs.
fn source_has_kerning(ufo: &Ufo) -> Result<bool, Error> {
    let font = ufo.load(&DataRequest::none().kerning(true))?;
    Ok(!font.kerning.is_empty())
}

/// <https://unifiedfontobject.org/versions/ufo3/lib.plist/#publicunicodevariationsequences>
fn unicode_variation_sequences(
    lib_plist: &plist::Dictionary,
) -> Result<BTreeMap<u32, BTreeMap<u32, GlyphName>>, BadSource> {
    const KEY: &str = "public.unicodeVariationSequences";
    let Some(raw) = lib_plist.get(KEY) else {
        return Ok(Default::default());
    };
    let raw = raw
        .as_dictionary()
        .ok_or_else(|| BadSource::custom("lib.plist", format!("{KEY} isn't a dictionary")))?;

    let mut sequences: BTreeMap<u32, BTreeMap<u32, GlyphName>> = BTreeMap::new();
    for (selector, mappings) in raw {
        let (Ok(selector), Some(mappings)) =
            (u32::from_str_radix(selector, 16), mappings.as_dictionary())
        else {
            warn!("{KEY}: ignoring malformed entry for \"{selector}\"");
            continue;
        };
        for (codepoint, glyph_name) in mappings {
            let (Ok(codepoint), Some(glyph_name)) =
                (u32::from_str_radix(codepoint, 16), glyph_name.as_string())
            else {
                warn!("{KEY}: ignoring malformed entry for \"{selector:04X}\" \"{codepoint}\"");
                continue;
            };
            sequences
                .entry(selector)
                .or_default()
                .insert(codepoint, GlyphName::from(glyph_name));
        }
    }
    Ok(sequences)
}

fn parse_meta_table_values(plist: &plist::Value) -> Option<MetaTableValues> {
    let plist = plist.as_dictionary()?;
    let mut ret = MetaTableValues::default();
    for (key, value) in plist {
        match key.as_str() {
            "dlng" => ret.dlng = parse_meta_scriptlangtags(value).map(Into::into).collect(),
            "slng" => ret.slng = parse_meta_scriptlangtags(value).map(Into::into).collect(),
            other => log::warn!("unhandled meta table tag '{other}'"),
        }
    }
    if ret.dlng.len() + ret.slng.len() > 0 {
        Some(ret)
    } else {
        None
    }
}

fn parse_meta_scriptlangtags(plist: &plist::Value) -> impl Iterator<Item = &str> {
    plist
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|val| val.as_string())
        // although the spec[1] says that this should be an array of strs and each
        // str should be a scriptlangtag, in practice[2] it seems like it often
        // ends up stored as a single comma-separated list of scriptlangtag
        //
        // 1: https://unifiedfontobject.org/versions/ufo3/lib.plist/#publicopentypemeta
        // 2: https://github.com/aaronbell/LxgwWenkaiTC/blob/fe7a4b88e91a02c097d69ba/sources/LXGWWenKaiTC-Regular.ufo/lib.plist#L1798-L1808
        .flat_map(|s| s.split(','))
        .map(str::trim)
}

fn set_default_underline_pos(
    metrics: &mut GlobalMetricsBuilder,
    location: &NormalizedLocation,
    units_per_em: u16,
) {
    // ufo2ft default underline position differs from fontir/Glyphs.app's so
    // we override it here.
    // https://github.com/googlefonts/ufo2ft/blob/a421acc/Lib/ufo2ft/fontInfoData.py#L319-L322
    metrics.set_if_absent(
        GlobalMetric::UnderlinePosition,
        location.clone(),
        -0.075 * units_per_em as f64,
    );
}

fn populate_default_metrics(
    metrics: &mut GlobalMetricsBuilder,
    location: &NormalizedLocation,
    units_per_em: u16,
    x_height: Option<f64>,
    ascender: Option<f64>,
    descender: Option<f64>,
    italic_angle: Option<f64>,
) {
    set_default_underline_pos(metrics, location, units_per_em);
    metrics.populate_defaults(
        location,
        units_per_em,
        x_height,
        ascender,
        descender,
        italic_angle,
    );
}

pub fn to_ir_variations(
    rules: &designspace::Rules,
    lib: &Dictionary,
    axis_map: &fontdrasil::types::Axes,
    tags_by_name: &HashMap<&str, Tag>,
) -> Result<Option<VariableFeature>, Error> {
    //https://fonttools.readthedocs.io/en/latest/designspaceLib/xml.html#rules-element
    static FEATURE_VARS_FEATURE_TAG: &str = "com.github.fonttools.varLib.featureVarsFeatureTag";

    if rules.rules.is_empty() {
        return Ok(None);
    }

    let features = match lib.get(FEATURE_VARS_FEATURE_TAG) {
        Some(Value::String(tags)) => tags
            .split(',')
            .map(|tag| {
                Tag::from_str(tag).map_err(|cause| Error::InvalidTag {
                    raw_tag: tag.into(),
                    cause,
                })
            })
            .collect::<Result<_, _>>()?,
        Some(_) => {
            return Err(Error::InvalidEntry(
                "wrong type for lib key",
                FEATURE_VARS_FEATURE_TAG.to_string(),
            ));
        }
        //https://fonttools.readthedocs.io/en/latest/designspaceLib/xml.html#rules-element
        None => match rules.processing {
            designspace::RuleProcessing::First => vec![Tag::new(b"rvrn")],
            designspace::RuleProcessing::Last => vec![Tag::new(b"rclt")],
        },
    };

    let rules = rules
        .rules
        .iter()
        .map(|ds_rule| {
            Ok(Rule {
                conditions: ds_rule
                    .condition_sets
                    .iter()
                    .map(|ds_cond| to_ir_condition_set(ds_cond, axis_map, tags_by_name))
                    .collect::<Result<_, _>>()?,
                substitutions: ds_rule
                    .substitutions
                    .iter()
                    .map(|ds_sub| Substitution {
                        replace: ds_sub.name.as_str().into(),
                        with: ds_sub.with.as_str().into(),
                    })
                    .collect(),
            })
        })
        .collect::<Result<_, Error>>()?;

    Ok(Some(VariableFeature { features, rules }))
}

fn to_ir_condition_set(
    ds_cond: &designspace::ConditionSet,
    axis_map: &fontdrasil::types::Axes,
    tags_by_name: &HashMap<&str, Tag>,
) -> Result<ConditionSet, Error> {
    let to_ir_cond = |ds_cond: &designspace::Condition| -> Result<Condition, Error> {
        let tag = *tags_by_name
            .get(ds_cond.name.as_str())
            .ok_or_else(|| Error::UnknownEntry("axis name", ds_cond.name.clone()))?;
        if !axis_map.contains(&tag) {
            return Err(Error::UnknownEntry("axis", tag.to_string()));
        }
        let min = ds_cond.minimum.map(DesignCoord::new);
        let max = ds_cond.maximum.map(DesignCoord::new);
        if min.is_none() && max.is_none() {
            return Err(Error::InvalidEntry(
                "designspace condition",
                format!("'{}': one of min or max must be present", ds_cond.name),
            ));
        }
        Ok(Condition {
            axis: tag,
            min,
            max,
        })
    };
    ds_cond.conditions.iter().map(to_ir_cond).collect()
}

impl Work<Context, WorkId, Error> for GlobalMetricsWork {
    fn id(&self) -> WorkId {
        WorkId::GlobalMetrics
    }

    fn read_access(&self) -> Access<WorkId> {
        Access::Variant(WorkId::StaticMetadata)
    }

    #[tracing::instrument(name = "ufo2fontir::GlobalMetricsWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        debug!("Global metrics for {:#?}", self.designspace_or_ufo);
        let static_metadata = context.static_metadata.get();

        let font_infos = font_infos(
            &self.designspace_or_ufo,
            &self.ufos,
            &self.designspace,
            self.instance.as_deref(),
        )?;
        let master_locations =
            master_locations(&static_metadata.all_source_axes, &self.designspace.sources)?;

        let mut metrics = GlobalMetricsBuilder::new();

        for source in self
            .designspace
            .sources
            .iter()
            .filter(|s| !is_glyph_only(s))
        {
            let pos = master_locations.get(source.name.as_ref().unwrap()).unwrap();
            let font_info = font_infos.get(&source.filename).ok_or_else(|| {
                BadSource::new(
                    &self.ufos[&source.filename].path,
                    BadSourceKind::ExpectedFile,
                )
            })?;

            metrics.set_if_some(GlobalMetric::CapHeight, pos.clone(), font_info.cap_height);
            metrics.set_if_some(GlobalMetric::XHeight, pos.clone(), font_info.x_height);
            metrics.set_if_some(
                GlobalMetric::Os2TypoAscender,
                pos.clone(),
                font_info.open_type_os2_typo_ascender.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::Os2TypoDescender,
                pos.clone(),
                font_info.open_type_os2_typo_descender.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::Os2TypoLineGap,
                pos.clone(),
                font_info.open_type_os2_typo_line_gap.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::Os2WinAscent,
                pos.clone(),
                font_info.open_type_os2_win_ascent.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::Os2WinDescent,
                pos.clone(),
                font_info.open_type_os2_win_descent.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::StrikeoutPosition,
                pos.clone(),
                font_info.open_type_os2_strikeout_position.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::StrikeoutSize,
                pos.clone(),
                font_info.open_type_os2_strikeout_size.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::SubscriptXOffset,
                pos.clone(),
                font_info.open_type_os2_subscript_x_offset.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::SubscriptXSize,
                pos.clone(),
                font_info.open_type_os2_subscript_x_size.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::SubscriptYOffset,
                pos.clone(),
                font_info.open_type_os2_subscript_y_offset.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::SubscriptYSize,
                pos.clone(),
                font_info.open_type_os2_subscript_y_size.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::SuperscriptXOffset,
                pos.clone(),
                font_info
                    .open_type_os2_superscript_x_offset
                    .map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::SuperscriptXSize,
                pos.clone(),
                font_info.open_type_os2_superscript_x_size.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::SuperscriptYOffset,
                pos.clone(),
                font_info
                    .open_type_os2_superscript_y_offset
                    .map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::SuperscriptYSize,
                pos.clone(),
                font_info.open_type_os2_superscript_y_size.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::HheaAscender,
                pos.clone(),
                font_info.open_type_hhea_ascender.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::HheaDescender,
                pos.clone(),
                font_info.open_type_hhea_descender.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::HheaLineGap,
                pos.clone(),
                font_info.open_type_hhea_line_gap.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::CaretSlopeRise,
                pos.clone(),
                font_info.open_type_hhea_caret_slope_rise.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::CaretSlopeRun,
                pos.clone(),
                font_info.open_type_hhea_caret_slope_run.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::CaretOffset,
                pos.clone(),
                font_info.open_type_hhea_caret_offset.map(|v| v as f64),
            );
            metrics.set_if_some(
                GlobalMetric::UnderlineThickness,
                pos.clone(),
                font_info.postscript_underline_thickness,
            );
            metrics.set_if_some(
                GlobalMetric::UnderlinePosition,
                pos.clone(),
                font_info.postscript_underline_position,
            );
            metrics.set_if_some(
                GlobalMetric::VheaAscender,
                pos.clone(),
                font_info.open_type_vhea_vert_typo_ascender,
            );
            metrics.set_if_some(
                GlobalMetric::VheaDescender,
                pos.clone(),
                font_info.open_type_vhea_vert_typo_descender,
            );
            metrics.set_if_some(
                GlobalMetric::VheaLineGap,
                pos.clone(),
                font_info.open_type_vhea_vert_typo_line_gap,
            );
            metrics.set_if_some(
                GlobalMetric::VheaCaretSlopeRise,
                pos.clone(),
                font_info.open_type_vhea_caret_slope_rise,
            );
            metrics.set_if_some(
                GlobalMetric::VheaCaretSlopeRun,
                pos.clone(),
                font_info.open_type_vhea_caret_slope_run,
            );
            metrics.set_if_some(
                GlobalMetric::VheaCaretOffset,
                pos.clone(),
                font_info.open_type_vhea_caret_offset,
            );

            populate_default_metrics(
                &mut metrics,
                pos,
                static_metadata.units_per_em,
                font_info.x_height,
                font_info.ascender,
                font_info.descender,
                font_info.italic_angle,
            );
        }

        trace!("{metrics:#?}");
        context
            .global_metrics
            .set(metrics.build(&static_metadata.axes)?);
        Ok(())
    }
}

impl Work<Context, WorkId, Error> for FeatureWork {
    fn id(&self) -> WorkId {
        WorkId::Features
    }

    #[tracing::instrument(name = "ufo2fontir::FeatureWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        debug!("Features for {:#?}", self.designspace_or_ufo);

        context.features.set(group_fea_files(&self.fea_files)?);

        Ok(())
    }
}

/// Collapse the masters' fea files into one entry per distinct source.
///
/// Masters whose features are equivalent (see [`fea_files_identical`]) share an
/// entry, so the usual case - every master has the same features.fea - yields a
/// single source. `fea_files` must have the default master first.
fn group_fea_files(
    fea_files: &[(DesignLocation, FeaturesSource)],
) -> Result<FeatureSources, Error> {
    if fea_files.is_empty() {
        return Ok(FeatureSources::single(FeaturesSource::empty()));
    }

    let mut sources: Vec<MasterFeaSource> = Vec::new();
    for (location, fea_file) in fea_files {
        let mut group = None;
        for (i, other) in sources.iter().enumerate() {
            if fea_files_identical(&other.source, fea_file)? {
                group = Some(i);
                break;
            }
        }
        match group {
            Some(i) => sources[i].locations.push(location.clone()),
            None => sources.push(MasterFeaSource {
                source: fea_file.clone(),
                locations: vec![location.clone()],
            }),
        }
    }

    if sources.len() > 1 {
        debug!(
            "{} distinct feature files; they will be merged",
            sources.len()
        );
    }

    Ok(FeatureSources::new(sources))
}

/// Build the kern-group partition for a single source.
///
/// Keep only kern1/kern2 groups, prune members to the glyph order, and drop the
/// empties. The membership is this source's alone; sources in a designspace can
/// disagree on how glyphs are grouped, which the BE reconciles.
/// See <https://github.com/googlefonts/fontc/issues/339>.
fn kern_groups_from_norad(
    groups: &norad::Groups,
    glyph_order: &GlyphOrder,
) -> BTreeMap<KernGroup, BTreeSet<GlyphName>> {
    groups
        .iter()
        .filter_map(|(group_name, entries)| {
            KernGroup::from_group_name(group_name.as_str())
                .filter(|_| !entries.is_empty())
                .map(|name| (name, entries))
        })
        .filter_map(|(group_name, entries)| {
            let members: BTreeSet<_> = entries
                .iter()
                .filter_map(|glyph_name| {
                    let glyph_name = GlyphName::new(glyph_name.as_str());
                    if glyph_order.contains(&glyph_name) {
                        Some(glyph_name)
                    } else {
                        debug!(
                            "kern group '{group_name}' references non-existent glyph '{glyph_name}'; ignoring"
                        );
                        None
                    }
                })
                .collect();
            (!members.is_empty()).then_some((group_name, members))
        })
        .collect()
}

/// UFO specific behaviour for kern groups
trait KernGroupExt {
    fn from_group_name(name: &str) -> Option<KernGroup>;
}

impl KernGroupExt for KernGroup {
    fn from_group_name(name: &str) -> Option<KernGroup> {
        name.strip_prefix(UFO_KERN1_PREFIX)
            .map(|name| Self::Side1(name.into()))
            .or_else(|| {
                name.strip_prefix(UFO_KERN2_PREFIX)
                    .map(|name| Self::Side2(name.into()))
            })
    }
}

/// See <https://github.com/googlefonts/ufo2ft/blob/3e0563814cf541f7d8ca2bb7f6e446328e0e5e76/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L302-L357>
impl Work<Context, WorkId, Error> for KerningLocationsWork {
    fn id(&self) -> WorkId {
        WorkId::KerningLocations
    }

    fn read_access(&self) -> Access<WorkId> {
        AccessBuilder::new().variant(WorkId::StaticMetadata).build()
    }

    #[tracing::instrument(name = "ufo2fontir::KerningLocationsWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        debug!("Kerning groups for {:#?}", self.designspace_or_ufo);

        let static_metadata = context.static_metadata.get();
        let master_locations =
            master_locations(&static_metadata.all_source_axes, &self.designspace.sources)?;
        let (default_master_idx, _) = default_master(&self.designspace)?;

        let mut kerning_locations = KerningLocations::default();

        for (idx, source) in self
            .designspace
            .sources
            .iter()
            .enumerate()
            .filter(|(_, s)| !is_glyph_only(s))
        {
            // ufo2ft#995: keep the default source (it anchors the variation
            // model) and any source that kerns; drop non-default sources with no
            // kerning so the kern interpolates across them instead of being
            // pinned toward 0 there.
            if idx != default_master_idx && !source_has_kerning(&self.ufos[&source.filename])? {
                continue;
            }
            let pos = master_locations.get(source.name.as_ref().unwrap()).unwrap();
            kerning_locations.locations.insert(pos.clone());
        }

        context.kerning_locations.set(kerning_locations);
        Ok(())
    }
}

/// See <https://github.com/googlefonts/ufo2ft/blob/3e0563814cf541f7d8ca2bb7f6e446328e0e5e76/Lib/ufo2ft/featureWriters/kernFeatureWriter.py#L302-L357>
impl Work<Context, WorkId, Error> for KerningInstanceWork {
    fn id(&self) -> WorkId {
        WorkId::KernInstance(self.location.clone())
    }

    fn read_access(&self) -> Access<WorkId> {
        // No KerningLocations dependency: each instance loads its own source's
        // groups. Instances are still only spawned once KerningLocationsWork
        // completes -- workload.rs reacts to its success by creating one
        // KernInstance work per participating location.
        AccessBuilder::new()
            .variant(WorkId::StaticMetadata)
            .variant(WorkId::GlyphOrder)
            .build()
    }

    #[tracing::instrument(name = "ufo2fontir::KerningInstanceWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        debug!(
            "Kerning for {:#?} at {:?}",
            self.designspace_or_ufo, self.location
        );

        let static_metadata = context.static_metadata.get();
        let glyph_order = context.glyph_order.get();
        let master_locations =
            master_locations(&static_metadata.all_source_axes, &self.designspace.sources)?;

        // We know all the groups, read all the kerning
        let source = self
            .designspace
            .sources
            .iter()
            .find(|s| {
                !is_glyph_only(s)
                    && s.name.as_ref().and_then(|n| master_locations.get(n))
                        == Some(&self.location)
            })
            .ok_or_else(|| {
                Error::InvalidEntry(
                    "kerning location",
                    format!("no source found at location {:?}", self.location),
                )
            })?;

        // Load groups alongside kerning: norad's UFO2 @MMK_L_/@MMK_R_ ->
        // public.kern1./kern2. upconversion only fires when both are present,
        // and we need this source's own groups to resolve its kerning cascade.
        let request = DataRequest::none().kerning(true).groups(true);
        let mut font = self.ufos[&source.filename].load(&request)?;
        // An instance on a source other than the default has the default
        // source's groups, like everything that isn't interpolated
        if let Some(base) = self.instance.as_ref().and_then(|i| i.base.as_ref()) {
            font.groups = self.ufos[&base.filename].load(&request)?.groups;
        }

        // This source's own kern-group partition. Kerning references are
        // validated against it (and resolved against it in the BE), so a group
        // unique to this source is kept rather than dropped against a merged map.
        let source_groups = kern_groups_from_norad(&font.groups, glyph_order.as_ref());

        let resolve = |name: &norad::Name, group_prefix: &str| {
            if let Some(group_name) = KernGroup::from_group_name(name.as_str()) {
                if !name.starts_with(group_prefix) {
                    warn!("'{name}' should have prefix {group_prefix}; ignored");
                    return None;
                }
                if !source_groups.contains_key(&group_name) {
                    warn!("'{name}' is not a valid group name; ignored");
                    return None;
                }
                Some(KernSide::Group(group_name))
            } else {
                let glyph_name = GlyphName::from(name.as_str());
                if !glyph_order.contains(&glyph_name) {
                    warn!("'{name}' refers to a non-existent glyph; ignored");
                    return None;
                }
                Some(KernSide::Glyph(glyph_name))
            }
        };

        let mut kerns = KerningInstance {
            location: self.location.clone(),
            ..Default::default()
        };
        for (side1, side2, adjustment) in font.kerning.into_iter().flat_map(|(side1, kerns)| {
            kerns
                .into_iter()
                .map(move |(side2, adjustment)| (side1.clone(), side2, adjustment))
        }) {
            let (Some(side1), Some(side2)) = (
                resolve(&side1, UFO_KERN1_PREFIX),
                resolve(&side2, UFO_KERN2_PREFIX),
            ) else {
                warn!(
                    "{} kerning unable to resolve at least one of '{}', '{}'; ignoring",
                    source.name.as_ref().unwrap(),
                    side1.as_str(),
                    side2.as_str()
                );
                continue;
            };

            *kerns.kerns.entry((side1, side2)).or_default() = adjustment.into();
        }
        kerns.groups = source_groups;

        debug!("{:?} has {} kern entries", self.location, kerns.kerns.len());
        context.kerning_at.set(kerns);
        Ok(())
    }
}

#[derive(Debug)]
struct GlyphIrWork {
    glyph_name: GlyphName,
    export: bool,
    ufo_layers: HashMap<UfoLayer, Vec<DesignLocation>>,
    ufos: Ufos,
    default_ufo_layer: Option<UfoLayer>,
}

impl Work<Context, WorkId, Error> for GlyphIrWork {
    fn id(&self) -> WorkId {
        WorkId::Glyph(self.glyph_name.clone())
    }

    fn read_access(&self) -> Access<WorkId> {
        Access::Variant(WorkId::StaticMetadata)
    }

    fn write_access(&self) -> Access<WorkId> {
        AccessBuilder::new()
            .specific_instance(WorkId::Glyph(self.glyph_name.clone()))
            .specific_instance(WorkId::Anchor(self.glyph_name.clone()))
            .build()
    }

    fn also_completes(&self) -> Vec<WorkId> {
        vec![WorkId::Anchor(self.glyph_name.clone())]
    }

    #[tracing::instrument(name = "ufo2fontir::GlyphIrWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        trace!(
            "Generate glyph IR for {:?} from {:#?}",
            self.glyph_name, self.ufo_layers
        );
        let static_metadata = context.static_metadata.get();

        // Migrate ufo_layers into internal coordinates, default location first
        let mut glifs = Vec::new();
        for (ufo_layer, design_locations) in self.ufo_layers.iter() {
            let normalized_locations: Vec<NormalizedLocation> = design_locations
                .iter()
                .map(|dl| dl.to_normalized(&static_metadata.all_source_axes).unwrap())
                .collect();
            let glif = ufo_layer.resolve(&self.ufos)?;
            if normalized_locations.iter().any(|loc| loc.is_default()) {
                glifs.insert(0, (normalized_locations, glif));
            } else {
                glifs.push((normalized_locations, glif));
            }
        }

        let erase_open_corners = context.flags.contains(Flags::ERASE_OPEN_CORNERS);

        let mut ir_anchors = AnchorBuilder::new(self.glyph_name.clone());
        let mut glyph_ir = to_ir_glyph(
            self.glyph_name.clone(),
            self.export,
            erase_open_corners,
            &glifs,
            &mut ir_anchors,
        )?;
        if let Some(default_layer) = &self.default_ufo_layer {
            let (default_glyph, _) = default_layer.resolve(&self.ufos)?.load(&self.glyph_name)?;
            glyph_ir.codepoints = default_glyph
                .codepoints
                .iter()
                .map(|cp| cp as u32)
                .collect();
        }

        context.anchors.set(ir_anchors.build()?);
        context.glyphs.set(glyph_ir);
        Ok(())
    }
}

impl Work<Context, WorkId, Error> for ColorPaletteWork {
    fn id(&self) -> WorkId {
        WorkId::ColorPalettes
    }

    fn read_access(&self) -> Access<WorkId> {
        Access::None
    }

    fn write_access(&self) -> Access<WorkId> {
        Access::Variant(WorkId::ColorPalettes)
    }

    #[tracing::instrument(name = "ufo2fontir::ColorPaletteWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        let Some(raw_palettes) = self.lib.get(UFO2FT_COLOR_PALETTES) else {
            return Ok(());
        };
        let palettes = parse_color_palettes(raw_palettes)?;
        match ColorPalettes::new_preserving_indices(palettes) {
            Ok(Some(palettes)) => {
                context.colors.set(palettes);
                Ok(())
            }
            Ok(None) => Ok(()),
            Err(e) => Err(e),
        }
    }
}

impl Work<Context, WorkId, Error> for PaintGraphWork {
    fn id(&self) -> WorkId {
        WorkId::PaintGraph
    }

    fn read_access(&self) -> Access<WorkId> {
        AccessBuilder::new()
            .variant(WorkId::ColorPalettes)
            .variant(WorkId::PreliminaryGlyphOrder)
            .build()
    }

    fn write_access(&self) -> Access<WorkId> {
        Access::Variant(WorkId::PaintGraph)
    }

    #[tracing::instrument(name = "ufo2fontir::PaintGraphWork::exec", skip_all)]
    fn exec(&self, context: &Context) -> Result<(), Error> {
        let Some(raw_layers) = self.lib.get(UFO2FT_COLOR_LAYERS) else {
            // Clip boxes are only read while building COLR, as in ufo2ft.
            return Ok(());
        };
        let Some(palettes) = context.colors.try_get() else {
            // ufo2ft builds COLR only when colorPalettes is present too.
            warn!("{UFO2FT_COLOR_LAYERS} without {UFO2FT_COLOR_PALETTES}; skipping COLR");
            return Ok(());
        };
        let color_layers = parse_color_layers(
            raw_layers,
            &palettes,
            &context.preliminary_glyph_order.get(),
            self.lib.get(UFO2FT_COLR_CLIP_BOXES),
        )?;
        if !color_layers.base_glyphs.is_empty() {
            context.paint_graph.set(color_layers);
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use std::{
        collections::{HashMap, HashSet},
        io::Write,
        path::{Path, PathBuf},
    };

    use fontdrasil::{
        coords::{
            DesignCoord, DesignLocation, NormalizedCoord, NormalizedLocation, UserCoord,
            UserLocation,
        },
        orchestration::{Access, AccessBuilder},
        types::GlyphName,
        variations::Tent,
    };
    use fontir::{
        ir::{
            AnchorKind, Color, ColorReference, FeatureWriterMode, FeatureWriterSpec,
            GlobalMetricsInstance, GlyphOrder, KnownFeatureWriter, NameKey, Paint, PostscriptNames,
            test_helpers::Round2,
        },
        orchestration::{Context, Flags, WorkId},
        source::Source,
    };
    use norad::designspace;

    use pretty_assertions::assert_eq;
    use rstest::rstest;
    use write_fonts::types::NameId;

    use crate::{
        source::{font_infos, names},
        toir::to_design_location,
    };

    use super::*;

    #[test]
    fn fea_files_differing_only_by_trailing_newline_are_identical() {
        // https://github.com/.../Intel-One-Mono: two masters whose features.fea
        // differ only by a trailing newline must be treated as compatible (as
        // ufo2ft does, since it compares tokens and ignores whitespace).
        let tmp = tempfile::tempdir().unwrap();
        let f1 = tmp.path().join("a.fea");
        let f2 = tmp.path().join("b.fea");
        std::fs::write(&f1, "feature kern { pos a b -5; } kern;").unwrap();
        std::fs::write(&f2, "feature kern { pos a b -5; } kern;\n").unwrap();
        assert!(fea_files_identical(&fea_source(&f1), &fea_source(&f2)).unwrap());
    }

    #[test]
    fn fea_files_differing_only_by_comments_are_identical() {
        // comments don't affect the compiled features, so two masters that
        // differ only by comments must be treated as compatible (as ufo2ft,
        // which excludes comments from its token comparison).
        let tmp = tempfile::tempdir().unwrap();
        let f1 = tmp.path().join("a.fea");
        let f2 = tmp.path().join("b.fea");
        std::fs::write(&f1, "# master A\nfeature kern { pos a b -5; } kern;\n").unwrap();
        std::fs::write(&f2, "feature kern { pos a b -5; } kern; # note\n").unwrap();
        assert!(fea_files_identical(&fea_source(&f1), &fea_source(&f2)).unwrap());
    }

    #[test]
    fn fea_files_include_whitespace_and_relative_paths_normalized() {
        // `include (path)` with whitespace before the paren is valid FEA (the
        // old literal "include(" scan missed it), and two masters including the
        // same file via paths that resolve identically must compare equal.
        let tmp = tempfile::tempdir().unwrap();
        std::fs::write(
            tmp.path().join("shared.fea"),
            "feature liga { sub a b by c; } liga;\n",
        )
        .unwrap();
        let write_master = |name: &str, include: &str| {
            let ufo = tmp.path().join(name);
            std::fs::create_dir(&ufo).unwrap();
            let fea = ufo.join("features.fea");
            std::fs::write(&fea, include).unwrap();
            fea
        };
        let a = write_master("A.ufo", "include(../shared.fea)");
        let b = write_master("B.ufo", "include (../shared.fea)\n");
        assert!(fea_files_identical(&fea_source(&a), &fea_source(&b)).unwrap());
    }

    /// A features.fea at `path`, with includes resolving as they do for a UFO
    fn fea_source(path: &Path) -> FeaturesSource {
        let include_dir = path.parent().and_then(Path::parent).map(Path::to_path_buf);
        FeaturesSource::from_file(path.to_path_buf(), include_dir)
    }

    fn fea_sources(designspace: &str) -> FeatureSources {
        let source = DesignSpaceIrSource::new(&testdata_dir().join(designspace), None).unwrap();
        group_fea_files(&source.fea_files).unwrap()
    }

    fn fea_file(source: &MasterFeaSource) -> &Path {
        match &source.source {
            FeaturesSource::File { fea_file, .. } => fea_file,
            other => panic!("expected a file, got {other}"),
        }
    }

    #[test]
    fn no_fea_is_one_empty_source() {
        let sources = group_fea_files(&[]).unwrap();
        assert_eq!(sources.n_sources(), 1);
        assert_eq!(sources.default_source(), &FeaturesSource::Empty);
    }

    #[test]
    fn masters_sharing_fea_are_one_source() {
        // both masters have the same features.fea; we compile it once
        let sources = fea_sources("fea_include.designspace");
        assert_eq!(sources.n_sources(), 1);
        assert_eq!(
            sources.get(0).unwrap().locations,
            vec![
                DesignLocation::for_pos(&[("wght", 400.0)]),
                DesignLocation::for_pos(&[("wght", 700.0)]),
            ]
        );
    }

    #[test]
    fn equivalent_includes_at_different_depths_are_one_source() {
        // the masters sit at different depths so their include paths differ,
        // but they resolve to the same file: still one source
        let sources = fea_sources("fea_include_resolve.designspace");
        assert_eq!(sources.n_sources(), 1);
        assert_eq!(sources.get(0).unwrap().locations.len(), 2);
    }

    #[test]
    fn differing_master_fea_are_separate_sources_default_first() {
        let sources = fea_sources("variable_fea/VarFea.designspace");
        assert_eq!(sources.n_sources(), 2);
        let names = sources
            .iter()
            .map(|s| {
                fea_file(s)
                    .parent()
                    .and_then(|p| p.file_name())
                    .unwrap()
                    .to_str()
                    .unwrap()
                    .to_string()
            })
            .collect::<Vec<_>>();
        assert_eq!(names, vec!["VarFea-Regular.ufo", "VarFea-Bold.ufo"]);
        assert_eq!(
            sources.get(0).unwrap().locations,
            vec![DesignLocation::for_pos(&[("wght", 400.0)])]
        );
        assert_eq!(
            sources.get(1).unwrap().locations,
            vec![DesignLocation::for_pos(&[("wght", 700.0)])]
        );
    }

    macro_rules! plist_dict {
        ($($key:expr => $val:expr),* $(,)?) => {{
            let mut d = plist::Dictionary::new();
            $(d.insert($key.into(), $val.into());)*
            d
        }};
    }

    fn testdata_dir() -> PathBuf {
        let dir = Path::new("../resources/testdata");
        assert!(dir.is_dir());
        dir.to_path_buf()
    }

    fn ufo_dir(filename: &str) -> PathBuf {
        testdata_dir().join(filename)
    }

    fn glifs_for_layer(filename: &str, layer: Option<String>) -> Vec<PathBuf> {
        let source = designspace::Source {
            filename: filename.to_string(),
            layer,
            ..Default::default()
        };
        let layers = HashSet::from([source.layer.as_deref()]);
        let ufo = Ufo::open(ufo_dir(&source.filename), &layers).unwrap();
        let ufo_layer = UfoLayer::new(&ufo, &source).unwrap();
        let layer = ufo.reader.layer(&ufo_layer.layer).unwrap();
        layer
            .glyph_names()
            .map(|name| layer.path().join(layer.glyph_path(name).unwrap()))
            .collect()
    }

    #[test]
    pub fn glyphs_from_default_layer() {
        assert_eq!(
            vec![
                PathBuf::from("glyphs/bar.glif"),
                PathBuf::from("glyphs/plus.glif")
            ],
            glifs_for_layer("WghtVar-Regular.ufo", None)
        );
    }

    #[test]
    pub fn glyphs_from_specific_layer() {
        assert_eq!(
            vec![PathBuf::from("glyphs.{600}/bar.glif")],
            glifs_for_layer("WghtVar-Regular.ufo", Some("{600}".to_string()))
        );
    }

    fn load_designspace(name: &str) -> DesignSpaceIrSource {
        DesignSpaceIrSource::new(&testdata_dir().join(name), None).unwrap()
    }

    fn build_static_metadata(name: &str, flags: Flags) -> (impl Source + use<>, Context) {
        build_static_metadata_with(name, flags, |_| {})
    }

    fn build_static_metadata_with<F: FnOnce(&mut DesignSpaceIrSource)>(
        name: &str,
        flags: Flags,
        modify: F,
    ) -> (DesignSpaceIrSource, Context) {
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();
        let mut source = load_designspace(name);
        modify(&mut source);
        let context = Context::new_root(flags);
        let task_context = context.copy_for_work(
            Access::None,
            AccessBuilder::new()
                .variant(WorkId::StaticMetadata)
                .variant(WorkId::PreliminaryGlyphOrder)
                .variant(WorkId::PreliminaryGdefCategories)
                .build(),
        );
        source
            .create_static_metadata_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
        (source, context)
    }

    fn build_glyph_order(context: &Context) {
        let task_context = context.copy_for_work(
            Access::Variant(WorkId::PreliminaryGlyphOrder),
            Access::Variant(WorkId::GlyphOrder),
        );
        task_context
            .glyph_order
            .set((*task_context.preliminary_glyph_order.get()).clone());
    }

    fn build_global_metrics(name: &str) -> (impl Source + use<>, Context) {
        let (source, context) = build_static_metadata(name, Flags::default());
        let task_context = context.copy_for_work(
            Access::Variant(WorkId::StaticMetadata),
            Access::Variant(WorkId::GlobalMetrics),
        );
        source
            .create_global_metric_work()
            .unwrap()
            .exec(&task_context)
            .unwrap();
        (source, context)
    }

    fn build_kerning(name: &str) -> (impl Source + use<>, Context) {
        let (source, context) = build_static_metadata(name, Flags::default());

        // static metadata includes preliminary glyph order; just copy it to be the final one
        context
            .copy_for_work(
                Access::Variant(WorkId::PreliminaryGlyphOrder),
                Access::Variant(WorkId::GlyphOrder),
            )
            .glyph_order
            .set((*context.preliminary_glyph_order.get()).clone());

        let work = source.create_kerning_locations_ir_work().unwrap();
        work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
            .unwrap();

        for location in context.kerning_locations.get().locations.iter() {
            let work = source
                .create_kerning_instance_ir_work(location.clone())
                .unwrap();
            work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
                .unwrap();
        }

        (source, context)
    }

    fn build_glyphs(name: &str) -> (impl Source + use<>, Context) {
        let (source, context) = build_static_metadata(name, Flags::default());
        build_glyph_order(&context);

        let task_context = context.copy_for_work(Access::All, Access::All);
        source
            .create_glyph_ir_work()
            .unwrap()
            .into_iter()
            .for_each(|w| w.exec(&task_context).unwrap());

        (source, context)
    }

    fn load_wght_var() -> DesignSpaceIrSource {
        load_designspace("wght_var.designspace")
    }

    #[test]
    fn instances_are_all_the_instances() {
        let expected = ["Wght Var Regular", "Wght Var Bold"];
        assert_eq!(load_wght_var().instances(), expected);
        // selecting one, which cuts the designspace down to it, doesn't
        // change what's available
        let path = testdata_dir().join("wght_var.designspace");
        let source = DesignSpaceIrSource::new(&path, Some("Wght Var Bold")).unwrap();
        assert_eq!(source.instances(), expected);
    }

    fn add_design_location(
        add_to: &mut HashMap<UfoLayer, Vec<DesignLocation>>,
        ufo: &str,
        layer: &str,
        tag: Tag,
        pos: f64,
    ) {
        let mut loc = DesignLocation::new();
        loc.insert(tag, DesignCoord::new(pos));
        add_to
            .entry(UfoLayer {
                ufo: ufo.to_string(),
                layer: layer.to_string(),
            })
            .or_default()
            .push(loc);
    }

    #[test]
    pub fn create_work() {
        let ir_source = load_wght_var();

        let work = ir_source
            .create_work_for_one_glyph(&"bar".into(), true)
            .unwrap();

        let mut expected_ufo_layers = HashMap::new();
        add_design_location(
            &mut expected_ufo_layers,
            "WghtVar-Regular.ufo",
            "public.default",
            Tag::new(b"wght"),
            400.0,
        );
        add_design_location(
            &mut expected_ufo_layers,
            "WghtVar-Regular.ufo",
            "{600}",
            Tag::new(b"wght"),
            600.0,
        );
        add_design_location(
            &mut expected_ufo_layers,
            "WghtVar-Bold.ufo",
            "public.default",
            Tag::new(b"wght"),
            700.0,
        );
        assert_eq!(expected_ufo_layers, work.ufo_layers);
    }

    #[test]
    pub fn create_sparse_work() {
        let ir_source = load_wght_var();

        let work = ir_source
            .create_work_for_one_glyph(&"plus".into(), true)
            .unwrap();

        // Note there is NOT a glyphs.{600} version of plus
        let mut expected_ufo_layers = HashMap::new();
        add_design_location(
            &mut expected_ufo_layers,
            "WghtVar-Regular.ufo",
            "public.default",
            Tag::new(b"wght"),
            400.0,
        );
        add_design_location(
            &mut expected_ufo_layers,
            "WghtVar-Bold.ufo",
            "public.default",
            Tag::new(b"wght"),
            700.0,
        );
        assert_eq!(expected_ufo_layers, work.ufo_layers);
    }

    #[test]
    pub fn only_glyphs_present_in_default() {
        let source = load_wght_var();
        // bonus_bar is not present in the default master; should discard
        assert!(!source.glyphs.contains_key("bonus_bar"));
    }

    #[test]
    pub fn find_default_master() {
        let source = load_wght_var();
        let tag = Tag::new(b"wght");
        let mut loc = DesignLocation::new();
        loc.insert(tag, DesignCoord::new(400.0));
        let tags_by_name = HashMap::from([("Weight", tag)]);
        assert_eq!(
            loc,
            to_design_location(
                &tags_by_name,
                &default_master(&source.designspace).unwrap().1.location
            )
            .unwrap()
        );
    }

    #[test]
    pub fn builds_glyph_order_for_wght_var() {
        // Only WghtVar-Regular.ufo has a lib.plist, and it only lists a subset of glyphs
        // Should still work.
        let source = load_wght_var();
        let (_, default_master) = default_master(&source.designspace).unwrap();
        let lib_plist = source.ufos[&default_master.filename]
            .load(&DataRequest::none().lib(true))
            .unwrap()
            .lib;
        let go = glyph_order(
            &lib_plist,
            &HashSet::from(["bar".into(), "plus".into(), "an-imaginary-one".into()]),
        )
        .unwrap();
        // lib.plist specifies plus, so plus goes first and then the rest in alphabetical order
        let expected: GlyphOrder = ["plus", "an-imaginary-one", "bar"]
            .iter()
            .map(|s| (*s).into())
            .collect();
        assert_eq!(expected, go);
    }

    #[test]
    pub fn builds_default_glyph_order() {
        let go = glyph_order(
            &Default::default(),
            &HashSet::from([
                "bar".into(),
                "plus".into(),
                "an-imaginary-one".into(),
                ".notdef".into(),
            ]),
        )
        .unwrap();
        // no 'public.glyphOrder' in lib.plist, all glyphs in alphabetical order, except '.notdef'
        let expected: GlyphOrder = [".notdef", "an-imaginary-one", "bar", "plus"]
            .iter()
            .map(|s| (*s).into())
            .collect();
        assert_eq!(expected, go);
    }

    #[test]
    pub fn fetches_upem() {
        let source = load_wght_var();
        let font_infos = font_infos(
            &source.designspace_or_ufo,
            &source.ufos,
            &source.designspace,
            None,
        )
        .unwrap();
        assert_eq!(1000, units_per_em(font_infos.values()).unwrap());
    }

    #[test]
    pub fn ot_rounds_upem() {
        let source = load_designspace("float.designspace");
        let font_infos = font_infos(
            &source.designspace_or_ufo,
            &source.ufos,
            &source.designspace,
            None,
        )
        .unwrap();
        assert_eq!(
            256, // 255.5 rounded toward +infinity
            units_per_em(font_infos.values()).unwrap()
        );
    }

    #[test]
    pub fn default_names_for_minimal() {
        let source = load_designspace("float.designspace");
        let font_info = font_infos(
            &source.designspace_or_ufo,
            &source.ufos,
            &source.designspace,
            None,
        )
        .unwrap()
        .get(&String::from("Float-Regular.ufo"))
        .cloned()
        .unwrap();
        let mut names: Vec<_> = names(&font_info).unwrap().into_iter().collect();
        names.sort_by_key(|(id, v)| (id.name_id, v.clone()));

        assert_eq!(
            vec![
                (NameKey::new(NameId::FAMILY_NAME), String::from("New Font")),
                (
                    NameKey::new(NameId::SUBFAMILY_NAME),
                    String::from("Regular")
                ),
                (
                    NameKey::new(NameId::UNIQUE_ID),
                    String::from("0.000;    ;NewFont-Regular")
                ),
                (
                    NameKey::new(NameId::FULL_NAME),
                    String::from("New Font Regular")
                ),
                (
                    NameKey::new(NameId::VERSION_STRING),
                    String::from("Version 0.000")
                ),
                (
                    NameKey::new(NameId::POSTSCRIPT_NAME),
                    String::from("NewFont-Regular")
                ),
            ],
            names
        );
    }

    // <https://github.com/googlefonts/fontc/issues/188>
    #[test]
    fn name_records_keep_platform_encoding_and_language() {
        let source = load_designspace("fontinfo.designspace");
        let font_info = font_infos(
            &source.designspace_or_ufo,
            &source.ufos,
            &source.designspace,
            None,
        )
        .unwrap()
        .get(&String::from("FontInfo-Regular.ufo"))
        .cloned()
        .unwrap();
        let mut names: Vec<_> = names(&font_info).unwrap().into_iter().collect();
        names.sort();

        // The English names come from the fontinfo fields and their fallbacks,
        // the openTypeNameRecords are added under their own platform, encoding
        // and language. A record replaces a derived name only when all four ids
        // match, and the names derived from the family name (full name, the
        // dropped typographic family/subfamily) do not see the record.
        assert_eq!(
            vec![
                (
                    NameKey {
                        name_id: NameId::FAMILY_NAME,
                        platform_id: 1,
                        encoding_id: 0,
                        lang_id: 0,
                    },
                    String::from("Duck Duck Mac")
                ),
                (
                    NameKey::new(NameId::FAMILY_NAME),
                    String::from("Duck Duck Record")
                ),
                (
                    NameKey::new_with_lang(NameId::FAMILY_NAME, 0x412),
                    String::from("오리 오리")
                ),
                (
                    NameKey::new(NameId::SUBFAMILY_NAME),
                    String::from("Regular")
                ),
                (
                    NameKey::new(NameId::UNIQUE_ID),
                    String::from("0.000;RODS;DuckDuck-Regular")
                ),
                (
                    NameKey::new(NameId::FULL_NAME),
                    String::from("Duck Duck Regular")
                ),
                (
                    NameKey::new(NameId::VERSION_STRING),
                    String::from("Version 0.000")
                ),
                (
                    NameKey::new(NameId::POSTSCRIPT_NAME),
                    String::from("DuckDuck-Regular")
                ),
                (
                    NameKey::new_with_lang(NameId::DESIGNER, 0x412),
                    String::from("오리 디자이너")
                ),
                (
                    NameKey::new_with_lang(NameId::DESIGNER, 0x804),
                    String::from("鸭子设计师")
                ),
            ],
            names
        );
    }

    #[test]
    fn captures_global_metrics_from_ints() {
        let (_, context) = build_global_metrics("static.designspace");
        let static_metadata = &context.static_metadata.get();
        let default_metrics = context
            .global_metrics
            .get()
            .at(static_metadata.default_location());
        assert_eq!(
            (720.0, 510.0),
            (
                default_metrics.cap_height.into_inner(),
                default_metrics.x_height.into_inner()
            ),
        );
    }

    #[test]
    fn captures_global_metrics_from_floats() {
        let (_, context) = build_global_metrics("float.designspace");
        let static_metadata = &context.static_metadata.get();
        let default_metrics = context
            .global_metrics
            .get()
            .at(static_metadata.default_location());
        assert_eq!(
            // rounded from 755.25 and -174.5 at source location as fontmake does
            (755.0, -174.0),
            (
                default_metrics.ascender.into_inner(),
                default_metrics.descender.into_inner()
            ),
        );
    }

    #[test]
    fn captures_os2_properties() {
        let (_, context) = build_static_metadata("fontinfo.designspace", Flags::default());
        assert_eq!(
            Tag::new(b"RODS"),
            context.static_metadata.get().misc.vendor_id
        );
    }

    #[test]
    fn captures_global_metrics() {
        let (_, context) = build_global_metrics("fontinfo.designspace");
        let static_metadata = &context.static_metadata.get();
        let default_metrics = context
            .global_metrics
            .get()
            .at(static_metadata.default_location());
        assert_eq!(
            GlobalMetricsInstance {
                pos: static_metadata.default_location().clone(),
                ascender: 737.0.into(),
                descender: (-42.0).into(),
                caret_slope_rise: 1000.0.into(),
                cap_height: 702.0.into(),
                x_height: 501.0.into(),
                subscript_x_size: 650.0.into(),
                subscript_y_size: 600.0.into(),
                subscript_y_offset: 75.0.into(),
                superscript_x_size: 650.0.into(),
                superscript_y_size: 600.0.into(),
                superscript_y_offset: 350.0.into(),
                strikeout_position: 301.0.into(), // rounded from 300.6 at source location as fontmake does
                strikeout_size: 50.0.into(),
                os2_typo_ascender: 1193.0.into(),
                os2_typo_descender: (-289.0).into(),
                os2_typo_line_gap: 42.0.into(),
                os2_win_ascent: 1325.0.into(),
                os2_win_descent: 377.0.into(),
                hhea_ascender: 1194.0.into(),
                hhea_descender: (-290.0).into(),
                hhea_line_gap: 43.0.into(),
                vhea_caret_slope_run: 1.0.into(),
                underline_thickness: 50.0.into(),
                underline_position: (-75.0).into(),
                ..Default::default()
            },
            default_metrics.round2()
        );
    }

    fn only_coord(loc: &NormalizedLocation) -> NormalizedCoord {
        assert_eq!(1, loc.axis_tags().count());
        *loc.iter().next().unwrap().1
    }

    // Was tripping up on wght_var having two <source> with the same filename, different name and xvalue
    #[test]
    fn global_locations() {
        let (_, context) = build_static_metadata("wght_var.designspace", Flags::default());
        let static_metadata = &context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();

        assert_eq!(
            vec![
                (UserCoord::new(400.0), NormalizedCoord::new(0.0)),
                // this intermediate/sparse layer location is omitted from the global model
                // because it only contributes glyphs, not metrics or kerning
                // (UserCoord::new(600.0), NormalizedCoord::new(0.6666667,)),
                (UserCoord::new(700.0), NormalizedCoord::new(1.0)),
            ],
            static_metadata
                .variation_model
                .locations()
                .map(|loc| (only_coord(loc).to_user(&wght.converter), only_coord(loc)))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn no_metrics_for_glyph_only_sources() {
        let (_, context) = build_global_metrics("wght_var.designspace");
        let static_metadata = &context.static_metadata.get();
        let wght = static_metadata.axes.get(&Tag::new(b"wght")).unwrap();
        let global_metrics = context.global_metrics.get();

        let metric_locations = global_metrics
            .iter()
            .flat_map(|(.., values)| values)
            .map(|(region, _deltas)| region)
            .map(|region| region.get(&wght.tag).unwrap())
            .collect::<HashSet<_>>();

        // Note there are *not* metrics at (600, 0.67)
        assert_eq!(
            [
                &Tent::zeroes(),
                &Tent::new(
                    NormalizedCoord::default(),
                    NormalizedCoord::MAX,
                    NormalizedCoord::MAX
                )
            ]
            .into_iter()
            .collect::<HashSet<_>>(),
            metric_locations
        );
    }

    #[test]
    fn non_default_kernless_source_skipped_from_variation() {
        // ufo2ft#995 port: KernlessMid has 3 masters; the middle Medium master
        // (non-default) has no kerning, so it must NOT add a kern variation
        // location -- otherwise the class kern hollows toward 0 there instead of
        // interpolating across. Regular (the default) and Bold kern, Medium does
        // not, so exactly those two locations survive.
        let (_, context) = build_kerning("KernlessMid.designspace");
        let kerning = context.kerning_locations.get();
        assert_eq!(
            kerning.locations.len(),
            2,
            "the kernless non-default Medium master should be skipped"
        );
    }

    // UFO2 sources use @MMK_L_X/@MMK_R_X group naming instead of public.kern1.X/public.kern2.X.
    // norad's upconversion only fires when groups are loaded alongside kerning, so we must
    // request both. Regression test for https://github.com/googlefonts/fontc/issues/XXXX
    // (Fanwood Text: group kern pairs silently dropped for UFO2 sources).
    #[test]
    fn ufo2_mmk_kerning_groups_upconverted() {
        let (_, context) = build_kerning("ufo2_kern.designspace");

        let location = NormalizedLocation::for_pos(&[("wght", 0.0)]);
        let kern_instance = context
            .kerning_at
            .get(&fontir::orchestration::WorkId::KernInstance(location));

        // @MMK_L_A and @MMK_R_V should be upconverted to public.kern1.A / public.kern2.V
        let mut groups: Vec<_> = kern_instance
            .groups
            .iter()
            .map(|(name, entries)| {
                let mut entries: Vec<_> = entries.iter().map(|e| e.as_str()).collect();
                entries.sort();
                (name.clone(), entries)
            })
            .collect();
        groups.sort();

        assert_eq!(
            groups,
            vec![
                (KernGroup::Side1("A".into()), vec!["bar", "plus"]),
                (KernGroup::Side2("V".into()), vec!["bar"]),
            ],
            "UFO2 @MMK_L_/@MMK_R_ groups should be upconverted to public.kern1./kern2. names"
        );

        // Verify the group-to-group kern pair is present in the kerning instance
        let group_pairs: Vec<_> = kern_instance
            .kerns
            .iter()
            .filter(|((l, r), _)| l.is_group() && r.is_group())
            .collect();
        assert_eq!(
            group_pairs.len(),
            1,
            "Expected one group-to-group kern pair from @MMK_L_A/@MMK_R_V"
        );
    }

    fn copy_dir(src: &Path, dst: &Path) {
        std::fs::create_dir_all(dst).unwrap();
        for entry in std::fs::read_dir(src).unwrap() {
            let entry = entry.unwrap();
            let dst = dst.join(entry.file_name());
            if entry.path().is_dir() {
                copy_dir(&entry.path(), &dst);
            } else {
                std::fs::copy(entry.path(), &dst).unwrap();
            }
        }
    }

    // #636 used to drop kerning referencing this master's own name for a
    // same-membership group (#2063 pinned that); each source's kerning now
    // resolves against its own groups, so the pair survives under the
    // source's own name and the BE reconciles the naming across masters (#339)
    #[test]
    fn kerning_against_renamed_group_is_kept() {
        let tmp = tempfile::tempdir().unwrap();
        for ufo in ["WghtVar-Regular.ufo", "WghtVar-Bold.ufo"] {
            copy_dir(&testdata_dir().join(ufo), &tmp.path().join(ufo));
        }
        let designspace = tmp.path().join("wght_var.designspace");
        std::fs::copy(testdata_dir().join("wght_var.designspace"), &designspace).unwrap();
        // Bold kerns bar against the_WrOng_name, its own name for the group
        // the default master calls correct_name (see WghtVar-Bold groups.plist)
        std::fs::write(
            tmp.path().join("WghtVar-Bold.ufo/kerning.plist"),
            r#"<?xml version='1.0' encoding='UTF-8'?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
  <dict>
    <key>bar</key>
    <dict>
      <key>bar</key>
      <integer>-200</integer>
    </dict>
    <key>public.kern1.the_WrOng_name</key>
    <dict>
      <key>bar</key>
      <integer>-100</integer>
    </dict>
  </dict>
</plist>
"#,
        )
        .unwrap();

        let (_, context) = build_kerning(designspace.to_str().unwrap());
        let bold = context
            .kerning_at
            .get(&fontir::orchestration::WorkId::KernInstance(
                NormalizedLocation::for_pos(&[("wght", 1.0)]),
            ));
        assert_eq!(
            bold.kerns.keys().cloned().collect::<Vec<_>>(),
            vec![
                (KernSide::Glyph("bar".into()), KernSide::Glyph("bar".into())),
                (
                    KernSide::Group(KernGroup::Side1("the_WrOng_name".into())),
                    KernSide::Glyph("bar".into())
                ),
            ],
        );
    }

    /// All files under `dir`, recursively, sorted for deterministic zip order.
    fn walk_files(dir: &Path) -> Vec<PathBuf> {
        let mut files = Vec::new();
        for entry in std::fs::read_dir(dir).unwrap() {
            let path = entry.unwrap().path();
            if path.is_dir() {
                files.extend(walk_files(&path));
            } else {
                files.push(path);
            }
        }
        files.sort();
        files
    }

    /// Zip `ufo_dir` (e.g. `.../Foo.ufo`) into `dest_dir/Foo.ufoz`.
    ///
    /// Entries are nested under a single `Foo.ufo/` root directory, as the UFO
    /// spec requires.
    fn zip_ufo(ufo_dir: &Path, dest_dir: &Path) -> PathBuf {
        let ufo_name = ufo_dir.file_name().unwrap().to_str().unwrap();
        let stem = ufo_dir.file_stem().unwrap().to_str().unwrap();
        let dest = dest_dir.join(format!("{stem}.ufoz"));
        let mut writer = zip::ZipWriter::new(std::fs::File::create(&dest).unwrap());
        let opts = zip::write::SimpleFileOptions::default()
            .compression_method(zip::CompressionMethod::Deflated);
        for entry in walk_files(ufo_dir) {
            let rel = entry.strip_prefix(ufo_dir).unwrap();
            let zip_name = format!("{ufo_name}/{}", rel.to_string_lossy());
            writer.start_file(zip_name, opts).unwrap();
            writer.write_all(&std::fs::read(&entry).unwrap()).unwrap();
        }
        writer.finish().unwrap();
        dest
    }

    /// A copy of `wght_var.designspace` in a tempdir with `WghtVar-Regular.ufo`
    /// replaced by a `.ufoz` of the same content; `WghtVar-Bold.ufo` stays a
    /// directory. Returns the tempdir (kept alive for the caller) and the
    /// designspace path.
    fn zipped_wght_var_designspace() -> (tempfile::TempDir, PathBuf) {
        let tmp = tempfile::tempdir().unwrap();
        copy_dir(
            &testdata_dir().join("WghtVar-Bold.ufo"),
            &tmp.path().join("WghtVar-Bold.ufo"),
        );
        zip_ufo(&testdata_dir().join("WghtVar-Regular.ufo"), tmp.path());
        let designspace = tmp.path().join("wght_var.designspace");
        std::fs::write(
            &designspace,
            std::fs::read_to_string(testdata_dir().join("wght_var.designspace"))
                .unwrap()
                .replace(
                    r#"filename="WghtVar-Regular.ufo""#,
                    r#"filename="WghtVar-Regular.ufoz""#,
                ),
        )
        .unwrap();
        (tmp, designspace)
    }

    #[test]
    fn zipped_designspace_glyphs_match_directory() {
        let (_tmp, designspace) = zipped_wght_var_designspace();
        let (_, zipped) = build_glyphs(designspace.to_str().unwrap());
        let (_, dir) = build_glyphs("wght_var.designspace");
        for name in ["bar", "plus"] {
            assert_eq!(
                zipped.glyphs.get(&WorkId::Glyph(name.into())),
                dir.glyphs.get(&WorkId::Glyph(name.into())),
                "{name}"
            );
        }
    }

    #[test]
    fn zipped_designspace_static_metadata_matches_directory() {
        let (_tmp, designspace) = zipped_wght_var_designspace();
        let (_, zipped) = build_glyphs(designspace.to_str().unwrap());
        let (_, dir) = build_glyphs("wght_var.designspace");
        assert_eq!(zipped.static_metadata.get(), dir.static_metadata.get());
        assert_eq!(zipped.glyph_order.get(), dir.glyph_order.get());
    }

    #[test]
    fn zipped_designspace_kerning_matches_directory() {
        let (_tmp, designspace) = zipped_wght_var_designspace();
        let (_, zipped) = build_kerning(designspace.to_str().unwrap());
        let (_, dir) = build_kerning("wght_var.designspace");
        assert_eq!(zipped.kerning_locations.get(), dir.kerning_locations.get());
        for location in zipped.kerning_locations.get().locations.iter() {
            assert_eq!(
                zipped
                    .kerning_at
                    .get(&WorkId::KernInstance(location.clone())),
                dir.kerning_at.get(&WorkId::KernInstance(location.clone())),
                "{location:?}"
            );
        }
    }

    #[test]
    fn bare_ufoz_glyphs_match_directory() {
        let tmp = tempfile::tempdir().unwrap();
        let ufoz = zip_ufo(&testdata_dir().join("WghtVar-Regular.ufo"), tmp.path());
        let (_, zipped) = build_glyphs(ufoz.to_str().unwrap());
        let (_, dir) = build_glyphs("WghtVar-Regular.ufo");
        for name in ["bar", "plus"] {
            assert_eq!(
                zipped.glyphs.get(&WorkId::Glyph(name.into())),
                dir.glyphs.get(&WorkId::Glyph(name.into())),
                "{name}"
            );
        }
    }

    #[test]
    fn zipped_master_fea_groups_with_directory_master() {
        let tmp = tempfile::tempdir().unwrap();
        let fea_dir = tmp.path().join("fea_include_ufo");
        copy_dir(&testdata_dir().join("fea_include_ufo"), &fea_dir);
        zip_ufo(&fea_dir.join("FeaInc-Regular.ufo"), &fea_dir);
        let designspace = tmp.path().join("fea_include.designspace");
        std::fs::write(
            &designspace,
            std::fs::read_to_string(testdata_dir().join("fea_include.designspace"))
                .unwrap()
                .replace(
                    r#"filename="fea_include_ufo/FeaInc-Regular.ufo""#,
                    r#"filename="fea_include_ufo/FeaInc-Regular.ufoz""#,
                ),
        )
        .unwrap();

        let source = DesignSpaceIrSource::new(&designspace, None).unwrap();
        let sources = group_fea_files(&source.fea_files).unwrap();
        assert_eq!(sources.n_sources(), 1);
        assert_eq!(sources.get(0).unwrap().locations.len(), 2);

        assert!(
            matches!(
                &source.fea_files[0].1,
                FeaturesSource::Memory { include_dir, .. } if include_dir.as_deref() == Some(fea_dir.as_path())
            ),
            "zipped master should be a Memory source, got {:?}",
            source.fea_files[0].1
        );
        assert!(
            matches!(&source.fea_files[1].1, FeaturesSource::File { .. }),
            "directory master should be a File source, got {:?}",
            source.fea_files[1].1
        );
    }

    #[test]
    fn captures_anchors() {
        let base_name = "A".into();
        let mark_name = "macroncomb".into();
        let (_, context) = build_glyphs("designspace_from_glyphs/WghtVar_Anchors.designspace");

        let base = context.anchors.get(&WorkId::Anchor(base_name));
        let mark = context.anchors.get(&WorkId::Anchor(mark_name));

        assert_eq!(
            vec![AnchorKind::Base("top".into())],
            base.anchors
                .iter()
                .map(|a| a.kind.clone())
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![AnchorKind::Mark("top".into())],
            mark.anchors
                .iter()
                .map(|a| a.kind.clone())
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn postscript_names_happy_path() {
        // Given
        let lib_plist = {
            let mut outer = plist::Dictionary::new();
            let mut inner = plist::Dictionary::new();
            inner.extend([
                (String::from("foo"), String::from("bar").into()),
                (String::from("baz"), String::from("qux").into()),
                (String::from("lorem"), String::from("ipsum").into()),
            ]);
            outer.insert(String::from("public.postscriptNames"), inner.into());
            outer
        };

        // When
        let postscript_names =
            postscript_names(&lib_plist).expect("postscript names should be parsed");

        // Then
        assert_eq!(
            postscript_names,
            Some(HashMap::from_iter([
                (GlyphName::from("foo"), GlyphName::from("bar")),
                (GlyphName::from("baz"), GlyphName::from("qux")),
                (GlyphName::from("lorem"), GlyphName::from("ipsum")),
            ])),
        );
    }

    #[test]
    fn postscript_names_not_dictionary() {
        // Given
        let lib_plist = {
            let mut outer = plist::Dictionary::new();
            outer.insert(
                String::from("public.postscriptNames"),
                plist::Value::Boolean(false),
            );
            outer
        };

        // When
        let err = postscript_names(&lib_plist).expect_err("postscript names should fail");

        // Then
        assert!(
            matches!(err.kind, BadSourceKind::Custom(_)),
            "incorrect error variant"
        );
    }

    #[test]
    fn postscript_names_drop_duplicates() {
        // Given
        let lib_plist = {
            let mut outer = plist::Dictionary::new();
            let mut inner = plist::Dictionary::new();
            inner.extend([
                (String::from("foo"), String::from("bar").into()),
                (String::from("foo"), String::from("qux").into()),
                (String::from("lorem"), String::from("ipsum").into()),
            ]);
            outer.insert(String::from("public.postscriptNames"), inner.into());
            outer
        };

        // When
        let postscript_names =
            postscript_names(&lib_plist).expect("postscript names should be parsed");

        // Then
        assert_eq!(
            postscript_names,
            Some(HashMap::from_iter([
                (GlyphName::from("foo"), GlyphName::from("qux")),
                (GlyphName::from("lorem"), GlyphName::from("ipsum")),
            ])),
        );
    }

    #[test]
    fn postscript_names_drops_non_strings() {
        // Given
        let lib_plist = {
            let mut outer = plist::Dictionary::new();
            let mut inner = plist::Dictionary::new();
            inner.extend([
                (String::from("foo"), String::from("bar").into()),
                (String::from("baz"), 12f32.into()),
                (String::from("lorem"), true.into()),
            ]);
            outer.insert(String::from("public.postscriptNames"), inner.into());
            outer
        };

        // When
        let postscript_names =
            postscript_names(&lib_plist).expect("postscript names should be parsed");

        // Then
        assert_eq!(
            postscript_names,
            Some(HashMap::from_iter([(
                GlyphName::from("foo"),
                GlyphName::from("bar")
            )])),
        );
    }

    #[test]
    fn postscript_names_allows_duplicate_values() {
        // Given
        let lib_plist = {
            let mut outer = plist::Dictionary::new();
            let mut inner = plist::Dictionary::new();
            inner.extend([
                (String::from("foo"), String::from("bar").into()),
                (String::from("baz"), String::from("bar").into()),
                (String::from("lorem"), String::from("bar").into()),
            ]);
            outer.insert(String::from("public.postscriptNames"), inner.into());
            outer
        };

        // When
        let postscript_names =
            postscript_names(&lib_plist).expect("postscript names should be parsed");

        // Then
        assert_eq!(
            postscript_names,
            Some(HashMap::from_iter([
                (GlyphName::from("foo"), GlyphName::from("bar")),
                (GlyphName::from("baz"), GlyphName::from("bar")),
                (GlyphName::from("lorem"), GlyphName::from("bar")),
            ])),
        );
    }

    #[test]
    fn no_postscript_names() {
        let lib_plist = plist::Dictionary::new();
        assert!(postscript_names(&lib_plist).is_ok());
        assert!(postscript_names(&lib_plist).unwrap().is_none());
    }

    #[test]
    fn empty_postscript_names() {
        let mut lib_plist = plist::Dictionary::new();
        lib_plist.insert(
            String::from("public.postscriptNames"),
            plist::Dictionary::new().into(),
        );
        assert!(postscript_names(&lib_plist).unwrap().is_none());
    }

    #[test]
    fn static_metadata_loads_postscript_names() {
        let (_, context) = build_static_metadata(
            "designspace_from_glyphs/WghtVar.designspace",
            Flags::default(),
        );
        let static_metadata = context.static_metadata.get();

        assert_eq!(
            static_metadata.postscript_names,
            Some(PostscriptNames::from_iter([(
                GlyphName::from("manual-component"),
                GlyphName::from("manualcomponent")
            )])),
        );
    }

    // https://github.com/googlefonts/fontc/issues/1649
    #[test]
    fn static_metadata_instances_located_by_uservalue() {
        let (_, context) =
            build_static_metadata("mapping_instance_uservalue.designspace", Flags::default());
        let static_metadata = context.static_metadata.get();

        // uservalue 500 goes through the wght map (400..700 -> 0..100) and back;
        // width is omitted from the location so it takes the axis default
        assert_eq!(
            static_metadata
                .named_instances
                .iter()
                .map(|ni| (ni.name.as_str(), ni.location.clone()))
                .collect::<Vec<_>>(),
            vec![(
                "Medium",
                UserLocation::from(vec![
                    (Tag::new(b"wght"), UserCoord::new(500.0)),
                    (Tag::new(b"wdth"), UserCoord::new(100.0)),
                ])
            )]
        );
    }

    #[test]
    fn static_metadata_skips_instances_outside_axis_range() {
        let (_, context) =
            build_static_metadata("instance_out_of_range.designspace", Flags::default());
        let static_metadata = context.static_metadata.get();

        // "Extrapolated" sits at wght=2000 on a 400..700 axis and is dropped, as in fontmake
        assert_eq!(
            static_metadata
                .named_instances
                .iter()
                .map(|ni| ni.name.as_str())
                .collect::<Vec<_>>(),
            vec!["Regular"]
        );
    }

    #[test]
    fn static_metadata_disable_postscript_names() {
        let no_production_names = Flags::default() - Flags::PRODUCTION_NAMES;
        let (_, context) = build_static_metadata(
            "designspace_from_glyphs/WghtVar.designspace",
            no_production_names,
        );

        let static_metadata = context.static_metadata.get();
        assert!(static_metadata.postscript_names.is_none());
    }

    #[test]
    fn reads_skip_export_glyphs() {
        let (_, context) = build_glyphs("designspace_from_glyphs/WghtVar_NoExport.designspace");
        let is_export = |name: &str| {
            context
                .glyphs
                .get(&WorkId::Glyph(name.into()))
                .emit_to_binary
        };
        assert_eq!(
            vec![true, false, true],
            vec![
                is_export("manual-component"),
                is_export("hyphen"),
                is_export("space"),
            ]
        );
    }

    fn assert_fs_type(src: &str, expected: u16) {
        let (_, context) = build_static_metadata(src, Flags::default());
        let static_metadata = context.static_metadata.get();
        assert_eq!(Some(expected), static_metadata.misc.fs_type);
    }

    #[test]
    fn default_fs_type() {
        assert_fs_type("wght_var.designspace", 1 << 2);
    }

    #[test]
    fn obeys_explicit_fs_type() {
        assert_fs_type("MVAR.designspace", 1 << 3);
    }

    #[test]
    fn default_panose() {
        let (_, context) = build_static_metadata("static.designspace", Flags::default());

        let static_metadata = context.static_metadata.get();
        assert_eq!(None, static_metadata.misc.panose);
    }

    // <https://github.com/googlefonts/fontc/issues/1026>
    #[test]
    fn obeys_explicit_panose() {
        let (_, context) = build_static_metadata("wght_var.designspace", Flags::default());

        let static_metadata = context.static_metadata.get();
        let expected: Panose = [2_u8, 11, 5, 2, 4, 5, 4, 2, 2, 4].into();
        assert_eq!(Some(expected), static_metadata.misc.panose);
    }

    #[test]
    fn parse_meta_table_values() {
        let (_, context) = build_static_metadata("MetaTable.ufo", Flags::default());
        let static_meta = context.static_metadata.get();
        let meta_table = static_meta.misc.meta_table.as_ref().unwrap();
        assert_eq!(meta_table.dlng, ["en-latn", "fr-latn", "nl-Latn"]);
        assert_eq!(meta_table.slng, ["Latn", "Cyrl"]);
    }

    #[test]
    fn unicode_variation_sequences_from_lib() {
        let (_, context) = build_static_metadata("UnicodeVariationSequences.ufo", Flags::default());
        let static_metadata = context.static_metadata.get();
        let sequences = static_metadata
            .misc
            .unicode_variation_sequences
            .iter()
            .flat_map(|(selector, mappings)| {
                mappings
                    .iter()
                    .map(|(codepoint, name)| (*selector, *codepoint, name.as_str()))
            })
            .collect::<Vec<_>>();
        assert_eq!(
            sequences,
            vec![
                (0xFE00, 0x7C, "bar.uv001"),
                (0xFE0E, 0x1F170, "u1F170.text"),
                (0xFE0F, 0x2B, "plus"),
                (0xFE0F, 0x7C, "bar"),
                (0xFE0F, 0x1F170, "u1F170"),
                (0xE0100, 0x20, "space"),
            ]
        );
    }

    #[test]
    fn ignore_empty_meta_table_values() {
        let mut plist = plist::Dictionary::new();
        plist.insert(
            "public.openTypeMeta".into(),
            plist::Value::Array(Default::default()),
        );

        assert!(super::parse_meta_table_values(&plist::Value::Dictionary(plist)).is_none())
    }

    fn fixed_pitch_of(name: &str) -> Option<bool> {
        let (_, context) = build_static_metadata(name, Flags::default());
        let static_metadata = context.static_metadata.get();
        static_metadata.misc.is_fixed_pitch
    }

    #[test]
    fn allow_whitespace_vendor_id() {
        let fixture_ufo = testdata_dir().join("empty-vendorid.ufo");
        // I don't want to have separate files for every possible test case,
        // so we'll modify + save the original one.
        for vendor_id in ["", " ", "    ", " \t "] {
            let tmp = tempfile::tempdir().unwrap();
            let tmp_ufo = tmp.path().join("empty-vendorid.ufo");
            let mut font = norad::Font::load(&fixture_ufo).unwrap();
            font.font_info.open_type_os2_vendor_id = Some(vendor_id.to_string());
            font.save(&tmp_ufo).unwrap();

            let source = DesignSpaceIrSource::new(&tmp_ufo, None).unwrap();
            let context = Context::new_root(Flags::default());
            let task_context = context.copy_for_work(
                Access::None,
                AccessBuilder::new()
                    .variant(WorkId::StaticMetadata)
                    .variant(WorkId::PreliminaryGlyphOrder)
                    .variant(WorkId::PreliminaryGdefCategories)
                    .build(),
            );
            source
                .create_static_metadata_work()
                .unwrap()
                .exec(&task_context)
                .unwrap();

            assert_eq!(
                context.static_metadata.get().misc.vendor_id.as_ref(),
                fontir::ir::DEFAULT_VENDOR_ID.as_bytes(),
                "expected {vendor_id:?} to be treated as empty vendor ID"
            );
        }
    }

    #[test]
    fn fixed_pitch_on() {
        assert_eq!(Some(true), fixed_pitch_of("FixedPitch.designspace"));
    }

    #[test]
    fn fixed_pitch_off() {
        assert_eq!(None, fixed_pitch_of("wght_var.designspace"));
    }

    #[test]
    fn basic_feature_variations() {
        let (_, context) =
            build_static_metadata("dspace_rules/Basic.designspace", Flags::default());
        let variations = context.static_metadata.get().variations.clone().unwrap();
        assert_eq!(variations.features, [Tag::new(b"rvrn")]);
        assert_eq!(variations.rules.len(), 2);
        let condition = &variations.rules[0].conditions[0][0];
        assert_eq!(condition.axis, "wght");
        assert_eq!(condition.min.unwrap(), 550.0);
        assert_eq!(condition.max.unwrap(), 700.0);
    }

    #[test]
    fn rclt_feature_variations() {
        let (_, context) = build_static_metadata("dspace_rules/Last.designspace", Flags::default());
        let variations = context.static_metadata.get().variations.clone().unwrap();
        assert_eq!(variations.features, [Tag::new(b"rclt")]);
    }

    #[test]
    fn custom_feature_variations() {
        let (_, context) =
            build_static_metadata("dspace_rules/CustomFeatures.designspace", Flags::default());
        let variations = context.static_metadata.get().variations.clone().unwrap();
        assert_eq!(
            variations.features,
            [Tag::new(b"derp"), Tag::new(b"merp"), Tag::new(b"burp")]
        );
    }

    #[test]
    fn merge_plist_smoke_test() {
        let base = r#"
<?xml version='1.0' encoding='UTF-8'?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
  <dict>
    <key>conflict</key>
    <integer>20</integer>
  </dict>
</plist>"#;

        let child = r#"
<?xml version='1.0' encoding='UTF-8'?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
  <dict>
    <key>conflict</key>
    <integer>404</integer>
    <key>newkey</key>
    <integer>1</integer>
  </dict>
</plist>"#;

        let mut base = plist::from_bytes::<Value>(base.as_bytes())
            .unwrap()
            .into_dictionary()
            .unwrap();
        let child = plist::from_bytes::<Value>(child.as_bytes())
            .unwrap()
            .into_dictionary()
            .unwrap();

        merge_default_master_lib_into_designspace_lib(&mut base, child, false);
        assert_eq!(
            base.get("conflict").unwrap().as_unsigned_integer().unwrap(),
            20
        );
        assert_eq!(base.get("newkey").unwrap().as_signed_integer(), Some(1));
    }

    #[rstest]
    #[case::no_fallback(
        Some(StyleMapStyle::Italic),
        Some("Bold"),
        Some("Bold"),
        SelectionFlags::ITALIC
    )]
    #[case::fallback_1_preferred(
        None,
        Some("Bold Italic"),
        Some("Bold"),
        SelectionFlags::BOLD | SelectionFlags::ITALIC,
    )]
    #[case::fallback_2_style_name_is_ribbi(None, None, Some("Bold"), SelectionFlags::BOLD)]
    #[case::fallback_2_style_name_not_ribbi(None, None, Some("Chiseled"), SelectionFlags::REGULAR)]
    #[case::default(None, None, None, SelectionFlags::REGULAR)]
    fn test_selection_flags_implicit(
        #[case] style_map_style_name: Option<StyleMapStyle>,
        #[case] open_type_name_preferred_subfamily_name: Option<&str>,
        #[case] style_name: Option<&str>,
        #[case] expected_flags: SelectionFlags,
    ) {
        let font_info = norad::FontInfo {
            style_map_style_name,
            open_type_name_preferred_subfamily_name: open_type_name_preferred_subfamily_name
                .map(String::from),
            style_name: style_name.map(String::from),
            ..Default::default()
        };
        assert_eq!(selection_flags_implicit(&font_info), expected_flags);
    }

    fn build_color(name: &str) -> (impl Source + use<>, Context) {
        let (source, context) = build_static_metadata(name, Flags::default());

        // Run color palette work
        let work = source.create_color_palette_work().unwrap();
        work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
            .unwrap();

        // Run paint graph work
        let work = source.create_color_glyphs_work().unwrap();
        work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
            .unwrap();

        (source, context)
    }

    #[test]
    fn colrv0_from_ufo() {
        let (_, context) = build_color("COLRv0-var/COLRv0-Regular.ufo");

        // Verify palettes were parsed
        let palettes = context
            .colors
            .try_get()
            .expect("should have color palettes");
        assert_eq!(palettes.palettes.len(), 1, "expected 1 palette");
        assert_eq!(palettes.palettes[0].len(), 2, "expected 2 colors");
        // Red: (1.0, 0.0, 0.0, 1.0) => (255, 0, 0, 255)
        assert_eq!(
            palettes.palettes[0][0],
            Color {
                r: 255,
                g: 0,
                b: 0,
                a: 255
            },
        );
        // Blue: (0.0, 0.0, 1.0, 1.0) => (0, 0, 255, 255)
        assert_eq!(
            palettes.palettes[0][1],
            Color {
                r: 0,
                g: 0,
                b: 255,
                a: 255
            },
        );

        // Verify paint graph was created
        let paint_graph = context
            .paint_graph
            .try_get()
            .expect("should have paint graph");
        assert_eq!(paint_graph.base_glyphs.len(), 1, "expected 1 base glyph");
        assert!(
            paint_graph.base_glyphs.contains_key(&GlyphName::from("a")),
            "expected base glyph 'a'"
        );

        // Verify the paint structure: Layers([Glyph(a.color0, Solid(red)), Glyph(a.color1, Solid(blue))])
        let paint = &paint_graph.base_glyphs[&GlyphName::from("a")];
        match paint {
            Paint::Layers(layers) => {
                assert_eq!(layers.len(), 2, "expected 2 layers");
                match &layers[0] {
                    Paint::Glyph(g) => {
                        assert_eq!(g.name, GlyphName::from("a.color0"));
                        match &g.paint {
                            Paint::Solid(s) => {
                                assert_eq!(s.color, ColorReference::PaletteIndex(0));
                            }
                            other => panic!("expected Solid paint, got {other:?}"),
                        }
                    }
                    other => panic!("expected Glyph paint, got {other:?}"),
                }
                match &layers[1] {
                    Paint::Glyph(g) => {
                        assert_eq!(g.name, GlyphName::from("a.color1"));
                        match &g.paint {
                            Paint::Solid(s) => {
                                assert_eq!(s.color, ColorReference::PaletteIndex(1));
                            }
                            other => panic!("expected Solid paint, got {other:?}"),
                        }
                    }
                    other => panic!("expected Glyph paint, got {other:?}"),
                }
            }
            other => panic!("expected Layers paint, got {other:?}"),
        }
    }

    #[test]
    fn no_color_from_ufo_without_color_data() {
        let (_, context) = build_color("FixedPitch.ufo");

        // No color data should be produced
        assert!(
            context.colors.try_get().is_none(),
            "should not have palettes"
        );
        assert!(
            context.paint_graph.try_get().is_none(),
            "should not have paint graph"
        );
    }

    // ufo2ft builds COLR and CPAL only when both lib keys are present.
    #[test]
    fn color_layers_without_palettes_skip_colr() {
        let (source, context) = build_static_metadata_with(
            "COLRv0-var/COLRv0-Regular.ufo",
            Flags::default(),
            |source| {
                Arc::make_mut(&mut source.designspace)
                    .lib
                    .remove(UFO2FT_COLOR_PALETTES);
            },
        );
        let work = source.create_color_palette_work().unwrap();
        work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
            .unwrap();
        let work = source.create_color_glyphs_work().unwrap();
        work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
            .unwrap();
        assert!(context.paint_graph.try_get().is_none());
    }

    // ufo2ft reads clip boxes only while building COLR, so a stray key is never looked at.
    #[test]
    fn clip_boxes_without_color_layers_are_ignored() {
        let (source, context) = build_static_metadata_with(
            "COLRv0-var/COLRv0-Regular.ufo",
            Flags::default(),
            |source| {
                let lib = &mut Arc::make_mut(&mut source.designspace).lib;
                lib.remove(UFO2FT_COLOR_LAYERS);
                lib.insert(
                    UFO2FT_COLR_CLIP_BOXES.into(),
                    plist::Value::String("not even a list".into()),
                );
            },
        );
        let work = source.create_color_palette_work().unwrap();
        work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
            .unwrap();
        let work = source.create_color_glyphs_work().unwrap();
        work.exec(&context.copy_for_work(work.read_access(), work.write_access()))
            .unwrap();
        assert!(context.paint_graph.try_get().is_none());
    }

    #[test]
    fn colrv0_multi_palette() {
        let (_, context) = build_color("COLRv0-multi-palette.ufo");

        let palettes = context
            .colors
            .try_get()
            .expect("should have color palettes");
        assert_eq!(palettes.palettes.len(), 2, "expected 2 palettes");
        // Palette 0: red, blue
        assert_eq!(palettes.palettes[0].len(), 2);
        assert_eq!(
            palettes.palettes[0][0],
            Color {
                r: 255,
                g: 0,
                b: 0,
                a: 255
            }
        );
        assert_eq!(
            palettes.palettes[0][1],
            Color {
                r: 0,
                g: 0,
                b: 255,
                a: 255
            }
        );
        // Palette 1: green, yellow
        assert_eq!(palettes.palettes[1].len(), 2);
        assert_eq!(
            palettes.palettes[1][0],
            Color {
                r: 0,
                g: 255,
                b: 0,
                a: 255
            }
        );
        assert_eq!(
            palettes.palettes[1][1],
            Color {
                r: 255,
                g: 255,
                b: 0,
                a: 255
            }
        );

        let paint_graph = context
            .paint_graph
            .try_get()
            .expect("should have paint graph");
        assert_eq!(paint_graph.base_glyphs.len(), 2, "expected 2 base glyphs");

        // "a" has 2 layers -> Paint::Layers
        let paint_a = &paint_graph.base_glyphs[&GlyphName::from("a")];
        assert!(
            matches!(paint_a, Paint::Layers(_)),
            "expected Layers for 'a'"
        );

        // "b" has 1 layer -> Paint::Glyph (not wrapped in Layers)
        let paint_b = &paint_graph.base_glyphs[&GlyphName::from("b")];
        match paint_b {
            Paint::Glyph(g) => {
                assert_eq!(g.name, GlyphName::from("b.color0"));
                match &g.paint {
                    Paint::Solid(s) => {
                        // Keep the UFO palette index, regardless of duplicate colors.
                        assert_eq!(s.color, ColorReference::PaletteIndex(0));
                    }
                    other => panic!("expected Solid paint, got {other:?}"),
                }
            }
            other => panic!("expected Glyph paint for single-layer 'b', got {other:?}"),
        }
    }

    // https://github.com/googlefonts/fontc/issues/1900
    #[test]
    fn decompose_transformed_components_filter_sets_flag() {
        let source = load_designspace("DecomposeTransformed.ufo");
        assert!(
            source
                .compilation_flags()
                .contains(Flags::DECOMPOSE_TRANSFORMED_COMPONENTS),
            "decomposeTransformedComponents in lib.plist should set DECOMPOSE_TRANSFORMED_COMPONENTS flag"
        );
    }

    fn ufo2ft_filters(filter: plist::Dictionary) -> plist::Dictionary {
        plist_dict! {
            UFO2FT_FILTERS => Value::Array(vec![
                plist_dict! { "name" => "flattenComponents" }.into(),
                filter.into(),
            ]),
        }
    }

    fn glyph_list(names: &[&str]) -> Value {
        Value::Array(names.iter().map(|n| Value::from(*n)).collect())
    }

    #[test]
    fn decompose_components_filter_scope() {
        let unscoped = ufo2ft_filters(plist_dict! { "name" => "decomposeComponents" });
        assert_eq!(
            decompose_components_from_lib(&unscoped),
            Some(FilterScope::All)
        );

        let include = ufo2ft_filters(plist_dict! {
            "name" => "decomposeComponents",
            "pre" => true,
            "include" => glyph_list(&["Aacute", "Agrave"]),
        });
        assert_eq!(
            decompose_components_from_lib(&include),
            Some(FilterScope::Include(
                ["Aacute", "Agrave"].map(GlyphName::from).into()
            ))
        );

        let exclude = ufo2ft_filters(plist_dict! {
            "name" => "decomposeComponents",
            "exclude" => glyph_list(&["Aacute"]),
        });
        assert_eq!(
            decompose_components_from_lib(&exclude),
            Some(FilterScope::Exclude(["Aacute"].map(GlyphName::from).into()))
        );
    }

    #[test]
    fn malformed_decompose_components_filter_is_ignored() {
        let absent = ufo2ft_filters(plist_dict! { "name" => "propagateAnchors" });
        assert_eq!(decompose_components_from_lib(&absent), None);

        let both = ufo2ft_filters(plist_dict! {
            "name" => "decomposeComponents",
            "include" => glyph_list(&["Aacute"]),
            "exclude" => glyph_list(&["Agrave"]),
        });
        assert_eq!(decompose_components_from_lib(&both), None);

        let not_a_list = ufo2ft_filters(plist_dict! {
            "name" => "decomposeComponents",
            "include" => "Aacute",
        });
        assert_eq!(decompose_components_from_lib(&not_a_list), None);
    }

    #[test]
    fn glyph_categories_from_plist() {
        let categories = plist_dict! {
            "A" => "base",
            "f_i" => "ligature",
            "acutecomb" => "mark",
            "dotlessi" => "component",
            "space" => "unassigned",
        };
        let dict = plist_dict! {
            "public.openTypeCategories" => plist::Value::from(categories),
        };

        let result = glyph_categories(&dict).unwrap();
        assert_eq!(result.get(&GlyphName::new("A")), Some(&GlyphClassDef::Base));
        assert_eq!(
            result.get(&GlyphName::new("f_i")),
            Some(&GlyphClassDef::Ligature)
        );
        assert_eq!(
            result.get(&GlyphName::new("acutecomb")),
            Some(&GlyphClassDef::Mark)
        );
        assert_eq!(
            result.get(&GlyphName::new("dotlessi")),
            Some(&GlyphClassDef::Component)
        );
        // "unassigned" is valid but produces no entry
        assert_eq!(result.get(&GlyphName::new("space")), None);
        assert_eq!(result.len(), 4);
    }

    #[test]
    fn glyph_categories_missing_key_returns_empty() {
        let dict = plist::Dictionary::new();
        let result = glyph_categories(&dict).unwrap();
        assert!(result.is_empty());
    }

    #[test]
    fn glyph_categories_non_dict_value_is_error() {
        let dict = plist_dict! { "public.openTypeCategories" => "oops" };
        assert!(glyph_categories(&dict).is_err());
    }

    #[test]
    fn preliminary_categories_from_glyphdata() {
        use glyphs_reader::glyphdata::{Category, GlyphData, Subcategory};

        // Verify our assumptions about GlyphData.xml classifications
        let gd = GlyphData::new(None);
        let acute = gd.query("acutecomb", None).unwrap();
        assert_eq!(acute.category, Category::Mark);
        assert_eq!(acute.subcategory, Some(Subcategory::Nonspacing));

        let fi = gd.query("f_i", None).unwrap();
        assert_eq!(fi.subcategory, Some(Subcategory::Ligature));

        // "acute" is Mark/Spacing -- has its own advance width, not a combining mark.
        // GlyphData still classifies it as Mark category, so it should appear in
        // mark_category_glyphs but NOT in categories (only Nonspacing/SpacingCombining
        // get GlyphClassDef::Mark).
        let acute_spacing = gd.query("acute", None).unwrap();
        assert_eq!(acute_spacing.category, Category::Mark);
        assert_eq!(acute_spacing.subcategory, Some(Subcategory::Spacing));

        let a_query = gd.query("A", None).unwrap();
        assert_eq!(a_query.category, Category::Letter);

        // Now test the function itself
        let names: HashSet<GlyphName> = ["acutecomb", "gravecomb", "acute", "f_i", "A", "space"]
            .iter()
            .map(|n| GlyphName::new(*n))
            .collect();

        let result = preliminary_gdef_categories_from_glyphdata(&names);

        assert!(result.infer_from_anchors);
        assert_eq!(
            result.categories.get(&GlyphName::new("acutecomb")),
            Some(&GlyphClassDef::Mark)
        );
        assert_eq!(
            result.categories.get(&GlyphName::new("gravecomb")),
            Some(&GlyphClassDef::Mark)
        );
        assert_eq!(
            result.categories.get(&GlyphName::new("f_i")),
            Some(&GlyphClassDef::Ligature)
        );
        // Base glyphs are NOT assigned here; inferred later from anchors
        assert_eq!(result.categories.get(&GlyphName::new("A")), None);
        assert_eq!(result.categories.get(&GlyphName::new("space")), None);

        assert!(
            result
                .mark_category_glyphs
                .contains(&GlyphName::new("acutecomb"))
        );
        assert!(
            result
                .mark_category_glyphs
                .contains(&GlyphName::new("gravecomb"))
        );
        // "acute" is Mark/Spacing: in mark_category_glyphs but not in categories
        assert!(
            result
                .mark_category_glyphs
                .contains(&GlyphName::new("acute"))
        );
        assert_eq!(result.categories.get(&GlyphName::new("acute")), None);
        assert!(!result.mark_category_glyphs.contains(&GlyphName::new("A")));
    }

    #[test]
    fn reads_categories_from_designspace_lib() {
        let (_, context) =
            build_static_metadata_with("wght_var.designspace", Flags::default(), |source| {
                let ds = Arc::get_mut(&mut source.designspace).unwrap();
                let categories = plist_dict! { "bar" => "base", "plus" => "ligature" };
                ds.lib
                    .insert("public.openTypeCategories".into(), categories.into());
            });
        let cats = context.preliminary_gdef_categories.get();
        assert!(!cats.infer_from_anchors);
        assert_eq!(
            cats.categories.get(&GlyphName::new("bar")),
            Some(&GlyphClassDef::Base)
        );
        assert_eq!(
            cats.categories.get(&GlyphName::new("plus")),
            Some(&GlyphClassDef::Ligature)
        );
    }

    #[test]
    fn no_categories_without_propagate_anchors() {
        // wght_var has no openTypeCategories and no propagateAnchors
        let (_, context) = build_static_metadata("wght_var.designspace", Flags::default());
        let cats = context.preliminary_gdef_categories.get();
        assert!(cats.categories.is_empty());
        assert!(!cats.infer_from_anchors);
    }

    #[test]
    fn infers_categories_from_glyphdata_with_propagate_anchors() {
        // wght_var has no openTypeCategories; with PROPAGATE_ANCHORS flag,
        // should infer from GlyphData.xml
        let (_, context) = build_static_metadata("wght_var.designspace", Flags::PROPAGATE_ANCHORS);
        let cats = context.preliminary_gdef_categories.get();
        assert!(cats.infer_from_anchors);
        // wght_var has glyphs "bar" and "plus" -- neither is a mark or ligature,
        // so categories will be empty but infer_from_anchors is still true
        assert!(cats.categories.is_empty());
    }

    fn feature_writers_of(
        source_name: &str,
        entries: Vec<Value>,
    ) -> Option<Vec<FeatureWriterSpec>> {
        let (_, context) = build_static_metadata_with(source_name, Flags::default(), |source| {
            let ds = Arc::get_mut(&mut source.designspace).unwrap();
            ds.lib
                .insert(FEATURE_WRITERS_LIB_KEY.into(), Value::Array(entries));
        });
        context
            .static_metadata
            .get()
            .misc
            .feature_generation
            .clone()
    }

    #[test]
    fn reads_feature_writers_from_designspace_lib() {
        let entry = plist_dict! {
            "class" => "KernFeatureWriter",
            "options" => plist_dict! { "mode" => "skip" },
        };
        let writers = feature_writers_of("wght_var.designspace", vec![entry.into()]).unwrap();
        assert_eq!(
            writers,
            vec![FeatureWriterSpec {
                writer: KnownFeatureWriter::Kern,
                mode: FeatureWriterMode::Skip,
                features: None,
            }]
        );
    }

    #[test]
    fn malformed_feature_writer_entry_is_dropped() {
        // The unknown class drops with a warning; the valid entry still applies.
        let bad = plist_dict! { "class" => "BogusWriter" };
        let good = plist_dict! { "class" => "CursFeatureWriter" };
        let writers =
            feature_writers_of("wght_var.designspace", vec![bad.into(), good.into()]).unwrap();
        assert_eq!(
            writers,
            vec![FeatureWriterSpec {
                writer: KnownFeatureWriter::Curs,
                mode: FeatureWriterMode::Skip,
                features: None,
            }]
        );
    }

    #[test]
    fn empty_feature_writers_list_is_some_empty() {
        assert_eq!(
            feature_writers_of("wght_var.designspace", vec![]),
            Some(vec![])
        );
    }

    /// Build static metadata with the featureWriters lib key set to `value`,
    /// returning the work result so error cases can be asserted.
    fn static_metadata_with_feature_writers(value: Value) -> Result<(), Error> {
        let mut source = load_designspace("wght_var.designspace");
        let ds = Arc::get_mut(&mut source.designspace).unwrap();
        ds.lib.insert(FEATURE_WRITERS_LIB_KEY.into(), value);
        let context = Context::new_root(Flags::default());
        let task_context = context.copy_for_work(
            Access::None,
            AccessBuilder::new()
                .variant(WorkId::StaticMetadata)
                .variant(WorkId::PreliminaryGlyphOrder)
                .variant(WorkId::PreliminaryGdefCategories)
                .build(),
        );
        source
            .create_static_metadata_work()
            .unwrap()
            .exec(&task_context)
    }

    #[test]
    fn non_list_feature_writers_is_error() {
        // ufo2ft would iterate-and-drop, silently building a featureless font;
        // fontc refuses instead. Never a fallback to the built-in defaults.
        let result = static_metadata_with_feature_writers(Value::String("nonsense".into()));
        assert!(matches!(result, Err(Error::UnsupportedFeatureWriters(_))));
    }

    #[test]
    fn non_string_feature_writer_module_is_error() {
        // ufo2ft would fail the import and drop the entry; fontc refuses.
        let entry = plist_dict! {
            "class" => "KernFeatureWriter",
            "module" => 123i64,
        };
        let result = static_metadata_with_feature_writers(Value::Array(vec![entry.into()]));
        assert!(matches!(result, Err(Error::UnsupportedFeatureWriters(_))));
    }

    #[test]
    fn duplicate_feature_writers_is_error() {
        // ufo2ft runs every entry in order; fontc keeps one settings slot per
        // writer, so it refuses rather than silently keeping only the last.
        let first = plist_dict! { "class" => "KernFeatureWriter" };
        let second = plist_dict! { "class" => "KernFeatureWriter" };
        let result =
            static_metadata_with_feature_writers(Value::Array(vec![first.into(), second.into()]));
        assert!(matches!(result, Err(Error::UnsupportedFeatureWriters(_))));
    }

    #[test]
    fn absent_feature_writers_key_is_none() {
        let (_, context) = build_static_metadata("wght_var.designspace", Flags::default());
        assert_eq!(context.static_metadata.get().misc.feature_generation, None);
    }

    #[test]
    fn unsupported_feature_writer_option_is_error() {
        let _ = tracing_subscriber::fmt().with_test_writer().try_init();
        let entry = plist_dict! {
            "class" => "KernFeatureWriter",
            "options" => plist_dict! { "quantization" => 2i64 },
        };
        let result = static_metadata_with_feature_writers(Value::Array(vec![entry.into()]));
        assert!(matches!(result, Err(Error::UnsupportedFeatureWriters(_))));
    }

    #[test]
    fn reads_feature_writers_from_ufo_lib() {
        // The default master's UFO lib is merged into the designspace lib, so a
        // key set only in a raw .ufo's lib.plist is still read.
        let (_, context) = build_static_metadata("FeatureWriters.ufo", Flags::default());
        assert_eq!(
            context.static_metadata.get().misc.feature_generation,
            Some(vec![FeatureWriterSpec {
                writer: KnownFeatureWriter::Kern,
                mode: FeatureWriterMode::Skip,
                features: None,
            }])
        );
    }

    // --instance: fontinfo layering and instance selection, checked against
    // `fontmake -i -o ufo` (ufo2ft's instantiator plus glyphsLib's
    // apply_instance_data_to_ufo) on the same inputs; in their own module for
    // the fixtures they share
    mod instance {
        use super::*;
        use norad::fontinfo::StyleMapStyle;
        use pretty_assertions::assert_eq;

        const AXES: &str = r#"
  <axes>
    <axis tag="wght" name="Weight" minimum="100" default="400" maximum="900">
      <map input="100" output="10"/><map input="400" output="40"/><map input="900" output="90"/>
    </axis>
    <axis tag="wdth" name="Width" minimum="75" default="100" maximum="100"/>
    <axis tag="slnt" name="Slant" minimum="-10" default="0" maximum="0"/>
  </axes>"#;

        /// A designspace in a temp dir with one source, `Src.ufo`, whose
        /// fontinfo sets instance-specific attributes
        fn write(dir: &Path, sources: &str, instances: &str, lib: &str) -> PathBuf {
            let mut font = norad::Font::default();
            let info = &mut font.font_info;
            info.family_name = Some("Src Family".into());
            info.style_name = Some("Src Style".into());
            info.postscript_font_name = Some("SrcPS-Name".into());
            info.style_map_family_name = Some("Src Map Family".into());
            info.style_map_style_name = Some(StyleMapStyle::Italic);
            info.open_type_name_unique_id = Some("SRC-UNIQUE".into());
            info.open_type_name_designer = Some("Src Designer".into());
            info.open_type_os2_weight_class = Some(500);
            info.open_type_os2_width_class = Some(norad::fontinfo::Os2WidthClass::Condensed);
            info.open_type_os2_type = Some(vec![0]);
            info.postscript_underline_position = Some(norad::fontinfo::IntegerOrFloat::from(-75.0));
            info.italic_angle = Some(norad::fontinfo::IntegerOrFloat::from(-5.0));
            info.units_per_em =
                Some(norad::fontinfo::NonNegativeIntegerOrFloat::try_from(1000.0).unwrap());
            font.save(dir.join("Src.ufo")).unwrap();
            let path = dir.join("test.designspace");
            std::fs::write(
                &path,
                format!(
                    "<?xml version='1.0' encoding='UTF-8'?>\n<designspace format=\"5.0\">{AXES}\n  <sources>{sources}</sources>\n  <instances>{instances}</instances>\n{lib}</designspace>\n"
                ),
            )
            .unwrap();
            path
        }

        const SOURCE: &str = r#"<source filename="Src.ufo" name="Regular"><location><dimension name="Weight" xvalue="40"/><dimension name="Width" xvalue="100"/><dimension name="Slant" xvalue="0"/></location></source>"#;
        const INSTANCES: &str = r#"
    <instance name="AtDefault" familyname="Inst Family" stylename="Regular"><location><dimension name="Weight" uservalue="400"/></location></instance>
    <instance name="OffDefault" familyname="Inst Family" stylename="Bold" postscriptfontname="InstPS-Bold" stylemapfamilyname="Inst Map" stylemapstylename="Bold">
      <location><dimension name="Weight" uservalue="700.7"/><dimension name="Width" uservalue="80"/><dimension name="Slant" uservalue="-10"/></location>
      <stylename xml:lang="de">Fett</stylename><familyname xml:lang="de">Inst Familie</familyname>
    </instance>
    <instance name="WithLib" familyname="Inst Family" stylename="Medium"><location><dimension name="Weight" uservalue="500"/></location>
      <lib><dict><key>public.fontInfo</key><dict><key>openTypeOS2WeightClass</key><integer>650</integer><key>openTypeNameDesigner</key><string>Lib Designer</string></dict></dict></lib>
    </instance>"#;
        const ROOT_LIB: &str = r#"<lib><dict><key>public.fontInfo</key><dict><key>openTypeNameDescription</key><string>Root Description</string><key>openTypeNameDesigner</key><string>Root Designer</string></dict></dict></lib>"#;

        fn instance_info(path: &Path, instance: &str) -> norad::FontInfo {
            let source = DesignSpaceIrSource::new(path, Some(instance)).unwrap();
            let infos = font_infos(
                path,
                &source.ufos,
                &source.designspace,
                source.instance.as_deref(),
            )
            .unwrap();
            assert_eq!(infos.len(), 1, "only the instance's source remains");
            infos.into_values().next().unwrap()
        }

        #[test]
        fn at_default_inherits_everything() {
            let dir = tempfile::tempdir().unwrap();
            let path = write(dir.path(), SOURCE, INSTANCES, ROOT_LIB);
            let info = instance_info(&path, "AtDefault");
            assert_eq!(info.family_name.as_deref(), Some("Inst Family"));
            assert_eq!(info.style_name.as_deref(), Some("Regular"));
            // instance-specific attributes of the one master at the default stay
            assert_eq!(info.postscript_font_name.as_deref(), Some("SrcPS-Name"));
            assert_eq!(
                info.style_map_family_name.as_deref(),
                Some("Src Map Family")
            );
            assert_eq!(info.style_map_style_name, Some(StyleMapStyle::Italic));
            assert_eq!(info.open_type_name_unique_id.as_deref(), Some("SRC-UNIQUE"));
            // the root lib's public.fontInfo
            assert_eq!(
                info.open_type_name_description.as_deref(),
                Some("Root Description")
            );
            assert_eq!(
                info.open_type_name_designer.as_deref(),
                Some("Root Designer")
            );
            // classes from the location, over the source's
            assert_eq!(info.open_type_os2_weight_class, Some(400));
            assert_eq!(
                info.open_type_os2_width_class,
                Some(norad::fontinfo::Os2WidthClass::Normal)
            );
            // the source's values stand
            assert_eq!(info.open_type_os2_type, Some(vec![0]));
            assert_eq!(info.postscript_underline_position, Some(-75.0));
            assert_eq!(info.italic_angle, Some(-5.0));
        }

        #[test]
        fn off_default_drops_instance_specific_attributes() {
            let dir = tempfile::tempdir().unwrap();
            let path = write(dir.path(), SOURCE, INSTANCES, ROOT_LIB);
            let info = instance_info(&path, "OffDefault");
            assert_eq!(info.open_type_name_unique_id, None);
            // the instance's own, where it has them
            assert_eq!(info.style_name.as_deref(), Some("Bold"));
            assert_eq!(info.postscript_font_name.as_deref(), Some("InstPS-Bold"));
            assert_eq!(info.style_map_family_name.as_deref(), Some("Inst Map"));
            assert_eq!(info.style_map_style_name, Some(StyleMapStyle::Bold));
            // weight is the user location (700.7) rounded, width the nearest class
            // to 80
            assert_eq!(info.open_type_os2_weight_class, Some(701));
            assert_eq!(
                info.open_type_os2_width_class,
                Some(norad::fontinfo::Os2WidthClass::Condensed)
            );
            // the source's italic angle stands; slnt only fills a missing one
            assert_eq!(info.italic_angle, Some(-5.0));
            let records: Vec<_> = info
                .open_type_name_records
                .unwrap()
                .iter()
                .map(|r| {
                    (
                        r.name_id,
                        r.platform_id,
                        r.encoding_id,
                        r.language_id,
                        r.string.clone(),
                    )
                })
                .collect();
            assert_eq!(
                records,
                vec![
                    (16, 3, 1, 0x0407, "Inst Familie".to_string()),
                    (17, 3, 1, 0x0407, "Fett".to_string()),
                    (1, 3, 1, 0x0407, "Inst Familie Fett".to_string()),
                ]
            );
        }

        #[test]
        fn instance_lib_font_info_wins() {
            let dir = tempfile::tempdir().unwrap();
            let path = write(dir.path(), SOURCE, INSTANCES, ROOT_LIB);
            let info = instance_info(&path, "WithLib");
            assert_eq!(info.open_type_os2_weight_class, Some(650));
            assert_eq!(
                info.open_type_name_designer.as_deref(),
                Some("Lib Designer")
            );
            assert_eq!(
                info.open_type_name_description.as_deref(),
                Some("Root Description")
            );
        }

        #[test]
        fn no_glyphs_defaults_for_missing_values() {
            let dir = tempfile::tempdir().unwrap();
            let path = write(dir.path(), SOURCE, INSTANCES, "");
            // strip the values glyphsLib would fill with Glyphs.app's defaults
            let mut font = norad::Font::load(dir.path().join("Src.ufo")).unwrap();
            font.font_info.open_type_os2_type = None;
            font.font_info.postscript_underline_position = None;
            font.font_info.italic_angle = None;
            font.save(dir.path().join("Src.ufo")).unwrap();
            let info = instance_info(&path, "OffDefault");
            // left to ufo2ft's defaults
            assert_eq!(info.open_type_os2_type, None);
            assert_eq!(info.postscript_underline_position, None);
            assert_eq!(info.postscript_underline_thickness, None);
            // slnt -10 fills the missing italic angle
            assert_eq!(info.italic_angle, Some(-10.0));
        }

        /// Two sources, Default.ufo and Bold.ufo, that differ in what ufo2ft's
        /// instantiator takes from the default (glyph set, features, copyright)
        /// and in what it interpolates (ascender), and in their panose
        fn write_two_sources(dir: &Path, bold_glyphs: &[&str]) -> PathBuf {
            let ufo = |name: &str,
                       glyphs: &[&str],
                       copyright: &str,
                       ascender: f64,
                       panose_weight: u32,
                       fea: &str| {
                let mut font = norad::Font::default();
                font.font_info.family_name = Some("F".into());
                font.font_info.copyright = Some(copyright.into());
                font.font_info.ascender = Some(norad::fontinfo::IntegerOrFloat::from(ascender));
                font.font_info.open_type_os2_panose = Some(norad::fontinfo::Os2Panose {
                    family_type: 2,
                    weight: panose_weight,
                    ..Default::default()
                });
                font.features = fea.into();
                for glyph in glyphs {
                    font.layers
                        .default_layer_mut()
                        .insert_glyph(norad::Glyph::new(glyph));
                }
                font.save(dir.join(name)).unwrap();
            };
            ufo("Default.ufo", &["a", "b"], "Default", 800.0, 5, "# default");
            ufo("Bold.ufo", bold_glyphs, "Bold", 900.0, 8, "# bold");
            let path = dir.join("two.designspace");
            std::fs::write(
                &path,
                format!(
                    "<?xml version='1.0' encoding='UTF-8'?>\n<designspace format=\"5.0\">{AXES}\n<sources>\
                     <source filename=\"Default.ufo\" name=\"Regular\"><location><dimension name=\"Weight\" xvalue=\"40\"/><dimension name=\"Width\" xvalue=\"100\"/><dimension name=\"Slant\" xvalue=\"0\"/></location></source>\
                     <source filename=\"Bold.ufo\" name=\"Bold\"><location><dimension name=\"Weight\" xvalue=\"90\"/><dimension name=\"Width\" xvalue=\"100\"/><dimension name=\"Slant\" xvalue=\"0\"/></location></source>\
                     </sources>\n<instances>\
                     <instance name=\"Bold\" familyname=\"F\" stylename=\"Bold\"><location><dimension name=\"Weight\" uservalue=\"900\"/></location></instance>\
                     </instances>\n</designspace>\n"
                ),
            )
            .unwrap();
            path
        }

        #[test]
        fn another_source_layers_on_the_default() {
            let dir = tempfile::tempdir().unwrap();
            // Bold also has a glyph the default doesn't, which the font won't
            let path = write_two_sources(dir.path(), &["a", "b", "extra"]);
            let source = DesignSpaceIrSource::new(&path, Some("Bold")).unwrap();
            assert_eq!(source.designspace.sources.len(), 1);
            // the glyph set, from the default source
            let mut glyphs: Vec<_> = source.glyphs.keys().map(|g| g.as_str()).collect();
            glyphs.sort_unstable();
            assert_eq!(glyphs, ["a", "b"]);
            // the features, from the default source
            let [(_, FeaturesSource::File { fea_file, .. })] = source.fea_files.as_slice() else {
                panic!("one features file expected: {:?}", source.fea_files);
            };
            assert!(
                fea_file.ends_with("Default.ufo/features.fea"),
                "{fea_file:?}"
            );
            // the info that isn't interpolated from the default source, the
            // interpolated one from the source the instance sits on
            let infos = font_infos(
                &path,
                &source.ufos,
                &source.designspace,
                source.instance.as_deref(),
            )
            .unwrap();
            let info = infos.values().next().unwrap();
            assert_eq!(info.copyright.as_deref(), Some("Default"));
            assert_eq!(info.ascender, Some(900.0));
            // the panose of the source the instance sits on
            assert_eq!(info.open_type_os2_panose.map(|p| p.weight), Some(8));
        }

        #[test]
        fn instance_uses_default_source_codepoints() {
            let dir = tempfile::tempdir().unwrap();
            let path = write_two_sources(dir.path(), &["a", "b"]);
            for (filename, glyph_name, codepoint) in
                [("Default.ufo", "a", 'a'), ("Bold.ufo", "b", 'b')]
            {
                let ufo_path = dir.path().join(filename);
                let mut font = norad::Font::load(&ufo_path).unwrap();
                font.get_glyph_mut(glyph_name)
                    .unwrap()
                    .codepoints
                    .insert(codepoint);
                font.save(&ufo_path).unwrap();
            }

            for requested in [None, Some("Bold")] {
                let source = DesignSpaceIrSource::new(&path, requested).unwrap();
                let context = Context::new_root(Flags::default());
                let task_context = context.copy_for_work(Access::All, Access::All);
                source
                    .create_static_metadata_work()
                    .unwrap()
                    .exec(&task_context)
                    .unwrap();
                for name in ["a", "b"] {
                    source
                        .create_work_for_one_glyph(&name.into(), true)
                        .unwrap()
                        .exec(&task_context)
                        .unwrap();
                }
                assert_eq!(
                    context.glyphs.get(&WorkId::Glyph("a".into())).codepoints,
                    HashSet::from([0x61]),
                    "{requested:?}"
                );
                assert!(
                    context
                        .glyphs
                        .get(&WorkId::Glyph("b".into()))
                        .codepoints
                        .is_empty(),
                    "{requested:?}"
                );
            }
        }

        #[test]
        fn another_source_must_have_the_default_glyphs() {
            let dir = tempfile::tempdir().unwrap();
            let path = write_two_sources(dir.path(), &["a"]);
            let error = DesignSpaceIrSource::new(&path, Some("Bold"))
                .expect_err("the glyph set isn't complete")
                .to_string();
            assert!(
                error.contains("lacks 1 of the default source's glyphs (b)"),
                "{error}"
            );
        }

        #[test]
        fn unnamed_instance_family_defaults_to_the_default_source() {
            // like fontTools' splitInterpolable, which names the instances
            // fontmake -i matches
            let dir = tempfile::tempdir().unwrap();
            // an off-default source with another family comes first
            let sources = format!(
                "<source filename=\"Src.ufo\" name=\"Bold\" familyname=\"Other\"><location><dimension name=\"Weight\" xvalue=\"53.9\"/><dimension name=\"Width\" xvalue=\"100\"/><dimension name=\"Slant\" xvalue=\"0\"/></location></source>{}",
                SOURCE.replace(
                    "name=\"Regular\"",
                    "name=\"Regular\" familyname=\"DS Family\"",
                )
            );
            let instances = r#"
    <instance stylename="Light"><location><dimension name="Weight" uservalue="400"/></location></instance>
    <instance familyname="Own" stylename="Bold"><location><dimension name="Weight" uservalue="400"/></location></instance>"#;
            let path = write(dir.path(), &sources, instances, "");
            let source = DesignSpaceIrSource::new(&path, Some("DS Family Light")).unwrap();
            assert_eq!(source.instances(), ["DS Family Light", "Own Bold"]);
            assert_eq!(
                source.designspace.instances[0].name.as_deref(),
                Some("DS Family Light")
            );
        }

        #[test]
        fn selection_errors() {
            let dir = tempfile::tempdir().unwrap();
            // Bold's user 539 maps to 53.900000000000006, which is still on the
            // source at 53.9 in 16.16, as the font stores locations
            let two_sources = format!(
                "{SOURCE}<source filename=\"Src.ufo\" name=\"Bold\"><location><dimension name=\"Weight\" xvalue=\"53.9\"/><dimension name=\"Width\" xvalue=\"100\"/><dimension name=\"Slant\" xvalue=\"0\"/></location></source>"
            );
            let instances = r#"
    <instance name="Regular" familyname="F" stylename="Regular"><location><dimension name="Weight" uservalue="400"/></location></instance>
    <instance name="Bold" familyname="F" stylename="Bold"><location><dimension name="Weight" uservalue="539"/></location></instance>
    <instance name="Medium" familyname="F" stylename="Medium"><location><dimension name="Weight" uservalue="500"/></location></instance>
    <instance name="Dup" familyname="F" stylename="Regular"/>"#;
            let path = write(dir.path(), &two_sources, instances, "");
            let error = |name: &str| {
                DesignSpaceIrSource::new(&path, Some(name))
                    .err()
                    .unwrap_or_else(|| panic!("{name} must not build"))
                    .to_string()
            };
            // on the default source: fine, and cut down to it
            let source = DesignSpaceIrSource::new(&path, Some("Regular")).unwrap();
            assert_eq!(source.designspace.sources.len(), 1);
            assert!(
                source
                    .designspace
                    .axes
                    .iter()
                    .all(|a| a.minimum == Some(a.default) && a.maximum == Some(a.default))
            );
            // on another source: fine too, and cut down to that one
            let source = DesignSpaceIrSource::new(&path, Some("Bold")).unwrap();
            assert_eq!(source.designspace.sources.len(), 1);
            assert_eq!(source.designspace.sources[0].name.as_deref(), Some("Bold"));
            assert!(
                error("Medium").contains("doesn't interpolate"),
                "{}",
                error("Medium")
            );
            assert!(error("Nope").contains("\"Medium\""), "{}", error("Nope"));
            // like gftools, "{family} {style}" names only an instance that
            // has no name
            assert!(
                error("F Regular").contains("no instance has that name"),
                "{}",
                error("F Regular")
            );
            assert_eq!(
                DesignSpaceIrSource::new(&path, Some("Dup"))
                    .unwrap()
                    .designspace
                    .instances[0]
                    .name
                    .as_deref(),
                Some("Dup")
            );
        }
    }
}

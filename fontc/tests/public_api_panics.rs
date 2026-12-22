use std::collections::BTreeSet;
use std::path::PathBuf;

use fontbe::orchestration::Context as BeContext;
use fontc::{
    Flags, Options, generate_font,
    work::AnyContext,
    write_font_file,
};
use fontdrasil::{
    coords::NormalizedLocation,
    orchestration::{Access, Work},
    types::GlyphName,
};
use fontir::{
    error::Error as IrError,
    ir::KerningLocations,
    orchestration::{Context as FeContext, IrWork, WorkId as FeWorkId},
    source::Source,
};

fn empty_be_context() -> (FeContext, BeContext) {
    let fe_root = FeContext::new_root(Flags::empty());
    let be_root = BeContext::new_root(Flags::empty(), None, None, false, &fe_root);
    (fe_root, be_root)
}

#[derive(Debug)]
struct CustomIrWork {
    id: FeWorkId,
    read_access: Access<FeWorkId>,
    write_access: Access<FeWorkId>,
    also_completes: Vec<FeWorkId>,
    write_kern_loc: bool,
}

impl CustomIrWork {
    fn blocked(id: FeWorkId) -> Box<IrWork> {
        Box::new(Self {
            id,
            read_access: Access::Unknown,
            write_access: Access::None,
            also_completes: Vec::new(),
            write_kern_loc: false,
        })
    }

    fn nop(id: FeWorkId) -> Box<IrWork> {
        Box::new(Self {
            id,
            read_access: Access::None,
            write_access: Access::None,
            also_completes: Vec::new(),
            write_kern_loc: false,
        })
    }
}

impl Work<FeContext, FeWorkId, IrError> for CustomIrWork {
    fn id(&self) -> FeWorkId {
        self.id.clone()
    }

    fn read_access(&self) -> Access<FeWorkId> {
        self.read_access.clone()
    }

    fn write_access(&self) -> Access<FeWorkId> {
        self.write_access.clone()
    }

    fn also_completes(&self) -> Vec<FeWorkId> {
        self.also_completes.clone()
    }

    fn exec(&self, context: &FeContext) -> Result<(), IrError> {
        if self.write_kern_loc {
            let mut locations = BTreeSet::new();
            locations.insert(NormalizedLocation::default());
            context
                .kerning_locations
                .set(KerningLocations { locations });
        }
        Ok(())
    }
}

struct CustomSource {
    static_metadata_also_completes: Vec<FeWorkId>,
    glyph_names: Vec<GlyphName>,
    run_kern_flow: bool,
    kern_instance_id: Option<FeWorkId>,
    kern_instance_also_completes: Vec<FeWorkId>,
}

impl Default for CustomSource {
    fn default() -> Self {
        Self {
            static_metadata_also_completes: Vec::new(),
            glyph_names: Vec::new(),
            run_kern_flow: false,
            kern_instance_id: None,
            kern_instance_also_completes: Vec::new(),
        }
    }
}

impl Source for CustomSource {
    fn create_static_metadata_work(&self) -> Result<Box<IrWork>, IrError> {
        if self.static_metadata_also_completes.is_empty() {
            Ok(CustomIrWork::blocked(FeWorkId::StaticMetadata))
        } else {
            Ok(Box::new(CustomIrWork {
                id: FeWorkId::StaticMetadata,
                read_access: Access::None,
                write_access: Access::None,
                also_completes: self.static_metadata_also_completes.clone(),
                write_kern_loc: false,
            }))
        }
    }

    fn create_global_metric_work(&self) -> Result<Box<IrWork>, IrError> {
        Ok(CustomIrWork::blocked(FeWorkId::GlobalMetrics))
    }

    fn create_glyph_ir_work(&self) -> Result<Vec<Box<IrWork>>, IrError> {
        Ok(self
            .glyph_names
            .iter()
            .map(|name| CustomIrWork::nop(FeWorkId::Glyph(name.clone())))
            .collect())
    }

    fn create_feature_ir_work(&self) -> Result<Box<IrWork>, IrError> {
        Ok(CustomIrWork::blocked(FeWorkId::Features))
    }

    fn create_kerning_locations_ir_work(&self) -> Result<Box<IrWork>, IrError> {
        if self.run_kern_flow {
            Ok(Box::new(CustomIrWork {
                id: FeWorkId::KerningLocations,
                read_access: Access::Variant(FeWorkId::ColorPalettes),
                write_access: Access::Variant(FeWorkId::KerningLocations),
                also_completes: Vec::new(),
                write_kern_loc: true,
            }))
        } else {
            Ok(CustomIrWork::blocked(FeWorkId::KerningLocations))
        }
    }

    fn create_kerning_instance_ir_work(
        &self,
        at: NormalizedLocation,
    ) -> Result<Box<IrWork>, IrError> {
        Ok(Box::new(CustomIrWork {
            id: self
                .kern_instance_id
                .clone()
                .unwrap_or(FeWorkId::KernInstance(at)),
            read_access: Access::None,
            write_access: Access::None,
            also_completes: self.kern_instance_also_completes.clone(),
            write_kern_loc: false,
        }))
    }

    fn create_color_palette_work(&self) -> Result<Box<IrWork>, IrError> {
        if self.run_kern_flow {
            Ok(CustomIrWork::nop(FeWorkId::ColorPalettes))
        } else {
            Ok(CustomIrWork::blocked(FeWorkId::ColorPalettes))
        }
    }

    fn create_color_glyphs_work(&self) -> Result<Box<IrWork>, IrError> {
        Ok(CustomIrWork::blocked(FeWorkId::PaintGraph))
    }
}

// fontc/src/work.rs:203 - panic!("Not a BE context") when calling unwrap_be() on AnyContext::Fe
#[test]
fn any_context_unwrap_be_panics_on_fe() {
    let ctx = AnyContext::Fe(Box::new(FeContext::new_root(Flags::empty())));
    let _ = ctx.unwrap_be();
}

// fontc/src/work.rs:211 - panic!("Not a FE context") when calling unwrap_fe() on AnyContext::Be
#[test]
fn any_context_unwrap_fe_panics_on_be() {
    let (_fe_root, be_root) = empty_be_context();
    let ctx = AnyContext::Be(Box::new(be_root));
    let _ = ctx.unwrap_fe();
}

// fontc/src/lib.rs:302 - be_context.ir.static_metadata.get() panics when output_file is None and static_metadata is unset
#[test]
fn write_font_file_panics_when_static_metadata_unset() {
    let (_fe_root, be_root) = empty_be_context();
    let _ = write_font_file(&Options::default(), &be_root);
}

// fontc/src/lib.rs:317 - be_context.font.get() panics when output_file is Some and font bytes are unset
#[test]
fn write_font_file_panics_when_font_unset() {
    let (_fe_root, be_root) = empty_be_context();
    let options = Options {
        output_file: Some(PathBuf::from("unused.ttf")),
        ..Default::default()
    };
    let _ = write_font_file(&options, &be_root);
}

// fontc/src/workload.rs:292 - panic!("{id:?} completed but isn't pending!") when a work item's also_completes includes its own ID
#[test]
fn generate_font_panics_when_also_completes_includes_self() {
    let source = CustomSource {
        static_metadata_also_completes: vec![FeWorkId::StaticMetadata],
        ..Default::default()
    };
    let _ = generate_font(Box::new(source), Options::default());
}

// fontc/src/workload.rs:295 - panic!("Multiple completions of {id:?}") when a dynamically spawned work item's also_completes names an already-completed work ID
#[test]
fn generate_font_panics_on_multiple_completions_via_also_completes() {
    let source = CustomSource {
        run_kern_flow: true,
        kern_instance_also_completes: vec![FeWorkId::ColorPalettes],
        ..Default::default()
    };
    let _ = generate_font(Box::new(source), Options::default());
}

// fontc/src/workload.rs:319 - fe_root.glyphs.get(...) panics in update_be_glyph_work when a Glyph IR work succeeds without setting the glyph
#[test]
fn generate_font_panics_when_glyph_work_omits_ir_glyph() {
    let source = CustomSource {
        glyph_names: vec![GlyphName::from("a")],
        ..Default::default()
    };
    let _ = generate_font(Box::new(source), Options::default());
}

// fontc/src/workload.rs:815 - panic!("Repeat signals for completion of {completed_id:#?}") when a dynamically spawned work item reuses an already-completed work ID
#[test]
fn generate_font_panics_on_repeat_completion_signal() {
    let source = CustomSource {
        run_kern_flow: true,
        kern_instance_id: Some(FeWorkId::ColorPalettes),
        ..Default::default()
    };
    let _ = generate_font(Box::new(source), Options::default());
}

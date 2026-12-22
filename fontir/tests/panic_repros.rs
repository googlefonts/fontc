use std::collections::{HashMap, HashSet};

use fontdrasil::{
    coords::{CoordConverter, NormalizedCoord, UserCoord},
    types::Axis,
};
use fontir::{feature_variations::NBox, ir::StaticMetadata};
use write_fonts::types::Tag;

fn tag_for_index(idx: usize) -> Tag {
    let mut n = idx;
    let mut bytes = [b'a'; 4];
    for b in bytes.iter_mut().rev() {
        *b = b'a' + (n % 26) as u8;
        n /= 26;
    }
    Tag::new(&bytes)
}

#[test]
#[should_panic]
fn nbox_to_condition_set_panics_when_axis_index_exceeds_u16_max() {
    let count = usize::from(u16::MAX) + 2;
    let axes: Vec<Axis> = (0..count)
        .map(|i| Axis {
            name: "Axis".to_string(),
            tag: tag_for_index(i),
            min: UserCoord::new(0.0),
            default: UserCoord::new(0.0),
            max: UserCoord::new(100.0),
            hidden: false,
            converter: CoordConverter::default_normalization(
                UserCoord::new(0.0),
                UserCoord::new(0.0),
                UserCoord::new(100.0),
            ),
            localized_names: Default::default(),
        })
        .collect();
    let target_tag = axes[usize::from(u16::MAX) + 1].tag;

    let static_meta = StaticMetadata::new(
        1000,
        HashMap::new(),
        axes,
        Vec::new(),
        HashSet::new(),
        None,
        0.0,
        None,
        false,
    )
    .expect("StaticMetadata::new should accept > u16::MAX axes");

    let mut nbox = NBox::default();
    nbox.insert(target_tag, Some(NormalizedCoord::new(0.5)), None);
    let _ = nbox.to_condition_set(&static_meta);
}

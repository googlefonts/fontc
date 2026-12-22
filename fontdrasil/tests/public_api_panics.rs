//! Integration tests exposing reachable panics in `fontdrasil`'s public API.
//!
//! Each test intentionally omits `#[should_panic]` so that it fails while the
//! underlying panic exists and turns green once hardened.

use std::collections::BTreeMap;

use fontdrasil::{
    coords::{CoordConverter, UserCoord},
    types::WidthClass,
    util::{CompositeLike, component_cycles},
};
use smol_str::SmolStr;

// fontdrasil/src/types.rs:287 — `WidthClass::try_from(0)` panics with integer
// underflow in `(value - 1) as usize` instead of returning `Err`.
#[test]
fn width_class_try_from_zero_underflows() {
    let result = WidthClass::try_from(0);
    assert!(result.is_err());
}

// fontdrasil/src/piecewise_linear_map.rs:121 — `lerp` panics on
// `assert!((0_f64..=1_f64).contains(&t))` when `(value - from_lhs) / (from_rhs - from_lhs)`
// overflows to `inf / inf = NaN` for large finite coordinates.
#[test]
fn coord_convert_lerp_overflow_panics() {
    let converter = CoordConverter::unmapped(
        UserCoord::new(-1e308),
        UserCoord::new(-1e308),
        UserCoord::new(1e308),
    );
    let _ = UserCoord::new(9e307).to_design(&converter);
}

// fontdrasil/src/util.rs:52 — `component_cycles` indexes `glyphs[*name]` using
// `CompositeLike::name()` rather than the `BTreeMap` key, panicking with
// `no entry found for key` when an unresolved glyph's name differs from its map key.
// (The same unchecked lookup pattern also exists at `fontdrasil/src/util.rs:58`.)
#[test]
fn component_cycles_mismatched_key_and_name_panics() {
    struct MismatchedGlyph;

    impl CompositeLike for MismatchedGlyph {
        fn name(&self) -> SmolStr {
            SmolStr::new_static("actual_name")
        }

        fn has_components(&self) -> bool {
            true
        }

        fn component_names(&self) -> impl Iterator<Item = SmolStr> {
            std::iter::once(SmolStr::new_static("missing"))
        }
    }

    let mut glyphs = BTreeMap::new();
    glyphs.insert(SmolStr::new_static("map_key"), MismatchedGlyph);
    let _ = component_cycles(&glyphs);
}

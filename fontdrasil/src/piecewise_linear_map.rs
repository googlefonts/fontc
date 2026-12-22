//! Remaps values using a series of linear mappings.
//!
//! Useful for things like designspace : userspace mapping.
//! For example, from a <https://fonttools.readthedocs.io/en/latest/designspaceLib/xml.html#location>
//! xvalue to a userspace (fvar) value.

use ordered_float::OrderedFloat;
use serde::{Deserialize, Serialize};

use crate::error::Error;

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PiecewiseLinearMap {
    // these two mappings have identical lengths, by construction
    from: Vec<OrderedFloat<f64>>, // sorted, ||'s to
    to: Vec<OrderedFloat<f64>>,   // sorted, ||'s from
}

impl PiecewiseLinearMap {
    /// Create a new map from a series of (from, to) values.
    ///
    /// Exact duplicate mappings are collapsed. Two mappings sharing a `from` but
    /// disagreeing on `to` are ambiguous and rejected; duplicate `to` values are
    /// fine, they make a legal many-to-one map.
    /// <https://github.com/googlefonts/fontc/issues/937>
    pub fn new(
        mut mappings: Vec<(OrderedFloat<f64>, OrderedFloat<f64>)>,
    ) -> Result<PiecewiseLinearMap, Error> {
        for &(from, to) in &mappings {
            if !from.is_finite() {
                return Err(Error::NonFiniteMapValue(from.into_inner()));
            }
            if !to.is_finite() {
                return Err(Error::NonFiniteMapValue(to.into_inner()));
            }
        }
        mappings.sort();
        mappings.dedup();
        // sorting grouped equal 'from' values, and any that outlived the dedup disagree on 'to'
        mappings.windows(2).try_for_each(|pair| match pair {
            [(lhs, _), (rhs, _)] if lhs == rhs => Err(Error::DuplicateMapInput(lhs.into_inner())),
            _ => Ok(()),
        })?;
        Ok(PiecewiseLinearMap::from_sorted(mappings))
    }

    fn from_sorted(mappings: Vec<(OrderedFloat<f64>, OrderedFloat<f64>)>) -> PiecewiseLinearMap {
        let (from, to): (Vec<_>, Vec<_>) = mappings.into_iter().unzip();
        PiecewiseLinearMap { from, to }
    }

    pub(crate) fn len(&self) -> usize {
        self.from.len()
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.from.is_empty()
    }

    pub fn reverse(&self) -> PiecewiseLinearMap {
        // Reversing a many-to-one map yields duplicate 'from' values, which map()
        // resolves to the first match, so this skips new()'s ambiguity check.
        let mut mappings: Vec<_> = self
            .to
            .iter()
            .copied()
            .zip(self.from.iter().copied())
            .collect();
        mappings.sort();
        PiecewiseLinearMap::from_sorted(mappings)
    }

    /// An iterator over (from, to) values.
    pub(crate) fn iter(&self) -> impl Iterator<Item = (f64, f64)> + '_ {
        self.from
            .iter()
            .zip(self.to.iter())
            .map(|(from, to)| (from.0, to.0))
    }

    /// Based on <https://github.com/fonttools/fonttools/blob/5a0dc4bc8dfaa0c7da146cf902395f748b3cebe5/Lib/fontTools/varLib/models.py#L502>
    pub fn map(&self, value: OrderedFloat<f64>) -> OrderedFloat<f64> {
        if self.is_empty() {
            return value;
        }
        #[allow(clippy::indexing_slicing)]
        // Either the binary_search found it, or it's within 0..len
        match self.from.binary_search(&value) {
            Ok(_) => {
                // Find the first occurrence; binary_search may return any
                // index when there are duplicates (many-to-one maps).
                // https://github.com/googlefonts/ufo2ft/issues/978
                let first = self.from.partition_point(|x| x < &value);
                self.to[first]
            }
            Err(idx) => {
                // idx is where we would insert from.
                // Interpolate between the values left/right of it, if any.
                let value = value.into_inner();

                // This value is too small
                if idx == 0 {
                    // FontTools: take min k and compute v + mapping[k] - k
                    return (value + self.to[0].into_inner() - self.from[0].into_inner()).into();
                }
                // This value is too big
                if idx == self.from.len() {
                    // // FontTools: take max k and compute v + mapping[k] - k
                    return (value + self.to[idx - 1].into_inner()
                        - self.from[idx - 1].into_inner())
                    .into();
                }

                // This value is between two known values and we must lerp
                let from_lhs = self.from[idx - 1].into_inner();
                let from_rhs = self.from[idx].into_inner();
                let span = from_rhs - from_lhs;
                let t = if span.is_finite() {
                    (value - from_lhs) / span
                } else {
                    (value * 0.5 - from_lhs * 0.5) / (from_rhs * 0.5 - from_lhs * 0.5)
                };
                lerp(
                    self.to[idx - 1].into_inner(),
                    self.to[idx].into_inner(),
                    t,
                )
                .into()
            }
        }
    }
}

fn lerp(a: f64, b: f64, t: f64) -> f64 {
    debug_assert!((0_f64..=1_f64).contains(&t));
    a + t * (b - a)
}

#[cfg(test)]
mod tests {
    #![allow(clippy::unwrap_used)] // test code

    use ordered_float::OrderedFloat;
    use write_fonts::types::Fixed;

    use super::PiecewiseLinearMap;
    use crate::error::Error;

    #[test]
    fn single_segment_map() {
        // User likes to use 0..10 in their sources to mean wght 0..1000 in userspace
        let from_to = vec![
            (OrderedFloat(0_f64), OrderedFloat(0_f64)),
            (OrderedFloat(10_f64), OrderedFloat(1000_f64)),
        ];
        let plm = PiecewiseLinearMap::new(from_to).unwrap();

        assert_eq!(plm.map(OrderedFloat(0_f64)), OrderedFloat(0_f64));
        assert_eq!(plm.map(OrderedFloat(5_f64)), OrderedFloat(500_f64));
        assert_eq!(plm.map(OrderedFloat(10_f64)), OrderedFloat(1000_f64));

        // walk off the end, why not
        assert_eq!(plm.map(OrderedFloat(-1_f64)), OrderedFloat(-1_f64));
        assert_eq!(plm.map(OrderedFloat(20_f64)), OrderedFloat(1010_f64));
    }

    #[test]
    fn multi_segment_map() {
        // We obviously want to map -1..0 to 100.400 and 0..10 to 400..700.
        let from_to = vec![
            (OrderedFloat(-1_f64), OrderedFloat(100_f64)),
            (OrderedFloat(0_f64), OrderedFloat(400_f64)),
            (OrderedFloat(10_f64), OrderedFloat(700_f64)),
        ];
        let plm = PiecewiseLinearMap::new(from_to).unwrap();

        assert_eq!(plm.map(OrderedFloat(-1_f64)), OrderedFloat(100_f64));
        assert_eq!(plm.map(OrderedFloat(0_f64)), OrderedFloat(400_f64));
        assert_eq!(plm.map(OrderedFloat(5_f64)), OrderedFloat(550_f64));
        assert_eq!(plm.map(OrderedFloat(10_f64)), OrderedFloat(700_f64));
    }

    #[test]
    fn many_to_one_reverse() {
        // https://github.com/googlefonts/ufo2ft/issues/978
        // user=900 and user=1000 both map to design=1000
        let user_to_design = PiecewiseLinearMap::new(vec![
            (OrderedFloat(100_f64), OrderedFloat(100_f64)),
            (OrderedFloat(800_f64), OrderedFloat(780_f64)),
            (OrderedFloat(900_f64), OrderedFloat(1000_f64)),
            (OrderedFloat(1000_f64), OrderedFloat(1000_f64)),
        ])
        .unwrap();
        let design_to_user = user_to_design.reverse();

        // Exact match at the flat value should return the first user value
        assert_eq!(
            design_to_user.map(OrderedFloat(1000_f64)),
            OrderedFloat(900_f64)
        );

        // Interpolation before the flat segment
        let result = design_to_user.map(OrderedFloat(800_f64)).0;
        let expected = 800.0 + (800.0 - 780.0) / (1000.0 - 780.0) * (900.0 - 800.0);
        assert!(
            (result - expected).abs() < 1e-10,
            "expected {expected}, got {result}"
        );
    }

    #[test]
    fn many_to_one_mid_range() {
        // Flat segment in the middle: both user=400 and user=500 map to design=50
        let user_to_design = PiecewiseLinearMap::new(vec![
            (OrderedFloat(100_f64), OrderedFloat(10_f64)),
            (OrderedFloat(400_f64), OrderedFloat(50_f64)),
            (OrderedFloat(500_f64), OrderedFloat(50_f64)),
            (OrderedFloat(700_f64), OrderedFloat(80_f64)),
            (OrderedFloat(900_f64), OrderedFloat(100_f64)),
        ])
        .unwrap();
        let design_to_user = user_to_design.reverse();

        // Before the flat segment
        let result = design_to_user.map(OrderedFloat(45_f64)).0;
        let expected = 100.0 + (45.0 - 10.0) / (50.0 - 10.0) * (400.0 - 100.0);
        assert!(
            (result - expected).abs() < 1e-10,
            "expected {expected}, got {result}"
        );

        // After the flat segment
        let result = design_to_user.map(OrderedFloat(65_f64)).0;
        let expected = 500.0 + (65.0 - 50.0) / (80.0 - 50.0) * (700.0 - 500.0);
        assert!(
            (result - expected).abs() < 1e-10,
            "expected {expected}, got {result}"
        );
    }

    #[test]
    fn duplicate_from_is_rejected() {
        // https://github.com/googlefonts/fontc/issues/937
        // Deliberately out of order; the duplicates only become adjacent once sorted.
        let result = PiecewiseLinearMap::new(vec![
            (OrderedFloat(10_f64), OrderedFloat(999_f64)),
            (OrderedFloat(0_f64), OrderedFloat(0_f64)),
            (OrderedFloat(10_f64), OrderedFloat(100_f64)),
        ]);

        assert!(
            matches!(result, Err(Error::DuplicateMapInput(from)) if from == 10.0),
            "{result:?}"
        );
    }

    #[test]
    fn identical_mappings_are_collapsed() {
        // Repeating a mapping isn't ambiguous, just redundant. Sources do this,
        // e.g. an axis whose min and default are the same value.
        let plm = PiecewiseLinearMap::new(vec![
            (OrderedFloat(0_f64), OrderedFloat(0_f64)),
            (OrderedFloat(10_f64), OrderedFloat(100_f64)),
            (OrderedFloat(10_f64), OrderedFloat(100_f64)),
        ])
        .unwrap();

        assert_eq!(2, plm.len());
        assert_eq!(OrderedFloat(100_f64), plm.map(OrderedFloat(10_f64)));
    }

    #[test]
    fn float_precision() {
        // https://github.com/googlefonts/fontc/issues/1117
        let from_to = vec![
            (OrderedFloat(100_f64), OrderedFloat(-1_f64)),
            (OrderedFloat(400_f64), OrderedFloat(0_f64)),
            (OrderedFloat(900_f64), OrderedFloat(1_f64)),
        ];
        let plm = PiecewiseLinearMap::new(from_to).unwrap();

        let map_to = plm.map(OrderedFloat(200_f64));
        assert_eq!(Fixed::from_f64(map_to.0), Fixed::from_f64(-2f64 / 3f64));

        let map_from = plm.reverse().map(map_to);
        assert_eq!(Fixed::from_f64(map_from.0), Fixed::from_f64(200.0));
    }

    #[test]
    fn non_finite_mapping_is_rejected() {
        for bad in [f64::NAN, f64::INFINITY, f64::NEG_INFINITY] {
            let err_from = PiecewiseLinearMap::new(vec![(OrderedFloat(bad), OrderedFloat(0.0))]);
            assert!(matches!(err_from, Err(Error::NonFiniteMapValue(_))));
            let err_to = PiecewiseLinearMap::new(vec![(OrderedFloat(0.0), OrderedFloat(bad))]);
            assert!(matches!(err_to, Err(Error::NonFiniteMapValue(_))));
        }
    }

    #[test]
    fn map_rescales_extreme_finite_bounds() {
        let plm = PiecewiseLinearMap::new(vec![
            (OrderedFloat(-1e308), OrderedFloat(0.0)),
            (OrderedFloat(1e308), OrderedFloat(100.0)),
        ])
        .unwrap();
        // (value - from_lhs) and (from_rhs - from_lhs) both overflow to inf without rescaling
        let result = plm.map(OrderedFloat(0.9e308)).0;
        assert!(
            (result - 95.0).abs() < 1e-10,
            "expected 95.0, got {result}"
        );
    }
}

//! Building the STAT table

use std::collections::HashMap;
use std::ops::Range;

use write_fonts::{
    tables::stat as write_stat,
    types::{Fixed, NameId, Tag},
};

use crate::{diagnostic::Diagnostic, parse::FileId};

use super::{NameBuilder, NameSpec};

#[derive(Clone, Debug)]
pub(crate) struct StatBuilder {
    pub name: StatFallbackName,
    pub records: Vec<AxisRecord>,
    pub values: Vec<AxisValue>,
}

#[derive(Clone, Debug)]
pub(crate) struct AxisRecord {
    pub tag: Tag,
    pub name: Vec<NameSpec>,
    pub ordering: u16,
}

#[derive(Clone, Debug)]
pub(crate) struct AxisValue {
    pub flags: u16,
    pub name: Vec<NameSpec>,
    pub location: AxisLocation,
}

#[derive(Clone, Debug)]
pub enum AxisLocation {
    One {
        tag: Tag,
        value: Fixed,
    },
    Two {
        tag: Tag,
        nominal: Fixed,
        min: Fixed,
        max: Fixed,
    },
    Three {
        tag: Tag,
        value: Fixed,
        linked: Fixed,
    },
    Four(Vec<(Tag, Fixed)>),
}

#[derive(Clone, Debug)]
pub(crate) enum StatFallbackName {
    Id {
        id: NameId,
        file: FileId,
        range: Range<usize>,
    },
    Record(Vec<NameSpec>),
}

impl StatBuilder {
    pub(crate) fn build(
        &self,
        name_builder: &mut NameBuilder,
    ) -> Result<write_stat::Stat, Diagnostic> {
        let elided_fallback_name_id = match &self.name {
            StatFallbackName::Id { id, .. } if name_builder.contains_id(*id) => *id,
            StatFallbackName::Id { id, file, range } => {
                return Err(Diagnostic::error(
                    *file,
                    range.clone(),
                    format!("ElidedFallbackNameID '{id}' does not exist in font"),
                ));
            }
            StatFallbackName::Record(names) => name_builder.add_anon_group(names),
        };

        //HACK: we jump through a bunch of hoops to ensure our output matches
        //feaLib's; in particular we want to add our name table entries grouped by
        //axis.
        let mut sorted_values = HashMap::<Tag, Vec<_>>::new();
        let mut sorted_records = self.records.iter().collect::<Vec<_>>();
        sorted_records.sort_by_key(|x| x.ordering);

        for axis_value in &self.values {
            match axis_value.location {
                AxisLocation::One { tag, .. }
                | AxisLocation::Two { tag, .. }
                | AxisLocation::Three { tag, .. } => {
                    sorted_values.entry(tag).or_default().push(axis_value)
                }
                AxisLocation::Four(_) => sorted_values
                    .entry(Tag::default())
                    .or_default()
                    .push(axis_value),
            }
        }

        let mut design_axes = Vec::with_capacity(self.records.len());
        let mut axis_values = Vec::with_capacity(self.values.len());

        for (i, record) in self.records.iter().enumerate() {
            let name_id = name_builder.add_anon_group(&record.name);
            let record = write_stat::AxisRecord {
                axis_tag: record.tag,
                axis_name_id: name_id,
                axis_ordering: record.ordering,
            };
            for axis_value in sorted_values
                .get(&record.axis_tag)
                .iter()
                .flat_map(|x| x.iter())
            {
                let flags = write_stat::AxisValueTableFlags::from_bits(axis_value.flags)
                    .ok_or_else(|| {
                        let (file, range) = match &self.name {
                            StatFallbackName::Id { file, range, .. } => (*file, range.clone()),
                            StatFallbackName::Record(_) => (FileId::CURRENT_FILE, 0..0),
                        };
                        Diagnostic::error(
                            file,
                            range,
                            format!("invalid STAT AxisValue flags: {:#x}", axis_value.flags),
                        )
                    })?;
                let name_id = name_builder.add_anon_group(&axis_value.name);
                let value = match &axis_value.location {
                    AxisLocation::One { value, .. } => write_stat::AxisValue::format_1(
                        //TODO: validate that all referenced tags refer to existing axes
                        i as u16, flags, name_id, *value,
                    ),
                    AxisLocation::Two {
                        nominal, min, max, ..
                    } => write_stat::AxisValue::format_2(
                        i as _, flags, name_id, *nominal, *min, *max,
                    ),
                    AxisLocation::Three { value, linked, .. } => {
                        write_stat::AxisValue::format_3(i as _, flags, name_id, *value, *linked)
                    }

                    AxisLocation::Four(_) => panic!("assigned to separate group"),
                };
                axis_values.push(value);
            }

            design_axes.push(record);
        }

        let mut format4 = Vec::new();
        for record in sorted_values.remove(&Tag::default()).unwrap_or_default() {
            let flags =
                write_stat::AxisValueTableFlags::from_bits(record.flags).ok_or_else(|| {
                    let (file, range) = match &self.name {
                        StatFallbackName::Id { file, range, .. } => (*file, range.clone()),
                        StatFallbackName::Record(_) => (FileId::CURRENT_FILE, 0..0),
                    };
                    Diagnostic::error(
                        file,
                        range,
                        format!("invalid STAT AxisValue flags: {:#x}", record.flags),
                    )
                })?;
            let name_id = name_builder.add_anon_group(&record.name);
            let AxisLocation::Four(values) = &record.location else {
                panic!("only format 4 in this group")
            };
            let mapping = values
                .iter()
                .map(|(tag, value)| {
                    let axis_index = design_axes
                        .iter()
                        .position(|rec| rec.axis_tag == *tag)
                        .expect("validated");
                    write_stat::AxisValueRecord::new(axis_index as _, *value)
                })
                .collect();
            format4.push(write_stat::AxisValue::format_4(flags, name_id, mapping));
        }

        //feaLib puts format4 records first
        let axis_values = format4.into_iter().chain(axis_values).collect();
        Ok(write_stat::Stat::new(
            design_axes,
            axis_values,
            elided_fallback_name_id,
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn missing_elided_fallback_name_id_returns_err() {
        let mut names = NameBuilder::default();
        let stat = StatBuilder {
            name: StatFallbackName::Id {
                id: NameId::new(256),
                file: FileId::CURRENT_FILE,
                range: 0..0,
            },
            records: Vec::new(),
            values: Vec::new(),
        };
        assert!(stat.build(&mut names).is_err());
    }

    #[test]
    fn unknown_axis_value_flags_return_err() {
        let mut names = NameBuilder::default();
        let name_id = names.add_anon_group(&[NameSpec {
            platform_id: 3,
            encoding_id: 1,
            language_id: 0x409,
            string: "Regular".into(),
        }]);
        let stat = StatBuilder {
            name: StatFallbackName::Id {
                id: name_id,
                file: FileId::CURRENT_FILE,
                range: 0..0,
            },
            records: vec![AxisRecord {
                tag: Tag::new(b"wght"),
                name: Vec::new(),
                ordering: 0,
            }],
            values: vec![AxisValue {
                flags: 0xFFFF,
                name: Vec::new(),
                location: AxisLocation::One {
                    tag: Tag::new(b"wght"),
                    value: Fixed::from_i32(400),
                },
            }],
        };
        assert!(stat.build(&mut names).is_err());
    }
}

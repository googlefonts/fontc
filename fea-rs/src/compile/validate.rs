//! the validation pass
//!
//! Before we start compilation, we do a validation pass. This checks for things
//! like the existence of named glyphs, that referenced classes are defined,
//! and that other constraints of the spec are upheld.

use std::{
    collections::{HashMap, HashSet},
    ops::Range,
};

use smol_str::SmolStr;
use write_fonts::{read::tables::name::Encoding, types::Tag};

use super::{
    VariationInfo, glyph_range,
    tags::{self, WIN_PLATFORM_ID},
};
use crate::{
    Diagnostic, GlyphMap, Kind, NodeOrToken,
    parse::SourceMap,
    token_tree::{
        Token,
        typed::{self, AstNode},
    },
    typed::ContextualRuleNode,
};

pub struct ValidationCtx<'a, V: VariationInfo> {
    pub errors: Vec<Diagnostic>,
    glyph_map: &'a GlyphMap,
    source_map: &'a SourceMap,
    variation_info: Option<&'a V>,
    default_lang_systems: HashSet<(Tag, Tag)>,
    seen_non_default_script: bool,
    // the current script, and the language systems set so far, in a feature block
    feature_script: Tag,
    feature_languages: HashSet<(Tag, Tag)>,
    lookup_defs: HashMap<SmolStr, Token>,
    // class and position
    glyph_class_defs: HashMap<SmolStr, Token>,
    mark_class_defs: HashSet<SmolStr>,
    mark_class_used: Option<Token>,
    anchor_defs: HashMap<SmolStr, Token>,
    value_record_defs: HashMap<SmolStr, Token>,
    condition_set_defs: HashMap<SmolStr, Token>,
    aalt_referenced_features: HashMap<Tag, typed::Tag>,
    all_features: HashSet<Tag>,
    // we cache these because they're reused a lot and slightly expensive to query
    // see <https://glyphsapp.com/learn/tokens#g-number-values>
    glyphs_app_number_idents: HashSet<SmolStr>,
    defined_name_ids: HashSet<u16>,
    stat_fallback_name_id: Option<(u16, Range<usize>)>,
}

impl<'a, V: VariationInfo> ValidationCtx<'a, V> {
    pub(crate) fn new(
        source_map: &'a SourceMap,
        glyph_map: &'a GlyphMap,
        variation_info: Option<&'a V>,
    ) -> Self {
        ValidationCtx {
            glyph_map,
            source_map,
            errors: Vec::new(),
            variation_info,
            default_lang_systems: Default::default(),
            seen_non_default_script: false,
            feature_script: tags::SCRIPT_DFLT,
            feature_languages: Default::default(),
            glyph_class_defs: Default::default(),
            lookup_defs: Default::default(),
            mark_class_defs: Default::default(),
            mark_class_used: None,
            anchor_defs: Default::default(),
            value_record_defs: Default::default(),
            condition_set_defs: Default::default(),
            aalt_referenced_features: Default::default(),
            all_features: Default::default(),
            glyphs_app_number_idents: Default::default(),
            defined_name_ids: Default::default(),
            stat_fallback_name_id: None,
        }
    }

    fn error(&mut self, range: Range<usize>, message: impl Into<String>) {
        let (file, range) = self.source_map.resolve_range(range);
        self.errors.push(Diagnostic::error(file, range, message));
    }

    fn warning(&mut self, range: Range<usize>, message: impl Into<String>) {
        let (file, range) = self.source_map.resolve_range(range);
        self.errors.push(Diagnostic::warning(file, range, message));
    }

    pub(crate) fn validate_root(&mut self, node: &typed::Root) {
        for item in node.statements() {
            if let Some(language_system) = typed::LanguageSystem::cast(item) {
                self.validate_language_system(&language_system)
            } else if let Some(class_def) = typed::GlyphClassDef::cast(item) {
                self.validate_glyph_class_def(&class_def);
            } else if let Some(mark_def) = typed::MarkClassDef::cast(item) {
                self.validate_mark_class_def(&mark_def);
            } else if let Some(anchor_def) = typed::AnchorDef::cast(item) {
                self.validate_anchor_def(&anchor_def);
            } else if let Some(feature) = typed::Feature::cast(item) {
                self.validate_feature(&feature);
            } else if let Some(table) = typed::Table::cast(item) {
                self.validate_table(&table);
            } else if let Some(lookup) = typed::LookupBlock::cast(item) {
                self.validate_lookup_block(&lookup, None);
            } else if let Some(node) = typed::ValueRecordDef::cast(item) {
                self.validate_value_record_def(&node);
            } else if let Some(node) = typed::ConditionSet::cast(item) {
                self.validate_condition_set(&node);
            } else if let Some(node) = typed::FeatureVariation::cast(item) {
                self.validate_feature_variation(&node);
            } else if item.kind() == Kind::AnonKw {
                unimplemented!("anon")
            }
        }
        self.finalize();
    }

    /// perform any analysis required after seeing all items
    fn finalize(&mut self) {
        self.finalize_aalt();
        if let Some((id, range)) = self.stat_fallback_name_id.take()
            && !self.defined_name_ids.contains(&id)
        {
            self.error(
                range,
                format!("ElidedFallbackNameID '{id}' does not exist in name table"),
            );
        }
    }

    fn finalize_aalt(&mut self) {
        // get around borrowck
        let bad = self
            .aalt_referenced_features
            .iter()
            .filter(|(tag, _)| !self.all_features.contains(*tag))
            .map(|(_, node)| node.clone())
            .collect::<Vec<_>>();
        for tag in bad {
            self.warning(tag.range(), "Referenced feature not found.");
        }
    }

    fn validate_language_system(&mut self, node: &typed::LanguageSystem) {
        let script = node.script();
        let lang = node.language();

        if script.text() == "DFLT" && lang.text() == "dflt" && !self.default_lang_systems.is_empty()
        {
            self.error(
                node.range(),
                "'DFLT dftl' must be first languagesystem statement",
            );
            return;
        }
        if script.text() == "DFLT" {
            if self.seen_non_default_script {
                self.error(
                    script.range(),
                    "languagesystem with 'DFLT' script tag must precede non-'DFLT' languagesystems",
                );
                return;
            }
        } else {
            self.seen_non_default_script = true;
        }

        if !self
            .default_lang_systems
            .insert((script.to_raw(), lang.to_raw()))
        {
            self.warning(node.range(), "Duplicate languagesystem definition");
        }
    }

    fn validate_glyph_class_def(&mut self, node: &typed::GlyphClassDef) {
        let name = node.class_name();
        if let Some(_prev) = self
            .glyph_class_defs
            .insert(name.text().to_owned(), name.token().clone())
        {
            self.warning(name.range(), "duplicate glyph class definition");
            //TODO: use previous span to show previous declaration
            //TODO: have help message
        }
        if let Some(literal) = node.class_def() {
            self.validate_glyph_class_literal(&literal);
        } else if let Some(alias) = node.class_alias() {
            self.validate_glyph_class_ref(&alias);
        } else {
            self.error(node.range(), "unknown parser bug?");
        }
    }

    fn validate_anchor_def(&mut self, node: &typed::AnchorDef) {
        if let Some(_prev) = self
            .anchor_defs
            .insert(node.name().text.clone(), node.name().clone())
        {
            self.warning(node.name().range(), "duplicate anchor name");
        }
    }

    fn validate_mark_class_def(&mut self, node: &typed::MarkClassDef) {
        if let Some(_use_site) = self.mark_class_used.as_ref() {
            self.error(
                node.keyword().range(),
                "all markClass definitions must precede any use of a mark class in the file",
            );
            //TODO: annotate error with site of use
            //TODO: figure out this:
            //
            // "Note: The mark classes used within a single lookup must be
            // disjoint: none may include a glyph which is in another mark class
            // that is used within the same lookup."
        }
        self.validate_glyph_or_class(&node.glyph_class());
        self.mark_class_defs
            .insert(node.mark_class_name().text().clone());
        let anchor = node.anchor();
        if anchor.null().is_some() {
            self.error(anchor.range(), "markClass anchor cannot be NULL");
        }
        self.validate_anchor(&anchor);
    }

    fn validate_value_record_def(&mut self, node: &typed::ValueRecordDef) {
        let record = node.value_record();
        self.validate_value_record(&record);
        let name = node.name();
        if let Some(_prev) = self
            .value_record_defs
            .insert(name.text.clone(), name.clone())
        {
            self.warning(name.range(), "duplicate value record name");
        }
    }

    fn validate_condition_set(&mut self, node: &typed::ConditionSet) {
        let label = node.label().to_owned();
        if self.variation_info.is_none() {
            self.error(
                node.keyword().range(),
                "conditionset only valid when compiling variable font",
            );
        }
        if let Some(_prev) = self.condition_set_defs.insert(label.text.clone(), label) {
            self.warning(node.label().range(), "duplicate condition set definition");
        }

        for condition in node.conditions() {
            self.validate_condition(&condition);
        }
    }

    fn validate_condition(&mut self, condition: &typed::Condition) {
        // we've already errored if this is missing
        let Some(var_info) = self.variation_info else {
            return;
        };
        let Some((_, axis)) = var_info.axis(condition.tag().to_raw()) else {
            self.error(condition.tag().range(), "unknown axis");
            return;
        };
        if condition.min_value().parse() < axis.min.into_inner().0 {
            self.error(
                condition.min_value().range(),
                format!(
                    "value is less than axis minimum ({})",
                    axis.min.into_inner()
                ),
            );
        }
        if condition.max_value().parse() > axis.max.into_inner().0 {
            self.error(
                condition.max_value().range(),
                format!(
                    "value is more than axis maximum ({})",
                    axis.max.into_inner()
                ),
            );
        }
    }

    fn validate_feature_variation(&mut self, node: &typed::FeatureVariation) {
        let feature_tag = node.tag();
        if let Some(cond_set) = node.condition_set() {
            if !self.condition_set_defs.contains_key(cond_set.as_str()) {
                self.error(cond_set.range(), "undefined conditionset");
            }
        } else {
            assert!(node.null().is_some(), "go fix your parser");
        }
        self.validate_feature_statements(feature_tag.to_raw(), node.statements());
    }

    fn validate_mark_class(&mut self, node: &typed::GlyphClassName) {
        if !self.mark_class_defs.contains(node.text()) {
            self.error(node.range(), "undefined mark class");
        }
    }

    fn validate_table(&mut self, node: &typed::Table) {
        match node {
            typed::Table::Base(table) => self.validate_base(table),
            typed::Table::Gdef(table) => self.validate_gdef(table),
            typed::Table::Head(table) => self.validate_head(table),
            typed::Table::Hhea(table) => self.validate_hhea(table),
            typed::Table::Vhea(table) => self.validate_vhea(table),
            typed::Table::Vmtx(table) => self.validate_vmtx(table),
            typed::Table::Name(table) => self.validate_name(table),
            typed::Table::Os2(table) => self.validate_os2(table),
            typed::Table::Stat(table) => self.validate_stat(table),
            _ => self.error(node.tag().range(), "unsupported table type"),
        }
    }

    fn validate_base(&mut self, node: &typed::BaseTable) {
        if let Some(horiz_tags) = node.horiz_base_tag_list() {
            self.validate_base_axis(
                &horiz_tags,
                node.horiz_base_script_record_list(),
                node.iter_horiz_min_max(),
            );
        }
        if let Some(vert_tags) = node.vert_base_tag_list() {
            self.validate_base_axis(
                &vert_tags,
                node.vert_base_script_record_list(),
                node.iter_vert_min_max(),
            );
        }
    }

    fn validate_base_axis(
        &mut self,
        taglist: &typed::BaseTagList,
        script_list: Option<typed::BaseScriptList>,
        _minmax: impl Iterator<Item = typed::BaseMinMax>,
    ) {
        let Some(script_list) = script_list else {
            return self.error(
                taglist.range(),
                "Tag list without ScriptList is meaningless",
            );
        };

        for tag in taglist.tags() {
            if !super::tables::BASELINE_TAGS.contains(&tag.to_raw()) {
                self.warning(tag.range(), "not a known baseline tag");
            }
        }
        let all_tags = taglist.tags().map(|t| t.to_raw()).collect::<HashSet<_>>();
        for record in script_list.script_records() {
            if !all_tags.contains(&record.default_baseline().to_raw()) {
                self.error(
                    record.default_baseline().range(),
                    "tag not in base tag list",
                );
            }

            // "The number of baseline values for a particular script should be
            // the same as the number of baseline tags in the corresponding BaseTagList."
            // (https://adobe-type-tools.github.io/afdko/OpenTypeFeatureFileSpecification.html#:~:text=The%20number%20of%20baseline%20values)
            if record.values().count() != all_tags.len() {
                self.error(
                    record.range(),
                    "must have exactly one value for each declared baseline tag",
                );
            }
        }
    }

    fn validate_hhea(&mut self, node: &typed::HheaTable) {
        self.ensure_metrics_are_non_variable(node.metrics());
        for metric in node.metrics() {
            self.validate_metric(&metric.metric());
        }
    }

    fn validate_vhea(&mut self, node: &typed::VheaTable) {
        self.ensure_metrics_are_non_variable(node.metrics());
        for metric in node.metrics() {
            self.validate_metric(&metric.metric());
        }
    }

    //TODO: remove me when we are compiling this
    fn ensure_metrics_are_non_variable(
        &mut self,
        metrics: impl Iterator<Item = typed::MetricRecord>,
    ) {
        for record in metrics {
            if record.metric().parse_simple().is_none() {
                self.error(
                    record.metric().range(),
                    "variable metrics not yet supported",
                );
            }
        }
    }

    fn validate_vmtx(&mut self, node: &typed::VmtxTable) {
        for statement in node.statements() {
            self.validate_glyph(&statement.glyph());
        }
    }

    fn validate_os2(&mut self, node: &typed::Os2Table) {
        for item in node.statements() {
            match item {
                typed::Os2TableItem::NumberList(item) => match item.keyword().kind {
                    Kind::PanoseKw => {
                        for number in item.values() {
                            match number.parse_unsigned() {
                                None => self.error(number.range(), "expected positive number"),
                                Some(0..=127) => (),
                                Some(_) => {
                                    self.error(number.range(), "expected value in range 0..128")
                                }
                            }
                        }
                    }
                    Kind::UnicodeRangeKw => {
                        for number in item.values() {
                            if !(0..128).contains(&number.parse_signed()) {
                                self.error(
                                    number.range(),
                                    "expected value in unicode character range 0..=127",
                                );
                            }
                        }
                    }
                    Kind::CodePageRangeKw => {
                        for number in item.values() {
                            if super::tables::CodePageRange::bit_for_code_page(
                                number.parse_signed() as u16,
                            )
                            .is_none()
                            {
                                self.error(number.range(), "not a valid code page");
                            }
                        }
                    }
                    _ => unreachable!(),
                },
                typed::Os2TableItem::FamilyClass(item) => {
                    let val = item.value();
                    match val.parse() {
                        Ok(raw_val) => {
                            if let Err((cls, sub)) = validate_os2_family_class(raw_val) {
                                self.warning(
                                    val.range(),
                                    format!(
                                        "Class {cls}, subclass {sub} is not a known sFamilyClass"
                                    ),
                                )
                            }
                        }
                        Err(e) => self.error(val.range(), e),
                    };
                }
                typed::Os2TableItem::Metric(i) => {
                    let val = i.metric();
                    match val.parse_simple() {
                        None => {
                            self.error(val.range(), "variable metrics not yet supports in OS/2")
                        }
                        Some(x)
                            if x.is_negative()
                                && matches!(
                                    i.keyword().kind,
                                    Kind::WinAscentKw | Kind::WinDescentKw
                                ) =>
                        {
                            self.error(val.range(), "expected positive number")
                        }
                        Some(_) => (),
                    }
                }
                typed::Os2TableItem::Number(item) => {
                    let val = item.number();
                    if val.parse_unsigned().is_none() {
                        self.error(val.range(), "expected positive number");
                    }
                }
                typed::Os2TableItem::Vendor(item) => {
                    if let Err(e) = item.parse_tag() {
                        self.error(item.value().range(), format!("invalid tag: '{e}'"));
                    }
                }
            }
        }
    }

    fn validate_stat(&mut self, node: &typed::StatTable) {
        let mut seen_fallback_name = false;
        let declared_axes: HashSet<Tag> = node
            .statements()
            .filter_map(|item| match item {
                typed::StatTableItem::DesignAxis(axis) => Some(axis.tag().to_raw()),
                _ => None,
            })
            .collect();
        for item in node.statements() {
            match item {
                typed::StatTableItem::ElidedFallbackName(fallback) => {
                    if seen_fallback_name {
                        self.error(fallback.range(), "fallback name must only be defined once");
                    }
                    seen_fallback_name = true;
                    if let Some(id) = fallback.elided_fallback_name_id() {
                        match id.parse_unsigned() {
                            Some(val) => {
                                self.stat_fallback_name_id = Some((val, id.range()));
                            }
                            None => {
                                self.error(id.range(), "ElidedFallbackNameID must be non-negative");
                            }
                        }
                    } else {
                        for name in fallback.names() {
                            self.validate_name_spec(&name);
                        }
                    }
                }
                typed::StatTableItem::DesignAxis(axis) => {
                    let ordering = axis.ordering();
                    if ordering.parse_unsigned().is_none() {
                        self.error(ordering.range(), "DesignAxis ordering must be non-negative");
                    }
                    for name in axis.names() {
                        self.validate_name_spec(&name);
                    }
                }
                typed::StatTableItem::AxisValue(axis) => {
                    let mut seen_location_format = None;
                    for item in axis.statements() {
                        match item {
                            typed::StatAxisValueItem::NameRecord(name) => {
                                self.validate_name_spec(&name);
                            }
                            typed::StatAxisValueItem::Location(loc) => {
                                let tag = loc.tag();
                                if !declared_axes.contains(&tag.to_raw()) {
                                    self.error(
                                        tag.range(),
                                        "axis tag not declared in a DesignAxis statement",
                                    );
                                }
                                let format = match loc.value() {
                                    typed::StatLocationValue::Value(_) => 'a',
                                    typed::StatLocationValue::MinMax { .. } => 'b',
                                    typed::StatLocationValue::Linked { .. } => 'c',
                                };
                                let prev_format = seen_location_format.replace(format);
                                match (prev_format, format) {
                                    (Some('a'), 'a') => (),
                                    (Some(_), 'a') => self.error(loc.range(), "multiple location statements, but previous statement was not format 'a'"),
                                    (Some(_), 'b' | 'c') => self.error(loc.range(), format!("location statement format '{format}' must be only statement")),
                                    _ => (),
                                }
                            }
                            typed::StatAxisValueItem::Flag(_) => (),
                        }
                    }
                    if seen_location_format.is_none() {
                        self.error(
                            axis.range(),
                            "AxisValue must contain at least one location statement",
                        );
                    }
                }
            }
        }
        if !seen_fallback_name {
            self.error(
                node.tag().range(),
                "STAT table must include 'ElidedFallbackName' or 'ElidedFallbackNameID'",
            );
        }
    }

    fn validate_name(&mut self, node: &typed::NameTable) {
        for record in node.statements() {
            let name_id = record.name_id();
            match name_id.parse() {
                Ok(id) => {
                    self.defined_name_ids.insert(id);
                }
                Err(e) => self.error(name_id.range(), e),
            }
            self.validate_name_spec(&record.entry());
        }
    }

    fn validate_name_spec(&mut self, spec: &typed::NameSpec) {
        let mut platform = None;
        if let Some(id) = spec.platform_id() {
            match id.parse() {
                Err(e) => self.error(id.range(), e),
                Ok(n @ 1 | n @ 3) => platform = Some(n),
                Ok(_) => self.error(id.range(), "platform id must be one of '1' or '3'"),
            }
        };

        let platform = platform.unwrap_or(WIN_PLATFORM_ID);

        if let Err((range, err)) = validate_name_string_encoding(platform, spec.string_token()) {
            self.error(range, err);
        }
        if let Some((platspec, language)) = spec.platform_and_language_ids() {
            match (platspec.parse(), language.parse()) {
                (Ok(a), Ok(_)) if Encoding::new(platform, a) == Encoding::Unknown => {
                    self.warning(spec.range(), "character encoding unsupported")
                }
                (a, b) => {
                    if let Err(e) = a {
                        self.error(platspec.range(), e);
                    }
                    if let Err(e) = b {
                        self.error(language.range(), e);
                    }
                }
            };
        }
    }

    fn validate_gdef(&mut self, node: &typed::GdefTable) {
        for statement in node.statements() {
            match statement {
                typed::GdefTableItem::ClassDef(node) => {
                    if let Some(cls) = node.base_glyphs() {
                        self.validate_glyph_class(&cls);
                    }

                    if let Some(cls) = node.ligature_glyphs() {
                        self.validate_glyph_class(&cls);
                    }

                    if let Some(cls) = node.mark_glyphs() {
                        self.validate_glyph_class(&cls);
                    }

                    if let Some(cls) = node.component_glyphs() {
                        self.validate_glyph_class(&cls);
                    }
                }
                typed::GdefTableItem::Attach(node) => {
                    self.validate_glyph_or_class(&node.target());
                    for idx in node.indices() {
                        if idx.parse_unsigned().is_none() {
                            self.error(idx.range(), "contourpoint indexes must be non-negative");
                        }
                    }
                }
                //FIXME: only one rule allowed per glyph; we need
                //to resolve glyphs here in order to track that.
                typed::GdefTableItem::LigatureCaret(node) => {
                    self.validate_glyph_or_class(&node.target());
                    if let typed::LigatureCaretValue::Index(node) = node.values() {
                        for idx in node.values() {
                            if idx.parse_unsigned().is_none() {
                                self.error(idx.range(), "contourpoint index must be non-negative");
                            }
                        }
                    }
                }
            }
        }
    }

    fn validate_head(&mut self, node: &typed::HeadTable) {
        let mut prev = None;
        for statement in node.statements() {
            if let Some(prev) = prev.replace(statement.range()) {
                self.warning(prev, "FontRevision overwritten by subsequent statement");
            }
            let value = statement.value();
            let (int, fract) = value.text().split_once('.').expect("checked at parse time");
            if int.parse::<i16>().is_err() {
                let start = value.range().start;
                self.error(start..start + int.len(), "value exceeds 16bit limit");
            }
            if fract.len() != 3 {
                let start = value.range().start + int.len();
                self.warning(
                    start..start + fract.len(),
                    "version number should have exactly three decimal places",
                );
                //TODO: richer error, showing suggested input
            }
        }
        if prev.is_none() {
            self.error(
                node.range(),
                "head table must include a 'FontRevision' statement",
            );
        }
    }

    // simple: 'include', 'script', 'language', 'subtable', 'lookup', 'lookupflag',
    // rules: 'enumerate', 'enum', 'ignore', 'substitute', 'sub', 'reversesub', 'rsub', 'position', 'pos',
    // decls: 'markClass', GCLASS}
    // special: 'feature', 'parameters', 'featureNames', 'cvParameters', 'sizemenuname'
    fn validate_feature(&mut self, node: &typed::Feature) {
        let tag = node.tag();
        let tag_raw = tag.to_raw();
        self.all_features.insert(tag_raw);

        if tag_raw == tags::SIZE {
            return self.validate_size_feature(node);
        }

        if tag_raw == tags::AALT {
            return self.validate_aalt_feature(node);
        }

        self.validate_feature_statements(tag_raw, node.statements());
    }

    fn validate_language(&mut self, node: &typed::Language) {
        let tags = node.tags().collect::<Vec<_>>();
        if tags.len() > 1
            && let Some(dflt) = tags.iter().find(|tag| tag.to_raw() == tags::LANG_DFLT)
        {
            self.error(
                dflt.range(),
                "'dflt' can only be used alone in a language statement",
            );
        }
        self.validate_repeated_language(node);
    }

    fn validate_repeated_language(&mut self, node: &typed::Language) {
        let mut in_statement = HashSet::new();
        for tag in node.tags() {
            let language = tag.to_raw();
            if language == tags::LANG_DFLT || !in_statement.insert(language) {
                continue;
            }
            if !self
                .feature_languages
                .insert((self.feature_script, language))
            {
                self.warning(
                    node.range(),
                    "duplicate language statement: this is handled differently by different tools, and is probably a mistake",
                );
            }
        }
    }

    // shared between features and feature variations
    fn validate_feature_statements<'b>(
        &mut self,
        feature_tag: Tag,
        iter: impl Iterator<Item = &'b NodeOrToken>,
    ) {
        let mut has_seen_rule = false;
        self.feature_script = self
            .default_lang_systems
            .iter()
            .min()
            .map(|(script, _)| *script)
            .unwrap_or(tags::SCRIPT_DFLT);
        self.feature_languages.clear();
        for item in iter {
            if item.kind() == Kind::SubtableNode
                || item.kind() == Kind::Semi
                || item.kind() == Kind::Comment
            {
                // lgtm
            } else if let Some(node) = typed::Script::cast(item) {
                self.feature_script = node.tag().to_raw();
            } else if let Some(node) = typed::Language::cast(item) {
                self.validate_language(&node);
            } else if let Some(node) = typed::CvParameters::cast(item) {
                if !tags::is_character_variant(feature_tag) {
                    self.error(
                        node.keyword().range(),
                        "cvParameters block only valid in cv01-cv99 features",
                    );
                } else if has_seen_rule {
                    self.error(
                        node.keyword().range(),
                        "cvParameters must precede any rules",
                    );
                } else {
                    self.validate_character_variant_items(&node);
                }
            } else if let Some(node) = typed::FeatureNames::cast(item) {
                if !tags::is_stylistic_set(feature_tag) {
                    self.error(
                        node.keyword().range(),
                        "featureNames block only valid in ss01-ss20 features",
                    );
                } else if has_seen_rule {
                    self.error(
                        node.keyword().range(),
                        "featureNames must precede any rules",
                    );
                } else {
                    self.validate_stylistic_set_items(&node);
                }
            } else if let Some(node) = typed::LookupRef::cast(item) {
                self.validate_lookup_ref(&node);
                has_seen_rule = true;
            } else if let Some(node) = typed::LookupBlock::cast(item) {
                self.validate_lookup_block(&node, Some(feature_tag));
                has_seen_rule = true;
            } else if let Some(node) = typed::LookupFlag::cast(item) {
                self.validate_lookupflag(&node);
            } else if let Some(node) = typed::GsubStatement::cast(item) {
                self.validate_gsub_statement(&node);
                has_seen_rule = true;
            } else if let Some(node) = typed::GposStatement::cast(item) {
                self.validate_gpos_statement(&node);
                has_seen_rule = true;
            } else if let Some(node) = typed::GlyphClassDef::cast(item) {
                self.validate_glyph_class_def(&node);
            } else if let Some(node) = typed::MarkClassDef::cast(item) {
                self.validate_mark_class_def(&node);
            } else if let Some(node) = typed::ValueRecordDef::cast(item) {
                self.validate_value_record_def(&node);
            } else if let Some(_node) = typed::FeatureNames::cast(item) {
                self.warning(item.range(), "Only one featureNames block is allowed, it must preceed all rules, and it is only valid in features ss01-ss20");
            } else if let Some(node) = typed::FeatureRef::cast(item) {
                self.error(
                    node.keyword().range(),
                    "feature reference only valid in 'aalt' feature",
                );
            } else {
                self.error(
                    item.range(),
                    format!("unhandled item '{}' in feature", item.kind()),
                );
            }
        }
    }

    fn validate_stylistic_set_items(&mut self, names: &typed::FeatureNames) {
        for name in names.statements() {
            self.validate_name_spec(&name);
        }
    }

    fn validate_character_variant_items(&mut self, node: &typed::CvParameters) {
        for kind in [
            Kind::FeatUiLabelNameIdKw,
            Kind::FeatUiTooltipTextNameIdKw,
            Kind::SampleTextNameIdKw,
            Kind::ParamUiLabelNameIdKw,
        ] {
            if node.find_node(kind).is_none() {
                self.warning(node.keyword().range(), format!("missing '{kind}' node"));
            }
        }
        for c in node.characters() {
            if let Err(e) = c.value().parse_char() {
                self.error(c.value().range(), e);
            }
        }
        if let Some(names) = node.feat_ui_label_name() {
            for spec in names.statements() {
                self.validate_name_spec(&spec);
            }
        }
        if let Some(names) = node.feat_tooltip_text_name() {
            for spec in names.statements() {
                self.validate_name_spec(&spec);
            }
        }
        if let Some(names) = node.sample_text_name() {
            for spec in names.statements() {
                self.validate_name_spec(&spec);
            }
        }
        for names in node.param_ui_label_name() {
            for spec in names.statements() {
                self.validate_name_spec(&spec);
            }
        }
    }

    fn validate_aalt_feature(&mut self, node: &typed::Feature) {
        for item in node.statements() {
            if let Some(node) = typed::GsubStatement::cast(item) {
                match node {
                    typed::GsubStatement::Type1(_) | typed::GsubStatement::Type3(_) => {
                        self.validate_gsub_statement(&node)
                    }
                    _ => self.error(
                        node.range(),
                        "only Single and Alternate rules allowed in aalt feature",
                    ),
                }
            } else if let Some(node) = typed::FeatureRef::cast(item) {
                let tag = node.feature();
                let range = tag.range();
                let raw_tag = tag.to_raw();
                if self.aalt_referenced_features.insert(raw_tag, tag).is_some() {
                    self.warning(range, "feature already declared")
                }
            } else if !item.kind().is_trivia() {
                self.error(
                    item.range(),
                    "aalt can only contain feature names and single or alternate sub rules.",
                );
            }
        }
    }

    fn validate_size_feature(&mut self, node: &typed::Feature) {
        let mut param = None;
        let mut menu_name_count = 0;
        for item in node.statements() {
            if let Some(node) = typed::Parameters::cast(item) {
                if param.is_some() {
                    self.error(
                        node.range(),
                        "size feature can have only one 'parameters' statement",
                    );
                }
                param = Some(node);
            } else if let Some(node) = typed::SizeMenuName::cast(item) {
                self.validate_name_spec(&node.spec());
                menu_name_count += 1;
            } else if !item.kind().is_trivia() {
                self.error(
                    item.range(),
                    "size can only contain feature names and single or alternate sub rules.",
                );
            }
        }

        match param {
            None => self.error(
                node.tag().range(),
                "size feature must include a 'parameters' statement",
            ),
            Some(param) => {
                fn is_valid_decipoint(node: &typed::FloatLike) -> bool {
                    match node {
                        typed::FloatLike::Number(n) => n.parse_unsigned().is_some(),
                        typed::FloatLike::Float(f) => {
                            u16::try_from((f.parse() * 10.0).round() as i16).is_ok()
                        }
                    }
                }
                let design_size = param.design_size();
                if !is_valid_decipoint(&design_size) {
                    self.error(
                        design_size.range(),
                        "design size must be a non-negative decipoint value",
                    );
                }
                let subfamily = param.subfamily();
                match subfamily.parse_unsigned() {
                    None => {
                        self.error(
                            subfamily.range(),
                            "subfamily identifier must be a non-negative integer",
                        );
                    }
                    Some(id) if id != 0 => {
                        match param.range_start() {
                            None => self.error(
                                param.range(),
                                "range start and end required when subfamily is non-zero",
                            ),
                            Some(start) if !is_valid_decipoint(&start) => self.error(
                                start.range(),
                                "range start must be a non-negative decipoint value",
                            ),
                            Some(_) => (),
                        }
                        match param.range_end() {
                            None => self.error(
                                param.range(),
                                "range start and end required when subfamily is non-zero",
                            ),
                            Some(end) if !is_valid_decipoint(&end) => self.error(
                                end.range(),
                                "range end must be a non-negative decipoint value",
                            ),
                            Some(_) => (),
                        }
                    }
                    Some(_) => (),
                }
                if param.subfamily().parse_signed() == 0
                    && param.range_start().map(|x| x.parse() as i32).unwrap_or(0) == 0
                    && param.range_end().map(|x| x.parse() as i32).unwrap_or(0) == 0
                    && menu_name_count != 0
                {
                    //TODO: better diagnostics
                    self.error(
                        param.range(),
                        "if subfamily is omitted, there must be no 'sizemenuname' statements",
                    );
                }
            }
        }
    }

    fn validate_lookup_block(&mut self, node: &typed::LookupBlock, in_feature: Option<Tag>) {
        let name = node.label();
        if in_feature == Some(tags::AALT) || in_feature == Some(tags::SIZE) {
            self.error(
                name.range(),
                format!(
                    "lookups are not allowed in '{}' feature",
                    in_feature.unwrap()
                ),
            );
        }
        let mut kind = None;

        // you can set a lookupflag before seeing any rules, after the last rule,
        // and not anywhere else. Instead of a bool we store the decl range,
        // for error reporting
        let mut has_reset_lookup_flag = None;
        if let Some(_prev) = self.lookup_defs.insert(name.text.clone(), name.clone()) {
            //TODO: annotate with previous location
            self.error(
                name.range(),
                format!("A lookup named '{}' has already been defined", name.text),
            );
        }
        for item in node.statements() {
            if item.kind().is_rule() {
                if let Some(lookup_flag) = has_reset_lookup_flag.take() {
                    self.error(
                        lookup_flag,
                        "all rules in named lookup must have same lookup flags",
                    );
                }
                match kind {
                    // we allow mixed rules in this specific case
                    Some(Kind::GsubType1 | Kind::GsubType2)
                        if matches!(item.kind(), Kind::GsubType1 | Kind::GsubType2) => {}
                    Some(Kind::GsubType1 | Kind::GsubType4)
                        if matches!(item.kind(), Kind::GsubType1 | Kind::GsubType4) => {}
                    Some(kind) if kind != item.kind() => self.error(
                        item.range(),
                        format!(
                            "multiple rule types in lookup block (saw '{}' after '{}')",
                            item.kind(),
                            kind
                        ),
                    ),
                    _ => kind = Some(item.kind()),
                }
            }
            if item.kind() == Kind::ScriptNode || item.kind() == Kind::LanguageNode {
                if in_feature.is_none() {
                    self.error(
                        item.range(),
                        "script and language statements not allowed in standalone lookup blocks",
                    );
                } else if let Some(node) = typed::Script::cast(item) {
                    self.feature_script = node.tag().to_raw();
                } else if let Some(node) = typed::Language::cast(item) {
                    self.validate_repeated_language(&node);
                }
            } else if item.kind() == Kind::SubtableNode {
                // lgtm
            } else if let Some(node) = typed::LookupRef::cast(item) {
                if in_feature.is_none() {
                    //TODO: verify that this is accurate
                    self.warning(
                        node.range(),
                        "lookup reference outside of feature is ignored",
                    );
                }
                self.validate_lookup_ref(&node);
            } else if let Some(node) = typed::LookupBlock::cast(item) {
                self.error(
                    node.keyword().range(),
                    "lookup blocks cannot contain other blocks",
                );
            } else if let Some(node) = typed::LookupFlag::cast(item) {
                if kind.is_some() {
                    has_reset_lookup_flag = Some(node.range());
                }
                self.validate_lookupflag(&node);
            } else if let Some(node) = typed::GsubStatement::cast(item) {
                self.validate_gsub_statement(&node);
            } else if let Some(node) = typed::GposStatement::cast(item) {
                self.validate_gpos_statement(&node);
            } else if let Some(node) = typed::GlyphClassDef::cast(item) {
                self.validate_glyph_class_def(&node);
            } else if let Some(node) = typed::MarkClassDef::cast(item) {
                self.validate_mark_class_def(&node);
            } else if let Some(node) = typed::ValueRecordDef::cast(item) {
                self.validate_value_record_def(&node);
            } else if item.kind() == Kind::Semi {
                // continue
            } else {
                self.error(
                    item.range(),
                    format!("unhandled item '{}' in lookup block", item.kind()),
                );
            }
        }
    }

    fn validate_gpos_statement(&mut self, node: &typed::GposStatement) {
        match node {
            typed::GposStatement::Type1(rule) => {
                self.validate_glyph_or_class(&rule.target());
                self.validate_value_record(&rule.value());
            }
            typed::GposStatement::Type2(rule) => {
                self.validate_glyph_or_class(&rule.first_item());
                self.validate_glyph_or_class(&rule.second_item());
                self.validate_value_record(&rule.first_value());
                if let Some(second) = rule.second_value() {
                    self.validate_value_record(&second);
                }
            }
            typed::GposStatement::Type3(rule) => {
                self.validate_glyph_or_class(&rule.target());
                self.validate_anchor(&rule.entry());
                self.validate_anchor(&rule.exit());
            }
            //NOTE: this should be also checking that all mark classes referenced
            //in this rule are disjoint, but we don't know the glyph ids in validation
            //so we validate this in compile_ctx
            typed::GposStatement::Type4(rule) => {
                self.validate_glyph_or_class(&rule.base());
                for mark in rule.attachments() {
                    let anchor = mark.anchor();
                    if anchor.null().is_some() {
                        self.error(anchor.range(), "mark-to-base anchor cannot be NULL");
                    }
                    self.validate_anchor(&anchor);
                    match mark.mark_class_name() {
                        Some(name) => self.validate_mark_class(&name),
                        None => {
                            self.error(mark.range(), "mark-to-base attachments should not be null")
                        }
                    }
                }
            }
            typed::GposStatement::Type5(rule) => {
                //FIXME: if this is a class each member should have the same
                //number of ligature components? not sure how we check this.
                self.validate_glyph_or_class(&rule.base());
                for component in rule.ligature_components() {
                    for mark in component.attachments() {
                        let anchor = mark.anchor();
                        match mark.mark_class_name() {
                            Some(name) => {
                                if anchor.null().is_some() {
                                    self.error(
                                        anchor.range(),
                                        "mark-to-ligature attachment with mark class cannot have NULL anchor",
                                    );
                                }
                                self.validate_mark_class(&name);
                            }
                            None => {
                                if anchor.null().is_none() {
                                    self.error(
                                        anchor.range(),
                                        "non-NULL anchor must specify mark class",
                                    );
                                }
                            }
                        }
                        self.validate_anchor(&anchor);
                    }
                }
            }
            typed::GposStatement::Type6(rule) => {
                self.validate_glyph_or_class(&rule.base());
                for mark in rule.attachments() {
                    let anchor = mark.anchor();
                    if anchor.null().is_some() {
                        self.error(anchor.range(), "mark-to-mark anchor cannot be NULL");
                    }
                    self.validate_anchor(&anchor);
                    match mark.mark_class_name() {
                        Some(name) => self.validate_mark_class(&name),
                        None => {
                            self.error(mark.range(), "mark-to-mark attachments should not be null")
                        }
                    }
                }
            }
            typed::GposStatement::Type8(rule) => self.validate_gpos_contextual_rule(rule),
            typed::GposStatement::Ignore(node) => {
                for rule in node.rules() {
                    for item in rule.backtrack().items().chain(rule.lookahead().items()) {
                        self.validate_glyph_or_class(&item);
                    }
                    for item in rule.input().items() {
                        self.validate_glyph_or_class(&item.target());
                    }
                }
            }
        }
    }

    fn validate_gpos_contextual_rule(&mut self, node: &typed::Gpos8) {
        for item in node.backtrack().items().chain(node.lookahead().items()) {
            self.validate_glyph_or_class(&item);
        }

        let mut seen_lookup = false;
        let mut seen_inline = false;
        for item in node.input().items() {
            self.validate_glyph_or_class(&item.target());
            for lookup in item.lookups() {
                self.validate_lookup_ref(&lookup);
                if seen_inline {
                    self.error(
                        lookup.range(),
                        "rule cannot have both explicit lookups and inline position values",
                    );
                }
                seen_lookup = true;
            }
            if let Some(value) = item.valuerecord() {
                if seen_lookup {
                    self.error(
                        value.range(),
                        "rule cannot have both inline rules and explicit lookups",
                    );
                }
                seen_inline = true;
                self.validate_value_record(&value);
            }
        }
        if let Some(value) = node.trailing_value_record() {
            self.validate_value_record(&value);
        }
    }

    fn validate_gsub_statement(&mut self, node: &typed::GsubStatement) {
        match node {
            typed::GsubStatement::Type1(rule) => {
                //TODO: ensure equal lengths, other requirements
                self.validate_glyph_or_class(&rule.target());
                if let Some(replacement) = rule.replacement() {
                    self.validate_glyph_or_class(&replacement);
                }
            }
            typed::GsubStatement::Type2(rule) => {
                self.validate_glyph_or_class(&rule.target());
                let mut count = 0;
                for item in rule.replacement() {
                    self.validate_glyph_or_class(&item);
                    count += 1;
                }
                if count < 2 {
                    let range = range_for_iter(rule.replacement()).unwrap_or_else(|| rule.range());
                    self.error(range, "sequence must contain at least two items");
                }
            }
            typed::GsubStatement::Type3(rule) => {
                self.validate_glyph(&rule.target());
                self.validate_glyph_class(&rule.alternates());
            }
            typed::GsubStatement::Type4(rule) => {
                let mut count = 0;
                for item in rule.target() {
                    self.validate_glyph_or_class(&item);
                    count += 1;
                }
                if count < 2 {
                    let range = range_for_iter(rule.target()).unwrap_or_else(|| rule.range());
                    self.error(range, "sequence must contain at least two items");
                }
                self.validate_glyph(&rule.replacement());
            }
            typed::GsubStatement::Type5(_) => {
                panic!("gsub 5 rules are not currently generated by parser")
            }
            typed::GsubStatement::Type6(rule) => {
                for item in rule.backtrack().items() {
                    self.validate_glyph_or_class(&item);
                }

                for item in rule.lookahead().items() {
                    self.validate_glyph_or_class(&item);
                }

                let mut inline_class_sub = false;
                let mut has_inline_rule = false;
                if let Some(inline) = rule.inline_rule() {
                    has_inline_rule = true;
                    for item in inline.replacements() {
                        self.validate_glyph_or_class(&item);
                        if item.is_class() {
                            inline_class_sub = true;
                        }
                    }
                }

                let input_seq = rule.input();
                for (i, item) in input_seq.items().enumerate() {
                    let target = item.target();
                    if i == 0 && inline_class_sub && !target.is_class() {
                        self.error(
                            input_seq.range(),
                            "if replacing by glyph class, input sequence must be a single glyph class",
                        );
                    }
                    self.validate_glyph_or_class(&item.target());
                    for lookup in item.lookups() {
                        if has_inline_rule {
                            self.error(
                                lookup.range(),
                                "named lookup not allowed in statement that includes inline rule",
                            );
                        }
                        self.validate_lookup_ref(&lookup);
                    }
                }
            }
            typed::GsubStatement::Type8(rule) => {
                for item in rule.backtrack().items().chain(rule.lookahead().items()) {
                    self.validate_glyph_or_class(&item);
                }
                let mut input_class = false;
                for (i, item) in rule.input().items().enumerate() {
                    if i > 0 {
                        self.error(
                            item.range(),
                            "rsub rules can have only one item in the input sequence",
                        );
                    } else {
                        let target = item.target();
                        self.validate_glyph_or_class(&target);
                        input_class = item.target().is_class();
                        if let Some(lookup) = item.lookups().next() {
                            self.error(lookup.range(), "explicit lookups in rsub rules are not supported, although they should be. Please file an issue at https://github.com/cmyr/fea-rs/issues");
                        }
                    }
                }
                if let Some(inline) = rule.inline_rule() {
                    if let Some(class) = inline.replacement_class() {
                        debug_assert!(inline.replacement_glyphs().next().is_none());
                        self.validate_glyph_class(&class);
                        if !input_class {
                            self.error(class.range(), "class can only substitute another class");
                        }
                    } else if let Some(glyph) = inline.replacement_glyphs().next() {
                        self.validate_glyph(&glyph);
                    }
                }
            }
            typed::GsubStatement::Ignore(node) => {
                for rule in node.rules() {
                    for item in rule.backtrack().items().chain(rule.lookahead().items()) {
                        self.validate_glyph_or_class(&item);
                    }
                    for item in rule.input().items() {
                        self.validate_glyph_or_class(&item.target());
                    }
                }
            }
        }
    }

    fn validate_lookupflag(&mut self, node: &typed::LookupFlag) {
        if let Some(number) = node.number() {
            match number.text().parse::<u16>() {
                Ok(val) => {
                    if val > 0xff {
                        self.warning(
                        number.range(),
                        "the high byte of lookupflag literals is not portable and will be ignored.",
                    );
                    }
                }
                Err(_) => {
                    self.error(number.range(), "value must be a positive 16 bit integer");
                }
            }
            return;
        }

        let mut rtl = false;
        let mut ignore_base = false;
        let mut ignore_lig = false;
        let mut ignore_marks = false;
        let mut mark_set = false;
        let mut filter_set = false;

        let mut iter = node.values();
        while let Some(next) = iter.next() {
            match next.kind() {
                Kind::RightToLeftKw if !rtl => rtl = true,
                Kind::IgnoreBaseGlyphsKw if !ignore_base => ignore_base = true,
                Kind::IgnoreLigaturesKw if !ignore_lig => ignore_lig = true,
                Kind::IgnoreMarksKw if !ignore_marks => ignore_marks = true,

                Kind::MarkAttachmentTypeKw if !mark_set => {
                    mark_set = true;
                    match iter.next().and_then(typed::GlyphClass::cast) {
                        Some(node) => self.validate_glyph_class(&node),
                        None => self.error(
                            next.range(),
                            "MarkAttachmentType should be followed by glyph class",
                        ),
                    }
                }
                Kind::UseMarkFilteringSetKw if !filter_set => {
                    filter_set = true;
                    match iter.next().and_then(typed::GlyphClass::cast) {
                        Some(node) => self.validate_glyph_class(&node),
                        None => self.error(
                            next.range(),
                            "MarkAttachmentType should be followed by glyph class",
                        ),
                    }
                }
                Kind::RightToLeftKw
                | Kind::IgnoreBaseGlyphsKw
                | Kind::IgnoreMarksKw
                | Kind::IgnoreLigaturesKw
                | Kind::MarkAttachmentTypeKw
                | Kind::UseMarkFilteringSetKw => {
                    self.error(next.range(), "duplicate value in lookupflag")
                }

                _ => self.error(next.range(), "invalid lookupflag value"),
            }
        }
    }

    fn validate_glyph_or_class(&mut self, node: &typed::GlyphOrClass) {
        match node {
            typed::GlyphOrClass::Glyph(name) => self.validate_glyph_name(name),
            typed::GlyphOrClass::Cid(cid) => self.validate_cid(cid),
            typed::GlyphOrClass::Class(class) => self.validate_glyph_class_literal(class),
            typed::GlyphOrClass::NamedClass(name) => self.validate_glyph_class_ref(name),
            typed::GlyphOrClass::Null(_) => (),
        }
    }

    fn validate_glyph(&mut self, node: &typed::Glyph) {
        match node {
            typed::Glyph::Named(name) => self.validate_glyph_name(name),
            typed::Glyph::Cid(cid) => self.validate_cid(cid),
            typed::Glyph::Null(_) => (),
        }
    }

    fn validate_glyph_class(&mut self, node: &typed::GlyphClass) {
        match node {
            typed::GlyphClass::Literal(lit) => self.validate_glyph_class_literal(lit),
            typed::GlyphClass::Named(name) => self.validate_glyph_class_ref(name),
        }
    }

    fn validate_glyph_class_literal(&mut self, node: &typed::GlyphClassLiteral) {
        for item in node.items() {
            if let Some(id) = typed::GlyphName::cast(item) {
                self.validate_glyph_name(&id);
            } else if let Some(id) = typed::Cid::cast(item) {
                self.validate_cid(&id);
            } else if let Some(range) = typed::GlyphRange::cast(item) {
                self.validate_glyph_range(&range);
            } else if let Some(alias) = typed::GlyphClassName::cast(item) {
                self.validate_glyph_class_ref(&alias);
            } else if let Some(predicate) = typed::GlyphsAppPredicate::cast(item) {
                self.validate_glyphs_predicate(&predicate);
                // these two cases indicate existing errors
            } else if !item.kind().is_trivia()
                && item.kind() != Kind::Ident
                && item.kind() != Kind::GlyphNameOrRange
            {
                self.warning(item.range(), format!("unexpected item {}", item.kind()));
            }
        }
    }

    /// Enforce the Phase 1 subset of Glyphs.app glyph predicates.
    ///
    /// The grammar accepts the structural predicate surface; here we reject the
    /// constructs deferred to fontc#2052, attaching each diagnostic to the
    /// offending attribute/operator/value/connective child rather than the whole
    /// predicate. Evaluation lives in
    /// [`crate::compile::glyphsapp_syntax_ext::evaluate_predicate`].
    fn validate_glyphs_predicate(&mut self, predicate: &typed::GlyphsAppPredicate) {
        for clause in predicate.clauses() {
            // glyphsLib's object regex is case-sensitive: `name` is the only
            // supported object, and `NAME` is a different (unknown) one.
            let attr = clause.attr();
            if attr.text() != "name" {
                self.error(
                    attr.range(),
                    format!(
                        "unsupported glyphs predicate attribute '{}': only 'name' \
                         is supported (see fontc#2052)",
                        attr.text()
                    ),
                );
            }
            use typed::GlyphsAppPredicateOp as Op;
            match clause.op() {
                Op::BeginsWith(_)
                | Op::EndsWith(_)
                | Op::Contains(_)
                | Op::Eq(_)
                | Op::Ne(_)
                | Op::Lt(_)
                | Op::Le(_)
                | Op::Gt(_)
                | Op::Ge(_) => (),
                op @ (Op::Like(_) | Op::Matches(_)) => self.error(
                    op.range(),
                    "unsupported glyphs predicate operator (see fontc#2052)",
                ),
            }
            use typed::GlyphsAppPredicateValue as Value;
            let value = clause.value();
            if matches!(value, Value::Bare(_) | Value::Number(_)) {
                self.error(
                    value.range(),
                    "glyphs predicate values must be quoted (see fontc#2052)",
                );
            } else if value.text().is_empty() {
                self.error(value.range(), "empty value in glyphs predicate");
            }
        }

        // A flat chain of a single connective only; mixing `and` and `or` needs
        // real precedence handling and is deferred.
        let mut first_is_and: Option<bool> = None;
        for conn in predicate.connectives() {
            let is_and = matches!(conn, typed::GlyphsAppPredicateConnective::And(_));
            match first_is_and {
                None => first_is_and = Some(is_and),
                Some(prev) if prev != is_and => self.error(
                    conn.range(),
                    "mixing 'and' and 'or' in a glyphs predicate is not yet \
                     supported (see fontc#2052)",
                ),
                Some(_) => (),
            }
        }
    }

    fn validate_glyph_name(&mut self, name: &typed::GlyphName) {
        if self.glyph_map.get(name.text()).is_none() {
            self.error(name.range(), "glyph not in font");
        }
        if name.text() == ".null" {
            self.warning(
                name.range(),
                "'.null' is not a valid glyph name, and may \
                not be supported on all compilers. You should prefer the name 'NULL', and \
                escape it with a backslash ('\\NULL') in FEA.",
            );
        }
    }

    fn validate_cid(&mut self, cid: &typed::Cid) {
        match cid.try_parse() {
            Ok(val) => {
                if self.glyph_map.get(&val).is_none() {
                    self.error(cid.range(), "CID not in font");
                }
            }
            Err(e) => self.error(cid.range(), format!("invalid CID: {e}")),
        }
    }

    fn validate_glyph_class_ref(&mut self, node: &typed::GlyphClassName) {
        if self.mark_class_defs.contains(node.text()) {
            return;
        }
        if !self.glyph_class_defs.contains_key(node.text()) {
            self.error(node.range(), "undefined glyph class");
        }
    }

    fn validate_lookup_ref(&mut self, node: &typed::LookupRef) {
        if !self.lookup_defs.contains_key(&node.label().text) {
            self.error(node.label().range(), "lookup is not defined");
        }
    }

    fn validate_glyph_range(&mut self, range: &typed::GlyphRange) {
        let start = range.start();
        let end = range.end();

        match (start.kind, end.kind) {
            (Kind::Cid, Kind::Cid) => {
                if let Err(err) = glyph_range::cid(start, end, |cid| {
                    if self.glyph_map.get(&cid).is_none() {
                        // this is techincally allowed, but we error for now
                        self.warning(
                            range.range(),
                            format!("Range member '{cid}' does not exist in font"),
                        );
                    }
                }) {
                    self.error(range.range(), err);
                }
            }
            (Kind::GlyphName, Kind::GlyphName) => {
                if let Err(err) = glyph_range::named(start, end, |name| {
                    if self.glyph_map.get(name).is_none() {
                        self.warning(
                            range.range(),
                            format!("Range member '{name}' does not exist in font"),
                        );
                    }
                }) {
                    self.error(range.range(), err);
                }
            }
            (_, _) => self.error(range.range(), "Invalid types in glyph range"),
        }
    }

    fn validate_value_record(&mut self, node: &typed::ValueRecord) {
        if let Some(name) = node.named()
            && !self.value_record_defs.contains_key(&name.text)
        {
            self.error(name.range(), "undefined value record name");
        }

        for metric in node.all_metrics() {
            self.validate_metric(&metric);
        }

        if let Some(devices) = node.device() {
            for dev in devices {
                self.validate_device(&dev);
            }
        }
    }

    fn validate_device(&mut self, device: &typed::Device) {
        if device.null().is_some() {
            return;
        }
        let mut count = 0;
        for (ppem, pix) in device.entries() {
            count += 1;
            if ppem.parse_unsigned().is_none() {
                self.error(
                    ppem.range(),
                    "ppem size must be a non-negative 16-bit integer",
                );
            }
            if i8::try_from(pix.parse_signed()).is_err() {
                self.error(
                    pix.range(),
                    "device delta must fit in signed 8-bit integer (-128..=127)",
                );
            }
        }
        if count == 0 {
            self.error(device.range(), "device table must contain at least one entry");
        }
    }

    fn validate_anchor(&mut self, anchor: &typed::Anchor) {
        if let Some(name) = anchor.name()
            && !self.anchor_defs.contains_key(&name.text)
        {
            self.error(name.range(), "undefined anchor name");
        }
        if let Some((one, two)) = anchor.coords() {
            self.validate_metric(&one);
            self.validate_metric(&two);
        }
        if let Some(point) = anchor.contourpoint()
            && point.parse_unsigned().is_none()
        {
            self.error(point.range(), "contourpoint index must be non-negative");
        }
        if let Some((x_dev, y_dev)) = anchor.devices() {
            self.validate_device(&x_dev);
            self.validate_device(&y_dev);
        }
    }

    fn validate_metric(&mut self, metric: &typed::Metric) {
        match metric {
            typed::Metric::Scalar(_) => (), // no validation required
            typed::Metric::Variable(metric) => self.validate_variable_metric(metric),
            typed::Metric::GlyphsAppNumber(number_value) => {
                self.validate_glyphsapp_number_value(&number_value.value())
            }
        }
    }

    fn validate_variable_metric(&mut self, metric: &typed::VariableMetric) {
        let Some(var_info) = self.variation_info else {
            self.error(
                metric.range(),
                "variable metrics only supported in variable font",
            );
            return;
        };

        let mut bare_default_seen = false;
        for location_val in metric.location_values() {
            let Some(location) = location_val.location() else {
                if bare_default_seen {
                    self.error(
                        location_val.range(),
                        "duplicate value for the default location",
                    );
                }
                bare_default_seen = true;
                continue;
            };
            for item in location.items() {
                let Some((_, axis)) = var_info.axis(item.axis_tag().to_raw()) else {
                    self.error(item.axis_tag().range(), "unknown axis");
                    continue;
                };
                let val = item.value().parse();
                match val {
                    super::AxisLocation::User(val) => {
                        let min = axis.min.into_inner().0;
                        let max = axis.max.into_inner().0;
                        if val.0 < min || val.0 > max {
                            self.error(
                                item.value().range(),
                                format!("value exceeds expected range ({min}, {max})"),
                            );
                        }
                    }
                    super::AxisLocation::Design(_) => (), // we don't have info to validate this
                    super::AxisLocation::Normalized(val) => {
                        if val.0 < -1.0 || val.0 > 1.0 {
                            self.error(
                                item.value().range(),
                                "normalized value should be in range (-1.0, 1.0)",
                            );
                        }
                    }
                }
            }
        }
    }

    fn validate_glyphsapp_number_value(&mut self, value: &typed::GlyphsAppNumberValue) {
        match value {
            typed::GlyphsAppNumberValue::Expr(expr) => self.validate_glyphsapp_number_expr(expr),
            typed::GlyphsAppNumberValue::Ident(ident) => self.validate_glyphsapp_number_name(ident),
        }
    }

    fn validate_glyphsapp_number_expr(&mut self, expr: &typed::GlyphsAppNumberExpr) {
        // ensure pattern is (value) [(op) (value)] *and ensure names exist.
        let mut iter = expr.items();
        match iter.next() {
            Some(typed::GlyphsAppExprItem::Operator(op)) => {
                return self.error(op.range(), "expression must begin with value");
            }
            Some(typed::GlyphsAppExprItem::Ident(ident)) => {
                self.validate_glyphsapp_number_name(&ident)
            }
            _ => (),
        }
        while let Some(first) = iter.next() {
            match (&first, iter.next()) {
                (typed::GlyphsAppExprItem::Operator(_), None) => {
                    return self.error(first.range(), "expression should end in value");
                }
                (
                    typed::GlyphsAppExprItem::Operator(_),
                    Some(typed::GlyphsAppExprItem::Operator(op)),
                ) => return self.error(op.range(), "operator can only follow value"),
                (typed::GlyphsAppExprItem::Ident(_) | typed::GlyphsAppExprItem::Lit(_), _) => {
                    return self.error(first.range(), "value cannot follow other value");
                }
                (
                    typed::GlyphsAppExprItem::Operator(_),
                    Some(typed::GlyphsAppExprItem::Ident(ident)),
                ) => self.validate_glyphsapp_number_name(&ident),
                (typed::GlyphsAppExprItem::Operator(_), Some(_)) => (),
            }
        }
    }

    fn validate_glyphsapp_number_name(&mut self, ident: &typed::GlyphsAppNumberName) {
        let Some(var_info) = self.variation_info else {
            self.error(
                ident.range(),
                "glyphsapp number values only supported in variable font",
            );
            return;
        };
        if self.glyphs_app_number_idents.contains(ident.text()) {
            return;
        }
        if var_info.resolve_glyphs_number_value(ident.text()).is_ok() {
            self.glyphs_app_number_idents.insert(ident.text().clone());
            return;
        }
        self.error(ident.range(), "unknown number name");
    }
}

fn range_for_iter<T: AstNode>(mut iter: impl Iterator<Item = T>) -> Option<Range<usize>> {
    let start = iter.next()?.range();
    Some(iter.fold(start, |cur, node| cur.start..node.range().end))
}

fn validate_name_string_encoding(
    platform: u16,
    string: &Token,
) -> Result<(), (Range<usize>, String)> {
    let mut to_scan: &str = string.as_str();
    debug_assert!(to_scan.starts_with('"'));
    debug_assert!(to_scan.ends_with('"'));
    to_scan = &to_scan[1..to_scan.len() - 1];
    let token_start = string.range().start;
    let mut cur_off = 1;
    let mut win_u16 = Vec::new();
    while !to_scan.is_empty() {
        match to_scan.bytes().position(|b| b == b'\\') {
            None => {
                if platform == WIN_PLATFORM_ID {
                    win_u16.extend(to_scan.encode_utf16());
                }
                to_scan = "";
            }
            Some(pos) if platform == WIN_PLATFORM_ID => {
                let range_start = token_start + cur_off + pos;
                if let Some(val) = to_scan.get(pos + 1..pos + 5) {
                    if let Some(idx) = val.bytes().position(|b| !b.is_ascii_hexdigit()) {
                        return Err((
                            range_start + idx..range_start + idx + 1,
                            format!(
                                "invalid escape sequence: '{}' is not a hex digit",
                                val.as_bytes()[idx] as char
                            ),
                        ));
                    }
                    win_u16.extend(to_scan[..pos].encode_utf16());
                    if let Ok(code_unit) = u16::from_str_radix(val, 16) {
                        win_u16.push(code_unit);
                    }
                } else {
                    return Err((
                        range_start..range_start + to_scan[pos..].len(),
                        "windows escape sequences must be four hex digits long".into(),
                    ));
                }
                cur_off += to_scan[..pos].len() + 5;
                to_scan = &to_scan[pos + 5..];
            }
            Some(pos) => {
                let range_start = token_start + cur_off + pos;
                if let Some(val) = to_scan.get(pos + 1..pos + 3) {
                    if let Some(idx) = val.bytes().position(|b| !b.is_ascii_hexdigit()) {
                        return Err((
                            range_start + idx..range_start + idx + 1,
                            format!(
                                "invalid escape sequence: '{}' is not a hex digit",
                                val.as_bytes()[idx] as char
                            ),
                        ));
                    }

                    if let Err(e) = u8::from_str_radix(val, 16) {
                        return Err((
                            range_start..range_start + 3,
                            format!("invalid escape sequence '{e}'"),
                        ));
                    }
                } else {
                    return Err((
                        range_start..range_start + to_scan[pos..].len(),
                        "mac escape sequences must be two hex digits long".into(),
                    ));
                }
                cur_off += to_scan[..pos].len();
                to_scan = &to_scan[pos + 3..];
            }
        }
    }
    if platform == WIN_PLATFORM_ID && String::from_utf16(&win_u16).is_err() {
        return Err((string.range(), "invalid UTF-16 escape sequence".into()));
    }
    Ok(())
}

/// adapted from <https://learn.microsoft.com/en-us/typography/opentype/spec/ibmfc>
fn validate_os2_family_class(raw: u16) -> Result<u16, (u8, u8)> {
    let [cls, subcls] = raw.to_be_bytes();
    match (cls, subcls) {
        (0, _) => Ok(raw),
        (1, 0..=8 | 15) => Ok(raw),
        (2, 0..=2 | 15) => Ok(raw),
        (3, 0..=2 | 15) => Ok(raw),
        (4, 0..=7 | 15) => Ok(raw),
        (5, 0..=5 | 15) => Ok(raw),
        (7, 0..=1 | 15) => Ok(raw),
        (8, 0..=6 | 9 | 10 | 15) => Ok(raw),
        (9, 0..=4 | 15) => Ok(raw),
        (10, 0..=8 | 15) => Ok(raw),
        (12, 0 | 3 | 6 | 7 | 15) => Ok(raw),
        _ => Err((cls, subcls)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn os2_family_class() {
        assert!(validate_os2_family_class(0x0108).is_ok());
        assert!(validate_os2_family_class(0x0008).is_ok());
        assert!(validate_os2_family_class(0x0202).is_ok());
        assert!(validate_os2_family_class(0x0203).is_err());
        assert!(validate_os2_family_class(0x0600).is_err());
    }
}

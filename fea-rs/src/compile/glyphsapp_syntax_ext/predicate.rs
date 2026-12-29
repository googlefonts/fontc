//! Evaluation of Glyphs.app glyph predicate tokens (`$[...]`).
//!
//! Glyphs.app sources can use a predicate token inside a FEA glyph class to
//! select glyphs by an `NSPredicate`-style expression, e.g.
//! `@ss01 = [ $[name endswith 'ss01'] ];`. At compile time we expand the token
//! into the matching glyphs, in glyph order.
//!
//! Supports the attributes `name`, `category`, `subCategory`, `case`, and
//! `unicode`; the operators `beginswith`, `endswith`, `contains`, `like`,
//! `==`/`=`, `!=`/`<>`, `<`, `<=`/`=<`, `>`, `>=`/`=>`; quoted string values,
//! bare `nil` (with `==`/`!=`), bare `case` constants (`noCase`, `upper`,
//! `lower`, `smallCaps`, `minor`, `other` with `==`/`!=`); negation (`not`/`!`);
//! parenthesized grouping `(...)`; and mixed `and`/`&&` and `or`/`||` with
//! standard precedence (`not` > `and` > `or`).
//!
//! The reference implementation is glyphsLib's `TokenExpander`
//! (`Lib/glyphsLib/builder/tokens.py`); we mirror its semantics: operator
//! keywords are case-insensitive, value comparisons are case-sensitive,
//! both single and double quotes are accepted, and matches are emitted in glyph
//! order, de-duplicated. For `or`, glyphsLib accumulates branch-by-branch (all
//! of branch 1's matches in glyph order, then branch 2's new matches, ...)
//! rather than a single glyph-order pass; we reproduce that exactly because the
//! resulting class member order is observable in the compiled tables.
//!
//! Other values must be quoted, as the Glyphs docs require for strings:
//! glyphsLib also accepts bare values, but types some of them as booleans or
//! integers rather than strings, so validation rejects them with a quoting
//! diagnostic instead of mirroring that behavior.
//!
//! The grammar builds a typed [`typed::GlyphsAppPredicate`] AST; validation
//! (`compile::validate`) attaches diagnostics to the offending child, and
//! [`evaluate_predicate`] runs the already-validated tree directly. Like the
//! rest of the compiler, evaluation trusts validation: an unsupported predicate
//! that reaches it is a bug, and panics.

use std::borrow::Cow;
use std::collections::HashSet;
use std::hash::Hash;

use smol_str::SmolStr;

use crate::typed;

/// Per-glyph metadata used to evaluate Glyphs.app `$[...]` predicates.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct GlyphPredicateInfo {
    /// Glyphs category string (e.g. `"Letter"`, `"Number"`, `"Mark"`).
    pub category: Option<SmolStr>,
    /// Glyphs subcategory string (e.g. `"Space"`, `"Decimal Digit"`).
    pub sub_category: Option<SmolStr>,
    /// Glyphs case string (e.g. `"upper"`, `"lower"`, `"smallCaps"`).
    pub case: Option<SmolStr>,
    /// Primary Unicode scalar value, formatted as uppercase hex (`"0041"`).
    pub unicode: Option<u32>,
}

/// Evaluate a validated predicate against a glyph set.
///
/// `glyphs` yields `(id, name)` pairs and MUST be in glyph (GID) order; each
/// `or` branch preserves that order. Results are de-duplicated.
/// `meta_of` supplies optional [`GlyphPredicateInfo`] for each glyph.
///
/// Validation (`compile::validate`) has already rejected unsupported
/// attributes, operators, and values, so evaluation trusts its input like the
/// rest of the compiler; a predicate that violates that invariant is a bug and
/// panics.
///
/// glyphsLib emits predicate matches in *source* glyph order. We only have
/// the GID-ordered glyph map, which equals source order in the common case
/// but not for a source with a custom `glyphOrder` parameter that reorders
/// glyphs relative to the source; in that case a class whose member order is
/// observable (e.g. a parallel class-to-class substitution) could diverge.
/// Resolving this would require threading source order through to fea-rs.
pub(crate) fn evaluate_predicate<'a, 'b, T>(
    node: &typed::GlyphsAppPredicate,
    glyphs: impl IntoIterator<Item = (T, &'a str)>,
    meta_of: impl Fn(T) -> Option<&'b GlyphPredicateInfo>,
) -> Vec<T>
where
    T: Copy + Eq + Hash,
{
    let glyphs: Vec<(T, &'a str, Option<&'b GlyphPredicateInfo>)> = glyphs
        .into_iter()
        .map(|(id, name)| {
            let meta = meta_of(id);
            (id, name, meta)
        })
        .collect();
    eval_or_groups(&node.or_groups(), &glyphs)
}

fn eval_or_groups<T>(
    groups: &[Vec<typed::GlyphsAppPredicateTerm>],
    glyphs: &[(T, &str, Option<&GlyphPredicateInfo>)],
) -> Vec<T>
where
    T: Copy + Eq + Hash,
{
    assert!(!groups.is_empty(), "empty predicates are a parse error");
    if groups.len() == 1 {
        return eval_and_group(&groups[0], glyphs);
    }

    // glyphsLib appends each `OR` branch's matches in turn, keeping the first
    // branch where a glyph matches rather than re-interleaving by glyph order.
    let mut seen = HashSet::new();
    let mut out = Vec::new();
    for group in groups {
        for id in eval_and_group(group, glyphs) {
            if seen.insert(id) {
                out.push(id);
            }
        }
    }
    out
}

fn eval_and_group<T>(
    terms: &[typed::GlyphsAppPredicateTerm],
    glyphs: &[(T, &str, Option<&GlyphPredicateInfo>)],
) -> Vec<T>
where
    T: Copy + Eq + Hash,
{
    assert!(!terms.is_empty(), "empty conjunction is a parse error");
    if terms
        .iter()
        .all(|t| matches!(t, typed::GlyphsAppPredicateTerm::Clause(_)))
    {
        // Hoist each clause's operator and value out of the per-glyph loop;
        // `value.text()` allocates, so compute it exactly once per clause.
        let clauses: Vec<CompiledClause> = terms
            .iter()
            .map(|t| match t {
                typed::GlyphsAppPredicateTerm::Clause(clause) => CompiledClause::from_ast(clause),
                _ => unreachable!(),
            })
            .collect();
        return glyphs
            .iter()
            .filter(|(_, name, meta)| clauses.iter().all(|c| c.matches(name, *meta)))
            .map(|(id, _, _)| *id)
            .collect();
    }

    let mut acc = eval_term(&terms[0], glyphs);
    for term in &terms[1..] {
        if acc.is_empty() {
            break;
        }
        let allowed: HashSet<T> = eval_term(term, glyphs).into_iter().collect();
        acc.retain(|id| allowed.contains(id));
    }
    acc
}

fn eval_term<T>(
    term: &typed::GlyphsAppPredicateTerm,
    glyphs: &[(T, &str, Option<&GlyphPredicateInfo>)],
) -> Vec<T>
where
    T: Copy + Eq + Hash,
{
    match term {
        typed::GlyphsAppPredicateTerm::Clause(clause) => {
            let compiled = CompiledClause::from_ast(clause);
            glyphs
                .iter()
                .filter(|(_, name, meta)| compiled.matches(name, *meta))
                .map(|(id, _, _)| *id)
                .collect()
        }
        typed::GlyphsAppPredicateTerm::Not(not) => {
            let excluded: HashSet<T> = eval_term(&not.term(), glyphs).into_iter().collect();
            glyphs
                .iter()
                .filter(|(id, _, _)| !excluded.contains(id))
                .map(|(id, _, _)| *id)
                .collect()
        }
        typed::GlyphsAppPredicateTerm::Group(group) => eval_or_groups(&group.or_groups(), glyphs),
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum PredicateAttr {
    Name,
    Category,
    SubCategory,
    Case,
    Unicode,
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum PredicateExpected {
    Nil,
    Str(SmolStr),
}

struct CompiledClause {
    attr: PredicateAttr,
    op: typed::GlyphsAppPredicateOp,
    expected: PredicateExpected,
}

impl CompiledClause {
    fn from_ast(clause: &typed::GlyphsAppPredicateClause) -> Self {
        let attr = match clause.attr().text().as_str() {
            "name" => PredicateAttr::Name,
            "category" => PredicateAttr::Category,
            "subCategory" => PredicateAttr::SubCategory,
            "case" => PredicateAttr::Case,
            "unicode" => PredicateAttr::Unicode,
            other => {
                panic!("unsupported predicate attribute '{other}' should be rejected by validation")
            }
        };
        let value = clause.value();
        let expected = match value {
            typed::GlyphsAppPredicateValue::Bare(_) if value.text() == "nil" => {
                PredicateExpected::Nil
            }
            _ => PredicateExpected::Str(value.text().into()),
        };
        Self {
            attr,
            op: clause.op(),
            expected,
        }
    }

    fn matches(&self, name: &str, meta: Option<&GlyphPredicateInfo>) -> bool {
        let got: Option<Cow<'_, str>> = match self.attr {
            PredicateAttr::Name => Some(Cow::Borrowed(name)),
            PredicateAttr::Category => meta.and_then(|m| m.category.as_deref()).map(Cow::Borrowed),
            PredicateAttr::SubCategory => meta
                .and_then(|m| m.sub_category.as_deref())
                .map(Cow::Borrowed),
            PredicateAttr::Case => meta.and_then(|m| m.case.as_deref()).map(Cow::Borrowed),
            PredicateAttr::Unicode => meta
                .and_then(|m| m.unicode)
                .map(|cp| Cow::Owned(format!("{cp:04X}"))),
        };

        use typed::GlyphsAppPredicateOp as Op;
        match &self.expected {
            PredicateExpected::Nil => match self.op {
                Op::Eq(_) => got.is_none(),
                Op::Ne(_) => got.is_some(),
                _ => unreachable!("nil with non-equality op is rejected by validation"),
            },
            PredicateExpected::Str(expected) => {
                let expected = expected.as_str();
                match self.op {
                    Op::Eq(_) => got.as_deref() == Some(expected),
                    Op::Ne(_) => got.as_deref() != Some(expected),
                    Op::BeginsWith(_) => got.as_deref().is_some_and(|g| g.starts_with(expected)),
                    Op::EndsWith(_) => got.as_deref().is_some_and(|g| g.ends_with(expected)),
                    Op::Contains(_) => got.as_deref().is_some_and(|g| g.contains(expected)),
                    Op::Like(_) => got.as_deref().is_some_and(|g| fnmatchcase(g, expected)),
                    // glyphsLib compares strings with Python's `<`/`<=`/`>`/`>=`,
                    // i.e. lexicographic string ordering. Rust's `str` ordering
                    // is UTF-8 byte order, which equals Unicode code point
                    // order, matching Python for every valid string.
                    Op::Lt(_) => got.as_deref().is_some_and(|g| g < expected),
                    Op::Le(_) => got.as_deref().is_some_and(|g| g <= expected),
                    Op::Gt(_) => got.as_deref().is_some_and(|g| g > expected),
                    Op::Ge(_) => got.as_deref().is_some_and(|g| g >= expected),
                    Op::Matches(_) => unreachable!("matches is rejected by validation"),
                }
            }
        }
    }
}

/// Match `text` against a case-sensitive shell wildcard pattern, matching
/// Python's `fnmatch.fnmatchcase` (`*`, `?`, `[seq]`, `[!seq]`).
fn fnmatchcase(text: &str, pattern: &str) -> bool {
    let text: Vec<char> = text.chars().collect();
    let pat: Vec<char> = pattern.chars().collect();
    let (mut ti, mut pi) = (0usize, 0usize);
    let mut star_pi: Option<usize> = None;
    let mut star_ti = 0usize;

    while ti < text.len() {
        if pi < pat.len() {
            match pat[pi] {
                '*' => {
                    star_pi = Some(pi);
                    star_ti = ti;
                    pi += 1;
                    continue;
                }
                '?' => {
                    ti += 1;
                    pi += 1;
                    continue;
                }
                '[' => {
                    if let Some((matched, next_pi)) = match_char_class(&pat, pi, text[ti]) {
                        if matched {
                            ti += 1;
                            pi = next_pi;
                            continue;
                        }
                    } else if text[ti] == '[' {
                        // Unclosed `[` is matched literally.
                        ti += 1;
                        pi += 1;
                        continue;
                    }
                }
                ch if ch == text[ti] => {
                    ti += 1;
                    pi += 1;
                    continue;
                }
                _ => (),
            }
        }

        if let Some(sp) = star_pi {
            star_ti += 1;
            ti = star_ti;
            pi = sp + 1;
        } else {
            return false;
        }
    }

    while pi < pat.len() && pat[pi] == '*' {
        pi += 1;
    }
    pi == pat.len()
}

/// Parse and match a `[seq]` / `[!seq]` character class starting at `pat[start] == '['`.
///
/// Returns `None` if there is no closing `]`, so the caller treats `[` literally.
fn match_char_class(pat: &[char], start: usize, ch: char) -> Option<(bool, usize)> {
    let mut i = start + 1;
    if i >= pat.len() {
        return None;
    }
    let negated = pat[i] == '!';
    if negated {
        i += 1;
    }
    let content_start = i;
    if i < pat.len() && pat[i] == ']' {
        i += 1;
    }
    while i < pat.len() && pat[i] != ']' {
        i += 1;
    }
    if i >= pat.len() {
        return None;
    }
    let end = i;

    let mut matched = false;
    let mut j = content_start;
    while j < end {
        if j + 2 < end && pat[j + 1] == '-' {
            let lo = pat[j];
            let hi = pat[j + 2];
            if lo <= ch && ch <= hi {
                matched = true;
                break;
            }
            j += 3;
        } else {
            if pat[j] == ch {
                matched = true;
                break;
            }
            j += 1;
        }
    }
    Some((if negated { !matched } else { matched }, end + 1))
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use super::*;
    use crate::token_tree::typed::AstNode;

    /// Parse `$[inner]` through the real lexer + grammar, so these tests
    /// exercise the same path the compiler uses.
    fn parse_predicate(inner: &str) -> typed::GlyphsAppPredicate {
        let src = format!("$[{inner}]");
        let (node, diags, err_str) = crate::parse::grammar::debug_parse_output(&src, |parser| {
            crate::parse::grammar::eat_glyphs_predicate(parser, crate::TokenSet::EMPTY);
        });
        assert!(
            !diags.iter().any(|diag| diag.is_error()),
            "`{inner}` produced parse errors that would stop real compilation, so \
             this evaluator test would be exercising a recovered parse:\n{err_str}"
        );
        typed::GlyphsAppPredicate::cast(&node)
            .unwrap_or_else(|| panic!("`{inner}` did not parse as a predicate"))
    }

    // evaluate against a list of (id, name) pairs given in glyph order.
    fn eval(inner: &str, glyphs: &[(u16, &str)]) -> Vec<u16> {
        evaluate_predicate(
            &parse_predicate(inner),
            glyphs.iter().map(|(id, name)| (*id, *name)),
            |_| None,
        )
    }

    fn eval_with_meta(
        inner: &str,
        glyphs: &[(u16, &str)],
        meta: &HashMap<u16, GlyphPredicateInfo>,
    ) -> Vec<u16> {
        evaluate_predicate(
            &parse_predicate(inner),
            glyphs.iter().map(|(id, name)| (*id, *name)),
            |id| meta.get(&id),
        )
    }

    fn names<'a>(inner: &str, glyphs: &[(u16, &'a str)]) -> Vec<&'a str> {
        let ids = eval(inner, glyphs);
        ids.iter()
            .map(|id| glyphs.iter().find(|(g, _)| g == id).unwrap().1)
            .collect()
    }

    fn sample() -> Vec<(u16, &'static str)> {
        // a small glyph order with arabic-ish suffixes plus some plain glyphs
        [
            "A",
            "A.sc",
            "B",
            "behDotless-ar.init",
            "behDotless-ar.init.fbeh2",
            "behDotless-ar.medi",
            "meem-ar.init",
            "meem-ar.medi",
            "ss01.a",
            "x.ss01",
        ]
        .iter()
        .enumerate()
        .map(|(i, n)| (i as u16, *n))
        .collect()
    }

    #[test]
    fn endswith_single_quote() {
        // DynaPuff form
        let glyphs = sample();
        assert_eq!(names("name endswith 'ss01'", &glyphs), vec!["x.ss01"]);
    }

    #[test]
    fn contains_double_quote() {
        let glyphs = sample();
        assert_eq!(
            names("name contains \"meem-ar\"", &glyphs),
            vec!["meem-ar.init", "meem-ar.medi"]
        );
    }

    #[test]
    fn beginswith() {
        let glyphs = sample();
        assert_eq!(
            names("name beginswith \"behDotless\"", &glyphs),
            vec![
                "behDotless-ar.init",
                "behDotless-ar.init.fbeh2",
                "behDotless-ar.medi"
            ]
        );
    }

    #[test]
    fn flat_and_with_not_equal() {
        // Noto Nastaliq Urdu form: contains X and name != Y and name != Z
        let glyphs = sample();
        assert_eq!(
            names(
                "name contains \"behDotless-ar.init\" and name != \"behDotless-ar.init.fbeh2\"",
                &glyphs
            ),
            vec!["behDotless-ar.init"]
        );
    }

    #[test]
    fn flat_or() {
        let glyphs = sample();
        assert_eq!(
            names(
                "name contains \"meem-ar.init\" or name contains \"meem-ar.medi\"",
                &glyphs
            ),
            vec!["meem-ar.init", "meem-ar.medi"]
        );
    }

    #[test]
    fn or_preserves_clause_order_not_glyph_order() {
        // A clause-2 match precedes a clause-1 match in glyph order. glyphsLib
        // emits clause-1 matches first, THEN clause-2's new matches -- NOT pure
        // glyph order. Glyph order here is [medi(0), init(1)].
        let glyphs = [(0u16, "x.medi"), (1u16, "x.init")];
        // clause 1 = init, clause 2 = medi -> expect [init, medi], not [medi, init]
        assert_eq!(
            eval(
                "name endswith \".init\" or name endswith \".medi\"",
                &glyphs
            ),
            vec![1, 0]
        );
    }

    #[test]
    fn or_dedups() {
        // a glyph matching both clauses appears once, at its first-clause position
        let glyphs = [(0u16, "ab"), (1u16, "ba")];
        assert_eq!(
            eval("name contains \"a\" or name contains \"b\"", &glyphs),
            vec![0, 1]
        );
    }

    #[test]
    fn empty_result_is_empty() {
        let glyphs = sample();
        assert!(eval("name endswith \"zzzz\"", &glyphs).is_empty());
    }

    #[test]
    fn operator_keywords_case_insensitive() {
        let glyphs = sample();
        assert_eq!(names("name ENDSWITH 'ss01'", &glyphs), vec!["x.ss01"]);
        assert_eq!(
            names(
                "name contains \"meem-ar.init\" OR name contains \"meem-ar.medi\"",
                &glyphs
            ),
            vec!["meem-ar.init", "meem-ar.medi"]
        );
    }

    #[test]
    fn value_case_sensitive() {
        let glyphs = [(0u16, "A.sc"), (1u16, "a.sc")];
        assert_eq!(eval("name beginswith \"A\"", &glyphs), vec![0]);
    }

    #[test]
    fn symbolic_aliases() {
        let glyphs = [(0u16, "a"), (1u16, "b")];
        assert_eq!(eval("name = \"a\"", &glyphs), vec![0]);
        assert_eq!(eval("name == \"a\"", &glyphs), vec![0]);
        assert_eq!(eval("name != \"a\"", &glyphs), vec![1]);
        assert_eq!(eval("name <> \"a\"", &glyphs), vec![1]);
    }

    #[test]
    fn relational_operators_are_lexicographic() {
        // glyphsLib compares the name string with Python's relational operators,
        // i.e. lexicographic ordering.
        let glyphs = [(0u16, "a"), (1u16, "m"), (2u16, "z")];
        assert_eq!(eval("name < \"m\"", &glyphs), vec![0]);
        assert_eq!(eval("name <= \"m\"", &glyphs), vec![0, 1]);
        assert_eq!(eval("name > \"m\"", &glyphs), vec![2]);
        assert_eq!(eval("name >= \"m\"", &glyphs), vec![1, 2]);
    }

    #[test]
    fn quoted_boolean_word_is_a_plain_string() {
        // glyphsLib types a *bare* value starting with yes/true/no/false as a
        // boolean (validation rejects such unquoted values). Quoting bypasses
        // the boolean typing and selects the named glyph, as it does in
        // glyphsLib.
        let glyphs = [(0u16, "noon"), (1u16, "a")];
        assert_eq!(eval("name == \"noon\"", &glyphs), vec![0]);
    }

    #[test]
    fn fnmatch_wildcards_and_classes() {
        assert!(fnmatchcase("Sacute", "S?cute"));
        assert!(fnmatchcase("Sacute", "S*"));
        assert!(!fnmatchcase("Sacute", "Sacut"));
        assert!(fnmatchcase("A", "A"));
        assert!(!fnmatchcase("a", "A"));
        assert!(fnmatchcase("a", "[abc]"));
        assert!(fnmatchcase("c", "[a-z]"));
        assert!(!fnmatchcase("d", "[abc]"));
        assert!(fnmatchcase("d", "[!abc]"));
        assert!(!fnmatchcase("a", "[!abc]"));
        assert!(fnmatchcase("]", "[]]"));
        assert!(fnmatchcase("a", "[!]]"));
        assert!(fnmatchcase("a[b", "a[b"));
        assert!(fnmatchcase("abc123def", "a*3*f"));
    }

    #[test]
    fn negation_and_parentheses_and_precedence() {
        let glyphs = [(0u16, "A"), (1u16, "A.sc"), (2u16, "B"), (3u16, "B.sc")];
        assert_eq!(eval("not name endswith '.sc'", &glyphs), vec![0, 2]);
        assert_eq!(eval("! name endswith '.sc'", &glyphs), vec![0, 2]);
        assert_eq!(eval("!name endswith '.sc'", &glyphs), vec![0, 2]);
        assert_eq!(eval("not not name == 'A'", &glyphs), vec![0]);
        // `and` binds tighter than `or`:
        // `A or B and .sc` == `A or (B and .sc)` -> [0, 3]
        assert_eq!(
            eval(
                "name == 'A' or name beginswith 'B' and name endswith '.sc'",
                &glyphs
            ),
            vec![0, 3]
        );
        // `(A or B) and .sc` -> [1, 3]
        assert_eq!(
            eval(
                "(name beginswith 'A' or name beginswith 'B') and name endswith '.sc'",
                &glyphs
            ),
            vec![1, 3]
        );
        // `not (A or B)` -> [1, 3]
        assert_eq!(
            eval("not (name == 'A' or name == 'B')", &glyphs),
            vec![1, 3]
        );
    }

    #[test]
    fn metadata_zalando_and_borel_predicates() {
        let glyphs = [
            (0u16, "A"),
            (1u16, "AE"),
            (2u16, "AE.alt"),
            (3u16, "C"),
            (4u16, "a"),
            (5u16, "zero"),
            (6u16, "space"),
        ];
        let meta = HashMap::from([
            (
                0,
                GlyphPredicateInfo {
                    category: Some("Letter".into()),
                    sub_category: None,
                    case: Some("upper".into()),
                    unicode: Some(0x0041),
                },
            ),
            (
                1,
                GlyphPredicateInfo {
                    category: Some("Letter".into()),
                    sub_category: None,
                    case: Some("upper".into()),
                    unicode: Some(0x00C6),
                },
            ),
            (
                2,
                GlyphPredicateInfo {
                    category: Some("Letter".into()),
                    sub_category: None,
                    case: Some("upper".into()),
                    unicode: None,
                },
            ),
            (
                3,
                GlyphPredicateInfo {
                    category: Some("Letter".into()),
                    sub_category: None,
                    case: Some("upper".into()),
                    unicode: Some(0x0043),
                },
            ),
            (
                4,
                GlyphPredicateInfo {
                    category: Some("Letter".into()),
                    sub_category: None,
                    case: Some("lower".into()),
                    unicode: Some(0x0061),
                },
            ),
            (
                5,
                GlyphPredicateInfo {
                    category: Some("Number".into()),
                    sub_category: Some("Decimal Digit".into()),
                    case: None,
                    unicode: Some(0x0030),
                },
            ),
            (
                6,
                GlyphPredicateInfo {
                    category: Some("Separator".into()),
                    sub_category: Some("Space".into()),
                    case: None,
                    unicode: Some(0x0020),
                },
            ),
        ]);

        assert_eq!(
            eval_with_meta("category like 'Number'", &glyphs, &meta),
            vec![5]
        );
        assert_eq!(
            eval_with_meta("subCategory like 'Space'", &glyphs, &meta),
            vec![6]
        );
        assert_eq!(eval_with_meta("unicode == nil", &glyphs, &meta), vec![2]);
        assert_eq!(eval_with_meta("case == nil", &glyphs, &meta), vec![5, 6]);
        assert_eq!(
            eval_with_meta("case == upper", &glyphs, &meta),
            vec![0, 1, 2, 3]
        );
        assert_eq!(
            eval_with_meta(
                "category like \"Letter\" && case==upper && unicode != nil && (name beginswith \"AE\" OR name beginswith \"C\" OR name beginswith \"E\" OR name beginswith \"T\" OR name beginswith \"X\")",
                &glyphs,
                &meta
            ),
            vec![1, 3]
        );
    }
}

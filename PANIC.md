# `fontc` Workspace Panic Audit

An actionable catalog of potential runtime panics across non-test production code in all 12 `fontc` workspace crates. Designed for an engineer or agent to work through systematically, eliminating unrecoverable aborts from untrusted inputs and internal invariant failures.

## Scope & Methodology

- **In scope:** Non-test production Rust code across all 12 workspace crates (`fea-rs`, `fontdrasil`, `fontir`, `glyphs-reader`, `ascii_plist_derive`, `glyphs2fontir`, `ufo2fontir`, `fontra2fontir`, `fontc`, `otl-normalizer`, `fontc_crater`, `fontbe`).
- **Excluded:** `#[cfg(test)]` modules, `tests/`, `benches/`, `examples/`, and test-only helper files (e.g. `compile/merge/test_helpers.rs`, `test_util.rs`, `features/test_helpers.rs`, `test_helpers.rs`).
- **Impact of `panic = "abort"`:** Release builds compiled with `panic = "abort"` turn every panic below into an unrecoverable process abort (no unwinding, no catching, no partial error recovery).
- **Concurrency & lock poisoning:** `fontdrasil` and `fontir` use `parking_lot::RwLock`, which does **not** poison locks and therefore does not panic on lock acquisition. By contrast, `std::sync::Mutex::lock().unwrap()` sites **can** panic if a prior holder panicked (flagged in `glyphs-reader/src/font.rs:37`, `fontc/src/workload.rs:628,662`, and `fontc_crater/src/ci/progress.rs:93`). No `RefCell::borrow_mut`, `Mutex`/`RwLock::lock`, `clamp`, `swap_remove`, or `f64::partial_cmp().unwrap()` were found in `fea-rs`, and no `Mutex`/`RwLock` lock unwraps or `RefCell::borrow_mut` were found in `fontbe`.
- **`debug_assert*`:** Compiled out in release builds; tracked separately in the summary table and noted inline where reported. They do not abort release binaries, though they can mask invariants during testing if left unchecked.
- **Crate classification:**
  - **Runtime libraries** (`fea-rs`, `fontdrasil`, `fontir`, `glyphs-reader`, `glyphs2fontir`, `ufo2fontir`, `fontra2fontir`, `fontc` lib, `otl-normalizer` lib, `fontbe`): Highest priority—panics here abort downstream callers and font compilers.
  - **Compile-time proc-macro** (`ascii_plist_derive`): Panics occur only at Rust compile time while expanding derive macros, never at font-compilation runtime.
  - **CLI / CI binaries** (`fontc_crater`, `fontc` bin, `fea-rs/src/bin/*`, `fea-rs/src/util/ttx.rs`, `otl-normalizer/src/main.rs`, `fontbe/src/bin/check_unicode_props.rs`): Lower priority; classified Low or Out of Scope.

### Severity Definitions

- **High:** Reachable from untrusted, malformed, or extreme font / FEA / UFO / Glyphs / Fontra / binary table input.
- **Medium:** Internal invariant violations, validation gaps, or integer cast overflows that should return `Result`/`Option`/diagnostic instead of panicking.
- **Low:** Static invariants, parser-checked AST accessors, guarded indexing, `#[doc(hidden)]` test helpers, non-panicking float divisions, compile-time proc-macros, or CLI/CI-only tooling.

---

> **Status:** **48 / 48 High-severity findings FIXED** (migrated to `Result` / `Option` / diagnostic errors; `cargo check --workspace --tests` passes). **86 Medium-severity** findings remain open below.

## Executive Summary

All counts in the main table represent **logical finding groups** as listed in the crate sections below. Individual **call-site counts** are noted separately in parentheses only where the audit reported exact site counts.

| Crate | Kind | High (groups) | Medium (groups) | Low (groups) | `debug_assert*` (sites) | Notes |
|---|---|---:|---:|---:|---:|---|
| `fea-rs` | lib + bin | 7 | 11 | 8 | 15 | Raw scan: 183 explicit panics, 378 unwrap/expect (368 Option/Result + 10 `parser`/`rewriter.expect`) |
| `fontdrasil` | lib | 1 | 8 | *(see `fontir`)* | 0 | Uses `parking_lot::RwLock`; combined `fontdrasil`+`fontir` Low = 31 groups |
| `fontir` | lib | 2 | 22 | *(31 combined)* | 3 | `fontdrasil`+`fontir` combined report: 62 groups (3 High, 28 Medium, 31 Low) |
| `glyphs-reader` | lib | 15 | 5 | *(4 cat. groups)* | 0 | See footnote below on #9 combined totals |
| `ascii_plist_derive` | proc-macro | 0 | 0 | 2 | 0 | Compile-time only (`glyphs-reader/ascii_plist_derive`) |
| `glyphs2fontir` | lib | 1 | 7 | *(4 cat. groups)* | 2 | See footnote below on #9 combined totals |
| `ufo2fontir` | lib | 3 (6 sites) | 2 (2 sites) | 6 (16 sites) | 0 | — |
| `fontra2fontir` | lib | 2 (2 sites) | 2 (5 sites) | 3 (6 sites) | 0 | — |
| `fontc` | lib + bin | 0 | 3 (20 sites) | 2 (2 sites) | 0 | Medium sites are in lib (`workload.rs`, `work.rs`) |
| `otl-normalizer` | lib + bin | 7 (39+ sites) | 3 (3 sites) | 3 (6 sites) | 0 | High sites are malformed binary OpenType table parsing |
| `fontc_crater` | bin (CI tool) | 0 | 0 | 7 (~40 sites) | 0 | CI-only binary |
| `fontbe` | lib + bin | 10 | 23 | 11 | 2 | `varc.rs` (1), `features/kern.rs` (1) |
| **Total (listed groups)** | **12 crates** | **48** | **86** | **—** | **22** | Exact Low total omitted where crates reported combined/category counts |

> **Audit reconciliation notes:**
> - For `fontdrasil` + `fontir`, the scan summary reported 3 High, 28 Medium, and 31 Low groups combined (62 total), with Low items grouped across both crates; individual Medium bullets listed below sum to 8 (`fontdrasil`) + 22 (`fontir`) = 30.
> - For `glyphs-reader` + `ascii_plist_derive` + `glyphs2fontir`, the scan summary reported 17 High, 11 Medium, and 35 Low groups combined; individual High/Medium items listed below sum to 16 High (15 + 0 + 1) and 12 Medium (5 + 0 + 7).

---

## Overarching Patterns

1. **Unchecked narrowing casts (`try_into().unwrap()` / `expect`) on glyph, axis, feature, and lookup counts:**
   - `fea-rs`: `Maxp::new(glyph_map.len().try_into().unwrap())`, `next_feature.try_into().expect("ran out of u16s")`, `to_gpos_id_or_die`/`to_gsub_id_or_die`, `self.axes.len().try_into().unwrap()`, `num_named_parameters.try_into().unwrap()`, `source.rs`/`diagnostic.rs` `usize -> u32`.
   - `fontir`: `g.try_into().unwrap()` (`GlyphId` → `GlyphId16`), `axis_index.try_into().unwrap()` (`usize` → `u16`).
   - `ufo2fontir`: `nr.name_id/platform_id/encoding_id/language_id.try_into().unwrap()`.
   - `otl-normalizer`: `lookup_id.try_into().unwrap()` (`usize` → `u16`).
   - `fontbe`: `self.axes.len().try_into().unwrap()`, `axis_count.try_into().unwrap()`, `glyph_order.len().try_into().unwrap()`.
2. **Direct indexing & slicing (`[i]`, `[a..b]`) instead of `.get()`:**
   - Empty collection assumptions (`colors.palettes[0]`, `p[0]`, `font.masters[0]`, `self.masters[self.default_master_idx]`).
   - Unchecked bit/index bounds (`unicode_range[idx]`, `codepage_range[idx]` with off-by-one `assert!(bit <= 32)`, `component_anchors[*index - 1]`, `self.points[start..*end + 1]`, `deltas[start..end]`, `gradient.start[0..1]`).
   - Map indexing (`ir_glyph.sources()[&loc]`, `glyph.sources()[loc]`, `region.axis_tents[tag]`).
3. **Validation gaps falling through to `panic!` / `unimplemented!` / `unreachable!`:**
   - `fea-rs`: `ElidedFallbackNameID` missing (`//FIXME: validate`), `unimplemented!("anon")`, `_ => panic!("missed validation")`, lookup mismatch panics.
   - `glyphs-reader`: `assert!(!glyph_name.is_empty())`, `assert!(attributes.axis_rules.is_empty())`, `assert!(lower <= default <= upper)`.
   - `fontbe`: `assert!(!contour.is_empty())`, `convert_to_quadratic` panics/unreachable, cyclic composite glyph `assert!`, `unreachable!("We prevalidated...")`.
4. **UTF-8 byte slicing & integer underflow:**
   - `glyphs-reader/src/plist.rs:725` (`&self.content[start..end]` straddling multi-byte UTF-8).
   - `glyphs-reader/src/font.rs:1921` (`&self.name[start..=end]` when `}` precedes `{`).
   - `glyphs-reader/src/plist.rs:940` (`&raw[1..raw.len() - 1]` when `len < 2` or non-ASCII).
   - `fontc_crater/src/ci.rs:622` (`&token[token.len() - 10..]` when `len < 10` or non-ASCII).
   - `fea-rs/src/parse/source.rs:251` (`self.line_offsets[line_number - 1]` when `line_number == 0`).
   - `fontdrasil/src/types.rs:286` (`(value - 1) as usize` underflow when `value == 0`).
   - `otl-normalizer/src/glyf/iup.rs:15-17` (`n - 4` underflow when `coords.len() < 4`).
   - `fontir/src/ir/erase_open_corners.rs:221` (`i % (self.els.len() - 1) + 1` when `len <= 1`).
5. **Unchecked `assert!` / `unwrap()` on numeric parsing & float bounds:**
   - `fea-rs`: `String::from_utf16().unwrap()` (lone surrogates), `u16::from_str_radix().unwrap()`, `parse_unsigned().unwrap()`.
   - `glyphs-reader`: `parse().unwrap()` in `FromPlist for Affine`, `parse_node_from_string`, `parse_codepoint_str`, `weight_class`/`width_class`, `Point::parse_plist`.
   - `fontdrasil` / `fontra2fontir`: `lerp` `assert!((0_f64..=1_f64).contains(&t))` and `clamp(min, max)` on potentially `NaN` or inverted/overflowing bounds.
6. **Unchecked `std::sync::Mutex::lock().unwrap()`:**
   - `glyphs-reader/src/font.rs:37`, `fontc/src/workload.rs:628,662`, `fontc_crater/src/ci/progress.rs:93`.

---

## Recommended Fix Priority / Roadmap

### Phase 1: High-Severity Runtime Library Panics (48 groups — ALL FIXED)
Input-reachable aborts across font parsers, IR builders, FEA compiler, backend table builders, and OpenType normalizer:
1. **`glyphs-reader`** (15 groups) — UTF-8/slice panics, numeric/node/codepoint parsing unwraps, dangling component ref, empty palette/masters, smart component axis limits & range asserts.
2. **`fontbe`** (10 groups) — off-by-one `os2.rs` bitset asserts, empty `cpal` palettes, invalid `cmap` codepoint, `glyphs.rs` source lookup / empty contour / quadratic conversion, cyclic composite glyph assert, `varc.rs` component count, `marks.rs` `index == 0` underflow.
3. **`fea-rs`** (7 groups) — UTF-16 lone surrogate in `name.rs`, missing `ElidedFallbackNameID`, `unimplemented!("anon")`, `stat.rs` flag bits, `os2.rs` code page, `compile_ctx.rs` missed validation & numeric unwraps, `source.rs:251` line offset underflow/OOB.
4. **`otl-normalizer`** (7 groups, 39+ sites) — malformed binary GDEF/GPOS/cmap/`glyf`/IUP table parsing unwraps, `n - 4` underflow, non-monotonic `end_pts_of_contours`.
5. **`ufo2fontir`** (3 groups, 6 sites) — `openTypeNameRecords` `try_into().unwrap()`, missing designspace axis `min`/`max`, unnamed `.glif` `<anchor>`.
6. **`fontir`** (2 groups) & **`fontdrasil`** (1 group) — `GlyphId -> GlyphId16`, `axis_index -> u16`, `lerp` NaN/overflow `assert!`.
7. **`fontra2fontir`** (2 groups, 2 sites) — `>= 1000` glyph-local axes tag overflow, `clamp` with `min > max` or `NaN`.
8. **`glyphs2fontir`** (1 group) — `gradient.start[0..1]` / `gradient.end[0..1]` slice bounds.

### Phase 2: Medium-Severity Library Invariants & Overflows (86 groups)
Convert panicking internal assumptions, cast overflows, and `std::sync::Mutex` poison unwraps into `Result`/`Option` errors:
- Start with `fontc` lib (`workload.rs` scheduler/channel/mutex errors and `work.rs`), `fontbe` (23 groups), `fontir` (22 groups), `fea-rs` (11 groups), `fontdrasil` (8 groups), `glyphs2fontir` (7 groups), `glyphs-reader` (5 groups), `otl-normalizer` (3 groups), `ufo2fontir` (2 groups), `fontra2fontir` (2 groups).

### Phase 3: Low-Severity / Guarded Invariants
Opportunistically harden when touching nearby files (replace `.unwrap()` with `if let`, remove redundant `assert!` preconditions, clean up `#[doc(hidden)]` helpers if desired).

### Out of Scope / Optional
- **Compile-time proc-macro:** `glyphs-reader/ascii_plist_derive` (2 Low groups — nice-to-have `syn::Error` improvement).
- **CLI / CI-only tooling:** `fontc_crater` (7 groups), `fea-rs/src/bin/*`, `fea-rs/src/util/ttx.rs`, `otl-normalizer/src/main.rs`, `fontbe/src/bin/check_unicode_props.rs`, `fontc/src/version.rs`.

---

## Complete Findings by Crate

### 1. `fea-rs` (lib + bin)

Raw pattern scan totals: **183** explicit panics (`panic!`/`todo!`/`unimplemented!`/`unreachable!`/`assert*!`), **378** unwrap/expect calls (incl. 10 `parser.expect`/`rewriter.expect` — **368** Option/Result `.unwrap()`/`.expect()`), **15** `debug_assert*`.

#### High Severity (7 groups — 7/7 FIXED)

- [x] **`fea-rs/src/compile/tables/name.rs:132`** (also `:122-126,141-145`) — `Unwrap/Expect`, `Indexing/Slicing`
  - Code: `parse_win`: `String::from_utf16(&out_u16).unwrap()`; `work[pos + 1..pos + 5]`; `u16::from_str_radix(code, 16).unwrap()`.
  - Why: `validate_name_string_encoding` (`compile/validate.rs:1606`) checks that `\XXXX` has 4 hex digits, **not** that UTF-16 code units are valid (unpaired surrogates like `\D800` panic in `from_utf16().unwrap()`).
  - Fix: Return `Result` / emit validation error in `validate_name_string_encoding` rejecting lone surrogates; replace `.unwrap()` and slicing with `.get()` + error handling.
- [x] **`fea-rs/src/compile/tables/stat.rs:64`** — `Explicit panic`
  - Code: `StatBuilder::build`: `panic!("ElidedFallbackNameID '{id}' does not exist in font")`.
  - Why: `resolve_stat` (`compile_ctx.rs:1667`) has `//FIXME: validate`; any FEA file referencing a missing `ElidedFallbackNameID` aborts compilation.
  - Fix: Validate ID exists in `name_builder` (or report a compiler diagnostic / return `Err`).
- [x] **`fea-rs/src/compile/validate.rs:115`** — `Explicit panic`
  - Code: `unimplemented!("anon")` when encountering a top-level `Kind::AnonKw` block.
  - Why: Parser accepts `anon <tag> { ... } <tag>;` (`parse/grammar/mod.rs:323`), so valid FEA syntax hits `unimplemented!`.
  - Fix: Implement handling or emit a validation warning/error instead of panicking.
- [x] **`fea-rs/src/compile/tables/stat.rs:105,134`** — `Unwrap/Expect`
  - Code: `write_stat::AxisValueTableFlags::from_bits(axis_value.flags).unwrap()` (and `format4.flags`).
  - Why: If invalid flag bits reach `StatBuilder::build` (e.g., via unvalidated FEA/builder input), `from_bits` returns `None`.
  - Fix: validate flag bits during `validate.rs` or use `from_bits_truncate` / return `Err`.
  - **Fixed (#32):** Replaced `from_bits(...).unwrap()` with `from_bits(...).ok_or_else(|| Diagnostic::error(...))?`, propagated through `StatBuilder::build -> Result<write_stat::Stat, Diagnostic>`.
- [x] **`fea-rs/src/compile/tables/os2.rs:53`** — `Unwrap/Expect`
  - Code: `CodePageRange::add_code_page`: `let bit = Self::bit_for_code_page(page).unwrap();`.
  - Why: Called from `compile_ctx.rs:1640` with `val.parse_unsigned().unwrap()`. If validation misses an unknown code page number, this panics.
  - Fix: Return `Result<(), _>` from `add_code_page` and emit a diagnostic on unknown code page.
- [x] **`fea-rs/src/compile/compile_ctx.rs:1895` & `1669,1681,1649,1588,1599`** (also `1640,1814,1837,1887,1891`) — `Explicit panic` / `Unwrap/Expect`
  - Code: `resolve_name_spec` (`:1895`): `_ => panic!("missed validation")`; also `:1887,1891` `parse().unwrap()`. `resolve_os2`/`resolve_stat`/`resolve_name` (`:1588,1599,1640,1649,1669,1681,1814,1837`): multiple `parse_unsigned().unwrap()` / `parse().unwrap()` on FEA numeric tokens (noted with `//FIXME: validate` in `resolve_stat`).
  - Why: Unvalidated numeric/name tokens abort compilation.
  - Fix: Emit diagnostics and skip/default instead of unwrapping/panicking.
- [x] **`fea-rs/src/parse/source.rs:251`** — `Indexing/Slicing`
  - Code: `pub fn offset_for_line_number(&self, line_number: usize) -> usize { self.line_offsets[line_number - 1] }`.
  - Why: Public API panics on `line_number == 0` (underflow) or `line_number > lines` (OOB).
  - Fix: Return `Option<usize>` via `line_number.checked_sub(1).and_then(|i| self.line_offsets.get(i).copied())`.
  - **Fixed (#32):** `pub fn offset_for_line_number(&self, line_number: usize) -> Option<usize>` (returns `None` for `0` or out-of-bounds); updated caller in `fea-rs/src/util/highlighting.rs:61`.

#### Medium Severity (11 groups)

- [ ] **`fea-rs/src/compile/output.rs:486`** — `Unwrap/Expect`
  - Code: `Maxp::new(glyph_map.len().try_into().unwrap())`.
  - Why: Panics if glyph count > `u16::MAX`. Fix: Return compile error.
- [ ] **`fea-rs/src/compile/features.rs:614,616`** — `Unwrap/Expect`
  - Code: `num_named_parameters.try_into().unwrap()`, `Uint24::checked_new(*c as _).unwrap()`.
  - Why: Panics on out-of-range counts/values. Fix: Validate bounds / return error.
- [ ] **`fea-rs/src/compile/lookups.rs:1404,1090,1097`** — `Unwrap/Expect`
  - Code: `next_feature.try_into().expect("ran out of u16s")`, `to_gpos_id_or_die` / `to_gsub_id_or_die` `try_into().unwrap()`.
  - Why: Panics on feature/lookup count overflow. Fix: Return lookup/feature overflow error.
- [ ] **`fea-rs/src/compile/feature_writer.rs:249,671-674,695`** — `Unwrap/Expect`
  - Code: `filter_set` `.expect("too many filter sets?")`, `inserts[0..4].unwrap()`, `self.ext_pos_lookups.remove(&id).unwrap()`.
  - Why: Panics on filter set overflow or missing keys. Fix: Return `Result` / guard missing keys.
- [ ] **`fea-rs/src/compile/lookups/contextual.rs:107,148,170,173,203,205,229,231,254,257,360-444,517,532,658-749,881`** — `Unwrap/Expect`, `Explicit panic`, `Arithmetic/Other`
  - Code: 34 unwraps, 5 explicit panics (`panic!("this shouldn't happen")`, `unreachable!`), `split_off(len / 2)` (lines `:610,644`, guarded by `len <= 1`), `i.try_into().unwrap()` (`:532`).
  - Why: Panics if subtables/lookup indices overflow or misalign. Fix: Validate/propagate errors.
- [ ] **`fea-rs/src/compile/lookups.rs:275,289,349,363,417,469,559,595,644,809,1082,1088,1095,1146-1163,1192-1383`** — `Explicit panic`, `Unwrap/Expect`
  - Code: 33 explicit panics (mostly `panic!("lookup mismatch")`, `unimplemented!("other gpos type?")`, `panic!("unexpected nested ... extension lookup")`) and 16 unwraps (`last_mut().unwrap()`).
  - Why: Reachable mismatches/unimplemented arms abort compilation. Fix: Convert to errors.
- [ ] **`fea-rs/src/compile/compile_ctx.rs:231-2273`** — `Explicit panic`, `Unwrap/Expect`, `Indexing/Slicing`
  - Code: 19 explicit panics (`panic!("write more code I guess")` at `:1338`, `panic!("negative contourpoint...")` at `:2064`, `panic!("bug in parser...")` at `:1767,1786`, `panic!("unexptected kind in class literal")` at `:2155`) and 76 unwraps (`.get().unwrap()` on `glyph_map`, `reverse_glyph_map`, `mark_classes`, `lookups`, `var_info.axis`, `active_feature`, `statements().last().unwrap()` at `:1876`).
  - Why: Depend on validation always catching errors before compilation runs. Fix: Propagate diagnostics/errors.
- [ ] **`fea-rs/src/compile/variations.rs:132,147,238`** — `Unwrap/Expect`
  - Code: `CoordConverter::new(...).unwrap()`, `Tag::new_checked(...).unwrap()`, `self.axes.len().try_into().unwrap()`.
  - Why: Panics on invalid axes or axis count overflow. Fix: Return error on invalid axes/count.
- [ ] **`fea-rs/src/compile/glyph_range.rs:15-16,38-39,51-52,62-63,69,88,95,113`** — `Unwrap/Expect`, `Indexing/Slicing`, `Explicit panic`
  - Code: `parse::<u16>().unwrap()`, byte/UTF-8 slicing on `diff_range`.
  - Why: Relies on ASCII glyph names & equal length. Fix: Validate ASCII/length and propagate parse errors.
- [ ] **`fea-rs/src/compile/glyphsapp_syntax_ext.rs:92-93,108,128` & `predicate.rs:86,94,103,159`** — `Unwrap/Expect`, `Explicit panic`
  - Code: Expression stack `pop().unwrap()` / `last_mut().unwrap()` and `assert!(val_stack.is_empty())`.
  - Why: Assume valid syntax; malformed expressions panic if validation is skipped. Fix: Return `Result`.
- [ ] **`fea-rs/src/compile/merge/{carets,lookups,marks,metric,pair}.rs` & `merge.rs`** — `Unwrap/Expect`, `Explicit panic`, `Indexing/Slicing`
  - Code: `per_master[0]`/`subs[i]`/`carets[i]` indexing and `.expect(...)`.
  - Why: Assume multi-master callers uphold alignment/default-presence invariants. Fix: Use `.get()` and return errors on mismatch.

#### Low Severity (8 groups)

- `fea-rs/src/token_tree/typed.rs` — 115 unwraps, 7 explicit panics, 1 slicing at `:1636`: typed AST accessors assuming parser produced well-formed nodes (only called after validation or guarded by `cast`).
- `fea-rs/src/parse/grammar/{feature,glyph,gpos,gsub,metrics,mod,table,variations}.rs` — 55 `assert!` / `panic!`, 16 unwraps/expects: recursive-descent precondition checks (`assert!(parser.eat(...))`) guarded by parser lookahead; byte slicing in `metrics.rs:244,254,271` guarded by token kind.
- `fea-rs/src/parse/{context,parser,source,tree,lexer/lexeme,lexer/token_set}.rs` & `token_tree{,/cursor,/edit,/rewrite,/stack}.rs` — internal token tree/buffer invariants (`buf[0..LOOKAHEAD_MAX]`, `split_off` in `token_tree.rs:439`, `FileId` atomic counter `NonZeroU32::new(...).unwrap()` at `source.rs:175,180`).
- `fea-rs/src/common/glyph_map.rs:92,103` — `unreachable!()` on internal enum match.
- `fea-rs/src/diagnostic.rs:73-74,151,187` — `usize -> u32` `try_into().unwrap()` on source spans (files > 4 GiB), `split_off(split_at)`, `write!().unwrap()` to `String`.
- `fea-rs/src/util/{highlighting,paths,pretty_diff}.rs` — `write!().unwrap()` to `fmt::Write`, path component asserts, diff invariant panic.
- `fea-rs/src/util/ttx.rs` — 9 explicit panics, 30 unwraps, 3 f64 divisions at `:547,550,955`: test harness utility (calls `ttx`, reads/writes test dirs).
- `fea-rs/src/bin/{compile,highlight,parse_test,ttx_test}.rs` — 11 unwraps: CLI-only binaries.

---

### 2. `fontdrasil` (lib)

Uses `parking_lot::RwLock` (no lock-poison panics). `debug_assert*`: **0**.

#### High Severity (1 group — 1/1 FIXED)

- [x] **`fontdrasil/src/piecewise_linear_map.rs:121`** (`lerp`, called from `map` L112) — `Explicit panic`
  - Code: `assert!((0_f64..=1_f64).contains(&t))` where `t = (value - from_lhs) / (from_rhs - from_lhs)`.
  - Why: Extreme finite floats can overflow `from_rhs - from_lhs` to `inf` or rounding/NaN can push `t` outside `[0, 1]`.
  - Fix: Check finiteness / guard NaN and clamp `t`, or return `Result`.
  - **Fixed (#31):** `PiecewiseLinearMap::new` now rejects non-finite `from`/`to` values with `Err(Error::NonFiniteMapValue(v))`; `map()` rescales by `0.5` when `!(from_rhs - from_lhs).is_finite()`; `lerp` replaced `assert!` with `debug_assert!`.

#### Medium Severity (8 groups)

- [ ] **`fontdrasil/src/orchestration.rs:59`** (`AccessBuilder::add_access`) — `Explicit panic`
  - Code: `panic!` when combining onto `Access::Unknown`. Fix: return `Result` or disallow `Unknown` in builder.
- [ ] **`fontdrasil/src/orchestration.rs:271,278`** (`assert_access_many`/`assert_access_one`) — `Explicit panic`
  - Code: `panic!("Illegal {desc} ...")` on ACL violation. Fix: return `Result` (if recoverable).
- [ ] **`fontdrasil/src/variations.rs:497`** (`compute_deltas` single-value wrapper) — `Explicit panic`
  - Code: `panic!("{} values?!", values.len())` when `len != 1`. Fix: return `Err(DeltaError::...)`.
- [ ] **`fontdrasil/src/variations.rs:1081`** (`delta_weights`) — `Explicit panic`
  - Code: `assert_eq!(locations.len(), influencers.len(), ...)`. Fix: return `Result` or `zip`.
- [ ] **`fontdrasil/src/variations.rs:975,978`** (`regions_for`) — `Unwrap/Expect`
  - Code: `axis_ranges.get(tag).unwrap()`, `location.get(*tag).unwrap()`. Fix: return `Result`.
- [ ] **`fontdrasil/src/variations.rs:341`** (`VariationModel::deltas`) — `Indexing/Slicing`
  - Code: `self.delta_weights[model_idx]`. Fix: `.get(model_idx)`.
- [ ] **`fontdrasil/src/variations.rs:1022,1039,1041`** (`master_influence`) — `Indexing/Slicing`
  - Code: `prev_region.axis_tents[axis_name]` / `[tag]`, `region.axis_tents[tag]`. Fix: `.get()`.
- [ ] **`fontdrasil/src/types.rs:286`** (`WidthClass::try_from(u16)`) — `Arithmetic/Other`
  - Code: `(value - 1) as usize`.
  - Why: Underflows when `value == 0` (panics in debug; wraps to `usize::MAX` → `Err` in release). Fix: `value.checked_sub(1).and_then(...)`.

#### Low Severity (combined with `fontir`: 31 groups total)

- `#[doc(hidden)]` test helpers: `fontdrasil/src/coords.rs:346`, `fontdrasil/src/types.rs:185,193,209`.
- Guarded unwraps/asserts: `fontdrasil/src/agl.rs:80`, `fontdrasil/src/coords.rs:202,204,251,263,265`, `fontdrasil/src/paths.rs:151`, `fontdrasil/src/types.rs:331`, `fontdrasil/src/variations.rs:320`.
- Guarded/fixed-size indexing: `fontdrasil/src/coords.rs:366,396`, `fontdrasil/src/paths.rs:79,153`, `fontdrasil/src/piecewise_linear_map.rs:86,96,101-102,107-111`, `fontdrasil/src/types.rs:316`, `fontdrasil/src/util.rs:52,58`, `fontdrasil/src/variations.rs:1099`.
- Non-panicking float division: `fontdrasil/src/open_corners.rs:97-98`, `fontdrasil/src/variations.rs:740,742,746,748,763`.

---

### 3. `fontir` (lib)

Uses `parking_lot::RwLock` (no lock-poison panics). `debug_assert*`: **3** (`fontir/src/glyph.rs:487,1094,1095`).

#### High Severity (2 groups — 2/2 FIXED)

- [x] **`fontir/src/classify.rs:68`** (`classify_glyphs`) — `Unwrap/Expect`
  - Code: `g.try_into().unwrap()` converting `GlyphId` (`u32`) → `GlyphId16` (`u16`).
  - Why: Panics if GSUB closure yields glyph ID > 65535.
  - Fix: `filter_map(|g| g.try_into().ok())` or return `Err`.
- [x] **`fontir/src/feature_variations.rs:65`** (`to_condition_set`) — `Unwrap/Expect`
  - Code: `axis_index.try_into().unwrap()` (`usize` → `u16`).
  - Why: Panics if font has > 65535 axes.
  - Fix: Return `Result`.
  - **Fixed (#30, #31):** `NBox::to_condition_set` now returns `Result<ConditionSet, Error>` (`Error::InvalidEntry` if `axis_index > u16::MAX`); updated caller in `fontbe/src/features/feature_variations.rs:79`.

#### Medium Severity (22 groups)

- [ ] **`fontir/src/ir.rs:1216`** (`FeatureSources::new`) — `Explicit panic`: `assert!(!sources.is_empty())`. Fix: return `Result` / non-empty wrapper.
- [ ] **`fontir/src/ir.rs:2079`** (`GlyphInstance::with_interpolated_values`) — `Explicit panic`: `assert!(values.is_empty(), ...)`. Fix: return `Result`.
- [ ] **`fontir/src/orchestration.rs:85,178`** (`ContextItem::get`, `ContextMap::get`) — `Explicit panic`: `.unwrap_or_else(|| panic!("{id:?} is not available"))`. Fix: use `try_get()` and return `Error`.
- [ ] **`fontir/src/ir/erase_open_corners.rs:147`** (`overwrite_el`) — `Explicit panic`: `panic!("el/seg mismatch")`. Fix: return `Result`/`bool`.
- [ ] **`fontir/src/ir/path_builder.rs:78`** (`begin_path`) — `Explicit panic`: `assert!(self.first_oncurve.is_none())`. Fix: return `Err(PathConversionError::...)`.
- [ ] **`fontir/src/ir/path_builder.rs:218`** (`close_path`) — `Explicit panic`: `_ => unreachable!()`. Fix: return `Err(PathConversionError::...)`.
- [ ] **`fontir/src/feature_variations.rs:57-58`** (`to_condition_set`) — `Unwrap/Expect`: `.expect(...)` / `.nth(axis_index).unwrap()`. Fix: return `Result`.
- [ ] **`fontir/src/glyph.rs:308`** (`flatten_non_export_components`) — `Unwrap/Expect`: `glyphs.get(&glyph_name).unwrap()`. Fix: `if let Some(...)`.
- [ ] **`fontir/src/glyph.rs:533,535`** (`flatten_non_export_components_for_glyph`) — `Unwrap/Expect`: `.expect(...)` / `.get(&loc).unwrap()`. Fix: return `Err(BadGlyph)`.
- [ ] **`fontir/src/glyph.rs:1419,1461`** (`flatten_glyphs`) — `Unwrap/Expect`: `original_glyphs.get(glyph_name).unwrap()`. Fix: `if let Some(...)`.
- [ ] **`fontir/src/ir.rs:651`** (`GlobalMetrics::deltas`) — `Unwrap/Expect`: `self.0.get(&metric).unwrap()`. Fix: return `Option`/typed fields.
- [ ] **`fontir/src/ir.rs:957`** (`NameBuilder::fallback_string`) — `Unwrap/Expect`: `.unwrap()`. Fix: return `Option<&str>` or `unwrap_or_default()`.
- [ ] **`fontir/src/ir.rs:1051,1053`** (`NameBuilder::build`) — `Unwrap/Expect`: `get(VERSION_STRING).unwrap()`, `get(POSTSCRIPT_NAME).unwrap()`. Fix: `if let` / `unwrap_or_default()`.
- [ ] **`fontir/src/ir.rs:1456`** (`Anchor::default_pos`) — `Unwrap/Expect`: `.unwrap()`. Fix: return `Option<Point>`.
- [ ] **`fontir/src/ir.rs:1714`** (`Glyph::default_instance`) — `Unwrap/Expect`: `self.sources.get(&self.default_location).unwrap()`. Fix: return `Option`/`Result`.
- [ ] **`fontir/src/ir.rs:2306`** (`ComponentTransform::with_interpolated_values`) — `Unwrap/Expect`: `values[..6].try_into().unwrap()` (plus slices L2307,2310-2311). Fix: `split_first_chunk` + `Result`.
- [ ] **`fontir/src/propagate_anchors.rs:197,375`** — `Unwrap/Expect`: `.expect(...)` for default-location component/base_glyph_counts entries. Fix: return `Option`/`Result`.
- [ ] **`fontir/src/ir/erase_open_corners.rs:127-128,133`** — `Unwrap/Expect`: `self.els[second_last].end_point().unwrap()`, `get_mut(0).unwrap()`, `get_mut(el_ix).unwrap()`. Fix: `checked_sub(2)` + `.get_mut()`.
- [ ] **`fontir/src/feature_variations.rs:317`** (`overlay_feature_variations`) — `Indexing/Slicing`: `conditional_subs[i].1.clone()`. Fix: `.get(i)`.
- [ ] **`fontir/src/glyph.rs:668,720`** — `Indexing/Slicing`: `glyph.sources()[loc].components` (safe from `keys()`, prefer `.iter()`).
- [ ] **`fontir/src/ir.rs:2056-2057,2068-2069,2072,2076`** (`with_interpolated_values`), **`2138-2155`** (`copy_ponts_to_el`), **`2429-2437`** (`with_field_values`) — `Indexing/Slicing`: unchecked slice indexing. Fix: `split_first()` / `split_at_checked()` / `&[f64; 9]`.
- [ ] **`fontir/src/ir/erase_open_corners.rs:122,221`** — `Arithmetic/Other`: `remove(line_seg_el_ix)` & `i % (self.els.len() - 1) + 1` (underflow/div-by-zero if `len <= 1`). Fix: guard `self.els.len() <= 1` and bounds check.

#### Low Severity (combined with `fontdrasil`: 31 groups total)

- `#[doc(hidden)]` test helpers: `fontir/src/ir/static_metadata.rs:446`.
- Guarded unwraps/asserts: `fontir/src/glyph.rs:551,890`, `fontir/src/ir/path_builder.rs:140,225`.
- Guarded/fixed-size indexing: `fontir/src/feature_variations.rs:217,266`, `fontir/src/glyph.rs:91-96,727,1123`, `fontir/src/ir.rs:1225,1621,1639,2269,2471,2473,2475,2487`, `fontir/src/ir/path_builder.rs:132-133,156,158-159,224`, `fontir/src/propagate_anchors.rs:507`, `fontir/src/ir/static_metadata.rs:717-726`.
- Non-panicking float division: `fontir/src/ir.rs:2394-2409`.

---

### 4. `glyphs-reader` (runtime lib)

`debug_assert*`: **0**.

#### High Severity (15 groups — 15/15 FIXED)

- [x] **`glyphs-reader/src/plist.rs:725`** (`Tokenizer::fmt`) — `Indexing/Slicing`
  - Code: `&self.content[start..end]` with `end = (start + 16).min(len)`.
  - Why: Panics if a multi-byte UTF-8 char straddles `start + 16`. Fix: use `floor_char_boundary(end)`.
- [x] **`glyphs-reader/src/plist.rs:940,943`** (`FromPlist for Affine`) — `Indexing/Slicing`
  - Code: `&raw[1..raw.len() - 1]`; `coords[0]..coords[5]`.
  - Why: Panics if `raw.len() < 2` or non-ASCII boundary, or fewer than 6 values. Fix: validate delimiters/UTF-8 and `coords.len() == 6`, return `Err`.
- [x] **`glyphs-reader/src/plist.rs:941`** (`FromPlist for Affine`) — `Unwrap/Expect`
  - Code: `raw.split(", ").map(|c| c.parse().unwrap())`.
  - Why: Panics on non-float input. Fix: `.collect::<Result<Vec<f64>, _>>().map_err(...)`.
- [x] **`glyphs-reader/src/font.rs:1921`** (`RawLayer::v2_to_v3_attributes`) — `Indexing/Slicing`
  - Code: `&self.name[start..=end]`.
  - Why: Panics if `}` precedes `{` in a v2 layer name. Fix: guard `start < end` (or `self.name.get(start..=end)`).
- [x] **`glyphs-reader/src/font.rs:2374-2382`** (`parse_node_from_string`) — `Unwrap/Expect`
  - Code: 5 `.unwrap()`s on `spl.next()` / `.parse()` for v2 node strings.
  - Why: Panics on malformed v2 node strings. Fix: return `Result<Node, Error>`.
- [x] **`glyphs-reader/src/font.rs:3084`** (`parse_codepoint_str`) — `Unwrap/Expect`
  - Code: `u32::from_str_radix(cp, radix).unwrap()`.
  - Why: Panics on malformed unicode strings. Fix: return `Result` or filter/warn on invalid entries.
- [x] **`glyphs-reader/src/font.rs:3552`** (`TryFrom<RawShape>`) — `Explicit panic`
  - Code: `assert!(!glyph_name.is_empty(), "A pointless component")`.
  - Why: Triggered by `ref = ""`. Fix: return `Err(Error::StructuralError(...))`.
- [x] **`glyphs-reader/src/font.rs:3672`** (`RawLayer::build`) — `Unwrap/Expect`
  - Code: `Point::parse_plist(&raw).unwrap()` on v2 anchor `position`. Fix: propagate with `?`.
- [x] **`glyphs-reader/src/font.rs:3685`** (`RawLayer::build`) — `Explicit panic`
  - Code: `assert!(attributes.axis_rules.is_empty())`.
  - Why: Triggered by v2 file having both bracket layer name and `axisRules`. Fix: return `Err` or warn.
- [x] **`glyphs-reader/src/font.rs:4174,4190`** — `Unwrap/Expect`
  - Code: `f64::from_str(v).unwrap()` on `weight_class` and `u16::from_str(v).unwrap()` on `width_class` strings.
  - Why: Panics on malformed strings. Fix: use `.parse().ok()` (as already done at lines 4202-4205).
- [x] **`glyphs-reader/src/font.rs:4573`** (`Font::default_palette`) — `Indexing/Slicing`
  - Code: `p[0].as_slice()`.
  - Why: Panics if `Color Palettes = ()`. Fix: `p.first().map(Vec::as_slice)`.
- [x] **`glyphs-reader/src/font.rs:4622`** (`Font::align_bracket_layers`) — `Unwrap/Expect`
  - Code: `self.glyphs.get(&comp.name).unwrap()`.
  - Why: Panics on dangling component ref. Fix: `let Some(comp_glyph) = ... else { continue; };`.
  - **Fixed (#33):** `pub fn align_bracket_layers(&mut self) -> Result<(), Error>` returns `Err(Error::StructuralError(...))` on dangling component ref; updated caller in `glyphs2fontir/src/toir.rs:599`.
- [x] **`glyphs-reader/src/font.rs:4841`** (`Font::default_master`) — `Indexing/Slicing`
  - Code: `&self.masters[self.default_master_idx]`.
  - Why: Panics if `masters` is empty or index OOB. Fix: validate non-empty masters in `Font::try_from`.
  - **Fixed (#33):** `Font::default_master(&self) -> Option<&FontMaster>` returns `self.masters.get(self.default_master_idx)`; updated callers across `glyphs-reader` and `glyphs2fontir` (converting `None` to `Error::BadSource` in IR conversion).
- [x] **`glyphs-reader/src/smart_components.rs:247`** (`axes_for_glyph`) — `Unwrap/Expect`
  - Code: `Tag::from_str(&format!("ax{i:02}")).expect("only 99 axes supported!")`.
  - Why: Panics on >99 smart axes. Fix: return `Err`.
- [x] **`glyphs-reader/src/smart_components.rs:351,352,360`** (`normalize_value_with_extrapolation`) — `Explicit panic`
  - Code: Asserts `lower <= default <= upper` and branch invariant.
  - Why: Reachable if `bottomValue > topValue` or `val` is `NaN`. Fix: validate axis range and handle `NaN` via `Result`.

#### Medium Severity (5 groups)

- [ ] **`glyphs-reader/src/font.rs:37`** (`log_once_warn!`) — `Unwrap/Expect`
  - Code: `LOGGED_WARNINGS.lock().unwrap()`.
  - Why: Panics if mutex is poisoned. Fix: `unwrap_or_else(|e| e.into_inner())`.
- [ ] **`glyphs-reader/src/font.rs:3222`** (`user_to_design_from_axis_location`) — `Indexing/Slicing`
  - Code: `master.axes_values[idx]`.
  - Why: Assumes `axes_values.len() >= from.axes.len()`. Fix: use `.get(idx)`.
- [ ] **`glyphs-reader/src/glyphdata_bundled.rs:91,180,183,186,189`** (`offset`, `get`) — `Explicit panic`
  - Code: `get(i)` checks `i >= NAMES.len()` (raw byte len) instead of `NAME_OFFSETS.len()` / `CATEGORIES.len()`.
  - Why: Invalid indices panic instead of returning `None`. Fix: check `i >= CATEGORIES.len()` (and matching array lengths).
- [ ] **`glyphs-reader/src/smart_components.rs:192`** (`instantiate_for_layer`) — `Unwrap/Expect`
  - Code: `model.deltas_with_rounding(...).unwrap()` (unlike `interpolate_anchors` which maps to `Err`).
  - Fix: `.map_err(|_| BadSmartComponent::IncoherentLayers)?`.
- [ ] **`glyphs-reader/src/smart_components.rs:267`** (`shapes_with_new_points`) — `Indexing/Slicing`
  - Code: `points = &points[path.nodes.len()..]`.
  - Why: Assumes exact point count. Fix: `.get(path.nodes.len()..)`.

#### Low Severity (static invariants / guarded)

- **Explicit panic:** `font.rs:666,2641,2749`; `glyphdata.rs:711,1014`; `glyphslib_enums.rs:19,59,154` (generated bundled enum decoders); `plist.rs:416,559`; `smart_components.rs:70`.
- **Unwrap/Expect:** `font.rs:483,2639,3177,4614,4659,4672,4969,4970,4983,5018`; `glyphdata.rs:769`; `glyphdata_bundled.rs:170`; `plist.rs:123,298,507`; `smart_components.rs:166`.
- **Indexing/Slicing:** `corner_components.rs` (e.g. `206,211,381-423,458-461,559,652,697,703` — length/mod guarded); `glyphdata.rs:809,915`; `glyphdata_bundled.rs:15,39,63,98,104`; `glyphslib_enums.rs:12,30,70`; `plist.rs:131,432,433,474,927`; `font.rs:1591,2719,2751,2776,2786,3125,3293-3331,3569-3595,3766-3780,3909,4091,4132,4139,4892`.
- **Arithmetic/Other:** `font.rs:5045` (`swap_remove`), `3298,3338` (float div, `d0 == d1` guarded); `corner_components.rs:178,205` (`%`), `835,837,849,865,870` (float div); `smart_components.rs:358,361` (float div).

---

### 5. `ascii_plist_derive` (`glyphs-reader/ascii_plist_derive`, proc-macro)

Compile-time proc-macro panics only (**not** runtime). `debug_assert*`: **0**.

#### Low Severity (2 groups, compile-time)

- **`glyphs-reader/ascii_plist_derive/src/attrs.rs:36,39,49,52`** — `Explicit panic` (compile-time)
  - Code: `panic!("Expected key = \"value\"")` in `FieldAttrs::from_attrs`.
  - Fix: return `Err(syn::Error::new(value.span(), ...))`.
- **`glyphs-reader/ascii_plist_derive/src/lib.rs:79`** — `Unwrap/Expect` (compile-time)
  - Code: `f.ident.as_ref().unwrap()` in `add_fieldcases` (guarded by `Fields::Named`).
  - Fix: `let Some(name) = f.ident.as_ref() else { continue; };`.

---

### 6. `glyphs2fontir` (runtime lib)

`debug_assert*`: **2** (`glyphs2fontir/src/toir.rs:535,580`).

#### High Severity (1 group — 1/1 FIXED)

- [x] **`glyphs2fontir/src/toir.rs:1218,1219`** (gradient paint conversion) — `Indexing/Slicing`
  - Code: `gradient.start[0]`, `gradient.start[1]` and `gradient.end[0]`, `gradient.end[1]` index `Vec<OrderedFloat<f64>>` directly from untrusted `.glyphs` input.
  - Fix: check `.len() == 2` and return `Err`.

#### Medium Severity (7 groups)

- [ ] **`glyphs2fontir/src/source.rs:2367`** (`ColorGlyphsWork::get_glyph`) — `Explicit panic`
  - Code: `unwrap_or_else(|| panic!("No glyph for name {glyph_name}"))`. Fix: return `Result<&Glyph, Error>`.
- [ ] **`glyphs2fontir/src/source.rs:1482,1484`** (`FeatureWork::exec`) — `Unwrap/Expect`
  - Code: `path.canonicalize().expect(...)` and `.parent().expect(...)`.
  - Why: Can fail on missing/unresolvable path or root. Fix: propagate via `map_err`.
- [ ] **`glyphs2fontir/src/source.rs:694,695,702,1278,1331,2145,2153`** — `Unwrap/Expect`
  - Code: `locations.get(&m.axes_values).unwrap()` / `to_user(&axes).unwrap()` / `to_normalized(&axes).unwrap()`. Fix: return `Err` with context.
- [ ] **`glyphs2fontir/src/toir.rs:524,618,626,639`** (`FontInfo::new` etc.) — `Unwrap/Expect`
  - Code: `to_normalized(&axes).unwrap()` / `locations.get(...).unwrap()`. Fix: propagate as `Error`.
- [ ] **`glyphs2fontir/src/toir.rs:844`** — `Unwrap/Expect`
  - Code: `layer.attributes.color_palette.unwrap()` (relies on prior partitioning invariant). Fix: `let Some(palette_idx) = ... else { continue; };`.
- [ ] **`glyphs2fontir/src/toir.rs:286,412,413`** — `Indexing/Slicing`
  - Code: `font.masters[0]` / `m.axes_values[idx]`. Fix: validate non-empty masters and matching `axes_values` len in `FontInfo::new`.
- [ ] **`glyphs2fontir/src/toir.rs:1036`** — `Indexing/Slicing`
  - Code: `old_layer.shapes[run.start..run.end]`. Fix: `.get(run.start..run.end)` with error.

#### Low Severity (guarded / invariants)

- **Explicit panic:** `source.rs:1196` (bracket layer invariant). (`debug_assert!` at `toir.rs:535,580`).
- **Unwrap/Expect:** `source.rs:148,818,1083,1130,1977,2068`; `toir.rs:105,195,196,209,216,229,231`; `stat.rs:404` (static `LazyLock<Regex>`).
- **Indexing/Slicing:** `source.rs:630,1587,2144`; `stat.rs:328,362`; `toir.rs:112,120,197,230,376,451,589`.
- **Arithmetic/Other:** `source.rs:962` (`clamp(1, 1000)` on constant bounds).

---

### 7. `ufo2fontir` (lib)

`debug_assert*`: **0**. (Div/mod: float ops and `% 3` only — safe. Indexing: `ufos[&...]`, `designspace.sources[0]`, `pair[0..=1]` are guarded by prior population/length checks.)

#### High Severity (3 groups, 6 sites — 3/3 FIXED)

- [x] **`ufo2fontir/src/source.rs:1218,1221-1223`** (`names`) — `Unwrap/Expect`
  - Code: `nr.name_id/platform_id/encoding_id/language_id.try_into().unwrap()`.
  - Why: Panics on negative or `> u16::MAX` values in UFO `fontinfo.plist` `openTypeNameRecords`.
  - Fix: make `names()` return `Result<_, Error>` (or validate/warn+skip out-of-range records).
- [x] **`ufo2fontir/src/toir.rs:269,271`** (`to_ir_axis`) — `Unwrap/Expect`
  - Code: `axis.minimum.unwrap()`, `axis.maximum.unwrap()`.
  - Why: Panics on a designspace `<axis>` missing `minimum` or `maximum`.
  - Fix: return an `Error` variant when missing.
- [x] **`ufo2fontir/src/toir.rs:341`** (`to_ir_glyph`) — `Unwrap/Expect`
  - Code: `anchor.name.as_ref().unwrap()`.
  - Why: Panics on a UFO `.glif` `<anchor>` without a `name` attribute.
  - Fix: return `Err` or skip unnamed anchors with a warning.

#### Medium Severity (2 groups, 2 sites)

- [ ] **`ufo2fontir/src/source.rs:241`** (`load_designspace`) — `Unwrap/Expect`
  - Code: `designspace_or_ufo.file_name().and_then(OsStr::to_str).unwrap()`.
  - Why: Panics on non-UTF-8 `.ufo`/`.ufoz` filename. Fix: return `BadSourceKind` error.
- [ ] **`ufo2fontir/src/toir.rs:251`** (`master_locations`, `pub fn`) — `Unwrap/Expect`
  - Code: `s.name.clone().unwrap()`.
  - Why: Panics if caller passes a `designspace::Source` with `name: None` (internal caller fills unnamed sources first). Fix: `ok_or(...)` error.

#### Low Severity (6 groups, 16 sites)

- `ufo2fontir/src/color.rs:102,305,473` — guarded `as_array().unwrap()` after `.filter(...)`, `paints.pop().unwrap()` in `len() == 1` arm, `unreachable!()`.
- `ufo2fontir/src/instance.rs:894,899` — `user(...).unwrap()` guarded by `has_axis(...)` (`.clamp(-90.0, 90.0)` / `.clamp(1.0, 1000.0)` use finite constant bounds so cannot panic).
- `ufo2fontir/src/source.rs:337,372` — `ufo.reader.layer(...).unwrap()` (layers gathered from `sources.iter().chain(base)`).
- `ufo2fontir/src/source.rs:680-681` — `default_master`: `Tag::from_str().unwrap()`, `axes.get().unwrap()` (just validated by `to_ir_axes`).
- `ufo2fontir/src/source.rs:1312,1316,1803,2125,2170,2172,2226` — `source.name`/`inst.name` unwraps and `master_locations.get(...).unwrap()` / `.find(...).unwrap()` (internal invariants).
- `ufo2fontir/src/source.rs:2285` — `dl.to_normalized(&static_metadata.all_source_axes).unwrap()` in `GlyphIrWork::exec`. Fix: propagate with `?`.

---

### 8. `fontra2fontir` (lib)

`debug_assert*`: **0**.

#### High Severity (2 groups, 2 sites — 2/2 FIXED)

- [x] **`fontra2fontir/src/toir.rs:89`** (`local_axis_tag`) — `Unwrap/Expect`
  - Code: `tag.as_bytes().try_into().expect("index fits in three digits")`.
  - Why: Panics if a glyph in Fontra JSON has `>= 1000` glyph-local axes.
  - Fix: return `Result<Tag, Error>` or reject `> 999` axes.
- [x] **`fontra2fontir/src/toir.rs:1034`** (`normalize_glyph_axis_value`) — `Arithmetic/Other`
  - Code: `value.clamp(min.to_f64(), max.to_f64())`.
  - Why: Panics if a glyph axis has `min_value > max_value` or `NaN` in Fontra JSON.
  - Fix: validate axis bounds on parse or guard before clamping.

#### Medium Severity (2 groups, 5 sites)

- [ ] **`fontra2fontir/src/kernutils.rs:115`** (`merge_kerning`) — `Explicit panic`
  - Code: `assert_eq!(kerning_a.source_identifiers, kerning_b.source_identifiers)`. Fix: return `Err` if mismatched.
- [ ] **`fontra2fontir/src/kernutils.rs:141,145,179,196`** (`classify_glyphs_by_direction`) — `Unwrap/Expect` & `Indexing/Slicing`
  - Code: `.expect(...)` on `FeaGlyphMap`, `gid`, `classify(None)`, and `glyph_order[gid.to_u32() as usize]`. Fix: return `Result` or use `.get(...)`.

#### Low Severity (3 groups, 6 sites)

- `fontra2fontir/src/toir.rs:99` (`normalize_axis_value`) — `.clamp(min, max)` on global `Axis` bounds (normally validated by `CoordConverter`).
- `fontra2fontir/src/toir.rs:902,1266` — `.expect("instances is not empty")`, `rposition(...).unwrap()` after `position(...)` matched.
- `fontra2fontir/src/fontra.rs:390,444,477` — `row[0]` safe because `line.split(';')` yields >= 1 item; `coordinates[i*2+1]` bounded by `point_count` (`fontra.rs:830`).

---

### 9. `fontc` (lib + bin)

Lib = `lib.rs`, `args.rs`, `error.rs`, `work.rs`, `workload.rs`, `norayon.rs`; bin = `main.rs`, `version.rs`. `debug_assert*`: **0**.

#### High Severity

None.

#### Medium Severity (3 groups, 20 sites — lib)

- [ ] **`fontc/src/workload.rs:628,662,736`** — `Unwrap/Expect` & `Mutex`
  - Code: `run_queue.lock().unwrap()`, `ThreadPoolBuilder::new().build().expect("couldn't build threadpool")`.
  - Fix: handle poison/build failure by returning `Error`.
- [ ] **`fontc/src/workload.rs:292,295,401,415,446,465,563,571,631,664,750,761,781,787,815`** — `Explicit panic` / `Unwrap/Expect`
  - Code: 15 internal scheduler-invariant `panic!`/`expect`/`unwrap` calls (pending/success/count bookkeeping, `recv.recv()`/`try_recv()` channel errors).
  - Fix: add an internal `Error` variant and propagate instead of aborting.
- [ ] **`fontc/src/work.rs:203,211`** (`AnyContext::unwrap_be` / `unwrap_fe`) — `Explicit panic`
  - Code: `panic!("Not a BE/FE context")`. Fix: return `Option` or `Result`.

#### Low Severity (2 groups, 2 sites)

- `fontc/src/args.rs:208` (lib/CLI `Args::source`) — `.unwrap_or_else(|| self.input_source.as_ref().unwrap())`: enforced by `clap` in CLI, could panic if `Args` constructed directly in library usage. Fix: return `Err`.
- `fontc/src/version.rs:77` (bin `bump_patch`) — `&parts[..parts.len() - 1]`: safe since `split('.').collect()` is non-empty.

---

### 10. `otl-normalizer` (lib + bin)

Exports a lib alongside `main.rs`. `debug_assert*`: **0**.

#### High Severity (7 groups, 39+ sites — 7/7 FIXED — malformed binary font tables)

- [x] **`otl-normalizer/src/common.rs:104`** — `Unwrap/Expect`
  - Code: `ivs.unwrap()` when a `VariationIndex` device table exists without an `ItemVariationStore`. Fix: return `ReadError`.
- [x] **`otl-normalizer/src/common.rs:177,181,185,196,197`** (`get_lang_systems`) — `Unwrap/Expect`
  - Code: `.unwrap()` on `script()`, `default_lang_sys()`, `lang_sys()`, `feature_records().get(...)`, `feature()`. Fix: return `Result<Vec<Feature>, ReadError>`.
- [x] **`otl-normalizer/src/gdef.rs:17,41,50`** — `Unwrap/Expect`
  - Code: `.unwrap()` on `lig_caret_list()` and `item_var_store()`/`DeltaComputer::new`. Fix: propagate with `?`.
- [x] **`otl-normalizer/src/glyph_names.rs:106`** (`reverse_cmap`) — `Unwrap/Expect`
  - Code: `rec.subtable(offset_data).unwrap()`. Fix: propagate with `?`.
- [x] **`otl-normalizer/src/glyf.rs:206,309`** — `Indexing/Slicing` & `Unwrap/Expect`
  - Code: `&self.points[start..*end + 1]` panics if `end_pts_of_contours` is non-monotonic; `normalize_contour` `.fold(...).unwrap()` panics on empty contour.
  - Fix: validate monotonicity and handle empty slices.
- [x] **`otl-normalizer/src/glyf/iup.rs:15-17,27,34`** — `Arithmetic/Other` & `Indexing/Slicing`
  - Code: `n - 4` underflows if `coords.len() < 4`; `&deltas[start..end]` / `&coords[start..end]` panic on bad `ends`.
  - Fix: validate `coords.len() >= 4` and monotonic in-bounds `ends` (or return `Result`).
- [x] **GPOS table parsing** — `Unwrap/Expect`
  - Locations:
    - `otl-normalizer/src/gpos.rs:54,58,60,61,63,116,419,425,429,441,455,469,483`
    - `otl-normalizer/src/gpos/pairpos.rs:84,87,89,95,96,124-126,135,137,152,153`
    - `otl-normalizer/src/gpos/cursive.rs:47`
    - `otl-normalizer/src/gpos/marks.rs:280`
  - Fix: propagate `ReadError` with `?` and return `Err` for out-of-bounds `get(...)`.

#### Medium Severity (3 groups, 3 sites)

- [ ] **`otl-normalizer/src/common.rs:346`** (`Lookup::new`) — `Unwrap/Expect`: `lookup_id.try_into().unwrap()` (`usize` → `u16`). Fix: accept `u16` or return `Result`.
- [ ] **`otl-normalizer/src/glyph_names.rs:71`** (`NameMap::get`) — `Unwrap/Expect`: `self.0.get(&gid).unwrap()` (documented panic if gid absent). Fix: return `Option` or fallback name.
- [ ] **`otl-normalizer/src/gpos.rs:241`** (`ResolvedValue::add_in_place`) — `Explicit panic`: `assert_eq!(d1.len(), d2.len())`. Fix: return `Err` on mismatched master counts.

#### Low Severity (3 groups, 6 sites)

- `otl-normalizer/src/common.rs:252` — `unreachable!()` after `self.make_set()`.
- `otl-normalizer/src/glyf.rs:134,136,138,399` — `write!` to `String` `.unwrap()`.
- `otl-normalizer/src/main.rs:67` — CLI-only: `write_target.flush().unwrap()`.

---

### 11. `fontc_crater` (bin / CI tooling only)

All `fontc_crater` findings are CLI/CI-only and classified **Low**. `debug_assert*`: **0**.

#### Low Severity (7 groups, ~40 sites)

- `fontc_crater/src/ci/html.rs:156,698,735,836,843,1429` — `panic!` on empty data/unexpected state, `.unwrap()` on `total`/`ratio()`/`success.get()`/`file_name()`, `serde_json::to_string().expect()`.
- `fontc_crater/src/ci/progress.rs:65,93` — `serde_json::to_string().expect()`, `self.done.lock().unwrap()`.
- `fontc_crater/src/ci/results_cache.rs:126,150,193,209,212` — filesystem `unwrap`/`expect`.
- `fontc_crater/src/ci.rs:119,157,160-161,296-297,364,369,373,584-585,598,600,607,609-610,622` — process/fs/utf8/path `unwrap`/`expect`/`panic!`/`assert!`; note L622 `&token[token.len() - 10..]` underflows if `GITHUB_TOKEN` < 10 bytes or splits UTF-8.
- `fontc_crater/src/main.rs:69,109,113,123,125,135,137,144,149-150,153,161,163` — threadpool/subprocess (`git`/`pip`/`shasum`) `unwrap`/`expect`/`assert!`.
- `fontc_crater/src/target.rs:120,187,199,202,224` — `parent().unwrap()`, `strip_prefix().expect()`, `write!` to `String` `.unwrap()`.
- `fontc_crater/src/ttx_diff_runner.rs:97,255` — `tempfile::tempdir().expect()`, `unreachable!()`.

---

### 12. `fontbe` (lib + bin)

No `Mutex`/`RwLock` lock unwraps or `RefCell::borrow_mut` found in `fontbe/src/`. `debug_assert*`: **2** (`fontbe/src/varc.rs`: 1, `fontbe/src/features/kern.rs`: 1).

#### High Severity (10 groups — 10/10 FIXED)

- [x] **`fontbe/src/cpal.rs:59`** — `Indexing/Slicing`
  - Code: `colors.palettes[0].len()`.
  - Why: Panics if `colors.palettes` is empty. Fix: guard empty palettes or use `.first()`.
- [x] **`fontbe/src/os2.rs:320`** — `Indexing/Slicing`
  - Code: `unicode_range[idx as usize]`.
  - Why: Panics if `assigned_bits` from font metadata contains bit `>= 128` (`idx >= 4`); note L319 `assert!(bit <= 32)` is off-by-one (should be `< 32`).
  - Fix: validate `bit < 128` / return `Error::OutOfBounds`.
- [x] **`fontbe/src/os2.rs:473`** — `Indexing/Slicing`
  - Code: `codepage_range[idx as usize]`.
  - Why: Panics if `assigned_bits` from font metadata contains bit `>= 64` (`idx >= 2`); note L472 `assert!(bit <= 32)` is off-by-one (should be `< 32`).
  - Fix: validate `bit < 64` / return `Error::OutOfBounds`.
- [x] **`fontbe/src/cmap.rs:134`** — `Unwrap/Expect`
  - Code: `char::from_u32(*codepoint).expect(...)`.
  - Why: Panics on invalid Unicode scalar value (surrogate or `> 0x10FFFF`). Fix: return `Error` or skip invalid codepoints.
- [x] **`fontbe/src/glyphs.rs:239`** — `Indexing/Slicing`
  - Code: `ir_glyph.sources()[&loc]`.
  - Why: Panics if `instances` has a location missing from `ir_glyph.sources()`. Fix: `.get(&loc)` and return `Result`.
- [x] **`fontbe/src/glyphs.rs:436`** — `Explicit panic`
  - Code: `assert!(!contour.is_empty())`.
  - Why: Panics if a simple glyph has an empty contour. Fix: skip empty contours or return `GlyphProblem`.
- [x] **`fontbe/src/glyphs.rs:531,547,559,565,568`** — `Explicit panic`
  - Code: `convert_to_quadratic` (`panic!` / `unreachable!`).
  - Why: Panics on non-`MoveTo` start, mismatched contour lengths/element types, `cubics_to_quadratic_splines` returning `None`, or spline count mismatch. Fix: return `Result<_, Error>`.
- [x] **`fontbe/src/metrics_and_limits.rs:269`** — `Explicit panic`
  - Code: `assert!(pending.len() < size_before, ...)`.
  - Why: Panics on cyclic composite glyph references if not rejected upstream. Fix: return cycle `Error`.
- [x] **`fontbe/src/varc.rs:424`** — `Indexing/Slicing`
  - Code: `&inst.components[idx]`.
  - Why: Panics if a non-default glyph instance has fewer components than default. Fix: validate component count or `.get(idx)` returning `Error`.
- [x] **`fontbe/src/features/marks.rs:573`** — `Indexing/Slicing`
  - Code: `component_anchors[*index - 1]`.
  - Why: Underflows/panics if ligature anchor `index == 0`. Fix: validate `index >= 1` / `checked_sub(1)` returning `Error`.

#### Medium Severity (23 groups)

- [ ] **`fontbe/src/avar.rs:67`** — `Unwrap/Expect`: `.reduce(...).unwrap()` — panics if `mappings` is empty. Fix: return `default_segment_map()` or `Result`.
- [ ] **`fontbe/src/avar.rs:159`** — `Unwrap/Expect`: `optimized.get(value).unwrap()` — panics if varstore map misses index from `add_deltas`. Fix: `ok_or_else`.
- [ ] **`fontbe/src/colr.rs:411,645,657`** — `Explicit panic`: `unreachable!("We prevalidated...")` / `unreachable!("We *just* checked...")` — panics if COLRv0 prevalidation drifts. Fix: return `Error`.
- [ ] **`fontbe/src/colr.rs:681`** — `Unwrap/Expect`: `glyph_order.glyph_id(glyph_name).unwrap()` — redundant lookup after `ok_or_else` at L669. Fix: reuse `gid`.
- [ ] **`fontbe/src/features.rs:232,233`** — `Explicit panic`: `assert!(values.len() == 1)` & `values[0]` — panics if variation model returns `!= 1` value per region. Fix: return `Error` / `.first()`.
- [ ] **`fontbe/src/features.rs:254`** — `Unwrap/Expect`: `region.get(&axis.tag).unwrap()` — panics if region omits an axis from `static_metadata.axes`. Fix: `ok_or_else`.
- [ ] **`fontbe/src/features.rs:350`** — `Unwrap/Expect`: `self.axes.len().try_into().unwrap()` — panics if axes `> u16::MAX`. Fix: return `Result`.
- [ ] **`fontbe/src/features.rs:494,578`** — `Explicit panic`: `.unwrap_or_else(|| panic!("no ... fea source ..."))` — panics if FEA source index missing. Fix: return `Error`.
- [ ] **`fontbe/src/fvar.rs:44,48`** — `Unwrap/Expect`: `reverse_names.get(name).unwrap()` & `.find(...).cloned().unwrap()` — panics if axis/instance name or non-reserved `NameId` missing. Fix: return `Result`.
- [ ] **`fontbe/src/glyphs.rs:219`** — `Unwrap/Expect`: `Ok(composite.unwrap())` — panics if `composite` is `None` with empty `errors`. Fix: `ok_or_else`.
- [ ] **`fontbe/src/glyphs.rs:762`** — `Explicit panic`: `panic!("Only offset anchor is supported")` — panics on point-anchored composite components. Fix: return `Error`.
- [ ] **`fontbe/src/glyphs.rs:800`** — `Unwrap/Expect`: `glyph_order.glyph_name(...).unwrap()` — panics on out-of-range component GID. Fix: `ok_or_else(Error::MissingGlyphId)`.
- [ ] **`fontbe/src/glyphs.rs:862`** — `Explicit panic`: `panic!("{glyph_name} is not a composite...")` — panics if `bbox_acquired` holds a non-composite glyph. Fix: return `Error` / `if let`.
- [ ] **`fontbe/src/glyphs.rs:927,931,932`** — `Unwrap/Expect`: `builder.add_glyph(...).unwrap()`, `dump_table(&loca/&glyf).unwrap()` — panics on serialization failure. Fix: propagate via `?`.
- [ ] **`fontbe/src/hvar.rs:52,79-80,103` & `fontbe/src/vvar.rs:58,85-86,109`** — `Mixed`: `axis_count.try_into().unwrap()`, `assert_eq!`/`assert!` implicit indices, `varidx_map.get(idx).unwrap()`. Fix: return `Error` / `ok_or_else`.
- [ ] **`fontbe/src/metric_variations.rs:111,120,135,162`** — `Unwrap/Expect`: `.expect(...)` cached metrics, `assert!(advances.keys().next().unwrap().is_default())`, `advances.values().next().unwrap()[0]`, `assert!(values.len() == 1)`. Fix: return `Error` / `.first()`.
- [ ] **`fontbe/src/metrics_and_limits.rs:240,246,248,257,265,404`** — `Unwrap/Expect`: `self.glyph_info.get(gid).unwrap()`, `.components.as_ref().unwrap()`, `.limits.unwrap()`, `glyph_order.len().try_into().unwrap()`. Fix: return `Error` / `ok_or_else`.
- [ ] **`fontbe/src/mvar.rs:50-51,62,65,89`** — `Unwrap/Expect`: `deltas.first().unwrap()`, `assert!(region.is_default())`, `assert!(values.len() == 1)`, `values[0]`, `index_map.get(temp_id).unwrap()`. Fix: return `Result` / `if let`.
- [ ] **`fontbe/src/orchestration.rs:288,324,422`** — `Unwrap/Expect`: `dump_table(&self.data).unwrap()`, `region.get(axis).unwrap()`, `Err(err) => panic!("{}", err.display())`. Fix: return `Result<_, Error>`.
- [ ] **`fontbe/src/stat.rs:144`** — `Unwrap/Expect`: `reusable_names.get(...).expect(...)` — panics if STAT axis name wasn't registered. Fix: `ok_or_else`.
- [ ] **`fontbe/src/features/feature_variations.rs:45,76,107,108,150`** — `Unwrap/Expect`: `.expect("checked already")`, `lookup_map.get().unwrap()`, `glyph_order.glyph_id().unwrap()`, `lookup_ids[*id]`. Fix: return `Result` / `.get()`.
- [ ] **`fontbe/src/features/kern.rs:320,512,787,790,806-807,855,862,978,1025,1127,1238-1239,1367,1372,1534,1602-1603`** — `Mixed`: `from_ir_side().unwrap()`, `glyph_id().unwrap()`, `resolved_scripts.get().unwrap()`, `scripts.first().unwrap()`, `assert!`, `remap[idx]`, `lookup_ids[*idx]`, `self.refined_classes[id]`, `signature[source_idx]`, `result.get_mut().unwrap()`. Fix: propagate `Result` / `.get()`.
- [ ] **`fontbe/src/features/marks.rs:164,182,200,242,529,701,838`** — `Explicit panic`: `panic!` on mismatched `BaseOrLigAnchors`, `glyph_id().unwrap()`, `anchor_lists.get().unwrap()`, `glyph_name().unwrap()`. Fix: return `Result` / `if let`.

#### Low Severity (11 groups)

- `fontbe/src/colr.rs:325` — `Unwrap/Expect`: `paints.pop().unwrap()` (guarded by `paints.len() == 1`). Fix: `if let`.
- `fontbe/src/error.rs:197` — `Unwrap/Expect`: `_alloc.as_ref().unwrap().as_str()` (assigned `Some` on L196). Fix: `write!`.
- `fontbe/src/features.rs:821` — `Explicit panic`: `assert!(!warnings.has_errors())` in `log_fea_warnings`. Fix: `debug_assert!` or log.
- `fontbe/src/font.rs:138,192` — `Explicit panic`: `_ => panic!("Missing a match...")`, `assert!(!TABLES_TO_MERGE...)`. Fix: return `Error`.
- `fontbe/src/head.rs:35,81` — `Unwrap/Expect`: `MACINTOSH_EPOCH` timestamp & `format!("{major}.{minor:03}").parse()`. Fix: `const` / fixed math.
- `fontbe/src/metrics_and_limits.rs:156` — `Unwrap/Expect`: `long_metrics.last().unwrap()` (guarded by `!is_empty()`). Fix: `if let`.
- `fontbe/src/orchestration.rs:613,617,621` — `Explicit panic`: `assert_eq!` / `assert!` in `with_new_glyphs`. Fix: return `Option`/`Result`.
- `fontbe/src/os2.rs:548` — `Arithmetic/Other`: `v.clamp(1.0, 1000.0).ot_round()` (valid bounds; NaN stays NaN).
- `fontbe/src/features/kern.rs:532,1590` — `Unwrap/Expect`: infinite-iter `.find().unwrap()`, `assert!(buf.is_empty())` after swap.
- `fontbe/src/features/properties.rs:246,287,311` — `Unwrap/Expect`: `UnicodeShortName::try_from_str/raw` on static tables / non-nul-leading 4-byte tag.
- `fontbe/src/bin/check_unicode_props.rs:31,34,40,49,51,55` — `Unwrap/Expect`: dev CLI binary only (acceptable).

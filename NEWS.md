# spss2rmarkdown 0.4.1

Numbers that change:

* `RANK ... (D) BY group` gives the smallest rank to the largest score within each group (the
  direction was ignored and the ranks were ascending). Each variable keeps its own `(A)` or
  `(D)`, and the order of the cases stays as it was.
* `SORT CASES` follows the direction of each variable, also when it is written after a space.
* `TO` ranges in `REGRESSION` blocks include every variable when the names hold special
  characters such as `#` or `@`.

Status and safety:

* A direction on an `AGGREGATE /BREAK` variable is no longer read as a variable name.
* A `RANK` or `SORT CASES` command that cannot be read is reported as not converted.

# spss2rmarkdown 0.4.0

Numbers that change:

* One-sample `T-TEST` tests against `/TESTVAL` (it tested against 0) and analyses every variable.
* `MISSING VALUES` in the syntax applies a range together with single values, every variable
  group, `TO` and `ALL` (only the first value of the first group was applied).
* `MEANS ... BY` reports the mean within each group (it reported the pooled mean and treated
  the grouping variable as a second dependent variable).
* `ONEWAY` analyses every dependent variable before `BY` (only the first).
* `SELECT IF` is applied when written `SEL IF` and when its condition has several
  parenthesised groups.
* `RND` rounds halves away from zero and `RND(x, m)` rounds to a multiple of `m`; `SUM` of
  arguments that are all missing is missing (it was 0); `MOD` now converts.

Status and safety:

* Every report has a "Conversion status" section naming each command it does not follow as
  written, and a closing count of analyses that failed while knitting. `generate_rmd()` returns
  the record as `ledger`; `conversion_result()` gives the overall status. New exports:
  `spss_conversion_ledger()`, `conversion_result()`, `result_to_list()`, `read_status_marker()`,
  `new_ledger()`, `ledger_register()`, `ledger_resolve()`, `generate_status_section()`,
  `generate_status_chunks()`, and the escaping functions `esc_r_string()`, `esc_r_name()`,
  `esc_r_comment()`, `esc_markdown()`, `esc_verbatim()`, `esc_yaml()`, `esc_html()`.
* Text from the syntax file, the data file and file names reaches the report only through an
  escaping function: the title, the original-syntax blocks (now verbatim blocks without a
  code fence), table cells, error messages, comments and string literals.
* A `RECODE` value specification the converter cannot read stops that command instead of
  being dropped.
* Also reported in the status instead of passing as converted: a subcommand written in
  abbreviated form or given twice, `REGRESSION /MISSING` other than `LISTWISE`, every
  `# NOTE [SPSS]` the converter writes into the code, `MEANS`/`EXAMINE` with several `BY`
  variables, a second `MISSING VALUES` for the same variable, a command that names a value
  declared missing (`RECODE y (99=0)`, `SYSMIS(y)`), `FILTER` with `AGGREGATE` or
  `DESCRIPTIVES /SAVE`, `RECODE (CONVERT)`, `FACTOR`, `PAIRS ... WITH` without `(PAIRED)`,
  and the reference category of `LOGISTIC REGRESSION /CATEGORICAL`.
* A `GET FILE`, `GET DATA` or `IMPORT` that names a data file the report does not read is
  reported as not converted (the report was built on another uploaded file and passed as
  complete). `spss_conversion_ledger()` takes the files the report reads as `data_files`.
  A second data file counts as read only when the syntax switches between files.
* Parentheses inside the arguments of `MEAN()`, `SUM()`, `MIN()`, `MAX()`, `ANY()`, `RANGE()`,
  `NVALID()`, `NMISS()` stop the conversion of that command (they produced valid R with a
  different meaning); so does `COUNT` with several value lists.
* Author ORCID corrected in `DESCRIPTION`, `CITATION.cff` and the package help page.
* `/MISSING=LISTWISE INCLUDE` on `REGRESSION` is reported: cases with declared
  missing values are left out of the model, not included.

# spss2rmarkdown 0.3.0

## Report output fixes (2026-10-31)

* Table rows whose first cell is blank (the Welch row of a t-test; the df, p-value and
  confidence-interval rows of a correlation matrix) no longer shift one column left.
  jmv's `<sub>` / `<sup>` markup in table notes renders as markup, and "1.1e +9" renders as "1.1e+9".
* `FREQUENCIES` now prints a frequency table per variable, with SPSS value labels as row names,
  instead of a descriptives table of the category codes. `/STATISTICS` and `/FORMAT=NOTABLE` are honoured.
* `DESCRIPTIVES` prints only the statistics requested (default: N, mean, SD, minimum, maximum),
  and no longer adds empty "Extreme values" tables.
* `generate_rmd()` gains `report_title`, so a report can be titled with the user's own file name.

## Documentation (2026-09-27)

* README rewritten from the source: every exported function, the full list of supported,
  skipped and unconverted SPSS commands with the R engine each maps to, the expression
  translation table, the `SPSS_TRANSFORMS_PER_CHUNK` environment variable, output layout,
  limitations, citation and contributing. It corrects several stale claims: the install line
  used a `subdir` that does not exist in this repository; `MIXED` was listed as converted with
  `afex` (it is not converted); `PROCESS` and `DO IF` were listed as supported (they are not);
  `FACTOR` was listed under `jmv::efa` (it uses `psych`); and "APA 7 helpers" were advertised
  although none is exported.
* Added `CITATION.cff` and `CONTRIBUTING.md`.
* `tools/check_docs_coverage.R` fails when an export, environment variable, option or SPSS
  command name (derived from the parser and converter by `tools/docs_surface_extra.R`) is
  missing from the README, when `DESCRIPTION`, `NEWS.md` and `CITATION.cff` disagree on the version, or
  when the README Quickstart does not run; `tests/testthat/test-docs-coverage.R` pins it
  two-sided.

Twelve commits of fixes since 0.2.0 (2026-08-04). Several changed *values* or
suppressed output entirely rather than raising an error, so any script using the
affected commands should be re-run.

## Numeric correctness

* **`TO` ranges inside `REGRESSION /METHOD` blocks are expanded.** REGRESSION
  stores its per-`/METHOD` predictor lists as a *list* of character vectors, and
  the expander only handled bare character vectors — so `/METHOD=ENTER session1
  to session9` reached `jmv::linReg(blocks = ...)` with the literal token `to`
  still in it. jmv then died with an opaque "object not found" and the entire
  hierarchical regression rendered **no statistics at all**, while SPSS reports
  the full model. The unresolved-range guard missed it for the same reason.
* **`RELIABILITY` no longer fabricates McDonald's omega.** SPSS `MODEL=ALPHA`
  does not compute omega; a value was being emitted anyway.
* **T-TEST `GROUPS=g(v1 v2)` semantics.** The listed values were not used to
  subset (a hard error on any group variable with more than two levels), their
  order was ignored (a sign-flip risk), and every dependent variable after the
  first was dropped.
* **Multi-`.sav` pairing is resolved by variable coverage**, not by filename
  order. Uploads without an explicit `GET FILE` were auto-paired with the
  alphabetically first `.sav`, which silently analysed the wrong dataset.
* `FACTOR` is converted with `psych` instead of the non-deterministic
  `jmv::efa`, which returned different loadings across runs.
* `COUNT` criteria are parsed as term *lists*, handling `MISSING`, mixed forms,
  and `THRU` ranges; previously these emitted invalid R.
* `FACTOR` / `MEANS` variable extraction fixed; comment-only stubs guarded.

## Robustness

* Analysis and transformation errors **never render blank** — a failed command
  now shows what failed instead of producing an empty section.
* `$CASENUM` translates to `dplyr::row_number()`, and is flagged as unsafe when
  a `SELECT IF` / `FILTER` / `SORT CASES` / `SPLIT FILE` precedes it, since the
  equivalence only holds without those.
* Documentation and dependency declarations corrected (`utils::modifyList`
  declared, `olsrr` moved to Suggests, roxygen blocks repaired).

## Conversion coverage

* `$CASENUM`, SPSS's per-case sequential row number, translates to
  `dplyr::row_number()` (previously only `$SYSMIS` among bare-`$` system
  variables was handled; a bare `$CASENUM` leaked through and broke the
  generated R the same way `$SYSMIS` used to). The substitution emits
  a `# NOTE [SPSS]` caveat comment above the generated line, because
  `row_number()` only matches true SPSS `$CASENUM` semantics when no
  `SELECT IF`/`FILTER`/`SORT CASES`/`SPLIT FILE` precedes the reference in the
  same syntax file — the converter cannot verify that automatically, so it
  flags it for manual review instead of silently trusting it. `$DATE`,
  `$DATE11`, `$JDATE`, `$TIME` (run-timestamp system variables, not
  reproducible data values) and `$LENGTH`, `$WIDTH` (output-formatting
  settings) are intentionally still unhandled.

# spss2rmarkdown 0.2.0

This release publishes ~4 months of fixes developed since 0.1.0 (45 commits).
Highlights, grouped by area.

## RECODE correctness

Several of these produced *wrong values* rather than errors, so any script
using the affected forms should be re-run.

* `RECODE` now accepts lowercase `thru` and lowercase `lo`/`hi` range
  keywords. Previously the keyword was *detected* case-insensitively but the
  bounds were *split* case-sensitively, leaving the upper bound `NA` and
  aborting the whole command with "missing value where TRUE/FALSE needed".
* Comma- and space-separated value lists — `(1,2,3=1)`, `(1 2 3=1)` — now emit
  `%in%` conditions. They previously emitted invalid R (`X == 1,2,3`).
* A range and discrete values may share one spec: `(1 THRU 3 5=9)`,
  `(LO THRU 0 99=1)`. `THRU` is handled as an infix operator.
* `COPY` is honoured as a rule output, both as `ELSE=COPY` and on any
  individual rule. It previously emitted a bare `COPY` symbol that failed at
  run time.
* `RECODE ... INTO` now follows SPSS's missing-value semantics: with no `ELSE`,
  unmatched cases leave a *new* target system-missing (they are no longer
  copied from the source), while an *existing* target keeps its prior values.
  In-place `RECODE` still leaves unmatched values unchanged.
* Quoted string values containing commas, spaces, or `=` — `('a b'='x')`,
  `('1,2'='y')`, `('a=b'='x')` — are tokenized quote-aware. They were
  previously shredded into conditions that silently never matched.
* An unparseable rule now fails loudly instead of emitting invalid R.

## Other fixes

* `UNIANOVA`/`GLM` factor lists after `BY` are no longer truncated at the first
  `w`/`i`/`t`/`h` character. The old `[^/WITH]` pattern was a negated
  *character class*, not a negated word, so factors such as `condition`,
  `treatment`, `weight`, `height`, and `time` were mangled or dropped.
* `MISSING VALUES` is translated as a real transformation (including
  `LO THRU`, `(9, 99, 999)`, and `LOWEST THRU` forms) rather than skipped as
  metadata, so user-missing codes no longer survive as literal numbers.
* `MEAN.n` / `SUM.n` and the rest of the `.n` family expand to a
  minimum-valid-count gate, not a bare `rowMeans(na.rm = TRUE)`.
* Linear regression reports the analysed N after listwise deletion.
* GLM `/WSFACTOR` routes repeated-measures designs to `jmv::anovaRM`.
* `/METHOD=STEPWISE` honours `PIN`/`POUT` via `olsrr`.
* Quote-aware `IF` condition parsing; `$SYSMIS` translates to `NA`; word-form
  relational operators (`NE`, `EQ`, `LT`, `GT`, `LE`, `GE`).
* `var1 TO varN` resolves across multiple paired `.sav` files; 3-letter command
  abbreviations; non-ASCII variable names de-duplicate injectively.
* Per-analysis `FILTER` routing replaces a global mutate, so `FILTER BY` no
  longer leaks across analyses.
* Analysis tables render as real HTML tables (fixes `ââ` mojibake from Unicode
  box-drawing), with a floating TOC and code folding.
* `DATEDIFF` converts via `lubridate::time_length`.

# spss2rmarkdown 0.1.2

* Validate every generated R identifier through `is_valid_r_ident()` before
  interpolating it as a bare name into generated R (ported from STATA2Rmarkdown). COMPUTE / IF / RECODE now emit a
  `# NOTE [SPSS]: ...` comment instead of unparseable `dplyr::mutate( = ...)`
  when a target fails to normalize to a valid identifier (e.g. an unexpanded
  macro that collapses to "").

# spss2rmarkdown 0.1.1

* Quote-aware SPSS `IF` condition parsing: an in-string `") word ="` inside a
  quoted literal no longer mis-splits the condition and target (ported
  from STATA2Rmarkdown's `find_unquoted_word`).

# spss2rmarkdown 0.1.0

* Initial release
* Parse SPSS .sps syntax files with 60+ command support
* Parse SPSS .sav data files with full metadata extraction
* Convert SPSS commands to R using the jmv package
* Expression converter for SPSS -> R syntax (operators, functions, missing values)
* SPSS TO syntax expansion for variable ranges
* Generate reproducible R Markdown reports with original SPSS syntax preserved
* APA 7-style table and plot helpers

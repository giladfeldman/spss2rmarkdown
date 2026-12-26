# Contributing to spss2rmarkdown

Thank you for helping. Bug reports, fixes and documentation improvements are all welcome.

## Reporting a problem

Open an issue at <https://github.com/giladfeldman/spss2rmarkdown/issues> with:

- the smallest input file (or excerpt) that shows the problem — **never share data you are not
  allowed to share**; a synthetic dataset with the same variable names is usually enough,
- what you expected, what the generated report shows instead, and the full error message if any,
- the output of `sessionInfo()`.

For a wrong number, say which result in the original software's output it should match.

## Making a change

1. Fork the repository and create a branch.
2. Keep functions documented with roxygen2 comments and regenerate the help pages with
   `roxygen2::roxygenise()`.
3. Add or update a test under `tests/testthat/` for any behaviour you change — for a numeric
   fix, a test that fails on the old output and passes on the new.
4. Run the tests from the package root: `testthat::test_local()`.
5. **Update `README.md`** for any new or changed exported function, option, environment
   variable or supported command, and add a `NEWS.md` entry. `Rscript tools/check_docs_coverage.R`
   fails when an export is missing from the README, and the test suite runs the same check.
6. Open a pull request describing the change and how you tested it.

## Principle

The converter converts the syntax; it does not repair it. If the original software would fail
on an input, the generated report should show that failure, not silently substitute code that
runs.

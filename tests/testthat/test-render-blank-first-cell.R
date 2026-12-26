# test-render-blank-first-cell.R
#
# Regression for a defect (SPSS part), found 2026-10-31 while
# test-converting IBM's "Employee data.sav":
#
#   * T-TEST: the Welch row has a BLANK first cell (the dependent-variable name
#     is printed once, on the Student row). The renderer split every row on runs
#     of blanks, so the blank cell vanished and "Welch's t" landed under the
#     dependent-variable column, every value one column to the left.
#   * CORRELATIONS: the df / p-value / CI rows of a correlation matrix have the
#     same blank first cell, so the whole matrix was shifted.
#   * The t-test note carried jmv's `<sub>f</sub>` markup, which was printed as
#     literal text.
#   * jmv prints a large number as "1.108654e +9" (a stray space), which was
#     split into two cells.
#
# Each test builds the table from real jmv output and reads the rendered HTML
# back cell by cell, so the column a value sits in is what is checked, not just
# that the value appears somewhere.

render_html <- function(res) {
  fn <- getFromNamespace("s2r_render_tables", "spss2rmarkdown")
  # the helper looks .s2r_table_to_html up in its own environment; make it
  # resolvable the way the generated .Rmd does
  env <- new.env(parent = asNamespace("spss2rmarkdown"))
  environment(fn) <- env
  paste(utils::capture.output(fn(res)), collapse = "\n")
}

# Numeric character references as the characters a browser shows.
html_text <- function(x) {
  for (ref in unique(regmatches(x, gregexpr("&#[0-9]+;", x))[[1]])) {
    x <- gsub(ref, intToUtf8(as.integer(gsub("[^0-9]", "", ref))), x, fixed = TRUE)
  }
  gsub("&amp;", "&", gsub("&gt;", ">", gsub("&lt;", "<", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
}

# list of tables -> list of rows -> character vector of cells
html_tables <- function(h) {
  tabs <- regmatches(h, gregexpr("(?s)<table.*?</table>", h, perl = TRUE))[[1]]
  lapply(tabs, function(t) {
    rows <- regmatches(t, gregexpr("(?s)<tr>.*?</tr>", t, perl = TRUE))[[1]]
    lapply(rows, function(r) {
      cells <- regmatches(r, gregexpr("(?s)<t[dh][^>]*>.*?</t[dh]>", r, perl = TRUE))[[1]]
      # Cell text is HTML-escaped; read it as a browser shows it.
      trimws(vapply(gsub("<[^>]+>", "", cells), html_text, character(1), USE.NAMES = FALSE))
    })
  })
}

# The number in a cell. jmv 2.8 writes a footnote mark after a number ("-4.957 a",
# the letter raised) and prints fewer digits, so a computed value is compared
# after rounding to the digits printed.
cell_number <- function(x) as.numeric(sub("\\s.*$", "", x))
expect_printed <- function(cell, value) {
  shown <- cell_number(cell)
  digits <- nchar(sub("^[^.]*\\.?", "", sub("\\s.*$", "", cell)))
  expect_gte(digits, 2L)
  expect_equal(shown, round(value, digits), tolerance = 1e-9)
}

test_that("T-TEST: the Welch row keeps its blank first cell (values stay in their columns)", {
  skip_if_not_installed("jmv")
  set.seed(1)
  d <- data.frame(G = factor(rep(c("f", "m"), each = 30)),
                  Y = c(rnorm(30, 10), rnorm(30, 12, 3)))
  res <- jmv::ttestIS(data = d, vars = "Y", group = "G", students = TRUE,
                      welchs = TRUE, meanDiff = TRUE, ci = TRUE, effectSize = TRUE)
  tabs <- html_tables(render_html(res))
  tt <- tabs[[1]]
  rows <- tt[-1]                                 # drop the header row
  student <- Filter(function(r) any(grepl("Student", r)), rows)[[1]]
  welch   <- Filter(function(r) any(grepl("Welch", r)), rows)[[1]]
  # same number of cells in both rows, and the test name in the SAME column
  expect_equal(length(welch), length(student))
  expect_equal(which(grepl("Welch", welch)), which(grepl("Student", student)))
  # first cell of the Welch row is blank, the dependent variable stays on Student
  expect_identical(welch[[1]], "")
  expect_identical(student[[1]], "Y")
  # the statistic sits under the same column in both rows
  col <- which(grepl("Student", student)) + 1L
  expect_printed(student[[col]], unname(stats::t.test(Y ~ G, data = d, var.equal = TRUE)$statistic))
  expect_printed(welch[[col]], unname(stats::t.test(Y ~ G, data = d)$statistic))
})

test_that("CORRELATIONS: df / p-value / CI rows stay under their own columns", {
  skip_if_not_installed("jmv")
  set.seed(2)
  d <- data.frame(A = rnorm(50))
  d$B <- d$A + rnorm(50)
  d$C <- d$A - rnorm(50)
  res <- jmv::corrMatrix(data = d, vars = c("A", "B", "C"), pearson = TRUE,
                         sig = TRUE, n = FALSE, ci = TRUE)
  tab <- html_tables(render_html(res))[[1]]
  header <- tab[[1]]
  rows <- tab[-1]
  rows <- Filter(function(r) !any(grepl("^Note", r)), rows)
  # every body row has exactly as many cells as the header
  expect_true(all(vapply(rows, length, integer(1)) == length(header)))
  # the df row belongs to variable B: its first cell is blank
  df_rows <- Filter(function(r) identical(r[[2]], "df"), rows)
  expect_gt(length(df_rows), 0L)
  expect_true(all(vapply(df_rows, function(r) identical(r[[1]], ""), logical(1))))
  # B's row: r is in the A column, "—" on the diagonal in the B column
  rB <- Filter(function(r) identical(r[[1]], "B"), rows)[[1]]
  expect_equal(as.numeric(rB[[3]]), unname(cor(d$A, d$B)), tolerance = 1e-4)
  df_B <- df_rows[[2]]
  expect_equal(as.numeric(df_B[[3]]), nrow(d) - 2)
})

test_that("jmv <sub> markup in a note renders as markup, not as literal text", {
  skip_if_not_installed("jmv")
  set.seed(3)
  d <- data.frame(G = factor(rep(c("f", "m"), each = 20)), Y = rnorm(40))
  res <- jmv::ttestIS(data = d, vars = "Y", group = "G", hypothesis = "different")
  h <- render_html(res)
  expect_false(grepl("&lt;sub&gt;", h, fixed = TRUE))
  expect_true(grepl("<sub>", h, fixed = TRUE))
})

test_that("a stray space inside a number's exponent does not split the cell", {
  f <- getFromNamespace(".s2r_table_to_html", "spss2rmarkdown")
  s <- paste0(
    "\n Omnibus ANOVA Test\n ─────────────────────────────\n",
    "              Sum of Squares    df\n ─────────────────────────────\n",
    "   EDUC         1.108654e +9     1\n",
    "   Residuals    2.737569e+10   470\n")
  h <- f(s)
  tab <- html_tables(h)[[1]]
  expect_equal(tab[[2]], c("EDUC", "1.108654e+9", "1"))
  expect_equal(tab[[3]], c("Residuals", "2.737569e+10", "470"))
})

test_that("an Array whose own visible flag is FALSE renders none of its children", {
  skip_if_not_installed("jmv")
  d <- data.frame(X = c(1, 2, 3, 4, 5, 9))
  res <- jmv::descriptives(data = d, vars = "X", mean = TRUE, extreme = FALSE)
  h <- render_html(res)
  expect_false(grepl("Extreme values", h, fixed = TRUE))
  expect_true(grepl("Mean", h, fixed = TRUE))
})

# ---- layouts found by the cross-model review (opus, 2026-10-31) -------------
# Hand-written jmv-style tables: the rule lines split title / header / rows /
# notes, exactly as jmv::...$asString() prints them.

tbl <- function(...) {
  rule <- paste(rep("\u2500", 60), collapse = "")
  paste0("\n", paste(c(...), collapse = "\n"), "\n")
}
RULE <- paste(rep("\u2500", 60), collapse = "")

test_that("a footnote below the last rule is a note, not a row that fuses the columns", {
  f <- getFromNamespace(".s2r_table_to_html", "spss2rmarkdown")
  s <- tbl(" T-Test", RULE,
           "                        Statistic    df      p", RULE,
           "   len    Student's t     -1.92     58.0  0.061", RULE,
           "   a  Levene's test is significant, suggesting unequal variances in the groups")
  h <- f(s)
  tab <- html_tables(h)[[1]]
  expect_equal(tab[[1]], c("", "", "Statistic", "df", "p"))
  expect_equal(tab[[2]], c("len", "Student's t", "-1.92", "58.0", "0.061"))
  expect_match(h, "<tr class=\"s2r-note\"><td colspan=\"5\">a  Levene", fixed = TRUE)
})

test_that("a column-group title above the header is header text, not the first row", {
  f <- getFromNamespace(".s2r_table_to_html", "spss2rmarkdown")
  s <- tbl(" T-Test", RULE,
           "                                          95% CI",
           "                        Statistic    df    Lower   Upper", RULE,
           "   len    Student's t     -1.92    58.0   -7.57    0.17", RULE)
  tab <- html_tables(f(s))[[1]]
  expect_length(tab, 2L)                       # header + ONE row
  expect_true(any(grepl("Lower", tab[[1]])))
  expect_equal(tab[[2]][[1]], "len")
})

test_that("Windows line endings do not create a phantom column", {
  f <- getFromNamespace(".s2r_table_to_html", "spss2rmarkdown")
  s <- tbl(" T", RULE, "           N     Mean", RULE, "   x      10     2.5", RULE)
  s_crlf <- gsub("\n", "\r\n", s, fixed = TRUE)
  expect_identical(html_tables(f(s_crlf)), html_tables(f(s)))
})

test_that("a header over a column that is empty in every row keeps its own cell", {
  f <- getFromNamespace(".s2r_table_to_html", "spss2rmarkdown")
  s <- tbl(" ANOVA", RULE,
           "                 Sum of Squares    df      F        p", RULE,
           "   Residuals            205.35     58", RULE)
  tab <- html_tables(f(s))[[1]]
  expect_true(all(c("F", "p") %in% unlist(tab[[1]])))
  expect_false(any(grepl("df F", tab[[1]])))   # not glued to a neighbour
})

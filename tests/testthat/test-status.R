# Shared with stat2rmarkdown: change the tests there and copy them here. Tests of
# helpers this package does not have are skipped.

# The status contract: every input directive is registered, each ends converted,
# approximated, not converted, refused or failed, and the result can only read
# as success when every one of them was converted and the report rendered clean.

test_that("an empty ledger is not a success", {
  led <- new_ledger("spss2rmarkdown")
  res <- conversion_result(led)
  expect_identical(res$status, "empty")
  expect_false(res$ok)
})

test_that("all directives converted and rendered clean is the only 'complete'", {
  led <- new_ledger("spss2rmarkdown")
  ledger_register(led, "c1", "T-TEST GROUPS=g(1 2) /VARIABLES=y", line = 3L)
  ledger_register(led, "c2", "DESCRIPTIVES y")
  ledger_resolve(led, "c1", "converted")
  ledger_resolve(led, "c2", "converted")
  res <- conversion_result(led, rendered = TRUE, chunk_errors = 0L, knit_notes = 0L)
  expect_identical(res$status, "complete")
  expect_true(res$ok)
  expect_identical(res$counts[["converted"]], 2L)
})

test_that("each kind of shortfall removes success (one probe per member)", {
  base <- function() {
    led <- new_ledger("x")
    ledger_register(led, "a", "ANALYSIS A"); ledger_resolve(led, "a", "converted")
    ledger_register(led, "b", "WEIGHT BY w")
    led
  }
  for (st in c("approximated", "not_converted", "refused", "failed")) {
    led <- base(); ledger_resolve(led, "b", st, detail = "why")
    res <- conversion_result(led, rendered = TRUE, chunk_errors = 0L, knit_notes = 0L)
    expect_false(res$ok, info = st)
    expect_identical(res$status, "partial", info = st)
  }
  # registered and never resolved: a directive nobody handled
  led <- base()
  res <- conversion_result(led, rendered = TRUE, chunk_errors = 0L, knit_notes = 0L)
  expect_false(res$ok)
  expect_identical(res$status, "partial")
  expect_identical(res$counts[["unaccounted"]], 1L)
  # a chunk failed while knitting
  led <- base(); ledger_resolve(led, "b", "converted")
  expect_identical(conversion_result(led, rendered = TRUE, chunk_errors = 1L, knit_notes = 0L)$status, "partial")
  # a result was noted as missing while knitting (a table not shown, an error caught by the generated code)
  expect_identical(conversion_result(led, rendered = TRUE, chunk_errors = 0L, knit_notes = 1L)$status, "partial")
  expect_false(conversion_result(led, rendered = TRUE, chunk_errors = 0L, knit_notes = 1L)$ok)
  # rendering was never confirmed
  expect_identical(conversion_result(led)$status, "unrendered")
  expect_false(conversion_result(led)$ok)
  # rendering failed
  expect_identical(conversion_result(led, rendered = FALSE)$status, "failed")
  # nothing converted at all
  led <- new_ledger("x"); ledger_register(led, "b", "MIXED y BY g"); ledger_resolve(led, "b", "not_converted", detail = "no R equivalent")
  expect_identical(conversion_result(led, rendered = TRUE, chunk_errors = 0L, knit_notes = 0L)$status, "failed")
})

test_that("the ledger refuses what would hide a directive", {
  led <- new_ledger("x")
  ledger_register(led, "a", "A")
  expect_error(ledger_register(led, "a", "A again"), "already registered")
  expect_error(ledger_resolve(led, "zz", "converted"), "not registered")
  expect_error(ledger_resolve(led, "a", "success"), "status")
  expect_error(ledger_resolve(led, "a", "not_converted"), "detail")   # a skip needs a reason
  ledger_resolve(led, "a", "not_converted", detail = "no R equivalent")
  expect_error(ledger_resolve(led, "a", "converted"), "already resolved")
  expect_error(conversion_result(led, ok = TRUE))                       # success cannot be passed in
  expect_error(conversion_result(led, rendered = TRUE, chunk_errors = NA_integer_, knit_notes = 0L), "chunk_errors")
  expect_error(conversion_result(led, rendered = TRUE, chunk_errors = 0L), "knit_notes")
})

test_that("the serialised result is recomputed, so an edited 'ok' cannot travel", {
  led <- new_ledger("x")
  ledger_register(led, "a", "A"); ledger_resolve(led, "a", "converted")
  ledger_register(led, "b", "FILTER BY f"); ledger_resolve(led, "b", "not_converted", detail = "ignored")
  res <- conversion_result(led, rendered = TRUE, chunk_errors = 0L, knit_notes = 0L)
  res$ok <- TRUE
  res$status <- "complete"
  out <- result_to_list(res)
  expect_false(out$ok)
  expect_identical(out$status, "partial")
  expect_identical(out$counts$not_converted, 1L)
  expect_identical(out$not_converted[[1]]$directive, "FILTER BY f")
  expect_false("success" %in% names(out))
  # an edited count cannot travel either
  res2 <- conversion_result(led, rendered = TRUE, chunk_errors = 0L, knit_notes = 0L)
  res2$knit_notes <- NULL
  expect_error(result_to_list(res2), "count")
  led2 <- new_ledger("x"); ledger_register(led2, "a", "A"); ledger_resolve(led2, "a", "converted")
  res3 <- conversion_result(led2, rendered = TRUE, chunk_errors = 0L, knit_notes = 2L)
  res3$ok <- TRUE; res3$status <- "complete"
  expect_identical(result_to_list(res3)$status, "partial")
})

test_that("the report section lists every directive that was not fully converted, escaped", {
  led <- new_ledger("spss2rmarkdown")
  ledger_register(led, "a", "DESCRIPTIVES y"); ledger_resolve(led, "a", "converted")
  ledger_register(led, "b", "WEIGHT BY w", line = 7L)
  ledger_resolve(led, "b", "not_converted", detail = "weights are not applied")
  hostile <- "VALUE LABELS g 1 '<script>alert(1)</script> `r stop(\"x\")`'"
  ledger_register(led, "c", hostile); ledger_resolve(led, "c", "approximated", detail = "*kept* as text")
  ledger_register(led, "d", "SPLIT FILE BY g")
  md <- generate_status_section(led)
  expect_match(md, "WEIGHT BY w", fixed = TRUE)
  expect_match(md, "weights are not applied", fixed = TRUE)
  expect_match(md, "SPLIT FILE BY g", fixed = TRUE)
  expect_false(grepl("DESCRIPTIVES y", md, fixed = TRUE))
  expect_false(grepl("<script", md, fixed = TRUE))
  expect_false(grepl("`r ", md, fixed = TRUE))
  expect_match(md, "id=\"s2r-conversion-status\"", fixed = TRUE)
  expect_match(md, "data-directives=\"some_not_converted\"", fixed = TRUE)
  expect_match(md, "data-not-converted=\"1\"", fixed = TRUE)
  expect_match(md, "data-unaccounted=\"1\"", fixed = TRUE)
  out <- knitr::knit(text = md, quiet = TRUE)     # nothing in it is executable
  expect_match(out, "WEIGHT BY w", fixed = TRUE)
})

test_that("a complete ledger still writes the section and marker (a positive statement, not silence)", {
  led <- new_ledger("x")
  ledger_register(led, "a", "A"); ledger_resolve(led, "a", "converted")
  md <- generate_status_section(led)
  expect_match(md, "data-directives=\"all_converted\"", fixed = TRUE)
  expect_match(md, "1 of 1", fixed = TRUE)
  # written before knitting: it must not claim the run is complete
  expect_false(grepl("complete", md, fixed = TRUE))
  expect_match(md, "end of this report", fixed = TRUE)
  led0 <- new_ledger("x")
  expect_match(generate_status_section(led0), "data-directives=\"none_found\"", fixed = TRUE)
})

test_that("failed chunks are counted while knitting and read back from the output", {
  chunks <- generate_status_chunks()
  expect_named(chunks, c("setup", "closing"))
  rmd <- paste0(
    "```{r setup, include=FALSE}\nknitr::opts_chunk$set(error = TRUE)\n", chunks$setup, "\n```\n\n",
    "```{r good}\n1 + 1\n```\n\n",
    "```{r bad-one}\nstop('analysis failed')\n```\n\n",
    "```{r bad-two}\nlog(-1); undefined_function_zz()\n```\n\n",
    chunks$closing
  )
  out <- knitr::knit(text = rmd, quiet = TRUE)
  mk <- read_status_marker(out)
  expect_identical(mk$chunk_errors, 2L)
  expect_identical(mk$failed_chunks, c("bad-one", "bad-two"))
  expect_match(out, "2 analysis chunk", fixed = TRUE)

  clean <- paste0(
    "```{r setup, include=FALSE}\nknitr::opts_chunk$set(error = TRUE)\n", chunks$setup, "\n```\n\n",
    "```{r good}\n1 + 1\n```\n\n", chunks$closing
  )
  mk0 <- read_status_marker(knitr::knit(text = clean, quiet = TRUE))
  expect_identical(mk0$chunk_errors, 0L)
  expect_identical(mk0$notes, 0L)
  expect_identical(mk0$failed_chunks, character(0))
})

setup_with <- function(chunks) {
  paste0("```{r setup, include=FALSE}\nknitr::opts_chunk$set(error = TRUE, warning = FALSE, message = FALSE)\n",
         chunks$setup, "\n```\n\n")
}

test_that("an error caught by the generated code is counted through a note, and shown escaped", {
  chunks <- generate_status_chunks()
  # Positive control: caught and NOT noted is invisible to knitr. This is the hole notes close.
  silent <- paste0(setup_with(chunks),
    "```{r caught}\ntryCatch(stop('model failed'), error = function(e) invisible(NULL))\n```\n\n", chunks$closing)
  mk <- read_status_marker(knitr::knit(text = silent, quiet = TRUE))
  expect_identical(c(mk$chunk_errors, mk$notes), c(0L, 0L))
  noted <- paste0(setup_with(chunks),
    "```{r caught}\ntryCatch(stop('model <b>failed</b> `r 1+1`'), ",
    "error = function(e) .s2r_knit$note(paste('ANOVA y BY g:', conditionMessage(e))))\n```\n\n", chunks$closing)
  out <- knitr::knit(text = noted, quiet = TRUE)
  mk <- read_status_marker(out)
  expect_identical(mk$chunk_errors, 0L)
  expect_identical(mk$notes, 1L)
  expect_match(out, "1 result(s) are missing or incomplete", fixed = TRUE)
  listed <- sub("(?s)^.*missing or incomplete above:", "", out, perl = TRUE)
  expect_match(listed, "- ANOVA y BY g", fixed = TRUE)
  expect_false(grepl("<b>", listed, fixed = TRUE))
  expect_false(grepl("`", listed, fixed = TRUE))
  led <- new_ledger("x"); ledger_register(led, "a", "ANOVA y BY g"); ledger_resolve(led, "a", "converted")
  res <- conversion_result(led, rendered = TRUE, chunk_errors = mk$chunk_errors, knit_notes = mk$notes)
  expect_identical(res$status, "partial")
})

test_that("helper shortfalls at knit time are counted: table not shown, non-table element, values lost", {
  skip_if_not(exists("render_jmv_tables", mode = "function"), "stat2rmarkdown-only helper; this package has its own test")
  chunks <- generate_status_chunks()
  env <- new.env(parent = globalenv())
  env$render_jmv_tables <- render_jmv_tables
  env$safe_as_numeric <- safe_as_numeric
  env$bad_table <- structure(list(visible = TRUE, asString = function() stop("boom")), class = "Table")
  env$plot_like <- structure(list(visible = TRUE), class = "Image")
  env$hidden <- structure(list(visible = FALSE), class = "Image")
  rmd <- paste0(setup_with(chunks),
    "```{r t1, results='asis'}\nrender_jmv_tables(bad_table)\n```\n\n",
    "```{r t2, results='asis'}\nrender_jmv_tables(plot_like)\nrender_jmv_tables(hidden)\n```\n\n",
    "```{r t3}\nmean(safe_as_numeric(c('1,5', '2,5', '3')), na.rm = TRUE)\n```\n\n",
    "```{r t4, results='asis'}\nrender_jmv_tables(plot_like, report_other = FALSE)\n```\n\n",
    chunks$closing)
  old <- options(stat2rmarkdown.knit_record = NULL)
  on.exit(options(old), add = TRUE)
  out <- knitr::knit(text = rmd, quiet = TRUE, envir = env)
  mk <- read_status_marker(out)
  expect_identical(mk$chunk_errors, 0L)
  expect_identical(mk$notes, 3L)
  expect_match(out, "3 result(s) are missing or incomplete", fixed = TRUE)
  expect_match(out, "- 2 value&#40;s&#41; could not be read as numbers", fixed = TRUE)   # a Markdown list item, escaped
  # the record is handed back when the report ends: nothing keeps writing into a finished report
  expect_null(getOption("stat2rmarkdown.knit_record"))
})

test_that("outside a knit with the counter, helpers record nothing and do not fail", {
  skip_if_not(exists("render_jmv_tables", mode = "function"), "stat2rmarkdown-only helper; this package has its own test")
  old <- options(stat2rmarkdown.knit_record = NULL)
  on.exit(options(old), add = TRUE)
  expect_warning(v <- safe_as_numeric(c("1", "x")), "could not be read")
  expect_identical(v, c(1, NA))
})

test_that("a replaced error hook or a second marker is refused, and a marker inside a line is not one", {
  chunks <- generate_status_chunks()
  rmd <- paste0(setup_with(chunks),
    "```{r swap}\nknitr::knit_hooks$set(error = function(x, options) '')\n```\n\n",
    "```{r bad}\nstop('uncounted')\n```\n\n", chunks$closing)
  old_hook <- knitr::knit_hooks$get("error")
  on.exit(knitr::knit_hooks$set(error = old_hook), add = TRUE)
  out <- knitr::knit(text = rmd, quiet = TRUE)
  expect_match(out, "data-counter=\"replaced\"", fixed = TRUE)
  expect_error(read_status_marker(out), "replaced")
  good <- "<div id=\"s2r-knit-status\" data-chunk-errors=\"0\" data-notes=\"0\" data-counter=\"intact\" data-failed-chunks=\"\"></div>"
  expect_identical(read_status_marker(paste0("x\n", good, "\n"))$chunk_errors, 0L)
  # pandoc breaks the tag over two lines; the counts must still be read
  wrapped <- sub(" data-counter", "\n data-counter", sub("errors=\"0\"", "errors=\"2\"", good, fixed = TRUE), fixed = TRUE)
  expect_identical(read_status_marker(paste0("x\n", wrapped, "\n"))$chunk_errors, 2L)
  expect_error(read_status_marker(paste0(good, "\n\n", good)), "More than one")
  expect_error(read_status_marker(paste0("# echoed ", good)), "No knit-status marker")
  expect_error(read_status_marker(paste0("<pre><code>", good, "</code></pre>")), "No knit-status marker")
})

test_that("the whole path through rmarkdown::render: marker survives pandoc, counts are read from the HTML", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available(), "pandoc not available")
  chunks <- generate_status_chunks()
  dir <- tempfile("s2r-render-"); dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  rmd <- file.path(dir, "r.Rmd")
  led <- new_ledger("spss2rmarkdown")
  ledger_register(led, "a", "DESCRIPTIVES y"); ledger_resolve(led, "a", "converted")
  writeLines(c("---", "title: \"t\"", "output:", "  html_document:", "    self_contained: false", "    theme: null", "---", "",
               strsplit(setup_with(chunks), "\n", fixed = TRUE)[[1]], "",
               generate_status_section(led), "",
               "```{r bad}", "stop('analysis failed')", "```", "",
               "```{r caught}", "tryCatch(stop('x'), error = function(e) .s2r_knit$note('caught: x'))", "```", "",
               strsplit(chunks$closing, "\n", fixed = TRUE)[[1]]), rmd)
  html <- rmarkdown::render(rmd, quiet = TRUE, envir = new.env(parent = globalenv()))
  mk <- read_status_marker(html)
  expect_identical(mk$chunk_errors, 1L)
  expect_identical(mk$notes, 1L)
  expect_identical(mk$failed_chunks, "bad")
  res <- conversion_result(led, rendered = TRUE, chunk_errors = mk$chunk_errors, knit_notes = mk$notes)
  expect_identical(res$status, "partial")
  expect_false(res$ok)
})

test_that("a report without the marker is not read as zero failures", {
  expect_error(read_status_marker("<html><body>no marker here</body></html>"), "marker")
  led <- new_ledger("x"); ledger_register(led, "a", "A"); ledger_resolve(led, "a", "converted")
  expect_error(conversion_result(led, rendered = TRUE), "chunk_errors")
})

test_that("generate_setup_chunk() carries the failure counter by default", {
  skip_if_not(exists("generate_setup_chunk", mode = "function"), "stat2rmarkdown-only helper; this package has its own test")
  ch <- generate_setup_chunk()
  expect_match(ch, "s2r_knit", fixed = TRUE)
  code <- sub("^```\\{r[^\n]*\n", "", sub("```\n$", "", ch))
  expect_silent(parse(text = code))
})

# Shared with stat2rmarkdown: the converters keep one behaviour, so change this
# file there and copy it here.

# status.R
# The status contract. A converter registers every directive it reads from the
# source file (a command, a subcommand, an option, a weight, a filter, a
# missing-value declaration) and later says what became of each one. The result
# reads as success only when every directive was converted and the report
# rendered with no failed chunk. Anything else is named in the rendered report
# and in the returned status.

.s2r_statuses <- c("converted", "approximated", "not_converted", "refused", "failed")

#' Start a conversion ledger
#'
#' @title New conversion ledger
#' @description Creates the record a converter fills while it works: one entry
#'   per directive found in the source file. Register each directive with
#'   [ledger_register()] when the parser reads it, and close it with
#'   [ledger_resolve()] when the converter knows the outcome. A directive that
#'   is registered and never resolved is reported as unaccounted, so a command
#'   nobody handled cannot disappear.
#'
#' @param tool Character string. Name of the converter.
#' @return A ledger (an environment of class `s2r_ledger`).
#' @export
#' @examples
#' led <- new_ledger("spss2rmarkdown")
#' ledger_register(led, "cmd1", "WEIGHT BY w", line = 4L)
#' ledger_resolve(led, "cmd1", "not_converted", detail = "weights are not applied")
#' conversion_result(led)$status
new_ledger <- function(tool = "stat2rmarkdown") {
  stopifnot(is.character(tool), length(tool) == 1L, !is.na(tool))
  led <- new.env(parent = emptyenv())
  led$tool <- tool
  # Entries sit in a hashed environment, keyed by id and numbered in the order
  # they were registered: a script can have tens of thousands of commands, and
  # searching a growing vector for each one takes time with the square of that.
  led$store <- new.env(parent = emptyenv(), hash = TRUE)
  led$n <- 0L
  class(led) <- "s2r_ledger"
  led
}

# All entries, in the order they were registered.
.s2r_entries <- function(ledger) {
  e <- unname(as.list(ledger$store, all.names = TRUE))
  e <- e[order(vapply(e, function(x) x$seq, integer(1)))]
  lapply(e, function(x) x[c("id", "directive", "line", "status", "detail")])
}

.s2r_check_ledger <- function(ledger) {
  if (!inherits(ledger, "s2r_ledger")) stop("`ledger` must come from new_ledger().", call. = FALSE)
}

#' Register a directive read from the source file
#'
#' @title Register a directive
#' @description Records that the source file contains `directive`. Call it for
#'   everything that changes what is computed: each command, and each option,
#'   weight, filter, split, missing-value declaration and subcommand of it.
#'
#' @param ledger A ledger from [new_ledger()].
#' @param id Character string. A unique id for this directive within the run.
#' @param directive Character string. The directive as written in the source.
#' @param line Integer or `NA`. Line in the source file, when known.
#' @return The ledger, invisibly.
#' @export
ledger_register <- function(ledger, id, directive, line = NA_integer_) {
  .s2r_check_ledger(ledger)
  stopifnot(is.character(id), length(id) == 1L, !is.na(id), nzchar(id))
  stopifnot(is.character(directive), length(directive) == 1L, !is.na(directive))
  if (exists(id, envir = ledger$store, inherits = FALSE)) stop("Directive id '", id, "' is already registered.", call. = FALSE)
  line <- as.integer(line)[[1]]
  ledger$n <- ledger$n + 1L
  assign(id, list(id = id, directive = directive, line = line, status = "unaccounted",
                  detail = NA_character_, seq = ledger$n), envir = ledger$store)
  invisible(ledger)
}

#' Record what became of a registered directive
#'
#' @title Resolve a directive
#' @description Closes a directive with one of five outcomes: `"converted"`
#'   (the R code does the same thing), `"approximated"` (R code was written but
#'   differs in a way named in `detail`), `"not_converted"` (nothing was
#'   written for it), `"refused"` (the converter declined on purpose) or
#'   `"failed"` (the converter tried and hit an error). Every outcome except
#'   `"converted"` needs a `detail` the reader of the report will see.
#'
#' @param ledger A ledger from [new_ledger()].
#' @param id The id given to [ledger_register()].
#' @param status One of `"converted"`, `"approximated"`, `"not_converted"`,
#'   `"refused"`, `"failed"`.
#' @param detail Character string explaining the outcome. Required unless
#'   `status` is `"converted"`.
#' @return The ledger, invisibly.
#' @export
ledger_resolve <- function(ledger, id, status, detail = NULL) {
  .s2r_check_ledger(ledger)
  stopifnot(is.character(id), length(id) == 1L)
  if (is.na(id) || !nzchar(id) || !exists(id, envir = ledger$store, inherits = FALSE)) stop("Directive id '", id, "' is not registered.", call. = FALSE)
  if (!is.character(status) || length(status) != 1L || !status %in% .s2r_statuses) {
    stop("`status` must be one of: ", paste(.s2r_statuses, collapse = ", "), ".", call. = FALSE)
  }
  entry <- get(id, envir = ledger$store, inherits = FALSE)
  if (!identical(entry$status, "unaccounted")) {
    stop("Directive id '", id, "' is already resolved.", call. = FALSE)
  }
  has_detail <- is.character(detail) && length(detail) == 1L && !is.na(detail) && nzchar(trimws(detail))
  if (status != "converted" && !has_detail) {
    stop("A `detail` is required when a directive is ", status, ".", call. = FALSE)
  }
  entry$status <- status
  entry$detail <- if (has_detail) detail else NA_character_
  assign(id, entry, envir = ledger$store)
  invisible(ledger)
}

.s2r_counts <- function(entries) {
  st <- vapply(entries, function(e) e$status, character(1))
  lv <- c(.s2r_statuses, "unaccounted")
  out <- vapply(lv, function(l) sum(st == l), integer(1))
  names(out) <- lv
  out
}

.s2r_overall <- function(counts, rendered, chunk_errors, knit_notes = 0L) {
  total <- sum(counts)
  if (total == 0L) return("empty")
  if (identical(rendered, FALSE)) return("failed")
  if (counts[["converted"]] + counts[["approximated"]] == 0L) return("failed")
  if (is.na(rendered)) return("unrendered")
  short <- total - counts[["converted"]]
  if (short > 0L || chunk_errors > 0L || knit_notes > 0L) return("partial")
  "complete"
}

#' Compute the result of a conversion
#'
#' @title Conversion result
#' @description Derives the overall status from the ledger and from what
#'   happened when the report was rendered. There is no argument that sets
#'   success: `ok` is `TRUE` only for status `"complete"`.
#'
#'   | status | meaning |
#'   |---|---|
#'   | `complete` | every directive converted, report rendered, no failed chunk, no knit-time note |
#'   | `partial` | something was approximated, not converted, refused, failed or unaccounted, a chunk failed while rendering, or a result was noted as not shown or lost while rendering |
#'   | `unrendered` | the document was written but rendering has not been confirmed |
#'   | `failed` | rendering failed, or nothing at all was converted |
#'   | `empty` | the source contained no directive |
#'
#' @param ledger A ledger from [new_ledger()].
#' @param rendered `TRUE` if the report rendered, `FALSE` if rendering failed,
#'   `NA` (default) if it has not been rendered.
#' @param chunk_errors Number of chunks that failed while rendering, from
#'   [read_status_marker()]. Required when `rendered` is `TRUE`: a rendered
#'   report whose failures were not counted is not assumed to have none.
#' @param knit_notes Number of knit-time notes (results not shown, values lost,
#'   errors caught by generated code), from [read_status_marker()]. Required
#'   when `rendered` is `TRUE`, for the same reason.
#' @return A list of class `s2r_result` with `status`, `ok`, `counts`,
#'   `chunk_errors`, `knit_notes`, `rendered`, `tool` and `entries`.
#' @export
conversion_result <- function(ledger, rendered = NA, chunk_errors = NULL, knit_notes = NULL) {
  .s2r_check_ledger(ledger)
  if (!is.logical(rendered) || length(rendered) != 1L) stop("`rendered` must be TRUE, FALSE or NA.", call. = FALSE)
  count_ok <- function(v) is.numeric(v) && length(v) == 1L && !is.na(v) && v >= 0
  if (isTRUE(rendered)) {
    if (!count_ok(chunk_errors)) {
      stop("`chunk_errors` (a count from read_status_marker()) is required when `rendered` is TRUE.", call. = FALSE)
    }
    if (!count_ok(knit_notes)) {
      stop("`knit_notes` (a count from read_status_marker()) is required when `rendered` is TRUE.", call. = FALSE)
    }
  } else {
    if (is.null(chunk_errors)) chunk_errors <- 0L
    if (is.null(knit_notes)) knit_notes <- 0L
    if (!count_ok(chunk_errors) || !count_ok(knit_notes)) {
      stop("`chunk_errors` and `knit_notes` must be single non-negative counts.", call. = FALSE)
    }
  }
  chunk_errors <- as.integer(chunk_errors)
  knit_notes <- as.integer(knit_notes)
  entries <- .s2r_entries(ledger)
  counts <- .s2r_counts(entries)
  status <- .s2r_overall(counts, rendered, chunk_errors, knit_notes)
  structure(
    list(status = status, ok = identical(status, "complete"), counts = counts,
         chunk_errors = chunk_errors, knit_notes = knit_notes, rendered = rendered,
         tool = ledger$tool, entries = entries),
    class = "s2r_result"
  )
}

#' Turn a conversion result into a plain list for JSON
#'
#' @title Serialise a conversion result
#' @description Rebuilds status, `ok` and counts from the entries before
#'   returning them, so a result object edited after the fact cannot report a
#'   success its entries do not support. There is no `success` field: callers
#'   read `status`, or `ok`, which is `TRUE` only for `"complete"`.
#'
#' @param result A result from [conversion_result()].
#' @return A named list: `tool`, `status`, `ok`, `counts`, `chunk_errors`,
#'   `knit_notes`, `rendered`, and `not_converted` (every entry that is not
#'   `converted`).
#' @export
result_to_list <- function(result) {
  if (!inherits(result, "s2r_result")) stop("`result` must come from conversion_result().", call. = FALSE)
  counts <- .s2r_counts(result$entries)
  count <- function(v) {
    if (!is.numeric(v) || length(v) != 1L || is.na(v) || v < 0) stop("The result carries no valid count.", call. = FALSE)
    as.integer(v)
  }
  chunk_errors <- count(result$chunk_errors)
  knit_notes <- count(result$knit_notes)
  status <- .s2r_overall(counts, result$rendered, chunk_errors, knit_notes)
  open <- Filter(function(e) !identical(e$status, "converted"), result$entries)
  list(tool = result$tool, status = status, ok = identical(status, "complete"),
       counts = as.list(counts), chunk_errors = chunk_errors, knit_notes = knit_notes,
       rendered = result$rendered, not_converted = unname(open))
}

#' Write the conversion-status section of the report
#'
#' @title Status section
#' @description Returns Markdown to place near the top of the generated
#'   document: a table of every directive that was not fully converted, with
#'   its outcome and the reason, and a hidden marker (`<div
#'   id="s2r-conversion-status" ...>`) carrying the same counts for programs.
#'   When everything was converted the section says so; it is never omitted, so
#'   its absence in a report means the converter did not follow the contract.
#'   All text taken from the source file is escaped.
#'
#'   The section is written before the report is knitted, so it speaks about
#'   directives only (`data-directives` is `all_converted`, `some_not_converted`,
#'   `none_converted` or `none_found`). Whether the analyses then ran is stated
#'   by the closing chunk of [generate_status_chunks()].
#'
#' @param ledger A ledger from [new_ledger()].
#' @param heading Markdown heading line. Defaults to `"## Conversion status"`.
#' @return A single character string of Markdown.
#' @export
generate_status_section <- function(ledger, heading = "## Conversion status") {
  .s2r_check_ledger(ledger)
  entries <- .s2r_entries(ledger)
  counts <- .s2r_counts(entries)
  total <- sum(counts)
  static <- if (total == 0L) {
    "none_found"
  } else if (counts[["converted"]] + counts[["approximated"]] == 0L) {
    "none_converted"
  } else if (counts[["converted"]] == total) {
    "all_converted"
  } else {
    "some_not_converted"
  }
  marker <- sprintf(
    paste0("<div id=\"s2r-conversion-status\" data-tool=\"%s\" data-directives=\"%s\" data-total=\"%d\" ",
           "data-converted=\"%d\" data-approximated=\"%d\" data-not-converted=\"%d\" data-refused=\"%d\" ",
           "data-failed=\"%d\" data-unaccounted=\"%d\"></div>"),
    esc_html(ledger$tool), static, total, counts[["converted"]], counts[["approximated"]],
    counts[["not_converted"]], counts[["refused"]], counts[["failed"]], counts[["unaccounted"]]
  )
  open <- Filter(function(e) !identical(e$status, "converted"), entries)
  body <- if (total == 0L) {
    "**No directive was found in the source file.** Nothing was converted."
  } else if (length(open) == 0L) {
    sprintf(paste0("All %d of %d directives in the source file were converted to R code. ",
                   "Whether every analysis then ran is stated at the end of this report."), total, total)
  } else {
    label <- c(approximated = "Approximated", not_converted = "Not converted", refused = "Refused",
               failed = "Failed", unaccounted = "Not handled")
    rows <- vapply(open, function(e) {
      why <- if (is.na(e$detail)) "The converter did not record what it did with this directive." else e$detail
      sprintf("| %s | %s | %s | %s |", if (is.na(e$line)) "" else as.character(e$line),
              esc_markdown(e$directive), label[[e$status]], esc_markdown(why))
    }, character(1))
    paste0(
      sprintf("**%d of %d directives in the source file were converted. The %d below were not, ",
              counts[["converted"]], total, length(open)),
      "so results in this report can differ from the original software.**\n\n",
      "| Line | Directive | Outcome | Reason |\n|---|---|---|---|\n",
      paste(rows, collapse = "\n")
    )
  }
  paste0(heading, "\n\n", marker, "\n\n", body, "\n")
}

#' Code that counts failed chunks while the report is knitted
#'
#' @title Knit-time failure counter
#' @description Generated reports knit with `error = TRUE`, so a failed
#'   analysis does not stop the document and rendering returns normally. This
#'   returns two pieces of text that make those failures countable: `setup`, R
#'   code for the setup chunk, and `closing`, a final chunk that writes a
#'   visible summary and a hidden marker (`<div id="s2r-knit-status" ...>`).
#'   Read the marker back with [read_status_marker()].
#'
#'   Two things are counted. Chunks that raise an error are counted through
#'   knitr's error hook. Everything else goes through notes: generated code
#'   that catches its own errors must call `.s2r_knit$note("what failed")` in
#'   the handler (an error caught by `tryCatch()` never reaches knitr), and the
#'   helpers of this package add a note when a table cannot be shown, a model
#'   is shown in a reduced form, or values are lost when text is read as numbers. The
#'   closing chunk lists the notes in the report, escaped, as a Markdown list
#'   (so they survive every output format), and puts back whatever knit record
#'   was in place before the report started.
#'
#'   The code uses knitr and base R only, so the report still knits where this
#'   package is not installed. The closing chunk also checks that the error
#'   hook is still the one installed by the setup code; if a later chunk
#'   replaced it, the marker says so and [read_status_marker()] refuses it.
#'
#' @return A named list with character strings `setup` and `closing`.
#' @export
generate_status_chunks <- function() {
  setup <- paste(
    "# Count failed chunks and noted shortfalls, so a report with failed analyses cannot pass as clean.",
    ".s2r_knit <- new.env()",
    ".s2r_knit$failed <- character(0)",
    ".s2r_knit$notes <- character(0)",
    ".s2r_knit$note <- function(msg) {",
    "  .s2r_knit$notes <- c(.s2r_knit$notes, paste(as.character(msg), collapse = \" \"))",
    "  invisible(NULL)",
    "}",
    ".s2r_knit$previous_record <- getOption(\"stat2rmarkdown.knit_record\")",
    "options(stat2rmarkdown.knit_record = .s2r_knit)",
    "local({",
    "  s2r_old_error_hook <- knitr::knit_hooks$get(\"error\")",
    "  .s2r_knit$hook <- function(x, options) {",
    "    .s2r_knit$failed <- unique(c(.s2r_knit$failed, as.character(options$label)))",
    "    s2r_old_error_hook(x, options)",
    "  }",
    "  knitr::knit_hooks$set(error = .s2r_knit$hook)",
    "})",
    sep = "\n"
  )
  closing <- paste(
    "```{r s2r-knit-status, echo=FALSE, results='asis'}",
    "local({",
    "  esc <- function(s) vapply(s, function(one) {",
    "    cp <- suppressWarnings(utf8ToInt(enc2utf8(one)))",
    "    if (length(cp) == 0L || anyNA(cp)) return(\"(text that cannot be shown)\")",
    "    keep <- (cp >= 48 & cp <= 57) | (cp >= 65 & cp <= 90) | (cp >= 97 & cp <= 122) | cp == 32",
    "    paste(ifelse(keep, intToUtf8(cp, multiple = TRUE), sprintf(\"&#%d;\", cp)), collapse = \"\")",
    "  }, character(1), USE.NAMES = FALSE)",
    "  failed <- gsub(\"[^A-Za-z0-9_.-]\", \"_\", .s2r_knit$failed)",
    "  notes <- .s2r_knit$notes",
    "  intact <- identical(knitr::knit_hooks$get(\"error\"), .s2r_knit$hook)",
    "  cat(sprintf('<div id=\"s2r-knit-status\" data-chunk-errors=\"%d\" data-notes=\"%d\" data-counter=\"%s\" data-failed-chunks=\"%s\"></div>\\n\\n',",
    "              length(failed), length(notes), if (intact) \"intact\" else \"replaced\", paste(failed, collapse = \" \")))",
    "  if (!intact) {",
    "    cat('**The failure counter of this report was replaced while it was produced, so failed analyses may not be counted below.**\\n\\n')",
    "  }",
    "  if (length(failed) > 0L) {",
    "    cat(sprintf('**%d analysis chunk(s) failed while this report was produced: %s. Their results are missing above.**\\n\\n',",
    "                length(failed), paste(failed, collapse = \", \")))",
    "  }",
    "  if (length(notes) > 0L) {",
    "    cat(sprintf('**%d result(s) are missing or incomplete above:**\\n\\n%s\\n\\n',",
    "                length(notes), paste0(\"- \", esc(notes), collapse = \"\\n\")))",
    "  }",
    "  if (intact && length(failed) == 0L && length(notes) == 0L) {",
    "    cat('All analysis chunks ran without error and no result was reported missing.\\n')",
    "  }",
    "  options(stat2rmarkdown.knit_record = .s2r_knit$previous_record)",
    "})",
    "```",
    "",
    sep = "\n"
  )
  list(setup = setup, closing = closing)
}

#' Read the knit-time failure marker from a rendered report
#'
#' @title Read the status marker
#' @description Finds the marker written by the closing chunk of
#'   [generate_status_chunks()] in rendered output and returns the number of
#'   failed chunks and of knit-time notes. A report with no marker raises an
#'   error: a missing count is not a count of zero. So does a report with more
#'   than one marker, and a report whose marker says the counter was replaced
#'   while knitting. The marker is only accepted at the start of a line, where
#'   escaped or echoed text cannot put one.
#'
#' @param x Either the path to a rendered `.html` or `.md` file, or the
#'   rendered text itself.
#' @return A list with `chunk_errors` (integer), `notes` (integer) and
#'   `failed_chunks` (character vector of chunk labels).
#' @export
read_status_marker <- function(x) {
  stopifnot(is.character(x), length(x) >= 1L)
  txt <- if (length(x) == 1L && !grepl("[<\n]", x) && file.exists(x)) {
    paste(readLines(x, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  } else {
    paste(x, collapse = "\n")
  }
  txt <- gsub("\r", "", txt, fixed = TRUE)
  m <- regmatches(txt, gregexpr(
    # pandoc wraps a long tag, so the attributes may be separated by a line break
    paste0("(?m)^<div id=\"s2r-knit-status\"\\s+data-chunk-errors=\"[0-9]+\"\\s+data-notes=\"[0-9]+\"\\s+",
           "data-counter=\"(intact|replaced)\"\\s+data-failed-chunks(=\"[A-Za-z0-9_. -]*\")?\\s*>"),
    txt, perl = TRUE))[[1]]
  m <- gsub("\\s+", " ", m)
  if (length(m) == 0L) {
    stop("No knit-status marker found: the report was not produced with generate_status_chunks(), ",
         "or rendering stopped before its last chunk.", call. = FALSE)
  }
  if (length(m) > 1L) {
    stop("More than one knit-status marker found (", length(m), "); the count cannot be trusted.", call. = FALSE)
  }
  if (grepl("data-counter=\"replaced\"", m, fixed = TRUE)) {
    stop("The failure counter was replaced while the report was knitted; the count cannot be trusted.", call. = FALSE)
  }
  n <- as.integer(sub(".*data-chunk-errors=\"([0-9]+)\".*", "\\1", m))
  notes <- as.integer(sub(".*data-notes=\"([0-9]+)\".*", "\\1", m))
  labels <- if (grepl("data-failed-chunks=\"", m, fixed = TRUE)) {
    sub(".*data-failed-chunks=\"([^\"]*)\".*", "\\1", m)
  } else {
    ""
  }
  labels <- if (nzchar(labels)) strsplit(labels, " ", fixed = TRUE)[[1]] else character(0)
  list(chunk_errors = n, notes = notes, failed_chunks = labels)
}

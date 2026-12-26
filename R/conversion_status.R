# conversion_status.R
# What became of each directive of an SPSS syntax file.
#
# The generic record (new_ledger(), ledger_register(), ledger_resolve(),
# conversion_result(), the status section and the knit-time counter) is in
# status.R. This file holds the SPSS-specific part: it walks the parsed commands
# next to the converter's results and says, for each command and for each
# subcommand of a procedure, whether the R code in the report does the same
# thing. A report reads as complete only when every one of them does.
#
# Three rules keep it honest:
#   1. A command the parser read is registered before anything is known about
#      it, so one that no rule below recognises is reported as "not handled"
#      and cannot disappear.
#   2. "Converted" is the last answer, reached only when no rule found a
#      difference. A subcommand counts as converted only when it is in the
#      table of subcommands the converter reads (.S2R_SPSS_READ) or equals the
#      SPSS default the R code already follows (.S2R_SPSS_DEFAULT).
#   3. Commands that change neither a computed value nor what is shown
#      (.S2R_SPSS_NO_OUTPUT) are not registered at all. Labels and formats set
#      in the syntax are in that list: they change the text of a table, never a
#      number.

# Commands that compute nothing and show nothing.
.S2R_SPSS_NO_OUTPUT <- c(
  "SAVE", "SAVE OUTFILE", "SET", "PRESERVE", "RESTORE", "DISPLAY", "FORMATS",
  "VARIABLE LABELS", "VALUE LABELS", "ADD VALUE LABELS", "EXECUTE", "TITLE",
  "SUBTITLE", "OUTPUT", "CD", "ECHO", "SHOW", "DOCUMENT", "FILE", "OMS",
  "OMSEND", "CACHE", "VARIABLE", "NUMERIC", "PAGE", "NEW FILE", "ERASE"
)

# Keywords that only close a block; the opening command carries the entry.
.S2R_SPSS_CLOSERS <- c(
  "END IF", "END REPEAT", "END LOOP", "END MATRIX", "END DEFINE", "!ENDDEFINE",
  "END INPUT PROGRAM", "END DATA"
)

# Commands the converter leaves out on purpose, with what the reader loses.
.S2R_SPSS_LEFT_OUT <- list(
  "TEMPORARY" = paste(
    "TEMPORARY is not applied: the transformations that follow it stay in",
    "effect for every later analysis, not only for the next one."),
  "DO REPEAT" = paste(
    "The loop is not expanded: the commands between DO REPEAT and END REPEAT",
    "are run once, as written, with the stand-in names."),
  "RENAME VARIABLES" = "Variables are not renamed, so later commands that use the new names fail.",
  "AUTORECODE" = "The recoded variable is not created.",
  "CASESTOVARS" = "The data are not restructured.",
  "VARSTOCASES" = "The data are not restructured.",
  "MATCH FILES" = "The files are not merged; the rows or columns it would add are missing.",
  "ADD FILES" = "The files are not merged; the rows it would add are missing.",
  "UPDATE" = "The files are not merged.",
  "GRAPH" = "The chart is not drawn.",
  "GGRAPH" = "The chart is not drawn.",
  "PRINT" = "The listing is not produced.",
  "LIST" = "The listing is not produced.",
  "WRITE" = "The listing is not produced.",
  "INPUT PROGRAM" = "Data defined inside the syntax are not read.",
  "BEGIN DATA" = "Data defined inside the syntax are not read.",
  "DEFINE" = "Macros are not expanded.",
  "MIXED" = "No mixed model is fitted; the section for this command is empty."
)

# Subcommands the converter reads, per procedure. A subcommand that is not
# listed here (and is not a default below) is reported as not converted.
# Evidence for each entry: the keyword is read in parse_sps.R (extract_variables)
# or in syntax_converter.R (.spss_has_sub / .spss_sub_has and the option helpers).
.S2R_SPSS_READ <- list(
  "DESCRIPTIVES" = c("VARIABLES", "STATISTICS", "SAVE"),
  "FREQUENCIES" = c("VARIABLES", "STATISTICS", "FORMAT", "HISTOGRAM", "BARCHART", "PIECHART"),
  "RELIABILITY" = c("VARIABLES"),
  "CORRELATIONS" = c("VARIABLES"),
  "PARTIAL CORR" = c("VARIABLES"),
  "T-TEST" = c("GROUPS", "VARIABLES", "PAIRS", "TESTVAL"),
  "ONEWAY" = character(0),
  "GLM" = c("WSFACTOR"),
  "UNIANOVA" = character(0),
  "ANOVA" = character(0),
  "REGRESSION" = c("DEPENDENT", "METHOD", "STATISTICS", "MISSING", "RESIDUALS", "CASEWISE",
                   "DESCRIPTIVES", "PARTIALPLOT", "SAVE", "VARIABLES"),
  "LOGISTIC REGRESSION" = c("VARIABLES", "METHOD", "CONTRAST", "CATEGORICAL", "PRINT"),
  "CROSSTABS" = c("TABLES"),
  "MEANS" = c("TABLES"),
  "EXAMINE" = c("VARIABLES", "PLOT"),
  "FACTOR" = c("VARIABLES")
)

# Subcommand texts that ask for what the R code does anyway (the SPSS default).
# Matched against the subcommand in upper case with blanks squeezed out around
# "=", "(" and ")".
.S2R_SPSS_DEFAULT <- list(
  "T-TEST" = c("^MISSING=ANALYSIS$", "^CRITERIA=CIN?\\(0?\\.950*\\)$", "^CRITERIA=CIN?\\(95\\)$"),
  "ONEWAY" = c("^MISSING(=| )ANALYSIS$"),
  "CORRELATIONS" = c("^MISSING=PAIRWISE$", "^PRINT=TWOTAIL( NOSIG)?$", "^PRINT=NOSIG$"),
  "RELIABILITY" = c("^SCALE\\([^)]*\\)=ALL$", "^MODEL=ALPHA$"),
  "MEANS" = c("^CELLS=MEAN COUNT STDDEV$"),
  "FREQUENCIES" = c("^ORDER=ANALYSIS$"),
  "CROSSTABS" = c("^FORMAT=AVALUE TABLES$", "^COUNT ROUND CELL$", "^CELLS=COUNT$"),
  "REGRESSION" = c("^CRITERIA=PIN\\(0?\\.05\\) POUT\\(0?\\.10?\\)$", "^NOORIGIN$"),
  "GLM" = c("^METHOD=SSTYPE\\(3\\)$", "^INTERCEPT=INCLUDE$", "^CRITERIA=ALPHA\\(0?\\.05\\)$"),
  "UNIANOVA" = c("^METHOD=SSTYPE\\(3\\)$", "^INTERCEPT=INCLUDE$", "^CRITERIA=ALPHA\\(0?\\.05\\)$"),
  "EXAMINE" = c("^NOTOTAL$", "^CINTERVAL 95$", "^STATISTICS(=| )DESCRIPTIVES$")
)

# Procedures whose subcommands are read by the converter in ways this table does
# not list one by one. They are reported as approximated when they carry any
# subcommand, so they cannot read as fully converted on an unchecked option.
.S2R_SPSS_UNTABLED <- c("MANOVA", "NPAR TESTS", "ROC", "QUICK CLUSTER", "RANK", "PROCESS",
                        "NONPAR CORR", "CLUSTER", "GENLIN")

# One line of a command, short enough for a table cell.
.s2r_spss_directive_text <- function(raw, max_chars = 140L) {
  x <- trimws(gsub("[[:space:]]+", " ", paste(as.character(raw %||% ""), collapse = " ")))
  if (!nzchar(x)) return("(empty command)")
  if (nchar(x) > max_chars) x <- paste0(substr(x, 1L, max_chars - 3L), "...")
  x
}

# Split a command at the "/" that start a subcommand: outside quotes and outside
# parentheses. The first piece is the command itself. Returns character().
.s2r_spss_split_subcommands <- function(raw) {
  x <- paste(as.character(raw %||% ""), collapse = " ")
  if (!nzchar(x)) return(character(0))
  ch <- strsplit(x, "", fixed = TRUE)[[1]]
  quote <- ""
  depth <- 0L
  cuts <- integer(0)
  for (k in seq_along(ch)) {
    c1 <- ch[[k]]
    if (nzchar(quote)) {
      if (identical(c1, quote)) quote <- ""
    } else if (c1 == "'" || c1 == "\"") {
      quote <- c1
    } else if (c1 == "(") {
      depth <- depth + 1L
    } else if (c1 == ")") {
      depth <- max(0L, depth - 1L)
    } else if (c1 == "/" && depth == 0L) {
      # "/*" starts a comment, not a subcommand
      if (k < length(ch) && identical(ch[[k + 1L]], "*")) next
      cuts <- c(cuts, k)
    }
  }
  if (!length(cuts)) return(x)
  starts <- c(1L, cuts + 1L)
  ends <- c(cuts - 1L, length(ch))
  trimws(substring(x, starts, ends))
}

.s2r_spss_norm_sub <- function(piece) {
  x <- toupper(trimws(gsub("[[:space:]]+", " ", piece)))
  x <- gsub("\\s*=\\s*", "=", x)
  x <- gsub("\\s*\\(\\s*", "(", x)
  x <- gsub("\\s*\\)", ")", x)
  x
}

# TRUE when the keyword written in the syntax is one of `words`, in full. SPSS
# accepts a keyword cut to three letters (/TESTV=18), but the converter reads
# only the full word, so an abbreviated subcommand is reported as not read.
.s2r_spss_kw_in <- function(kw, words) {
  if (!nzchar(kw) || !length(words)) return(FALSE)
  kw %in% words
}

# Numeric codes named in a command: single numbers, and (lo, hi) of each
# "lo THRU hi" range (LO / HI become -Inf / Inf). Quoted strings are left out.
.s2r_spss_numbers_in <- function(raw) {
  x <- toupper(paste(as.character(raw %||% ""), collapse = " "))
  x <- gsub("'[^']*'|\"[^\"]*\"", " ", x)
  num <- "[-+]?(?:[0-9]+[.]?[0-9]*|[.][0-9]+)(?:E[-+]?[0-9]+)?"
  rng <- regmatches(x, gregexpr(paste0("(?<![A-Z0-9_.$#@])(", num, "|LO|LOWEST)\\s+THRU\\s+(", num, "|HI|HIGHEST)(?![A-Z0-9_$#@])"),
                                x, perl = TRUE))[[1]]
  ranges <- lapply(rng, function(r) {
    ends <- strsplit(r, "\\s+THRU\\s+", perl = TRUE)[[1]]
    lo <- if (ends[[1]] %in% c("LO", "LOWEST")) -Inf else suppressWarnings(as.numeric(ends[[1]]))
    hi <- if (ends[[2]] %in% c("HI", "HIGHEST")) Inf else suppressWarnings(as.numeric(ends[[2]]))
    c(lo, hi)
  })
  singles <- regmatches(x, gregexpr(paste0("(?<![A-Z0-9_.$#@])", num, "(?![A-Z0-9_$#@])"), x, perl = TRUE))[[1]]
  list(values = suppressWarnings(as.numeric(singles)), ranges = ranges)
}

# TRUE when a command that names `var` also names one of the codes declared
# missing for it (as a value or inside a THRU range).
.s2r_spss_names_declared_code <- function(raw, var, codes) {
  up <- toupper(paste(as.character(raw %||% ""), collapse = " "))
  if (!grepl(paste0("(?<![A-Z0-9_.$#@])\\Q", toupper(var), "\\E(?![A-Z0-9_.$#@])"), up, perl = TRUE)) return(FALSE)
  declared <- c(codes$values, codes$range)
  dr <- codes$range
  nums <- .s2r_spss_numbers_in(raw)
  hit <- function(v) {
    any(nums$values == v, na.rm = TRUE) ||
      any(vapply(nums$ranges, function(r) isTRUE(v >= r[[1]] && v <= r[[2]]), logical(1)))
  }
  if (any(vapply(codes$values, hit, logical(1)))) return(TRUE)
  if (length(dr) == 2L) {
    if (any(nums$values >= dr[[1]] & nums$values <= dr[[2]], na.rm = TRUE)) return(TRUE)
    if (any(vapply(nums$ranges, function(r) isTRUE(r[[1]] <= dr[[2]] && r[[2]] >= dr[[1]]), logical(1)))) return(TRUE)
  }
  FALSE
}

# The subcommands of a procedure that the report does not follow.
# Returns a list of list(text=, detail=).
.s2r_spss_unread_subcommands <- function(ct, raw, has_with = FALSE) {
  pieces <- .s2r_spss_split_subcommands(raw)
  if (length(pieces) <= 1L) return(list())
  subs <- pieces[-1L]
  subs <- subs[nzchar(subs)]
  read <- .S2R_SPSS_READ[[ct]]
  if (identical(ct, "CORRELATIONS") && isTRUE(has_with)) read <- c(read, "MISSING", "PRINT")
  defaults <- .S2R_SPSS_DEFAULT[[ct]] %||% character(0)
  out <- list()
  # a subcommand may already be written in the command head (MEANS TABLES=...)
  head_up <- .s2r_spss_norm_sub(pieces[[1L]])
  seen <- as.character(read[vapply(read, function(k) grepl(paste0("(^| )", k, "="), head_up), logical(1))])
  for (s in subs) {
    norm <- .s2r_spss_norm_sub(s)
    kw <- if (grepl("^[A-Z]", norm)) sub("^([A-Z][A-Z_-]*).*$", "\\1", norm) else ""
    is_read <- .s2r_spss_kw_in(kw, read)
    # jmv::linReg deletes listwise only: any other /MISSING changes the N.
    if (is_read && identical(ct, "REGRESSION") && identical(kw, "MISSING") &&
        !grepl("^MISSING(=| )LISTWISE$", norm)) {
      is_read <- FALSE
    }
    # A subcommand given twice (MEANS /TABLES=.. /TABLES=..): only the first
    # is read. REGRESSION /METHOD blocks are read one after the other.
    if (is_read && kw %in% seen && !(identical(ct, "REGRESSION") && identical(kw, "METHOD"))) {
      out[[length(out) + 1L]] <- list(
        text = paste0(ct, " ... /", .s2r_spss_directive_text(s, 100L)),
        detail = paste(
          "This subcommand appears more than once in the command. Only its first",
          "appearance is read, so what this one asks for is missing."))
      next
    }
    seen <- c(seen, kw)
    if (is_read) next
    if (length(defaults) && any(vapply(defaults, function(p) grepl(p, norm, perl = TRUE), logical(1)))) next
    out[[length(out) + 1L]] <- list(
      text = paste0(ct, " ... /", .s2r_spss_directive_text(s, 100L)),
      detail = paste(
        "This subcommand is not read by the converter. The R code for the command",
        "does not follow it, so what it asks for is missing or differs."))
  }
  out
}

.s2r_spss_parses <- function(code) {
  code <- paste(as.character(code %||% ""), collapse = "\n")
  n <- tryCatch(length(parse(text = code, keep.source = FALSE)), error = function(e) NA_integer_)
  n
}

# Decide the outcome of one command. Returns list(status=, detail=).
.s2r_spss_outcome <- function(ct, pc, res, st) {
  raw <- paste(as.character(pc$raw %||% ""), collapse = " ")
  up <- toupper(raw)
  ty <- paste(as.character(res$analysis_type %||% ""), collapse = " ")
  out <- function(status, detail = NULL) list(status = status, detail = detail)

  if (grepl("^Unsupported: (MATRIX|DEFINE)", ty)) {
    return(out("not_converted", "MATRIX and DEFINE blocks are not converted; nothing is computed for this line."))
  }
  if (!is.null(res$error) || grepl("^Error:", ty)) {
    return(out("failed", paste0("The converter stopped on this command: ",
                               .s2r_spss_directive_text(res$error %||% "unknown error", 200L))))
  }
  if (ct %in% c("DO IF", "ELSE IF", "ELSE")) {
    return(out("not_converted", paste(
      "The condition is not applied: the commands between DO IF and END IF are",
      "run for every case, and where two branches set the same variable the last one wins.")))
  }
  if (ct %in% c("LOOP", "VECTOR")) {
    return(out("not_converted", "Loops and vectors are not converted."))
  }
  if (ct %in% names(.S2R_SPSS_LEFT_OUT)) {
    return(out("not_converted", .S2R_SPSS_LEFT_OUT[[ct]]))
  }
  if (identical(ct, "WEIGHT")) {
    if (grepl("^\\s*WEIGHT\\s+OFF\\b", up, perl = TRUE)) return(out("converted"))
    return(out("not_converted", paste(
      "Case weights are not applied: every analysis after this line is computed",
      "unweighted, so its N, means and tests differ from the SPSS output.")))
  }
  if (identical(ct, "SPLIT FILE")) {
    if (isTRUE(pc$variables$split_off) || grepl("^\\s*SPLIT\\s+FILE\\s+OFF\\b", up, perl = TRUE)) {
      return(out("converted"))
    }
    return(out("not_converted", paste(
      "Analyses are not split by group: every analysis after this line is",
      "computed on all cases together, not once per group.")))
  }
  if (identical(ct, "DATASET") && grepl("^\\s*DATASET\\s+(COPY|DECLARE)\\b", up, perl = TRUE)) {
    return(out("not_converted", "The dataset copy is not created."))
  }
  if (isTRUE(res$unsupported) || grepl("^Unsupported:", ty)) {
    return(out("not_converted", "There is no converter for this command; nothing is computed for it."))
  }
  if (grepl("unresolved variable range", ty, fixed = TRUE)) {
    return(out("not_converted", "The variable range (a TO b) could not be expanded from the data file, so the analysis was skipped."))
  }
  if (identical(ct, "FILTER")) {
    # FILTER is applied per analysis from the parser's annotation
    # (annotate_filter_state()), so its own R code may be a comment.
    if (.s2r_spss_parses(res$r_code) %in% 0L && grepl("Could not parse", paste(res$r_code, collapse = " "), fixed = TRUE)) {
      return(out("not_converted", "The converter could not read this FILTER command; no case is filtered."))
    }
    return(out("converted"))
  }
  if (isTRUE(res$skip)) {
    # a command the converter skips and none of the rules above names
    if (ct %in% c("GET FILE", "GET DATA", "IMPORT") && !is.null(st$data_files)) {
      # The command names a data file. The report follows it only when that
      # file is one of the files it can read; otherwise its numbers come from
      # other data than the syntax asks for.
      ref <- .spss_dataset_file_ref(paste(as.character(pc$raw %||% ""), collapse = " "))
      have <- st$data_files
      used <- if (length(have)) {
        paste0("The report reads ", paste0("'", have, "'", collapse = ", "),
               " instead, so its numbers may come from other data than the syntax asks for.")
      } else {
        "No data file was given, so the report has no data to analyse."
      }
      if (is.na(ref)) {
        return(out("approximated", paste0(
          "The converter could not read which data file this command names. ",
          if (length(have)) paste0("The report reads ", paste0("'", have, "'", collapse = ", "),
                                   "; check that it is the data the syntax was written for.")
          else "No data file was given, so the report has no data to analyse.")))
      }
      if (!(tolower(ref) %in% tolower(have))) {
        return(out("not_converted", paste0(
          "The data file this command names ('", ref, "') is not among the data files given. ", used)))
      }
      return(out("converted"))
    }
    if (ct %in% c("GET FILE", "GET DATA", "USE ALL", "DATASET")) return(out("converted"))
    return(out("not_converted", "The converter skips this command; nothing is computed for it."))
  }
  if (!is.null(res$conv_status) && !identical(res$conv_status, "converted")) {
    return(out(res$conv_status, res$conv_detail))
  }
  n_expr <- .s2r_spss_parses(res$r_code)
  if (is.na(n_expr)) {
    return(out("failed", "The R code written for this command is not valid R, so it cannot run."))
  }
  if (n_expr == 0L) {
    return(out("not_converted", "The converter could not read this command; no R code was written for it."))
  }
  if (st$block_depth > 0L) {
    return(out("approximated", paste(
      "This command is inside a DO IF, DO REPEAT or LOOP block that is not",
      "converted, so it is applied once to every case.")))
  }
  if (identical(ct, "MISSING VALUES")) {
    hit <- intersect(normalize_spss_names(as.character(res$variables %||% character(0))), st$declared)
    if (length(hit)) {
      return(out("approximated", paste0(
        "The data file already declares missing values for ", paste(hit, collapse = ", "),
        ". SPSS replaces that declaration by this one; the report applies both, so a ",
        "value the file declared missing stays missing even if this command no longer lists it.")))
    }
  }
  if (identical(ct, "AGGREGATE") && grepl("OUTFILE\\s*=\\s*\\*", up, perl = TRUE) &&
      !grepl("MODE\\s*=\\s*ADDVARIABLES", up, perl = TRUE)) {
    return(out("approximated", paste(
      "SPSS replaces the data by one row per group here. The report adds the",
      "group values to the case-level data instead, so later analyses run on cases, not on groups.")))
  }
  if (identical(ct, "CROSSTABS")) {
    pieces <- .s2r_spss_split_subcommands(raw)
    pieces[[1L]] <- sub("(?is)^\\s*CROSSTABS?\\s*", "", pieces[[1L]], perl = TRUE)
    specs <- pieces[grepl("\\bBY\\b", pieces, ignore.case = TRUE, perl = TRUE)]
    specs <- sub("(?is)^\\s*(TABLES|VARIABLES)\\s*=?\\s*", "", specs, perl = TRUE)
    n_side <- integer(0)
    n_by <- 0L
    if (length(specs)) {
      sides <- strsplit(specs[[1L]], "(?i)\\bBY\\b", perl = TRUE)[[1]]
      n_by <- length(sides)
      n_side <- vapply(sides, function(s) length(strsplit(trimws(s), "[,[:space:]]+")[[1]]), integer(1))
    }
    if (length(specs) != 1L || n_by > 2L || any(n_side > 1L)) {
      return(out("approximated", paste(
        "Only the first row variable by the first column variable is tabulated;",
        "further variables and layers are left out.")))
    }
  }
  if (ct %in% c("GLM", "UNIANOVA", "ANOVA") && length(pc$variables$dependent) > 1L &&
      is.null(pc$variables$ws_factors)) {
    return(out("approximated", "Several dependent variables were given; the model is fitted for the first one only."))
  }
  code_txt <- paste(as.character(res$r_code %||% ""), collapse = "\n")
  if (grepl("# NOTE [SPSS]", code_txt, fixed = TRUE)) {
    note <- sub("(?s).*?# NOTE \\[SPSS\\]:?\\s*", "", code_txt, perl = TRUE)
    note <- trimws(gsub("\\s*\n#\\s*", " ", strsplit(note, "\n(?!#)", perl = TRUE)[[1]][[1]]))
    return(out("approximated", paste0(
      "The converter marked a difference from SPSS in the code of this command: ",
      .s2r_spss_directive_text(note, 260L))))
  }
  if (identical(ct, "MISSING VALUES")) {
    again <- intersect(normalize_spss_names(as.character(res$variables %||% character(0))), st$script_missing)
    if (length(again)) {
      return(out("approximated", paste0(
        "An earlier MISSING VALUES command in this script already declared missing values for ",
        paste(again, collapse = ", "), ". SPSS replaces that declaration by this one; the report applies both.")))
    }
  }
  if (isTRUE(res$is_transformation) || ct %in% c("SELECT IF", "IF", "COMPUTE", "RECODE", "COUNT")) {
    for (v in names(st$codes)) {
      if (!identical(ct, "MISSING VALUES") && .s2r_spss_names_declared_code(raw, v, st$codes[[v]])) {
        return(out("approximated", paste0(
          "This command names a value that is declared missing for ", v, ". The report has",
          " already made that value missing, so the command does not see it; SPSS does.")))
      }
    }
    if (length(c(st$declared, st$script_missing)) && grepl("\\bSYSMIS\\s*\\(", up, perl = TRUE)) {
      sys_arg <- regmatches(up, gregexpr("\\bSYSMIS\\s*\\(\\s*([A-Z_$#@][A-Z0-9_.$#@]*)", up, perl = TRUE))[[1]]
      sys_var <- normalize_spss_names(sub("^SYSMIS\\s*\\(\\s*", "", sys_arg, perl = TRUE))
      if (any(sys_var %in% c(st$declared, st$script_missing))) {
        return(out("approximated", paste(
          "SYSMIS() is true in the report for values declared missing as well; in SPSS it is",
          "true for system-missing values only.")))
      }
    }
  }
  if (isTRUE(res$is_transformation) && ct %in% c("AGGREGATE", "DESCRIPTIVES", "RANK") &&
      length(pc$filter_var) && nzchar(paste(as.character(pc$filter_var), collapse = ""))) {
    return(out("approximated", paste(
      "A FILTER is in effect here. The report computes this command on all cases;",
      "SPSS computes it on the filtered cases only.")))
  }
  if (identical(ct, "RECODE") && grepl("\\(\\s*CONVERT\\s*\\)", up, perl = TRUE)) {
    return(out("approximated", paste(
      "(CONVERT) is not applied: string values that are numbers are not converted,",
      "so they stay missing in the new variable.")))
  }
  if (ct %in% c("MEANS", "EXAMINE")) {
    by_parts <- strsplit(.s2r_spss_split_subcommands(raw)[[1L]], "(?i)\\bBY\\b", perl = TRUE)[[1]]
    n_by <- length(by_parts) - 1L
    many <- n_by >= 1L && any(vapply(by_parts[-1L], function(b)
      length(strsplit(trimws(b), "[,[:space:]]+")[[1]]) > 1L, logical(1)))
    if (n_by > 1L || many) {
      return(out("approximated", paste(
        "Several grouping variables were given. The report shows the cells of all of",
        "them crossed; SPSS prints one table per variable of a BY list, and subtotals for layers.")))
    }
  }
  if (identical(ct, "EXAMINE")) {
    head_vars <- sub("(?is)^\\s*EXAMINE\\s*(VARIABLES\\s*=?)?\\s*", "", .s2r_spss_split_subcommands(raw)[[1L]], perl = TRUE)
    head_vars <- strsplit(head_vars, "(?i)\\bBY\\b", perl = TRUE)[[1]]
    n_dep <- length(strsplit(trimws(head_vars[[1L]]), "[,[:space:]]+")[[1]])
    if (n_dep > 1L || length(head_vars) > 1L) {
      return(out("approximated", paste(
        "SPSS leaves out a case that is missing on any of the listed variables (listwise);",
        "the report uses every valid value of each variable, so N can differ when values are missing.")))
    }
  }
  if (identical(ct, "FACTOR")) {
    return(out("approximated", paste(
      "The report always extracts principal components with varimax rotation, on",
      "correlations computed pairwise; SPSS leaves out incomplete cases listwise by default.")))
  }
  if (identical(ct, "T-TEST") && grepl("\\bPAIRS\\b", up, perl = TRUE) && grepl("\\bWITH\\b", up, perl = TRUE) &&
      !grepl("\\(\\s*PAIRED\\s*\\)", up, perl = TRUE)) {
    pr <- sub("(?s).*\\bPAIRS\\s*=?\\s*", "", .s2r_spss_split_subcommands(up), perl = TRUE)
    pr <- pr[grepl("\\bWITH\\b", pr, perl = TRUE)]
    sides <- if (length(pr)) strsplit(pr[[1L]], "\\bWITH\\b", perl = TRUE)[[1]] else character(0)
    n_side <- vapply(sides, function(x) length(strsplit(trimws(x), "[,[:space:]]+")[[1]]), integer(1))
    if (length(n_side) == 2L && any(n_side > 1L)) {
      return(out("approximated", paste(
        "Without (PAIRED), SPSS tests every variable before WITH against every variable",
        "after it; the report pairs them in order (first with first, second with second).")))
    }
  }
  if (identical(ct, "LOGISTIC REGRESSION") && grepl("/\\s*CATEGORICAL\\b", up, perl = TRUE) &&
      !grepl("INDICATOR\\s*\\(\\s*1\\s*\\)", up, perl = TRUE)) {
    return(out("approximated", paste(
      "For a categorical predictor SPSS uses the last category as the reference unless",
      "the contrast says otherwise; the report uses the first, so the sign of B and Exp(B) differ.")))
  }
  if (identical(ct, "RECODE") && length(.s2r_spss_split_subcommands(raw)) > 1L) {
    return(out("not_converted", paste(
      "This RECODE has several specifications separated by \"/\". The report",
      "recodes only the first variable list, with the value rules of every",
      "specification together, so its result differs from SPSS.")))
  }
  if (ct %in% .S2R_SPSS_UNTABLED && length(.s2r_spss_split_subcommands(raw)) > 1L) {
    return(out("approximated", paste(
      "The subcommands of this command are not checked one by one by this version",
      "of the converter; compare the result with the SPSS output.")))
  }
  if (isTRUE(res$is_transformation) && st$seen_analysis) {
    changes_existing <- switch(ct,
      "SELECT IF" = TRUE, "MISSING VALUES" = TRUE, "AGGREGATE" = TRUE,
      "RECODE" = length(pc$variables$target_vars) == 0L ||
        any(normalize_spss_names(pc$variables$target_vars) %in% st$known),
      "COMPUTE" = , "IF" = , "COUNT" = {
        tg <- pc$variables$target
        is.null(tg) || !length(tg) || any(normalize_spss_names(tg) %in% st$known)
      },
      FALSE)
    if (isTRUE(changes_existing)) {
      return(out("approximated", paste(
        "In this report every transformation runs before every analysis. The",
        "analyses written above this line in the syntax are therefore computed",
        "after it, on the changed data.")))
    }
  }
  out("converted")
}

#' Record what became of every directive of an SPSS syntax file
#'
#' @title Conversion ledger for an SPSS script
#' @description Builds the status record of one conversion: an entry for each
#'   command the parser read (except commands that change neither a number nor
#'   what is shown, such as `SAVE` or `VARIABLE LABELS`) and for each
#'   subcommand of a procedure that the converter does not read. Pass the
#'   result to [generate_status_section()] and [conversion_result()].
#'
#'   A command with no converter result stays unaccounted and is reported as
#'   "not handled".
#'
#' @param parsed_syntax List of parsed commands from [parse_sps()].
#' @param converted_code List of results from [convert_all_commands()].
#' @param var_names Optional character vector of the variable names in the
#'   data file. Used to tell a transformation that creates a new variable from
#'   one that changes an existing one.
#' @param declared_missing Optional character vector of the variables for
#'   which the data file itself declares user-missing values. A `MISSING
#'   VALUES` command on one of them is reported as approximated, because the
#'   report cannot take the file's declaration back.
#' @param data_files Optional character vector of the names of the data
#'   files the report can read. When given, a `GET FILE`, `GET DATA` or
#'   `IMPORT` command that names another file is reported as not converted,
#'   because the report then uses other data than the syntax asks for. `NULL`
#'   (the default) means the caller does not say, and these commands are not
#'   checked.
#' @return A ledger (see [new_ledger()]).
#' @export
#' @examples
#' \dontrun{
#' parsed <- parse_sps("analysis.sps")
#' converted <- convert_all_commands(parsed, parse_sav("data.sav"))
#' led <- spss_conversion_ledger(parsed, converted)
#' conversion_result(led)$status
#' }
spss_conversion_ledger <- function(parsed_syntax, converted_code, var_names = NULL,
                                   declared_missing = NULL, data_files = NULL) {
  led <- new_ledger("spss2rmarkdown")
  st <- new.env(parent = emptyenv())
  st$seen_analysis <- FALSE
  st$block_depth <- 0L
  st$known <- normalize_spss_names(as.character(var_names %||% character(0)))
  st$declared <- normalize_spss_names(as.character(declared_missing %||% character(0)))
  st$script_missing <- character(0)
  st$codes <- list()
  st$data_files <- if (is.null(data_files)) NULL else basename(gsub("\\\\", "/", as.character(data_files)))
  file_codes <- attr(declared_missing, "codes")
  if (is.list(file_codes) && length(file_codes)) {
    names(file_codes) <- normalize_spss_names(names(file_codes))
    st$codes <- file_codes
  }

  by_order <- vector("list", length(parsed_syntax))
  loose <- list()
  for (r in converted_code) {
    o <- r$order
    if (is.numeric(o) && length(o) == 1L && !is.na(o) && o >= 1 && o <= length(parsed_syntax)) {
      by_order[[as.integer(o)]] <- r
    } else {
      loose[[length(loose) + 1L]] <- r
    }
  }

  for (i in seq_along(parsed_syntax)) {
    pc <- parsed_syntax[[i]]
    ct <- toupper(trimws(paste(as.character(unname(pc$command_type) %||% ""), collapse = " ")))
    res <- by_order[[i]]
    if (ct %in% .S2R_SPSS_CLOSERS || grepl("^!ENDDEFINE", ct)) {
      if (ct %in% c("END IF", "END REPEAT", "END LOOP")) st$block_depth <- max(0L, st$block_depth - 1L)
      next
    }
    if (ct %in% .S2R_SPSS_NO_OUTPUT) next
    id <- sprintf("c%04d", i)
    line <- pc$line %||% NA_integer_
    ledger_register(led, id, .s2r_spss_directive_text(pc$raw), line = line)
    if (!is.null(res)) {
      o <- .s2r_spss_outcome(ct, pc, res, st)
      ledger_resolve(led, id, o$status, o$detail)
      is_analysis <- !isTRUE(res$is_transformation) && !isTRUE(res$skip) &&
        !grepl("^(Unsupported|Error):", paste(as.character(res$analysis_type %||% ""), collapse = " "))
      if (is_analysis) {
        if (ct %in% names(.S2R_SPSS_READ)) {
          has_with <- grepl("\\bWITH\\b", toupper(paste(as.character(pc$raw %||% ""), collapse = " ")), perl = TRUE)
          unread <- .s2r_spss_unread_subcommands(ct, pc$raw, has_with = has_with)
          for (k in seq_along(unread)) {
            sid <- sprintf("%ss%02d", id, k)
            ledger_register(led, sid, unread[[k]]$text, line = line)
            ledger_resolve(led, sid, "not_converted", unread[[k]]$detail)
          }
        }
        st$seen_analysis <- TRUE
      }
    }
    if (ct %in% c("DO IF", "DO REPEAT", "LOOP")) st$block_depth <- st$block_depth + 1L
    if (identical(ct, "MISSING VALUES") && !is.null(res)) {
      mv <- normalize_spss_names(as.character(res$variables %||% character(0)))
      nums <- .s2r_spss_numbers_in(sub("(?is)^\\s*MISSING\\s+VALUES?\\s*", "", paste(as.character(pc$raw %||% ""), collapse = " "), perl = TRUE))
      for (v in mv) {
        old <- st$codes[[v]] %||% list(values = numeric(0), range = numeric(0))
        rng <- if (length(nums$ranges)) nums$ranges[[1L]] else old$range
        st$codes[[v]] <- list(values = unique(c(old$values, nums$values)), range = rng)
      }
      st$script_missing <- unique(c(st$script_missing, mv))
    }
    tg <- c(pc$variables$target, pc$variables$target_vars)
    if (length(tg)) st$known <- unique(c(st$known, normalize_spss_names(as.character(tg))))
  }

  # Results that belong to no parsed command (a caller that built the list by hand).
  for (k in seq_along(loose)) {
    r <- loose[[k]]
    if (isTRUE(r$skip) || is.null(r$r_code) || !nzchar(trimws(paste(r$r_code, collapse = "")))) next
    id <- sprintf("r%04d", k)
    ledger_register(led, id, .s2r_spss_directive_text(r$analysis_type %||% "command"))
    o <- .s2r_spss_outcome("", list(raw = ""), r, st)
    ledger_resolve(led, id, o$status, o$detail)
  }
  led
}

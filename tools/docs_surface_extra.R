# Package-specific surface for tools/check_docs_coverage.R: every SPSS command name the
# package knows about, derived from the source so a newly handled command must appear in the
# README's command tables:
#   * the command names extract_command_type() recognises (R/parse_sps.R),
#   * the commands convert_spss_to_r() dispatches to a converter (R/syntax_converter.R),
#   * SKIP_COMMANDS and DATA_COMMANDS (R/syntax_converter.R).
docs_surface_extra <- function(root) {
  block_between <- function(src, start_re, end_re) {
    start <- grep(start_re, src)
    if (length(start) != 1L) stop("expected exactly one match for ", start_re)
    end <- start + grep(end_re, src[start:length(src)])[1] - 1L
    src[start:end]
  }
  quoted <- function(lines, re) {
    m <- regmatches(lines, gregexpr(re, lines, perl = TRUE))
    unique(gsub("\"", "", sub(re, "\\1", unlist(m), perl = TRUE)))
  }
  parse_src <- readLines(file.path(root, "R", "parse_sps.R"), warn = FALSE)
  conv_src <- readLines(file.path(root, "R", "syntax_converter.R"), warn = FALSE)
  recognised <- quoted(block_between(parse_src, "^\\s*patterns <- c\\(", "^\\s*\\)\\s*$"),
                       "=\\s*(\"[A-Z][A-Z -]*\")")
  dispatched <- quoted(block_between(conv_src, "converter <- switch\\(cmd_type", "^\\s*\\)\\s*$"),
                       "^\\s*(\"[A-Z][A-Z -]*\")\\s*=")
  listed <- quoted(c(block_between(conv_src, "^SKIP_COMMANDS <- c\\(", "^\\)"),
                     block_between(conv_src, "^DATA_COMMANDS <- c\\(", "^\\)")),
                   "(\"[A-Z][A-Z -]*\")")
  list(spss_command = sort(unique(c(recognised, dispatched, listed))))
}

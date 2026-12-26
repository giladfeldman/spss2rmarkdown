# Shared with stat2rmarkdown: the converters keep one behaviour, so change this
# file there and copy it here.

# escape.R
# One escaping function per output context. A converter writes text taken from
# someone else's file (variable names, value labels, titles, file names, the
# original syntax) into five different languages: R code, R names, Markdown,
# YAML and HTML. Each language has its own way of ending a string, so each has
# its own function here, and generated text never reaches a document any other
# way.

.s2r_chars <- function(x) {
  # Code points of one UTF-8 string. Fails loudly on bytes that are not text.
  cp <- utf8ToInt(x)
  if (length(cp) == 1L && is.na(cp)) {
    stop("Text is not valid UTF-8 and cannot be written into a report.", call. = FALSE)
  }
  cp
}

.s2r_utf8 <- function(x, what) {
  if (!is.character(x)) {
    stop("`", what, "` must be a character vector, not ", class(x)[[1]], ".", call. = FALSE)
  }
  enc2utf8(x)
}

.s2r_escape_codepoints <- function(cp, quote_cp, ascii = TRUE) {
  # Backslash escapes understood by R's parser inside "..." and `...`.
  # `ascii = FALSE` keeps characters above 127 as themselves: R's parser
  # accepts \u escapes in strings but rejects them inside backticks.
  out <- character(length(cp))
  for (i in seq_along(cp)) {
    k <- cp[[i]]
    out[[i]] <- if (k == 92L) {
      "\\\\"
    } else if (k == quote_cp) {
      paste0("\\", intToUtf8(k))
    } else if (k == 10L) {
      "\\n"
    } else if (k == 13L) {
      "\\r"
    } else if (k == 9L) {
      "\\t"
    } else if (k < 32L || k == 127L) {
      # R refuses a string that mixes \x and \u escapes, so strings use \u
      # throughout; names use \x because backticks accept no \u.
      if (ascii) sprintf("\\u%04X", k) else sprintf("\\x%02X", k)
    } else if (k < 127L || !ascii) {
      intToUtf8(k)
    } else if (k <= 65535L) {
      sprintf("\\u%04X", k)
    } else {
      sprintf("\\U%08X", k)
    }
  }
  paste(out, collapse = "")
}

#' Escape text as an R string literal
#'
#' @title Escape for an R string
#' @description Turns each element of `x` into a complete double-quoted R
#'   string literal (quotes included) that parses back to exactly that text.
#'   The result is printable ASCII on one line: quotes, backslashes, line
#'   breaks, control characters and every non-ASCII character are written as
#'   escapes, so the generated code does not depend on the locale it is later
#'   parsed in. Use it wherever generated R code needs a string: file paths,
#'   value labels, titles, factor levels.
#'
#' @param x Character vector. `NA` becomes `NA_character_`.
#' @return Character vector the same length as `x`.
#' @export
#' @examples
#' cat(esc_r_string('say "hi"\nnew line'), "\n")
#' eval(parse(text = esc_r_string("na\u00efve")))
esc_r_string <- function(x) {
  x <- .s2r_utf8(x, "x")
  vapply(x, function(one) {
    if (is.na(one)) return("NA_character_")
    paste0("\"", .s2r_escape_codepoints(.s2r_chars(one), 34L), "\"")
  }, character(1), USE.NAMES = FALSE)
}

.s2r_reserved <- c(
  "if", "else", "repeat", "while", "function", "for", "next", "break",
  "TRUE", "FALSE", "NULL", "Inf", "NaN", "NA", "NA_integer_", "NA_real_",
  "NA_complex_", "NA_character_", "in"
)

#' Escape text as an R name
#'
#' @title Escape for an R name
#' @description Turns each element of `x` into R code for the name `x`: bare
#'   when it is an ordinary ASCII name (`group_A`), otherwise wrapped in
#'   backticks with backticks, backslashes, line breaks and control characters
#'   written as escapes. `df$<result>` always parses to one name that is exactly
#'   `x`, whatever `x` contains, so a variable name can never end the name and
#'   start new code. Reserved words (`if`, `TRUE`, `NA`), names starting with a
#'   digit or underscore, and `...` are quoted.
#'
#'   Characters outside ASCII are written as themselves, because R accepts no
#'   Unicode escape inside backticks. The generated file must therefore be read
#'   as UTF-8, which is how knitr reads every R Markdown file.
#'
#'   Names R cannot hold are refused with an error rather than passed through:
#'   the empty string, `NA`, and names longer than 10,000 bytes.
#'
#' @param x Character vector of variable names.
#' @return Character vector the same length as `x`.
#' @export
#' @examples
#' esc_r_name(c("age", "has space", "if", "2nd"))
esc_r_name <- function(x) {
  x <- .s2r_utf8(x, "x")
  vapply(x, function(one) {
    if (is.na(one)) stop("A variable name is NA; it cannot be written as an R name.", call. = FALSE)
    if (!nzchar(one)) stop("A variable name is empty; it cannot be written as an R name.", call. = FALSE)
    if (nchar(one, type = "bytes") > 10000L) {
      stop("A variable name is too long for R (over 10,000 bytes).", call. = FALSE)
    }
    bare <- grepl("^([A-Za-z]|[.][A-Za-z._])[A-Za-z0-9._]*$|^[.]$", one) &&
      !one %in% .s2r_reserved &&
      !grepl("^[.]{2}([.]|[0-9]+)$", one)
    if (bare) return(one)
    paste0("`", .s2r_escape_codepoints(.s2r_chars(one), 96L, ascii = FALSE), "`")
  }, character(1), USE.NAMES = FALSE)
}

#' Write text as R comment lines
#'
#' @title Escape for an R comment
#' @description Prefixes every line of `x` with `# `, splitting on every kind
#'   of line break, so the original syntax or a note can be shown inside a code
#'   chunk without any line of it being read as code.
#'
#' @param x Character vector; elements are joined with line breaks.
#' @return A single character string.
#' @export
#' @examples
#' cat(esc_r_comment("T-TEST GROUPS=g(1 2)\n  /VARIABLES=y."), "\n")
esc_r_comment <- function(x) {
  x <- .s2r_utf8(x, "x")
  x[is.na(x)] <- "NA"
  lines <- unlist(strsplit(paste(x, collapse = "\n"), "\r\n|[\r\n\f\v\u0085\u2028\u2029]", perl = TRUE))
  if (length(lines) == 0L) lines <- ""
  lines <- gsub("[\\x00-\\x08\\x0e-\\x1f\\x7f]", " ", lines, perl = TRUE)
  paste0("# ", lines, collapse = "\n")
}

#' Show text verbatim in an HTML report
#'
#' @title Verbatim block
#' @description Shows `x` exactly as written (for example the original SPSS or
#'   Stata syntax, or a table kept as plain text) in an HTML `<pre>` block on
#'   one line of the document, with every special character written as an
#'   entity. A Markdown code fence is not used on purpose: knitr looks for chunk
#'   headers and inline R code in the whole document, fenced blocks included, so
#'   fenced text that contains them is executed when the report is knitted. The
#'   block written here contains no backtick and no line break, so there is
#'   nothing for knitr or pandoc to interpret.
#'
#'   The block is HTML: it shows in HTML reports and is dropped by pandoc for
#'   other output formats.
#'
#' @param x Character vector; elements are joined with line breaks.
#' @param lang Language name, letters, digits, `-` or `_` only, written as the
#'   class `language-<lang>` of the `<code>` element. Defaults to none.
#' @return A single character string holding the block.
#' @export
#' @examples
#' cat(esc_verbatim("regress y x\n``` not the end", lang = "stata"), "\n")
esc_verbatim <- function(x, lang = "") {
  x <- .s2r_utf8(x, "x")
  x[is.na(x)] <- "NA"
  if (!is.character(lang) || length(lang) != 1L || is.na(lang) || !grepl("^[A-Za-z0-9_-]*$", lang)) {
    stop("`lang` must be a plain language name (letters, digits, - or _).", call. = FALSE)
  }
  body <- gsub("\r\n?|[\f\v\u0085\u2028\u2029]", "\n", paste(x, collapse = "\n"), perl = TRUE)
  code <- if (nzchar(lang)) sprintf("<code class=\"language-%s\">", lang) else "<code>"
  paste0("<pre class=\"s2r-verbatim\">", code, esc_html(body), "</code></pre>")
}

#' Escape text for the Markdown body of a report
#'
#' @title Escape for Markdown
#' @description Makes each element of `x` safe to place in running text, a
#'   heading or a table cell of an R Markdown document. The result is one line
#'   that shows the original characters and creates no markup: HTML brackets
#'   and ampersands become entities, backticks become an entity (so knitr finds
#'   no inline code to run), Markdown punctuation is backslash-escaped, line
#'   breaks become a space, and spaces at either end are written as entities
#'   (four leading spaces would start a code block).
#'
#' @param x Character vector. `NA` stays `NA`.
#' @return Character vector the same length as `x`.
#' @export
#' @examples
#' esc_markdown("5 * 3 < 20 and `r 1+1`")
esc_markdown <- function(x) {
  x <- .s2r_utf8(x, "x")
  vapply(x, function(one) {
    if (is.na(one)) return(NA_character_)
    .s2r_chars(one)
    one <- gsub("[\\x00-\\x1f\\x7f\u0085\u2028\u2029]+", " ", one, perl = TRUE)
    one <- gsub("&", "&amp;", one, fixed = TRUE)
    one <- gsub("<", "&lt;", one, fixed = TRUE)
    one <- gsub(">", "&gt;", one, fixed = TRUE)
    one <- gsub("`", "&#96;", one, fixed = TRUE)
    # Parentheses and square brackets are written as entities, not with a
    # backslash: rmarkdown turns on pandoc's tex_math_single_backslash, under
    # which "\\(" ... "\\)" and "\\[" ... "\\]" are TeX math, so "grp\\(1 2\\)" was
    # shown as a formula without its parentheses.
    one <- gsub("(", "&#40;", one, fixed = TRUE)
    one <- gsub(")", "&#41;", one, fixed = TRUE)
    one <- gsub("[", "&#91;", one, fixed = TRUE)
    one <- gsub("]", "&#93;", one, fixed = TRUE)
    # `&`, `#` and `;` of the entities just written must not be escaped again:
    # protect entities, escape punctuation, then restore.
    ent <- regmatches(one, gregexpr("&(amp|lt|gt|#96|#40|#41|#91|#93);", one))[[1]]
    parts <- regmatches(one, gregexpr("&(amp|lt|gt|#96|#40|#41|#91|#93);", one), invert = TRUE)[[1]]
    parts <- gsub("([\\\\*_{}#+!|~^$@=:%\"'.-])", "\\\\\\1", parts, perl = TRUE)
    one <- paste0(parts, c(ent, ""), collapse = "")
    # Four leading spaces start a code block and two trailing ones a line
    # break, so spaces at either end are written as entities.
    lead <- attr(regexpr("^ *", one), "match.length")
    trail <- if (lead == nchar(one)) 0L else attr(regexpr(" *$", one), "match.length")
    paste0(strrep("&#32;", lead), substr(one, lead + 1L, nchar(one) - trail), strrep("&#32;", trail))
  }, character(1), USE.NAMES = FALSE)
}

#' Escape text as a YAML scalar
#'
#' @title Escape for YAML
#' @description Turns one string into a complete double-quoted YAML scalar
#'   (quotes included) that loads back to exactly that text. Quotes,
#'   backslashes, line breaks and control characters are written as YAML
#'   escapes, and backticks as `\x60`, because knitr evaluates inline R code
#'   found anywhere in a document, the YAML header included.
#'
#'   For the `title`, `author` and `date` of an R Markdown header use
#'   `esc_yaml(esc_markdown(x))`: pandoc reads those fields as Markdown, so
#'   they need both layers. The report header is written that way.
#'
#' @param x A single non-`NA` string.
#' @return A single character string.
#' @export
#' @examples
#' cat("title: ", esc_yaml('Study "A": part 1'), "\n", sep = "")
esc_yaml <- function(x) {
  x <- .s2r_utf8(x, "x")
  if (length(x) != 1L) stop("`x` must have length 1 (one YAML scalar).", call. = FALSE)
  if (is.na(x)) stop("`x` is NA; it cannot be written as a YAML scalar.", call. = FALSE)
  cp <- .s2r_chars(x)
  out <- character(length(cp))
  for (i in seq_along(cp)) {
    k <- cp[[i]]
    out[[i]] <- if (k == 92L) {
      "\\\\"
    } else if (k == 34L) {
      "\\\""
    } else if (k == 10L) {
      "\\n"
    } else if (k == 13L) {
      "\\r"
    } else if (k == 9L) {
      "\\t"
    } else if (k == 96L || k < 32L || k == 127L) {
      sprintf("\\x%02X", k)
    } else if (k >= 128L && k <= 159L) {
      sprintf("\\x%02X", k)
    } else if (k == 8232L || k == 8233L || k == 65279L || k == 65534L || k == 65535L) {
      sprintf("\\u%04X", k)
    } else {
      intToUtf8(k)
    }
  }
  paste0("\"", paste(out, collapse = ""), "\"")
}

#' Escape text for HTML written into a report
#'
#' @title Escape for HTML
#' @description Makes each element of `x` safe as HTML text or as a quoted
#'   attribute value: `&`, `<`, `>` and `"` become named entities. Because the
#'   HTML a converter writes still passes through pandoc, which reads Markdown
#'   inside HTML blocks (a cell holding `1. Male` becomes a list, `18--25` gets
#'   a dash), every other character that is not an ASCII letter, a digit or a
#'   space becomes a numeric entity as well (non-ASCII text included, so the
#'   output is plain ASCII whatever the locale). So do line breaks and tabs, which
#'   keeps the result on one line (a blank line would end the HTML block for
#'   pandoc). The reader sees the original characters; nothing is interpreted.
#'
#' @param x Character vector. `NA` stays `NA`.
#' @return Character vector the same length as `x`.
#' @export
#' @examples
#' esc_html("<b>p</b> < .05 *")
esc_html <- function(x) {
  x <- .s2r_utf8(x, "x")
  vapply(x, function(one) {
    if (is.na(one)) return(NA_character_)
    cp <- .s2r_chars(one)
    if (length(cp) == 0L) return("")
    out <- intToUtf8(cp, multiple = TRUE)
    # Every ASCII character except letters, digits and the space is written as
    # an entity: pandoc reads Markdown inside HTML blocks, and "1. x", "- x",
    # "a--b", "|", "=" and ":" are all Markdown there. Characters outside ASCII
    # are entities too, so the output does not depend on the locale it is
    # printed in.
    alnum <- (cp >= 48L & cp <= 57L) | (cp >= 65L & cp <= 90L) | (cp >= 97L & cp <= 122L)
    entity <- (cp >= 33L & cp <= 126L & !alnum) | cp == 9L | cp == 10L | cp == 13L | cp > 126L
    out[entity] <- sprintf("&#%d;", cp[entity])
    out[cp == 38L] <- "&amp;"
    out[cp == 60L] <- "&lt;"
    out[cp == 62L] <- "&gt;"
    out[cp == 34L] <- "&quot;"
    paste(out, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

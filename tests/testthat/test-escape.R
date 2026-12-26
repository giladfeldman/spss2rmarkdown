# Shared with stat2rmarkdown: change the tests there and copy them here. Tests of
# helpers this package does not have are skipped.

# One escaping function per output context. Every test feeds the same hostile
# set and checks a round trip (the text that comes out the other side of the
# parser for that context is exactly the text that went in) and that nothing
# was executed on the way.

hostile <- c(
  "plain",
  "a\"b", "a'b", "a\\b", "a`b",
  "line1\nline2", "cr\rlf\r\nend", "tab\there",
  "x`; assign('S2R_PWNED', TRUE, envir = globalenv()); `y",
  "\"); assign('S2R_PWNED', TRUE, envir = globalenv()); (\"",
  "```{r}\nassign('S2R_PWNED', TRUE, envir = globalenv())\n```",
  "`r assign('S2R_PWNED', TRUE, envir = globalenv())`",
  "<script>alert(1)</script>",
  "a & b < c > d",
  "na\u00efve \u03b5 \u4e2d\u6587",
  "*bold* _em_ [link](http://e) # h $m$ ~s~ ^t^ @cite",
  " lead and trail ",
  "50% -- done... 1. item",
  "\\x41 \\u0041 \\n",
  "title: injected\nkey: value",
  "---",
  "!expr system('id')",
  "#' roxygen # hash",
  # members added in review, 2026-12-22
  "\u00e9\f mixed escape kinds",
  "ctl\001x",
  "Smith\u0092s C1 control",
  "1. Male", "- refused", "+ plus", "18--25", "a...b", "3) three", "(@) ex", ": def", "| pipe", "=== eq", "% pct",
  "    four leading spaces", "two trailing  "
)

pwned <- function() exists("S2R_PWNED", envir = globalenv(), inherits = FALSE)
clear_pwned <- function() {
  if (pwned()) rm("S2R_PWNED", envir = globalenv())
}

test_that("the hostile set really is hostile: unescaped interpolation executes it", {
  # Positive control. Without this, 'nothing executed' below could be a broken sentinel.
  clear_pwned()
  on.exit(clear_pwned(), add = TRUE)
  eval(parse(text = paste0("local({ x <- 1; y <- 2; `", hostile[[9]], "` })")))
  expect_true(pwned())
  clear_pwned()
  knitr::knit(text = paste("Label:", hostile[[12]]), quiet = TRUE)
  expect_true(pwned())
})

test_that("esc_r_string() gives one string literal that parses back to the input", {
  clear_pwned()
  for (x in c(hostile, "")) {
    lit <- esc_r_string(x)
    expect_false(grepl("[^\\x01-\\x7e]", lit, perl = TRUE), info = x)   # pure printable ASCII
    expect_false(grepl("\n", lit, fixed = TRUE), info = x)
    e <- parse(text = paste0("v <- ", lit), keep.source = FALSE)
    expect_length(e, 1L)
    expect_true(is.character(e[[1]][[3]]), info = x)                    # a constant, not a call
    expect_identical(eval(e[[1]][[3]]), enc2utf8(x), info = x)
  }
  expect_false(pwned())
})

test_that("esc_r_string() is vectorised, keeps NA as NA, and rejects non-character input", {
  out <- esc_r_string(c("a", NA, "b\"c"))
  expect_length(out, 3L)
  expect_identical(out[[2]], "NA_character_")
  expect_identical(eval(parse(text = paste0("c(", paste(out, collapse = ", "), ")"))), c("a", NA, "b\"c"))
  expect_error(esc_r_string(1), "character")
  expect_error(esc_r_string(NULL), "character")
})

test_that("esc_r_name() gives one R name that is exactly the input name", {
  clear_pwned()
  nms <- c(hostile, "if", "else", "TRUE", "NULL", "NA", "Inf", "function", "in", "next",
           "NA_integer_", "_score", ".2group", "2x", "x y", "a-b", "..1", "...",
           "\u00e9t\u00e9", "\u5e74\u9f62", "a\u2028b", paste0("\u00e9", intToUtf8(1L)))
  for (x in nms) {
    q <- esc_r_name(x)
    expect_false(grepl("\n", q, fixed = TRUE), info = x)
    e <- parse(text = paste0("df$", q), keep.source = FALSE)
    expect_length(e, 1L)
    expect_identical(e[[1]][[1]], as.name("$"), info = x)
    expect_true(is.name(e[[1]][[3]]), info = x)
    expect_identical(as.character(e[[1]][[3]]), enc2utf8(x), info = x)
    # and it really selects that column
    df <- stats::setNames(data.frame(1:2), x)
    expect_identical(eval(e[[1]], list(df = df)), 1:2, info = x)
    # assignment form parses too
    expect_length(parse(text = paste0(q, " <- 1")), 1L)
  }
  expect_false(pwned())
})

test_that("esc_r_name() leaves ordinary names bare and refuses names R cannot hold", {
  expect_identical(esc_r_name("group_A"), "group_A")
  expect_identical(esc_r_name(".x"), ".x")
  expect_identical(esc_r_name("x.1"), "x.1")
  expect_identical(esc_r_name(c("a", "b c")), c("a", "`b c`"))
  expect_error(esc_r_name(""), "empty")
  expect_error(esc_r_name(NA_character_), "NA")
  expect_error(esc_r_name(1), "character")
  expect_error(esc_r_name(strrep("a", 10001)), "long")
})

test_that("quote_var() is the same contract as esc_r_name()", {
  expect_identical(quote_var("simple_name"), "simple_name")
  expect_identical(quote_var("has space"), "`has space`")
  for (x in c("if", ".2group", "_score", "a`; system('id'); `b")) {
    e <- parse(text = paste0("df$", quote_var(x)))
    expect_length(e, 1L)
    expect_identical(as.character(e[[1]][[3]]), x)
  }
  expect_error(quote_var(""))
  expect_error(quote_var(NA_character_))
})

test_that("esc_r_comment() cannot leave the comment", {
  clear_pwned()
  for (x in hostile) {
    out <- esc_r_comment(x)
    lines <- strsplit(out, "\n", fixed = TRUE)[[1]]
    expect_true(all(startsWith(lines, "#")), info = x)
    expect_length(parse(text = out), 0L)
    eval(parse(text = out))
  }
  expect_false(pwned())
  expect_identical(esc_r_comment("a\nb"), "# a\n# b")
})

test_that("a Markdown fence does NOT protect: knitr runs chunks and inline code inside it", {
  # Positive control for the next test, and the reason esc_verbatim() is HTML.
  clear_pwned()
  on.exit(clear_pwned(), add = TRUE)
  knitr::knit(text = paste0("````\n", hostile[[11]], "\n````\n"), quiet = TRUE)
  chunk_ran <- pwned()
  clear_pwned()
  knitr::knit(text = paste0("````\n", hostile[[12]], "\n````\n"), quiet = TRUE)
  inline_ran <- pwned()
  expect_true(chunk_ran || inline_ran)
})

test_that("esc_verbatim() is one line, never executable, and shows the original text", {
  decode <- function(s) {
    m <- gregexpr("&#[0-9]+;", s)
    regmatches(s, m) <- lapply(regmatches(s, m), function(e) {
      vapply(e, function(one) intToUtf8(as.integer(gsub("[&#;]", "", one))), character(1))
    })
    s <- gsub("&lt;", "<", s, fixed = TRUE)
    s <- gsub("&gt;", ">", s, fixed = TRUE)
    s <- gsub("&quot;", "\"", s, fixed = TRUE)
    gsub("&amp;", "&", s, fixed = TRUE)
  }
  extra <- c("````\n```{r}\nassign('S2R_PWNED', TRUE, envir = globalenv())\n```\n````",
             "</code></pre>\n\n```{r}\nassign('S2R_PWNED', TRUE, envir = globalenv())\n```",
             "    four spaces\n\n1. list\n- item\n\n# heading")
  for (x in c(hostile, extra)) {
    clear_pwned()
    block <- esc_verbatim(x, lang = "stata")
    expect_length(block, 1L)
    expect_false(grepl("[\r\n`]", block), info = x)
    expect_match(block, "^<pre class=\"s2r-verbatim\"><code class=\"language-stata\">[^<>]*</code></pre>$", info = x)
    knitr::knit(text = paste0("Before\n\n", block, "\n\nAfter\n"), quiet = TRUE)
    expect_false(pwned(), info = x)
    inner <- sub("^<pre class=\"s2r-verbatim\"><code class=\"language-stata\">", "", sub("</code></pre>$", "", block))
    # every kind of line break is written as a line feed; everything else is kept exactly
    expect_identical(decode(inner), gsub("\r\n?|[\f\v\u0085\u2028\u2029]", "\n", enc2utf8(x), perl = TRUE), info = x)
  }
  expect_identical(esc_verbatim("a"), "<pre class=\"s2r-verbatim\"><code>a</code></pre>")
  expect_identical(esc_verbatim(c("a", "b")), "<pre class=\"s2r-verbatim\"><code>a&#10;b</code></pre>")
  expect_error(esc_verbatim("x", lang = "{r}"), "lang")
  expect_error(esc_verbatim("x", lang = "r\"><script>"), "lang")
})

test_that("esc_verbatim() through pandoc: the block arrives unchanged", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available(), "pandoc not available")
  x <- "    indented\n\n*not em* `r 1+1`\n\n1. not a list\n<b>not bold</b>"
  block <- esc_verbatim(x)
  f <- tempfile(fileext = ".md"); o <- tempfile(fileext = ".html")
  on.exit(unlink(c(f, o)), add = TRUE)
  writeLines(c("Before", "", block, "", "After"), f)
  rmarkdown::pandoc_convert(f, to = "html", from = "markdown", output = o)
  html <- paste(readLines(o, warn = FALSE), collapse = "\n")
  expect_true(grepl(block, html, fixed = TRUE))
  expect_false(grepl("<(em|b|strong|ol|li|a )", html))
  expect_match(html, "<p>After</p>", fixed = TRUE)
})

test_that("esc_markdown() output is one line, executes nothing, and shows the original text", {
  clear_pwned()
  for (x in hostile) {
    m <- esc_markdown(x)
    expect_false(grepl("[\r\n]", m), info = x)
    expect_false(grepl("`", m, fixed = TRUE), info = x)
    expect_false(grepl("<", m, fixed = TRUE), info = x)
    knitr::knit(text = paste0("## ", m, "\n\nText ", m, " text\n"), quiet = TRUE)
    expect_false(pwned(), info = x)
  }
})

test_that("esc_markdown() through pandoc: same visible text, no markup created", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available(), "pandoc not available")
  to <- function(md, fmt) {
    f <- tempfile(fileext = ".md"); o <- tempfile(fileext = ".out")
    on.exit(unlink(c(f, o)), add = TRUE)
    writeLines(enc2utf8(md), f, useBytes = TRUE)
    # the Markdown variant rmarkdown::html_document() reads: with
    # tex_math_single_backslash, "\\(" ... "\\)" is a formula
    rmarkdown::pandoc_convert(f, to = fmt, from = "markdown+autolink_bare_uris+tex_math_single_backslash",
                              output = o, options = c("--wrap=none"))
    paste(readLines(o, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  }
  squash <- function(s) trimws(gsub("[[:space:]]+", " ", s))
  for (x in c(hostile, "T-TEST GROUPS=grp(1 2) /VARIABLES=y", "a [1] b [2] (c) http://example.org/x")) {
    m <- esc_markdown(x)
    html <- to(paste0("START ", m, " END\n"), "html")
    expect_false(grepl("<(script|em|strong|a |h[1-6]|code|sub|sup|span|ol|ul|li|hr|pre)", html), info = x)
    expect_match(html, "^<p>START .* END</p>$", info = x)
    plain <- to(paste0("START ", m, " END\n"), "plain")
    # control characters are shown as a space, by design; everything else is the same text
    expect_identical(squash(plain), squash(paste("START", gsub("[\\x01-\\x1f\\x7f]", " ", enc2utf8(x), perl = TRUE), "END")), info = x)
  }
})

test_that("esc_yaml() gives one double-quoted scalar that loads back to the input", {
  skip_if_not_installed("yaml")
  clear_pwned()
  for (x in c(hostile, "")) {
    y <- esc_yaml(x)
    expect_match(y, "^\".*\"$")
    expect_false(grepl("[\r\n]", y), info = x)
    expect_false(grepl("`", y, fixed = TRUE), info = x)     # knitr evaluates `r ...` inside YAML
    doc <- yaml::yaml.load(paste0("title: ", y, "\nafter: 1\n"))
    expect_identical(names(doc), c("title", "after"), info = x)
    expect_identical(doc$title, enc2utf8(x), info = x)
    knitr::knit(text = paste0("---\ntitle: ", y, "\n---\n\nbody\n"), quiet = TRUE)
    expect_false(pwned(), info = x)
  }
  expect_error(esc_yaml(c("a", "b")), "length")
  expect_error(esc_yaml(NA_character_), "NA")
})

test_that("esc_html() leaves no markup and no Markdown-active character", {
  decode <- function(s) {
    m <- gregexpr("&#[0-9]+;", s)
    regmatches(s, m) <- lapply(regmatches(s, m), function(e) {
      vapply(e, function(one) intToUtf8(as.integer(gsub("[&#;]", "", one))), character(1))
    })
    s <- gsub("&lt;", "<", s, fixed = TRUE)
    s <- gsub("&gt;", ">", s, fixed = TRUE)
    s <- gsub("&quot;", "\"", s, fixed = TRUE)
    gsub("&amp;", "&", s, fixed = TRUE)
  }
  for (x in hostile) {
    h <- esc_html(x)
    expect_false(grepl("[<>\"'`*_$\\[\\]\\\\~^@#]", gsub("&#[0-9]+;", "", h)), info = x)
    expect_identical(decode(h), enc2utf8(x), info = x)
  }
  expect_identical(esc_html(c("a<b", NA)), c("a&lt;b", NA))
  expect_false(any(grepl("[\r\n\t]", esc_html(hostile))))
  expect_false(any(grepl("[^\\x01-\\x7f]", esc_html(hostile), perl = TRUE)))   # plain ASCII, whatever the locale
})

test_that("esc_html() inside a raw HTML table through pandoc: text kept, nothing interpreted", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available(), "pandoc not available")
  x <- "*not em* <b>not bold</b> `r 1+1` $x$ [a](http://e) a_b_c"
  f <- tempfile(fileext = ".md"); o <- tempfile(fileext = ".html")
  on.exit(unlink(c(f, o)), add = TRUE)
  writeLines(paste0("<table><tr><td>", esc_html(x), "</td></tr></table>"), f)
  rmarkdown::pandoc_convert(f, to = "html", from = "markdown", output = o)
  html <- paste(readLines(o, warn = FALSE), collapse = "")
  expect_false(grepl("<(em|b|strong|code|a |span)", html))
  expect_match(html, "*not em*", fixed = TRUE)
  # Positive control, then the fix: a cell holding "1. Male" or "18--25" is Markdown to pandoc.
  cells <- c("1. Male", "- refused", "18--25", "a...b", "3) three", "| pipe", "=== eq", ": def", "+ plus")
  through <- function(v) {
    writeLines(paste0("<table><tr>", paste0("<td>", v, "</td>", collapse = ""), "</tr></table>"), f)
    rmarkdown::pandoc_convert(f, to = "html", from = "markdown", output = o)
    paste(readLines(o, warn = FALSE, encoding = "UTF-8"), collapse = "")
  }
  raw <- through(cells)
  expect_true(grepl("<(ol|ul)", raw))
  safe <- through(esc_html(cells))
  expect_false(grepl("<(ol|ul|li|div)", safe))
  expect_identical(lengths(regmatches(safe, gregexpr("<td>", safe))), length(cells))
  for (v in cells) expect_match(gsub("<td>\\s*|\\s*</td>", "|", safe), paste0("|", v, "|"), fixed = TRUE, info = v)
})

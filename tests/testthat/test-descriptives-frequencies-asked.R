# test-descriptives-frequencies-asked.R
#
# Regression for a defect, found 2026-10-31 on IBM's
# "Employee data.sav":
#
#   FREQUENCIES VARIABLES=jobcat gender.
#     -> a jmv Descriptives table (the MEAN of a category code, 1.41 for job
#        category) and NO frequency table, because the converter handed jmv the
#        category codes as numbers and jmv only tabulates nominal variables.
#   DESCRIPTIVES VARIABLES=... /STATISTICS=MEAN STDDEV MIN MAX.
#     -> median, skewness, kurtosis and their standard errors added although
#        nobody asked, plus an "Extreme values" table per variable filled with
#        "." cells.
#
# SPSS prints what the syntax asks for and nothing else.

conv <- function(syntax) {
  f <- tempfile(fileext = ".sps")
  writeLines(syntax, f)
  on.exit(unlink(f))
  convert_spss_to_r(parse_sps(f)[[1]], NULL)
}

# Run an emitted chunk the way the generated .Rmd does and return the HTML.
run_chunk <- function(r_code, data) {
  skip_if_not_installed("jmv")
  env <- new.env(parent = asNamespace("spss2rmarkdown"))
  env$data <- data
  out <- utils::capture.output({
    res <- eval(parse(text = paste0(".res <- ", r_code)), env)
    getFromNamespace("s2r_render_tables", "spss2rmarkdown")(env$.res)
  })
  paste(out, collapse = "\n")
}

cells <- function(h) {
  tabs <- regmatches(h, gregexpr("(?s)<table.*?</table>", h, perl = TRUE))[[1]]
  lapply(tabs, function(t) {
    rows <- regmatches(t, gregexpr("(?s)<tr>.*?</tr>", t, perl = TRUE))[[1]]
    lapply(rows, function(r) {
      cs <- regmatches(r, gregexpr("(?s)<t[dh][^>]*>.*?</t[dh]>", r, perl = TRUE))[[1]]
      trimws(gsub("<[^>]+>", "", cs))
    })
  })
}

# ---- DESCRIPTIVES: only the statistics asked for ------------------------------

test_that("DESCRIPTIVES /STATISTICS=MEAN STDDEV MIN MAX asks jmv for exactly those", {
  r <- conv("DESCRIPTIVES VARIABLES=a b /STATISTICS=MEAN STDDEV MIN MAX.")
  for (o in c("mean = TRUE", "sd = TRUE", "min = TRUE", "max = TRUE",
              "median = FALSE", "skew = FALSE", "kurt = FALSE",
              "missing = FALSE", "se = FALSE", "variance = FALSE"))
    expect_match(r$r_code, o, fixed = TRUE, info = o)
})

test_that("DESCRIPTIVES with no /STATISTICS prints the SPSS default (N, mean, SD, min, max)", {
  r <- conv("DESCRIPTIVES VARIABLES=a b.")
  for (o in c("mean = TRUE", "sd = TRUE", "min = TRUE", "max = TRUE",
              "median = FALSE", "skew = FALSE", "kurt = FALSE"))
    expect_match(r$r_code, o, fixed = TRUE, info = o)
})

test_that("TWO-SIDED: every other statistic keyword switches its own row on", {
  r <- conv("DESCRIPTIVES VARIABLES=a /STATISTICS=SEMEAN VARIANCE RANGE SUM KURTOSIS SKEWNESS.")
  for (o in c("se = TRUE", "variance = TRUE", "range = TRUE", "sum = TRUE",
              "kurt = TRUE", "skew = TRUE", "mean = FALSE", "sd = FALSE",
              "min = FALSE", "max = FALSE"))
    expect_match(r$r_code, o, fixed = TRUE, info = o)
  r2 <- conv("DESCRIPTIVES VARIABLES=a /STATISTICS=ALL.")
  for (o in c("mean = TRUE", "se = TRUE", "sd = TRUE", "variance = TRUE",
              "range = TRUE", "min = TRUE", "max = TRUE", "sum = TRUE",
              "kurt = TRUE", "skew = TRUE"))
    expect_match(r2$r_code, o, fixed = TRUE, info = o)
})

test_that("DESCRIPTIVES output has no Extreme values tables and no unrequested rows", {
  d <- data.frame(A = c(1, 2, 3, 4, 20), B = c(5, 3, 8, 1, 2))
  r <- conv("DESCRIPTIVES VARIABLES=A B /STATISTICS=MEAN STDDEV MIN MAX.")
  h <- run_chunk(r$r_code, d)
  expect_false(grepl("Extreme", h, fixed = TRUE))
  labs <- vapply(cells(h)[[1]], `[[`, "", 1L)
  expect_false(any(grepl("Median|Skewness|Kurtosis|Missing", labs)))
  expect_true(all(c("N", "Mean", "Standard deviation", "Minimum", "Maximum") %in% labs))
})

# ---- FREQUENCIES: frequency tables with value labels --------------------------

test_that("FREQUENCIES keeps its freq = TRUE / no-chart contract", {
  r <- conv("FREQUENCIES VARIABLES=a b.")
  expect_match(r$r_code, "freq = TRUE", fixed = TRUE)
  expect_match(r$r_code, "hist = FALSE", fixed = TRUE)
  expect_match(r$r_code, "bar = FALSE", fixed = TRUE)
})

test_that("FREQUENCIES prints a labelled frequency table, not a mean of the category code", {
  jobcat <- c(rep(1, 6), rep(2, 1), rep(3, 3))
  attr(jobcat, "s2r_labels") <- c(Clerical = 1, Custodial = 2, Manager = 3)
  gender <- c(rep("f", 4), rep("m", 6))
  attr(gender, "s2r_labels") <- c(Female = "f", Male = "m")
  d <- data.frame(JOBCAT = seq_along(jobcat), GENDER = seq_along(gender))
  d$JOBCAT <- jobcat; d$GENDER <- gender   # `<-` keeps the label attributes
  r <- conv("FREQUENCIES VARIABLES=jobcat gender.")
  h <- run_chunk(r$r_code, d)
  tabs <- cells(h)
  flat <- unlist(tabs)
  # value labels and counts are there
  expect_true(all(c("Clerical", "Custodial", "Manager", "Female", "Male") %in% flat))
  jt <- Filter(function(t) any(vapply(t, function(row) "Clerical" %in% row, logical(1))), tabs)[[1]]
  rowC <- Filter(function(row) "Clerical" %in% row, jt)[[1]]
  expect_true("6" %in% rowC)
  # no Descriptives table with a mean or standard deviation in it
  expect_false(any(grepl("^Mean$|Standard deviation", flat)))
  expect_false(grepl("Extreme", h, fixed = TRUE))
})

test_that("FREQUENCIES works on unlabelled numeric data too (codes become the rows)", {
  d <- data.frame(X = c(1, 1, 2, 3, 3, 3))
  r <- conv("FREQUENCIES VARIABLES=x.")
  h <- run_chunk(r$r_code, d)
  flat <- unlist(cells(h))
  expect_true(all(c("1", "2", "3") %in% flat))
  expect_false(any(grepl("^Mean$", flat)))
})

test_that("FREQUENCIES /STATISTICS=MEAN adds the mean from the original numbers", {
  d <- data.frame(X = c(1, 1, 2, 3, 3, 3))
  r <- conv("FREQUENCIES VARIABLES=x /STATISTICS=MEAN.")
  h <- run_chunk(r$r_code, d)
  flat <- unlist(cells(h))
  expect_true("Mean" %in% flat)
  # mean(c(1,1,2,3,3,3)) = 2.1666...; jmv up to 2.7 prints more digits than jmv 2.8 (2.167)
  num <- flat[grepl("^2\\.1[0-9]{2,}$", flat)]
  expect_length(num, 1L)
  expect_equal(as.numeric(num), round(13 / 6, nchar(sub("^2\\.", "", num))), tolerance = 1e-9)
})

test_that("FREQUENCIES /FORMAT=NOTABLE suppresses the frequency tables", {
  r <- conv("FREQUENCIES VARIABLES=a /FORMAT=NOTABLE /STATISTICS=MEAN.")
  expect_match(r$r_code, "freq = FALSE", fixed = TRUE)
})

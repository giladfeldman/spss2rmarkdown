# test-report-title.R
#
# Regression for a defect: the report was titled
# "SPSS to R Conversion: report_job_<id>" -- the worker's per-job file name --
# instead of the user's own file. The gateway sends the user's file name as
# `entry_basename`; generate_rmd() takes it as `report_title`.

title_of <- function(rmd_path) {
  l <- readLines(rmd_path, warn = FALSE)
  l[grepl("^title:", l)][[1]]
}

make_rmd <- function(...) {
  d <- tempfile("rt_"); dir.create(d)
  sav <- file.path(d, "x.sav")
  haven::write_sav(data.frame(A = c(1, 2, 3)), sav)
  parsed <- parse_sps_text <- list(list(raw = "DESCRIPTIVES VARIABLES=A.",
                                        command_type = "DESCRIPTIVES"))
  conv <- list(list(r_code = "NULL", analysis_type = "Descriptive Statistics",
                    command_type = "DESCRIPTIVES"))
  r <- generate_rmd(parse_sav(sav), sav, parsed, conv, output_dir = d, ...)
  r$rmd_path
}

test_that("the report is titled with the user's file name, not the job's file name", {
  p <- make_rmd(base_name = "report_job_20261031_abc", report_title = "My Study.sps")
  expect_identical(title_of(p), 'title: "SPSS to R Conversion: My Study"')
})

test_that("without a user file name the old behaviour is kept", {
  p <- make_rmd(base_name = "report_job_x")
  expect_identical(title_of(p), 'title: "SPSS to R Conversion: report_job_x"')
})

test_that("a hostile or empty name cannot break the YAML header", {
  f <- getFromNamespace("s2r_report_title", "spss2rmarkdown")
  expect_identical(f('a "quoted" name.sps', "fb"), "a 'quoted' name")
  expect_identical(f("C:\\Users\\me\\study 1.SPS", "fb"), "study 1")
  expect_identical(f("", "fb"), "fb")
  expect_identical(f(NULL, "fb"), "fb")
  expect_identical(f(NA_character_, "fb"), "fb")
  expect_identical(f("input.sps", "fb"), "fb")   # the worker's placeholder name
})

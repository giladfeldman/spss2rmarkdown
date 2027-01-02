# Directions in a variable list: RANK, SORT CASES and AGGREGATE /BREAK write
# `A B (D) C (A)`. A direction covers every variable before it, back to the
# previous direction, and stands before BY. Expected ranks are worked out by hand.

convert_one <- function(txt, sav_info = NULL) {
  f <- tempfile(fileext = ".sps")
  on.exit(unlink(f), add = TRUE)
  writeLines(txt, f)
  convert_all_commands(parse_sps(f), sav_info)[[1]]
}

parse_first <- function(txt) {
  f <- tempfile(fileext = ".sps")
  on.exit(unlink(f), add = TRUE)
  writeLines(txt, f)
  parse_sps(f)[[1]]$variables
}

run_code <- function(txt, data, sav_info = NULL) {
  env <- new.env(parent = asNamespace("spss2rmarkdown"))
  env$data <- data
  eval(parse(text = convert_one(txt, sav_info)$r_code), envir = env)
  as.data.frame(env$data)
}

d <- data.frame(
  ID = 1:8,
  GROUP = c(2, 1, 1, 2, 1, 2, 1, 2),
  SCORE = c(5, 30, 10, 7, 20, 7, NA, 9),
  OTHER = c(1, 3, 2, 4, 1, 2, 4, 3)
)
# within GROUP; the two 7s in group 2 share their mean rank
score_up   <- c(1, 3, 1, 2.5, 2, 2.5, NA, 4)
score_down <- c(4, 1, 3, 2.5, 2, 2.5, NA, 1)
other_up   <- c(1, 3, 2, 4, 1, 2, 4, 3)
other_down <- c(4, 2, 3, 1, 4, 3, 1, 2)

test_that("a direction before BY is not read as a variable", {
  v <- parse_first("RANK VARIABLES=SCORE (D) BY GROUP.")
  expect_equal(v$rank_vars, "SCORE")
  expect_equal(v$rank_groups, "GROUP")
  expect_equal(v$rank_direction, "D")
  expect_equal(v$all, c("SCORE", "GROUP"))
})

test_that("RANK (D) BY gives the smallest rank to the largest score in each group", {
  for (txt in c("RANK VARIABLES=SCORE (D) BY GROUP.", "RANK VARIABLES=SCORE(D) BY GROUP.",
                "rank score ( d ) by group.", "RANK VAR=SCORE\n  (D)\n  BY GROUP\n  /RANK.")) {
    out <- run_code(txt, d)
    expect_equal(out$RSCORE, score_down, info = txt)
    expect_equal(out$ID, d$ID, info = txt)
    expect_setequal(names(out), c(names(d), "RSCORE"))
  }
})

test_that("RANK ascending within groups keeps its values and the order of the cases", {
  for (txt in c("RANK VARIABLES=SCORE BY GROUP.", "RANK VARIABLES=SCORE (A) BY GROUP.")) {
    out <- run_code(txt, d)
    expect_equal(out$RSCORE, score_up, info = txt)
    expect_equal(out$ID, d$ID, info = txt)
  }
})

test_that("each variable of a RANK keeps its own direction", {
  out <- run_code("RANK VARIABLES=SCORE (D) OTHER (A) BY GROUP.", d)
  expect_equal(out$RSCORE, score_down)
  expect_equal(out$ROTHER, other_up)
  out <- run_code("RANK VARIABLES=SCORE (A) OTHER (D) BY GROUP.", d)
  expect_equal(out$RSCORE, score_up)
  expect_equal(out$ROTHER, other_down)
  # one direction covers every variable before it; none after the last means (A)
  out <- run_code("RANK VARIABLES=SCORE OTHER (D) BY GROUP.", d)
  expect_equal(out$RSCORE, score_down)
  expect_equal(out$ROTHER, other_down)
  out <- run_code("RANK VARIABLES=SCORE (D) OTHER BY GROUP.", d)
  expect_equal(out$RSCORE, score_down)
  expect_equal(out$ROTHER, other_up)
})

test_that("RANK without BY follows the direction of each variable", {
  x <- data.frame(A = c(30, 10, 20, 20), B = c(1, 2, 3, NA))
  out <- run_code("RANK VARIABLES=A (D) B (A).", x)
  expect_equal(out$RA, c(1, 4, 2.5, 2.5))
  expect_equal(out$RB, c(1, 2, 3, NA))
  expect_equal(run_code("RANK VARIABLES=A B (D).", x)$RB, c(3, 2, 1, NA))
  expect_equal(run_code("RANK A.", x)$RA, c(4, 1, 2.5, 2.5))
})

test_that("RANK (D) ranks a date", {
  x <- data.frame(DAY = as.Date("2020-01-01") + c(5, 0, 9), G = 1)
  expect_equal(run_code("RANK VARIABLES=DAY (D).", x)$RDAY, c(2, 3, 1))
  expect_equal(run_code("RANK VARIABLES=DAY (D) BY G.", x)$RDAY, c(2, 3, 1))
})

test_that("a TO range takes the direction it was written with", {
  si <- list(metadata = data.frame(name = c("Q1", "Q2", "Q3", "Z", "G")))
  x <- data.frame(Q1 = c(1, 2), Q2 = c(1, 2), Q3 = c(1, 2), Z = c(1, 2), G = 1)
  out <- run_code("RANK VARIABLES=Q1 TO Q3 (D) Z (A) BY G.", x, si)
  expect_equal(out$RQ1, c(2, 1))
  expect_equal(out$RQ2, c(2, 1))
  expect_equal(out$RQ3, c(2, 1))
  expect_equal(out$RZ, c(1, 2))
})

test_that("a RANK or SORT CASES that cannot be read is reported, with no code to run", {
  for (txt in c("RANK VARIABLES=SCORE BY GROUP (D).", "RANK VARIABLES=SCORE (X) BY GROUP.",
                "RANK VARIABLES=(D) BY GROUP.", "RANK VARIABLES=ALPHA TO OMEGA (D).",
                "SORT CASES BY SCORE (X).")) {
    res <- convert_one(txt)
    expect_equal(res$conv_status, "not_converted", info = txt)
    expect_length(parse(text = res$r_code), 0L)
  }
})

test_that("SORT CASES follows the direction of each variable", {
  sorted <- function(txt) run_code(txt, d)$ID
  down <- c(2, 5, 3, 8, 4, 6, 1, 7)
  expect_equal(sorted("SORT CASES BY SCORE (D)."), down)
  expect_equal(sorted("SORT CASES BY SCORE(D)."), down)
  expect_equal(sorted("SORT CASES BY GROUP (A) OTHER (D)."), c(7, 2, 3, 5, 4, 8, 6, 1))
  expect_equal(sorted("SORT CASES GROUP OTHER (D)."), c(4, 8, 6, 1, 7, 2, 3, 5))
})

test_that("SORT CASES without a direction is converted as before", {
  expect_equal(as.character(convert_one("SORT CASES BY id score.")$r_code),
               "data <- data |>\n  dplyr::arrange(ID, SCORE)")
})

test_that("a direction on an AGGREGATE break variable is not a variable", {
  agg <- function(brk) run_code(paste0("AGGREGATE /OUTFILE=* MODE=ADDVARIABLES /BREAK=", brk,
                                       " /M=MEAN(OTHER)."), d)
  for (brk in c("GROUP", "GROUP (D)", "GROUP(A)")) {
    expect_equal(agg(brk)$M, rep(2.5, 8), info = brk)
  }
})

# Second-model review, 2027-01-02: names kept in blocks were not normalized before
# the TO range was looked up, so the range was refused or lost its middle variable.
test_that("a TO range between names with special characters keeps every variable", {
  x <- data.frame(Q.1 = c(1, 1, 2), OTHER = c(2, 1, 1), Q.2 = c(5, 6, 7))
  si <- list(metadata = data.frame(name = c("q#1", "other", "q#2")))
  out <- run_code("RANK VARIABLES=q#1 TO q#2 (D).", x, si)
  expect_equal(out$RQ.1, c(2.5, 2.5, 1))
  expect_equal(out$ROTHER, c(1, 2.5, 2.5))
  expect_equal(out$RQ.2, c(3, 2, 1))
  expect_equal(run_code("SORT CASES BY q#1 TO q#2.", x, si)$Q.2, c(6, 5, 7))
  for (nm in list(c("x@a", "mid", "x@c"), c("\u00e2ge", "mid", "poids"), c("a$b", "mid", "z$b"))) {
    si <- list(metadata = data.frame(name = nm))
    txt <- sprintf("RANK VARIABLES=%s TO %s (D).", nm[1], nm[3])
    code <- convert_one(txt, si)$r_code
    expect_length(gregexpr("<- rank(", code, fixed = TRUE)[[1]], 3L)
  }
})

test_that("a REGRESSION block range between names with special characters keeps every predictor", {
  si <- list(metadata = data.frame(name = c("y", "z", "q#1", "other", "q#2")))
  code <- convert_one("REGRESSION /DEPENDENT y /METHOD=ENTER z /METHOD=ENTER q#1 TO q#2.", si)$r_code
  expect_match(code, 'blocks = list(list("Z"), list("Q.1", "OTHER", "Q.2"))', fixed = TRUE)
})

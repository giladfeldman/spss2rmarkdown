# A script can have tens of thousands of commands. The ledger must keep them in
# order, and must not search or copy a growing list for each one.

test_that("a large ledger keeps every entry, in order, with its outcome", {
  led <- new_ledger("spss2rmarkdown")
  n <- 1500L
  for (i in rev(seq_len(n))) {
    id <- sprintf("c%04d", i)
    ledger_register(led, id, paste("COMMAND", i), line = i)
    if (i %% 3L == 0L) ledger_resolve(led, id, "converted")
    if (i %% 3L == 1L) ledger_resolve(led, id, "not_converted", "no converter")
  }
  r <- conversion_result(led)
  expect_identical(vapply(r$entries, function(e) e$line, integer(1)), rev(seq_len(n)))
  expect_identical(unname(r$counts[c("converted", "not_converted", "unaccounted")]), c(500L, 500L, 500L))
  expect_identical(names(r$entries[[1]]), c("id", "directive", "line", "status", "detail"))
  expect_error(ledger_register(led, "c0001", "again"), "already registered")
  expect_error(ledger_resolve(led, "c9999", "converted"), "not registered")
  expect_error(ledger_resolve(led, "c0003", "converted"), "already resolved")
})

test_that("entries are looked up by key, not by searching a vector", {
  led <- new_ledger("spss2rmarkdown")
  for (i in 1:50) ledger_register(led, paste0("id", i), "X")
  held <- eapply(led, length, all.names = TRUE)
  is_env <- vapply(names(held), function(k) is.environment(get(k, envir = led)), logical(1))
  expect_true(any(is_env))
  expect_true(all(unlist(held[!is_env]) <= 1L))
})

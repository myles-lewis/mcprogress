test_that("pmclapply preserves names when progress = TRUE", {
  cases <- list(
    named_atomic = c(a = 1, b = 2, c = 3),
    named_list = list(first = 1:2, second = "x"),
    partial_names = c(a = 1, 2),
    dup_and_na_names = structure(1:3, names = c("a", "a", NA)),
    unnamed_int = 1:3,
    unnamed_char = c("a", "b", "c"),
    empty_named = structure(character(0), names = character(0)),
    data_frame = data.frame(a = 1:2, b = 3:4),
    null_input = NULL
  )

  for (nm in names(cases)) {
    x <- cases[[nm]]
    expected <- parallel::mclapply(x, identity, mc.cores = 1L)
    res_false <- pmclapply(x, identity, progress = FALSE, mc.cores = 1L)
    res_true <- pmclapply(x, identity, progress = TRUE, mc.cores = 1L)

    expect_identical(res_false, expected, info = nm)
    expect_identical(res_true, expected, info = nm)
    expect_identical(names(res_true), names(expected), info = nm)
  }
})

test_that("pmclapply preserves names across multiple cores on Unix", {
  skip_on_os("windows")
  x <- c(a = 1, b = 2, c = 3)
  expected <- parallel::mclapply(x, identity, mc.cores = 2L)
  res <- pmclapply(x, identity, progress = TRUE, mc.cores = 2L)
  expect_identical(res, expected)
})

test_that("pmclapply preserves partial or NULL results when lengths mismatch", {
  skip_if_not_installed("testthat", "3.2.0")
  x <- c(a = 1, b = 2)

  local_mocked_bindings(mclapply = function(...) list(1), .package = "mcprogress")
  expect_identical(pmclapply(x, identity, progress = TRUE, mc.cores = 1L), list(1))

  local_mocked_bindings(mclapply = function(...) NULL, .package = "mcprogress")
  expect_null(pmclapply(x, identity, progress = TRUE, mc.cores = 1L))
})

# test-run_step_options.R — testthat tests for run_step_options()

test_that("returns list with all four keys when called with no args", {
  opts <- run_step_options()
  expect_true(is.list(opts))
  expect_true(all(c("dim", "row", "fun", "source") %in% names(opts)))
})

test_that("all defaults are FALSE", {
  opts <- run_step_options()
  expect_false(opts$dim)
  expect_false(opts$row)

  expect_false(opts$fun)
  expect_false(opts$source)
})

test_that("sets individual flags", {
  old <- run_step_options()
  on.exit(run_step_options(dim = old$dim, row = old$row,
                           fun = old$fun, source = old$source))

  run_step_options(dim = TRUE)
  expect_true(run_step_options()$dim)
  expect_false(run_step_options()$row)

  run_step_options(fun = TRUE, source = TRUE)
  expect_true(run_step_options()$fun)
  expect_true(run_step_options()$source)
})

test_that("rejects non-logical input", {
  expect_error(run_step_options(dim = "yes"))
  expect_error(run_step_options(row = 1))
  expect_error(run_step_options(fun = c(TRUE, FALSE)))
})

test_that("returns options invisibly when setting", {
  old <- run_step_options()
  on.exit(run_step_options(dim = old$dim, row = old$row,
                           fun = old$fun, source = old$source))

  result <- run_step_options(dim = TRUE)
  expect_true(result$dim)
})

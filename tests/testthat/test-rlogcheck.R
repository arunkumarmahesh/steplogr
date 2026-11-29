# test-rlogcheck.R — testthat tests for rlogcheck()

make_log <- function(lines) {
  f <- tempfile(fileext = ".log")
  writeLines(lines, f)
  f
}

# --- Basic functionality -------------------------------------------------------

test_that("clean log returns empty matches", {
  clean_log <- make_log(c(
    "NOTE: Step started at 2026-06-12 09:00:00",
    "NOTE: Object 'adsl' created [254 rows x 28 cols]",
    "NOTE: Step completed (OK)",
    "NOTE: CPU time: 0.10s"
  ))
  res <- rlogcheck(clean_log)
  expect_equal(nrow(res$matches), 0L)
  expect_equal(res$errors, 0L)
  expect_equal(res$warnings, 0L)
})

test_that("detects ERROR: pattern", {
  err_log <- make_log(c(
    "NOTE: Step started",
    "ERROR: Something went wrong",
    "NOTE: Step completed"
  ))
  res <- rlogcheck(err_log)
  expect_true(nrow(res$matches) > 0L)
  expect_true(res$errors >= 1L)
})

test_that("detects WARNING: pattern", {
  warn_log <- make_log(c(
    "NOTE: Step started",
    "WARNING: Missing values detected",
    "NOTE: Step completed"
  ))
  res <- rlogcheck(warn_log)
  expect_true(res$warnings >= 1L)
})

test_that("detects 'Error in' pattern (R-style error)", {
  rerr_log <- make_log(c(
    "NOTE: Step started",
    "Error in read_sas('file.sas7bdat'): file not found",
    "NOTE: Step completed"
  ))
  res <- rlogcheck(rerr_log)
  expect_true(res$errors >= 1L)
})

test_that("detects 'Warning message' pattern", {
  rwarn_log <- make_log(c(
    "NOTE: Step started",
    "Warning message: NAs introduced by coercion",
    "NOTE: Step completed"
  ))
  res <- rlogcheck(rwarn_log)
  expect_true(res$warnings >= 1L)
})

test_that("detects 'not found' pattern", {
  nf_log <- make_log(c(
    "NOTE: Step started",
    "object 'xyz' not found",
    "NOTE: Step completed"
  ))
  res <- rlogcheck(nf_log)
  expect_true(res$errors >= 1L)
})

test_that("case insensitive detection", {
  case_log <- make_log(c(
    "error: lowercase error",
    "ERROR: uppercase error",
    "Error: mixed case error"
  ))
  res <- rlogcheck(case_log)
  expect_equal(nrow(res$matches[res$matches$pattern == "error:", ]), 3L)
})

# --- Parameters ----------------------------------------------------------------

test_that("outfile writes .lst file with expected content", {
  err_log <- make_log(c(
    "NOTE: Step started",
    "ERROR: Something went wrong",
    "NOTE: Step completed"
  ))
  lst_file <- tempfile(fileext = ".lst")
  rlogcheck(err_log, outfile = lst_file)
  expect_true(file.exists(lst_file))
  lst_content <- readLines(lst_file)
  expect_true(any(grepl("LOG SCAN REPORT", lst_content)))
  expect_true(any(grepl("Status", lst_content)))
})

test_that("msgdata adds custom patterns", {
  custom_log <- make_log(c(
    "NOTE: Step started",
    "CUSTOM_CHECK: failed validation",
    "NOTE: Step completed"
  ))
  res <- rlogcheck(custom_log, msgdata = c("custom_check"))
  expect_true("custom_check" %in% res$matches$pattern)
})

test_that("msgdata does not break default patterns", {
  err_log <- make_log(c(
    "NOTE: Step started",
    "ERROR: Something went wrong",
    "NOTE: Step completed"
  ))
  res <- rlogcheck(err_log, msgdata = c("custom_check"))
  expect_true(res$errors >= 1L)
})

test_that("missing logfile throws error", {
  expect_error(rlogcheck("/nonexistent/path.log"), "does not exist")
})

test_that("NULL logfile throws error", {
  expect_error(rlogcheck(NULL), "required")
})

# --- Severity classification ---------------------------------------------------

test_that("ERROR and WARNING sections appear in .lst report", {
  mixed_log <- make_log(c(
    "ERROR: critical failure",
    "WARNING: minor issue",
    "object 'x' not found"
  ))
  lst_mixed <- tempfile(fileext = ".lst")
  rlogcheck(mixed_log, outfile = lst_mixed)
  lst_lines <- readLines(lst_mixed)
  expect_true(any(grepl("ERRORS \\(2\\)", lst_lines)))
  expect_true(any(grepl("WARNINGS \\(1\\)", lst_lines)))
})

test_that("no OTHER section in .lst report", {
  mixed_log <- make_log(c(
    "ERROR: critical failure",
    "WARNING: minor issue"
  ))
  lst_mixed <- tempfile(fileext = ".lst")
  rlogcheck(mixed_log, outfile = lst_mixed)
  lst_lines <- readLines(lst_mixed)
  expect_false(any(grepl("OTHER", lst_lines)))
})

test_that("clean log shows CLEAN status with ERROR: 0 and WARNING: 0", {
  clean_log <- make_log(c(
    "NOTE: Step started",
    "NOTE: Step completed"
  ))
  lst_clean <- tempfile(fileext = ".lst")
  rlogcheck(clean_log, outfile = lst_clean)
  lst_lines <- readLines(lst_clean)
  expect_true(any(grepl("CLEAN", lst_lines)))
  expect_true(any(grepl("ERROR:\\s+0", lst_lines)))
  expect_true(any(grepl("WARNING:\\s+0", lst_lines)))
})

test_that("issues log shows ISSUES FOUND status with counts", {
  err_log <- make_log(c("ERROR: critical failure"))
  lst_err <- tempfile(fileext = ".lst")
  rlogcheck(err_log, outfile = lst_err)
  lst_lines <- readLines(lst_err)
  expect_true(any(grepl("ISSUES FOUND", lst_lines)))
  expect_true(any(grepl("ERROR:\\s+1", lst_lines)))
})

# --- Report content ------------------------------------------------------------

test_that("report contains system metadata", {
  err_log <- make_log(c("ERROR: test"))
  lst_file <- tempfile(fileext = ".lst")
  rlogcheck(err_log, outfile = lst_file)
  lst_lines <- readLines(lst_file)
  expect_true(any(grepl(Sys.info()[["user"]], lst_lines)))
  expect_true(any(grepl("R version", lst_lines)))
  expect_true(any(grepl("Line [0-9]", lst_lines)))
})

test_that("error report includes run_step code block", {
  err_log <- make_log(c(
    "========================================================",
    "=== Step: Derive BMI ===========================================",
    "NOTE: Step started at 2026-10-08 10:01:00",
    "",
    "  bmi <- weight / (height / 100)^2",
    "  foo <- some_undefined_var",
    "",
    "ERROR: object foo not found",
    "NOTE: Step completed (ERROR)",
    "========================================================"
  ))
  lst_file <- tempfile(fileext = ".lst")
  rlogcheck(err_log, outfile = lst_file)
  lst_lines <- readLines(lst_file)
  expect_true(any(grepl("Step: Derive BMI", lst_lines)))
  expect_true(any(grepl("foo <- some_undefined_var", lst_lines)))
})

# --- Edge cases ----------------------------------------------------------------

test_that("empty log file returns 0 matches", {
  empty_log <- make_log(character(0))
  res <- rlogcheck(empty_log)
  expect_equal(nrow(res$matches), 0L)
})

test_that("very long line detected correctly", {
  long_line <- paste0("ERROR: ", paste(rep("x", 1000), collapse = ""))
  long_log <- make_log(c("NOTE: start", long_line, "NOTE: end"))
  res <- rlogcheck(long_log)
  expect_true(nrow(res$matches) > 0L)
})

test_that("multiple patterns on same line all detected", {
  multi_log <- make_log(c("ERROR: file not found and already exists"))
  res <- rlogcheck(multi_log)
  expect_true(nrow(res$matches) >= 2L)
})

test_that("return structure has correct names and columns", {
  err_log <- make_log(c("ERROR: test"))
  res <- rlogcheck(err_log)
  expect_true(all(c("matches", "errors", "warnings") %in% names(res)))
  expect_true(all(c("line_num", "line_text", "pattern") %in% names(res$matches)))
})

test_that("output to stdout does not error", {
  clean_log <- make_log(c("NOTE: ok"))
  expect_no_error(capture.output(rlogcheck(clean_log)))
})

# Authentic run_step() log shape: the header is "=== Step: label ===" on ONE
# line, so a line of nothing but U+2550 is always a block footer.
test_that("finding outside any step is not given the preceding step's block", {
  hdr <- paste0(strrep("\u2550", 3), " Step: real work ", strrep("\u2550", 40))
  ftr <- strrep("\u2550", 60)
  outside_log <- make_log(c(
    hdr,
    "NOTE: Step started at 2026-01-01 00:00:00",
    "",
    "x <- 1",
    "NOTE: Step completed",
    ftr,
    "",
    "Program footer",
    "ERROR: late failure outside any step"
  ))
  lst <- tempfile(fileext = ".lst")
  rlogcheck(outside_log, outfile = lst)
  rpt <- readLines(lst)

  # The finding is still reported ...
  expect_true(any(grepl("late failure outside any step", rpt, fixed = TRUE)))
  # ... but the unrelated step header and its code are not attached to it.
  expect_false(any(grepl("Step: real work", rpt, fixed = TRUE)))
  expect_false(any(grepl("x <- 1", rpt, fixed = TRUE)))
})

test_that("finding inside a step still shows that step's block", {
  hdr <- paste0(strrep("\u2550", 3), " Step: derive aval ", strrep("\u2550", 40))
  ftr <- strrep("\u2550", 60)
  inside_log <- make_log(c(
    hdr,
    "NOTE: Step started at 2026-01-01 00:00:00",
    "",
    "aval <- as.numeric(src)",
    "ERROR: object 'src' not found",
    ftr
  ))
  lst <- tempfile(fileext = ".lst")
  rlogcheck(inside_log, outfile = lst)
  rpt <- readLines(lst)

  expect_true(any(grepl("Step: derive aval", rpt, fixed = TRUE)))
  expect_true(any(grepl("aval <- as.numeric(src)", rpt, fixed = TRUE)))
})

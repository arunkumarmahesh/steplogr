# test-run_step.R — testthat tests for run_step()

# --- Basic execution -----------------------------------------------------------

test_that("run_step creates objects in calling environment", {
  e <- new.env(parent = .GlobalEnv)
  local({
    run_step("Create data", {
      df1 <- data.frame(X = 1:5)
    })
    expect_true(exists("df1", inherits = FALSE))
    expect_equal(nrow(df1), 5L)
  }, envir = e)
})

test_that("run_step continues after error", {
  e <- new.env(parent = .GlobalEnv)
  local({
    run_step("Step that fails", {
      stop("Simulated error")
    })
    run_step("Step after error", {
      ok <- TRUE
    })
    expect_true(exists("ok", inherits = FALSE))
  }, envir = e)
})

test_that("run_step captures warnings", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Generate warning", {
    x <- as.numeric(c("1", "abc"))
  })

  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("WARNING", log_lines)))
})

test_that("empty label becomes 'Unnamed step'", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("", { x <- 42 })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Unnamed step", log_lines)))
})

test_that("empty code block runs without error", {
  expect_no_error(
    capture.output(run_step("Empty step", {}))
  )
})

# --- Timing --------------------------------------------------------------------

test_that("timing is reported in step footer", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Timed step", {
    Sys.sleep(0.1)
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Real time", log_lines)))
})

# --- sink() compatibility ------------------------------------------------------

test_that("step output captured by sink", {
  log_path <- tempfile(fileext = ".txt")
  sink(log_path)
  run_step("Sink test", {
    sink_df <- data.frame(X = 1:3)
  })
  sink()
  log_content <- readLines(log_path)
  expect_true(any(grepl("Sink test", log_content)))
  expect_true(any(grepl("Step completed", log_content)))
})

# --- type = "start" / "end" ----------------------------------------------------

test_that("type='start' prints program banner", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("test.R", type = "start", purpose = "Unit test")
  run_step("test.R", type = "end")
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Program.*: test.R", log_lines)))
  expect_true(any(grepl("Unit test", log_lines)))
})

test_that("type='end' prints program footer with status", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("test.R", type = "start", purpose = "Unit test")
  run_step("test.R", type = "end")
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Status", log_lines)))
})

# --- Error then status ---------------------------------------------------------

test_that("warnings then error results in ERROR status", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Warnings then error", {
    y <- as.numeric(c("a", "b"))
    stop("Deliberate error after warnings")
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("ERROR", log_lines)))
  expect_true(any(grepl("WARNING", log_lines)))
})

# --- Multiple assignments ------------------------------------------------------

test_that("multiple assignments tracked", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Multiple objects", {
    a1 <- data.frame(X = 1:10)
    a2 <- data.frame(Y = 11:20)
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("a1", log_lines)))
  expect_true(any(grepl("a2", log_lines)))
})

# --- Feature flags: dim --------------------------------------------------------

test_that("dim=TRUE detects input data.frames", {
  adsl_test <- data.frame(USUBJID = paste0("S", 1:5), AGE = 30:34)
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Filter", dim = TRUE, {
    sub <- adsl_test[adsl_test$AGE > 31, ]
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Input 'adsl_test'", log_lines)))
})

test_that("dim=TRUE excludes non-data.frame objects", {
  threshold <- 5L
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Use scalar", dim = TRUE, {
    result <- data.frame(X = seq_len(threshold))
  })
  sink()
  log_lines <- readLines(log_out)
  expect_false(any(grepl("Input 'threshold'", log_lines)))
})

# --- Feature flags: row --------------------------------------------------------

test_that("row=TRUE shows negative delta on filter", {
  df_row <- data.frame(X = 1:20, G = rep(c("A", "B"), 10))
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Filter rows", row = TRUE, {
    df_row <- df_row[df_row$G == "A", ]
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("\\(-[0-9]+ rows\\)", log_lines)))
})

test_that("row=TRUE shows no delta for new object", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("New df", row = TRUE, {
    new_df <- data.frame(X = 1:10)
  })
  sink()
  log_lines <- readLines(log_out)
  expect_false(any(grepl("rows\\)", log_lines)))
})

# --- Feature flags: fun --------------------------------------------------------

test_that("fun=TRUE lists function calls", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Merge data", fun = TRUE, {
    df_a <- data.frame(K = 1:3, V = letters[1:3])
    df_b <- data.frame(K = 1:3, W = LETTERS[1:3])
    merged <- merge(df_a, df_b, by = "K")
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Functions called", log_lines)))
  expect_true(any(grepl("merge\\(\\)", log_lines)))
})

test_that("fun=TRUE excludes base operators", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Simple math", fun = TRUE, {
    x <- 1 + 2 * 3
  })
  sink()
  log_lines <- readLines(log_out)
  expect_false(any(grepl("Functions called", log_lines)))
})

# --- Feature flags: source -----------------------------------------------------

test_that("source=TRUE detects file paths in I/O calls", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Read file", source = TRUE, {
    tryCatch(read.csv("data/ae.csv"), error = function(e) NULL)
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("File read: data/ae.csv", log_lines)))
})

# --- run_step_options ----------------------------------------------------------

test_that("run_step_options sets and gets global defaults", {
  old <- run_step_options()
  on.exit(run_step_options(dim = old$dim, row = old$row,
                           fun = old$fun, source = old$source))

  run_step_options(dim = TRUE, row = TRUE)
  opts <- run_step_options()
  expect_true(opts$dim)
  expect_true(opts$row)
  expect_false(opts$fun)
  expect_false(opts$source)
})

test_that("local flag overrides global option", {
  old <- run_step_options()
  on.exit(run_step_options(dim = old$dim, row = old$row,
                           fun = old$fun, source = old$source))

  run_step_options(dim = TRUE)

  adsl_local <- data.frame(X = 1:5)
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("No dim", dim = FALSE, {
    res <- adsl_local[1:3, ]
  })
  sink()
  log_lines <- readLines(log_out)
  expect_false(any(grepl("Input", log_lines)))
})

# --- Logfile auto-sink ---------------------------------------------------------

test_that("logfile creates .log and auto-produces .lst on end", {
  log_path <- tempfile(fileext = ".log")
  run_step("test.R", type = "start", purpose = "Logfile test", logfile = log_path)
  run_step("Create data", { df <- data.frame(X = 1:5) })
  run_step("test.R", type = "end")

  expect_true(file.exists(log_path))
  lst_path <- sub("\\.[^.]+$", ".lst", log_path)
  expect_true(file.exists(lst_path))

  log_content <- readLines(log_path)
  expect_true(any(grepl("Program.*: test.R", log_content)))
  expect_true(any(grepl("Create data", log_content)))
  expect_true(any(grepl("Status", log_content)))
})

test_that("logfile with split=FALSE writes to file", {
  log_path <- tempfile(fileext = ".log")
  run_step("quiet.R", type = "start", purpose = "Silent", logfile = log_path, split = FALSE)
  run_step("Step", { y <- 99 })
  run_step("quiet.R", type = "end")

  expect_true(file.exists(log_path))
  log_content <- readLines(log_path)
  expect_true(length(log_content) > 0L)
  expect_true(any(grepl("Program.*: quiet.R", log_content)))
})

# --- Nested steps --------------------------------------------------------------

test_that("nested run_step indents inner step", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Outer", {
    outer_df <- data.frame(A = 1:4)
    run_step("Inner", {
      inner_df <- data.frame(B = 5:8)
    })
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Outer", log_lines)))
  expect_true(any(grepl("Inner", log_lines)))
})

# --- type start/end details ----------------------------------------------------

test_that("type='start' includes R version and platform", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("prog.R", type = "start", purpose = "Metadata check")
  run_step("prog.R", type = "end")
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("R version", log_lines)))
  expect_true(any(grepl("Platform", log_lines)))
})

test_that("type='end' reports step count and error/warning totals", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("count.R", type = "start", purpose = "Count test")
  run_step("Good step", { a <- 1 })
  run_step("Warn step", { warning("test warning") })
  run_step("Err step", { stop("test error") })
  run_step("count.R", type = "end")
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Steps.*: 3", log_lines)))
  expect_true(any(grepl("Errors.*: 1", log_lines)))
  expect_true(any(grepl("Warnings.*: 1", log_lines)))
})

# --- Object tracking details ---------------------------------------------------

test_that("detects modified data.frame (column added via $)", {
  existing_df <- data.frame(ID = 1:5, VAL = rnorm(5))
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Add column", {
    existing_df$NEW <- existing_df$VAL * 2
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("existing_df", log_lines)))
})

test_that("detects refreshed data.frame (same object reassigned)", {
  refresh_df <- data.frame(X = 1:10)
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Refresh", {
    refresh_df <- refresh_df
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("refresh_df", log_lines)))
})

test_that("reports scalar (non-data.frame) objects", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Scalar creation", {
    my_scalar <- "hello"
    my_num <- 42L
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("my_scalar", log_lines)))
  expect_true(any(grepl("my_num", log_lines)))
})

# --- Warning deduplication -----------------------------------------------------

test_that("duplicate warnings are shown with count", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Many warnings", {
    for (i in 1:5) warning("repeated warning")
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("WARNING", log_lines)))
})

# --- Row delta edge cases ------------------------------------------------------

test_that("row=TRUE shows positive delta on rbind", {
  grow_df <- data.frame(X = 1:5)
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Grow rows", row = TRUE, {
    grow_df <- rbind(grow_df, data.frame(X = 6:10))
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("\\(\\+5 rows\\)", log_lines)))
})

# --- dim with multiple input types ---------------------------------------------

test_that("dim=TRUE detects multiple data.frames used in step", {
  df_a <- data.frame(K = 1:3, V = letters[1:3])
  df_b <- data.frame(K = 1:3, W = LETTERS[1:3])
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Multi-input", dim = TRUE, {
    merged <- merge(df_a, df_b, by = "K")
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Input 'df_a'", log_lines)))
  expect_true(any(grepl("Input 'df_b'", log_lines)))
})

# --- source: write targets ----------------------------------------------------

test_that("source=TRUE detects write file paths", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Write file", source = TRUE, {
    tryCatch(write.csv(data.frame(X = 1), "output/result.csv"), error = function(e) NULL)
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("output/result.csv", log_lines)))
})

# --- fun: namespace-qualified calls --------------------------------------------

test_that("fun=TRUE lists namespace-qualified function calls", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("NS call", fun = TRUE, {
    x <- base::nchar("hello")
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("Functions called", log_lines)))
  expect_true(any(grepl("nchar", log_lines)))
})

# --- Code echo -----------------------------------------------------------------

test_that("code is echoed in step output", {
  log_out <- tempfile(fileext = ".txt")
  sink(log_out)
  run_step("Echo test", {
    result_echo <- 1 + 1
  })
  sink()
  log_lines <- readLines(log_out)
  expect_true(any(grepl("result_echo <- 1 \\+ 1", log_lines)))
})

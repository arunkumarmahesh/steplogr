# Tests for code paths not exercised by the original suite.
# Each block names the run_step()/rlogcheck() behaviour it covers.

# Temporarily replace a base closure (used for Sys.info(), whose "unknown"
# user branch cannot be triggered on a normal CI runner).
# Returns a function that restores the original; call it via on.exit().
mock_base <- function(name, value) {
  base_ns  <- .BaseNamespaceEnv
  original <- get(name, envir = base_ns)
  unlockBinding(name, base_ns)
  assign(name, value, envir = base_ns)
  lockBinding(name, base_ns)
  function() {
    unlockBinding(name, base_ns)
    assign(name, original, envir = base_ns)
    lockBinding(name, base_ns)
  }
}

na_cpu_proc_time <- function() {
  structure(c(NA_real_, NA_real_, 0, NA_real_, NA_real_),
            names = c("user.self", "sys.self", "elapsed",
                      "user.child", "sys.child"),
            class = "proc_time")
}

# Close the program state so tests do not leak into each other.
reset_program <- function() {
  invisible(capture.output(run_step("reset", type = "end")))
}

# ---------------------------------------------------------------------------
# Messages inside a step
# ---------------------------------------------------------------------------

test_that("message() inside a step is logged as NOTE: [message]", {
  out <- capture.output(run_step("msg", { message("hello from step") }),
                        type = "output")
  expect_true(any(grepl("NOTE: [message] hello from step", out, fixed = TRUE)))
  expect_true(any(grepl("Step completed (OK)", out, fixed = TRUE)))
})

test_that("blank message() is dropped", {
  out <- capture.output(run_step("blank msg", { message("") }))
  expect_false(any(grepl("[message]", out, fixed = TRUE)))
})

# ---------------------------------------------------------------------------
# source = TRUE: file path detection
# ---------------------------------------------------------------------------

test_that("source detects namespaced reads such as haven::read_sas()", {
  skip_if_not_installed("haven")
  out <- capture.output(
    run_step("ns read", { d <- haven::read_sas("sdtm/dm.sas7bdat") },
             source = TRUE)
  )
  expect_true(any(grepl("NOTE: File read: sdtm/dm.sas7bdat", out,
                        fixed = TRUE)))
})

test_that("source detects a path given by name, not in first position", {
  f <- tempfile(fileext = ".csv")
  write.csv(data.frame(a = 1:2), f, row.names = FALSE)
  out <- capture.output(eval(bquote(
    run_step("named arg", { d <- read.csv(header = TRUE, file = .(f)) },
             source = TRUE)
  )))
  expect_true(any(grepl(paste0("NOTE: File read: ", f), out, fixed = TRUE)))
})

test_that("source reports nothing when the path is not a string literal", {
  pth <- tempfile(fileext = ".csv")
  write.csv(data.frame(a = 1), pth, row.names = FALSE)
  out <- capture.output(
    run_step("var path", {
      d1 <- read.csv(pth)
      d2 <- read.csv(pth, header = TRUE)
    }, source = TRUE)
  )
  expect_false(any(grepl("File read", out, fixed = TRUE)))
})

# ---------------------------------------------------------------------------
# dim = TRUE: input detection on the left-hand side of assignments
# ---------------------------------------------------------------------------

test_that("dim reports the data frame modified via $, [[ and [<-", {
  adsl <- data.frame(AGE = c(30, 70), SEX = c("F", "M"))
  out <- capture.output(
    run_step("lhs subset", {
      adsl$AGEGR1 <- ifelse(adsl$AGE >= 65, ">=65", "<65")
      adsl[["FLAG"]] <- "Y"
    }, dim = TRUE)
  )
  expect_true(any(grepl("NOTE: Input 'adsl' [2 rows x 2 cols]", out,
                        fixed = TRUE)))
})

test_that("dim reports the data frame modified via a replacement function", {
  advs <- data.frame(a = 1, b = 2)
  out <- capture.output(
    run_step("names<-", { names(advs) <- c("x", "y") }, dim = TRUE)
  )
  expect_true(any(grepl("NOTE: Input 'advs' [1 rows x 2 cols]", out,
                        fixed = TRUE)))
})

test_that("dim ignores symbols inside pkg::name references", {
  out <- capture.output(run_step("ns value", { k <- base::pi }, dim = TRUE))
  expect_false(any(grepl("Input 'base'", out, fixed = TRUE)))
  expect_false(any(grepl("Input 'pi'", out, fixed = TRUE)))
})

test_that("dim reports inputs passed to a pkg::fn() call (#3)", {
  adsl <- data.frame(AGE = c(30, 70))
  out <- capture.output(
    run_step("ns input", { old <- base::subset(adsl, AGE > 50) }, dim = TRUE)
  )
  expect_true(any(grepl("NOTE: Input 'adsl' [2 rows x 1 cols]", out,
                        fixed = TRUE)))
})

test_that("assignments nested inside a pkg::fn() call are tracked (#3)", {
  dm <- data.frame(id = 1:3)
  out <- capture.output(
    run_step("nested", {
      invisible(base::identity(dm <- dm[1, , drop = FALSE]))
    }, row = TRUE)
  )
  expect_true(any(grepl("NOTE: Object 'dm' created [1 rows x 1 cols] (-2 rows)",
                        out, fixed = TRUE)))
})

# ---------------------------------------------------------------------------
# row = TRUE and object reporting
# ---------------------------------------------------------------------------

test_that("row reports (rows unchanged) when the row count is the same", {
  dm <- data.frame(id = 3:1)
  out <- capture.output(
    run_step("sort", { dm <- dm[order(dm$id), , drop = FALSE] }, row = TRUE)
  )
  expect_true(any(grepl("(rows unchanged)", out, fixed = TRUE)))
})

test_that("an object assigned NULL is not reported", {
  out <- capture.output(run_step("null obj", { gone <- NULL }))
  expect_false(any(grepl("Object 'gone'", out, fixed = TRUE)))
})

# ---------------------------------------------------------------------------
# fun = TRUE: long function lists are truncated
# ---------------------------------------------------------------------------

test_that("more than 10 functions are shown as first 10 plus (+n more)", {
  out <- capture.output(
    run_step("many fns", {
      z <- round(sqrt(abs(exp(log(mean(sum(max(min(range(seq_len(12)))))))))))
      z <- nchar(toupper(as.character(z)))
    }, fun = TRUE)
  )
  fn_line <- out[grepl("Functions called", out, fixed = TRUE)]
  expect_length(fn_line, 1L)
  expect_match(fn_line, "... (+4 more)", fixed = TRUE)
})

# ---------------------------------------------------------------------------
# Step header with a very long label
# ---------------------------------------------------------------------------

test_that("a label longer than the line width still gets a header", {
  long <- strrep("L", 80)
  out <- capture.output(run_step(long, { x <- 1 }))
  hdr <- out[grepl("Step: ", out, fixed = TRUE)]
  expect_match(hdr, paste0("Step: ", long, " \u2550$"))
})

# ---------------------------------------------------------------------------
# type = "start" / "end"
# ---------------------------------------------------------------------------

test_that("start and end without a label use 'Unnamed program'", {
  out1 <- capture.output(run_step(type = "start"))
  out2 <- capture.output(run_step(type = "end"))
  expect_true(any(grepl("Program     : Unnamed program", out1, fixed = TRUE)))
  expect_true(any(grepl("Program     : Unnamed program", out2, fixed = TRUE)))
})

test_that("start and end evaluate an optional expr in the caller", {
  capture.output(run_step("p.R", { started <- TRUE }, type = "start"))
  capture.output(run_step("p.R", { ended <- TRUE }, type = "end"))
  expect_true(started)
  expect_true(ended)
  # an error inside the optional expr is swallowed
  expect_silent(capture.output(run_step("p.R", stop("boom"), type = "start")))
  expect_silent(capture.output(run_step("p.R", stop("boom"), type = "end")))
})

test_that("end without a matching start prints no timing lines", {
  reset_program()
  out <- capture.output(run_step("orphan.R", type = "end"))
  expect_true(any(grepl("Status      : COMPLETE", out, fixed = TRUE)))
  expect_false(any(grepl("CPU time", out, fixed = TRUE)))
})

test_that("program with warnings but no errors ends COMPLETE (with warnings)", {
  capture.output({
    run_step("w.R", type = "start")
    run_step("warn", { warning("watch out") })
    out <- capture.output(run_step("w.R", type = "end"))
  })
  expect_true(any(grepl("COMPLETE (with warnings)", out, fixed = TRUE)))
  expect_true(any(grepl("Warnings    : 1", out, fixed = TRUE)))
})

# ---------------------------------------------------------------------------
# Platform-dependent branches (mocked)
# ---------------------------------------------------------------------------

test_that("author falls back to USER / LOGNAME when user is unknown", {
  fake_info <- Sys.info()
  fake_info[["user"]] <- "unknown"
  saved_env <- Sys.getenv(c("USER", "LOGNAME"), unset = NA)
  on.exit({
    for (v in names(saved_env)) {
      if (is.na(saved_env[[v]])) Sys.unsetenv(v)
      else do.call(Sys.setenv, setNames(list(saved_env[[v]]), v))
    }
  }, add = TRUE)

  Sys.setenv(USER = "from_user_var")
  restore <- mock_base("Sys.info", function() fake_info)
  out <- capture.output(run_step("u.R", type = "start"))
  restore()
  expect_true(any(grepl("User        : from_user_var", out, fixed = TRUE)))
  reset_program()

  Sys.setenv(USER = "", LOGNAME = "from_logname")
  restore <- mock_base("Sys.info", function() fake_info)
  out <- capture.output(run_step("u.R", type = "start"))
  restore()
  expect_true(any(grepl("User        : from_logname", out, fixed = TRUE)))
  reset_program()
})

test_that("program footer falls back to elapsed time when CPU time is NA", {
  capture.output(run_step("cpu.R", type = "start"))
  # Simulate a platform where proc.time() has no user/system CPU figures.
  state <- steplogr:::.run_step_state
  state$prog_start <- na_cpu_proc_time()
  out_end <- capture.output(run_step("cpu.R", type = "end"))
  cpu_line <- out_end[grepl("CPU time", out_end, fixed = TRUE)]
  expect_length(cpu_line, 1L)
  expect_false(grepl("NA", cpu_line, fixed = TRUE))
})

# ---------------------------------------------------------------------------
# rlogcheck(): invalid msgdata
# ---------------------------------------------------------------------------

test_that("rlogcheck warns and ignores non-character msgdata", {
  lf <- tempfile(fileext = ".log")
  writeLines(c("NOTE: all good", "ERROR: broken"), lf)
  expect_warning(
    res <- rlogcheck(lf, outfile = tempfile(fileext = ".lst"), msgdata = 123),
    "'msgdata' must be a character vector"
  )
  expect_equal(res$errors, 1L)
})

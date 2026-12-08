# Internal state \u2014 persists across calls without polluting global env.
.run_step_state <- new.env(parent = emptyenv())
.run_step_state$depth         <- 0L
.run_step_state$reported      <- character(0)
.run_step_state$prog_start    <- NULL
.run_step_state$prog_ts       <- NULL
.run_step_state$prog_errors   <- 0L
.run_step_state$prog_warnings <- 0L
.run_step_state$prog_steps    <- 0L
.run_step_state$options       <- list(
  dim    = FALSE,
  row    = FALSE,
  fun    = FALSE,
  source = FALSE
)
.run_step_state$log_con       <- NULL
.run_step_state$logfile       <- NULL


# Name of the function a call invokes, or "" when the call's head is not a
# plain symbol (e.g. `pkg::fn(...)` or `(function(x) x)(...)`).
# as.character() on such a head returns a vector of length > 1, which made
# the `%in% ... &&` tests below error (R >= 4.3) and skip the whole call.
.rs_call_name <- function(e) {
  head <- e[[1L]]
  if (is.symbol(head)) as.character(head) else ""
}


# AST walker: LHS assignment targets
.rs_find_write_targets <- function(expr) {
  acc <- new.env()
  acc$targets <- character(0)

  .walk <- function(e) {
    if (is.symbol(e) || !is.recursive(e)) return()
    fn <- .rs_call_name(e)
    if (fn %in% c("<-", "=") && length(e) >= 3L) {
      lhs <- e[[2L]]
      if (is.symbol(lhs)) {
        acc$targets <- c(acc$targets, as.character(lhs))
      } else if (is.call(lhs)) {
        op <- .rs_call_name(lhs)
        if (op %in% c("$", "[[", "[") && is.symbol(lhs[[2L]])) {
          acc$targets <- c(acc$targets, as.character(lhs[[2L]]))
        }
      }
    }
    for (i in seq_along(e)) {
      tryCatch(.walk(e[[i]]), error = function(x) NULL)
    }
  }

  .walk(expr)
  unique(acc$targets)
}


# AST walker: RHS read symbols (for dim)
.rs_find_read_sources <- function(expr) {
  acc <- new.env()
  acc$reads <- character(0)

  .walk <- function(e, in_lhs = FALSE) {
    if (is.symbol(e)) {
      if (!in_lhs) acc$reads <- c(acc$reads, as.character(e))
      return()
    }
    if (!is.recursive(e)) return()

    fn <- .rs_call_name(e)

    if (fn %in% c("<-", "=", "<<-") && length(e) >= 3L) {
      lhs <- e[[2L]]
      if (is.symbol(lhs)) {
        # Simple assignment: LHS is write-only, walk RHS normally
      } else if (is.call(lhs)) {
        op <- .rs_call_name(lhs)
        if (op %in% c("$", "[[", "[") && length(lhs) >= 2L) {
          if (is.symbol(lhs[[2L]])) acc$reads <- c(acc$reads, as.character(lhs[[2L]]))
          if (length(lhs) >= 3L) {
            for (i in 3L:length(lhs)) tryCatch(.walk(lhs[[i]]), error = function(x) NULL)
          }
        } else {
          for (i in 2L:length(lhs)) tryCatch(.walk(lhs[[i]]), error = function(x) NULL)
        }
      }
      tryCatch(.walk(e[[3L]]), error = function(x) NULL)
      return()
    }

    if (fn %in% c("::", ":::")) return()

    if (length(e) >= 2L) {
      for (i in 2L:length(e)) {
        tryCatch(.walk(e[[i]]), error = function(x) NULL)
      }
    }
  }

  .walk(expr)
  unique(acc$reads)
}


# AST walker: function names (for fun)
.rs_find_function_calls <- function(expr) {
  acc <- new.env()
  acc$calls <- character(0)

  exclude <- c(
    "<-", "=", "<<-", "->", "->>",
    "{", "(", "[[", "[", "$",
    "+", "-", "*", "/", "^", "%%", "%/%",
    "==", "!=", "<", ">", "<=", ">=",
    "&", "&&", "|", "||", "!",
    "~", ":", "::", ":::",
    "c", "list", "return", "function",
    "if", "else", "for", "while", "repeat", "break", "next",
    "%>%", "|>", "%in%",
    "library", "require"
  )

  .walk <- function(e) {
    if (is.symbol(e) || !is.recursive(e)) return()

    fn_node <- e[[1L]]
    fn_name <- NULL

    if (is.symbol(fn_node)) {
      fn_name <- as.character(fn_node)
    } else if (is.call(fn_node)) {
      op <- tryCatch(as.character(fn_node[[1L]]), error = function(x) "")
      if (op %in% c("::", ":::") && length(fn_node) == 3L) {
        pkg <- tryCatch(as.character(fn_node[[2L]]), error = function(x) "")
        fun <- tryCatch(as.character(fn_node[[3L]]), error = function(x) "")
        fn_name <- paste0(pkg, "::", fun)
      }
    }

    if (!is.null(fn_name) && !(fn_name %in% exclude)) {
      acc$calls <- c(acc$calls, fn_name)
    }

    for (i in seq_along(e)) {
      tryCatch(.walk(e[[i]]), error = function(x) NULL)
    }
  }

  .walk(expr)
  unique(acc$calls)
}


# AST walker: I/O file paths (for source)
.rs_find_io_file_paths <- function(expr) {
  acc <- new.env()
  acc$paths <- character(0)

  io_functions <- c(
    "read_sas", "read_xpt", "read_dta",
    "read.csv", "read.csv2", "read.table", "read.delim",
    "readRDS", "read_csv", "read_tsv",
    "read_parquet", "fread", "read.xlsx", "read_excel",
    "load"
  )

  io_ns_functions <- c(
    "haven::read_sas", "haven::read_xpt", "haven::read_dta",
    "readr::read_csv", "readr::read_tsv",
    "arrow::read_parquet",
    "data.table::fread",
    "openxlsx::read.xlsx", "readxl::read_excel"
  )

  .extract_path <- function(call_expr) {
    if (length(call_expr) >= 2L) {
      arg <- call_expr[[2L]]
      if (is.character(arg) && length(arg) == 1L) return(arg)
    }
    arg_names <- names(call_expr)
    if (!is.null(arg_names)) {
      for (nm in c("file", "path", "data_file")) {
        idx <- match(nm, arg_names)
        if (!is.na(idx)) {
          val <- call_expr[[idx]]
          if (is.character(val) && length(val) == 1L) return(val)
        }
      }
    }
    NULL
  }

  .walk <- function(e) {
    if (is.symbol(e) || !is.recursive(e)) return()

    fn_node <- e[[1L]]
    fn_name <- NULL

    if (is.symbol(fn_node)) {
      fn_name <- as.character(fn_node)
    } else if (is.call(fn_node)) {
      op <- tryCatch(as.character(fn_node[[1L]]), error = function(x) "")
      if (op %in% c("::", ":::") && length(fn_node) == 3L) {
        pkg <- tryCatch(as.character(fn_node[[2L]]), error = function(x) "")
        fun <- tryCatch(as.character(fn_node[[3L]]), error = function(x) "")
        fn_name <- paste0(pkg, "::", fun)
      }
    }

    if (!is.null(fn_name)) {
      bare_name <- sub("^.*::", "", fn_name)
      if (fn_name %in% io_ns_functions || bare_name %in% io_functions) {
        p <- .extract_path(e)
        if (!is.null(p)) acc$paths <- c(acc$paths, p)
      }
    }

    for (i in seq_along(e)) {
      tryCatch(.walk(e[[i]]), error = function(x) NULL)
    }
  }

  .walk(expr)
  unique(acc$paths)
}


#' SAS-style step-by-step execution logger
#'
#' Wraps a code block and produces SAS-style log output including step
#' delimiters, code echo, NOTE/WARNING/ERROR messages, object creation
#' reports, timing, and optional feature flags for input detection, row
#' deltas, function summaries, and file source tracking.
#'
#' @param label Character. Step description, or program name for
#'   `type = "start"` / `type = "end"`.
#' @param expr Expression. Code block to execute (not used for
#'   `type = "start"` / `type = "end"`).
#' @param type Character. One of `"step"` (default), `"start"`, or `"end"`.
#' @param purpose Character. Program purpose (only for `type = "start"`).
#' @param dim Logical or NULL. Report input data.frame dimensions.
#'   NULL uses the global default from [run_step_options()].
#' @param row Logical or NULL. Report row count deltas on reassignment.
#'   NULL uses the global default.
#' @param fun Logical or NULL. List functions called in this step.
#'   NULL uses the global default.
#' @param source Logical or NULL. Report file paths from I/O functions.
#'   NULL uses the global default.
#' @param logfile Character or NULL. Path for .log file. When provided in
#'   `type = "start"`, auto-manages sink open/close and .lst production.
#' @param split Logical. If TRUE (default), output to both console and file.
#'   If FALSE, output to file only. Only meaningful with `logfile`.
#'
#' @return Invisibly returns NULL. The primary output is the log text printed
#'   to the console (and optionally to the log file).
#'
#' @examples
#' # Steps print a SAS-style log to the console
#' run_step("Create data", {
#'   df <- data.frame(id = 1:5, val = c(10, 20, 30, 40, 50))
#' })
#'
#' run_step("Filter rows", {
#'   df <- df[df$val > 20, , drop = FALSE]
#' }, row = TRUE)
#'
#' # Full program with a log file in a temporary folder
#' log_file <- file.path(tempdir(), "demo.log")
#' run_step("demo.R", type = "start", purpose = "Example program",
#'          logfile = log_file)
#' run_step("Summarise", {
#'   total <- sum(df$val)
#' })
#' run_step("demo.R", type = "end")
#'
#' # Clean up
#' unlink(file.path(tempdir(), c("demo.log", "demo.lst")))
#'
#' @export
run_step <- function(label, expr, type = "step", purpose = "",
                     dim = NULL, row = NULL, fun = NULL, source = NULL,
                     logfile = NULL, split = TRUE) {

  LINE_WIDTH <- 66L
  BORDER     <- strrep("\u2550", LINE_WIDTH)

  # =========================================================================
  # TYPE = "start" \u2014 Program-level banner
  # =========================================================================
  if (type == "start") {

    .run_step_state$prog_start    <- proc.time()
    .run_step_state$prog_ts       <- Sys.time()
    .run_step_state$prog_errors   <- 0L
    .run_step_state$prog_warnings <- 0L
    .run_step_state$prog_steps    <- 0L

    if (!is.null(logfile)) {
      if (split) {
        cat(sprintf("NOTE: Log opened: %s (console + file)\n", logfile))
      } else {
        cat(sprintf("NOTE: Log opened: %s (file only)\n", logfile))
      }
      .run_step_state$logfile <- logfile
      .run_step_state$log_con <- file(logfile, open = "wt")
      sink(.run_step_state$log_con, split = split)
      sink(.run_step_state$log_con, type = "message")
    }

    if (missing(label) || !nzchar(trimws(as.character(label)))) {
      label <- "Unnamed program"
    }

    author <- tryCatch({
      u <- Sys.info()[["user"]]
      if (is.null(u) || !nzchar(u) || u == "unknown") {
        u <- Sys.getenv("USER", unset = "")
        if (!nzchar(u)) u <- Sys.getenv("LOGNAME", unset = "unknown")
      }
      u
    }, error = function(e) "unknown")

    start_ts <- format(.run_step_state$prog_ts, "%Y-%m-%d %H:%M:%S %Z")

    cat(BORDER, "\n", sep = "")
    cat(BORDER, "\n", sep = "")
    cat("\n")
    cat(sprintf("%-12s: %s\n", "Program", label))
    if (nzchar(purpose)) cat(sprintf("%-12s: %s\n", "Purpose", purpose))
    cat(sprintf("%-12s: %s\n", "User", author))
    cat(sprintf("%-12s: %s\n", "Run date", start_ts))
    cat("\n")
    cat(sprintf("%-12s: %s\n", "R version", R.version.string))
    cat(sprintf("%-12s: %s\n", "Platform", R.version$platform))
    cat(sprintf("%-12s: %s\n", "OS",
                tryCatch(sessionInfo()$running, error = function(e) .Platform$OS.type)))
    cat("\n")
    cat(BORDER, "\n", sep = "")
    cat(BORDER, "\n\n", sep = "")

    if (!missing(expr)) {
      captured_expr <- substitute(expr)
      caller_env    <- parent.frame()
      tryCatch(eval(captured_expr, envir = caller_env), error = function(e) NULL)
    }

    return(invisible(NULL))
  }

  # =========================================================================
  # TYPE = "end" \u2014 Program-level footer
  # =========================================================================
  if (type == "end") {

    if (missing(label) || !nzchar(trimws(as.character(label)))) {
      label <- "Unnamed program"
    }

    end_ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")

    if (!is.null(.run_step_state$prog_start)) {
      diff      <- proc.time() - .run_step_state$prog_start
      cpu_total <- unname(diff["user.self"] + diff["sys.self"])
      wal_total <- unname(diff["elapsed"])
      if (is.na(cpu_total)) cpu_total <- wal_total
    } else {
      cpu_total <- NA_real_
      wal_total <- NA_real_
    }

    if (.run_step_state$prog_errors > 0L) {
      overall_status <- "COMPLETE (with errors)"
    } else if (.run_step_state$prog_warnings > 0L) {
      overall_status <- "COMPLETE (with warnings)"
    } else {
      overall_status <- "COMPLETE"
    }

    cat(BORDER, "\n", sep = "")
    cat(BORDER, "\n", sep = "")
    cat("\n")
    cat(sprintf("%-12s: %s\n", "Program", label))
    cat(sprintf("%-12s: %s\n", "Status", overall_status))
    cat(sprintf("%-12s: %s\n", "End date", end_ts))
    cat(sprintf("%-12s: %d\n", "Steps", .run_step_state$prog_steps))
    cat(sprintf("%-12s: %d\n", "Errors", .run_step_state$prog_errors))
    cat(sprintf("%-12s: %d\n", "Warnings", .run_step_state$prog_warnings))
    if (!is.na(cpu_total)) {
      cat(sprintf("%-12s: %.2fs\n", "CPU time", cpu_total))
      cat(sprintf("%-12s: %.2fs\n", "Real time", wal_total))
    }
    cat("\n")
    cat(BORDER, "\n", sep = "")
    cat(BORDER, "\n\n", sep = "")

    if (!missing(expr)) {
      captured_expr <- substitute(expr)
      caller_env    <- parent.frame()
      tryCatch(eval(captured_expr, envir = caller_env), error = function(e) NULL)
    }

    if (!is.null(.run_step_state$log_con)) {
      sink(type = "message")
      sink()
      close(.run_step_state$log_con)

      log_path <- .run_step_state$logfile
      cat(sprintf("NOTE: Log closed: %s\n", log_path))

      lst_path <- sub("\\.[^.]+$", ".lst", log_path)
      if (exists("rlogcheck", mode = "function")) {
        rlogcheck(log_path, outfile = lst_path) # nolint: object_usage_linter.
        cat(sprintf("NOTE: Validation: %s produced\n", lst_path))
      }

      .run_step_state$log_con <- NULL
      .run_step_state$logfile <- NULL
    }

    .run_step_state$prog_start    <- NULL
    .run_step_state$prog_ts       <- NULL
    .run_step_state$prog_errors   <- 0L
    .run_step_state$prog_warnings <- 0L
    .run_step_state$prog_steps    <- 0L

    return(invisible(NULL))
  }

  # =========================================================================
  # TYPE = "step" \u2014 Normal step execution (default)
  # =========================================================================

  captured_expr <- substitute(expr)
  caller_env    <- parent.frame()

  if (missing(label) || !nzchar(trimws(as.character(label)))) {
    label <- "Unnamed step"
  }

  .step_acc <- new.env()
  .step_acc$step_status   <- "OK"
  .step_acc$warnings_list <- character(0)
  .step_acc$error_msg     <- NULL
  start_time    <- proc.time()
  start_ts      <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  depth  <- .run_step_state$depth
  indent <- strrep("  ", depth)

  .run_step_state$depth <- depth + 1L
  on.exit(.run_step_state$depth <- depth, add = TRUE)

  step_line_width <- max(40L, LINE_WIDTH - nchar(indent))

  .make_header <- function(lbl) {
    prefix  <- paste0(indent,
                      strrep("\u2550", max(1L, 3L - min(depth, 2L))),
                      " Step: ", lbl, " ")
    padding <- (nchar(indent) + step_line_width) - nchar(prefix)
    if (padding < 1L) padding <- 1L
    paste0(prefix, strrep("\u2550", padding))
  }

  .make_footer <- function() paste0(indent, strrep("\u2550", step_line_width))

  .log <- function(...) cat(indent, ..., sep = "")

  cat(.make_header(label), "\n", sep = "")
  .log("NOTE: Step started at ", start_ts, "\n")
  cat("\n")

  # Echo submitted code
  code_lines <- deparse(captured_expr, width.cutoff = 500L)
  if (length(code_lines) >= 2L &&
      trimws(code_lines[1L]) == "{" &&
      trimws(code_lines[length(code_lines)]) == "}") {
    code_lines <- code_lines[-c(1L, length(code_lines))]
    code_lines <- sub("^    ", "", code_lines)
  }
  for (ln in code_lines) {
    .log(ln, "\n")
  }
  cat("\n")

  # Snapshot environment BEFORE execution
  env_before <- ls(envir = caller_env)

  write_targets   <- .rs_find_write_targets(captured_expr)
  reported_before <- .run_step_state$reported

  # Resolve feature flags (local override > global default)
  use_dim    <- if (!is.null(dim))    dim    else .run_step_state$options$dim
  use_row    <- if (!is.null(row))    row    else .run_step_state$options$row
  use_fun    <- if (!is.null(fun))    fun    else .run_step_state$options$fun
  use_source <- if (!is.null(source)) source else .run_step_state$options$source

  # dim: Input detection (before execution)
  if (use_dim) {
    read_sources <- .rs_find_read_sources(captured_expr)
    for (nm in read_sources) {
      if (nm %in% env_before) {
        obj <- tryCatch(get(nm, envir = caller_env), error = function(e) NULL)
        if (!is.null(obj) && is.data.frame(obj)) {
          .log(sprintf("NOTE: Input '%s' [%d rows x %d cols]\n", nm, nrow(obj), ncol(obj)))
        }
      }
    }
  }

  # source: File path detection (before execution)
  if (use_source) {
    io_paths <- .rs_find_io_file_paths(captured_expr)
    for (p in io_paths) {
      .log(sprintf("NOTE: File read: %s\n", p))
    }
  }

  # row: Pre-snapshot nrow for objects that will be reassigned
  rows_before <- list()
  if (use_row) {
    candidates <- intersect(env_before, write_targets)
    for (nm in candidates) {
      obj <- tryCatch(get(nm, envir = caller_env), error = function(e) NULL)
      if (!is.null(obj) && is.data.frame(obj)) {
        rows_before[[nm]] <- nrow(obj)
      }
    }
  }

  # Execute with nested warning/error handlers
  tryCatch(
    withCallingHandlers(
      eval(captured_expr, envir = caller_env),
      warning = function(w) {
        .step_acc$warnings_list <- c(.step_acc$warnings_list, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        msg <- conditionMessage(m)
        msg <- sub("\n$", "", msg)
        if (nzchar(trimws(msg))) {
          .log(sprintf("NOTE: [message] %s\n", msg))
        }
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) {
      .step_acc$error_msg   <- conditionMessage(e)
      .step_acc$step_status <- "ERROR"
      NULL
    }
  )

  # Timing
  end_time  <- proc.time()
  diff      <- end_time - start_time
  cpu_time  <- unname(diff["user.self"] + diff["sys.self"])
  wall_time <- unname(diff["elapsed"])
  if (is.na(cpu_time)) cpu_time <- wall_time # nocov: only where proc.time() has no CPU figures

  # Object reporting (with optional row delta)
  env_after          <- ls(envir = caller_env)
  reported_by_inner  <- setdiff(.run_step_state$reported, reported_before)

  .report_objects <- function() {
    all_output_names <- union(
      setdiff(env_after, env_before),
      intersect(env_after, write_targets)
    )

    for (nm in all_output_names) {
      if (nm %in% reported_by_inner) next

      obj <- tryCatch(get(nm, envir = caller_env), error = function(e) NULL)
      if (is.null(obj)) next

      if (is.data.frame(obj)) {
        base_msg <- sprintf("NOTE: Object '%s' created [%d rows x %d cols]",
                            nm, nrow(obj), ncol(obj))
        if (use_row && nm %in% names(rows_before)) {
          delta <- as.integer(nrow(obj)) - as.integer(rows_before[[nm]])
          if (delta == 0L) {
            base_msg <- paste0(base_msg, " (rows unchanged)")
          } else if (delta > 0L) {
            base_msg <- paste0(base_msg, sprintf(" (+%d rows)", delta))
          } else {
            base_msg <- paste0(base_msg, sprintf(" (%d rows)", delta))
          }
        }
        .log(base_msg, "\n")
      } else {
        .log(sprintf("NOTE: Object '%s' created [%s]\n",
                     nm, class(obj)[1L]))
      }
      .run_step_state$reported <- c(.run_step_state$reported, nm)
    }
  }

  .report_objects()

  # fun: Function call summary
  if (use_fun) {
    fn_calls <- .rs_find_function_calls(captured_expr)
    if (length(fn_calls) > 0L) {
      if (length(fn_calls) > 10L) {
        fn_display <- paste0(
          paste0(fn_calls[1:10], "()", collapse = ", "),
          sprintf(" ... (+%d more)", length(fn_calls) - 10L)
        )
      } else {
        fn_display <- paste0(fn_calls, "()", collapse = ", ")
      }
      .log(sprintf("NOTE: Functions called: %s\n", fn_display))
    }
  }

  # Print warnings (deduplicated)
  if (length(.step_acc$warnings_list) > 0L) {
    if (.step_acc$step_status != "ERROR") .step_acc$step_status <- "WARNING"
    warn_table <- table(.step_acc$warnings_list)
    for (msg in names(warn_table)) {
      count <- warn_table[[msg]]
      if (count == 1L) .log(sprintf("WARNING: %s\n", msg))
      else             .log(sprintf("WARNING: %s (\u00d7%d)\n", msg, count))
    }
  }

  # Print error (if any)
  if (!is.null(.step_acc$error_msg)) {
    .log(sprintf("ERROR: %s\n", .step_acc$error_msg))
  }

  # Print step footer
  .log(sprintf("NOTE: Step completed (%s)\n", .step_acc$step_status))
  .log(sprintf("NOTE: CPU time:  %.2fs\n", cpu_time))
  .log(sprintf("NOTE: Real time: %.2fs\n", wall_time))
  cat(.make_footer(), "\n\n", sep = "")

  # Update program-level counters
  .run_step_state$prog_steps <- .run_step_state$prog_steps + 1L
  if (.step_acc$step_status == "ERROR")   .run_step_state$prog_errors   <- .run_step_state$prog_errors + 1L
  if (.step_acc$step_status == "WARNING") .run_step_state$prog_warnings <- .run_step_state$prog_warnings + 1L

  # Reset reported list when back at top level
  on.exit({
    if (.run_step_state$depth == 0L) {
      .run_step_state$reported <- character(0)
    }
  }, add = TRUE)

  invisible(NULL)
}

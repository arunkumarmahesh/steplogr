#' Scan an R log file for problem patterns
#'
#' Scans an R log file for common problem patterns (errors, warnings, notes)
#' and produces a formatted `.lst` validation report. Designed to pair with
#' [run_step()] and `sink()` for the SAS-style `.log` + `.lst` two-file
#' workflow.
#'
#' @param logfile Character. Path to the `.log` file to scan.
#' @param outfile Character or NULL. Path for the `.lst` report output.
#'   If `NULL` (default), the report is printed to stdout.
#' @param msgdata Character vector of additional patterns to search for,
#'   appended to the built-in pattern list. Ignored if not character.
#' @param norepeat Logical. If `TRUE` (default), each unique line text
#'   appears only once in the detail section of the report.
#'
#' @return Invisibly returns a list with three components:
#' \describe{
#'   \item{matches}{A data.frame with columns `line_num`, `line_text`, and
#'     `pattern` for every matched occurrence.}
#'   \item{errors}{Integer count of lines classified as ERROR.}
#'   \item{warnings}{Integer count of lines classified as WARNING.}
#' }
#'
#' @details
#' The built-in pattern list covers R's own error and warning vocabulary.
#' All matching is case-insensitive.
#'
#' The report classifies findings into two severity tiers:
#' \itemize{
#'   \item **ERROR** -- patterns such as "error:", "error in", "not found",
#'     "does not exist", "cannot open", or "no such file or directory"
#'   \item **WARNING** -- patterns such as "warning:", "warning message",
#'     and "already exists"
#' }
#' Informational messages (`message()`, `cat()`, package loading) are not
#' flagged.
#'
#' Each reported finding is followed by the full [run_step()] block that
#' produced it -- step header, code echo, and footer -- so the `.lst` shows
#' the code responsible without cross-referencing the `.log` by line number.
#' A finding that lies outside any `run_step()` block, such as one in a
#' program footer, is reported on its own.
#'
#' @examples
#' # Create a small example log
#' log_file <- file.path(tempdir(), "example.log")
#' writeLines(c(
#'   "NOTE: Step started",
#'   "Warning message: NAs introduced by coercion",
#'   "Error in f(): object 'x' not found"
#' ), log_file)
#'
#' # Print the report to the console
#' res <- rlogcheck(log_file)
#' res$errors
#' res$warnings
#'
#' # Write the report to a .lst file
#' lst_file <- file.path(tempdir(), "example.lst")
#' rlogcheck(log_file, outfile = lst_file)
#'
#' # Add custom patterns
#' rlogcheck(log_file, msgdata = c("deprecated", "removed"))
#'
#' unlink(c(log_file, lst_file))
#'
#' @export
rlogcheck <- function(logfile,
                      outfile  = NULL,
                      msgdata  = NULL,
                      norepeat = TRUE) {

  if (missing(logfile) || is.null(logfile)) {
    stop("rlogcheck: 'logfile' parameter is required.")
  }

  if (!file.exists(logfile)) {
    stop(paste0("rlogcheck: log file does not exist: '", logfile, "'"))
  }

  # System info for report header
  userid   <- Sys.info()[["user"]]
  scan_ts  <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  r_ver    <- R.version.string
  platform <- paste0(Sys.info()[["sysname"]], " (", Sys.info()[["machine"]], ")")

  # Default search patterns -- R's own error/warning vocabulary only
  default_patterns <- c(
    "error:",
    "error in",
    "warning:",
    "warning message",
    "not found",
    "does not exist",
    "already exists",
    "cannot open",
    "no such file or directory"
  )

  if (!is.null(msgdata)) {
    if (!is.character(msgdata)) {
      warning("rlogcheck: 'msgdata' must be a character vector. Ignoring.")
    } else {
      default_patterns <- c(default_patterns, msgdata)
    }
  }

  patterns <- unique(tolower(default_patterns))

  # Read log file
  log_lines <- readLines(logfile, warn = FALSE)
  total_lines <- length(log_lines)
  log_upper <- toupper(log_lines)

  # Search for patterns
  matches_list <- vector("list", total_lines)
  patterns_upper <- toupper(patterns)

  for (i in seq_along(log_upper)) {
    line_up <- log_upper[i]
    found <- patterns[vapply(patterns_upper, function(p) {
      grepl(p, line_up, fixed = TRUE)
    }, logical(1))]

    if (length(found) > 0L) {
      matches_list[[i]] <- data.frame(
        line_num  = i,
        line_text = log_lines[i],
        pattern   = found,
        stringsAsFactors = FALSE
      )
    }
  }

  matches_df <- do.call(rbind, matches_list)

  if (is.null(matches_df)) {
    matches_df <- data.frame(
      line_num  = integer(0),
      line_text = character(0),
      pattern   = character(0),
      stringsAsFactors = FALSE
    )
  }

  # Classify patterns into severity groups -- ERROR and WARNING only.
  # The "MESSAGE" tier is dropped: informational messages (message/cat/package
  # loading) are not problems and should not be flagged.
  # Classification is by the pattern itself, not by grep on the pattern text --
  # "not found" is an ERROR (from stop()) even though it doesn't contain "error".
  .error_patterns <- c(
    "error:", "error in", "not found", "does not exist",
    "cannot open", "no such file or directory"
  )
  .warning_patterns <- c(
    "warning:", "warning message", "already exists"
  )

  .classify_severity <- function(pattern) {
    if (pattern %in% .error_patterns)   return("ERROR")
    if (pattern %in% .warning_patterns) return("WARNING")
    return("MESSAGE")
  }

  # Prepare detail lines -- only ERROR and WARNING rows (skip MESSAGE)
  if (nrow(matches_df) > 0L) {
    detail_df <- matches_df[!duplicated(matches_df$line_num), c("line_num", "line_text")]
    detail_df$severity <- vapply(detail_df$line_num, function(ln) {
      pats <- matches_df$pattern[matches_df$line_num == ln]
      sevs <- vapply(pats, .classify_severity, character(1))
      if ("ERROR" %in% sevs) return("ERROR")
      if ("WARNING" %in% sevs) return("WARNING")
      return("MESSAGE")
    }, character(1))
    if (norepeat) {
      unique_texts <- !duplicated(detail_df$line_text)
      detail_df <- detail_df[unique_texts, ]
    }
    # Keep only ERROR and WARNING -- drop MESSAGE rows
    detail_df <- detail_df[detail_df$severity %in% c("ERROR", "WARNING"), ]
  } else {
    detail_df <- data.frame(
      line_num  = integer(0),
      line_text = character(0),
      severity  = character(0),
      stringsAsFactors = FALSE
    )
  }

  # Frequency summary -- simple ERROR and WARNING counts only.
  # No 35-row pattern table. Just two numbers: how many errors, how many warnings.
  n_errors   <- sum(detail_df$severity == "ERROR")
  n_warnings <- sum(detail_df$severity == "WARNING")
  n_issues   <- n_errors + n_warnings

  # -- Helper: extract the run_step block containing a given log line number --
  # The log format from run_step() is:
  #   ==== Step: <label> ====...
  #   NOTE: Step started at ...
  #   <code echo lines>
  #   NOTE: Step completed (...)
  #   =========...
  # We find the block boundaries by scanning backward from the error line for
  # the "Step:" header, and forward for the closing border line.
  .extract_step_block <- function(line_num, log_lines) {
    n <- length(log_lines)
    # Scan backward for the step header (line containing "Step:").
    # Stop at a closing border: a finding that sits after one is outside any
    # step, so the preceding step's block must not be attributed to it.
    start_line <- line_num
    for (i in seq(line_num, 1L)) {
      if (grepl("Step:", log_lines[i], fixed = TRUE)) {
        start_line <- i
        break
      }
      if (i < line_num && grepl("^[\u2550]+$", trimws(log_lines[i]))) {
        break
      }
    }
    # Scan forward for the closing border (a line of all U+2550 chars, after start_line)
    end_line <- line_num
    for (i in seq(line_num, n)) {
      if (i > start_line && grepl("^[\u2550]+$", trimws(log_lines[i]))) {
        end_line <- i
        break
      }
    }
    # Return the block lines with 4-space indent
    block <- log_lines[start_line:end_line]
    paste0("    ", block)
  }

  # Build the report
  bar <- paste0(rep("\u2550", 70), collapse = "")
  sec <- function(label) {
    paste0("\u2500\u2500 ", label, " ",
           paste0(rep("\u2500", max(1, 66 - nchar(label))), collapse = ""))
  }

  report_env <- new.env()
  report_env$report <- character(0)
  .add <- function(...) report_env$report <- c(report_env$report, paste0(...))

  .add(bar)
  .add("LOG SCAN REPORT")
  .add(bar)

  .add("")
  .add("Log file    : ", logfile)
  .add("Scanned by  : ", userid)
  .add("Scan date   : ", scan_ts)
  .add("R version   : ", r_ver)
  .add("Platform    : ", platform)
  .add("")

  if (n_issues == 0L) {
    .add("Status      : CLEAN \u2014 no issues found")
    .add("Lines read  : ", total_lines)
    .add("")
    .add("ERROR:     0")
    .add("WARNING:   0")
  } else {
    .add("Status      : ISSUES FOUND (",
         paste0(n_errors, " error", ifelse(n_errors != 1, "s", "")),
         ", ",
         paste0(n_warnings, " warning", ifelse(n_warnings != 1, "s", "")),
         ")")
    .add("Lines read  : ", total_lines)
    .add("Lines with issues : ", n_issues)
    .add("")
    .add("ERROR:     ", n_errors)
    .add("WARNING:   ", n_warnings)
  }

  .add("")

  if (n_errors > 0L) {
    err_df <- detail_df[detail_df$severity == "ERROR", ]
    .add(sec(paste0("ERRORS (", n_errors, ")")))
    .add("")
    for (r in seq_len(nrow(err_df))) {
      .add(sprintf("  Line %-5d: %s", err_df$line_num[r], err_df$line_text[r]))
      block_lines <- .extract_step_block(err_df$line_num[r], log_lines)
      .add(block_lines)
      .add("")
    }
  }

  if (n_warnings > 0L) {
    warn_df <- detail_df[detail_df$severity == "WARNING", ]
    .add(sec(paste0("WARNINGS (", n_warnings, ")")))
    .add("")
    for (r in seq_len(nrow(warn_df))) {
      .add(sprintf("  Line %-5d: %s", warn_df$line_num[r], warn_df$line_text[r]))
      block_lines <- .extract_step_block(warn_df$line_num[r], log_lines)
      .add(block_lines)
      .add("")
    }
  }

  .add(bar)

  # Write report
  if (is.null(outfile)) {
    cat(report_env$report, sep = "\n")
  } else {
    writeLines(report_env$report, con = outfile)
  }

  invisible(list(matches = matches_df, errors = n_errors, warnings = n_warnings))
}

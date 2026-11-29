# steplogr <img src="man/figures/logo.png" align="right" height="139" alt="steplogr logo" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/arunkumarmahesh/steplogr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/arunkumarmahesh/steplogr/actions/workflows/R-CMD-check.yaml) [![test-coverage](https://github.com/arunkumarmahesh/steplogr/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/arunkumarmahesh/steplogr/actions/workflows/test-coverage.yaml) [![lint](https://github.com/arunkumarmahesh/steplogr/actions/workflows/lint.yaml/badge.svg)](https://github.com/arunkumarmahesh/steplogr/actions/workflows/lint.yaml) [![pkgdown](https://github.com/arunkumarmahesh/steplogr/actions/workflows/pkgdown.yaml/badge.svg)](https://arunkumarmahesh.github.io/steplogr/)

<!-- badges: end -->

## Overview

**steplogr** provides SAS-style step-by-step logging and log validation for clinical R programs. Zero external dependencies — base R only.

### Key Features

-   **SAS-Familiar Output**: NOTE/WARNING/ERROR format that pharma programmers already know
-   **Error Continuation**: Program never aborts — errors are logged and execution continues
-   **Code Echo**: Shows the exact code being executed in each step
-   **Object Tracking**: Detects creation, modification, and refresh of data.frames
-   **Per-Step Timing**: CPU and wall-clock time for each step
-   **Log Validation**: Scans `.log` files and produces `.lst` validation reports
-   **Zero Dependencies**: Built entirely on base R

------------------------------------------------------------------------

## Installation

### From CRAN

``` r
install.packages("steplogr")
```

### Development version from GitHub (using devtools)

``` r
# Install devtools if not already installed
install.packages("devtools")

# Install steplogr from GitHub
devtools::install_github("arunkumarmahesh/steplogr")

# Load the package
library(steplogr)
```

### From GitHub (using pak)

``` r
# Install pak if not already installed
install.packages("pak")

# Install steplogr
pak::pak("arunkumarmahesh/steplogr")
```

### From GitHub (using remotes)

``` r
# Install remotes if not already installed
install.packages("remotes")

# Install steplogr
remotes::install_github("arunkumarmahesh/steplogr")
```

------------------------------------------------------------------------

## Quick Start

``` r
library(steplogr)

# Program header
run_step("adsl.R", type = "start", purpose = "Build ADSL dataset")

# Step 1
run_step("Read source data", {
  dm <- haven::read_sas("sdtm/dm.sas7bdat")
  suppdm <- haven::read_sas("sdtm/suppdm.sas7bdat")
})

# Step 2
run_step("Derive demographics", {
  adsl <- dm
  adsl$TRT01P <- adsl$ARM
  adsl$TRT01A <- adsl$ACTARM
  adsl$AGEGR1 <- ifelse(adsl$AGE >= 65, ">=65", "<65")
})

# Program footer
run_step("adsl.R", type = "end")
```

### Output

```
══════════════════════════════════════════════════════════════════
══════════════════════════════════════════════════════════════════

Program     : adsl.R
Purpose     : Build ADSL dataset
User        : user01
Run date    : 2026-06-15 09:00:00 EDT

R version   : R version 4.4.1 (2024-06-14)
Platform    : x86_64-pc-linux-gnu
OS          : Red Hat Enterprise Linux 9.7 (Plow)

══════════════════════════════════════════════════════════════════
══════════════════════════════════════════════════════════════════

═══ Step: Read source data ═══════════════════════════════════════
NOTE: Step started at 2026-06-15 09:00:00

dm <- haven::read_sas("sdtm/dm.sas7bdat")
suppdm <- haven::read_sas("sdtm/suppdm.sas7bdat")

NOTE: Object 'dm' created [306 rows x 27 cols]
NOTE: Object 'suppdm' created [48 rows x 9 cols]
NOTE: Step completed (OK)
NOTE: CPU time:  0.23s
NOTE: Real time: 0.24s
══════════════════════════════════════════════════════════════════

═══ Step: Derive demographics ════════════════════════════════════
NOTE: Step started at 2026-06-15 09:00:01

adsl <- dm
adsl$TRT01P <- adsl$ARM
adsl$TRT01A <- adsl$ACTARM
adsl$AGEGR1 <- ifelse(adsl$AGE >= 65, ">=65", "<65")

NOTE: Object 'adsl' created [306 rows x 30 cols]
NOTE: Step completed (OK)
NOTE: CPU time:  0.01s
NOTE: Real time: 0.01s
══════════════════════════════════════════════════════════════════

══════════════════════════════════════════════════════════════════
══════════════════════════════════════════════════════════════════

Program     : adsl.R
Status      : COMPLETE
End date    : 2026-06-15 09:00:01 EDT
Steps       : 2
Errors      : 0
Warnings    : 0
CPU time    : 0.24s
Real time   : 0.25s

══════════════════════════════════════════════════════════════════
══════════════════════════════════════════════════════════════════
```

------------------------------------------------------------------------

## Feature Flags

Enable optional diagnostics per-step or globally:

``` r
# Per-step
run_step("Filter", dim = TRUE, row = TRUE, fun = TRUE, source = TRUE, {
  adsl <- adsl[adsl$AGE >= 65, ]
})

# Global defaults
run_step_options(dim = TRUE, row = TRUE)
```

| Flag | Description |
|------|-------------|
| `dim` | Reports input data.frame dimensions before execution |
| `row` | Reports row count delta on reassignment |
| `fun` | Lists functions called in each step |
| `source` | Reports file paths from I/O function calls |

------------------------------------------------------------------------

## Log File Capture

Pass `logfile` to the program header and steplogr manages the sink for you. The
`.log` is opened at `type = "start"`, closed at `type = "end"`, and validated
automatically:

``` r
run_step("adsl.R", type = "start", purpose = "Build ADSL dataset",
         logfile = "logs/adsl.log")

# ... steps ...

run_step("adsl.R", type = "end")   # closes the log, writes logs/adsl.lst
```

| Argument | Description |
|----------|-------------|
| `logfile` | Path to the `.log` file. Opens a sink at `type = "start"`; closes it and produces the matching `.lst` at `type = "end"` |
| `split` | `TRUE` (default) writes to console and file; `FALSE` writes to file only |

------------------------------------------------------------------------

## Log Validation

When `logfile` is used, `rlogcheck()` runs automatically at `type = "end"`.
Call it directly to scan a log captured any other way:

``` r
# Produce .lst report from .log file
rlogcheck("logs/adsl.log", outfile = "logs/adsl.lst")

# Print to console
rlogcheck("logs/adsl.log")

# Add custom patterns to scan for
rlogcheck("logs/adsl.log", outfile = "logs/adsl.lst",
          msgdata = c("deprecated", "removed"))

# Show each unique log line once in the detail section
rlogcheck("logs/adsl.log", outfile = "logs/adsl.lst", norepeat = TRUE)
```

The report opens with a status line — `CLEAN — no issues found` or
`ISSUES FOUND (2 errors, 3 warnings)` — followed by a simple `ERROR:` /
`WARNING:` count and `ERRORS` / `WARNINGS` sections, each listing the
matching line number plus the full `run_step` code block that produced it.
A finding that lies outside any `run_step` block — in a program footer, for
example — is listed on its own, without a code block.

------------------------------------------------------------------------

## Package Structure

```
steplogr/
├── R/                          # R source code
│   ├── run_step.R              # Main step logger
│   ├── run_step_options.R      # Global feature flag defaults
│   ├── rlogcheck.R             # Log scanner / .lst producer
│   └── steplogr-package.R      # Package-level documentation
├── tests/testthat/             # Unit tests (100% coverage)
├── vignettes/                  # Getting started, feature flags, log validation
├── man/                        # Documentation (roxygen2-generated)
├── .github/workflows/          # CI (R-CMD-check, test-coverage, lint, pkgdown)
├── _pkgdown.yml                # pkgdown site configuration
├── NEWS.md
└── README.md
```

------------------------------------------------------------------------

## Development

### Running Tests Locally

``` r
# Run all tests
devtools::test()

# Check package
devtools::check()

# Check code coverage
covr::package_coverage()
```

------------------------------------------------------------------------

## Authors

-   **Avinash Bandi** — [bandi_avinash\@lilly.com](mailto:bandi_avinash@lilly.com) (author)
-   **Arun Kumar Mahesh** — [arunkumar.mahesh\@lilly.com](mailto:arunkumar.mahesh@lilly.com) (author, maintainer)

------------------------------------------------------------------------

## Support

### Questions or Issues

-   **Create an issue:** <https://github.com/arunkumarmahesh/steplogr/issues>
-   **Contact maintainer:** [arunkumar.mahesh\@lilly.com](mailto:arunkumar.mahesh@lilly.com)

------------------------------------------------------------------------

## License

MIT

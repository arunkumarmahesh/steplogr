# steplogr 0.1.0

* Initial CRAN release.

## Step logging

* `run_step()` wraps a block of R code and writes a SAS-style log entry for it:
    - step header, code echo, and NOTE / WARNING / ERROR messages
    - object tracking (created, modified, refreshed) with dimensions
    - per-step CPU and wall-clock timing
    - error continuation: a failing step is logged and the program carries on
    - warning capture and de-duplication
    - nested steps with indentation
    - program start / end banners (`type = "start"` / `"end"`) with session
      details and a completion summary
    - optional `logfile` argument: opens the log at program start, closes it at
      program end, and runs `rlogcheck()` automatically to produce the `.lst`
* Four optional feature flags, set per call or globally with
  `run_step_options()`:
    - `dim`: report the dimensions of input data frames, including those passed
      to namespaced calls such as `dplyr::filter(adsl, ...)`
    - `row`: report row-count changes on assignment
    - `fun`: summarise the functions called in the step
    - `source`: report files read in the step

## Log checking

* `rlogcheck()` scans a log for R's own error and warning text and writes a
  SAS-style `.lst` report:
    - default patterns: `error:`, `error in`, `warning:`, `warning message`,
      `not found`, `does not exist`, `already exists`, `cannot open`,
      `no such file or directory`; extra patterns can be added with `msgdata`
    - severity (ERROR / WARNING) is classified by pattern
    - each finding is followed by the full `run_step()` block that produced it
    - repeated findings can be collapsed with `norepeat`
    - returns `list(matches, errors, warnings)` invisibly

## Design

* No package dependencies beyond base R (R >= 4.1.0).
* Output layout familiar to SAS programmers.
* Works with `sink()`-based log capture.

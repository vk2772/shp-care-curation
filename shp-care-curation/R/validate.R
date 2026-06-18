# Lightweight validation layer.
#
# Curation is only trustworthy if every transformation is checked. A check is a
# named predicate over a data frame returning one logical per row (TRUE = pass).
# Checks are collected into a tidy report; the pipeline halts on hard failures
# and logs soft ones.

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(purrr)
})

check <- function(name, fn, severity = c("hard", "soft")) {
  stopifnot(is.function(fn))
  list(name = name, fn = fn, severity = match.arg(severity))
}

validate <- function(data, checks, dataset = "") {
  map_dfr(checks, function(ch) {
    v <- ch$fn(data)
    n_fail <- sum(!v, na.rm = TRUE) + sum(is.na(v))
    tibble(
      dataset  = dataset,
      check    = ch$name,
      severity = ch$severity,
      n_fail   = n_fail,
      status   = if (n_fail == 0) "PASS" else "FAIL"
    )
  })
}

enforce <- function(report, stage = "") {
  hard <- filter(report, status == "FAIL", severity == "hard")
  soft <- filter(report, status == "FAIL", severity == "soft")
  if (nrow(soft)) {
    warning(sprintf("[%s] %d soft check(s) flagged: %s", stage, nrow(soft),
                    paste(soft$check, collapse = ", ")), call. = FALSE)
  }
  if (nrow(hard)) {
    msg <- paste(sprintf("  - %s (%d rows)", hard$check, hard$n_fail), collapse = "\n")
    stop(sprintf("[%s] %d hard validation failure(s):\n%s", stage, nrow(hard), msg),
         call. = FALSE)
  }
  invisible(report)
}

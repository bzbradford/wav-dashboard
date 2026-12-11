#' Validation issue progress
#'
#' Compares two snapshots of validation_issues.csv from data-validation/history/
#' (saved by data_prep.R whenever the issues change) and prints how many issues
#' were resolved, edited, left unchanged or newly found, overall and by measure,
#' by whether they were drafted into a volunteer email, and by group. Also
#' prints the trend across every snapshot.
#'
#' Run from the "data prep" folder (open Data prep.Rproj). Source it or run it
#' line by line; `changes` has one row per issue for a closer look.
#'
#' An issue is matched across snapshots by fieldwork and measure, so a value
#' that was changed but still fails a check counts as "edited", not resolved.
#' "Resolved" means the issue is gone, which also happens when fieldwork is
#' deleted in SWIMS or a validation rule is loosened, not only when a
#' volunteer fixes it.

library(tidyverse)


# Settings ---------------------------------------------------------------------

# snapshots to compare, by the date (and time) in the file name, eg "2026-12-02"
# or "2026-12-12_0930"
BASELINE <- NULL # NULL = the snapshot before CURRENT
CURRENT <- NULL # NULL = the latest snapshot

# only count issues in these data years, eg 2026; NULL = all years
YEARS <- NULL

HISTORY_DIR <- "data-validation/history"
LOG_FILE <- "data-validation/drafted_log.csv"


# Functions --------------------------------------------------------------------

snapshot_files <- list.files(
  HISTORY_DIR,
  "^validation_issues_.*\\.csv$",
  full.names = TRUE
) |>
  sort() |>
  set_names(\(x) str_extract(basename(x), "\\d{4}-\\d{2}-\\d{2}(_\\d{4})?"))

read_snapshot <- function(date) {
  read_csv(snapshot_files[[date]], col_types = cols(.default = "c")) |>
    mutate(year = as.integer(year)) |>
    filter(year %in% (YEARS %||% year))
}

OUTCOMES <- c("resolved", "edited", "unchanged", "new")

# one row per fieldwork + measure in either snapshot
compare_snapshots <- function(baseline, current) {
  bind_rows(baseline = baseline, current = current, .id = "snapshot") |>
    summarize(
      outcome = case_when(
        !("current" %in% snapshot) ~ "resolved",
        !("baseline" %in% snapshot) ~ "new",
        n_distinct(issue_id) == 1 ~ "unchanged",
        .default = "edited"
      ),
      entered_before = entered[snapshot == "baseline"][1],
      entered_now = entered[snapshot == "current"][1],
      across(
        c(
          year,
          date,
          station_id,
          station_name,
          group_seq_no,
          group_desc,
          status,
          problem,
          fieldwork_url
        ),
        last
      ),
      .by = c(fsn, measure)
    ) |>
    mutate(outcome = factor(outcome, OUTCOMES))
}

# outcome counts per group of rows, with issue totals before and after
tally_outcomes <- function(changes, ...) {
  changes |>
    count(..., outcome) |>
    pivot_wider(
      names_from = outcome,
      values_from = n,
      values_fill = 0,
      names_expand = TRUE
    ) |>
    mutate(
      before = resolved + edited + unchanged,
      after = unchanged + edited + new,
      net = after - before,
      pct_resolved = round(100 * resolved / before)
    ) |>
    relocate(before, .before = resolved)
}


# Compare ----------------------------------------------------------------------

CURRENT <- CURRENT %||% last(names(snapshot_files))
BASELINE <- BASELINE %||% last(names(snapshot_files)[names(snapshot_files) < CURRENT])
stopifnot(
  "Need two snapshots to compare" = !is.na(BASELINE),
  "BASELINE and CURRENT must be snapshot dates in HISTORY_DIR" =
    all(c(BASELINE, CURRENT) %in% names(snapshot_files))
)

# issues (fieldwork + measure) drafted into an email on or before CURRENT
drafted_keys <- if (file.exists(LOG_FILE)) {
  read_csv(LOG_FILE, col_types = cols(.default = "c")) |>
    filter(as.Date(drafted) <= as.Date(str_sub(CURRENT, 1, 10))) |>
    pull(issue_id) |>
    str_extract("^[^|]+\\|[^|]+")
} else {
  character()
}

changes <- compare_snapshots(read_snapshot(BASELINE), read_snapshot(CURRENT)) |>
  mutate(drafted = paste(fsn, measure, sep = "|") %in% drafted_keys)

cat(
  "\nValidation issues",
  if (!is.null(YEARS)) paste0("(", paste(YEARS, collapse = ", "), ")"),
  "from",
  BASELINE,
  "to",
  CURRENT,
  "\n",
  "  resolved:  gone from the current snapshot\n",
  "  edited:    value changed in SWIMS but still a problem\n",
  "  unchanged: still there as before\n",
  "  new:       not in the baseline\n\n"
)
tally_outcomes(changes) |> print()

cat("\nBy measure\n")
tally_outcomes(changes, measure) |> arrange(desc(before)) |> print(n = Inf)

cat("\nBy whether the issue was drafted into a volunteer email\n")
tally_outcomes(changes, drafted) |> print()

cat("\nBy data year\n")
tally_outcomes(changes, year) |> arrange(desc(year)) |> print(n = Inf)

cat("\nGroups that resolved the most issues\n")
tally_outcomes(changes, group_desc) |>
  filter(resolved + edited > 0) |>
  arrange(desc(resolved), desc(edited)) |>
  print(n = 20)


# Trend ------------------------------------------------------------------------

cat("\nEach snapshot compared with the one before it\n")
tibble(
  baseline = head(names(snapshot_files), -1),
  current = tail(names(snapshot_files), -1)
) |>
  mutate(
    counts = map2(baseline, current, \(b, c) {
      compare_snapshots(read_snapshot(b), read_snapshot(c)) |> tally_outcomes()
    })
  ) |>
  unnest(counts) |>
  print(n = Inf)


# Explore ----------------------------------------------------------------------

if (FALSE) {
  changes |> filter(outcome == "resolved") |> view()
  changes |> filter(outcome == "edited") |> view()
  changes |> filter(outcome == "new") |> count(measure, status, sort = TRUE)
}

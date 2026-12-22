#' Validation report: turns validation results into the list of issues for
#' volunteers, with history snapshots, in data-validation/
#'
#' Sourced by data_prep.R

## Validation report ----
# One row per problem a volunteer can fix in SWIMS, used to email volunteers
# (see data-validation/volunteer_emails.R). Built from baseline_validation, not
# baseline_final, so problems in fieldwork that was later dropped still show up.

# SWIMS-calculated flow fields; "NaN"/"Infinity" there means missing inputs
swims_flow_calcs <- c(
  "calculated_streamflow",
  "corrected_streamflow",
  "corrected_surface_velocity",
  "cross_sectional_area",
  "average_surface_velocity"
)
swims_calc_text <- c("NaN", "Infinity", "-Infinity")

issues_all <- baseline_validation |>
  filter(!is.na(status)) |>
  left_join(entered_text, by = c("fsn", "measure")) |>
  mutate(
    swims_calc_failed = measure %in%
      swims_flow_calcs &
      status == "not_a_number" &
      (entered %in% swims_calc_text | measure != "average_surface_velocity")
  )

# DO % saturation doesn't match DO mg/L and water temp: one issue per fieldwork.
# When % saturation was entered, only a mismatch counts: an unusual value is
# already reported by the d_o_saturation range check
issues_do <- issues_all |>
  filter(measure %in% c("calc_do_sat", "calc_do_sat_diff")) |>
  distinct(fsn, measure) |>
  left_join(
    baseline_clean |>
      select(fsn, d_o, d_o_saturation, water_temp, calc_do_sat),
    by = "fsn"
  ) |>
  filter(measure == "calc_do_sat_diff" | is.na(d_o_saturation)) |>
  distinct(fsn, .keep_all = TRUE) |>
  mutate(
    measure = "do_consistency",
    status = "flagged",
    problem = if_else(
      is.na(d_o_saturation),
      str_glue(
        "DO of {fmt_num(d_o)} mg/L at {fmt_num(water_temp)} °C works out to {fmt_num(calc_do_sat)}% saturation, which is unusual. Please double-check DO and water temperature."
      ),
      str_glue(
        "DO of {fmt_num(d_o)} mg/L at {fmt_num(water_temp)} °C works out to about {fmt_num(calc_do_sat)}% saturation, but {fmt_num(d_o_saturation)}% was entered. Please double-check DO (mg/L), DO saturation (%) and water temperature."
      )
    ),
    entered = str_glue(
      "{fmt_num(d_o)} mg/L, {coalesce(fmt_num(d_o_saturation), '-')}%, {fmt_num(water_temp)} °C"
    )
  ) |>
  select(fsn, measure, status, problem, entered)

# streamflow is derived from entered/corrected flow, so skip it if those are flagged
flow_flagged_fsn <- issues_all |>
  filter(
    measure %in%
      c("entered_streamflow", "corrected_streamflow") |
      fsn %in% flow_calc_fsn$fsn
  ) |>
  distinct(fsn)

# an unusual width, depth or velocity also throws off the streamflow calculated
# from it, so only the measurement is reported
flow_part_fsn <- bind_rows(issues_all, issues_site) |>
  filter(measure %in% flow_input_measures, status == "flagged") |>
  semi_join(
    baseline_clean |> filter(streamflow == corrected_streamflow),
    by = "fsn"
  ) |>
  distinct(fsn)

issues_simple <- issues_all |>
  filter(
    !(measure %in%
      c("corrected_streamflow", "streamflow") &
      fsn %in% flow_part_fsn$fsn),
    !str_starts(measure, "calc_"),
    !swims_calc_failed,
    !(measure == "streamflow" & fsn %in% flow_flagged_fsn$fsn),
    !(status == "incomplete" & value == tube_length)
  ) |>
  left_join(measure_labels, by = "measure") |>
  left_join(baseline_clean |> select(fsn, specific_cond_units), by = "fsn") |>
  mutate(
    # conductivity is shown as entered (value is µS/cm after stated mS/cm)
    val = case_when(
      measure == "start_hour" ~ fmt_hour(value),
      measure != "specific_cond" ~ str_squish(paste(fmt_num(value), units)),
      specific_cond_units %in% "mS/cm" ~ paste(fmt_num(value / 1000), "mS/cm"),
      specific_cond_units %in% "uS/cm" ~ paste(fmt_num(value), "µS/cm"),
      .default = paste(fmt_num(value), "(no units)")
    ),
    new_val = str_squish(paste(fmt_num(new_value), units)),
    problem = case_when(
      status == "not_recorded" ~
        "Start time wasn't recorded (SWIMS shows 12:00 AM). If you know it, please enter it.",
      status == "converted" & fix %in% "am_to_pm" ~
        str_glue(
          "Start time is {val}. SWIMS fills in AM when you pick the hour; if this visit was in the afternoon, please change it to PM."
        ),
      status == "flagged" & fix %in% "am_to_pm" ~
        str_glue(
          "Start time is {val}, which is unusual. Please check AM/PM."
        ),
      status == "incomplete" ~
        "Only one transparency trial was entered. WAV's method calls for two; if you did a second, please enter it.",
      status == "converted" & str_detect(entered, BOTTOM_VISIBLE) ~
        str_glue(
          "Entered \"{entered}\". When you can see the bottom, enter the tube length ({fmt_num(new_value)}) as a number."
        ),
      status == "converted" & fix %in% "cap_tube" ~
        str_glue(
          "Entered \"{entered}\", which isn't a number. Please enter {fmt_num(new_value)} (a number only)."
        ),
      status == "not_a_number" & entered %in% swims_calc_text ~
        str_glue(
          "SWIMS couldn't calculate the {str_to_lower(label)} from the readings entered. Please check that all readings are filled in."
        ),
      status == "not_a_number" & !is.na(entered) ~
        str_glue(
          "Entered \"{entered}\", which isn't a number. Please enter a number only (no units or other text), or leave it blank if it wasn't measured."
        ),
      status == "not_a_number" ~
        "This value isn't a number. Please enter a number only, or leave it blank if it wasn't measured.",
      status == "removed" & value == 0 ~
        str_glue(
          "A value of 0 isn't possible. If this wasn't measured, please leave it blank; otherwise please correct it."
        ),
      status == "removed" & fix %in% "f_to_c" ~
        str_glue(
          "{val} isn't possible, even if it was recorded in °F. Please check the value."
        ),
      status == "removed" ~
        str_glue(
          "{val} isn't possible (expected {range_text(hard_min, hard_max, units)}). Please check the value, or delete it if it wasn't measured."
        ),
      status == "converted" & fix %in% "f_to_c" ~
        str_glue(
          "{fmt_num(value)} looks like it was recorded in °F, but SWIMS expects °C. Did you mean to enter {new_val}?"
        ),
      status == "converted" & fix %in% "ms_to_us" & new_value < value ~
        str_glue(
          "{val} would be {fmt_num(value)} µS/cm, far higher than any stream, so it looks like this was measured in µS/cm. Please change the units to µS/cm."
        ),
      status == "converted" & fix %in% "ms_to_us" ~
        str_glue(
          "{val} is too low for a stream, so it looks like this was measured in mS/cm ({new_val}). Please change the units to mS/cm."
        ),
      status == "capped" ~
        str_glue(
          "{val} is more than the {fmt_num(tube_length)} cm tube length. Please check the transparency reading and tube length."
        ),
      status == "flagged" & value == 0 ~
        str_glue(
          "A value of 0 is unusual. If this wasn't measured, please leave it blank; otherwise please double-check it."
        ),
      status == "flagged" ~
        str_glue(
          "{val} is outside the usual range ({range_text(min, max, units)}). Please double-check it.",
          "{if_else(measure == 'average_stream_depth' & value > max, paste0(' ', DEPTH_HINT), '')}"
        )
    ),
    entered = coalesce(entered, val)
  ) |>
  select(fsn, measure, status, problem, entered, new_value)

validation_issues <- bind_rows(
  issues_simple,
  # DO that doesn't match its % saturation is already reported
  issues_site |>
    filter(
      !(measure == "streamflow" & fsn %in% flow_part_fsn$fsn),
      !(measure == "d_o" & fsn %in% issues_do$fsn)
    ),
  issues_do,
  issues_flow_calc,
  issues_flow_method
) |>
  select(-col, -msg) |> # only for the dashboard's notes
  left_join(
    baseline_clean |>
      select(fsn, date, year, station_id, group_seq_no, group_desc),
    by = "fsn"
  ) |>
  left_join(
    stn_list |> select(station_id, station_name, station_seq_no),
    by = "station_id"
  ) |>
  left_join(
    measure_labels |> select(measure, parameter = label),
    by = "measure"
  ) |>
  mutate(
    problem = as.character(problem),
    entered = as.character(entered),
    dashboard_value = if_else(
      measure == "start_hour",
      fmt_hour(new_value),
      fmt_num(new_value)
    ),
    issue_id = paste(fsn, measure, entered, sep = "|"),
    fieldwork_url = as.character(swims_fw_url(fsn)),
    station_url = if_else(
      is.na(station_seq_no),
      NA,
      as.character(swims_stn_url(station_seq_no))
    ),
    in_dashboard = fsn %in% baseline_final$fsn
  ) |>
  select(
    issue_id,
    year,
    date,
    fsn,
    station_id,
    station_name,
    station_seq_no,
    group_seq_no,
    group_desc,
    measure,
    parameter,
    entered,
    dashboard_value,
    status,
    problem,
    fieldwork_url,
    station_url,
    in_dashboard
  ) |>
  arrange(desc(year), group_desc, date, station_id, parameter)

validation_issues |>
  write_excel_csv("data-validation/validation_issues.csv", na = "")

# what was entered at each fieldwork event (right or wrong), so the progress
# report can show how often each measurement is made and how often it's error-free
was_entered <- function(...) {
  if_any(c(...), \(x) !is.na(x) | is.nan(x)) # NaN = entered, but not a number
}

baseline_data |>
  transmute(
    fsn,
    year,
    air_temp = was_entered(air_temp),
    water_temp = was_entered(water_temp),
    dissolved_oxygen = was_entered(d_o, d_o_saturation),
    ph = was_entered(ph),
    specific_cond = was_entered(specific_cond),
    transparency = was_entered(
      transparency_rep1,
      transparency_rep2,
      transparency
    ),
    streamflow = was_entered(
      all_of(flow_input_measures),
      entered_streamflow
    ),
    macroinvertebrates = was_entered(biotic_index_score)
  ) |>
  write_csv("data-validation/fieldwork_entered.csv")

# keep a dated copy whenever the issues change, to track how many get fixed
local({
  dir <- "data-validation/history"
  dir.create(dir, showWarnings = FALSE)
  prev <- sort(list.files(
    dir,
    "^validation_issues_.*\\.csv$",
    full.names = TRUE
  ))
  new <- "data-validation/validation_issues.csv"
  if (length(prev) == 0 || tools::md5sum(new) != tools::md5sum(last(prev))) {
    # date and time in the name, so a second run on the same day adds a file
    file.copy(
      new,
      file.path(
        dir,
        paste0(
          "validation_issues_",
          format(Sys.time(), "%Y-%m-%d_%H%M"),
          ".csv"
        )
      )
    )
  }
})

message(
  "Validation issues: ",
  nrow(validation_issues),
  " in ",
  n_distinct(validation_issues$fsn),
  " fieldwork events (",
  sum(validation_issues$year == year(MAX_DATE), na.rm = TRUE),
  " in ",
  year(MAX_DATE),
  ")"
)

# fieldwork that never makes it to the dashboard, for staff (not volunteers)
dropped_fieldwork <- bind_rows(
  baseline_clean |>
    filter(!(fsn %in% valid_fsn)) |>
    mutate(reason = "no baseline values at this station in this year"),
  baseline_clean |>
    filter(fsn %in% valid_fsn, is.na(latitude) | is.na(longitude)) |>
    mutate(reason = "station has no coordinates")
) |>
  select(fsn, date, station_id, station_name, group_desc, reason) |>
  arrange(desc(date))

dropped_fieldwork |>
  write_excel_csv("data-validation/dropped_fieldwork.csv", na = "")

# data check
if (FALSE) {
  validation_issues |> count(year, measure, status) |> print(n = 100)
  validation_issues |> filter(year == 2026) |> view()
  # progress across history snapshots: source("data-validation/issue_progress.R")
  dropped_fieldwork |> count(reason)
}

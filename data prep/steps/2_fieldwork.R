#' Fieldwork: loads the baseline, streamflow and macroinvertebrate exports and
#' combines them into one row per fieldwork event. Makes baseline_data
#'
#' Sourced by data_prep.R

# BASELINE / FLOW / MACRO ======================================================

## Baseline ----

baseline_xl <- load_xl("wav_baseline.xlsx")
# names(baseline_xl)

baseline_raw <- baseline_xl |>
  select(
    fsn = fieldwork_seq_no,
    datetime = start_date_time,
    # only used to check the start time (see "Data validation")
    end_datetime = end_date_time,
    station_id,
    air_temp = ambient_air_temp,
    water_temp,
    d_o = do_mg,
    d_o_saturation = do_pct,
    ph,
    specific_cond,
    specific_cond_units,
    transparency_rep1,
    transparency_rep2,
    transparency = transparency_avg,
    transparency_tube_length,
    weather_conditions,
    weather_last_2_days,
    current_stream_condition,
    group_seq_no,
    group_desc,
    fieldwork_comment,
    additional_comments
  ) |>
  mutate(across(c(datetime, end_datetime), swims_time)) |>
  mutate(date = as_date(datetime), .after = datetime) |>
  mutate(suppressWarnings(across(c(fsn, station_id), as.integer))) |>
  # SWIMS lets volunteers pick mS/cm or µS/cm (older data say UMHOS/CM, which
  # is the same as µS/cm); blank units are inferred during validation
  mutate(
    specific_cond_units = case_when(
      str_to_lower(specific_cond_units) == "ms/cm" ~ "mS/cm",
      str_to_lower(specific_cond_units) %in% c("us/cm", "umhos/cm") ~ "uS/cm"
    )
  ) |>
  distinct(fsn, station_id, date, .keep_all = T) |>
  filter(between(date, as_date("2015-1-1"), MAX_DATE))

# collect and record non-numeric entries
baseline_nan <- baseline_raw |>
  try_convert_numeric(c(
    "air_temp",
    "water_temp",
    "d_o",
    "d_o_saturation",
    "ph",
    "specific_cond",
    "transparency_rep1",
    "transparency_rep2",
    "transparency",
    "transparency_tube_length"
  ))
baseline_nan |> write_csv("QC/baseline non-numeric values.csv")

# convert to numeric, anything invalid => NaN
baseline_obs <- baseline_raw |>
  mutate(across(
    c(
      air_temp,
      water_temp,
      d_o,
      d_o_saturation,
      ph,
      specific_cond,
      transparency_rep1,
      transparency_rep2,
      transparency,
      transparency_tube_length
    ),
    to_numeric
  )) |>
  # store conductivity in µS/cm. validate_measures() fixes mixed-up units
  mutate(
    specific_cond = if_else(
      specific_cond_units %in% "mS/cm",
      specific_cond * 1000,
      specific_cond
    )
  )

message(
  "Total baseline: ",
  nrow(baseline_obs),
  ", most recent: ",
  max(baseline_obs$date)
)

# data check
if (FALSE) {
  baseline_obs |> count(year(date))

  baseline_obs |> filter(is.nan(air_temp))

  baseline_obs |>
    # filter(between(specific_cond, 5, 100)) |>
    # filter(between(specific_cond, 0, 5)) |>
    ggplot(aes(specific_cond)) +
    geom_histogram()

  baseline_obs |>
    filter(date >= "2026-1-1")

  baseline_obs |>
    filter(station_id == 10048579)
}


## Streamflow ----

flow_xl <- load_xl("wav_flow.xlsx")
# names(flow_xl)

# average of the numbers typed into a set of columns
entered_mean <- function(...) {
  x <- pick(...) |> mutate(across(everything(), to_numeric))
  out <- rowMeans(x, na.rm = TRUE)
  replace(out, is.nan(out), NA)
}

flow_raw <- flow_xl |>
  # averages of the raw depths and float times, to check SWIMS's calculations.
  # Only used in validation, dropped from the final data
  mutate(
    entered_depth_mean = entered_mean(num_range("stream_point_", 1:20)),
    entered_float_mean = entered_mean(starts_with("velocity_float_trial_"))
  ) |>
  select(
    fsn = fieldwork_seq_no,
    datetime = start_date_time,
    station_id,
    flow_method_used,
    stream_width,
    average_stream_depth,
    cross_sectional_area,
    length_assessed,
    average_surface_velocity,
    velocity_correction_factor,
    corrected_surface_velocity,
    calculated_streamflow = calculated_streamflow_cfs,
    corrected_streamflow = calculated_corrected_streamflow_cfs,
    entered_streamflow = stream_flow_cfs,
    entered_depth_mean,
    entered_float_mean,
    weather_conditions,
    weather_last_2_days = weather_past_two_days,
    group_seq_no,
    group_desc,
    fieldwork_comment
  ) |>
  mutate(datetime = swims_time(datetime)) |>
  mutate(date = as_date(datetime), .after = datetime) |>
  mutate(across(c(fsn, station_id), as.integer)) |>
  distinct(fsn, station_id, date, .keep_all = T) |>
  filter(between(date, as_date("2015-1-1"), MAX_DATE))

# identify bad values
flow_nan <- flow_raw |>
  try_convert_numeric(c(
    "stream_width",
    "average_stream_depth",
    "cross_sectional_area",
    "length_assessed",
    "average_surface_velocity",
    "velocity_correction_factor",
    "corrected_surface_velocity",
    "calculated_streamflow",
    "corrected_streamflow",
    "entered_streamflow"
  ))
flow_nan |> write_csv("QC/flow non-numeric values.csv")

# save good values and finalize flow
flow_obs <- flow_raw |>
  mutate(across(
    stream_width:entered_streamflow,
    to_numeric
  )) |>
  mutate(
    # float method: use the flow SWIMS calculated from the measurements, even if
    # one was also typed in. Otherwise the entered flow comes first
    streamflow = if_else(
      is_float_method(flow_method_used) & !is.na(corrected_streamflow),
      corrected_streamflow,
      # need to turn NaNs into Inf so they don't get treated as NA
      nan_coalesce(entered_streamflow, corrected_streamflow)
    ),
    .after = entered_streamflow
  )

message(
  "Total streamflow: ",
  nrow(flow_obs),
  ", most recent: ",
  max(flow_obs$date)
)

# data check
if (FALSE) {
  flow_obs |> count(year(datetime))

  max(flow_obs$date)
  compare_fieldwork(baseline_obs, flow_obs)

  # check for infinity
  flow_obs |> filter(is.nan(streamflow))
  flow_obs |> filter(if_any(where(is.numeric), is.nan)) |> view()

  flow_obs |> filter(station_id == 10059011) |> view()

  # start times should peak mid-morning (see swims_time())
  tz(flow_obs$datetime)
  hist(hour(flow_obs$datetime))
}


## Macroinvertebrates ----------------------------------------------------------

macro_index <- read_csv("macro_species_index.csv")
macro_species <- macro_index |>
  drop_na(group) |>
  pull(dnr_parameter_description)

macro_xl <- load_xl("wav_macro.xlsx", clean = FALSE)
# names(macro_xl)

### Fieldwork and scores ----

macro_raw <- macro_xl |>
  select(-all_of(macro_species)) |>
  janitor::clean_names() |>
  select(
    fsn = fieldwork_seq_no,
    station_id,
    # plan_name,
    datetime = start_date_time,
    biotic_index_group_1_animals = no_of_group_1_animals,
    biotic_index_group_2_animals = no_of_group_2_animals,
    biotic_index_group_3_animals = no_of_group_3_animals,
    biotic_index_group_4_animals = no_of_group_4_animals_present,
    biotic_index_total_animals = total_animals,
    # ends_with("total_value"),
    biotic_index_score = index_score,
    group_seq_no,
    group_desc,
    fieldwork_comment
  ) |>
  mutate(datetime = swims_time(datetime)) |>
  mutate(date = as_date(datetime), .after = datetime) |>
  mutate(across(c(fsn, station_id), as.integer)) |>
  arrange(datetime)

macro_obs <- macro_raw |>
  filter(date <= MAX_DATE) |>
  drop_na(biotic_index_score) |>
  mutate(across(ends_with("_animals"), as.integer)) |>
  mutate(across(biotic_index_score, to_numeric)) |>
  # the form doesn't explicitly ask if you did a biotic index and if people click
  # and then unclick an animal it fills in zeros. We discard this as invalid data
  filter(biotic_index_total_animals > 0)

message(
  "Total macros: ",
  nrow(macro_obs),
  ", most recent: ",
  max(macro_obs$date),
  ". ",
  nrow(macro_raw) - nrow(macro_obs),
  " obs LOST due to filters."
)

# data check
if (FALSE) {
  macro_obs |> count(year(datetime))

  str(macro_obs)
  max(macro_obs$date)
  compare_fieldwork(baseline_obs, flow_obs, macro_obs)

  macro_obs |>
    filter(!(fsn %in% baseline_data$fsn)) |>
    view()

  macro_obs |>
    filter(biotic_index_total_animals == 0) |>
    view()

  macro_raw |> filter(station_id == 10057411) |> view()
  macro_raw |> filter(station_id == 10057413)
}


### Individual species counts ----

macro_species_counts <- macro_xl |>
  mutate(across(all_of(macro_species), ~ .x %in% c("Present", "YES"))) |>
  select(fsn = FIELDWORK_SEQ_NO, all_of(macro_species)) |>
  pivot_longer(
    all_of(macro_species),
    names_to = "species_name",
    values_to = "present"
  ) |>
  left_join(macro_index, join_by(species_name == dnr_parameter_description)) |>
  right_join(
    macro_obs |>
      select(fsn, station_id, datetime, date)
  ) |>
  relocate(station_id, datetime, date, .after = fsn) |>
  mutate(year = year(date), .after = date) |>
  mutate(species_name = factor(species_name, levels = macro_species)) |>
  arrange(datetime, species_name)


# data check
if (FALSE) {
  macro_species_counts |>
    select(-c(dnr_parameter_code, group)) |>
    pivot_wider(names_from = species_name, values_from = present)

  macro_species_counts |>
    filter(fsn %in% sample(fsn, 100)) |>
    write_csv("macro_data_subset.csv")
}


## Combine datasets ----

baseline_merged <- bind_rows(baseline_obs, flow_obs, macro_obs) |>
  merge_by("fsn")

# SWIMS saves a blank start time as exactly 12:00:00 AM. If the visit ended 0-4 h
# after noon it really started at 12 PM, which the start_hour check fixes
no_start_time <- baseline_merged |>
  mutate(
    end_hour = as.numeric(
      difftime(end_datetime, floor_date(datetime, "day"), units = "hours")
    )
  ) |>
  filter(
    decimal_hour(datetime) == 0,
    !coalesce(between(end_hour, 12, 16), FALSE)
  ) |>
  select(fsn)

# finalize baseline data
baseline_data <- baseline_merged |>
  select(-end_datetime) |>
  arrange(datetime) |>
  mutate(
    # checked for AM/PM mistakes in "Data validation"
    start_hour = decimal_hour(datetime),
    year = year(date),
    month = month(date),
    day = day(date),
    yday = yday(date),
    .after = date
  ) |>
  left_join_at(stn_list, "station_id") |>
  left_join_at(
    macro_species_counts |>
      select(fsn, species_name, present) |>
      pivot_wider(names_from = species_name, values_from = present),
    "biotic_index_score"
  ) |>
  mutate(across(
    c(weather_last_2_days, fieldwork_comment, additional_comments),
    ~ str_to_sentence(str_squish(.x))
  )) |>
  mutate(
    weather_conditions = str_to_sentence(gsub("_", " ", weather_conditions))
  ) |>
  relocate(
    weather_conditions,
    weather_last_2_days,
    fieldwork_comment,
    additional_comments,
    group_seq_no,
    group_desc,
    .after = everything()
  ) |>
  arrange(datetime)

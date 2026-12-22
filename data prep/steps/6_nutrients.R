#' Nutrients: total phosphorus data. Exports tp_data.csv
#'
#' Sourced by data_prep.R

# NUTRIENT / PHOSPHORUS ========================================================

nutrient_xl <- load_xl("wav_nutrient.xlsx")
names(nutrient_xl)

# tp data in units of mg/L = ppm
nutrient_raw <- nutrient_xl |>
  select(
    fsn = fieldwork_seq_no,
    datetime = start_date_time,
    collector_name,
    result_value_no,
    station_id,
    plan_id,
    plan_name
  ) |>
  drop_na(result_value_no) |>
  mutate(across(c(fsn, station_id), as.integer)) |>
  mutate(
    result_value_no = result_value_no |>
      str_replace_all(fixed("*"), "") |>
      str_replace_all("ND", "0") |>
      to_numeric()
  ) |>
  rename(tp = result_value_no) |>
  mutate(
    datetime = swims_time(datetime),
    date = as_date(datetime),
    year = year(date),
    month = month(date),
    month_name = month.name[month],
    .after = datetime
  ) |>
  arrange(datetime)

nutrient_obs <- nutrient_raw |>
  merge_by("fsn") |>
  filter(month %in% 5:10, date <= MAX_DATE) |>
  left_join_at(stn_list, "station_id") |>
  drop_na(latitude, longitude, tp)

message(
  "Total nutrient: ",
  nrow(nutrient_obs),
  ", most recent: ",
  max(nutrient_obs$date)
)

# data check
if (FALSE) {
  nutrient_obs |> count(year(datetime))

  # count of plan_ids
  nutrient_obs |> count(plan_id, sort = TRUE)

  # non-cbsm plans
  nutrient_obs |>
    filter(!str_detect(plan_id, "CBSM")) |>
    count(plan_id, sort = TRUE)

  # by month
  nutrient_obs |> count(month, month_name)

  # highest phosphorus
  nutrient_obs |> slice_max(tp, n = 5)

  hist(nutrient_obs$tp)
  hist(hour(nutrient_obs$datetime))
  tz(nutrient_obs$datetime)

  validate(log(nutrient_obs$tp))

  nutrient_obs |>
    st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
    ggplot() +
    geom_sf(data = counties, fill = "grey", lwd = .25) +
    geom_sf(
      aes(fill = log1p(tp * 1000 + 1)),
      shape = 21,
      size = 2,
      alpha = .5
    ) +
    scale_fill_distiller(palette = "Spectral") +
    facet_wrap(~year) +
    theme(legend.position = "inside", legend.position.inside = c(.85, .15))
}

## Export nutrient data ----

tp_final <- nutrient_obs |>
  select(-datetime) |>
  arrange(station_id, date) |>
  filter(tp < 5) # for now to catch bad data

tp_final |> write_csv(data_dir("tp_data.csv"), na = "")

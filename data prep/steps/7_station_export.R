#' Station export: list of stations that have any data. Needs baseline_final,
#' the nutrient data and the thermistor inventory. Exports stn_list.csv
#'
#' Sourced by data_prep.R

# THERMISTORS ==================================================================

# see Thermistors project

therm_inventory <- read_csv(data_dir("therm_inventory.csv"))
# hobo_data <- read_csv(data_dir("therm_data.csv.gz"))

# must be TRUE
# all(unique(hobo_data$station_id) %in% therm_inventory$station_id)
# all(unique(hobo_data$station_id) %in% stn_list$station_id)

# STATIONS EXPORT ==============================================================

# generate station lists
stn_ids <- sort(unique(c(
  baseline_final$station_id,
  tp_final$station_id,
  therm_inventory$station_id
)))

stn_list_keep <- stn_list |>
  filter(station_id %in% stn_ids) |>
  mutate(
    station_name = str_squish(str_replace_all(
      station_name,
      "[^[:alnum:][:punct:] ]",
      ""
    ))
  )

if (FALSE) {
  stn_list_keep |> filter(is.na(station_name))
  stn_list_keep |> validate_stns()
}

## Make sure there are no stations missing from the list ----
stopifnot(
  "baseline" = baseline_final |>
    count(station_id, sort = T) |>
    filter(!(station_id %in% stn_list$station_id)) |>
    nrow() ==
    0,
  "nutrient" = tp_final |>
    count(station_id, sort = T) |>
    filter(!(station_id %in% stn_list$station_id)) |>
    nrow() ==
    0,
  "therm" = therm_inventory |>
    count(station_id, sort = T) |>
    filter(!(station_id %in% stn_list$station_id)) |>
    nrow() ==
    0
)

## Plot stations on a map ----
if (FALSE) {
  stn_list_keep |>
    count(county_name, sort = T) |>
    print(n = 100)

  stn_list_keep |>
    mutate(label = paste0("[", station_id, "] ", station_name)) |>
    leaflet() |>
    addTiles() |>
    addCircleMarkers(
      label = ~label,
      radius = 1,
      opacity = 1,
      fill = F
    ) |>
    addMarkers(
      label = ~label,
      clusterOptions = markerClusterOptions()
    )
}

## Export station list ----
stn_list_keep |> write_csv(data_dir("stn_list.csv"), na = "")

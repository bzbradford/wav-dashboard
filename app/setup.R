## SETUP ##

# resets Rdata and generates variables for the app that take a little time to compute

# Load packages ----

library(tidyverse)
library(janitor)
library(shiny)
library(sf)


# Clear environment ----

rm(list = ls(all.names = TRUE)) # remove all objects
gc() # garbage collect

MAX_DATE <- as_date("2026-12-31")


# Functions ----

## Used here only ----

create_popups <- function(df) {
  title <- "<div class=popup-title>Monitoring Station Details</div>"
  cols <- names(df)
  lapply(seq_len(nrow(df)), function(r) {
    row <- slice(df, r)
    details <-
      lapply(seq_along(cols), function(c) {
        paste0("<b>", cols[c], ":</b> ", row[c])
      }) |>
      paste0(collapse = "<br>")
    paste0(title, details)
  }) |>
    paste0()
}


# Reads the column dictionary for the baseline data, fills defaults, and checks
# it against `data`. Stops with every problem listed at once
read_col_dict <- function(path, data) {
  sections <- c(
    "Fieldwork",
    "Baseline",
    "Streamflow",
    "Macroinvertebrates",
    "Comments",
    "Data validation",
    "Station"
  )
  sources <- c("volunteer", "swims", "dashboard", "station")

  dict <- read_csv(path, col_types = cols(.default = col_character())) |>
    mutate(
      label = coalesce(label, str_to_sentence(str_replace_all(col, "_", " "))),
      show = as.logical(coalesce(show, "TRUE")),
      units = coalesce(units, ""),
      description = coalesce(description, "")
    )

  data_cols <- str_subset(names(data), "_units$", negate = TRUE)
  bad <- function(x) paste(unique(x), collapse = ", ")
  problems <- c(
    if (anyNA(dict$col)) "blank `col`",
    if (anyDuplicated(dict$col)) {
      paste("duplicated `col`:", bad(dict$col[duplicated(dict$col)]))
    },
    if (!all(dict$section %in% sections)) {
      paste("unknown `section`:", bad(setdiff(dict$section, sections)))
    },
    if (!all(dict$source %in% sources)) {
      paste("unknown `source`:", bad(setdiff(dict$source, sources)))
    },
    if (anyNA(dict$show)) "`show` must be TRUE, FALSE or blank",
    if (length(setdiff(dict$col, data_cols)) > 0) {
      paste("not in the data:", bad(setdiff(dict$col, data_cols)))
    },
    if (length(setdiff(data_cols, dict$col)) > 0) {
      paste("missing from the dictionary:", bad(setdiff(data_cols, dict$col)))
    }
  )

  if (length(problems) > 0) {
    stop(
      "Problems in ",
      path,
      ":\n",
      paste("-", problems, collapse = "\n"),
      call. = FALSE
    )
  }

  dict
}

if (FALSE) {
  read_col_dict("baseline_columns.csv", baseline_data)
  read_col_dict(
    "baseline_columns.csv",
    mutate(baseline_data, new_col = 1, date = NULL)
  )
}

get_coverage <- function(df) {
  years <- df |>
    distinct(station_id, year) |>
    group_by(station_id) |>
    summarise(
      data_years = paste(year, collapse = ", "),
      max_fw_year = max(year, na.rm = TRUE)
    ) |>
    rowwise() |>
    mutate(data_year_list = list(unique(sort(strsplit(data_years, ", ")[[1]]))))
  dates <- df |>
    group_by(station_id) |>
    summarise(max_fw_date = max(date, na.rm = TRUE))
  left_join(years, dates, by = "station_id")
}

check_missing_stns <- function(data, pts, type) {
  missing <- data |>
    distinct(station_id, station_name) |>
    filter(!(station_id %in% pts$station_id)) |>
    arrange(station_id)

  if (nrow(missing) > 0) {
    warning(
      nrow(missing),
      "/",
      nrow(pts) + nrow(missing),
      " ",
      type,
      " stations are missing from the station list!",
      call. = FALSE
    )
  }
}


# Load data ---------------------------------------------------------------

data_dir <- function(f) {
  file.path("../data", f)
}

load_csv <- function(fname, ...) {
  df <- read_csv(data_dir(fname), show_col_types = FALSE, ...)
  if ("date" %in% names(df)) {
    df <- filter(df, date <= MAX_DATE)
  }
  df
}


## Shapefiles ----

# also used in watershed tab
fmt_area <- function(area) {
  sq_km <- area / 1e6
  sq_mi <- sq_km * 0.3861
  sprintf(
    "%s sq km (%s sq mi)",
    formatC(sq_km, format = "f", big.mark = ",", digits = 1),
    formatC(sq_mi, format = "f", big.mark = ",", digits = 1)
  )
}

wi_counties <- data_dir("shp/counties.fgb") |>
  read_sf()
wi_state <- st_union(wi_counties)
waterbodies <- data_dir("shp/waterbodies.fgb") |>
  read_sf()
# only used for the map in the PDF reports, so it's kept out of .RData and
# global.R loads it the first time it's needed
data_dir("shp/flowlines.fgb") |>
  read_sf() |>
  saveRDS("flowlines.rds")
nkes <- data_dir("shp/nkes.fgb") |>
  read_sf() |>
  mutate(
    Label = paste0(
      "<b>",
      PlanName,
      "</b>",
      "<br>Ends: ",
      EndDate,
      "<br>Objective: ",
      Objective
    )
  )
huc8 <- data_dir("shp/huc8.fgb") |>
  read_sf() |>
  mutate(
    Label = paste0(
      "<b>",
      Huc8Name,
      " Subbasin</b>",
      "<br>Area: ",
      fmt_area(Area),
      "<br>HUC8 Code: ",
      Huc8Code,
      "<br>HUC6 basin: ",
      MajorBasin
    )
  )
huc10 <- data_dir("shp/huc10.fgb") |>
  read_sf() |>
  mutate(
    Label = paste0(
      "<b>",
      Huc10Name,
      " Watershed</b>",
      "<br>Area: ",
      fmt_area(Area),
      "<br>HUC10 Code: ",
      Huc10Code,
      "<br>HUC8 subbasin: ",
      Huc8Name,
      "<br>HUC6 basin: ",
      MajorBasin
    )
  )
huc12 <- data_dir("shp/huc12.fgb") |>
  read_sf() |>
  mutate(
    Label = paste0(
      "<b>",
      Huc12Name,
      " Subwatershed</b>",
      "<br>Area: ",
      fmt_area(Area),
      "<br>HUC12 Code: ",
      Huc12Code,
      "<br>HUC10 watershed: ",
      Huc10Name,
      "<br>HUC8 subbasin: ",
      Huc8Name,
      "<br>HUC6 basin: ",
      MajorBasin
    )
  )


## Station lists ----

station_list <- load_csv("stn_list.csv")
station_pts <- station_list |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

## Baseline data ----

# adds a column right after `col` with the units in it
add_units <- function(.data, col, units) {
  mutate(
    .data,
    "{col}_units" := case_when(is.na(.data[[col]]) ~ NA, TRUE ~ units),
    .after = {{ col }}
  )
}

baseline_data <- load_csv(
  "baseline_data.csv",
  col_types = cols(time = col_character())
) |>
  arrange(station_id, date) |>
  mutate(datetime = with_tz(datetime, tzone = "America/Chicago")) |>
  rename(fieldwork_seq_no = fsn)

# column order, labels, units and descriptions for the app's table and downloads
baseline_cols <- read_col_dict("baseline_columns.csv", baseline_data)
baseline_data <- select(baseline_data, all_of(baseline_cols$col))
for (i in which(baseline_cols$units != "")) {
  baseline_data <- add_units(
    baseline_data,
    baseline_cols$col[i],
    baseline_cols$units[i]
  )
}

# validation notes for single values, marked in the app's table
baseline_flags <- load_csv("baseline_flags.csv") |>
  rename(fieldwork_seq_no = fsn)

baseline_coverage <- get_coverage(baseline_data)
baseline_stn_years <- baseline_data |> distinct(station_id, year)
baseline_years <- unique(baseline_stn_years$year)

baseline_pts <- station_pts |>
  filter(station_id %in% baseline_data$station_id) |>
  left_join(baseline_coverage, by = "station_id")

# this will produce a warning if there are missing stations for the data
check_missing_stns(baseline_data, baseline_pts, "baseline")


## Macroinvertebrates ----

macro_params <- load_csv("macro_parameters.csv") |>
  drop_na(group) |>
  rename(species_name = dnr_parameter_description)

macro_species <- macro_params$species_name

# 1=Sensitive (Blue), 4=Tolerant (Red), Invasive (Purple)
macro_groups <- c("Group 1", "Group 2", "Group 3", "Group 4", "Invasive")

macro_species_counts <- load_csv("macro_species_counts.csv") |>
  mutate(
    species_name = factor(species_name, levels = macro_species),
    group = factor(group, levels = macro_groups)
  ) |>
  arrange(datetime, species_name)


## Nutrient data ----

phoslimit <- 0.075 # mg/L or ppm

nutrient_data <- load_csv("tp_data.csv") |>
  rename(fieldwork_seq_no = fsn) |>
  arrange(station_id, date) |>
  mutate(exceeds_limit = tp > phoslimit, .after = tp)
nutrient_coverage <- get_coverage(nutrient_data)
nutrient_stn_years <- nutrient_data |> distinct(station_id, year)
nutrient_years <- unique(nutrient_stn_years$year)

nutrient_pts <- station_pts |>
  filter(station_id %in% nutrient_data$station_id) |>
  left_join(nutrient_coverage, by = "station_id")

check_missing_stns(nutrient_data, nutrient_pts, "nutrient")


## Thermistor data ----

# text columns repeat the same few values over 1.5 million rows, and load from
# .RData much faster as factors
therm_data <- load_csv("therm_data.csv.gz") |>
  mutate(across(where(is.character), factor))
therm_info <- load_csv("therm_inventory.csv")
therm_coverage <- get_coverage(therm_data)
therm_stn_years <- therm_data |> distinct(station_id, year)
therm_years <- unique(therm_stn_years$year)

therm_pts <- station_pts |>
  filter(station_id %in% therm_data$station_id) |>
  left_join(therm_coverage, by = "station_id")

check_missing_stns(therm_data, therm_pts, "thermistor")


# Data coverage ----

all_coverage <- bind_rows(
  mutate(baseline_coverage, source = "Baseline"),
  mutate(nutrient_coverage, source = "Nutrient"),
  mutate(therm_coverage, source = "Thermistor")
) |>
  group_by(station_id) |>
  summarise(
    data_sources = paste(source, collapse = "/"),
    data_years = paste(data_years, collapse = ", "),
    max_fw_year = max(max_fw_year),
    max_fw_date = as.character(max(max_fw_date))
  ) |>
  rowwise() |>
  mutate(
    data_year_list = list(unique(sort(strsplit(data_years, ", ")[[1]]))),
    data_years = paste(data_year_list, collapse = ", ")
  ) |>
  ungroup() |>
  left_join(
    count(baseline_data, station_id, name = "baseline_data_obs"),
    by = "station_id"
  ) |>
  left_join(
    count(nutrient_data, station_id, name = "nutrient_data_obs"),
    by = "station_id"
  ) |>
  left_join(
    {
      therm_data |>
        count(station_id, date) |>
        count(station_id, name = "thermistor_days_recorded")
    },
    by = "station_id"
  ) |>
  replace_na(list(
    baseline_data_obs = 0,
    nutrient_data_obs = 0,
    thermistor_days_recorded = 0
  ))

# all_coverage |>
#   select(-"data_year_list") |>
#   write_csv("station data coverage.csv")

all_stn_years <- bind_rows(
  baseline_stn_years,
  therm_stn_years,
  nutrient_stn_years
) |>
  distinct(station_id, year) |>
  arrange(station_id, year) |>
  left_join(station_list, by = "station_id") |>
  mutate(label = paste(station_id, station_name, sep = ": ")) |>
  mutate(
    baseline_stn = station_id %in% baseline_pts$station_id,
    therm_stn = station_id %in% therm_pts$station_id,
    nutrient_stn = station_id %in% nutrient_pts$station_id
  )

baseline_tallies <- baseline_data |>
  count(station_id, year, name = "baseline") |>
  mutate(baseline = paste("\u2705", baseline, "obs"))

nutrient_tallies <- nutrient_data |>
  count(station_id, year, name = "nutrient") |>
  mutate(nutrient = paste("\u2705", nutrient, "obs"))

therm_tallies <- therm_data |>
  count(station_id, year, date) |>
  count(station_id, year, name = "thermistor") |>
  mutate(thermistor = paste("\u2705", thermistor, "days"))

all_stn_data <- all_stn_years |>
  select(station_id, year) |>
  left_join(baseline_tallies, by = c("station_id", "year")) |>
  left_join(nutrient_tallies, by = c("station_id", "year")) |>
  left_join(therm_tallies, by = c("station_id", "year")) |>
  mutate(across(where(is.numeric), as.character)) |>
  replace_na(list(
    baseline = "\u274c",
    nutrient = "\u274c",
    thermistor = "\u274c"
  ))

# all_stn_data |>
#   mutate(across(everything(), ~gsub("\u2705 ", "", .x))) |>
#   mutate(across(everything(), ~gsub("\u274c", "", .x))) |>
#   write_csv("station data coverage.csv")

# Finalize sites lists ----

all_pts <- station_pts |>
  mutate(label = paste(station_id, station_name, sep = ": ")) |>
  mutate(
    baseline_stn = station_id %in% baseline_pts$station_id,
    therm_stn = station_id %in% therm_pts$station_id,
    nutrient_stn = station_id %in% nutrient_pts$station_id
  ) |>
  filter(baseline_stn | therm_stn | nutrient_stn) |>
  left_join(all_coverage, by = "station_id") |>
  mutate(
    station_id = as.numeric(station_id),
    label = paste(station_id, station_name, sep = ": "),
    map_label = lapply(
      str_glue(
        "
      <b>{data_sources} Monitoring Station</b><br>
      Station ID: {station_id}<br>
      Name: {str_trunc(station_name, 50)}<br>
      Most recent data: {format(as.Date(max_fw_date), '%b %d, %Y')}
    "
      ),
      shiny::HTML
    )
  )

all_stns <- all_pts |>
  select(-c(data_year_list)) |>
  st_set_geometry(NULL)

all_labels <- setNames(all_pts$label, as.character(all_pts$station_id))

all_popups <- all_pts |>
  st_set_geometry(NULL) |>
  select(
    -c(
      baseline_stn,
      therm_stn,
      nutrient_stn,
      data_year_list,
      label,
      map_label,
      station_seq_no
    )
  ) |>
  clean_names(case = "title", abbreviations = c("ID", "DNR", "WBIC", "HUC")) |>
  create_popups() |>
  setNames(all_pts$station_id)

all_stn_list <- all_pts |>
  st_set_geometry(NULL) |>
  select(label, station_id) |>
  deframe() |>
  as.list()


# Generate station totals for map coloring ----

#' color map by
#' n years
#' n fieldwork
#' baseline and nutrient params

stn_fieldwork_counts <- bind_rows(
  baseline_data |>
    summarize(
      n_fieldwork = n_distinct(fieldwork_seq_no),
      .by = c(station_id, year)
    ),
  nutrient_data |>
    summarize(
      n_fieldwork = n_distinct(fieldwork_seq_no),
      .by = c(station_id, year)
    ),
  therm_data |>
    summarize(n_fieldwork = 2, .by = c(station_id, year))
) |>
  summarize(
    n_years = n_distinct(year),
    n_fieldwork = sum(n_fieldwork),
    .by = station_id
  )

# names, plot, and map settings for baseline and nutrient data
data_opts <- read_csv("options.csv", show_col_types = FALSE) |>
  mutate(
    label = if_else(is.na(units), name, str_glue("{name} ({units})")),
    .after = name
  ) |>
  replace_na(list(units = ""))

stn_measure_stats <- bind_rows(
  baseline_data |>
    pivot_longer(
      cols = any_of(data_opts$col),
      names_to = "measure"
    ) |>
    select(station_id, date, measure, value),
  nutrient_data |>
    pivot_longer(tp, names_to = "measure") |>
    select(station_id, date, measure, value)
) |>
  drop_na(value) |>
  summarize(
    n = n(),
    across(
      value,
      c(mean = mean, median = median, min = min, max = max),
      .names = "{.fn}"
    ),
    .by = c(station_id, measure)
  )

map_color_data <- stn_fieldwork_counts |>
  left_join({
    stn_measure_stats |>
      select(station_id, measure, mean) |>
      pivot_wider(names_from = measure, values_from = mean)
  })


# Landscape data ----

landcover_classes <- load_csv("nlcd_classes.csv")
landscape_data <- load_csv("nlcd_landcover.csv") |>
  left_join(landcover_classes) |>
  group_by(across(-c(class, area, pct_area))) |>
  summarize(across(c(area, pct_area), sum), .groups = "drop")

mean_landscape <- landscape_data |>
  group_by(huc_level, class_name, hex) |>
  summarize(pct_area = mean(pct_area), .groups = "drop")

watershed_sizes <- landscape_data |>
  group_by(huc_level, huc) |>
  summarize(area = mean(total_area), .groups = "drop_last") |>
  summarize(area = mean(area)) |>
  deframe()


# Save and summarize data update ----
.build_data_summary <- function(rdata = NULL) {
  if (is.character(rdata)) {
    load(rdata)
  }

  # Compute per-year and overall stats separately (both cheap, single-pass
  # aggregates over the original data), then stack the small results —
  # avoids duplicating the underlying data just to add a totals row.
  add_year_summary <- function(data, ...) {
    data |>
      summarize(..., .by = year) |>
      bind_rows(summarize(data, year = 9999, ...))
  }

  bl <- baseline_data |>
    add_year_summary(bl_stns = n_distinct(station_id), bl_obs = n())
  ntr <- nutrient_data |>
    add_year_summary(ntr_stns = n_distinct(station_id), ntr_obs = n())
  therm <- therm_data |>
    add_year_summary(therms = n_distinct(logger_sn))

  res <- bl |>
    left_join(ntr, by = "year") |>
    left_join(therm, by = "year") |>
    arrange(year)
  res[is.na(res)] <- 0
  res
}

# copy existing data to backup and get a summary of it
.prev_data <- if (
  isTRUE(
    (file.exists(".RData") & !file.exists("backup.RData")) |
      (tools::md5sum("backup.RData") != tools::md5sum(".RData"))
  )
) {
  file.copy(".RData", "backup.RData", overwrite = TRUE)
  .build_data_summary("backup.RData")
}

save.image()

.cur_data <- .build_data_summary()

if (!is.null(.prev_data)) {
  message("\nPrevious data:")
  print(.prev_data)
  message("\nNew data:")
  print(.cur_data)
  message("\nDifference:")
  .prev_data |>
    bind_rows(.cur_data) |>
    summarize(across(everything(), diff), .by = year) |>
    print()
} else {
  message("No change from prev data:")
  print(.cur_data)
}

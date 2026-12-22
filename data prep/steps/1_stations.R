#' Stations: loads shapefiles and the SWIMS station list, fixes and checks
#' locations, joins watershed info. Makes stn_list, stn_list.sf
#'
#' Sourced by data_prep.R

# SHAPEFILES ===================================================================

# update and export shapefiles if needed. Will take a few min
if (FALSE) {
  source("update_shapefiles.R")
} else {
  load("shapefiles.RData")
}


# STATIONS =====================================================================

## Load ----
stn_xl <- load_xl("wav_all_stns.xlsx")
names(stn_xl)

# non-numeric station ids
# stn_xl |> filter(!is.finite(as.numeric(station_id)))

stns_in <- stn_xl |>
  select(
    station_id,
    station_name = primary_station_name,
    latitude = calc_ll_lat_dd_amt,
    longitude = calc_ll_long_dd_amt,
    station_seq_no = monit_station_seq_no,
    wbic,
    waterbody = official_waterbody_name,
    station_type = station_type_code,
    county_name
  ) |>
  mutate(station_id = as.integer(station_id)) |>
  drop_na(station_id) |>
  distinct(station_id, .keep_all = T) |>
  arrange(station_id)

stn_corrections <- tribble(
  ~station_id , ~latitude , ~longitude ,
     10055326 , 44.048073 , -88.688243 ,
     10060233 , 45.998043 , -89.404756 ,
     10060454 , 45.823530 , -92.012559 ,
     10060158 , 42.70712  , -89.9069
)


## Validation ----
stns_valid <- stns_in |>
  bind_rows(stn_corrections) |>
  merge_by("station_id") |>
  validate_stns()

stns_valid.sf <- stns_valid |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

stns_invalid <- validate_stns(stns_in, F)

# data check
if (FALSE) {
  stns_in |>
    filter(station_id == 10060158)
  # optionally export invalid station lists
  for (nm in names(stns_invalid)) {
    local({
      df <- stns_invalid[[nm]]$data
      print(nm)
      print(df)
      if (nrow(df) > 0) {
        write_excel_csv(df, sprintf("QC/invalid_stns_%s.csv", nm), na = "")
      }
    })
  }

  # map the stations
  stns_valid |>
    leaflet() |>
    addTiles() |>
    addCircleMarkers(
      lng = ~longitude,
      lat = ~latitude,
      radius = 1,
      fillColor = "orange",
      weight = 0,
      fillOpacity = 1
    )
}

## Get station elevations ----
# optional extra data, can skip if raster not available
elev <- rast("D:/GIS/raster/wi_elevation_10m/NED_10m_elevation.tif")
stn_elev <- terra::extract(
  elev,
  stns_valid.sf |> st_transform(crs = st_crs(elev))
)$BinValues


## Join shapefile data ----
stn_list.sf <- stns_valid.sf |>
  select(-county_name) |>
  st_join(
    counties |> select(CountyName, DnrRegion),
    join = st_nearest_feature # some sites are outside the strict state boundaries so we just join by nearest county
  ) |>
  st_join(huc12 |> select(-Area)) |>
  st_join(dnr_watersheds |> select(DnrWatershedCode, DnrWatershedName)) |>
  select(
    station_id,
    station_name,
    latitude,
    longitude,
    station_seq_no,
    wbic,
    waterbody,
    station_type,
    county_name = CountyName,
    dnr_region = DnrRegion,
    huc12 = Huc12Code,
    sub_watershed = Huc12Name,
    huc10 = Huc10Code,
    watershed = Huc10Name,
    dnr_watershed_name = DnrWatershedName,
    dnr_watershed_code = DnrWatershedCode,
    huc8 = Huc8Code,
    sub_basin = Huc8Name,
    major_basin = MajorBasin,
    geometry
  ) |>
  mutate(elevation_ft = stn_elev, .before = geometry) |>
  distinct(station_id, .keep_all = TRUE)

# convert to tibble
stn_list <- stn_list.sf |> st_set_geometry(NULL)

message("Total stations: ", nrow(stn_list))

# inspect
if (FALSE) {
  stn_list |> filter(is.na(station_name))
  stn_list |> filter(is.na(county_name))
  stn_list |> filter(station_id == 10048579)
}

## Export full station list ----
stn_list |> write_csv(data_dir("stn_list_full.csv"), na = "")

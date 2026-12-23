#' Data validation: checks and cleans baseline_data, adds notes for the
#' dashboard, exports baseline_data.csv and baseline_flags.csv. Makes
#' baseline_validation, validation_notes, baseline_clean, baseline_final
#'
#' Sourced by data_prep.R

## Data validation ----

# look at histograms of each parameter to determine appropriate ranges
if (FALSE) {
  names(baseline_data)
  bd <- baseline_data

  # baseline params
  names(select_if(baseline_obs, is.numeric))
  validate(bd$air_temp) # convert some from F to C
  validate(bd$air_temp, -20, 40)
  validate(bd$water_temp) # convert some from F to C
  validate(bd$d_o)
  validate(bd$d_o, 0, 25)
  validate(bd$d_o_saturation)
  validate(bd$d_o_saturation, 0, 150)
  validate(bd$ph)
  validate(bd$ph, 4, 10)
  validate(bd$specific_cond)
  validate(bd$specific_cond, 0, 5)
  validate(bd$specific_cond, 5, 5000)
  validate(bd$transparency, 0, 120)

  # streamflow params
  names(select_if(flow_obs, is.numeric))
  validate(bd$stream_width)
  validate(log(bd$stream_width))
  validate(bd$stream_width, 1, 150)
  validate(bd$average_stream_depth)
  validate(bd$average_stream_depth, 0, 20)
  validate(bd$average_surface_velocity)
  validate(log(bd$average_surface_velocity))
  validate(bd$average_surface_velocity, 0, 6)
  validate(bd$streamflow)
  validate(log(bd$streamflow))
  validate(bd$streamflow, 0, 300)
  validate(bd$entered_streamflow)
  validate(log(bd$entered_streamflow))
  validate(bd$entered_streamflow, 0, 2000)
  validate(bd$calculated_streamflow)
  validate(log(bd$calculated_streamflow))
  validate(bd$calculated_streamflow, 0, 300)
  validate(bd$corrected_streamflow)
  validate(log(bd$corrected_streamflow))
  validate(bd$corrected_streamflow, 0, 250)

  # macroinvertebrates
  validate(bd$biotic_index_total_animals)
  validate(bd$biotic_index_score)
}

# names and units used in messages to volunteers
measure_labels <- tribble(
  ~measure                     , ~label                       , ~units  ,
  "start_hour"                 , "Start time"                 , ""      ,
  "air_temp"                   , "Air temperature"            , "°C"    ,
  "water_temp"                 , "Water temperature"          , "°C"    ,
  "d_o"                        , "Dissolved oxygen"           , "mg/L"  ,
  "d_o_saturation"             , "DO saturation"              , "%"     ,
  "ph"                         , "pH"                         , ""      ,
  "specific_cond"              , "Specific conductance"       , "µS/cm" ,
  "transparency_rep1"          , "Transparency trial 1"       , "cm"    ,
  "transparency_rep2"          , "Transparency trial 2"       , "cm"    ,
  "transparency"               , "Transparency"               , "cm"    ,
  "stream_width"               , "Stream width"               , "ft"    ,
  "average_stream_depth"       , "Average stream depth"       , "ft"    ,
  "length_assessed"            , "Length assessed"            , "ft"    ,
  "cross_sectional_area"       , "Cross-sectional area"       , "sq ft" ,
  "average_surface_velocity"   , "Average surface velocity"   , "ft/s"  ,
  "corrected_surface_velocity" , "Corrected surface velocity" , "ft/s"  ,
  "entered_streamflow"         , "Streamflow (entered)"       , "cfs"   ,
  "calculated_streamflow"      , "Streamflow (calculated)"    , "cfs"   ,
  "corrected_streamflow"       , "Streamflow (calculated)"    , "cfs"   ,
  "streamflow"                 , "Streamflow"                 , "cfs"   ,
  "biotic_index_total_animals" , "Biotic index total animals" , ""      ,
  "biotic_index_score"         , "Biotic index score"         , ""      ,
  "do_consistency"             , "Dissolved oxygen"           , ""      ,
  "do_missing"                 , "Dissolved oxygen"           , ""      ,
  "flow_calculation"           , "Streamflow"                 , ""      ,
  "flow_mismatch"              , "Streamflow"                 , ""      ,
  "flow_method"                , "Streamflow method"          , ""
)

# Validation rules, applied by validate_measures() in functions.R
#   min/max:   expected range. Values outside are KEPT but flagged as suspect
#   zero_ok:   whether exactly 0 is acceptable (if not, 0 is flagged)
#   hard_min/hard_max: physically impossible outside this range -> value REMOVED
#   fix:       automatic correction tried first, result is then re-checked
#     f_to_c   values above hard_max are assumed °F and converted to °C
#     ms_to_us specific_cond is in µS/cm (stated mS/cm already converted).
#              Values between 0 and min that weren't stated as mS/cm are
#              assumed mS/cm (x1000); values above hard_max (~seawater) that
#              were stated as mS/cm are assumed to really be µS/cm (/1000).
#              0 is removed
#     cap_tube transparency capped at the tube length (replaces max per row).
#              Text like ">120", "120+" or "clear" is read as the tube length,
#              and a number with stray characters ("120`") as that number
#     am_to_pm start times before min are assumed PM (SWIMS fills in AM)
# average_stream_depth: streams are measured in waders, so 4 ft is already deep.
# streamflow: this max is for visits with no method selected, otherwise FLOW_MAX
validation_rules <- tribble(
  ~measure                     , ~min  , ~max    , ~zero_ok , ~hard_min , ~hard_max , ~fix       ,
  "start_hour"                 ,   5   ,    22   , TRUE     ,         0 ,        24 , "am_to_pm" ,
  "air_temp"                   , -40   ,    40   , TRUE     ,       -50 ,        40 , "f_to_c"   ,
  "water_temp"                 ,  -1   ,    30   , TRUE     ,        -2 ,        40 , "f_to_c"   ,
  "d_o"                        ,   0   ,    25   , FALSE    ,         0 , Inf       , NA         ,
  "d_o_saturation"             ,   0   ,   250   , FALSE    ,         0 , Inf       , NA         ,
  "ph"                         ,   5.5 ,     9.5 , TRUE     ,         1 ,        14 , NA         ,
  "specific_cond"              ,   5   , 20000   , FALSE    ,         0 ,     50000 , "ms_to_us" ,
  "transparency_rep1"          ,   0   ,   120   , TRUE     ,         0 , Inf       , "cap_tube" ,
  "transparency_rep2"          ,   0   ,   120   , TRUE     ,         0 , Inf       , "cap_tube" ,
  "stream_width"               ,   0   ,   150   , TRUE     ,         0 , Inf       , NA         ,
  "average_stream_depth"       ,   0   ,     4   , TRUE     ,         0 , Inf       , NA         ,
  "length_assessed"            ,   0   , Inf     , TRUE     ,         0 , Inf       , NA         ,
  "cross_sectional_area"       ,   0   , Inf     , TRUE     ,         0 , Inf       , NA         ,
  "average_surface_velocity"   ,   0   ,     6   , TRUE     ,         0 , Inf       , NA         ,
  "corrected_surface_velocity" ,   0   , Inf     , TRUE     ,         0 , Inf       , NA         ,
  "entered_streamflow"         ,   0   ,  3000   , TRUE     ,         0 , Inf       , NA         ,
  "calculated_streamflow"      ,   0   , Inf     , TRUE     ,         0 , Inf       , NA         ,
  "corrected_streamflow"       ,   0   ,   200   , TRUE     ,         0 , Inf       , NA         ,
  "streamflow"                 ,   0   ,   300   , TRUE     ,         0 , Inf       , NA         ,
  "biotic_index_total_animals" ,   1   ,    22   , FALSE    ,         0 , Inf       , NA         ,
  "biotic_index_score"         ,   1   ,     4   , FALSE    ,         0 , Inf       , NA         ,
  # derived DO checks, computed after the values above are cleaned (2nd pass)
  "calc_do_sat_conc"           ,   0   ,    25   , FALSE    , -Inf      , Inf       , NA         ,
  "calc_do_sat"                ,   0   ,   250   , FALSE    , -Inf      , Inf       , NA         ,
  "calc_do_sat_diff"           , -20   ,    20   , TRUE     , -Inf      , Inf       , NA
)

# highest expected streamflow (cfs) by method. The float method needs a stream
# that can be waded, but some people report a USGS gauge under the meter method
FLOW_MAX <- c(float = 200, meter = 3000)

# a fieldwork event "has baseline data" if any of these have a value
key_measures <- c(
  "air_temp",
  "water_temp",
  "d_o",
  "d_o_saturation",
  "calc_do_sat_conc",
  "calc_do_sat",
  "calc_do_sat_diff",
  "ph",
  "specific_cond",
  "transparency",
  "stream_width",
  "average_stream_depth",
  "average_surface_velocity",
  "entered_streamflow",
  "corrected_streamflow",
  "streamflow",
  "biotic_index_total_animals",
  "biotic_index_score"
)

# SWIMS multiplies the float method's flow by this, after the velocity correction
# factor, because the float method overestimates flow by about 32% compared with a
# Marsh-McBirney meter. From a 2013 dissertation (Table 3.4, model 3), where the
# full equation is meter = exp(-0.276) * float^1.002, and exp(-0.276) = 0.76.
# SWIMS used the full equation until 2022, which is less than 1% higher for most
# flows
FLOAT_FACTOR <- 0.76

# calculate saturated DO mg/L at a given water temp (C) using APHA equation
# mean station elevation in WI = 850
calc_do_full_sat <- function(t, elevation_ft = 0) {
  # Return NA for non-valid water temperatures
  t[t < 0 | t > 30] <- NA

  # Base sea-level DO saturation (APHA polynomial)
  sat_sea_level <- 14.652 - 0.41022 * t + 7.991e-3 * t^2 - 7.7774e-5 * t^3

  # Atmospheric pressure correction ratio relative to sea level
  p_ratio <- (1 - (elevation_ft / 145442))^5.25588

  # Corrected saturation
  sat_corrected <- sat_sea_level * p_ratio

  round(sat_corrected, 2)
}

if (FALSE) {
  calc_do_full_sat(20)
  calc_do_full_sat(20, 1000)
  expand_grid(temp = seq(0, 30, by = 0.1), elevation = c(0, 600, 1000, 1500)) |>
    mutate(do = calc_do_full_sat(temp, elevation)) |>
    ggplot(aes(x = temp, y = do, color = elevation)) +
    geom_point()
  baseline_data |>
    mutate(
      do_sat_conc = calc_do_full_sat(water_temp),
      do_sat_calc = 100 * d_o / do_sat_conc,
      do_sat_diff = d_o_saturation - do_sat_calc,
      .after = d_o
    ) |>
    ggplot(aes(do_sat_calc)) +
    geom_histogram()
}

calc_rules <- validation_rules |> filter(str_starts(measure, "calc_"))
measured_rules <- validation_rules |> filter(!str_starts(measure, "calc_"))

# what was actually typed into SWIMS for non-numeric entries
entered_text <- bind_rows(baseline_nan, flow_nan) |>
  distinct(fsn, measure = parameter, .keep_all = TRUE) |>
  select(fsn, measure, entered)

# pass 1: validate the measured values (converts °F, removes impossible values)
validation_measured <- baseline_data |>
  validate_measures(measured_rules, entered_text, FLOW_MAX) |>
  rows_update(
    no_start_time |>
      mutate(
        measure = "start_hour",
        new_value = NA,
        status = "not_recorded",
        msg = "start time not recorded"
      ),
    by = c("fsn", "measure")
  )

baseline_validated <- baseline_data |>
  select(-all_of(measured_rules$measure)) |>
  left_join(
    validation_measured |>
      select(fsn, measure, new_value) |>
      pivot_wider(names_from = measure, values_from = new_value),
    by = "fsn"
  ) |>
  select(all_of(names(baseline_data))) |>
  mutate(
    # start time with AM/PM fixed, blank when not recorded
    datetime = force_tz(
      as_datetime(date) + round(coalesce(start_hour, 0) * 3600),
      "America/Chicago"
    ),
    time = fmt_hour(start_hour),
    .after = date
  ) |>
  # pass 2: transparency is the mean of the trials that are left (SWIMS's
  # average if neither is a number). DO consistency is calculated from the
  # *cleaned* temps and DO so that temps entered in °F still get checked
  mutate(
    transparency = coalesce(
      rowMeans(pick(transparency_rep1, transparency_rep2), na.rm = TRUE),
      replace(transparency, is.nan(transparency), NA)
    ),
    calc_do_sat_conc = calc_do_full_sat(
      water_temp,
      coalesce(elevation_ft, 700) # sub in for missing elevations probably just outside the DEM
    ),
    calc_do_sat = round(100 * d_o / calc_do_sat_conc),
    calc_do_sat_diff = round(d_o_saturation - calc_do_sat, 2),
    # same calculation as SWIMS's corrected_streamflow, from the raw depths and
    # float times. SWIMS's can be out of date (see issues_flow_mismatch)
    calc_streamflow = round(
      stream_width *
        entered_depth_mean *
        length_assessed /
        na_if(entered_float_mean, 0) *
        velocity_correction_factor *
        FLOAT_FACTOR,
      2
    )
  )

validation_calc <- validate_measures(
  baseline_validated,
  calc_rules,
  entered_text
)

# a single transparency trial: noted, and reported to volunteers unless it's the
# tube length (bottom visible, so a second trial would just repeat it)
validation_one_trial <- validation_measured |>
  filter(str_starts(measure, "transparency_rep"), !is.na(new_value)) |>
  filter(n() == 1, .by = fsn) |>
  mutate(
    measure = "transparency",
    value = new_value,
    status = "incomplete",
    msg = "only one transparency trial entered"
  )

# one row per fsn x measure, with status and message for anything not OK
baseline_validation <- bind_rows(
  validation_measured,
  validation_one_trial,
  validation_calc
)

# Compare each value with what's usual for the site. The fixed limits above have
# to allow for the biggest streams, so they miss mistakes like 60 cfs in a stream
# that's usually 2 cfs. Values are only flagged, never changed.
#
# Usual is the median of the site's own visits, after taking out the statewide
# seasonal pattern (each month's median), since few sites have enough visits to
# look at each month separately. Some sites are naturally variable, so to avoid
# flagging real values, a value has to be all of these:
#   - more than MAX_SPREADS from usual. Spread is the MAD, which a few bad values
#     don't affect, but it also ignores a site's occasional real highs and lows
#   - more than MAX_SD standard deviations from usual, which does count those
#   - past the highest or lowest value from the site's other visits, by min_spread
# The SD and range leave out the value being checked. A mistake made more than
# once at a site can hide itself, so the fixed limits have to catch those.
#   log:        compare as ratios, for measures that vary by multiples
#   min_spread: smallest spread to use, so very steady sites aren't flagged for
#               small changes (log scale: 0.25 is about 28%)
#   flag_low:   FALSE where low values are normal in dry weather
# Transparency and air temperature aren't included: muddy water after rain and
# the weather are too variable to have a usual value for a site.
MIN_SITE_VISITS <- 10
MAX_SPREADS <- 5
MAX_SD <- 4
site_rules <- tribble(
  ~measure                   , ~log  , ~min_spread , ~flag_low ,
  "water_temp"               , FALSE , 2           , TRUE      ,
  "d_o"                      , FALSE , 1           , TRUE      ,
  "ph"                       , FALSE , 0.25        , TRUE      ,
  "specific_cond"            , TRUE  , 0.15        , TRUE      ,
  "streamflow"               , TRUE  , 0.35        , FALSE     ,
  "average_stream_depth"     , TRUE  , 0.25        , TRUE      ,
  "stream_width"             , TRUE  , 0.15        , TRUE      ,
  "average_surface_velocity" , TRUE  , 0.3         , FALSE
)

# apply `f` to the usable values from a site's other visits, for each value
other_visits <- function(x, ok, f) {
  map_dbl(seq_along(x), \(i) f(x[-i][ok[-i]]))
}

site_values <- baseline_validated |>
  select(fsn, station_id, month, all_of(site_rules$measure)) |>
  pivot_longer(all_of(site_rules$measure), names_to = "measure") |>
  inner_join(site_rules, by = "measure") |>
  filter(!is.na(value), !log | value > 0) |>
  left_join(
    validation_measured |> select(fsn, measure, status),
    by = c("fsn", "measure")
  ) |>
  mutate(
    x = replace(value, log, log(value[log])),
    # values that already failed a check don't count towards what's usual
    ok = is.na(status) | status == "converted"
  ) |>
  mutate(month_x = median(x[ok]), .by = c(measure, month)) |>
  mutate(visits = sum(ok), .by = c(measure, station_id)) |>
  filter(visits >= MIN_SITE_VISITS) |>
  mutate(
    dev = x - month_x, # seasonally adjusted
    usual_x = month_x + median(dev[ok]),
    spread = pmax(mad(dev[ok]), min_spread),
    sd = pmax(other_visits(dev, ok, sd), min_spread),
    min_x = month_x + other_visits(dev, ok, min),
    max_x = month_x + other_visits(dev, ok, max),
    # as recorded, for the messages
    others_min = other_visits(value, ok, min),
    others_max = other_visits(value, ok, max),
    .by = c(measure, station_id)
  ) |>
  mutate(
    usual = if_else(log, exp(usual_x), usual_x),
    margin = pmax(MAX_SPREADS * spread, MAX_SD * sd),
    low = pmin(usual_x - margin, min_x - min_spread),
    high = pmax(usual_x + margin, max_x + min_spread),
    too_high = x > high,
    too_low = x < low & flag_low,
    across(c(low, high), \(u) if_else(log, exp(u), u))
  )

# reference table of what's usual at each site in each month, and the limits
site_values |>
  filter(ok) |>
  # limits differ slightly by visit because each leaves out its own value
  summarize(
    low = min(low),
    high = max(high),
    .by = c(station_id, measure, month, visits, usual)
  ) |>
  mutate(across(c(usual, low, high), \(x) signif(x, 3))) |>
  arrange(station_id, measure, month) |>
  write_csv("QC/site usual values.csv")

# SWIMS labels the depth fields "10ths Feet", which some people read as a count of
# tenths
DEPTH_HINT <- "SWIMS labels depths as \"10ths Feet\", but it means feet with a decimal. For example, one and a half feet is 1.5, not 15. If depths were measured in inches, please convert them."

issues_site <- site_values |>
  filter(is.na(status), too_high | too_low) |>
  left_join(measure_labels, by = "measure") |>
  mutate(
    entered = str_squish(paste(fmt_num(value), units)),
    usual = fmt_num(signif(usual, 2)),
    direction = if_else(too_high, "higher", "lower"),
    # a value can be unusual for the month but still within the yearly range
    others = if_else(
      value < others_min | value > others_max,
      str_glue(
        ", other visits {fmt_num(signif(others_min, 2))} to {fmt_num(signif(others_max, 2))}"
      ),
      ""
    ),
    status = "flagged",
    problem = paste0(
      str_glue(
        "{entered} is much {direction} than usual for this site (about {str_squish(paste(usual, units))} in {month.name[month]}{others}). Please double-check it."
      ),
      if_else(
        measure == "average_stream_depth" & too_high,
        paste0(" ", DEPTH_HINT),
        ""
      )
    ),
    col = measure,
    msg = as.character(str_glue(
      "{measure} value {fmt_num(value)} much {direction} than usual for this site (about {usual} in {month.name[month]}{others})"
    ))
  ) |>
  select(fsn, measure, status, problem, entered, new_value = value, col, msg)

# DO % saturation doesn't match DO mg/L and water temp: one issue per fieldwork.
# When % saturation was entered, only a mismatch counts: an unusual value is
# already reported by the d_o_saturation range check.
#
# The mismatch shows up in calc_do_sat_diff, but the mistake is in one of the
# values behind it, so the note also goes on the one that's most likely wrong:
#   - saturation of 20% or less: a misplaced decimal (8.6 for 86%), or the mg/L
#     value entered again
#   - otherwise DO or water temp, if it already has a note (nothing to add)
#   - otherwise DO, if it's over 20 mg/L or works out to over 250%
#   - otherwise saturation, since it's worked out from the other two
do_already_noted <- bind_rows(
  baseline_validation |> filter(!is.na(status), status != "converted"),
  issues_site
) |>
  filter(measure %in% c("d_o", "water_temp")) |>
  distinct(fsn)

issues_do <- baseline_validation |>
  filter(!is.na(status), measure %in% c("calc_do_sat", "calc_do_sat_diff")) |>
  distinct(fsn, measure) |>
  left_join(
    baseline_validated |>
      select(fsn, d_o, d_o_saturation, water_temp, calc_do_sat),
    by = "fsn"
  ) |>
  filter(measure == "calc_do_sat_diff" | is.na(d_o_saturation)) |>
  distinct(fsn, .keep_all = TRUE) |>
  mutate(
    measure = "do_consistency",
    status = "flagged",
    low_sat = coalesce(d_o_saturation <= 20 & calc_do_sat > 20, FALSE),
    col = case_when(
      low_sat ~ "d_o_saturation",
      fsn %in% do_already_noted$fsn ~ NA,
      is.na(d_o_saturation) | d_o > 20 | calc_do_sat > 250 ~ "d_o",
      .default = "d_o_saturation"
    ),
    msg = as.character(case_when(
      col == "d_o" ~
        str_glue(
          "d_o value {fmt_num(d_o)} works out to {fmt_num(calc_do_sat)}% saturation, suspect"
        ),
      col == "d_o_saturation" ~
        str_glue(
          "d_o_saturation value {fmt_num(d_o_saturation)} doesn't match the {fmt_num(calc_do_sat)}% calculated from d_o and water_temp"
        )
    )),
    problem = case_when(
      is.na(d_o_saturation) ~
        str_glue(
          "DO of {fmt_num(d_o)} mg/L at {fmt_num(water_temp)} °C works out to {fmt_num(calc_do_sat)}% saturation, which is unusual. Please double-check DO and water temperature."
        ),
      low_sat ~
        str_glue(
          "DO saturation of {fmt_num(d_o_saturation)}% is very low, but DO of {fmt_num(d_o)} mg/L at {fmt_num(water_temp)} °C works out to about {fmt_num(calc_do_sat)}%. Please check for a misplaced decimal, or the mg/L value entered as the saturation."
        ),
      .default = str_glue(
        "DO of {fmt_num(d_o)} mg/L at {fmt_num(water_temp)} °C works out to about {fmt_num(calc_do_sat)}% saturation, but {fmt_num(d_o_saturation)}% was entered. Please double-check DO (mg/L), DO saturation (%) and water temperature."
      )
    ),
    entered = str_glue(
      "{fmt_num(d_o)} mg/L, {coalesce(fmt_num(d_o_saturation), '-')}%, {fmt_num(water_temp)} °C"
    )
  ) |>
  select(fsn, measure, status, problem, entered, col, msg)

# DO in mg/L is fine without % saturation, but not the other way around. Text
# entered for mg/L is already its own issue
issues_do_missing <- baseline_validated |>
  filter(!is.na(d_o_saturation)) |>
  semi_join(
    baseline_data |> filter(is.na(d_o), !is.nan(d_o)),
    by = "fsn"
  ) |>
  mutate(
    measure = "do_missing",
    status = "incomplete",
    entered = paste0(fmt_num(d_o_saturation), "%"),
    problem = paste0(
      str_glue(
        "DO saturation of {entered} was entered without DO in mg/L. Please enter the mg/L reading."
      ),
      if_else(
        d_o_saturation <= 20,
        str_glue(
          " If {fmt_num(d_o_saturation)} is the mg/L reading, please move it to that field."
        ),
        ""
      )
    ),
    col = "d_o",
    msg = "d_o_saturation was entered without d_o"
  ) |>
  select(fsn, measure, status, problem, entered, col, msg)

# Streamflow checks that look at several fields together. `problem` is for the
# volunteer (see "Validation report"), `msg` is the dashboard's note on `col`
flow_input_measures <- c(
  "stream_width",
  "average_stream_depth",
  "length_assessed",
  "average_surface_velocity"
)

# The flow method doesn't fit what was entered: float method with a streamflow
# typed in (SWIMS calculates it from the float measurements), or meter method with
# float velocities. Width and depth alone are fine with a meter
issues_flow_method <- baseline_validated |>
  mutate(
    is_float = is_float_method(flow_method_used),
    is_meter = is_meter_method(flow_method_used),
    has_entered = !is.na(entered_streamflow),
    has_velocity = !is.na(average_surface_velocity),
    has_inputs = if_any(all_of(flow_input_measures), ~ !is.na(.x)),
    cfs = paste(fmt_num(entered_streamflow), "cfs")
  ) |>
  filter((is_float & has_entered) | (is_meter & has_velocity)) |>
  mutate(
    measure = "flow_method",
    status = "flagged",
    problem = case_when(
      is_float & !has_inputs ~
        str_glue(
          "The float method is selected, but a streamflow of {cfs} was entered directly and the float measurements are blank. If you used a flow meter, please change the method. If you used the float method, please enter the float measurements and clear the entered streamflow, since SWIMS calculates it for you."
        ),
      is_float & !is.na(corrected_streamflow) ~
        str_glue(
          "The float method is selected, but a streamflow of {cfs} was entered directly as well as float measurements, which work out to {fmt_num(corrected_streamflow)} cfs. If you used the float method, please clear the entered streamflow, since SWIMS calculates it for you. If you used a flow meter, please change the method."
        ),
      is_float ~
        str_glue(
          "The float method is selected, but a streamflow of {cfs} was entered directly and the float measurements are incomplete. If you used the float method, please fill in the missing measurements and clear the entered streamflow, since SWIMS calculates it for you. If you used a flow meter, please change the method."
        ),
      has_entered ~
        str_glue(
          "The meter method is selected and a streamflow of {cfs} was entered, but float measurements were entered too. If you used a flow meter, please clear the float measurements. If you used the float method, please change the method and clear the entered streamflow, since SWIMS calculates it for you."
        ),
      .default = "The meter method is selected, but float measurements were entered instead of a streamflow. If you used the float method, please change the method. If you used a flow meter, please enter the streamflow in cfs and clear the float measurements."
    ),
    entered = if_else(
      has_entered,
      paste0(flow_method_used, ", ", cfs),
      flow_method_used
    ),
    # where the dashboard shows the note, and what it says
    col = if_else(is_float, "entered_streamflow", "flow_method_used"),
    msg = case_when(
      is_float & !is.na(corrected_streamflow) ~
        "float method selected but a streamflow was entered manually, calculated streamflow used instead",
      is_float ~
        "float method selected but a streamflow was entered manually",
      .default = "meter method selected but float measurements were entered"
    )
  ) |>
  select(fsn, measure, status, problem, entered, col, msg)

# SWIMS's streamflow doesn't match the measurements it should come from. Seen only
# rarely before 2023. It's often 10 times what the depths work out to, as if
# depths in tenths of a foot were fixed later but the flow wasn't recalculated.
issues_flow_mismatch <- baseline_validated |>
  filter(streamflow == corrected_streamflow) |>
  mutate(
    ratio = corrected_streamflow / calc_streamflow
  ) |>
  # allow for rounding, which matters most for tiny flows
  filter(
    is.finite(ratio),
    !between(ratio, 0.8, 1.25),
    abs(corrected_streamflow - calc_streamflow) > 1
  ) |>
  mutate(
    measure = "flow_mismatch",
    status = "flagged",
    entered = paste(fmt_num(corrected_streamflow), "cfs"),
    expected = fmt_num(signif(calc_streamflow, 2)),
    problem = as.character(str_glue(
      "SWIMS shows a streamflow of {entered}, but the width, depths, length and float times entered work out to about {expected} cfs. SWIMS may not have recalculated it after a measurement was changed. Please check that the measurements are right."
    )),
    col = "corrected_streamflow",
    msg = as.character(str_glue(
      "corrected_streamflow value {fmt_num(corrected_streamflow)} doesn't match the measurements entered, which work out to about {expected}"
    ))
  ) |>
  select(fsn, measure, status, problem, entered, col, msg)

# Flow wasn't calculated: one issue per fieldwork, and only when the volunteer
# entered at least some flow inputs (otherwise flow just wasn't done) and didn't
# enter a streamflow directly. Looks for the missing result itself, because SWIMS
# stored it as blank until about April 2023 and as "NaN"/"Infinity" (or still
# blank) since then
flow_calc_fsn <- baseline_validated |>
  filter(
    if_any(all_of(flow_input_measures), ~ !is.na(.x)),
    is.na(entered_streamflow)
  ) |>
  semi_join(
    baseline_data |>
      filter(
        is.na(corrected_streamflow), # NA or NaN
        # text typed in as the meter's streamflow is already its own issue
        !(is_meter_method(flow_method_used) & is.nan(entered_streamflow))
      ),
    by = "fsn"
  ) |>
  anti_join(issues_flow_method, by = "fsn") |>
  distinct(fsn)

# float times (and so the velocity correction factor) may be left blank when the
# stream is too shallow to float a tennis ball
NO_FLOAT_MAX_DEPTH_FT <- 4 / 12

issues_flow_calc <- baseline_validated |>
  filter(fsn %in% flow_calc_fsn$fsn) |>
  mutate(
    no_float = is.na(average_surface_velocity) | average_surface_velocity == 0,
    too_shallow = no_float &
      coalesce(
        average_stream_depth > 0 &
          average_stream_depth < NO_FLOAT_MAX_DEPTH_FT,
        FALSE
      ),
    reason = pmap_chr(
      list(
        velocity_correction_factor,
        stream_width,
        average_stream_depth,
        length_assessed,
        no_float,
        too_shallow
      ),
      \(vcf, w, d, l, no_float, too_shallow) {
        m <- c(
          "stream width"[is.na(w) || w == 0],
          "stream depths"[is.na(d) || d == 0],
          "length assessed"[is.na(l) || l == 0],
          "float times"[no_float && !too_shallow]
        )
        zero_part <- if (length(m) > 0) {
          paste0(
            if (length(m) == 1) {
              m
            } else {
              paste(paste(m[-length(m)], collapse = ", "), "and", last(m))
            },
            if (length(m) > 1 || str_detect(m, "s$")) " are" else " is",
            " missing or zero"
          )
        }
        # VCF is a SWIMS drop-down (blank, 0.8 or 0.9), so it can only be unset
        vcf_part <- if (is.na(vcf) && !too_shallow) {
          "no velocity correction factor was selected (0.8 for a rocky bottom or 0.9 for a muddy/sandy bottom)"
        }
        parts <- c(zero_part, vcf_part)
        if (length(parts) == 0) {
          NA_character_
        } else {
          paste(parts, collapse = " and ")
        }
      }
    ),
    measure = "flow_calculation",
    status = "incomplete",
    is_meter = is_meter_method(flow_method_used),
    problem = case_when(
      is_meter ~
        "The meter method is selected, but no streamflow was entered. Please enter the streamflow from your flow meter in cfs.",
      is.na(reason) ~
        "SWIMS couldn't calculate streamflow from the measurements entered. Please check the flow measurements.",
      .default = paste0(
        "SWIMS couldn't calculate streamflow because ",
        reason,
        ". Please fill in the missing values.",
        if_else(
          str_detect(reason, "float times"),
          " Float times can be left blank only if the stream was too shallow to float a tennis ball (average depth under 4 inches).",
          ""
        )
      )
    ),
    col = "streamflow",
    msg = case_when(
      is_meter ~ "meter method selected but no streamflow was entered",
      is.na(reason) ~ "streamflow couldn't be calculated",
      .default = paste(
        "streamflow couldn't be calculated because",
        str_remove(reason, " \\(0\\.8.*\\)$")
      )
    )
  ) |>
  # shallow and nothing else missing: velocity just couldn't be measured
  filter(is_meter | !(too_shallow & is.na(reason))) |>
  select(fsn, measure, status, problem, col, msg)

# every note shown on the dashboard, one row per fsn x column x check
validation_notes <- bind_rows(
  baseline_validation,
  bind_rows(
    issues_site,
    issues_do |> filter(!is.na(col)),
    issues_do_missing,
    issues_flow_method,
    issues_flow_mismatch,
    issues_flow_calc
  ) |>
    select(fsn, measure = col, status, msg)
) |>
  select(fsn, measure, status, msg)

# calc_do_* values are only flagged, never changed, so just add the messages
baseline_clean <- baseline_validated |>
  left_join(
    validation_notes |>
      summarize(
        data_validation = paste(na.omit(msg), collapse = "; "),
        .by = fsn
      ) |>
      mutate(across(data_validation, ~ if_else(.x == "", "OK", .x))),
    by = "fsn"
  )

# data check
if (FALSE) {
  baseline_validation |> count(measure, status)
  baseline_validation |> filter(status == "removed")
  baseline_validation |> filter(status == "flagged")

  baseline_clean |>
    filter(str_detect(data_validation, "specific_cond")) |>
    pull(data_validation)

  baseline_clean |>
    filter(specific_cond == 0)

  # check for problems with baseline stations
  baseline_clean |>
    distinct(station_id, latitude, longitude, wbic) |>
    validate_stns()

  # how often are people using 100cm transparency tubes
  baseline_clean |>
    filter(year >= 2023) |>
    count(transparency_tube_length)
}


## Data checks ----

# any missing lat/lng?
baseline_stns_invalid <- baseline_clean |>
  distinct(station_id, .keep_all = TRUE) |>
  filter(is.na(latitude) | is.na(longitude))
if (nrow(baseline_stns_invalid) > 0) {
  cat("Baseline stations without lat/lng:\n")
  warning("Some baseline stations are missing coordinates!")
  print(baseline_stns_invalid)
}


# find stations where all FSNs in a year have no baseline data and drop them
has_key_baseline_data <- baseline_clean |>
  select(station_id, year, fsn, all_of(key_measures)) |>
  pivot_longer(all_of(key_measures)) |>
  summarize(
    has_baseline = sum(!is.na(value)) > 0,
    .by = c(station_id, year, fsn)
  ) |>
  mutate(valid_year = any(has_baseline), .by = c(station_id, year)) |>
  filter(valid_year)

valid_fsn <- has_key_baseline_data$fsn

invalid_baseline_data <- baseline_data |>
  filter(!(fsn %in% valid_fsn))

# message says how many baseline fieldworks will be dropped due to lack of data
message(
  nrow(baseline_data) - length(valid_fsn),
  " fieldwork events will be dropped due to having no baseline data"
)


## Export baseline data ----

baseline_final <- baseline_clean |>
  select(-specific_cond_units) |> # all µS/cm now
  select(-start_hour) |> # exported as time
  # calculated DO saturation next to the entered value, so it shows in the app.
  # calc_do_sat_conc (100% saturation mg/L at that temp) is just a step on the way
  select(-calc_do_sat_conc) |>
  select(-entered_depth_mean, -entered_float_mean) |> # only for validation
  relocate(calc_do_sat, calc_do_sat_diff, .after = d_o_saturation) |>
  relocate(calc_streamflow, .after = entered_streamflow) |>
  arrange(station_id, date) |>
  filter(fsn %in% valid_fsn) |>
  drop_na(latitude, longitude)

baseline_final |>
  write_csv(data_dir("baseline_data.csv"), na = "")

# one row per validation note, with the column it's about, so the app can mark
# those cells. Same messages as data_validation
validation_notes |>
  filter(!is.na(status), fsn %in% baseline_final$fsn) |>
  transmute(
    fsn,
    col = if_else(measure == "start_hour", "time", measure),
    status,
    msg
  ) |>
  write_csv(data_dir("baseline_flags.csv"), na = "")

macro_species_counts |>
  write_csv(data_dir("macro_species_counts.csv"), na = "")

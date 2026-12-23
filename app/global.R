##  GLOBAL  ##

library(tictoc)

tic("Total startup time")

# Load packages ----------------------------------------------------------------

tic("Loading packages")

suppressPackageStartupMessages({
  # core
  library(rlang) # walrus operator
  library(markdown) # includeMarkdown
  library(tidyverse) # core
  library(lubridate) # date functions
  library(janitor) # name cleaning
  library(glue) # string interpolation

  # shiny
  library(shiny)
  library(bslib) # accordion panels
  library(shinyjs) # javascript
  library(shinyWidgets) # radioGroupButtons
  library(htmltools) # tagList

  # interactive
  library(DT) # data tables
  library(leaflet) # map
  library(leaflet.extras) # map JS buttons
  library(leaflet.providers) # updated provider list
  library(plotly) # plots

  # reports
  library(knitr)
})

# emits sf dependency versions to the log
library(sf) # "Linking to GEOS, GDAL, PROJ"

# leaflet warns about an "inconsistent datum" every time a layer is drawn on the
# server, because the older PROJ/GDAL there describes WGS84 differently. The
# coordinates are fine, so replace leaflet's check with one that only warns if
# a layer isn't in longitude/latitude
assignInNamespace(
  "check_crs",
  function(x) {
    if (isFALSE(st_is_longlat(x))) {
      warning("sf layer is not long-lat data", call. = FALSE)
    }
  },
  ns = "leaflet"
)

toc() # package startup time


# Development ------------------------------------------------------------------

if (FALSE) {
  # load/reset data
  source("setup.R")

  # RENV
  renv::activate()
  renv::init()
  renv::status()
  renv::restore()
  renv::update()
  renv::snapshot()
  renv::clean()

  # pinned versions as of 2026-12-22
  renv::install("shiny@1.4.0") # 1.16.0 fails to install on server, watcher is a hard dependency, which needs libfswatch
  renv::install("textshaping@1.0.5") # 1.1.0 fails to install on server
  renv::install("ragg@1.5.2") # 1.6.0 fails to install on server

  # enable development mode
  shiny::devmode(TRUE)

  # turn warnings into errors
  options(warn = 2)
}


# RData ------------------------------------------------------------------------

tic("Loading .RData")

load(".RData") # created in setup.R
set.seed(NULL) # discard the random seed restored from .RData

# large and only used in PDF reports, so it isn't read until first used. Needs
# the full path because reports are rendered from a temp folder
flowlines_path <- normalizePath("flowlines.rds") # created in setup.R
delayedAssign("flowlines", readRDS(flowlines_path))

toc()


# Definitions ------------------------------------------------------------------

## stn_colors ----
stn_colors <- list(
  baseline = "green",
  nutrient = "orange",
  thermistor = "purple",
  current = "deepskyblue"
)

## tab_names ----
tab_names <- list(
  baseline = "Baseline data",
  nutrient = "Nutrient data",
  thermistor = "Thermistor data",
  watershed = "Watershed & landscape context",
  reports = "Downloadable reports",
  more = "Learn more"
)

stn_type_choices <- list(
  "Baseline (stream monitoring)" = "baseline",
  "Nutrient (total phosphorus)" = "nutrient",
  "Thermistor (temperature loggers)" = "thermistor"
)

stn_data_years <- rev(as.character(sort(unique(all_stn_years$year))))

stn_year_choices <- append(
  setNames(stn_data_years[1:4], stn_data_years[1:4]),
  setNames(
    stn_data_years[5],
    paste0(last(stn_data_years), "-", stn_data_years[5])
  )
)

map_color_choices <- list(
  "Station type" = "type",
  "Years of data" = "n_years",
  "Fieldwork events" = "n_fieldwork",
  "Measured value:" = "measure"
)

map_measure_choices <- data_opts |>
  filter(map_color_menu == TRUE) |>
  select(name, col) |>
  deframe()


# Functions --------------------------------------------------------------------

## Utility ----

# message and print an object to the console for testing
echo <- function(x) {
  message(deparse(substitute(x)))
  print(x)
}

# swaps names and values in a list or vector
invert <- function(x) {
  y <- as(names(x), class(x))
  names(y) <- x
  y
}

# return the first truthy argument
first_truthy <- function(...) {
  for (arg in list(...)) {
    if (shiny::isTruthy(arg) & length(arg) > 0) {
      return(arg)
    }
  }
  NULL
}

c_to_f <- function(c, d = 1) {
  round(c * 1.8 + 32, d)
}

f_to_c <- function(f, d = 1) {
  round((f - 32) * 5.0 / 9.0, d)
}

clamp <- function(x, lower = x, upper = x, na.rm = FALSE) {
  pmax(lower, pmin(upper, x, na.rm = na.rm), na.rm = na.rm)
}

new_date <- function(y, m, d) {
  as.Date(paste(y, m, d, sep = "-"))
}

rnd_stn <- function(df) {
  stns <- unique(df$station_id)
  df |>
    filter(station_id == stns[sample(seq_along(stns), 1)])
}


## write_download_csv() ----
# CSV for the download buttons. write_excel_csv() adds a byte order mark so
# Excel reads it as UTF-8 (°C, µS/cm), and writes date-times without a time
# zone, so convert them to Wisconsin time first
write_download_csv <- function(df, file) {
  df |>
    mutate(across(where(is.POSIXct), \(x) with_tz(x, "America/Chicago"))) |>
    write_excel_csv(file, na = "")
}


## SWIMS link builders ----

swims_fw_link <- function(seq_no, link_text = seq_no) {
  str_glue(
    "<a title='View on SWIMS' href='https://apps.dnr.wi.gov/swims/Fieldwork/FieldworkDetails?id={seq_no}' target='_blank'>{link_text}</a>"
  )
}

swims_stn_link <- function(seq_no, link_text = seq_no) {
  str_glue(
    "<a title='View on SWIMS' href='https://apps.dnr.wi.gov/swims/Stations/StationDetails?id={seq_no}' target='_blank'>{link_text}</a>"
  )
}

# swims_stn_link(1234)

## UI ----

# adds "All" to end of years list
year_choices <- function(years) {
  if (length(years) > 1) {
    c(years, "All")
  } else {
    years
  }
}


# Shows a color swatch followed by the (bold, normal-colored) text label. The
# text itself is not colored: many of the plot/map colors (orange, lightsteelblue,
# deepskyblue, etc.) fail WCAG 1.4.3 text contrast on a white background, and
# the color name in the text means meaning is not conveyed by color alone (1.4.1).
colorize <- function(text, color = tolower(text)) {
  HTML(paste0(
    "<span class='color-key'><span class='color-swatch' aria-hidden='true' style='background-color:",
    color,
    "'></span><strong>",
    text,
    "</strong></span>"
  ))
}

set_page_url <- function(id) {
  if (!is.null(id)) {
    url <- sprintf(
      "window.location.origin + window.location.pathname + '?stn=%s'",
      id
    )
    runjs(sprintf("window.history.replaceState(null, null, %s)", url))
  } else {
    runjs(
      "window.history.replaceState(null, null, window.location.origin + window.location.pathname)"
    )
  }
}

set_page_title <- function(label) {
  if (!is.null(label)) {
    title <- sprintf("Station %s - WAV Dashboard", str_trunc(label, 40))
    # JSON-encode so names containing quotes/apostrophes don't break the JS
    shinyjs::runjs(sprintf(
      "document.title = %s",
      jsonlite::toJSON(title, auto_unbox = TRUE)
    ))
  } else {
    shinyjs::runjs("document.title = 'WAV Data Dashboard'")
  }
}

# A real <button> (not <a onclick> with no href) so it is keyboard focusable
# and announced as a button (WCAG 2.1.1, 4.1.2)
build_plot_download_btn <- function(id, filename, text = "Download plot") {
  tags$button(
    type = "button",
    class = "btn btn-default btn-sm",
    title = paste0("Save a copy of this plot as '", filename, "'"),
    onclick = sprintf(
      "html2canvas(document.querySelector(%s), {scale: 3}).then(canvas => {saveAs(canvas.toDataURL(), %s)})",
      jsonlite::toJSON(id, auto_unbox = TRUE),
      jsonlite::toJSON(filename, auto_unbox = TRUE)
    ),
    icon("save", `aria-hidden` = "true"),
    " ",
    text,
    span(class = "visually-hidden", "as a PNG image")
  )
}

build_notice_ui <- function(content, type = c("ok", "error")) {
  type <- match.arg(type)
  class <- paste0("notice notice-", type)
  renderUI({
    div(
      class = class,
      role = if (type == "error") "alert" else "status",
      tags$button(
        type = "button",
        class = "notice-close",
        `aria-label` = "Dismiss notice",
        HTML("&#x2715;"),
        onclick = "document.querySelector('#notice').remove()"
      ),
      div(class = "notice-text", content)
    )
  })
}

# External link that opens in a new tab. A visually-hidden "(opens in new tab)"
# is appended client-side to all target=_blank links by www/scripts.js.
build_link <- function(text, href, title = NULL, ...) {
  a(
    text,
    href = href,
    title = title,
    .noWS = "outside",
    target = "_blank",
    rel = "noopener",
    ...
  )
}

# A visible "Select" button for a station row in a DT table. Uses <button> so
# it is keyboard operable, with a unique accessible name per row.
build_stn_select_btn <- function(id, name = NULL) {
  label <- if (is.null(name)) {
    paste("Select station", id)
  } else {
    paste0(
      "Select station ",
      id,
      ": ",
      htmltools::htmlEscape(name, attribute = TRUE)
    )
  }
  sprintf(
    "<button type='button' class='btn btn-default btn-sm' data-stn='%s' aria-label='%s' onclick=\"Shiny.setInputValue('recent_stn', this.dataset.stn, {priority: 'event'}); Shiny.setInputValue('station', this.dataset.stn);\">Select</button>",
    id,
    label
  )
}

# Adds role="img" and an accessible name/description to an htmlwidget (plotly)
# container. Plotly SVG output is not exposed to screen readers in a useful way,
# so we describe the chart and point to the equivalent data table (WCAG 1.1.1).
plotly_a11y <- function(plt, label) {
  htmlwidgets::onRender(
    plt,
    "function(el, x, label) { el.setAttribute('role', 'img'); el.setAttribute('aria-label', label); }",
    data = label
  )
}


## Plot helpers ----

# get the min and max of a vector for plotly axis ranges
# min_max <- function(v) {
#   possibly(
#     return(c(floor(min(v, na.rm = TRUE)), ceiling(max(v, na.rm = TRUE)))),
#     return(c(NA, NA))
#   )
# }

# reported DO saturation more than this many points from the saturation
# calculated from DO and water temp is a mismatch (same as the calc_do_sat_diff
# rule in data prep/steps/3_validation.R)
DO_SAT_MAX_DIFF <- 20

# get the color for the dissolved oxygen bars on plots
do_color <- function(do) {
  i <- min(max(round(do), 1), 11)
  RColorBrewer::brewer.pal(11, "RdBu")[i]
}


# Baseline data ----------------------------------------------------------------

get_baseline_param_choices <- function(df) {
  opts <- data_opts

  df |>
    pivot_longer(any_of(opts$col), names_to = "col") |>
    summarize(n = sum(!is.na(value)), .by = col) |>
    filter(n > 0) |>
    left_join(opts, join_by(col)) |>
    select(name, col) |>
    deframe()
}

# identify min and max values and returns the dates for each
stn_summary_min_max <- function(df, var) {
  v <- df[[var]]
  if (length(v) == 0) {
    return(tibble())
  }
  tibble(
    observations = length(na.omit(v)),
    min = df[which.min(v), ][[var]],
    mean = round(mean(df[[var]], na.rm = TRUE), 1),
    max = df[which.max(v), ][[var]],
    date_of_min = df[which.min(v), ]$date,
    date_of_max = df[which.max(v), ]$date
  )
}

if (FALSE) {
  baseline_data |>
    slice_sample(n = 1, by = station_id) |>
    stn_summary_min_max("water_temp")
}

# creates the summary table for the baseline tab
build_baseline_summary <- function(df) {
  date_fmt <- ifelse(length(unique(df$year)) > 1, "%b %e, %Y", "%b %e")
  data_opts |>
    filter(source == "baseline") |>
    select(col, name, units) |>
    rowwise() |>
    reframe(pick(everything()), stn_summary_min_max(df, col)) |>
    mutate(across(
      c(min, mean, max),
      ~ if_else(is.na(units), as.character(.x), paste(.x, units))
    )) |>
    mutate(across(c(date_of_min, date_of_max), ~ format(.x, date_fmt))) |>
    select(-c(col, units)) |>
    clean_names("title")
}

if (FALSE) {
  baseline_data |>
    slice_sample(n = 1, by = station_id) |>
    build_baseline_summary()
}


#' Plain HTML table in a scrolling box, for reference tables that don't need
#' DataTables' sorting or searching
#' @param df one column per table column, named with the header text. Cells are
#'   inserted as HTML, so escape plain text with `htmlEscape()` first
#' @param label name of the table for screen readers
#' @param group optional name of a column to show as heading rows instead of as
#'   a column. Rows should already be sorted by it
#' @param align named vector of column alignments ("left", "center" or "right"),
#'   eg `c(ID = "right")`. Columns not listed are left-aligned. Entries that
#'   don't fit the table are ignored with a warning, so they can't stop the app
#' @param class extra CSS class for the table
html_table <- function(
  df,
  label,
  group = NULL,
  align = NULL,
  class = NULL
) {
  if (!is.null(group) && !group %in% names(df)) {
    warning("html_table: no column '", group, "' to group by", call. = FALSE)
    group <- NULL
  }

  cells <- df |>
    select(-any_of(group)) |>
    mutate(across(everything(), \(x) coalesce(as.character(x), "")))

  # Bootstrap class for each column
  align_classes <- c(
    left = "text-start",
    center = "text-center",
    right = "text-end"
  )
  align <- unlist(align) %||% character()
  ok <- names2(align) %in% names(cells) & align %in% names(align_classes)
  if (any(!ok)) {
    warning(
      "html_table: ignoring invalid alignment: ",
      paste0(names2(align)[!ok], " = '", align[!ok], "'", collapse = ", "),
      call. = FALSE
    )
  }
  align <- align[ok]
  align <- as.character(align[match(names(cells), names(align))])
  col_class <- coalesce(align_classes[align], "text-start")

  rows <- cells |>
    map2(col_class, \(x, cls) sprintf("<td class='%s'>%s</td>", cls, x)) |>
    pmap_chr(paste0)
  rows <- sprintf("<tr>%s</tr>", rows)

  if (!is.null(group)) {
    g <- coalesce(as.character(df[[group]]), "")
    heading <- sprintf(
      "<tr><th colspan='%s' scope='colgroup'>%s</th></tr>",
      ncol(cells),
      g
    )
    rows <- paste0(if_else(g != lag(g, default = ""), heading, ""), rows)
  }

  # a scrolling region, so it has to take keyboard focus (to scroll with the
  # arrow keys) and needs a name
  div(
    style = "overflow: auto; max-height: 500px;",
    tabindex = "0",
    role = "region",
    `aria-label` = label,
    tags$table(
      class = "table table-sm html-tbl",
      class = class,
      tags$thead(tags$tr(map2(names(cells), col_class, \(x, cls) {
        tags$th(scope = "col", class = cls, x)
      }))),
      tags$tbody(HTML(rows))
    )
  )
}


# for baseline and nutrient data downloads
format_for_dt <- function(df, transpose = FALSE, hide_empty = FALSE) {
  df <- df |> arrange(date)

  if (hide_empty) {
    df <- select(df, where(~ !all(is.na(.x))))
  }

  df <- df |>
    mutate(across(any_of(c("latitude", "longitude")), ~ round(.x, 6))) |>
    mutate(across(any_of("datetime"), ~ format(.x, "%Y-%m-%d %I:%M %p"))) |>
    clean_names(
      case = "title",
      abbreviations = c("ID", "DNR", "WBIC", "HUC", "DO", "pH", "TP"),
      replace = c("d_o" = "DO", "tp" = "Total Phosphorus")
    )

  if (transpose) {
    df <- df |>
      mutate(date_n = n(), .by = Date) |>
      mutate(
        label = format(Date, "%b %d, %Y"),
        label = if_else(
          date_n > 1,
          paste0(label, " (", row_number(), ")"),
          label
        ),
        .by = Date
      ) |>
      select(-date_n) |>
      mutate(across(everything(), as.character)) |>
      pivot_longer(cols = -label, names_to = "Parameter") |>
      pivot_wider(names_from = label)
  }

  df
}

if (FALSE) {
  baseline_data |> rnd_stn() |> format_for_dt()
  baseline_data |> rnd_stn() |> format_for_dt(FALSE)
  baseline_data |>
    filter(station_id == 10040926) |>
    format_for_dt() |>
    print(n = 50)
}

# data structure for plotly background annotation rectangles
PlotAnnotOpts <- function(
  values = numeric(),
  labels = character(),
  colors = character()
) {
  stopifnot(is.numeric(values), length(values) > 0)
  stopifnot(is.character(labels), length(labels) == length(values))
  stopifnot(is.character(labels), length(colors) == length(values) + 1)

  lst(values, labels, colors)
}

## baseline_plot_annot ----
baseline_plot_annot <- lst(
  water_temp = PlotAnnotOpts(
    values = c(20.7, 22.5, 24.6),
    labels = c(
      "Cold/cool-cold transition (20.7°C)",
      "Cool-cold/cool-warm transition (22.5°C)",
      "Cool-warm/warm transition (24.6°C)"
    ),
    colors = c("blue", "cornflowerblue", "lightsteelblue", "darkorange")
  ),
  air_temp = PlotAnnotOpts(
    values = c(0, 10, 20, 30),
    labels = c(
      "Freezing weather",
      "Cold weather",
      "Moderate weather",
      "Warm weather"
    ),
    colors = c(
      "blue",
      "steelblue",
      "cornflowerblue",
      "lightsteelblue",
      "darkorange"
    )
  ),
  d_o = PlotAnnotOpts(
    values = c(1, 3, 5, 6, 7),
    labels = c(
      "Aquatic life minimum\n(1 mg/L) ",
      "Limited forage fish\n(>3 mg/L) ",
      "Warmwater fish\n(>5 mg/L) ",
      "Coldwater fish\n(>6 mg/L) ",
      "Coldwater spawning\n(>7 mg/L) "
    ),
    colors = c(
      "red",
      "orange",
      "gold",
      "lightblue",
      "steelblue",
      "cornflowerblue"
    )
  ),
  transparency = PlotAnnotOpts(
    values = c(55, 90, 120),
    labels = c(
      "Low transparency",
      "Moderate transparency",
      "High transparency"
    ),
    colors = c("khaki", "lightgreen", "lightblue", "lightblue")
  ),
  ph = PlotAnnotOpts(
    values = c(6, 7.5, 9),
    labels = c(
      "Minimum water quality\nstandard (pH 6.0) ",
      "Optimal for fish\n(pH 7.5) ",
      "Maximum water quality\nstandard (pH 9.0) "
    ),
    colors = c("orange", "lightgreen", "lightgreen", "purple")
  ),
  specific_cond = PlotAnnotOpts(
    values = c(150, 800, 1500, Inf),
    labels = c(
      "Low conductivity (<150 µs/cm)",
      "Normal conductivity (150-800 µs/cm)",
      "High conductivity (800-1500 µs/cm)",
      "Very high conductivity (>1500 µs/cm)"
    ),
    colors = c("steelblue", "lightblue", "pink", "orchid", "purple")
  ),
  streamflow = PlotAnnotOpts(
    values = c(.03, 3, 150),
    labels = c(
      "Headwater stream (0.03-3 cfs)\nEphemeral stream (< 0.03 cfs)",
      "Mainstem stream (3-150 cfs)\nHeadwater stream (0.03-3 cfs)",
      "Large river (> 150 cfs)\nMainstem stream (3-150 cfs)"
    ),
    colors = c("#915119", "#e3c283", "#73cdc1", "#09968e")
  ),
  biotic_index_score = PlotAnnotOpts(
    values = c(2, 2.5, 3.5),
    labels = c(
      "Poor (1-2) ",
      "Fair (2-2.5)",
      "Good (2.5-3.5) "
    ),
    colors = c("red", "orange", "green", "green")
  ),
)


# baseline_data |>
#   slice_sample(n = 1, by = station_id) |>
#   get_baseline_param_choices()

# Nutrient tab -----------------------------------------------------------------

#' @param vals vector of phosphorus readings
get_phos_estimate <- function(vals) {
  suppressWarnings({
    vals <- na.omit(vals)
    n <- length(vals)
    log_vals <- log(vals + .001)
    log_mean <- mean(log_vals)
    se <- sd(log_vals) / sqrt(n)
    # two-sided 80% confidence interval -> 90th percentile of t (10% in each
    # tail). Was qt(0.80), which produced a 60% interval.
    tval <- qt(p = 0.90, df = n - 1)
  })
  params <- list(
    mean = log_mean,
    median = median(log_vals),
    lower = log_mean - tval * se,
    upper = log_mean + tval * se
  ) |>
    lapply(exp) |>
    lapply(signif, 3)
  params$n <- n
  params$limit <- phoslimit
  params
}

#' @param vals
#'   `n` number of observations
#'   `median` median value
#'   `lower` lower confidence limit
#'   `upper` upper confidence limit
#' @param limit state phosphorus exceedance limit
get_phos_exceedance_text <- function(vals, limit = phoslimit) {
  median <- vals$median
  lower <- vals$lower
  upper <- vals$upper

  msg <- "Insufficient data to determine phosphorus exceedance language based on the data shown above."
  if (anyNA(c(median, lower, upper))) {
    return(msg)
  }

  msg <- case_when(
    lower >=
      limit ~ "Total phosphorus levels clearly exceed the DNR's criteria (median and entire confidence interval above phosphorus standard) and the stream is likely impaired.",
    (lower <= limit) &
      (median >=
        limit) ~ "Total phosphorus levels may exceed the DNR's criteria (median greater than the standard, but lower confidence interval below the standard).",
    (upper >= limit) &
      (median <=
        limit) ~ "Total phosphorus levels may meet the DNR's criteria (median below phosphorus standard, but upper confidence interval above standard).",
    upper <=
      limit ~ "Total phosphorus levels clearly meet the DNR's criteria (median and entire confidence interval below phosphorus standard).",
    .default = msg
  )

  if (vals$n < 6) {
    msg <- paste(
      msg,
      "However, less than the required 6 monthly measurements were taken at this station."
    )
  }

  # BUG FIX: previously the function ended on the `if` above, so it returned
  # NULL (no text at all) whenever 6 or more samples were collected
  msg
}


# Thermistor tab ----------------------------------------------------------

build_therm_daily <- function(df, units, stn) {
  temp_col <- ifelse(tolower(units) == "f", "temp_f", "temp_c")

  df |>
    group_by(date) |>
    summarise(
      hours = n(),
      min = min(!!sym(temp_col)),
      max = max(!!sym(temp_col)),
      mean = round(mean(!!sym(temp_col)), 2),
      units = units,
      latitude = latitude[1],
      longitude = longitude[1]
    ) |>
    mutate(
      station_id = stn$station_id,
      station_name = stn$station_name,
      .before = latitude
    )
}

build_therm_summary <- function(df, units) {
  temp_col <- ifelse(tolower(units) == "f", "temp_f", "temp_c")

  daily <- df |>
    mutate(temp = !!sym(temp_col)) |>
    drop_na(temp) |>
    arrange(date) |>
    summarize(temp = mean(temp), .by = c(date, month))

  monthly <- daily |>
    mutate(name = fct_inorder(format(date, "%B"))) |>
    summarize(
      days = n_distinct(date),
      min = round(min(temp), 1),
      mean = round(mean(temp), 1),
      max = round(max(temp), 1),
      .by = c(month, name)
    ) |>
    clean_names("title")

  total <- daily |>
    summarize(
      name = "Total",
      days = n_distinct(date),
      min = round(min(temp), 1),
      mean = round(mean(temp), 1),
      max = round(max(temp), 1)
    ) |>
    clean_names("title")

  bind_rows(monthly, total)
}


# Source files -----------------------------------------------------------------

for (file in list.files("src", pattern = "\\.[Rr]$", full.names = TRUE)) {
  source(file)
}

toc() # total startup time

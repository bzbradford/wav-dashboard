## PDF reports ##

# Station reports are rendered with Typst instead of LaTeX, so the server needs
# no TeX installation:
#   1. rmarkdown knits report/station_report.Rmd to markdown and pandoc
#      converts it to Typst with report/template.typ (all layout and styling)
#   2. the typst CLI compiles the .typ file to PDF, with the fonts in
#      report/fonts (Red Hat Text / Red Hat Display, the UW brand fonts)
#
# The typst binary is found by find_typst(): TYPST_PATH, `typst` on the PATH,
# or the copy bundled with Quarto (>= 1.4). Typst >= 0.14 writes tagged,
# accessible PDFs (PDF/UA-1); older versions still work but are untagged.

# Fonts ------------------------------------------------------------------------

report_font_dir <- normalizePath("report/fonts", mustWork = FALSE)
# registered under its own name so it can't clash with an installed copy
report_font <- "WAV Red Hat Text"

# make the body font available to ragg so chart text matches the report
local({
  f <- function(style) {
    file.path(report_font_dir, sprintf("RedHatText-%s.ttf", style))
  }
  if (report_font %in% systemfonts::registry_fonts()$family) {
    return()
  }
  if (file.exists(f("Regular"))) {
    systemfonts::register_font(
      name = report_font,
      plain = f("Regular"),
      bold = f("Bold"),
      italic = f("Italic"),
      bolditalic = f("BoldItalic")
    )
  } else {
    warning("Report fonts not found in ", report_font_dir)
    report_font <<- ""
  }
})


# Typst ------------------------------------------------------------------------

# TRUE once check_report_tools() has passed in this R process
report_tools_ok <- FALSE

# cached result of find_typst(), so the search runs once per R process
report_typst <- NULL

#' Locate a typst executable
#'
#' @return list(cmd, args, version) where `args` are prefixed to every call
#'   (`"typst"` when going through `quarto typst`), or NULL if none is found
find_typst <- function() {
  if (!is.null(report_typst)) {
    return(report_typst)
  }

  candidates <- list()
  add <- function(cmd, args = character()) {
    if (length(cmd) == 1 && !is.na(cmd) && nzchar(cmd) && file.exists(cmd)) {
      candidates[[length(candidates) + 1]] <<- list(cmd = cmd, args = args)
    }
  }
  add(Sys.getenv("TYPST_PATH"))
  add(unname(Sys.which("typst")))

  # Quarto bundles typst in bin/tools/<arch>/typst. Posit Connect installs
  # Quarto under /opt/quarto/<version>, which usually isn't on a Shiny app's
  # PATH.
  quartos <- c(
    Sys.getenv("QUARTO_PATH"),
    unname(Sys.which("quarto")),
    rev(sort(Sys.glob("/opt/quarto/*/bin/quarto")))
  )
  for (q in quartos[nzchar(quartos) & file.exists(quartos)]) {
    bundled <- Sys.glob(file.path(
      dirname(q),
      "tools",
      c("*/typst", "*/typst.exe", "typst", "typst.exe")
    ))
    for (b in bundled) {
      add(b)
    }
    add(q, "typst")
  }

  for (cand in candidates) {
    out <- tryCatch(
      suppressWarnings(system2(
        cand$cmd,
        c(cand$args, "--version"),
        stdout = TRUE,
        stderr = TRUE
      )),
      error = function(e) character()
    )
    ver <- regmatches(out, regexpr("[0-9]+\\.[0-9]+\\.[0-9]+", out))
    if (length(ver) && grepl("typst", out[1], ignore.case = TRUE)) {
      cand$version <- numeric_version(ver[1])
      report_typst <<- cand
      return(cand)
    }
  }
  NULL
}

#' Log the pandoc and typst used for PDF reports, and warn if either can't
#' render them. Also sets the pandoc that rmarkdown uses, so it has to run once
#' per R process: render_station_report() calls it before the first report, and
#' again for later ones only if something was missing.
#'
#' @return TRUE if reports can be rendered, invisibly
check_report_tools <- function() {
  ok <- TRUE

  # rmarkdown uses pandoc to convert the knitted markdown to Typst; pandoc's
  # Typst writer was added in 3.1.2. Posit Connect sets RSTUDIO_PANDOC to its
  # own older pandoc, so also look in Quarto's bundled tools (whatever version
  # is installed under /opt/quarto). find_pandoc() picks the newest of these
  # and caches it, so later render() calls use the same one.
  pandoc <- rmarkdown::find_pandoc(
    cache = FALSE,
    dir = c(
      Sys.getenv("RSTUDIO_PANDOC"),
      dirname(Sys.which("pandoc")),
      "~/opt/pandoc",
      dirname(Sys.glob(c(
        "/opt/quarto/*/bin/tools/*/pandoc",
        "/opt/quarto/*/bin/tools/pandoc"
      )))
    )
  )
  message(
    "Pandoc ",
    if (is.null(pandoc$dir)) "not found" else pandoc$version,
    ": ",
    pandoc$dir %||% "-",
    " (RSTUDIO_PANDOC = ",
    Sys.getenv("RSTUDIO_PANDOC", "unset"),
    ")"
  )
  if (!rmarkdown::pandoc_available("3.1.2")) {
    ok <- FALSE
    warning(
      "PDF reports need pandoc >= 3.1.2 (for its Typst writer), but found ",
      if (is.null(pandoc$dir)) "none" else pandoc$version,
      ". Set RSTUDIO_PANDOC to the directory of a newer pandoc ",
      "(Quarto includes one in bin/tools).",
      call. = FALSE
    )
  }

  typst <- find_typst()
  if (is.null(typst)) {
    ok <- FALSE
    message("Typst: not found")
    warning(
      "PDF reports need typst, but it wasn't found. Install typst or Quarto, ",
      "or set TYPST_PATH to the typst executable.",
      call. = FALSE
    )
  } else {
    message(
      "Typst ",
      typst$version,
      ": ",
      paste(c(typst$cmd, typst$args), collapse = " ")
    )
    if (typst$version < "0.14.0") {
      warning(
        "Typst ",
        typst$version,
        " is older than 0.14, so PDF reports will render but won't be ",
        "tagged for accessibility (PDF/UA-1).",
        call. = FALSE
      )
    }
  }

  invisible(ok)
}

#' Compile a .typ file to PDF
#'
#' @param pdf_standard e.g. "ua-1"; NULL for none
typst_compile <- function(typ, pdf, pdf_standard = NULL) {
  typst <- find_typst()
  if (is.null(typst)) {
    stop(
      "Typst was not found. Install Quarto (which includes typst) or typst, ",
      "or set the TYPST_PATH environment variable to the typst executable."
    )
  }
  args <- c(
    typst$args,
    "compile",
    "--font-path",
    report_font_dir,
    "--ignore-system-fonts", # same fonts locally and on the server
    if (!is.null(pdf_standard)) c("--pdf-standard", pdf_standard),
    normalizePath(typ),
    pdf
  )
  res <- processx::run(
    typst$cmd,
    args,
    error_on_status = FALSE,
    wd = dirname(typ)
  )
  if (res$status != 0) {
    stop("typst compile failed:\n", res$stderr, call. = FALSE)
  }
  if (nzchar(res$stderr)) {
    message(res$stderr)
  } # typst warnings
  invisible(pdf)
}


# Rendering --------------------------------------------------------------------

#' rmarkdown output format: knit to markdown, convert to Typst with
#' report/template.typ. Compiling to PDF is done by render_station_report().
typst_report_format <- function(template) {
  rmarkdown::output_format(
    knitr = rmarkdown::knitr_options(
      opts_chunk = list(echo = FALSE, warning = FALSE, results = "asis")
    ),
    pandoc = rmarkdown::pandoc_options(
      to = "typst",
      # no citations: '@' in volunteer comments must stay literal
      from = "markdown-citations",
      ext = ".typ",
      # wide --columns keeps pipe tables at natural column widths
      args = c("--template", template, "--wrap=none", "--columns=1000")
    ),
    keep_md = FALSE,
    clean_supporting = FALSE
  )
}

#' Render a station report PDF
#'
#' @param rmd path to the station report Rmd, in a working directory set up by
#'   `prepare_report_dir()`
#' @param output_file path of the PDF to write
#' @param params list(year, stn, data) passed to the Rmd
#' @return TRUE if the PDF was written as PDF/UA-1 (tagged, accessible)
render_station_report <- function(rmd, output_file, params) {
  if (!report_tools_ok) {
    report_tools_ok <<- check_report_tools()
  }
  work_dir <- dirname(rmd)
  typst <- find_typst()
  typ <- rmarkdown::render(
    input = rmd,
    output_format = typst_report_format(file.path(work_dir, "template.typ")),
    output_file = sub("\\.pdf$", ".typ", basename(output_file)),
    output_dir = work_dir,
    params = params,
    envir = new.env(parent = globalenv()),
    quiet = TRUE
  )

  # Typst 0.14+ tags PDFs for accessibility by default; ua-1 adds PDF/UA-1
  # conformance checks. If they fail, still produce a (tagged) PDF.
  if (!is.null(typst) && typst$version >= "0.14.0") {
    ok <- tryCatch(
      {
        typst_compile(typ, output_file, pdf_standard = "ua-1")
        TRUE
      },
      error = function(e) {
        message(
          "PDF/UA-1 render failed, retrying without it: ",
          conditionMessage(e)
        )
        FALSE
      }
    )
    if (ok) return(TRUE)
  }
  typst_compile(typ, output_file)
  FALSE
}

# Files copied next to the Rmd before rendering
report_assets <- c("report/template.typ", "report/wav-logo-cobranded.png")

#' Copy the report Rmd and its assets into `work_dir`
#' @return path of the copied Rmd
prepare_report_dir <- function(work_dir) {
  dir.create(work_dir, showWarnings = FALSE, recursive = TRUE)
  rmd <- file.path(work_dir, "report.Rmd")
  file.copy("report/station_report.Rmd", rmd, overwrite = TRUE)
  file.copy(report_assets, work_dir, overwrite = TRUE)
  rmd
}


# Typst output helpers ---------------------------------------------------------

# Quote an R string as a Typst string literal
typst_str <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("[\r\n]+", " ", x)
  paste0("\"", x, "\"")
}

# Emit raw Typst into the knitted markdown
typst_raw <- function(...) {
  cat("\n\n```{=typst}\n", ..., "\n```\n\n", sep = "")
}

# Escape markdown special characters in free text (eg volunteer comments)
md_escape <- function(x) {
  gsub("([\\\\`*_{}\\[\\]<>#+|!$@~^])", "\\\\\\1", x, perl = TRUE)
}

#' Save a plot as a high-resolution PNG for the report
#' @return path of the image, or NULL if `plot` isn't a plot
save_report_plot <- function(plot, width, height) {
  if (!inherits(plot, c("ggplot", "grob", "gtable"))) {
    return(NULL)
  }
  if (inherits(plot, "ggplot")) {
    plot <- plot +
      theme(
        text = element_text(family = report_font),
        geom = element_geom(family = report_font)
      )
    # ggrepel's text doesn't take its font from the theme
    for (l in plot$layers) {
      if (
        inherits(l$geom, c("GeomTextRepel", "GeomLabelRepel")) &&
          is.null(l$aes_params$family)
      ) {
        l$aes_params$family <- report_font
      }
    }
  }
  dir.create("figures", showWarnings = FALSE)
  file <- file.path(
    "figures",
    sprintf("fig-%s.png", rlang::hash(list(Sys.time(), runif(1))))
  )
  ragg::agg_png(file, width = width, height = height, units = "in", res = 300)
  on.exit(grDevices::dev.off())
  if (inherits(plot, "ggplot")) {
    print(plot)
  } else {
    grid::grid.draw(plot)
  }
  file
}

# Text shown in place of a figure that couldn't be drawn
report_fig_error <- function(plot) {
  if (is.character(plot) && length(plot) == 1) {
    plot
  } else {
    "Unable to create this figure."
  }
}

#' Emit a full-width figure with alternative text (WCAG 1.1.1 / PDF/UA).
#'
#' @param plot a ggplot or grob; anything else (e.g. a "No data" string or a
#'   try-error) is printed as text instead
#' @param alt alternative text describing the figure
report_fig <- function(plot, alt, width = 7, height = 5) {
  file <- save_report_plot(plot, width, height)
  if (is.null(file)) {
    return(cat("\n\n", report_fig_error(plot), "\n\n"))
  }
  typst_raw(sprintf("#fig(%s, alt: %s)", typst_str(file), typst_str(alt)))
}

#' Start a chart page: page break, heading, and the chart. Everything printed
#' until `chart_page_end()` goes below the chart, and the chart shrinks (down
#' to `min_height` inches) so that content fits on the same page.
chart_page_start <- function(
  title,
  plot,
  alt,
  width = 7,
  height = 4.6,
  min_height = 2.75
) {
  file <- save_report_plot(plot, width, height)
  if (is.null(file)) {
    typst_raw("#pagebreak(weak: true)")
    cat("\n\n#", title, "\n\n")
    cat("\n\n", report_fig_error(plot), "\n\n")
    typst_raw("#[") # matched by chart_page_end()
    return(invisible())
  }
  typst_raw(sprintf(
    "#chart-page(title: %s, src: %s, alt: %s, ratio: %s, min-height: %sin)[",
    typst_str(title),
    typst_str(file),
    typst_str(alt),
    round(width / height, 4),
    min_height
  ))
}

chart_page_end <- function() typst_raw("]")

# Highlighted interpretation text
report_callout <- function(text) {
  if (is.null(text) || !nzchar(text)) {
    return(invisible())
  }
  typst_raw("#callout[")
  cat(text)
  typst_raw("]")
}

# formats a range of values for alt text
fmt_range <- function(x, units = "", digits = 3) {
  x <- na.omit(x)
  if (length(x) == 0) {
    return("no values")
  }
  sprintf("%s to %s%s", signif(min(x), digits), signif(max(x), digits), units)
}

# baseline temperature data normally stored in C, must be converted to F
report_baseline_cols <- c(
  `Air temp (°C)` = "air_temp",
  `Water temp (°C)` = "water_temp",
  `DO (mg/L)` = "d_o",
  `DO (% sat.)` = "d_o_saturation",
  `pH` = "ph",
  `Specific conductance (µS/cm)` = "specific_cond",
  `Transparency (cm)` = "transparency",
  `Streamflow (cfs)` = "streamflow"
)

# will be excluded if all NA
report_baseline_optional_cols <- c("ph", "specific_cond")

# will be included if any streamflow cfs data
report_streamflow_cols <- c(
  `Stream width (ft)` = "stream_width",
  `Average depth (ft)` = "average_stream_depth",
  `Surface velocity (ft/s)` = "average_surface_velocity"
)

# creates a paragraph of text describing the data
build_report_summary <- function(params) {
  yr <- params$year
  data <- params$data

  counts <- list(
    baseline = nrow(data$baseline),
    nutrient = sum(!is.na(data$nutrient$tp)),
    thermistor = n_distinct(data$thermistor$date)
  )

  baseline_count_cols <- c(
    air_temp = "air temperature",
    water_temp = "water temperature",
    d_o = "dissolved oxygen",
    ph = "pH",
    specific_cond = "specific conductivity",
    transparency = "water transparency",
    streamflow = "streamflow"
  )

  for (var in names(baseline_count_cols)) {
    counts[[var]] <- sum(!is.na(data$baseline[[var]]))
  }

  has <- sapply(
    counts,
    function(n) {
      n > 0
    },
    simplify = FALSE
  )

  # generate summary paragraph
  base_counts <- tribble(
    ~count            , ~text                                          ,
    counts$baseline   , "baseline water quality measurements"          ,
    counts$nutrient   , "total phosphorus samples"                     ,
    counts$thermistor , "days of continuous water temperature logging"
  ) |>
    filter(count > 0) |>
    mutate(text = paste(count, text)) |>
    pull(text) |>
    combine_words()

  msg <- str_glue(
    "This report covers monitoring data collected between Jan 1 and Dec 31, {yr}, and includes {base_counts}."
  )

  if (has$baseline) {
    baseline_counts <- data$baseline |>
      select(all_of(names(baseline_count_cols))) |>
      pivot_longer(everything()) |>
      summarize(count = sum(!is.na(value)), .by = name) |>
      filter(count != 0) |>
      left_join(enframe(baseline_count_cols), join_by(name)) |>
      summarize(text = combine_words(value), .by = count) |>
      arrange(desc(count)) |>
      mutate(
        text = paste(
          count,
          text,
          if_else(count == 1, "measurement", "measurements")
        )
      ) |>
      pull(text) |>
      combine_words()
    msg <- paste0(
      msg,
      " Baseline water quality monitoring included ",
      baseline_counts,
      "."
    )
  }

  # BUG FIX: the download date was only added when there was baseline data
  msg <- paste0(
    msg,
    " Report downloaded on ",
    format(Sys.Date(), "%b %d, %Y"),
    "."
  )

  list(counts = counts, has = has, message = msg)
}

# min/max etc for data cols
summarize_report_cols <- function(df, cols) {
  df |>
    rename(all_of(cols)) |>
    pivot_longer(all_of(names(cols)), names_to = "Parameter") |>
    mutate(Parameter = factor(Parameter, levels = names(cols))) |>
    drop_na(value) |>
    summarize(
      across(
        value,
        list(
          N = ~ n(),
          Min = min,
          Max = max,
          Median = median,
          Mean = mean,
          SD = sd
        ),
        .names = "{.fn}"
      ),
      .by = Parameter
    ) |>
    mutate(CV = scales::percent(SD / Mean, accuracy = 1)) |>
    mutate(across(
      Min:SD,
      ~ if_else(is.na(.x), NA, as.character(signif(.x, 3)))
    ))
}

# summary table
build_report_baseline_table <- function(baseline) {
  df <- baseline
  for (col in report_baseline_optional_cols) {
    if (all(is.na(df[[col]]))) df[[col]] <- NULL
  }
  # BUG FIX: newlines were inserted into the column names here, which broke
  # the markdown pipe table so it printed as raw "|...|" text in the PDF
  df |> select(`Date` = formatted_date, any_of(report_baseline_cols))
}

# summary table
build_report_streamflow_table <- function(baseline) {
  baseline |>
    mutate(across(flow_method_used, ~ gsub(" Method", "", .x))) |>
    select(
      `Date` = formatted_date,
      all_of(report_streamflow_cols),
      `Streamflow (cfs)` = streamflow,
      `Flow method` = flow_method_used
    )
}

# creates some paragraphs with fieldwork details for the report
build_report_fieldwork_comments <- function(baseline) {
  baseline |>
    select(
      date,
      fsn = fieldwork_seq_no,
      names = group_desc,
      wx = weather_conditions,
      rec_wx = weather_last_2_days,
      com1 = fieldwork_comment,
      com2 = additional_comments
    ) |>
    mutate(across(where(is.character), md_escape)) |>
    rowwise() |>
    # BUG FIX: na.omit(com1, com2) ignored com2 (additional_comments)
    mutate(comments = paste(na.omit(c(com1, com2)), collapse = ". ")) |>
    mutate(
      fieldwork_desc = str_glue(
        "* **{format(date, '%b %d, %Y')}** - ",
        "SWIMS fieldwork number: {fsn}. ",
        if_else(is.na(wx), "", " Weather: {wx}."),
        if_else(is.na(rec_wx), "", " Weather past 2 days: {rec_wx}."),
        if_else(nchar(comments) == 0, "", " Fieldwork comments: {comments}."),
        if_else(is.na(names), "", " Submitted by: {names}.")
      )
    ) |>
    pull(fieldwork_desc) |>
    # BUG FIX: was gsub(..., .) - the magrittr `.` placeholder doesn't work with
    # the native |> pipe, so this section printed "object '.' not found"
    gsub(pattern = "..", replacement = ".", fixed = TRUE)
}

if (FALSE) {
  baseline_data |>
    rnd_stn() |>
    build_report_fieldwork_comments()
}


# Map --------------------------------------------------------------------------

#' @param stn single row from `all_pts` sf data
build_report_map <- function(stn) {
  suppressWarnings({
    bbox <- with(
      stn,
      c(
        xmin = longitude - .3,
        xmax = longitude + .3,
        ymin = latitude - .2,
        ymax = latitude + .2
      )
    )

    county_lines <- wi_counties |>
      st_cast("MULTILINESTRING")
    crop_counties <- county_lines |>
      st_crop(bbox)
    crop_state <- st_crop(wi_state, bbox)
    crop_wsheds <- st_crop(huc10, bbox)
    crop_wshed_labels <- crop_wsheds |>
      st_centroid(of_largest_polygon = TRUE) |>
      mutate(label = str_wrap(paste(Huc10Name, "Watershed"), 20))
    crop_water <- st_crop(waterbodies, bbox)
    crop_flow <- st_crop(flowlines, bbox)

    big_plt <- ggplot() +
      geom_sf(data = wi_state, fill = "grey90", color = "black", lwd = .25) +
      geom_sf(data = county_lines, color = "grey", lwd = .1) +
      geom_sf(data = wi_state, fill = NA, color = "black", lwd = .25) +
      geom_sf_text(
        data = wi_counties,
        aes(label = CountyName),
        size = 1.5,
        family = report_font,
        alpha = .5,
        angle = 15,
        hjust = .5
      ) +
      geom_sf(
        data = st_as_sfc(st_bbox(bbox, crs = 4326)),
        fill = NA,
        color = "#c5050c"
      ) +
      geom_sf(data = stn, fill = "red", size = 3, shape = 24) +
      coord_sf(expand = FALSE) +
      theme_void() +
      theme(
        legend.position = "none",
        plot.margin = margin_auto(5)
      )

    inset_plt <- ggplot() +
      geom_sf(
        data = crop_state,
        fill = "grey90",
        color = "grey",
        lwd = 1
      ) +
      geom_sf(
        data = crop_flow,
        aes(linewidth = .25 + .1 * (5 - level)),
        color = "lightsteelblue",
        lineend = "round",
        linejoin = "round"
      ) +
      geom_sf(
        data = crop_water,
        fill = "lightsteelblue",
        # color = "steelblue",
        color = NA,
        lwd = .1
      ) +
      geom_sf(
        data = crop_wsheds,
        fill = NA,
        color = "grey35",
        lwd = .1,
        alpha = .5
      ) +
      geom_sf(
        data = crop_counties,
        fill = NA,
        color = "grey50",
        lwd = .05,
        alpha = .5
      ) +
      geom_sf_text(
        data = crop_wshed_labels,
        aes(label = label),
        size = 1.5,
        family = report_font,
        alpha = .5,
        check_overlap = TRUE
      ) +
      geom_sf(data = stn, fill = "red", size = 3, shape = 24) +
      coord_sf(expand = FALSE) +
      scale_linewidth_identity() +
      theme_void() +
      theme(
        legend.position = "none",
        panel.border = element_rect(color = "black", linewidth = .5),
        plot.margin = margin_auto(0)
      )

    gridExtra::arrangeGrob(big_plt, inset_plt, nrow = 1)
  })

  # message(as.numeric(now() - t))
}

if (FALSE) {
  all_pts |>
    filter(station_id == sample(station_id, 1)) |>
    build_report_map()
  ggsave("test.png", h = 4, w = 7)
}


# Plots -------------------------------------------------------------------

## report_plot_theme ----

report_plot_theme <- theme_classic() +
  theme(
    panel.grid.major.x = element_line(
      color = "grey",
      linewidth = .25,
      linetype = "dashed"
    ),
    legend.position = "none",
    axis.line = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = .5)
  )


## report_temp_labels ----

# coldwater < 69.3 FALSE
# cool-cold 69.3 - 72.5 (middle 70.9)
# cool-warm 72.5 - 76.3 (middle 74.4)
# warmwater > 76.3
report_temp_labels <- tibble(
  y = c(68, 70.9, 74.4, 78),
  label = c(
    "Coldwater stream (< 69.3°F)",
    "Cool-cold stream (69.3 - 72.5°F)",
    "Cool-warm stream (72.5 - 76.3°F)",
    "Warmwater stream (> 76.3°F)"
  )
)


## Functions ----

# used for x axis in plots
set_report_date_range <- function(dates, pad_right = FALSE) {
  yr <- format(dates[1], "%Y")
  default_range <- as.Date(paste0(yr, c("-05-1", "-10-1")))
  lims <- c(
    min(dates - 10, default_range[1]),
    max(dates + 10, default_range[2])
  )
  if (pad_right) {
    lims[2] <- lims[2] + 30
  }
  lims
}

set_axis_limits <- function(vals, lower, upper) {
  lims <- c(
    min(vals, lower, na.rm = TRUE),
    max(vals, upper, na.rm = TRUE)
  )
  lims + abs(lims) * c(-.1, .1)
}

# adds a filled rectangle shape from min to max date axis and ymin to ymax y axis
add_rect_date <- function(ymin, ymax, color) {
  gg <- annotate(
    "rect",
    xmin = as.Date(-Inf),
    xmax = as.Date(Inf),
    ymin = ymin,
    ymax = ymax,
    fill = alpha(color, .05)
  )
  if (!is.infinite(ymax)) {
    gg <- c(gg, geom_hline(yintercept = ymax, color = alpha(color, .25)))
  }
  gg
}

# adds a filled rectangle shape from min to max datetime axis and ymin to ymax y axis
add_rect_dttm <- function(ymin, ymax, color) {
  gg <- annotate(
    "rect",
    xmin = as.POSIXct(-Inf),
    xmax = as.POSIXct(Inf),
    ymin = ymin,
    ymax = ymax,
    fill = alpha(color, .05)
  )
  if (!is.infinite(ymax)) {
    gg <- c(gg, geom_hline(yintercept = ymax, color = alpha(color, .2)))
  }
  gg
}

# picks a random station and year for testing report plots etc
test_report_data <- function(df, col = NULL) {
  # randomly select a station
  valid_stns <- if (!is.null(col)) {
    unique(filter(df, !is.na(.data[[col]]))[["station_id"]])
  } else {
    unique(df$station_id)
  }
  df <- df |> filter(station_id == sample(valid_stns, 1))

  # pick a year. must cast to character for sample to work when vector length = 1
  valid_yrs <- if (!is.null(col)) {
    unique(filter(df, !is.na(.data[[col]]))[["year"]])
  } else {
    unique(df$year)
  }
  df <- df |> filter(year == sample(as.character(valid_yrs), 1))

  message(first(df$station_id), ": ", first(df$station_name))
  message("Years: ", paste(valid_yrs, collapse = " "))
  message("Picked >> ", first(df$year), " (", nrow(df), " rows)")
  if (!is.null(col)) {
    message(col, ": ", sum(!is.na(df[[col]])))
  }
  df
}

# baseline_data |> test_report_data()
# baseline_data |> test_report_data("d_o")

## Plot selector ----

#' @param df baseline, nutrient, or thermistor data for one station
build_report_plot <- function(df, type) {
  try({
    switch(
      type,
      # baseline_data
      "temp" = report_plot_temp(df),
      "d_o" = report_plot_do(df),
      "ph" = report_plot_ph(df),
      "cond" = report_plot_cond(df),
      "trans" = report_plot_trans(df),
      "flow" = report_plot_flow(df),

      # nutrient_data
      "nutrient" = report_plot_nutrient(df),

      # therm_data
      "thermistor" = report_plot_therm(df)
    )
  })
}


## Baseline plots ----

## label only the min/max by year
# if (nrow(df) > 50) {
#   df <- df |>
#     mutate(label = if_else(
#       temp == max(temp, na.rm = TRUE) | temp == min(temp, na.rm = TRUE),
#       label,
#       NA
#     ), .by = c(year, measure))
# }

#' @param df `baseline_data` for one station
report_plot_temp <- function(df) {
  df <- df |>
    select(date, year, Air = air_temp, Water = water_temp) |>
    filter(!is.na(Air) | !is.na(Water)) |>
    pivot_longer(
      c(Air, Water),
      names_to = "measure",
      values_to = "temp"
    ) |>
    mutate(temp = c_to_f(temp)) |>
    mutate(label = paste0(temp, "°F")) |>
    mutate(measure = paste(measure, "temperature"))
  if (nrow(df) == 0) {
    return("No data")
  }

  n_dates <- n_distinct(df$date)
  x_lims <- set_report_date_range(df$date, pad_right = TRUE)
  y_lims <- set_axis_limits(df$temp, 50, 80)
  air <- df |>
    filter(measure == "Air temperature") |>
    drop_na(temp)
  water <- df |>
    filter(measure == "Water temperature") |>
    drop_na(temp)

  df |>
    ggplot(aes(x = date, y = temp)) +
    add_rect_date(-Inf, 69.3, "blue") +
    add_rect_date(69.3, 72.5, "cornflowerblue") +
    add_rect_date(72.5, 76.3, "lightsteelblue") +
    add_rect_date(76.3, Inf, "darkorange") +
    geom_text(
      data = report_temp_labels,
      aes(y = y, label = label),
      x = as.Date(Inf),
      hjust = 1.05,
      size = 2.5,
      alpha = .8
    ) +
    {
      if (nrow(air) > 1) {
        geom_line(data = air, aes(color = measure), linewidth = 1.5)
      }
    } +
    {
      if (nrow(water) > 1) {
        geom_line(data = water, aes(color = measure), linewidth = 1.5)
      }
    } +
    # shape as well as color distinguishes air vs water (WCAG 1.4.1)
    geom_point(aes(fill = measure, shape = measure), size = 4) +
    ggrepel::geom_text_repel(
      aes(label = label),
      size = 3,
      box.padding = .5,
      min.segment.length = 0
    ) +
    scale_x_date(
      breaks = "1 month",
      date_labels = "%b\n%Y"
    ) +
    scale_y_continuous(
      breaks = scales::breaks_pretty(6),
      labels = ~ sprintf("%s°F\n(%s°C)", .x, round(f_to_c(.x), 1)),
      expand = expansion()
    ) +
    coord_cartesian(xlim = x_lims, ylim = y_lims) +
    scale_color_manual(values = c("orange", "steelblue")) +
    scale_fill_manual(values = c("orange", "steelblue")) +
    scale_shape_manual(values = c(21, 24)) +
    labs(
      x = NULL,
      y = "Temperature",
      fill = "Measurement",
      color = "Measurement",
      shape = "Measurement"
    ) +
    report_plot_theme +
    theme(legend.position = "top")
}

# baseline_data |> test_report_data("water_temp") |> report_plot_temp()
# baseline_data |> test_report_data("air_temp") |> report_plot_temp()

#' @param df `baseline_data` for one station
report_plot_do <- function(df) {
  df <- df |>
    select(date, d_o, do_sat = d_o_saturation) |>
    drop_na(d_o) |>
    mutate(do_color = map_chr(d_o, do_color))
  n_dates <- n_distinct(df$date)
  df <- df |>
    mutate(
      sat_label = if_else(
        is.na(do_sat),
        "",
        paste0("\n(", do_sat, ifelse(n_dates < 8, "% sat)", "%)"))
      ),
      label = paste0(d_o, ifelse(n_dates < 8, " mg/L", ""), sat_label)
    )
  x_lims <- set_report_date_range(df$date, pad_right = TRUE)
  y_lims <- set_axis_limits(df$d_o, 0, 8)
  col_width <- ifelse(n_dates > 6, 10, 15)
  do_labels <- tibble(
    y = c(1, 3, 5, 6, 7),
    label = c(
      "Aquatic life minimum\n(1 mg/L) ",
      "Limited forage fish\n(>3 mg/L) ",
      "Warmwater fish\n(>5 mg/L) ",
      "Coldwater fish\n(>6 mg/L) ",
      "Coldwater spawning\n(>7 mg/L) "
    )
  )

  df |>
    ggplot(aes(x = date, y = d_o)) +
    add_rect_date(-Inf, 1, "red") +
    add_rect_date(1, 3, "orange") +
    add_rect_date(3, 5, "gold") +
    add_rect_date(5, 6, "lightblue") +
    add_rect_date(6, 7, "steelblue") +
    add_rect_date(7, Inf, "blue") +
    geom_text(
      data = do_labels,
      aes(y = y, label = label),
      x = as.Date(Inf),
      hjust = 1.1,
      size = 2.5,
      lineheight = 1,
      alpha = .8
    ) +
    geom_col(
      aes(fill = do_color),
      position = "identity",
      color = "black",
      width = col_width
    ) +
    ggrepel::geom_text_repel(
      aes(label = label),
      size = 3,
      nudge_y = .25,
      min.segment.length = 0
    ) +
    scale_x_date(
      breaks = "months",
      date_labels = "%b\n%Y"
    ) +
    scale_y_continuous(
      breaks = scales::breaks_pretty(6),
      expand = expansion()
    ) +
    coord_cartesian(xlim = x_lims, ylim = y_lims) +
    scale_fill_identity() +
    labs(x = NULL, y = "Dissolved oxygen (mg/L)") +
    report_plot_theme
}

# baseline_data |> test_report_data("d_o") |> report_plot_do()

#' @param df `baseline_data` for one station
report_plot_ph <- function(df) {
  df <- df |>
    select(date, ph) |>
    drop_na(ph) |>
    mutate(ph_diff = ph - 7)
  if (nrow(df) == 0) {
    return("No data")
  }
  x_lims <- set_report_date_range(df$date, pad_right = TRUE)
  y_lims <- set_axis_limits(df$ph, 6, 9)
  ph_labels <- tibble(
    y = c(6, 7.5, 9),
    label = c(
      "Minimum water quality\nstandard (pH 6.0) ",
      "Optimal for fish\n(pH 7.5) ",
      "Maximum water quality\nstandard (pH 9.0) "
    )
  )

  df |>
    ggplot(aes(x = date, y = ph)) +
    add_rect_date(-Inf, 6, "orange") +
    add_rect_date(6, 9, "chartreuse") +
    add_rect_date(9, Inf, "purple") +
    geom_text(
      data = ph_labels,
      aes(y = y, label = label),
      x = as.Date(Inf),
      hjust = 1.1,
      size = 2.5,
      alpha = .8
    ) +
    geom_hline(yintercept = 7.5, linetype = "dashed") +
    geom_point(
      aes(fill = ph_diff),
      shape = 23,
      color = "black",
      size = 10
    ) +
    ggrepel::geom_text_repel(
      aes(label = round(ph, 1)),
      size = 3,
      nudge_y = .35,
      min.segment.length = 0
    ) +
    scale_x_date(
      breaks = "months",
      date_labels = "%b\n%Y"
    ) +
    scale_y_continuous(
      breaks = scales::breaks_pretty(6),
      expand = expansion()
    ) +
    coord_cartesian(xlim = x_lims, ylim = y_lims) +
    scale_fill_gradient2(
      low = "#ffd43a",
      mid = "#00b82b",
      high = "#0099f7",
      limits = set_axis_limits(df$ph_diff, -2, 3)
    ) +
    labs(x = NULL, y = "pH") +
    report_plot_theme
}

# baseline_data |> test_report_data("ph") |> report_plot_ph()

#' @param df `baseline_data` for one station
report_plot_cond <- function(df) {
  df <- df |>
    select(date, cond = specific_cond) |>
    drop_na(cond) |>
    mutate(label = round(cond, 1))
  if (nrow(df) == 0) {
    return("No data")
  }
  n_dates <- n_distinct(df$date)
  df <- df |>
    mutate(
      label = paste0(round(cond, 1), if_else(n_dates < 8, " uS/cm", ""))
    )
  x_lims <- set_report_date_range(df$date, pad_right = TRUE)
  y_lims <- set_axis_limits(df$cond, 400, 700)
  cond_labels <- tibble(
    y = c(800, 1500, 2000),
    label = c(
      "High conductivity\n(> 800 uS/cm)\n\n",
      "Potentially toxic chloride\nlevels (1500-2000 uS/cm)\n\n",
      "Likely toxic chloride\nlevel (> 2000 uS/cm)\n\n"
    )
  ) |>
    filter(y < y_lims[2])

  df |>
    ggplot(aes(x = date, y = cond)) +
    add_rect_date(-Inf, 800, "turquoise") +
    add_rect_date(800, 1500, "orange") +
    add_rect_date(1500, 2000, "tomato") +
    add_rect_date(2000, Inf, "red") +
    geom_text(
      data = cond_labels,
      aes(y = y, label = label),
      x = as.Date(Inf),
      hjust = 1.1,
      size = 2.5,
      alpha = .8
    ) +
    {
      if (n_dates > 1) geom_line(color = "violet", linewidth = 2)
    } +
    geom_point(
      color = "black",
      fill = "violet",
      shape = 21,
      size = 4
    ) +
    ggrepel::geom_text_repel(
      aes(label = label),
      size = 3,
      nudge_y = max(df$cond) / 20,
      min.segment.length = 0
    ) +
    scale_x_date(
      breaks = "months",
      date_labels = "%b\n%Y"
    ) +
    scale_y_continuous(
      breaks = scales::breaks_pretty(6),
      expand = expansion()
    ) +
    coord_cartesian(xlim = x_lims, ylim = y_lims) +
    labs(x = NULL, y = "Specific conductance (µS/cm)") +
    report_plot_theme +
    theme(legend.position = "none")
}

# baseline_data |> test_report_data("specific_cond") |> report_plot_cond()

#' @param df `baseline_data` for one station
report_plot_trans <- function(df) {
  df <- df |>
    select(date, trans = transparency, tube = transparency_tube_length) |>
    drop_na(trans) |>
    mutate(trans = round(trans, 0))
  if (nrow(df) == 0) {
    return("No data")
  }
  n_dates <- n_distinct(df$date)
  df <- df |>
    mutate(
      label = paste0(
        trans,
        if_else(trans == tube, "+", ""),
        if_else(n_dates < 8, " cm", "")
      )
    )
  x_lims <- set_report_date_range(df$date)
  y_lims <- set_axis_limits(df$trans, 0, 120)
  col_width <- ifelse(n_dates > 6, 10, 15)

  df |>
    ggplot(aes(x = date, y = trans)) +
    geom_col(
      aes(y = tube, color = "grey50"),
      position = "identity",
      fill = "grey95",
      alpha = .25,
      width = col_width
    ) +
    geom_col(
      aes(fill = trans),
      position = "identity",
      color = "black",
      width = col_width
    ) +
    ggrepel::geom_text_repel(
      aes(label = label),
      size = 3,
      nudge_y = 1,
      min.segment.length = 0
    ) +
    scale_x_date(
      breaks = "months",
      date_labels = "%b\n%Y"
    ) +
    scale_y_continuous(
      breaks = seq(0, 120, 20),
      expand = expansion()
    ) +
    coord_cartesian(xlim = x_lims, ylim = y_lims) +
    scale_color_identity(guide = guide_legend(label = FALSE)) +
    scale_fill_distiller(
      palette = "BuGn",
      limits = c(0, 120),
      breaks = c(0, 120),
      guide = guide_colorbar(
        label = FALSE,
        frame.colour = "black",
        ticks = FALSE
      )
    ) +
    labs(
      x = NULL,
      y = "Transparency (cm)",
      color = "Tube\nlength",
      fill = "Water\nclarity"
    ) +
    report_plot_theme +
    theme(legend.position = "right", legend.title = element_text(size = 10))
}

# baseline_data |> test_report_data("transparency") |> report_plot_trans()

#' @param df `baseline_data` for one station
report_plot_flow <- function(df) {
  df <- df |>
    select(date, flow = streamflow) |>
    drop_na(flow)
  if (nrow(df) == 0) {
    return("No data")
  }
  n_dates <- n_distinct(df$date)
  df <- df |>
    mutate(
      label = paste0(round(flow, 1), if_else(n_dates < 8, " cfs", ""))
    )
  x_lims <- set_report_date_range(df$date, pad_right = TRUE)
  y_lims <- set_axis_limits(df$flow, 0, 1)
  flow_labels <- tibble(
    y = c(.03, 3, 150),
    max = c(3, 150, Inf),
    label = c(
      "Headwater stream (0.03-3 cfs)\nEphemeral stream (< 0.03 cfs)  ",
      "Mainstem stream (3-150 cfs)\nHeadwater stream (0.03-3 cfs)  ",
      "Large river (> 150 cfs)\nMainstem stream (3-150 cfs)  "
    )
  ) |>
    filter(y < y_lims[2], max > y_lims[2])

  df |>
    ggplot(aes(x = date, y = flow)) +
    add_rect_date(-Inf, .03, "#915119") +
    add_rect_date(.03, 3, "#e3c283") +
    add_rect_date(3, 150, "#73cdc1") +
    add_rect_date(150, Inf, "#09968e") +
    geom_text(
      data = flow_labels,
      aes(y = y, label = label),
      x = as.Date(Inf),
      hjust = 1.05,
      size = 2.5,
      lineheight = 1.1,
      alpha = .8
    ) +
    {
      if (n_dates > 1) geom_line(color = "cadetblue", linewidth = 2)
    } +
    geom_point(
      color = "black",
      fill = "cadetblue",
      shape = 21,
      size = 4
    ) +
    ggrepel::geom_text_repel(
      aes(label = label),
      size = 3,
      nudge_y = max(df$flow) / 20,
      min.segment.length = 0
    ) +
    scale_x_date(
      breaks = "months",
      date_labels = "%b\n%Y"
    ) +
    scale_y_continuous(
      breaks = scales::breaks_pretty(6),
      expand = expansion(c(0, .1))
    ) +
    coord_cartesian(xlim = x_lims, ylim = y_lims) +
    labs(x = NULL, y = "Streamflow (cfs)") +
    report_plot_theme +
    theme(legend.position = "none")
}

# baseline_data |> test_report_data("streamflow") |> report_plot_flow()

## Nutrient plot ----

#' @param df `nutrient_data` for one station
report_plot_nutrient <- function(df) {
  dates <- df$date
  yr <- lubridate::year(dates[1])
  eoy_date <- as.Date(paste0(yr, "-12-1"))
  df <- df |>
    select(date, tp) |>
    drop_na(tp) |>
    mutate(exceeds = tp > phoslimit) |>
    mutate(label = ifelse(tp == 0, "< LOD", signif(tp, 3)))
  x_lims <- c(dates[1] - 15, eoy_date + 15)
  y_lims <- set_axis_limits(df$tp, 0, .1)
  est <- get_phos_estimate(df$tp)
  est_labels <- tribble(
    ~value     , ~label           ,
    est$lower  , "Lower 80% CI"   ,
    est$median , "Median value"   ,
    est$upper  , "Upper 80% CI"   ,
    est$limit  , "State criteria" ,
  ) |>
    mutate(date = eoy_date)
  ci <- est$n > 1 # conf int if more than 1 observation

  df |>
    ggplot(aes(x = date, y = tp)) +
    {
      # draw confidence interval
      if (ci) {
        c(
          geom_rect(
            data = tibble(),
            inherit.aes = FALSE,
            aes(fill = est$lower > phoslimit),
            xmin = -Inf,
            xmax = Inf,
            ymin = est$lower,
            ymax = est$upper,
            alpha = .2
          ),
          geom_hline(yintercept = est$lower),
          geom_hline(yintercept = est$upper),
          geom_hline(yintercept = est$median, linetype = "dashed")
        )
      }
    } +
    geom_hline(yintercept = phoslimit, linewidth = 1, color = "red") +
    geom_col(aes(fill = exceeds), color = "black", width = 15) +
    {
      # label confidence interval
      if (ci) {
        ggrepel::geom_text_repel(
          data = est_labels,
          aes(y = value, label = label),
          size = 3,
          nudge_x = 1,
          box.padding = .5,
          min.segment.length = 0
        )
      }
    } +
    ggrepel::geom_text_repel(
      aes(label = label),
      size = 3,
      nudge_y = .005,
      min.segment.length = 0
    ) +
    scale_x_date(
      breaks = dates,
      date_labels = "%b %d\n%Y"
    ) +
    scale_y_continuous(
      breaks = scales::breaks_pretty(6),
      expand = expansion()
    ) +
    coord_cartesian(xlim = x_lims, ylim = y_lims) +
    scale_fill_manual(
      breaks = c(TRUE, FALSE),
      values = c("#ffb568", "#40b0a6"),
      labels = c("Yes", "No")
    ) +
    labs(
      x = NULL,
      y = "Total phosphorus (mg/L)",
      fill = "Exceeds 0.075 mg/L criteria?"
    ) +
    report_plot_theme +
    theme(legend.position = "bottom")
}

# nutrient_data |> test_report_data() |> report_plot_nutrient()

## Thermistor plot ----

#' @param df `therm_data` for one station
report_plot_therm <- function(df) {
  n_days <- as.numeric(max(df$date) - min(df$date))
  date_breaks <- ifelse(n_days > 150, "months", "weeks")
  date_format <- ifelse(n_days > 150, "%b", "%b %d")
  daily_min <- df |>
    slice_min(order_by = temp_f, by = date) |>
    select(date_time, min = temp_f)
  daily_max <- df |>
    slice_max(order_by = temp_f, by = date) |>
    select(date_time, max = temp_f)
  daily_range <-
    bind_rows(daily_min, daily_max) |>
    arrange(date_time) |>
    mutate(across(c(min, max), ~ zoo::na.approx(.x, na.rm = FALSE))) |>
    drop_na()
  daily_means <- df |>
    summarize(mean = mean(temp_f), .by = date) |>
    mutate(date_time = as.POSIXct(paste(date, "12:00:00")))

  daily_range |>
    ggplot(aes(x = date_time)) +
    add_rect_dttm(-Inf, 69.3, "blue") +
    add_rect_dttm(69.3, 72.5, "cornflowerblue") +
    add_rect_dttm(72.5, 76.3, "lightsteelblue") +
    add_rect_dttm(76.3, Inf, "darkorange") +
    geom_text(
      data = report_temp_labels,
      aes(y = y, label = label),
      x = as.POSIXct(Inf),
      hjust = 1.05,
      size = 2.5,
      alpha = .8
    ) +
    geom_ribbon(
      aes(ymin = min, ymax = max),
      color = NA,
      fill = alpha("lightblue", .1)
    ) +
    geom_line(
      data = df,
      aes(y = temp_f),
      color = alpha("#1f77b4", .5),
      linewidth = .25
    ) +
    geom_ribbon(
      aes(ymin = min, ymax = max),
      color = alpha("#2590da", .25),
      fill = NA
    ) +
    geom_line(
      data = daily_means,
      aes(y = mean),
      color = "orange",
      linewidth = 1
    ) +
    scale_x_datetime(
      breaks = date_breaks,
      date_labels = date_format
    ) +
    scale_y_continuous(
      breaks = scales::pretty_breaks(),
      labels = ~ sprintf("%s°F\n(%s°C)", .x, round(f_to_c(.x), 1))
    ) +
    labs(x = NULL, y = "Water temperature") +
    report_plot_theme +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

# therm_data |> test_report_data() |> report_plot_therm()

## BASELINE TAB ##

# Helper functions -------------------------------------------------------------

# where each column comes from (`source` in baseline_columns.csv)
baseline_sources <- tribble(
  ~source     , ~icon          , ~text                          ,
  "volunteer" , "person"       , "Entered by volunteer"         ,
  "swims"     , "bolt"         , "Calculated by SWIMS"          ,
  "dashboard" , "calculator"   , "Calculated by this dashboard" ,
  "station"   , "location-dot" , "Station information"
)

# decorative icon with the source as visually hidden text (and a tooltip)
source_icon <- function(source) {
  src <- baseline_sources[match(source, baseline_sources$source), ]
  map2_chr(src$icon, src$text, \(icon_name, text) {
    span(
      class = "source-icon",
      title = text,
      icon(icon_name, `aria-hidden` = "true"),
      span(class = "visually-hidden", text)
    ) |>
      as.character()
  })
}

# statuses where the value shown isn't what was entered in SWIMS
flag_changed <- c("converted", "capped", "removed", "not_a_number")

# round badge: "!" for a changed or removed value, "?" for a questionable one, with the message (if any) as hover text
flag_badge <- function(changed, msg = NULL) {
  span(
    class = if (changed) "flag-badge flag-changed" else "flag-badge flag-check",
    title = msg,
    icon(
      if (changed) "exclamation" else "question",
      `aria-hidden` = "true"
    )
  )
}

# what follows a flagged value: the badge, and the message for screen readers
flag_note <- function(changed, msg) {
  map2_chr(changed, msg, \(changed, msg) {
    tagList(
      flag_badge(changed, msg),
      span(class = "visually-hidden", paste0("(note: ", msg, ")"))
    ) |>
      as.character()
  })
}

# a table cell: `value` (HTML) followed by its note, if any
flag_cell <- function(value, note) {
  if_else(
    is.na(note),
    value,
    paste0("<span class='flag'>", coalesce(value, ""), note, "</span>")
  )
}

# list column sources with their icons, for the glossary accordion panel
baseline_table_legend <- function() {
  srcs <- filter(baseline_sources, source != "station")
  p(
    class = "source-legend",
    strong("Column sources:", style = "margin-right: 1em;"),
    map2(srcs$icon, srcs$text, \(icon_name, text) {
      span(
        style = "margin-right: 1.5em; white-space: nowrap;",
        icon(icon_name, `aria-hidden` = "true", class = "source-icon"),
        text
      )
    })
  )
}

# key for the cells marked by flag_cell()
flag_legend <- function() {
  p(
    class = "source-legend",
    strong("Validation notes:", style = "margin-right: 1em;"),
    span(
      class = "flag",
      style = "margin-right: 1.5em;",
      flag_badge(TRUE),
      "Changed or removed"
    ),
    span(
      class = "flag",
      style = "margin-right: 1.5em;",
      flag_badge(FALSE),
      "Unusual or incomplete"
    ),
    "Hover over a badge for details."
  )
}

# every column in the dictionary, including the ones only in the downloads
baseline_glossary <- function(cols = baseline_cols) {
  rows <- cols |>
    mutate(label = if_else(show, label, paste(label, "(download only)"))) |>
    split(~ factor(section, unique(section))) |>
    imap(\(df, section) {
      tagList(
        tags$tr(tags$th(colspan = 4, scope = "colgroup", section)),
        pmap(df, \(label, col, source, units, description, ...) {
          tags$tr(
            tags$td(HTML(source_icon(source))),
            tags$td(label, br(), tags$code(col)),
            tags$td(units),
            tags$td(description)
          )
        })
      )
    })

  # a scrolling region, so it has to take keyboard focus (to scroll with the
  # arrow keys) and needs a name
  div(
    style = "overflow: auto; max-height: 500px;",
    tabindex = "0",
    role = "region",
    `aria-label` = "Column definitions",
    tags$table(
      class = "table table-sm glossary-tbl",
      tags$thead(tags$tr(
        tags$th(scope = "col", "Source"),
        tags$th(scope = "col", "Column (name in download)"),
        tags$th(scope = "col", "Units"),
        tags$th(scope = "col", "Description")
      )),
      tags$tbody(rows)
    )
  )
}

#' Builds the baseline data table for one station: columns shown, ordered and
#' labelled by `baseline_cols`, with empty columns dropped
#' @param df rows of `baseline_data`
#' @param transpose TRUE for one row per parameter, FALSE for one row per visit
format_baseline_table <- function(
  df,
  transpose = TRUE,
  cols = baseline_cols,
  flags = baseline_flags
) {
  df <- arrange(df, datetime)
  fsn <- df$fieldwork_seq_no
  # empty columns are dropped, unless a validation note explains why they're empty, like a flow SWIMS couldn't calculate
  flagged <- flags$col[flags$fieldwork_seq_no %in% fsn]
  df <- df |>
    mutate(across(where(is.character), htmlEscape)) |>
    mutate(fieldwork_seq_no = swims_fw_link(fieldwork_seq_no)) |>
    select(all_of(cols$col[cols$show])) |>
    select(where(~ !all(is.na(.x))) | any_of(flagged)) |>
    select(any_of(cols$col)) # back in dictionary order

  # free text (comments, weather, validation notes) gets wider columns in the one-row-per-visit view so rows don't get tall
  long_text <- df |>
    select(where(is.character), -fieldwork_seq_no) |>
    select(where(~ max(nchar(.x), na.rm = TRUE) > 30)) |>
    names()

  # macro species: found / not found (blank = no macro sampling that visit)
  macro_found <- as.character(span(
    class = "macro-found",
    title = "Found",
    icon("circle-check", `aria-hidden` = "true"),
    span(class = "visually-hidden", "Found")
  ))
  macro_absent <- as.character(span(
    class = "macro-absent",
    title = "Not found",
    span(`aria-hidden` = "true", "\u2013"),
    span(class = "visually-hidden", "Not found")
  ))

  cols <- cols[match(names(df), cols$col), ]
  descr <- htmlEscape(cols$description, attribute = TRUE)

  # validation notes, one per flagged cell (`row` of df, `col` name)
  notes <- flags |>
    filter(fieldwork_seq_no %in% fsn, col %in% names(df)) |>
    summarize(
      note = flag_note(
        any(status %in% flag_changed),
        paste(msg, collapse = "; ")
      ),
      .by = c(fieldwork_seq_no, col)
    ) |>
    mutate(row = match(fieldwork_seq_no, fsn))

  base_opts <- list(paging = FALSE, scrollX = TRUE, scrollCollapse = TRUE)

  if (transpose) {
    dates <- format(df$date, "%b %d, %Y")
    dates <- ave(dates, dates, FUN = \(x) {
      if (length(x) > 1) paste0(x, " (", seq_along(x), ")") else x
    })

    # character values with units, one row per column of `df`
    vals <- df |>
      mutate(across(where(is.logical), \(x) {
        if_else(x, macro_found, macro_absent)
      })) |>
      mutate(across(everything(), as.character))
    for (i in which(cols$units != "")) {
      vals[[i]] <- if_else(
        is.na(vals[[i]]),
        NA,
        paste(vals[[i]], cols$units[i])
      )
    }

    for (k in seq_len(nrow(notes))) {
      i <- notes$row[k]
      j <- notes$col[k]
      vals[[j]][i] <- flag_cell(vals[[j]][i], notes$note[k])
    }

    vals <- t(as.matrix(vals))
    colnames(vals) <- dates

    tbl <- tibble(
      Section = cols$section,
      Parameter = str_glue(
        "<span title='{descr}'>{htmlEscape(cols$label)}</span>"
      )
    ) |>
      bind_cols(as_tibble(vals))

    datatable(
      tbl,
      class = "display param-rows",
      rownames = FALSE,
      selection = "none",
      escape = FALSE,
      extensions = c("FixedColumns", "RowGroup"),
      options = c(
        base_opts,
        list(
          ordering = FALSE,
          # section name in a span, so CSS can keep it in view when the table scrolls sideways
          rowGroup = list(
            dataSrc = 0,
            startRender = JS(
              "(rows, group) => $('<span class=\"group-name\">').text(group)"
            )
          ),
          columnDefs = list(
            list(visible = FALSE, targets = 0),
            list(className = "param-col", targets = 1)
          ),
          fixedColumns = list(leftColumns = 1)
        )
      )
    )
  } else {
    # two header rows: sections (name and a line across their columns), then labels with the description as a tooltip
    sections <- rle(cols$section)
    container <- tags$table(
      class = "display visit-rows",
      tags$thead(
        tags$tr(map2(sections$values, sections$lengths, \(sec, n) {
          tags$th(colspan = n, class = "section-head", span(sec))
        })),
        tags$tr(
          class = "label-row",
          map2(cols$label, cols$description, \(l, d) tags$th(title = d, l))
        )
      )
    )

    # numbers stay numeric (so they sort); units and validation notes are added in the browser, for display only.
    # Notes are looked up by row and column index, both counted from 0
    row_notes <- notes |>
      mutate(j = match(col, names(df)) - 1) |>
      split(~row) |>
      map(\(x) as.list(set_names(x$note, x$j)))
    names(row_notes) <- as.integer(names(row_notes)) - 1
    render <- JS(sprintf(
      "(function () {
        var units = %s, notes = %s;
        return function (data, type, row, meta) {
          if (type !== 'display') return data;
          var unit = units[meta.col];
          var note = (notes[meta.row] || {})[meta.col];
          var html = data === null ? '' : data + (unit ? ' ' + unit : '');
          return note ? '<span class=\"flag\">' + html + note + '</span>' : html;
        };
      })()",
      jsonlite::toJSON(cols$units),
      jsonlite::toJSON(row_notes, auto_unbox = TRUE)
    ))

    # macro species stay true/false/null, so they sort found, not found, blank
    macro_render <- JS(sprintf(
      "function (data, type) {
        if (type === 'display') return data === null ? '' : data ? %s : %s;
        if (type === 'filter') return data === null ? '' : data ? 'Found' : 'Not found';
        return data === null ? 3 : data ? 1 : 2;
      }",
      jsonlite::toJSON(macro_found, auto_unbox = TRUE),
      jsonlite::toJSON(macro_absent, auto_unbox = TRUE)
    ))

    datatable(
      df,
      container = container,
      rownames = FALSE,
      selection = "none",
      escape = FALSE,
      extensions = "FixedColumns",
      options = c(
        base_opts,
        list(
          order = list(),
          fixedColumns = list(leftColumns = 1),
          columnDefs = list(
            list(
              className = "long-text",
              targets = match(long_text, names(df)) - 1
            ),
            list(
              render = macro_render,
              targets = unname(which(map_lgl(df, is.logical))) - 1
            ),
            list(render = render, targets = "_all")
          )
        )
      )
    )
  }
}

#' Validation notes for the visits in `df`, one row per note
#' @param df rows of `baseline_data`
format_flag_table <- function(
  df,
  flags = baseline_flags,
  cols = baseline_cols
) {
  tbl <- flags |>
    inner_join(
      select(df, fieldwork_seq_no, date, datetime),
      by = "fieldwork_seq_no"
    ) |>
    mutate(changed = status %in% flag_changed, i = match(col, cols$col)) |>
    arrange(datetime, fieldwork_seq_no, i)

  tbl <- tibble(
    Date = tbl$date,
    `Fieldwork number` = swims_fw_link(tbl$fieldwork_seq_no),
    Parameter = coalesce(cols$label[tbl$i], tbl$col),
    Type = map_chr(tbl$changed, \(changed) {
      span(
        class = "flag",
        flag_badge(changed),
        if (changed) "Changed or removed" else "Unusual or incomplete"
      ) |>
        as.character()
    }),
    Note = htmlEscape(tbl$msg)
  )

  datatable(
    tbl,
    rownames = FALSE,
    selection = "none",
    escape = FALSE,
    options = list(
      paging = FALSE,
      searching = FALSE,
      scrollX = TRUE,
      scrollCollapse = TRUE,
      order = list(),
      columnDefs = list(list(className = "dt-nowrap", targets = 0:3))
    )
  )
}

if (FALSE) {
  df <- baseline_data |> filter(station_id == 10040926, year == 2024)
  format_baseline_table(df)
  format_baseline_table(df, transpose = FALSE)
  format_flag_table(df)
  baseline_glossary() |> htmltools::html_print()
}


# UI ---------------------------------------------------------------------------
baselineDataUI <- function() {
  ns <- NS("baseline")

  div(
    class = "data-tab",
    uiOutput(ns("main_ui_wrapper")),
  )
}


# Server -----------------------------------------------------------------------
#' @requires `baseline_data`
#' @param main_rv reactive values object from main server session
baselineDataServer <- function(main_rv) {
  moduleServer(
    id = "baseline",
    function(input, output, session) {
      ns <- session$ns

      # Reactive values --------------------------------------------------------

      rv <- reactiveValues(
        # controls rendering of the interface
        ready = FALSE,

        # baseline data for this station, if it exists
        stn_data = NULL,

        # min/mean/max by param for the summary table
        stn_summary_data = NULL
      )

      cur_stn <- reactive({
        req(main_rv$cur_stn)
      })

      # sets rv$stn_data
      observe({
        stn <- cur_stn()
        data <- baseline_data |>
          filter(station_id == stn$station_id)
        if (nrow(data) == 0) {
          if (rv$ready) {
            rv$ready <- FALSE
          }
          rv$stn_data <- NULL
        } else {
          if (!rv$ready) {
            rv$ready <- TRUE
          }
          rv$stn_data <- data
        }
      })

      # for when the annual plot type is selected. Used for plot and summary tbl
      annual_stn_data <- reactive({
        yr <- req(input$plot_year)
        df <- req(rv$stn_data) |>
          filter(year == yr)
        req(nrow(df) > 0)
        df
      })

      # years the station has data
      stn_years <- reactive({
        df <- req(rv$stn_data)
        sort(unique(df$year))
      })

      # set rv$stn_summary_data
      observe({
        df <- if (req(input$plot_type) == "annual") {
          annual_stn_data()
        } else {
          req(rv$stn_data)
        }

        df <- build_baseline_summary(df)

        if (!identical(rv$stn_summary_data, df)) {
          rv$stn_summary_data <- df
        }
      })

      # available plot types
      plot_type_choices <- reactive({
        c(
          list("Annual" = "annual"),
          list("Long-term" = "trend"),
          if ("biotic_index_score" %in% parameter_choices()) {
            list("Macroinvertebrate" = "macro")
          },
          list("Heatmap" = "ribbon")
        )
      })

      # parameters available for the long-term plot and the heatmap plot. Used for the trend_param_ui and ribbon_plot_ui
      parameter_choices <- reactive({
        df <- req(rv$stn_data)
        get_baseline_param_choices(df)
      })

      # Main UI ----------------------------------------------------------------

      # render the main UI only if the station has baseline data. Otherwise, show a message that there is no baseline data for this station.
      output$main_ui_wrapper <- renderUI({
        if (rv$ready) {
          uiOutput(ns("main_ui"))
        } else {
          div(
            class = "well",
            "This station has no baseline data. Choose another station or view the nutrient or thermistor data associated with this station."
          )
        }
      })

      # render the main UI for the baseline data tab. This includes the plot type selector, the plot, the summary table, and the data table.
      output$main_ui <- renderUI({
        annual_plot_caption <- "A selection of available baseline parameters are shown above. Click on an item in the legend below the plot to hide/show individual parameters."
        ribbon_plot_caption <- "This figure shows which parameters have been measured for this station, with tickmarks showing Jan 1 of each year, and each column represents one month of observations."
        macro_plot_caption <- HTML(paste0(
          "The aquatic macroinvertebrate community can reflect a stream’s general condition, as some species are more sensitive to water quality than others. ",
          colorize("Group 1 (blue)", "blue"),
          " are the most sensitive. ",
          colorize("Group 2 (green)", "green"),
          " are somewhat sensitive, ",
          colorize("Group 3 (orange)", "orange"),
          " are somewhat tolerant, followed by ",
          colorize("Group 4 (red)", "red"),
          ", the most tolerant. Suspected invasive species are shown in ",
          colorize("purple"),
          "."
        ))

        tagList(
          div(
            class = "well flex-row",
            style = "margin-bottom: 1rem;",
            uiOutput(ns("plot_type_ui")),
            conditionalPanel(
              "input.plot_type == 'annual'",
              ns = ns,
              uiOutput(ns("plot_year_ui"))
            ),
            conditionalPanel(
              "input.plot_type == 'trend'",
              ns = ns,
              uiOutput(ns("trend_type_ui"))
            ),
            conditionalPanel(
              "input.plot_type == 'trend'",
              ns = ns,
              uiOutput(ns("trend_param_ui"))
            ),
            conditionalPanel(
              "input.plot_type == 'macro'",
              ns = ns,
              uiOutput(ns("macro_type_ui"))
            ),
          ),
          div(
            id = "baseline-plot-container",
            uiOutput(ns("stn_title_ui")),
            conditionalPanel(
              "input.plot_type == 'annual'",
              ns = ns,
              plotlyOutput(ns("annual_plot")),
              div(class = "plot-caption", annual_plot_caption)
            ),
            conditionalPanel(
              "input.plot_type == 'trend'",
              ns = ns,
              plotlyOutput(ns("trend_plot")),
              div(class = "plot-caption", textOutput(ns("trend_plot_caption")))
            ),
            conditionalPanel(
              "input.plot_type == 'macro'",
              ns = ns,
              plotlyOutput(ns("macro_plot"), height = "500px"),
              div(class = "plot-caption", macro_plot_caption)
            ),
            conditionalPanel(
              "input.plot_type == 'ribbon'",
              ns = ns,
              uiOutput(ns("ribbon_plot_ui")),
              div(class = "plot-caption", ribbon_plot_caption)
            ),
            div(class = "plot-caption", htmlOutput(ns("plot_caption_text"))),
          ),
          div(
            style = "display: flex; flex-direction: row-reverse;",
            uiOutput(ns("plot_dl_btn"))
          ),
          accordion(
            accordion_panel(
              title = "Selected data summary",
              style = "background-color: rgba(0, 0, 0, 0.025);",
              div(
                style = "overflow: auto;",
                tableOutput(ns("stn_summary_tbl"))
              )
            )
          ),
          accordion(
            accordion_panel(
              title = "View/download baseline data",
              class = "btn-primary",
              uiOutput(ns("stn_data_ui"))
            ),
            open = FALSE
          ),
          includeMarkdown("md/baseline_info.md")
        )
      })

      # Plot options -----------------------------------------------------------

      output$trend_plot_caption <- renderText({
        paste(
          switch(
            req(input$trend_type),
            "scatter" = "All observations for the selected parameter are shown above.",
            "month" = "Measurements from each month across all years are summarized using boxplots, which illustrate the median value (solid central bar), mean value (dashed central bar), Q1-Q3 interquartile range (main box) and full value range (whiskers). Individual observations are overlaid as points.",
            "year" = "Measurements from each year are summarized using boxplots, which illustrate the median value, mean value, interquartile range (main box), and full value range (whiskers). Individual observations are overlaid as points."
          ),
          "Interpretive ranges are illustrated to contextualize the observations."
        )
      })

      output$plot_type_ui <- renderUI({
        id <- "plot_type"
        choices <- plot_type_choices()
        selected <- first_truthy(
          intersect(isolate(input[[id]]), choices),
          first(choices)
        )

        radioGroupButtons(
          inputId = ns(id),
          label = "Plot type",
          size = "sm",
          choices = choices,
          selected = selected
        )
      })

      output$plot_year_ui <- renderUI({
        id <- "plot_year"
        # choices <- req(rv$stn_years)
        choices <- stn_years()
        selected <- first_truthy(
          intersect(isolate(input[[id]]), choices),
          last(choices)
        )

        radioGroupButtons(
          inputId = ns(id),
          label = "Year",
          size = "sm",
          choices = choices,
          selected = selected
        )
      })

      output$trend_type_ui <- renderUI({
        id <- "trend_type"
        choices <- list(
          "None" = "scatter",
          "Month" = "month",
          "Year" = "year"
        )

        radioGroupButtons(
          inputId = ns(id),
          label = "Group by",
          size = "sm",
          choices = choices,
          selected = isolate(input[[id]]) %||% first(choices)
        )
      })

      output$trend_param_ui <- renderUI({
        id <- "trend_param"
        choices <- parameter_choices()

        radioGroupButtons(
          inputId = ns(id),
          label = "Parameter",
          size = "sm",
          choices = choices,
          selected = isolate(input[[id]]) %||% first(choices)
        )
      })

      output$macro_type_ui <- renderUI({
        id <- "macro_type"
        choices <- list(
          "Year" = "annual",
          "Date" = "all"
        )

        radioGroupButtons(
          inputId = ns(id),
          label = "Show by",
          size = "sm",
          choices = choices,
          selected = isolate(input[[id]]) %||% first(choices)
        )
      })

      output$stn_title_ui <- renderUI({
        stn <- cur_stn()
        title <- str_to_title(stn$label)
        h2(title, class = "h3", align = "center")
      })

      # Plots ------------------------------------------------------------------

      output$annual_plot <- renderPlotly({
        df <- annual_stn_data()
        plotly_baseline(df) |>
          plotly_a11y(sprintf(
            "Chart of baseline measurements (dissolved oxygen, water and air temperature, transparency, and streamflow) for %s in %s. Values are listed in the 'Selected data summary' and 'View/download baseline data' sections below the chart.",
            cur_stn()$label,
            input$plot_year
          ))
      })

      output$trend_plot <- renderPlotly({
        value_col <- req(input$trend_param)
        type <- req(input$trend_type)
        df <- req(rv$stn_data)

        param_name <- names(parameter_choices())[
          parameter_choices() == value_col
        ]
        plotly_baseline_trend(df, value_col, type) |>
          plotly_a11y(sprintf(
            "%s chart of %s over time for %s%s. Individual values are listed in the 'View/download baseline data' section below the chart.",
            switch(type, scatter = "Line", "Box plot"),
            param_name,
            cur_stn()$label,
            switch(
              type,
              month = ", grouped by month",
              year = ", grouped by year",
              ""
            )
          ))
      })

      output$macro_plot <- renderPlotly({
        stn <- cur_stn()
        type <- req(input$macro_type)

        plotly_macros(stn$station_id, type) |>
          plotly_a11y(sprintf(
            "Heatmap showing which macroinvertebrate species groups were present or absent at %s on each %s sampled.",
            stn$label,
            if (type == "annual") "year" else "date"
          ))
      })

      # height of the ribbon plot changes based on number of params
      output$ribbon_plot_ui <- renderUI({
        params <- parameter_choices()

        plotlyOutput(ns("ribbon_plot"), height = 50 + 20 * length(params))
      })

      output$ribbon_plot <- renderPlotly({
        df <- req(rv$stn_data)

        plotly_baseline_ribbon(df) |>
          plotly_a11y(
            "Heatmap showing which baseline parameters were measured in each month, with darker shading for higher values. Values are listed in the 'View/download baseline data' section."
          )
      })

      # Plot download button ---------------------------------------------------

      # TODO: input$trend_param should use pretty names
      output$plot_dl_btn <- renderUI({
        filename <- paste(
          paste("WAV Stn", cur_stn()$station_id, req(input$plot_type), "plot"),
          switch(
            req(input$plot_type),
            "annual" = req(input$plot_year),
            "trend" = local({
              params <- parameter_choices()
              paste(
                req(input$trend_type),
                names(params[params == req(input$trend_param)]),
                sep = " - "
              )
            }),
            "macro" = req(input$macro_type)
          ),
          sep = " - "
        )

        build_plot_download_btn(
          id = "#baseline-plot-container",
          filename = paste0(str_to_title(filename), ".png")
        )
      })

      # Station data summary ---------------------------------------------------

      output$stn_summary_tbl <- renderTable(
        req(rv$stn_summary_data),
        width = "100%",
        spacing = "xs",
        align = "lcccccc"
      )

      # Baseline data ----------------------------------------------------------

      output$stn_data_ui <- renderUI({
        tagList(
          uiOutput(ns("dt_stn_info_ui")),
          wellPanel(
            div(
              class = "flex-row align-center",
              uiOutput(ns("dt_year_ui")),
              div(
                class = "inline-label",
                radioGroupButtons(
                  inputId = ns("dt_transpose"),
                  label = "Show observations in:",
                  size = "sm",
                  choices = c("Columns", "Rows")
                )
              )
            )
          ),
          p(
            downloadButton(ns("dl_cur_data"), "Download this data"),
            downloadButton(ns("dl_all_baseline"), "Download all baseline data"),
          ),
          dataTableOutput(ns("dt")),
          accordion(
            id = ns("baseline_dt_extra"),
            accordion_panel(
              title = "Data validation",
              value = "validation",
              flag_legend(),
              dataTableOutput(ns("flags_dt"))
            ),
            accordion_panel(
              title = "Column definitions",
              value = "columns",
              baseline_table_legend(),
              baseline_glossary()
            ),
            open = FALSE
          )
        )
      })

      output$dt_stn_info_ui <- renderUI({
        stn <- cur_stn()
        p(
          strong("Station ID:"),
          HTML(swims_stn_link(stn$station_seq_no, stn$station_id)),
          br(),
          strong("Station Name:"),
          stn$station_name,
          br(),
          strong("Waterbody:"),
          stn$waterbody
        )
      })

      output$dt_year_ui <- renderUI({
        plot_type <- req(input$plot_type)
        yrs <- stn_years()
        yr_choices <- if (length(yrs) > 1) c(yrs, "All years") else yrs
        selected <- if (plot_type == "annual") {
          req(input$plot_year)
        } else {
          last(yr_choices)
        }
        div(
          class = "inline-label",
          radioGroupButtons(
            inputId = ns("dt_year"),
            label = "Show data for:",
            size = "sm",
            choices = yr_choices,
            selected = selected
          )
        )
      })

      stn_dl_data <- reactive({
        df <- req(rv$stn_data)
        yr <- req(input$dt_year)
        if (yr != "All years") {
          df <- filter(df, year == yr)
        }
        df
      })

      output$dt <- renderDataTable(
        {
          transpose <- req(input$dt_transpose) == "Columns"
          format_baseline_table(stn_dl_data(), transpose)
        },
        server = FALSE
      )

      # validation notes for the station and years in the table
      stn_flags <- reactive({
        fsn <- stn_dl_data()$fieldwork_seq_no
        filter(baseline_flags, fieldwork_seq_no %in% fsn)
      })

      # update data validation accordion panel title with the number of issues found
      observe({
        flags <- stn_flags()
        n <- nrow(flags)

        accordion_panel_update(
          id = "baseline_dt_extra",
          target = "validation",
          title = sprintf(
            "Data validation: %s issue%s",
            n,
            ifelse(n == 1, "", "s")
          )
        )
      })

      output$flags_dt <- renderDataTable(
        format_flag_table(stn_dl_data(), stn_flags()),
        server = FALSE
      )

      ## Download handlers -----------------------------------------------------

      output$dl_cur_data <- downloadHandler(
        filename = function() {
          stn <- cur_stn()
          sprintf(
            "WAV Stn %s Baseline Data (%s).csv",
            stn$station_id,
            input$dt_year
          )
        },
        content = function(file) {
          write_download_csv(stn_dl_data(), file)
        }
      )

      output$dl_all_baseline <- downloadHandler(
        filename = "WAV Baseline Data.csv",
        content = function(file) {
          write_download_csv(baseline_data, file)
        }
      )
    }
  )
}

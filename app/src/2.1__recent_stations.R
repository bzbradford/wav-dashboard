## RECENT STATIONS TAB ##

recentStationsUI <- function() {
  ns <- NS("recent-stations")

  tagList(
    p(em(
      "The most recent 5 stations you have selected are shown below. Click 'Select' to re-select any station."
    )),
    uiOutput(ns("table")),
    p(
      actionButton(ns("clear_list"), "Clear list"),
      align = "right",
      style = "margin-top: 1em;"
    ),
  )
}

#' @requires `all_stns`
#' @param main_rv reactive values object from main server session
recentStationsServer <- function(main_rv) {
  moduleServer(
    id = "recent-stations",
    function(input, output, session) {
      ns <- session$ns

      # Reactives --------------------------------------------------------------

      rv <- reactiveValues(
        recent_stns = NULL
      )

      cur_stn <- reactive({
        req(main_rv$cur_stn)
      })

      # Observers --------------------------------------------------------------

      # add new stations to list
      observeEvent(main_rv$cur_stn, {
        cur_id <- cur_stn()$station_id

        if (!(cur_id %in% rv$recent_stns)) {
          new_list <- c(cur_id, rv$recent_stns)
          if (length(new_list) > 5) {
            new_list <- new_list[1:5]
          }
          rv$recent_stns <- new_list
        }
      })

      # clear recents on button press
      observeEvent(input$clear_list, {
        rv$recent_stns <- cur_stn()$station_id
      })

      # Recents table ----------------------------------------------------------

      # icon is decorative; screen readers get the text instead (emoji
      # check/cross marks are announced inconsistently)
      sr_icon <- function(icon, text) {
        sprintf(
          "<span aria-hidden='true'>%s</span><span class='visually-hidden'>%s</span>",
          icon,
          text
        )
      }

      # formatted data for rendering
      recent_stns_table <- reactive({
        ids <- rv$recent_stns
        stn <- cur_stn()

        tibble(station_id = ids) |>
          left_join(all_stns, join_by(station_id)) |>
          mutate(
            arrow = if_else(
              station_id == stn$station_id,
              sr_icon("\u27a4", "Current station"),
              ""
            ),
            action = map2_chr(station_id, station_name, build_stn_select_btn),
            across(
              c(baseline_stn, nutrient_stn, therm_stn),
              ~ if_else(.x, sr_icon("\u2705", "Yes"), sr_icon("\u274c", "No"))
            ),
          ) |>
          select(
            Current = arrow,
            Action = action,
            ID = station_id,
            Name = station_name,
            Baseline = baseline_stn,
            Nutrient = nutrient_stn,
            Thermistor = therm_stn
          )
      })

      # render table. A plain HTML table rather than DT: it's only 5 rows and
      # needs no sorting or paging, and DT destroys and rebuilds its widget on
      # every change (on every station change, for the Current arrow), which
      # flashes an empty table. This swaps the new rows in at once.
      output$table <- renderUI({
        df <- recent_stns_table()
        align <- c(
          Current = "text-center",
          Action = "text-center",
          ID = "text-end",
          Baseline = "text-center",
          Nutrient = "text-center",
          Thermistor = "text-center"
        )
        cell <- function(tag, col, x) {
          tag(class = if (col %in% names(align)) align[[col]], x)
        }
        # ID and Name are plain text; the other columns hold HTML snippets
        is_html <- !names(df) %in% c("ID", "Name")

        div(
          class = "table-responsive",
          tags$table(
            class = "table table-sm align-middle",
            tags$thead(tags$tr(
              lapply(names(df), \(col) {
                cell(tags$th, col, col) |>
                  tagAppendAttributes(scope = "col")
              })
            )),
            tags$tbody(
              lapply(seq_len(nrow(df)), \(i) {
                tags$tr(lapply(seq_along(df), \(j) {
                  x <- as.character(df[[j]][i])
                  cell(tags$td, names(df)[j], if (is_html[j]) HTML(x) else x)
                }))
              })
            )
          )
        )
      })
    }
  )
}

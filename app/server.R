##  MAIN SERVER  ##

server <- function(input, output, session) {
  # Defs ----

  # stations with data from most recent year
  initial_avail_stns <- all_stns |>
    filter(max_fw_year == max(data_years))

  # picks a baseline station from the most recent year
  initial_stn <- initial_avail_stns |>
    filter(baseline_stn == TRUE) |>
    slice_sample() |>
    pull(station_id)

  # Reactives values ----

  rv <- reactiveValues(
    ## rv$init ----
    # becomes FALSE after initial station selection
    init = TRUE,

    ## rv$bookmarking ----
    # enable/disable bookmarking features where station id shown in url
    bookmarking = NULL,

    ## rv$avail_stns ----
    avail_stns = initial_avail_stns,

    ## rv$initial_stn ----
    initial_stn = NULL,

    ## rv$stn_list ----
    stn_list = list(),

    ## rv$cur_stn ----
    # single row data frame with station info for currently selected station
    cur_stn = NULL
  )

  observe({
    stns <- rv$avail_stns
    rv$stn_list <- if (any(is.null(stns), nrow(stns) == 0)) {
      list()
    } else {
      all_stn_list[all_stn_list %in% stns$station_id]
    }
  })

  # set cur_stn based on input$station
  observeEvent(input$station, {
    rv$cur_stn <- filter(all_pts, station_id == req(input$station))
  })

  ## show_stn_on_map() ----
  # The station selector lists every station, but the map and station lists
  # only show stations matching the map filters. Widen the filters (all station
  # types, ANY year, plus the station's most recent year) so `id` is included.
  show_stn_on_map <- function(id) {
    stn <- filter(all_stns, station_id == id)
    years <- isolate(input$`map-stn_years`)
    if (is.null(years)) {
      years <- stn_year_choices[1:4] # map inputs not initialized yet
    }
    new_years <- union(
      years,
      max(c(as.character(stn$max_fw_year), last(stn_year_choices)))
    )
    updateCheckboxGroupInput(
      inputId = "map-stn_types",
      selected = unlist(stn_type_choices)
    )
    updateCheckboxGroupInput(inputId = "map-stn_years", selected = new_years)
    updateRadioButtons(inputId = "map-year_exact_match", selected = FALSE)
  }

  # Event reactives ----

  ## startup => set initial station ----
  # Checks for URL query string, set initial station to random or requested
  observeEvent(TRUE, once = TRUE, {
    # check for a url query
    id <- parseQueryString(session$clientData$url_search)[["stn"]]

    if (is.null(id)) {
      rv$bookmarking <- FALSE
      rv$initial_stn <- initial_stn
      return()
    }

    rv$bookmarking <- TRUE

    opts <- if (id %in% all_stns$station_id) {
      selected <- id
      stn_name <- all_stns[all_stns$station_id == selected, ]$station_name
      rv$initial_stn <- selected

      # if the station has no data in the default map years it isn't in the
      # filtered station list, so expand the filters to include it
      if (!(selected %in% initial_avail_stns$station_id)) {
        show_stn_on_map(selected)
      }

      list(
        msg = sprintf(
          "Dashboard loaded with station '%s: %s' selected.",
          id,
          stn_name
        ),
        type = "ok"
      )
    } else {
      rv$initial_stn <- initial_stn
      list(
        msg = sprintf(
          "Station ID specified in URL ('?stn=%s') does not match a station in our list. Loading random station instead.",
          id # BUG FIX: was `query`, an undefined variable, so this notice errored
        ),
        type = "error"
      )
    }

    output$notice <- build_notice_ui(opts$msg, opts$type)

    delay(10000, {
      output$notice <- NULL
    })
  })

  ## stn_list => update selected station ----
  # The selector always lists every station so any station can be searched
  # for. When the map filters change and hide the current station, move to the
  # geographically nearest station that is still shown.
  observeEvent(rv$stn_list, ignoreInit = TRUE, {
    stations <- rv$stn_list
    req(length(stations) > 0)

    # on load, fill the selector and pick the initial station (from URL or
    # random), once the map filters include it (see startup)
    if (rv$init) {
      selected <- req(rv$initial_stn)
      req(selected %in% stations)
      rv$init <- FALSE
      # shiny suggests server-side selectize for lists over 1000, but filling
      # this one takes about 0.1 s, and with server-side the other
      # updateSelectInput() calls couldn't select a station by ID alone
      suppressWarnings(updateSelectInput(
        inputId = "station",
        choices = all_stn_list,
        selected = selected
      ))
      return()
    }

    cur_stn <- rv$cur_stn
    req(!(input$station %in% stations))
    selected <- if (!is.null(cur_stn)) {
      avail_pts <- all_pts |> filter(station_id %in% stations)
      avail_pts[st_nearest_feature(cur_stn, avail_pts), ]$station_id
    } else {
      stations[[sample(seq_along(stations), 1)]]
    }
    updateSelectInput(inputId = "station", selected = selected)
  })

  ## station => widen map filters ----
  # a station picked from the selector may be hidden by the map filters
  observeEvent(input$station, {
    id <- input$station
    req(!rv$init, id, !(id %in% rv$stn_list))
    show_stn_on_map(id)
  })

  ## cur_stn => announce to screen readers ----
  # visual users see the map/plots update; screen reader users get a polite
  # status message (WCAG 4.1.3 Status Messages)
  observeEvent(rv$cur_stn, {
    stn <- req(rv$cur_stn)
    session$sendCustomMessage(
      "announce",
      paste("Selected station", stn$label)
    )
  })

  ## cur_stn & bookmarking => update URL ----
  # Set URL and page title when bookmarking enabled
  observeEvent(list(rv$cur_stn, rv$bookmarking), {
    opt <- rv$bookmarking
    req(!is.null(opt))
    if (opt) {
      stn <- rv$cur_stn
      set_page_url(stn$station_id)
      set_page_title(stn$label)
    } else {
      set_page_url(NULL)
      set_page_title(NULL)
    }
  })

  # Button handlers ----

  ## next_stn => Next station button ----
  # go to the next station east
  observeEvent(input$next_stn, {
    stn_list <- rv$stn_list
    req(length(stn_list) > 0)

    avail_stns <- rv$avail_stns
    cur_stn <- rv$cur_stn
    avail_pts <- filter(all_pts, station_id %in% avail_stns$station_id)
    stns_east <- filter(avail_pts, longitude > cur_stn$longitude)

    if (nrow(stns_east) == 0) {
      # circle back around
      selected <- avail_pts |>
        filter(longitude == min(longitude)) |>
        pull(station_id)
    } else {
      # pick the next easterly station
      selected <- stns_east |>
        slice(st_nearest_feature(cur_stn, stns_east)) |>
        pull(station_id)
    }

    updateSelectInput(inputId = "station", selected = selected)
  })

  ## prev_stn => Prev station button ----
  # go to the next station west
  observeEvent(input$prev_stn, {
    stn_list <- rv$stn_list
    req(length(stn_list) > 0)

    avail_stns <- rv$avail_stns
    cur_stn <- rv$cur_stn
    avail_pts <- filter(all_pts, station_id %in% avail_stns$station_id)
    stns_west <- filter(avail_pts, longitude < cur_stn$longitude)

    if (nrow(stns_west) == 0) {
      # circle back around
      selected <- avail_pts |>
        filter(longitude == max(longitude)) |>
        pull(station_id)
    } else {
      selected <- stns_west |>
        slice(st_nearest_feature(cur_stn, stns_west)) |>
        pull(station_id)
    }

    updateSelectInput(inputId = "station", selected = selected)
  })

  ## rnd_stn => Random station button ----
  # select a random station
  observeEvent(input$rnd_stn, {
    stn_list <- rv$stn_list
    req(length(stn_list) > 0)

    stn_id <- stn_list[sample(seq_along(stn_list), 1)]

    updateSelectInput(inputId = "station", selected = stn_id)
  })

  ## bookmarking => toggle state ----
  observeEvent(input$bookmarking, {
    rv$bookmarking <- !rv$bookmarking
  })

  ## recent_stn => select a recent station ----
  # see 'recent_stations.R'. The station => widen map filters observer makes
  # sure it shows up on the map.
  observeEvent(input$recent_stn, {
    id <- input$recent_stn
    stn <- all_stns |> filter(station_id == id)
    updateSelectInput(inputId = "station", selected = id)
    leafletProxy("map-map") |>
      setView(
        lat = stn$latitude,
        lng = stn$longitude,
        zoom = 10
      )
  })

  # Rendered UIs ----

  ## bookmark_btn ----
  # enable/disable URL and title to show current station. The button is static
  # in ui.R and only its state is toggled here, so keyboard focus is not lost
  # by re-rendering it (WCAG 2.4.3), and aria-pressed conveys the state (4.1.2)
  observeEvent(rv$bookmarking, {
    on <- isTRUE(rv$bookmarking)
    runjs(sprintf(
      "(function(b){ b.classList.toggle('stn-btn-active', %1$s); b.setAttribute('aria-pressed', '%1$s'); b.title = %2$s; })(document.getElementById('bookmarking'))",
      tolower(on),
      jsonlite::toJSON(
        if (on) {
          "Disable showing station in URL and page title"
        } else {
          "Show station in URL and page title so you can share or bookmark this page"
        },
        auto_unbox = TRUE
      )
    ))
  })

  # Module servers ----

  mapServer(rv, session)

  recentStationsServer(rv)
  stationInfoServer(rv)
  stationListServer(rv)

  baselineDataServer(rv)
  nutrientDataServer(rv)
  thermistorDataServer(rv)
  watershedInfoServer(rv)
  stnReportServer(rv)
}

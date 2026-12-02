### Watershed & Landscape Info Tab ###

# Functions ---------------------------------------------------------------

build_watershed_info <- function(stn) {
  stn_link <- swims_stn_link(stn$station_seq_no, "View on SWIMS")
  maps_link <- str_glue(
    "<a href='https://www.google.com/maps/search/?api=1&query={stn$latitude}+{stn$longitude}' target='_blank'>View on Google Maps</a>"
  )
  wbic_link <- str_glue(
    "<a href='https://apps.dnr.wi.gov/water/waterDetail.aspx?WBIC={stn$wbic}' target='_blank'>Learn more at the DNR's Water Data page</a>"
  )
  ws_link <- str_glue(
    "<a href='https://apps.dnr.wi.gov/Water/watershedDetail.aspx?code={stn$dnr_watershed_code}' target='_blank'>Learn more at the DNR's Watershed Detail page</a>"
  )
  # usgs_huc8_link <- glue("<a href='https://water.usgs.gov/lookup/getwatershed?{stn$huc8}' target='_blank'>USGS water resources links for this sub-basin</a>")

  HTML(paste(
    str_glue("<b>Station name:</b> {stn$station_name}"),
    str_glue("<b>Station ID:</b> {stn$station_id} | {stn_link}"),
    str_glue(
      "<b>Coordinates:</b> {stn$latitude}, {stn$longitude} | {maps_link}"
    ),
    str_glue(
      "<b>Waterbody:</b> {stn$waterbody} (WBIC: {stn$wbic}) | {wbic_link}"
    ),
    str_glue("<b>HUC12 sub-watershed:</b> {stn$sub_watershed} ({stn$huc12})"),
    str_glue("<b>HUC10 watershed:</b> {stn$watershed} ({stn$huc10})"),
    str_glue(
      "<b>DNR watershed:</b> {stn$dnr_watershed_name} ({stn$dnr_watershed_code}) | {ws_link}"
    ),
    str_glue("<b>HUC8 sub-basin:</b> {stn$sub_basin} ({stn$huc8})"),
    str_glue("<b>Major basin:</b> {stn$major_basin}"),
    str_glue("<b>County name:</b> {stn$county_name} County"),
    str_glue("<b>DNR region:</b> {stn$dnr_region}"),
    sep = "<br>"
  ))
}


# Static UI ---------------------------------------------------------------

watershedInfoUI <- function() {
  ns <- NS("watershed")

  links <- list(
    nlcd = HTML(
      "<a href='https://www.usgs.gov/centers/eros/science/national-land-cover-database' target='_blank'>2021 USGS National Land Cover Database</a>"
    ),
    nlcd_classes = HTML(
      "<a href='https://www.mrlc.gov/data/legends/national-land-cover-database-class-legend-and-description' target='_blank'>NLCD land cover class legend and descriptions</a>"
    )
  )

  div(
    class = "data-tab",
    h2("Watersheds", class = "h3"),
    p(
      strong("What is a watershed?"),
      "NOAA defines a watershed as an area of land that channels rainfall, snowmelt, and runoff into a common body of water. The term \"watershed\" is often used interchangeably with \"drainage basin,\" which may make the concept easier to visualize. A watershed can encompass a small area of land that drains into a trickling creek. It can encompass multiple states in the Midwest, all draining into the Mississippi River. Or it can encompass multiple countries draining into the Atlantic Ocean. No matter where you are standing or sitting right now, you are in a watershed."
    ),
    p(
      HTML(
        "In the US, watersheds are divided into successively smaller areas called <em>hydrological units</em> and given a numerical designation called a <em>hydrological unit code</em> (HUC). These HUCs have a specific number of digits for each level of division. For example, Wisconsin is divided into 52 <em>sub-basins</em> (8 digit HUC), 372 <em>watersheds</em> (10 digit HUC), and 1,808 <em>sub-watersheds</em> (12 digit HUC). In Wisconsin the DNR has its own numbering system for watersheds (roughly equivalent to HUC10 scale); see the entry in the table below for links to the DNR's information pages for each watershed. Use the layers menu (upper right) in the map above or"
      ),
      strong(a(
        href = "#map",
        onclick = "Shiny.setInputValue('map-show_watersheds', true, {priority: 'event'})",
        "show watershed boundaries on the map"
      )),
      "to explore them yourself."
    ),
    uiOutput(ns("watershed_info_ui")),
    h3("Landscape composition", class = "h4"),
    p(
      "Landscape composition, defined here as the percent of a given watershed represented by one of several different types of developed, cultivated, or natural landcover classes, can have a significant impact on water quality. Water quality may be impaired in landscapes with high fractions of cultivated crops or developed land, while water quality may be improved where wetlands or forests dominate. Landcover data displayed below is derived from the ",
      links$nlcd,
      ". The watershed is automatically determined based on the current WAV station selected above. Use the buttons below to change the watershed scale from smaller (HUC12) to larger (HUC8). See the ",
      links$nlcd_classes,
      " for specific definitions of each land cover class."
    ),
    div(
      class = "well year-btns inline-label",
      radioGroupButtons(
        inputId = ns("scale"),
        label = "Landscape scale:",
        choices = list(
          "Sub-watershed (HUC12)" = 12,
          "Watershed (HUC10)" = 10,
          "Sub-basin (HUC8)" = 8
        ),
        selected = 12
      )
    ),
    div(
      id = "landscape-plot-container",
      uiOutput(ns("pie_chart_ui")),
      uiOutput(ns("diff_plot_ui")),
    ),
    div(
      style = "display: flex; flex-direction: row-reverse;",
      uiOutput(ns("plot_dl_btn"))
    ),
  )
}


# Server ------------------------------------------------------------------

#' Requires global variable `landscape_data`
#' @param main_rv reactive values object from main server session
watershedInfoServer <- function(main_rv) {
  moduleServer(
    id = "watershed",
    function(input, output, session) {
      ns <- session$ns

      # Reactives --------------------------------------------------------------

      ## cur_stn ----
      cur_stn <- reactive({
        req(main_rv$cur_stn)
      })

      huc_scale <- reactive({
        as.numeric(req(input$scale))
      })

      ## selected_data ----
      selected_data <- reactive({
        stn <- cur_stn()
        col <- paste0("huc", huc_scale())

        landscape_data |>
          filter(huc == stn[[col]]) |>
          arrange(class_name) |>
          droplevels()
      })

      ## mean_data ----
      mean_data <- reactive({
        mean_landscape |>
          filter(huc_level == huc_scale())
      })

      ## selected_name ----
      selected_name <- reactive({
        stn <- cur_stn()
        recode_values(
          huc_scale(),
          8 ~ paste(stn$sub_basin, "sub-basin"),
          10 ~ paste(stn$watershed, "watershed"),
          12 ~ paste(stn$sub_watershed, "sub-watershed")
        )
      })

      ## mean_name ----
      mean_name <- reactive({
        recode_values(
          huc_scale(),
          8 ~ "All Wisconsin sub-basins",
          10 ~ "All Wisconsin watersheds",
          12 ~ "All Wisconsin sub-watersheds"
        )
      })

      # Interface ---------------------------------------------------------------

      ## watershed_info_ui ----
      output$watershed_info_ui <- renderUI({
        wellPanel(
          h3(
            "Location and watershed details for selected station:",
            class = "h4",
            style = "margin-top: 0px;"
          ),
          div(
            style = "padding-left: 1em;",
            build_watershed_info(cur_stn())
          )
        )
      })

      ## pie_chart_ui ----
      output$pie_chart_ui <- renderUI({
        tagList(
          div(
            class = "flex-row",
            div(
              class = "pie-container well",
              h4(class = "h5", align = "center", strong(selected_name())),
              plotlyOutput(ns("cur_ws_plot"), height = "300px"),
              div(
                class = "plot-caption",
                "Drainage area:",
                fmt_area(selected_data()$total_area[1])
              )
            ),
            div(
              class = "pie-container well",
              h4(class = "h5", align = "center", strong(mean_name())),
              plotlyOutput(ns("all_ws_plot"), height = "300px"),
              div(
                class = "plot-caption",
                "Average drainage:",
                fmt_area(watershed_sizes[[as.character(huc_scale())]])
              )
            ),
          ),
        )
      })

      ## diff_plot_ui ----
      output$diff_plot_ui <- renderUI({
        tagList(
          wellPanel(
            style = "margin-top: 10px;",
            h4(
              class = "h5",
              align = "center",
              strong("Difference in landscape composition")
            ),
            div(
              align = "center",
              class = "note",
              "Compared to the statewide average shown above, the landscape composition of the",
              strong(selected_name()),
              "differs in each of the following respects:"
            ),
            plotlyOutput(ns("ws_diff_plot"), height = "500px")
          )
        )
      })

      ## plot_export_ui ----
      output$plot_dl_btn <- renderUI({
        build_plot_download_btn(
          id = "#landscape-plot-container",
          filename = sprintf("Landscape composition - %s.png", selected_name())
        )
      })

      # Plots ------------------------------------------------------------------

      ## cur_ws_plot ----
      output$cur_ws_plot <- renderPlotly({
        df <- selected_data()
        plotly_landscape_pie(df) |>
          plotly_a11y(paste0(
            "Pie chart of land cover in the ",
            selected_name(),
            ": ",
            paste0(
              df$class_name,
              " ",
              scales::percent(df$pct_area, .1),
              collapse = ", "
            ),
            "."
          ))
      })

      ## all_ws_plot ----
      output$all_ws_plot <- renderPlotly({
        df <- mean_data()
        plotly_landscape_pie(df) |>
          plotly_a11y(paste0(
            "Pie chart of average land cover across ",
            tolower(mean_name()),
            ": ",
            paste0(
              df$class_name,
              " ",
              scales::percent(df$pct_area, .1),
              collapse = ", "
            ),
            "."
          ))
      })

      ## ws_diff_plot ----
      # shows a barplot of the difference between the current watershed and the state average
      output$ws_diff_plot <- renderPlotly({
        plotly_landscape_diff(mean_data(), selected_data()) |>
          plotly_a11y(paste(
            "Bar chart of how land cover in the",
            selected_name(),
            "differs from the statewide average. The same percentages are given in the two pie charts above."
          ))
      })
    }
  )
}

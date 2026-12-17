library(shiny)
library(leaflet)
source("paths.R", local = TRUE)
source("explorer.R", local = TRUE)
source("table.R", local = TRUE)
source("census.R", local = TRUE)
source("comparison.R", local = TRUE)
source("observations.R", local = TRUE)
source("distance.R", local = TRUE)
source("comparison-ui.R", local = TRUE)
options(shiny.sanitize.errors = TRUE)

if (!file.exists(map_file)) stop("Prepare local data first with code/03_prep-app.R.")
data_map <- readRDS(map_file)
census <- read_metrics()
metrics <- census$metrics
comparison <- read_comparison()
observations <- read_observations()
members <- split(rep(seq_along(data_map$memberships), lengths(data_map$memberships)),
                 unlist(data_map$memberships, use.names = FALSE))
records <- data_map$records
codes <- make_codes(records, data_map$dictionary)
location <- data_map$location
table_records <- if (is.null(observations)) records else {
  cbind(records, observation_fields(observations, location))
}
inside <- lengths(data_map$memberships)[location] > 0L
coverage_label <- c("Outside inventory", "Inside inventory")
codes$coverage <- list(labels = coverage_label, index = as.integer(inside) + 1L,
                       colors = c("#b44121", "#005d79"))
layers <- list(inventory = data_map$polygons, elk = data_map$wildlife$elk$lines,
               deer = data_map$wildlife$deer$lines, elkArea = census$elk %||% data_map$wildlife$elk$areas,
               deerArea = census$deer %||% data_map$wildlife$deer$areas)
field_choices <- setNames(names(fields), fields)
filter_control <- function(field) {
  labels <- codes[[field]]$labels
  selectizeInput(paste0("filter_", field), fields[[field]],
                 choices = setNames(seq_along(labels), labels), multiple = TRUE,
                 options = list(placeholder = "All values", plugins = list("remove_button")))
}
button <- function(id, label, ...) tags$button(id = id, type = "button", label, ...)

ui <- fluidPage(
  tags$head(
    tags$title("Field atlas | Archaeology & migration"),
    tags$meta("http-equiv" = "Content-Security-Policy",
              content = paste("default-src 'self'; img-src 'self' data: blob:;",
                              "style-src 'self' 'unsafe-inline'; font-src 'self' data:;",
                              "script-src 'self' 'unsafe-inline' 'unsafe-eval';",
                              "connect-src 'self' ws://127.0.0.1:* ws://localhost:*;",
                              "object-src 'none'; base-uri 'self'")),
    tags$link(rel = "stylesheet", href = "atlas.css"),
    tags$link(rel = "stylesheet", href = "comparison.css"),
    tags$script(src = "atlas.js?v=6")
  ),
  tags$header(
    button("sidebarToggle", "\u2630", title = "Show or hide controls", "aria-label" = "Show or hide controls"),
    div(class = "brand", tags$strong("Field atlas"), span("Archaeology & migration")),
    div(class = "counts", uiOutput("counts", inline = TRUE)),
    if (!is.null(comparison)) button("compareToggle", "Compare", "aria-expanded" = "false",
                                     "aria-controls" = "comparison"),
    button("tableToggle", "Records", "aria-expanded" = "false")
  ),
  tags$main(
    tags$aside(
      tags$section(
        tags$h2("Display"),
        selectInput("color", "Color observations by", c("Inventory coverage" = "coverage",
                    if (!is.null(observations)) setNames(names(migration_colors), migration_colors),
                    field_choices),
                    selectize = FALSE),
        radioButtons("mode", NULL, c("Records" = "records", "Coordinates" = "pairs"), inline = TRUE),
        uiOutput("modeNote"),
        div(class = "layerGrid",
            checkboxInput("relief", "Hillshade", TRUE), checkboxInput("points", "Observations", TRUE),
            checkboxInput("inventory", "Census areas", TRUE), checkboxInput("elk", "Elk lines"),
            checkboxInput("deer", "Mule deer lines"),
            if (!is.null(layers$elkArea)) checkboxInput("elkArea", "Elk areas"),
            if (!is.null(layers$deerArea)) checkboxInput("deerArea", "Mule deer areas"))
      ),
      if (!is.null(observations)) migration_controls(),
      if (!is.null(metrics)) census_ui(),
      tags$section(
        tags$h2("Geography"),
        selectInput("coverage", NULL, c("All observations" = "all", "Inside inventory" = "inside",
                                       "Outside inventory" = "outside"), selectize = FALSE),
        div(class = "rowTools", actionButton("useView", "Select view"),
            actionButton("clearGeo", "Clear geography")),
        uiOutput("selectionNote")
      ),
      tags$section(
        div(class = "rowTools", tags$h2("Attributes"), actionButton("reset", "Clear filters")),
        tags$p("Any selected value within a field. All active fields must match."),
        lapply(head(names(fields), 3), filter_control),
        filter_control("UTMt"),
        tags$details(tags$summary("More filters"), lapply(setdiff(names(fields), c("CL","EL","MAT","UTMt")), filter_control))
      )
    ),
    div(class = "workspace",
        div(class = "stage",
            leafletOutput("map", height = "100%"),
            div(class = "tools", button("home", "All observations"), button("fit", "Fit results"),
                button("fitLines", "Fit routes", hidden = NA),
                uiOutput("rangeNotice", inline = TRUE)),
            tags$details(class = "legend", open = NA, tags$summary("Map legend"),
                         if (!is.null(metrics)) uiOutput("areaLegend"),
                         tags$strong("Observation composition"),
                         uiOutput("composition")),
            uiOutput("detail"),
            div(class = "credit", "Local DEM \u00b7 display hillshade")),
        table_ui(table_records, !is.null(metrics)),
        if (!is.null(comparison)) comparison_ui())
  )
)

server <- function(input, output, session) {
  selection <- reactiveVal(NULL)
  focus <- reactiveVal(NULL)
  marked <- reactiveVal(NULL)
  areas <- reactive({
    if (is.null(metrics)) return(seq_len(nrow(data_map$inventory)))
    filter_census(metrics, input)
  })
  area_style <- reactive(census_scale(metrics, input$areaColor %||% "category"))
  area_sort <- reactiveVal(list(field = NULL, desc = FALSE))
  output$areaCount <- renderText(paste(length(areas()), "of", nrow(metrics)))
  output$areaLegend <- renderUI({
    req(input$inventory, input$areaColor)
    census_legend(area_style(), input$areaColor)
  })
  output$areaRows <- renderUI({
    census_table(metrics, data_map$inventory, areas(), area_sort(), selection()$key)
  })
  observeEvent(input$areaSort, {
    n <- input$areaSort
    req(n %in% c(names(metrics), names(data_map$inventory)))
    old <- area_sort()
    area_sort(list(field = n, desc = identical(n, old$field) && !old$desc))
  })
  observeEvent(input$resetAreas, {
    updateSelectizeInput(session, "categories", selected = character())
    for (n in c("pctMin", "pctMax", "distMin", "distMax")) {
      updateNumericInput(session, n, value = NA_real_)
    }
  })
  area_records <- reactive(area_mask(areas(), members, location))
  attribute_filters <- reactive({
    filters <- lapply(names(fields), function(n) as.integer(input[[paste0("filter_", n)]]))
    names(filters) <- names(fields)
    filters
  })
  if (!is.null(comparison)) {
    compare <- comparison_server(input, output, session, areas, attribute_filters)
  }
  map_species <- reactive(input$mapSpecies %||% "elk")
  map_migration <- reactive({
    migration_mask(observations[[map_species()]], input$mapHit %||% "all",
                   input$mapDistance %||% "line_m", input$mapLo, input$mapHi)
  })
  observeEvent(input$resetMigration, {
    updateSelectInput(session, "mapHit", selected = "all")
    updateNumericInput(session, "mapLo", value = NA_real_)
    updateNumericInput(session, "mapHi", value = NA_real_)
    marked(NULL)
  })
  output$migrationStatus <- renderUI({
    req(!is.null(observations))
    if (isTRUE(is.finite(input$mapLo)) || isTRUE(is.finite(input$mapHi))) {
      if (isTRUE(input$mapLo > input$mapHi)) return(tags$p("Minimum exceeds maximum. Check the distance filter."))
      tags$p(class = "compareAlert", "Distance filter active \u00b7 ",
             names(distance_choices)[distance_choices == input$mapDistance], " (m)")
    }
  })
  observeEvent(input$highlightDistance, {
    snapshot <- compare$distance$highlight()
    marked(snapshot)
    if (!isTRUE(input$points)) updateCheckboxInput(session, "points", value = TRUE)
    session$sendCustomMessage("returnMap", TRUE)
  })
  observeEvent(input$clearHighlight, marked(NULL))
  selected <- reactive({
    rows <- matching_rows(codes, attribute_filters(), inside, input$coverage %||% "all", selection()$keep)
    if (isTRUE(input$restrictAreas)) rows <- rows[area_records()[rows]]
    if (!is.null(observations)) rows <- rows[map_migration()[location[rows]]]
    rows
  })
  output$rangeNotice <- renderUI({
    mark <- marked()
    if (is.null(mark)) return(NULL)
    n <- sum(selected() %in% mark$rows)
    tags$button(type = "button", id = "clearRange", title = mark$label,
                paste(count_text(n), "records highlighted \u00b7 Clear \u00d7"))
  })
  paint <- reactive({
    field <- input$color %||% "coverage"
    code <- if (field %in% names(migration_colors)) {
      migration_scale(observations, map_species(), field, location)
    } else codes[[field]]
    rows <- selected()
    style <- point_style(location[rows], code$index[rows], identical(input$mode, "pairs"))
    list(code = code, style = style)
  })
  output$counts <- renderUI({
    rows <- selected()
    tagList(strong(count_text(length(rows))), " records", span(" / "),
            strong(count_text(length(unique(location[rows])))), " coordinates")
  })
  output$modeNote <- renderUI({
    if (identical(input$mode, "pairs")) {
      tags$p("One mark per exact EAST / NORTH pair. A purple ring shows mixed values.")
    } else tags$p("One mark per record. Click overlapping marks to step through records.")
  })
  output$composition <- renderUI({
    group <- paint()$code
    if (!length(selected())) return(tags$p("No matching records. Check geography and filters."))
    if (!is.null(group$stops)) return(migration_legend(group))
    n <- tabulate(group$index[selected()], length(group$labels))
    tagList(tags$p(group$title %||% (if (input$color == "coverage") "Inventory coverage" else fields[[input$color]]),
                   " \u00b7 records"),
      lapply(order(n, decreasing = TRUE)[seq_len(sum(n > 0))], function(i) {
        div(class = "legendRow", span(class = "dot", style = paste0("background:", group$colors[i])),
            span(group$labels[i]), strong(count_text(n[i])),
            span(sprintf("%.1f%%", 100 * n[i] / sum(n))))
      }))
  })
  observeEvent(input$reset, {
    for (field in names(fields)) updateSelectizeInput(session, paste0("filter_", field), selected = character())
  })
  observeEvent(input$clearGeo, {
    selection(NULL)
    updateSelectInput(session, "coverage", selected = "all")
    if (!is.null(metrics)) updateCheckboxInput(session, "restrictAreas", value = FALSE)
  })
  observeEvent(input$useView, {
    b <- req(input$map_bounds)
    keep <- with(data_map, lon >= b$west & lon <= b$east & lat >= b$south & lat <= b$north)
    selection(list(keep = keep[location], label = "Selected map extent (fixed)"))
  })
  select_area <- function(key, zoom) {
    key <- as.integer(key)
    req(key %in% areas())
    selection(list(key = key, keep = area_mask(key, members, location), label = "Selected census area"))
    if (!is.null(metrics)) {
      session$sendCustomMessage("areaPopup", list(key = key, zoom = zoom,
        html = census_popup(metrics[key, , drop = FALSE])))
    }
  }
  observeEvent(input$polygon, select_area(input$polygon, FALSE))
  observeEvent(input$releaseArea, {
    if (!is.null(selection()$key)) selection(NULL)
  })
  observeEvent(input$censusRow, {
    updateCheckboxInput(session, "inventory", value = TRUE)
    select_area(input$censusRow, TRUE)
  })
  output$selectionNote <- renderUI({
    s <- selection()
    if (is.null(s)) return(tags$p("Click a census polygon to select it or select the current view."))
    tagList(tags$p(strong(s$label), " \u00b7 ", count_text(sum(s$keep)), " before filters"),
            if (!is.null(s$key)) {
              row <- data_map$inventory[s$key, , drop = FALSE]
              tagList(if (!s$key %in% areas()) tags$p("Selection hidden by area filters. Clear geography to release it."),
                      if (!is.null(metrics)) tags$details(tags$summary("Migration metrics"),
                        attribute_list(setNames(lapply(names(metrics), function(n) {
                          metric_text(n, metrics[[n]][s$key])
                        }), census_labels))),
                      tags$details(open = NA, tags$summary("Inventory attributes"), attribute_list(row)))
            })
  })
  output$map <- renderLeaflet({
    terrain <- data_map$terrain
    terrain$bounds <- list(as.numeric(terrain$bounds[1, ]), as.numeric(terrain$bounds[2, ]))
    leaflet(options = leafletOptions(preferCanvas = TRUE, minZoom = 5, maxZoom = 21,
                                     zoomAnimation = FALSE, attributionControl = FALSE)) |>
      fitBounds(min(data_map$lon), min(data_map$lat), max(data_map$lon), max(data_map$lat)) |>
      addScaleBar(position = "bottomleft", options = scaleBarOptions(imperial = FALSE)) |>
      htmlwidgets::onRender("function(el, x, data) { window.setupAtlas(this, data); }",
                            data = list(terrain = terrain, lon = data_map$lon, lat = data_map$lat))
  })
  # Send large geometry only on first use in this session.
  sent <- character()
  observe({
    req(input$atlasReady)
    visible <- vapply(names(layers), function(n) isTRUE(input[[n]]), logical(1))
    for (n in names(layers)[visible]) {
      if (!n %in% sent && !is.null(layers[[n]])) {
        session$sendCustomMessage("geometry", list(name = n, json = layers[[n]]))
        sent <<- c(sent, n)
      }
    }
    session$sendCustomMessage("visibility", list(show = as.list(visible), relief = input$relief,
      points = input$points, key = selection()$key, areas = I(areas()),
      colors = if (!is.null(metrics)) I(area_style()$colors),
      thematic = !is.null(metrics) && !identical(input$areaColor, "plain")))
  })
  observe({
    req(input$atlasReady)
    p <- paint()
    mark <- marked()
    flagged <- if (!is.null(mark)) {
      matches <- selected() %in% mark$rows
      if (identical(input$mode, "pairs")) p$style$loc %in% location[selected()[matches]] else matches
    }
    session$sendCustomMessage("marks", list(loc = I(p$style$loc), color = I(p$style$color),
                                           palette = I(p$code$colors),
                                           flagged = if (!is.null(mark)) I(flagged)))
  })
  observeEvent(input$point, {
    hits <- selected()[location[selected()] == input$point]
    if (length(hits)) focus(hits[1])
  })
  observeEvent(selected(), {
    if (!is.null(focus()) && !focus() %in% selected()) focus(NULL)
  }, ignoreNULL = FALSE)
  at_focus <- reactive({
    if (is.null(focus())) return(integer())
    selected()[location[selected()] == location[focus()]]
  })
  observeEvent(input$step, {
    if (input$step == "close") return(focus(NULL))
    rows <- at_focus()
    req(length(rows))
    pos <- match(focus(), rows)
    focus(rows[(pos - 1L + as.integer(input$step)) %% length(rows) + 1L])
  })
  observe({
    req(input$atlasReady)
    session$sendCustomMessage("highlight", list(loc = if (length(focus())) location[focus()] else 0L))
  })
  output$detail <- renderUI({
    row <- req(focus())
    hits <- at_focus()
    req(row %in% hits)
    div(class = "cardDetail",
        div(class = "rowTools", strong("At this coordinate"), step_button("close", "\u00d7")),
        div(class = "rowTools", step_button("-1", "Previous"),
            span(match(row, hits), " of ", length(hits)), step_button("1", "Next")),
        tags$p(coverage_label[inside[row] + 1L], " \u00b7 Inventory polygons: ",
               length(data_map$memberships[[location[row]]])),
        if (!is.null(observations)) {
          d <- observations[[map_species()]][location[row], ]
          tags$p(strong(species_names[[map_species()]]), if (d$hit) " inside" else " outside",
                 sprintf(" \u00b7 Line %.1f m \u00b7 Boundary %+.1f m", d$line_m, d$signed_m))
        },
        lapply(c("CL", "EL", "MAT", "UTMt"), function(n) {
          div(tags$b(fields[[n]]), div(codes[[n]]$labels[codes[[n]]$index[row]]))
        }),
        tags$details(tags$summary("All original fields"), attribute_list(records[row, ])))
  })
  table_server(input, output, session, table_records, codes, selected, focus, at_focus)
}

shinyApp(ui, server, options = list(host = "127.0.0.1"))

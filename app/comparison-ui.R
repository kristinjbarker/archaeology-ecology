measures <- c(composition = "Composition (%)", records = "Record count",
              pairs = "Unique locations", record_share = "Records by group (%)",
              pair_share = "Locations by group (%)",
              density = "Records per hectare", locations = "Unique locations / ha",
              presence = "Areas with category (%)")
denominators <- c(
  records = "Each matching record counts once.",
  pairs = "Each original coordinate pair counts once per category. One location may contribute to several categories.",
  record_share = "Read across each row. The denominator is all eligible records in that category.",
  pair_share = "Read across each row. The denominator is all distinct locations in that category. A location may belong to several categories.",
  composition = "Percentage of all matching records in each group, including blank values.",
  density = "Matching records in each category divided by distinct surveyed hectares in that group.",
  locations = "Distinct original coordinate pairs per category divided by surveyed hectares. One pair can have several categories.",
  presence = "Percentage of all eligible census polygons in each group with at least one matching record of that category. Polygons with zero records stay in the denominator."
)
measure_choices <- function(mode, surveyed = TRUE) {
  choices <- measures
  if (mode != "area") choices <- choices[names(choices) != "presence"]
  if (!surveyed) choices <- choices[!names(choices) %in% c("density", "locations")]
  if (!surveyed) choices[c("record_share", "pair_share")] <- c("Records inside (%)", "Locations inside (%)")
  setNames(names(choices), choices)
}

comparison_ui <- function() {
  extended <- !is.null(observations)
  census_condition <- if (extended) "input.compareScope === 'inside'" else "true"
  composition_condition <- if (extended) "input.compareView === 'composition'" else "true"
  area_controls <- paste(census_condition, composition_condition, sep = " && ")
  div(id = "comparison", role = "region", "aria-label" = "Migration comparison",
    div(class = "compareTitle", tags$h2("Migration comparison"),
        button("closeCompare", "Back to map")),
    if (extended) radioButtons("compareView", NULL,
        c("Composition" = "composition", "Distances" = "distance"), inline = TRUE),
    div(class = "compareControls",
      if (extended) selectInput("compareScope", "Data scope",
          c("All observations" = "all", "Within census areas" = "inside",
            "Outside census areas" = "outside"), selectize = FALSE),
      selectInput("compareSpecies", "Species", species_choices, selectize = FALSE),
      selectInput("compareField", "Attribute", field_choices, selectize = FALSE),
      conditionalPanel(composition_condition,
         selectInput("compareMeasure", "Show", measure_choices("point", !extended), selectize = FALSE)),
      if (extended) conditionalPanel("input.compareView === 'distance'",
         selectInput("distanceMetric", "Distance (m)", distance_choices, selectize = FALSE))),
    div(class = "compareOptions",
      conditionalPanel(area_controls,
        selectInput("compareMode", "Compare by",
                    c("Observation location" = "point", "Census area" = "area"), selectize = FALSE)),
      conditionalPanel(paste0(area_controls, " && input.compareMode === 'area'"), class = "compareRule",
        selectInput("compareRule", "Polygon groups",
                    c("Any intersection" = "any", "Coverage cutoff" = "threshold",
                      "Fully inside vs. fully outside" = "full"), selectize = FALSE),
        conditionalPanel("input.compareRule === 'threshold'",
          numericInput("compareCutoff", "Cutoff (%)", 50, min = 0, max = 100, step = 0.1))),
      checkboxInput("compareAttributes", "Apply attribute filters", TRUE),
      conditionalPanel(census_condition, checkboxInput("compareAreas", "Apply census area filters", FALSE))),
    conditionalPanel(composition_condition, uiOutput("compareSummary"), uiOutput("compareChart")),
    if (extended) conditionalPanel("input.compareView === 'distance'", distance_ui()),
    tags$details(class = "compareNotes", tags$summary("How to read these comparisons"),
      tags$p("Choose Within census areas for polygon comparisons and per-hectare rates. Only this scope has surveyed area denominators. Map selections, distance filters, display settings and table searches do not change these comparisons."),
      tags$p("In census mode, a record shared by same-group polygons counts once in totals. For presence, it marks each containing polygon once. Ground and records shared by different eligible groups are reported separately and omitted from the bars."),
      tags$p("In location mode, surveyed hectares are split by mapped footprint. A polygon can have ground in several groups. Its records and hectares are counted once. Boundary points count as inside."),
      tags$p("Blank values are a separate category. Unresolved codes keep their original labels. A zero means no matching records or occurrences. A dash means the measure has no denominator."),
      tags$p("These summaries describe recorded material. They do not estimate the probability or intensity of ancient human use. Outside mapped migration areas, ungulate use remains possible.")))
}

format_ha <- function(x) {
  ifelse(x > 0 & x < 0.01, "<0.01", formatC(x, digits = 2, format = "f", big.mark = ","))
}

group_label <- function(label, color) {
  span(class = "groupLabel", span(class = "dot", style = paste0("background:", color)), label)
}

comparison_table <- function(groups, result, surveyed = TRUE) {
  s <- result$summary
  div(class = "compareScroll",
      tags$table(class = "compareSummary",
        tags$thead(tags$tr(lapply(c("Group", if (surveyed) c("Census areas", "Surveyed ha"), "Records",
                                    "Unique locations", "Blank values"), tags$th))),
        tags$tbody(lapply(seq_len(nrow(s)), function(i) {
          tags$tr(tags$th(group_label(s$group[i], groups$colors[i])),
                  if (surveyed) tags$td(count_text(s$polygons[i])),
                  if (surveyed) tags$td(format_ha(s$hectares[i])),
                  tags$td(count_text(s$records[i])), tags$td(count_text(s$locations[i])),
                  tags$td(count_text(s$blanks[i])))
        }))))
}

percent_measures <- c("composition", "presence", "record_share", "pair_share")
bar_label <- function(x, measure) {
  if (is.na(x)) return("\u2014")
  if (measure %in% c("records", "pairs")) return(count_text(x))
  if (measure %in% percent_measures) {
    if (x > 99.9 && x < 100) return(">99.9%")
    return(if (x > 0 && x < 0.1) "<0.1%" else sprintf("%.1f%%", x))
  }
  if (x > 0 && x < 0.001) return("<0.001")
  formatC(x, format = "f", digits = 3, big.mark = ",")
}

comparison_chart <- function(groups, result, code, measure, field) {
  values <- comparison_values(result, measure)
  total <- rowSums(result$counts)
  # Keep a common category order across panels, including categories that
  # occur only in another group. Retain the zeroes when filters match nothing.
  categories <- order(total, decreasing = TRUE)
  if (any(total > 0)) categories <- categories[total[categories] > 0]
  limit <- if (measure %in% percent_measures) 100 else max(c(0, values), na.rm = TRUE)
  if (limit == 0) limit <- 1
  keys <- seq_along(groups$labels)
  bar <- function(j, i) {
    x <- values[j, i]
    value <- bar_label(x, measure)
    div(class = "compareBar", title = paste(groups$labels[i], code$labels[j], value, sep = " / "),
        if (!is.na(x)) div(class = "barTrack", span(style = sprintf("width:%.5f%%;background:%s",
                                                        100 * x / limit, groups$colors[i]))) else span(),
        span(class = "barValue", value))
  }
  div(class = "compareGraph",
      tags$h3(fields[[field]], " \u00b7 ", measures[[measure]]),
      tags$p(denominators[[measure]], " A dash means no denominator."),
      if (!any(total > 0)) tags$p(class = "compareAlert", "No matching records. Check the filters and polygon groups."),
      div(class = "compareScroll",
        div(class = "barGrid", style = paste0("--groups:", length(keys)),
          div(class = "barHeader", "Category"),
          lapply(keys, function(i) {
            div(class = "barHeader", group_label(groups$labels[i], groups$colors[i]),
                div(class = "barAxis", span("0"), span(bar_label(limit, measure))))
          }),
          lapply(categories, function(j) {
            tagList(div(class = "barName", code$labels[j]), lapply(keys, function(i) bar(j, i)))
          }))))
}

comparison_server <- function(input, output, session, areas, attribute_filters) {
  scope <- reactive(input$compareScope %||% "inside")
  surveyed <- reactive(scope() == "inside")
  mode <- reactive(if (surveyed()) input$compareMode %||% "point" else "point")
  species_options <- reactive({
    if (surveyed() && !identical(input$compareView, "distance")) {
      c(species_choices, "Either species" = "either", "Multispecies" = "multi")
    } else species_choices
  })
  species <- reactive({
    key <- req(input$compareSpecies)
    if (key %in% species_options()) key else "elk"
  })
  observeEvent(species_options(), {
    updateSelectInput(session, "compareSpecies", choices = species_options(), selected = species())
  })
  available <- reactive(measure_choices(mode(), surveyed()))
  observeEvent(available(), {
    choices <- available()
    current <- input$compareMeasure %||% "records"
    updateSelectInput(session, "compareMeasure", choices = choices,
                      selected = if (current %in% choices) current else "composition")
  })
  pool <- reactive(if (isTRUE(input$compareAreas)) areas() else seq_len(nrow(metrics)))
  groups <- reactive({
    by <- mode()
    rule <- input$compareRule %||% "any"
    cutoff <- input$compareCutoff
    if (by == "area" && rule == "threshold") {
      validate(need(length(cutoff) == 1L && is.finite(cutoff) && cutoff > 0 && cutoff <= 100,
                    "Enter a coverage cutoff above 0 and at most 100%."))
    }
    comparison_groups(if (surveyed()) comparison else observations, metrics, pool(),
                      by, species(), rule, cutoff, surveyed())
  })
  active_filters <- reactive({
    if (!isTRUE(input$compareAttributes)) return(list())
    Filter(length, attribute_filters())
  })
  eligible <- reactive({
    mask <- if (surveyed() && isTRUE(input$compareAreas)) area_mask(pool(), members, location)
    matching_rows(codes, active_filters(), inside, scope(), mask)
  })
  result <- reactive({
    comparison_summary(groups(), if (surveyed()) comparison else observations,
                       eligible(), location, codes[[req(input$compareField)]])
  })
  output$compareSummary <- renderUI({
    g <- groups()
    a <- result()
    multi <- species() == "multi"
    note <- if (!surveyed()) {
      "Per-hectare measures require the Within census areas scope."
    } else if (!g$by_area) {
      "Area counts include polygons with surveyed ground in each group. A polygon may span groups."
    } else if (input$compareRule == "full") {
      paste(g$excluded, "partially covered polygons excluded.",
            if (multi) "Each species must fully cover or miss the polygon." else "Outside means no intersection.")
    } else if (input$compareRule == "threshold") {
      paste0("At least ", input$compareCutoff, "% of the polygon qualifies",
             if (multi) " for each species separately." else ".")
    } else {
      "Any intersection includes boundary contact."
    }
    tagList(tags$p(class = "compareScope",
        if (surveyed()) strong(length(pool()), " census areas before grouping") else
          strong(count_text(length(eligible())), " eligible records"), " \u00b7 ",
        if (length(active_filters())) paste("Filtered by", paste(fields[names(active_filters())], collapse = ", "))
        else "All archaeological attributes", " \u00b7 Map selections ignored"),
      comparison_table(g, a, surveyed()),
      tags$p(note, if (multi && g$by_area) " Both species may cover different places.",
             " No mapped overlap does not rule out ungulate use."),
      if (g$conflict_ha > 0 || a$conflict_n > 0) {
        tags$p(class = "compareAlert", "Ground shared by different groups accounts for ",
               format_ha(g$conflict_ha), " ha, ", a$conflict_n, " matching records and ",
               a$conflict_pairs, " locations. These are excluded from group totals.")
      })
  })
  output$compareChart <- renderUI({
    measure <- req(input$compareMeasure)
    if (!measure %in% available()) measure <- "composition"
    field <- req(input$compareField)
    comparison_chart(groups(), result(), codes[[field]], measure, field)
  })
  distance <- if (!is.null(observations)) distance_server(input, output, session, eligible, species, active_filters)
  list(groups = groups, result = result, distance = distance, eligible = eligible, available = available)
}

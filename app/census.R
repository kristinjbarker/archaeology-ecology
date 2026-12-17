# Display and filter cached metrics only. Keys are row positions in the base
# inventory, checked during preparation and bound to the base file's checksum.
census_labels <- c(category = "Mapped overlap", elk_hit = "Intersects elk area",
                   deer_hit = "Intersects mule deer area", elk_pct = "Elk coverage",
                   deer_pct = "Mule deer coverage", either_pct = "Either species",
                   shared_pct = "Shared footprint", elk_area_m = "Elk area distance",
                   deer_area_m = "Mule deer area distance", elk_line_m = "Elk line distance",
                   deer_line_m = "Mule deer line distance")
area_colors <- c("Elk only" = "#bc5517", "Mule deer only" = "#6947ad",
                 "Both species" = "#007b78", "Neither" = "#767e86")
pct_fields <- grep("_pct$", names(census_labels), value = TRUE)
distance_fields <- grep("_m$", names(census_labels), value = TRUE)
metric_choices <- function(fields) setNames(fields, census_labels[fields])

read_metrics <- function() {
  if (!file.exists(census_file)) return(NULL)
  cache <- readRDS(census_file)
  if (!identical(cache$base, unname(tools::md5sum(map_file)))) {
    stop("Census metrics do not match this map snapshot. Check ARCH_MAP_DIR.")
  }
  stopifnot(identical(names(cache$metrics), names(census_labels)),
            nrow(cache$metrics) == nrow(data_map$inventory), !anyNA(cache$metrics))
  cache
}

metric_text <- function(field, x) {
  if (is.logical(x)) return(ifelse(x, "Yes", "No"))
  if (is.character(x)) return(x)
  pct <- field %in% pct_fields
  value <- if (pct) sprintf("%.2f", x) else formatC(x, digits = 1, format = "f", big.mark = ",")
  tiny <- if (pct) 0.01 else 0.1
  value[x > 0 & x < tiny] <- paste0("<", tiny)
  if (pct) value[x > 99.99 & x < 100 - 1e-9] <- ">99.99"
  paste0(value, if (pct) "%" else " m")
}

census_scale <- function(metrics, field) {
  x <- metrics[[field]]
  if (field == "plain") return(list(colors = rep("#006b63", nrow(metrics))))
  if (field == "category") {
    return(list(colors = unname(area_colors[x]), key = area_colors))
  }
  if (is.logical(x)) {
    key <- c("No" = "#767e86", "Yes" = "#007b78")
    return(list(colors = unname(key[as.integer(x) + 1L]), key = key))
  }
  pct <- field %in% pct_fields
  upper <- if (pct) 100 else max(1, ceiling(max(x)))
  stops <- c("#eff3ff", "#9ecae1", "#4292c6", "#08519c", "#08306b")
  if (!pct) stops <- rev(stops)
  ramp <- grDevices::colorRampPalette(stops)(256)
  list(colors = ramp[1L + round(255 * x / upper)], stops = stops,
       ticks = metric_text(field, c(0, upper / 2, upper)))
}

census_legend <- function(scale, field) {
  if (field == "plain") return(NULL)
  div(class = "censusLegend",
      strong("Census areas"), tags$p(census_labels[[field]]),
      if (!is.null(scale$key)) {
        div(class = "swatches", lapply(names(scale$key), function(n) {
          span(span(class = "dot", style = paste0("background:", scale$key[n])), n)
        }))
      } else {
        tagList(div(class = "ramp", style = paste0("background:linear-gradient(to right,",
                                                  paste(scale$stops, collapse = ","), ")")),
                div(class = "rowTools", lapply(scale$ticks, span)))
      },
      tags$p("Mapped 500 m areas only. No overlap does not rule out ungulate use."))
}

census_popup <- function(row) {
  cell <- function(n) tags$td(metric_text(n, row[[n]]))
  species_row <- function(name, key) {
    tags$tr(tags$th(name), lapply(paste0(key, c("_hit", "_pct", "_area_m", "_line_m")), cell))
  }
  as.character(div(class = "censusPopup",
    strong("Census area \u00b7 ", row$category),
    tags$table(tags$thead(tags$tr(lapply(c("Species", "Hit", "Area %", "To area", "To line"), tags$th))),
               tags$tbody(species_row("Elk", "elk"), species_row("Mule deer", "deer"))),
    div("Either species ", strong(metric_text("either_pct", row$either_pct)),
        " \u00b7 Shared footprint ", strong(metric_text("shared_pct", row$shared_pct))),
    tags$small("Hit includes boundary contact. Distances are minimum separations. ",
               "No mapped overlap does not rule out ungulate use."),
    tags$button(type = "button", class = "releaseArea", "Clear polygon selection")))
}

range_ui <- function(id, label, fields, limit = NA_real_) {
  tagList(selectInput(paste0(id, "Field"), label, metric_choices(fields), selectize = FALSE),
          div(class = "rangePair",
              numericInput(paste0(id, "Min"), "Min", NA_real_, min = 0, max = limit, step = NA),
              numericInput(paste0(id, "Max"), "Max", NA_real_, min = 0, max = limit, step = NA)))
}

census_ui <- function() {
  tags$section(class = "censusControls",
    div(class = "rowTools", tags$h2("Census areas"), uiOutput("areaCount", inline = TRUE)),
    selectInput("areaColor", "Color polygons by",
                list("Mapped overlap" = "category", "Uniform" = "plain",
                  "Intersects" = list("Elk" = "elk_hit", "Mule deer" = "deer_hit"),
                  "Coverage (%)" = as.list(metric_choices(pct_fields)),
                  "Minimum distance (m)" = as.list(metric_choices(distance_fields))),
                selectize = FALSE),
    selectizeInput("categories", "Mapped overlap", names(area_colors), multiple = TRUE,
                   options = list(placeholder = "All categories", plugins = list("remove_button"))),
    tags$details(tags$summary("Coverage & distance filters"),
                 tags$p("Bounds are inclusive. Leave either end blank for no limit."),
                 range_ui("pct", "Coverage (%)", pct_fields, 100),
                 range_ui("dist", "Minimum distance (m)", distance_fields)),
    checkboxInput("restrictAreas", "Only observations in matching areas"),
    div(class = "rowTools", button("fitAreas", "Fit areas"),
        actionButton("resetAreas", "Clear area filters")),
    tags$p("Both species can intersect different parts of one census area. Shared footprint counts only their common area."))
}

filter_census <- function(metrics, input) {
  keep <- rep(TRUE, nrow(metrics))
  if (length(input$categories)) keep <- metrics$category %in% input$categories
  for (prefix in c("pct", "dist")) {
    field <- input[[paste0(prefix, "Field")]]
    if (!length(field)) next
    lo <- input[[paste0(prefix, "Min")]]
    hi <- input[[paste0(prefix, "Max")]]
    # Allow for floating-point overlay error at exact bounds such as 100%.
    if (isTRUE(is.finite(lo))) keep <- keep & metrics[[field]] >= lo - 1e-9
    if (isTRUE(is.finite(hi))) keep <- keep & metrics[[field]] <= hi + 1e-9
  }
  which(keep)
}

# Each location can have multiple memberships. A union of matching locations
# yields a single boolean per original observation, even for overlapping areas.
area_mask <- function(keys, members, location) {
  location %in% unlist(members[as.character(keys)], use.names = FALSE)
}

census_table <- function(metrics, inventory, ids, sort, selected) {
  if (!length(ids)) return(tags$p("No matching census areas. Check the area filters."))
  values <- cbind(metrics, inventory)
  headers <- c(census_labels, setNames(names(inventory), names(inventory)))
  if ("YEAR" %in% names(inventory)) headers <- headers[c("YEAR", setdiff(names(headers), "YEAR"))]
  if (!is.null(sort$field)) {
    x <- values[[sort$field]][ids]
    ids <- ids[order(x, decreasing = sort$desc, na.last = TRUE)]
  }
  # The drawer has one row per polygon. Never attach these rows to the CSV.
  columns <- lapply(names(headers), function(n) {
    value <- values[[n]][ids]
    if (n %in% names(census_labels)) value <- metric_text(n, value)
    paste0("<td>", htmltools::htmlEscape(as.character(value)), "</td>")
  })
  body <- paste0('<tr tabindex="0" data-census="', ids, '" class="',
                 ifelse(ids %in% selected, "current", ""), '">',
                 do.call(paste0, columns), "</tr>")
  tags$table(tags$thead(tags$tr(lapply(names(headers), function(n) {
    tags$th(tags$button(type = "button", "data-area-sort" = n, headers[[n]],
                        if (identical(sort$field, n)) if (sort$desc) " \u2193" else " \u2191"))
  }))), tags$tbody(HTML(paste(body, collapse = ""))))
}

distance_ui <- function() {
  div(class = "distancePanel",
      div(class = "distanceChoices",
        selectizeInput("distanceCategories", "Categories", NULL, multiple = TRUE,
                       options = list(placeholder = "Choose categories", plugins = list("remove_button"))),
        selectInput("distancePlotType", "Plot", c("Histogram" = "hist", "Normalized density" = "density",
                    "Cumulative distribution" = "ecdf"), selectize = FALSE),
        selectInput("distanceUnit", "Count", c("Records" = "records", "Unique locations" = "pairs"),
                    selectize = FALSE)),
      div(class = "distanceLimits",
          numericInput("distanceMin", "From (m)", NA_real_),
          numericInput("distanceMax", "To (m)", NA_real_),
          actionButton("centralRange", "Zoom to middle 95%",
                       title = "Use the 2.5th and 97.5th percentiles of all eligible distances"),
          actionButton("resetRange", "Full range"),
          checkboxInput("distanceReference", "All eligible reference", TRUE),
          actionButton("highlightDistance", "Highlight range on map")),
      uiOutput("distanceNote"),
      div(class = "distancePlot", plotOutput("distancePlot", height = "310px")),
      uiOutput("distanceStats"),
      tags$p("The range changes the view only. N and median use the full group. ",
             "Highlighting marks selected categories in this range among visible map results. ",
             "If only the reference is shown, it supplies the highlights."))
}

# Keep each pair once within each category, and independently once in the
# reference. A pair with several categories belongs to each applicable series.
distance_series <- function(rows, location, d, code, categories, pairs, reference) {
  sample_values <- function(ids) {
    loc <- location[ids]
    if (pairs) loc <- unique(loc)
    d[loc]
  }
  all_values <- sample_values(rows)
  index <- code$index[rows]
  values <- lapply(categories, function(i) sample_values(rows[index == i]))
  labels <- code$labels[categories]
  colors <- c("#ad4f17", "#00776c", "#6947ad", "#1766a6", "#bc3766", "#786816")
  if (length(categories) > length(colors)) {
    colors <- grDevices::hcl.colors(length(categories), "Dark 3")
  }
  colors <- colors[seq_along(categories)]
  if (reference) {
    values <- c(list(all_values), values)
    labels <- c("All eligible", labels)
    colors <- c("#394953", colors)
  }
  list(values = values, labels = labels, colors = colors, reference = reference,
       all = all_values, rows = if (length(categories)) rows[index %in% categories] else rows)
}

distance_range <- function(values, marker, lo, hi) {
  span <- range(c(values, marker))
  if (diff(span) == 0) span <- span + c(-1, 1)
  if (isTRUE(is.finite(lo))) span[1] <- lo
  if (isTRUE(is.finite(hi))) span[2] <- hi
  span
}

central_limits <- function(x, signed) {
  bounds <- quantile(x, c(0.025, 0.975), names = FALSE)
  if (diff(bounds) == 0) bounds <- bounds + c(-0.5, 0.5)
  if (!signed) bounds[1] <- max(0, bounds[1])
  c(floor(bounds[1] * 100), ceiling(bounds[2] * 100)) / 100
}

in_range <- function(x, limits) x >= limits[1] & x <= limits[2]

series_stats <- function(series, limits) {
  v <- series$values
  data.frame(n = lengths(v),
             shown = vapply(v, function(x) sum(in_range(x, limits)), integer(1)),
             median = vapply(v, function(x) if (length(x)) median(x) else NA_real_, numeric(1)))
}

# Use a common bandwidth for every category, fitted to the eligible sample.
# Reflection at zero keeps the line-distance density on nonnegative support.
distance_density <- function(x, bw, nonnegative) {
  # The main peak can be only a few metres wide over a many-kilometre
  # extent. Resolve the bandwidth even when the full extent is displayed.
  span <- if (nonnegative) max(x) else diff(range(x))
  n <- min(2^19, max(2048, ceiling(4 * span / bw)))
  if (nonnegative) {
    curve <- stats::density(c(x, -x), bw = bw, from = 0, to = max(x) + 5 * bw, n = n)
  } else {
    curve <- stats::density(x, bw = bw, cut = 5, n = n)
  }
  area <- (sum(curve$y) - sum(curve$y[c(1, n)]) / 2) * diff(curve$x[1:2])
  list(x = curve$x, y = curve$y / area)
}

draw_distances <- function(series, limits, marker, type, signed, densities) {
  old <- par(mar = c(4, 5, 2, 1.2), mgp = c(2.7, 0.7, 0), family = "sans",
             col.axis = "#39575a", col.lab = "#17363a", tcl = -0.22, cex.axis = 0.85)
  on.exit(par(old))
  breaks <- seq(limits[1], limits[2], length.out = 33)
  curves <- if (type == "density") densities else lapply(series$values, function(x) {
    if (!length(x)) return(NULL)
    if (type == "hist") {
      bins <- findInterval(x[in_range(x, limits)], breaks, rightmost.closed = TRUE)
      return(list(x = breaks, y = tabulate(bins, length(breaks) - 1L)))
    }
    # Include the cumulative mass below the viewport. Do not renormalize on zoom.
    xx <- sort(unique(c(limits, x[in_range(x, limits)])))
    list(x = xx, y = findInterval(xx, sort(x)) / length(x))
  })
  if (type == "ecdf") {
    ymax <- 1
  } else {
    high <- vapply(curves, function(v) {
      if (is.null(v)) return(0)
      if (type == "hist") return(max(v$y))
      max(c(0, v$y[in_range(v$x, limits)], approx(v$x, v$y, xout = limits, yleft = 0, yright = 0)$y))
    }, numeric(1))
    ymax <- if (max(high) > 0) max(high) * 1.06 else 1
  }
  plot(NA, xlim = limits, ylim = c(0, ymax), xaxs = "i", yaxs = "i", axes = FALSE,
       xlab = if (signed) "Signed distance to area boundary (m)" else "Distance to nearest line (m)",
       ylab = switch(type, hist = "Count", density = "Density per metre", ecdf = "Cumulative share"))
  ticks <- pretty(c(0, ymax), 5)
  if (type == "hist") ticks <- unique(round(ticks))
  ticks <- ticks[ticks >= 0 & ticks <= ymax]
  abline(h = ticks, col = "#dfe8e5")
  axis(1, col = "#a8b9b7")
  axis(2, at = ticks, las = 1, col = NA, col.ticks = "#a8b9b7",
       labels = if (type == "ecdf") paste0(round(ticks * 100), "%") else format(ticks, trim = TRUE))
  for (i in seq_along(curves)) {
    v <- curves[[i]]
    if (is.null(v)) next
    color <- series$colors[i]
    style <- if (series$reference && i == 1L) 2 else 1
    if (type == "hist") {
      rect(head(breaks, -1), 0, tail(breaks, -1), v$y,
           col = grDevices::adjustcolor(color, 0.17), border = NA)
      lines(breaks, c(v$y, 0), type = "s", col = color, lty = style, lwd = 2)
    } else {
      lines(v$x, v$y, type = if (type == "ecdf") "s" else "l", col = color, lwd = 2.2, lty = style)
    }
  }
  if (in_range(marker, limits)) {
    abline(v = marker, lty = 3, lwd = 2, col = "#162d32")
    mtext(if (signed) "0 m boundary" else paste(marker, "m buffer"), side = 3, at = marker,
          adj = min(1, max(0, (marker - limits[1]) / diff(limits))), cex = 0.85, col = "#17363a")
  }
}

distance_server <- function(input, output, session, eligible, species, active_filters) {
  observeEvent(input$compareField, {
    field <- input$compareField
    code <- codes[[field]]
    n <- tabulate(code$index[eligible()], length(code$labels))
    keys <- paste0(field, "_", seq_along(n))
    top <- head(order(n, decreasing = TRUE)[seq_len(sum(n > 0))], 2)
    updateSelectizeInput(session, "distanceCategories",
                         choices = setNames(keys, code$labels), selected = keys[top])
  })
  observeEvent(list(input$resetRange, input$distanceMetric), {
    updateNumericInput(session, "distanceMin", value = NA_real_)
    updateNumericInput(session, "distanceMax", value = NA_real_)
  }, ignoreInit = TRUE)
  signed <- reactive(identical(input$distanceMetric, "signed_m"))
  marker <- reactive(if (signed()) 0 else observations$buffer_m)
  distances <- reactive({
    req(identical(input$compareView, "distance"), species() %in% names(species_names))
    observations[[species()]][[req(input$distanceMetric)]]
  })
  series <- reactive({
    d <- distances()
    field <- req(input$compareField)
    code <- codes[[field]]
    keys <- paste0(field, "_", seq_along(code$labels))
    categories <- match(input$distanceCategories, keys, nomatch = 0L)
    categories <- categories[categories > 0]
    distance_series(eligible(), location, d, code, categories, identical(input$distanceUnit, "pairs"),
                    isTRUE(input$distanceReference))
  })
  observeEvent(input$centralRange, {
    bounds <- central_limits(req(series()$all), signed())
    updateNumericInput(session, "distanceMin", value = bounds[1])
    updateNumericInput(session, "distanceMax", value = bounds[2])
  })
  # Display limits do not affect the smoothing bandwidth or normalization.
  densities <- reactive({
    s <- series()
    validate(need(length(unique(s$all)) > 1, "Density requires variation. Choose histogram or cumulative distribution."))
    bw <- stats::bw.nrd0(s$all)
    lapply(s$values, function(x) if (length(x)) distance_density(x, bw, !signed()))
  })
  limits <- reactive({
    r <- distance_range(series()$all, marker(), input$distanceMin, input$distanceMax)
    validate(need(r[1] < r[2], "From must be less than To. Choose Full range to reset."),
             need(signed() || r[1] >= 0, "Line distance cannot be negative."))
    r
  })
  output$distanceNote <- renderUI({
    s <- series()
    tagList(tags$p(class = "compareScope",
      strong(count_text(length(s$all)), if (input$distanceUnit == "pairs") " eligible locations" else " eligible records"),
      if (length(active_filters())) paste("filtered by", paste(fields[names(active_filters())], collapse = ", ")),
      if (signed()) " \u00b7 Negative inside, positive outside. Zero marks the dissolved boundary."
      else paste0(" \u00b7 The ", marker(), " m line marks the project buffer width."),
      if (!in_range(marker(), limits())) " The marker lies outside the displayed range."),
      tags$p(if (s$reference) "Dashed reference includes all eligible observations before category selection.",
        if (input$distanceUnit == "pairs") " Each pair counts once per category and once in the reference. Categories can share pairs.",
        if (input$distancePlotType == "density") " Each density integrates to one over its full range."))
  })
  output$distancePlot <- renderPlot({
    s <- series()
    validate(need(length(s$values) > 0, "Choose categories or enable the reference."),
             need(any(lengths(s$values) > 0), "No records match these filters and categories."))
    draw_distances(s, limits(), marker(), req(input$distancePlotType), signed(), densities())
  }, res = 96)
  output$distanceStats <- renderUI({
    s <- series()
    stats <- series_stats(s, limits())
    div(class = "compareScroll",
        tags$table(class = "compareSummary",
          tags$thead(tags$tr(lapply(c("Group", "N", "In view", "Median (m)"), tags$th))),
          tags$tbody(lapply(seq_len(nrow(stats)), function(i) {
            tags$tr(tags$th(group_label(s$labels[i], s$colors[i])),
                    tags$td(count_text(stats$n[i])), tags$td(count_text(stats$shown[i])),
                    tags$td(if (is.na(stats$median[i])) "\u2014" else sprintf("%.1f", stats$median[i])))
          }))))
  })
  highlight <- reactive({
    s <- series()
    req(length(s$values) > 0)
    keep <- in_range(distances()[location[s$rows]], limits())
    list(rows = s$rows[keep], label = paste(species_names[[species()]],
         if (signed()) "boundary" else "line", paste(round(limits(), 1), collapse = " to "), "m"))
  })
  list(series = series, limits = limits, highlight = highlight)
}

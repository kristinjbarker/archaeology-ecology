# Cached attributes are indexed by original coordinate pair. Use location
# for the many-to-one lookup, never an expanding join to routes or polygons.
species_names <- c(elk = "Elk", deer = "Mule deer")
species_choices <- setNames(names(species_names), species_names)
distance_choices <- c("Nearest line" = "line_m", "Signed boundary" = "signed_m")
migration_colors <- c(mig_hit = "Migration area", mig_line = "Distance to line",
                      mig_edge = "Signed boundary distance")

read_observations <- function() {
  if (!file.exists(observation_file) || is.null(comparison)) return(NULL)
  x <- readRDS(observation_file)
  if (!identical(x$comparison, unname(tools::md5sum(comparison_file)))) {
    stop("Observation distances do not match this comparison snapshot.")
  }
  stopifnot(identical(x$census, lengths(data_map$memberships) > 0L))
  for (sp in names(species_names)) {
    d <- x[[sp]]
    stopifnot(nrow(d) == length(x$census), !anyNA(d), all(is.finite(d$line_m)),
              all(d$line_m >= 0), all(is.finite(d$signed_m)), all(d$hit == (d$signed_m <= 0)))
  }
  x$zone <- 1L + x$elk$hit + 2L * x$deer$hit
  x$locations <- seq_along(x$zone)
  stopifnot(all(x$zone[x$census] == comparison$zone[x$census]))
  x
}

observation_fields <- function(x, location) {
  label <- function(hit) ifelse(hit[location], "Inside", "Outside")
  data.frame(Census = label(x$census),
             Elk = label(x$elk$hit), Elk_line_m = x$elk$line_m[location],
             Elk_signed_m = x$elk$signed_m[location], Deer = label(x$deer$hit),
             Deer_line_m = x$deer$line_m[location], Deer_signed_m = x$deer$signed_m[location])
}

migration_controls <- function() {
  tags$section(class = "migrationFilters",
    div(class = "rowTools", tags$h2("Observation distances"),
        actionButton("resetMigration", "Clear")),
    div(class = "rangePair",
        selectInput("mapSpecies", "Species", species_choices, selectize = FALSE),
        selectInput("mapHit", "Migration area", c("All" = "all", "Inside" = "in",
                                                        "Outside" = "out"), selectize = FALSE)),
    tags$details(tags$summary("Distance filter (m)"),
      selectInput("mapDistance", NULL, distance_choices, selectize = FALSE),
      div(class = "rangePair", numericInput("mapLo", "Min", NA_real_),
          numericInput("mapHi", "Max", NA_real_)),
      tags$p("Negative boundary distances are inside. Blank limits are unrestricted.")),
    uiOutput("migrationStatus"))
}

migration_mask <- function(d, hit, metric, lo, hi) {
  keep <- switch(hit, "in" = d$hit, out = !d$hit, all = rep(TRUE, nrow(d)))
  if (isTRUE(is.finite(lo))) keep <- keep & d[[metric]] >= lo
  if (isTRUE(is.finite(hi))) keep <- keep & d[[metric]] <= hi
  keep
}

migration_scale <- function(x, species, field, location) {
  d <- x[[species]]
  title <- paste(species_names[[species]], migration_colors[[field]], sep = " \u00b7 ")
  if (field == "mig_hit") {
    return(list(index = as.integer(d$hit[location]) + 1L, labels = c("Outside", "Inside"),
                colors = c("#536f86", if (species == "elk") "#b04d12" else "#6947ad"),
                title = title))
  }
  signed <- field == "mig_edge"
  z <- if (signed) d$signed_m else d$line_m
  # A square-root ramp keeps contrast near the boundary. No analytical bins.
  stops <- if (signed) c("#00655d", "#5bb5a3", "#fff6d9", "#df8844", "#9b321d") else
    c("#152954", "#205b8d", "#33968b", "#a8c964", "#ffdb6e")
  extent <- max(abs(z), 1)
  t <- sqrt(abs(z) / extent)
  if (signed) t <- (1 + sign(z) * t) / 2
  ticks <- if (signed) c(-extent, 0, extent) else c(0, extent / 4, extent)
  list(index = 1L + round(t[location] * 254), colors = grDevices::colorRampPalette(stops)(255),
       title = title, stops = stops, ticks = ticks)
}

migration_legend <- function(group) {
  tagList(tags$p(group$title, " (m)"),
    div(class = "ramp", style = paste0("background:linear-gradient(to right,",
                                       paste(group$stops, collapse = ","), ")")),
    div(class = "rowTools", lapply(round(group$ticks), function(n) span(count_text(n)))),
    tags$p("Square-root scale.", if (group$ticks[1] < 0) " Negative inside, positive outside."))
}

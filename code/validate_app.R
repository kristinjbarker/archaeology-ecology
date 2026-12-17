# Local smoke checks from the project root. No record-level output or writes.
check_overlays <- function() {
  source("code/06_prep-observations.R", local = TRUE)
  # Synthetic rectangles exercise partial coverage, boundary-only contact
  # and positive minimum separations. No local locations are used here.
  rect <- function(left, right) {
    st_polygon(list(cbind(c(left, right, right, left, left), c(0, 0, 10, 10, 0))))
  }
  region <- function(left, right, x) {
    list(area = st_sfc(rect(left, right), crs = utm),
         lines = st_sfc(st_linestring(cbind(c(x, x), c(0, 10))), crs = utm))
  }
  boxes <- st_sfc(rect(0, 10), rect(20, 30), rect(21, 31), crs = utm)
  result <- measure_census(boxes, region(-10, 6, 1), region(4, 20, 12))
  stopifnot(identical(result$category, c("Both species", "Mule deer only", "Neither")),
            all(result$elk_pct == c(60, 0, 0)), all(result$deer_pct == c(60, 0, 0)),
            all(result$either_pct == c(100, 0, 0)), all(result$shared_pct == c(20, 0, 0)),
            all(result$deer_area_m == c(0, 0, 1)), all(result$deer_line_m == c(2, 8, 9)))
  # A hole has its own boundary. Both inner and outer edges count as inside.
  example <- region(0, 10, 3)
  hole <- cbind(c(4, 4, 6, 6, 4), c(4, 6, 6, 4, 4))
  example$area <- st_sfc(st_polygon(list(rect(0, 10)[[1]], hole)), crs = utm)
  points <- st_sfc(lapply(c(0, 3, 4, 5, 11), function(x) st_point(c(x, 5))), crs = utm)
  d <- point_distances(points, example)
  stopifnot(all(d$signed_m == c(0, -1, 0, 1, 1)), all(d$line_m == c(3, 0, 1, 2, 8)))
  message("Synthetic overlap, boundary and distance checks passed.")
}

check_comparison <- function() {
  source("app/comparison.R", local = TRUE)
  # Two of the same class share a location. A third intersects the other
  # class. The fourth polygon has surveyed ground but no observations.
  x <- list(owners = list(1L, 2L, 3L, 4L, 1:2, 2:3),
            ha = cbind(c(0, 1, 1, 2, 0, 1), c(1, 1, 0, 0, 1, 0), 0, 0),
            membership = list(1:2, 2:3, 3L), locations = 1:3, zone = c(2L, 1L, 1L))
  m <- data.frame(elk_hit = c(TRUE, TRUE, FALSE, FALSE), elk_pct = c(100, 50, 0, 0),
                  deer_hit = FALSE, deer_pct = 0)
  loc <- c(1L, 1L, 1L, 2L, 3L)
  code <- list(index = c(1L, 1L, 2L, 1L, 3L), values = c("A", "B", ""),
               labels = c("A", "B", "(Blank)"))
  run <- function(mode, ids = 1:4, rule = "any", cutoff = 50) {
    comparison_groups(x, m, ids, mode, "elk", rule, cutoff)
  }
  a <- run("area")
  s <- comparison_summary(a, x, 1:5, loc, code)
  stopifnot(all(a$hectares == c(4, 3)), a$conflict_ha == 1, s$conflict_n == 1,
            all(s$summary$records == c(3, 1)), all(s$summary$locations == 1),
            all(s$summary$blanks == c(0, 1)), s$presence[1, 1] == 2,
            comparison_values(s, "presence")[3, 2] == 50,
            comparison_values(s, "locations")[1, 1] == 0.25,
            comparison_values(s, "density")[1, 1] == 0.5,
            all(abs(colSums(comparison_values(s, "composition")) - 100) < 1e-10))
  b <- run("point")
  p <- comparison_summary(b, x, 1:5, loc, code)
  stopifnot(abs(comparison_values(p, "record_share")[1, 1] - 200 / 3) < 1e-8,
            comparison_values(p, "pair_share")[1, 1] == 50)
  source("app/distance.R", local = TRUE)
  series <- distance_series(1:5, loc, c(-2, 1, 3), code, 1:2, TRUE, TRUE)
  stats <- series_stats(series, c(-2, 0))
  stopifnot(all(stats$n == c(3, 2, 1)), all(stats$shown == 1),
            all(stats$median == c(1, -0.5, -2)))
  zero <- distance_series(integer(), loc, 1:3, code, 1L, TRUE, TRUE)
  stopifnot(all(lengths(zero$values) == 0), all(is.na(series_stats(zero, c(0, 1))$median)),
            all(central_limits(-100:100, TRUE) == c(-95, 95)),
            all(central_limits(rep(0, 3), FALSE) == c(0, 0.5)))
  for (positive in c(TRUE, FALSE)) {
    curve <- distance_density(1:3, 0.5, positive)
    stopifnot(abs(sum(curve$y) * diff(curve$x[1:2]) - 1) < 0.01)
  }
  stopifnot(all(b$hectares == c(3, 5)), all(p$summary$records == c(3, 2)),
            sum(p$summary$locations) == 3, run("area", rule = "full")$excluded == 1L,
            length(run("area", rule = "threshold")$polygons[[1]]) == 2L,
            length(run("area", rule = "threshold", cutoff = 51)$polygons[[1]]) == 1L)
  empty <- comparison_summary(run("area", 4L), x, 1:5, loc, code)
  stopifnot(all(is.na(comparison_values(empty, "composition"))),
            all(is.na(comparison_values(empty, "density")[, 1])),
            all(comparison_values(empty, "density")[, 2] == 0),
            all(comparison_values(empty, "presence")[, 2] == 0))
  message("Synthetic overlap, repeated locations, cutoffs, blank and zero checks passed.")
}

validate_app <- function() {
  check_overlays()
  check_comparison()
  original <- read.csv("data/raw/archaeology/inventory-latePrehistoric/arch-inventory-data.csv",
                       colClasses = "character", check.names = FALSE, na.strings = NULL,
                       fileEncoding = "UTF-8")
  old <- setwd("app")
  on.exit(setwd(old))
  source("app.R", local = TRUE)
  stopifnot(identical(records, original),
            length(unique(location)) == nrow(unique(original[c("EAST", "NORTH")])),
            all(is.finite(data_map$lon)), all(is.finite(data_map$lat)),
            length(data_map$memberships) == length(data_map$lon),
            all(unlist(data_map$memberships) %in% seq_len(nrow(data_map$inventory))))
  message(sprintf("%d records, %d fields, %d coordinate pairs, %d inside, %d outside.",
                  nrow(records), ncol(records), length(unique(location)), sum(inside), sum(!inside)))

  stopifnot(!is.null(metrics), nrow(metrics) == nrow(data_map$inventory),
            all(is.finite(as.matrix(metrics[c(pct_fields, distance_fields)]))),
            all(metrics[pct_fields] >= 0), all(metrics[pct_fields] <= 100),
            all(metrics[distance_fields] >= 0),
            all(metrics$elk_hit == (metrics$elk_area_m == 0)),
            all(metrics$deer_hit == (metrics$deer_area_m == 0)),
            all(metrics$elk_area_m <= metrics$elk_line_m + 1e-6),
            all(metrics$deer_area_m <= metrics$deer_line_m + 1e-6),
            all(metrics$category == ifelse(metrics$elk_hit,
                ifelse(metrics$deer_hit, "Both species", "Elk only"),
                ifelse(metrics$deer_hit, "Mule deer only", "Neither"))),
            all(metrics$shared_pct <= pmin(metrics$elk_pct, metrics$deer_pct) + 1e-6),
            all(abs(with(metrics, either_pct + shared_pct - elk_pct - deer_pct)) < 1e-6))
  for (field in c("plain", names(metrics))) {
    palette <- census_scale(metrics, field)
    stopifnot(length(palette$colors) == nrow(metrics), !anyNA(palette$colors))
  }
  for (category in names(area_colors)) {
    message(category, ": ", sum(metrics$category == category))
  }
  message("Shared footprint above zero: ", sum(metrics$shared_pct > 0))
  stopifnot(!is.null(comparison))
  for (species in c("elk", "deer", "either", "multi")) {
    for (mode in c("area", "point")) {
      groups <- comparison_groups(comparison, metrics, seq_len(nrow(metrics)), mode,
                                  species, "any", 50)
      result <- comparison_summary(groups, comparison, which(inside), location, codes$CL)
      stopifnot(sum(result$counts) + result$conflict_n == sum(inside),
                sum(result$summary$locations) + result$conflict_pairs == length(unique(location[inside])),
                abs(sum(groups$hectares) + groups$conflict_ha - sum(comparison$ha)) < 1e-7)
      if (mode == "area") stopifnot(sum(result$summary$polygons) == nrow(metrics))
      if (mode == "point") stopifnot(result$conflict_n == 0L, groups$conflict_ha == 0)
    }
  }
  message(sprintf("All comparison groups reconcile to %.2f ha and %d censused locations.",
                  sum(comparison$ha), length(comparison$locations)))

  testServer(server, {
    session$setInputs(coverage = "all", mode = "records", color = "coverage",
                      searchField = "CL", search = "", inventory = TRUE, points = TRUE,
                      relief = TRUE, atlasReady = TRUE)
    stopifnot(length(selected()) == nrow(records), length(paint()$style$loc) == nrow(records))
    session$setInputs(compareMode = "area", compareSpecies = "multi", compareRule = "full",
                      compareField = "CL", compareMeasure = "presence", compareCutoff = 50,
                      compareAttributes = TRUE, compareAreas = FALSE)
    invisible(output$compareSummary)
    invisible(output$compareChart)
    stopifnot(sum(compare$result()$summary$polygons) + compare$groups()$excluded == nrow(metrics))
    session$setInputs(compareRule = "threshold", compareCutoff = 75, compareMeasure = "density")
    invisible(output$compareChart)
    session$setInputs(compareMode = "point", compareMeasure = "locations")
    invisible(output$compareChart)
    stopifnot(sum(compare$result()$counts) == sum(inside))
    session$setInputs(areaColor = "category", pctField = "either_pct",
                      distField = "elk_line_m", restrictAreas = TRUE)
    stopifnot(identical(selected(), which(inside)), !anyDuplicated(selected()))
    session$setInputs(categories = c("Both species", "Elk only"), pctMin = 50,
                      pctMax = 100, distMin = 0, distMax = 500, areaColor = "shared_pct")
    expected_areas <- which(metrics$elk_hit & metrics$either_pct >= 50 & metrics$elk_line_m <= 500)
    expected_keep <- vapply(data_map$memberships, function(ids) any(ids %in% expected_areas), logical(1))
    stopifnot(identical(areas(), expected_areas),
              all(selected() == which(expected_keep[location])),
              length(selected()) == sum(expected_keep[location]), !anyDuplicated(selected()))
    invisible(output$areaLegend)
    session$setInputs(restrictAreas = FALSE, areaSort = "deer_area_m")
    invisible(output$areaRows)
    stopifnot(length(selected()) == nrow(records), area_sort()$field == "deer_area_m")
    session$setInputs(censusRow = areas()[1])
    stopifnot(selection()$key == areas()[1])
    session$setInputs(clearGeo = 1, categories = "Neither", restrictAreas = TRUE)
    stopifnot(!length(areas()), !length(selected()))
    invisible(output$areaRows)
    session$setInputs(categories = NULL, pctMin = NA_real_, pctMax = NA_real_,
                      distMin = NA_real_, distMax = NA_real_, restrictAreas = FALSE)
    stopifnot(length(selected()) == nrow(records), length(areas()) == nrow(metrics))
    invisible(output$map)
    invisible(output$composition)
    session$setInputs(mode = "pairs", color = "CL", elk = TRUE, deer = TRUE)
    stopifnot(length(paint()$style$loc) == length(unique(location)))
    id <- location[which(duplicated(location))[1]]
    session$setInputs(point = id)
    stopifnot(length(at_focus()) > 1, focus() == at_focus()[1])
    session$setInputs(step = "1")
    stopifnot(focus() == at_focus()[2])
    invisible(output$detail)
    session$setInputs(onlyFocus = TRUE)
    invisible(output$rows)
    session$setInputs(onlyFocus = FALSE, coverage = "inside")
    stopifnot(length(selected()) == sum(inside))
    first <- selected()[1]
    key <- data_map$memberships[[location[first]]][1]
    session$setInputs(polygon = key)
    invisible(output$selectionNote)
    session$setInputs(filter_CL = as.character(codes$CL$index[first]),
                      filter_MAT = as.character(codes$MAT$index[first]))
    expected <- which(selection()$keep & records$CL == records$CL[first] &
                        records$MAT == records$MAT[first])
    stopifnot(first %in% expected, identical(selected(), expected))
    session$setInputs(color = "UTMt", mode = "records", inventory = FALSE)
    stopifnot(identical(selected(), expected))
    # Map selection is independent. Only the two attribute filters apply here.
    matches <- inside & records$CL == records$CL[first] & records$MAT == records$MAT[first]
    stopifnot(sum(compare$result()$counts) == sum(matches))
    session$setInputs(compareAttributes = FALSE, compareAreas = TRUE)
    stopifnot(sum(compare$result()$counts) == sum(area_records()))
    session$setInputs(compareAreas = FALSE)
    stopifnot(sum(compare$result()$counts) == sum(inside))
    session$setInputs(coverage = "outside")
    stopifnot(!length(selected()))
    invisible(output$composition)
    invisible(output$rows)
    session$setInputs(clearGeo = 2, coverage = "all", filter_CL = NULL, filter_MAT = NULL)
    session$setInputs(sortField = "CL", search = records$CL[1])
    session$elapse(400)
    invisible(output$rows)
    stopifnot(length(selected()) == nrow(records))
  })
  message("Record preservation, filtering, grouping, selection and table checks passed.")

  stopifnot(!is.null(observations), identical(original, table_records[names(original)]),
            identical(inside, observations$census[location]))
  testServer(server, {
    session$setInputs(coverage = "all", mode = "records", color = "mig_hit", points = TRUE,
                      searchField = "CL", search = "", inventory = TRUE, relief = TRUE,
                      atlasReady = TRUE, compareView = "composition", compareMode = "point",
                      compareField = "CL", compareMeasure = "record_share",
                      compareAttributes = TRUE, compareAreas = FALSE, compareScope = "all",
                      compareSpecies = "elk", mapHit = "all")
    for (sp in c("elk", "deer")) {
      d <- observations[[sp]]
      session$setInputs(compareSpecies = sp, mapSpecies = sp)
      for (scope in c("all", "inside", "outside")) {
        session$setInputs(compareScope = scope)
        rows <- switch(scope, all = seq_len(nrow(records)), inside = which(inside), outside = which(!inside))
        r <- compare$result()
        stopifnot(identical(compare$eligible(), rows),
                  sum(r$counts) == length(rows), sum(r$summary$locations) == length(unique(location[rows])),
                  r$summary$records[1] == sum(d$hit[location[rows]]),
                  all(abs(rowSums(comparison_values(r, "pair_share")) - 100) < 1e-8, na.rm = TRUE),
                  ("density" %in% compare$available()) == (scope == "inside"),
                  ("locations" %in% compare$available()) == (scope == "inside"))
        invisible(output$compareSummary)
        invisible(output$compareChart)
      }
      session$setInputs(mapHit = "out", color = "mig_hit")
      stopifnot(identical(selected(), which(!d$hit[location])))
      invisible(output$composition)
      session$setInputs(mapHit = "all", mapDistance = "signed_m", mapHi = 0,
                        color = "mig_edge", mode = "pairs")
      stopifnot(identical(selected(), which(d$hit[location])))
      invisible(output$composition)
      session$setInputs(mapDistance = "line_m", mapHi = 500, color = "mig_line")
      stopifnot(identical(selected(), which(d$line_m[location] <= 500)))
      invisible(output$composition)
      session$setInputs(mapHi = NA_real_)
    }
    chosen <- head(order(tabulate(codes$CL$index), decreasing = TRUE), 2)
    session$setInputs(compareScope = "all", compareView = "distance", compareSpecies = "elk",
                      distanceCategories = paste0("CL_", chosen), distanceUnit = "pairs",
                      distanceReference = TRUE, distanceMetric = "line_m", distancePlotType = "hist")
    s <- compare$distance$series()
    stopifnot(length(s$all) == length(unique(location)), length(s$values) == 3,
              length(s$values[[2]]) == length(unique(location[codes$CL$index == chosen[1]])))
    for (metric in c("line_m", "signed_m")) {
      session$setInputs(distanceMetric = metric, centralRange = if (metric == "line_m") 1 else 2)
      bounds <- central_limits(compare$distance$series()$all, metric == "signed_m")
      session$setInputs(distanceMin = bounds[1], distanceMax = bounds[2])
      stopifnot(identical(compare$distance$limits(), bounds))
      for (type in c("hist", "density", "ecdf")) {
        session$setInputs(distancePlotType = type)
        invisible(output$distancePlot)
        invisible(output$distanceStats)
        invisible(output$distanceNote)
      }
      session$setInputs(distanceMin = NA_real_, distanceMax = NA_real_)
    }
    session$setInputs(distanceMin = -100, distanceMax = 0, distanceUnit = "records",
                      distanceReference = FALSE, highlightDistance = 1)
    d <- observations$elk$signed_m[location]
    stopifnot(identical(marked()$rows, which(d >= -100 & d <= 0 & codes$CL$index %in% chosen)),
              length(selected()) == nrow(records), length(compare$distance$series()$all) == nrow(records))
    session$setInputs(clearHighlight = 1, filter_CL = as.character(chosen[1]))
    stopifnot(is.null(marked()), length(compare$distance$series()$all) == length(selected()))
  })
  message("All scopes, observation distances, plots, denominators, filters and highlights passed.")

  # Run the browser's actual geometry normalization locally, without a web server.
  Sys.setenv(PROJ_NETWORK = "OFF")
  js <- V8::v8()
  js$eval("var window={};")
  js$source("www/atlas.js")
  for (layer in names(layers)) {
    if (is.null(layers[[layer]])) next
    js$assign("rawLayer", layers[[layer]])
    geo <- js$eval("JSON.stringify(displayGeometry(rawLayer))")
    g <- sf::st_read(geo, quiet = TRUE)
    stopifnot(nrow(g) > 0, all(sf::st_is_valid(g)), !any(sf::st_is_empty(g)),
              all(sf::st_is_valid(sf::st_transform(g, 3742))))
    message(layer, " valid features: ", nrow(g))
  }
}

tryCatch(suppressWarnings(validate_app()), error = function(e) {
  stop("Local validation failed. Diagnostic details withheld to protect source data.", call. = FALSE)
})

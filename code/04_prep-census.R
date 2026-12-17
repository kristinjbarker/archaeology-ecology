# Run from the project root after 03_prep-app.R. Only new local cache files
# are written. No scientific exports, raster processing or display lines as input.
Sys.setenv(PROJ_NETWORK = "OFF")
suppressPackageStartupMessages(library(sf))
source("app/paths.R")
utm <- 3742L
radius_m <- 500  # Same projected buffer and dissolve as 02A_prep-migration.R
valid_geometry <- function(g, types) {
  length(g) > 0 && !is.na(st_crs(g)) && all(st_geometry_type(g) %in% types) &&
    !any(st_is_empty(g)) && isTRUE(all(st_is_valid(g)))
}
polygon_types <- c("POLYGON", "MULTIPOLYGON")

read_census <- function(base) {
  x <- st_read("data/raw/archaeology/inventory-latePrehistoric/GRSLE_Inventory_2002-2025.shp",
               quiet = TRUE)
  stopifnot(identical(st_drop_geometry(x), base$inventory))
  g <- st_transform(st_zm(st_geometry(x)), utm)
  bad <- which(!st_is_valid(g))
  if (length(bad)) g[bad] <- st_make_valid(g[bad])
  stopifnot(valid_geometry(g, polygon_types), all(as.numeric(st_area(g)) > 0))
  # Confirm the display keys and positions still match this full-resolution source.
  display <- st_read(base$polygons, quiet = TRUE)
  source_xy <- st_coordinates(st_transform(st_cast(g, "MULTIPOLYGON"), 4326))
  cached_xy <- st_coordinates(st_cast(st_geometry(display), "MULTIPOLYGON"))
  stopifnot(all(display$key == seq_along(g)), nrow(display) == length(g),
            identical(dim(source_xy), dim(cached_xy)), max(abs(source_xy - cached_xy)) < 1e-6)
  g
}

# Short sections keep GEOS from noding thousands of overlapping turns in one
# buffer operation. Adjacent sections share their end vertex, with no gaps,
# interpolation or simplification. The union removes overlaps and interior caps.
sections <- function(lines) {
  split_line <- function(x) {
    lapply(seq.int(1L, nrow(x) - 1L, by = 12L), function(i) {
      st_linestring(x[i:min(i + 12L, nrow(x)), , drop = FALSE])
    })
  }
  bits <- st_sfc(do.call(c, lapply(lines, split_line)), crs = utm)
  stopifnot(sum(lengths(bits) / 2 - 1) == sum(lengths(lines) / 2 - 1))
  bits
}

species_data <- function(species, footprint = NULL) {
  paths <- list.files(file.path("data/raw/wildlife", species), "(Routes|Lines).*\\.shp$",
                      full.names = TRUE, recursive = TRUE)
  stopifnot(length(paths) > 0)
  lines <- do.call(c, lapply(paths, function(path) {
    g <- st_zm(st_geometry(st_read(path, quiet = TRUE)))
    stopifnot(valid_geometry(g, c("LINESTRING", "MULTILINESTRING")))
    st_transform(g, utm)
  }))
  message(species, " source features: ", length(lines))
  lines <- st_cast(lines, "LINESTRING")
  parts <- sections(lines)
  stem <- paste0(gsub("[^A-Za-z0-9]+", "_", species), "_migration_area.shp")
  path <- file.path("data/processed/wildlife", stem)
  area <- NULL
  if (file.exists(path)) {
    product <- st_read(path, quiet = TRUE)
    if ("species" %in% names(product) && isTRUE(all(product$species == species)) &&
        valid_geometry(st_geometry(product), polygon_types)) {
      area <- st_union(st_transform(st_zm(st_geometry(product)), utm))
    } else message("Invalid species export. Using the project 500 m buffer.")
  }
  origin <- "02A export"
  if (is.null(area)) {
    origin <- "500 m buffer of source lines"
    # A comparison only needs the portions that can reach surveyed ground.
    # Keep entire sections, using expanded bounding boxes as a conservative screen.
    if (!is.null(footprint)) {
      boxes <- st_sfc(lapply(footprint, function(g) {
        box <- st_bbox(g)
        box[] <- box + c(-1, -1, 1, 1) * radius_m
        st_as_sfc(box)[[1]]
      }), crs = utm)
      parts <- parts[lengths(st_intersects(parts, boxes)) > 0L]
      stopifnot(length(parts) > 0)
    }
    message(species, " building 500 m areas")
    blocks <- split(seq_along(parts), ceiling(seq_along(parts) / 1500))
    dissolved <- lapply(blocks, function(i) st_union(st_buffer(parts[i], radius_m)))
    area <- st_union(do.call(c, unname(dissolved)))
  }
  stopifnot(valid_geometry(area, polygon_types))
  message(species, " area ready (", origin, ")")
  list(area = area, lines = parts, origin = origin)
}

# Nearest-feature search and distance both use entire geometries in metres.
nearest_m <- function(x, y) {
  i <- st_nearest_feature(x, y)
  as.numeric(st_distance(x, y[i], by_element = TRUE))
}

clip_species <- function(census, area) {
  hit <- lengths(st_intersects(census, area)) > 0L
  clip <- st_intersection(census, area)
  index <- attr(clip, "idx")[, 1]
  stopifnot(setequal(index, which(hit)), !anyDuplicated(index))
  size <- numeric(length(census))
  size[index] <- as.numeric(st_area(clip))
  list(hit = hit, size = size, clip = clip, index = index)
}

measure_species <- function(census, species) {
  result <- clip_species(census, species$area)
  outside <- !result$hit
  result$area_m <- numeric(length(census))
  if (any(outside)) {
    result$area_m[outside] <- nearest_m(census[outside], st_cast(species$area, "POLYGON"))
  }
  result$line_m <- nearest_m(census, species$lines)
  result
}

shared_area <- function(e, d) {
  # Only intersect clips belonging to the SAME census feature. Different
  # inventory polygons may themselves overlap and must stay independent.
  shared <- numeric(length(e$size))
  for (i in intersect(e$index, d$index)) {
    common <- st_intersection(e$clip[match(i, e$index)], d$clip[match(i, d$index)])
    shared[i] <- sum(as.numeric(st_area(common)))
  }
  shared
}

measure_census <- function(census, elk, deer) {
  e <- measure_species(census, elk)
  d <- measure_species(census, deer)
  shared <- shared_area(e, d)
  total <- as.numeric(st_area(census))
  pct <- function(size) {
    p <- 100 * size / total
    stopifnot(all(is.finite(p)), all(p >= -1e-6 & p <= 100 + 1e-6))
    pmin(100, pmax(0, p))
  }
  result <- data.frame(
    category = c("Neither", "Elk only", "Mule deer only", "Both species")[1L + e$hit + 2L * d$hit],
    elk_hit = e$hit, deer_hit = d$hit,
    elk_pct = pct(e$size), deer_pct = pct(d$size),
    either_pct = pct(e$size + d$size - shared), shared_pct = pct(shared),
    elk_area_m = e$area_m, deer_area_m = d$area_m,
    elk_line_m = e$line_m, deer_line_m = d$line_m
  )
  for (sp in list(e, d)) {
    stopifnot(all(is.finite(sp$area_m)), all(is.finite(sp$line_m)),
              all(sp$hit == (sp$area_m == 0)), all(sp$area_m <= sp$line_m + 1e-6))
  }
  result
}

display_area <- function(area) {
  # Make the lightweight display copy only after the measurements are complete.
  g <- st_transform(st_simplify(area, dTolerance = 8, preserveTopology = TRUE), 4326)
  tmp <- tempfile(tmpdir = map_directory(), fileext = ".geojson")
  on.exit(unlink(tmp))
  st_write(st_sf(geometry = g), tmp, quiet = TRUE, layer_options = "COORDINATE_PRECISION=10")
  paste(readLines(tmp, warn = FALSE), collapse = "")
}

build_census_cache <- function() {
  census <- read_census(readRDS(map_file))
  elk <- species_data("elk")
  deer <- species_data("mule-deer")
  message("Measuring ", length(census), " census polygons")
  metrics <- measure_census(census, elk, deer)
  message("Validating union coverage")
  union_area <- st_union(elk$area, deer$area)
  union_clip <- st_intersection(census, union_area)
  check <- numeric(length(census))
  check[attr(union_clip, "idx")[, 1]] <- as.numeric(st_area(union_clip))
  stopifnot(max(abs(metrics$either_pct - 100 * check / as.numeric(st_area(census)))) < 1e-6)
  result <- list(base = unname(tools::md5sum(map_file)), metrics = metrics,
                 origin = c(elk = elk$origin, deer = deer$origin),
                 elk = display_area(elk$area), deer = display_area(deer$area))
  tmp <- tempfile(tmpdir = map_directory())
  on.exit(unlink(tmp))
  saveRDS(result, tmp)
  if (file.exists(census_file) || !file.rename(tmp, census_file)) stop("Cache write failed.")
  message("Census cache ready.")
}

prepare_census <- function() {
  if (!file.exists(map_file)) stop("Missing base cache.")
  if (file.exists(census_file)) stop("Census cache exists. Choose a new local cache directory.")
  # GEOS warnings and error text can contain coordinates. Apply the same
  # protection whether launched from RStudio or directly with Rscript.
  tryCatch(suppressWarnings(build_census_cache()), error = function(e) {
    stop("Census preparation failed. Check source geometries and cache version.",
         call. = FALSE)
  })
}

if (sys.nframe() == 0L) prepare_census()

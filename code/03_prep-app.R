# Run from the project root. No scientific products are created or updated.
Sys.setenv(PROJ_NETWORK = "OFF")
source("app/paths.R")
if (file.exists(map_file)) stop("Cache exists. Choose a new local ARCH_MAP_DIR.")
dir.create(dirname(map_file), recursive = TRUE, showWarnings = FALSE)
if (file.access(dirname(map_file), 2) != 0) stop("Map cache directory is not writable.")

suppressPackageStartupMessages({
  library(sf)
  library(terra)
})
terraOptions(tempdir = dirname(map_file))
arch_dir <- "data/raw/archaeology/inventory-latePrehistoric"
wildlife_dir <- "data/raw/wildlife"
utm <- 3742L   # Project measurement CRS (00_config.R)
read_text <- function(name) {
  read.csv(file.path(arch_dir, name), colClasses = "character", check.names = FALSE,
           na.strings = NULL, comment.char = "", fileEncoding = "UTF-8")
}

# Only geometry and an app-local feature index enter browser map layers.
geojson <- function(x) {
  tmp <- tempfile(tmpdir = dirname(map_file), fileext = ".geojson")
  on.exit(unlink(tmp))
  st_write(st_sf(key = seq_along(x), geometry = st_transform(x, 4326)),
           tmp, quiet = TRUE, layer_options = "COORDINATE_PRECISION=7")
  paste(readLines(tmp, warn = FALSE), collapse = "")
}

prepare_arch <- function() {
  records <- read_text("arch-inventory-data.csv")
  dictionary <- read_text("datadictionary-tidy.csv")
  dictionary <- dictionary[nzchar(dictionary$name), ]
  stopifnot(all(names(records) %in% dictionary$name))
  # Length-prefixed key preserves original strings, even trailing zeroes.
  key <- paste0(nchar(records$EAST), ":", records$EAST, records$NORTH)
  location <- match(key, unique(key))
  xy <- records[!duplicated(key), c("EAST", "NORTH")]
  xy[] <- lapply(xy, as.numeric)
  stopifnot(all(is.finite(as.matrix(xy))))
  points <- st_as_sf(xy, coords = 1:2, crs = 32612)
  ll <- st_coordinates(st_transform(points, 4326))
  stopifnot(all(is.finite(ll)))

  inventory <- st_read(file.path(arch_dir, "GRSLE_Inventory_2002-2025.shp"), quiet = TRUE)
  polygons <- st_transform(st_zm(st_geometry(inventory)), utm)
  bad <- which(!st_is_valid(polygons, NA_on_exception = FALSE))
  if (length(bad)) polygons[bad] <- st_make_valid(polygons[bad])
  stopifnot(all(st_is_valid(polygons)), !any(st_is_empty(polygons)),
            all(st_geometry_type(polygons) %in% c("POLYGON", "MULTIPOLYGON")))
  # Boundary contacts count. Keep all memberships without expanding the CSV.
  memberships <- st_intersects(st_transform(points, utm), polygons)
  hits <- lengths(memberships)[location]
  message(sprintf("%d records, %d fields, %d coordinate pairs, %d inside, %d multiple.",
                  nrow(records), ncol(records), nrow(ll), sum(hits > 0), sum(hits > 1)))
  message(sprintf("%d inventory features, %d repaired in display copy.", length(polygons), length(bad)))
  list(records = records, dictionary = dictionary, inventory = st_drop_geometry(inventory),
       location = location, memberships = memberships, lon = ll[, 1], lat = ll[, 2],
       polygons = geojson(polygons))
}

prepare_wildlife <- function(species) {
  files <- list.files(file.path(wildlife_dir, species), "(Routes|Lines).*\\.shp$",
                      full.names = TRUE, recursive = TRUE)
  if (!length(files)) stop("Missing migration lines for ", species)
  lines <- lapply(files, function(path) {
    g <- st_zm(st_geometry(st_read(path, quiet = TRUE)))
    stopifnot(!is.na(st_crs(g)), all(st_is_valid(g)), !any(st_is_empty(g)),
              all(st_geometry_type(g) %in% c("LINESTRING", "MULTILINESTRING")))
    # Display copy only. Use supplied CRS definitions, including custom Albers.
    st_simplify(st_transform(g, utm), dTolerance = 15, preserveTopology = TRUE)
  })
  lines <- do.call(c, unname(lines))
  stopifnot(all(st_is_valid(lines)), !any(st_is_empty(lines)))
  message(species, ": ", length(lines), " lines.")
  output <- list(lines = geojson(lines))
  area_file <- file.path("data/processed/wildlife",
                         paste0(gsub("[^A-Za-z0-9]+", "_", species), "_migration_area.shp"))
  if (file.exists(area_file)) {
    area <- st_read(area_file, quiet = TRUE)
    if (nrow(area) && "species" %in% names(area) && isTRUE(all(area$species == species)) &&
        !is.na(st_crs(area)) && all(st_geometry_type(area) %in% c("POLYGON", "MULTIPOLYGON")) &&
        !any(st_is_empty(area)) && isTRUE(all(st_is_valid(area)))) {
      output$areas <- geojson(st_zm(st_geometry(area)))
    } else message("Skipped invalid area layer for ", species)
  }
  output
}

prepare_terrain <- function() {
  dem <- rast("data/processed/environment/dem_analysis_30m_epsg3742_mean.tif")
  stopifnot(nlyr(dem) == 1, st_crs(crs(dem)) == st_crs(utm), all(res(dem) == 30))
  # A single reduced-resolution Web Mercator image, aligned to Leaflet.
  # Warp directly to the small display grid. Never compute full-size derivatives.
  small <- project(dem, "EPSG:3857", res = 180, method = "bilinear")
  slope_aspect <- terrain(small, v = c("slope", "aspect"), unit = "radians")
  light <- shade(slope_aspect[[1]], slope_aspect[[2]], angle = 40, direction = 315)
  z <- as.matrix(light, wide = TRUE)
  stopifnot(any(is.finite(z)))
  message(sprintf("Terrain %d x %d, %.1f%% finite.", ncol(z), nrow(z), 100 * mean(is.finite(z))))
  z[] <- pmax(0, pmin(1, 0.52 + (z - 0.6) * 1.8))
  z[!is.finite(z)] <- 0.74
  corners <- project(rbind(c(xmin(small), ymin(small)), c(xmax(small), ymax(small))),
                     crs(small), "EPSG:4326")
  list(bounds = unname(corners[, 2:1]),
       url = paste0("data:image/png;base64,", base64enc::base64encode(png::writePNG(z))))
}

build_cache <- function() {
  arch <- prepare_arch()
  wildlife <- list(elk = prepare_wildlife("elk"), deer = prepare_wildlife("mule-deer"))
  result <- c(arch, list(wildlife = wildlife, terrain = prepare_terrain()))
  tmp <- tempfile(tmpdir = dirname(map_file))
  on.exit(unlink(tmp))
  saveRDS(result, tmp, compress = "gzip")
  if (file.exists(map_file) || !file.rename(tmp, map_file)) stop("Could not publish new cache.")
  message("New local map cache ready.")
}

# Spatial library diagnostics may embed coordinates. Report counts only.
warning_count <- 0L
withCallingHandlers(build_cache(), warning = function(w) {
  warning_count <<- warning_count + 1L
  invokeRestart("muffleWarning")
})
if (warning_count) message("Preparation warnings (details withheld): ", warning_count)

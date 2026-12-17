# Run from the project root. Use the census preparation's CRS, repair, source
# geometries and 500 m rule. No coordinates are needed in the comparison cache.
source("code/04_prep-census.R", local = TRUE)

partition_census <- function(g) {
  pieces <- st_intersection(st_sf(key = seq_along(g), geometry = g))
  pieces <- pieces[as.numeric(st_area(pieces)) > 0, ]
  stopifnot(all(st_is_valid(pieces)))
  pieces
}

# Each piece belongs to one or more census polygons. Columns partition each
# piece into neither, elk only, deer only and the spatial intersection.
measure_pieces <- function(pieces, elk, deer) {
  g <- st_geometry(pieces)
  e <- clip_species(g, elk)
  d <- clip_species(g, deer)
  both <- shared_area(e, d)
  total <- as.numeric(st_area(g))
  areas <- cbind(neither = total - e$size - d$size + both, elk = e$size - both,
                 deer = d$size - both, both = both)
  stopifnot(all(is.finite(areas)), min(areas) >= -1e-4)
  # Eliminate round-off residue at coincident overlay edges (square metres).
  areas[abs(areas) < 1e-5] <- 0
  stopifnot(all(areas >= 0), max(abs(rowSums(areas) - total)) < 1e-4)
  areas / 10000
}

verify_ground <- function(g, pieces, ha, metrics, elk, deer) {
  area <- as.numeric(st_area(g)) / 10000
  summed <- t(vapply(seq_along(g), function(i) {
    include <- vapply(pieces$origins, function(ids) i %in% ids, logical(1))
    colSums(ha[include, , drop = FALSE])
  }, numeric(4)))
  # Reconstruct every full polygon from its pieces and check the earlier metrics.
  coverage <- 100 * cbind(summed[, 2] + summed[, 4], summed[, 3] + summed[, 4],
                          rowSums(summed[, 2:4]), summed[, 4]) / area
  ref <- as.matrix(metrics[c("elk_pct", "deer_pct", "either_pct", "shared_pct")])
  stopifnot(max(abs(rowSums(summed) - area)) < 1e-6,
            max(abs(coverage - ref)) < 1e-4)
  # Independent check against the dissolved survey footprint.
  ground <- st_union(g)
  stopifnot(abs(sum(ha) - as.numeric(st_area(ground)) / 10000) < 1e-6)
  for (area_name in c("elk", "deer")) {
    region <- if (area_name == "elk") elk else deer
    direct <- sum(as.numeric(st_area(st_intersection(ground, region)))) / 10000
    stopifnot(abs(direct - sum(ha[, c(area_name, "both")])) < 1e-6)
  }
  message(sprintf("Verified %d polygons and %.2f distinct surveyed hectares.", length(g), sum(ha)))
}

classify_locations <- function(base, g, elk, deer) {
  # Match exactly the original coordinate pairs used by the explorer.
  ids <- which(lengths(base$memberships) > 0)
  rows <- match(ids, base$location)
  xy <- base$records[rows, c("EAST", "NORTH"), drop = FALSE]
  xy[] <- lapply(xy, as.numeric)
  points <- st_transform(st_as_sf(xy, coords = 1:2, crs = 32612), utm)
  stopifnot(all(mapply(setequal, st_intersects(points, g), base$memberships[ids])))
  hits <- function(region) lengths(st_intersects(points, region)) > 0
  zone <- rep(NA_integer_, length(base$memberships))
  zone[ids] <- 1L + hits(elk) + 2L * hits(deer)
  message(sprintf("Classified %d censused locations.", length(ids)))
  zone
}

build_comparison <- function() {
  base <- readRDS(map_file)
  cached <- readRDS(census_file)
  stopifnot(identical(cached$base, unname(tools::md5sum(map_file))))
  g <- read_census(base)
  pieces <- partition_census(g)
  message(sprintf("Prepared %d disjoint survey pieces.", nrow(pieces)))
  elk <- species_data("elk", footprint = g)$area
  deer <- species_data("mule-deer", footprint = g)$area
  ha <- measure_pieces(pieces, elk, deer)
  verify_ground(g, pieces, ha, cached$metrics, elk, deer)
  zone <- classify_locations(base, g, elk, deer)
  result <- list(census = unname(tools::md5sum(census_file)),
                 owners = pieces$origins, ha = ha, zone = zone)
  tmp <- tempfile(tmpdir = map_directory())
  on.exit(unlink(tmp))
  saveRDS(result, tmp)
  if (file.exists(comparison_file) || !file.rename(tmp, comparison_file)) stop("Cache write failed.")
  message("Comparison cache ready.")
}

prepare_comparison <- function() {
  if (!file.exists(map_file) || !file.exists(census_file)) stop("Prepare the base and census caches first.")
  if (file.exists(comparison_file)) stop("Comparison cache exists. Choose a new local cache directory.")
  tryCatch(suppressWarnings(build_comparison()), error = function(e) {
    stop("Comparison preparation failed. Check source geometry and matching caches. Spatial diagnostics withheld.",
         call. = FALSE)
  })
}

if (sys.nframe() == 0L) prepare_comparison()

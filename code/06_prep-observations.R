# Run from the project root after preparing the comparison cache.
source("code/04_prep-census.R", local = TRUE)

point_distances <- function(points, species) {
  # The boundary of the dissolved area includes holes, excludes internal seams
  # and can be far from a nearby line in dense networks of overlapping buffers.
  boundary <- st_cast(st_boundary(species$area), "LINESTRING")
  edge <- nearest_m(points, sections(boundary))
  line <- nearest_m(points, species$lines)
  hit <- lengths(st_intersects(points, species$area)) > 0L
  signed <- ifelse(hit & edge > 0, -edge, edge)
  stopifnot(all(is.finite(signed)), all(is.finite(line)), all(line >= 0),
            all(hit == (signed <= 0)))
  # Independently verify an evenly spaced sample against the full geometries.
  sample_id <- unique(round(seq(1, length(points), length.out = 12)))
  direct <- function(x) as.numeric(st_distance(points[sample_id], st_combine(x)))
  stopifnot(max(abs(direct(boundary) - edge[sample_id])) < 1e-6,
            max(abs(direct(species$lines) - line[sample_id])) < 1e-6)
  data.frame(hit = hit, line_m = line, signed_m = signed)
}

build_observation_cache <- function() {
  base <- readRDS(map_file)
  census <- readRDS(census_file)
  previous <- readRDS(comparison_file)
  stopifnot(identical(census$base, unname(tools::md5sum(map_file))),
            identical(previous$census, unname(tools::md5sum(census_file))))
  ids <- seq_along(base$memberships)
  xy <- base$records[match(ids, base$location), c("EAST", "NORTH"), drop = FALSE]
  xy[] <- lapply(xy, as.numeric)
  points <- st_geometry(st_transform(st_as_sf(xy, coords = 1:2, crs = 32612), utm))
  stopifnot(length(points) == length(ids), all(is.finite(st_coordinates(points))))
  result <- list(comparison = unname(tools::md5sum(comparison_file)),
                 census = lengths(base$memberships) > 0L, buffer_m = radius_m)
  for (key in c("elk", "deer")) {
    species <- species_data(if (key == "elk") "elk" else "mule-deer")
    stopifnot(identical(species$origin, census$origin[[key]]))
    message("Measuring ", key, " distances")
    result[[key]] <- point_distances(points, species)
    message(sprintf("%s inside records: %d", key, sum(result[[key]]$hit[base$location])))
    rm(species)
  }
  zones <- 1L + result$elk$hit + 2L * result$deer$hit
  stopifnot(all(result$census == !is.na(previous$zone)),
            all(zones[result$census] == previous$zone[result$census]))
  tmp <- tempfile(tmpdir = map_directory())
  on.exit(unlink(tmp))
  saveRDS(result, tmp)
  if (file.exists(observation_file) || !file.rename(tmp, observation_file)) stop("Cache write failed.")
  message(sprintf("Verified %d locations and %d records.", length(ids), nrow(base$records)))
}

prepare_observations <- function() {
  if (!all(file.exists(c(map_file, census_file, comparison_file)))) stop("Prepare the earlier caches first.")
  if (file.exists(observation_file)) stop("Observation cache exists. Choose a new local cache directory.")
  tryCatch(suppressWarnings(build_observation_cache()), error = function(e) {
    stop("Observation preparation failed. Check input geometries and cache versions. Spatial details withheld.",
         call. = FALSE)
  })
}

if (sys.nframe() == 0L) prepare_observations()

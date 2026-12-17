# Only integer memberships and precomputed hectares enter the comparison.
read_comparison <- function() {
  if (!file.exists(comparison_file) || is.null(metrics)) return(NULL)
  x <- readRDS(comparison_file)
  if (!identical(x$census, unname(tools::md5sum(census_file)))) {
    stop("Comparison and census snapshots differ. Check ARCH_MAP_DIR.")
  }
  stopifnot(length(x$owners) == nrow(x$ha), ncol(x$ha) == 4L,
            all(is.finite(x$ha)), all(x$ha >= 0),
            identical(which(!is.na(x$zone)), which(lengths(data_map$memberships) > 0)))
  # Use the same indexing as the map, but keep only censused pairs here.
  x$locations <- which(!is.na(x$zone))
  x$membership <- data_map$memberships[x$locations]
  x
}

# Codes 1..4 follow the columns of the disjoint ground cache.
comparison_zones <- function(species) {
  switch(species, elk = c(2L, 1L, 2L, 1L), deer = c(2L, 2L, 1L, 1L),
         either = c(2L, 1L, 1L, 1L), multi = c(4L, 1L, 2L, 3L))
}

polygon_classes <- function(m, species, rule, cutoff) {
  classify <- function(hit, pct) {
    switch(rule, any = hit, threshold = pct >= cutoff - 1e-9,
           full = ifelse(!hit, FALSE, ifelse(pct >= 100 - 1e-9, TRUE, NA)))
  }
  if (species == "either") {
    hit <- classify(m$elk_hit | m$deer_hit, m$either_pct)
    return(ifelse(hit, 1L, 2L))
  }
  elk <- classify(m$elk_hit, m$elk_pct)
  deer <- classify(m$deer_hit, m$deer_pct)
  if (species == "multi") return(comparison_zones("multi")[1L + elk + 2L * deer])
  ifelse(if (species == "elk") elk else deer, 1L, 2L)
}

# Shared pieces and pairs with inconsistent eligible polygon classes are
# reported separately (0). NA means no eligible polygon covers this item.
single_group <- function(memberships, classes) {
  vapply(memberships, function(ids) {
    values <- unique(classes[ids])
    values <- values[!is.na(values)]
    if (!length(values)) return(NA_integer_)
    if (length(values) > 1) return(0L)
    values[[1]]
  }, integer(1), USE.NAMES = FALSE)
}

comparison_groups <- function(cache, m, ids, mode, species, rule, cutoff, surveyed = TRUE) {
  by_area <- mode == "area"
  labels <- if (species == "multi") {
    names(area_colors)
  } else if (!by_area) {
    c("Inside", "Outside")
  } else switch(rule,
    any = c("Intersects", "No overlap"),
    threshold = c(paste0("At least ", cutoff, "%"), paste0("Below ", cutoff, "%")),
    full = c("Fully inside", "Fully outside"))
  colors <- if (species == "multi") unname(area_colors) else {
    c(switch(species, elk = "#ad4f17", deer = "#6947ad", either = "#007b78"), "#597483")
  }
  groups <- seq_along(labels)
  if (!surveyed) {
    stopifnot(!by_area)
    return(list(labels = labels, colors = colors, polygons = vector("list", length(groups)),
                hectares = rep(NA_real_, length(groups)), by_area = FALSE, conflict_ha = 0,
                pairs = comparison_zones(species)[cache$zone]))
  }
  eligible <- seq_len(nrow(m)) %in% ids
  excluded <- 0L
  conflict_ha <- 0
  if (by_area) {
    classes <- polygon_classes(m, species, rule, cutoff)
    classes[!eligible] <- NA_integer_
    excluded <- sum(is.na(classes[ids]))
    polygons <- lapply(groups, function(i) which(classes == i))
    pieces <- single_group(cache$owners, classes)
    pairs <- single_group(cache$membership, classes)
    size <- rowSums(cache$ha)
    hectares <- vapply(groups, function(i) sum(size[which(pieces == i)]), numeric(1))
    conflict_ha <- sum(size[which(pieces == 0L)])
  } else {
    # Split the union of the chosen survey polygons by the actual spatial
    # footprint. A partial survey can contribute positive area in several groups.
    zones <- comparison_zones(species)
    members <- lapply(cache$owners, intersect, y = ids)
    keep <- lengths(members) > 0
    parts <- lapply(groups, function(i) rowSums(cache$ha[, zones == i, drop = FALSE]))
    polygons <- lapply(parts, function(ha) unique(unlist(members[ha > 0], use.names = FALSE)))
    hectares <- vapply(parts, function(ha) sum(ha[keep]), numeric(1))
    pairs <- zones[cache$zone[cache$locations]]
    included <- vapply(cache$membership, function(keys) any(eligible[keys]), logical(1))
    pairs[!included] <- NA_integer_
  }
  list(labels = labels, colors = colors, polygons = polygons, hectares = hectares,
       pairs = pairs, by_area = by_area, excluded = excluded, conflict_ha = conflict_ha)
}

# Rows are original CSV positions. A category at a repeated pair contributes
# one location, even when multiple selected records share that same value.
comparison_summary <- function(groups, cache, rows, location, code) {
  pair <- match(location[rows], cache$locations)
  group <- groups$pairs[pair]
  category <- code$index[rows]
  n <- length(code$labels)
  keys <- seq_along(groups$labels)
  counts <- locations <- presence <- matrix(0L, n, length(keys))
  total <- unique_n <- blank <- integer(length(keys))
  for (i in keys) {
    at <- which(group == i)
    p <- pair[at]
    k <- category[at]
    total[i] <- length(at)
    unique_n[i] <- length(unique(p))
    blank[i] <- sum(code$values[k] == "")
    counts[, i] <- tabulate(k, n)
    distinct <- !duplicated(data.frame(p, k))
    locations[, i] <- tabulate(k[distinct], n)
    if (groups$by_area) {
      # Presence is an indicator per original polygon, never a sum of records.
      for (j in unique(k)) {
        members <- unlist(cache$membership[unique(p[k == j])], use.names = FALSE)
        presence[j, i] <- length(intersect(groups$polygons[[i]], members))
      }
    }
  }
  summary <- data.frame(group = groups$labels, polygons = lengths(groups$polygons),
                        hectares = groups$hectares, records = total, locations = unique_n,
                        blanks = blank)
  conflict <- which(group == 0L)
  list(summary = summary, counts = counts, locations = locations, presence = presence,
       conflict_n = length(conflict), conflict_pairs = length(unique(pair[conflict])))
}

comparison_values <- function(result, measure) {
  s <- result$summary
  divide <- function(x, by) {
    by[by == 0] <- NA_real_
    sweep(x, 2L, by, "/")
  }
  category_shares <- function(x) {
    denom <- rowSums(x)
    denom[denom == 0] <- NA_real_
    100 * sweep(x, 1L, denom, "/")
  }
  switch(measure, records = result$counts,
         pairs = result$locations,
         record_share = category_shares(result$counts),
         pair_share = category_shares(result$locations),
         composition = 100 * divide(result$counts, s$records),
         density = divide(result$counts, s$hectares),
         locations = divide(result$locations, s$hectares),
         presence = 100 * divide(result$presence, s$polygons))
}

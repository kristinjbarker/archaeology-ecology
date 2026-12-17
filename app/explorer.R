# Pure helpers for filtering and display. Row numbers only index this cache.
fields <- c(CL = "Material class", EL = "Item description", MAT = "Material / segment",
            POR = "Portion / completeness", OB_SR = "Obsidian source",
            UTMt = "Coordinate method", YEAR = "Year recorded", TIME = "Chronologic group",
            CON = "Context", CON2 = "Second context", PROVT = "Provenience type",
            OWN = "Owner", HT = "Thermal alteration", CTX = "Dorsal cortex",
            PP_TYPE = "Projectile point type", BASE = "Base", OUTL = "Outline",
            BLD = "Blade", XSEC = "Cross section", CLCT = "Collection", MOLD = "Mold")
count_text <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)

# Exact matching only. Do not collapse whitespace, blanks, or conflicting meanings.
make_codes <- function(records, dictionary) {
  build_field <- function(field) {
      values <- sort(unique(records[[field]]), method = "radix")
      d <- dictionary[dictionary$name == field & dictionary$typeDefinition != "NA", ]
      meanings <- split(d$typeDefinition, d$type)
      labels <- vapply(values, function(value) {
        if (!nzchar(value)) return("(Blank)")
        code <- if (trimws(value) != value) paste0("[", value, "]") else value
        defs <- unique(meanings[[value]])
        if (!length(defs)) return(if (nrow(d)) paste(code, "(unresolved)") else code)
        paste0(code, " \u00b7 ", paste(defs, collapse = " / "),
               if (length(defs) > 1) " (ambiguous)" else "")
      }, character(1), USE.NAMES = FALSE)
      # Assign colors before filtering so the same code keeps its color.
      palette <- grDevices::hcl((seq_along(values) * 137.51 + 64) %% 360,
                              c = 66, l = c(43, 57, 37))
      palette <- rep_len(palette, length(values))
      palette[values == ""] <- "#8b959b"
      list(values = values, labels = labels, colors = palette,
           index = match(records[[field]], values))
  }
  setNames(lapply(names(fields), build_field), names(fields))
}

matching_rows <- function(codes, filters, inside, coverage, selection) {
  keep <- rep(TRUE, length(inside))
  if (coverage == "inside") keep <- inside
  if (coverage == "outside") keep <- !inside
  if (!is.null(selection)) keep <- keep & selection
  for (field in names(filters)) {
    if (length(filters[[field]])) keep <- keep & codes[[field]]$index %in% filters[[field]]
  }
  which(keep)
}

point_style <- function(locations, categories, unique_mode) {
  if (!unique_mode) return(list(loc = locations, color = categories))
  first <- !duplicated(locations)
  loc <- locations[first]
  color <- categories[first]
  group <- match(locations, loc)
  mixed <- unique(group[categories != color[group]])
  if (length(mixed)) color[mixed] <- 0L
  list(loc = loc, color = color)
}

# Sort numeric fields numerically without coercing or overwriting their raw text.
order_rows <- function(rows, values, descending) {
  value <- values[rows]
  if (is.numeric(value)) return(rows[order(value, decreasing = descending, na.last = TRUE)])
  value[value == ""] <- NA_character_
  number <- suppressWarnings(as.numeric(value))
  if (all(is.na(value) | is.finite(number))) value <- number
  rows[order(value, decreasing = descending, na.last = TRUE)]
}

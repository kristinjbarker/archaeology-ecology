# Keep the cache off synced project drives. For a project-local, unshared
# checkout, ARCH_MAP_DIR can point to an absolute path under data/processed/.
map_directory <- function() {
  override <- Sys.getenv("ARCH_MAP_DIR")
  if (nzchar(override)) return(override)
  if (.Platform$OS.type == "windows") {
    return(file.path(Sys.getenv("LOCALAPPDATA"), "archaeology-ecology", "map"))
  }
  tools::R_user_dir("archaeology-ecology", "data")
}

map_file <- file.path(map_directory(), "explorer-v1.rds")
census_file <- file.path(map_directory(), "census-migration-v1.rds")
comparison_file <- file.path(map_directory(), "comparison-v1.rds")
observation_file <- file.path(map_directory(), "observation-migration-v1.rds")

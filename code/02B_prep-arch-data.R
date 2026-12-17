source("code/00_config.R")

# create shp of raw inventory data
rawArch <- read.csv("data/raw/archaeology/inventory-latePrehistoric/arch-inventory-data.csv")
spArch <- st_as_sf(rawArch, coords = c("EAST", "NORTH"), crs = crs_arch, remove = FALSE)
st_write(spArch, "data/processed/arch-inventory-data.shp", delete_layer = TRUE)

# 


#### USER-SPECIFIC INFO (FILE PATHS ETC) ####

    # Override these environment variables for a different OSGeo4W installation.
    osgeo4w_root <- Sys.getenv("OSGEO4W_ROOT",
      unset = file.path(Sys.getenv("LOCALAPPDATA"), "Programs/OSGeo4W"))
    osgeo4w_grass_subdir <- Sys.getenv("OSGEO4W_GRASS_SUBDIR", unset = "apps/grass/grass85")
    osgeo4w_python_subdir <- Sys.getenv("OSGEO4W_PYTHON_SUBDIR", unset = "apps/Python312")


#### PACKAGES ####

    ## (list needed; install missing; load all)
    packages <- c(
      "here", # id root folder
      "lubridate", # datetimes
      "cowplot", # muti-panel plotting
      "sf", # tidy spatdat
      "stringr", # cleaning names etc
      "skimr",  # wrangling data
      "terra", # raster data
      "fs", # something spatial
      "spatialEco", # circular tpi
      "rgrass", # solar radiation
      "tidyverse") # life
    ipak <- function(pkg){
      new.pkg <- pkg[!(pkg %in% installed.packages()[, "Package"])]
      if (length(new.pkg)) 
        install.packages(new.pkg, dependencies = TRUE)
      sapply(pkg, require, character.only = TRUE)
    }    
    ipak(packages) ; rm(ipak, packages)

    
#### DATA INFO ####

    # spatial projections  
    ll <- "EPSG:4326"   # WGS 84 geographic (lon/lat, degrees)
    utm <- "EPSG:3742"   # NAD83(HARN) / UTM zone 12N (meters)
    

    # projections of data
    crs_arch <- "EPSG:32612"  # EAST / NORTH in the inventory CSV: WGS84 UTM zone 12N
    crs_ung <- utm


#### COMMON UNIT CONVERSIONS ####

    km2mi <- function(kms) {
      return(kms*0.6213712)
    }
    
    mi2km <- function(mis) {
      return(mis/0.6213712)
    }
    
    
#### FUNCTIONS ####

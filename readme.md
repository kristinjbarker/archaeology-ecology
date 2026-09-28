# archaeology-ecology

## Setup and software

- Open `archaeology-ecology.Rproj` in RStudio. Project-internal paths are relative to the project root; no manual working-directory change is needed.
- Install R and RStudio. `code/00_config.R` lists the R packages and installs missing packages when sourced, then loads them. DEM preparation uses `terra` and `sf` (including GDAL); solar calculations additionally use `rgrass` and GRASS GIS.
- Solar scripts currently assume a Windows OSGeo4W installation containing GRASS and Python. External software paths are configured in `code/00_config.R` through environment variables, set before sourcing scripts:
  - `OSGEO4W_ROOT`: installation root; defaults to the current user's `%LOCALAPPDATA%/Programs/OSGeo4W`.
  - `OSGEO4W_GRASS_SUBDIR`: defaults to `apps/grass/grass85`, relative to that root.
  - `OSGEO4W_PYTHON_SUBDIR`: defaults to `apps/Python312`, relative to that root.
- Use R's normal package library locations. Start solar runs in a fresh R session without an active GRASS session.

## Required inputs

Data are generally excluded from Git; obtain the inputs or existing processed products separately.

- **DEM preparation:** approximately 1/3-arc-second NAD83 USGS elevation TIFFs in `data/raw/environment/dem/`, plus `data/processed/arch-studyarea.shp` and its sidecar files. Supply the study boundary beforehand; its preparation is not implemented in the numbered scripts.
- **Solar:** the canonical DEM in `data/processed/environment/dem_analysis_30m_epsg3742_mean.tif`, plus the solar-terrain DEM and eligibility mask in the selected intermediate DEM run folder. `01B` currently defaults to `data/intermediate/dem30_20260923_182040/`.
- **Migration:** species subfolders in `data/raw/wildlife/`, containing USGS route/line shapefiles (filenames matching `(Routes|Lines).*\.shp`), and the canonical analysis DEM.
- **Archaeology:** `data/raw/archaeology/inventory-latePrehistoric/arch-inventory-data.csv`.
- **Current TPI draft / resolution benchmark:** the existing fine DEM at `data/intermediate/dem_utms.tif`; current `01A` does not recreate this older intermediate.

## Workflow and execution

The intended numbered order is below; this is not yet an unattended, complete pipeline.

| Script in `code/` | Purpose / current status |
|---|---|
| `00_config.R` | Packages, coordinate systems, and external software settings. |
| `01A_prep-dem.R` | Prepare the canonical 30 m DEM, surrounding solar terrain, masks, and coverage diagnostics. |
| `01B_prep-solar.R` | Calculate terrain-surface winter/summer solar irradiation on the canonical grid. |
| `01C_prep-tpi_costsurface.R` | TPI/cost-surface work in progress; contains alternative attempts and miscellaneous stacking code. Review before running. |
| `01D_prep-streams.R` | Empty placeholder for stream preprocessing. |
| `01E_stack-envt.R` | Empty placeholder for environmental stacking. |
| `02A_prep-migration.R` | Prepare migration-area polygons and binary rasters; requires the canonical DEM. |
| `02B_prep-arch-data.R` | Convert archaeology inventory coordinates to a point shapefile. |

**Reuse valid processed outputs.** DEM and solar calculations are expensive; do not rerun them simply to work on later stages. `01A` and `01B` refuse to overwrite their existing outputs. Other scripts can execute immediately when sourced and may overwrite or append outputs; inspect them before rerunning.

For an intentional new DEM/solar run, after arranging inputs and output locations:

```r
source("code/00_config.R")
source("code/01A_prep-dem.R")
dem_dir <- prepare_analysis_dems()
source("code/01B_prep-solar.R")
prepare_solar_covariates(dem_dir = dem_dir)
```

Sourcing `01A` or `01B` does not start terrain calculations; the function calls do. Passing `dem_dir` explicitly selects the newly created DEM work folder instead of `01B`'s dated default. Migration and archaeology processing do not require rerunning solar.

## Optional checks and benchmarks

These scripts in `code/` are separate from production:

- `benchmark_solar_resolution.R`: fine versus 30 m solar comparison; source, then explicitly call `run_solar_resolution_benchmark()`.
- `benchmark_solar_timestep.R`: temporal-step comparison using a specific saved resolution-benchmark run; **runs immediately when sourced**.
- `validate_transformed_footprints.R`: synthetic averaging validation; source, then explicitly call `run_footprint_validation()`.
- `quicklook_archData.Rmd` and `quicklook_ungData.Rmd`: exploratory reports with their own input references.

## Output locations

- `data/processed/`: final/canonical products; `environment/` contains the analysis DEM and seasonal solar means/stacks.
- `data/intermediate/`: work files, validity masks, and dated DEM/solar folders containing supporting terrain and GRASS workspaces.
- `zOldMisc/benchmark results/`: archived benchmark/test artifacts; the optional scripts also write new test runs here. The timestep benchmark reads an existing run from this location.
- Everything under `zOldMisc/` is archived/non-production material and is not a prerequisite for the production DEM/solar workflow.

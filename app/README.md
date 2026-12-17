# Field atlas

## Start the map

Open the project in RStudio and run this from the project root in an R 4.6 session.

~~~r
shiny::runApp("app", host = "127.0.0.1", launch.browser = TRUE)
~~~

Or run the following in PowerShell on the current Windows installation.

~~~powershell
Set-Location -LiteralPath 'C:\Users\Kristin\Dropbox\Documents\Collaborations\archaeology-ecology'
& 'C:\Program Files\R\R-4.6.1\bin\Rscript.exe' --vanilla -e "shiny::runApp('app', host='127.0.0.1', launch.browser=TRUE)"
~~~

Stop the server with the RStudio Stop button or Ctrl+C in PowerShell.
Run only on a trusted local computer. Do not publish the app or forward its port.
The map uses local assets and sends location geometry to the local browser.
The record drawer and detail panels can show sensitive information.

The current caches are already prepared. Windows uses
%LOCALAPPDATA%\archaeology-ecology\map\ outside the synced checkout.
Treat explorer-v1.rds, census-migration-v1.rds, comparison-v1.rds and observation-migration-v1.rds as sensitive.
The app checks that each file belongs to the same snapshot at launch.
Without the census file the original observation explorer is still available.
Without the comparison file the map and census controls remain available.
Without the observation file, Compare still works on censused ground.
No raw files, GIS processing tools or online basemap services are needed to open the map.
Runtime packages are shiny, leaflet, htmlwidgets and htmltools.

## Explore the data

- The map opens with every archaeological record. Use the menu button for controls on smaller screens.
- **Display** changes layer visibility and the coloring field. Wildlife routes load on first use. **Fit routes** includes visible linework beyond the terrain image. The hillshade is a regional backdrop and will look soft at high zoom.
- **Observation distances** sets the species for map coloring, filtering and record details. Choose **Migration area**, **Distance to line** or **Signed boundary distance** under **Color observations by**. The distance legend uses a square-root scale to give more contrast near zero. Filter by membership and/or an inclusive distance range in metres. Leave either bound blank for no limit. **Clear** removes these filters and any distance highlight. The map species and comparison species are independent.
- **Records** includes census membership and the membership, line distance and signed distance for both species alongside the original fields. Distance columns sort numerically. The map card shows distances for the active map species.
- **Geography** restricts results by inventory coverage and optionally one polygon or a frozen map extent. Click a polygon or choose **Select view** to replace the spatial selection. Panning or hiding a layer leaves the selection intact. Turn observations off to reach polygons beneath dense points. **Clear geography** resets only geographic constraints.
- **Attributes** accepts multiple values in each dropdown. Values within a field are alternatives. Each active field must match. Expand **More filters** for the full list. **Clear filters** resets these dropdowns only.
- **Coordinates** draws one mark for each exact original EAST and NORTH string pair among the matching rows. A purple ring indicates more than one color value. No distance tolerance, jitter or inferred location is used. The composition panel always counts records. Click a mark to step through the matching rows at that pair, including their coordinate methods.
- **Records** opens the table. Choose a field and search its text, code or displayed label. Table search narrows only the table. Click a heading to sort the underlying field and click a row to zoom to the record. A map click selects a row and its page when it matches the table search. **This coordinate** restricts the table to the focused pair. The detail card exposes every original field.
- Labels come from datadictionary-tidy.csv. Blank values, unresolved codes and ambiguous definitions remain distinct. Brackets show leading or trailing whitespace. The app makes no inference about survey effort, human activity, migration behavior or independent analytical units.

## Compare census areas with migration

The census layer uses the same inventory polygons as the original map.

1. Under **Census areas**, choose a polygon color. The legend uses separate colors for the categories and a fixed 0–100% scale for coverage. Distance scales range from zero to the maximum for that metric across all census areas. Darker blues indicate more coverage or shorter distances.
2. Select one or more **Mapped overlap** categories. Under **Coverage & distance filters**, choose a percentage metric and a distance metric. Enter any combination of lower and upper bounds. Bounds are inclusive and blank limits are unrestricted. Filters combine across controls. **Fit areas** frames matching polygons.
3. Enable **Only observations in matching areas** to restrict observations to the union of the matching polygons. A record in several polygons appears once. The restriction combines with any existing geography and attribute filters. Clearing area filters keeps this checkbox unchanged.
4. Click a polygon to select it and see its metrics. **Clear polygon selection** releases that selection while retaining the area filters. Closing the popup alone keeps the selection. **Clear geography** also clears the view selection, inventory coverage restriction and matching-areas checkbox. Clear attribute filters as well to restore every observation.
5. Open **Records** and choose **Census areas**. The table shows one row per matching polygon, including those without archaeological observations. Sort by any heading or click a row to zoom to the feature. Switch back to **Observations** for the original record table.

### Reading the metrics

Each species has a yes/no intersection flag, percent coverage, minimum distance to its mapped area and minimum distance to its mapped linework. Distances are in metres from the entire census polygon. Touching or intersecting geometries have zero separation. A boundary-only contact counts as an intersection and covers zero area.

**Either species** measures the percentage covered by the union, counting the shared portion once. **Shared footprint** measures the percentage covered at the same places by both species. **Both species** in the category field only requires that each mapped area intersects the census polygon, potentially in separate places. The denominator for every percentage is the full area of that census polygon. **Neither** means no intersection with these mapped migration areas. Ungulate use remains possible.

Values are rounded for display. Sorting and filtering use the underlying numbers, allowing for floating-point rounding at exact filter bounds.

## Compare archaeological observations

Open **Compare** in the header. Use **Back to map** to return to your existing map view. The counts in the header still refer to the map. Use the panel's summary table for comparison totals.

The initial view compares **Material class** inside and outside mapped **Elk** areas across **All observations**. Read **Composition (%)** down each column to compare the mix of material within each migration group. Choose **Records inside (%)** or **Locations inside (%)** and read across a row to see how one category splits between inside and outside. Check the sample sizes above the bars, especially when the groups differ greatly in size.

### Scope and grouping

- **Data scope** includes all observations, only those within any census area or only those outside every census area. Boundary contact counts as inside. Elk and mule deer can be explored separately in all three scopes.
- **Apply attribute filters** is on by default and uses the sidebar's archaeological filters. These restrict records without removing surveyed hectares or polygons. Map clicks, view selections, map coverage and migration filters, highlights, table searches and layer visibility have no effect on comparisons.
- Choose **Within census areas** for surveyed hectares, rates, optional **Apply census area filters** and the original composition controls for whole polygons, either species and multispecies groups. Applying census area filters restricts both the ground and the observations to matching polygons. Per-hectare measures are unavailable for all observations or outside census areas because surveyed extent is unknown there.
- **Census area** assigns each eligible polygon to a group. **Any intersection** includes a boundary touch. **Coverage cutoff** separates polygons at or above the chosen percentage from those below it. The initial 50% is an adjustable display setting. **Fully inside vs. fully outside** keeps polygons with 100% coverage or no intersection, excluding intermediate coverage and boundary-only contact. A tiny numerical tolerance handles floating-point rounding.
- **Observation location** assigns each original recorded coordinate pair to its actual mapped footprint, counting boundary points as inside. Each polygon contributes only its surveyed hectares in each group. The census area count includes polygons with positive ground in that group. A partially covered polygon can appear in several such counts, so those counts cannot be added across groups.
- **Either species** uses the union of the elk and mule deer areas. **Multispecies** compares elk only, mule deer only, both and neither. For polygons, the chosen rule applies to each species separately. With the cutoff, “neither” means neither species reaches the cutoff. With the full-coverage rule, a polygon partially overlapping either species is excluded. For locations, “both” means the coordinate falls in the shared footprint.

### Denominators and overlaps

The summary table reports matching CSV records, unique original coordinate pairs and the number of matching records with a blank value for the chosen attribute. The within-census scope also reports eligible census areas and distinct surveyed hectares. Select a measure under **Show**. Adjacent charts share a scale and category order.

| Measure | Calculation in each group |
|---|---|
| Record count | Matching records in each category |
| Unique locations | Distinct original coordinate pairs with that category |
| Composition (%) | Category count divided by all matching records, including blanks, multiplied by 100 |
| Records inside (%) / Records by group (%) | Group's matching records for a category divided by that category's records across the displayed groups, multiplied by 100 |
| Locations inside (%) / Locations by group (%) | Same calculation using distinct pairs per category |
| Records per hectare | Category count divided by distinct surveyed hectares |
| Unique locations / ha | Distinct original EAST and NORTH pairs in the category divided by distinct surveyed hectares |
| Areas with category (%) | Census mode only. Percentage of all eligible polygons in the group containing at least one matching record in that category, including polygons with zero matches in the denominator |

The same pair may have records in several categories. Each category counts that pair once. The summary counts that pair once overall. Blank values appear as a separate category, and unresolved codes retain their original labels. A zero indicates no matches. A dash indicates an undefined ratio because the denominator is zero. Categories with no matches in any group are hidden when other categories have matches.

Survey polygons are partitioned into disjoint pieces before comparison. In census mode, overlapping ground and records within the same group count once. For polygon presence, each containing polygon can register the category once. When eligible polygons of different groups overlap, the panel reports the shared hectares, matching records and locations separately and excludes them from the group calculations, including category presence. This avoids assigning them to an arbitrary group. In location mode, the mapped location itself determines the group, so all eligible pairs and ground contribute once.

### Explore distances

Choose **Distances** in Compare. The unit here is always a record or a recorded coordinate pair, even if you were comparing whole polygons. The species, scope, attribute and enabled filters still apply. Choose one or more dictionary categories. When the attribute changes, the two most frequent eligible categories are initially selected when available.

- **Nearest line** gives the shortest distance to the original linework. The dotted marker shows the project's 500 m buffer width.
- **Signed boundary** uses the nearest edge of the dissolved species area, including holes. Negative values are inside, zero is on the boundary and positive values are outside. Overlapping buffers can put the boundary far from the closest line. Subtracting 500 m from line distance would give a different result.
- **Records** counts every matching row. **Unique locations** counts each exact original EAST and NORTH pair once in each category it represents. The optional dashed **All eligible reference** includes all eligible observations before choosing plot categories. It counts a shared pair once overall in location mode.
- **Histogram** shows counts in 32 equal-width bins across the displayed range. **Normalized density** uses a common Gaussian smoothing bandwidth from all eligible values (R's bw.nrd0), reflecting at zero for line distances. Each full curve integrates to one. Use a histogram or cumulative plot when all eligible distances are identical. **Cumulative distribution** shows the empirical fraction at or below each distance, including values below the current view.
- **From** and **To** change the displayed interval in metres. **Zoom to middle 95%** sets the limits from the 2.5th and 97.5th percentiles of the eligible reference, rounded outward. This is useful when many observations cluster in a narrow band. **Full range** restores the full view. **N** and **Median** use the entire group. **In view** counts values within the inclusive limits. Zooming leaves the density and cumulative denominators intact.
- **Highlight range on map** marks a snapshot of matching records in yellow and turns observations on. Only records passing the map filters are highlighted. With categories selected, the reference adds no extra highlights. With the reference alone, all eligible records in range qualify. Click the yellow count to clear the highlight. Changing the plot does not update an earlier highlight until you press the button again.

These views describe recorded observations. They do not estimate the probability or intensity of ancient human use, survey effort or detection probability. Many distinct pairs can be very close together. Review **Coordinate method** and compare scopes before interpreting concentrations. Lack of mapped overlap does not demonstrate absence of ungulate use.

## Prepare or validate locally

The display preparation is separate from the numbered scientific workflows. Do not run the 02 scripts to launch the map. From the root, run the following only when a new snapshot is wanted. Set ARCH_MAP_DIR to a new absolute local directory for both preparation and launch if retaining earlier snapshots. Keep caches outside synced folders. In an unshared checkout an absolute path under data/processed/ is already Git-ignored.

~~~r
source("code/03_prep-app.R")
~~~

Preparation uses sf, terra, png and base64enc. It refuses to replace an existing cache.
It reads the CSV as text, assigns EPSG:32612 from the dictionary and uses EPSG:3742 for intersections. A boundary contact counts as inside. All intersecting polygons are retained without multiplying records. Geometry repairs affect only the in-memory inventory copy.

Migration linework uses the source CRS definitions. Display copies use 15 m simplification in the project CRS and omit repeated adjacent vertices at rendering. The local 30 m DEM is resampled to a 180 m Web Mercator display grid before shading. The backdrop and simplified linework are for viewing only.

For a new snapshot, follow base preparation with the census step in the same project and cache directory.

~~~r
source("code/04_prep-census.R")
prepare_census()
~~~

This step uses full-resolution source geometry in EPSG:3742 and follows the same inventory repair as base preparation. It checks for the species-specific migration area shapefiles from 02A in data/processed/wildlife/. If a valid export is unavailable, it buffers the original routes by 500 m and dissolves by species. Short, endpoint-sharing sections retain all original segments and reduce processing time on looping routes. Polygonal approximations of rounded buffer edges can differ slightly from an ideal circle. Only the display copy of each dissolved area is simplified (8 m tolerance). No scientific products are updated. The app reads precomputed metrics and display geometry without running spatial operations.

For a new comparison snapshot, run the following after the census step.

~~~r
source("code/05_prep-comparison.R")
prepare_comparison()
~~~

The comparison step reuses census metrics and point memberships. It uses the same full-resolution area definitions as the census step. When reconstructing the buffers, it screens out route sections beyond the expanded survey bounds. It partitions surveyed ground into non-overlapping pieces, checks coverage against every census polygon and the dissolved footprint, and classifies the original censused pairs. The new file contains memberships, hectares, location classes and a checksum. No spatial operations run when filters or cutoffs change. Preparation refuses to replace an existing cache.

For a new observation snapshot, run the following after the comparison step. If the first three caches are already prepared and match the local sources, only this last preparation step is needed.

~~~r
source("code/06_prep-observations.R")
prepare_observations()
~~~

This step reuses census memberships and the existing full-resolution migration definitions in EPSG:3742. It measures each original pair once for each species, verifies censused memberships against the comparison snapshot and saves a separate local cache. It refuses to replace an existing file. The app looks up these values by pair without duplicating source records or running spatial operations interactively.

Run the following from the root in a fresh R session for aggregate checks against all four caches and the current local sources. Tests additionally use testthat, sf and V8.

~~~r
source("code/validate_app.R")
~~~

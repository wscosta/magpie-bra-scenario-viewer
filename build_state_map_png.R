suppressPackageStartupMessages({
  library(magclass)
  library(terra)
})

# One-off build script: renders data/rds/magpieStatesMapping.rds as a PNG —
# each MAgPIE grid cell tinted by the state it was assigned to, with state
# abbreviations labelled directly on the map (27 categories is well beyond
# what color alone can reliably discriminate, so the label is the primary
# identity channel and the fill is a supporting cue).
# Run manually with: Rscript build_state_map_png.R

BRAZIL_EXT <- c(-74.5, -33.77, -34.73, 5.75)   # xmin, xmax, ymin, ymax — matches 02_shiny_app.R

# Template raster: read a real .mz to get MAgPIE's true global 0.5° grid
# alignment, then crop to the same extent used by every other map in this
# project. Building the template from the point coordinates directly (e.g.
# via terra::rast(pts, resolution = 0.5)) treats each cell-center coordinate
# as a grid corner instead of a center, shifting the whole raster half a cell
# west/south relative to the (correctly georeferenced) shapefiles.
output_dir   <- "output"
scen_folders <- list.dirs(output_dir, recursive = FALSE, full.names = FALSE)
scen_folders <- scen_folders[file.exists(file.path(output_dir, scen_folders, "cell.land_0.5.mz"))]
if (length(scen_folders) == 0) stop("No cell.land_0.5.mz found inside output/")
mz_path <- file.path(output_dir, scen_folders[1], "cell.land_0.5.mz")

land     <- magclass::read.magpie(mz_path)
template <- as.SpatRaster(land[, 1, 1])
terra::crs(template) <- "EPSG:4326"
template <- terra::crop(template, terra::ext(BRAZIL_EXT[1], BRAZIL_EXT[2],
                                              BRAZIL_EXT[3], BRAZIL_EXT[4]))

df     <- readRDS("data/rds/magpieStatesMapping.rds")
states <- sort(unique(df$state))
df$code <- match(df$state, states)

pts <- terra::vect(df, geom = c("x", "y"), crs = "EPSG:4326")
r <- terra::rasterize(pts, template, field = "code")
levels(r) <- data.frame(id = seq_along(states), state = states)

# Hand-picked vivid/saturated palette (high chroma, not the muted defaults
# from hcl.colors) — includes egg-yolk yellow, royal blue, turquoise green,
# blood red, Brazil-flag green, magenta, etc. Assigned in alphabetical UF
# order; with 27 categories, color is a supporting cue, not the sole identity
# channel — direct state-abbreviation labels carry identity on the map.
cols <- c(
  "#FFC600", "#0047AB", "#00A99D", "#B10023", "#009C3B", "#E4007C",
  "#FF7F00", "#6A0DAD", "#0086D6", "#FFEE00", "#D7263D", "#00843D",
  "#BB86FC", "#FF6600", "#1B9E77", "#FF4500", "#4B0082", "#00CED1",
  "#B8860B", "#DC143C", "#228B22", "#FF1493", "#1E90FF", "#7FFF00",
  "#9400D3", "#FF6347", "#20B2AA"
)

states_vect <- terra::vect("data/shapefiles/br_states.shp")
brazil_vect <- terra::vect("data/shapefiles/brasil_wgs84.shp")
centroids   <- terra::centroids(states_vect)

# Individual cell outlines ("fishnet") — one polygon per grid cell, unfilled,
# drawn on top of the categorical fill.
cell_grid <- terra::as.polygons(r, dissolve = FALSE, values = FALSE)

dir.create("maps/mapping", showWarnings = FALSE, recursive = TRUE)
png("maps/mapping/magpieStatesMapping.png", width = 2000, height = 1700, res = 200)
on.exit(dev.off())
terra::plot(
  r,
  col    = cols,
  type   = "classes",
  legend = FALSE,
  mar    = c(2, 1, 3, 1),
  main   = ""
)
plot(cell_grid, add = TRUE, border = "gray40", lwd = 0.2)
plot(states_vect, add = TRUE, border = "gray20", lwd = 0.6)
plot(brazil_vect, add = TRUE, border = "#333333", lwd = 1.5)
text(centroids, labels = centroids$SIGLAUF3, cex = 0.65, font = 2, halo = TRUE)
mtext("MAgPIE Cells by State", side = 3, adj = 1, line = 1.8, cex = 0.85, font = 2)

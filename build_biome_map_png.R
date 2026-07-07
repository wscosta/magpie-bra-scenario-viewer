suppressPackageStartupMessages({
  library(magclass)
  library(terra)
})

# One-off build script: renders data/rds/magpieBiomesMapping.rds as a PNG —
# each MAgPIE grid cell tinted by the biome it was assigned to. Mirrors
# build_state_map_png.R (same aligned template grid, same cell-outline
# "fishnet", same direct labels). Only 6 categories here, so — unlike the
# 27-state map — a legend is a fully safe primary identity channel too.
# Run manually with: Rscript build_biome_map_png.R

BRAZIL_EXT <- c(-74.5, -33.77, -34.73, 5.75)   # xmin, xmax, ymin, ymax — matches 02_shiny_app.R

# Template raster: read a real .mz to get MAgPIE's true global 0.5° grid
# alignment, then crop to the same extent used by every other map in this
# project (see build_state_map_png.R for why this matters — building the
# template from point coordinates directly shifts the whole raster by half a
# cell relative to the shapefiles).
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

df     <- readRDS("data/rds/magpieBiomesMapping.rds")
biomes <- sort(unique(df$biome))
df$code <- match(df$biome, biomes)

pts <- terra::vect(df, geom = c("x", "y"), crs = "EPSG:4326")
r <- terra::rasterize(pts, template, field = "code")
levels(r) <- data.frame(id = seq_along(biomes), biome = biomes)

# Vivid/saturated biome colors, alphabetical order (Amazon, Atlantic Forest,
# Caatinga, Cerrado, Pampa, Pantanal).
cols <- c("#00A651", "#00C2C7", "#E8590C", "#FFB300", "#8BC900", "#0080FF")

biomes_vect <- terra::vect("data/shapefiles/br_biomes.shp")
brazil_vect <- terra::vect("data/shapefiles/brasil_wgs84.shp")

# Individual cell outlines ("fishnet") — one polygon per grid cell, unfilled,
# drawn on top of the categorical fill.
cell_grid <- terra::as.polygons(r, dissolve = FALSE, values = FALSE)

dir.create("maps/mapping", showWarnings = FALSE, recursive = TRUE)
png("maps/mapping/magpieBiomesMapping.png", width = 2000, height = 1700, res = 200)
on.exit(dev.off())
terra::plot(
  r,
  col    = cols,
  type   = "classes",
  plg    = list(x = "bottomleft", cex = 0.9, title = ""),
  mar    = c(2, 1, 3, 1),
  main   = ""
)
plot(cell_grid, add = TRUE, border = "gray40", lwd = 0.2)
plot(biomes_vect, add = TRUE, border = "gray20", lwd = 0.8)
plot(brazil_vect, add = TRUE, border = "#333333", lwd = 1.5)
mtext("MAgPIE Cells by Biome", side = 3, adj = 1, line = 1.8, cex = 0.85, font = 2)

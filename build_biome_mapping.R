suppressPackageStartupMessages({
  library(magclass)
  library(terra)
})

# One-off build script: maps each of MAgPIE's 2901 Brazil grid cells to the
# biome it falls in. Mirrors build_state_mapping.R — same grid source, same
# area-weighted overlap method (more reliable than centroid point-in-polygon
# along jagged biome borders), same neighbour-majority fallback for cells with
# no polygon overlap at all.
# Run manually with: Rscript build_biome_mapping.R

output_dir   <- "output"
scen_folders <- list.dirs(output_dir, recursive = FALSE, full.names = FALSE)
scen_folders <- scen_folders[file.exists(file.path(output_dir, scen_folders, "cell.land_0.5.mz"))]
if (length(scen_folders) == 0) stop("No cell.land_0.5.mz found inside output/")
mz_path <- file.path(output_dir, scen_folders[1], "cell.land_0.5.mz")
message("Using grid from: ", mz_path)

land  <- magclass::read.magpie(mz_path)
parts <- strsplit(magclass::getCells(land), "\\.")
x     <- as.numeric(gsub("p", ".", sapply(parts, `[`, 1)))
y     <- as.numeric(gsub("p", ".", sapply(parts, `[`, 2)))
iso   <- sapply(parts, `[`, 3)

bra_cells <- data.frame(id = seq_len(sum(iso == "BRA")), x = x[iso == "BRA"], y = y[iso == "BRA"])
message(nrow(bra_cells), " Brazil cells found in .mz")

biomes_vect <- terra::vect("data/shapefiles/br_biomes.shp")

# CD_LEGEN1 holds the Portuguese biome name (mis-encoded accents in the raw
# shapefile, e.g. "AMAZ\xd4NIA") — map to the standard English biome names.
biome_pt_to_en <- c(
  "AMAZ\xd4NIA"       = "Amazon",
  "CAATINGA"          = "Caatinga",
  "CERRADO"           = "Cerrado",
  "PAMPA"             = "Pampa",
  "PANTANAL"          = "Pantanal",
  "MATA ATL\xc2NTICA" = "Atlantic Forest"
)
biomes_vect$biome_en <- biome_pt_to_en[as.character(biomes_vect$CD_LEGEN1)]

# Assign each cell to the biome covering the largest share of its 0.5x0.5
# footprint (area-weighted overlap) — see build_state_mapping.R for why this
# beats centroid point-in-polygon at borders.
half <- 0.25
cell_polys <- terra::vect(sapply(seq_len(nrow(bra_cells)), function(i) {
  x0 <- bra_cells$x[i]; y0 <- bra_cells$y[i]
  sprintf("POLYGON((%f %f,%f %f,%f %f,%f %f,%f %f))",
          x0 - half, y0 - half, x0 + half, y0 - half,
          x0 + half, y0 + half, x0 - half, y0 + half,
          x0 - half, y0 - half)
}), crs = "EPSG:4326")
cell_polys$id <- bra_cells$id

overlap <- terra::intersect(cell_polys, biomes_vect)
overlap$area <- terra::expanse(overlap)
overlap_df <- as.data.frame(overlap)[, c("id", "biome_en", "area")]
best <- overlap_df[order(overlap_df$id, -overlap_df$area), ]
best <- best[!duplicated(best$id), ]

match_biome <- setNames(rep(NA_character_, nrow(bra_cells)), bra_cells$id)
match_biome[as.character(best$id)] <- best$biome_en
match_biome <- unname(match_biome[as.character(bra_cells$id)])
message(sum(is.na(match_biome)), " cells have no polygon overlap at all (pure offshore/gap cells)")

# Remaining unmatched cells fall back to the majority biome among their
# already-resolved 0.5° grid neighbours.
key <- function(cx, cy) paste(round(cx, 2), round(cy, 2))
offsets <- expand.grid(dx = c(-0.5, 0, 0.5), dy = c(-0.5, 0, 0.5))
offsets <- offsets[!(offsets$dx == 0 & offsets$dy == 0), ]

repeat {
  na_idx <- which(is.na(match_biome))
  if (length(na_idx) == 0) break
  progressed <- FALSE
  lookup <- setNames(match_biome, key(bra_cells$x, bra_cells$y))
  for (i in na_idx) {
    nb_key <- key(bra_cells$x[i] + offsets$dx, bra_cells$y[i] + offsets$dy)
    nb_biomes <- lookup[nb_key]
    nb_biomes <- nb_biomes[!is.na(nb_biomes)]
    if (length(nb_biomes) > 0) {
      match_biome[i] <- names(sort(table(nb_biomes), decreasing = TRUE))[1]
      progressed <- TRUE
    }
  }
  if (!progressed) break
}

# Any cell still unresolved (isolated with no classified neighbours at all —
# the remote Atlantic islands, e.g. Trindade e Martim Vaz) is assigned
# Atlantic Forest directly, rather than nearest-polygon distance.
na_idx <- which(is.na(match_biome))
if (length(na_idx) > 0) {
  match_biome[na_idx] <- "Atlantic Forest"
  message(length(na_idx), " isolated (Atlantic island) cells assigned Atlantic Forest")
}

magpieBiomesMapping <- data.frame(x = bra_cells$x, y = bra_cells$y, biome = match_biome)

dir.create("data/rds", showWarnings = FALSE, recursive = TRUE)
saveRDS(magpieBiomesMapping, "data/rds/magpieBiomesMapping.rds")
message("Saved data/rds/magpieBiomesMapping.rds — ", nrow(magpieBiomesMapping), " cells mapped to biomes")

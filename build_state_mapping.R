suppressPackageStartupMessages({
  library(magclass)
  library(terra)
})

# One-off build script: maps each of MAgPIE's 2901 Brazil grid cells to the
# state it falls in. The grid/cell set is identical across scenarios, so any
# scenario's cell.land_0.5.mz works as the coordinate source.
# Run manually with: Rscript build_state_mapping.R

output_dir   <- "output"
scen_folders <- list.dirs(output_dir, recursive = FALSE, full.names = FALSE)
scen_folders <- scen_folders[file.exists(file.path(output_dir, scen_folders, "cell.land_0.5.mz"))]
if (length(scen_folders) == 0) stop("No cell.land_0.5.mz found inside output/")
mz_path <- file.path(output_dir, scen_folders[1], "cell.land_0.5.mz")
message("Using grid from: ", mz_path)

# Cell names are "x.y.ISO3" (e.g. "-60p25.4p75.BRA"), with "p" standing in for
# the decimal point. Parsing this directly gives the authoritative set of
# Brazil cells as assigned by MAgPIE — 2901 of them — independent of any
# shapefile-based country mask (which can include/exclude a different set of
# cells, since a 0.5° cell straddling a border is assigned to a single
# country by MAgPIE but its centroid may sit outside that country's polygon).
land  <- magclass::read.magpie(mz_path)
parts <- strsplit(magclass::getCells(land), "\\.")
x     <- as.numeric(gsub("p", ".", sapply(parts, `[`, 1)))
y     <- as.numeric(gsub("p", ".", sapply(parts, `[`, 2)))
iso   <- sapply(parts, `[`, 3)

bra_cells <- data.frame(id = seq_len(sum(iso == "BRA")), x = x[iso == "BRA"], y = y[iso == "BRA"])
message(nrow(bra_cells), " Brazil cells found in .mz")

states_vect <- terra::vect("data/shapefiles/br_states.shp")

# Assign each cell to the state covering the largest share of its 0.5x0.5
# footprint (area-weighted overlap), not just whichever state polygon the
# cell-center point happens to fall in. Centroid point-in-polygon looks
# "wrong" along jagged state borders: a cell can be 90% inside one state but
# have its exact center point fall just across the line into the neighbour,
# picking the wrong state for the whole cell.
half <- 0.25
cell_polys <- terra::vect(sapply(seq_len(nrow(bra_cells)), function(i) {
  x0 <- bra_cells$x[i]; y0 <- bra_cells$y[i]
  sprintf("POLYGON((%f %f,%f %f,%f %f,%f %f,%f %f))",
          x0 - half, y0 - half, x0 + half, y0 - half,
          x0 + half, y0 + half, x0 - half, y0 + half,
          x0 - half, y0 - half)
}), crs = "EPSG:4326")
cell_polys$id <- bra_cells$id

overlap <- terra::intersect(cell_polys, states_vect)
overlap$area <- terra::expanse(overlap)
overlap_df <- as.data.frame(overlap)[, c("id", "SIGLAUF3", "area")]
best <- overlap_df[order(overlap_df$id, -overlap_df$area), ]
best <- best[!duplicated(best$id), ]

match_state <- setNames(rep(NA_character_, nrow(bra_cells)), bra_cells$id)
match_state[as.character(best$id)] <- best$SIGLAUF3
match_state <- unname(match_state[as.character(bra_cells$id)])
message(sum(is.na(match_state)), " cells have no polygon overlap at all (pure offshore/gap cells)")

# Remaining unmatched cells (no overlap with any state polygon — small
# offshore/gap cells) fall back to the majority state among their already-
# resolved 0.5° grid neighbours, which is far more reliable here than nearest
# polygon-boundary distance (that can jump to a distant, non-contiguous part
# of the wrong state).
key <- function(cx, cy) paste(round(cx, 2), round(cy, 2))
offsets <- expand.grid(dx = c(-0.5, 0, 0.5), dy = c(-0.5, 0, 0.5))
offsets <- offsets[!(offsets$dx == 0 & offsets$dy == 0), ]

repeat {
  na_idx <- which(is.na(match_state))
  if (length(na_idx) == 0) break
  progressed <- FALSE
  lookup <- setNames(match_state, key(bra_cells$x, bra_cells$y))
  for (i in na_idx) {
    nb_key <- key(bra_cells$x[i] + offsets$dx, bra_cells$y[i] + offsets$dy)
    nb_states <- lookup[nb_key]
    nb_states <- nb_states[!is.na(nb_states)]
    if (length(nb_states) > 0) {
      match_state[i] <- names(sort(table(nb_states), decreasing = TRUE))[1]
      progressed <- TRUE
    }
  }
  if (!progressed) break
}

# Any cell still unresolved (isolated with no classified neighbours at all —
# true remote islands) falls back to nearest state polygon.
na_idx <- which(is.na(match_state))
if (length(na_idx) > 0) {
  na_pts <- terra::vect(bra_cells[na_idx, c("x", "y")], geom = c("x", "y"),
                         crs = terra::crs(states_vect))
  nearest <- terra::nearest(na_pts, states_vect)
  match_state[na_idx] <- states_vect$SIGLAUF3[nearest$to_id]
  message(length(na_idx), " isolated cells assigned nearest state polygon")
}

magpieStatesMapping <- data.frame(x = bra_cells$x, y = bra_cells$y, state = match_state)

dir.create("data/rds", showWarnings = FALSE, recursive = TRUE)
saveRDS(magpieStatesMapping, "data/rds/magpieStatesMapping.rds")
message("Saved data/rds/magpieStatesMapping.rds — ", nrow(magpieStatesMapping), " cells mapped to states")

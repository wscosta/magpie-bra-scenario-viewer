library(shiny)
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(plotly))
suppressPackageStartupMessages(library(bslib))
suppressPackageStartupMessages(library(magclass))
suppressPackageStartupMessages(library(terra))
suppressPackageStartupMessages(library(leaflet))
suppressPackageStartupMessages(library(leafem))
suppressPackageStartupMessages(library(sf))

# ── Load processed data ───────────────────────────────────────────────────────
# Reprocess whenever output/ folders differ from what is cached in df_magpie.rds
output_folders_available <- function() {
  dirs <- list.dirs("output", recursive = FALSE, full.names = FALSE)
  sort(dirs[file.exists(file.path("output", dirs, "report.rds"))])
}

needs_reprocess <- function() {
  if (!file.exists("data/processed/df_magpie.rds") ||
      !file.exists("data/processed/df_hist.rds")) return(TRUE)
  cached <- sort(unique(readRDS("data/processed/df_magpie.rds")$folder))
  !identical(output_folders_available(), cached)
}

if (needs_reprocess()) source("01_process_data.R")
df_magpie <- readRDS("data/processed/df_magpie.rds")
df_hist   <- readRDS("data/processed/df_hist.rds")

# Cell → biome reference mapping (see build_biome_mapping.R). Used by the
# Region = "Biomes" breakdown on the Land Use tab.
magpie_biomes_mapping <- if (file.exists("data/rds/magpieBiomesMapping.rds"))
  readRDS("data/rds/magpieBiomesMapping.rds") else NULL
BIOME_LEVELS <- c("Amazon", "Atlantic Forest", "Caatinga", "Cerrado", "Pampa", "Pantanal")

# All land-cover elements in cell.land_0.5.mz — the sum of these 7 per cell is
# the cell's total terrestrial area (used both for the Region = "Biomes"
# breakdown and for the crop-area raster formula below).
MZ_LAND_CLASSES <- c("crop", "past", "forestry", "primforest", "secdforest", "urban", "other")

available_scenarios <- sort(unique(df_magpie$folder))
available_types     <- unique(df_magpie$type)   # ASCII, as stored in df_magpie

tab_default_selected <- {
  s <- intersect(c("BRA_capEmissions", "BRA_newMap"), available_scenarios)
  if (length(s) > 0) s else available_scenarios[seq_len(min(2, length(available_scenarios)))]
}

# One toggle switch per scenario (Land Use / Emissions / Crops / Livestock
# sidebars), instead of a checkboxGroupInput multi-select — same pattern as
# map_layer_switches_ui() below for the map Layers toggles.
scenario_switches_ui <- function(prefix) {
  div(class = "scen-group",
      tags$label("Scenarios", class = "control-label"),
      lapply(available_scenarios, function(s)
        input_switch(paste0(prefix, "_scen_", make.names(s)), s,
                     value = s %in% tab_default_selected))
  )
}

get_selected_scenarios_r <- function(input, prefix) {
  available_scenarios[sapply(available_scenarios, function(s)
    isTRUE(input[[paste0(prefix, "_scen_", make.names(s))]]))]
}

# ── Config maps ───────────────────────────────────────────────────────────────
# df_type : name as stored in df_magpie (ASCII)
# hist_type: name in histdatabrazil.csv
# scale   : factor applied to raw MAgPIE values (unit conversion)

landuse_map <- list(
  "Forest"                  = list(df_type = "Forest",                  hist_type = "Forest",                  hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1),
  "Primary Forest"          = list(df_type = "Primary Forest",          hist_type = NA,                        hist_source = NA,           has_hist = FALSE, y_label = "Area (Mha)",      scale = 1),
  "Secondary Forest"        = list(df_type = "Secondary Forest",        hist_type = "Secondary Forest",        hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1),
  "Cropland"                = list(df_type = "Cropland",                hist_type = "Cropland",                hist_source = "IBGE",      has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1),
  "Pastures and Rangelands" = list(df_type = "Pastures and Rangelands", hist_type = "Pastures and Rangelands", hist_source = "LAPIG",     has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1),
  "Other Land"              = list(df_type = "Other Land",              hist_type = "Other Land",              hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1),
  "Urban"                   = list(df_type = "Urban",                   hist_type = "Urban",                   hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1)
)

# Land Use display class → cell.land_0.5.mz element code(s), for the Region =
# "Biomes" breakdown (aggregates the raw cell raster by biome instead of using
# the national report.rds series). "Forest" = the national MIF variable's
# definition: primary + secondary + planted forest ("forestry").
biome_code_map <- list(
  "Forest"                  = c("primforest", "secdforest", "forestry"),
  "Primary Forest"          = "primforest",
  "Secondary Forest"        = "secdforest",
  "Cropland"                = "crop",
  "Pastures and Rangelands" = "past",
  "Other Land"              = "other",
  "Urban"                   = "urban"
)

# Emissions – display names use Unicode subscripts (₂ = ₂, ₄ = ₄)
# df_type holds the ASCII name stored in df_magpie
# CO2: Mt → Gt (÷1000); AWM/BCR/Peatland/SOML: Mt → kt (×1000)
emiss_map <- list(
  "CO₂ AFOLU"                         = list(df_type = "CO2 AFOLU",                    hist_type = "CO2 AFOLU",                    hist_source = "SEEG13", has_hist = TRUE, y_label = "Gt CO₂/yr",  scale = 1/1000, hist_scale = 1/1000, year_min = 2000L, zero_line = TRUE),
  "CH₄ AFOLU"                         = list(df_type = "CH4 AFOLU",                    hist_type = "CH4 AFOLU",                    hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt CH₄/yr",  scale = 1),
  "N₂O AFOLU"                         = list(df_type = "N2O AFOLU",                    hist_type = "N2O AFOLU",                    hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr",  scale = 1),
  "CH₄ Enteric Fermentation"          = list(df_type = "CH4 Enteric Fermentation",     hist_type = "CH4 Enteric Fermentation",     hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt CH₄/yr",  scale = 1),
  "CH₄ Rice"                          = list(df_type = "CH4 Rice",                     hist_type = "CH4 Rice",                     hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt CH₄/yr",  scale = 1),
  "CH₄ Animal Waste Management"       = list(df_type = "CH4 Animal Waste Management",  hist_type = "CH4 Animal Waste Management",  hist_source = "SEEG13", has_hist = TRUE, y_label = "kt CH₄/yr",  scale = 1000, hist_scale = 1000),
  "CH₄ Burning of Crop Residues"      = list(df_type = "CH4 Burning of Crop Residues", hist_type = "CH4 Burning of Crop Residues", hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt CH₄/yr",  scale = 1),
  "N₂O Animal Waste Management"       = list(df_type = "N2O Animal Waste Management",  hist_type = "N2O Animal Waste Management",  hist_source = "SEEG13", has_hist = TRUE, y_label = "kt N₂O/yr",  scale = 1000, hist_scale = 1000),
  "N₂O Burning of Crop Residues"      = list(df_type = "N2O Burning of Crop Residues", hist_type = "N2O Burning of Crop Residues", hist_source = "SEEG13", has_hist = TRUE, y_label = "kt N₂O/yr",  scale = 1000, hist_scale = 1000),
  "N₂O Decay of Crop Residues"        = list(df_type = "N2O Decay of Crop Residues",   hist_type = "N2O Decay of Crop Residues",   hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr",  scale = 1),
  "N₂O Inorganic Fertilizers"         = list(df_type = "N2O Inorganic Fertilizers",    hist_type = "N2O Inorganic Fertilizers",    hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr",  scale = 1),
  "N₂O Manure Applied to Croplands"   = list(df_type = "N2O Manure Applied to Croplands", hist_type = "N2O Manure Applied to Croplands", hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr", scale = 1),
  "N₂O Pasture"                       = list(df_type = "N2O Pasture",                  hist_type = "N2O Pasture",                  hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr",  scale = 1),
  "N₂O Peatland"                      = list(df_type = "N2O Peatland",                 hist_type = "N2O Peatland",                 hist_source = "SEEG13", has_hist = TRUE, y_label = "kt N₂O/yr",  scale = 1000, hist_scale = 1000),
  "N₂O Soil Organic Matter Loss"      = list(df_type = "N2O Soil Organic Matter Loss", hist_type = "N2O Soil Organic Matter Loss", hist_source = "SEEG13", has_hist = TRUE, y_label = "kt N₂O/yr",  scale = 1000, hist_scale = 1000)
)

# Crops: per-crop config (area + production); Yield computed as prod/area in t/ha
# rainfed/irrigated: cell.croparea_0.5_share.mz element codes for this crop,
# used by the Crop Maps tab and the Region = "Biomes" breakdown on the Crops tab
crops_cfg <- list(
  "Soybean"   = list(area_df = "Soybean Area",   prod_df = "Soybean Production",
                     hist_source = "IBGE", moisture = 0.13,
                     rainfed = "soybean.rainfed",     irrigated = "soybean.irrigated"),
  "Maize"     = list(area_df = "Maize Area",     prod_df = "Maize Production",
                     hist_source = "IBGE", moisture = 0.15,
                     rainfed = "maiz.rainfed",         irrigated = "maiz.irrigated"),
  "Sugarcane" = list(area_df = "Sugarcane Area", prod_df = "Sugarcane Production",
                     hist_source = "IBGE", moisture = 0.5,
                     rainfed = "sugr_cane.rainfed",    irrigated = "sugr_cane.irrigated")
)

livestock_map <- list(
  "Ruminant Meat" = list(df_type = "Ruminant Meat", hist_type = "Ruminant Meat", hist_source = "FAOSTAT", has_hist = TRUE, y_label = "Production (Mt)", scale = 1/(1-0.5))
)

# Keep only classes whose df_type is present in df_magpie
filter_map <- function(m) m[sapply(m, function(cfg) cfg$df_type %in% available_types)]
landuse_map   <- filter_map(landuse_map)
emiss_map     <- filter_map(emiss_map)
livestock_map <- filter_map(livestock_map)
crops_cfg     <- crops_cfg[sapply(crops_cfg, function(cfg)
  cfg$area_df %in% available_types && cfg$prod_df %in% available_types)]

# ── Colour palette ────────────────────────────────────────────────────────────
SCENARIO_PALETTE <- c("#1565C0", "#009C3B", "#E65100", "#6A1B9A",
                      "#00838F", "#C62828", "#4527A0", "#AD1457")
COL_HIST <- "#000000"
scenario_colors <- setNames(SCENARIO_PALETTE[seq_along(available_scenarios)],
                            available_scenarios)

hex_to_rgba <- function(hex, alpha = 0.25) {
  r <- strtoi(substr(hex, 2, 3), 16L)
  g <- strtoi(substr(hex, 4, 5), 16L)
  b <- strtoi(substr(hex, 6, 7), 16L)
  sprintf("rgba(%d,%d,%d,%.2f)", r, g, b, alpha)
}

# Shared scenario/historical trace builders — used by every chart in the app
# (main tabs, crops, biome mini-charts) so "Area chart" styling (black outline,
# colour fill at 25% alpha, matching fable-scenario-comparison-brazil) stays
# consistent everywhere instead of being reimplemented per chart function.
add_scenario_trace <- function(p, dat, name, col, chart_type, hover) {
  if (chart_type == "Bar chart") {
    add_trace(p, data = dat, x = ~year, y = ~value, type = "bar", name = name,
             marker = list(color = col, line = list(color = "black", width = 1)),
             hovertemplate = hover)
  } else if (chart_type == "Area chart") {
    add_trace(p, data = dat, x = ~year, y = ~value, type = "scatter", mode = "lines",
             fill = "tozeroy", fillcolor = hex_to_rgba(col, 0.25), name = name,
             line = list(color = "black", width = 1.5), hovertemplate = hover)
  } else {
    add_trace(p, data = dat, x = ~year, y = ~value, type = "scatter", mode = "lines+markers",
             name = name, line = list(color = col, width = 2),
             marker = list(color = col, size = 7), hovertemplate = hover)
  }
}

add_hist_trace <- function(p, hist_data, name, chart_type, hover) {
  if (nrow(hist_data) == 0) return(p)
  if (chart_type == "Bar chart") {
    add_trace(p, data = hist_data, x = ~year, y = ~value, type = "bar", name = name,
             marker = list(color = COL_HIST, line = list(color = "black", width = 1)),
             hovertemplate = hover)
  } else if (chart_type == "Area chart") {
    add_trace(p, data = hist_data, x = ~year, y = ~value, type = "scatter", mode = "lines",
             name = name, line = list(color = "black", width = 1.5, dash = "dash"),
             hovertemplate = hover)
  } else {
    add_trace(p, data = hist_data, x = ~year, y = ~value, type = "scatter", mode = "lines+markers",
             name = name, line = list(color = COL_HIST, width = 2),
             marker = list(color = COL_HIST, size = 7), hovertemplate = hover)
  }
}

# ── Shared layout helper ──────────────────────────────────────────────────────
base_layout <- function(p, title_text, x_max, y_range,
                        y_label = "Area (Mha)", barmode = NULL, x_min = 1995L,
                        zero_line = FALSE, legend_below = FALSE, show_legend = TRUE) {
  is_bar  <- !is.null(barmode)
  x_range <- if (is_bar) c(x_min - 4, x_max + 4) else c(x_min - 1, x_max + 1)

  legend <- if (!show_legend) NULL
    else if (legend_below)
      list(orientation = "h", x = 0.5, y = -0.22, xanchor = "center", yanchor = "top",
           bgcolor = "white", bordercolor = "black", borderwidth = 1)
    else
      list(x = 1.02, y = 1, xanchor = "left", yanchor = "top",
           bgcolor = "white", bordercolor = "black", borderwidth = 1)

  shapes <- list(list(type = "rect", xref = "paper", yref = "paper",
                      x0 = 0, x1 = 1, y0 = 0, y1 = 1,
                      line = list(color = "black", width = 1),
                      fillcolor = "rgba(0,0,0,0)"))
  if (zero_line)
    shapes <- c(list(list(type = "line", xref = "paper", yref = "y",
                          x0 = 0, x1 = 1, y0 = 0, y1 = 0,
                          line = list(color = "grey", dash = "dash", width = 1))),
                shapes)
  if (x_max > 2020 && !is_bar)
    shapes <- c(list(list(type = "line", x0 = 2020, x1 = 2020,
                          yref = "paper", y0 = 0, y1 = 1,
                          line = list(color = "grey", dash = "dash", width = 1.5))),
                shapes)

  p %>% plotly::layout(
    title  = list(text = paste0("<b>", title_text, "</b>"),
                  font = list(color = "black", size = 15)),
    xaxis  = list(title = "", tickvals = seq(x_min, x_max, 5), range = x_range,
                  ticks = "outside", ticklen = 6, tickcolor = "white", gridcolor = "#CCCCCC"),
    yaxis  = list(title = y_label, range = y_range,
                  ticks = "outside", ticklen = 6, tickcolor = "white", gridcolor = "#CCCCCC"),
    legend = legend, showlegend = show_legend,
    margin = if (!show_legend)    list(l = 70, r = 20,  t = 50, b = 50)
             else if (legend_below) list(l = 70, r = 20,  t = 50, b = 90)
             else                    list(l = 70, r = 160, t = 50, b = 50),
    shapes = shapes, barmode = barmode,
    bargap = if (is_bar) 0.5 else NULL, bargroupgap = if (is_bar) 0.15 else NULL,
    plot_bgcolor = "white", paper_bgcolor = "white"
  )
}

# ── Generic data helpers ──────────────────────────────────────────────────────
# cfg$df_type  : ASCII name for df_magpie lookup
# cfg$year_min : optional first year (default 1995); CO₂ AFOLU uses 2000
# cfg$zero_line: if TRUE, draw horizontal reference at y=0 and ignore zero_base

get_year_min <- function(cfg) if (!is.null(cfg$year_min)) cfg$year_min else 1995L

get_hist_cfg <- function(cfg, x_max) {
  if (!cfg$has_hist) return(tibble(year = integer(), value = numeric()))
  hs <- if (!is.null(cfg$hist_scale)) cfg$hist_scale else 1
  df_hist %>%
    filter(type == cfg$hist_type, source == cfg$hist_source,
           year >= get_year_min(cfg), year <= x_max) %>%
    mutate(value = value * hs) %>%
    select(year, value)
}

get_scen <- function(cfg, folder, x_max) {
  df_magpie %>%
    filter(folder == !!folder, type == cfg$df_type,
           year >= get_year_min(cfg), year <= x_max) %>%
    arrange(year) %>%
    mutate(value = value * cfg$scale) %>%
    select(year, value)
}

calc_y_range_all <- function(cfg, folders, x_max, zero_base = TRUE) {
  scen_vals <- bind_rows(lapply(folders, get_scen, cfg = cfg, x_max = x_max))$value
  hist_vals <- get_hist_cfg(cfg, x_max)$value
  all_vals  <- c(scen_vals, hist_vals)
  if (length(all_vals) == 0 || all(is.na(all_vals))) return(c(0, 1))
  pad      <- diff(range(all_vals, na.rm = TRUE)) * 0.05
  use_zero <- zero_base && !isTRUE(cfg$zero_line) && min(all_vals, na.rm = TRUE) >= 0
  y_min    <- if (use_zero) 0 else min(all_vals, na.rm = TRUE) - pad
  c(y_min, max(all_vals, na.rm = TRUE) + pad)
}

# ── Region = "Biomes" data helpers (Land Use tab) ─────────────────────────────
# Aggregates cell.land_0.5.mz by biome using magpie_biomes_mapping (x, y, biome).
# Cached per folder since read.magpie() is expensive.
.biome_land_cache <- new.env(parent = emptyenv())

build_biome_landuse <- function(folder) {
  key <- make.names(folder)
  if (exists(key, envir = .biome_land_cache)) return(get(key, envir = .biome_land_cache))

  mz_path <- file.path("output", folder, "cell.land_0.5.mz")
  if (is.null(magpie_biomes_mapping) || !file.exists(mz_path)) {
    agg <- tibble(year = integer(), code = character(), biome = character(), value = numeric())
    assign(key, agg, envir = .biome_land_cache)
    return(agg)
  }

  land  <- magclass::read.magpie(mz_path)   # Mha
  parts <- strsplit(magclass::getCells(land), "\\.")
  cx    <- as.numeric(gsub("p", ".", sapply(parts, `[`, 1)))
  cy    <- as.numeric(gsub("p", ".", sapply(parts, `[`, 2)))
  iso   <- sapply(parts, `[`, 3)
  bra   <- which(iso == "BRA")

  biome_of <- magpie_biomes_mapping$biome[match(
    paste(round(cx[bra], 4), round(cy[bra], 4)),
    paste(round(magpie_biomes_mapping$x, 4), round(magpie_biomes_mapping$y, 4)))]

  years <- magclass::getYears(land, as.integer = TRUE)
  codes <- intersect(MZ_LAND_CLASSES, magclass::getNames(land))

  rows <- list()
  for (code in codes) {
    arr <- as.array(land[bra, , code])[, , 1]   # cells x years
    for (j in seq_along(years))
      rows[[length(rows) + 1]] <- data.frame(
        year = years[j], code = code, biome = biome_of, value = arr[, j]
      )
  }
  long <- bind_rows(rows)
  agg  <- long %>% filter(!is.na(biome)) %>%
    group_by(year, code, biome) %>% summarise(value = sum(value), .groups = "drop")
  assign(key, agg, envir = .biome_land_cache)
  agg
}

# Sums the code(s) behind a Land Use display class, per biome
get_biome_scen <- function(display_name, folder, x_max, year_min = 1995L) {
  codes <- biome_code_map[[display_name]]
  build_biome_landuse(folder) %>%
    filter(code %in% codes, year >= year_min, year <= x_max) %>%
    group_by(year, biome) %>% summarise(value = sum(value), .groups = "drop")
}

calc_biome_y_range <- function(display_name, folders, x_max, biome, year_min, zero_base = TRUE) {
  vals <- bind_rows(lapply(folders, function(s)
    get_biome_scen(display_name, s, x_max, year_min) %>% filter(biome == !!biome)))$value
  if (length(vals) == 0 || all(is.na(vals))) return(c(0, 1))
  pad <- diff(range(vals, na.rm = TRUE)) * 0.05
  if (pad == 0) pad <- max(abs(vals), 1) * 0.05
  y_min <- if (zero_base && min(vals, na.rm = TRUE) >= 0) 0 else min(vals, na.rm = TRUE) - pad
  c(y_min, max(vals, na.rm = TRUE) + pad)
}

# "Same scale (0-MAX)": one shared 0-to-max range across all 6 biomes, so the
# biome with the largest value (usually Amazon) sets the scale for all charts.
# get_biome_scen() already returns every biome's rows (not filtered), so the
# max here is the true cross-biome max.
calc_biome_y_range_shared <- function(display_name, folders, x_max, year_min) {
  vals <- bind_rows(lapply(folders, get_biome_scen, display_name = display_name,
                           x_max = x_max, year_min = year_min))$value
  if (length(vals) == 0 || all(is.na(vals))) return(c(0, 1))
  pad <- diff(range(vals, na.rm = TRUE)) * 0.05
  if (pad == 0) pad <- max(abs(vals), 1) * 0.05
  c(0, max(vals, na.rm = TRUE) + pad)
}

make_biome_plot <- function(display_name, cfg, folders, x_max, biome, zero_base = TRUE,
                            chart_type = "Line chart", same_scale = FALSE) {
  year_min  <- get_year_min(cfg)
  y_range   <- if (same_scale) calc_biome_y_range_shared(display_name, folders, x_max, year_min)
               else            calc_biome_y_range(display_name, folders, x_max, biome, year_min, zero_base)
  p         <- plot_ly()
  for (s in folders) {
    dat   <- get_biome_scen(display_name, s, x_max, year_min) %>% filter(biome == !!biome)
    col   <- scenario_colors[[s]]
    hover <- paste0("%{x}: <b>%{y:.2f}</b><extra>", s, "</extra>")
    p <- add_scenario_trace(p, dat, s, col, chart_type, hover)
  }
  # Legend is shown once, shared above the 6-chart grid (make_scenario_legend_html)
  # instead of per mini-chart — a per-chart horizontal legend wraps onto a
  # second line on narrow screens and overlaps the year axis.
  base_layout(p, biome, x_max = x_max, y_range = y_range, y_label = cfg$y_label, x_min = year_min,
              barmode = if (chart_type == "Bar chart") "group" else NULL,
              show_legend = FALSE)
}

# Table rows: grouped by biome first (all selected scenarios for Amazon, then
# all for Atlantic Forest, etc.), then (at the end) one Total row per scenario
# — Total is the same national report.rds series as the Country view (not a
# sum of the biome rows above), so the two Region modes always agree.
make_biome_tbl <- function(display_name, cfg, folders, x_max) {
  year_min <- get_year_min(cfg)
  years    <- seq(year_min, x_max, 5)
  dat_by_s <- setNames(lapply(folders, get_biome_scen, display_name = display_name,
                              x_max = x_max, year_min = year_min), folders)
  rows <- list()
  for (b in BIOME_LEVELS) {
    for (s in folders) {
      bd <- dat_by_s[[s]] %>% filter(biome == b)
      rows[[paste0(b, " – ", s)]] <- sapply(years, function(y) {
        v <- bd$value[bd$year == y]; if (length(v) == 0) NA_real_ else v[1]
      })
    }
  }
  totals <- list()
  for (s in folders) {
    tot <- get_scen(cfg, s, x_max)
    totals[[paste0(s, " – Total")]] <- sapply(years, function(y) {
      v <- tot$value[tot$year == y]; if (length(v) == 0) NA_real_ else v[1]
    })
  }
  df <- as.data.frame(do.call(rbind, c(rows, totals)))
  colnames(df) <- as.character(years)
  cbind(` ` = rownames(df), df, stringsAsFactors = FALSE)
}

# ── Crops-specific data helpers ───────────────────────────────────────────────
crop_y_label <- function(indicator)
  switch(indicator, "Area" = "Area (Mha)", "Production" = "Production (Mt)", "Yield (t/ha)")

get_crop_scen <- function(crop_name, indicator, folder, x_max) {
  cfg <- crops_cfg[[crop_name]]
  if (indicator == "Area") {
    df_magpie %>% filter(folder == !!folder, type == cfg$area_df, year <= x_max) %>%
      arrange(year) %>% select(year, value)
  } else if (indicator == "Production") {
    df_magpie %>% filter(folder == !!folder, type == cfg$prod_df, year <= x_max) %>%
      arrange(year) %>% mutate(value = value / (1 - cfg$moisture)) %>% select(year, value)
  } else {
    area <- df_magpie %>% filter(folder == !!folder, type == cfg$area_df, year <= x_max) %>%
      arrange(year) %>% select(year, area = value)
    prod <- df_magpie %>% filter(folder == !!folder, type == cfg$prod_df, year <= x_max) %>%
      arrange(year) %>% mutate(prod = value / (1 - cfg$moisture)) %>% select(year, prod)
    inner_join(area, prod, by = "year") %>% mutate(value = prod / area) %>% select(year, value)
  }
}

get_crop_hist <- function(crop_name, indicator, x_max) {
  cfg  <- crops_cfg[[crop_name]]
  hmax <- min(x_max, 2020)
  if (indicator == "Area") {
    df_hist %>% filter(type == cfg$area_df, source == cfg$hist_source, year <= hmax) %>%
      select(year, value)
  } else if (indicator == "Production") {
    df_hist %>% filter(type == cfg$prod_df, source == cfg$hist_source, year <= hmax) %>%
      select(year, value)
  } else {
    area <- df_hist %>% filter(type == cfg$area_df, source == cfg$hist_source, year <= hmax) %>%
      select(year, area = value)
    prod <- df_hist %>% filter(type == cfg$prod_df, source == cfg$hist_source, year <= hmax) %>%
      select(year, prod = value)
    inner_join(area, prod, by = "year") %>% mutate(value = prod / area) %>% select(year, value)
  }
}

calc_crop_y_range <- function(crop_name, indicator, folders, x_max, zero_base = TRUE) {
  scen_vals <- bind_rows(lapply(folders, get_crop_scen,
                                crop_name = crop_name, indicator = indicator, x_max = x_max))$value
  hist_vals <- get_crop_hist(crop_name, indicator, x_max)$value
  all_vals  <- c(scen_vals, hist_vals)
  if (length(all_vals) == 0 || all(is.na(all_vals))) return(c(0, 1))
  pad   <- diff(range(all_vals, na.rm = TRUE)) * 0.05
  y_min <- if (zero_base && min(all_vals, na.rm = TRUE) >= 0) 0
            else min(all_vals, na.rm = TRUE) - pad
  c(y_min, max(all_vals, na.rm = TRUE) + pad)
}

# ── Region = "Biomes" data helpers (Crops tab, Area indicator only) ──────────
# cell.croparea_0.5_share.mz has no cell-level production/yield data, so the
# biome breakdown only applies to "Area". Shares are a fraction of the cell's
# TOTAL land (see load_crop_area_raster) — not just the "crop" pool.
.biome_crop_cache <- new.env(parent = emptyenv())

build_biome_croparea <- function(folder) {
  key <- make.names(folder)
  if (exists(key, envir = .biome_crop_cache)) return(get(key, envir = .biome_crop_cache))

  land_path  <- file.path("output", folder, "cell.land_0.5.mz")
  share_path <- file.path("output", folder, "cell.croparea_0.5_share.mz")
  if (is.null(magpie_biomes_mapping) || !file.exists(land_path) || !file.exists(share_path)) {
    agg <- tibble(year = integer(), crop = character(), biome = character(), value = numeric())
    assign(key, agg, envir = .biome_crop_cache)
    return(agg)
  }

  land  <- magclass::read.magpie(land_path)    # Mha
  share <- magclass::read.magpie(share_path)   # dimensionless share of cell's total land
  years <- intersect(magclass::getYears(land, as.integer = TRUE),
                     magclass::getYears(share, as.integer = TRUE))
  land  <- land[, paste0("y", years), ]
  share <- share[, paste0("y", years), ]

  parts <- strsplit(magclass::getCells(land), "\\.")
  cx    <- as.numeric(gsub("p", ".", sapply(parts, `[`, 1)))
  cy    <- as.numeric(gsub("p", ".", sapply(parts, `[`, 2)))
  iso   <- sapply(parts, `[`, 3)
  bra   <- which(iso == "BRA")

  biome_of <- magpie_biomes_mapping$biome[match(
    paste(round(cx[bra], 4), round(cy[bra], 4)),
    paste(round(magpie_biomes_mapping$x, 4), round(magpie_biomes_mapping$y, 4)))]

  land_codes <- intersect(MZ_LAND_CLASSES, magclass::getNames(land))
  total_land <- Reduce(`+`, lapply(land_codes, function(cd) as.array(land[bra, , cd])[, , 1]))  # cells x years

  rows <- list()
  for (crop_name in names(crops_cfg)) {
    cfg   <- crops_cfg[[crop_name]]
    codes <- intersect(c(cfg$rainfed, cfg$irrigated), magclass::getNames(share))
    if (length(codes) == 0) next
    share_sum <- Reduce(`+`, lapply(codes, function(cd) as.array(share[bra, , cd])[, , 1]))
    area <- share_sum * total_land   # cells x years, Mha
    for (j in seq_along(years))
      rows[[length(rows) + 1]] <- data.frame(
        year = years[j], crop = crop_name, biome = biome_of, value = area[, j]
      )
  }
  long <- bind_rows(rows)
  agg  <- long %>% filter(!is.na(biome)) %>%
    group_by(year, crop, biome) %>% summarise(value = sum(value), .groups = "drop")
  assign(key, agg, envir = .biome_crop_cache)
  agg
}

get_biome_crop_scen <- function(crop_name, folder, x_max) {
  build_biome_croparea(folder) %>% filter(crop == crop_name, year <= x_max) %>%
    group_by(year, biome) %>% summarise(value = sum(value), .groups = "drop")
}

calc_biome_crop_y_range <- function(crop_name, folders, x_max, biome, zero_base = TRUE) {
  vals <- bind_rows(lapply(folders, function(s)
    get_biome_crop_scen(crop_name, s, x_max) %>% filter(biome == !!biome)))$value
  if (length(vals) == 0 || all(is.na(vals))) return(c(0, 1))
  pad <- diff(range(vals, na.rm = TRUE)) * 0.05
  if (pad == 0) pad <- max(abs(vals), 1) * 0.05
  y_min <- if (zero_base && min(vals, na.rm = TRUE) >= 0) 0 else min(vals, na.rm = TRUE) - pad
  c(y_min, max(vals, na.rm = TRUE) + pad)
}

# "Same scale (0-MAX)" — see calc_biome_y_range_shared for rationale
calc_biome_crop_y_range_shared <- function(crop_name, folders, x_max) {
  vals <- bind_rows(lapply(folders, get_biome_crop_scen, crop_name = crop_name, x_max = x_max))$value
  if (length(vals) == 0 || all(is.na(vals))) return(c(0, 1))
  pad <- diff(range(vals, na.rm = TRUE)) * 0.05
  if (pad == 0) pad <- max(abs(vals), 1) * 0.05
  c(0, max(vals, na.rm = TRUE) + pad)
}

make_biome_crop_plot <- function(crop_name, folders, x_max, biome, chart_type = "Line chart",
                                 zero_base = FALSE, same_scale = FALSE) {
  y_range <- if (same_scale) calc_biome_crop_y_range_shared(crop_name, folders, x_max)
             else            calc_biome_crop_y_range(crop_name, folders, x_max, biome, zero_base)
  p       <- plot_ly()
  for (s in folders) {
    dat   <- get_biome_crop_scen(crop_name, s, x_max) %>% filter(biome == !!biome)
    col   <- scenario_colors[[s]]
    hover <- paste0("%{x}: <b>%{y:.2f}</b><extra>", s, "</extra>")
    p <- add_scenario_trace(p, dat, s, col, chart_type, hover)
  }
  base_layout(p, biome, x_max = x_max, y_range = y_range, y_label = "Area (Mha)",
              barmode = if (chart_type == "Bar chart") "group" else NULL, show_legend = FALSE)
}

# Rows grouped by biome (all selected scenarios together), then one Total row
# per scenario at the end — Total is the national "Area" series (get_crop_scen),
# same as the Country view, so the two Region modes always agree.
make_biome_crop_tbl <- function(crop_name, folders, x_max) {
  years <- seq(1995, x_max, 5)
  rows  <- list()
  for (b in BIOME_LEVELS) {
    for (s in folders) {
      dat <- get_biome_crop_scen(crop_name, s, x_max) %>% filter(biome == b)
      rows[[paste0(b, " – ", s)]] <- sapply(years, function(y) {
        v <- dat$value[dat$year == y]; if (length(v) == 0) NA_real_ else v[1]
      })
    }
  }
  totals <- list()
  for (s in folders) {
    tot <- get_crop_scen(crop_name, "Area", s, x_max)
    totals[[paste0(s, " – Total")]] <- sapply(years, function(y) {
      v <- tot$value[tot$year == y]; if (length(v) == 0) NA_real_ else v[1]
    })
  }
  df <- as.data.frame(do.call(rbind, c(rows, totals)))
  colnames(df) <- as.character(years)
  cbind(` ` = rownames(df), df, stringsAsFactors = FALSE)
}

# ── Generic plot builder ──────────────────────────────────────────────────────
make_plot <- function(display_name, cfg, folders, x_max, y_range, chart_type) {
  hist_data <- get_hist_cfg(cfg, x_max)
  p         <- plot_ly()

  for (s in folders) {
    dat   <- get_scen(cfg, s, x_max)
    col   <- scenario_colors[[s]]
    hover <- paste0("%{x}: <b>%{y:.2f}</b><extra>", s, "</extra>")
    p <- add_scenario_trace(p, dat, s, col, chart_type, hover)
  }

  if (nrow(hist_data) > 0) {
    hn  <- paste0("Historical (", cfg$hist_source, ")")
    hov <- paste0("%{x}: <b>%{y:.2f}</b><extra>", hn, "</extra>")
    p   <- add_hist_trace(p, hist_data, hn, chart_type, hov)
  }

  title <- if (cfg$has_hist) paste0(display_name, ": MAgPIE vs ", cfg$hist_source)
            else paste0(display_name, ": MAgPIE output")
  base_layout(p, title, x_max = x_max, y_range = y_range, y_label = cfg$y_label,
              barmode    = if (chart_type == "Bar chart") "group" else NULL,
              x_min      = get_year_min(cfg),
              zero_line  = isTRUE(cfg$zero_line))
}

# ── Generic table builders ────────────────────────────────────────────────────
color_rel_val <- function(v) {
  if (is.na(v)) return("")
  col <- if (abs(v) <= 10) "#009C3B" else if (abs(v) <= 20) "#cc6600" else "#cc0000"
  sprintf('<span style="color:%s;font-weight:bold">%.2f</span>', col, v)
}

make_tbl <- function(cfg, folders, x_max) {
  years <- seq(get_year_min(cfg), x_max, 5)
  rows  <- list()
  for (s in folders) {
    dat      <- get_scen(cfg, s, x_max)
    rows[[s]] <- sapply(years, function(y) {
      v <- dat$value[dat$year == y]; if (length(v) == 0) NA_real_ else v[1]
    })
  }
  if (cfg$has_hist) {
    hd <- get_hist_cfg(cfg, min(x_max, 2020))
    rows[["Historical"]] <- sapply(years, function(y) {
      if (y > 2020) return(NA_real_)
      v <- hd$value[hd$year == y]; if (length(v) == 0) NA_real_ else v[1]
    })
  }
  df <- as.data.frame(do.call(rbind, rows))
  colnames(df) <- as.character(years)
  cbind(` ` = rownames(df), df, stringsAsFactors = FALSE)
}

make_rdiff <- function(cfg, folders) {
  years     <- seq(get_year_min(cfg), 2020, 5)
  hd        <- get_hist_cfg(cfg, 2020)
  hist_vals <- sapply(years, function(y) {
    v <- hd$value[hd$year == y]; if (length(v) == 0) NA_real_ else v[1]
  })
  rows <- list()
  for (s in folders) {
    dat  <- get_scen(cfg, s, 2020)
    vals <- sapply(years, function(y) {
      v <- dat$value[dat$year == y]; if (length(v) == 0) NA_real_ else v[1]
    })
    pct       <- (vals - hist_vals) / hist_vals * 100
    rows[[s]] <- vapply(pct, color_rel_val, character(1))
  }
  df <- as.data.frame(do.call(rbind, rows))
  colnames(df) <- as.character(years)
  cbind(` ` = rownames(df), df, stringsAsFactors = FALSE)
}

# ── Crops plot / table / rdiff ────────────────────────────────────────────────
make_crops_plot <- function(crop_name, indicator, folders, x_max, y_range, chart_type) {
  cfg       <- crops_cfg[[crop_name]]
  hist_data <- get_crop_hist(crop_name, indicator, x_max)
  y_label   <- crop_y_label(indicator)
  p         <- plot_ly()

  for (s in folders) {
    dat   <- get_crop_scen(crop_name, indicator, s, x_max)
    col   <- scenario_colors[[s]]
    hover <- paste0("%{x}: <b>%{y:.2f}</b><extra>", s, "</extra>")
    p <- add_scenario_trace(p, dat, s, col, chart_type, hover)
  }

  if (nrow(hist_data) > 0) {
    hn  <- paste0("Historical (", cfg$hist_source, ")")
    hov <- paste0("%{x}: <b>%{y:.2f}</b><extra>", hn, "</extra>")
    p   <- add_hist_trace(p, hist_data, hn, chart_type, hov)
  }

  base_layout(p, paste0(crop_name, " ", indicator, ": MAgPIE vs ", cfg$hist_source),
              x_max = x_max, y_range = y_range, y_label = y_label,
              barmode = if (chart_type == "Bar chart") "group" else NULL)
}

make_crops_tbl <- function(crop_name, indicator, folders, x_max) {
  years <- seq(1995, x_max, 5)
  rows  <- list()
  for (s in folders) {
    dat <- get_crop_scen(crop_name, indicator, s, x_max)
    rows[[s]] <- sapply(years, function(y) {
      v <- dat$value[dat$year == y]; if (length(v) == 0) NA_real_ else v[1]
    })
  }
  hd <- get_crop_hist(crop_name, indicator, min(x_max, 2020))
  rows[["Historical"]] <- sapply(years, function(y) {
    if (y > 2020) return(NA_real_)
    v <- hd$value[hd$year == y]; if (length(v) == 0) NA_real_ else v[1]
  })
  df <- as.data.frame(do.call(rbind, rows))
  colnames(df) <- as.character(years)
  cbind(` ` = rownames(df), df, stringsAsFactors = FALSE)
}

make_crops_rdiff <- function(crop_name, indicator, folders) {
  years     <- seq(1995, 2020, 5)
  hd        <- get_crop_hist(crop_name, indicator, 2020)
  hist_vals <- sapply(years, function(y) {
    v <- hd$value[hd$year == y]; if (length(v) == 0) NA_real_ else v[1]
  })
  rows <- list()
  for (s in folders) {
    dat  <- get_crop_scen(crop_name, indicator, s, 2020)
    vals <- sapply(years, function(y) {
      v <- dat$value[dat$year == y]; if (length(v) == 0) NA_real_ else v[1]
    })
    pct       <- (vals - hist_vals) / hist_vals * 100
    rows[[s]] <- vapply(pct, color_rel_val, character(1))
  }
  df <- as.data.frame(do.call(rbind, rows))
  colnames(df) <- as.character(years)
  cbind(` ` = rownames(df), df, stringsAsFactors = FALSE)
}

# ── Tab UI helper ─────────────────────────────────────────────────────────────
DIFF_LEGEND <- HTML('<span style="font-size:10px; color:#555;">
  <span style="color:#009C3B; font-weight:bold;">&#9632;</span> ≤10%&nbsp;&nbsp;
  <span style="color:#cc6600; font-weight:bold;">&#9632;</span> 10–20%&nbsp;&nbsp;
  <span style="color:#cc0000; font-weight:bold;">&#9632;</span> &gt;20%
</span>')

# Single shared legend (scenario name + colour) shown once above the 6 biome
# mini-charts, instead of repeating a legend inside each one — a per-chart
# horizontal legend wraps onto a second line on narrow screens and overlaps
# the year axis.
make_scenario_legend_html <- function(folders) {
  if (length(folders) == 0) return(NULL)
  items <- lapply(folders, function(s) {
    col <- scenario_colors[[s]]
    tags$span(
      style = "display:inline-flex; align-items:center; gap:5px; margin:0 14px;",
      tags$span(style = sprintf(
        "display:inline-block; width:12px; height:12px; background:%s; border:1px solid black; border-radius:2px;",
        col)),
      tags$span(s, style = "font-size:12px;")
    )
  })
  div(style = paste("display:flex; justify-content:center; flex-wrap:wrap;",
                    "padding:6px; border:1px solid black; border-radius:4px;",
                    "background:white; margin-bottom:8px;"),
      items)
}

tab_sidebar_ui <- function(id, tmap, class_label = "Variable", default = names(tmap)[1],
                          show_region = FALSE) {
  tagList(
    scenario_switches_ui(id),
    selectInput(paste0(id, "_class"), class_label,
                choices = names(tmap), selected = default),
    div(class = "years-group",
        tags$label("Years", class = "control-label"),
        input_switch(paste0(id, "_years"), "Calibration Only", value = FALSE)),
    if (show_region)
      div(tags$label("Region", class = "control-label"),
          input_switch(paste0(id, "_region"), "Biomes", value = FALSE)),
    div(class = "scale-group",
        tags$label("Scale", class = "control-label"),
        input_switch(paste0(id, "_zero"), "Start y-axis at zero", value = TRUE),
        if (show_region)
          conditionalPanel(
            condition = sprintf("input['%s_region']", id),
            input_switch(paste0(id, "_samescale"), "Same scale (0-MAX)", value = FALSE)
          )
    ),
    radioButtons(paste0(id, "_chart"), "Chart type",
                 choices = c("Line chart", "Bar chart", "Area chart"), selected = "Line chart")
  )
}

# ── Tab server factory ────────────────────────────────────────────────────────
make_tab_server <- function(id, tmap, input, output, session, tbl_prefix = NULL) {
  id_        <- id
  tmap_      <- tmap
  tbl_prefix_ <- tbl_prefix

  x_max_r   <- reactive({ if (isTRUE(input[[paste0(id_, "_years")]])) 2020L else 2050L })
  folders_r <- reactive(get_selected_scenarios_r(input, id_))
  class_r   <- reactive(input[[paste0(id_, "_class")]])
  cfg_r     <- reactive(tmap_[[class_r()]])
  y_range_r <- reactive(calc_y_range_all(cfg_r(), folders_r(), x_max_r(),
                                         isTRUE(input[[paste0(id_, "_zero")]])))
  # "Country" unless a Region control exists for this tab (see tab_sidebar_ui show_region)
  region_r  <- reactive(if (isTRUE(input[[paste0(id_, "_region")]])) "Biomes" else "Country")

  # Auto-uncheck "start at zero" when variable can be negative (zero_line = TRUE)
  observeEvent(class_r(), {
    if (isTRUE(cfg_r()$zero_line))
      update_switch(paste0(id_, "_zero"), value = FALSE, session = session)
    else
      update_switch(paste0(id_, "_zero"), value = TRUE, session = session)
  }, ignoreInit = TRUE)

  # Default to unchecked when switching to Biomes (6 mini-charts vary hugely in
  # scale, e.g. Amazon vs Pantanal) and back to checked for Country — but the
  # user is still free to toggle it either way afterwards.
  observeEvent(region_r(), {
    update_switch(paste0(id_, "_zero"), value = region_r() != "Biomes", session = session)
  }, ignoreInit = TRUE)

  # "Start y-axis at zero" and "Same scale (0-MAX)" are mutually exclusive —
  # checking one unchecks the other, but both can be off at once.
  observeEvent(input[[paste0(id_, "_zero")]], {
    if (isTRUE(input[[paste0(id_, "_zero")]]) && isTRUE(input[[paste0(id_, "_samescale")]]))
      update_switch(paste0(id_, "_samescale"), value = FALSE, session = session)
  }, ignoreInit = TRUE)
  observeEvent(input[[paste0(id_, "_samescale")]], {
    if (isTRUE(input[[paste0(id_, "_samescale")]]) && isTRUE(input[[paste0(id_, "_zero")]]))
      update_switch(paste0(id_, "_zero"), value = FALSE, session = session)
  }, ignoreInit = TRUE)

  output[[paste0(id_, "_ui")]] <- renderUI({
    calib  <- isTRUE(input[[paste0(id_, "_years")]])
    cfg    <- cfg_r()
    biomes <- region_r() == "Biomes"
    dl     <- downloadButton(paste0(id_, "_dl"), "CSV",
                            style = "padding:2px 8px; font-size:11px; height:24px; line-height:20px;")

    tbl_title <- if (!is.null(tbl_prefix_))
      paste0(tbl_prefix_, " (", cfg$y_label, ")")
    else
      cfg$y_label

    tbl_block <- tagList(
      div(style = "display:flex; align-items:center; gap:8px;", strong(tbl_title), dl),
      div(style = "overflow-x:auto; margin-top:6px; font-size:11px;",
          tableOutput(paste0(id_, "_tbl")))
    )

    if (biomes) {
      biome_plot <- function(b) plotlyOutput(paste0(id_, "_biome_", make.names(b)), height = "260px")
      grid <- tagList(
        make_scenario_legend_html(folders_r()),
        fluidRow(column(4, biome_plot(BIOME_LEVELS[1])), column(4, biome_plot(BIOME_LEVELS[2])),
                column(4, biome_plot(BIOME_LEVELS[3]))),
        fluidRow(column(4, biome_plot(BIOME_LEVELS[4])), column(4, biome_plot(BIOME_LEVELS[5])),
                column(4, biome_plot(BIOME_LEVELS[6])))
      )
      return(tagList(grid, fluidRow(column(12, tbl_block))))
    }

    right_col <- if (calib && cfg$has_hist) {
      tagList(
        tbl_block,
        strong("Relative Difference vs Historical (%)"),
        div(style = "overflow-x:auto; margin-top:6px; font-size:11px;",
            tableOutput(paste0(id_, "_rdiff"))),
        DIFF_LEGEND
      )
    } else {
      tbl_block
    }

    chart_out <- plotlyOutput(paste0(id_, "_plot"), height = "460px")
    if (calib) fluidRow(column(6, chart_out), column(6, right_col))
    else        tagList(fluidRow(column(6, chart_out)), fluidRow(column(12, right_col)))
  })

  output[[paste0(id_, "_plot")]] <- renderPlotly({
    req(length(folders_r()) > 0)
    make_plot(class_r(), cfg_r(), folders_r(), x_max_r(), y_range_r(),
              input[[paste0(id_, "_chart")]])
  })

  # One mini-chart per biome (only demanded when Region = "Biomes" is in the DOM)
  for (b in BIOME_LEVELS) {
    local({
      biome  <- b
      out_id <- paste0(id_, "_biome_", make.names(biome))
      output[[out_id]] <- renderPlotly({
        req(length(folders_r()) > 0)
        make_biome_plot(class_r(), cfg_r(), folders_r(), x_max_r(), biome,
                        zero_base = isTRUE(input[[paste0(id_, "_zero")]]),
                        chart_type = input[[paste0(id_, "_chart")]],
                        same_scale = isTRUE(input[[paste0(id_, "_samescale")]]))
      })
    })
  }

  output[[paste0(id_, "_tbl")]] <- renderTable({
    req(length(folders_r()) > 0)
    df <- if (region_r() == "Biomes")
      make_biome_tbl(class_r(), cfg_r(), folders_r(), x_max_r())
    else
      make_tbl(cfg_r(), folders_r(), x_max_r())
    df[] <- lapply(df, function(col) {
      nums <- suppressWarnings(as.numeric(col))
      if (any(!is.na(nums))) ifelse(is.na(nums), NA_character_, sprintf("%.2f", nums)) else col
    })
    df
  }, sanitize.text.function = identity, na = "",
     striped = TRUE, hover = TRUE, bordered = TRUE)

  output[[paste0(id_, "_rdiff")]] <- renderTable({
    req(length(folders_r()) > 0, cfg_r()$has_hist, region_r() != "Biomes")
    make_rdiff(cfg_r(), folders_r())
  }, sanitize.text.function = identity, na = "",
     striped = TRUE, hover = TRUE, bordered = TRUE)

  output[[paste0(id_, "_dl")]] <- downloadHandler(
    filename = function() paste0(gsub("[^A-Za-z0-9]", "_", cfg_r()$df_type),
                                 if (region_r() == "Biomes") "_biomes" else "", "_",
                                 format(Sys.Date(), "%Y%m%d"), ".csv"),
    content  = function(file) write.csv(
      if (region_r() == "Biomes") make_biome_tbl(class_r(), cfg_r(), folders_r(), x_max_r())
      else make_tbl(cfg_r(), folders_r(), x_max_r()),
      file, row.names = FALSE)
  )
}

# ── Crops sidebar UI ─────────────────────────────────────────────────────────
crops_sidebar_ui <- function() {
  tagList(
    scenario_switches_ui("cr"),
    selectInput("cr_crop", "Crop",
                choices = names(crops_cfg), selected = names(crops_cfg)[1]),
    radioButtons("cr_indicator", "Indicator",
                 choices = c("Area", "Production", "Yield"), selected = "Area"),
    div(class = "years-group",
        tags$label("Years", class = "control-label"),
        input_switch("cr_years", "Calibration Only", value = FALSE)),
    # Only "Area" has cell-level data (cell.croparea_0.5_share.mz) to break
    # down by biome — Production/Yield have no per-cell source.
    conditionalPanel(
      condition = "input.cr_indicator == 'Area'",
      div(tags$label("Region", class = "control-label"),
          input_switch("cr_region", "Biomes", value = FALSE))
    ),
    div(class = "scale-group",
        tags$label("Scale", class = "control-label"),
        input_switch("cr_zero", "Start y-axis at zero", value = TRUE),
        conditionalPanel(
          condition = "input.cr_indicator == 'Area' && input.cr_region",
          input_switch("cr_samescale", "Same scale (0-MAX)", value = FALSE)
        )
    ),
    radioButtons("cr_chart", "Chart type",
                 choices = c("Line chart", "Bar chart", "Area chart"), selected = "Line chart")
  )
}

# ── Crops server ──────────────────────────────────────────────────────────────
make_crops_server <- function(input, output, session) {
  x_max_r     <- reactive({ if (isTRUE(input$cr_years)) 2020L else 2050L })
  folders_r   <- reactive(get_selected_scenarios_r(input, "cr"))
  crop_r      <- reactive(input$cr_crop)
  indicator_r <- reactive(input$cr_indicator)
  y_label_r   <- reactive(crop_y_label(indicator_r()))
  y_range_r   <- reactive(calc_crop_y_range(crop_r(), indicator_r(), folders_r(),
                                             x_max_r(), isTRUE(input$cr_zero)))
  # "Country" unless indicator == "Area" (Biomes has no per-cell Production/Yield data)
  region_r    <- reactive({
    if (indicator_r() != "Area" || !isTRUE(input$cr_region)) "Country" else "Biomes"
  })

  # Default to unchecked when switching to Biomes (6 mini-charts vary hugely in
  # scale) and back to checked for Country — user can still toggle it either way.
  observeEvent(region_r(), {
    update_switch("cr_zero", value = region_r() != "Biomes", session = session)
  }, ignoreInit = TRUE)

  # "Start y-axis at zero" and "Same scale (0-MAX)" are mutually exclusive —
  # checking one unchecks the other, but both can be off at once.
  observeEvent(input$cr_zero, {
    if (isTRUE(input$cr_zero) && isTRUE(input$cr_samescale))
      update_switch("cr_samescale", value = FALSE, session = session)
  }, ignoreInit = TRUE)
  observeEvent(input$cr_samescale, {
    if (isTRUE(input$cr_samescale) && isTRUE(input$cr_zero))
      update_switch("cr_zero", value = FALSE, session = session)
  }, ignoreInit = TRUE)

  output$cr_ui <- renderUI({
    calib      <- isTRUE(input$cr_years)
    biomes     <- region_r() == "Biomes"
    tbl_title  <- paste0(crop_r(), " (", y_label_r(), ")")
    dl         <- downloadButton("cr_dl", "CSV",
                                 style = "padding:2px 8px; font-size:11px; height:24px; line-height:20px;")

    tbl_block <- tagList(
      div(style = "display:flex; align-items:center; gap:8px;", strong(tbl_title), dl),
      div(style = "overflow-x:auto; margin-top:6px; font-size:11px;",
          tableOutput("cr_tbl"))
    )

    if (biomes) {
      biome_plot <- function(b) plotlyOutput(paste0("cr_biome_", make.names(b)), height = "260px")
      grid <- tagList(
        make_scenario_legend_html(folders_r()),
        fluidRow(column(4, biome_plot(BIOME_LEVELS[1])), column(4, biome_plot(BIOME_LEVELS[2])),
                column(4, biome_plot(BIOME_LEVELS[3]))),
        fluidRow(column(4, biome_plot(BIOME_LEVELS[4])), column(4, biome_plot(BIOME_LEVELS[5])),
                column(4, biome_plot(BIOME_LEVELS[6])))
      )
      return(tagList(grid, fluidRow(column(12, tbl_block))))
    }

    right_col <- if (calib) {
      tagList(
        tbl_block,
        strong("Relative Difference vs Historical (%)"),
        div(style = "overflow-x:auto; margin-top:6px; font-size:11px;",
            tableOutput("cr_rdiff")),
        DIFF_LEGEND
      )
    } else {
      tbl_block
    }

    chart_out <- plotlyOutput("cr_plot", height = "460px")
    if (calib) fluidRow(column(6, chart_out), column(6, right_col))
    else        tagList(fluidRow(column(6, chart_out)), fluidRow(column(12, right_col)))
  })

  output$cr_plot <- renderPlotly({
    req(length(folders_r()) > 0)
    make_crops_plot(crop_r(), indicator_r(), folders_r(), x_max_r(), y_range_r(),
                    input$cr_chart)
  })

  # One mini-chart per biome (only demanded when Region = "Biomes" is in the DOM)
  for (b in BIOME_LEVELS) {
    local({
      biome  <- b
      out_id <- paste0("cr_biome_", make.names(biome))
      output[[out_id]] <- renderPlotly({
        req(length(folders_r()) > 0)
        make_biome_crop_plot(crop_r(), folders_r(), x_max_r(), biome, input$cr_chart,
                            zero_base = isTRUE(input$cr_zero),
                            same_scale = isTRUE(input$cr_samescale))
      })
    })
  }

  output$cr_tbl <- renderTable({
    req(length(folders_r()) > 0)
    df <- if (region_r() == "Biomes")
      make_biome_crop_tbl(crop_r(), folders_r(), x_max_r())
    else
      make_crops_tbl(crop_r(), indicator_r(), folders_r(), x_max_r())
    df[] <- lapply(df, function(col) {
      nums <- suppressWarnings(as.numeric(col))
      if (any(!is.na(nums))) ifelse(is.na(nums), NA_character_, sprintf("%.2f", nums)) else col
    })
    df
  }, sanitize.text.function = identity, na = "",
     striped = TRUE, hover = TRUE, bordered = TRUE)

  output$cr_rdiff <- renderTable({
    req(length(folders_r()) > 0, region_r() != "Biomes")
    make_crops_rdiff(crop_r(), indicator_r(), folders_r())
  }, sanitize.text.function = identity, na = "",
     striped = TRUE, hover = TRUE, bordered = TRUE)

  output$cr_dl <- downloadHandler(
    filename = function() paste0(gsub("[^A-Za-z0-9]", "_", crop_r()), "_",
                                 indicator_r(), if (region_r() == "Biomes") "_biomes" else "", "_",
                                 format(Sys.Date(), "%Y%m%d"), ".csv"),
    content  = function(file) write.csv(
      if (region_r() == "Biomes") make_biome_crop_tbl(crop_r(), folders_r(), x_max_r())
      else make_crops_tbl(crop_r(), indicator_r(), folders_r(), x_max_r()),
      file, row.names = FALSE)
  )
}

# ── Maps infrastructure ───────────────────────────────────────────────────────
# ext() order: xmin, xmax, ymin, ymax  |  fitBounds order: lng1, lat1, lng2, lat2
BRAZIL_EXT    <- c(-74.5, -33.77, -34.73, 5.75)   # xmin, xmax, ymin, ymax
LAND_BREAKS   <- c(0, 0.001, 5.92, 16.76, 37.33, 71.11, 130.38, 211.54, 260, 310)
LAND_MAP_YEARS <- as.character(seq(1995, 2050, 5))

# Horizontal "timeline" selector — a radioButtons segmented button-group with
# prev/next arrows, styled via CSS (see #mp_year/#cm_year/#df_period rules
# below) — placed above the map instead of a plain control in the sidebar.
# Mirrors the Maps tab in the sister project fable-scenario-comparison-brazil,
# per user request ("achei mais agradável mudar os anos assim, em vez de estar
# na barra lateral"). Generalized with `field`/`choices` so it also drives
# Deforestation Maps' "Period" (a range, not a single year) with the same look.
map_year_timeline_ui <- function(id, field = "year", choices = LAND_MAP_YEARS,
                                 selected = choices[1]) {
  div(style = "display:flex; align-items:center; justify-content:center; gap:12px; padding:6px 0 10px 0;",
      actionButton(paste0(id, "_prev_", field), HTML("&#9664;"),
                  class = "btn btn-primary btn-sm",
                  style = "padding:4px 10px; font-size:1rem;"),
      radioButtons(paste0(id, "_", field), NULL,
                  choices = choices, selected = selected, inline = TRUE),
      actionButton(paste0(id, "_next_", field), HTML("&#9654;"),
                  class = "btn btn-primary btn-sm",
                  style = "padding:4px 10px; font-size:1rem;")
  )
}

# Prev/Next arrow wiring for map_year_timeline_ui() — shared by Land Use Maps
# ("mp"), Crop Maps ("cm") and Deforestation Maps ("df", field = "period");
# call once inside each tab's server function.
observe_year_timeline <- function(input, session, id, field = "year", choices = LAND_MAP_YEARS) {
  input_id <- paste0(id, "_", field)
  observeEvent(input[[paste0(id, "_prev_", field)]], {
    idx <- which(choices == input[[input_id]])
    if (idx > 1) updateRadioButtons(session, input_id, selected = choices[idx - 1])
  })
  observeEvent(input[[paste0(id, "_next_", field)]], {
    idx <- which(choices == input[[input_id]])
    if (idx < length(choices))
      updateRadioButtons(session, input_id, selected = choices[idx + 1])
  })
}

land_class_cfg <- list(
  "Cropland"                = list(code = "crop",       palette = "Reds"),
  "Primary Forest"          = list(code = "primforest", palette = "Greens"),
  "Secondary Forest"        = list(code = "secdforest", palette = "Greens"),
  "Pastures and Rangelands" = list(code = "past",       palette = "Purples"),
  "Other Land"              = list(code = "other",      palette = "RdPu"),
  "Urban"                   = list(code = "urban",      palette = "Greys")
)

mz_scenarios <- available_scenarios[sapply(available_scenarios, function(s)
  file.exists(file.path("output", s, "cell.land_0.5.mz")))]

map_default_scen1 <- if ("BRA_capEmissions" %in% mz_scenarios) "BRA_capEmissions" else mz_scenarios[1]
map_default_scen2 <- if ("BRA_newMap" %in% mz_scenarios) "BRA_newMap" else
                     if (length(mz_scenarios) >= 2) mz_scenarios[2] else "None"

shp_country  <- tryCatch(sf::st_set_crs(sf::st_read("data/shapefiles/brasil_wgs84.shp", quiet = TRUE), 4326),
                          error = function(e) NULL)
shp_states   <- tryCatch(sf::st_set_crs(sf::st_read("data/shapefiles/br_states.shp",  quiet = TRUE), 4326),
                          error = function(e) NULL)
shp_biomes   <- tryCatch(sf::st_set_crs(sf::st_read("data/shapefiles/br_biomes.shp",  quiet = TRUE), 4326),
                          error = function(e) NULL)
shp_matopiba <- tryCatch(sf::st_set_crs(sf::st_read("data/shapefiles/matopiba.shp",        quiet = TRUE), 4326),
                          error = function(e) NULL)
shp_amazonia <- tryCatch(sf::st_set_crs(sf::st_read("data/shapefiles/legal_amazonia.shp", quiet = TRUE), 4326),
                          error = function(e) NULL)

# Per-session cache for loaded land rasters (expensive to read from .mz)
.land_cache <- new.env(parent = emptyenv())

load_land_raster <- function(folder) {
  key <- make.names(folder)
  if (exists(key, envir = .land_cache)) return(get(key, envir = .land_cache))
  mz_path <- file.path("output", folder, "cell.land_0.5.mz")
  if (!file.exists(mz_path)) return(NULL)
  message("Reading land .mz: ", folder)
  land <- magclass::read.magpie(mz_path) * 1000   # Mha → 1000 ha
  r    <- as.SpatRaster(land)
  terra::crs(r) <- "EPSG:4326"
  r_br <- terra::crop(r, terra::ext(BRAZIL_EXT[1], BRAZIL_EXT[2],
                                     BRAZIL_EXT[3], BRAZIL_EXT[4]))
  # Mask to Brazil boundary — read shapefiles directly via GDAL (avoids sf geometry issues)
  brazil_vect <- tryCatch(
    terra::vect("data/shapefiles/brasil_wgs84.shp"),
    error = function(e) tryCatch(
      terra::vect("data/shapefiles/br_states.shp"),
      error = function(e2) NULL
    )
  )
  if (!is.null(brazil_vect))
    r_br <- terra::mask(r_br, brazil_vect)
  assign(key, r_br, envir = .land_cache)
  r_br
}

MAP_OVERLAY_GROUPS        <- c("Country", "States", "Biomes", "Matopiba", "Legal Amazon")
MAP_OVERLAY_GROUPS_DEFAULT <- c("States", "Biomes")

# One toggle switch per overlay layer (shared by Land Use Maps / Deforestation
# Maps / Crop Maps sidebars), instead of a single multi-select checkbox group.
map_layer_switches_ui <- function(prefix) {
  div(class = paste0("layers-group layers-group-", prefix),
      tags$label("Layers", class = "control-label"),
      lapply(MAP_OVERLAY_GROUPS, function(g)
        input_switch(paste0(prefix, "_ovl_", make.names(g)), g,
                     value = g %in% MAP_OVERLAY_GROUPS_DEFAULT))
  )
}

# Shared by all 3 map tabs — a flex row of 1-2 "slots" (Scenario 1 / Scenario
# 2), each holding a "frame" (.map-frame) that pairs the map/image (dynamic,
# via uiOutput("{id}_img1"/"_img2")) with a Download PNG button pinned to one
# of its corners. Replaces the old sidebar "Download PNG" section and the
# "Download All" button (removed per user request in favour of
# one-click-per-image downloads pinned directly to each map).
#
# The download buttons are declared here, in the STATIC UI, not inside the
# renderUI blocks that build "{id}_img1"/"_img2" — a downloadButton created
# inside renderUI was found (see generate_land_png section) to not reliably
# register its downloadHandler. conditionalPanel only hides slot 2 via CSS;
# it doesn't remove it from the DOM, so dl2's handler stays registered too.
#
# Using CSS flexbox (not a Bootstrap fluidRow) for .map-stage-row means slot
# 1 automatically expands to fill the full width when slot 2 is hidden —
# no reactive/JS coupling needed to keep the single-scenario and
# two-scenario layouts visually consistent. .map-frame (not .map-slot) is
# where the button is actually anchored, and is sized to hug the real
# content (see the CSS comment near .map-stage-row) so the button lands on
# the map/image itself rather than in blank space around it — see that CSS
# comment before changing anything here.
map_stage_ui <- function(id) {
  div(class = "map-stage-row",
      div(class = "map-slot",
          div(class = "map-frame",
              uiOutput(paste0(id, "_img1")),
              downloadButton(paste0(id, "_dl1"), "PNG", class = "btn-sm map-dl-btn"))),
      conditionalPanel(
        condition = sprintf("input['%s_scen2'] !== 'None'", id),
        div(class = "map-slot",
            div(class = "map-frame",
                uiOutput(paste0(id, "_img2")),
                downloadButton(paste0(id, "_dl2"), "PNG", class = "btn-sm map-dl-btn")))
      )
  )
}

get_map_layers_r <- function(input, prefix) {
  MAP_OVERLAY_GROUPS[sapply(MAP_OVERLAY_GROUPS, function(g)
    isTRUE(input[[paste0(prefix, "_ovl_", make.names(g))]]))]
}

# ── Interactive/Static map mode ───────────────────────────────────────────────
# "Interactive" switch (all 3 map tabs): ON = existing live leaflet rendering,
# unchanged. OFF = plain <img> tags sourced from
# maps/{scenario}/{landUse,crop,deforestation}/ — generated on the spot if
# missing (see ensure_maps_ready). Layers switches
# are hidden in static mode (the 5 overlays are baked into the PNG pixels at
# generation time and can't be toggled live afterward), so static-mode PNGs
# always use a fixed overlay set instead of whatever Layers is currently set to.
STATIC_MAP_OVERLAYS <- MAP_OVERLAY_GROUPS_DEFAULT   # States + Biomes, fixed

# Generates only the missing files among `file_names` (basenames) into
# maps/{scen}/{out_subdir}/, showing a blocking, centered, backdrop-dimmed
# progress box (title + "please wait" wording + a live progress bar + the
# current map name) while it does.
#
# IMPORTANT: this uses withProgress()/incProgress() (style = "old"), NOT
# repeated showModal() calls. showModal() re-sent in a tight loop does not
# flush to the browser incrementally — Shiny only flushes it as part of the
# normal reactive-output cycle, so all ~72 updates land on the client in one
# burst at the very end of the (synchronous) loop, which is what caused the
# reported screen "flicker" and apparent freeze. withProgress()/incProgress()
# use a dedicated `session$sendProgress()` channel specifically designed to
# flush immediately mid-loop, which is why this progress bar updates
# smoothly. `style = "old"` renders into `.shiny-progress-container` /
# `.shiny-progress.open` — different top-level classes from Shiny's default
# `style = "notification"` (`#shiny-notification-panel` /
# `.shiny-progress-notification`) — so the CSS below can re-skin this one
# into a centered modal-like box independently of any other notification.
#
# `gen_calls[[i]]` is a zero-arg closure that generates file_names[i] when
# called; `detail_labels[i]` is the human-readable name shown while it runs
# (e.g. "Cropland 2020").
ensure_maps_ready <- function(scen, out_subdir, file_names, gen_calls, label,
                              detail_labels = file_names) {
  out_dir <- file.path("maps", scen, out_subdir)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  files   <- file.path(out_dir, file_names)
  missing <- !file.exists(files)
  if (!any(missing)) return(invisible(TRUE))
  idx <- which(missing)
  withProgress(
    message = paste0("Generating ", label, " maps for ", scen,
                     "… Please wait, don't leave this tab."),
    value = 0, style = "old", {
      for (i in idx) {
        tryCatch(gen_calls[[i]](), error = function(e) message("Static map error: ", e$message))
        incProgress(1 / length(idx), detail = detail_labels[i])
      }
    })
  invisible(TRUE)
}

# ── Static PNG generator (for download) ──────────────────────────────────────
generate_land_png <- function(file, scen, class_name, yr, cfg, active_overlays) {
  r_full <- load_land_raster(scen)
  if (is.null(r_full)) return(invisible(NULL))
  layer_nm <- paste0("y", yr, "..", cfg$code)
  if (!layer_nm %in% names(r_full)) return(invisible(NULL))
  r_layer <- r_full[[layer_nm]]

  n_col <- length(LAND_BREAKS) - 1
  cols  <- colorRampPalette(RColorBrewer::brewer.pal(min(9, n_col), cfg$palette))(n_col)

  ov_files <- c(
    Country          = "data/shapefiles/brasil_wgs84.shp",
    States           = "data/shapefiles/br_states.shp",
    Biomes           = "data/shapefiles/br_biomes.shp",
    Matopiba         = "data/shapefiles/matopiba.shp",
    `Legal Amazon` = "data/shapefiles/legal_amazonia.shp"
  )
  ov_style <- list(
    Country          = list(col = "#333333", lwd = 1.5, lty = 1),
    States           = list(col = "gray",    lwd = 0.5, lty = 1),
    Biomes           = list(col = "black",   lwd = 1.0, lty = 1),
    Matopiba         = list(col = "#555555", lwd = 1.5, lty = 2),
    `Legal Amazon` = list(col = "cyan",    lwd = 1.5, lty = 2)
  )

  png(file, width = 2000, height = 1700, res = 200)
  on.exit(dev.off())
  tryCatch({
    terra::plot(
      r_layer,
      col    = cols,
      breaks = LAND_BREAKS,
      mar    = c(2, 1, 3, 1),
      plg    = list(x = "bottomright", title = "1000 ha", cex = 0.75),
      main   = ""
    )
    for (nm in names(ov_files)) {
      if (nm %in% active_overlays) {
        tryCatch({
          v <- terra::vect(ov_files[[nm]])
          plot(v, add = TRUE, border = ov_style[[nm]]$col,
               lwd = ov_style[[nm]]$lwd, lty = ov_style[[nm]]$lty)
        }, error = function(e) NULL)
      }
    }
    mtext(paste0(class_name, " | ", yr, " | ", scen),
          side = 3, adj = 0.5, line = 1.8, cex = 0.85, font = 2)
  }, error = function(e) message("PNG error: ", e$message))
}

# Static mode (Interactive switch OFF): ensure every class/year PNG exists for
# `scen`, generating any missing ones with STATIC_MAP_OVERLAYS baked in.
ensure_land_maps_ready <- function(scen) {
  combos <- expand.grid(class = names(land_class_cfg), year = LAND_MAP_YEARS,
                        stringsAsFactors = FALSE)
  file_names <- paste0(scen, "_", gsub(" ", "_", combos$class), "_", combos$year, ".png")
  gen_calls <- lapply(seq_len(nrow(combos)), function(i) {
    cls <- combos$class[i]; yr <- combos$year[i]
    function() generate_land_png(file.path("maps", scen, "landUse", file_names[i]),
                                 scen, cls, yr, land_class_cfg[[cls]], STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(scen, "landUse", file_names, gen_calls, "Land Use",
                   detail_labels = paste(combos$class, combos$year))
}

static_land_img <- function(scen, cls, yr) {
  tags$img(src = file.path("maps", scen, "landUse",
                           paste0(scen, "_", gsub(" ", "_", cls), "_", yr, ".png")),
           class = "static-map-img")
}

make_land_leaflet_map <- function(folder, class_name, class_code, year, palette_name,
                                  visible_overlays = MAP_OVERLAY_GROUPS) {
  r_full <- load_land_raster(folder)
  if (is.null(r_full)) {
    return(leaflet() %>% addTiles() %>%
             addControl(paste("No .mz file for", folder), position = "topright"))
  }
  layer_nm <- paste0("y", year, "..", class_code)
  if (!layer_nm %in% names(r_full)) {
    return(leaflet() %>% addTiles() %>%
             addControl(paste("Year", year, "not available"), position = "topright"))
  }
  r_layer <- r_full[[layer_nm]]
  pal     <- colorBin(palette_name, domain = c(0, 310),
                       bins = LAND_BREAKS, na.color = "transparent")
  m <- leaflet() %>%
    addProviderTiles("Esri.WorldGrayCanvas") %>%
    fitBounds(BRAZIL_EXT[1], BRAZIL_EXT[3], BRAZIL_EXT[2], BRAZIL_EXT[4]) %>%
    addRasterImage(r_layer, colors = pal, opacity = 1.0, project = TRUE) %>%
    addLegend(pal = pal, values = LAND_BREAKS, title = "1000 ha",
              position = "bottomright", labFormat = labelFormat(digits = 0)) %>%
    addControl(html = paste0("<b>", class_name, "<br>",
                             folder, " (", year, ")</b>"), position = "topright")
  if (!is.null(shp_country))
    m <- m %>% addPolylines(data = shp_country, color = "#333333", weight = 1.5, opacity = 1.0, group = "Country")
  if (!is.null(shp_states))
    m <- m %>% addPolylines(data = shp_states,  color = "gray",    weight = 0.5, opacity = 0.7, group = "States")
  if (!is.null(shp_biomes))
    m <- m %>% addPolylines(data = shp_biomes,   color = "black",   weight = 1.0, opacity = 0.9, group = "Biomes")
  if (!is.null(shp_matopiba))
    m <- m %>% addPolylines(data = shp_matopiba, color = "#555555", weight = 1.5, opacity = 1.0,
                             dashArray = "6, 10", group = "Matopiba")
  if (!is.null(shp_amazonia))
    m <- m %>% addPolylines(data = shp_amazonia, color = "cyan",    weight = 1.5, opacity = 1.0,
                             dashArray = "6, 10", group = "Legal Amazon")
  # Hide groups not selected
  for (grp in setdiff(MAP_OVERLAY_GROUPS, visible_overlays))
    m <- m %>% hideGroup(grp)
  m
}

# ── Maps sidebar UI ───────────────────────────────────────────────────────────
maps_sidebar_ui <- function() {
  tagList(
    input_switch("mp_interactive", "Interactive", value = FALSE),
    selectInput("mp_scen1", "Scenario 1",
                choices  = mz_scenarios,
                selected = map_default_scen1),
    selectInput("mp_scen2", "Scenario 2",
                choices  = c("None", mz_scenarios),
                selected = map_default_scen2),
    selectInput("mp_class", "Land Use Class",
                choices  = names(land_class_cfg),
                selected = "Cropland"),
    conditionalPanel(condition = "input.mp_interactive", map_layer_switches_ui("mp"))
  )
}

# ── Maps server ───────────────────────────────────────────────────────────────
make_maps_server <- function(input, output, session) {
  observe_year_timeline(input, session, "mp")
  scen1_r    <- reactive(input$mp_scen1)
  scen2_r    <- reactive(input$mp_scen2)
  year_r     <- reactive(input$mp_year)
  cfg_r      <- reactive(land_class_cfg[[input$mp_class]])
  overlays_r <- reactive(get_map_layers_r(input, "mp"))

  # Just the *initial* height, painted before the page has laid out — the
  # resizeLeafletMaps() JS in tags$head() immediately measures the real
  # available space and corrects it exactly (see the comment there for why a
  # guessed px offset alone isn't reliable enough here).
  MAP_H <- "calc(100vh - 150px)"

  output$mp_img1 <- renderUI({
    req(scen1_r())
    if (isTRUE(input$mp_interactive)) {
      leafletOutput("mp_map1", height = MAP_H)
    } else {
      ensure_land_maps_ready(scen1_r())
      static_land_img(scen1_r(), input$mp_class, year_r())
    }
  })

  output$mp_img2 <- renderUI({
    scen2 <- scen2_r()
    req(scen2, scen2 != "None")
    if (isTRUE(input$mp_interactive)) {
      leafletOutput("mp_map2", height = MAP_H)
    } else {
      ensure_land_maps_ready(scen2)
      static_land_img(scen2, input$mp_class, year_r())
    }
  })

  output$mp_map1 <- renderLeaflet({
    req(scen1_r())
    cfg <- cfg_r()
    make_land_leaflet_map(scen1_r(), input$mp_class, cfg$code, year_r(), cfg$palette, overlays_r())
  })

  output$mp_map2 <- renderLeaflet({
    req(scen2_r(), scen2_r() != "None")
    cfg <- cfg_r()
    make_land_leaflet_map(scen2_r(), input$mp_class, cfg$code, year_r(), cfg$palette, overlays_r())
  })

  output$mp_dl1 <- downloadHandler(
    filename = function() paste0(scen1_r(), "_", gsub(" ", "_", input$mp_class), "_", year_r(), ".png"),
    content  = function(file) tryCatch(
      generate_land_png(file, scen1_r(), input$mp_class, year_r(), cfg_r(), overlays_r()),
      error = function(e) message("mp_dl1 error: ", e$message)
    )
  )

  output$mp_dl2 <- downloadHandler(
    filename = function() paste0(scen2_r(), "_", gsub(" ", "_", input$mp_class), "_", year_r(), ".png"),
    content  = function(file) tryCatch(
      generate_land_png(file, scen2_r(), input$mp_class, year_r(), cfg_r(), overlays_r()),
      error = function(e) message("mp_dl2 error: ", e$message)
    )
  )

  # Toggle overlays via proxy (no map re-render needed)
  observeEvent(input$mp_overlays, {
    sel <- input$mp_overlays
    for (map_id in c("mp_map1", "mp_map2")) {
      p <- leafletProxy(map_id, session)
      for (grp in MAP_OVERLAY_GROUPS) {
        if (grp %in% sel) p <- p %>% showGroup(grp)
        else               p <- p %>% hideGroup(grp)
      }
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

}

# ── Deforestation infrastructure ──────────────────────────────────────────────
DEFOR_CEIL    <- 310   # ±310 (1000 ha) — symmetric with LAND_BREAKS upper bound
DEFOR_PERIODS <- list(
  "2000 → 2020" = c(start = 2000, end = 2020),
  "2000 → 2025" = c(start = 2000, end = 2025),
  "2000 → 2030" = c(start = 2000, end = 2030),
  "2000 → 2040" = c(start = 2000, end = 2040),
  "2000 → 2050" = c(start = 2000, end = 2050)
)

load_defor_raster <- function(folder, year_start, year_end) {
  r_full <- load_land_raster(folder)
  if (is.null(r_full)) return(NULL)
  l_start <- paste0("y", year_start, "..primforest")
  l_end   <- paste0("y", year_end,   "..primforest")
  if (!l_start %in% names(r_full) || !l_end %in% names(r_full)) return(NULL)
  r_full[[l_end]] - r_full[[l_start]]
}

generate_defor_png <- function(file, scen, period, active_overlays) {
  r_diff <- load_defor_raster(scen, period["start"], period["end"])
  if (is.null(r_diff)) return(invisible(NULL))

  cols <- colorRampPalette(RColorBrewer::brewer.pal(11, "RdBu"))(200)

  ov_files <- c(
    Country        = "data/shapefiles/brasil_wgs84.shp",
    States         = "data/shapefiles/br_states.shp",
    Biomes         = "data/shapefiles/br_biomes.shp",
    Matopiba       = "data/shapefiles/matopiba.shp",
    `Legal Amazon` = "data/shapefiles/legal_amazonia.shp"
  )
  ov_style <- list(
    Country        = list(col = "#333333", lwd = 1.5, lty = 1),
    States         = list(col = "gray",    lwd = 0.5, lty = 1),
    Biomes         = list(col = "black",   lwd = 1.0, lty = 1),
    Matopiba       = list(col = "#555555", lwd = 1.5, lty = 2),
    `Legal Amazon` = list(col = "cyan",    lwd = 1.5, lty = 2)
  )

  png(file, width = 2000, height = 1700, res = 200)
  on.exit(dev.off())
  tryCatch({
    terra::plot(r_diff, col = cols, range = c(-DEFOR_CEIL, DEFOR_CEIL),
                mar = c(2, 1, 3, 1),
                plg = list(x = "bottomright", title = "1000 ha", cex = 0.75),
                main = "")
    for (nm in names(ov_files)) {
      if (nm %in% active_overlays)
        tryCatch({
          v <- terra::vect(ov_files[[nm]])
          plot(v, add = TRUE, border = ov_style[[nm]]$col,
               lwd = ov_style[[nm]]$lwd, lty = ov_style[[nm]]$lty)
        }, error = function(e) NULL)
    }
    mtext(paste0("Primary Forest Loss/Gain | ", period["start"], "–", period["end"], " | ", scen),
          side = 3, adj = 0.5, line = 1.8, cex = 0.85, font = 2)
  }, error = function(e) message("PNG error: ", e$message))
}

# Static mode (Interactive switch OFF): ensure every period PNG exists for `scen`.
ensure_defor_maps_ready <- function(scen) {
  periods    <- names(DEFOR_PERIODS)
  file_names <- vapply(periods, function(p) {
    pr <- DEFOR_PERIODS[[p]]
    paste0(scen, "_Deforestation_", pr["start"], "-", pr["end"], ".png")
  }, character(1))
  gen_calls <- lapply(seq_along(periods), function(i) {
    pr <- DEFOR_PERIODS[[periods[i]]]
    function() generate_defor_png(file.path("maps", scen, "deforestation", file_names[i]),
                                  scen, pr, STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(scen, "deforestation", file_names, gen_calls, "Deforestation",
                   detail_labels = periods)
}

static_defor_img <- function(scen, period_label) {
  p <- DEFOR_PERIODS[[period_label]]
  tags$img(src = file.path("maps", scen, "deforestation",
                           paste0(scen, "_Deforestation_", p["start"], "-", p["end"], ".png")),
           class = "static-map-img")
}

make_defor_leaflet_map <- function(folder, year_start, year_end,
                                   visible_overlays = MAP_OVERLAY_GROUPS) {
  r_diff <- load_defor_raster(folder, year_start, year_end)
  if (is.null(r_diff)) {
    return(leaflet() %>% addTiles() %>%
             addControl(paste("No data for", folder), position = "topright"))
  }
  pal <- colorNumeric("RdBu", domain = c(-DEFOR_CEIL, DEFOR_CEIL), na.color = "transparent")
  m <- leaflet() %>%
    addProviderTiles("Esri.WorldGrayCanvas") %>%
    fitBounds(BRAZIL_EXT[1], BRAZIL_EXT[3], BRAZIL_EXT[2], BRAZIL_EXT[4]) %>%
    addRasterImage(r_diff, colors = pal, opacity = 1.0, project = TRUE) %>%
    addLegend(pal = pal, values = c(-DEFOR_CEIL, DEFOR_CEIL), title = "1000 ha",
              position = "bottomright", labFormat = labelFormat(digits = 0)) %>%
    addControl(html = paste0("<b>Primary Forest Loss/Gain<br>",
                             folder, " (", year_start, "–", year_end, ")</b>"),
               position = "topright")
  if (!is.null(shp_country))
    m <- m %>% addPolylines(data = shp_country, color = "#333333", weight = 1.5, opacity = 1.0, group = "Country")
  if (!is.null(shp_states))
    m <- m %>% addPolylines(data = shp_states,  color = "gray",    weight = 0.5, opacity = 0.7, group = "States")
  if (!is.null(shp_biomes))
    m <- m %>% addPolylines(data = shp_biomes,   color = "black",   weight = 1.0, opacity = 0.9, group = "Biomes")
  if (!is.null(shp_matopiba))
    m <- m %>% addPolylines(data = shp_matopiba, color = "#555555", weight = 1.5, opacity = 1.0,
                             dashArray = "6, 10", group = "Matopiba")
  if (!is.null(shp_amazonia))
    m <- m %>% addPolylines(data = shp_amazonia, color = "cyan",    weight = 1.5, opacity = 1.0,
                             dashArray = "6, 10", group = "Legal Amazon")
  for (grp in setdiff(MAP_OVERLAY_GROUPS, visible_overlays))
    m <- m %>% hideGroup(grp)
  m
}

# ── Deforestation sidebar UI ──────────────────────────────────────────────────
defor_sidebar_ui <- function() {
  tagList(
    input_switch("df_interactive", "Interactive", value = FALSE),
    selectInput("df_scen1", "Scenario 1",
                choices  = mz_scenarios,
                selected = map_default_scen1),
    selectInput("df_scen2", "Scenario 2",
                choices  = c("None", mz_scenarios),
                selected = map_default_scen2),
    conditionalPanel(condition = "input.df_interactive", map_layer_switches_ui("df"))
  )
}

# ── Deforestation server ──────────────────────────────────────────────────────
make_defor_server <- function(input, output, session) {
  observe_year_timeline(input, session, "df", field = "period", choices = names(DEFOR_PERIODS))
  scen1_r    <- reactive(input$df_scen1)
  scen2_r    <- reactive(input$df_scen2)
  period_r   <- reactive(DEFOR_PERIODS[[input$df_period]])
  overlays_r <- reactive(get_map_layers_r(input, "df"))

  # Just the *initial* height, painted before the page has laid out — the
  # resizeLeafletMaps() JS in tags$head() immediately measures the real
  # available space and corrects it exactly (see the comment there for why a
  # guessed px offset alone isn't reliable enough here).
  MAP_H <- "calc(100vh - 150px)"

  output$df_img1 <- renderUI({
    req(scen1_r())
    if (isTRUE(input$df_interactive)) {
      leafletOutput("df_map1", height = MAP_H)
    } else {
      ensure_defor_maps_ready(scen1_r())
      static_defor_img(scen1_r(), input$df_period)
    }
  })

  output$df_img2 <- renderUI({
    scen2 <- scen2_r()
    req(scen2, scen2 != "None")
    if (isTRUE(input$df_interactive)) {
      leafletOutput("df_map2", height = MAP_H)
    } else {
      ensure_defor_maps_ready(scen2)
      static_defor_img(scen2, input$df_period)
    }
  })

  output$df_map1 <- renderLeaflet({
    req(scen1_r())
    p <- period_r()
    make_defor_leaflet_map(scen1_r(), p["start"], p["end"], overlays_r())
  })

  output$df_map2 <- renderLeaflet({
    req(scen2_r(), scen2_r() != "None")
    p <- period_r()
    make_defor_leaflet_map(scen2_r(), p["start"], p["end"], overlays_r())
  })

  output$df_dl1 <- downloadHandler(
    filename = function() {
      p <- period_r()
      paste0(scen1_r(), "_Deforestation_", p["start"], "-", p["end"], ".png")
    },
    content = function(file) tryCatch(
      generate_defor_png(file, scen1_r(), period_r(), overlays_r()),
      error = function(e) message("df_dl1 error: ", e$message)
    )
  )

  output$df_dl2 <- downloadHandler(
    filename = function() {
      p <- period_r()
      paste0(scen2_r(), "_Deforestation_", p["start"], "-", p["end"], ".png")
    },
    content = function(file) tryCatch(
      generate_defor_png(file, scen2_r(), period_r(), overlays_r()),
      error = function(e) message("df_dl2 error: ", e$message)
    )
  )

  observeEvent(input$df_overlays, {
    sel <- input$df_overlays
    for (map_id in c("df_map1", "df_map2")) {
      p <- leafletProxy(map_id, session)
      for (grp in MAP_OVERLAY_GROUPS) {
        if (grp %in% sel) p <- p %>% showGroup(grp)
        else               p <- p %>% hideGroup(grp)
      }
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
}

# ── Crop Maps infrastructure ──────────────────────────────────────────────────
# rainfed/irrigated codes come from crops_cfg (single source of truth)
crop_map_cfg <- lapply(crops_cfg, function(cfg)
  list(rainfed = cfg$rainfed, irrigated = cfg$irrigated, palette = "Reds"))

mz_crop_scenarios <- available_scenarios[sapply(available_scenarios, function(s)
  file.exists(file.path("output", s, "cell.land_0.5.mz")) &&
  file.exists(file.path("output", s, "cell.croparea_0.5_share.mz")))]

crop_map_default_scen1 <- if ("BRA_capEmissions" %in% mz_crop_scenarios) "BRA_capEmissions" else mz_crop_scenarios[1]
crop_map_default_scen2 <- if ("BRA_newMap"  %in% mz_crop_scenarios) "BRA_newMap" else
                          if (length(mz_crop_scenarios) >= 2) mz_crop_scenarios[2] else "None"

.crop_share_cache <- new.env(parent = emptyenv())

load_crop_share_raster <- function(folder) {
  key <- make.names(folder)
  if (exists(key, envir = .crop_share_cache)) return(get(key, envir = .crop_share_cache))
  mz_path <- file.path("output", folder, "cell.croparea_0.5_share.mz")
  if (!file.exists(mz_path)) return(NULL)
  message("Reading crop share .mz: ", folder)
  r <- as.SpatRaster(magclass::read.magpie(mz_path))
  terra::crs(r) <- "EPSG:4326"
  r_br <- terra::crop(r, terra::ext(BRAZIL_EXT[1], BRAZIL_EXT[2], BRAZIL_EXT[3], BRAZIL_EXT[4]))
  brazil_vect <- tryCatch(
    terra::vect("data/shapefiles/brasil_wgs84.shp"),
    error = function(e) tryCatch(terra::vect("data/shapefiles/br_states.shp"), error = function(e2) NULL)
  )
  if (!is.null(brazil_vect)) r_br <- terra::mask(r_br, brazil_vect)
  assign(key, r_br, envir = .crop_share_cache)
  r_br
}

load_crop_area_raster <- function(folder, rainfed_code, irrigated_code, year) {
  r_share <- load_crop_share_raster(folder)
  r_land  <- load_land_raster(folder)          # all land classes, already in 1000 ha
  if (is.null(r_share) || is.null(r_land)) return(NULL)
  lyr_rf    <- paste0("y", year, "..", rainfed_code)
  lyr_irr   <- paste0("y", year, "..", irrigated_code)
  lyr_total <- paste0("y", year, "..", MZ_LAND_CLASSES)
  if (!lyr_rf  %in% names(r_share) || !lyr_irr %in% names(r_share)) return(NULL)
  lyr_total <- lyr_total[lyr_total %in% names(r_land)]
  if (length(lyr_total) == 0) return(NULL)
  # cell.croparea_0.5_share.mz shares are a fraction of the CELL'S TOTAL
  # terrestrial area (crop+past+forestry+primforest+secdforest+urban+other),
  # not a fraction of the "crop" land pool alone — verified against the
  # national Croparea report series (was off by ~2-3x using cropland alone).
  r_cell_total <- sum(r_land[[lyr_total]])
  (r_share[[lyr_rf]] + r_share[[lyr_irr]]) * r_cell_total
}

generate_crop_png <- function(file, scen, crop_name, year, active_overlays) {
  cfg    <- crop_map_cfg[[crop_name]]
  r_area <- load_crop_area_raster(scen, cfg$rainfed, cfg$irrigated, year)
  if (is.null(r_area)) return(invisible(NULL))

  n_col <- length(LAND_BREAKS) - 1
  cols  <- colorRampPalette(RColorBrewer::brewer.pal(min(9, n_col), cfg$palette))(n_col)

  ov_files <- c(
    Country        = "data/shapefiles/brasil_wgs84.shp",
    States         = "data/shapefiles/br_states.shp",
    Biomes         = "data/shapefiles/br_biomes.shp",
    Matopiba       = "data/shapefiles/matopiba.shp",
    `Legal Amazon` = "data/shapefiles/legal_amazonia.shp"
  )
  ov_style <- list(
    Country        = list(col = "#333333", lwd = 1.5, lty = 1),
    States         = list(col = "gray",    lwd = 0.5, lty = 1),
    Biomes         = list(col = "black",   lwd = 1.0, lty = 1),
    Matopiba       = list(col = "#555555", lwd = 1.5, lty = 2),
    `Legal Amazon` = list(col = "cyan",    lwd = 1.5, lty = 2)
  )

  png(file, width = 2000, height = 1700, res = 200)
  on.exit(dev.off())
  tryCatch({
    terra::plot(r_area, col = cols, breaks = LAND_BREAKS,
                mar = c(2, 1, 3, 1),
                plg = list(x = "bottomright", title = "1000 ha", cex = 0.75),
                main = "")
    for (nm in names(ov_files)) {
      if (nm %in% active_overlays)
        tryCatch({
          v <- terra::vect(ov_files[[nm]])
          plot(v, add = TRUE, border = ov_style[[nm]]$col,
               lwd = ov_style[[nm]]$lwd, lty = ov_style[[nm]]$lty)
        }, error = function(e) NULL)
    }
    mtext(paste0(crop_name, " Area | ", year, " | ", scen),
          side = 3, adj = 0.5, line = 1.8, cex = 0.85, font = 2)
  }, error = function(e) message("PNG error: ", e$message))
}

# Static mode (Interactive switch OFF): ensure every crop/year PNG exists for `scen`.
ensure_crop_maps_ready <- function(scen) {
  combos <- expand.grid(crop = names(crop_map_cfg), year = LAND_MAP_YEARS,
                        stringsAsFactors = FALSE)
  file_names <- paste0(scen, "_", combos$crop, "_Area_", combos$year, ".png")
  gen_calls <- lapply(seq_len(nrow(combos)), function(i) {
    cr <- combos$crop[i]; yr <- combos$year[i]
    function() generate_crop_png(file.path("maps", scen, "crop", file_names[i]),
                                 scen, cr, yr, STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(scen, "crop", file_names, gen_calls, "Crop",
                   detail_labels = paste(combos$crop, combos$year))
}

static_crop_img <- function(scen, crop_name, yr) {
  tags$img(src = file.path("maps", scen, "crop",
                           paste0(scen, "_", crop_name, "_Area_", yr, ".png")),
           class = "static-map-img")
}

make_crop_leaflet_map <- function(folder, crop_name, year,
                                  visible_overlays = MAP_OVERLAY_GROUPS) {
  cfg    <- crop_map_cfg[[crop_name]]
  r_area <- load_crop_area_raster(folder, cfg$rainfed, cfg$irrigated, year)
  if (is.null(r_area)) {
    return(leaflet() %>% addTiles() %>%
             addControl(paste("No data for", folder), position = "topright"))
  }
  pal <- colorBin(cfg$palette, domain = c(0, 310),
                  bins = LAND_BREAKS, na.color = "transparent")
  m <- leaflet() %>%
    addProviderTiles("Esri.WorldGrayCanvas") %>%
    fitBounds(BRAZIL_EXT[1], BRAZIL_EXT[3], BRAZIL_EXT[2], BRAZIL_EXT[4]) %>%
    addRasterImage(r_area, colors = pal, opacity = 1.0, project = TRUE) %>%
    addLegend(pal = pal, values = LAND_BREAKS, title = "1000 ha",
              position = "bottomright", labFormat = labelFormat(digits = 0)) %>%
    addControl(html = paste0("<b>", crop_name, " Area<br>",
                             folder, " (", year, ")</b>"), position = "topright")
  if (!is.null(shp_country))
    m <- m %>% addPolylines(data = shp_country, color = "#333333", weight = 1.5, opacity = 1.0, group = "Country")
  if (!is.null(shp_states))
    m <- m %>% addPolylines(data = shp_states,  color = "gray",    weight = 0.5, opacity = 0.7, group = "States")
  if (!is.null(shp_biomes))
    m <- m %>% addPolylines(data = shp_biomes,   color = "black",   weight = 1.0, opacity = 0.9, group = "Biomes")
  if (!is.null(shp_matopiba))
    m <- m %>% addPolylines(data = shp_matopiba, color = "#555555", weight = 1.5, opacity = 1.0,
                             dashArray = "6, 10", group = "Matopiba")
  if (!is.null(shp_amazonia))
    m <- m %>% addPolylines(data = shp_amazonia, color = "cyan",    weight = 1.5, opacity = 1.0,
                             dashArray = "6, 10", group = "Legal Amazon")
  for (grp in setdiff(MAP_OVERLAY_GROUPS, visible_overlays))
    m <- m %>% hideGroup(grp)
  m
}

# ── Crop Maps sidebar UI ──────────────────────────────────────────────────────
crop_maps_sidebar_ui <- function() {
  tagList(
    input_switch("cm_interactive", "Interactive", value = FALSE),
    selectInput("cm_scen1", "Scenario 1",
                choices  = mz_crop_scenarios,
                selected = crop_map_default_scen1),
    selectInput("cm_scen2", "Scenario 2",
                choices  = c("None", mz_crop_scenarios),
                selected = crop_map_default_scen2),
    selectInput("cm_crop", "Crop",
                choices  = names(crop_map_cfg),
                selected = "Soybean"),
    conditionalPanel(condition = "input.cm_interactive", map_layer_switches_ui("cm"))
  )
}

# ── Crop Maps server ──────────────────────────────────────────────────────────
make_crop_maps_server <- function(input, output, session) {
  observe_year_timeline(input, session, "cm")
  scen1_r    <- reactive(input$cm_scen1)
  scen2_r    <- reactive(input$cm_scen2)
  crop_r     <- reactive(input$cm_crop)
  year_r     <- reactive(input$cm_year)
  overlays_r <- reactive(get_map_layers_r(input, "cm"))

  # Just the *initial* height, painted before the page has laid out — the
  # resizeLeafletMaps() JS in tags$head() immediately measures the real
  # available space and corrects it exactly (see the comment there for why a
  # guessed px offset alone isn't reliable enough here).
  MAP_H <- "calc(100vh - 150px)"

  output$cm_img1 <- renderUI({
    req(scen1_r())
    if (isTRUE(input$cm_interactive)) {
      leafletOutput("cm_map1", height = MAP_H)
    } else {
      ensure_crop_maps_ready(scen1_r())
      static_crop_img(scen1_r(), crop_r(), year_r())
    }
  })

  output$cm_img2 <- renderUI({
    scen2 <- scen2_r()
    req(scen2, scen2 != "None")
    if (isTRUE(input$cm_interactive)) {
      leafletOutput("cm_map2", height = MAP_H)
    } else {
      ensure_crop_maps_ready(scen2)
      static_crop_img(scen2, crop_r(), year_r())
    }
  })

  output$cm_map1 <- renderLeaflet({
    req(scen1_r())
    make_crop_leaflet_map(scen1_r(), crop_r(), year_r(), overlays_r())
  })

  output$cm_map2 <- renderLeaflet({
    req(scen2_r(), scen2_r() != "None")
    make_crop_leaflet_map(scen2_r(), crop_r(), year_r(), overlays_r())
  })

  output$cm_dl1 <- downloadHandler(
    filename = function() paste0(scen1_r(), "_", crop_r(), "_Area_", year_r(), ".png"),
    content  = function(file) tryCatch(
      generate_crop_png(file, scen1_r(), crop_r(), year_r(), overlays_r()),
      error = function(e) message("cm_dl1 error: ", e$message)
    )
  )

  output$cm_dl2 <- downloadHandler(
    filename = function() paste0(scen2_r(), "_", crop_r(), "_Area_", year_r(), ".png"),
    content  = function(file) tryCatch(
      generate_crop_png(file, scen2_r(), crop_r(), year_r(), overlays_r()),
      error = function(e) message("cm_dl2 error: ", e$message)
    )
  )

  observeEvent(input$cm_overlays, {
    sel <- input$cm_overlays
    for (map_id in c("cm_map1", "cm_map2")) {
      p <- leafletProxy(map_id, session)
      for (grp in MAP_OVERLAY_GROUPS) {
        if (grp %in% sel) p <- p %>% showGroup(grp)
        else               p <- p %>% hideGroup(grp)
      }
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
}

# ── Serve images ──────────────────────────────────────────────────────────────
addResourcePath("images", normalizePath("data/images", mustWork = FALSE))
# addResourcePath() requires the directory to already exist — on a first-ever
# run (fresh clone, nothing generated yet) "maps/" doesn't exist and this
# throws "Couldn't normalize path in addResourcePath" at startup.
dir.create("maps", showWarnings = FALSE)
addResourcePath("maps", normalizePath("maps", mustWork = FALSE))

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_navbar(
  title        = HTML('<span style="display:inline-flex; align-items:center; gap:8px;"><img src="images/magpieLogo.png" height="26" style="border-radius:50%; background-color:white; padding:2px;">MAgPIE-Brazil Scenario Viewer</span>'),
  window_title = "MAgPIE-Brazil Scenario Viewer",
  header = tags$head(
    tags$link(rel = "icon", type = "image/svg+xml", href = "images/favicon.svg"),
    # Both map/image content types (Interactive ON = leaflet, OFF = static
    # <img>) are sized by JS measurement, not a guessed `calc(100vh - Npx)`
    # offset — a fixed px offset can never be exact, since it depends on the
    # navbar's actual wrapped height (this app's navbar renders as 2 rows via
    # custom flex CSS), the timeline row's height, font/zoom settings, etc.
    # For leaflet, two attempts at guessing a bigger offset (120px, then
    # 150px) both still left the map taller than the viewport. The static
    # <img>'s `max-height: calc(100vh - 120px)` CSS looked fine at first
    # because it's usually width- (not height-) constrained in practice — but
    # with only 1 scenario selected the image gets the full row width and
    # *does* become height-limited, hitting that same too-generous 120px
    # budget and overflowing exactly like leaflet did.
    #
    # resizeMapFrames() measures the real gap directly for every mounted map:
    # for leaflet widgets, sets `el.style.height` to exactly
    # `window.innerHeight - (its own top position) - a small bottom margin`,
    # then calls Leaflet's own `map.invalidateSize()` (the R `leaflet`
    # package has no `invalidateSize()` proxy method, so this has to reach
    # Leaflet's JS object directly via `HTMLWidgets.find(...).getMap()`); for
    # static `<img>`s, sets `el.style.maxHeight` (not a forced `height` — the
    # image should still be free to come out shorter than that when it's
    # width-, not height-, constrained) to the same measured value. `MAP_H`
    # (leaflet, in each map server function) and `.static-map-img`'s CSS
    # `max-height` are both still set — they're just the *initial* paint
    # value before this JS runs and corrects it exactly.
    #
    # Runs on window resize, and on every Shiny `shiny:value` event (fires
    # whenever any output re-renders) rather than being wired to specific
    # reactive triggers server-side — this one JS pass automatically also
    # covers the case a map's *container width* changes via pure CSS reflow
    # (e.g. Scenario 2 toggled on/off resizing the other map's slot), which
    # neither Leaflet nor a plain `<img>`'s max-height notices on its own,
    # without needing a dedicated per-tab server-side observer for it.
    tags$script(HTML("
      function resizeMapFrames() {
        document.querySelectorAll('.map-frame .leaflet.html-widget').forEach(function(el) {
          var top = el.getBoundingClientRect().top;
          var h = window.innerHeight - top - 12;
          if (h > 100) el.style.height = h + 'px';
          var widget = HTMLWidgets.find('#' + el.id);
          if (widget && widget.getMap) {
            var map = widget.getMap();
            if (map) map.invalidateSize();
          }
        });
        document.querySelectorAll('.map-frame .static-map-img').forEach(function(el) {
          var top = el.getBoundingClientRect().top;
          var h = window.innerHeight - top - 12;
          if (h > 100) el.style.maxHeight = h + 'px';
        });
      }
      window.addEventListener('resize', resizeMapFrames);
      $(document).on('shiny:value', function(ev) { setTimeout(resizeMapFrames, 0); });
      $(document).on('shiny:connected', function(ev) { setTimeout(resizeMapFrames, 200); });
    ")),
    tags$style(HTML("
      .navbar { background: linear-gradient(90deg, #2E7D32 0%, #C8A000 50%, #002776 100%) !important; }
      .navbar-brand, .navbar .nav-link, .navbar .navbar-text { text-shadow: 0 1px 3px rgba(0,0,0,0.55) !important; }
      .navbar .nav-link         { color: rgba(255,255,255,0.85) !important; }
      .navbar .nav-link:hover   { color: rgba(255,255,255,0.97) !important; }
      .navbar .nav-link.active  { color: rgba(255,255,255,1.00) !important; }
      .navbar .container-fluid   { display: flex !important; flex-wrap: wrap !important; }
      .navbar-brand              { flex: 0 0 100% !important; padding-bottom: 2px; }
      .navbar-collapse           { flex: 0 0 100% !important; }
      .navbar-nav                { flex-direction: row !important; }
      .navbar-nav .nav-link      { font-size: 1rem; }
      .tab-pane > br:first-child { display: none; }
      .tab-content               { padding-top: 8px; }
      .bslib-sidebar-layout > .sidebar                { font-size: 0.8rem; }
      .bslib-sidebar-layout > .sidebar .control-label { font-weight: 600; }
      .selectize-input, .selectize-dropdown           { font-size: 0.8rem !important; }
      /* bslib's sidebar-content is a flex column with gap: 1rem between every
         top-level child, ON TOP OF each control's own margin — that (not the
         individual control margins) is the main source of large sidebar gaps. */
      .bslib-sidebar-layout > .sidebar > .sidebar-content { gap: 8px; }
      .bslib-sidebar-layout > .sidebar .shiny-input-container { margin-bottom: 0; }
      .scale-group .shiny-input-container,
      .layers-group .shiny-input-container,
      .scen-group  .shiny-input-container { margin-bottom: 2px; }
      /* A bit more breathing room before Layers than the uniform 8px gap
         gives every other pair of sidebar controls (Maps tabs sidebars —
         Period now lives in the timeline above the map, not the sidebar,
         so Layers directly follows the class/crop dropdown in all 3 tabs). */
      .layers-group-mp, .layers-group-cm, .layers-group-df { margin-top: 8px; }
      /* Same breathing room before Years in the chart tabs (Land Use /
         Emissions / Crops / Livestock) as Layers gets in the map tabs. */
      .years-group { margin-top: 8px; }
      /* Maps tabs — year/period timeline (radioButtons styled as a segmented button-group) */
      #mp_year.shiny-input-container, #cm_year.shiny-input-container,
      #df_period.shiny-input-container { margin-bottom: 0; }
      #mp_prev_year, #mp_next_year, #cm_prev_year, #cm_next_year,
      #df_prev_period, #df_next_period {
        font-size: 0.9rem !important; line-height: 1.4; padding: 5px 10px;
      }
      #mp_year .shiny-options-group, #cm_year .shiny-options-group,
      #df_period .shiny-options-group {
        display: inline-flex !important; border: 1.5px solid #2E7D32;
        border-radius: 4px; overflow: hidden;
      }
      #mp_year .radio, #mp_year .radio-inline, #mp_year .form-check,
      #cm_year .radio, #cm_year .radio-inline, #cm_year .form-check,
      #df_period .radio, #df_period .radio-inline, #df_period .form-check {
        margin: 0 !important; padding: 0 !important;
      }
      #mp_year input[type='radio'], #cm_year input[type='radio'],
      #df_period input[type='radio'] {
        position: absolute !important; opacity: 0 !important;
        width: 0 !important; height: 0 !important; margin: 0 !important; padding: 0 !important;
      }
      #mp_year label, #mp_year .form-check-label,
      #cm_year label, #cm_year .form-check-label,
      #df_period label, #df_period .form-check-label {
        margin: 0 !important; padding: 0 !important; display: block;
      }
      #mp_year label span, #cm_year label span, #df_period label span {
        display: block; padding: 5px 14px; cursor: pointer;
        background: white; color: #2E7D32; font-weight: 500;
        font-size: 0.9rem; white-space: nowrap; line-height: 1.4;
      }
      #mp_year label:hover span, #cm_year label:hover span,
      #df_period label:hover span { background: #e8f5e9; }
      #mp_year input[type='radio']:checked + span,
      #cm_year input[type='radio']:checked + span,
      #df_period input[type='radio']:checked + span { background: #2E7D32; color: white; }
      /* map_stage_ui() — 1-2 map slots side by side, each with a Download PNG
         button pinned to its own corner (see map_stage_ui()).
         .map-slot (flex:1, no explicit height) just distributes width
         between 1-2 maps; .map-frame is the actual positioning anchor for
         the download button, and is sized differently per content type:
          - static <img>: shrink-wraps to the image's real rendered box
            (display:inline-block, centered in the slot via `justify-
            content:center` on .map-slot) — this is what keeps the button
            sitting ON the image's corner instead of floating in blank
            letterbox space when the image's aspect ratio doesn't match the
            slot's. An earlier version gave .map-slot a fixed, viewport-tall
            height with object-fit:contain on the image, which centered the
            (smaller) image inside that oversized invisible box — leaving a
            visible gap above the image and pushing the corner-pinned button
            below the actual image (and often below the viewport fold,
            needing a scroll to see it at all). Don't reintroduce that.
          - leaflet (.leaflet-container): has no intrinsic aspect ratio (it
            just fills whatever box it's given, per leafletOutput's own
            height=MAP_H / default width='100%'), so .map-frame is full width/block
            here instead of shrink-wrapped — inline-block sizing doesn't
            apply since there's no intrinsic content size to shrink to.
         :has() distinguishes the two cases live, including content inserted
         asynchronously by Shiny/Leaflet's own JS after initial page load. */
      .map-stage-row { display: flex; gap: 12px; align-items: flex-start; }
      .map-slot { flex: 1 1 0; min-width: 0; display: flex; justify-content: center; }
      .map-frame { position: relative; }
      .map-frame:has(.static-map-img) { display: inline-block; max-width: 100%; }
      .map-frame:has(.leaflet-container) { display: block; width: 100%; }
      .static-map-img {
        display: block; max-width: 100%; max-height: calc(100vh - 120px); height: auto;
      }
      .map-dl-btn {
        position: absolute; bottom: 8px; left: 8px; z-index: 500;
        font-size: 0.75rem; padding: 4px 10px;
        box-shadow: 0 1px 4px rgba(0,0,0,0.35);
      }
      /* ensure_maps_ready()'s withProgress (style = old) re-skinned into a
         centered, backdrop-dimmed box — scoped under .shiny-progress-container
         so Shiny's default notification-style progress/toasts elsewhere in
         the app (#shiny-notification-panel) are untouched. */
      .shiny-progress-container {
        top: 0 !important; left: 0 !important; height: 100vh !important;
        display: flex !important; align-items: center; justify-content: center;
        background: rgba(0, 0, 0, 0.45);
      }
      .shiny-progress-container .shiny-progress.open {
        position: relative !important; top: auto !important;
        background: white; border-radius: 8px; box-shadow: 0 8px 32px rgba(0, 0, 0, 0.35);
        padding: 28px 32px; width: 420px; max-width: 90vw; text-align: center;
      }
      .shiny-progress-container .progress {
        position: relative !important; top: auto !important; width: 100%;
        height: 10px !important; margin: 18px 0 10px 0 !important;
        background: #e0e0e0; border-radius: 4px; overflow: hidden;
      }
      .shiny-progress-container .progress-bar {
        background: #2E7D32 !important; height: 100%;
      }
      .shiny-progress-container .progress-text {
        position: static !important; width: auto !important;
        background: none !important; opacity: 1; padding: 0 !important;
      }
      .shiny-progress-container .progress-message {
        display: block; font-size: 1rem;
      }
      .shiny-progress-container .progress-detail {
        display: block; color: #555; font-size: 0.85rem; margin-top: 6px;
      }
    ")),
  ),
  theme = bs_theme(primary = "#2E7D32", version = 5),
  bg    = "#2E7D32",

  nav_panel(HTML("&#x1F33F; Land Use"),
    layout_sidebar(sidebar = sidebar(tab_sidebar_ui("lu", landuse_map, "Land Use Class", "Cropland",
                                                    show_region = TRUE)),
                   uiOutput("lu_ui"))),

  nav_panel(HTML("&#x1F4A8; Emissions"),
    layout_sidebar(sidebar = sidebar(tab_sidebar_ui("em", emiss_map, "Emission Class")),
                   uiOutput("em_ui"))),

  nav_panel(HTML("&#x1F33E; Crops"),
    layout_sidebar(sidebar = sidebar(crops_sidebar_ui()),
                   uiOutput("cr_ui"))),

  nav_panel(HTML("&#x1F404; Livestock"),
    layout_sidebar(sidebar = sidebar(tab_sidebar_ui("lv", livestock_map, "Product")),
                   uiOutput("lv_ui"))),

  nav_panel(HTML("&#x1F30D; Land Use Maps"),
    layout_sidebar(sidebar = sidebar(maps_sidebar_ui()),
                   tagList(map_year_timeline_ui("mp", selected = "2020"), map_stage_ui("mp")))),

  nav_panel(HTML("&#x1F331; Crop Maps"),
    layout_sidebar(sidebar = sidebar(crop_maps_sidebar_ui()),
                   tagList(map_year_timeline_ui("cm", selected = "2020"), map_stage_ui("cm")))),

  nav_panel(HTML("&#x1FA93; Deforestation Maps"),
    layout_sidebar(sidebar = sidebar(defor_sidebar_ui()),
                   tagList(map_year_timeline_ui("df", field = "period",
                                               choices = names(DEFOR_PERIODS),
                                               selected = names(DEFOR_PERIODS)[1]),
                          map_stage_ui("df"))))
)

# ── Scenario selection shared across chart tabs ───────────────────────────────
# Land Use / Emissions / Crops / Livestock each render their own scenario
# switches (scenario_switches_ui), but per user request the selection should
# carry over between them instead of being picked per tab: toggling a
# scenario on one tab keeps the other three in sync. A single reactiveVal
# holds the "current" selection; every tab's switches both feed it (on user
# toggle) and get pushed back into sync with it (on any tab's toggle) — the
# same update_switch-on-change pattern already used above for the Start-at-
# zero/Same-scale mutual exclusion, just fanned out across 4 tabs x N
# scenarios instead of 2 switches. `get_selected_scenarios_r()` reads
# straight from `input`, so no change needed there — this only keeps the
# switches themselves consistent.
CHART_SCEN_PREFIXES <- c("lu", "em", "cr", "lv")

sync_shared_scenarios <- function(input, session) {
  shared <- reactiveVal(tab_default_selected)

  lapply(CHART_SCEN_PREFIXES, function(prefix) {
    lapply(available_scenarios, function(s) {
      id <- paste0(prefix, "_scen_", make.names(s))
      observeEvent(input[[id]], {
        cur <- shared()
        new <- if (isTRUE(input[[id]])) union(cur, s) else setdiff(cur, s)
        new <- available_scenarios[available_scenarios %in% new]
        if (!identical(new, cur)) shared(new)
      }, ignoreInit = TRUE)
    })
  })

  observeEvent(shared(), {
    sel <- shared()
    for (prefix in CHART_SCEN_PREFIXES) {
      for (s in available_scenarios) {
        id   <- paste0(prefix, "_scen_", make.names(s))
        want <- s %in% sel
        if (!identical(isTRUE(input[[id]]), want))
          update_switch(id, value = want, session = session)
      }
    }
  }, ignoreInit = TRUE)
}

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  sync_shared_scenarios(input, session)
  make_tab_server("lu", landuse_map,   input, output, session)
  make_tab_server("em", emiss_map,     input, output, session, tbl_prefix = "Emissions")
  make_crops_server(input, output, session)
  make_tab_server("lv", livestock_map, input, output, session)
  make_maps_server(input, output, session)
  make_crop_maps_server(input, output, session)
  make_defor_server(input, output, session)
}

shinyApp(ui, server)

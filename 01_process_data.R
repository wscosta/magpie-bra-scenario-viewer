suppressPackageStartupMessages(library(dplyr))

# Folders come from 02_shiny_app.R / 00_data_sources.R when sourced from the
# app; standalone (Rscript 01_process_data.R) they default to output/ and
# data/processed/ as before.
output_dir    <- if (exists("SOURCE_OUTPUT_DIR"))    SOURCE_OUTPUT_DIR    else "output"
processed_dir <- if (exists("SOURCE_PROCESSED_DIR")) SOURCE_PROCESSED_DIR else "data/processed"

# ── MIF variable → display type name ─────────────────────────────────────────
# NOTE: variable column in quitte objects is a factor; always use as.character()
#       before indexing this map.
mif_var_map <- c(
  # Land use — no direct pull for "Forest"/Resources|Land Cover|+|Forest: that
  # MIF variable includes Planted Forest (Forestry), verified exactly (diff =
  # 0.000000 across every scenario/period) to equal Primary + Secondary +
  # Planted Forest. The Land Use tab's own "Native Vegetation" is computed
  # below instead (Primary + Secondary only, deliberately excluding
  # Forestry, per explicit user request 2026-08-20 — matches the definition
  # already used by the Land Use Maps tab's own MAgPIE-sourced "Native
  # Vegetation" map, and by the historical Mapbiomas comparison row, which
  # was always Primary+Secondary-only too since Forestry has its own
  # separate historical row).
  "Resources|Land Cover|Forest|Natural Forest|+|Primary Forest"                            = "Primary Forest",
  "Resources|Land Cover|Forest|Natural Forest|+|Secondary Forest"                          = "Secondary Forest",
  "Resources|Land Cover|+|Cropland"                                                        = "Cropland",
  "Resources|Land Cover|+|Pastures and Rangelands"                                         = "Pastures and Rangelands",
  "Resources|Land Cover|+|Other Land"                                                      = "Other Land",
  "Resources|Land Cover|+|Urban Area"                                                      = "Urban",
  # Planted Forest stock — needed (as its own class, not folded into "Forest")
  # only for the Land Use Change tab's "stayed as X" persistence flows.
  "Resources|Land Cover|Forest|+|Planted Forest"                                           = "Planted Forest",
  # Crop area
  "Resources|Land Cover|Cropland|Croparea|Crops|Oil crops|+|Soybean"                       = "Soybean Area",
  "Resources|Land Cover|Cropland|Croparea|Crops|Cereals|+|Maize"                           = "Maize Area",
  "Resources|Land Cover|Cropland|Croparea|Crops|Sugar crops|+|Sugar cane"                  = "Sugarcane Area",
  "Resources|Land Cover|Cropland|Croparea|Crops|Cereals|+|Rice"                            = "Rice Area",
  "Resources|Land Cover|Cropland|Croparea|Crops|Other crops|+|Pulses"                      = "Beans Area",
  "Resources|Land Cover|Cropland|Croparea|Crops|Other crops|+|Tropical roots"              = "Cassava Area",
  # Crop production (raw in Mt DM; scale to fresh weight applied in app config)
  "Production|Crops|Oil crops|+|Soybean"                                                   = "Soybean Production",
  "Production|Crops|Cereals|+|Maize"                                                       = "Maize Production",
  "Production|Crops|Sugar crops|+|Sugar cane"                                              = "Sugarcane Production",
  "Production|Crops|Cereals|+|Rice"                                                        = "Rice Production",
  "Production|Crops|Other crops|+|Pulses"                                                  = "Beans Production",
  "Production|Crops|Other crops|+|Tropical roots"                                          = "Cassava Production",
  # Livestock production (raw in Mt DM)
  "Production|Livestock products|+|Ruminant meat"                                          = "Ruminant Meat",
  # Trade (raw in Mt DM/yr; DM->fresh-weight conversion applied in app config,
  # same as crops_cfg's moisture fields). No dedicated "Wheat" variable exists
  # in report.rds — MAgPIE only reports "Temperate cereals" (wheat + barley +
  # rye etc.); used as a proxy since Brazil's temperate-cereal imports are
  # almost entirely wheat (confirmed: 2020 BRA_default value, 6.74 Mt DM,
  # tracks histdatabrazil.csv's own Wheat Import/Comex row, ~6.46 Mt, closely
  # once DM-converted) — see trade_map's own comment in 02_shiny_app.R.
  "Trade|Exports|Crops|Oil crops|+|Soybean"                                                = "Soybean Export",
  "Trade|Exports|Crops|Cereals|+|Maize"                                                    = "Maize Export",
  "Trade|Exports|Livestock products|+|Ruminant meat"                                       = "Beef Export",
  "Trade|Exports|Crops|Cereals|+|Rice"                                                     = "Rice Export",
  "Trade|Imports|Crops|Cereals|+|Temperate cereals"                                        = "Wheat Import",
  "Trade|Imports|Crops|Cereals|+|Rice"                                                     = "Rice Import",
  # Net Trade (Mt DM/yr, Export - Import, verified exact) and Self-Sufficiency
  # (dimensionless ratio, Production/Consumption — report.rds's own unit is
  # literally "1") — 2 more Trade Types, same 5 products as above.
  "Trade|Net-Trade|Crops|Oil crops|+|Soybean"                                              = "Soybean Net-Trade",
  "Trade|Net-Trade|Crops|Cereals|+|Maize"                                                  = "Maize Net-Trade",
  "Trade|Net-Trade|Livestock products|+|Ruminant meat"                                     = "Beef Net-Trade",
  "Trade|Net-Trade|Crops|Cereals|+|Rice"                                                   = "Rice Net-Trade",
  "Trade|Net-Trade|Crops|Cereals|+|Temperate cereals"                                      = "Wheat Net-Trade",
  "Trade|Self-sufficiency|Crops|Oil crops|Soybean"                                         = "Soybean Self-Sufficiency",
  "Trade|Self-sufficiency|Crops|Cereals|Maize"                                             = "Maize Self-Sufficiency",
  "Trade|Self-sufficiency|Livestock products|Ruminant meat"                                = "Beef Self-Sufficiency",
  "Trade|Self-sufficiency|Crops|Cereals|Rice"                                              = "Rice Self-Sufficiency",
  "Trade|Self-sufficiency|Crops|Cereals|Temperate cereals"                                 = "Wheat Self-Sufficiency",
  # Meat demand, per species (Mt DM/yr) — summed into "Meat Demand" below.
  "Demand|Food|Livestock products|+|Ruminant meat"                                         = "Ruminant Meat Demand",
  "Demand|Food|Livestock products|+|Pig meat"                                              = "Pig Meat Demand",
  "Demand|Food|Livestock products|+|Poultry meat"                                          = "Poultry Meat Demand",
  # Population (million people) — used for Meat Demand per Capita above and
  # directly on the Others tab.
  "Population"                                                                             = "Population",
  # Nitrogen Use Efficiency — Cropland only
  "Resources|Nitrogen|Cropland Budget|Nitrogen Use Efficiency complete"                    = "NUE (Cropland)",
  # Emissions – totals
  "Emissions|CO2|Land|+|Land-use Change"                                                   = "CO2 AFOLU",
  "Emissions|CH4|Land"                                                                     = "CH4 AFOLU",
  "Emissions|N2O|Land"                                                                     = "N2O AFOLU",
  # Emissions – CH4 breakdown
  "Emissions|CH4|Land|Agriculture|+|Enteric fermentation"                                  = "CH4 Enteric Fermentation",
  "Emissions|CH4|Land|Agriculture|+|Rice"                                                  = "CH4 Rice",
  "Emissions|CH4|Land|Agriculture|+|Animal waste management"                               = "CH4 Animal Waste Management",
  "Emissions|CH4|Land|Biomass Burning|+|Burning of Crop Residues"                         = "CH4 Burning of Crop Residues",
  # Emissions – N2O breakdown
  "Emissions|N2O|Land|Agriculture|+|Animal Waste Management"                               = "N2O Animal Waste Management",
  "Emissions|N2O|Land|Biomass Burning|+|Burning of Crop Residues"                         = "N2O Burning of Crop Residues",
  "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Decay of Crop Residues"            = "N2O Decay of Crop Residues",
  "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Inorganic Fertilizers"             = "N2O Inorganic Fertilizers",
  "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Manure applied to Croplands"       = "N2O Manure Applied to Croplands",
  "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Pasture"                           = "N2O Pasture",
  "Emissions|N2O|Land|Peatland|+|Managed"                                                  = "N2O Peatland",
  "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Soil Organic Matter Loss"          = "N2O Soil Organic Matter Loss",
  # Emissions – CO2-equivalent view (AR6 GWP-100), Emissions tab's Gas
  # selector. report.rds already provides these precomputed, so read them
  # directly rather than multiplying the raw values above by a constant.
  "Emissions|CH4_GWP100AR6|Land"                                                           = "CH4 AFOLU CO2eq",
  "Emissions|N2O_GWP100AR6|Land"                                                           = "N2O AFOLU CO2eq",
  "Emissions|CH4_GWP100AR6|Land|Agriculture|+|Enteric fermentation"                        = "CH4 Enteric Fermentation CO2eq",
  "Emissions|CH4_GWP100AR6|Land|Agriculture|+|Rice"                                        = "CH4 Rice CO2eq",
  "Emissions|CH4_GWP100AR6|Land|Agriculture|+|Animal waste management"                     = "CH4 Animal Waste Management CO2eq",
  "Emissions|CH4_GWP100AR6|Land|Biomass Burning|+|Burning of Crop Residues"               = "CH4 Burning of Crop Residues CO2eq",
  "Emissions|N2O_GWP100AR6|Land|Agriculture|+|Animal Waste Management"                     = "N2O Animal Waste Management CO2eq",
  "Emissions|N2O_GWP100AR6|Land|Biomass Burning|+|Burning of Crop Residues"               = "N2O Burning of Crop Residues CO2eq",
  "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Decay of Crop Residues"  = "N2O Decay of Crop Residues CO2eq",
  "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Inorganic Fertilizers"   = "N2O Inorganic Fertilizers CO2eq",
  "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Manure applied to Croplands" = "N2O Manure Applied to Croplands CO2eq",
  "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Pasture"                 = "N2O Pasture CO2eq",
  "Emissions|N2O_GWP100AR6|Land|Peatland|+|Managed"                                        = "N2O Peatland CO2eq",
  "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Soil Organic Matter Loss" = "N2O Soil Organic Matter Loss CO2eq",
  # Total AFOLU (CO2 + CH4 + N2O, all in AR6 GWP-100 terms) — report.rds
  # already provides this precomputed (Gt CO2e/yr), exactly equal to summing
  # the CO2/CH4_GWP100AR6/N2O_GWP100AR6 AFOLU totals above after unit
  # alignment (verified: ratio == 1 at every period).
  "Emissions|GWP100AR6|Land"                                                               = "Total AFOLU CO2eq"
)

# ── Land Use Change tab: full land-transition matrix (Mha/yr) ────────────────
# `Resources|Land Transitions|From {X}|...|To {Y}` gives gross area converted
# from class X to class Y per 5-year period (verified against report.rds's
# own Land Cover stock: summing these flows over 1995-2020 exactly reproduces
# the Primary Forest stock change over that window, confirming each period's
# value is the flow *ending* at that period, i.e. covering (period-5, period)).
# MUST stay in sync with 02_shiny_app.R's own copy of LUC_CLASSES (that copy
# builds the Sankey diagram; this one only needs the variable names to know
# what to keep). Stored as type = "LUC|{from}|{to}" so 02_shiny_app.R can
# parse the pair back out of df_magpie without a second lookup table.
LUC_CLASSES <- c("Primary Forest", "Secondary Forest", "Planted Forest",
                 "Cropland", "Pastures and Rangelands", "Other Land", "Urban Area")

luc_var_name <- function(from, to) {
  if (to %in% c("Planted Forest", "Primary Forest", "Secondary Forest")) {
    paste0("Resources|Land Transitions|From ", from, "|To Forest|+|To ", to)
  } else {
    paste0("Resources|Land Transitions|From ", from, "|+|To ", to)
  }
}

luc_pairs <- expand.grid(from = LUC_CLASSES, to = LUC_CLASSES, stringsAsFactors = FALSE)
luc_pairs <- luc_pairs[luc_pairs$from != luc_pairs$to, ]
luc_var_map <- setNames(paste0("LUC|", luc_pairs$from, "|", luc_pairs$to),
                        mapply(luc_var_name, luc_pairs$from, luc_pairs$to))

mif_var_map <- c(mif_var_map, luc_var_map)

# ── Land Use Change tab: cumulative net change per class (Stacked Bar) ───────
# `Resources|Land Cover Change|...` is a DIFFERENT report.rds family from
# `Resources|Land Transitions` above — its unit is "million ha wrt 1995",
# i.e. each period's value is already the cumulative stock change SINCE 1995
# (not a 5-year flow rate) — verified: the value at period 2000 for Primary
# Forest (-1.890973) exactly equals stock(2000) - stock(1995) from
# `Resources|Land Cover|...|Primary Forest`. So no period-summing/×5 is
# needed here (unlike LUC_CLASSES/Land Transitions above) — 02_shiny_app.R
# just reads these values directly per period. 1995 itself is always 0 for
# every class (it's the baseline), which is why the Stacked Bar chart starts
# at 2000, not 1995. Stored as type = "LUC_NET|{class}" (parallel naming to
# "LUC|{from}|{to}" above, but for a single-class net-change series instead
# of a from/to pair).
luc_net_change_var <- function(class) {
  if (class %in% c("Primary Forest", "Secondary Forest")) {
    paste0("Resources|Land Cover Change|Forest|Natural Forest|+|", class)
  } else if (class == "Planted Forest") {
    "Resources|Land Cover Change|Forest|+|Planted Forest"
  } else {
    paste0("Resources|Land Cover Change|+|", class)
  }
}
luc_net_change_map <- setNames(paste0("LUC_NET|", LUC_CLASSES),
                               sapply(LUC_CLASSES, luc_net_change_var))
mif_var_map <- c(mif_var_map, luc_net_change_map)

# ── Others tab: Protected Area (sum of all 7 land classes, million ha) ───────
# `Resources|Land Cover Conserved|{class}|+|Protected` — same 7 classes as
# LUC_CLASSES, summed into one "Protected Area" total. No historical
# comparison yet.
protected_area_var <- function(class) {
  if (class %in% c("Primary Forest", "Secondary Forest")) {
    paste0("Resources|Land Cover Conserved|Forest|Natural Forest|", class, "|+|Protected")
  } else if (class == "Planted Forest") {
    "Resources|Land Cover Conserved|Forest|Planted Forest|+|Protected"
  } else {
    paste0("Resources|Land Cover Conserved|", class, "|+|Protected")
  }
}
protected_area_map <- setNames(paste0(LUC_CLASSES, " Protected"),
                               sapply(LUC_CLASSES, protected_area_var))
mif_var_map <- c(mif_var_map, protected_area_map)

# ── Scan output/ for scenarios ────────────────────────────────────────────────
folders <- list.dirs(output_dir, recursive = FALSE, full.names = FALSE)
folders <- folders[file.exists(file.path(output_dir, folders, "report.rds"))]

if (length(folders) == 0) stop("No scenario folder with a report.rds found inside ", output_dir)
message("Scenarios found: ", paste(folders, collapse = ", "))

# ── Process each scenario ─────────────────────────────────────────────────────
process_scenario <- function(folder) {
  raw     <- readRDS(file.path(output_dir, folder, "report.rds"))
  var_chr <- as.character(raw$variable)
  raw[var_chr %in% names(mif_var_map), ] %>%
    filter(region == "BRA", period <= 2050) %>%
    mutate(type   = mif_var_map[as.character(variable)],
           folder = folder,
           year   = as.integer(period),
           value  = as.numeric(value)) %>%
    select(folder, type, year, value, unit)
}

# One unreadable report.rds (e.g. a run still being copied into the folder)
# must not take the folder's other scenarios down with it.
df_magpie <- bind_rows(lapply(folders, function(folder)
  tryCatch(process_scenario(folder), error = function(e) {
    message("Skipping scenario ", folder, ": ", conditionMessage(e))
    NULL
  })))
if (nrow(df_magpie) == 0) stop("No scenario with results for Brazil (region BRA) found inside ", output_dir)

# ── Land Use tab: Native Vegetation (Primary Forest + Secondary Forest) ──────
# Deliberately excludes Forestry/Planted Forest — see mif_var_map's comment
# above for why there's no single report.rds variable for this. landuse_map's
# "Native Vegetation" entry (02_shiny_app.R) reads this type, not "Forest".
native_veg <- df_magpie %>%
  filter(type %in% c("Primary Forest", "Secondary Forest")) %>%
  group_by(folder, year) %>%
  summarise(value = sum(value), unit = unit[1], .groups = "drop") %>%
  mutate(type = "Native Vegetation") %>%
  select(folder, type, year, value, unit)
df_magpie <- bind_rows(df_magpie, native_veg)

# ── Livestock tab: Meat Demand (Ruminant + Pig + Poultry, tDM) ───────────────
# Sum all 3 meat types (not Ruminant alone) — provisional, may be split back
# out per-species if the wider group decides otherwise. Kept in Mt DM/yr
# (report.rds's own unit for these Demand variables) — no historical
# source yet.
meat_demand <- df_magpie %>%
  filter(type %in% c("Ruminant Meat Demand", "Pig Meat Demand", "Poultry Meat Demand")) %>%
  group_by(folder, year) %>%
  summarise(value = sum(value), unit = unit[1], .groups = "drop") %>%
  mutate(type = "Meat Demand") %>%
  select(folder, type, year, value, unit)
df_magpie <- bind_rows(df_magpie, meat_demand)

# ── Livestock tab: Meat Demand per Capita (kg DM/capita/yr) ──────────────────
# Meat Demand (Mt DM/yr) / Population (million people) is already t DM per
# person per year (Mega cancels Mega) — × 1000 for the more standard
# kg/capita/yr reporting unit. Keeps the DM basis (no fresh-weight
# conversion, same as Meat Demand itself).
population <- df_magpie %>% filter(type == "Population") %>% select(folder, year, population = value)
meat_demand_pc <- meat_demand %>%
  inner_join(population, by = c("folder", "year")) %>%
  mutate(value = value / population * 1000, type = "Meat Demand per Capita", unit = "kg DM/capita/yr") %>%
  select(folder, type, year, value, unit)
df_magpie <- bind_rows(df_magpie, meat_demand_pc)

# ── Others tab: Protected Area (sum of the 7 protected_area_map types) ───────
protected_area <- df_magpie %>%
  filter(type %in% paste0(LUC_CLASSES, " Protected")) %>%
  group_by(folder, year) %>%
  summarise(value = sum(value), unit = unit[1], .groups = "drop") %>%
  mutate(type = "Protected Area") %>%
  select(folder, type, year, value, unit)
df_magpie <- bind_rows(df_magpie, protected_area)

message("── MAgPIE data (rows per type x folder):")
print(table(df_magpie$type, df_magpie$folder))

# ── Historical data ───────────────────────────────────────────────────────────
df_hist <- read.csv("data/csv/histdatabrazil.csv",
                    check.names = FALSE, stringsAsFactors = FALSE)
colnames(df_hist) <- trimws(colnames(df_hist))
df_hist <- df_hist %>%
  mutate(type   = trimws(type),
         source = trimws(source),
         year   = as.integer(trimws(as.character(year))),
         value  = as.numeric(value))

message("── Historical types: ", paste(sort(unique(df_hist$type)), collapse = ", "))

# ── Save ──────────────────────────────────────────────────────────────────────
dir.create(processed_dir, showWarnings = FALSE, recursive = TRUE)
saveRDS(df_magpie, file.path(processed_dir, "df_magpie.rds"))
saveRDS(df_hist,   file.path(processed_dir, "df_hist.rds"))

# Signature of the files that determine df_magpie/df_hist's *content* (variable
# mappings, historical rows) — lets 02_shiny_app.R's needs_reprocess() detect a
# stale cache even when the set of scenario folders hasn't changed (e.g. this
# script was updated in place over an existing data/processed/ cache).
processing_source_files <- c("01_process_data.R", "data/csv/histdatabrazil.csv")
source_hash <- paste(tools::md5sum(processing_source_files[file.exists(processing_source_files)]), collapse = "|")
saveRDS(source_hash, file.path(processed_dir, "source_hash.rds"))

# Size + modification time of each report.rds read above (same format as
# reports_signature() in 02_shiny_app.R) — lets the app notice a scenario that
# was rerun in place under the same folder name.
report_info <- file.info(file.path(output_dir, folders, "report.rds"))
saveRDS(paste(folders, report_info$size, format(report_info$mtime, "%Y%m%d%H%M%S"), collapse = "|"),
        file.path(processed_dir, "reports_sig.rds"))

message("Saved to ", processed_dir, ": df_magpie.rds, df_hist.rds, source_hash.rds, reports_sig.rds")

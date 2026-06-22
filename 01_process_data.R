suppressPackageStartupMessages(library(dplyr))

output_dir <- "output"

# ── MIF variable → display type name ─────────────────────────────────────────
# Names taken from 04_buildReport.R variable → type mapping
# NOTE: variable column in quitte objects is a factor; always use as.character()
#       before indexing this map.
mif_var_map <- c(
  # Land use
  "Resources|Land Cover|+|Forest"                                                          = "Forest",
  "Resources|Land Cover|Forest|Natural Forest|+|Primary Forest"                            = "Primary Forest",
  "Resources|Land Cover|Forest|Natural Forest|+|Secondary Forest"                          = "Secondary Forest",
  "Resources|Land Cover|+|Cropland"                                                        = "Cropland",
  "Resources|Land Cover|+|Pastures and Rangelands"                                         = "Pastures and Rangelands",
  "Resources|Land Cover|+|Other Land"                                                      = "Other Land",
  "Resources|Land Cover|+|Urban Area"                                                      = "Urban",
  # Crop area
  "Resources|Land Cover|Cropland|Croparea|Crops|Oil crops|+|Soybean"                       = "Soybean Area",
  "Resources|Land Cover|Cropland|Croparea|Crops|Cereals|+|Maize"                           = "Maize Area",
  "Resources|Land Cover|Cropland|Croparea|Crops|Sugar crops|+|Sugar cane"                  = "Sugarcane Area",
  # Crop production (raw in Mt DM; scale to fresh weight applied in app config)
  "Production|Crops|Oil crops|+|Soybean"                                                   = "Soybean Production",
  "Production|Crops|Cereals|+|Maize"                                                       = "Maize Production",
  "Production|Crops|Sugar crops|+|Sugar cane"                                              = "Sugarcane Production",
  # Livestock production (raw in Mt DM)
  "Production|Livestock products|+|Ruminant meat"                                          = "Ruminant Meat",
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
  "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Soil Organic Matter Loss"          = "N2O Soil Organic Matter Loss"
)

# ── Scan output/ for scenarios ────────────────────────────────────────────────
folders <- list.dirs(output_dir, recursive = FALSE, full.names = FALSE)
folders <- folders[file.exists(file.path(output_dir, folders, "report.rds"))]

if (length(folders) == 0) stop("No report.rds found inside output/")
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

df_magpie <- bind_rows(lapply(folders, process_scenario))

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
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(df_magpie, "data/processed/df_magpie.rds")
saveRDS(df_hist,   "data/processed/df_hist.rds")
message("Saved: df_magpie.rds, df_hist.rds")

library(shiny)
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(plotly))
suppressPackageStartupMessages(library(bslib))
suppressPackageStartupMessages(library(magclass))
suppressPackageStartupMessages(library(terra))
suppressPackageStartupMessages(library(leaflet))
suppressPackageStartupMessages(library(leafem))
suppressPackageStartupMessages(library(sf))
suppressPackageStartupMessages(library(chorddiag))

APP_TITLE <- "IPEA - MAgPIE-Brazil - Scenario Viewer"
# Shown at the top right of the page. Add 1 to the last number on every release.
APP_VERSION <- "Ver. 2.2026.12.005"

# Look of Ipea's Atlas Econômico: its blues, Raleway for titles and Public Sans
# for text (Verdana/sans-serif when Google Fonts can't be reached).
COL_NAVY   <- "#071D41"
COL_BLUE   <- "#1351B4"
FONT_TEXT  <- "Public Sans, Verdana, sans-serif"
FONT_TITLE <- "Raleway, Public Sans, Verdana, sans-serif"
CHART_FONT  <- list(family = FONT_TEXT)
CHART_TITLE <- list(family = FONT_TITLE, color = COL_NAVY, size = 16)

# ── Load processed data ───────────────────────────────────────────────────────
# Reprocess whenever output/ folders differ from what is cached in df_magpie.rds,
# OR the files that determine df_magpie/df_hist's *content* have changed since
# the cache was built (01_process_data.R itself, histdatabrazil.csv) — comparing
# only scenario folder names misses the case where this app's code was updated
# in place over an old data/processed/ cache with the same scenario folders: the
# stale cache is silently kept, a newly-added tab's types are missing from
# df_magpie, and something downstream that indexes into an empty list errors out
# (e.g. the Trade tab's first_type/first_prod lookup) instead of reprocessing.
#
# Data source (see 00_data_sources.R): which folder the scenarios are read
# from, and where this source's processed data and generated map PNGs are
# cached. When this file is sourced on its own (no 00_data_sources.R), these
# default to the original locations — output/, data/processed/ and maps/.
if (!exists("SOURCE_OUTPUT_DIR"))    SOURCE_OUTPUT_DIR    <- "output"
if (!exists("SOURCE_PROCESSED_DIR")) SOURCE_PROCESSED_DIR <- "data/processed"
if (!exists("SOURCE_MAPS_DIR"))      SOURCE_MAPS_DIR      <- "maps"
if (!exists("SOURCE_MAPS_URL"))      SOURCE_MAPS_URL      <- "maps"
if (!exists("SOURCE_ID"))            SOURCE_ID            <- "default"
if (!exists("DATA_SOURCES"))         DATA_SOURCES         <- NULL
if (!exists("MAPS_BACKGROUND"))      MAPS_BACKGROUND      <- FALSE

processed_file <- function(name) file.path(SOURCE_PROCESSED_DIR, name)

output_folders_available <- function() {
  dirs <- list.dirs(SOURCE_OUTPUT_DIR, recursive = FALSE, full.names = FALSE)
  sort(dirs[file.exists(file.path(SOURCE_OUTPUT_DIR, dirs, "report.rds"))])
}

processing_source_files <- c("01_process_data.R", "data/csv/histdatabrazil.csv")

processing_source_hash <- function() {
  existing <- processing_source_files[file.exists(processing_source_files)]
  if (length(existing) == 0) return(NA_character_)
  paste(tools::md5sum(existing), collapse = "|")
}

# Size + modification time of every scenario's report.rds — catches a run that
# was redone in place under the same folder name (common in a shared
# output folder), which the folder-name comparison alone would miss.
reports_signature <- function(folders = output_folders_available()) {
  info <- file.info(file.path(SOURCE_OUTPUT_DIR, folders, "report.rds"))
  paste(folders, info$size, format(info$mtime, "%Y%m%d%H%M%S"), collapse = "|")
}

needs_reprocess <- function() {
  if (!file.exists(processed_file("df_magpie.rds")) ||
      !file.exists(processed_file("df_hist.rds")) ||
      !file.exists(processed_file("source_hash.rds")) ||
      !file.exists(processed_file("reports_sig.rds"))) return(TRUE)
  cached_folders <- sort(unique(readRDS(processed_file("df_magpie.rds"))$folder))
  cached_hash    <- readRDS(processed_file("source_hash.rds"))
  !identical(output_folders_available(), cached_folders) ||
    !identical(processing_source_hash(), cached_hash) ||
    !identical(reports_signature(), readRDS(processed_file("reports_sig.rds")))
}

# Run in its own environment (child of this one, so it sees SOURCE_*) so its
# intermediate variables don't leak into the app.
if (needs_reprocess()) source("01_process_data.R", local = new.env())
df_magpie <- readRDS(processed_file("df_magpie.rds"))
df_hist   <- readRDS(processed_file("df_hist.rds"))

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
  s <- intersect(c("BRA_capEmissions", "BRA_default"), available_scenarios)
  if (length(s) > 0) s else available_scenarios[seq_len(min(2, length(available_scenarios)))]
}

# One toggle switch per scenario (Land Use / Emissions / Crops / Livestock
# sidebars, and — since scenario counts became unbounded there too — the 3
# map tabs), instead of a checkboxGroupInput multi-select — same pattern as
# map_layer_switches_ui() below for the map Layers toggles. `scenarios`
# defaults to `available_scenarios` (the chart tabs' full report.rds set);
# map tabs pass `mz_scenarios`/`mz_crop_scenarios` instead, since a map can
# only ever show scenarios that also have the required .mz raster file(s).
scenario_switches_ui <- function(prefix, scenarios = available_scenarios) {
  div(class = "scen-group",
      tags$label("Scenarios", class = "control-label"),
      lapply(scenarios, function(s)
        input_switch(paste0(prefix, "_scen_", make.names(s)), s,
                     value = s %in% tab_default_selected))
  )
}

get_selected_scenarios_r <- function(input, prefix, scenarios = available_scenarios) {
  scenarios[sapply(scenarios, function(s)
    isTRUE(input[[paste0(prefix, "_scen_", make.names(s))]]))]
}

# Icon-only "Chart type" picker (mirrors MapBiomas' UI, per user request) —
# a single button showing the currently-selected chart type's icon; clicking
# it opens a small dropdown menu (Line/Column/Area, each icon + label) and
# picking one collapses back to just that icon. Everywhere downstream
# (add_scenario_trace, add_hist_trace, make_plot, etc.) reads
# input[["{id}_chart"]] and compares it against the literal strings "Line
# chart"/"Bar chart"/"Area chart" — this keeps those exact internal *values*
# and that exact input id by using a REAL (but visually hidden)
# radioButtons() under the hood; the dropdown is a pure-CSS/JS skin driven by
# initChartTypeDropdowns() in tags$head(), clicking a dropdown item just
# checks the matching hidden native radio and fires its `change` event, so
# nothing downstream needed to change.
#
# CHART_TYPE_LABELS is the *display text only* — "Bar chart"'s value is
# unchanged (still what every comparison site checks), but the user felt the
# vertical-bar icon (fa-chart-column) reads as a column chart, not a bar
# chart, and asked for the visible label to say "Column chart" instead. Only
# the dropdown item text uses this map; the underlying radioButtons' own
# label uses it too (for screen readers, since it's hidden from sighted
# users) but its `choices` values are still the plain CHART_TYPE_CHOICES.
CHART_TYPE_CHOICES <- c("Line chart", "Bar chart", "Area chart")
CHART_TYPE_ICONS   <- c("Line chart" = "chart-line", "Bar chart" = "chart-column", "Area chart" = "chart-area")
CHART_TYPE_LABELS  <- c("Line chart" = "Line chart", "Bar chart" = "Column chart", "Area chart" = "Area chart")

# Generalized beyond just "Chart type" so the Land Use Change tab's
# Sankey/Chord picker (see LUC_DIAGRAM_CHOICES below) can reuse the exact
# same icon-dropdown widget + its shiny:connected JS handler (that handler
# queries `.chart-type-dropdown` generically by class/data-attributes, not
# by a hardcoded id, so a second instance with different choices/icons/ids
# needs zero JS changes). Defaults reproduce the original Chart-type-only
# signature exactly, so every existing chart_type_ui(id) call is unaffected.
chart_type_ui <- function(id, input_suffix = "_chart", choices = CHART_TYPE_CHOICES,
                          icons = CHART_TYPE_ICONS, labels = CHART_TYPE_LABELS,
                          default = choices[1], label = "Chart type") {
  full_id <- paste0(id, input_suffix)
  div(class = "chart-type-dropdown dropdown", `data-chart-id` = full_id,
      tags$button(
        class = "btn btn-outline-secondary btn-sm dropdown-toggle chart-type-toggle",
        type = "button", `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
        title = label,
        tags$i(class = paste0("fas fa-", icons[[default]]))
      ),
      tags$ul(class = "dropdown-menu",
        lapply(choices, function(choice) {
          tags$li(tags$a(
            href = "#",
            class = paste("dropdown-item chart-type-item", if (choice == default) "active"),
            `data-value` = choice, `data-icon` = icons[[choice]],
            tags$i(class = paste0("fas fa-", icons[[choice]])), " ", labels[[choice]]
          ))
        })
      ),
      div(class = "chart-type-hidden-radio",
          radioButtons(full_id, label,
                       choices = setNames(choices, labels[choices]),
                       selected = default))
  )
}

# ── Config maps ───────────────────────────────────────────────────────────────
# df_type : name as stored in df_magpie (ASCII)
# hist_type: name in histdatabrazil.csv
# scale   : factor applied to raw MAgPIE values (unit conversion)
# variable: exact report.rds MIF variable name (mirrors 01_process_data.R's
#           mif_var_map, kept in sync by hand) — only landuse_map carries this
#           field for now, used by the Land Use tab's (i) hover tooltip.

landuse_map <- list(
  # df_type = "Native Vegetation" (computed in 01_process_data.R, Primary +
  # Secondary Forest summed) — NOT report.rds's own "Forest"/Resources|Land
  # Cover|+|Forest, which includes Forestry/Planted Forest (verified exactly
  # equal to Primary+Secondary+Planted, diff = 0.000000). Changed 2026-08-20
  # per explicit user request, to match the Land Use Maps tab's own
  # MAgPIE-sourced "Native Vegetation" map (land_class_cfg, Primary+Secondary
  # only) and the historical Mapbiomas comparison row (hist_type = "Forest"
  # in histdatabrazil.csv — that row was always Primary+Secondary-only too,
  # since Forestry has always had its own separate historical row).
  "Native Vegetation"       = list(df_type = "Native Vegetation",       hist_type = "Forest",                  hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1, variable = "Sum of Resources|Land Cover|Forest|Natural Forest|+|{Primary, Secondary} Forest"),
  # Historical: Mapbiomas "Native Vegetation" 5-class sum minus "Vegetação
  # Secundária Consolidada" (build_primary_forest_hist.R, auxiliary/ CSVs) —
  # a broader definition than MAgPIE's own model "Primary Forest" (any native
  # vegetation not already known to be consolidated secondary regrowth, not
  # a land-use-history-tracked "never cleared" state), so the scenario line
  # and historical trace sit at noticeably different magnitudes — expected,
  # not a bug, added 2026-08-20 per explicit user request.
  "Primary Forest"          = list(df_type = "Primary Forest",          hist_type = "Primary Forest",          hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1, variable = "Resources|Land Cover|Forest|Natural Forest|+|Primary Forest"),
  "Secondary Forest"        = list(df_type = "Secondary Forest",        hist_type = "Secondary Forest",        hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1, variable = "Resources|Land Cover|Forest|Natural Forest|+|Secondary Forest"),
  # Planted forest stock (df_magpie "Planted Forest", already parsed in
  # 01_process_data.R for the LUC tab). Historical: Mapbiomas' "Agropecuária
  # > Silvicultura" row (auxiliary/Série temporal de Cobertura Coverage 30m
  # por classe 19852025.csv, in ha) converted to million ha and appended to
  # histdatabrazil.csv for the 6 calibration years (1995-2020), matching
  # every other Mapbiomas-sourced class's year range.
  "Forestry"                = list(df_type = "Planted Forest",          hist_type = "Forestry",                hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1, variable = "Resources|Land Cover|Forest|+|Planted Forest"),
  "Cropland"                = list(df_type = "Cropland",                hist_type = "Cropland",                hist_source = "IBGE",      has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1, variable = "Resources|Land Cover|+|Cropland"),
  # LAPIG's own rows stay in histdatabrazil.csv but aren't read here anymore.
  # Mapbiomas source: same "Agropecuária > Pastagem" row/method as Forestry above.
  "Pastures and Rangelands" = list(df_type = "Pastures and Rangelands", hist_type = "Pastures and Rangelands", hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1, variable = "Resources|Land Cover|+|Pastures and Rangelands"),
  "Other Land"              = list(df_type = "Other Land",              hist_type = "Other Land",              hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1, variable = "Resources|Land Cover|+|Other Land"),
  "Urban"                   = list(df_type = "Urban",                   hist_type = "Urban",                   hist_source = "Mapbiomas", has_hist = TRUE,  y_label = "Area (Mha)",      scale = 1, variable = "Resources|Land Cover|+|Urban Area")
)

# Land Use display class → cell.land_0.5.mz element code(s), for the Region =
# "Biomes" breakdown (aggregates the raw cell raster by biome instead of using
# the national report.rds series). "Native Vegetation" = primary + secondary
# forest only (NOT "forestry"/planted forest) — changed 2026-08-20 to match
# landuse_map's own "Native Vegetation" redefinition above (see that entry's
# comment); the Total row (make_biome_tbl) re-calls get_scen() against the
# same df_magpie "Native Vegetation" type, so both stay reconciled.
biome_code_map <- list(
  "Native Vegetation"       = c("primforest", "secdforest"),
  "Primary Forest"          = "primforest",
  "Secondary Forest"        = "secdforest",
  "Forestry"                = "forestry",
  "Cropland"                = "crop",
  "Pastures and Rangelands" = "past",
  "Other Land"              = "other",
  "Urban"                   = "urban"
)

# AR6 GWP-100 factors (IPCC AR6 WG1 Ch.7, Table 7.15): N2O = 273; CH4 = 27.2
# (non-fossil/biogenic value — agricultural CH4 sources here are all
# biogenic, not the fossil 29.8), rounded to 27. Used only to scale the
# *historical* SEEG13 trace (see apply_gas_view() below) — the *modelled*
# series instead reads report.rds's own precomputed CH4_GWP100AR6/
# N2O_GWP100AR6 variables directly (df_type_co2eq, below), which is more
# accurate than a flat multiply: cross-checked empirically that every
# individual emission-source leaf variable's GWP100AR6 value is EXACTLY
# raw x 27 (CH4) or x 273 (N2O) at every period, but the two AFOLU *parent*
# aggregates (CH4 AFOLU, N2O AFOLU) come out very slightly off a flat
# multiply (N2O AFOLU: 274.5-276.4x depending on period, not a clean 273x) —
# presumably some sub-component (e.g. indirect N2O) aggregates slightly
# differently. Reading MAgPIE's own variable sidesteps needing to know why.
GWP_AR6_CH4 <- 27
GWP_AR6_N2O <- 273

# Gas selector (tab_sidebar_ui show_gas, Emissions tab only) — radioButtons,
# not a toggle switch: unlike this app's other binary sidebar controls, the
# two choices here are both meaningful, named states (not an ON/OFF with an
# implied default), so a switch's single "labels only the ON state" idiom
# didn't read clearly. CO2 AFOLU has nothing to convert, so it gets a single
# locked choice ("CO₂ (t) GWP-AR6" — no "e", it's not an equivalent); CH4/N2O
# classes get "CO₂e (t) GWP-AR6" (default, "e" = equivalent) plus their own
# native-gas choice. Total AFOLU (cfg$co2eq_only) is already a sum expressed
# in GWP terms with no native-gas equivalent at all, so it also gets a single
# locked choice, but the CO2e one (unlike CO2 AFOLU's plain-CO2 lock).
GAS_CO2_LABEL   <- "CO₂ (t) GWP-AR6"
GAS_CO2EQ_LABEL <- "CO₂e (t) GWP-AR6"

gas_choices_for <- function(cfg) {
  if (is.null(cfg$df_type_co2eq)) {
    return(if (isTRUE(cfg$co2eq_only)) GAS_CO2EQ_LABEL else GAS_CO2_LABEL)
  }
  native_label <- if (startsWith(cfg$df_type, "CH4")) "CH₄ (t)" else "N₂O (t)"
  c(GAS_CO2EQ_LABEL, native_label)
}

# Swaps a CH4/N2O emiss_map entry's df_type/variable/scale/y_label over to
# its CO2-equivalent view (and rescales the historical trace by the same
# AR6 GWP-100 factor via hist_scale, since SEEG13's raw CH4/N2O mass is
# still directly convertible by that same physical constant) whenever `gas`
# is the CO2eq choice (or NULL/unset, e.g. session start before the Gas
# input exists) — a no-op for CO2 AFOLU (no df_type_co2eq field) and for any
# tmap not carrying that field at all (every non-Emissions tab). Requesting
# the native gas explicitly (gas == "CH₄ (t)"/"N₂O (t)") returns cfg as-is.
apply_gas_view <- function(cfg, gas) {
  if (is.null(cfg$df_type_co2eq) || is.null(gas) || gas == GAS_CO2EQ_LABEL) {
    if (!is.null(cfg$df_type_co2eq)) {
      cfg$df_type    <- cfg$df_type_co2eq
      cfg$variable   <- cfg$variable_co2eq
      cfg$scale      <- 1
      cfg$hist_scale <- cfg$gwp_factor
      cfg$y_label    <- "Mt CO₂eq/yr"
    }
    return(cfg)
  }
  cfg
}

# Emissions – display names use Unicode subscripts (₂ = ₂, ₄ = ₄)
# df_type holds the ASCII name stored in df_magpie
# CO2: Mt → Gt (÷1000); AWM/BCR/Peatland/SOML: Mt → kt (×1000) — native-gas
# view only; CO2-equivalent view (df_type_co2eq/gwp_factor, apply_gas_view())
# always uses a flat Mt CO2eq/yr scale regardless of native magnitude.
emiss_map <- list(
  "CO₂ AFOLU"                         = list(df_type = "CO2 AFOLU",                    hist_type = "CO2 AFOLU",                    hist_source = "SEEG13", has_hist = TRUE, y_label = "Gt CO₂/yr",  scale = 1/1000, hist_scale = 1/1000, year_min = 2000L, zero_line = TRUE, variable = "Emissions|CO2|Land|+|Land-use Change"),
  "CH₄ AFOLU"                         = list(df_type = "CH4 AFOLU",                    hist_type = "CH4 AFOLU",                    hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt CH₄/yr",  scale = 1, variable = "Emissions|CH4|Land",
                                             df_type_co2eq = "CH4 AFOLU CO2eq", variable_co2eq = "Emissions|CH4_GWP100AR6|Land", gwp_factor = GWP_AR6_CH4),
  "N₂O AFOLU"                         = list(df_type = "N2O AFOLU",                    hist_type = "N2O AFOLU",                    hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr",  scale = 1, variable = "Emissions|N2O|Land",
                                             df_type_co2eq = "N2O AFOLU CO2eq", variable_co2eq = "Emissions|N2O_GWP100AR6|Land", gwp_factor = GWP_AR6_N2O),
  # Total AFOLU = CO2 + CH4 + N2O, all in AR6 GWP-100 terms (report.rds's own
  # precomputed sum, Gt CO2e/yr — see 01_process_data.R). No native-gas
  # equivalent exists (it's a cross-gas sum), so the Gas radio is locked to
  # the single CO2e choice via co2eq_only, unlike every other entry here.
  "Total AFOLU"                       = list(df_type = "Total AFOLU CO2eq", hist_type = NA, hist_source = NA, has_hist = FALSE, y_label = "Gt CO₂e/yr", scale = 1, year_min = 2000L, zero_line = TRUE, variable = "Emissions|GWP100AR6|Land", co2eq_only = TRUE),
  "CH₄ Enteric Fermentation"          = list(df_type = "CH4 Enteric Fermentation",     hist_type = "CH4 Enteric Fermentation",     hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt CH₄/yr",  scale = 1, variable = "Emissions|CH4|Land|Agriculture|+|Enteric fermentation",
                                             df_type_co2eq = "CH4 Enteric Fermentation CO2eq", variable_co2eq = "Emissions|CH4_GWP100AR6|Land|Agriculture|+|Enteric fermentation", gwp_factor = GWP_AR6_CH4),
  "CH₄ Rice"                          = list(df_type = "CH4 Rice",                     hist_type = "CH4 Rice",                     hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt CH₄/yr",  scale = 1, variable = "Emissions|CH4|Land|Agriculture|+|Rice",
                                             df_type_co2eq = "CH4 Rice CO2eq", variable_co2eq = "Emissions|CH4_GWP100AR6|Land|Agriculture|+|Rice", gwp_factor = GWP_AR6_CH4),
  "CH₄ Animal Waste Management"       = list(df_type = "CH4 Animal Waste Management",  hist_type = "CH4 Animal Waste Management",  hist_source = "SEEG13", has_hist = TRUE, y_label = "kt CH₄/yr",  scale = 1000, hist_scale = 1000, variable = "Emissions|CH4|Land|Agriculture|+|Animal waste management",
                                             df_type_co2eq = "CH4 Animal Waste Management CO2eq", variable_co2eq = "Emissions|CH4_GWP100AR6|Land|Agriculture|+|Animal waste management", gwp_factor = GWP_AR6_CH4),
  "CH₄ Burning of Crop Residues"      = list(df_type = "CH4 Burning of Crop Residues", hist_type = "CH4 Burning of Crop Residues", hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt CH₄/yr",  scale = 1, variable = "Emissions|CH4|Land|Biomass Burning|+|Burning of Crop Residues",
                                             df_type_co2eq = "CH4 Burning of Crop Residues CO2eq", variable_co2eq = "Emissions|CH4_GWP100AR6|Land|Biomass Burning|+|Burning of Crop Residues", gwp_factor = GWP_AR6_CH4),
  "N₂O Animal Waste Management"       = list(df_type = "N2O Animal Waste Management",  hist_type = "N2O Animal Waste Management",  hist_source = "SEEG13", has_hist = TRUE, y_label = "kt N₂O/yr",  scale = 1000, hist_scale = 1000, variable = "Emissions|N2O|Land|Agriculture|+|Animal Waste Management",
                                             df_type_co2eq = "N2O Animal Waste Management CO2eq", variable_co2eq = "Emissions|N2O_GWP100AR6|Land|Agriculture|+|Animal Waste Management", gwp_factor = GWP_AR6_N2O),
  "N₂O Burning of Crop Residues"      = list(df_type = "N2O Burning of Crop Residues", hist_type = "N2O Burning of Crop Residues", hist_source = "SEEG13", has_hist = TRUE, y_label = "kt N₂O/yr",  scale = 1000, hist_scale = 1000, variable = "Emissions|N2O|Land|Biomass Burning|+|Burning of Crop Residues",
                                             df_type_co2eq = "N2O Burning of Crop Residues CO2eq", variable_co2eq = "Emissions|N2O_GWP100AR6|Land|Biomass Burning|+|Burning of Crop Residues", gwp_factor = GWP_AR6_N2O),
  "N₂O Decay of Crop Residues"        = list(df_type = "N2O Decay of Crop Residues",   hist_type = "N2O Decay of Crop Residues",   hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr",  scale = 1, variable = "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Decay of Crop Residues",
                                             df_type_co2eq = "N2O Decay of Crop Residues CO2eq", variable_co2eq = "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Decay of Crop Residues", gwp_factor = GWP_AR6_N2O),
  "N₂O Inorganic Fertilizers"         = list(df_type = "N2O Inorganic Fertilizers",    hist_type = "N2O Inorganic Fertilizers",    hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr",  scale = 1, variable = "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Inorganic Fertilizers",
                                             df_type_co2eq = "N2O Inorganic Fertilizers CO2eq", variable_co2eq = "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Inorganic Fertilizers", gwp_factor = GWP_AR6_N2O),
  "N₂O Manure Applied to Croplands"   = list(df_type = "N2O Manure Applied to Croplands", hist_type = "N2O Manure Applied to Croplands", hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr", scale = 1, variable = "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Manure applied to Croplands",
                                             df_type_co2eq = "N2O Manure Applied to Croplands CO2eq", variable_co2eq = "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Manure applied to Croplands", gwp_factor = GWP_AR6_N2O),
  "N₂O Pasture"                       = list(df_type = "N2O Pasture",                  hist_type = "N2O Pasture",                  hist_source = "SEEG13", has_hist = TRUE, y_label = "Mt N₂O/yr",  scale = 1, variable = "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Pasture",
                                             df_type_co2eq = "N2O Pasture CO2eq", variable_co2eq = "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Pasture", gwp_factor = GWP_AR6_N2O),
  "N₂O Peatland"                      = list(df_type = "N2O Peatland",                 hist_type = "N2O Peatland",                 hist_source = "SEEG13", has_hist = TRUE, y_label = "kt N₂O/yr",  scale = 1000, hist_scale = 1000, variable = "Emissions|N2O|Land|Peatland|+|Managed",
                                             df_type_co2eq = "N2O Peatland CO2eq", variable_co2eq = "Emissions|N2O_GWP100AR6|Land|Peatland|+|Managed", gwp_factor = GWP_AR6_N2O),
  "N₂O Soil Organic Matter Loss"      = list(df_type = "N2O Soil Organic Matter Loss", hist_type = "N2O Soil Organic Matter Loss", hist_source = "SEEG13", has_hist = TRUE, y_label = "kt N₂O/yr",  scale = 1000, hist_scale = 1000, variable = "Emissions|N2O|Land|Agriculture|Agricultural Soils|+|Soil Organic Matter Loss",
                                             df_type_co2eq = "N2O Soil Organic Matter Loss CO2eq", variable_co2eq = "Emissions|N2O_GWP100AR6|Land|Agriculture|Agricultural Soils|+|Soil Organic Matter Loss", gwp_factor = GWP_AR6_N2O)
)

# Crops: per-crop config (area + production); Yield computed as prod/area in t/ha
# rainfed/irrigated: cell.croparea_0.5_share.mz element codes for this crop,
# used by the Crop Maps tab and the Region = "Biomes" breakdown on the Crops tab
# area_variable/prod_variable: exact report.rds MIF variable names (mirrors
# 01_process_data.R's mif_var_map) — used by the Crops tab's (i) hover
# tooltip; Yield has no single source variable (it's Production ÷ Area), see
# crop_var_tooltip_text().
# has_hist: FALSE skips the "Historical" row/trace and the Relative
# Difference panel entirely (same has_hist convention as landuse_map etc.)
crops_cfg <- list(
  # moisture = 0.09 (IPCC Table 11.2 "Soyabean" row: DRY = 0.91).
  "Soybean"   = list(area_df = "Soybean Area",   prod_df = "Soybean Production",
                     hist_source = "IBGE", has_hist = TRUE, moisture = 0.09,
                     rainfed = "soybean.rainfed",     irrigated = "soybean.irrigated",
                     area_variable = "Resources|Land Cover|Cropland|Croparea|Crops|Oil crops|+|Soybean",
                     prod_variable = "Production|Crops|Oil crops|+|Soybean"),
  # moisture = 0.13 (IPCC Table 11.2 "Maize" row: DRY = 0.87).
  "Maize"     = list(area_df = "Maize Area",     prod_df = "Maize Production",
                     hist_source = "IBGE", has_hist = TRUE, moisture = 0.13,
                     rainfed = "maiz.rainfed",         irrigated = "maiz.irrigated",
                     area_variable = "Resources|Land Cover|Cropland|Croparea|Crops|Cereals|+|Maize",
                     prod_variable = "Production|Crops|Cereals|+|Maize"),
  "Sugarcane" = list(area_df = "Sugarcane Area", prod_df = "Sugarcane Production",
                     hist_source = "IBGE", has_hist = TRUE, moisture = 0.5,
                     rainfed = "sugr_cane.rainfed",    irrigated = "sugr_cane.irrigated",
                     area_variable = "Resources|Land Cover|Cropland|Croparea|Crops|Sugar crops|+|Sugar cane",
                     prod_variable = "Production|Crops|Sugar crops|+|Sugar cane"),
  # moisture = 0.11 (IPCC 2006 Guidelines Vol.4 Ch.11, Table 11.2: dry matter
  # fraction of harvested product = 0.89 for rice, i.e. moisture = 1 - 0.89)
  # converts Production from DM to fresh/product weight (t), same formula as
  # Soybean/Maize/Sugarcane above.
  "Rice"      = list(area_df = "Rice Area",      prod_df = "Rice Production",
                     hist_source = "IBGE", has_hist = TRUE, moisture = 0.11,
                     rainfed = "rice_pro.rainfed",     irrigated = "rice_pro.irrigated",
                     area_variable = "Resources|Land Cover|Cropland|Croparea|Crops|Cereals|+|Rice",
                     prod_variable = "Production|Crops|Cereals|+|Rice"),
  # moisture = 0.10 (IPCC Table 11.2, "Dry bean" row: DRY = 0.90).
  "Beans"     = list(area_df = "Beans Area",     prod_df = "Beans Production",
                     hist_source = "IBGE", has_hist = TRUE, moisture = 0.10,
                     rainfed = "puls_pro.rainfed",     irrigated = "puls_pro.irrigated",
                     area_variable = "Resources|Land Cover|Cropland|Croparea|Crops|Other crops|+|Pulses",
                     prod_variable = "Production|Crops|Other crops|+|Pulses"),
  # moisture = 0.78 (IPCC Table 11.2 has no dedicated Cassava row; its own
  # text (p.11.14) groups "root and tuber crops (e.g., potato, sweet potato,
  # cassava)" under the table's "Tubers" row, DRY = 0.22, footnoted "Modelled
  # after potatoes" — closest available IPCC category, not an exact match).
  "Cassava"   = list(area_df = "Cassava Area",   prod_df = "Cassava Production",
                     hist_source = "IBGE", has_hist = TRUE, moisture = 0.78,
                     rainfed = "cassav_sp.rainfed",    irrigated = "cassav_sp.irrigated",
                     area_variable = "Resources|Land Cover|Cropland|Croparea|Crops|Other crops|+|Tropical roots",
                     prod_variable = "Production|Crops|Other crops|+|Tropical roots")
)

# Crops tab's (i) hover tooltip text — Area/Production map straight to a
# single report.rds variable, Yield is computed (no single source variable).
crop_var_tooltip_text <- function(crop_name, indicator) {
  if (indicator == "Yield") return("Computed: Production ÷ Area (t/ha)")
  cfg <- crops_cfg[[crop_name]]
  var_tooltip_text(if (indicator == "Area") cfg$area_variable else cfg$prod_variable)
}

livestock_map <- list(
  # report.rds reports Ruminant meat production in dry matter (Mt DM/yr); FAOSTAT
  # historical is in fresh/product weight. scale = 1/(1-moisture) converts DM -> fresh
  # weight assuming 50% moisture, same formula as crops_cfg's per-crop `moisture` field.
  "Ruminant Meat" = list(df_type = "Ruminant Meat", hist_type = "Ruminant Meat", hist_source = "FAOSTAT", has_hist = TRUE, y_label = "Production (Mt)", scale = 1/(1-0.5), variable = "Production|Livestock products|+|Ruminant meat"),
  # Meat Demand = Ruminant + Pig + Poultry (01_process_data.R), kept in Mt DM
  # (no fresh-weight conversion, unlike Ruminant Meat production above) —
  # explicit project decision. No historical source yet.
  "Meat Demand" = list(df_type = "Meat Demand", hist_type = NA, hist_source = NA, has_hist = FALSE, y_label = "Demand (Mt DM)", scale = 1, variable = "Sum of Demand|Food|Livestock products|+|{Ruminant, Pig, Poultry} meat"),
  # Meat Demand / Population, already converted to kg DM/capita/yr in
  # 01_process_data.R — scale = 1 here, no further conversion needed.
  "Meat Demand per Capita" = list(df_type = "Meat Demand per Capita", hist_type = NA, hist_source = NA, has_hist = FALSE, y_label = "Demand (kg DM/capita)", scale = 1, variable = "Computed: Meat Demand ÷ Population")
)

# Others tab — miscellaneous indicators that don't fit an existing tab.
others_map <- list(
  # Cropland only, per explicit project decision (see 01_process_data.R's
  # mif_var_map comment) — shown as a % (scale = 100) since that's the
  # standard way NUE is reported in the literature; report.rds's own value
  # is a plain ratio (Mt Nr/Mt Nr).
  "NUE (Cropland)"  = list(df_type = "NUE (Cropland)",  hist_type = NA, hist_source = NA, has_hist = FALSE, y_label = "Efficiency (%)", scale = 100, variable = "Resources|Nitrogen|Cropland Budget|Nitrogen Use Efficiency complete"),
  "Population"      = list(df_type = "Population",      hist_type = NA, hist_source = NA, has_hist = FALSE, y_label = "Population (million people)", scale = 1, variable = "Population"),
  # Sum of all 7 land classes' protected area (01_process_data.R) — no
  # historical comparison source yet.
  "Protected Area"  = list(df_type = "Protected Area",  hist_type = NA, hist_source = NA, has_hist = FALSE, y_label = "Area (Mha)", scale = 1, variable = "Sum of Resources|Land Cover Conserved|{class}|+|Protected across 7 land classes")
)

# Trade tab — nested Type ("Exports"/"Imports") -> Product -> cfg, since each
# Type has its own distinct product list (unlike every other tmap in this
# app, which is flat). Every leaf cfg has the same shape as landuse_map/
# livestock_map's entries (df_type/hist_type/hist_source/has_hist/y_label/
# scale/variable), so the generic get_scen()/get_hist_cfg()/make_tbl()/
# make_rdiff()/calc_y_range_all() all work unchanged — only the MAPA
# projection layer (get_trade_projection() etc., below) is Trade-specific.
#
# report.rds's Trade|Exports|.../Trade|Imports|... variables are in Mt DM/yr
# (dry matter) — `scale = 1/(1-moisture)` converts to fresh/product weight to
# match Comex/FAOSTAT/MAPA (all in standard trade-statistics product weight),
# same formula as crops_cfg's per-crop `moisture` field and livestock_map's
# Ruminant Meat. Soybean/Maize reuse crops_cfg's own already-IPCC-sourced
# moisture values directly (not retyped) so the two can't drift apart.
#
# No dedicated "Wheat" report.rds variable exists — MAgPIE only reports the
# broader "Temperate cereals" (wheat + barley + rye etc.). Used as a proxy
# per explicit user request, after confirming the 2020 BRA_default value
# (6.74 Mt DM, ≈7.57 Mt fresh once DM-converted) tracks the real Wheat
# Import/Comex historical row (~6.46 Mt) closely — Brazil's temperate-cereal
# imports are overwhelmingly wheat in practice. Flagged in the `variable`
# tooltip text so a user hovering (i) sees it's a proxy, not an exact match.
# moisture = 0.11 for both Wheat and Rice — IPCC 2006 GL Vol.4 Ch.11 Table
# 11.2's "Wheat" row (DRY = 0.89, cross-checked via web search, not a primary-
# source PDF read like the other crops_cfg factors — flagged here since it's
# a slightly lower-confidence sourcing than those) is identical to Rice's own
# already-established value in this app (crops_cfg[["Rice"]]$moisture).
#
# Rice Import has no historical data yet (has_hist = FALSE, hist_type = NA) —
# per explicit user request, included anyway so the scenario-only line is
# there once historical data is added later (just set hist_type/hist_source/
# has_hist on this one entry, nothing else needs to change).
TRADE_HIST_SOURCE <- "Comex"   # Brazil's own official foreign-trade statistics —
                                # primary source, same "domestic source first"
                                # convention as IBGE elsewhere in this app.
TRADE_PROJ_SOURCE <- "MAPA"    # Brazil's Ministry of Agriculture's own forward
                                # projections (2025/2030/2035) — a separate
                                # "Projections (MAPA)" trace/row, never folded
                                # into "Historical" (see get_trade_projection()).
trade_map <- list(
  "Exports" = list(
    "Soybean" = list(df_type = "Soybean Export", hist_type = "Soybean (grain) Export",
                     hist_source = TRADE_HIST_SOURCE, has_hist = TRUE, y_label = "Export (Mt)",
                     scale = 1/(1 - crops_cfg[["Soybean"]]$moisture),
                     variable = "Trade|Exports|Crops|Oil crops|+|Soybean"),
    "Maize"   = list(df_type = "Maize Export", hist_type = "Corn Export",
                     hist_source = TRADE_HIST_SOURCE, has_hist = TRUE, y_label = "Export (Mt)",
                     scale = 1/(1 - crops_cfg[["Maize"]]$moisture),
                     variable = "Trade|Exports|Crops|Cereals|+|Maize"),
    "Beef"    = list(df_type = "Beef Export", hist_type = "Beef Export",
                     hist_source = TRADE_HIST_SOURCE, has_hist = TRUE, y_label = "Export (Mt)",
                     scale = 1/(1 - 0.5),
                     variable = "Trade|Exports|Livestock products|+|Ruminant meat"),
    # No historical row yet (added 2026-08-20, per explicit user request,
    # after the rest of this tab already shipped) — same has_hist = FALSE
    # treatment as Rice Import below.
    "Rice"    = list(df_type = "Rice Export", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Export (Mt)", scale = 1/(1 - crops_cfg[["Rice"]]$moisture),
                     variable = "Trade|Exports|Crops|Cereals|+|Rice")
  ),
  "Imports" = list(
    "Wheat" = list(df_type = "Wheat Import", hist_type = "Wheat Import",
                   hist_source = TRADE_HIST_SOURCE, has_hist = TRUE, y_label = "Import (Mt)",
                   scale = 1/(1 - 0.11),
                   variable = "Trade|Imports|Crops|Cereals|+|Temperate cereals (proxy for Wheat — no dedicated MAgPIE variable, see trade_map's own comment)"),
    "Rice"  = list(df_type = "Rice Import", hist_type = NA, hist_source = NA, has_hist = FALSE,
                   y_label = "Import (Mt)", scale = 1/(1 - 0.11),
                   variable = "Trade|Imports|Crops|Cereals|+|Rice")
  ),
  # Net Trade and Self-Sufficiency (added 2026-08-20, a turn after Exports/
  # Imports shipped, per a request relayed to the user — "me pediram para
  # adicionar... a net trade e self-sufficiency"): unlike Exports/Imports,
  # report.rds has both for all 5 products (Soybean/Maize/Beef/Wheat-proxy/
  # Rice), confirmed via a direct report.rds check before implementing —
  # so both Types list all 5, not a subset. Neither has historical data yet
  # (has_hist = FALSE throughout) — Net-Trade can't be derived from what's
  # already in histdatabrazil.csv either, since none of the 5 products have
  # BOTH an Export and an Import Comex row to difference (Soybean/Maize/Beef
  # only have Export, Wheat only has Import, Rice has neither).
  "Net Trade" = list(
    "Soybean" = list(df_type = "Soybean Net-Trade", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Net Trade (Mt)", scale = 1/(1 - crops_cfg[["Soybean"]]$moisture),
                     variable = "Trade|Net-Trade|Crops|Oil crops|+|Soybean"),
    "Maize"   = list(df_type = "Maize Net-Trade", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Net Trade (Mt)", scale = 1/(1 - crops_cfg[["Maize"]]$moisture),
                     variable = "Trade|Net-Trade|Crops|Cereals|+|Maize"),
    "Beef"    = list(df_type = "Beef Net-Trade", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Net Trade (Mt)", scale = 1/(1 - 0.5),
                     variable = "Trade|Net-Trade|Livestock products|+|Ruminant meat"),
    "Wheat"   = list(df_type = "Wheat Net-Trade", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Net Trade (Mt)", scale = 1/(1 - 0.11),
                     variable = "Trade|Net-Trade|Crops|Cereals|+|Temperate cereals (proxy for Wheat — no dedicated MAgPIE variable, see trade_map's own comment)"),
    "Rice"    = list(df_type = "Rice Net-Trade", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Net Trade (Mt)", scale = 1/(1 - 0.11),
                     variable = "Trade|Net-Trade|Crops|Cereals|+|Rice")
  ),
  # Self-Sufficiency = Production / Consumption, a dimensionless ratio
  # (report.rds's own unit is literally "1") — scale = 1 (no DM/fresh-weight
  # conversion applies to a ratio), y_label "Ratio" not "(Mt)", and ref_line
  # = 1 draws a dashed grey horizontal line at the self-sufficiency threshold
  # (per explicit user request) via base_layout()'s new ref_line_y parameter.
  "Self-Sufficiency" = list(
    "Soybean" = list(df_type = "Soybean Self-Sufficiency", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Ratio", scale = 1, ref_line = 1,
                     variable = "Trade|Self-sufficiency|Crops|Oil crops|Soybean"),
    "Maize"   = list(df_type = "Maize Self-Sufficiency", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Ratio", scale = 1, ref_line = 1,
                     variable = "Trade|Self-sufficiency|Crops|Cereals|Maize"),
    "Beef"    = list(df_type = "Beef Self-Sufficiency", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Ratio", scale = 1, ref_line = 1,
                     variable = "Trade|Self-sufficiency|Livestock products|Ruminant meat"),
    "Wheat"   = list(df_type = "Wheat Self-Sufficiency", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Ratio", scale = 1, ref_line = 1,
                     variable = "Trade|Self-sufficiency|Crops|Cereals|Temperate cereals (proxy for Wheat — no dedicated MAgPIE variable, see trade_map's own comment)"),
    "Rice"    = list(df_type = "Rice Self-Sufficiency", hist_type = NA, hist_source = NA, has_hist = FALSE,
                     y_label = "Ratio", scale = 1, ref_line = 1,
                     variable = "Trade|Self-sufficiency|Crops|Cereals|Rice")
  )
)

# Keep only classes whose df_type is present in df_magpie
filter_map <- function(m) m[sapply(m, function(cfg) cfg$df_type %in% available_types)]
landuse_map   <- filter_map(landuse_map)
emiss_map     <- filter_map(emiss_map)
livestock_map <- filter_map(livestock_map)
others_map    <- filter_map(others_map)
trade_map     <- lapply(trade_map, filter_map)
crops_cfg     <- crops_cfg[sapply(crops_cfg, function(cfg)
  cfg$area_df %in% available_types && cfg$prod_df %in% available_types)]

# (i) hover tooltip text (tab_sidebar_ui show_var_info) — a config's `variable`
# field is normally a single bare report.rds variable name and gets a
# "Variable: " prefix; a few (Meat Demand, Meat Demand per Capita, Protected
# Area) are already self-describing composite/computed descriptions ("Sum
# of ...", "Computed: ...") and are shown as-is, unprefixed.
var_tooltip_text <- function(x) {
  if (grepl("^(Sum of|Computed:)", x)) x else paste0("Variable: ", x)
}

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
    add_trace(p, data = hist_data, x = ~year, y = ~value, type = "scatter", mode = "lines",
             name = name, line = list(color = COL_HIST, width = 2, dash = "dash"),
             hovertemplate = hover)
  }
}

# ── Shared layout helper ──────────────────────────────────────────────────────
base_layout <- function(p, title_text, x_max, y_range,
                        y_label = "Area (Mha)", barmode = NULL, x_min = 1995L,
                        zero_line = FALSE, ref_line_y = NULL,
                        legend_below = TRUE, show_legend = TRUE) {
  is_bar  <- !is.null(barmode)
  x_range <- if (is_bar) c(x_min - 4, x_max + 4) else c(x_min - 1, x_max + 1)

  legend <- if (!show_legend) NULL
    else if (legend_below)
      list(orientation = "h", x = 0.5, y = -0.16, xanchor = "center", yanchor = "top")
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
  # Generic version of zero_line above, at an arbitrary y value — used by the
  # Trade tab's Self-Sufficiency products to mark the y=1 "self-sufficient"
  # threshold (a dimensionless ratio, not an area/mass series like every
  # other zero_line user, so 0 isn't the meaningful reference point there).
  if (!is.null(ref_line_y))
    shapes <- c(list(list(type = "line", xref = "paper", yref = "y",
                          x0 = 0, x1 = 1, y0 = ref_line_y, y1 = ref_line_y,
                          line = list(color = "grey", dash = "dash", width = 1))),
                shapes)
  if (x_max > 2020 && !is_bar)
    shapes <- c(list(list(type = "line", x0 = 2020, x1 = 2020,
                          yref = "paper", y0 = 0, y1 = 1,
                          line = list(color = "grey", dash = "dash", width = 1.5))),
                shapes)

  p %>% plotly::layout(
    title  = list(text = paste0("<b>", title_text, "</b>"),
                  font = CHART_TITLE),
    font   = CHART_FONT,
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

  mz_path <- file.path(SOURCE_OUTPUT_DIR, folder, "cell.land_0.5.mz")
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

  land_path  <- file.path(SOURCE_OUTPUT_DIR, folder, "cell.land_0.5.mz")
  share_path <- file.path(SOURCE_OUTPUT_DIR, folder, "cell.croparea_0.5_share.mz")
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

  base_layout(p, display_name, x_max = x_max, y_range = y_range, y_label = cfg$y_label,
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

# ── Trade: MAPA projections (2025/2030/2035, plus an optional extrapolated ──
# 2050 point) — the one piece of Trade-tab logic with no analogue elsewhere
# in this app, since get_scen()/get_hist_cfg()/make_tbl()/make_rdiff() above
# are all reused as-is for Trade's scenario/historical data (see trade_map's
# own comment for why that works).
get_trade_projection <- function(cfg, x_max) {
  if (is.null(cfg$hist_type) || is.na(cfg$hist_type))
    return(tibble(year = integer(), value = numeric(), extrapolated = logical()))
  real <- df_hist %>%
    filter(type == cfg$hist_type, source == TRADE_PROJ_SOURCE, year <= x_max) %>%
    mutate(value = as.numeric(value)) %>%
    arrange(year) %>%
    mutate(extrapolated = FALSE) %>%
    select(year, value, extrapolated)

  # Extend MAPA's own trend out to 2050 via linear regression on its real
  # points (2025/2030/2035) — an OLS fit through all of them captures the
  # growth rate across every interval, not just the last one. Flagged
  # `extrapolated = TRUE` so the hover text can distinguish it from MAPA's
  # own published figures.
  if (x_max >= 2050 && nrow(real) >= 2 && !(2050 %in% real$year)) {
    fit      <- lm(value ~ year, data = real)
    val_2050 <- unname(predict(fit, newdata = data.frame(year = 2050)))
    real <- bind_rows(real, tibble(year = 2050, value = val_2050, extrapolated = TRUE))
  }
  real
}

# Discrete future anchor points, always rendered as markers regardless of
# chart_type (isolated reference points, not a continuous series meant to
# look like a line/bar/area). Salmon, translucent diamonds.
add_projection_trace <- function(p, proj_data, unit_label = "Mt") {
  if (nrow(proj_data) == 0) return(p)
  trace_name     <- "Projections (MAPA)"
  proj_data$note <- ifelse(proj_data$extrapolated, " (extrapolated from 2025-35 trend)", "")
  hover <- paste0("%{x}: <b>%{y:.2f} ", unit_label, "</b>%{customdata}<extra>", trace_name, "</extra>")
  add_trace(p, data = proj_data, x = ~year, y = ~value, customdata = ~note,
            type = "scatter", mode = "markers", name = trace_name,
            marker = list(color = hex_to_rgba("#FA8072", 0.55), size = 10, symbol = "diamond",
                          line = list(color = "#C0392B", width = 1)),
            hovertemplate = hover)
}

calc_trade_y_range <- function(cfg, folders, x_max, zero_base = TRUE) {
  scen_vals <- bind_rows(lapply(folders, get_scen, cfg = cfg, x_max = x_max))$value
  hist_vals <- get_hist_cfg(cfg, x_max)$value
  proj_vals <- get_trade_projection(cfg, x_max)$value
  all_vals  <- c(scen_vals, hist_vals, proj_vals)
  if (length(all_vals) == 0 || all(is.na(all_vals))) return(c(0, 1))
  pad   <- diff(range(all_vals, na.rm = TRUE)) * 0.05
  y_min <- if (zero_base && min(all_vals, na.rm = TRUE) >= 0) 0 else min(all_vals, na.rm = TRUE) - pad
  c(y_min, max(all_vals, na.rm = TRUE) + pad)
}

make_trade_plot <- function(display_name, cfg, folders, x_max, y_range, chart_type) {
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
  p <- add_projection_trace(p, get_trade_projection(cfg, x_max), "Mt")

  base_layout(p, display_name, x_max = x_max, y_range = y_range, y_label = cfg$y_label,
              barmode = if (chart_type == "Bar chart") "group" else NULL,
              x_min   = get_year_min(cfg), ref_line_y = cfg$ref_line)
}

# make_tbl() plus an optional "Projections (MAPA)" row when MAPA data exists
# for this product — everything else identical to make_tbl().
make_trade_tbl <- function(cfg, folders, x_max) {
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
  proj_data <- get_trade_projection(cfg, x_max)
  if (nrow(proj_data) > 0) {
    rows[["Projections (MAPA)"]] <- sapply(years, function(y) {
      v <- proj_data$value[proj_data$year == y]; if (length(v) == 0) NA_real_ else v[1]
    })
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

  base_layout(p, paste0(crop_name, " ", indicator), x_max = x_max, y_range = y_range, y_label = y_label,
              barmode = if (chart_type == "Bar chart") "group" else NULL)
}

make_crops_tbl <- function(crop_name, indicator, folders, x_max) {
  cfg   <- crops_cfg[[crop_name]]
  years <- seq(1995, x_max, 5)
  rows  <- list()
  for (s in folders) {
    dat <- get_crop_scen(crop_name, indicator, s, x_max)
    rows[[s]] <- sapply(years, function(y) {
      v <- dat$value[dat$year == y]; if (length(v) == 0) NA_real_ else v[1]
    })
  }
  if (!cfg$has_hist) {
    df <- as.data.frame(do.call(rbind, rows))
    colnames(df) <- as.character(years)
    return(cbind(` ` = rownames(df), df, stringsAsFactors = FALSE))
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
                          show_region = FALSE, show_var_info = FALSE, show_gas = FALSE) {
  tagList(
    scenario_switches_ui(id),
    if (show_var_info)
      tags$div(class = "var-info-label-row",
        tags$label(class_label, class = "control-label"),
        tooltip(
          tags$i(class = "fas fa-circle-info var-info-icon"),
          var_tooltip_text(tmap[[default]]$variable),
          id = paste0(id, "_var_tooltip"), placement = "right"
        )
      ),
    selectInput(paste0(id, "_class"), if (show_var_info) NULL else class_label,
                choices = names(tmap), selected = default),
    if (show_gas)
      radioButtons(paste0(id, "_gas"), "Gas",
                  choices = gas_choices_for(tmap[[default]]),
                  selected = gas_choices_for(tmap[[default]])[1]),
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
    chart_type_ui(id)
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
  # Only the Emissions tab has a "_gas" input (tab_sidebar_ui show_gas); NULL
  # for every other tab, which apply_gas_view() already treats as "leave cfg
  # untouched" since those tmaps' entries never carry df_type_co2eq anyway.
  gas_r     <- reactive(input[[paste0(id_, "_gas")]])
  cfg_r     <- reactive(apply_gas_view(tmap_[[class_r()]], gas_r()))
  y_range_r <- reactive(calc_y_range_all(cfg_r(), folders_r(), x_max_r(),
                                         isTRUE(input[[paste0(id_, "_zero")]])))
  # "Country" unless a Region control exists for this tab (see tab_sidebar_ui show_region)
  region_r  <- reactive(if (isTRUE(input[[paste0(id_, "_region")]])) "Biomes" else "Country")

  # Update the (i) hover tooltip's report.rds variable name when the class OR
  # gas view changes — every tmap used with show_var_info = TRUE (Land Use,
  # Emissions, Livestock, Others) carries a `variable` field; tabs without one
  # (none currently use tab_sidebar_ui without it, but the guard is cheap)
  # no-op. cfg_r() already reflects the swapped `variable_co2eq` when relevant.
  observeEvent(list(class_r(), gas_r()), {
    if (!is.null(cfg_r()$variable))
      update_tooltip(paste0(id_, "_var_tooltip"),
                     var_tooltip_text(cfg_r()$variable), session = session)
  }, ignoreInit = TRUE)

  # Gas radio's available choices depend on which Emission Class is selected
  # (CO2/CH4/N2O) — reset to the CO2-equivalent default every time the class
  # changes, mirroring the region-switch auto-reset pattern above. No-op for
  # tabs without a "_gas" input (gas_choices_for() only branches on
  # cfg$df_type_co2eq, which only emiss_map entries carry).
  observeEvent(class_r(), {
    if (paste0(id_, "_gas") %in% names(input))
      updateRadioButtons(session, paste0(id_, "_gas"),
                         choices = gas_choices_for(tmap_[[class_r()]]),
                         selected = gas_choices_for(tmap_[[class_r()]])[1])
  }, ignoreInit = TRUE)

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
    else        tagList(chart_out, right_col)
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

# ── Land Use Change tab (Sankey diagram) ─────────────────────────────────────
# Uses the `Resources|Land Transitions|From X|...|To Y` variables in
# report.rds (Mha/yr, pre-parsed by 01_process_data.R into df_magpie's
# `type = "LUC|{from}|{to}"` rows) to show gross land-cover conversions
# between 2020 and 2050 as a Sankey diagram (2020 classes on the left, 2050
# classes on the right) — the "trase-style" flow visual the user asked for.
# First version: fixed 2020->2050 window, one Sankey per selected scenario,
# laid out side by side (see make_luc_server below).
#
# Order here is the node display order (top-to-bottom on the diagram), per
# user request — not grouped by forest/agriculture/other anymore. Must
# contain the same SET of classes as 01_process_data.R's own LUC_CLASSES
# copy (that one drives which report.rds variables get kept at all) — the
# order itself doesn't need to match there, only here does it affect display.
LUC_CLASSES <- c("Primary Forest", "Cropland", "Pastures and Rangelands",
                 "Secondary Forest", "Other Land", "Urban Area", "Planted Forest")

# Chord-only order — same set of 7 classes as LUC_CLASSES, but with Planted
# Forest moved next to Primary Forest instead of next to Urban Area. Unlike
# the Sankey (2 fixed columns), the Chord's circular layout has every class
# sitting directly next to two neighbours regardless of order, and Urban
# Area/Planted Forest are both tiny slices (small arcs) — placed adjacent,
# their labels crowded each other even after de-rotating/wrapping them (see
# make_luc_chord). Moving Planted Forest here doesn't touch the Sankey's own
# order at all, since make_luc_sankey still defaults to LUC_CLASSES.
LUC_CHORD_CLASSES <- c("Primary Forest", "Planted Forest", "Cropland",
                       "Pastures and Rangelands", "Secondary Forest",
                       "Other Land", "Urban Area")

# Stacked Bar-only order — same 7 classes again, Planted Forest moved right
# after Pastures and Rangelands per user request (about the shared legend
# specifically, but kept in sync with the bars' own stacking order too —
# showing them in a different order from the legend they're read against
# would be confusing). Doesn't affect Sankey (LUC_CLASSES) or Chord
# (LUC_CHORD_CLASSES) — each diagram keeps its own order.
LUC_BAR_CLASSES <- c("Primary Forest", "Cropland", "Pastures and Rangelands",
                     "Planted Forest", "Secondary Forest", "Other Land", "Urban Area")

# One representative colour per class (unlike land_class_cfg's map colour
# *palettes*, a Sankey needs a single hex per class since all 7 appear on the
# same diagram at once). Cropland/Pastures tuned per user request (egg-yolk
# yellow / blue-leaning purple); the rest keep the original hue families
# mirroring land_class_cfg/mapbiomas_class_cfg (forest = greens, urban =
# grey), with the 3 forest types distinguished by shade (darkest = Primary).
LUC_CLASS_COLORS <- c(
  "Primary Forest"          = "#1B5E20",
  "Secondary Forest"        = "#43A047",
  "Planted Forest"          = "#A5D6A7",
  "Cropland"                = "#F4B400",
  "Pastures and Rangelands" = "#5E35B1",
  "Other Land"              = "#8D6E63",
  "Urban Area"              = "#757575"
)

# Diagram-type picker (Chord / Sankey / Stacked Bar) — reuses
# chart_type_ui()'s icon dropdown widget (see that function's comment) with
# a different input suffix ("_diagram" instead of "_chart") so it doesn't
# collide with the Line/Bar/Area chart-type picker used elsewhere in the
# app; this tab has no such picker of its own otherwise. Stacked Bar is a
# fundamentally different scope from the other two (full 2000-2050
# trajectory, not a single user-picked start/end window) — see
# make_luc_stackedbar and the Period slider's conditionalPanel below.
LUC_DIAGRAM_CHOICES <- c("Chord", "Sankey", "Stacked Bar")
LUC_DIAGRAM_ICONS   <- c("Sankey" = "water", "Chord" = "circle-nodes", "Stacked Bar" = "chart-column")
LUC_DIAGRAM_LABELS  <- c("Sankey" = "Sankey", "Chord" = "Chord", "Stacked Bar" = "Stacked Bar")

# Land Use Change's own stock lookup: which df_magpie `type` holds each
# class's Resources|Land Cover stock (Mha at a single year, not a flow).
# Only "Urban Area" differs from its own LUC_CLASSES name (df_magpie/
# landuse_map call it "Urban"); "Planted Forest" needed a new entry added to
# 01_process_data.R's mif_var_map since the existing tabs never track it as
# its own class (they only show combined "Forest").
LUC_STOCK_TYPE <- c(
  "Primary Forest" = "Primary Forest", "Secondary Forest" = "Secondary Forest",
  "Planted Forest" = "Planted Forest", "Cropland" = "Cropland",
  "Pastures and Rangelands" = "Pastures and Rangelands", "Other Land" = "Other Land",
  "Urban Area" = "Urban"
)

# Sums the from->to flows over the periods between start_year and end_year
# (exclusive of start_year, inclusive of end_year — see the comment on
# LUC_CLASSES in 01_process_data.R for why: each period's value covers the
# 5 years *ending* at that period) and converts Mha/yr -> Mha moved in that
# window. Tiny values (~1e-18, floating-point noise already present in
# report.rds) are dropped rather than shown as invisible zero-width links.
#
# Also adds one "stayed as X" row per class (from == to) so node widths
# reflect each class's full start_year stock, not just the area that
# actually converted — persistence = stock(X, start_year) - total outflow
# from X over the window, floored at 0. This is a simple mass-balance
# estimate, not an exact cell-level "still the same parcel" count (a cell
# could leave X and later re-enter X within the window and would be counted
# as outflow + inflow rather than persistence) — fine for this aggregated,
# report.rds-level view.
get_luc_flows <- function(scen, classes = LUC_CLASSES, start_year = 2020, end_year = 2050,
                          include_persistence = TRUE) {
  if (end_year <= start_year)
    return(data.frame(from = character(0), to = character(0), value = numeric(0)))

  periods <- seq(start_year + 5, end_year, by = 5)
  pairs <- expand.grid(from = classes, to = classes, stringsAsFactors = FALSE)
  pairs <- pairs[pairs$from != pairs$to, ]
  pairs$type <- paste0("LUC|", pairs$from, "|", pairs$to)

  sub <- df_magpie[df_magpie$folder == scen & df_magpie$type %in% pairs$type &
                     df_magpie$year %in% periods, ]

  if (nrow(sub) == 0) {
    pairs$value <- 0
  } else {
    agg <- aggregate(value ~ type, data = sub, sum)
    agg$value <- agg$value * 5   # Mha/yr, 5 years per period -> Mha moved in that period
    pairs$value <- agg$value[match(pairs$type, agg$type)]
    pairs$value[is.na(pairs$value)] <- 0
  }
  pairs$value[pairs$value < 1e-4] <- 0

  if (include_persistence) {
    stock <- df_magpie[df_magpie$folder == scen & df_magpie$year == start_year &
                         df_magpie$type %in% unname(LUC_STOCK_TYPE[classes]), ]
    stock_val  <- setNames(stock$value[match(LUC_STOCK_TYPE[classes], stock$type)], classes)
    outflow    <- setNames(sapply(classes, function(cl) sum(pairs$value[pairs$from == cl])), classes)
    persistence <- pmax(stock_val - outflow, 0, na.rm = FALSE)
    persistence[is.na(persistence)] <- 0
    pairs <- rbind(pairs, data.frame(from = classes, to = classes,
                                     type = paste0("LUC|", classes, "|", classes),
                                     value = unname(persistence), stringsAsFactors = FALSE))
  }

  pairs[pairs$value > 1e-4, c("from", "to", "value")]
}

# Plain-text title shared by both diagram types — plotly (Sankey) wraps it
# in <b> itself via its own font/HTML support; chorddiag has no title
# concept at all, so make_luc_server draws this as a plain styled <div>
# above the widget instead (see the renderUI grid). No "Land Use Change"
# prefix — the nav tab itself already says that.
luc_title_text <- function(scen, start_year = 2020, end_year = 2050)
  paste0(start_year, " → ", end_year, " | ", scen)

make_luc_sankey <- function(scen, classes = LUC_CLASSES, start_year = 2020, end_year = 2050) {
  flows <- get_luc_flows(scen, classes, start_year, end_year)
  # <b> + font colour/size matches the Land Use tab's own chart title (see
  # make_plot's `layout(title = ...)`) so this tab's titles look consistent
  # with the rest of the app.
  title_txt <- paste0("<b>", luc_title_text(scen, start_year, end_year), "</b>")
  title_font <- CHART_TITLE

  if (nrow(flows) == 0) {
    msg <- if (end_year <= start_year) "End year must be after start year"
           else "No land-use transitions in this window"
    return(plot_ly() %>%
      layout(title = list(text = title_txt, font = title_font),
             xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
             annotations = list(text = msg, showarrow = FALSE, font = list(family = FONT_TEXT, size = 13))))
  }

  n <- length(classes)
  # arrangement = "fixed" + explicit node x/y pins every node to LUC_CLASSES'
  # own order — without it, plotly's default layout ("snap") re-sorts nodes
  # top-to-bottom per scenario to minimize link crossings, so the same class
  # can land in a different row from one scenario's diagram to the next
  # (caught visually: BRA_default matched the requested order, BRA_capEmissions
  # didn't, purely because its flow magnitudes gave the auto-layout a
  # different crossing-minimizing solution).
  #
  # y must be value-weighted, NOT evenly spaced by count: plotly still sizes
  # each node's rectangle proportionally to its own total value regardless of
  # "fixed" arrangement, so evenly-spaced centers made a large node (e.g.
  # Primary Forest, ~200 Mha) tall enough to visually overlap a small
  # neighbour (e.g. Cropland, ~60 Mha) sitting at the next evenly-spaced slot
  # (caught visually: their rectangles/labels overlapped). node_y_positions()
  # instead stacks nodes like a bar chart — height ∝ value, small pad between
  # — so two nodes only ever touch, never overlap, however skewed the values.
  node_y_positions <- function(values, pad_frac = 0.02) {
    values <- pmax(values, 1e-6)
    n_v <- length(values)
    usable <- max(1 - pad_frac * (n_v - 1), 0.5)
    heights <- values / sum(values) * usable
    starts <- cumsum(c(0, heights[-n_v])) + pad_frac * (seq_len(n_v) - 1)
    starts + heights / 2
  }
  left_totals  <- sapply(classes, function(cl) sum(flows$value[flows$from == cl]))
  right_totals <- sapply(classes, function(cl) sum(flows$value[flows$to   == cl]))

  plot_ly(
    type = "sankey", orientation = "h", arrangement = "fixed",
    node = list(
      label = c(classes, classes),
      color = unname(LUC_CLASS_COLORS[c(classes, classes)]),
      x = c(rep(0.001, n), rep(0.999, n)),
      y = c(node_y_positions(left_totals), node_y_positions(right_totals)),
      pad = 12, thickness = 16,
      line = list(color = "white", width = 0.5)
    ),
    link = list(
      source = match(flows$from, classes) - 1,
      target = match(flows$to,   classes) - 1 + n,
      value  = flows$value,
      color  = hex_to_rgba(unname(LUC_CLASS_COLORS[flows$from]), 0.45),
      hovertemplate = "%{source.label} → %{target.label}: %{value:.2f} Mha<extra></extra>"
    )
  ) %>%
    layout(title = list(text = title_txt, font = title_font, y = 0.95, yanchor = "top"),
           font = list(family = FONT_TEXT, size = 11),
           margin = list(t = 45, b = 10, l = 10, r = 10))
}

# Square from/to matrix for chorddiag — same flows get_luc_flows already
# returns for the Sankey (including the "stayed as X" diagonal), just
# reshaped: chorddiag reads a plain numeric matrix, row i -> column j.
luc_flow_matrix <- function(scen, classes = LUC_CLASSES, start_year = 2020, end_year = 2050) {
  flows <- get_luc_flows(scen, classes, start_year, end_year)
  n <- length(classes)
  m <- matrix(0, n, n, dimnames = list(classes, classes))
  if (nrow(flows) > 0)
    m[cbind(match(flows$from, classes), match(flows$to, classes))] <- flows$value
  m
}

# type = "directional" is chorddiag's own support for an asymmetric matrix
# (row -> column flows, tapered/coloured by source) — exactly what a
# from/to land conversion matrix is, no extra work needed on our side.
# Unlike make_luc_sankey, this has no title/annotation of its own — chorddiag
# has no such concept — and degrades gracefully on an all-zero matrix
# (verified empirically: renders an empty diagram, doesn't error), so no
# separate "no data" branch is needed here the way the Sankey has one.
#
# The line-wrap for long names (e.g. "Secondary Forest") AND keeping every
# label horizontal (rather than tangent-to-the-arc, chorddiag's default —
# see that comment for why: tangential labels near the top/bottom of the
# circle point almost straight up/down and collide when two small groups,
# e.g. Urban Area next to Planted Forest, sit close together) are both
# handled globally in tags$head()'s chordLabelObserver, a MutationObserver
# (see that comment for why a JS-side observer was needed instead of
# htmlwidgets::onRender()). margin is a bit larger than chorddiag's own
# default to leave room for the de-rotated horizontal labels, which can
# stick out further than tangential ones at some angles. classes defaults to
# LUC_CHORD_CLASSES (its own circular order), not LUC_CLASSES — see that
# constant's comment for why the two diagrams don't share one order.
make_luc_chord <- function(scen, classes = LUC_CHORD_CLASSES, start_year = 2020, end_year = 2050) {
  m <- luc_flow_matrix(scen, classes, start_year, end_year)
  chorddiag(m, type = "directional",
           groupNames = classes, groupColors = unname(LUC_CLASS_COLORS[classes]),
           groupnamePadding = 50, groupnameFontsize = 11,
           tooltipUnit = " Mha", precision = 1, margin = 100)
}

# Fixed periods (2000-2050): unlike the Sankey/Chord's user-adjustable
# start/end window, this always shows the full trajectory — no "window" to
# pick. 1995 itself is always exactly 0 for every class in the underlying
# `LUC_NET|{class}` series (report.rds's own cumulative-since-1995
# baseline), hence the first *bar* is 2000 — but 1995 is still fetched (see
# get_luc_net_change) as the reference point that bar's own diff is against.
LUC_NET_CHANGE_PERIODS <- seq(2000, 2050, by = 5)

# `LUC_NET|{class}` (01_process_data.R) is cumulative change *since 1995*,
# not a period-over-period delta — get_luc_net_change() converts it to the
# latter (each period's value = change vs. the PREVIOUS period, not vs.
# 1995) via a simple diff() of the cumulative series, per user request: the
# cumulative framing made every later bar dominated by decades of
# accumulated change instead of showing what happened *in that interval*.
# `period_label` ("{prev} → {year}") is what the x-axis and hover actually
# show — plain year numbers alone would misleadingly look like snapshots
# rather than 5-year deltas.
get_luc_net_change <- function(scen, classes = LUC_CLASSES, periods = LUC_NET_CHANGE_PERIODS) {
  types <- paste0("LUC_NET|", classes)
  sub <- df_magpie[df_magpie$folder == scen & df_magpie$type %in% types &
                     df_magpie$year %in% c(1995, periods), ]
  sub$class <- classes[match(sub$type, types)]

  do.call(rbind, lapply(classes, function(cl) {
    d <- sub[sub$class == cl, ]
    d <- d[order(d$year), ]
    data.frame(class = cl, year = d$year[-1],
              period_label = paste0(d$year[-length(d$year)], " → ", d$year[-1]),
              value_mha = diff(d$value), stringsAsFactors = FALSE)
  }))
}

# Shared y-axis range across every currently-shown scenario's Stacked Bar,
# always on (not an optional toggle, per user request — unlike the Land Use
# tab's "Same scale (0-MAX)" biome switch, which the user explicitly wants
# this to behave like otherwise): for each scenario/period, sum just the
# POSITIVE-valued classes (the top of that bar's stack) and just the
# NEGATIVE ones (the bottom); the overall max positive sum and min negative
# sum across all folders/periods become one fixed [min, max] range applied
# to every scenario's chart, so bar heights are directly comparable across
# scenarios — the same "biggest one sets the scale for everyone" idea as
# calc_biome_y_range_shared(), extended to a diverging (positive AND
# negative) range instead of a plain [0, max].
calc_luc_bar_y_range_shared <- function(folders, classes = LUC_BAR_CLASSES, periods = LUC_NET_CHANGE_PERIODS) {
  stacks <- unlist(lapply(folders, function(s) {
    df <- get_luc_net_change(s, classes, periods)
    sapply(periods, function(yr) sum(df$value_mha[df$year == yr & df$value_mha > 0]))
  }))
  neg_stacks <- unlist(lapply(folders, function(s) {
    df <- get_luc_net_change(s, classes, periods)
    sapply(periods, function(yr) sum(df$value_mha[df$year == yr & df$value_mha < 0]))
  }))
  pos_max <- if (length(stacks) == 0) 1 else max(stacks, 0)
  neg_min <- if (length(neg_stacks) == 0) 0 else min(neg_stacks, 0)
  pad <- max(pos_max - neg_min, 1) * 0.05
  c(neg_min - pad, pos_max + pad)
}

# Diverging stacked bar: one bar per 5-year period, one coloured segment per
# class — barmode = "relative" stacks positive segments above zero and
# negative ones below it (unlike plain "stack", which doesn't separate by
# sign). Zero line drawn as a bold black dotted `shapes` line (not plotly's
# default faint zeroline) per user request to make gains vs losses
# unambiguous at a glance. The black rect matches the Land Use tab's own
# chart styling (base_layout()) exactly, per user request — built by hand
# here rather than calling base_layout() itself, since that helper assumes
# a continuous 1995-x_max year axis and a precomputed y_range, neither of
# which fits fixed 2000-2050 period-over-period bars.
#
# showlegend = FALSE — the per-class legend is shown ONCE, shared above the
# whole grid of scenarios' bar charts (make_luc_class_legend_html(), called
# from make_luc_server's renderUI), the same "one shared legend instead of
# repeating it on every panel" idea make_scenario_legend_html() already uses
# for the Land Use tab's Region = Biomes mini-charts.
make_luc_stackedbar <- function(scen, classes = LUC_BAR_CLASSES, periods = LUC_NET_CHANGE_PERIODS,
                                y_range = NULL) {
  df <- get_luc_net_change(scen, classes, periods)

  p <- plot_ly()
  for (cl in classes) {
    d <- df[df$class == cl, ]
    p <- add_trace(p, data = d, x = ~year, y = ~value_mha, type = "bar", name = cl,
                   marker = list(color = LUC_CLASS_COLORS[[cl]], line = list(color = "black", width = 1)),
                   hovertemplate = paste0(cl, ": %{y:.2f} Mha<extra></extra>"))
  }
  p %>% layout(
    barmode = "relative", showlegend = FALSE,
    title  = list(text = paste0("<b>", scen, "</b>"), font = CHART_TITLE),
    font   = CHART_FONT,
    xaxis  = list(title = "", tickvals = periods,
                  ticks = "outside", ticklen = 6, tickcolor = "white", gridcolor = "#CCCCCC"),
    yaxis  = list(title = "Change vs. previous period (Mha)", tickformat = ".1f", range = y_range,
                  ticks = "outside", ticklen = 6, tickcolor = "white", gridcolor = "#CCCCCC"),
    shapes = list(
      list(type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1, y0 = 0, y1 = 0,
           line = list(color = "black", dash = "dot", width = 2)),
      list(type = "rect", xref = "paper", yref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 1,
           line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)")
    ),
    margin = list(l = 70, r = 20, t = 50, b = 50),
    plot_bgcolor = "white", paper_bgcolor = "white"
  )
}

# Shared class-colour legend for the Stacked Bar diagram, shown once above
# the whole grid — mirrors make_scenario_legend_html()'s exact markup
# (that one keys off scenario_colors, this one off LUC_CLASS_COLORS), same
# rationale: N identical per-chart legends repeated across every scenario's
# panel is redundant when they'd all show the same 7 classes/colours.
make_luc_class_legend_html <- function(classes = LUC_BAR_CLASSES) {
  items <- lapply(classes, function(cl) {
    col <- LUC_CLASS_COLORS[[cl]]
    tags$span(
      style = "display:inline-flex; align-items:center; gap:5px; margin:0 14px;",
      tags$span(style = sprintf(
        "display:inline-block; width:12px; height:12px; background:%s; border:1px solid black; border-radius:2px;",
        col)),
      tags$span(cl, style = "font-size:12px;")
    )
  })
  div(style = paste("display:flex; justify-content:center; flex-wrap:wrap;",
                    "padding:6px; border:1px solid black; border-radius:4px;",
                    "background:white; margin-bottom:8px;"),
      items)
}

luc_sidebar_ui <- function() {
  tagList(
    scenario_switches_ui("luc"),
    # Hidden for Stacked Bar — that chart always shows the full 2000-2050
    # trajectory (see make_luc_stackedbar), so a start/end window has no
    # meaning there; showing a slider that silently does nothing would be
    # confusing (same reasoning as the map tabs hiding Layers switches in
    # static mode).
    conditionalPanel(
      condition = "input.luc_diagram != 'Stacked Bar'",
      # ticks = FALSE hides shiny's default dense tick ruler (one label per
      # step, i.e. 1995,2000,2005,...,2050 — cluttered); the 3 spans below
      # draw just 1995/2020/2050 instead, positioned by exact % along the
      # 1995-2050 range (2020 sits at (2020-1995)/(2050-1995) = 45.45%, not
      # the visual midpoint). Dragging still snaps every 5 years (step = 5)
      # and still shows the live value in a tooltip bubble while dragging —
      # ticks only controls the static ruler, not that.
      sliderInput("luc_years", "Period", min = 1995, max = 2050, step = 5,
                 value = c(2020, 2050), sep = "", ticks = FALSE),
      div(style = "position:relative; height:14px; margin-top:-6px; font-size:11px; color:#666;",
          span("1995", style = "position:absolute; left:0;"),
          span("2020", style = "position:absolute; left:45.45%; transform:translateX(-50%);"),
          span("2050", style = "position:absolute; right:0;")
      )
    ),
    chart_type_ui("luc", input_suffix = "_diagram", choices = LUC_DIAGRAM_CHOICES,
                  icons = LUC_DIAGRAM_ICONS, labels = LUC_DIAGRAM_LABELS,
                  default = "Chord", label = "Diagram type")
  )
}

# One Sankey per scenario, side by side — same "toggle a scenario, see its own
# chart appear" idea as the map tabs' N-scenario grid (see map_stage_ui), but
# via a plain dynamic renderUI + Bootstrap column grid instead of that
# feature's JS pixel-measurement machinery: plotly widgets already size
# themselves to their container, so there is no equivalent of the
# image/leaflet sizing problem that machinery exists to solve. Render
# functions are still pre-registered once per `available_scenarios` (not
# inside the dynamic UI), matching the established pattern elsewhere in this
# file (e.g. the biome mini-charts loop in make_tab_server) — only the
# *currently selected* ones ever get a placeholder in the DOM to bind to.
make_luc_server <- function(input, output, session) {
  folders_r <- reactive(get_selected_scenarios_r(input, "luc"))

  # Shared across every luc_bar_* render below (a plain reactive is memoized
  # per reactive flush, so N visible scenarios' bar charts all reuse this
  # one computation instead of recomputing the same cross-scenario scan N
  # times) — see calc_luc_bar_y_range_shared's own comment for what this
  # range represents and why it's always applied (not an optional switch).
  bar_y_range_r <- reactive({
    req(length(folders_r()) > 0)
    calc_luc_bar_y_range_shared(folders_r())
  })

  # renderUI itself decides plotlyOutput vs chorddiagOutput per scenario slot
  # based on input$luc_diagram — chorddiag has no title of its own (unlike
  # plotly, which draws it into the SVG), so its slot gets an explicit title
  # <div> above the widget instead, using the same luc_title_text() both
  # diagram types share.
  output$luc_grid <- renderUI({
    req(length(folders_r()) > 0)
    scens   <- folders_r()
    ncol    <- min(length(scens), 3)
    w       <- floor(12 / ncol)
    diagram <- input$luc_diagram %||% "Chord"
    yrs     <- input$luc_years %||% c(2020, 2050)

    # chorddiagOutput defaults to width="90%"/height="350px" — chorddiag's
    # own diameter is min(actual rendered width, height) minus margin, so a
    # fixed small height bottlenecks the diagram into a small circle even
    # inside a much wider column (reported: 2 wide columns, tiny circles).
    # width="100%" lets it use the column's real width; height is tiered by
    # ncol as a stand-in for "how wide is this column actually going to be"
    # (fewer scenarios -> wider columns -> a bigger height cap makes sense) —
    # not a live measurement like the map grid's JS, but simple and correct
    # in the common case, and it's recomputed by this same renderUI every
    # time the scenario count (and so column width) changes. Also used for
    # Stacked Bar's plotlyOutput (renamed from chord_h since it's no longer
    # chord-only) — Stacked Bar had a flat 420px height regardless of
    # column width, and toggling scenarios occasionally left one panel's
    # chart overlapping its neighbour; giving it the same tiered sizing
    # Chord already relies on (which never showed that problem) fixes it.
    panel_h <- if (ncol == 1) "760px" else if (ncol == 2) "620px" else "480px"

    grid <- fluidRow(lapply(scens, function(s) {
      sid <- make.names(s)
      widget <- if (diagram == "Chord") {
        tagList(
          div(luc_title_text(s, yrs[1], yrs[2]),
              class = "chart-title"),
          chorddiagOutput(paste0("luc_chord_", sid), width = "100%", height = panel_h)
        )
      } else if (diagram == "Stacked Bar") {
        plotlyOutput(paste0("luc_bar_", sid), width = "100%", height = panel_h)
      } else {
        plotlyOutput(paste0("luc_plot_", sid), height = "420px")
      }
      column(width = w, div(class = "luc-frame", style = "flex-direction:column;", widget))
    }))

    if (diagram == "Stacked Bar") tagList(make_luc_class_legend_html(), grid) else grid
  })

  for (s in available_scenarios) {
    local({
      scen     <- s
      sid      <- make.names(scen)
      on_r     <- reactive(isTRUE(input[[paste0("luc_scen_", sid)]]))

      output[[paste0("luc_plot_", sid)]] <- renderPlotly({
        req(on_r(), input$luc_years)
        make_luc_sankey(scen, start_year = input$luc_years[1], end_year = input$luc_years[2])
      })

      output[[paste0("luc_chord_", sid)]] <- renderChorddiag({
        req(on_r(), input$luc_years)
        make_luc_chord(scen, start_year = input$luc_years[1], end_year = input$luc_years[2])
      })

      # No input$luc_years dependency — Stacked Bar always shows the full
      # fixed 2000-2050 trajectory (see make_luc_stackedbar/LUC_NET_CHANGE_PERIODS).
      output[[paste0("luc_bar_", sid)]] <- renderPlotly({
        req(on_r())
        make_luc_stackedbar(scen, y_range = bar_y_range_r())
      })
    })
  }
}

# ── Crops sidebar UI ─────────────────────────────────────────────────────────
crops_sidebar_ui <- function() {
  tagList(
    scenario_switches_ui("cr"),
    tags$div(class = "var-info-label-row",
      tags$label("Crop", class = "control-label"),
      tooltip(
        tags$i(class = "fas fa-circle-info var-info-icon"),
        crop_var_tooltip_text(names(crops_cfg)[1], "Area"),
        id = "cr_var_tooltip", placement = "right"
      )
    ),
    selectInput("cr_crop", NULL,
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
    chart_type_ui("cr")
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

  # Update the (i) hover tooltip when either Crop or Indicator changes — the
  # variable shown depends on both (Area/Production map to a report.rds
  # variable, Yield is computed — see crop_var_tooltip_text()).
  observeEvent(list(crop_r(), indicator_r()), {
    update_tooltip("cr_var_tooltip", crop_var_tooltip_text(crop_r(), indicator_r()),
                   session = session)
  }, ignoreInit = TRUE)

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
    cfg        <- crops_cfg[[crop_r()]]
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

    right_col <- if (calib && cfg$has_hist) {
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
    else        tagList(chart_out, right_col)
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

# ── Trade sidebar UI ──────────────────────────────────────────────────────────
trade_sidebar_ui <- function() {
  first_type <- names(trade_map)[1]
  first_prod <- names(trade_map[[first_type]])[1]
  tagList(
    scenario_switches_ui("tr"),
    selectInput("tr_type", "Type", choices = names(trade_map), selected = first_type),
    tags$div(class = "var-info-label-row",
      tags$label("Product", class = "control-label"),
      tooltip(
        tags$i(class = "fas fa-circle-info var-info-icon"),
        var_tooltip_text(trade_map[[first_type]][[first_prod]]$variable),
        id = "tr_var_tooltip", placement = "right"
      )
    ),
    selectInput("tr_product", NULL,
                choices = names(trade_map[[first_type]]), selected = first_prod),
    div(class = "years-group",
        tags$label("Years", class = "control-label"),
        input_switch("tr_years", "Calibration Only", value = FALSE)),
    div(class = "scale-group",
        tags$label("Scale", class = "control-label"),
        input_switch("tr_zero", "Start y-axis at zero", value = TRUE)),
    chart_type_ui("tr")
  )
}

# ── Trade server ──────────────────────────────────────────────────────────────
make_trade_server <- function(input, output, session) {
  # Product choices depend on Type (Exports/Imports have disjoint product
  # lists) — reset to that Type's first product whenever Type changes, same
  # pattern as the sister project's own Trade tab.
  observeEvent(input$tr_type, {
    choices <- names(trade_map[[input$tr_type]])
    updateSelectInput(session, "tr_product", choices = choices, selected = choices[1])
  })

  x_max_r   <- reactive({ if (isTRUE(input$tr_years)) 2020L else 2050L })
  folders_r <- reactive(get_selected_scenarios_r(input, "tr"))
  type_r    <- reactive(input$tr_type)
  product_r <- reactive(input$tr_product)
  cfg_r     <- reactive({
    req(type_r() %in% names(trade_map), product_r() %in% names(trade_map[[type_r()]]))
    trade_map[[type_r()]][[product_r()]]
  })
  y_range_r <- reactive(calc_trade_y_range(cfg_r(), folders_r(), x_max_r(), isTRUE(input$tr_zero)))

  # (i) tooltip depends on both Type and Product (Type selects which nested
  # list Product is looked up in) — same two-dependency pattern as the Crops
  # tab's own (Crop, Indicator) tooltip.
  observeEvent(list(type_r(), product_r()), {
    req(type_r() %in% names(trade_map), product_r() %in% names(trade_map[[type_r()]]))
    update_tooltip("tr_var_tooltip", var_tooltip_text(cfg_r()$variable), session = session)
  }, ignoreInit = TRUE)

  output$tr_ui <- renderUI({
    calib <- isTRUE(input$tr_years)
    cfg   <- cfg_r()
    req(cfg)
    display_name <- paste0(product_r(), " ", type_r())
    tbl_title <- paste0(display_name, " (", cfg$y_label, ")")
    dl <- downloadButton("tr_dl", "CSV",
                         style = "padding:2px 8px; font-size:11px; height:24px; line-height:20px;")

    tbl_block <- tagList(
      div(style = "display:flex; align-items:center; gap:8px;", strong(tbl_title), dl),
      div(style = "overflow-x:auto; margin-top:6px; font-size:11px;",
          tableOutput("tr_tbl"))
    )

    right_col <- if (calib && cfg$has_hist) {
      tagList(
        tbl_block,
        strong("Relative Difference vs Historical (%)"),
        div(style = "overflow-x:auto; margin-top:6px; font-size:11px;",
            tableOutput("tr_rdiff")),
        DIFF_LEGEND
      )
    } else {
      tbl_block
    }

    chart_out <- plotlyOutput("tr_plot", height = "460px")
    if (calib) fluidRow(column(6, chart_out), column(6, right_col))
    else        tagList(chart_out, right_col)
  })

  output$tr_plot <- renderPlotly({
    req(length(folders_r()) > 0)
    make_trade_plot(paste0(product_r(), " ", type_r()), cfg_r(), folders_r(), x_max_r(),
                    y_range_r(), input$tr_chart)
  })

  output$tr_tbl <- renderTable({
    req(length(folders_r()) > 0)
    df <- make_trade_tbl(cfg_r(), folders_r(), x_max_r())
    df[] <- lapply(df, function(col) {
      nums <- suppressWarnings(as.numeric(col))
      if (any(!is.na(nums))) ifelse(is.na(nums), NA_character_, sprintf("%.2f", nums)) else col
    })
    df
  }, sanitize.text.function = identity, na = "",
     striped = TRUE, hover = TRUE, bordered = TRUE)

  output$tr_rdiff <- renderTable({
    req(length(folders_r()) > 0, cfg_r()$has_hist)
    make_rdiff(cfg_r(), folders_r())
  }, sanitize.text.function = identity, na = "",
     striped = TRUE, hover = TRUE, bordered = TRUE)

  output$tr_dl <- downloadHandler(
    filename = function() paste0("Trade_", gsub("[^A-Za-z0-9]", "_", type_r()), "_",
                                 gsub("[^A-Za-z0-9]", "_", product_r()),
                                 "_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content  = function(file) write.csv(make_trade_tbl(cfg_r(), folders_r(), x_max_r()),
                                        file, row.names = FALSE)
  )
}

# ── Maps infrastructure ───────────────────────────────────────────────────────
# ext() order: xmin, xmax, ymin, ymax  |  fitBounds order: lng1, lat1, lng2, lat2
BRAZIL_EXT    <- c(-74.5, -33.77, -34.73, 5.75)   # xmin, xmax, ymin, ymax
LAND_BREAKS   <- c(0, 0.001, 6, 17, 37, 71, 130, 212, 260, 310)   # rounded to whole numbers (except 0.001) per user request, was c(0, 0.001, 5.92, 16.76, 37.33, 71.11, 130.38, 211.54, 260, 310)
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

# "Native Vegetation" (first in list order, per user request) is not a raw
# cell.land_0.5.mz class — code = "native_veg" is synthesized by
# load_land_raster() (Primary Forest + Secondary Forest only, per explicit
# user confirmation 2026-08-20 — deliberately excludes Forestry/planted
# forest, unlike the Land Use tab chart's own "Native Vegetation" series,
# see biome_code_map's comment above for that one's definition).
land_class_cfg <- list(
  "Native Vegetation"       = list(code = "native_veg", palette = "Greens"),
  "Primary Forest"          = list(code = "primforest", palette = "Greens"),
  "Secondary Forest"        = list(code = "secdforest", palette = "Greens"),
  "Cropland"                = list(code = "crop",       palette = "Reds"),
  "Pastures and Rangelands" = list(code = "past",       palette = "Purples"),
  "Other Land"              = list(code = "other",      palette = "RdPu"),
  "Urban"                   = list(code = "urban",      palette = "Greys")
)

# MapBiomas Collection 10's 30 real classes (Total/NoData excluded — see
# build_mapbiomas_landuse.R), each with a palette. `code` is just the class
# name itself here (unlike land_class_cfg/crop_map_cfg, which map a display
# name to a short MAgPIE code) — there's no MAgPIE-code equivalent for most
# of these classes, so the display name doubles as the lookup key end to
# end, exactly as build_mapbiomas_landuse.R built the raster's layer names.
# Palette per class mirrors mapbiomas-luh3-brazil/03_createMapBiomasLandMaps.R
# (that project's own map-generation script) via its
# mapbiomas_to_luh3_mapping.csv — see build_mapbiomas_landuse.R's header
# comment for the full LUH3-category reasoning. List order is grouped by
# land type (forest, other natural, farming, non-vegetated/urban), matching
# MapBiomas' own legend convention — this is also the order the "Mapbiomas
# Class" selectInput shows them in (`choices = names(mapbiomas_class_cfg)`).

# Native Vegetation = Forest Formation + Savanna Formation + Mangrove +
# Floodable Forest + Wooded Sandbank Vegetation — verified against the app's
# own "Native Vegetation" (formerly "Forest") MIF-based series: 2020 national
# total from these 5 summed MapBiomas classes is 514.17 Mha vs. 513.18 Mha
# from histdatabrazil.csv's Forest/Mapbiomas row, same order of magnitude/
# near-exact match. Defined here (used by mapbiomas_class_cfg's `variable`
# field below) and again by load_mapbiomas_raster() further down, which
# computes the actual summed raster layers.
MAPBIOMAS_NATIVE_VEG_CLASSES <- c("Forest Formation", "Savanna Formation", "Mangrove",
                                   "Floodable Forest", "Wooded Sandbank Vegetation")

# Cropland aggregate = the full "Reds" farming group, all 9 classes, per
# explicit user request ("sim, todas essas 9 do grupo em vermelho Reds,
# incluindo o Cotton (beta)") — 2026-08-20, same pattern as
# MAPBIOMAS_NATIVE_VEG_CLASSES above. Cotton (beta) has no data before 2000
# (MapBiomas only started tracking it then); load_mapbiomas_raster() skips
# it for 1995 specifically (via land_layer_available(), not a plain name
# check) rather than letting an all-NA 1995 Cotton layer NA-poison the whole
# 1995 Cropland sum.
MAPBIOMAS_CROPLAND_CLASSES <- c("Soybean", "Sugar cane", "Rice", "Other Temporary Crops",
                                 "Coffee", "Citrus", "Palm Oil", "Other Perennial Crops",
                                 "Cotton (beta)")

# Every synthesized (non-raw) MapBiomas aggregate class — keyed by the
# aggregate's own display/layer name, valued by the raw classes it sums.
# load_mapbiomas_raster() loops over this to build every aggregate's layers;
# adding a 3rd aggregate later means adding one entry here (and to
# mapbiomas_class_cfg below), nothing else.
MAPBIOMAS_AGGREGATES <- list(
  "Native Vegetation" = MAPBIOMAS_NATIVE_VEG_CLASSES,
  "Cropland"           = MAPBIOMAS_CROPLAND_CLASSES
)

mapbiomas_class_cfg <- list(
  # Aggregate of the 5 classes below (see MAPBIOMAS_NATIVE_VEG_CLASSES,
  # load_mapbiomas_raster()) — not a raw MapBiomas class, synthesized at load
  # time by summing them. `variable` (not carried by any other entry here,
  # they're all raw MapBiomas classes needing no explanation) feeds the (i)
  # tooltip shown only when this class is selected — see maps_sidebar_ui().
  "Native Vegetation"               = list(code = "Native Vegetation",               palette = "Greens",
                                           variable = paste("Sum of", paste(MAPBIOMAS_NATIVE_VEG_CLASSES, collapse = ", "))),
  "Forest Formation"               = list(code = "Forest Formation",               palette = "Greens"),
  "Savanna Formation"               = list(code = "Savanna Formation",               palette = "Greens"),
  "Mangrove"                         = list(code = "Mangrove",                         palette = "Greens"),
  "Floodable Forest"                 = list(code = "Floodable Forest",                 palette = "Greens"),
  "Wooded Sandbank Vegetation"        = list(code = "Wooded Sandbank Vegetation",        palette = "Greens"),
  "Forest Plantation"                 = list(code = "Forest Plantation",                 palette = "Greens"),
  "Wetland"                           = list(code = "Wetland",                           palette = "RdPu"),
  "Grassland"                         = list(code = "Grassland",                         palette = "RdPu"),
  "Hypersaline Tidal Flat"            = list(code = "Hypersaline Tidal Flat",            palette = "RdPu"),
  "Rocky Outcrop"                     = list(code = "Rocky Outcrop",                     palette = "RdPu"),
  "Herbaceous Sandbank Vegetation"    = list(code = "Herbaceous Sandbank Vegetation",    palette = "RdPu"),
  "Beach"                             = list(code = "Beach",                             palette = "RdPu"),
  "Other non Vegetated Areas"         = list(code = "Other non Vegetated Areas",         palette = "RdPu"),
  "Other non Forest Formations"       = list(code = "Other non Forest Formations",       palette = "RdPu"),
  "River"                             = list(code = "River",                             palette = "RdPu"),
  "Aquaculture"                       = list(code = "Aquaculture",                       palette = "RdPu"),
  "Pasture"                           = list(code = "Pasture",                           palette = "Purples"),
  # Aggregate of the 9 classes below (see MAPBIOMAS_CROPLAND_CLASSES) — same
  # synthesized-not-raw pattern as Native Vegetation above, placed right
  # before its own component classes for the same reason.
  "Cropland"                         = list(code = "Cropland",                         palette = "Reds",
                                           variable = paste("Sum of", paste(MAPBIOMAS_CROPLAND_CLASSES, collapse = ", "))),
  "Soybean"                           = list(code = "Soybean",                           palette = "Reds"),
  "Sugar cane"                        = list(code = "Sugar cane",                        palette = "Reds"),
  "Rice"                              = list(code = "Rice",                              palette = "Reds"),
  "Other Temporary Crops"             = list(code = "Other Temporary Crops",             palette = "Reds"),
  "Coffee"                            = list(code = "Coffee",                            palette = "Reds"),
  "Citrus"                            = list(code = "Citrus",                            palette = "Reds"),
  "Palm Oil"                          = list(code = "Palm Oil",                          palette = "Reds"),
  "Other Perennial Crops"             = list(code = "Other Perennial Crops",             palette = "Reds"),
  "Cotton (beta)"                     = list(code = "Cotton (beta)",                     palette = "Reds"),
  "Mosaic of Uses"                    = list(code = "Mosaic of Uses",                    palette = "Blues"),
  "Urban Area"                        = list(code = "Urban Area",                        palette = "Greys"),
  "Mining"                            = list(code = "Mining",                            palette = "Greys"),
  "Photovoltaic Power Plant (beta)"   = list(code = "Photovoltaic Power Plant (beta)",   palette = "Greys")
)

# Default Mapbiomas class to pre-select when the switch is turned ON, keyed
# by whichever Land Use Class (land_class_cfg) is currently selected — the
# closest single MapBiomas class match for each, per user request ("deixe a
# classe que mais parece com o correspondente"). "Other Land" has no
# aggregate MapBiomas equivalent (MapBiomas has no generic "Other" category),
# so it's a judgment call: "Other non Vegetated Areas" (closest by name).
# Pastures/Urban are exact matches. Primary Forest, Secondary Forest AND
# Cropland all default to their own MAPBIOMAS_AGGREGATES entry (Native
# Vegetation for the first two, Cropland for the third — 2026-08-20, per user
# request) rather than a single raw MapBiomas class, since each aggregate is
# now the closer visual comparison than one raw component alone (Cropland
# used to default to plain "Soybean" before the Cropland aggregate existed).
MAPBIOMAS_DEFAULT_MATCH <- c(
  "Cropland"                = "Cropland",
  "Primary Forest"          = "Native Vegetation",
  "Secondary Forest"        = "Native Vegetation",
  "Pastures and Rangelands" = "Pasture",
  "Other Land"              = "Other non Vegetated Areas",
  "Urban"                   = "Urban Area"
)

# Crop Maps -> MapBiomas class match, per user request ("temos soybean, rice
# e sugar cane [no Mapbiomas], põe mapas para estas 3, e pras outras fala que
# não há disponível"). Unlike MAPBIOMAS_DEFAULT_MATCH (a "closest match" for
# every Land Use Class, always something), this is a real 1:1 identity match
# for exactly 3 of crop_map_cfg's 6 crops — MapBiomas has no separate class
# for Maize/Beans/Cassava (maize in particular falls into the "Other
# Temporary Crops" bucket, not broken out on its own), so those 3 are
# deliberately absent from this vector rather than mapped to an approximate
# stand-in — `unname(MAPBIOMAS_CROP_MATCH[crop_name])` returns NA for them,
# which is the trigger for the "not available" message everywhere below
# (same NA-means-unavailable convention as load_crop_area_raster_any()).
# Note the value differs from the key for Sugarcane: MapBiomas' own class is
# named "Sugar cane" (with a space), not "Sugarcane".
MAPBIOMAS_CROP_MATCH <- c(
  "Soybean"   = "Soybean",
  "Rice"      = "Rice",
  "Sugarcane" = "Sugar cane"
)

mz_scenarios <- available_scenarios[sapply(available_scenarios, function(s)
  file.exists(file.path(SOURCE_OUTPUT_DIR, s, "cell.land_0.5.mz")))]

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
  mz_path <- file.path(SOURCE_OUTPUT_DIR, folder, "cell.land_0.5.mz")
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

  # Synthesized "native_veg" layer (land_class_cfg's "Native Vegetation") =
  # Primary Forest + Secondary Forest only, per explicit user confirmation
  # ("Só primary + secondary seria a correta") — deliberately NOT the same
  # definition as the Land Use tab chart's own "Native Vegetation" series
  # (report.rds's Resources|Land Cover|+|Forest), which may or may not
  # include Forestry/planted forest (see biome_code_map's comment above,
  # under investigation as of 2026-08-20). No NA-safety guard needed here
  # (unlike load_mapbiomas_raster()'s aggregates) — this is MAgPIE's own
  # model output, not historical data with year gaps, so primforest/
  # secdforest layers exist for every year in the raster.
  pf_nms <- paste0("y", LAND_MAP_YEARS, "..primforest")
  sf_nms <- paste0("y", LAND_MAP_YEARS, "..secdforest")
  avail  <- pf_nms %in% names(r_br) & sf_nms %in% names(r_br)
  if (any(avail)) {
    nv <- r_br[[pf_nms[avail]]] + r_br[[sf_nms[avail]]]
    names(nv) <- paste0("y", LAND_MAP_YEARS[avail], "..native_veg")
    r_br <- c(r_br, nv)
  }

  assign(key, r_br, envir = .land_cache)
  r_br
}

# IBGE historical cropland (see build_ibge_cropland.R): a magclass object
# built with the SAME layer-naming shape as cell.land_0.5.mz ("y{year}..crop")
# so generate_land_png()/make_land_leaflet_map() and their existing "layer not
# found -> not available" fallback work for it completely unmodified — only
# the raster *loader* needs to branch (load_land_raster_any()). Reuses
# .land_cache (key "IBGE" never collides with a real scenario folder name).
IBGE_LAND_RDS <- "data/rds/ibgeCroplandLand.rds"
IBGE_SCEN     <- "IBGE"   # cache key / maps/ subfolder / display name

# Years where the IBGE layer's displayed year isn't its true source year —
# currently just 2025, relabelled from the source CSV's most recent year
# (2024, see build_ibge_cropland.R) so the app can show an up-to-date
# historical layer at 2025 instead of nothing. Flagged with an asterisk +
# footnote on both the PNG title (generate_land_png) and the leaflet control
# label (make_land_leaflet_map) so it's never silently presented as if it
# were real 2025 data.
IBGE_YEAR_SOURCE_NOTE <- c("2025" = "2024")

# Shared by load_ibge_land_raster() (Cropland total, build_ibge_cropland.R),
# load_ibge_crop_raster() (Soybean/Maize/.../Cassava, build_ibge_crops.R),
# and load_mapbiomas_raster() (MapBiomas C10, build_mapbiomas_landuse.R) —
# all three read a *.rds built from a Brazil-cells-only CSV (not a global
# .mz), so all three hit the same envelope issue described below. Named
# generically (not "ibge_...") since MapBiomas isn't IBGE data at all — this
# helper only cares that the source is a Brazil-cells-only magclass object,
# regardless of which agency produced it.
read_cell_csv_raster <- function(rds_path, cache_env, cache_key) {
  if (exists(cache_key, envir = cache_env)) return(get(cache_key, envir = cache_env))
  if (!file.exists(rds_path)) return(NULL)
  land <- readRDS(rds_path) * 1000   # Mha -> 1000 ha, same as load_land_raster()
  r    <- as.SpatRaster(land)
  terra::crs(r) <- "EPSG:4326"
  ibge_ext <- terra::ext(BRAZIL_EXT[1], BRAZIL_EXT[2], BRAZIL_EXT[3], BRAZIL_EXT[4])
  r_br <- terra::crop(r, ibge_ext)
  # load_land_raster()'s source (.mz) is a GLOBAL raster cropped down to
  # BRAZIL_EXT, so it always comes out at (at least) that size. This raster's
  # own source is only the ~2901 Brazil cells, so as.SpatRaster() infers a
  # tight natural bounding box from just those points — smaller than
  # BRAZIL_EXT on every side (confirmed: north stops at y=5.0 vs 5.75, west
  # at x=-74 vs -74.5, south at y=-34 vs -34.73). terra::crop() can only
  # shrink, never grow, so cropping alone left this raster's plotting window
  # tighter than the scenario maps' — the actual RR-tip cell's DATA was
  # always present (confirmed via terra::extract at the northernmost BRA
  # cells), but terra::plot()'s axis range follows the raster's own extent,
  # so the country-border overlay (which reaches further than the data
  # extent at RR's real ~5.27°N peak) was getting visually clipped at y=5.0.
  # terra::extend() pads the raster out to the same BRAZIL_EXT window
  # (NA-filled, no fake data) so the plotting envelope matches scenario maps
  # exactly.
  r_br <- terra::extend(r_br, ibge_ext)
  brazil_vect <- tryCatch(terra::vect("data/shapefiles/brasil_wgs84.shp"), error = function(e) NULL)
  if (!is.null(brazil_vect))
    r_br <- terra::mask(r_br, brazil_vect)
  assign(cache_key, r_br, envir = cache_env)
  r_br
}

load_ibge_land_raster <- function() read_cell_csv_raster(IBGE_LAND_RDS, .land_cache, IBGE_SCEN)

# MapBiomas Collection 10 land-use layer, see build_mapbiomas_landuse.R.
# Own cache (not .land_cache) since it's keyed by a different pseudo-scenario
# name, but otherwise loaded identically to the IBGE Cropland layer.
MAPBIOMAS_LAND_RDS <- "data/rds/mapbiomasC10Land.rds"
MAPBIOMAS_SCEN      <- "Mapbiomas_C10"   # cache key / maps/ subfolder / display name
.mapbiomas_cache    <- new.env(parent = emptyenv())

# Appends every MAPBIOMAS_AGGREGATES entry (Native Vegetation, Cropland) as
# extra SpatRaster layers onto the loaded raster (not baked into
# mapbiomasC10Land.rds), computed once per session. Every downstream consumer
# (generate_land_png, make_land_leaflet_map, land_layer_available,
# ensure_mapbiomas_maps_ready, mapbiomas_years_for_class) treats each exactly
# like any other raw MapBiomas class with zero special-casing — it's just
# another name in names(r).
#
# Per-(class,year) availability via land_layer_available(), NOT a plain
# `%in% names(r)` name check — as.magpie(tidy = TRUE) always creates a named
# layer for every (class, year) combo, even ones the source data never
# reported (e.g. Cotton (beta) has no 1995 data), entirely filled with NA.
# Reduce(`+`, ...) over a component that's 100% NA would NA-poison every
# cell of the whole aggregate for that year, not just skip that one
# component — so each year's sum only includes components that are actually
# available that year (an all-NA component is treated as "not present",
# same as it not existing at all, not as "zero").
load_mapbiomas_raster <- function() {
  r <- read_cell_csv_raster(MAPBIOMAS_LAND_RDS, .mapbiomas_cache, MAPBIOMAS_SCEN)
  if (is.null(r)) return(r)
  pending <- names(MAPBIOMAS_AGGREGATES)[!vapply(names(MAPBIOMAS_AGGREGATES),
                                                  function(nm) paste0("y1995..", nm) %in% names(r),
                                                  logical(1))]
  if (length(pending) == 0) return(r)

  agg_layers <- list()
  for (agg_name in pending) {
    classes <- MAPBIOMAS_AGGREGATES[[agg_name]]
    for (yr in LAND_MAP_YEARS) {
      candidate_nms <- paste0("y", yr, "..", classes)
      avail_nms <- candidate_nms[vapply(candidate_nms, land_layer_available, logical(1), r_full = r)]
      if (length(avail_nms) == 0) next
      agg <- Reduce(`+`, as.list(r[[avail_nms]]))
      names(agg) <- paste0("y", yr, "..", agg_name)
      agg_layers[[length(agg_layers) + 1]] <- agg
    }
  }
  if (length(agg_layers) > 0) {
    r <- c(r, do.call(c, agg_layers))
    assign(MAPBIOMAS_SCEN, r, envir = .mapbiomas_cache)
  }
  r
}

load_land_raster_any <- function(folder) {
  if (identical(folder, IBGE_SCEN)) return(load_ibge_land_raster())
  if (identical(folder, MAPBIOMAS_SCEN)) return(load_mapbiomas_raster())
  load_land_raster(folder)
}

# Years actually present in the IBGE raster — derived from the raster itself
# (not hardcoded) so the static-<img> "not available" guard in make_maps_server
# stays correct if build_ibge_cropland.R's year list ever changes.
ibge_land_years <- function() {
  r <- load_ibge_land_raster()
  if (is.null(r)) return(character(0))
  unique(sub("^y([0-9]+)\\.\\..*$", "\\1", names(r)))
}

# A layer can exist BY NAME but be entirely NA: magclass::as.magpie(tidy =
# TRUE) (used by all 3 build_*.R scripts above) auto-completes the full
# [cell, year, class] cartesian grid, so a (year, class) combo the source
# data never actually reported — e.g. MapBiomas C10's "Photovoltaic Power
# Plant (beta)" has no data before 2020, since that MapBiomas class simply
# didn't exist as a category yet — still gets a named layer, just filled
# entirely with NA. Masked-out non-Brazil cells are ALSO NA (see
# read_cell_csv_raster()'s terra::mask() step), so a genuinely-available
# layer always has a mix of NA (outside Brazil) and real numbers (inside);
# only a truly-absent combo is 100% NA. Cropland/Crops never hit this in
# practice (every year they cover has data for every one of their classes),
# but MapBiomas C10's 30 classes were introduced/retired at different times,
# so this check is required for it to behave correctly — added here, in the
# shared land-layer lookup, rather than special-cased per source, since a
# plain `layer_nm %in% names(r_full)` check is harmless-but-insufficient for
# every source, not just MapBiomas.
land_layer_available <- function(r_full, layer_nm) {
  layer_nm %in% names(r_full) && !all(is.na(terra::values(r_full[[layer_nm]])))
}

# Years actually available for one MapBiomas class (a subset of
# LAND_MAP_YEARS — not every class covers every year, see
# build_mapbiomas_landuse.R). Used both by the server-side "not available"
# guard (output$mp_img_MAPBIOMAS) and, via mapbiomas_years_json() below, by
# the client-side download-button visibility condition.
mapbiomas_years_for_class <- function(cls) {
  r <- load_mapbiomas_raster()
  if (is.null(r)) return(character(0))
  Filter(function(yr) land_layer_available(r, paste0("y", yr, "..", cls)), LAND_MAP_YEARS)
}

# A JS object literal, {"Forest Formation":["1995",...], ...}, one entry per
# Mapbiomas class — injected into the page as `window.MAPBIOMAS_YEARS` (see
# the <script> tag next to map_stage_ui("mp", ...)) so mp_mapbiomas_extra's
# dl_condition can check per-class year availability purely client-side,
# without a server round-trip. Unlike mp_ibge_extra's dl_condition (a single
# year array, since Cropland covers the same years regardless of anything
# else), MapBiomas needs a per-CLASS lookup because coverage genuinely
# differs by class (e.g. "Photovoltaic Power Plant (beta)" is 2020-only).
mapbiomas_years_json <- function() {
  pairs <- vapply(names(mapbiomas_class_cfg), function(cls) {
    yrs <- mapbiomas_years_for_class(cls)
    sprintf('"%s":[%s]', gsub('"', '\\\\"', cls, fixed = TRUE),
            paste0('"', yrs, '"', collapse = ","))
  }, character(1))
  paste0("{", paste(pairs, collapse = ","), "}")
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

# Placeholder teaser, last item in all 3 map sidebars — no functionality yet.
# User's next-session plan: bring historical-data CSVs and add them as
# additional switchable "maps" alongside the scenario ones (same
# scenario_switches_ui / N-scenario grid pattern the Scenarios switches
# already use — see map_stage_ui()). For today, just a visible sign the
# feature is coming: an "under construction" icon + "Coming soon", styled to
# read as clearly inactive/disabled rather than a real control.
aux_maps_teaser_ui <- function() {
  div(class = "aux-maps-group",
      tags$label("Auxiliary maps", class = "control-label"),
      div(class = "aux-maps-soon",
          tags$i(class = "fas fa-person-digging"),
          tags$span("Coming soon"))
  )
}

# The first "auxiliary map" feature, Land Use Maps only (Deforestation Maps
# still shows aux_maps_teaser_ui() above — no historical source for it yet).
# One or more switches (not scenario_switches_ui() — these aren't scenarios,
# they're fixed historical layers) under a single "Historical Data" label,
# each showing/hiding its own map_stage_ui() grid slot — same interaction
# pattern as the Scenarios switches. `scen-group` is added alongside
# `aux-maps-group` purely so the existing delegated JS listener
# ($(document).on('change', '.scen-group input[type=checkbox]', ...)) also
# re-flows the grid when any of these switches is toggled, without touching
# the JS.
#
# `entries` is a list of list(key =, label =) — each becomes a switch with
# id `{prefix}_hist_{key}` (e.g. key = "ibge" -> "mp_hist_ibge", unchanged
# from when this was the single-switch ibge_switch_ui()). Originally one
# switch per call (Land Use Maps: IBGE only; Crop Maps: IBGE only, different
# label) — generalized to N switches under one shared label when the
# MapBiomas C10 layer was added alongside IBGE on Land Use Maps, since a
# second top-level "Historical Data" label per switch would have been
# redundant (matches how "Scenarios"/"Layers" already group N switches under
# one label each).
hist_data_switches_ui <- function(prefix, entries) {
  div(class = "aux-maps-group scen-group",
      tags$label("Historical Data", class = "control-label"),
      lapply(entries, function(e)
        input_switch(paste0(prefix, "_hist_", e$key), e$label, value = FALSE))
  )
}

# map_stage_ui()'s `extra` entry for the IBGE slot on the Land Use Maps tab —
# `dl_condition` hides the download button (client-side, via conditionalPanel)
# whenever the year has no IBGE data, matching the same availability check
# mp_img_IBGE's renderUI uses to show its "not available" message instead of
# a map. A download button with nothing behind it would just produce a
# broken/empty file. No class check (any more) — the tile always shows/
# downloads Cropland regardless of the selected Land Use Class, per user
# request (see the comment on mp_img_IBGE in make_maps_server).
mp_ibge_extra <- list(list(
  sid = "IBGE", switch_id = "mp_hist_ibge",
  dl_condition = sprintf(
    "[%s].indexOf(input.mp_year) > -1",
    paste0("'", ibge_land_years(), "'", collapse = ",")
  )
))

# Same idea for the MapBiomas C10 slot, but the condition reads
# window.MAPBIOMAS_YEARS (see mapbiomas_years_json() above and the <script>
# tag next to map_stage_ui("mp", ...)) instead of a fixed year array, since
# availability depends on which class is selected too.
mp_mapbiomas_extra <- list(list(
  sid = "MAPBIOMAS", switch_id = "mp_hist_mapbiomas",
  dl_condition = paste0(
    "window.MAPBIOMAS_YEARS[input.mp_mapbiomas_class] && ",
    "window.MAPBIOMAS_YEARS[input.mp_mapbiomas_class].indexOf(input.mp_year) > -1"
  )
))

# Shared by all 3 map tabs — one "slot" per scenario that HAS a Scenarios
# switch in that tab (`scenarios`, e.g. `mz_scenarios`/`mz_crop_scenarios`),
# not just the currently-selected ones. Each slot holds a "frame"
# (.map-frame) that pairs the map/image (dynamic, via
# uiOutput("{id}_img_{make.names(s)}")) with a Download PNG button pinned to
# one of its corners. Replaces the old fixed Scenario-1/Scenario-2
# selectInputs (and the sidebar "Download PNG" section / "Download All"
# button, both removed earlier) — per user request, any number of scenarios
# can now be displayed at once, toggled the same way as the chart tabs'
# Scenarios switches.
#
# The download buttons are declared here, in the STATIC UI, not inside the
# renderUI blocks that build "{id}_img_{sid}" — a downloadButton created
# inside renderUI was found (see generate_land_png section) to not reliably
# register its downloadHandler. Every scenario gets a slot unconditionally
# (not just selected ones) for exactly this reason — the alternative
# (conditionalPanel per slot) only hides content via CSS, it doesn't actually
# skip creating it, so pre-rendering all of them up front costs nothing extra
# and keeps every download handler registered from session start.
#
# Slot visibility + the grid layout itself (how many rows/columns, and how
# tall each cell can be so the whole row still fits the viewport with no
# scrollbar) are both handled by resizeMapFrames() in tags$head() — see the
# comment there. `data-scen-input` tells that JS which switch's checkbox
# state controls this slot, without needing conditionalPanel (whose wrapper
# markup would sit between .map-stage-row and .map-slot, breaking the CSS
# Grid parent/child relationship the JS layout relies on — .map-slot has to
# stay a *direct* child of .map-stage-row).
# `extra` (default none) adds non-scenario slots after the scenario ones —
# e.g. the IBGE historical layer on the Land Use Maps tab — each described by
# list(sid = <output id suffix>, switch_id = <controlling switch's element
# id>, dl_condition = <optional JS condition string>). Slot markup is
# identical either way; layoutMapGrid()/resizeMapFrames() in tags$head() need
# no changes, since they already operate generically on any .map-slot with a
# data-scen-input id, not just scenario ones.
#
# `dl_condition`, when given, wraps just the download button (not the whole
# slot) in a conditionalPanel — this is fine even though wrapping .map-slot
# itself in conditionalPanel is explicitly avoided above (that would break
# the CSS Grid parent/child relationship layoutMapGrid() relies on): the
# button lives inside .map-frame regardless, so an extra conditionalPanel
# wrapper div around JUST the button doesn't touch that relationship, and
# .map-frame's own position:relative still anchors the button's corner
# positioning through the wrapper (position:absolute looks up the nearest
# positioned ancestor, not just the immediate parent). Added for the IBGE
# layer: a download button pointing at a class/year IBGE has no data for
# would just produce a broken/empty download, so it's hidden client-side
# instead of always shown.
map_stage_ui <- function(id, scenarios, extra = list()) {
  div(class = "map-stage-row",
      lapply(scenarios, function(s) {
        sid <- make.names(s)
        div(class = "map-slot", `data-scen-input` = paste0(id, "_scen_", sid),
            div(class = "map-frame",
                uiOutput(paste0(id, "_img_", sid)),
                downloadButton(paste0(id, "_dl_", sid), "PNG", class = "btn-sm map-dl-btn")))
      }),
      lapply(extra, function(e) {
        dl_btn <- downloadButton(paste0(id, "_dl_", e$sid), "PNG", class = "btn-sm map-dl-btn")
        if (!is.null(e$dl_condition)) dl_btn <- conditionalPanel(condition = e$dl_condition, dl_btn)
        div(class = "map-slot", `data-scen-input` = e$switch_id,
            div(class = "map-frame",
                uiOutput(paste0(id, "_img_", e$sid)),
                dl_btn))
      })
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
# Where a scenario's static map PNGs live on disk (map_dir) and the URL prefix
# they're served under (map_url). The historical IBGE/MapBiomas layers don't
# depend on the data source, so they always stay in the shared maps/ folder
# (where the repository ships them); scenario maps go to the current data
# source's own folder, so two sources with a same-named scenario never share
# (or overwrite) each other's images.
map_dir <- function(scen) if (scen %in% c(IBGE_SCEN, MAPBIOMAS_SCEN)) "maps" else SOURCE_MAPS_DIR
map_url <- function(scen) if (scen %in% c(IBGE_SCEN, MAPBIOMAS_SCEN)) "maps" else SOURCE_MAPS_URL

ensure_maps_ready <- function(scen, out_subdir, file_names, gen_calls, label,
                              detail_labels = file_names) {
  out_dir <- file.path(map_dir(scen), scen, out_subdir)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  files   <- file.path(out_dir, file_names)
  missing <- !file.exists(files)
  # On a server (see 00_data_sources.R) scenario maps are made by another
  # process: FALSE means "asked for, not there yet" (see maps_pending_ui()).
  if (MAPS_BACKGROUND && !scen %in% c(IBGE_SCEN, MAPBIOMAS_SCEN)) {
    state <- maps_state(SOURCE_OUTPUT_DIR, SOURCE_MAPS_DIR, scen)
    if (state == "ready" || (state == "none" && !any(missing))) return(invisible(TRUE))
    request_maps(SOURCE_ID)
    return(invisible(FALSE))
  }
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

# Shown in a map's place while generate_maps.R makes it; looks again every 3 s.
maps_pending_ui <- function(scen) {
  invalidateLater(3000)
  n <- length(list.files(file.path(map_dir(scen), scen), pattern = "[.]png$", recursive = TRUE))
  tags$div(class = "maps-pending",
    tags$b("Preparing the maps of ", scen), tags$br(),
    paste0(n, " images done so far. This page updates by itself; the other tabs keep working."))
}

# <img> of a static map, or a note when the run has no data for it.
static_map_tag <- function(scen, subdir, file_name) {
  if (!file.exists(file.path(map_dir(scen), scen, subdir, file_name)))
    return(tags$div(class = "maps-pending", "No map available for this selection."))
  tags$img(src = file.path(map_url(scen), scen, subdir, file_name), class = "static-map-img")
}

# PNGs are drawn under a temporary name and renamed when finished, so nobody
# is ever served half an image.
open_map_png <- function(file) {
  tmp <- paste0(file, ".", Sys.getpid(), ".part")
  png(tmp, width = 2000, height = 1700, res = 200)
  tmp
}
close_map_png <- function(tmp, file) { dev.off(); file.rename(tmp, file) }

# Builds the map title text — plain string always, matching every other map's
# plain mtext() title. When `yr` is one of IBGE_YEAR_SOURCE_NOTE's
# approximated years, appends a plain (not superscript — tried superscript
# via a plotmath expression() first, but the raised "*" sat too high and
# looked inconsistent with the rest of the app's plain titles) asterisk +
# footnote — "Cropland | 2025* | IBGE (*2024 value)".
map_title_text <- function(class_name, yr, scen) {
  note_year <- if (identical(scen, IBGE_SCEN) && yr %in% names(IBGE_YEAR_SOURCE_NOTE))
    IBGE_YEAR_SOURCE_NOTE[[yr]] else NA
  if (is.na(note_year)) return(paste0(class_name, " | ", yr, " | ", scen))
  paste0(class_name, " | ", yr, "* | ", scen, " (*", note_year, " value)")
}

# Same IBGE-year-approximation annotation as map_title_text(), for the
# leaflet control label — returns the full "(year)"/"(year*) (*note value)"
# segment, parens included.
map_year_label_html <- function(folder, year) {
  note_year <- if (identical(folder, IBGE_SCEN) && year %in% names(IBGE_YEAR_SOURCE_NOTE))
    IBGE_YEAR_SOURCE_NOTE[[year]] else NA
  if (is.na(note_year)) return(paste0("(", year, ")"))
  paste0("(", year, "*) <span style='font-weight:normal;font-size:0.75em;'>(*",
         note_year, " value)</span>")
}

# ── Static PNG generator (for download) ──────────────────────────────────────
generate_land_png <- function(file, scen, class_name, yr, cfg, active_overlays) {
  r_full <- load_land_raster_any(scen)
  if (is.null(r_full)) return(invisible(NULL))
  layer_nm <- paste0("y", yr, "..", cfg$code)
  if (!land_layer_available(r_full, layer_nm)) return(invisible(NULL))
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

  tmp <- open_map_png(file)
  on.exit(close_map_png(tmp, file))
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
    mtext(map_title_text(class_name, yr, scen),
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
    function() generate_land_png(file.path(map_dir(scen), scen, "landUse", file_names[i]),
                                 scen, cls, yr, land_class_cfg[[cls]], STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(scen, "landUse", file_names, gen_calls, "Land Use",
                   detail_labels = paste(combos$class, combos$year))
}

static_land_img <- function(scen, cls, yr) {
  static_map_tag(scen, "landUse", paste0(scen, "_", gsub(" ", "_", cls), "_", yr, ".png"))
}

# IBGE-specific version of ensure_land_maps_ready() — only targets Cropland x
# the years IBGE actually has (ibge_land_years()), not the full 6-class x
# 12-year LAND_MAP_YEARS combo sweep. Reusing ensure_land_maps_ready(IBGE_SCEN)
# as-is would mean the other 5 classes and out-of-range years are ALWAYS
# "missing" (generate_land_png() silently writes nothing when the layer isn't
# found), so ensure_maps_ready()'s withProgress() modal would re-trigger and
# re-attempt those same ~66 no-op combos on every static-mode render.
ensure_ibge_maps_ready <- function() {
  yrs <- intersect(LAND_MAP_YEARS, ibge_land_years())
  if (length(yrs) == 0) return(invisible(TRUE))
  file_names <- paste0(IBGE_SCEN, "_Cropland_", yrs, ".png")
  gen_calls <- lapply(seq_along(yrs), function(i) {
    yr <- yrs[i]
    function() generate_land_png(file.path(map_dir(IBGE_SCEN), IBGE_SCEN, "landUse", file_names[i]),
                                 IBGE_SCEN, "Cropland", yr, land_class_cfg[["Cropland"]], STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(IBGE_SCEN, "landUse", file_names, gen_calls, "IBGE Historical",
                   detail_labels = paste("IBGE Cropland", yrs))
}

# MapBiomas C10 version — unlike ensure_ibge_maps_ready() (one class, a
# uniform year list) this has to check availability per (class, year) pair
# individually via land_layer_available(), since coverage genuinely differs
# by class (see build_mapbiomas_landuse.R). Generates every available combo
# across all 30 classes on first activation (matches this app's established
# pattern — ensure_land_maps_ready() already does the same "generate
# everything for this source up front" for scenarios, e.g. 72 combos per
# scenario), not just the currently-selected class, so switching classes in
# static mode is instant afterward instead of re-triggering generation.
ensure_mapbiomas_maps_ready <- function() {
  r <- load_mapbiomas_raster()
  if (is.null(r)) return(invisible(TRUE))
  combos <- expand.grid(cls = names(mapbiomas_class_cfg), yr = LAND_MAP_YEARS, stringsAsFactors = FALSE)
  avail  <- mapply(function(cls, yr) land_layer_available(r, paste0("y", yr, "..", cls)),
                   combos$cls, combos$yr)
  combos <- combos[avail, ]
  file_names <- paste0(MAPBIOMAS_SCEN, "_", gsub(" ", "_", combos$cls), "_", combos$yr, ".png")
  gen_calls <- lapply(seq_len(nrow(combos)), function(i) {
    cls <- combos$cls[i]; yr <- combos$yr[i]
    function() generate_land_png(file.path(map_dir(MAPBIOMAS_SCEN), MAPBIOMAS_SCEN, "landUse", file_names[i]),
                                 MAPBIOMAS_SCEN, cls, yr, mapbiomas_class_cfg[[cls]], STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(MAPBIOMAS_SCEN, "landUse", file_names, gen_calls, "Mapbiomas C10",
                   detail_labels = paste(combos$cls, combos$yr))
}

make_land_leaflet_map <- function(folder, class_name, class_code, year, palette_name,
                                  visible_overlays = MAP_OVERLAY_GROUPS) {
  r_full <- load_land_raster_any(folder)
  if (is.null(r_full)) {
    return(leaflet() %>% addTiles() %>%
             addControl(paste("No .mz file for", folder), position = "topright"))
  }
  layer_nm <- paste0("y", year, "..", class_code)
  if (!land_layer_available(r_full, layer_nm)) {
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
    addControl(html = paste0("<b>", class_name, "<br>", folder, " ",
                             map_year_label_html(folder, year), "</b>"), position = "topright")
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
    scenario_switches_ui("mp", mz_scenarios),
    selectInput("mp_class", "Land Use Class",
                choices  = names(land_class_cfg),
                selected = "Primary Forest"),
    conditionalPanel(condition = "input.mp_interactive", map_layer_switches_ui("mp")),
    hist_data_switches_ui("mp", list(
      list(key = "ibge", label = "IBGE (Cropland)"),
      list(key = "mapbiomas", label = "Mapbiomas C10")
    )),
    conditionalPanel(
      condition = "input.mp_hist_mapbiomas",
      tags$div(class = "var-info-label-row",
        tags$label("Mapbiomas Class", class = "control-label"),
        conditionalPanel(
          condition = "input.mp_mapbiomas_class == 'Native Vegetation'",
          tooltip(
            tags$i(class = "fas fa-circle-info var-info-icon"),
            var_tooltip_text(mapbiomas_class_cfg[["Native Vegetation"]]$variable),
            id = "mp_mapbiomas_var_tooltip_nv", placement = "right"
          )
        ),
        conditionalPanel(
          condition = "input.mp_mapbiomas_class == 'Cropland'",
          tooltip(
            tags$i(class = "fas fa-circle-info var-info-icon"),
            var_tooltip_text(mapbiomas_class_cfg[["Cropland"]]$variable),
            id = "mp_mapbiomas_var_tooltip_crop", placement = "right"
          )
        )
      ),
      selectInput("mp_mapbiomas_class", NULL, choices = names(mapbiomas_class_cfg))
    )
  )
}

# ── Maps server ───────────────────────────────────────────────────────────────
# Any subset of mz_scenarios can be shown at once (no more fixed Scenario
# 1/2) — every output/downloadHandler below is generated once per scenario
# in mz_scenarios via lapply (standard R closure-per-iteration pattern, safe
# unlike capturing a loop variable from a plain `for`), gated by that
# scenario's own Scenarios switch via req(). See map_stage_ui() for the
# matching UI side (one pre-rendered slot per scenario; which ones are
# visible, and the grid they're laid out into, is handled entirely by
# resizeMapFrames()/layoutMapGrid() in tags$head(), not here).
make_maps_server <- function(input, output, session) {
  observe_year_timeline(input, session, "mp")
  year_r     <- reactive(input$mp_year)
  cfg_r      <- reactive(land_class_cfg[[input$mp_class]])
  overlays_r <- reactive(get_map_layers_r(input, "mp"))
  # Required alongside suspendWhenHidden = FALSE below — see that comment.
  active_r   <- reactive(identical(input$main_nav, "mp"))

  # Just the *initial* height, painted before the page has laid out — the
  # resizeMapFrames() JS in tags$head() immediately measures the real
  # available space and corrects it exactly (see the comment there for why a
  # guessed px offset alone isn't reliable enough here).
  MAP_H <- "calc(100vh - 150px)"

  lapply(mz_scenarios, function(s) {
    sid  <- make.names(s)
    on_r <- reactive(isTRUE(input[[paste0("mp_scen_", sid)]]))

    output[[paste0("mp_img_", sid)]] <- renderUI({
      req(on_r(), active_r())
      if (isTRUE(input$mp_interactive)) {
        leafletOutput(paste0("mp_map_", sid), height = MAP_H)
      } else {
        if (!ensure_land_maps_ready(s)) return(maps_pending_ui(s))
        static_land_img(s, input$mp_class, year_r())
      }
    })

    output[[paste0("mp_map_", sid)]] <- renderLeaflet({
      # req(mp_interactive) matters here specifically because of
      # suspendWhenHidden = FALSE below: without it, this expensive raster
      # read + leaflet widget build ran on every year/class/scenario change
      # even in static mode, where leafletOutput("mp_map_{sid}") is never
      # actually in the DOM (mp_img_{sid} renders an <img> instead) — the
      # whole point of static mode was to avoid this exact cost, but nothing
      # was stopping it from happening anyway, invisibly, in the background.
      req(on_r(), active_r(), isTRUE(input$mp_interactive))
      cfg <- cfg_r()
      make_land_leaflet_map(s, input$mp_class, cfg$code, year_r(), cfg$palette, overlays_r())
    })

    # Shiny suspends (stops computing) an output whose bound element is
    # display:none by default, to save server resources — but that
    # visibility check is tied to Shiny's OWN show/hide mechanisms
    # (conditionalPanel, tab switches, etc.), not to layoutMapGrid()'s raw
    # `el.style.display` toggling in tags$head(). Without disabling it here,
    # a scenario slot that started hidden (i.e. every scenario not in
    # tab_default_selected) could stay permanently suspended even after the
    # user switches it on and req(on_r()) would otherwise pass — this was
    # the actual cause of "scenario 3+ never displays" (only the 1-2
    # slots visible at initial page load happened to dodge it).
    #
    # IMPORTANT: disabling suspension this way also removes the *tab-level*
    # visibility check Shiny used to give us for free — without req(active_r())
    # above, every default-selected scenario on ALL 3 map tabs (mp/df/cm)
    # started generating PNGs at session start regardless of which tab the
    # user was actually looking at (caught immediately after shipping: maps
    # were downloading before the user had even opened a map tab). `active_r()`
    # (== `identical(input$main_nav, "mp")`, using page_navbar(id = "main_nav")
    # + nav_panel(..., value = "mp"/"df"/"cm")) restores that gate explicitly,
    # server-side, instead of relying on implicit CSS-visibility inference —
    # matching the rest of this app's "measure/gate explicitly, don't guess
    # from browser timing" theme.
    outputOptions(output, paste0("mp_img_", sid), suspendWhenHidden = FALSE)
    outputOptions(output, paste0("mp_map_", sid), suspendWhenHidden = FALSE)

    output[[paste0("mp_dl_", sid)]] <- downloadHandler(
      filename = function() paste0(s, "_", gsub(" ", "_", input$mp_class), "_", year_r(), ".png"),
      content  = function(file) tryCatch(
        generate_land_png(file, s, input$mp_class, year_r(), cfg_r(), overlays_r()),
        error = function(e) message("mp_dl_", sid, " error: ", e$message)
      )
    )
  })

  # IBGE historical layer (see ibge_switch_ui(), map_stage_ui()'s `extra`
  # slot, load_ibge_land_raster()) — a single fixed layer, not a scenario, so
  # this is written directly instead of folded into the lapply(mz_scenarios)
  # loop above. Deliberately NOT wired into TAB_SCENARIO_SETS/
  # sync_shared_scenarios (see that section) — it's not a real scenario with a
  # report.rds, and that sync machinery filters everything through
  # available_scenarios, which would silently drop it.
  ibge_on_r <- reactive(isTRUE(input$mp_hist_ibge))

  # IBGE only ever has Cropland data — rather than blocking on
  # input$mp_class != "Cropland" (the original behavior), this tile always
  # shows the Cropland map regardless of the selected Land Use Class, so
  # switching class elsewhere never hides it unnecessarily. Only the YEAR
  # still gates availability (IBGE has no data past 2025). Per user request:
  # "se a pessoa escolher outra classe... deixe o mapa de cropland do IBGE
  # para aquele ano, em vez da mensagem de não disponível" — the "not
  # available" message is now reserved for years IBGE genuinely has no data
  # for (2030 onward), not for a class mismatch.
  output$mp_img_IBGE <- renderUI({
    req(ibge_on_r(), active_r())
    # Static mode has no automatic fallback for a year IBGE doesn't have
    # (unlike the leaflet path below, which already degrades gracefully via
    # make_land_leaflet_map()'s existing "layer not found" check) — an <img>
    # pointing at a file that was never generated would just be broken.
    if (!(year_r() %in% ibge_land_years())) {
      return(div(class = "aux-maps-soon",
                 paste0("IBGE historical data isn't available for ", year_r(), ".")))
    }
    if (isTRUE(input$mp_interactive)) {
      leafletOutput("mp_map_IBGE", height = MAP_H)
    } else {
      ensure_ibge_maps_ready()
      static_land_img(IBGE_SCEN, "Cropland", year_r())
    }
  })

  output$mp_map_IBGE <- renderLeaflet({
    req(ibge_on_r(), active_r(), isTRUE(input$mp_interactive))
    cfg <- land_class_cfg[["Cropland"]]
    make_land_leaflet_map(IBGE_SCEN, "Cropland", cfg$code, year_r(), cfg$palette, overlays_r())
  })

  outputOptions(output, "mp_img_IBGE", suspendWhenHidden = FALSE)
  outputOptions(output, "mp_map_IBGE", suspendWhenHidden = FALSE)

  output$mp_dl_IBGE <- downloadHandler(
    filename = function() paste0("IBGE_Cropland_", year_r(), ".png"),
    content  = function(file) tryCatch(
      generate_land_png(file, IBGE_SCEN, "Cropland", year_r(), land_class_cfg[["Cropland"]], overlays_r()),
      error = function(e) message("mp_dl_IBGE error: ", e$message)
    )
  )

  # MapBiomas C10 historical layer (see hist_data_switches_ui(), the
  # mp_mapbiomas_class selectInput in maps_sidebar_ui(), map_stage_ui()'s
  # `extra` slot, load_mapbiomas_raster()) — same "fixed layer, not a
  # scenario" reasoning as the IBGE block above, written directly rather
  # than folded into the lapply(mz_scenarios) loop, and likewise NOT wired
  # into TAB_SCENARIO_SETS/sync_shared_scenarios.
  mapbiomas_on_r    <- reactive(isTRUE(input$mp_hist_mapbiomas))
  mapbiomas_class_r <- reactive(input$mp_mapbiomas_class)

  # Pre-select the closest matching class only at the MOMENT the switch is
  # turned ON (per user request) — not a continuous binding, so picking a
  # different Land Use Class afterward doesn't yank the user's own MapBiomas
  # class choice back to the "default" one.
  observeEvent(input$mp_hist_mapbiomas, {
    req(isTRUE(input$mp_hist_mapbiomas))
    default_cls <- unname(MAPBIOMAS_DEFAULT_MATCH[input$mp_class])
    if (!is.na(default_cls)) updateSelectInput(session, "mp_mapbiomas_class", selected = default_cls)
  }, ignoreInit = TRUE)

  output$mp_img_MAPBIOMAS <- renderUI({
    req(mapbiomas_on_r(), active_r())
    cls <- mapbiomas_class_r()
    req(cls)
    if (!(year_r() %in% mapbiomas_years_for_class(cls))) {
      return(div(class = "aux-maps-soon",
                 paste0("Mapbiomas C10 data isn't available for ", cls, " / ", year_r(), ".")))
    }
    if (isTRUE(input$mp_interactive)) {
      leafletOutput("mp_map_MAPBIOMAS", height = MAP_H)
    } else {
      ensure_mapbiomas_maps_ready()
      static_land_img(MAPBIOMAS_SCEN, cls, year_r())
    }
  })

  output$mp_map_MAPBIOMAS <- renderLeaflet({
    req(mapbiomas_on_r(), active_r(), isTRUE(input$mp_interactive))
    cls <- mapbiomas_class_r()
    req(cls)
    cfg <- mapbiomas_class_cfg[[cls]]
    make_land_leaflet_map(MAPBIOMAS_SCEN, cls, cfg$code, year_r(), cfg$palette, overlays_r())
  })

  outputOptions(output, "mp_img_MAPBIOMAS", suspendWhenHidden = FALSE)
  outputOptions(output, "mp_map_MAPBIOMAS", suspendWhenHidden = FALSE)

  output$mp_dl_MAPBIOMAS <- downloadHandler(
    filename = function() paste0(MAPBIOMAS_SCEN, "_", gsub(" ", "_", mapbiomas_class_r()), "_", year_r(), ".png"),
    content  = function(file) tryCatch(
      generate_land_png(file, MAPBIOMAS_SCEN, mapbiomas_class_r(), year_r(),
                        mapbiomas_class_cfg[[mapbiomas_class_r()]], overlays_r()),
      error = function(e) message("mp_dl_MAPBIOMAS error: ", e$message)
    )
  )
}

# ── Deforestation infrastructure ──────────────────────────────────────────────
DEFOR_CEIL    <- 310   # ±310 (1000 ha) — symmetric with LAND_BREAKS upper bound
DEFOR_PERIODS <- list(
  "2000 → 2020" = c(start = 2000, end = 2020),
  "2000 → 2025" = c(start = 2000, end = 2025),
  "2000 → 2030" = c(start = 2000, end = 2030),
  "2000 → 2040" = c(start = 2000, end = 2040),
  "2000 → 2050" = c(start = 2000, end = 2050),
  "2020 → 2040" = c(start = 2020, end = 2040),
  "2020 → 2050" = c(start = 2020, end = 2050)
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

  tmp <- open_map_png(file)
  on.exit(close_map_png(tmp, file))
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
    function() generate_defor_png(file.path(map_dir(scen), scen, "deforestation", file_names[i]),
                                  scen, pr, STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(scen, "deforestation", file_names, gen_calls, "Deforestation",
                   detail_labels = periods)
}

static_defor_img <- function(scen, period_label) {
  p <- DEFOR_PERIODS[[period_label]]
  static_map_tag(scen, "deforestation", paste0(scen, "_Deforestation_", p["start"], "-", p["end"], ".png"))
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
    scenario_switches_ui("df", mz_scenarios),
    conditionalPanel(condition = "input.df_interactive", map_layer_switches_ui("df")),
    aux_maps_teaser_ui()
  )
}

# ── Deforestation server ──────────────────────────────────────────────────────
# See the matching comment in make_maps_server — any subset of mz_scenarios
# can be shown at once, so every output/downloadHandler is generated once
# per scenario via lapply, gated by that scenario's own Scenarios switch.
make_defor_server <- function(input, output, session) {
  observe_year_timeline(input, session, "df", field = "period", choices = names(DEFOR_PERIODS))
  period_r   <- reactive(DEFOR_PERIODS[[input$df_period]])
  overlays_r <- reactive(get_map_layers_r(input, "df"))
  # Required alongside suspendWhenHidden = FALSE below — see that comment.
  active_r   <- reactive(identical(input$main_nav, "df"))

  # Just the *initial* height, painted before the page has laid out — the
  # resizeMapFrames() JS in tags$head() immediately measures the real
  # available space and corrects it exactly (see the comment there for why a
  # guessed px offset alone isn't reliable enough here).
  MAP_H <- "calc(100vh - 150px)"

  lapply(mz_scenarios, function(s) {
    sid  <- make.names(s)
    on_r <- reactive(isTRUE(input[[paste0("df_scen_", sid)]]))

    output[[paste0("df_img_", sid)]] <- renderUI({
      req(on_r(), active_r())
      if (isTRUE(input$df_interactive)) {
        leafletOutput(paste0("df_map_", sid), height = MAP_H)
      } else {
        if (!ensure_defor_maps_ready(s)) return(maps_pending_ui(s))
        static_defor_img(s, input$df_period)
      }
    })

    output[[paste0("df_map_", sid)]] <- renderLeaflet({
      # See the matching comment in make_maps_server — without this,
      # suspendWhenHidden = FALSE lets this run even in static mode, where
      # it's never actually displayed.
      req(on_r(), active_r(), isTRUE(input$df_interactive))
      p <- period_r()
      make_defor_leaflet_map(s, p["start"], p["end"], overlays_r())
    })

    # See the matching comment in make_maps_server (both for
    # suspendWhenHidden and why req(active_r()) is required alongside it).
    outputOptions(output, paste0("df_img_", sid), suspendWhenHidden = FALSE)
    outputOptions(output, paste0("df_map_", sid), suspendWhenHidden = FALSE)

    output[[paste0("df_dl_", sid)]] <- downloadHandler(
      filename = function() {
        p <- period_r()
        paste0(s, "_Deforestation_", p["start"], "-", p["end"], ".png")
      },
      content = function(file) tryCatch(
        generate_defor_png(file, s, period_r(), overlays_r()),
        error = function(e) message("df_dl_", sid, " error: ", e$message)
      )
    )
  })
}

# ── Crop Maps infrastructure ──────────────────────────────────────────────────
# Map-only crop list — Soybean/Maize/Sugarcane's rainfed/irrigated codes used
# to be derived from crops_cfg (which also drives the Crops CHART tab, via
# area_df/prod_df/hist_source pointing at report.rds/histdatabrazil.csv
# series), but Rice/Beans/Cassava were added map-only, per user request
# ("área dos mapas" specifically) — crops_cfg would need area_df/prod_df
# report series and historical data that don't exist for these 3, so
# crop_map_cfg is now its own independent list instead of being lapply-derived
# from crops_cfg. Order is deliberate (Rice, Beans, Cassava appended after
# the original 3, in that order) — this list's order is what
# crop_maps_sidebar_ui()'s Crop dropdown shows (`choices = names(crop_map_cfg)`).
# Codes verified against cell.croparea_0.5_share.mz's actual layer names
# (rice_pro/puls_pro/cassav_sp all present) and confirmed no single crop's
# own cell values approach the 309,000 ha/cell cap (unlike Cropland's 5-class
# sum) — see build_ibge_crops.R's cap-check comment for the equivalent IBGE
# check. "Beans" = MAgPIE's puls_pro (pulses; dominated by feijão in Brazil),
# "Cassava" = MAgPIE's cassav_sp (also includes sweet potato upstream, but
# cassava dominates in Brazil) — closest available MAgPIE codes, not exact
# 1:1 crop matches.
crop_map_cfg <- list(
  "Soybean"   = list(rainfed = "soybean.rainfed",  irrigated = "soybean.irrigated",  palette = "Reds"),
  "Maize"     = list(rainfed = "maiz.rainfed",      irrigated = "maiz.irrigated",      palette = "Reds"),
  "Sugarcane" = list(rainfed = "sugr_cane.rainfed", irrigated = "sugr_cane.irrigated", palette = "Reds"),
  "Rice"      = list(rainfed = "rice_pro.rainfed",  irrigated = "rice_pro.irrigated",  palette = "Reds"),
  "Beans"     = list(rainfed = "puls_pro.rainfed",  irrigated = "puls_pro.irrigated",  palette = "Reds"),
  "Cassava"   = list(rainfed = "cassav_sp.rainfed", irrigated = "cassav_sp.irrigated", palette = "Reds")
)

mz_crop_scenarios <- available_scenarios[sapply(available_scenarios, function(s)
  file.exists(file.path(SOURCE_OUTPUT_DIR, s, "cell.land_0.5.mz")) &&
  file.exists(file.path(SOURCE_OUTPUT_DIR, s, "cell.croparea_0.5_share.mz")))]

.crop_share_cache <- new.env(parent = emptyenv())

load_crop_share_raster <- function(folder) {
  key <- make.names(folder)
  if (exists(key, envir = .crop_share_cache)) return(get(key, envir = .crop_share_cache))
  mz_path <- file.path(SOURCE_OUTPUT_DIR, folder, "cell.croparea_0.5_share.mz")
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

# IBGE historical crop-area layer (Soybean/Maize/Sugarcane), see
# build_ibge_crops.R — same "y{year}..{code}" layer-naming trick as the
# Cropland layer (see IBGE_LAND_RDS above), a magclass object built directly
# from IBGE per-crop planted area (already in ha, already classified into
# MAgPIE crop codes upstream — see mapping_crops_total.csv in the source
# project), so no share x land-total combination is needed here the way
# load_crop_area_raster() needs for scenario data. Unlike the Cropland
# layer, ALL 3 selectable crops have IBGE data (no "wrong class" case), so
# only a year-availability guard is needed downstream, not a class one.
IBGE_CROP_RDS <- "data/rds/ibgeCropAreaLand.rds"
.ibge_crop_cache <- new.env(parent = emptyenv())

load_ibge_crop_raster <- function() read_cell_csv_raster(IBGE_CROP_RDS, .ibge_crop_cache, IBGE_SCEN)

ibge_crop_years <- function() {
  r <- load_ibge_crop_raster()
  if (is.null(r)) return(character(0))
  unique(sub("^y([0-9]+)\\.\\..*$", "\\1", names(r)))
}

# map_stage_ui()'s `extra` entry for the IBGE slot on the Crop Maps tab — see
# mp_ibge_extra's comment above for the general pattern. No class/crop check
# needed in the condition here (unlike mp_ibge_extra's "input.mp_class ==
# 'Cropland'"), since all 3 selectable crops have IBGE data.
cm_ibge_extra <- list(list(
  sid = "IBGE", switch_id = "cm_hist_ibge",
  dl_condition = sprintf(
    "[%s].indexOf(input.cm_year) > -1",
    paste0("'", ibge_crop_years(), "'", collapse = ",")
  )
))

# Years available for one Crop Maps crop's MapBiomas layer — empty for the 3
# crops with no MAPBIOMAS_CROP_MATCH entry (Maize/Beans/Cassava), reusing
# mapbiomas_years_for_class() (same helper Land Use Maps' MapBiomas layer
# uses) for the 3 that do have one.
mapbiomas_crop_years <- function(crop_name) {
  mb_class <- unname(MAPBIOMAS_CROP_MATCH[crop_name])
  if (is.na(mb_class)) return(character(0))
  mapbiomas_years_for_class(mb_class)
}

# Same idea as mapbiomas_years_json() (Land Use Maps), but keyed by Crop
# Maps' own crop names — injected as window.MAPBIOMAS_CROP_YEARS.
mapbiomas_crop_years_json <- function() {
  pairs <- vapply(names(crop_map_cfg), function(cr) {
    yrs <- mapbiomas_crop_years(cr)
    sprintf('"%s":[%s]', gsub('"', '\\\\"', cr, fixed = TRUE),
            paste0('"', yrs, '"', collapse = ","))
  }, character(1))
  paste0("{", paste(pairs, collapse = ","), "}")
}

# map_stage_ui()'s `extra` entry for the MapBiomas slot on Crop Maps — same
# per-crop JS lookup pattern as mp_mapbiomas_extra (Land Use Maps), reading
# window.MAPBIOMAS_CROP_YEARS instead of window.MAPBIOMAS_YEARS. For
# Maize/Beans/Cassava, window.MAPBIOMAS_CROP_YEARS[crop] is an empty array
# (not undefined) — still falsy-safe here since [].indexOf(...) is always
# -1, so the button stays correctly hidden without needing a separate
# "is this crop mapped at all" check in the condition.
cm_mapbiomas_extra <- list(list(
  sid = "MAPBIOMAS", switch_id = "cm_hist_mapbiomas",
  dl_condition = paste0(
    "window.MAPBIOMAS_CROP_YEARS[input.cm_crop] && ",
    "window.MAPBIOMAS_CROP_YEARS[input.cm_crop].indexOf(input.cm_year) > -1"
  )
))

# Dispatches to the IBGE crop raster when folder == IBGE_SCEN — the base crop
# code (e.g. "soybean") is recovered from crop_map_cfg's rainfed code by
# stripping the ".rainfed" suffix, since load_crop_area_raster_any() is only
# ever called with a real crop_name (its callers already have crop_map_cfg
# looked up), unlike load_land_raster_any() which is generic across all 6
# land classes.
load_crop_area_raster_any <- function(folder, crop_name, rainfed_code, irrigated_code, year) {
  if (identical(folder, IBGE_SCEN)) {
    r_ibge <- load_ibge_crop_raster()
    if (is.null(r_ibge)) return(NULL)
    code <- sub("\\.rainfed$", "", rainfed_code)
    lyr  <- paste0("y", year, "..", code)
    if (!land_layer_available(r_ibge, lyr)) return(NULL)
    return(r_ibge[[lyr]])
  }
  if (identical(folder, MAPBIOMAS_SCEN)) {
    mb_class <- unname(MAPBIOMAS_CROP_MATCH[crop_name])
    if (is.na(mb_class)) return(NULL)
    r_mb <- load_mapbiomas_raster()
    if (is.null(r_mb)) return(NULL)
    lyr <- paste0("y", year, "..", mb_class)
    if (!land_layer_available(r_mb, lyr)) return(NULL)
    return(r_mb[[lyr]])
  }
  load_crop_area_raster(folder, rainfed_code, irrigated_code, year)
}

generate_crop_png <- function(file, scen, crop_name, year, active_overlays) {
  cfg    <- crop_map_cfg[[crop_name]]
  r_area <- load_crop_area_raster_any(scen, crop_name, cfg$rainfed, cfg$irrigated, year)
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

  tmp <- open_map_png(file)
  on.exit(close_map_png(tmp, file))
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
    mtext(map_title_text(paste0(crop_name, " Area"), year, scen),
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
    function() generate_crop_png(file.path(map_dir(scen), scen, "crop", file_names[i]),
                                 scen, cr, yr, STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(scen, "crop", file_names, gen_calls, "Crop",
                   detail_labels = paste(combos$crop, combos$year))
}

# IBGE-specific version of ensure_crop_maps_ready() — mirrors
# ensure_ibge_maps_ready()'s reasoning: only targets years IBGE actually has
# (all 3 crops are always covered, unlike the Cropland layer's class
# restriction), avoiding the "always missing, regenerates every render" trap
# a full LAND_MAP_YEARS sweep would hit for out-of-range years.
ensure_ibge_crop_maps_ready <- function() {
  yrs <- intersect(LAND_MAP_YEARS, ibge_crop_years())
  if (length(yrs) == 0) return(invisible(TRUE))
  combos <- expand.grid(crop = names(crop_map_cfg), year = yrs, stringsAsFactors = FALSE)
  file_names <- paste0(IBGE_SCEN, "_", combos$crop, "_Area_", combos$year, ".png")
  gen_calls <- lapply(seq_len(nrow(combos)), function(i) {
    cr <- combos$crop[i]; yr <- combos$year[i]
    function() generate_crop_png(file.path(map_dir(IBGE_SCEN), IBGE_SCEN, "crop", file_names[i]),
                                 IBGE_SCEN, cr, yr, STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(IBGE_SCEN, "crop", file_names, gen_calls, "IBGE Historical Crops",
                   detail_labels = paste("IBGE", combos$crop, combos$year))
}

# MapBiomas-specific version — only the 3 crops with a MAPBIOMAS_CROP_MATCH
# entry (Soybean/Rice/Sugarcane) x whichever years each of those actually
# has (per land_layer_available()), same reasoning as
# ensure_mapbiomas_maps_ready() (Land Use Maps) for why a blanket sweep over
# all 6 crops x LAND_MAP_YEARS would hit the "always missing" trap for
# Maize/Beans/Cassava.
ensure_mapbiomas_crop_maps_ready <- function() {
  r <- load_mapbiomas_raster()
  if (is.null(r)) return(invisible(TRUE))
  mapped_crops <- names(MAPBIOMAS_CROP_MATCH)
  combos <- expand.grid(crop = mapped_crops, yr = LAND_MAP_YEARS, stringsAsFactors = FALSE)
  avail  <- mapply(function(cr, yr)
    land_layer_available(r, paste0("y", yr, "..", MAPBIOMAS_CROP_MATCH[[cr]])),
    combos$crop, combos$yr)
  combos <- combos[avail, ]
  file_names <- paste0(MAPBIOMAS_SCEN, "_", combos$crop, "_Area_", combos$yr, ".png")
  gen_calls <- lapply(seq_len(nrow(combos)), function(i) {
    cr <- combos$crop[i]; yr <- combos$yr[i]
    function() generate_crop_png(file.path(map_dir(MAPBIOMAS_SCEN), MAPBIOMAS_SCEN, "crop", file_names[i]),
                                 MAPBIOMAS_SCEN, cr, yr, STATIC_MAP_OVERLAYS)
  })
  ensure_maps_ready(MAPBIOMAS_SCEN, "crop", file_names, gen_calls, "Mapbiomas C10 Crops",
                   detail_labels = paste("Mapbiomas", combos$crop, combos$yr))
}

static_crop_img <- function(scen, crop_name, yr) {
  static_map_tag(scen, "crop", paste0(scen, "_", crop_name, "_Area_", yr, ".png"))
}

make_crop_leaflet_map <- function(folder, crop_name, year,
                                  visible_overlays = MAP_OVERLAY_GROUPS) {
  cfg    <- crop_map_cfg[[crop_name]]
  r_area <- load_crop_area_raster_any(folder, crop_name, cfg$rainfed, cfg$irrigated, year)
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
                             folder, " ", map_year_label_html(folder, year), "</b>"), position = "topright")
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
    scenario_switches_ui("cm", mz_crop_scenarios),
    selectInput("cm_crop", "Crop",
                choices  = names(crop_map_cfg),
                selected = "Soybean"),
    conditionalPanel(condition = "input.cm_interactive", map_layer_switches_ui("cm")),
    hist_data_switches_ui("cm", list(
      list(key = "ibge", label = "IBGE (Crops)"),
      list(key = "mapbiomas", label = "Mapbiomas C10")
    ))
  )
}

# ── Crop Maps server ──────────────────────────────────────────────────────────
# See the matching comment in make_maps_server — any subset of
# mz_crop_scenarios can be shown at once, so every output/downloadHandler is
# generated once per scenario via lapply, gated by that scenario's own
# Scenarios switch.
make_crop_maps_server <- function(input, output, session) {
  observe_year_timeline(input, session, "cm")
  crop_r     <- reactive(input$cm_crop)
  year_r     <- reactive(input$cm_year)
  overlays_r <- reactive(get_map_layers_r(input, "cm"))
  # Required alongside suspendWhenHidden = FALSE below — see that comment.
  active_r   <- reactive(identical(input$main_nav, "cm"))

  # Just the *initial* height, painted before the page has laid out — the
  # resizeMapFrames() JS in tags$head() immediately measures the real
  # available space and corrects it exactly (see the comment there for why a
  # guessed px offset alone isn't reliable enough here).
  MAP_H <- "calc(100vh - 150px)"

  lapply(mz_crop_scenarios, function(s) {
    sid  <- make.names(s)
    on_r <- reactive(isTRUE(input[[paste0("cm_scen_", sid)]]))

    output[[paste0("cm_img_", sid)]] <- renderUI({
      req(on_r(), active_r())
      if (isTRUE(input$cm_interactive)) {
        leafletOutput(paste0("cm_map_", sid), height = MAP_H)
      } else {
        if (!ensure_crop_maps_ready(s)) return(maps_pending_ui(s))
        static_crop_img(s, crop_r(), year_r())
      }
    })

    output[[paste0("cm_map_", sid)]] <- renderLeaflet({
      # See the matching comment in make_maps_server — without this,
      # suspendWhenHidden = FALSE lets this run even in static mode, where
      # it's never actually displayed.
      req(on_r(), active_r(), isTRUE(input$cm_interactive))
      make_crop_leaflet_map(s, crop_r(), year_r(), overlays_r())
    })

    # See the matching comment in make_maps_server (both for
    # suspendWhenHidden and why req(active_r()) is required alongside it).
    outputOptions(output, paste0("cm_img_", sid), suspendWhenHidden = FALSE)
    outputOptions(output, paste0("cm_map_", sid), suspendWhenHidden = FALSE)

    output[[paste0("cm_dl_", sid)]] <- downloadHandler(
      filename = function() paste0(s, "_", crop_r(), "_Area_", year_r(), ".png"),
      content  = function(file) tryCatch(
        generate_crop_png(file, s, crop_r(), year_r(), overlays_r()),
        error = function(e) message("cm_dl_", sid, " error: ", e$message)
      )
    )
  })

  # IBGE historical crop-area layer (see ibge_switch_ui(), map_stage_ui()'s
  # `extra` slot, load_ibge_crop_raster()) — mirrors the IBGE block in
  # make_maps_server, but with no class/crop guard (all 3 selectable crops
  # have IBGE data), only a year guard. Deliberately not wired into
  # TAB_SCENARIO_SETS/sync_shared_scenarios, same reasoning as the Land Use
  # Maps IBGE switch.
  cm_ibge_on_r <- reactive(isTRUE(input$cm_hist_ibge))

  output$cm_img_IBGE <- renderUI({
    req(cm_ibge_on_r(), active_r())
    if (!(year_r() %in% ibge_crop_years())) {
      return(div(class = "aux-maps-soon",
                 paste0("IBGE historical data isn't available for ", year_r(), ".")))
    }
    if (isTRUE(input$cm_interactive)) {
      leafletOutput("cm_map_IBGE", height = MAP_H)
    } else {
      ensure_ibge_crop_maps_ready()
      static_crop_img(IBGE_SCEN, crop_r(), year_r())
    }
  })

  output$cm_map_IBGE <- renderLeaflet({
    req(cm_ibge_on_r(), active_r(), isTRUE(input$cm_interactive))
    make_crop_leaflet_map(IBGE_SCEN, crop_r(), year_r(), overlays_r())
  })

  outputOptions(output, "cm_img_IBGE", suspendWhenHidden = FALSE)
  outputOptions(output, "cm_map_IBGE", suspendWhenHidden = FALSE)

  output$cm_dl_IBGE <- downloadHandler(
    filename = function() paste0("IBGE_", crop_r(), "_Area_", year_r(), ".png"),
    content  = function(file) tryCatch(
      generate_crop_png(file, IBGE_SCEN, crop_r(), year_r(), overlays_r()),
      error = function(e) message("cm_dl_IBGE error: ", e$message)
    )
  )

  # MapBiomas C10 historical layer (Soybean/Rice/Sugarcane only — see
  # MAPBIOMAS_CROP_MATCH) — same "fixed layer, not a scenario" reasoning as
  # the IBGE block above.
  cm_mapbiomas_on_r <- reactive(isTRUE(input$cm_hist_mapbiomas))

  output$cm_img_MAPBIOMAS <- renderUI({
    req(cm_mapbiomas_on_r(), active_r())
    cr <- crop_r()
    req(cr)
    if (!(year_r() %in% mapbiomas_crop_years(cr))) {
      return(div(class = "aux-maps-soon",
                 paste0("Mapbiomas C10 data isn't available for ", cr, " / ", year_r(), ".")))
    }
    if (isTRUE(input$cm_interactive)) {
      leafletOutput("cm_map_MAPBIOMAS", height = MAP_H)
    } else {
      ensure_mapbiomas_crop_maps_ready()
      static_crop_img(MAPBIOMAS_SCEN, cr, year_r())
    }
  })

  output$cm_map_MAPBIOMAS <- renderLeaflet({
    req(cm_mapbiomas_on_r(), active_r(), isTRUE(input$cm_interactive))
    make_crop_leaflet_map(MAPBIOMAS_SCEN, crop_r(), year_r(), overlays_r())
  })

  outputOptions(output, "cm_img_MAPBIOMAS", suspendWhenHidden = FALSE)
  outputOptions(output, "cm_map_MAPBIOMAS", suspendWhenHidden = FALSE)

  output$cm_dl_MAPBIOMAS <- downloadHandler(
    filename = function() paste0(MAPBIOMAS_SCEN, "_", crop_r(), "_Area_", year_r(), ".png"),
    content  = function(file) tryCatch(
      generate_crop_png(file, MAPBIOMAS_SCEN, crop_r(), year_r(), overlays_r()),
      error = function(e) message("cm_dl_MAPBIOMAS error: ", e$message)
    )
  )
}

# ── Serve images ──────────────────────────────────────────────────────────────
addResourcePath("images", normalizePath("data/images", mustWork = FALSE))
# addResourcePath() requires the directory to already exist — on a first-ever
# run (fresh clone, nothing generated yet) "maps/" doesn't exist and this
# throws "Couldn't normalize path in addResourcePath" at startup.
dir.create("maps", showWarnings = FALSE)
addResourcePath("maps", normalizePath("maps", mustWork = FALSE))
if (!identical(SOURCE_MAPS_URL, "maps")) {
  dir.create(SOURCE_MAPS_DIR, showWarnings = FALSE, recursive = TRUE)
  addResourcePath(SOURCE_MAPS_URL, normalizePath(SOURCE_MAPS_DIR, mustWork = FALSE))
}

# "Data source" menu in the title row — only when 00_data_sources.R found more
# than one source. A plain <select> (not a Shiny input): picking a source
# reloads the page with ?source=<id>, which is what loads that source's data.
# tagFunction: built each time the page is served, because 00_data_sources.R
# updates DATA_SOURCES as users add runs. One heading per user.
data_source_menu <- function() {
  if (is.null(DATA_SOURCES)) return(NULL)
  htmltools::tagFunction(function() {
    if (nrow(DATA_SOURCES) < 2) return(NULL)
    option <- function(i) {
      n <- DATA_SOURCES$runs[i]
      tags$option(value = DATA_SOURCES$id[i], selected = if (DATA_SOURCES$id[i] == SOURCE_ID) NA,
                  paste0(DATA_SOURCES$folder[i], " (", n, if (n == 1) " run)" else " runs)"))
    }
    tags$div(class = "data-source-menu",
      tags$label(`for` = "data_source_select", "Data source"),
      tags$select(
        id = "data_source_select", class = "form-select form-select-sm",
        # Inline handlers resolve names against `document` first, so a bare
        # `URL` here would be document.URL (a string) — hence window.location.
        onchange = "window.location.search = '?source=' + encodeURIComponent(this.value);",
        lapply(unique(DATA_SOURCES$group), function(g)
          tags$optgroup(label = g, lapply(which(DATA_SOURCES$group == g), option)))
      ),
      tags$span(class = "data-source-user", DATA_SOURCES$group[DATA_SOURCES$id == SOURCE_ID])
    )
  })
}

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_navbar(
  id           = "main_nav",
  # Title row: logos and title, Data source menu, version at the right end.
  # The tabs are in the row below.
  title        = tagList(
    tags$span(class = "app-title",
      tags$img(src = "images/ipeaLogo.png", class = "app-logo app-logo-ipea", alt = "Ipea"),
      tags$img(src = "images/magpieLogo.png", class = "app-logo app-logo-magpie", alt = "MAgPIE"),
      APP_TITLE),
    data_source_menu(),
    tags$span(class = "app-version", APP_VERSION)),
  window_title = APP_TITLE,
  header = tags$head(
    tags$link(rel = "icon", type = "image/svg+xml", href = "images/favicon.svg"),
    # Same fonts as the Atlas Econômico, loaded without holding up the page
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = ""),
    tags$link(rel = "stylesheet", media = "print", onload = "this.media='all'",
              href = paste0("https://fonts.googleapis.com/css2?family=Public+Sans:ital,wght@0,400;0,600;0,700;0,800;1,400",
                            "&family=Raleway:wght@700;800&display=swap")),
    # Any number of scenarios can be shown at once in the 3 map tabs (see
    # map_stage_ui()) — every scenario gets a pre-rendered .map-slot, and
    # this JS is what decides, live, (a) which ones are currently visible
    # (reading each slot's own Scenarios switch checkbox directly — there's
    # no conditionalPanel involved, see map_stage_ui()'s comment for why),
    # (b) an N-item grid (rows x cols close to square, via ceil(sqrt(n))) so
    # any number of maps still fits the row, and (c) each visible map/image's
    # own size within its grid cell — all computed from real measurements,
    # not a guessed `calc(100vh - Npx)` offset. A fixed px offset can't be
    # exact (depends on the navbar's actual wrapped height — this app's
    # navbar renders as 2 rows via custom flex CSS — the timeline row's
    # height, font/zoom settings, etc.) — two rounds of guessing a bigger
    # leaflet offset (120px, then 150px) still overflowed, and the static
    # <img>'s `max-height` had the exact same bug hiding in the 1-scenario
    # case (width-constrained normally, so it rarely hit its own budget,
    # until a full-width single map made it height-constrained instead).
    #
    # layoutMapGrid() does (a) and (b): for every `.map-stage-row`, reads
    # `data-scen-input` off each `.map-slot` to check that scenario's switch
    # (`document.getElementById(id).checked`), shows/hides the slot to match,
    # then sets `grid-template-columns`/`rows` to an N-based near-square grid
    # and gives every visible slot an explicit pixel height so the whole grid
    # exactly fills `window.innerHeight - (row's own top) - margin`, however
    # many rows that ends up being.
    #
    # resizeMapFrames() does (c) using each slot's now-known height as the
    # size budget (instead of the raw viewport, like the pre-multi-scenario
    # version of this function did): for leaflet widgets, sets `el.style.
    # height` to the slot's height and calls Leaflet's own
    # `map.invalidateSize()` (the R `leaflet` package has no
    # `invalidateSize()` proxy method, so this has to reach Leaflet's JS
    # object directly via `HTMLWidgets.find(...).getMap()`); for static
    # `<img>`s, sets `el.style.maxHeight` (not a forced `height` — the image
    # should still be free to come out shorter than that when it's width-,
    # not height-, constrained) to the same value. `MAP_H` (leaflet, in each
    # map server function) and `.static-map-img`'s CSS `max-height` are both
    # still set — they're just the *initial* paint value before this JS runs
    # and corrects it exactly.
    #
    # Triggers: window resize, every Shiny `shiny:value` event (fires
    # whenever any output re-renders — covers a newly-rendered map's first
    # paint), `shiny:connected` for the very first layout, and `change` on
    # any Scenarios switch checkbox (`.scen-group input[type=checkbox]` —
    # exists on all 7 tab sidebars, chart tabs included; harmless there since
    # `layoutMapGrid()` only ever touches `.map-stage-row` elements, which
    # only exist on the 3 map tabs). The `change` listener is what makes
    # toggling a scenario re-flow the grid immediately, before the
    # newly-shown map has even finished rendering server-side.
    tags$script(HTML("
      function layoutMapGrid() {
        document.querySelectorAll('.map-stage-row').forEach(function(row) {
          // Scenario switches are synced across ALL 3 map tabs (see
          // sync_shared_scenarios), so the 2 INACTIVE map tabs' rows also
          // have visible.length > 0 — without this early exit, every trigger
          // (window resize, every Shiny output re-render, every scenario
          // toggle) did full grid-layout work, including a layout-forcing
          // getBoundingClientRect() call, for all 3 tabs' rows every time,
          // not just the one actually on screen. offsetParent is null for
          // any element inside a display:none ancestor (i.e. an inactive
          // bslib nav_panel tab-pane) — skip immediately, before touching
          // any slot or doing any layout-forcing read, for such a row.
          if (row.offsetParent === null) return;
          var slots = Array.prototype.filter.call(row.children, function(el) {
            return el.classList.contains('map-slot');
          });
          var visible = [];
          slots.forEach(function(slot) {
            var cb = document.getElementById(slot.getAttribute('data-scen-input'));
            var on = cb ? cb.checked : false;
            slot.style.display = on ? '' : 'none';
            if (on) visible.push(slot);
          });
          if (visible.length === 0) return;
          var n = visible.length;
          // n===3 is a special case: ceil(sqrt(3))=2 cols would give a 2x2
          // grid with an empty 4th cell (2 on top, 1 alone on the bottom) —
          // 3 side by side in a single row reads better and was requested
          // explicitly. n=1/2 already come out side-by-side naturally, and
          // n>=4 keeps the near-square ceil(sqrt(n)) grid as-is (not part of
          // this request).
          var cols = (n === 3) ? 3 : Math.max(1, Math.ceil(Math.sqrt(n)));
          var rows = Math.max(1, Math.ceil(n / cols));
          var gap = 12;
          row.style.gridTemplateColumns = 'repeat(' + cols + ', minmax(0, 1fr))';
          row.style.gridTemplateRows = 'repeat(' + rows + ', minmax(0, 1fr))';
          var top = row.getBoundingClientRect().top;
          var availH = window.innerHeight - top - 12;
          var cellH = Math.max(100, (availH - gap * (rows - 1)) / rows);
          row.style.height = (rows * cellH + (rows - 1) * gap) + 'px';
          visible.forEach(function(slot) { slot.style.height = cellH + 'px'; });
        });
      }
      function resizeMapFrames() {
        layoutMapGrid();
        document.querySelectorAll('.map-frame .leaflet.html-widget').forEach(function(el) {
          // el.style.display / slot.style.display only reflect whether that
          // SCENARIO's switch is off — a scenario can be ON while its whole
          // TAB is inactive (scenario selection is synced across all 3 map
          // tabs), so that check alone doesn't catch (and skip) an inactive
          // tab's content. offsetParent is null through a display:none
          // ancestor, so it does — check it FIRST, before the layout-forcing
          // slot.clientHeight read below, so hidden-tab elements cost one
          // cheap read instead of a full clientHeight measurement each.
          if (el.offsetParent === null) return;
          var slot = el.closest('.map-slot');
          if (!slot || slot.style.display === 'none') return;
          var h = slot.clientHeight - 12;
          if (h > 80) el.style.height = h + 'px';
          var widget = HTMLWidgets.find('#' + el.id);
          if (widget && widget.getMap) {
            var map = widget.getMap();
            if (map) map.invalidateSize();
          }
        });
        document.querySelectorAll('.map-frame .static-map-img').forEach(function(el) {
          if (el.offsetParent === null) return;
          var slot = el.closest('.map-slot');
          if (!slot || slot.style.display === 'none') return;
          var h = slot.clientHeight - 12;
          if (h > 80) el.style.maxHeight = h + 'px';
        });
      }
      // Debounced: a single year/scenario/class change typically fires
      // shiny:value once per affected output (e.g. once per scenario shown),
      // each independently scheduling a resize — without collapsing those
      // into one pass, N visible scenarios meant N full (layout-forcing)
      // passes back to back for what the user experiences as one action.
      var _resizeTimer = null;
      function scheduleResizeMapFrames() {
        if (_resizeTimer) clearTimeout(_resizeTimer);
        _resizeTimer = setTimeout(function() { _resizeTimer = null; resizeMapFrames(); }, 30);
      }
      window.addEventListener('resize', scheduleResizeMapFrames);
      $(document).on('shiny:value', scheduleResizeMapFrames);
      $(document).on('shiny:connected', function(ev) { setTimeout(resizeMapFrames, 200); });
      $(document).on('change', '.scen-group input[type=checkbox]', scheduleResizeMapFrames);

      // Icon-only Chart type dropdown (chart_type_ui()) — the real Shiny
      // input is a hidden radioButtons() (see that function's comment for
      // why); this just keeps the visible dropdown toggle/menu in sync with
      // it. Every chart_type_ui() instance is part of the STATIC sidebar UI
      // (never (re)created via renderUI), so a single one-time binding on
      // shiny:connected is enough — no need to re-bind on later DOM changes
      // the way the map grid JS does.
      $(document).on('shiny:connected', function() {
        document.querySelectorAll('.chart-type-dropdown').forEach(function(dd) {
          var fullId = dd.getAttribute('data-chart-id');
          var toggle = dd.querySelector('.chart-type-toggle');
          dd.querySelectorAll('.chart-type-item').forEach(function(item) {
            item.addEventListener('click', function(e) {
              e.preventDefault();
              var val   = item.getAttribute('data-value');
              var icon  = item.getAttribute('data-icon');
              var radio = dd.querySelector('input[name=\"' + fullId + '\"][value=\"' + val + '\"]');
              if (radio) { radio.checked = true; $(radio).trigger('change'); }
              toggle.innerHTML = '<i class=\"fas fa-' + icon + '\"></i>';
              dd.querySelectorAll('.chart-type-item').forEach(function(i2) { i2.classList.remove('active'); });
              item.classList.add('active');
            });
          });
        });

        // Land Use Change tab — Chord diagrams: chorddiag draws each group
        // name as a single-line SVG text element with no wrap support at
        // all (see its own chorddiag.js — plain .text(d.label)), so a long
        // name like 'Secondary Forest' gets clipped against the plot edge.
        // A first fix via htmlwidgets::onRender() worked on the INITIAL
        // render but not after: chorddiag's own resize() method (fired
        // whenever the widget's container changes size — e.g. toggling one
        // more scenario re-renders the whole luc_grid with a different
        // chord_h) calls its internal renderValue() DIRECTLY
        // (this.renderValue(...)), bypassing htmlwidgets' normal
        // render-complete dispatch that onRender's hook relies on —
        // confirmed in chorddiag.js: resize() wipes the SVG
        // (svgContainer.selectAll('*').remove()) and rebuilds plain
        // single-line text again, with no way for an onRender hook to run.
        // A MutationObserver sidesteps this entirely by reacting to the
        // actual DOM change (a fresh plain-text element appearing under
        // g.names) instead of a render-lifecycle hook chorddiag's resize
        // path doesn't go through — it fires no matter which code path
        // produced the new text, is idempotent (skips an element that
        // already has a tspan child, so it can't loop on its own mutations
        // or double-wrap), and only needs to be set up once here (inside
        // this same shiny:connected handler, so document.body is
        // guaranteed to exist) since it watches the whole page from then on.
        // De-rotation: chorddiag positions each label's parent <g> with
        // rotate(angle-90) translate(r, 0) (angle/r come from the datum
        // D3 already bound to that <g> — {angle, handside, label, padding},
        // see chorddiag.js's groupLabels()), which is a polar-coordinates
        // trick that also rotates the label text to follow the arc
        // tangentially. We want the SAME position but no rotation, so the
        // wrapped 2-line label stays upright and readable everywhere on the
        // circle (and, per user request, doesn't crowd a neighbour as
        // badly near the top/bottom, where tangential text points almost
        // straight up/down): read r back out of the existing transform,
        // recompute the equivalent Cartesian (x, y) from the datum's own
        // angle, and replace the transform with a plain translate — no
        // rotate at all. The inner <text>'s own conditional rotate(180)
        // (chorddiag's fix for upside-down text on the left half, only
        // needed because of the arc rotation) is cleared for the same
        // reason. text-anchor ('start'/'end' by handside, set once at
        // creation and left alone here) still points the right way after
        // de-rotating, since handside already tracks which side of the
        // circle the label is on. Guarded by data-derotated so re-running
        // this (the observer fires on every fresh render) doesn't
        // re-derive from an already-rewritten transform.
        function wrapChordLabel(textEl) {
          var g = textEl.parentNode;
          if (g && !g.getAttribute('data-derotated')) {
            var datum = d3.select(g).datum();
            var m = /translate\\(\\s*([-\\d.]+)/.exec(g.getAttribute('transform') || '');
            if (datum && m) {
              var r   = parseFloat(m[1]);
              var phi = datum.angle - Math.PI / 2;
              g.setAttribute('transform', 'translate(' + (r * Math.cos(phi)) + ',' + (r * Math.sin(phi)) + ')');
              g.setAttribute('data-derotated', '1');
            }
            d3.select(textEl).attr('transform', null);
          }
          var text = d3.select(textEl);
          if (!text.select('tspan').empty()) return;
          var words = text.text().split(' ');
          if (words.length < 2) return;
          var bestI = 1, bestDiff = Infinity;
          for (var i = 1; i < words.length; i++) {
            var diff = Math.abs(words.slice(0, i).join(' ').length - words.slice(i).join(' ').length);
            if (diff < bestDiff) { bestDiff = diff; bestI = i; }
          }
          text.text(null);
          text.append('tspan').attr('x', 0).attr('dy', '-0.3em').text(words.slice(0, bestI).join(' '));
          text.append('tspan').attr('x', 0).attr('dy', '1.1em').text(words.slice(bestI).join(' '));
        }
        new MutationObserver(function(mutations) {
          mutations.forEach(function(m) {
            m.addedNodes.forEach(function(node) {
              if (node.nodeType !== 1) return;
              if (node.matches && node.matches('g.names text')) wrapChordLabel(node);
              if (node.querySelectorAll)
                node.querySelectorAll('g.names text').forEach(wrapChordLabel);
            });
          });
        }).observe(document.body, { childList: true, subtree: true });
      });
    ")),
    tags$style(HTML("
      body { font-family: 'Public Sans', Verdana, sans-serif; color: #1f2937; }
      h1, h2, h3, h4, h5 { font-family: Raleway, 'Public Sans', Verdana, sans-serif; font-weight: 800; color: #071d41; }
      strong { color: #071d41; }
      .leaflet-container { font-family: inherit; }
      .chart-title { font: 700 16px Raleway, 'Public Sans', Verdana, sans-serif; color: #071d41; text-align: center; margin-bottom: 4px; }
      /* Header: navy title row, then the tabs on a light bar */
      .navbar                    { background: #f8fafc !important; padding: 0 !important; border-bottom: 1px solid #d1d9e6; }
      .navbar > .container-fluid { display: flex !important; flex-wrap: wrap !important; padding: 0 !important; }
      .navbar-header             { flex: 0 0 100% !important; display: flex; align-items: center; margin: 0;
                                   background: #0c326f; padding: 6px 16px; }
      .navbar-header .navbar-brand { flex: 1 1 auto !important; min-width: 0; margin: 0; padding: 0; color: #fff !important;
                                   display: flex; flex-wrap: wrap; align-items: center; gap: 4px 20px; }
      .navbar-toggle             { color: #fff; border: 1px solid rgba(255,255,255,0.6); }
      .navbar-toggle .icon-bar   { background-color: transparent !important; filter: invert(1); }
      .app-title                 { display: inline-flex; align-items: center; gap: 8px; min-width: 0; white-space: normal; line-height: 1.2;
                                   font: 800 1.2rem/1.2 Raleway, 'Public Sans', Verdana, sans-serif; }
      .app-logo                  { height: 28px; width: auto; background-color: #fff; padding: 2px; }
      .app-logo-ipea             { border-radius: 4px; padding: 3px 5px; }
      .app-logo-magpie           { border-radius: 50%; }
      .app-version               { font-size: 0.8125rem; font-weight: 700; color: #ffcd07; white-space: nowrap; }
      .app-title + .app-version  { margin-left: auto; }
      .data-source-menu          { display: flex; align-items: center; gap: 8px; margin-left: auto; font-size: 0.8125rem; font-weight: 600; min-width: 0; }
      .data-source-menu label    { margin: 0; white-space: nowrap; }
      .data-source-menu select   { width: auto; max-width: 260px; font-size: 0.8125rem; color: #1f2937; background-color: #fff; }
      .data-source-user          { white-space: nowrap; }
      .navbar-collapse           { flex: 0 0 100% !important; padding: 0 8px; }
      .navbar-nav                { flex-direction: row !important; flex-wrap: wrap; gap: 0 2px !important; }
      .navbar .nav-link          { font: 600 15px 'Public Sans', Verdana, sans-serif !important; color: #1351b4 !important;
                                   margin: 0 !important; padding: 11px 10px 8px !important; border-bottom: 4px solid transparent !important; white-space: nowrap; }
      .navbar .nav-link:hover    { color: #071d41 !important; background: #e8eef8; }
      .navbar .nav-link.active   { color: #071d41 !important; border-bottom-color: #1351b4 !important; }
      @media (max-width: 1500px) { .navbar .nav-link { font-size: 14px !important; padding-left: 7px !important; padding-right: 7px !important; } }
      .bslib-sidebar-layout      { --bslib-sidebar-bg: #f1f5fb; }
      /* Phones: menu button beside the title, Data source and version below */
      @media (max-width: 767px) {
        .navbar-header           { position: relative; }
        .navbar-toggle           { position: absolute; top: 6px; right: 12px; }
        .app-title               { padding-right: 60px; font-size: 1.05rem; }
        .data-source-menu        { flex: 0 0 100%; flex-wrap: wrap; margin-left: 0; gap: 4px 8px; }
        .data-source-menu select { flex: 1 1 0; min-width: 0; max-width: none; }
        .data-source-user        { flex: 0 0 100%; }
        .app-version             { margin-left: 0 !important; }
        .modebar                 { display: none !important; }
      }
      .maps-pending              { margin: 40px auto; max-width: 420px; text-align: center; color: #555; font-size: 0.9rem; }
      .app-version               { margin-left: auto; font-size: 0.8rem; font-weight: 400; opacity: 0.95; white-space: nowrap; }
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
      /* aux_maps_teaser_ui() — placeholder 'Coming soon' row, last item in
         all 3 map sidebars. Styled to visibly read as inactive/disabled
         (muted colours, no hover affordance) rather than a real control,
         since it isn't one yet. */
      .aux-maps-group { margin-top: 8px; }
      .aux-maps-soon {
        display: flex; align-items: center; gap: 8px;
        padding: 7px 10px; border-radius: 6px;
        background: #f0f0f0; color: #888; font-size: 0.8rem;
      }
      .aux-maps-soon i { font-size: 0.95rem; }
      /* Same breathing room before Years in the chart tabs (Land Use /
         Emissions / Crops / Livestock) as Layers gets in the map tabs. */
      .years-group { margin-top: 8px; }
      /* Land Use tab's (i) hover tooltip (tab_sidebar_ui show_var_info) —
         shows the underlying report.rds variable name for the selected
         class. Sits inline with the 'Land Use Class' label, replacing the
         selectInput's own built-in label (moved up a row so the icon has
         somewhere to sit next to it). */
      .var-info-label-row { display: flex; align-items: center; gap: 6px; margin-bottom: -4px; }
      .var-info-icon { color: #888; cursor: help; font-size: 0.85rem; }
      .var-info-icon:hover { color: #1351b4; }
      /* This is the only bslib::tooltip() in the app, so styling .tooltip
         globally is safe for now — revisit (scope more narrowly) if a
         second tooltip is ever added elsewhere. Bootstrap 5's tooltip arrow
         reads its colour from --bs-tooltip-bg automatically, so overriding
         just the variables (not .tooltip-inner background directly) keeps
         the arrow matching without a separate rule. */
      .tooltip {
        --bs-tooltip-bg: #dbe8fb;
        --bs-tooltip-color: #000000;
        --bs-tooltip-opacity: 1;
        /* Wide enough for the longest variable string in the app (some
           Emissions/Others entries run ~90 chars) plus the nowrap rule
           below — a narrower max-width let the coloured background clip
           before the (still-unwrapped) text ended, so the last few
           characters spilled outside the box. */
        --bs-tooltip-max-width: 700px;
      }
      .tooltip .tooltip-inner {
        white-space: nowrap;
        font-family: Consolas, 'Courier New', monospace;
        font-size: 0.72rem;
        border: 1px solid #c5d4eb;
      }
      /* chart_type_ui() — icon-only Chart type dropdown (mirrors MapBiomas'
         UI, per user request), replacing the old text-labelled radioButtons
         group. The real Shiny-bound radioButtons is still there (see that
         function's comment) but visually hidden; only the styled toggle
         button + dropdown menu are visible. */
      .chart-type-hidden-radio { display: none; }
      .chart-type-toggle {
        width: 34px; height: 30px; padding: 0; display: inline-flex;
        align-items: center; justify-content: center;
      }
      .chart-type-toggle::after { display: none; }
      .chart-type-dropdown .dropdown-item.active,
      .chart-type-dropdown .dropdown-item:active {
        background-color: #1351b4; color: white;
      }
      .chart-type-dropdown .dropdown-item i { width: 16px; text-align: center; margin-right: 4px; }
      /* Maps tabs — year/period timeline (radioButtons styled as a segmented button-group) */
      #mp_year.shiny-input-container, #cm_year.shiny-input-container,
      #df_period.shiny-input-container { margin-bottom: 0; }
      #mp_prev_year, #mp_next_year, #cm_prev_year, #cm_next_year,
      #df_prev_period, #df_next_period {
        font-size: 0.9rem !important; line-height: 1.4; padding: 5px 10px;
      }
      #mp_year .shiny-options-group, #cm_year .shiny-options-group,
      #df_period .shiny-options-group {
        display: inline-flex !important; border: 1.5px solid #1351b4;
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
        background: white; color: #1351b4; font-weight: 500;
        font-size: 0.9rem; white-space: nowrap; line-height: 1.4;
      }
      #mp_year label:hover span, #cm_year label:hover span,
      #df_period label:hover span { background: #f1f5fb; }
      #mp_year input[type='radio']:checked + span,
      #cm_year input[type='radio']:checked + span,
      #df_period input[type='radio']:checked + span { background: #1351b4; color: white; }
      /* map_stage_ui() — one map slot per scenario with a switch in that tab,
         shown/hidden and laid out into an N-item grid entirely by JS
         (layoutMapGrid() in tags$head() — see its comment there for the
         full reasoning). This CSS just sets the DEFAULTS layoutMapGrid()
         then overrides via inline style once it runs (display:grid with 1
         column/row as a same-page fallback before JS executes, and the
         .map-frame sizing rules below, which layoutMapGrid() doesn't touch).
         .map-slot itself carries NO explicit width/height in this
         stylesheet — layoutMapGrid() always sets both via inline style
         (grid-template-columns/rows on the row, height in px on each slot)
         before anything is visible to the user, and columns get their width
         for free from the grid's own (already-definite) row width via the
         `1fr` track sizing.
         .map-frame is the actual positioning anchor for the download
         button, and is sized differently per content type:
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
      .map-stage-row {
        display: grid; gap: 12px;
        grid-template-columns: 1fr; grid-template-rows: 1fr;
      }
      .map-slot {
        display: flex; justify-content: center; align-items: center;
        min-width: 0; min-height: 0; overflow: hidden;
      }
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
      /* Land Use Change tab: each scenario's Sankey sits in its own box, but
         an invisible one on purpose — no border/background, just the
         containment behaviour. position:relative + overflow:hidden contains
         any stray Plotly DOM state (the make_luc_server renderUI grid
         rebuilds from scratch on every scenario toggle) so a chart can't
         visually bleed into its neighbour — reported happening rarely right
         after switching a scenario off. flex centering keeps the chart (and
         its title, which plotly centers within the chart's own area) in the
         middle of the box by default. */
      .luc-frame {
        position: relative; overflow: hidden; padding: 0 16px;
        display: flex; align-items: center; justify-content: center;
      }
      /* The longest class name ran past the edge of its chord diagram */
      .luc-frame .chorddiag svg { overflow: visible; }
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
        background: #1351b4 !important; height: 100%;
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
  theme = bs_theme(primary = COL_BLUE, version = 5),
  bg    = "#F8FAFC",

  nav_panel(HTML("&#x1F33F; Land Use"),
    layout_sidebar(sidebar = sidebar(tab_sidebar_ui("lu", landuse_map, "Land Use Class", "Cropland",
                                                    show_region = TRUE, show_var_info = TRUE)),
                   uiOutput("lu_ui"))),

  nav_panel(HTML("&#x1F504; Land Use Change"),
    layout_sidebar(sidebar = sidebar(luc_sidebar_ui()),
                   uiOutput("luc_grid"))),

  nav_panel(HTML("&#x1F4A8; Emissions"),
    layout_sidebar(sidebar = sidebar(tab_sidebar_ui("em", emiss_map, "Emission Class", show_var_info = TRUE, show_gas = TRUE)),
                   uiOutput("em_ui"))),

  nav_panel(HTML("&#x1F33E; Crops"),
    layout_sidebar(sidebar = sidebar(crops_sidebar_ui()),
                   uiOutput("cr_ui"))),

  nav_panel(HTML("&#x1F404; Livestock"),
    layout_sidebar(sidebar = sidebar(tab_sidebar_ui("lv", livestock_map, "Product", show_var_info = TRUE)),
                   uiOutput("lv_ui"))),

  nav_panel(HTML("&#x1F6A2; Trade"),
    layout_sidebar(sidebar = sidebar(trade_sidebar_ui()),
                   uiOutput("tr_ui"))),

  nav_panel(HTML("&#x1F4CB; Others"),
    layout_sidebar(sidebar = sidebar(tab_sidebar_ui("ot", others_map, "Indicator", show_var_info = TRUE)),
                   uiOutput("ot_ui"))),

  nav_panel(HTML("&#x1F30D; Land Use Maps"), value = "mp",
    layout_sidebar(sidebar = sidebar(maps_sidebar_ui()),
                   tagList(map_year_timeline_ui("mp", selected = "1995"),
                           tags$script(HTML(paste0("window.MAPBIOMAS_YEARS = ", mapbiomas_years_json(), ";"))),
                           map_stage_ui("mp", mz_scenarios,
                                        extra = c(mp_ibge_extra, mp_mapbiomas_extra))))),


  nav_panel(HTML("&#x1F331; Crop Maps"), value = "cm",
    layout_sidebar(sidebar = sidebar(crop_maps_sidebar_ui()),
                   tagList(map_year_timeline_ui("cm", selected = "1995"),
                           tags$script(HTML(paste0("window.MAPBIOMAS_CROP_YEARS = ", mapbiomas_crop_years_json(), ";"))),
                           map_stage_ui("cm", mz_crop_scenarios,
                                        extra = c(cm_ibge_extra, cm_mapbiomas_extra))))),

  nav_panel(HTML("&#x1FA93; Deforestation Maps"), value = "df",
    layout_sidebar(sidebar = sidebar(defor_sidebar_ui()),
                   tagList(map_year_timeline_ui("df", field = "period",
                                               choices = names(DEFOR_PERIODS),
                                               selected = names(DEFOR_PERIODS)[1]),
                          map_stage_ui("df", mz_scenarios)))),
  # Every user's runs, whatever the data source (see 03_runs.R)
  if (runs_tab_available()) nav_panel(HTML("&#x23F1;&#xFE0F; Rodadas"), value = "runs", runs_tab_ui())
)

# ── Scenario selection shared across ALL tabs (chart + map) ───────────────────
# Every tab with a Scenarios switch group (Land Use / Emissions / Crops /
# Livestock, and — since the map tabs also became switch-based, see
# map_stage_ui() — Land Use Maps / Deforestation Maps / Crop Maps) shares one
# selection instead of being picked per tab: toggling a scenario on one tab
# keeps the others in sync. A single reactiveVal holds the "current"
# selection (as a subset of `available_scenarios`, the widest vocabulary —
# every tab's own scenario list is a subset of it); every tab's switches both
# feed it (on user toggle) and get pushed back into sync with it (on any
# tab's toggle) — the same update_switch-on-change pattern already used above
# for the Start-at-zero/Same-scale mutual exclusion, fanned out across 7
# tabs x N scenarios. `get_selected_scenarios_r()` reads straight from
# `input`, so no change needed there — this only keeps the switches
# themselves consistent.
#
# Map tabs only render a switch for scenarios that also have the required
# .mz file(s) (`mz_scenarios`/`mz_crop_scenarios`, both subsets of
# `available_scenarios`) — TAB_SCENARIO_SETS captures exactly which
# scenarios each tab has a switch for, so a scenario selected on a chart tab
# but missing its .mz data simply has no switch to sync into on a map tab
# (nothing errors — `id` just never matches an existing input).
TAB_SCENARIO_SETS <- list(
  lu = available_scenarios, em = available_scenarios,
  cr = available_scenarios, lv = available_scenarios, luc = available_scenarios,
  ot = available_scenarios, tr = available_scenarios,
  mp = mz_scenarios, df = mz_scenarios, cm = mz_crop_scenarios
)

sync_shared_scenarios <- function(input, session) {
  shared <- reactiveVal(tab_default_selected)

  lapply(names(TAB_SCENARIO_SETS), function(prefix) {
    lapply(TAB_SCENARIO_SETS[[prefix]], function(s) {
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
    for (prefix in names(TAB_SCENARIO_SETS)) {
      for (s in TAB_SCENARIO_SETS[[prefix]]) {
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
  make_trade_server(input, output, session)
  make_tab_server("ot", others_map,    input, output, session)
  make_luc_server(input, output, session)
  make_maps_server(input, output, session)
  make_crop_maps_server(input, output, session)
  make_defor_server(input, output, session)
  if (runs_tab_available()) make_runs_server(input, output, session)
}

shinyApp(ui, server)

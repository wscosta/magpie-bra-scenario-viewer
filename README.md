# MAgPIE-Brazil Scenario Viewer

An interactive web application for exploring and comparing land-use scenarios produced by the [MAgPIE](https://github.com/magpiemodel/magpie) model for Brazil. No coding required to use it — just open the app in your browser and explore.

---

## ✨ What can you do with it?

| Tab | What you'll find |
|-----|-----------------|
| 🏞️ **Land Use** | How forest, cropland, pastures, planted forest (Forestry) and other land categories change across scenarios, compared to historical data (MapBiomas, IBGE). Switch **Region** to break any class down by Brazil's 6 biomes |
| 🔄 **Land Use Change** | Chord, Sankey or Stacked Bar view of land-cover conversions — where each class's area ended up between two years you pick, how much stayed the same, or a period-by-period breakdown of net change per class — one diagram per selected scenario, side by side |
| 💨 **Emissions** | CO₂, CH₄ and N₂O emissions from agriculture and land-use change, plus a combined **Total AFOLU** (all 3 gases, CO₂-equivalent). **Gas** control switches CH₄/N₂O classes between CO₂-equivalent (AR6 GWP-100, default) and their native gas |
| 🌾 **Crops** | Area, production and yield for Soybean, Maize, Sugarcane, Rice, Beans and Cassava. Switch **Region** to break the **Area** indicator down by biome |
| 🐄 **Livestock** | Ruminant meat production, plus total meat demand (Ruminant + Pig + Poultry) and meat demand per capita |
| 🚢 **Trade** | Exports, Imports, Net Trade and Self-Sufficiency for Soybean, Maize, Beef, Wheat and Rice, compared against historical trade data (Comex) and Brazil's Ministry of Agriculture's own forward projections (MAPA) where available |
| 📋 **Others** | Miscellaneous indicators that don't fit an existing tab — Nitrogen Use Efficiency (Cropland), Population and Protected Area |
| 🌍 **Land Use Maps** | Compare any number of scenarios side by side at 0.5° cell resolution across Brazil — including a combined **Native Vegetation** class (Primary + Secondary Forest) — plus historical layers from IBGE (Cropland) and MapBiomas Collection 10 (all 30 land-cover classes, plus combined Native Vegetation and Cropland layers) |
| 🌱 **Crop Maps** | Soybean, Maize, Sugarcane, Rice, Beans and Cassava harvested area maps (rainfed + irrigated) derived from crop share × cropland area, plus historical crop-area layers from IBGE (all 6 crops) and MapBiomas Collection 10 (Soybean, Rice and Sugarcane) |
| 🪓 **Deforestation Maps** | Primary forest loss/gain between two time periods, shown as a diverging map |

### 📈 Chart type
Every chart in the app (Land Use, Emissions, Crops, Livestock, and the biome mini-charts) can be switched between **Line chart**, **Column chart** and **Area chart** — Area chart shades each scenario's line down to zero in its own colour at low opacity, with a black outline for readability when scenarios overlap. The picker is a small icon button (📈-style, like MapBiomas) — click it to open a menu of the 3 chart types, pick one, and the button collapses back to just that icon. The historical trace, where available, is always a plain black **dashed** line with no markers, in every chart type.

### ℹ️ Variable info tooltip
On Land Use, Emissions, Crops, Livestock and Others, an (i) icon next to the class/crop picker shows — on hover — the exact underlying `report.rds` variable (or, for a computed/summed indicator like Meat Demand or Protected Area, a short description of how it's derived).

### 🔗 Scenario selection is shared across every tab
Turning a scenario on or off in any sidebar — Land Use, Emissions, Crops, Livestock, or any of the 3 map tabs — carries over to all the others automatically (map tabs only sync scenarios that have the map data available for them). Pick your scenarios once and they stay the same everywhere.

### 🏞️ Land Use — Region breakdown
- **Native Vegetation = Primary Forest + Secondary Forest only** (Forestry/planted forest is a separate class, always was on its own historical trace) — this applies to both the Country chart and the Biomes breakdown below
- **Primary Forest now has a historical comparison too** (Mapbiomas) — derived as total native vegetation minus consolidated secondary vegetation. It sits well above the scenario line's own values, since it's a broader concept (any forest not already flagged as consolidated regrowth) than the model's own "never cleared" definition — expected, not an error
- The **Region** switch (Country / Biomes) appears right after **Years** in the Land Use sidebar
- **Country** is the usual national time series; **Biomes** splits the selected class into 6 side-by-side mini-charts (Amazon, Atlantic Forest, Caatinga, Cerrado, Pampa, Pantanal), one line/bar per scenario in each
- The table below switches too: rows are grouped by biome (all selected scenarios together), with a **Total** row per scenario at the end — always equal to the national value shown on the Country view
- Biome data comes from the `cell.land_0.5.mz` cell grid, not the national report — so mini-chart y-axes auto-scale independently by default (a small biome like Pantanal isn't squashed by Amazon's scale)
- Check **"Same scale (0-MAX)"** (appears next to "Start y-axis at zero" in Biomes mode) to instead force all 6 charts onto one shared 0-to-max range, for directly comparing magnitudes across biomes. The two switches are mutually exclusive — turning one on turns the other off, though both can be off

### 🔄 Land Use Change
- One diagram per selected scenario (side by side) — **Chord** (default), **Sankey** or **Stacked Bar**, picked via the same icon-dropdown style as the Chart type picker
- **Period** slider in the sidebar picks the start/end years for Chord/Sankey (1995-2050, 5-year steps, defaults to 2020→2050) — hidden for Stacked Bar, which always shows the full 2000-2050 trajectory instead
- Sankey shows the start year's classes on the left flowing into the end year's classes on the right; Chord shows the same flows arranged in a circle; both include "stayed as X" flows, not just conversions, so totals always match the class's full start/end-year stock
- **Stacked Bar** shows, for each 5-year period, how much each class changed compared to the *previous* period (not cumulative since 1995) — positive bars above the zero line, negative below, with a bold dotted zero line for an easy read. The class legend is shown once above the whole grid instead of repeating on every scenario's chart, and every scenario's y-axis shares the same scale (the one with the largest combined change sets it for everyone) so magnitudes are directly comparable
- Class order: Primary Forest, Cropland, Pastures and Rangelands, Secondary Forest, Other Land, Urban Area, Planted Forest for Sankey; Chord and Stacked Bar each move Planted Forest elsewhere in that order (next to Primary Forest for Chord, after Pastures and Rangelands for Stacked Bar) to avoid crowding small classes together

### 💨 Emissions — Gas (CO₂-equivalent / native) & Total AFOLU
- **Total AFOLU** (4th Emission Class) shows CO₂ + CH₄ + N₂O combined into one AR6 GWP-100 series (`report.rds`'s own precomputed total) — since it's already a cross-gas sum, its Gas control is locked to the single CO₂-equivalent choice, no native-gas option
- **Gas** radio buttons sit between the Emission Class picker and Years — CO₂ AFOLU has nothing to convert (single locked choice, **"CO₂ (t) GWP-AR6"**); every CH₄/N₂O class gets **"CO₂e (t) GWP-AR6"** (default, "e" = equivalent) plus its own native-gas choice ("CH₄ (t)" / "N₂O (t)")
- CO₂-equivalent values use MAgPIE's own precomputed AR6 GWP-100 series from `report.rds` (not a flat multiply) — N₂O × 273, CH₄ × 27 (biogenic AR6 factor), per IPCC AR6 WG1 Ch.7
- The historical (SEEG13) comparison stays visible in CO₂-equivalent mode too, scaled by the same AR6 factor (not available for Total AFOLU — no combined historical source)
- Switching Emission Class resets Gas back to the CO₂-equivalent default

### 🌾 Crops — Region breakdown
- Same **Region** control as Land Use, but only available for the **Area** indicator (Production and Yield have no cell-level data to break down by biome)
- Works the same way: 6 biome mini-charts, a combined table with biome rows + a Total row per scenario matching the Country view exactly

### 🚢 Trade
- Pick **Type** (Exports / Imports / Net Trade / Self-Sufficiency) then **Product** — the product list updates to match: Soybean, Maize, Beef, Rice for Exports; Wheat, Rice for Imports; all 5 (Soybean, Maize, Beef, Wheat, Rice) for Net Trade and Self-Sufficiency
- **Soybean is grain only** (report.rds has no combined grain+cake+oil figure per crop). **Wheat has no dedicated MAgPIE variable at all** — the closest match, "Temperate cereals" (wheat + barley + rye etc.), is used as a proxy since Brazil's temperate-cereal imports are almost entirely wheat in practice (hover the (i) icon for the caveat)
- **Historical (Comex)** is Brazil's own official trade statistics, same black dashed line style as every other tab's historical trace — currently only available for Exports (Soybean/Maize/Beef) and Imports (Wheat). Rice, and both Net Trade and Self-Sufficiency for every product, have no historical comparison yet — the scenario lines show on their own for now
- **Projections (MAPA)** — Brazil's Ministry of Agriculture's own forward projections for 2025/2030/2035 (Exports/Imports only) — always shown as salmon diamond markers regardless of chart type, plus a linearly-extrapolated 2050 point (dashed trend through the 3 real MAPA points) when viewing the full 1995-2050 range. These are forecasts, not historical observations, so they're never mixed into the "Historical" trace or the calibration difference tables
- **Self-Sufficiency** (Production ÷ Consumption) shows a dashed reference line at 1.0 — above the line means the scenario produces more than it consumes, below means it needs imports to meet demand

### 🐄 Livestock & 📋 Others — new indicators
- **Meat Demand** = Ruminant + Pig + Poultry meat demand summed together (kept in Mt dry matter, same basis as Ruminant Meat production — not converted to fresh weight)
- **Meat Demand per Capita** = Meat Demand ÷ Population, shown in kg DM/person/year
- **NUE (Cropland)** on the new Others tab — Nitrogen Use Efficiency for cropland only (not pastures), shown as a %
- **Population** on the Others tab, in millions of people
- **Protected Area** on the Others tab — sum of protected area across all 7 land classes, in Mha
- None of these five have historical comparison data yet

### 🌍 Land Use Maps, 🪓 Deforestation Maps & 🌱 Crop Maps highlights
- **Scenarios** are toggle switches, same as the chart tabs — turn on as many as you want to compare side by side, not just two. They lay themselves out into a grid that always fits your screen, however many are on
- **Interactive** switch (first control in the sidebar, **off by default**): OFF shows fast pre-rendered static images for the selected scenario(s) — if they don't exist yet, the app generates them automatically the first time for each scenario (with a progress bar showing which map is currently being drawn), then it's instant afterwards. Switch it ON for the live pan/zoom map instead. Static images always show the States + Biomes overlay; the Layers switches are hidden in this mode since the overlay is baked into the image
- Pick the year (or, on **Deforestation Maps**, the period) from a timeline above the map — ◀ ▶ arrows + a row of buttons — instead of a sidebar dropdown
- Toggle map **Layers** on/off with sliding switches (Interactive mode only): Country border, States, Biomes, Matopiba region, Legal Amazon
- Each map has its own small **Download PNG** button pinned to its bottom-left corner — no need to dig through the sidebar
- **Historical Data** switches — extra tiles alongside the scenario maps, each working the same way as a scenario tile (Interactive or static, its own Download PNG button):
  - **IBGE**: a Cropland total on Land Use Maps, and Soybean/Maize/Sugarcane/Rice/Beans/Cassava area on Crop Maps. IBGE's most recent year (2024) is shown at the 2025 slot on the year timeline, marked with an asterisk and a footnote since it isn't literally 2025 data. On **Land Use Maps**, IBGE only ever has Cropland data, so this tile always shows the Cropland map regardless of which Land Use Class is selected elsewhere in the sidebar — it only goes to "not available" for years past 2025, never for picking a different class
  - **Mapbiomas C10**: on **Land Use Maps**, a dropdown lets you pick any of MapBiomas Collection 10's 30 land-cover classes (Forest Formation, Pasture, Soybean, Urban Area, etc.), plus two combined layers: **Native Vegetation** (Forest Formation + Savanna Formation + Mangrove + Floodable Forest + Wooded Sandbank Vegetation, summed) and **Cropland** (all 9 farming classes summed: Soybean, Sugar cane, Rice, Other Temporary Crops, Coffee, Citrus, Palm Oil, Other Perennial Crops, Cotton) — turning the switch on pre-selects whichever MapBiomas class most closely matches the Land Use Class you already have selected (Primary/Secondary Forest → Native Vegetation, Cropland → Cropland). On **Crop Maps**, it covers Soybean, Rice and Sugarcane only (MapBiomas doesn't classify Maize, Beans or Cassava separately) — picking one of the other 3 crops shows a "not available" message instead
- On **Land Use Maps**, the Land Use Class dropdown now opens on **Primary Forest** (was Cropland)

---

## 🚀 How to open the app

Double-click the launch file for your operating system:

| System | File |
|--------|------|
| 🪟 Windows | `open_app_windows.bat` |
| 🍎 macOS | `open_app_mac.command` |
| 🐧 Ubuntu / Linux | `open_app_ubuntu.sh` |

> **macOS:** the first time, right-click the file → **Open** (macOS may block scripts from unidentified developers on a plain double-click).
>
> **Ubuntu:** before the first use, make the file executable — open a terminal in the project folder and run: `chmod +x open_app_ubuntu.sh`

Alternatively, via RStudio:
1. Open the project file `MAgPIE-BRA-scenario-viewer.Rproj`
2. In the console at the bottom, type `source("app.R")` and press Enter

> 💡 The app detects available scenarios automatically — no configuration needed. Just make sure the scenario output folders are inside the `output/` folder.

---

## 📂 Adding a new scenario

Drop the MAgPIE output folder into `output/` and restart the app. The new scenario will appear in all selectors automatically.

For the **Maps tab**, the scenario folder also needs to contain the file `cell.land_0.5.mz`.

---

## 🗂️ Reading scenarios from other folders (Data source menu)

By default the app reads only `output/`. To let users choose among several folders — for example on a shared server where each team keeps its MAgPIE runs in its own place — copy `data_sources.example.csv` to `data_sources.csv` and list the folders:

```csv
id,label,path
default,Repository scenarios (output/),output
users,User runs,/mnt/magpie/*
local,Local disk,/mnt/data/simulacoes/*
```

- A path ending in `/*` is a folder of user folders: every `output/` folder of a MAgPIE copy found inside them (up to 4 levels down) with at least one finished run becomes a source, shown under its user's name. The search is repeated at most once a minute, when a page is opened, so new users and new runs appear without any configuration. Runs still going, or that failed, have no `report.rds` and are not shown.
- A **Data source** menu then appears at the right of the navbar; picking a source reloads the page with that folder's scenarios. A link with `?source=<id>` opens a source directly.
- Users can only pick from the menu, never type a path — the app reads files with the permissions of the account running it.
- Each source keeps its own processed data and map images under `cache/<id>/` (the repository's `output/` keeps using `data/processed/` and `maps/`), so two folders with a same-named scenario never mix.
- A source is loaded the first time someone opens it (about as long as starting the app) and then stays in memory. The cache is rebuilt automatically when a scenario folder is added or removed, or its `report.rds` changes.
- On Shiny Server the map images are made by a separate process, `generate_maps.R`, so that they never freeze the app for other visitors. It starts by itself when someone opens a map that is not ready (the page shows a notice and updates on its own). To have the maps ready before anyone asks, also run it on a schedule, from the app folder, as the account that runs the app:

  ```sh
  nice -n 19 flock -n cache/generate_maps.lock Rscript generate_maps.R
  ```

  It only works on runs without finished maps, or redone since; the log is `cache/generate_maps.log`. On your own computer the app keeps making the maps on the spot.
- On Shiny Server the repository folder can be served as is: `app.R` returns the app object there and starts it in the browser everywhere else. Set `MAGPIE_VIEWER_SOURCES` to use a list stored elsewhere.

---

## ⏱️ Rodadas (runs of every user)

On a server with Slurm and a `/*` line in `data_sources.csv`, a **Rodadas** tab (in Portuguese) lists the MAgPIE runs of all users, whatever the data source: queued or running, stage (preparing data, last year solved, reports), time, memory used against the job's limit, and whether the run uses the Brazil or the global data. Runs that stopped show the reason and the end of their log. The tab is read-only, refreshes every 15 s while open, and is absent anywhere else. Code: `03_runs.R`.

## 🖥️ First-time setup

This only needs to be done once.

**1. Install R**
Download and install R from: https://cran.r-project.org

**2. Install RStudio** *(recommended)*
Download from: https://posit.co/download/rstudio-desktop

**3. Install the required packages**
Open RStudio, paste the following into the console and press Enter:

```r
install.packages(c(
  "shiny", "bslib", "dplyr", "plotly",
  "leaflet", "leafem", "terra", "sf", "RColorBrewer", "remotes"
))
remotes::install_github("pik-piam/magclass")
remotes::install_github("mattflor/chorddiag")
```

This may take a few minutes. Once finished, the app is ready to use.

---

## 📊 Historical data sources

| Indicator | Source |
|-----------|--------|
| Native Vegetation, Primary Forest, Secondary Forest & Forestry (Planted Forest) | MapBiomas |
| Cropland | IBGE |
| Pastures and Rangelands | MapBiomas |
| Other Land & Urban area | MapBiomas |
| CO₂, CH₄ & N₂O emissions (AFOLU and breakdowns) | SEEG |
| Soybean, Maize, Sugarcane, Rice, Beans & Cassava (Area, Production) | IBGE |
| Ruminant meat production | FAOSTAT |
| Trade (Soybean/Maize/Beef Exports, Wheat Import) — historical | Comex |
| Trade — forward projections (2025/2030/2035) | MAPA (Ministry of Agriculture) |

---

## 👤 Author

**W. Costa**
📧 wcosta.comp@gmail.com

---

---

*🤖 This application was built with the assistance of [Claude Code](https://claude.ai/code) (Anthropic).*

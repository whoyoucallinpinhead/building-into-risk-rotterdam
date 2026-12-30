
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM
# Script 30: Final publication documentation
# ============================================================

options(stringsAsFactors = FALSE)

cat("\n")
cat("========== SCRIPT 30 START ==========\n\n")

# ------------------------------------------------------------
# 1. Project structure checks
# ------------------------------------------------------------

required_dirs <- c(
  "scripts",
  "docs",
  "data/raw",
  "data/processed",
  "outputs/maps",
  "outputs/figures",
  "outputs/tables"
)

missing_dirs <- required_dirs[!dir.exists(required_dirs)]

if (length(missing_dirs) > 0) {
  stop(
    "Open the correct RStudio project. Missing directories: ",
    paste(missing_dirs, collapse = ", ")
  )
}

required_files <- c(
  "docs/28_flood_raster_validation_report.txt",
  "docs/29_final_findings_summary.md",
  "outputs/tables/29_final_project_results.csv",
  "outputs/tables/29_final_validation_checks.csv",
  "outputs/maps/MAP-06_building_into_risk_rotterdam.png",
  "outputs/maps/MAP-06_building_into_risk_rotterdam.pdf"
)

missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0) {
  stop(
    "Missing required files: ",
    paste(missing_files, collapse = ", ")
  )
}

write_document <- function(lines, path) {
  writeLines(enc2utf8(lines), path, useBytes = TRUE)
  cat("Written:", path, "\n")
}

# ------------------------------------------------------------
# 2. Final methodology
# ------------------------------------------------------------

methodology <- c(
  "# Methodology",
  "",
  "## 1. Research objective",
  "",
  "This study examines the spatial relationship between residential construction, modeled flood exposure and demographic change in Rotterdam. It compares residential buildings of different construction periods and investigates whether neighborhood-level patterns of newer construction and population aging correspond with positive modeled flood-depth observations.",
  "",
  "The analysis is descriptive and exploratory. It does not estimate causal effects, expected flood damages or comprehensive flood risk.",
  "",
  "## 2. Study area and spatial framework",
  "",
  "The study area is Rotterdam municipality (CBS municipality code GM0599). The geographic framework consists of 92 neighborhoods from the CBS Wijk- en Buurtkaart 2025, version 2.",
  "",
  "Spatial processing uses the Dutch national projected coordinate reference system, Amersfoort / RD New (EPSG:28992).",
  "",
  "## 3. Data sources",
  "",
  "The analysis combines three principal sources:",
  "",
  "- BAG building and residential-use information obtained through PDOK.",
  "- CBS neighborhood boundaries and historical demographic statistics.",
  "- Climate Impact Atlas / LIWO 2026 maximum modeled flood depth for the small-probability scenario (kleine kans).",
  "",
  "OpenStreetMap-derived waterways and geographic context support the cartographic presentation. They are not used to calculate the statistical results.",
  "",
  "The data source register provides source references and their analytical roles.",
  "",
  "## 4. Residential building inventory",
  "",
  "The BAG acquisition and recovery workflow produced an inventory of 244,780 building records. Residential-use and building-status checks were subsequently applied to establish the analytical residential inventory.",
  "",
  "The final sample consists of 119,117 currently in-use buildings with registered residential use. Mixed-use buildings with a residential function are included.",
  "",
  "The analytical unit is an individual BAG building (pand), not a dwelling, household or resident. Apartment buildings and detached houses therefore each count as one building.",
  "",
  "Buildings are divided into three construction cohorts:",
  "",
  "| Construction period | Buildings |",
  "|---|---:|",
  "| Before 2000 | 101,215 |",
  "| 2000-2014 | 11,150 |",
  "| 2015 onward | 6,752 |",
  "| Total | 119,117 |",
  "",
  "BAG construction year represents the registered construction year of the building. It does not necessarily represent the year of first occupancy, conversion to residential use or subsequent renovation.",
  "",
  "The inventory represents the current building stock. Buildings demolished before the acquisition date are not reconstructed.",
  "",
  "## 5. Demographic change",
  "",
  "Historical CBS demographic observations cover 2015 through 2025 using the harmonized 2025 neighborhood framework supplied by CBS.",
  "",
  "The principal demographic indicators are total population, total households, population aged 65 and older, and the share of residents aged 65 and older.",
  "",
  "Population and household growth are calculated as percentage changes relative to their respective 2015 values.",
  "",
  "Population aging is measured as the percentage-point difference between the share of residents aged 65 and older in 2025 and the corresponding share in 2015.",
  "",
  "Missing or unsuitable observations are excluded from the relevant comparison rather than imputed. Percentage changes require a valid nonzero baseline.",
  "",
  "The number of eligible neighborhoods consequently differs between indicators. The aging and flood-depth comparison includes 85 neighborhoods.",
  "",
  "## 6. Flood hazard data",
  "",
  "The flood dataset is the Climate Impact Atlas / LIWO 2026 maximum modeled flood-depth composite for the small-probability scenario.",
  "",
  "Original raster filename:",
  "",
  "`maximale_waterdiepte_nederland_kleine_kans_20260128.tif`",
  "",
  "The national raster was cropped to the Rotterdam study extent. The resulting raster retains its original 5 by 5 meter cell resolution and EPSG:28992 coordinate system.",
  "",
  "Flood depths are expressed in meters according to the source map documentation. The GeoTIFF itself does not explicitly declare a measurement unit.",
  "",
  "The dataset represents modeled maximum flood depths under the selected scenario. It does not provide a building-specific annual probability of flooding.",
  "",
  "The analysis does not reconstruct historical flood conditions or compare multiple flood-probability scenarios.",
  "",
  "## 7. Building-level flood-depth extraction",
  "",
  "A representative point was generated for each residential building. Raster values were extracted at these point locations.",
  "",
  "Each building observation was classified as:",
  "",
  "- Positive modeled depth: a finite raster value greater than zero.",
  "- Recorded zero depth: a finite raster value equal to zero.",
  "- NoData: no numeric raster observation at the sampled location.",
  "",
  "Of the 119,117 residential buildings, 12,018 returned positive modeled depth values, 107,099 returned NoData and none returned recorded zero depth.",
  "",
  "NoData semantics could not be conclusively established from the available raster metadata. NoData is therefore retained as a separate classification and is not interpreted as confirmed dry conditions or absence of flood hazard.",
  "",
  "The principal indicator is calculated as:",
  "",
  "Positive-depth share (%) = 100 x number of buildings with positive modeled depth / total number of buildings in the relevant group.",
  "",
  "The denominator includes buildings with NoData. The indicator measures the observed share of the inventory with positive modeled depth values, not the proportion of buildings confirmed to be flood-prone.",
  "",
  "Sampling at one point per building does not capture the full spatial variation of flood depth across individual building footprints.",
  "",
  "## 8. Construction cohort comparisons",
  "",
  "Municipality-wide positive-depth shares are calculated separately for the three construction cohorts.",
  "",
  "The main comparison contrasts buildings constructed from 2015 onward with buildings constructed before 2000.",
  "",
  "A within-neighborhood comparison was also conducted to examine whether the municipality-wide pattern persists at a finer spatial scale.",
  "",
  "Neighborhoods were eligible when they contained at least 10 residential buildings from each of the two comparison cohorts. This produced 52 eligible neighborhoods.",
  "",
  "For each eligible neighborhood, the positive-depth share of newer buildings was compared with the corresponding share of older buildings.",
  "",
  "The paired differences were summarized using their mean, median and direction. A paired Wilcoxon signed-rank test was used as an exploratory statistical comparison.",
  "",
  "The minimum building-count threshold reduces instability associated with very small cohorts but does not eliminate sampling or spatial dependence concerns.",
  "",
  "## 9. Neighborhood-level associations",
  "",
  "Residential building points were spatially assigned to CBS neighborhoods. Of the 119,117 building observations, 119,112 were assigned successfully and five remained unmatched.",
  "",
  "The unmatched observations remain in the municipality-wide cohort totals but are excluded from neighborhood-level aggregation.",
  "",
  "Neighborhood positive-depth shares were compared with:",
  "",
  "- The share of residential buildings constructed from 2015 onward.",
  "- The change in the population share aged 65 and older between 2015 and 2025.",
  "",
  "Pearson and Spearman correlation coefficients were calculated using neighborhoods with valid paired observations.",
  "",
  "These correlations are descriptive, unadjusted neighborhood-level associations. They do not establish causal relationships or individual-level demographic exposure.",
  "",
  "Conventional statistical significance is assessed at the 5% level. Reported p-values should be interpreted cautiously because spatial dependence is not explicitly modeled.",
  "",
  "## 10. Cartographic presentation",
  "",
  "R was used to generate analytical maps, statistical figures and supporting tables. QGIS was used to prepare the final publication layout.",
  "",
  "The final QGIS map focuses on a selected stretch of the central Rotterdam waterfront. Its statistical sidebar summarizes municipality-wide results, rather than results restricted to the displayed map extent.",
  "",
  "The municipal inset identifies the location of the detailed waterfront map.",
  "",
  "The displayed flood-depth color scale is capped at 5 meters for readability. Values at or above this threshold share the upper display color. The analytical raster values are not capped.",
  "",
  "The gray remainder of each construction cohort bar represents the proportion without a positive modeled depth observation. It does not represent confirmed absence of flooding.",
  "",
  "## 11. Validation and reproducibility",
  "",
  "The R workflow includes source verification, geographic and demographic audits, building inventory checks, raster validation and final computational consistency checks.",
  "",
  "Independent re-extraction of flood-depth values reproduced all 119,117 saved building observations without numerical mismatches.",
  "",
  "The final validation script reported 30 successful computational checks. These checks establish internal consistency but do not independently validate the physical accuracy of the underlying flood model.",
  "",
  "Scripts are numbered according to the project workflow. Intermediate diagnostic scripts are retained to document acquisition decisions and validation procedures.",
  "",
  "Large source datasets and generated spatial intermediates are maintained locally rather than included in the public repository.",
  "",
  "The original raster validation report is preserved as an audit record. Its unresolved unit declaration refers specifically to the GeoTIFF metadata.",
  "",
  "## 12. Scope of interpretation",
  "",
  "This study measures the spatial coincidence of current residential buildings and positive modeled flood depths under one selected scenario.",
  "",
  "It does not estimate flood damage, individual vulnerability, household exposure, future construction decisions or comprehensive flood risk.",
  "",
  "The results identify patterns relevant to urban development and environmental planning, while recognizing the limitations of building-level point sampling, neighborhood aggregation and unresolved NoData semantics.",
  "",
  "See `limitations_register.csv` for the complete limitations register."
)

write_document(
  methodology,
  "docs/methodology.md"
)

# ------------------------------------------------------------
# 3. Final data source register
# ------------------------------------------------------------

sources <- data.frame(
  source_id = c(
    "BAG_PAND",
    "BAG_VERBLIJFSOBJECT",
    "CBS_BUURT_2025",
    "CBS_DEMOGRAPHIC_SERIES",
    "LIWO_FLOOD",
    "OSM_CONTEXT"
  ),
  provider = c(
    "Kadaster / PDOK",
    "Kadaster / PDOK",
    "CBS / Kadaster",
    "CBS",
    "Climate Impact Atlas / LIWO",
    "OpenStreetMap contributors"
  ),
  url = c(
    "https://api.pdok.nl/kadaster/bag/ogc/v2/collections/pand",
    "https://api.pdok.nl/kadaster/bag/ogc/v2/collections/verblijfsobject",
    "https://www.cbs.nl/nl-nl/dossier/nederland-regionaal/geografische-data/wijk-en-buurtkaart-2025",
    "https://www.cbs.nl/nl-nl/dossier/nederland-regionaal/wijk-en-buurtstatistieken/tijdreeks-wijk-en-buurtcijfers",
    "https://www.klimaateffectatlas.nl/",
    "https://www.openstreetmap.org/copyright"
  ),
  reference_period = c(
    "December 2026 acquisition",
    "December 2026 acquisition",
    "2025 version 2",
    "2015-2025",
    "2026",
    "Project acquisition"
  ),
  analytical_role = c(
    "Building geometry, status and construction year",
    "Residential-use linkage and completeness diagnostics",
    "Municipal and neighborhood spatial framework",
    "Population, households and population aging",
    "Maximum modeled flood depth, small-probability scenario",
    "Waterways and cartographic context"
  ),
  verification_status = c(
    "Acquisition and building inventory checks completed",
    "Residential linkage and completeness checks completed",
    "92 Rotterdam neighborhoods and CRS validated",
    "Historical extraction and coverage checks completed",
    "Raster extraction validated; NoData semantics unresolved",
    "Cartographic context only"
  ),
  attribution = c(
    "Kadaster / PDOK",
    "Kadaster / PDOK",
    "CBS / Kadaster",
    "CBS",
    "Climate Impact Atlas, 2026 (CC BY 4.0); LIWO",
    "OpenStreetMap contributors"
  )
)

write.csv(
  sources,
  "docs/data_source_register.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("Written: docs/data_source_register.csv\n")

# ------------------------------------------------------------
# 4. Final limitations register
# ------------------------------------------------------------

limitations <- data.frame(
  issue = c(
    "Hazard versus comprehensive risk",
    "Unresolved NoData semantics",
    "Positive-depth denominator",
    "Single flood scenario",
    "Current versus historical hazard",
    "Current versus historical building stock",
    "Construction versus occupancy year",
    "Buildings versus dwellings",
    "Mixed-use buildings",
    "Building point sampling",
    "Raster spatial resolution",
    "Raster unit declaration",
    "Underlying flood model uncertainty",
    "Demographic missing observations",
    "Historical neighborhood geography",
    "Unmatched building points",
    "Neighborhood eligibility threshold",
    "Neighborhood ecological inference",
    "Spatial dependence",
    "Unadjusted statistical associations",
    "Exploratory statistical testing",
    "Waterfront map extent",
    "Cartographic depth cap"
  ),
  treatment = c(
    "Report modeled depth observations without estimating damages or comprehensive flood risk.",
    "Retain NoData separately; do not interpret it as zero depth or confirmed absence of hazard.",
    "Include all eligible buildings in each denominator; interpret results as positive-depth observation shares.",
    "Restrict conclusions to the selected small-probability scenario.",
    "Do not reconstruct or infer historical flood conditions.",
    "Recognize that demolished buildings are absent from the current inventory.",
    "Use registered BAG construction year without inferring occupancy or renovation dates.",
    "Count buildings rather than individual dwellings, households or residents.",
    "Include buildings with registered residential use, including mixed-use buildings.",
    "Extract one representative point per building; do not infer full-footprint exposure.",
    "Recognize the limitations of the 5 by 5 meter raster grid.",
    "Distinguish source-documented meter units from absent GeoTIFF unit metadata.",
    "Treat computational validation as internal consistency checking, not physical model validation.",
    "Exclude unavailable or unsuitable observations from the relevant comparison.",
    "Use the CBS harmonized 2025 neighborhood framework while recognizing geographic aggregation limitations.",
    "Retain five unmatched buildings in municipal totals but exclude them from neighborhood aggregation.",
    "Require at least 10 buildings in each comparison cohort; acknowledge resulting sample selection.",
    "Do not infer individual-level vulnerability or demographic exposure.",
    "Interpret conventional statistical tests cautiously because spatial dependence is not explicitly modeled.",
    "Do not interpret correlations as causal or adjusted relationships.",
    "Treat p-values as exploratory rather than confirmatory evidence.",
    "Distinguish the selected waterfront map extent from municipality-wide sidebar statistics.",
    "Cap the displayed depth color scale at 5 meters without modifying analytical values."
  ),
  status = c(
    "Disclosed",
    "Unresolved and disclosed",
    rep("Disclosed", 21)
  )
)

write.csv(
  limitations,
  "docs/limitations_register.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("Written: docs/limitations_register.csv\n")

# ------------------------------------------------------------
# 5. Final findings summary
# ------------------------------------------------------------

findings <- c(
  "# Building Into Risk in Rotterdam",
  "",
  "## Final analytical findings",
  "",
  "### Study area and sample",
  "",
  "- Rotterdam municipality: 92 CBS neighborhoods.",
  "- Residential building inventory: 119,117 BAG buildings.",
  "- Flood scenario: Climate Impact Atlas / LIWO 2026, small probability.",
  "- Raster resolution: 5 by 5 meters.",
  "",
  "### Construction cohort results",
  "",
  "| Construction period | Buildings | Positive modeled depth | Share |",
  "|---|---:|---:|---:|",
  "| Before 2000 | 101,215 | 9,823 | 9.71% |",
  "| 2000-2014 | 11,150 | 1,332 | 11.95% |",
  "| 2015 onward | 6,752 | 863 | 12.78% |",
  "| Total | 119,117 | 12,018 | 10.09% |",
  "",
  "The municipality-wide positive-depth share was approximately 3.1 percentage points higher among buildings constructed from 2015 onward than among buildings constructed before 2000.",
  "",
  "These shares use all buildings in each cohort as their denominator. The remaining 107,099 building observations returned NoData, which cannot be assumed to indicate dry conditions.",
  "",
  "### Demographic change, 2015-2025",
  "",
  "| Indicator | 2015 | 2025 | Change |",
  "|---|---:|---:|---:|",
  "| Population | 623,650 | 672,930 | +7.9% |",
  "| Households | 314,980 | 342,315 | +8.7% |",
  "| Residents aged 65+ | 93,695 | 107,390 | +14.6% |",
  "",
  "The share of residents aged 65 and older increased from approximately 15.02% to 15.96%, a change of approximately 0.94 percentage points.",
  "",
  "### Within-neighborhood comparison",
  "",
  "Of the 52 eligible neighborhoods:",
  "",
  "- 13 had a higher positive-depth share among newer buildings.",
  "- 11 had a higher share among older buildings.",
  "- 28 had equal shares.",
  "",
  "The mean paired difference was +3.13 percentage points and the median difference was zero. The paired Wilcoxon test returned p = 0.1936.",
  "",
  "The municipality-wide pattern was therefore not consistently reproduced within neighborhoods.",
  "",
  "### Neighborhood-level associations",
  "",
  "| Comparison | Neighborhoods | Pearson r | Pearson p | Spearman rho | Spearman p |",
  "|---|---:|---:|---:|---:|---:|",
  "| Newer construction share and positive-depth share | 86 | -0.0617 | 0.5724 | 0.1471 | 0.1766 |",
  "| Change in 65+ population share and positive-depth share | 85 | -0.0564 | 0.6080 | 0.1827 | 0.0943 |",
  "",
  "Neither comparison showed a statistically significant association at the conventional 5% level. These tests are exploratory and do not explicitly account for spatial dependence.",
  "",
  "The aging statistics originate from Script 25 and were carried forward into the final validation summary.",
  "",
  "### Raster and computational validation",
  "",
  "- Total raster cells: 36,036,704.",
  "- NoData cells: 32,041,897.",
  "- Positive cells: 3,645,218.",
  "- Recorded-zero cells: 349,589.",
  "- Building extraction mismatches: 0.",
  "- Final computational validation checks passed: 30.",
  "",
  "### Conclusion",
  "",
  "Recently constructed residential buildings in Rotterdam have a higher observed municipality-wide share of positive modeled flood-depth values than older residential buildings. However, the difference is not consistently reproduced within neighborhoods.",
  "",
  "Neighborhood-level associations with newer construction and population aging are weak. The analysis does not establish that recent construction or demographic change causes greater flood exposure.",
  "",
  "The findings describe positive modeled flood-depth observations under one selected scenario. They should not be interpreted as building-specific flood probabilities, confirmed flood-free conditions or estimates of comprehensive flood risk.",
  "",
  "For methodological details and limitations, see `methodology.md` and `limitations_register.csv`."
)

write_document(
  findings,
  "docs/29_final_findings_summary.md"
)

# ------------------------------------------------------------
# 6. GitHub README
# ------------------------------------------------------------

readme <- c(
  "# Building Into Risk in Rotterdam",
  "",
  "### Residential construction, demographic change and modeled flood exposure",
  "",
  "**Jack Agron | December 2026**",
  "",
  "An independent spatial research project examining how residential construction and demographic change intersect with modeled flood hazards in Rotterdam, the Netherlands.",
  "",
  "![Building Into Risk in Rotterdam](outputs/maps/MAP-06_building_into_risk_rotterdam.png)",
  "",
  "[Download the full-resolution publication map (PDF)](outputs/maps/MAP-06_building_into_risk_rotterdam.pdf)",
  "",
  "## Research question",
  "",
  "To what extent are recently constructed residential buildings in Rotterdam exposed to modeled flooding compared with older residential buildings, and how does this exposure intersect with neighborhood-level demographic change and population aging?",
  "",
  "## Key findings",
  "",
  "The analysis covers 119,117 residential buildings across Rotterdam municipality. Buildings constructed from 2015 onward had a positive modeled flood-depth share of 12.8%, compared with 9.7% among buildings constructed before 2000.",
  "",
  "| Construction period | Residential buildings | Positive-depth share |",
  "|---|---:|---:|",
  "| Before 2000 | 101,215 | 9.7% |",
  "| 2000-2014 | 11,150 | 11.9% |",
  "| 2015 onward | 6,752 | 12.8% |",
  "",
  "The municipality-wide difference of approximately 3.1 percentage points was not consistently reproduced within individual neighborhoods. Among 52 eligible neighborhoods, 13 had a higher share for newer buildings, 11 had a higher share for older buildings and 28 had equal shares.",
  "",
  "Between 2015 and 2025, Rotterdam's population grew by 7.9%, the number of households grew by 8.7% and the population aged 65 and older grew by 14.6%.",
  "",
  "Neighborhood-level associations between positive modeled depth, newer construction and population aging were weak and statistically insignificant at the conventional 5% level.",
  "",
  "## Construction and modeled flood exposure",
  "",
  "![Flood-depth observations by construction cohort](outputs/figures/FIG-02_flood_exposure_by_cohort.png)",
  "",
  "## Demographic change",
  "",
  "![Population aging in Rotterdam](outputs/maps/MAP-02_rotterdam_population_aging.png)",
  "",
  "## Spatial relationships",
  "",
  "![Flood-depth observations and newer construction](outputs/maps/MAP-05_flood_coverage_new_construction.png)",
  "",
  "## Data and methods",
  "",
  "The project combines Dutch BAG building records, CBS neighborhood-level demographic statistics and the Climate Impact Atlas / LIWO 2026 small-probability flood-depth scenario.",
  "",
  "The workflow includes spatial data acquisition, residential building classification, historical demographic analysis, raster extraction, neighborhood aggregation, statistical comparison and cartographic presentation.",
  "",
  "All spatial analysis uses EPSG:28992. Flood-depth observations are extracted from a 5 by 5 meter raster at representative building point locations.",
  "",
  "### Software",
  "",
  "- R and RStudio",
  "- QGIS 3.44",
  "- Spatial vector and raster processing",
  "- Descriptive statistics and correlation analysis",
  "",
  "## Important limitations",
  "",
  "The analysis measures the share of residential buildings with positive modeled flood-depth observations under one selected scenario.",
  "",
  "Of the 119,117 residential buildings, 12,018 returned positive modeled depths and 107,099 returned NoData. NoData is not interpreted as confirmed absence of flooding.",
  "",
  "The study does not estimate annual building-specific flood probabilities, flood damages or comprehensive flood risk. Buildings are counted individually rather than weighted by their number of dwellings or occupants.",
  "",
  "Neighborhood-level associations are descriptive and do not establish causal relationships or individual-level exposure.",
  "",
  "## Repository structure",
  "",
  "```text",
  "scripts/          R acquisition, analysis and validation scripts",
  "docs/             Methodology, sources, limitations and findings",
  "outputs/",
  "  maps/           Analytical maps and final QGIS publication map",
  "  figures/        Statistical visualizations",
  "  tables/         Analytical results and validation tables",
  "```",
  "",
  "## Documentation",
  "",
  "- [Full methodology](docs/methodology.md)",
  "- [Final analytical findings](docs/29_final_findings_summary.md)",
  "- [Data source register](docs/data_source_register.csv)",
  "- [Limitations register](docs/limitations_register.csv)",
  "- [Flood raster validation report](docs/28_flood_raster_validation_report.txt)",
  "",
  "## Reproducibility",
  "",
  "The numbered R scripts document the acquisition, processing, analytical and validation workflow. Intermediate diagnostic scripts are retained to make the research process transparent.",
  "",
  "Large source datasets and generated spatial intermediates are excluded from the repository. Source references are provided in the data source register. Reproduction requires obtaining the corresponding data and restoring the local project directory structure.",
  "",
  "The original flood raster is available through the Climate Impact Atlas data download service:",
  "",
  "`maximale_waterdiepte_nederland_kleine_kans_20260128.tif`",
  "",
  "The repository documents the research workflow but is not a self-contained, one-click reproduction package.",
  "",
  "## Data attribution",
  "",
  "- BAG: Kadaster / PDOK.",
  "- Neighborhood boundaries and demographic statistics: CBS.",
  "- Flood-depth data: Climate Impact Atlas, 2026 (CC BY 4.0), based on LIWO.",
  "- Waterways and geographic context: OpenStreetMap contributors ([copyright and attribution](https://www.openstreetmap.org/copyright)).",
  "",
  "Analysis, interpretation and cartography by Jack Agron."
)

write_document(readme, "README.md")

# ------------------------------------------------------------
# 7. GitHub exclusions
# ------------------------------------------------------------

gitignore <- c(
  "# Large source datasets and spatial intermediates",
  "/data/raw/",
  "/data/processed/",
  "",
  "# Local QGIS project and backups",
  "*.qgz",
  "*.qgs",
  "*.qgd",
  "*.qgs~",
  "*.qgz~",
  "*.qgs.bak",
  "",
  "# RStudio and R session files",
  ".Rproj.user/",
  ".Rhistory",
  ".RData",
  ".Ruserdata",
  "",
  "# Local diagnostic logs",
  "/logs/",
  "",
  "# macOS system files",
  ".DS_Store",
  "._*",
  "",
  "# Temporary spatial database files",
  "*.gpkg-wal",
  "*.gpkg-shm",
  "*.gpkg-journal",
  "",
  "# Temporary files",
  "*.tmp",
  "*.bak",
  "*~"
)

# Preserve any existing custom exclusions.
if (file.exists(".gitignore")) {
  existing <- readLines(".gitignore", warn = FALSE)
  gitignore <- unique(c(existing, "", gitignore))
}

write_document(gitignore, ".gitignore")

# ------------------------------------------------------------
# 8. Final documentation checks
# ------------------------------------------------------------

publication_files <- c(
  "README.md",
  ".gitignore",
  "docs/methodology.md",
  "docs/data_source_register.csv",
  "docs/limitations_register.csv",
  "docs/29_final_findings_summary.md",
  "docs/28_flood_raster_validation_report.txt"
)

checks <- data.frame(
  file = publication_files,
  exists = file.exists(publication_files),
  size_bytes = file.info(publication_files)$size
)

checks$pass <- (
  checks$exists &
    !is.na(checks$size_bytes) &
    checks$size_bytes > 0
)

cat("\nFINAL DOCUMENTATION CHECKS\n\n")

print(checks, row.names = FALSE)

if (!all(checks$pass)) {
  stop("One or more publication files failed validation.")
}

cat("\nData sources documented:", nrow(sources), "\n")
cat("Limitations documented:", nrow(limitations), "\n")
cat("Documentation checks passed:", sum(checks$pass), "\n")
cat("Documentation checks failed:", sum(!checks$pass), "\n")

cat("\nOriginal raster validation report preserved.\n")
cat("No analytical datasets modified.\n")
cat("No maps or figures regenerated.\n")
cat("No files deleted.\n")
cat("No GitHub upload performed.\n")

cat("\nPUBLICATION DOCUMENTATION: COMPLETE\n")
cat("\n========== SCRIPT 30 END ==========\n")

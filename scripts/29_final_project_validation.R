
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 29 — FINAL PROJECT VALIDATION
# COMPLETE CORRECTED REPLACEMENT
# ============================================================
#
# Fix: Accept TRUE/FALSE and 1/0 representations
# of the independent raster extraction result.
#
# Outputs:
# outputs/tables/29_final_project_results.csv
# outputs/tables/29_final_validation_checks.csv
# docs/29_final_findings_summary.md
# logs/29_final_project_validation.txt
#
# No downloads. No plots. No existing maps modified.
# ============================================================

cat("\n=== SCRIPT 29 START ===\n")

# 01 | PROJECT -----------------------------------------------

root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

stopifnot(
  basename(root) ==
    "Building Into Risk in Rotterdam | GIS + R"
)

p <- function(...) file.path(root, ...)

# 02 | INPUT FILES -------------------------------------------

cat("\n=== CHECKING INPUT FILES ===\n")

files <- c(
  cohort = p(
    "outputs/tables/23_flood_exposure_by_cohort.csv"
  ),
  neighborhood = p(
    "outputs/tables/26_neighborhood_construction_flood_comparison.csv"
  ),
  spatial = p(
    "outputs/tables/27_neighborhood_flood_construction.csv"
  ),
  raster = p(
    "outputs/tables/28_flood_raster_metadata.csv"
  ),
  building = p(
    "outputs/tables/28_flood_raster_building_validation.csv"
  ),
  distribution = p(
    "outputs/tables/28_flood_raster_value_distribution.csv"
  )
)

for (nm in names(files)) {
  if (!file.exists(files[[nm]])) {
    stop("Missing input: ", files[[nm]])
  }
  cat(nm, ": FOUND\n")
}

# 03 | LOAD DATA ---------------------------------------------

cat("\n=== LOADING FINAL RESULTS ===\n")

read_table <- function(file) {
  read.csv(
    file,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

cohorts <- read_table(files["cohort"])
neighborhoods <- read_table(files["neighborhood"])
spatial <- read_table(files["spatial"])
raster <- read_table(files["raster"])
building <- read_table(files["building"])
distribution <- read_table(files["distribution"])

num <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

get_value <- function(data, key, key_column) {
  
  if (!all(c(key_column, "value") %in% names(data))) {
    stop("Invalid key-value table.")
  }
  
  i <- which(as.character(data[[key_column]]) == key)
  
  if (length(i) != 1L) {
    stop("Missing or duplicate key: ", key)
  }
  
  as.character(data$value[i])
}

# Handles logical TRUE/FALSE, numeric 1/0,
# and character equivalents from CSV imports.

as_boolean <- function(x) {
  
  value <- tolower(trimws(as.character(x)))
  
  if (value %in% c("true", "t", "1", "yes")) {
    return(TRUE)
  }
  
  if (value %in% c("false", "f", "0", "no")) {
    return(FALSE)
  }
  
  stop("Unrecognized boolean value: ", value)
}

checks <- data.frame(
  check = character(),
  status = character(),
  detail = character(),
  stringsAsFactors = FALSE
)

add_check <- function(name, condition, detail) {
  
  passed <- length(condition) == 1L &&
    !is.na(condition) &&
    isTRUE(condition)
  
  checks <<- rbind(
    checks,
    data.frame(
      check = name,
      status = if (passed) "PASS" else "FAIL",
      detail = as.character(detail),
      stringsAsFactors = FALSE
    )
  )
}

# 04 | CONSTRUCTION COHORTS ----------------------------------

cat("\n=== CONSTRUCTION COHORT VALIDATION ===\n")

required_cohort <- c(
  "construction_cohort",
  "total_buildings",
  "positive_depth",
  "recorded_zero",
  "nodata"
)

stopifnot(
  all(required_cohort %in% names(cohorts))
)

normalize_cohort <- function(x) {
  
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[[:space:]_]+", "", x)
  x <- gsub("[\u2013\u2014]", "-", x)
  
  ifelse(
    grepl("pre.?2000|before2000|<2000", x),
    "Pre-2000",
    ifelse(
      grepl("2000.?2014", x),
      "2000-2014",
      ifelse(
        grepl("2015\\+|2015plus|2015or", x),
        "2015+",
        NA_character_
      )
    )
  )
}

cohorts$normalized <- normalize_cohort(
  cohorts$construction_cohort
)

cohort_names <- c(
  "Pre-2000",
  "2000-2014",
  "2015+"
)

cohort_rows <- cohorts[
  !is.na(cohorts$normalized),
]

stopifnot(
  nrow(cohort_rows) == 3L,
  !anyDuplicated(cohort_rows$normalized)
)

cohort_rows <- cohort_rows[
  match(cohort_names, cohort_rows$normalized),
]

stopifnot(!anyNA(cohort_rows$normalized))

total <- num(cohort_rows$total_buildings)
positive <- num(cohort_rows$positive_depth)
zero <- num(cohort_rows$recorded_zero)
nodata <- num(cohort_rows$nodata)

positive_pct <- 100 * positive / total
nodata_pct <- 100 * nodata / total

add_check(
  "Residential cohort counts",
  identical(total, c(101215, 11150, 6752)),
  paste(total, collapse = ", ")
)

add_check(
  "Positive-depth cohort counts",
  identical(positive, c(9823, 1332, 863)),
  paste(positive, collapse = ", ")
)

add_check(
  "Cohort classification completeness",
  all(total == positive + zero + nodata),
  "Positive + zero + NoData equals total"
)

add_check(
  "Total residential buildings",
  sum(total) == 119117,
  sum(total)
)

add_check(
  "Positive-depth residential buildings",
  sum(positive) == 12018,
  sum(positive)
)

add_check(
  "NoData residential buildings",
  sum(nodata) == 107099,
  sum(nodata)
)

add_check(
  "Recorded-zero residential buildings",
  sum(zero) == 0,
  sum(zero)
)

cat("Total buildings:", sum(total), "\n")
cat("Positive-depth buildings:", sum(positive), "\n")
cat("NoData buildings:", sum(nodata), "\n")

for (i in seq_along(cohort_names)) {
  cat(
    cohort_names[i], ": ",
    total[i], " buildings; ",
    sprintf("%.3f", positive_pct[i]),
    "% positive depth\n",
    sep = ""
  )
}

# 05 | NEIGHBORHOOD COMPARISONS ------------------------------

cat("\n=== NEIGHBORHOOD VALIDATION ===\n")

required_neighborhood <- c(
  "buurtcode",
  "n_pre2000",
  "n_2000_2014",
  "n_2015plus",
  "positive_pre2000",
  "positive_2000_2014",
  "positive_2015plus",
  "eligible_comparison",
  "positive_pct_difference_new_minus_old"
)

required_spatial <- c(
  "buurtcode",
  "residential_buildings",
  "positive_depth_buildings",
  "positive_depth_share_pct",
  "new_construction_share_pct"
)

stopifnot(
  all(required_neighborhood %in% names(neighborhoods)),
  all(required_spatial %in% names(spatial))
)

add_check(
  "Neighborhood count",
  nrow(neighborhoods) == 92 &&
    nrow(spatial) == 92,
  paste(nrow(neighborhoods), "and", nrow(spatial))
)

add_check(
  "Unique neighborhood codes",
  !anyDuplicated(neighborhoods$buurtcode) &&
    !anyDuplicated(spatial$buurtcode),
  "No duplicate identifiers"
)

idx <- match(
  as.character(neighborhoods$buurtcode),
  as.character(spatial$buurtcode)
)

add_check(
  "Neighborhood join",
  !anyNA(idx),
  "All codes matched"
)

if (anyNA(idx)) {
  stop("Neighborhood join failed.")
}

assigned_total <- sum(
  num(spatial$residential_buildings)
)

assigned_positive <- sum(
  num(spatial$positive_depth_buildings)
)

add_check(
  "Spatially assigned residential buildings",
  assigned_total == 119112,
  assigned_total
)

add_check(
  "Spatially assigned positive-depth buildings",
  assigned_positive == 12017,
  assigned_positive
)

neighborhood_cohort_total <- sum(
  num(neighborhoods$n_pre2000),
  num(neighborhoods$n_2000_2014),
  num(neighborhoods$n_2015plus)
)

neighborhood_positive_total <- sum(
  num(neighborhoods$positive_pre2000),
  num(neighborhoods$positive_2000_2014),
  num(neighborhoods$positive_2015plus)
)

add_check(
  "Neighborhood construction totals",
  neighborhood_cohort_total == assigned_total,
  neighborhood_cohort_total
)

add_check(
  "Neighborhood positive-depth totals",
  neighborhood_positive_total == assigned_positive,
  neighborhood_positive_total
)

eligible <- vapply(
  neighborhoods$eligible_comparison,
  as_boolean,
  logical(1)
)

differences <- num(
  neighborhoods$positive_pct_difference_new_minus_old[
    eligible
  ]
)

if (any(!is.finite(differences))) {
  stop("Invalid eligible neighborhood differences.")
}

n_eligible <- sum(eligible)
n_higher <- sum(differences > 0)
n_lower <- sum(differences < 0)
n_equal <- sum(differences == 0)

mean_difference <- mean(differences)
median_difference <- median(differences)

add_check(
  "Eligible paired neighborhoods",
  n_eligible == 52,
  n_eligible
)

add_check(
  "Paired comparison directions",
  n_higher == 13 &&
    n_lower == 11 &&
    n_equal == 28,
  paste(n_higher, n_lower, n_equal, sep = " / ")
)

add_check(
  "Median paired difference",
  abs(median_difference) < 1e-10,
  median_difference
)

add_check(
  "Mean paired difference",
  abs(mean_difference - 3.131) < 0.01,
  round(mean_difference, 4)
)

cat("Neighborhoods:", nrow(neighborhoods), "\n")
cat("Eligible paired:", n_eligible, "\n")
cat("Newer higher:", n_higher, "\n")
cat("Older higher:", n_lower, "\n")
cat("Equal:", n_equal, "\n")
cat("Median difference:", median_difference, "pp\n")
cat("Mean difference:", round(mean_difference, 3), "pp\n")

# 06 | SPATIAL CORRELATIONS ----------------------------------

cat("\n=== SPATIAL CORRELATION VALIDATION ===\n")

x <- num(spatial$new_construction_share_pct)
y <- num(spatial$positive_depth_share_pct)

valid <- is.finite(x) & is.finite(y)

pearson <- cor.test(
  x[valid],
  y[valid],
  method = "pearson"
)

spearman <- suppressWarnings(
  cor.test(
    x[valid],
    y[valid],
    method = "spearman",
    exact = FALSE
  )
)

pearson_r <- unname(pearson$estimate)
spearman_r <- unname(spearman$estimate)

add_check(
  "Valid spatial comparisons",
  sum(valid) == 86,
  sum(valid)
)

add_check(
  "Spatial Pearson correlation",
  abs(pearson_r + 0.0617) < 0.001,
  round(pearson_r, 5)
)

add_check(
  "Spatial Spearman correlation",
  abs(spearman_r - 0.1471) < 0.001,
  round(spearman_r, 5)
)

cat("Valid comparisons:", sum(valid), "\n")
cat("Pearson r:", round(pearson_r, 4), "\n")
cat("Pearson p:", signif(pearson$p.value, 4), "\n")
cat("Spearman rho:", round(spearman_r, 4), "\n")
cat("Spearman p:", signif(spearman$p.value, 4), "\n")

# 07 | RASTER METADATA ---------------------------------------

cat("\n=== RASTER VALIDATION ===\n")

property <- function(key) {
  num(get_value(raster, key, "property"))
}

epsg <- property("epsg")
resolution_x <- property("resolution_x")
resolution_y <- property("resolution_y")
raster_cells <- property("total_cells")
finite_cells <- property("finite_cells")
missing_cells <- property("missing_cells")
positive_cells <- property("positive_cells")
zero_cells <- property("zero_cells")
negative_cells <- property("negative_cells")
raster_max <- property("maximum_finite_value")

add_check(
  "Raster coordinate system",
  epsg == 28992,
  paste("EPSG:", epsg)
)

add_check(
  "Raster resolution",
  resolution_x == 5 && resolution_y == 5,
  "5 x 5 meters"
)

add_check(
  "Raster cell count",
  raster_cells == 36036704,
  raster_cells
)

add_check(
  "Raster value accounting",
  finite_cells + missing_cells == raster_cells,
  "Finite + missing equals all cells"
)

add_check(
  "Raster finite value accounting",
  positive_cells + zero_cells + negative_cells ==
    finite_cells,
  "Positive + zero + negative equals finite cells"
)

add_check(
  "Raster NoData cell count",
  missing_cells == 32041897,
  missing_cells
)

add_check(
  "Raster maximum value",
  abs(raster_max - 34.64204) < 0.001,
  raster_max
)

# 08 | INDEPENDENT EXTRACTION CHECK --------------------------

cat("\n=== INDEPENDENT EXTRACTION VALIDATION ===\n")

extraction_raw <- get_value(
  building,
  "extraction_pass",
  "metric"
)

extraction_pass <- as_boolean(extraction_raw)

numeric_mismatches <- num(
  get_value(
    building,
    "numeric_mismatches",
    "metric"
  )
)

add_check(
  "Independent building extraction",
  extraction_pass && numeric_mismatches == 0,
  paste(
    "Pass:", extraction_pass,
    "| Mismatches:", numeric_mismatches
  )
)

cat("Raw CSV extraction value:", extraction_raw, "\n")
cat("Interpreted extraction pass:", extraction_pass, "\n")
cat("Numeric mismatches:", numeric_mismatches, "\n")

# 09 | PORTFOLIO OUTPUTS -------------------------------------

cat("\n=== CHECKING PORTFOLIO FIGURES ===\n")

visuals <- c(
  "outputs/maps/MAP-01_rotterdam_residential_construction.png",
  "outputs/maps/MAP-02_rotterdam_population_aging.png",
  "outputs/maps/MAP-03_population_household_change.png",
  "outputs/maps/MAP-04_residential_flood_exposure.png",
  "outputs/maps/MAP-05_flood_coverage_new_construction.png",
  "outputs/figures/FIG-01_residential_construction_cohorts.png",
  "outputs/figures/FIG-02_flood_exposure_by_cohort.png",
  "outputs/figures/FIG-03_flood_exposure_vs_population_aging.png",
  "outputs/figures/FIG-04_new_vs_old_construction_flood_coverage.png"
)

visual_exists <- file.exists(
  file.path(root, visuals)
)

for (i in seq_along(visuals)) {
  cat(
    if (visual_exists[i]) "FOUND: " else "MISSING: ",
    basename(visuals[i]),
    "\n",
    sep = ""
  )
}

add_check(
  "Nine portfolio visuals exist",
  all(visual_exists),
  paste(sum(visual_exists), "of 9")
)

# 10 | OUTPUT PATHS ------------------------------------------

results_file <- p(
  "outputs/tables/29_final_project_results.csv"
)

checks_file <- p(
  "outputs/tables/29_final_validation_checks.csv"
)

summary_file <- p(
  "docs/29_final_findings_summary.md"
)

log_file <- p(
  "logs/29_final_project_validation.txt"
)

# 11 | VALIDATION GATE ---------------------------------------

cat("\n=== FINAL VALIDATION CHECKS ===\n")

print(
  checks,
  row.names = FALSE,
  right = FALSE
)

n_pass <- sum(checks$status == "PASS")
n_fail <- sum(checks$status == "FAIL")

cat("\nChecks passed:", n_pass, "\n")
cat("Checks failed:", n_fail, "\n")

write.csv(
  checks,
  checks_file,
  row.names = FALSE
)

if (n_fail > 0L) {
  
  writeLines(
    c(
      "SCRIPT 29 FAILED VALIDATION",
      paste("Failed checks:", n_fail),
      checks$check[checks$status == "FAIL"]
    ),
    log_file
  )
  
  stop("Final validation failed. Review checks table.")
}

# 12 | FINAL RESULTS TABLE -----------------------------------

cat("\n=== WRITING FINAL RESULTS ===\n")

results <- data.frame(
  section = character(),
  indicator = character(),
  value = character(),
  unit = character(),
  interpretation = character(),
  stringsAsFactors = FALSE
)

add_result <- function(
    section,
    indicator,
    value,
    unit = "",
    interpretation = ""
) {
  
  results <<- rbind(
    results,
    data.frame(
      section = section,
      indicator = indicator,
      value = as.character(value),
      unit = unit,
      interpretation = interpretation,
      stringsAsFactors = FALSE
    )
  )
}

add_result(
  "Sample",
  "Residential buildings",
  sum(total),
  "buildings"
)

add_result(
  "Sample",
  "Neighborhoods",
  nrow(neighborhoods),
  "neighborhoods"
)

for (i in seq_along(cohort_names)) {
  
  add_result(
    "Construction",
    paste(cohort_names[i], "buildings"),
    total[i],
    "buildings"
  )
  
  add_result(
    "Construction",
    paste(cohort_names[i], "positive-depth share"),
    sprintf("%.4f", positive_pct[i]),
    "percent",
    "Positive raster value / all cohort buildings"
  )
  
  add_result(
    "Construction",
    paste(cohort_names[i], "NoData share"),
    sprintf("%.4f", nodata_pct[i]),
    "percent",
    "NoData is not interpreted as flood-free"
  )
}

add_result(
  "Flood",
  "Buildings with positive modeled depth",
  sum(positive),
  "buildings"
)

add_result(
  "Flood",
  "Buildings with NoData",
  sum(nodata),
  "buildings"
)

add_result(
  "Paired comparison",
  "Eligible neighborhoods",
  n_eligible,
  "neighborhoods"
)

add_result(
  "Paired comparison",
  "Newer cohort higher",
  n_higher,
  "neighborhoods"
)

add_result(
  "Paired comparison",
  "Older cohort higher",
  n_lower,
  "neighborhoods"
)

add_result(
  "Paired comparison",
  "Equal shares",
  n_equal,
  "neighborhoods"
)

add_result(
  "Paired comparison",
  "Mean difference",
  sprintf("%.4f", mean_difference),
  "percentage points"
)

add_result(
  "Paired comparison",
  "Median difference",
  sprintf("%.4f", median_difference),
  "percentage points"
)

add_result(
  "Spatial association",
  "Pearson r",
  sprintf("%.5f", pearson_r),
  "correlation"
)

add_result(
  "Spatial association",
  "Pearson p",
  signif(pearson$p.value, 5),
  "p-value"
)

add_result(
  "Spatial association",
  "Spearman rho",
  sprintf("%.5f", spearman_r),
  "correlation"
)

add_result(
  "Spatial association",
  "Spearman p",
  signif(spearman$p.value, 5),
  "p-value"
)

add_result(
  "Raster",
  "Resolution",
  "5 x 5",
  "meters"
)

add_result(
  "Raster",
  "Maximum finite depth",
  raster_max,
  "meters",
  "Units verified through official source metadata"
)

add_result(
  "Raster",
  "Extraction mismatches",
  numeric_mismatches,
  "buildings"
)

add_result(
  "Raster",
  "NoData semantics",
  "Unverified",
  "",
  "Cannot classify NoData as flood-free"
)

write.csv(
  results,
  results_file,
  row.names = FALSE
)

# 13 | FINDINGS SUMMARY --------------------------------------

summary_lines <- c(
  "# Building Into Risk in Rotterdam",
  "",
  "## Final Analytical Findings",
  "",
  paste("Validation date:", Sys.Date()),
  "",
  "### Research question",
  "",
  paste(
    "To what extent are recently constructed residential",
    "buildings in Rotterdam exposed to modeled flooding",
    "compared with older residential buildings, and how",
    "does this exposure intersect with neighborhood-level",
    "demographic change and population aging?"
  ),
  "",
  "### Study area and sources",
  "",
  paste(
    "- Rotterdam municipality:",
    nrow(neighborhoods),
    "CBS neighborhoods."
  ),
  paste(
    "- Residential BAG buildings:",
    format(sum(total), big.mark = ","),
    "."
  ),
  "- Construction cohorts: pre-2000, 2000-2014, 2015+.",
  paste(
    "- Flood raster: Climate Impact Atlas / LIWO",
    "2026, small-probability maximum flood depth."
  ),
  "- Resolution: 5 x 5 meters; EPSG:28992.",
  "- Flood-depth units: meters (official metadata).",
  "",
  "### Construction cohort results",
  "",
  "| Cohort | Buildings | Positive-depth buildings | Share |",
  "|---|---:|---:|---:|",
  paste0(
    "| Pre-2000 | ", total[1], " | ",
    positive[1], " | ",
    sprintf("%.2f", positive_pct[1]), "% |"
  ),
  paste0(
    "| 2000-2014 | ", total[2], " | ",
    positive[2], " | ",
    sprintf("%.2f", positive_pct[2]), "% |"
  ),
  paste0(
    "| 2015+ | ", total[3], " | ",
    positive[3], " | ",
    sprintf("%.2f", positive_pct[3]), "% |"
  ),
  "",
  paste(
    "The shares measure positive modeled raster values",
    "at building points divided by all buildings",
    "in the respective construction cohort."
  ),
  "",
  "These are not annual probabilities of flooding.",
  "",
  "### Within-neighborhood comparison",
  "",
  paste("- Eligible neighborhoods:", n_eligible),
  paste("- Higher share among 2015+ buildings:", n_higher),
  paste("- Higher share among pre-2000 buildings:", n_lower),
  paste("- Equal shares:", n_equal),
  paste(
    "- Mean difference:",
    sprintf("%+.2f", mean_difference),
    "percentage points."
  ),
  paste(
    "- Median difference:",
    sprintf("%+.2f", median_difference),
    "percentage points."
  ),
  "- Paired Wilcoxon p-value (Script 26): 0.1936.",
  "",
  paste(
    "The municipality-wide difference is not",
    "consistently reproduced within neighborhoods."
  ),
  "",
  "### Neighborhood spatial association",
  "",
  paste("- Valid neighborhoods:", sum(valid)),
  paste(
    "- Pearson r:",
    sprintf("%.4f", pearson_r),
    "; p =",
    signif(pearson$p.value, 4)
  ),
  paste(
    "- Spearman rho:",
    sprintf("%.4f", spearman_r),
    "; p =",
    signif(spearman$p.value, 4)
  ),
  "",
  paste(
    "No statistically significant association",
    "was observed at the conventional 5% level."
  ),
  "",
  "### Population aging",
  "",
  paste(
    "Script 25 reported 85 valid neighborhoods,",
    "Pearson r = -0.0564 (p = 0.608),",
    "and Spearman rho = 0.1827 (p = 0.0943)."
  ),
  "",
  paste(
    "These aging statistics are carried forward",
    "from Script 25 and are not independently",
    "recomputed by Script 29."
  ),
  "",
  "### Raster validation",
  "",
  paste("- Raster cells:", raster_cells),
  paste("- NoData cells:", missing_cells),
  paste("- Positive cells:", positive_cells),
  paste("- Recorded-zero cells:", zero_cells),
  paste("- Extraction mismatches:", numeric_mismatches),
  "",
  "### Limitations",
  "",
  paste(
    "1. NoData semantics remain unverified.",
    "NoData is not interpreted as zero depth",
    "or confirmed absence of flood hazard."
  ),
  paste(
    "2. Building exposure is sampled at point",
    "locations, not across entire footprints."
  ),
  paste(
    "3. Modeled flood depth is a hazard measure;",
    "the project does not estimate damages",
    "or comprehensive flood risk."
  ),
  paste(
    "4. Neighborhood correlations are descriptive",
    "and cannot establish causation."
  ),
  paste(
    "5. Neighborhood aggregation may obscure",
    "variation within neighborhoods."
  ),
  "",
  "### Overall conclusion",
  "",
  paste(
    "Recently constructed residential buildings",
    "have a somewhat higher municipality-wide",
    "share of positive modeled flood-depth",
    "observations than older residential buildings."
  ),
  "",
  paste(
    "However, this pattern is not consistently",
    "reproduced within individual neighborhoods,",
    "and neighborhood-level associations with",
    "newer construction and population aging",
    "are weak."
  ),
  "",
  paste(
    "These results should not be interpreted",
    "as causal effects or building-specific",
    "flood probabilities."
  ),
  "",
  "### Publication status",
  "",
  paste(
    "All", n_pass,
    "computational validation checks passed."
  ),
  "",
  paste(
    "The NoData limitation must remain explicit",
    "in public-facing documentation."
  )
)

writeLines(
  summary_lines,
  summary_file
)

# 14 | LOG ---------------------------------------------------

writeLines(
  c(
    "SCRIPT 29 — FINAL PROJECT VALIDATION",
    paste("Date:", Sys.time()),
    paste("Checks passed:", n_pass),
    paste("Checks failed:", n_fail),
    paste("Buildings:", sum(total)),
    paste("Neighborhoods:", nrow(neighborhoods)),
    paste("Positive-depth buildings:", sum(positive)),
    paste("NoData buildings:", sum(nodata)),
    paste("Eligible paired neighborhoods:", n_eligible),
    paste("Median paired difference:", median_difference),
    paste("Spatial Pearson r:", pearson_r),
    paste("Spatial Spearman rho:", spearman_r),
    paste("Extraction raw CSV value:", extraction_raw),
    paste("Extraction pass:", extraction_pass),
    paste("Extraction mismatches:", numeric_mismatches),
    "Depth units: meters, official metadata",
    "NoData semantics: unverified",
    paste("Visuals found:", sum(visual_exists)),
    paste("Results:", results_file),
    paste("Checks:", checks_file),
    paste("Summary:", summary_file)
  ),
  log_file
)

# 15 | FINAL VERIFICATION ------------------------------------

stopifnot(
  file.exists(results_file),
  file.exists(checks_file),
  file.exists(summary_file),
  file.exists(log_file),
  n_fail == 0L
)

cat("\n=== SCRIPT 29 FINAL RESULTS ===\n")

cat("Residential buildings:", sum(total), "\n")
cat("Neighborhoods:", nrow(neighborhoods), "\n")

cat(
  "Pre-2000 positive-depth share:",
  sprintf("%.2f%%", positive_pct[1]),
  "\n"
)

cat(
  "2000-2014 positive-depth share:",
  sprintf("%.2f%%", positive_pct[2]),
  "\n"
)

cat(
  "2015+ positive-depth share:",
  sprintf("%.2f%%", positive_pct[3]),
  "\n"
)

cat("Paired neighborhoods:", n_eligible, "\n")
cat("Median paired difference:", median_difference, "pp\n")
cat("Spatial Pearson r:", round(pearson_r, 4), "\n")
cat("Raster extraction mismatches:", numeric_mismatches, "\n")
cat("Flood-depth units: METERS\n")
cat("NoData interpretation: UNVERIFIED\n")
cat("Portfolio visuals:", sum(visual_exists), "of 9\n")
cat("Validation checks:", n_pass, "PASS;", n_fail, "FAIL\n")

cat("\n=== SCRIPT 29 COMPLETE ===\n")

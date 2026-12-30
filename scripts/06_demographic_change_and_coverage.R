
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 06 — DEMOGRAPHIC CHANGE AND COVERAGE
# REVISED: CBS REFERENCE POPULATION SENTINEL AUDIT
# ============================================================

cat("\n=== SCRIPT 06 START ===\n")

# 01 | PROJECT AND INPUTS ------------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

if (basename(root) != project_name) {
  stop("Incorrect RStudio project: ", root)
}

processed_dir <- file.path(root, "data", "processed")
logs_dir <- file.path(root, "logs")

geo_file <- file.path(
  processed_dir, "rotterdam_buurten_2025.gpkg"
)
dem_file <- file.path(
  processed_dir, "rotterdam_demographics_2015_2025.csv"
)

stopifnot(
  file.exists(geo_file),
  file.exists(dem_file),
  dir.exists(logs_dir)
)

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Package sf is required.")
}

cat("Project: PASS\nInputs: PASS\n")

# 02 | GEOGRAPHIC REFERENCE ----------------------------------

geo <- sf::st_read(
  geo_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

required_geo <- c(
  "buurtcode", "buurtnaam", "aantal_inwoners"
)

if (!all(required_geo %in% names(geo))) {
  stop("Required geographic fields missing.")
}

geo$buurtcode <- as.character(geo$buurtcode)

if (
  nrow(geo) != 92L ||
  anyDuplicated(geo$buurtcode) > 0L ||
  !all(grepl("^BU0599", geo$buurtcode)) ||
  is.na(sf::st_crs(geo)$epsg) ||
  sf::st_crs(geo)$epsg != 28992
) {
  stop("Geographic reference validation failed.")
}

# Preserve the original field.
# Negative numeric values are treated as unavailable,
# not as actual negative population counts.

raw_population <- trimws(
  as.character(geo$aantal_inwoners)
)

parsed_population <- suppressWarnings(
  as.numeric(raw_population)
)

missing_tokens <- is.na(raw_population) |
  raw_population %in% c("", ".", "..", "...")

unexpected_text <- !missing_tokens &
  is.na(parsed_population)

if (any(unexpected_text)) {
  stop("Unexpected nonnumeric reference population.")
}

negative_reference <- !is.na(parsed_population) &
  parsed_population < 0

reference_exceptions <- data.frame(
  buurtcode = geo$buurtcode[negative_reference],
  buurtnaam = geo$buurtnaam[negative_reference],
  raw_reference_value = raw_population[negative_reference],
  stringsAsFactors = FALSE
)

write.csv(
  reference_exceptions,
  file.path(
    logs_dir, "06_reference_population_exceptions.csv"
  ),
  row.names = FALSE
)

geo$population_2025_reference <- parsed_population
geo$population_2025_reference[negative_reference] <- NA_real_

cat("\n=== REFERENCE POPULATION AUDIT ===\n")
cat("Geographic neighborhoods:", nrow(geo), "\n")
cat("Negative sentinel records:",
    sum(negative_reference), "\n")

if (nrow(reference_exceptions) > 0L) {
  print(reference_exceptions, row.names = FALSE)
}

cat(
  "Valid reference population records:",
  sum(!is.na(geo$population_2025_reference)),
  "\n"
)

# 03 | DEMOGRAPHIC INPUT -------------------------------------

dem <- read.csv(
  dem_file,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA"),
  check.names = FALSE
)

required_dem <- c(
  "buurtcode",
  "year",
  "population",
  "population_65_plus",
  "share_65_plus_pct",
  "households"
)

if (!all(required_dem %in% names(dem))) {
  stop("Required demographic columns missing.")
}

dem$buurtcode <- as.character(dem$buurtcode)
dem$year <- as.integer(dem$year)

for (field in required_dem[3:6]) {
  if (!is.numeric(dem[[field]])) {
    stop("Non-numeric demographic field: ", field)
  }
}

if (
  anyDuplicated(paste(dem$buurtcode, dem$year)) > 0L ||
  !all(dem$buurtcode %in% geo$buurtcode) ||
  !all(dem$year %in% 2015:2025)
) {
  stop("Demographic identifier or year validation failed.")
}

cat("\n=== DEMOGRAPHIC INPUT ===\n")
cat("Observations:", nrow(dem), "\n")
cat("Neighborhoods:", length(unique(dem$buurtcode)), "\n")
cat("Years:", paste(sort(unique(dem$year)),
                    collapse = ", "), "\n")

# 04 | ENDPOINT TABLES ---------------------------------------

endpoint_fields <- c(
  "buurtcode",
  "population",
  "population_65_plus",
  "share_65_plus_pct",
  "households"
)

make_endpoint <- function(y) {
  x <- dem[
    dem$year == y,
    endpoint_fields,
    drop = FALSE
  ]
  names(x)[-1] <- paste0(names(x)[-1], "_", y)
  x
}

d2015 <- make_endpoint(2015L)
d2025 <- make_endpoint(2025L)

endpoints <- merge(
  d2015, d2025,
  by = "buurtcode",
  all = TRUE,
  sort = FALSE
)

# Use match instead of an sf merge to guarantee
# exactly one polygon per reference neighborhood.

result <- geo
idx <- match(result$buurtcode, endpoints$buurtcode)

for (field in setdiff(names(endpoints), "buurtcode")) {
  result[[field]] <- endpoints[[field]][idx]
}

if (nrow(result) != 92L) {
  stop("Neighborhood count changed.")
}

# 05 | DEMOGRAPHIC CHANGE ------------------------------------

population_pair <- (
  !is.na(result$population_2015) &
    !is.na(result$population_2025)
)

household_pair <- (
  !is.na(result$households_2015) &
    !is.na(result$households_2025)
)

aging_pair <- (
  !is.na(result$share_65_plus_pct_2015) &
    !is.na(result$share_65_plus_pct_2025)
)

age_count_pair <- (
  !is.na(result$population_65_plus_2015) &
    !is.na(result$population_65_plus_2025)
)

result$population_change_absolute <- ifelse(
  population_pair,
  result$population_2025 - result$population_2015,
  NA_real_
)

result$population_change_pct <- ifelse(
  population_pair & result$population_2015 > 0,
  100 * (
    result$population_2025 - result$population_2015
  ) / result$population_2015,
  NA_real_
)

result$household_change_absolute <- ifelse(
  household_pair,
  result$households_2025 - result$households_2015,
  NA_real_
)

result$household_change_pct <- ifelse(
  household_pair & result$households_2015 > 0,
  100 * (
    result$households_2025 - result$households_2015
  ) / result$households_2015,
  NA_real_
)

result$aging_change_pp <- ifelse(
  aging_pair,
  result$share_65_plus_pct_2025 -
    result$share_65_plus_pct_2015,
  NA_real_
)

result$age_65_plus_change_absolute <- ifelse(
  age_count_pair,
  result$population_65_plus_2025 -
    result$population_65_plus_2015,
  NA_real_
)

# 06 | QUALITY FLAGS -----------------------------------------

result$has_demographic_series <-
  result$buurtcode %in% dem$buurtcode

result$valid_population_pair <- population_pair
result$valid_household_pair <- household_pair
result$valid_aging_pair <- aging_pair

result$zero_population_2015 <- (
  !is.na(result$population_2015) &
    result$population_2015 == 0
)

result$zero_population_2025 <- (
  !is.na(result$population_2025) &
    result$population_2025 == 0
)

result$reference_population_missing <- is.na(
  result$population_2025_reference
)

result$reference_population_discrepancy <- ifelse(
  !is.na(result$population_2025_reference) &
    !is.na(result$population_2025),
  result$population_2025 -
    result$population_2025_reference,
  NA_real_
)

quality_fields <- c(
  "buurtcode",
  "buurtnaam",
  "has_demographic_series",
  "valid_population_pair",
  "valid_household_pair",
  "valid_aging_pair",
  "zero_population_2015",
  "zero_population_2025",
  "reference_population_missing",
  "population_2025_reference",
  "population_2025",
  "reference_population_discrepancy"
)

quality <- sf::st_drop_geometry(
  result[, quality_fields]
)

write.csv(
  quality,
  file.path(
    logs_dir, "06_demographic_quality_flags.csv"
  ),
  row.names = FALSE,
  na = ""
)

# 07 | COVERAGE WITH VALID REFERENCE POPULATION --------------

# Two separate measures:
#
# 1. Neighborhood coverage: out of all 92 polygons.
#
# 2. Population coverage: out of neighborhoods
#    with a valid 2025 reference population.
#
# The second measure is explicitly a KNOWN-REFERENCE
# coverage percentage, not necessarily complete
# municipality-wide population coverage.

valid_ref <- !is.na(result$population_2025_reference)

known_reference_total <- sum(
  result$population_2025_reference[valid_ref]
)

if (known_reference_total <= 0) {
  stop("No usable reference population denominator.")
}

indicators <- c(
  "valid_population_pair",
  "valid_household_pair",
  "valid_aging_pair"
)

coverage_rows <- lapply(indicators, function(field) {
  
  eligible <- !is.na(result[[field]]) &
    result[[field]]
  
  covered <- sum(
    result$population_2025_reference[
      eligible & valid_ref
    ],
    na.rm = TRUE
  )
  
  data.frame(
    indicator = field,
    valid_neighborhoods = sum(eligible),
    total_neighborhoods = nrow(result),
    neighborhood_coverage_pct = round(
      100 * sum(eligible) / nrow(result), 2
    ),
    covered_known_reference_population = covered,
    total_known_reference_population =
      known_reference_total,
    known_reference_population_coverage_pct =
      round(100 * covered / known_reference_total, 4),
    neighborhoods_missing_reference_population =
      sum(!valid_ref),
    stringsAsFactors = FALSE
  )
})

coverage <- do.call(rbind, coverage_rows)
rownames(coverage) <- NULL

write.csv(
  coverage,
  file.path(
    logs_dir, "06_demographic_population_coverage.csv"
  ),
  row.names = FALSE
)

cat("\n=== POPULATION-WEIGHTED COVERAGE ===\n")
print(coverage, row.names = FALSE)

# 08 | CROSS-CHECK 2025 POPULATION SOURCES -------------------

# Compare the two CBS 2025 datasets only where both
# contain nonmissing, nonnegative population counts.

comparison <- sf::st_drop_geometry(
  result[
    ,
    c(
      "buurtcode",
      "buurtnaam",
      "population_2025_reference",
      "population_2025",
      "reference_population_discrepancy"
    )
  ]
)

comparison <- comparison[
  !is.na(comparison$reference_population_discrepancy),
  ,
  drop = FALSE
]

comparison <- comparison[
  order(
    -abs(comparison$reference_population_discrepancy)
  ),
  ,
  drop = FALSE
]

write.csv(
  comparison,
  file.path(
    logs_dir, "06_population_source_comparison.csv"
  ),
  row.names = FALSE
)

cat("\n=== 2025 SOURCE COMPARISON ===\n")
cat("Comparable neighborhoods:", nrow(comparison), "\n")

if (nrow(comparison) > 0L) {
  cat(
    "Maximum absolute difference:",
    max(abs(comparison$reference_population_discrepancy)),
    "\n"
  )
  cat("Largest discrepancies:\n")
  print(utils::head(comparison, 10), row.names = FALSE)
} else {
  cat("No comparable reference records.\n")
}

# 09 | HISTORICAL POPULATION CONTEXT -------------------------

# This is coverage among observed 2015 records,
# not full municipal coverage.

observed_2015_total <- sum(
  d2015$population, na.rm = TRUE
)

aging_codes <- result$buurtcode[
  result$valid_aging_pair
]

observed_2015_aging_population <- sum(
  d2015$population[
    d2015$buurtcode %in% aging_codes
  ],
  na.rm = TRUE
)

cat("\n=== HISTORICAL COVERAGE CONTEXT ===\n")
cat("Observed 2015 population:",
    observed_2015_total, "\n")
cat("Observed 2015 population in valid aging pairs:",
    observed_2015_aging_population, "\n")

if (observed_2015_total > 0) {
  cat(
    "Observed-universe 2015 aging coverage (%):",
    round(
      100 * observed_2015_aging_population /
        observed_2015_total,
      4
    ),
    "\n"
  )
}

# 10 | VALIDATION TABLE --------------------------------------

validation <- data.frame(
  check = c(
    "reference_neighborhoods",
    "historical_neighborhoods",
    "valid_population_pairs",
    "valid_household_pairs",
    "valid_aging_pairs",
    "missing_reference_population",
    "negative_reference_sentinel_records",
    "known_reference_population_total",
    "known_reference_population_aging_coverage_pct"
  ),
  value = as.character(c(
    nrow(result),
    sum(result$has_demographic_series),
    sum(population_pair),
    sum(household_pair),
    sum(aging_pair),
    sum(!valid_ref),
    sum(negative_reference),
    known_reference_total,
    coverage$known_reference_population_coverage_pct[
      coverage$indicator == "valid_aging_pair"
    ]
  )),
  stringsAsFactors = FALSE
)

write.csv(
  validation,
  file.path(
    logs_dir, "06_demographic_validation.csv"
  ),
  row.names = FALSE
)

cat("\n=== DEMOGRAPHIC CHANGE VALIDATION ===\n")
print(validation, row.names = FALSE)

# 11 | SAVE OUTPUTS ------------------------------------------

result <- result[
  order(result$buurtcode),
  ,
  drop = FALSE
]

csv_output <- file.path(
  processed_dir,
  "rotterdam_demographic_change_2015_2025.csv"
)

gpkg_output <- file.path(
  processed_dir,
  "rotterdam_demographic_change_2015_2025.gpkg"
)

write.csv(
  sf::st_drop_geometry(result),
  csv_output,
  row.names = FALSE,
  na = ""
)

# Overwrite only this script's generated GeoPackage.
# Do not modify the original reference geography.

if (file.exists(gpkg_output)) {
  unlink(gpkg_output)
}

sf::st_write(
  result,
  gpkg_output,
  layer = "rotterdam_demographic_change_2015_2025",
  quiet = TRUE
)

if (!file.exists(csv_output) ||
    !file.exists(gpkg_output)) {
  stop("Processed outputs were not saved.")
}

# 12 | FINAL REPORT ------------------------------------------

cat("\n=== SCRIPT 06 VALIDATION ===\n")
cat("Project: PASS\n")
cat("Geographic reference: PASS\n")
cat("Demographic input: PASS\n")
cat("Neighborhoods retained:", nrow(result), "\n")
cat("Population change observations:",
    sum(!is.na(result$population_change_absolute)),
    "\n")
cat("Household change observations:",
    sum(!is.na(result$household_change_absolute)),
    "\n")
cat("Aging change observations:",
    sum(!is.na(result$aging_change_pp)),
    "\n")
cat("Reference sentinel values audited:",
    sum(negative_reference), "\n")
cat("CSV output: SAVED\n")
cat("GeoPackage output: SAVED\n")
cat("Coverage audit: SAVED\n")
cat("Quality flags: SAVED\n")
cat("Final demographic approval: PENDING REVIEW\n")
cat("Flood analysis: NOT STARTED\n")

cat("\n=== SCRIPT 06 COMPLETE ===\n")

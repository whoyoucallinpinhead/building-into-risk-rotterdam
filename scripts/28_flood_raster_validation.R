
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 28 — FLOOD RASTER VALIDATION
# ============================================================
#
# Purpose:
# Audit the 2026 Climate Impact Atlas / LIWO raster
# and verify consistency with residential building data.
#
# Outputs:
# outputs/tables/28_flood_raster_metadata.csv
# outputs/tables/28_flood_raster_value_distribution.csv
# outputs/tables/28_flood_raster_building_validation.csv
# docs/28_flood_raster_validation_report.txt
# logs/28_flood_raster_validation.txt
#
# IMPORTANT:
# This script does not assume NoData = zero flooding.
# Raster values and units are not modified.
#
# No downloads. No maps. No ggplot2.
# ============================================================

cat("\n=== SCRIPT 28 START ===\n")

# 01 | PROJECT AND PACKAGES ----------------------------------

root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

stopifnot(
  basename(root) ==
    "Building Into Risk in Rotterdam | GIS + R"
)

for (pkg in c("terra", "sf")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Required package missing: ", pkg)
  }
}

# 02 | FILE PATHS --------------------------------------------

raster_file <- file.path(
  root,
  "data/processed/rotterdam_flood_depth_kleine_kans.tif"
)

building_file <- file.path(
  root,
  "data/processed/rotterdam_residential_flood_exposure.gpkg"
)

metadata_csv <- file.path(
  root,
  "outputs/tables/28_flood_raster_metadata.csv"
)

distribution_csv <- file.path(
  root,
  "outputs/tables/28_flood_raster_value_distribution.csv"
)

building_csv <- file.path(
  root,
  "outputs/tables/28_flood_raster_building_validation.csv"
)

report_file <- file.path(
  root,
  "docs/28_flood_raster_validation_report.txt"
)

log_file <- file.path(
  root,
  "logs/28_flood_raster_validation.txt"
)

stopifnot(
  file.exists(raster_file),
  file.exists(building_file)
)

# 03 | READ RASTER -------------------------------------------

cat("\n=== RASTER METADATA ===\n")

r <- terra::rast(raster_file)

stopifnot(
  terra::nlyr(r) == 1L
)

raster_crs <- terra::crs(r)

raster_epsg <- sf::st_crs(raster_crs)$epsg

raster_resolution <- terra::res(r)
raster_extent <- terra::ext(r)

raster_nrow <- terra::nrow(r)
raster_ncol <- terra::ncol(r)
raster_cells <- terra::ncell(r)

raster_units <- tryCatch(
  terra::units(r),
  error = function(e) NA_character_
)

raster_units <- paste(
  as.character(raster_units),
  collapse = "; "
)

if (!nzchar(raster_units)) {
  raster_units <- NA_character_
}

nodata_flag <- tryCatch(
  terra::NAflag(r),
  error = function(e) NA_real_
)

nodata_flag_text <- paste(
  as.character(nodata_flag),
  collapse = "; "
)

cat("Raster:", basename(raster_file), "\n")
cat("EPSG:", raster_epsg, "\n")
cat("Rows:", raster_nrow, "\n")
cat("Columns:", raster_ncol, "\n")
cat("Total cells:", raster_cells, "\n")
cat(
  "Resolution:",
  paste(raster_resolution, collapse = " x "),
  "\n"
)
cat("Declared units:", raster_units, "\n")
cat("NoData flag:", nodata_flag_text, "\n")

if (is.na(raster_epsg) || raster_epsg != 28992) {
  stop("Raster CRS is not EPSG:28992.")
}

if (!all(abs(raster_resolution - 5) < 0.001)) {
  stop("Unexpected raster resolution.")
}

# 04 | COMPLETE RASTER VALUE AUDIT ---------------------------

cat("\n=== RASTER VALUE AUDIT ===\n")

# The cropped raster contains approximately 36 million
# cells. Read values once for an exact distribution audit.

values <- terra::values(
  r,
  mat = FALSE
)

stopifnot(
  length(values) == raster_cells
)

valid <- is.finite(values)
missing <- is.na(values)
nonfinite_nonmissing <- !is.finite(values) & !is.na(values)

valid_values <- values[valid]

n_valid <- length(valid_values)
n_missing <- sum(missing)
n_nonfinite <- sum(nonfinite_nonmissing)

n_negative <- sum(valid_values < 0)
n_zero <- sum(valid_values == 0)
n_positive <- sum(valid_values > 0)

stopifnot(
  n_valid + n_missing + n_nonfinite == raster_cells
)

if (n_valid == 0L) {
  stop("Raster contains no finite values.")
}

raster_min <- min(valid_values)
raster_max <- max(valid_values)
raster_mean <- mean(valid_values)
raster_median <- median(valid_values)

cat("Finite cells:", n_valid, "\n")
cat("NoData / NA cells:", n_missing, "\n")
cat("Other nonfinite cells:", n_nonfinite, "\n")
cat("Negative cells:", n_negative, "\n")
cat("Zero cells:", n_zero, "\n")
cat("Positive cells:", n_positive, "\n")

cat(
  "Minimum finite value:",
  round(raster_min, 6),
  "\n"
)

cat(
  "Maximum finite value:",
  round(raster_max, 6),
  "\n"
)

cat(
  "Mean finite value:",
  round(raster_mean, 6),
  "\n"
)

cat(
  "Median finite value:",
  round(raster_median, 6),
  "\n"
)

# 05 | RASTER VALUE DISTRIBUTION -----------------------------

cat("\n=== VALUE DISTRIBUTION ===\n")

# Numerical intervals only.
# These labels do NOT assert that raster units
# have been independently verified as meters.

breaks <- c(
  -Inf,
  0,
  0.5,
  1,
  1.5,
  2,
  5,
  Inf
)

labels <- c(
  "Negative",
  "Exactly zero",
  "Above 0 to 0.5",
  "Above 0.5 to 1",
  "Above 1 to 1.5",
  "Above 1.5 to 2",
  "Above 2 to 5",
  "Above 5"
)

# Use explicit conditions so zero and negative
# values remain separate categories.

distribution <- data.frame(
  category = c(labels, "NoData / NA"),
  cells = c(
    n_negative,
    n_zero,
    sum(valid_values > 0 & valid_values <= 0.5),
    sum(valid_values > 0.5 & valid_values <= 1),
    sum(valid_values > 1 & valid_values <= 1.5),
    sum(valid_values > 1.5 & valid_values <= 2),
    sum(valid_values > 2 & valid_values <= 5),
    sum(valid_values > 5),
    n_missing
  ),
  stringsAsFactors = FALSE
)

distribution$percent_of_all_cells <-
  100 * distribution$cells / raster_cells

stopifnot(
  sum(distribution$cells) ==
    raster_cells - n_nonfinite
)

write.csv(
  distribution,
  distribution_csv,
  row.names = FALSE
)

print(
  distribution,
  row.names = FALSE,
  digits = 5
)

# 06 | SAVE METADATA -----------------------------------------

metadata <- data.frame(
  property = c(
    "source_file",
    "epsg",
    "rows",
    "columns",
    "total_cells",
    "resolution_x",
    "resolution_y",
    "extent_xmin",
    "extent_xmax",
    "extent_ymin",
    "extent_ymax",
    "declared_units",
    "nodata_flag",
    "finite_cells",
    "missing_cells",
    "negative_cells",
    "zero_cells",
    "positive_cells",
    "minimum_finite_value",
    "maximum_finite_value",
    "mean_finite_value",
    "median_finite_value"
  ),
  value = as.character(c(
    basename(raster_file),
    raster_epsg,
    raster_nrow,
    raster_ncol,
    raster_cells,
    raster_resolution[1],
    raster_resolution[2],
    raster_extent[1],
    raster_extent[2],
    raster_extent[3],
    raster_extent[4],
    raster_units,
    nodata_flag_text,
    n_valid,
    n_missing,
    n_negative,
    n_zero,
    n_positive,
    raster_min,
    raster_max,
    raster_mean,
    raster_median
  )),
  stringsAsFactors = FALSE
)

write.csv(
  metadata,
  metadata_csv,
  row.names = FALSE
)

# 07 | READ RESIDENTIAL BUILDINGS ----------------------------

cat("\n=== BUILDING-LEVEL VALIDATION ===\n")

buildings <- sf::st_read(
  building_file,
  layer = "rotterdam_residential_flood_exposure",
  quiet = TRUE
)

stopifnot(
  nrow(buildings) == 119117L,
  sf::st_crs(buildings)$epsg == 28992,
  !anyDuplicated(buildings$bag_id),
  "flood_depth_raw" %in% names(buildings)
)

saved_depth <- as.numeric(
  buildings$flood_depth_raw
)

cat("Residential buildings:", nrow(buildings), "\n")

# 08 | RE-EXTRACT RASTER AT BUILDING POINTS ------------------

cat("\n=== RE-EXTRACTING RASTER VALUES ===\n")

# Re-extract values independently from the final
# cropped raster to check saved exposure fields.

building_vect <- terra::vect(buildings)

extracted <- terra::extract(
  r,
  building_vect,
  method = "simple"
)

if (nrow(extracted) != nrow(buildings)) {
  stop("Raster extraction returned unexpected row count.")
}

if (!"ID" %in% names(extracted)) {
  stop("Extraction ID field missing.")
}

if (!identical(
  as.integer(extracted$ID),
  seq_len(nrow(buildings))
)) {
  stop("Extraction order does not match building order.")
}

value_columns <- setdiff(
  names(extracted),
  "ID"
)

if (length(value_columns) != 1L) {
  stop("Expected exactly one raster value column.")
}

fresh_depth <- as.numeric(
  extracted[[value_columns]]
)

# 09 | COMPARE SAVED AND FRESH VALUES ------------------------

cat("\n=== EXTRACTION CONSISTENCY ===\n")

saved_missing <- is.na(saved_depth)
fresh_missing <- is.na(fresh_depth)

missing_agreement <- identical(
  saved_missing,
  fresh_missing
)

both_numeric <- which(
  !saved_missing & !fresh_missing
)

difference <- abs(
  saved_depth[both_numeric] -
    fresh_depth[both_numeric]
)

tolerance <- 1e-5

mismatched_numeric <- sum(
  !is.finite(difference) |
    difference > tolerance
)

max_difference <- if (length(difference) > 0L) {
  max(difference)
} else {
  NA_real_
}

cat(
  "Saved numeric values:",
  sum(!saved_missing),
  "\n"
)

cat(
  "Fresh numeric values:",
  sum(!fresh_missing),
  "\n"
)

cat(
  "Saved positive values:",
  sum(saved_depth > 0, na.rm = TRUE),
  "\n"
)

cat(
  "Fresh positive values:",
  sum(fresh_depth > 0, na.rm = TRUE),
  "\n"
)

cat(
  "Missingness agreement:",
  missing_agreement,
  "\n"
)

cat(
  "Numeric mismatches:",
  mismatched_numeric,
  "\n"
)

cat(
  "Maximum absolute difference:",
  max_difference,
  "\n"
)

extraction_pass <- (
  missing_agreement &&
    mismatched_numeric == 0L
)

if (!extraction_pass) {
  stop(
    "Building-level extraction does not agree ",
    "with the saved exposure dataset."
  )
}

# 10 | BUILDING COVERAGE SUMMARY -----------------------------

building_validation <- data.frame(
  metric = c(
    "residential_buildings",
    "saved_positive_depth",
    "saved_recorded_zero",
    "saved_nodata",
    "fresh_positive_depth",
    "fresh_recorded_zero",
    "fresh_nodata",
    "missingness_agreement",
    "numeric_mismatches",
    "maximum_absolute_difference",
    "extraction_pass"
  ),
  value = as.character(c(
    nrow(buildings),
    sum(saved_depth > 0, na.rm = TRUE),
    sum(saved_depth == 0, na.rm = TRUE),
    sum(saved_missing),
    sum(fresh_depth > 0, na.rm = TRUE),
    sum(fresh_depth == 0, na.rm = TRUE),
    sum(fresh_missing),
    missing_agreement,
    mismatched_numeric,
    max_difference,
    extraction_pass
  )),
  stringsAsFactors = FALSE
)

write.csv(
  building_validation,
  building_csv,
  row.names = FALSE
)

# 11 | INTERPRETATION GATES ----------------------------------

cat("\n=== INTERPRETATION GATES ===\n")

crs_verified <- raster_epsg == 28992

resolution_verified <- all(
  abs(raster_resolution - 5) < 0.001
)

values_nonnegative <- n_negative == 0L

building_extraction_verified <- extraction_pass

# Neither the value range nor the file name alone
# can independently establish the physical units.
#
# The NoData interpretation requires authoritative
# source documentation, not numerical inference.

units_verified_from_metadata <- (
  !is.na(raster_units) &&
    grepl(
      "^(m|metre|meter|metres|meters)$",
      trimws(raster_units),
      ignore.case = TRUE
    )
)

nodata_semantics_verified <- FALSE

cat("CRS verified:", crs_verified, "\n")
cat("Resolution verified:", resolution_verified, "\n")
cat("No negative values:", values_nonnegative, "\n")

cat(
  "Building extraction verified:",
  building_extraction_verified,
  "\n"
)

cat(
  "Meter units declared in raster metadata:",
  units_verified_from_metadata,
  "\n"
)

cat(
  "NoData semantics verified:",
  nodata_semantics_verified,
  "\n"
)

# 12 | WRITE VALIDATION REPORT -------------------------------

report <- c(
  "BUILDING INTO RISK IN ROTTERDAM",
  "SCRIPT 28 — FLOOD RASTER VALIDATION",
  paste("Audit date:", Sys.Date()),
  "",
  "1. SOURCE",
  "Climate Impact Atlas / LIWO 2026",
  "Scenario: Overstromingsdiepte | kleine kans",
  paste("Local raster:", basename(raster_file)),
  "",
  "2. SPATIAL METADATA",
  paste("EPSG:", raster_epsg),
  paste("Rows:", raster_nrow),
  paste("Columns:", raster_ncol),
  paste(
    "Resolution:",
    paste(raster_resolution, collapse = " x ")
  ),
  paste("Declared units:", raster_units),
  paste("NoData flag:", nodata_flag_text),
  "",
  "3. RASTER VALUES",
  paste("Finite cells:", n_valid),
  paste("Missing cells:", n_missing),
  paste("Negative cells:", n_negative),
  paste("Zero cells:", n_zero),
  paste("Positive cells:", n_positive),
  paste("Minimum:", raster_min),
  paste("Maximum:", raster_max),
  paste("Mean:", raster_mean),
  paste("Median:", raster_median),
  "",
  "4. RESIDENTIAL BUILDING EXTRACTION",
  paste("Buildings:", nrow(buildings)),
  paste(
    "Saved positive:",
    sum(saved_depth > 0, na.rm = TRUE)
  ),
  paste(
    "Saved zero:",
    sum(saved_depth == 0, na.rm = TRUE)
  ),
  paste("Saved NoData:", sum(saved_missing)),
  paste("Extraction pass:", extraction_pass),
  "",
  "5. VERIFIED FINDINGS",
  paste("CRS verified:", crs_verified),
  paste("Resolution verified:", resolution_verified),
  paste("Nonnegative values:", values_nonnegative),
  paste(
    "Extraction verified:",
    building_extraction_verified
  ),
  paste(
    "Meter units declared in metadata:",
    units_verified_from_metadata
  ),
  "",
  "6. UNRESOLVED INTERPRETATION",
  "NoData semantics are not established by this audit.",
  "NoData must not automatically be interpreted as",
  "zero flooding, no hazard, or flood-free conditions.",
  "",
  "The raster's numerical range alone cannot verify",
  "that its values represent meters of flood depth.",
  "Authoritative source documentation is required.",
  "",
  "7. CURRENT ANALYTICAL INTERPRETATION",
  "Positive modeled flood-depth observations are",
  "counted at residential building point locations.",
  "NoData remains a separate classification.",
  "",
  "The reported positive-depth percentage uses all",
  "residential buildings as its denominator.",
  "It is not an annual flood probability.",
  "",
  "The small-probability flood scenario is not a",
  "building-specific prediction of future flooding.",
  "",
  "8. PUBLICATION LIMITATIONS",
  "NoData meaning must be verified or disclosed.",
  "Building-level exposure is based on point sampling.",
  "Neighborhood correlations are descriptive.",
  "No causal relationship is established.",
  "No flood damages or vulnerability index are modeled."
)

writeLines(
  report,
  report_file
)

writeLines(
  c(
    paste("Script 28 run:", Sys.time()),
    paste("Raster cells:", raster_cells),
    paste("Finite cells:", n_valid),
    paste("Missing cells:", n_missing),
    paste("Raster maximum:", raster_max),
    paste("Buildings:", nrow(buildings)),
    paste("Extraction pass:", extraction_pass),
    paste(
      "Units declared as meters:",
      units_verified_from_metadata
    ),
    paste(
      "NoData semantics verified:",
      nodata_semantics_verified
    )
  ),
  log_file
)

# 13 | FINAL VALIDATION --------------------------------------

stopifnot(
  file.exists(metadata_csv),
  file.exists(distribution_csv),
  file.exists(building_csv),
  file.exists(report_file),
  file.exists(log_file),
  crs_verified,
  resolution_verified,
  building_extraction_verified
)

cat("\n=== SCRIPT 28 FINAL VALIDATION ===\n")

cat("Raster CRS: PASS\n")
cat("Raster resolution: PASS\n")
cat("Building extraction: PASS\n")

cat(
  "Units declared as meters:",
  units_verified_from_metadata,
  "\n"
)

cat(
  "NoData semantics verified:",
  nodata_semantics_verified,
  "\n"
)

cat("Existing datasets modified: NONE\n")
cat("Downloads: NONE\n")
cat("Plots generated: NONE\n")

cat("\n=== SCRIPT 28 COMPLETE ===\n")


# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 20 — RESIDENTIAL FLOOD EXPOSURE PREPARATION
# ============================================================
#
# Purpose:
# Prepare validated residential BAG buildings for
# subsequent intersection with modeled flood-depth data.
#
# Outputs:
# data/processed/rotterdam_residential_exposure_points.gpkg
# outputs/tables/20_residential_exposure_readiness.csv
# logs/20_residential_exposure_preparation.txt
#
# No flood exposure is estimated in this script.
# ============================================================

cat("\n=== SCRIPT 20 START ===\n")

# 01 | PROJECT -----------------------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"

root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

if (basename(root) != project_name) {
  stop("Incorrect RStudio project: ", root)
}

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Package sf is required.")
}

bag_file <- file.path(
  root, "data", "processed",
  "rotterdam_bag_panden.gpkg"
)

buurt_file <- file.path(
  root, "data", "processed",
  "rotterdam_buurten_2025.gpkg"
)

output_gpkg <- file.path(
  root, "data", "processed",
  "rotterdam_residential_exposure_points.gpkg"
)

output_table <- file.path(
  root, "outputs", "tables",
  "20_residential_exposure_readiness.csv"
)

output_log <- file.path(
  root, "logs",
  "20_residential_exposure_preparation.txt"
)

stopifnot(
  file.exists(bag_file),
  file.exists(buurt_file),
  dir.exists(dirname(output_gpkg)),
  dir.exists(dirname(output_table)),
  dir.exists(dirname(output_log))
)

# 02 | READ RESIDENTIAL BUILDINGS ----------------------------

cat("\n=== LOADING RESIDENTIAL BAG BUILDINGS ===\n")

buildings <- sf::st_read(
  bag_file,
  query = paste(
    "SELECT",
    "bag_id,",
    "bouwjaar,",
    "construction_cohort,",
    "geom",
    "FROM rotterdam_bag_panden",
    "WHERE residential_in_use_preliminary = 1"
  ),
  quiet = TRUE
)

cat("Residential buildings:", nrow(buildings), "\n")

if (nrow(buildings) != 119117L) {
  stop("Residential building count differs from validation.")
}

if (anyDuplicated(buildings$bag_id)) {
  stop("Duplicate BAG building identifiers.")
}

if (sf::st_crs(buildings)$epsg != 28992) {
  stop("Expected EPSG:28992 for BAG buildings.")
}

if (any(sf::st_is_empty(buildings))) {
  stop("Empty building geometries detected.")
}

# 03 | VALIDATE CONSTRUCTION COHORTS -------------------------

cat("\n=== CONSTRUCTION COHORT VALIDATION ===\n")

expected_cohorts <- c(
  "Pre-2000",
  "2000-2014",
  "2015+"
)

# The stored labels are retained exactly as supplied.
# Cohort checks use construction years independently.

building_year <- suppressWarnings(
  as.integer(as.character(buildings$bouwjaar))
)

if (anyNA(building_year)) {
  stop("Residential buildings have missing construction years.")
}

cohort <- ifelse(
  building_year < 2000,
  "Pre-2000",
  ifelse(
    building_year <= 2014,
    "2000-2014",
    "2015+"
  )
)

counts <- table(
  factor(cohort, levels = expected_cohorts)
)

print(counts)

if (!identical(
  as.integer(counts),
  c(101215L, 11150L, 6752L)
)) {
  stop("Construction cohort counts differ from Script 15.")
}

# 04 | CREATE BUILDING REPRESENTATIVE POINTS ----------------

cat("\n=== CREATING BUILDING POINTS ===\n")

# Point-on-surface guarantees a point lies on or within
# the building footprint, unlike a geometric centroid
# which can fall outside irregular polygons.
#
# The point represents the building for screening.
# It is NOT a measurement of building-wide flood depth.

points <- suppressWarnings(
  sf::st_point_on_surface(buildings)
)

rm(buildings)
invisible(gc(verbose = FALSE))

if (nrow(points) != 119117L) {
  stop("Building point count changed.")
}

if (any(sf::st_is_empty(points))) {
  stop("Empty building points detected.")
}

points$construction_cohort <- cohort

points$residential_definition <-
  "In-use BAG pand with registered woonfunctie"

points$exposure_method <-
  "Representative point on building footprint"

# 05 | LINK BUILDINGS TO NEIGHBORHOODS -----------------------

cat("\n=== LINKING TO ROTTERDAM NEIGHBORHOODS ===\n")

buurten <- sf::st_read(
  buurt_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

if (nrow(buurten) != 92L) {
  stop("Expected 92 neighborhoods.")
}

if (!("buurtcode" %in% names(buurten))) {
  stop("Neighborhood code field is missing.")
}

if (!("buurtnaam" %in% names(buurten))) {
  stop("Neighborhood name field is missing.")
}

if (anyDuplicated(buurten$buurtcode)) {
  stop("Duplicate neighborhood codes.")
}

if (sf::st_crs(buurten)$epsg != 28992) {
  stop("Neighborhood CRS differs from EPSG:28992.")
}

# st_intersects returns sparse candidate matches.
# This avoids a large dense spatial relationship matrix.

matches <- sf::st_intersects(
  points,
  buurten,
  sparse = TRUE
)

match_counts <- lengths(matches)

multiple_matches <- sum(match_counts > 1L)
unmatched <- sum(match_counts == 0L)

if (multiple_matches > 0L) {
  stop(
    "Some building points match multiple neighborhoods. ",
    "Resolve boundaries before assigning neighborhood IDs."
  )
}

matched_index <- rep(
  NA_integer_,
  nrow(points)
)

has_match <- match_counts == 1L

matched_index[has_match] <- vapply(
  matches[has_match],
  function(x) x[[1]],
  integer(1)
)

points$buurtcode <- as.character(
  buurten$buurtcode[matched_index]
)

points$buurtnaam <- as.character(
  buurten$buurtnaam[matched_index]
)

cat("Neighborhoods:", nrow(buurten), "\n")
cat("Matched buildings:", sum(has_match), "\n")
cat("Unmatched buildings:", unmatched, "\n")
cat("Multiple matches:", multiple_matches, "\n")

# Retain unmatched points in the building-level
# dataset; do not invent a neighborhood assignment.

# 06 | WRITE ANALYSIS-READY GEOPACKAGE -----------------------

cat("\n=== SAVING EXPOSURE POINTS ===\n")

# Write to a temporary file first so an unsuccessful
# run does not destroy an existing validated output.

temp_gpkg <- file.path(
  dirname(output_gpkg),
  "20_residential_exposure_points_temp.gpkg"
)

if (file.exists(temp_gpkg)) {
  unlink(temp_gpkg)
}

sf::st_write(
  points,
  temp_gpkg,
  layer = "rotterdam_residential_exposure_points",
  driver = "GPKG",
  quiet = TRUE
)

if (!file.exists(temp_gpkg)) {
  stop("Temporary GeoPackage was not created.")
}

# Validate the newly written file before replacement.

check <- sf::st_read(
  temp_gpkg,
  layer = "rotterdam_residential_exposure_points",
  quiet = TRUE
)

if (
  nrow(check) != 119117L ||
  anyDuplicated(check$bag_id) ||
  sf::st_crs(check)$epsg != 28992 ||
  any(sf::st_is_empty(check))
) {
  stop("GeoPackage validation failed.")
}

rm(check)
invisible(gc(verbose = FALSE))

if (file.exists(output_gpkg)) {
  unlink(output_gpkg)
}

if (!file.rename(temp_gpkg, output_gpkg)) {
  stop("Could not move validated GeoPackage to output path.")
}

# 07 | SUMMARY TABLE -----------------------------------------

readiness <- data.frame(
  construction_cohort = expected_cohorts,
  residential_buildings = as.integer(counts),
  matched_to_neighborhood = vapply(
    expected_cohorts,
    function(x) {
      sum(
        cohort == x &
          !is.na(points$buurtcode)
      )
    },
    integer(1)
  ),
  unmatched_to_neighborhood = vapply(
    expected_cohorts,
    function(x) {
      sum(
        cohort == x &
          is.na(points$buurtcode)
      )
    },
    integer(1)
  ),
  flood_depth_available = FALSE,
  flood_exposure_calculated = FALSE,
  stringsAsFactors = FALSE
)

write.csv(
  readiness,
  output_table,
  row.names = FALSE
)

# 08 | LOG ---------------------------------------------------

log_lines <- c(
  "SCRIPT 20 — RESIDENTIAL FLOOD EXPOSURE PREPARATION",
  paste("Date:", Sys.Date()),
  paste("Project:", root),
  paste("Residential buildings:", nrow(points)),
  paste("Matched neighborhoods:", sum(has_match)),
  paste("Unmatched buildings:", unmatched),
  paste("Multiple matches:", multiple_matches),
  paste("CRS:", sf::st_crs(points)$epsg),
  paste("Output:", output_gpkg),
  "Flood-depth raster: NOT YET ACQUIRED",
  "Flood exposure: NOT YET CALCULATED",
  "Building representative points are screening locations.",
  "They do not capture within-footprint flood variation."
)

writeLines(
  log_lines,
  output_log
)

# 09 | FINAL VALIDATION --------------------------------------

cat("\n=== SCRIPT 20 VALIDATION ===\n")

cat("Residential points:", nrow(points), "\n")
cat("Neighborhoods:", nrow(buurten), "\n")
cat("Matched buildings:", sum(has_match), "\n")
cat("Unmatched buildings:", unmatched, "\n")

cat(
  "GeoPackage size (MB):",
  round(
    file.info(output_gpkg)$size / 1024^2,
    2
  ),
  "\n"
)

cat("CRS: EPSG:28992\n")
cat("Flood exposure calculated: NO\n")
cat("New downloads: NONE\n")

cat("\n=== SCRIPT 20 COMPLETE ===\n")

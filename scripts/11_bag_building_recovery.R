
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 11 — BAG BUILDING RECOVERY
# ============================================================
#
# Purpose:
# Recover the already-processed BAG building inventory
# from Script 10 without another API download.
#
# Outputs:
# data/processed/rotterdam_bag_panden.gpkg
# logs/11_bag_building_recovery.csv
# logs/11_bag_status_counts.csv
# logs/11_bag_construction_cohorts.csv
#
# Residential classification based on pand.gebruiksdoel
# is preliminary, pending linkage validation.
#
# No downloads. No plots.
# ============================================================

cat("\n=== SCRIPT 11 START ===\n")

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
  stop("Package 'sf' is required.")
}

processed_dir <- file.path(root, "data", "processed")
logs_dir <- file.path(root, "logs")

stopifnot(
  dir.exists(processed_dir),
  dir.exists(logs_dir)
)

# 02 | RECOVER EXISTING OBJECT -------------------------------

if (!exists(
  "panden",
  envir = .GlobalEnv,
  inherits = FALSE
)) {
  stop(
    "The processed 'panden' object is not in the ",
    "RStudio Environment. Do not rerun Script 10. ",
    "We can recover from the completed tile cache."
  )
}

buildings <- get(
  "panden",
  envir = .GlobalEnv,
  inherits = FALSE
)

if (!inherits(buildings, "sf")) {
  stop("'panden' is not an sf spatial object.")
}

required <- c(
  "identificatie",
  "bouwjaar",
  "status",
  "gebruiksdoel"
)

missing <- setdiff(required, names(buildings))

if (length(missing) > 0L) {
  stop(
    "Missing BAG fields: ",
    paste(missing, collapse = ", ")
  )
}

cat("\n=== RECOVERED INVENTORY ===\n")
cat("Building records:", nrow(buildings), "\n")
cat("CRS:", sf::st_crs(buildings)$epsg, "\n")

if (sf::st_crs(buildings)$epsg != 28992) {
  stop("Expected EPSG:28992.")
}

# 03 | NORMALIZE BAG ATTRIBUTE VALUES -----------------------

# BAG API attributes may contain nested JSON lists.
# Convert only the required attributes to simple
# text values; preserve spatial geometries.

flatten_value <- function(x) {
  
  if (is.null(x) || length(x) == 0L) {
    return(NA_character_)
  }
  
  values <- unlist(
    x,
    recursive = TRUE,
    use.names = FALSE
  )
  
  if (length(values) == 0L) {
    return(NA_character_)
  }
  
  values <- as.character(values)
  
  values <- values[
    !is.na(values) & nzchar(trimws(values))
  ]
  
  if (length(values) == 0L) {
    return(NA_character_)
  }
  
  paste(unique(values), collapse = ";")
}

normalize_field <- function(x) {
  
  if (is.list(x)) {
    return(vapply(
      x,
      flatten_value,
      character(1)
    ))
  }
  
  as.character(x)
}

ids <- normalize_field(buildings$identificatie)
years_raw <- normalize_field(buildings$bouwjaar)
statuses <- normalize_field(buildings$status)
uses <- normalize_field(buildings$gebruiksdoel)

if (
  anyNA(ids) ||
  any(!nzchar(ids)) ||
  anyDuplicated(ids) > 0L
) {
  stop("BAG identifiers are missing or duplicated.")
}

years <- suppressWarnings(
  as.integer(years_raw)
)

valid_year <- (
  !is.na(years) &
    years >= 1500L &
    years <= 2026L
)

# 04 | CONSTRUCTION COHORTS ----------------------------------

cohort <- rep(
  NA_character_,
  length(years)
)

cohort[
  valid_year & years < 2000L
] <- "Pre-2000"

cohort[
  valid_year &
    years >= 2000L &
    years <= 2014L
] <- "2000-2014"

cohort[
  valid_year & years >= 2015L
] <- "2015+"

# 05 | PRELIMINARY RESIDENTIAL CLASSIFICATION ----------------

# Match woonfunctie as a complete use label.
# Do not match arbitrary text containing the word.
# BAG can report multiple uses for one building.

residential_use <- (
  !is.na(uses) &
    grepl(
      "(^|[,;[:space:]])woonfunctie($|[,;[:space:]])",
      uses,
      ignore.case = TRUE
    )
)

in_use <- statuses %in% c(
  "Pand in gebruik",
  "Pand in gebruik (niet ingemeten)"
)

residential_in_use <- (
  residential_use & in_use
)

# Classification is preliminary until the
# pand-to-verblijfsobject relationship is audited.

# 06 | BUILD CLEAN SPATIAL DATASET ---------------------------

clean <- sf::st_sf(
  bag_id = ids,
  bouwjaar = years,
  status = statuses,
  gebruiksdoel = uses,
  construction_cohort = cohort,
  residential_use_preliminary = residential_use,
  in_use = in_use,
  residential_in_use_preliminary =
    residential_in_use,
  geometry = sf::st_geometry(buildings)
)

sf::st_crs(clean) <- sf::st_crs(buildings)

# Explicitly verify no ordinary list columns remain.
# The geometry column is intentionally an sfc object.

ordinary_columns <- sf::st_drop_geometry(clean)

remaining_list_columns <- names(
  ordinary_columns
)[
  vapply(
    ordinary_columns,
    is.list,
    logical(1)
  )
]

if (length(remaining_list_columns) > 0L) {
  stop(
    "Unexpected list columns: ",
    paste(
      remaining_list_columns,
      collapse = ", "
    )
  )
}

# 07 | VALIDATION --------------------------------------------

if (nrow(clean) != nrow(buildings)) {
  stop("Building count changed during recovery.")
}

if (anyDuplicated(clean$bag_id) > 0L) {
  stop("Duplicate building identifiers.")
}

geometry_valid <- sf::st_is_valid(clean)

if (anyNA(geometry_valid) ||
    !all(geometry_valid)) {
  stop("Invalid or missing building geometries.")
}

status_counts <- as.data.frame(
  table(
    status = clean$status,
    useNA = "ifany"
  ),
  stringsAsFactors = FALSE
)

cohort_counts <- as.data.frame(
  table(
    cohort = clean$construction_cohort,
    useNA = "ifany"
  ),
  stringsAsFactors = FALSE
)

validation <- data.frame(
  metric = c(
    "total_buildings",
    "unique_building_ids",
    "valid_construction_year",
    "missing_or_invalid_year",
    "in_use_buildings",
    "residential_use_preliminary",
    "residential_in_use_preliminary",
    "missing_use_information",
    "valid_geometries",
    "duplicate_ids"
  ),
  count = c(
    nrow(clean),
    length(unique(clean$bag_id)),
    sum(valid_year),
    sum(!valid_year),
    sum(in_use),
    sum(residential_use),
    sum(residential_in_use),
    sum(is.na(uses) | !nzchar(trimws(uses))),
    sum(geometry_valid),
    sum(duplicated(clean$bag_id))
  ),
  stringsAsFactors = FALSE
)

cat("\n=== CONSTRUCTION COHORT AUDIT ===\n")
print(cohort_counts, row.names = FALSE)

cat("\n=== RESIDENTIAL CLASSIFICATION AUDIT ===\n")
print(
  validation,
  row.names = FALSE
)

# 08 | WRITE GEOPACKAGE --------------------------------------

output_file <- file.path(
  processed_dir,
  "rotterdam_bag_panden.gpkg"
)

temp_file <- tempfile(
  pattern = "bag_recovery_",
  tmpdir = processed_dir,
  fileext = ".gpkg"
)

cat("\n=== WRITING GEOPACKAGE ===\n")

sf::st_write(
  clean,
  temp_file,
  layer = "rotterdam_bag_panden",
  quiet = TRUE
)

if (!file.exists(temp_file)) {
  stop("GeoPackage was not created.")
}

# Validate the written file before replacing anything.

written_count <- nrow(
  sf::st_read(
    temp_file,
    layer = "rotterdam_bag_panden",
    query = paste0(
      "SELECT bag_id FROM ",
      "rotterdam_bag_panden"
    ),
    quiet = TRUE
  )
)

if (written_count != nrow(clean)) {
  stop(
    "GeoPackage row count mismatch. ",
    "Existing output has not been replaced."
  )
}

# Preserve any existing output until validation passes.

if (file.exists(output_file)) {
  backup_file <- paste0(
    output_file,
    ".backup"
  )
  
  if (file.exists(backup_file)) {
    unlink(backup_file)
  }
  
  if (!file.rename(output_file, backup_file)) {
    stop("Could not back up existing GeoPackage.")
  }
  
  if (!file.rename(temp_file, output_file)) {
    file.rename(backup_file, output_file)
    stop("Could not finalize recovered GeoPackage.")
  }
  
  unlink(backup_file)
  
} else {
  
  if (!file.rename(temp_file, output_file)) {
    stop("Could not finalize recovered GeoPackage.")
  }
}

# 09 | SAVE AUDIT TABLES -------------------------------------

write.csv(
  validation,
  file.path(
    logs_dir,
    "11_bag_building_recovery.csv"
  ),
  row.names = FALSE
)

write.csv(
  status_counts,
  file.path(
    logs_dir,
    "11_bag_status_counts.csv"
  ),
  row.names = FALSE
)

write.csv(
  cohort_counts,
  file.path(
    logs_dir,
    "11_bag_construction_cohorts.csv"
  ),
  row.names = FALSE
)

cat("\n=== SCRIPT 11 VALIDATION ===\n")
cat("Processed building records:", nrow(clean), "\n")
cat("GeoPackage row count:", written_count, "\n")
cat("GeoPackage: SAVED\n")
cat("CRS: EPSG:28992\n")
cat("Duplicate identifiers: 0\n")
cat("Geometry validation: PASSED\n")
cat("Residential-use classification: PRELIMINARY\n")
cat("Additional API downloads: NONE\n")

cat("\n=== SCRIPT 11 COMPLETE ===\n")

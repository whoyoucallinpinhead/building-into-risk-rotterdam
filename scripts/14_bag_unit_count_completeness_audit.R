
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 14 — BAG UNIT COUNT COMPLETENESS AUDIT
# CORRECTED FULL REPLACEMENT
# ============================================================
# No API requests. No plots.
# Existing GeoPackages remain unchanged.
# ============================================================

cat("\n=== SCRIPT 14 START ===\n")

# 01 | PROJECT -----------------------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

if (basename(root) != project_name) {
  stop("Incorrect RStudio project: ", root)
}

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Package 'sf' is required.")
}

processed_dir <- file.path(root, "data", "processed")
logs_dir <- file.path(root, "logs")
tile_dir <- file.path(root, "data", "raw", "bag", "pand_tiles")

building_file <- file.path(
  processed_dir, "rotterdam_bag_panden.gpkg"
)

stopifnot(
  file.exists(building_file),
  dir.exists(tile_dir),
  dir.exists(logs_dir)
)

# 02 | LOAD ATTRIBUTES ---------------------------------------

buildings <- sf::st_read(
  building_file,
  query = paste(
    "SELECT bag_id, bouwjaar, status,",
    "gebruiksdoel, construction_cohort,",
    "residential_use_preliminary, in_use",
    "FROM rotterdam_bag_panden"
  ),
  quiet = TRUE
)

if (inherits(buildings, "sf")) {
  buildings <- sf::st_drop_geometry(buildings)
}

if (nrow(buildings) != 244780L) {
  stop("Unexpected building count.")
}

buildings$bag_id <- as.character(buildings$bag_id)

if (anyDuplicated(buildings$bag_id)) {
  stop("Duplicate processed BAG IDs.")
}

flag <- function(x) {
  if (is.logical(x)) return(x)
  
  value <- tolower(trimws(as.character(x)))
  result <- rep(NA, length(value))
  
  result[value %in% c("true", "t", "1")] <- TRUE
  result[value %in% c("false", "f", "0")] <- FALSE
  
  result
}

buildings$in_use <- flag(buildings$in_use)
buildings$residential <- flag(
  buildings$residential_use_preliminary
)

if (anyNA(buildings$in_use) ||
    anyNA(buildings$residential)) {
  stop("Invalid classification flags.")
}

use_text <- trimws(as.character(buildings$gebruiksdoel))

buildings$use_missing <- (
  is.na(use_text) | !nzchar(use_text)
)

# 03 | EXTRACT UNIT COUNTS FROM CACHE ------------------------

tile_files <- sort(list.files(
  tile_dir,
  pattern = "^tile_[0-9]+\\.rds$",
  full.names = TRUE
))

if (length(tile_files) != 66L) {
  stop("Expected 66 cached BAG tiles.")
}

unit_count <- rep(NA_integer_, nrow(buildings))
seen <- rep(FALSE, nrow(buildings))

duplicate_conflicts <- 0L
matched_raw_records <- 0L
invalid_raw_counts <- 0L

parse_count <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(NA_integer_)
  }
  
  values <- unlist(
    x, recursive = TRUE, use.names = FALSE
  )
  
  if (length(values) != 1L) {
    return(NA_integer_)
  }
  
  number <- suppressWarnings(as.numeric(values))
  
  if (is.na(number) ||
      !is.finite(number) ||
      number < 0 ||
      number != floor(number) ||
      number > .Machine$integer.max) {
    return(NA_integer_)
  }
  
  as.integer(number)
}

get_id <- function(feature) {
  p <- feature$properties
  
  if (is.null(p) ||
      is.null(p$identificatie) ||
      length(p$identificatie) != 1L) {
    return(NA_character_)
  }
  
  as.character(p$identificatie)
}

get_count <- function(feature) {
  p <- feature$properties
  
  if (is.null(p)) {
    return(NA_integer_)
  }
  
  parse_count(p$aantal_verblijfsobjecten)
}

cat("\n=== READING CACHED UNIT COUNTS ===\n")

start_time <- Sys.time()

for (tile_number in seq_along(tile_files)) {
  
  cached <- readRDS(tile_files[tile_number])
  
  if (!isTRUE(cached$complete)) {
    stop("Incomplete cached tile: ",
         basename(tile_files[tile_number]))
  }
  
  features <- cached$features
  
  if (length(features) > 0L) {
    
    ids <- vapply(features, get_id, character(1))
    indices <- match(ids, buildings$bag_id)
    valid <- which(!is.na(indices))
    
    if (length(valid) > 0L) {
      
      counts <- vapply(
        features[valid], get_count, integer(1)
      )
      
      matched_indices <- indices[valid]
      
      matched_raw_records <- matched_raw_records +
        length(valid)
      
      invalid_raw_counts <- invalid_raw_counts +
        sum(is.na(counts))
      
      for (j in seq_along(matched_indices)) {
        
        index <- matched_indices[j]
        count <- counts[j]
        
        if (!seen[index]) {
          unit_count[index] <- count
          seen[index] <- TRUE
        } else {
          
          previous <- unit_count[index]
          
          same <- (
            (is.na(previous) && is.na(count)) ||
              (!is.na(previous) &&
                 !is.na(count) &&
                 previous == count)
          )
          
          if (!same) {
            duplicate_conflicts <- duplicate_conflicts + 1L
          }
        }
      }
    }
  }
  
  rm(cached, features)
  
  if (tile_number %% 10L == 0L ||
      tile_number == length(tile_files)) {
    cat("Tiles examined:", tile_number, "/",
        length(tile_files), "\n")
    flush.console()
  }
}

elapsed <- round(
  as.numeric(difftime(
    Sys.time(), start_time, units = "secs"
  )),
  1
)

cat("\n=== RAW RECORD MATCHING ===\n")
cat("Elapsed seconds:", elapsed, "\n")
cat("Processed buildings:", nrow(buildings), "\n")
cat("Buildings found in cache:", sum(seen), "\n")
cat("Matched raw occurrences:", matched_raw_records, "\n")
cat("Duplicate count conflicts:", duplicate_conflicts, "\n")
cat("Invalid raw count occurrences:", invalid_raw_counts, "\n")
cat("Missing unit counts:", sum(is.na(unit_count)), "\n")

if (!all(seen)) {
  stop("Not all processed buildings found in cache.")
}

if (duplicate_conflicts > 0L) {
  stop("Conflicting unit counts across cached tiles.")
}

if (anyNA(unit_count)) {
  stop("Missing unit counts after cache extraction.")
}

# 04 | CLASSIFY BUILDINGS ------------------------------------

buildings$unit_count <- unit_count

buildings$unit_group <- ifelse(
  unit_count == 0L,
  "0 units",
  ifelse(unit_count == 1L, "1 unit", "2+ units")
)

buildings$use_group <- ifelse(
  buildings$use_missing,
  "Missing use",
  ifelse(
    buildings$residential,
    "Residential reported",
    "Nonresidential reported"
  )
)

buildings$cohort <- as.character(
  buildings$construction_cohort
)

buildings$cohort[is.na(buildings$cohort)] <- "Unknown"

# 05 | UNIT COUNT BY REPORTED USE ----------------------------

by_use <- as.data.frame(
  table(
    unit_group = buildings$unit_group,
    use_group = buildings$use_group,
    in_use = buildings$in_use
  ),
  stringsAsFactors = FALSE
)

names(by_use)[4] <- "buildings"

# table() produces categorical grouping columns.
# Compare the text representation, not the factor.

by_use$in_use <- as.character(by_use$in_use) == "TRUE"

write.csv(
  by_use,
  file.path(logs_dir, "14_bag_unit_count_by_use.csv"),
  row.names = FALSE
)

cat("\n=== UNIT COUNT BY REPORTED USE ===\n")

print(
  by_use[
    by_use$in_use & by_use$buildings > 0L,
    c("unit_group", "use_group", "buildings")
  ],
  row.names = FALSE
)

# 06 | COHORT AUDIT ------------------------------------------

cohorts <- c(
  "Pre-2000", "2000-2014", "2015+", "Unknown"
)

positive_units <- unit_count > 0L
zero_units <- unit_count == 0L

audit_cohort <- function(cohort_name) {
  
  selected <- (
    buildings$cohort == cohort_name &
      buildings$in_use
  )
  
  missing <- selected & buildings$use_missing
  positive_n <- sum(selected & positive_units)
  
  data.frame(
    cohort = cohort_name,
    in_use_buildings = sum(selected),
    zero_unit_buildings = sum(selected & zero_units),
    positive_unit_buildings = positive_n,
    missing_unit_count = sum(selected & is.na(unit_count)),
    missing_use_total = sum(missing),
    missing_use_zero_units = sum(missing & zero_units),
    missing_use_positive_units = sum(missing & positive_units),
    missing_use_unknown_units = sum(
      missing & is.na(unit_count)
    ),
    missing_use_positive_pct = if (positive_n > 0L) {
      round(
        100 * sum(missing & positive_units) / positive_n,
        2
      )
    } else {
      NA_real_
    },
    stringsAsFactors = FALSE
  )
}

by_cohort <- do.call(
  rbind, lapply(cohorts, audit_cohort)
)

write.csv(
  by_cohort,
  file.path(logs_dir, "14_bag_unit_count_by_cohort.csv"),
  row.names = FALSE
)

cat("\n=== UNIT COUNT BY CONSTRUCTION COHORT ===\n")
print(by_cohort, row.names = FALSE)

# 07 | VALIDATION METRICS ------------------------------------

in_use <- buildings$in_use
missing_use <- buildings$use_missing

metrics <- data.frame(
  metric = c(
    "total_buildings",
    "buildings_with_unit_count",
    "buildings_missing_unit_count",
    "in_use_buildings",
    "in_use_missing_use",
    "in_use_missing_use_zero_units",
    "in_use_missing_use_positive_units",
    "in_use_missing_use_unknown_units",
    "in_use_positive_units",
    "in_use_positive_units_missing_use",
    "in_use_residential_reported",
    "in_use_residential_zero_units",
    "duplicate_count_conflicts"
  ),
  count = c(
    nrow(buildings),
    sum(!is.na(unit_count)),
    sum(is.na(unit_count)),
    sum(in_use),
    sum(in_use & missing_use),
    sum(in_use & missing_use & zero_units),
    sum(in_use & missing_use & positive_units),
    sum(in_use & missing_use & is.na(unit_count)),
    sum(in_use & positive_units),
    sum(in_use & positive_units & missing_use),
    sum(in_use & buildings$residential),
    sum(in_use & buildings$residential & zero_units),
    duplicate_conflicts
  ),
  stringsAsFactors = FALSE
)

write.csv(
  metrics,
  file.path(logs_dir, "14_bag_unit_count_validation.csv"),
  row.names = FALSE
)

audit_export <- data.frame(
  bag_id = buildings$bag_id,
  unit_count = unit_count,
  cohort = buildings$cohort,
  in_use = in_use,
  use_missing = missing_use,
  residential_reported = buildings$residential,
  stringsAsFactors = FALSE
)

write.csv(
  audit_export,
  file.path(
    processed_dir, "rotterdam_bag_unit_count_audit.csv"
  ),
  row.names = FALSE
)

cat("\n=== FINAL UNIT COUNT VALIDATION ===\n")
print(metrics, row.names = FALSE)

# 08 | DECISION GATE -----------------------------------------

unresolved <- sum(
  in_use & positive_units & missing_use
)

unknown_counts <- sum(
  in_use & is.na(unit_count)
)

cat("\n=== SCRIPT 14 DECISION ===\n")

cat(
  "Positive-unit buildings with missing use:",
  unresolved, "\n"
)

cat(
  "In-use buildings with unknown unit count:",
  unknown_counts, "\n"
)

if (unresolved == 0L &&
    unknown_counts == 0L &&
    duplicate_conflicts == 0L) {
  
  cat("Unit-count completeness: PASSED\n")
  cat(
    "Building-level residential-use coverage:",
    "SUFFICIENT FOR FURTHER VALIDATION\n"
  )
  
} else {
  
  cat(
    "Building-level residential-use coverage:",
    "REQUIRES FURTHER REVIEW\n"
  )
}

cat("Residential classification: NOT YET FINAL\n")
cat("Audit outputs: SAVED\n")
cat("API requests: 0\n")
cat("Existing GeoPackages: UNCHANGED\n")

cat("\n=== SCRIPT 14 COMPLETE ===\n")

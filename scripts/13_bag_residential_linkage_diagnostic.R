
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 13 — BAG RESIDENTIAL LINKAGE DIAGNOSTIC
# ============================================================
#
# Purpose:
# Inspect original BAG pand API records for buildings
# with missing residential-use information.
#
# Inputs:
# data/processed/rotterdam_bag_panden.gpkg
# data/raw/bag/pand_tiles/*.rds
#
# Outputs:
# logs/13_bag_linkage_sample.csv
# logs/13_bag_linkage_summary.csv
#
# No downloads.
# No plots.
# No changes to approved datasets.
# ============================================================

cat("\n=== SCRIPT 13 START ===\n")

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
  stop("Missing package: sf")
}

processed_file <- file.path(
  root,
  "data",
  "processed",
  "rotterdam_bag_panden.gpkg"
)

tile_dir <- file.path(
  root,
  "data",
  "raw",
  "bag",
  "pand_tiles"
)

logs_dir <- file.path(root, "logs")

stopifnot(
  file.exists(processed_file),
  dir.exists(tile_dir),
  dir.exists(logs_dir)
)

# 02 | READ ATTRIBUTES ONLY ----------------------------------

# Use an attribute-only SQL query to avoid loading
# 244,780 building geometries unnecessarily.

buildings <- sf::st_read(
  processed_file,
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
  stop("Unexpected building inventory count.")
}

flag <- function(x) {
  if (is.logical(x)) {
    return(x)
  }
  tolower(as.character(x)) %in% c(
    "true", "t", "1"
  )
}

in_use <- flag(buildings$in_use)

use_missing <- (
  is.na(buildings$gebruiksdoel) |
    !nzchar(trimws(
      as.character(buildings$gebruiksdoel)
    ))
)

cohorts <- c(
  "Pre-2000",
  "2000-2014",
  "2015+"
)

# 03 | SELECT SIX TARGET BUILDINGS ---------------------------

# Two buildings per cohort, all currently in use
# and missing building-level use information.
# Fixed ordering makes the sample reproducible.

targets <- character()

for (cohort in cohorts) {
  
  candidates <- buildings[
    in_use &
      use_missing &
      !is.na(buildings$construction_cohort) &
      buildings$construction_cohort == cohort,
    ,
    drop = FALSE
  ]
  
  candidates <- candidates[
    order(candidates$bag_id),
    ,
    drop = FALSE
  ]
  
  if (nrow(candidates) < 2L) {
    stop(
      "Insufficient sample buildings in ",
      cohort
    )
  }
  
  targets <- c(
    targets,
    as.character(candidates$bag_id[1:2])
  )
}

cat("\n=== TARGET BUILDINGS ===\n")

print(
  buildings[
    match(targets, buildings$bag_id),
    c(
      "bag_id",
      "bouwjaar",
      "construction_cohort",
      "status"
    )
  ],
  row.names = FALSE
)

# 04 | READ ORIGINAL CACHED BAG RECORDS ----------------------

# The raw API response preserves nested link fields
# that were not suitable for direct GeoPackage export.
#
# Stop searching once all six targets are found.

tile_files <- sort(list.files(
  tile_dir,
  pattern = "^tile_[0-9]+\\.rds$",
  full.names = TRUE
))

if (length(tile_files) != 66L) {
  stop(
    "Expected 66 cached BAG tiles; found ",
    length(tile_files)
  )
}

found <- setNames(
  vector("list", length(targets)),
  targets
)

tiles_checked <- 0L

for (tile_file in tile_files) {
  
  cached <- readRDS(tile_file)
  
  if (!isTRUE(cached$complete)) {
    stop(
      "Incomplete cached tile: ",
      basename(tile_file)
    )
  }
  
  tiles_checked <- tiles_checked + 1L
  
  for (feature in cached$features) {
    
    properties <- feature$properties
    
    if (is.null(properties)) {
      next
    }
    
    id <- as.character(
      properties$identificatie
    )
    
    if (
      length(id) == 1L &&
      id %in% targets &&
      is.null(found[[id]])
    ) {
      found[[id]] <- properties
    }
  }
  
  if (all(vapply(
    found,
    function(x) !is.null(x),
    logical(1)
  ))) {
    break
  }
}

# 05 | FLATTEN LINK INFORMATION ------------------------------

flatten <- function(x) {
  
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
    !is.na(values) & nzchar(values)
  ]
  
  if (length(values) == 0L) {
    return(NA_character_)
  }
  
  paste(
    unique(values),
    collapse = " | "
  )
}

sample_rows <- lapply(
  targets,
  function(id) {
    
    properties <- found[[id]]
    
    original <- buildings[
      match(id, buildings$bag_id),
      ,
      drop = FALSE
    ]
    
    if (is.null(properties)) {
      
      return(data.frame(
        bag_id = id,
        cohort = original$construction_cohort,
        bouwjaar = original$bouwjaar,
        original_record_found = FALSE,
        aantal_verblijfsobjecten = NA_character_,
        verblijfsobject_href = NA_character_,
        href_structure = NA_character_,
        stringsAsFactors = FALSE
      ))
    }
    
    href <- properties[["verblijfsobject.href"]]
    
    data.frame(
      bag_id = id,
      cohort = original$construction_cohort,
      bouwjaar = original$bouwjaar,
      original_record_found = TRUE,
      aantal_verblijfsobjecten = flatten(
        properties$aantal_verblijfsobjecten
      ),
      verblijfsobject_href = flatten(href),
      href_structure = paste(
        class(href),
        collapse = ","
      ),
      stringsAsFactors = FALSE
    )
  }
)

sample <- do.call(
  rbind,
  sample_rows
)

rownames(sample) <- NULL

write.csv(
  sample,
  file.path(
    logs_dir,
    "13_bag_linkage_sample.csv"
  ),
  row.names = FALSE
)

# 06 | LINKAGE SUMMARY ---------------------------------------

has_link <- (
  !is.na(sample$verblijfsobject_href) &
    nzchar(sample$verblijfsobject_href)
)

unit_count <- suppressWarnings(
  as.numeric(
    sample$aantal_verblijfsobjecten
  )
)

summary <- data.frame(
  metric = c(
    "sample_buildings",
    "original_records_found",
    "buildings_with_unit_link",
    "buildings_with_positive_unit_count",
    "tiles_checked",
    "api_requests"
  ),
  value = c(
    nrow(sample),
    sum(sample$original_record_found),
    sum(has_link),
    sum(!is.na(unit_count) & unit_count > 0),
    tiles_checked,
    0
  ),
  stringsAsFactors = FALSE
)

write.csv(
  summary,
  file.path(
    logs_dir,
    "13_bag_linkage_summary.csv"
  ),
  row.names = FALSE
)

# 07 | REPORT ------------------------------------------------

cat("\n=== ORIGINAL BAG LINKAGE SAMPLE ===\n")

print(
  sample[
    ,
    c(
      "bag_id",
      "cohort",
      "aantal_verblijfsobjecten",
      "verblijfsobject_href",
      "href_structure"
    )
  ],
  row.names = FALSE,
  right = FALSE
)

cat("\n=== LINKAGE SUMMARY ===\n")

print(
  summary,
  row.names = FALSE
)

cat("\n=== SCRIPT 13 INTERPRETATION ===\n")

if (!all(sample$original_record_found)) {
  cat(
    "Some target records were not found in the cache.\n"
  )
} else if (any(has_link)) {
  cat(
    "Original API records contain unit-link information.\n"
  )
  cat(
    "Link format requires review before retrieval.\n"
  )
} else {
  cat(
    "No unit links were exposed for these six records.\n"
  )
  cat(
    "Alternative BAG linkage method required.\n"
  )
}

cat("Raw building cache: UNCHANGED\n")
cat("Processed building GeoPackage: UNCHANGED\n")
cat("Additional API downloads: NONE\n")

cat("\n=== SCRIPT 13 COMPLETE ===\n")

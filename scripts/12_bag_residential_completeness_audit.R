
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 12 — RESIDENTIAL-USE COMPLETENESS AUDIT
# ============================================================
#
# Inputs:
# data/processed/rotterdam_bag_panden.gpkg
# data/processed/rotterdam_buurten_2025.gpkg
#
# Outputs:
# logs/12_bag_status_use_audit.csv
# logs/12_bag_cohort_use_audit.csv
# logs/12_bag_neighborhood_use_audit.csv
# logs/12_bag_residential_audit_summary.csv
#
# No downloads.
# No plots.
# No modifications to processed data.
# ============================================================

cat("\n=== SCRIPT 12 START ===\n")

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

building_file <- file.path(
  processed_dir,
  "rotterdam_bag_panden.gpkg"
)

neighborhood_file <- file.path(
  processed_dir,
  "rotterdam_buurten_2025.gpkg"
)

stopifnot(
  file.exists(building_file),
  file.exists(neighborhood_file),
  dir.exists(logs_dir)
)

# 02 | LOAD BUILDING DATA ------------------------------------

cat("\n=== LOADING BAG DATA ===\n")

buildings <- sf::st_read(
  building_file,
  layer = "rotterdam_bag_panden",
  quiet = TRUE
)

required <- c(
  "bag_id",
  "bouwjaar",
  "status",
  "gebruiksdoel",
  "construction_cohort",
  "residential_use_preliminary",
  "in_use",
  "residential_in_use_preliminary"
)

missing_fields <- setdiff(
  required,
  names(buildings)
)

if (length(missing_fields) > 0L) {
  stop(
    "Missing fields: ",
    paste(missing_fields, collapse = ", ")
  )
}

if (nrow(buildings) != 244780L) {
  stop(
    "Unexpected building count: ",
    nrow(buildings)
  )
}

if (sf::st_crs(buildings)$epsg != 28992) {
  stop("Unexpected BAG CRS.")
}

cat("Buildings loaded:", nrow(buildings), "\n")

# 03 | STANDARDIZE AUDIT VARIABLES ---------------------------

as_flag <- function(x) {
  
  if (is.logical(x)) {
    return(x)
  }
  
  value <- tolower(
    trimws(as.character(x))
  )
  
  result <- rep(
    NA,
    length(value)
  )
  
  result[value %in% c(
    "true", "t", "1"
  )] <- TRUE
  
  result[value %in% c(
    "false", "f", "0"
  )] <- FALSE
  
  result
}

in_use <- as_flag(buildings$in_use)

residential <- as_flag(
  buildings$residential_use_preliminary
)

residential_in_use <- as_flag(
  buildings$residential_in_use_preliminary
)

if (
  anyNA(in_use) ||
  anyNA(residential) ||
  anyNA(residential_in_use)
) {
  stop("Missing or invalid classification flags.")
}

use_text <- trimws(
  as.character(buildings$gebruiksdoel)
)

use_missing <- (
  is.na(use_text) |
    !nzchar(use_text)
)

# Distinguish missing use from reported nonresidential use.

reported_nonresidential <- (
  !use_missing & !residential
)

cohort <- as.character(
  buildings$construction_cohort
)

cohort[is.na(cohort)] <- "Unknown"

cohort_levels <- c(
  "Pre-2000",
  "2000-2014",
  "2015+",
  "Unknown"
)

cohort <- factor(
  cohort,
  levels = cohort_levels
)

if (anyNA(cohort)) {
  stop("Unexpected construction cohort.")
}

# 04 | REUSABLE AUDIT FUNCTION -------------------------------

audit_groups <- function(group, label) {
  
  indices <- split(
    seq_along(group),
    as.character(group),
    drop = TRUE
  )
  
  result <- lapply(
    names(indices),
    function(group_name) {
      
      i <- indices[[group_name]]
      
      n <- length(i)
      
      missing_n <- sum(use_missing[i])
      residential_n <- sum(residential[i])
      nonresidential_n <- sum(
        reported_nonresidential[i]
      )
      
      in_use_n <- sum(in_use[i])
      
      in_use_missing_n <- sum(
        in_use[i] & use_missing[i]
      )
      
      in_use_residential_n <- sum(
        in_use[i] & residential[i]
      )
      
      data.frame(
        group = group_name,
        total_buildings = n,
        missing_use = missing_n,
        missing_use_pct =
          round(100 * missing_n / n, 2),
        reported_residential = residential_n,
        reported_nonresidential =
          nonresidential_n,
        in_use_buildings = in_use_n,
        in_use_missing_use = in_use_missing_n,
        in_use_missing_pct = if (
          in_use_n > 0
        ) {
          round(
            100 * in_use_missing_n / in_use_n,
            2
          )
        } else {
          NA_real_
        },
        in_use_residential =
          in_use_residential_n,
        stringsAsFactors = FALSE
      )
    }
  )
  
  output <- do.call(
    rbind,
    result
  )
  
  names(output)[1] <- label
  
  rownames(output) <- NULL
  
  output
}

# 05 | STATUS AUDIT ------------------------------------------

status <- as.character(
  buildings$status
)

status[is.na(status)] <- "Unknown"

status_audit <- audit_groups(
  status,
  "status"
)

status_audit <- status_audit[
  order(
    -status_audit$total_buildings
  ),
  ,
  drop = FALSE
]

write.csv(
  status_audit,
  file.path(
    logs_dir,
    "12_bag_status_use_audit.csv"
  ),
  row.names = FALSE
)

cat("\n=== STATUS AND USE AUDIT ===\n")

print(
  status_audit[
    ,
    c(
      "status",
      "total_buildings",
      "missing_use",
      "missing_use_pct",
      "in_use_missing_use"
    )
  ],
  row.names = FALSE
)

# 06 | CONSTRUCTION COHORT AUDIT -----------------------------

cohort_audit <- audit_groups(
  cohort,
  "construction_cohort"
)

cohort_audit <- cohort_audit[
  match(
    cohort_levels,
    cohort_audit$construction_cohort
  ),
  ,
  drop = FALSE
]

write.csv(
  cohort_audit,
  file.path(
    logs_dir,
    "12_bag_cohort_use_audit.csv"
  ),
  row.names = FALSE
)

cat("\n=== CONSTRUCTION COHORT USE AUDIT ===\n")

print(
  cohort_audit[
    ,
    c(
      "construction_cohort",
      "total_buildings",
      "missing_use",
      "missing_use_pct",
      "in_use_buildings",
      "in_use_missing_use",
      "in_use_missing_pct",
      "in_use_residential"
    )
  ],
  row.names = FALSE
)

# 07 | NEIGHBORHOOD SPATIAL AUDIT ----------------------------

cat("\n=== NEIGHBORHOOD ASSIGNMENT ===\n")

buurten <- sf::st_read(
  neighborhood_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

if (
  nrow(buurten) != 92L ||
  sf::st_crs(buurten)$epsg != 28992
) {
  stop("Unexpected neighborhood geography.")
}

if (!all(c(
  "buurtcode",
  "buurtnaam"
) %in% names(buurten))) {
  stop("Neighborhood identifiers missing.")
}

# Use building interior points for a unique
# neighborhood assignment rather than counting
# one footprint in several adjacent neighborhoods.
#
# Points outside the 92 neighborhood polygons
# remain unassigned; no nearest-neighbor guessing.

building_points <- suppressWarnings(
  sf::st_point_on_surface(
    sf::st_geometry(buildings)
  )
)

matches <- sf::st_intersects(
  building_points,
  sf::st_geometry(buurten)
)

multiple_matches <- sum(
  lengths(matches) > 1L
)

unmatched <- sum(
  lengths(matches) == 0L
)

# For rare boundary coincidences, choose the
# first intersecting polygon deterministically.

matched_index <- vapply(
  matches,
  function(x) {
    if (length(x) == 0L) {
      NA_integer_
    } else {
      x[1]
    }
  },
  integer(1)
)

assigned_code <- rep(
  NA_character_,
  nrow(buildings)
)

assigned_name <- rep(
  NA_character_,
  nrow(buildings)
)

has_match <- !is.na(matched_index)

assigned_code[has_match] <-
  as.character(
    buurten$buurtcode[
      matched_index[has_match]
    ]
  )

assigned_name[has_match] <-
  as.character(
    buurten$buurtnaam[
      matched_index[has_match]
    ]
  )

cat(
  "Buildings assigned:",
  sum(has_match),
  "\n"
)

cat(
  "Buildings unassigned:",
  unmatched,
  "\n"
)

cat(
  "Multiple polygon matches:",
  multiple_matches,
  "\n"
)

# 08 | NEIGHBORHOOD COMPLETENESS -----------------------------

neighborhood_audit <- audit_groups(
  ifelse(
    is.na(assigned_code),
    "UNASSIGNED",
    assigned_code
  ),
  "buurtcode"
)

name_lookup <- setNames(
  as.character(buurten$buurtnaam),
  as.character(buurten$buurtcode)
)

neighborhood_audit$buurtnaam <- unname(
  name_lookup[
    neighborhood_audit$buurtcode
  ]
)

neighborhood_audit$buurtnaam[
  neighborhood_audit$buurtcode == "UNASSIGNED"
] <- "Unassigned"

neighborhood_audit <- neighborhood_audit[
  order(
    -neighborhood_audit$in_use_missing_pct,
    -neighborhood_audit$in_use_buildings,
    na.last = TRUE
  ),
  ,
  drop = FALSE
]

neighborhood_audit <- neighborhood_audit[
  ,
  c(
    "buurtcode",
    "buurtnaam",
    setdiff(
      names(neighborhood_audit),
      c("buurtcode", "buurtnaam")
    )
  )
]

write.csv(
  neighborhood_audit,
  file.path(
    logs_dir,
    "12_bag_neighborhood_use_audit.csv"
  ),
  row.names = FALSE
)

cat("\n=== TOP 15 NEIGHBORHOODS BY MISSING USE ===\n")

print(
  utils::head(
    neighborhood_audit[
      neighborhood_audit$in_use_buildings > 0,
      c(
        "buurtnaam",
        "in_use_buildings",
        "in_use_missing_use",
        "in_use_missing_pct"
      )
    ],
    15
  ),
  row.names = FALSE
)

# 09 | OVERALL DECISION METRICS ------------------------------

total <- nrow(buildings)

in_use_total <- sum(in_use)

in_use_missing <- sum(
  in_use & use_missing
)

in_use_residential_total <- sum(
  residential_in_use
)

in_use_known <- sum(
  in_use & !use_missing
)

residential_among_known_pct <- if (
  in_use_known > 0
) {
  100 * in_use_residential_total /
    in_use_known
} else {
  NA_real_
}

missing_by_cohort <- cohort_audit$in_use_missing_pct[
  cohort_audit$construction_cohort %in% c(
    "Pre-2000",
    "2000-2014",
    "2015+"
  )
]

cohort_missing_range <- if (
  all(is.na(missing_by_cohort))
) {
  NA_real_
} else {
  diff(range(
    missing_by_cohort,
    na.rm = TRUE
  ))
}

summary <- data.frame(
  metric = c(
    "total_buildings",
    "in_use_buildings",
    "in_use_missing_use",
    "in_use_missing_use_pct",
    "in_use_known_use",
    "in_use_residential_preliminary",
    "residential_share_among_known_in_use_pct",
    "cohort_missing_rate_range_pp",
    "buildings_without_neighborhood",
    "buildings_with_multiple_neighborhood_matches"
  ),
  value = c(
    total,
    in_use_total,
    in_use_missing,
    round(
      100 * in_use_missing / in_use_total,
      2
    ),
    in_use_known,
    in_use_residential_total,
    round(
      residential_among_known_pct,
      2
    ),
    round(
      cohort_missing_range,
      2
    ),
    unmatched,
    multiple_matches
  ),
  stringsAsFactors = FALSE
)

write.csv(
  summary,
  file.path(
    logs_dir,
    "12_bag_residential_audit_summary.csv"
  ),
  row.names = FALSE
)

cat("\n=== OVERALL RESIDENTIAL COMPLETENESS ===\n")

print(
  summary,
  row.names = FALSE
)

# 10 | INTERPRETATION GATE -----------------------------------

# This is a conservative screening rule,
# not a statistical proof of unbiased classification.
#
# A low overall missing rate is insufficient if
# missingness differs sharply between cohorts.

overall_missing_pct <- (
  100 * in_use_missing / in_use_total
)

low_missingness <- (
  overall_missing_pct <= 5
)

low_cohort_difference <- (
  !is.na(cohort_missing_range) &&
    cohort_missing_range <= 5
)

screen_pass <- (
  low_missingness &&
    low_cohort_difference &&
    unmatched == 0L
)

cat("\n=== SCRIPT 12 SCREENING RESULT ===\n")

cat(
  "In-use missing-use rate:",
  round(overall_missing_pct, 2),
  "%\n"
)

cat(
  "Construction-cohort missingness range:",
  round(cohort_missing_range, 2),
  "percentage points\n"
)

cat(
  "Low-missingness screening gate:",
  if (screen_pass) "PASS" else "REVIEW REQUIRED",
  "\n"
)

cat(
  "Residential building classification:",
  "NOT YET FINAL\n"
)

cat("Audit tables: SAVED\n")
cat("Processed datasets: UNCHANGED\n")
cat("API downloads: NONE\n")

cat("\n=== SCRIPT 12 COMPLETE ===\n")

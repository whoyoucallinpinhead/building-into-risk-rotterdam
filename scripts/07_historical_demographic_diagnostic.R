
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 07 — HISTORICAL DEMOGRAPHIC DIAGNOSTIC
# ============================================================
#
# Purpose:
# Determine whether 2015–2025 CBS neighborhood demographic
# observations contain usable values or placeholder zeroes.
#
# Inputs:
# data/processed/rotterdam_demographics_2015_2025.csv
# data/processed/rotterdam_buurten_2025.gpkg
#
# Outputs:
# logs/07_historical_demographic_year_audit.csv
# logs/07_historical_demographic_samples.csv
# logs/07_historical_demographic_diagnostic.csv
#
# Does NOT modify processed data.
# Does NOT generate plots.
# ============================================================

cat("\n=== SCRIPT 07 START ===\n")

# ------------------------------------------------------------
# 01 | PROJECT VALIDATION
# ------------------------------------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"

root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

if (basename(root) != project_name) {
  stop("Incorrect RStudio project: ", root)
}

input_file <- file.path(
  root,
  "data",
  "processed",
  "rotterdam_demographics_2015_2025.csv"
)

geography_file <- file.path(
  root,
  "data",
  "processed",
  "rotterdam_buurten_2025.gpkg"
)

logs_dir <- file.path(root, "logs")

stopifnot(
  file.exists(input_file),
  file.exists(geography_file),
  dir.exists(logs_dir)
)

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Package sf is required.")
}

cat("Project: PASS\n")
cat("Inputs: PASS\n")

# ------------------------------------------------------------
# 02 | LOAD HISTORICAL DEMOGRAPHICS
# ------------------------------------------------------------

d <- read.csv(
  input_file,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA"),
  check.names = FALSE
)

required <- c(
  "buurtcode",
  "buurtnaam_2025",
  "year",
  "population",
  "age_65_79",
  "age_80_plus",
  "population_65_plus",
  "share_65_plus_pct",
  "households",
  "single_person_households",
  "households_without_children",
  "households_with_children",
  "average_household_size"
)

if (!all(required %in% names(d))) {
  stop("Missing required demographic columns.")
}

d$buurtcode <- as.character(d$buurtcode)
d$year <- as.integer(d$year)

if (anyDuplicated(
  paste(d$buurtcode, d$year)
) > 0L) {
  stop("Duplicate neighborhood-year observations.")
}

if (!all(d$year %in% 2015:2025)) {
  stop("Unexpected reporting year.")
}

geo <- sf::st_read(
  geography_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

if (nrow(geo) != 92L) {
  stop("Unexpected Rotterdam neighborhood count.")
}

cat("\n=== DATASET INVENTORY ===\n")
cat("Historical records:", nrow(d), "\n")
cat("Unique neighborhoods:",
    length(unique(d$buurtcode)), "\n")
cat("Reporting years:",
    paste(sort(unique(d$year)), collapse = ", "),
    "\n")

# ------------------------------------------------------------
# 03 | YEAR-BY-YEAR VALUE AUDIT
# ------------------------------------------------------------

variables <- c(
  "population",
  "age_65_79",
  "age_80_plus",
  "population_65_plus",
  "households",
  "single_person_households",
  "households_without_children",
  "households_with_children",
  "average_household_size"
)

audit_rows <- list()

for (y in 2015:2025) {
  
  x <- d[d$year == y, , drop = FALSE]
  
  for (v in variables) {
    
    values <- x[[v]]
    
    if (!is.numeric(values)) {
      stop("Non-numeric variable: ", v)
    }
    
    nonmissing <- values[!is.na(values)]
    
    audit_rows[[length(audit_rows) + 1L]] <- data.frame(
      year = y,
      variable = v,
      records = nrow(x),
      nonmissing = length(nonmissing),
      zero_values = sum(nonmissing == 0),
      positive_values = sum(nonmissing > 0),
      negative_values = sum(nonmissing < 0),
      total = if (length(nonmissing) > 0) {
        sum(nonmissing)
      } else {
        NA_real_
      },
      minimum = if (length(nonmissing) > 0) {
        min(nonmissing)
      } else {
        NA_real_
      },
      maximum = if (length(nonmissing) > 0) {
        max(nonmissing)
      } else {
        NA_real_
      },
      stringsAsFactors = FALSE
    )
  }
}

audit <- do.call(rbind, audit_rows)

write.csv(
  audit,
  file.path(
    logs_dir,
    "07_historical_demographic_year_audit.csv"
  ),
  row.names = FALSE
)

cat("\n=== POPULATION BY YEAR ===\n")

print(
  audit[
    audit$variable == "population",
    ,
    drop = FALSE
  ],
  row.names = FALSE
)

cat("\n=== HOUSEHOLDS BY YEAR ===\n")

print(
  audit[
    audit$variable == "households",
    ,
    drop = FALSE
  ],
  row.names = FALSE
)

cat("\n=== AGE 65+ BY YEAR ===\n")

print(
  audit[
    audit$variable == "population_65_plus",
    ,
    drop = FALSE
  ],
  row.names = FALSE
)

# ------------------------------------------------------------
# 04 | INSPECT SELECTED NEIGHBORHOODS
# ------------------------------------------------------------

# Select five neighborhoods with the largest
# 2025 populations, using actual source values.

d2025 <- d[
  d$year == 2025 &
    !is.na(d$population),
  c("buurtcode", "buurtnaam_2025", "population")
]

d2025 <- d2025[
  order(-d2025$population, d2025$buurtcode),
  ,
  drop = FALSE
]

sample_codes <- head(d2025$buurtcode, 5)

samples <- d[
  d$buurtcode %in% sample_codes,
  c(
    "buurtcode",
    "buurtnaam_2025",
    "year",
    "population",
    "population_65_plus",
    "households",
    "share_65_plus_pct"
  ),
  drop = FALSE
]

samples <- samples[
  order(samples$buurtcode, samples$year),
  ,
  drop = FALSE
]

write.csv(
  samples,
  file.path(
    logs_dir,
    "07_historical_demographic_samples.csv"
  ),
  row.names = FALSE,
  na = ""
)

cat("\n=== SAMPLE NEIGHBORHOOD HISTORIES ===\n")
print(samples, row.names = FALSE)

# ------------------------------------------------------------
# 05 | DETERMINE USABLE BASELINE
# ------------------------------------------------------------

# A year is provisionally usable if:
# - At least 85 of 92 neighborhoods have positive
#   population counts; and
# - Aggregate neighborhood population exceeds 500,000.
#
# These are diagnostic screening criteria, not a
# substitute for a CBS source documentation check.

population_audit <- audit[
  audit$variable == "population",
  ,
  drop = FALSE
]

population_audit$passes_screen <- (
  population_audit$positive_values >= 85 &
    population_audit$total > 500000
)

usable_years <- population_audit$year[
  population_audit$passes_screen
]

earliest_usable <- if (length(usable_years) > 0) {
  min(usable_years)
} else {
  NA_integer_
}

cat("\n=== BASELINE SCREEN ===\n")
cat(
  "Years passing population screen:",
  if (length(usable_years) > 0) {
    paste(usable_years, collapse = ", ")
  } else {
    "NONE"
  },
  "\n"
)

cat(
  "Earliest provisionally usable year:",
  earliest_usable,
  "\n"
)

# ------------------------------------------------------------
# 06 | CHECK 2015 ENDPOINT
# ------------------------------------------------------------

x2015 <- d[d$year == 2015, ]

population_2015_positive <- sum(
  x2015$population > 0,
  na.rm = TRUE
)

households_2015_positive <- sum(
  x2015$households > 0,
  na.rm = TRUE
)

age_2015_positive <- sum(
  x2015$population_65_plus > 0,
  na.rm = TRUE
)

cat("\n=== 2015 ENDPOINT CHECK ===\n")
cat("2015 neighborhoods:", nrow(x2015), "\n")
cat("Positive population counts:",
    population_2015_positive, "\n")
cat("Positive household counts:",
    households_2015_positive, "\n")
cat("Positive age 65+ counts:",
    age_2015_positive, "\n")

if (population_2015_positive == 0L) {
  cat(
    "2015 population comparison:",
    "NOT VALID FOR CHANGE ANALYSIS\n"
  )
} else {
  cat(
    "2015 population comparison:",
    "REQUIRES COVERAGE REVIEW\n"
  )
}

# ------------------------------------------------------------
# 07 | DIAGNOSTIC SUMMARY
# ------------------------------------------------------------

summary_table <- data.frame(
  check = c(
    "historical_neighborhoods",
    "total_records",
    "positive_population_2015",
    "positive_households_2015",
    "positive_age_65_plus_2015",
    "earliest_provisionally_usable_year",
    "usable_year_count"
  ),
  value = as.character(c(
    length(unique(d$buurtcode)),
    nrow(d),
    population_2015_positive,
    households_2015_positive,
    age_2015_positive,
    earliest_usable,
    length(usable_years)
  )),
  stringsAsFactors = FALSE
)

write.csv(
  summary_table,
  file.path(
    logs_dir,
    "07_historical_demographic_diagnostic.csv"
  ),
  row.names = FALSE
)

cat("\n=== SCRIPT 07 VALIDATION ===\n")
print(summary_table, row.names = FALSE)

cat("Processed demographic files: UNCHANGED\n")
cat("Diagnostic tables: SAVED\n")
cat("Demographic baseline: PENDING REVIEW\n")
cat("BAG acquisition: NOT STARTED\n")
cat("Flood analysis: NOT STARTED\n")

cat("\n=== SCRIPT 07 COMPLETE ===\n")

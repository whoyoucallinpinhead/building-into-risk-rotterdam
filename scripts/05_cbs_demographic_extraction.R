
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 05 — CBS DEMOGRAPHIC EXTRACTION (REVISED)
# ============================================================
#
# Uses 2025 neighborhood geography and 2015–2025 CBS data.
# Preserves original rounded CBS values.
# Audits age-count inconsistencies instead of stopping early.
# Excludes unmatched geography only from analytical output.
#
# No maps, plots, or substantive analysis.
# ============================================================

cat("\n=== SCRIPT 05 START ===\n")

# ------------------------------------------------------------
# 01 | PROJECT AND FILES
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

workbook <- file.path(
  root, "data/raw/cbs",
  "Tijdreeks_wijken_en_buurten_demografie.xlsx"
)

geography <- file.path(
  root, "data/processed",
  "rotterdam_buurten_2025.gpkg"
)

processed_dir <- file.path(root, "data/processed")
logs_dir <- file.path(root, "logs")

if (!file.exists(workbook)) {
  stop("CBS demographic workbook missing.")
}

if (!file.exists(geography)) {
  stop("Rotterdam geography missing.")
}

if (!dir.exists(processed_dir) ||
    !dir.exists(logs_dir)) {
  stop("Required output directories missing.")
}

for (pkg in c("readxl", "sf")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Required package missing: ", pkg)
  }
}

cat("Project: PASS\n")
cat("Inputs: PASS\n")

# ------------------------------------------------------------
# 02 | GEOGRAPHIC REFERENCE
# ------------------------------------------------------------

geo <- sf::st_read(
  geography,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

reference <- sf::st_drop_geometry(geo)[
  , c("buurtcode", "buurtnaam")
]

reference$buurtcode <- as.character(
  reference$buurtcode
)

if (
  nrow(reference) != 92L ||
  anyDuplicated(reference$buurtcode) > 0L ||
  !all(grepl("^BU0599", reference$buurtcode))
) {
  stop("Rotterdam reference geography failed validation.")
}

cat("Reference neighborhoods:", nrow(reference), "\n")

# ------------------------------------------------------------
# 03 | IMPORT CBS TIME SERIES
# ------------------------------------------------------------

cat("\n=== CBS WORKBOOK IMPORT ===\n")
cat("Reading CBS historical observations...\n")

# Physical rows 1–12 are metadata.
# Physical row 13 begins the observations.
# Preserve all columns as text during import.

raw <- suppressWarnings(
  readxl::read_excel(
    workbook,
    sheet = "REGIOTABEL_STATLINE",
    skip = 12,
    col_names = FALSE,
    col_types = rep("text", 31),
    .name_repair = "minimal",
    progress = FALSE
  )
)

if (ncol(raw) != 31L) {
  stop("Unexpected number of CBS workbook columns.")
}

names(raw) <- paste0("c", seq_len(31))

cat("Workbook rows imported:", nrow(raw), "\n")

# ------------------------------------------------------------
# 04 | ROTTERDAM FILTER
# ------------------------------------------------------------

codes <- trimws(as.character(raw$c1))

rot <- raw[
  !is.na(codes) & grepl("^BU0599", codes),
  ,
  drop = FALSE
]

rm(raw)
invisible(gc())

if (nrow(rot) == 0L) {
  stop("No Rotterdam neighborhood records found.")
}

column_map <- c(
  buurtcode = "c1",
  buurtnaam_cbs = "c2",
  year = "c3",
  population = "c4",
  age_65_79 = "c12",
  age_80_plus = "c13",
  households = "c20",
  single_person_households = "c21",
  households_without_children = "c22",
  households_with_children = "c23",
  average_household_size = "c24"
)

d <- as.data.frame(
  rot[, unname(column_map), drop = FALSE],
  stringsAsFactors = FALSE
)

names(d) <- names(column_map)

d$buurtcode <- trimws(d$buurtcode)

d$year <- suppressWarnings(
  as.integer(d$year)
)

d <- d[
  !is.na(d$year) &
    d$year >= 2015L &
    d$year <= 2025L,
  ,
  drop = FALSE
]

cat("\n=== ROTTERDAM RECORDS ===\n")
cat("Records for 2015–2025:", nrow(d), "\n")
cat("Unique codes:", length(unique(d$buurtcode)), "\n")

# ------------------------------------------------------------
# 05 | EXPLICIT NUMERIC CONVERSION
# ------------------------------------------------------------

numeric_columns <- setdiff(
  names(d),
  c("buurtcode", "buurtnaam_cbs", "year")
)

conversion_audit <- data.frame(
  variable = character(),
  nonempty_values = integer(),
  suppression_markers = integer(),
  unexpected_non_numeric = integer()
)

for (variable in numeric_columns) {
  
  original <- trimws(as.character(d[[variable]]))
  
  missing <- is.na(original) |
    original == "" |
    original %in% c(".", "..", "...", "-", "x", "X")
  
  parsed <- suppressWarnings(
    as.numeric(original)
  )
  
  unexpected <- !missing & is.na(parsed)
  
  conversion_audit <- rbind(
    conversion_audit,
    data.frame(
      variable = variable,
      nonempty_values = sum(!missing),
      suppression_markers = sum(missing),
      unexpected_non_numeric = sum(unexpected)
    )
  )
  
  d[[variable]] <- parsed
}

write.csv(
  conversion_audit,
  file.path(logs_dir, "05_demographic_validation.csv"),
  row.names = FALSE
)

cat("\n=== NUMERIC CONVERSION AUDIT ===\n")
print(conversion_audit, row.names = FALSE)

if (any(conversion_audit$unexpected_non_numeric > 0L)) {
  stop("Unexpected nonnumeric values detected.")
}

# ------------------------------------------------------------
# 06 | GEOGRAPHIC MATCHING
# ------------------------------------------------------------

unknown_codes <- setdiff(
  unique(d$buurtcode),
  reference$buurtcode
)

missing_codes <- setdiff(
  reference$buurtcode,
  unique(d$buurtcode)
)

geographic_audit <- data.frame(
  buurtcode = c(unknown_codes, missing_codes),
  issue = c(
    rep("Not in 2025 geography", length(unknown_codes)),
    rep("Not in demographic series", length(missing_codes))
  )
)

write.csv(
  geographic_audit,
  file.path(logs_dir, "05_geographic_mismatches.csv"),
  row.names = FALSE
)

cat("\n=== GEOGRAPHIC MATCH AUDIT ===\n")
cat("Historical codes absent from reference:",
    length(unknown_codes), "\n")
cat("Reference codes absent from historical data:",
    length(missing_codes), "\n")

if (length(missing_codes) > 0L) {
  print(missing_codes)
}

d <- d[
  d$buurtcode %in% reference$buurtcode,
  ,
  drop = FALSE
]

if (anyDuplicated(
  paste(d$buurtcode, d$year)
) > 0L) {
  stop("Duplicate neighborhood-year records.")
}

d$buurtnaam_2025 <- reference$buurtnaam[
  match(d$buurtcode, reference$buurtcode)
]

# ------------------------------------------------------------
# 07 | AGE 65+ AND ROUNDING AUDIT
# ------------------------------------------------------------

d$population_65_plus <- ifelse(
  !is.na(d$age_65_79) &
    !is.na(d$age_80_plus),
  d$age_65_79 + d$age_80_plus,
  NA_real_
)

# Compare the sum of the two age groups with
# the independently published total population.

d$age_population_difference <- ifelse(
  !is.na(d$population_65_plus) &
    !is.na(d$population),
  d$population_65_plus - d$population,
  NA_real_
)

excess <- !is.na(d$age_population_difference) &
  d$age_population_difference > 0

age_exceptions <- d[
  excess,
  c(
    "buurtcode",
    "buurtnaam_2025",
    "year",
    "population",
    "age_65_79",
    "age_80_plus",
    "population_65_plus",
    "age_population_difference"
  ),
  drop = FALSE
]

age_exceptions <- age_exceptions[
  order(
    -age_exceptions$age_population_difference,
    age_exceptions$buurtcode,
    age_exceptions$year
  ),
  ,
  drop = FALSE
]

write.csv(
  age_exceptions,
  file.path(logs_dir, "05_age_rounding_exceptions.csv"),
  row.names = FALSE
)

cat("\n=== AGE CONSISTENCY AUDIT ===\n")

cat(
  "Records where age 65+ exceeds population:",
  nrow(age_exceptions),
  "\n"
)

if (nrow(age_exceptions) > 0L) {
  print(age_exceptions, row.names = FALSE)
}

max_excess <- if (nrow(age_exceptions) > 0L) {
  max(age_exceptions$age_population_difference)
} else {
  0
}

cat("Maximum excess:", max_excess, "residents\n")

# Differences up to 10 are flagged as potentially
# compatible with independent rounding.
# This is an audit threshold, not a correction.
# Larger discrepancies require further investigation.

serious_excess <- sum(
  d$age_population_difference > 10,
  na.rm = TRUE
)

cat(
  "Excess greater than 10:",
  serious_excess,
  "\n"
)

# Do not modify published age-group counts.
# Do not cap the calculated age 65+ population.
#
# A percentage above 100 is invalid for analysis,
# even if it arose from independent rounding.

d$share_65_plus_pct <- ifelse(
  !is.na(d$population) &
    d$population > 0 &
    !is.na(d$population_65_plus) &
    d$population_65_plus <= d$population,
  100 * d$population_65_plus / d$population,
  NA_real_
)

# ------------------------------------------------------------
# 08 | ADDITIONAL COUNT CHECKS
# ------------------------------------------------------------

count_columns <- c(
  "population",
  "age_65_79",
  "age_80_plus",
  "households",
  "single_person_households",
  "households_without_children",
  "households_with_children"
)

negative_counts <- vapply(
  d[count_columns],
  function(x) sum(x < 0, na.rm = TRUE),
  integer(1)
)

cat("\n=== COUNT VALIDATION ===\n")
print(negative_counts)

if (any(negative_counts > 0L)) {
  stop("Negative demographic counts detected.")
}

# ------------------------------------------------------------
# 09 | YEARLY COVERAGE
# ------------------------------------------------------------

years <- 2015:2025

coverage <- data.frame(
  year = years,
  records = integer(length(years)),
  valid_population = integer(length(years)),
  valid_age_65_plus = integer(length(years)),
  valid_age_share = integer(length(years)),
  valid_households = integer(length(years)),
  population_coverage_pct = numeric(length(years)),
  aging_coverage_pct = numeric(length(years)),
  household_coverage_pct = numeric(length(years))
)

for (i in seq_along(years)) {
  
  x <- d[d$year == years[i], , drop = FALSE]
  
  coverage$records[i] <- nrow(x)
  
  coverage$valid_population[i] <- sum(
    !is.na(x$population)
  )
  
  coverage$valid_age_65_plus[i] <- sum(
    !is.na(x$population_65_plus)
  )
  
  coverage$valid_age_share[i] <- sum(
    !is.na(x$share_65_plus_pct)
  )
  
  coverage$valid_households[i] <- sum(
    !is.na(x$households)
  )
  
  coverage$population_coverage_pct[i] <- round(
    100 * coverage$valid_population[i] / 92,
    2
  )
  
  coverage$aging_coverage_pct[i] <- round(
    100 * coverage$valid_age_share[i] / 92,
    2
  )
  
  coverage$household_coverage_pct[i] <- round(
    100 * coverage$valid_households[i] / 92,
    2
  )
}

write.csv(
  coverage,
  file.path(
    logs_dir,
    "05_demographic_coverage_by_year.csv"
  ),
  row.names = FALSE
)

cat("\n=== COVERAGE BY YEAR ===\n")
print(coverage, row.names = FALSE)

# ------------------------------------------------------------
# 10 | PAIRED 2015–2025 COVERAGE
# ------------------------------------------------------------

x2015 <- d[
  d$year == 2015,
  c(
    "buurtcode",
    "population",
    "population_65_plus",
    "share_65_plus_pct",
    "households"
  )
]

x2025 <- d[
  d$year == 2025,
  c(
    "buurtcode",
    "population",
    "population_65_plus",
    "share_65_plus_pct",
    "households"
  )
]

paired <- merge(
  x2015,
  x2025,
  by = "buurtcode",
  suffixes = c("_2015", "_2025")
)

population_pairs <- sum(
  !is.na(paired$population_2015) &
    !is.na(paired$population_2025)
)

aging_pairs <- sum(
  !is.na(paired$share_65_plus_pct_2015) &
    !is.na(paired$share_65_plus_pct_2025)
)

household_pairs <- sum(
  !is.na(paired$households_2015) &
    !is.na(paired$households_2025)
)

cat("\n=== PAIRED 2015–2025 COVERAGE ===\n")
cat("Matched neighborhood codes:",
    nrow(paired), "of 92\n")
cat("Valid population pairs:",
    population_pairs, "of 92\n")
cat("Valid aging-share pairs:",
    aging_pairs, "of 92\n")
cat("Valid household pairs:",
    household_pairs, "of 92\n")

# ------------------------------------------------------------
# 11 | SAVE DATA AND AUDIT SUMMARY
# ------------------------------------------------------------

d <- d[
  order(d$buurtcode, d$year),
  ,
  drop = FALSE
]

output <- file.path(
  processed_dir,
  "rotterdam_demographics_2015_2025.csv"
)

write.csv(
  d,
  output,
  row.names = FALSE,
  na = ""
)

audit_summary <- data.frame(
  metric = c(
    "reference_neighborhoods",
    "historical_neighborhoods",
    "missing_reference_codes",
    "age_excess_records",
    "maximum_age_excess",
    "age_excess_above_10",
    "population_pairs",
    "aging_share_pairs",
    "household_pairs"
  ),
  value = c(
    92,
    length(unique(d$buurtcode)),
    length(missing_codes),
    nrow(age_exceptions),
    max_excess,
    serious_excess,
    population_pairs,
    aging_pairs,
    household_pairs
  )
)

write.csv(
  audit_summary,
  file.path(
    logs_dir,
    "05_demographic_audit_summary.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 12 | FINAL VALIDATION
# ------------------------------------------------------------

cat("\n=== SCRIPT 05 VALIDATION ===\n")
cat("Project: PASS\n")
cat("CBS import: PASS\n")
cat("Numeric conversion: PASS\n")
cat("2025 reference neighborhoods: 92\n")
cat("Matched historical neighborhoods:",
    length(unique(d$buurtcode)), "\n")
cat("Extracted records:", nrow(d), "\n")
cat("Population pairs:", population_pairs, "\n")
cat("Aging-share pairs:", aging_pairs, "\n")
cat("Household pairs:", household_pairs, "\n")
cat("Age-count exceptions:", nrow(age_exceptions), "\n")
cat("Exceptions exceeding 10:", serious_excess, "\n")
cat("Processed CSV: SAVED\n")
cat("Audit tables: SAVED\n")
cat("Data approval: PENDING REVIEW\n")
cat("Substantive analysis: NOT STARTED\n")

cat("\n=== SCRIPT 05 COMPLETE ===\n")

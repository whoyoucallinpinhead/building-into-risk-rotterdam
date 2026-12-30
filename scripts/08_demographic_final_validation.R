
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 08 — FINAL DEMOGRAPHIC VALIDATION
# ============================================================
#
# Inputs:
# data/processed/rotterdam_demographics_2015_2025.csv
# data/processed/rotterdam_demographic_change_2015_2025.csv
#
# Outputs:
# logs/08_demographic_population_coverage.csv
# logs/08_demographic_exclusions.csv
# logs/08_demographic_final_validation.csv
#
# No downloads, plots, or changes to processed datasets.
# ============================================================

cat("\n=== SCRIPT 08 START ===\n")

# 01 | PROJECT -----------------------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

if (basename(root) != project_name) {
  stop("Incorrect RStudio project: ", root)
}

processed <- file.path(root, "data", "processed")
logs <- file.path(root, "logs")

historical_file <- file.path(
  processed, "rotterdam_demographics_2015_2025.csv"
)

change_file <- file.path(
  processed, "rotterdam_demographic_change_2015_2025.csv"
)

stopifnot(
  file.exists(historical_file),
  file.exists(change_file),
  dir.exists(logs)
)

historical <- read.csv(
  historical_file,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

change <- read.csv(
  change_file,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

required_historical <- c(
  "buurtcode", "year", "population",
  "households", "population_65_plus",
  "share_65_plus_pct"
)

required_change <- c(
  "buurtcode", "buurtnaam",
  "population_2015", "population_2025",
  "households_2015", "households_2025",
  "share_65_plus_pct_2015",
  "share_65_plus_pct_2025",
  "population_change_absolute",
  "household_change_absolute",
  "aging_change_pp"
)

stopifnot(
  all(required_historical %in% names(historical)),
  all(required_change %in% names(change)),
  nrow(change) == 92L,
  anyDuplicated(change$buurtcode) == 0L
)

cat("Project: PASS\n")
cat("Historical series: LOADED\n")
cat("Demographic change dataset: LOADED\n")

# 02 | INDEPENDENT ENDPOINT VERIFICATION ---------------------

d2015 <- historical[historical$year == 2015, ]
d2025 <- historical[historical$year == 2025, ]

if (
  nrow(d2015) != 91L ||
  nrow(d2025) != 91L
) {
  stop("Unexpected endpoint record counts.")
}

summary_year <- function(d, year_value) {
  data.frame(
    year = year_value,
    neighborhoods = nrow(d),
    population = sum(d$population, na.rm = TRUE),
    households = sum(d$households, na.rm = TRUE),
    population_65_plus = sum(
      d$population_65_plus, na.rm = TRUE
    ),
    stringsAsFactors = FALSE
  )
}

endpoint_summary <- rbind(
  summary_year(d2015, 2015),
  summary_year(d2025, 2025)
)

cat("\n=== VERIFIED ENDPOINT TOTALS ===\n")
print(endpoint_summary, row.names = FALSE)

# 03 | COVERAGE BY POPULATION -------------------------------

# Coverage denominator: population in the 91
# neighborhoods present in the historical series.
#
# Buitenwater has no usable population statistic.
# Therefore this is coverage of the observed
# neighborhood population, not a claim of exact
# municipality-wide coverage.

coverage_rows <- list()

for (year_value in c(2015L, 2025L)) {
  
  x <- historical[
    historical$year == year_value,
    ,
    drop = FALSE
  ]
  
  total_pop <- sum(x$population, na.rm = TRUE)
  
  if (total_pop <= 0) {
    stop("Invalid population total for ", year_value)
  }
  
  for (indicator in c(
    "population",
    "households",
    "share_65_plus_pct"
  )) {
    
    eligible <- !is.na(x[[indicator]])
    
    if (indicator == "share_65_plus_pct") {
      eligible <- eligible &
        !is.na(x$population) &
        x$population > 0
    }
    
    covered <- sum(
      x$population[eligible],
      na.rm = TRUE
    )
    
    coverage_rows[[length(coverage_rows) + 1L]] <-
      data.frame(
        year = year_value,
        indicator = indicator,
        eligible_neighborhoods = sum(eligible),
        observed_neighborhoods = nrow(x),
        covered_population = covered,
        observed_population = total_pop,
        coverage_pct = round(
          100 * covered / total_pop, 4
        ),
        stringsAsFactors = FALSE
      )
  }
}

coverage <- do.call(rbind, coverage_rows)

# Paired aging coverage is the population in
# neighborhoods with valid aging shares at BOTH
# endpoints, divided by the observed population
# in each endpoint year.

paired_aging_codes <- change$buurtcode[
  !is.na(change$aging_change_pp)
]

paired_rows <- list()

for (year_value in c(2015L, 2025L)) {
  
  x <- historical[
    historical$year == year_value,
    ,
    drop = FALSE
  ]
  
  eligible <- x$buurtcode %in% paired_aging_codes
  
  total_pop <- sum(x$population, na.rm = TRUE)
  
  covered <- sum(
    x$population[eligible],
    na.rm = TRUE
  )
  
  paired_rows[[length(paired_rows) + 1L]] <-
    data.frame(
      year = year_value,
      indicator = "paired_aging_change",
      eligible_neighborhoods = sum(eligible),
      observed_neighborhoods = nrow(x),
      covered_population = covered,
      observed_population = total_pop,
      coverage_pct = round(
        100 * covered / total_pop, 4
      ),
      stringsAsFactors = FALSE
    )
}

coverage <- rbind(
  coverage,
  do.call(rbind, paired_rows)
)

write.csv(
  coverage,
  file.path(
    logs, "08_demographic_population_coverage.csv"
  ),
  row.names = FALSE
)

cat("\n=== DEMOGRAPHIC COVERAGE ===\n")
print(coverage, row.names = FALSE)

# 04 | AGING EXCLUSIONS --------------------------------------

excluded <- change[
  is.na(change$aging_change_pp),
  c(
    "buurtcode", "buurtnaam",
    "population_2015", "population_2025",
    "share_65_plus_pct_2015",
    "share_65_plus_pct_2025"
  ),
  drop = FALSE
]

write.csv(
  excluded,
  file.path(logs, "08_demographic_exclusions.csv"),
  row.names = FALSE,
  na = ""
)

cat("\n=== AGING-CHANGE EXCLUSIONS ===\n")
print(excluded, row.names = FALSE)

# 05 | INDEPENDENT CHANGE CHECKS -----------------------------

check_change <- function(
    baseline, endpoint, reported
) {
  
  expected <- endpoint - baseline
  
  comparable <- !is.na(expected) &
    !is.na(reported)
  
  if (!any(comparable)) {
    return(FALSE)
  }
  
  all(
    abs(expected[comparable] -
          reported[comparable]) < 1e-7
  ) &&
    identical(is.na(expected), is.na(reported))
}

population_ok <- check_change(
  change$population_2015,
  change$population_2025,
  change$population_change_absolute
)

household_ok <- check_change(
  change$households_2015,
  change$households_2025,
  change$household_change_absolute
)

aging_ok <- check_change(
  change$share_65_plus_pct_2015,
  change$share_65_plus_pct_2025,
  change$aging_change_pp
)

# Also independently check that the endpoint values
# in Script 06 match the historical input.

endpoint_matches <- TRUE

for (year_value in c(2015L, 2025L)) {
  
  x <- historical[
    historical$year == year_value,
    ,
    drop = FALSE
  ]
  
  idx <- match(x$buurtcode, change$buurtcode)
  
  if (anyNA(idx)) {
    endpoint_matches <- FALSE
    next
  }
  
  for (field in c("population", "households")) {
    
    stored <- change[[paste0(field, "_", year_value)]][idx]
    original <- x[[field]]
    
    if (!isTRUE(all.equal(
      stored, original,
      check.attributes = FALSE
    ))) {
      endpoint_matches <- FALSE
    }
  }
}

cat("\n=== CHANGE CALCULATION CHECKS ===\n")
cat("Population changes:", population_ok, "\n")
cat("Household changes:", household_ok, "\n")
cat("Aging percentage-point changes:", aging_ok, "\n")
cat("Historical endpoint agreement:",
    endpoint_matches, "\n")

# 06 | APPROVAL GATE -----------------------------------------

paired_coverage <- coverage[
  coverage$indicator == "paired_aging_change",
  ,
  drop = FALSE
]

coverage_pass <- (
  nrow(paired_coverage) == 2L &&
    all(paired_coverage$coverage_pct >= 90)
)

approval <- (
  coverage_pass &&
    population_ok &&
    household_ok &&
    aging_ok &&
    endpoint_matches
)

validation <- data.frame(
  check = c(
    "population_change_arithmetic",
    "household_change_arithmetic",
    "aging_change_arithmetic",
    "historical_endpoint_agreement",
    "paired_aging_population_coverage_90pct",
    "final_demographic_approval"
  ),
  result = c(
    population_ok,
    household_ok,
    aging_ok,
    endpoint_matches,
    coverage_pass,
    approval
  ),
  stringsAsFactors = FALSE
)

write.csv(
  validation,
  file.path(
    logs, "08_demographic_final_validation.csv"
  ),
  row.names = FALSE
)

cat("\n=== SCRIPT 08 VALIDATION ===\n")
print(validation, row.names = FALSE)

cat(
  "Demographic dataset:",
  if (approval) "APPROVED" else "NOT APPROVED",
  "\n"
)

cat("Processed files: UNCHANGED\n")
cat("Validation logs: SAVED\n")

cat("\n=== SCRIPT 08 COMPLETE ===\n")

if (!approval) {
  stop(
    "Demographic approval gate failed. ",
    "Review the validation output."
  )
}


# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 18 — POPULATION & HOUSEHOLD CHANGE
# COMPLETE CORRECTED REPLACEMENT
# ============================================================
#
# MAP-03: Two-panel neighborhood change map, 2015–2025
#
# A: Population percentage change
# B: Household percentage change
#
# Input:
# data/processed/rotterdam_demographic_change_2015_2025.gpkg
#
# Outputs:
# outputs/maps/MAP-03_population_household_change.png
# outputs/tables/MAP-03_population_household_change.csv
#
# Base R + sf + native macOS Quartz.
# No ggplot, Cairo, X11, downloads, or new packages.
# ============================================================

cat("\n=== SCRIPT 18 START ===\n")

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

input_file <- file.path(
  root,
  "data", "processed",
  "rotterdam_demographic_change_2015_2025.gpkg"
)

output_file <- file.path(
  root,
  "outputs", "maps",
  "MAP-03_population_household_change.png"
)

table_file <- file.path(
  root,
  "outputs", "tables",
  "MAP-03_population_household_change.csv"
)

stopifnot(
  file.exists(input_file),
  dir.exists(dirname(output_file)),
  dir.exists(dirname(table_file))
)

# 02 | LOAD EXISTING VALIDATED DATA --------------------------

cat("\n=== LOADING DEMOGRAPHIC DATA ===\n")

neighborhoods <- sf::st_read(
  input_file,
  layer = "rotterdam_demographic_change_2015_2025",
  quiet = TRUE
)

if (nrow(neighborhoods) != 92L) {
  stop("Expected 92 Rotterdam neighborhoods.")
}

if (sf::st_crs(neighborhoods)$epsg != 28992) {
  stop("Expected EPSG:28992.")
}

# 03 | IDENTIFY 2015 AND 2025 COUNT FIELDS -------------------

# Use counts, not pre-existing growth fields.
# The four columns must uniquely identify the
# two years and two demographic measures.

available <- names(neighborhoods)

normalize_name <- function(x) {
  tolower(gsub("[^a-z0-9]", "", x))
}

normalized <- normalize_name(available)

find_count_field <- function(measure, year) {
  
  if (measure == "population") {
    
    exact <- c(
      paste0("population_", year),
      paste0("population", year),
      paste0("pop_", year),
      paste0("pop", year),
      paste0("total_population_", year),
      paste0("totalpopulation", year),
      paste0("inwoners_", year),
      paste0("inwoners", year)
    )
    
    measure_pattern <- "population|inwoners|bevolking"
    
  } else {
    
    exact <- c(
      paste0("households_", year),
      paste0("households", year),
      paste0("household_", year),
      paste0("household", year),
      paste0("hh_", year),
      paste0("hh", year),
      paste0("total_households_", year),
      paste0("totalhouseholds", year),
      paste0("huishoudens_", year),
      paste0("huishoudens", year)
    )
    
    measure_pattern <- "household|huishoudens"
  }
  
  exact_index <- match(
    normalize_name(exact),
    normalized
  )
  
  exact_index <- exact_index[
    !is.na(exact_index)
  ]
  
  if (length(exact_index) > 0L) {
    return(available[exact_index[1]])
  }
  
  candidates <- which(
    grepl(measure_pattern, normalized) &
      grepl(year, normalized) &
      !grepl(
        "change|growth|delta|diff|pct|percent|share|rate",
        normalized
      )
  )
  
  if (length(candidates) == 1L) {
    return(available[candidates])
  }
  
  stop(
    "Could not uniquely identify ",
    measure, " count for ", year,
    ".\nAvailable fields:\n",
    paste(available, collapse = "\n")
  )
}

pop15_field <- find_count_field("population", "2015")
pop25_field <- find_count_field("population", "2025")
hh15_field  <- find_count_field("households", "2015")
hh25_field  <- find_count_field("households", "2025")

cat("\n=== SOURCE COUNT FIELDS ===\n")

cat("Population 2015:", pop15_field, "\n")
cat("Population 2025:", pop25_field, "\n")
cat("Households 2015:", hh15_field, "\n")
cat("Households 2025:", hh25_field, "\n")

# 04 | CALCULATE PERCENTAGE CHANGES --------------------------

to_number <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

pop15 <- to_number(neighborhoods[[pop15_field]])
pop25 <- to_number(neighborhoods[[pop25_field]])

hh15 <- to_number(neighborhoods[[hh15_field]])
hh25 <- to_number(neighborhoods[[hh25_field]])

# Negative counts, if present, are invalid.

pop15[!is.finite(pop15) | pop15 < 0] <- NA_real_
pop25[!is.finite(pop25) | pop25 < 0] <- NA_real_

hh15[!is.finite(hh15) | hh15 < 0] <- NA_real_
hh25[!is.finite(hh25) | hh25 < 0] <- NA_real_

# Percentage change requires a positive baseline.
# A zero baseline cannot produce a meaningful
# percentage growth rate.

valid_population <- (
  !is.na(pop15) &
    !is.na(pop25) &
    pop15 > 0
)

valid_households <- (
  !is.na(hh15) &
    !is.na(hh25) &
    hh15 > 0
)

population_change <- rep(
  NA_real_,
  nrow(neighborhoods)
)

household_change <- rep(
  NA_real_,
  nrow(neighborhoods)
)

population_change[valid_population] <-
  100 * (
    pop25[valid_population] -
      pop15[valid_population]
  ) / pop15[valid_population]

household_change[valid_households] <-
  100 * (
    hh25[valid_households] -
      hh15[valid_households]
  ) / hh15[valid_households]

population_valid <- sum(
  !is.na(population_change)
)

household_valid <- sum(
  !is.na(household_change)
)

cat("\n=== MAP-03 DATA COVERAGE ===\n")

cat("Neighborhoods:", nrow(neighborhoods), "\n")
cat("Valid population comparisons:", population_valid, "\n")
cat("Valid household comparisons:", household_valid, "\n")

cat(
  "Unavailable population comparisons:",
  sum(is.na(population_change)),
  "\n"
)

cat(
  "Unavailable household comparisons:",
  sum(is.na(household_change)),
  "\n"
)

# Do not require identical coverage across
# population and household measures.

if (
  population_valid < 80L ||
  household_valid < 80L
) {
  stop(
    "Unexpectedly low coverage; review source fields."
  )
}

# 05 | SAVE COMPLETE SUMMARY ---------------------------------

summary_data <- sf::st_drop_geometry(
  neighborhoods
)

summary_data$map03_population_2015 <- pop15
summary_data$map03_population_2025 <- pop25

summary_data$map03_households_2015 <- hh15
summary_data$map03_households_2025 <- hh25

summary_data$map03_population_change_pct <-
  population_change

summary_data$map03_household_change_pct <-
  household_change

summary_data$map03_population_valid <-
  valid_population

summary_data$map03_household_valid <-
  valid_households

write.csv(
  summary_data,
  table_file,
  row.names = FALSE
)

# 06 | COMMON COLOR SCALE ------------------------------------

all_values <- c(
  population_change,
  household_change
)

scale_limit <- max(
  1,
  ceiling(max(abs(all_values), na.rm = TRUE))
)

# Shared symmetric scale.
# No values are clipped or discarded.

palette_colors <- grDevices::colorRampPalette(
  c(
    "#397C9E",
    "#F5F6F8",
    "#D66B42"
  )
)(201)

assign_colors <- function(values) {
  
  index <- round(
    (values + scale_limit) /
      (2 * scale_limit) * 200
  ) + 1
  
  index <- pmax(1, pmin(201, index))
  
  result <- rep(
    "#C9CDD1",
    length(values)
  )
  
  good <- !is.na(values)
  
  result[good] <- palette_colors[index[good]]
  
  result
}

population_colors <- assign_colors(
  population_change
)

household_colors <- assign_colors(
  household_change
)

cat("\n=== MAP-03 CHANGE DISTRIBUTION ===\n")

cat(
  "Population range (%):",
  round(min(population_change, na.rm = TRUE), 2),
  "to",
  round(max(population_change, na.rm = TRUE), 2),
  "\n"
)

cat(
  "Household range (%):",
  round(min(household_change, na.rm = TRUE), 2),
  "to",
  round(max(household_change, na.rm = TRUE), 2),
  "\n"
)

cat(
  "Shared color scale:",
  -scale_limit,
  "to",
  scale_limit,
  "%\n"
)

# 07 | DRAW MAP ----------------------------------------------

draw_map <- function() {
  
  old_par <- par(no.readonly = TRUE)
  
  on.exit(
    {
      layout(1)
      par(old_par)
    },
    add = TRUE
  )
  
  # Two maps, shared legend, full-width footer.
  
  layout(
    matrix(
      c(
        1, 2, 3,
        4, 4, 4
      ),
      nrow = 2,
      byrow = TRUE
    ),
    widths = c(1, 1, 0.35),
    heights = c(5.5, 1.15)
  )
  
  # PANEL A -----------------------------------------------
  
  par(
    mar = c(1, 1.5, 4.5, 0.5)
  )
  
  plot(
    sf::st_geometry(neighborhoods),
    col = population_colors,
    border = "#FFFFFF",
    lwd = 0.4,
    axes = FALSE,
    asp = 1,
    main = ""
  )
  
  title(
    main = "A  |  Population Change",
    cex.main = 1.1,
    font.main = 2,
    col.main = "#243746",
    line = 2.5
  )
  
  mtext(
    "Residents | 2015–2025",
    side = 3,
    line = 0.7,
    cex = 0.85,
    col = "#52636F"
  )
  
  # PANEL B -----------------------------------------------
  
  par(
    mar = c(1, 1.5, 4.5, 0.5)
  )
  
  plot(
    sf::st_geometry(neighborhoods),
    col = household_colors,
    border = "#FFFFFF",
    lwd = 0.4,
    axes = FALSE,
    asp = 1,
    main = ""
  )
  
  title(
    main = "B  |  Household Change",
    cex.main = 1.1,
    font.main = 2,
    col.main = "#243746",
    line = 2.5
  )
  
  mtext(
    "Households | 2015–2025",
    side = 3,
    line = 0.7,
    cex = 0.85,
    col = "#52636F"
  )
  
  # SHARED LEGEND -----------------------------------------
  
  par(
    mar = c(3, 0, 4.5, 1)
  )
  
  plot.new()
  
  plot.window(
    xlim = c(0, 1),
    ylim = c(0, 1)
  )
  
  text(
    0,
    0.92,
    "Change (%)",
    adj = c(0, 0.5),
    font = 2,
    cex = 0.82,
    col = "#34444F"
  )
  
  bottom <- 0.19
  top <- 0.78
  
  for (i in seq_len(201)) {
    
    y0 <- bottom +
      (i - 1) / 201 * (top - bottom)
    
    y1 <- bottom +
      i / 201 * (top - bottom)
    
    rect(
      0.08, y0,
      0.35, y1,
      col = palette_colors[i],
      border = NA
    )
  }
  
  rect(
    0.08, bottom,
    0.35, top,
    border = "#B8C1C8",
    lwd = 0.6
  )
  
  ticks <- c(
    -scale_limit,
    -scale_limit / 2,
    0,
    scale_limit / 2,
    scale_limit
  )
  
  for (tick in ticks) {
    
    yy <- bottom +
      (tick + scale_limit) /
      (2 * scale_limit) * (top - bottom)
    
    label <- if (tick > 0) {
      paste0("+", format(tick, trim = TRUE))
    } else {
      format(tick, trim = TRUE)
    }
    
    text(
      0.43,
      yy,
      label,
      adj = c(0, 0.5),
      cex = 0.7,
      col = "#34444F"
    )
  }
  
  rect(
    0.08, 0.06,
    0.30, 0.11,
    col = "#C9CDD1",
    border = NA
  )
  
  text(
    0.39,
    0.085,
    "N/A",
    adj = c(0, 0.5),
    cex = 0.72,
    col = "#52636F"
  )
  
  # FOOTER -----------------------------------------------
  
  par(
    mar = c(0, 1.5, 0, 1.5)
  )
  
  plot.new()
  
  text(
    0,
    0.78,
    "Rotterdam Neighborhood Demographic Change | 2015–2025",
    adj = c(0, 0.5),
    font = 2,
    cex = 1.05,
    col = "#243746"
  )
  
  text(
    0,
    0.49,
    paste0(
      "Valid comparisons: population ",
      population_valid,
      "/92; households ",
      household_valid,
      "/92. Gray = unavailable or zero baseline."
    ),
    adj = c(0, 0.5),
    cex = 0.78,
    col = "#52636F"
  )
  
  text(
    0,
    0.22,
    paste(
      "Source: CBS demographic time series",
      "harmonized to 2025 neighborhoods.",
      "Percentage change relative to 2015;",
      "descriptive, not causal."
    ),
    adj = c(0, 0.5),
    cex = 0.75,
    col = "#52636F"
  )
}

# 08 | DISPLAY IN RSTUDIO ------------------------------------

cat("\n=== DISPLAYING MAP-03 ===\n")

draw_map()

# 09 | SAVE USING MACOS QUARTZ -------------------------------

cat("\n=== SAVING MAP-03 WITH QUARTZ ===\n")

grDevices::quartz(
  type = "png",
  file = output_file,
  width = 14,
  height = 8.5,
  dpi = 300,
  bg = "white"
)

tryCatch(
  {
    draw_map()
  },
  finally = {
    grDevices::dev.off()
  }
)

# 10 | FINAL VALIDATION --------------------------------------

if (!file.exists(output_file)) {
  stop("MAP-03 PNG was not created.")
}

if (file.info(output_file)$size <= 0) {
  stop("MAP-03 PNG is empty.")
}

cat("\n=== MAP-03 VALIDATION ===\n")

cat("Neighborhoods mapped:", nrow(neighborhoods), "\n")
cat(
  "Population comparisons:",
  population_valid,
  "\n"
)
cat(
  "Household comparisons:",
  household_valid,
  "\n"
)

cat(
  "PNG:",
  normalizePath(output_file, winslash = "/"),
  "\n"
)

cat(
  "PNG size (MB):",
  round(
    file.info(output_file)$size / 1024^2,
    2
  ),
  "\n"
)

cat("RStudio Plots pane: DISPLAY REQUESTED\n")
cat("Downloads: NONE\n")
cat("Source datasets: UNCHANGED\n")

cat("\n=== SCRIPT 18 COMPLETE ===\n")

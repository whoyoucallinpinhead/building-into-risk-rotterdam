
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 19 — FINALIZE POPULATION & HOUSEHOLD CHANGE MAP
# ============================================================
#
# Replaces MAP-03 with a readable color scale.
# Original demographic percentages remain unchanged.
#
# Visualization scale: -100% to +100%
# Values > +100% shown in highest-growth color.
#
# Inputs:
# outputs/tables/MAP-03_population_household_change.csv
# data/processed/rotterdam_buurten_2025.gpkg
#
# Output:
# outputs/maps/MAP-03_population_household_change.png
#
# Base R + sf + macOS Quartz
# ============================================================

cat("\n=== SCRIPT 19 START ===\n")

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

table_file <- file.path(
  root, "outputs", "tables",
  "MAP-03_population_household_change.csv"
)

geography_file <- file.path(
  root, "data", "processed",
  "rotterdam_buurten_2025.gpkg"
)

output_file <- file.path(
  root, "outputs", "maps",
  "MAP-03_population_household_change.png"
)

stopifnot(
  file.exists(table_file),
  file.exists(geography_file),
  dir.exists(dirname(output_file))
)

# 02 | READ EXISTING RESULTS ---------------------------------

cat("\n=== LOADING MAP-03 RESULTS ===\n")

results <- read.csv(
  table_file,
  stringsAsFactors = FALSE
)

required <- c(
  "buurtcode",
  "map03_population_change_pct",
  "map03_household_change_pct"
)

if (!all(required %in% names(results))) {
  stop("Required MAP-03 fields are missing.")
}

if (anyDuplicated(results$buurtcode)) {
  stop("Duplicate neighborhood codes.")
}

neighborhoods <- sf::st_read(
  geography_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

if (nrow(neighborhoods) != 92L) {
  stop("Expected 92 neighborhoods.")
}

if (sf::st_crs(neighborhoods)$epsg != 28992) {
  stop("Expected EPSG:28992.")
}

index <- match(
  as.character(neighborhoods$buurtcode),
  as.character(results$buurtcode)
)

if (anyNA(index)) {
  stop("Some neighborhood codes were not matched.")
}

population_change <- as.numeric(
  results$map03_population_change_pct[index]
)

household_change <- as.numeric(
  results$map03_household_change_pct[index]
)

if (
  sum(!is.na(population_change)) != 86L ||
  sum(!is.na(household_change)) != 84L
) {
  stop("Unexpected MAP-03 data coverage.")
}

# 03 | CAPPED VISUALIZATION SCALE ----------------------------

# The underlying values are NOT modified.
# Only their assigned map colors are capped.

visual_limit <- 100

palette_colors <- grDevices::colorRampPalette(
  c(
    "#397C9E",
    "#F5F6F8",
    "#D66B42"
  )
)(201)

assign_colors <- function(values) {
  
  display_values <- pmax(
    -visual_limit,
    pmin(visual_limit, values)
  )
  
  index <- round(
    (display_values + visual_limit) /
      (2 * visual_limit) * 200
  ) + 1
  
  colors <- rep("#C9CDD1", length(values))
  
  good <- !is.na(values)
  
  colors[good] <- palette_colors[index[good]]
  
  colors
}

population_colors <- assign_colors(population_change)
household_colors <- assign_colors(household_change)

cat("\n=== MAP-03 FINAL SCALE ===\n")

cat("Visual scale: -100% to +100%\n")

cat(
  "Population neighborhoods above +100%:",
  sum(population_change > 100, na.rm = TRUE),
  "\n"
)

cat(
  "Household neighborhoods above +100%:",
  sum(household_change > 100, na.rm = TRUE),
  "\n"
)

cat(
  "Original maximum population change:",
  max(population_change, na.rm = TRUE),
  "%\n"
)

cat(
  "Original maximum household change:",
  max(household_change, na.rm = TRUE),
  "%\n"
)

# 04 | DRAW MAP ----------------------------------------------

draw_map <- function() {
  
  old_par <- par(no.readonly = TRUE)
  
  on.exit({
    layout(1)
    par(old_par)
  }, add = TRUE)
  
  layout(
    matrix(
      c(1, 2, 3, 4, 4, 4),
      nrow = 2,
      byrow = TRUE
    ),
    widths = c(1, 1, 0.35),
    heights = c(5.5, 1.15)
  )
  
  # PANEL A -----------------------------------------------
  
  par(mar = c(1, 1.5, 4.5, 0.5))
  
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
  
  par(mar = c(1, 1.5, 4.5, 0.5))
  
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
  
  # LEGEND ------------------------------------------------
  
  par(mar = c(3, 0, 4.5, 1))
  
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))
  
  text(
    0, 0.92,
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
  
  ticks <- c(-100, -50, 0, 50, 100)
  
  labels <- c(
    "-100%",
    "-50%",
    "0%",
    "+50%",
    "+100%+"
  )
  
  for (i in seq_along(ticks)) {
    
    yy <- bottom +
      (ticks[i] + visual_limit) /
      (2 * visual_limit) * (top - bottom)
    
    text(
      0.43, yy,
      labels[i],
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
    0.39, 0.085,
    "N/A",
    adj = c(0, 0.5),
    cex = 0.72,
    col = "#52636F"
  )
  
  # FOOTER ------------------------------------------------
  
  par(mar = c(0, 1.5, 0, 1.5))
  
  plot.new()
  
  text(
    0, 0.78,
    "Rotterdam Neighborhood Demographic Change | 2015–2025",
    adj = c(0, 0.5),
    font = 2,
    cex = 1.05,
    col = "#243746"
  )
  
  text(
    0, 0.49,
    paste(
      "Valid comparisons: population 86/92;",
      "households 84/92.",
      "Gray = unavailable or zero baseline."
    ),
    adj = c(0, 0.5),
    cex = 0.78,
    col = "#52636F"
  )
  
  text(
    0, 0.22,
    paste(
      "Source: CBS 2015–2025, harmonized",
      "to 2025 neighborhoods.",
      "Colors capped at +/-100%; original",
      "values preserved in the data table."
    ),
    adj = c(0, 0.5),
    cex = 0.75,
    col = "#52636F"
  )
}

# 05 | DISPLAY -----------------------------------------------

cat("\n=== DISPLAYING FINAL MAP-03 ===\n")

draw_map()

# 06 | EXPORT WITH QUARTZ ------------------------------------

cat("\n=== SAVING FINAL MAP-03 ===\n")

grDevices::quartz(
  type = "png",
  file = output_file,
  width = 14,
  height = 8.5,
  dpi = 300,
  bg = "white"
)

tryCatch(
  draw_map(),
  finally = grDevices::dev.off()
)

# 07 | VALIDATE ----------------------------------------------

if (!file.exists(output_file)) {
  stop("Final MAP-03 PNG not created.")
}

cat("\n=== SCRIPT 19 VALIDATION ===\n")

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

cat("Underlying demographic values: UNCHANGED\n")
cat("Visual scale: CAPPED AT +/-100%\n")
cat("Downloads: NONE\n")

cat("\n=== SCRIPT 19 COMPLETE ===\n")

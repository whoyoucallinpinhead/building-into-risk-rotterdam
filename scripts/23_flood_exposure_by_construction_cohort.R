
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 23 — FLOOD EXPOSURE BY CONSTRUCTION COHORT
# FULL REPLACEMENT | FIG-02 LAYOUT CORRECTION
# ============================================================

cat("\n=== SCRIPT 23 START ===\n")

# 01 | PROJECT -----------------------------------------------

root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

stopifnot(
  basename(root) == "Building Into Risk in Rotterdam | GIS + R"
)

for (pkg in c("sf", "terra")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Missing package: ", pkg)
  }
}

input_points <- file.path(
  root, "data/processed/rotterdam_residential_exposure_points.gpkg"
)

input_raster <- file.path(
  root, "data/processed/rotterdam_flood_depth_kleine_kans.tif"
)

output_gpkg <- file.path(
  root, "data/processed/rotterdam_residential_flood_exposure.gpkg"
)

output_csv <- file.path(
  root, "outputs/tables/23_flood_exposure_by_cohort.csv"
)

output_png <- file.path(
  root, "outputs/figures/FIG-02_flood_exposure_by_cohort.png"
)

output_log <- file.path(
  root, "logs/23_flood_exposure_summary.txt"
)

stopifnot(file.exists(input_points), file.exists(input_raster))

# 02 | READ BUILDINGS ----------------------------------------

cat("\n=== LOADING BUILDINGS ===\n")

points <- sf::st_read(
  input_points,
  layer = "rotterdam_residential_exposure_points",
  quiet = TRUE
)

stopifnot(
  nrow(points) == 119117L,
  !anyDuplicated(points$bag_id),
  sf::st_crs(points)$epsg == 28992
)

years <- as.integer(as.character(points$bouwjaar))

if (anyNA(years)) {
  stop("Missing construction years.")
}

cohorts <- ifelse(
  years < 2000, "Pre-2000",
  ifelse(years <= 2014, "2000-2014", "2015+")
)

cohort_levels <- c("Pre-2000", "2000-2014", "2015+")

stopifnot(
  identical(
    as.integer(table(factor(cohorts, levels = cohort_levels))),
    c(101215L, 11150L, 6752L)
  )
)

points$construction_cohort <- cohorts

# 03 | EXTRACT FLOOD DEPTH -----------------------------------

cat("\n=== EXTRACTING FLOOD DEPTH ===\n")

r <- terra::rast(input_raster)

stopifnot(terra::nlyr(r) == 1L)

v <- terra::vect(points)

if (!terra::same.crs(v, r)) {
  v <- terra::project(v, terra::crs(r))
}

extracted <- terra::extract(r, v, ID = TRUE)

depth_field <- setdiff(names(extracted), "ID")

stopifnot(
  length(depth_field) == 1L,
  nrow(extracted) == nrow(points),
  !anyDuplicated(extracted$ID),
  setequal(extracted$ID, seq_len(nrow(points)))
)

depth <- rep(NA_real_, nrow(points))

depth[extracted$ID] <- as.numeric(
  extracted[[depth_field]]
)

if (any(depth < 0, na.rm = TRUE)) {
  stop("Negative raster values detected.")
}

status <- ifelse(
  is.na(depth), "NoData",
  ifelse(depth > 0, "Positive modeled depth", "Recorded zero depth")
)

points$flood_depth_raw <- depth
points$flood_depth_status <- status
points$flood_scenario <- "Kleine kans"
points$flood_depth_units_verified <- FALSE
points$flood_nodata_semantics_verified <- FALSE

# 04 | VALIDATED STATISTICS ----------------------------------

cat("\n=== FLOOD EXPOSURE BY COHORT ===\n")

status_levels <- c(
  "Positive modeled depth",
  "Recorded zero depth",
  "NoData"
)

tab <- table(
  factor(cohorts, levels = cohort_levels),
  factor(status, levels = status_levels)
)

summary_table <- data.frame(
  construction_cohort = cohort_levels,
  total_buildings = as.integer(rowSums(tab)),
  positive_depth = as.integer(tab[, 1]),
  recorded_zero = as.integer(tab[, 2]),
  nodata = as.integer(tab[, 3]),
  stringsAsFactors = FALSE
)

summary_table$positive_pct_of_all <-
  100 * summary_table$positive_depth /
  summary_table$total_buildings

summary_table$zero_pct_of_all <-
  100 * summary_table$recorded_zero /
  summary_table$total_buildings

summary_table$nodata_pct_of_all <-
  100 * summary_table$nodata /
  summary_table$total_buildings

summary_table$valid_raster_values <-
  summary_table$positive_depth +
  summary_table$recorded_zero

summary_table$positive_pct_of_valid <- ifelse(
  summary_table$valid_raster_values > 0,
  100 * summary_table$positive_depth /
    summary_table$valid_raster_values,
  NA_real_
)

summary_table$units_verified <- FALSE
summary_table$nodata_semantics_verified <- FALSE

stopifnot(
  identical(summary_table$positive_depth, c(9823L, 1332L, 863L)),
  identical(summary_table$recorded_zero, c(0L, 0L, 0L)),
  identical(summary_table$nodata, c(91392L, 9818L, 5889L))
)

print(summary_table, row.names = FALSE)

write.csv(summary_table, output_csv, row.names = FALSE)

# 05 | SAVE BUILDING-LEVEL DATA ------------------------------

cat("\n=== SAVING BUILDING EXPOSURE DATA ===\n")

temp_gpkg <- file.path(
  dirname(output_gpkg),
  "23_residential_flood_exposure_temp.gpkg"
)

if (file.exists(temp_gpkg)) unlink(temp_gpkg)

sf::st_write(
  points,
  temp_gpkg,
  layer = "rotterdam_residential_flood_exposure",
  driver = "GPKG",
  quiet = TRUE
)

check <- sf::st_read(
  temp_gpkg,
  layer = "rotterdam_residential_flood_exposure",
  quiet = TRUE
)

stopifnot(
  nrow(check) == 119117L,
  !anyDuplicated(check$bag_id)
)

rm(check)
invisible(gc(verbose = FALSE))

if (file.exists(output_gpkg)) unlink(output_gpkg)

if (!file.rename(temp_gpkg, output_gpkg)) {
  stop("Could not finalize GeoPackage.")
}

# 06 | FIGURE DESIGN -----------------------------------------

cat("\n=== DRAWING REVISED FIG-02 ===\n")

ink <- "#243746"
muted <- "#52636F"
orange <- "#D66B42"
teal <- "#A9C4C7"
rule <- "#E1E7E9"

fmt_n <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

draw_figure <- function() {
  
  # Establish an independent plotting region.
  # All positions below use normalized coordinates.
  
  par(
    mfrow = c(1, 1),
    mar = c(0, 0, 0, 0),
    oma = c(0, 0, 0, 0),
    pty = "m",
    xaxs = "i",
    yaxs = "i",
    bg = "white",
    family = "sans"
  )
  
  plot.new()
  
  plot.window(
    xlim = c(0, 1),
    ylim = c(0, 1),
    asp = NA,
    xaxs = "i",
    yaxs = "i"
  )
  
  # Title and subtitle
  
  text(
    0.055, 0.925,
    "Modeled Flood-Depth Coverage by Construction Cohort",
    adj = c(0, 0.5),
    cex = 1.65,
    font = 2,
    col = ink
  )
  
  text(
    0.055, 0.865,
    "Rotterdam residential buildings | Small-probability flood scenario",
    adj = c(0, 0.5),
    cex = 1.02,
    col = muted
  )
  
  segments(
    0.055, 0.825, 0.945, 0.825,
    col = rule,
    lwd = 1.5
  )
  
  # Layout:
  # Cohort labels: 0.055–0.23
  # Bars:          0.255–0.79
  # Counts:        0.82–0.945
  
  left <- 0.255
  width <- 0.535
  bar_height <- 0.085
  ys <- c(0.705, 0.540, 0.375)
  
  for (i in seq_along(cohort_levels)) {
    
    y <- ys[i]
    
    pct <- summary_table$positive_pct_of_all[i]
    missing_pct <- summary_table$nodata_pct_of_all[i]
    
    # Cohort label
    
    text(
      0.055, y + 0.025,
      cohort_levels[i],
      adj = c(0, 0.5),
      cex = 1.20,
      font = 2,
      col = ink
    )
    
    text(
      0.055, y - 0.025,
      paste(fmt_n(summary_table$total_buildings[i]), "buildings"),
      adj = c(0, 0.5),
      cex = 0.86,
      col = muted
    )
    
    # Full bar: NoData
    
    rect(
      left, y - bar_height / 2,
      left + width, y + bar_height / 2,
      col = teal,
      border = NA
    )
    
    # Positive-depth portion
    
    positive_width <- width * pct / 100
    
    rect(
      left, y - bar_height / 2,
      left + positive_width, y + bar_height / 2,
      col = orange,
      border = NA
    )
    
    text(
      left + positive_width / 2,
      y,
      sprintf("%.1f%%", pct),
      cex = 0.92,
      font = 2,
      col = "white"
    )
    
    text(
      left + positive_width +
        (width - positive_width) / 2,
      y,
      sprintf("%.1f%%", missing_pct),
      cex = 0.95,
      font = 2,
      col = ink
    )
    
    # Count on the right
    
    text(
      0.94, y + 0.023,
      fmt_n(summary_table$positive_depth[i]),
      adj = c(1, 0.5),
      cex = 1.17,
      font = 2,
      col = orange
    )
    
    text(
      0.94, y - 0.030,
      "positive depth",
      adj = c(1, 0.5),
      cex = 0.80,
      col = muted
    )
  }
  
  # Legend
  
  rect(
    0.255, 0.255, 0.276, 0.276,
    col = orange,
    border = NA
  )
  
  text(
    0.288, 0.265,
    "Positive modeled depth",
    adj = c(0, 0.5),
    cex = 0.90,
    col = ink
  )
  
  rect(
    0.555, 0.255, 0.576, 0.276,
    col = teal,
    border = NA
  )
  
  text(
    0.588, 0.265,
    "NoData",
    adj = c(0, 0.5),
    cex = 0.90,
    col = ink
  )
  
  segments(
    0.055, 0.215, 0.945, 0.215,
    col = rule,
    lwd = 1.5
  )
  
  # Footer
  
  text(
    0.055, 0.165,
    paste(
      "12,018 of 119,117 residential buildings",
      "have positive modeled flood-depth values."
    ),
    adj = c(0, 0.5),
    cex = 0.95,
    col = ink
  )
  
  text(
    0.055, 0.115,
    paste(
      "NoData is not classified as zero exposure.",
      "Percentages use all buildings within each construction cohort."
    ),
    adj = c(0, 0.5),
    cex = 0.82,
    col = muted
  )
  
  text(
    0.055, 0.065,
    paste(
      "Sources: BAG; Climate Impact Atlas / LIWO.",
      "Flood scenario: kleine kans."
    ),
    adj = c(0, 0.5),
    cex = 0.80,
    col = muted
  )
}

# 07 | DISPLAY AND EXPORT ------------------------------------

# A fresh device layout avoids inherited spatial
# plotting settings from previous sf maps.

draw_figure()

grDevices::quartz(
  type = "png",
  file = output_png,
  width = 12,
  height = 7.2,
  dpi = 144,
  bg = "white"
)

tryCatch(
  draw_figure(),
  finally = grDevices::dev.off()
)

# 08 | VALIDATION --------------------------------------------

stopifnot(
  file.exists(output_png),
  file.exists(output_csv),
  file.exists(output_gpkg)
)

writeLines(
  c(
    "SCRIPT 23 — FLOOD EXPOSURE BY CONSTRUCTION COHORT",
    paste("Residential buildings:", nrow(points)),
    paste("Positive depth:", sum(depth > 0, na.rm = TRUE)),
    paste("Recorded zero:", sum(depth == 0, na.rm = TRUE)),
    paste("NoData:", sum(is.na(depth))),
    "Units verified: NO",
    "NoData semantics verified: NO",
    paste("Figure:", output_png),
    paste("GeoPackage:", output_gpkg)
  ),
  output_log
)

cat("\n=== SCRIPT 23 VALIDATION ===\n")

cat("Residential buildings:", nrow(points), "\n")
cat("Positive depth:", sum(depth > 0, na.rm = TRUE), "\n")
cat("Recorded zero:", sum(depth == 0, na.rm = TRUE), "\n")
cat("NoData:", sum(is.na(depth)), "\n")

cat(
  "Figure size (MB):",
  round(file.info(output_png)$size / 1024^2, 2),
  "\n"
)

cat("FIG-02: OVERWRITTEN\n")
cat("RStudio Plots pane: DISPLAY REQUESTED\n")
cat("Downloads: NONE\n")

cat("\n=== SCRIPT 23 COMPLETE ===\n")

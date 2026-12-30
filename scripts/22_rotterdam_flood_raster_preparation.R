
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 22 — ROTTERDAM FLOOD RASTER PREPARATION
# ============================================================
#
# Input:
# data/raw/flood/
# maximale_waterdiepte_nederland_kleine_kans_20260128.tif
#
# Outputs:
# data/processed/rotterdam_flood_depth_kleine_kans.tif
# outputs/tables/22_flood_raster_summary.csv
# logs/22_flood_raster_preparation.txt
#
# No exposure statistics calculated in this script.
# ============================================================

cat("\n=== SCRIPT 22 START ===\n")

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

for (pkg in c("sf", "terra")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Required package missing: ", pkg)
  }
}

input_file <- file.path(
  root, "data", "raw", "flood",
  "maximale_waterdiepte_nederland_kleine_kans_20260128.tif"
)

buurt_file <- file.path(
  root, "data", "processed",
  "rotterdam_buurten_2025.gpkg"
)

points_file <- file.path(
  root, "data", "processed",
  "rotterdam_residential_exposure_points.gpkg"
)

output_file <- file.path(
  root, "data", "processed",
  "rotterdam_flood_depth_kleine_kans.tif"
)

summary_file <- file.path(
  root, "outputs", "tables",
  "22_flood_raster_summary.csv"
)

log_file <- file.path(
  root, "logs",
  "22_flood_raster_preparation.txt"
)

stopifnot(
  file.exists(input_file),
  file.exists(buurt_file),
  file.exists(points_file)
)

# 02 | READ NATIONAL RASTER ----------------------------------

cat("\n=== NATIONAL FLOOD RASTER ===\n")

r <- terra::rast(input_file)

if (terra::nlyr(r) != 1L) {
  stop("Expected a single-band flood-depth raster.")
}

if (!nzchar(terra::crs(r))) {
  stop("Flood raster has no CRS.")
}

cat("Raster bands:", terra::nlyr(r), "\n")
cat("Raster rows:", terra::nrow(r), "\n")
cat("Raster columns:", terra::ncol(r), "\n")

cat(
  "Raster resolution:",
  paste(terra::res(r), collapse = " x "),
  "\n"
)

cat("Raster CRS:", terra::crs(r), "\n")

# 03 | READ ROTTERDAM GEOGRAPHY ------------------------------

cat("\n=== ROTTERDAM GEOGRAPHY ===\n")

buurten <- sf::st_read(
  buurt_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

if (nrow(buurten) != 92L) {
  stop("Expected 92 neighborhoods.")
}

if (sf::st_crs(buurten)$epsg != 28992) {
  stop("Expected EPSG:28992.")
}

municipality <- sf::st_union(
  sf::st_geometry(buurten)
)

study_area <- sf::st_sf(
  geometry = sf::st_buffer(
    municipality,
    dist = 500
  )
)

study_vector <- terra::vect(study_area)

study_vector <- terra::project(
  study_vector,
  terra::crs(r)
)

# 04 | CROP TO ROTTERDAM -------------------------------------

cat("\n=== CROPPING NATIONAL FLOOD RASTER ===\n")

# Crop first: avoids loading the entire national
# raster into memory.

r_crop <- terra::crop(
  r,
  study_vector,
  snap = "out"
)

cat(
  "Cropped dimensions:",
  terra::nrow(r_crop),
  "x",
  terra::ncol(r_crop),
  "\n"
)

# Mask to the buffered Rotterdam study area.

r_mask <- terra::mask(
  r_crop,
  study_vector
)

# 05 | INSPECT NUMERICAL VALUES ------------------------------

cat("\n=== FLOOD RASTER VALUES ===\n")

stats <- terra::global(
  r_mask,
  fun = c("min", "max", "mean"),
  na.rm = TRUE
)

minimum <- as.numeric(stats[1, "min"])
maximum <- as.numeric(stats[1, "max"])
average <- as.numeric(stats[1, "mean"])

cat("Minimum raster value:", minimum, "\n")
cat("Maximum raster value:", maximum, "\n")
cat("Mean valid raster value:", average, "\n")

cat(
  "Raster datatype:",
  terra::datatype(r),
  "\n"
)

cat(
  "Raster NoData flag:",
  paste(terra::NAflag(r), collapse = ", "),
  "\n"
)

if (
  !is.finite(minimum) ||
  !is.finite(maximum)
) {
  stop("No valid numerical flood raster cells found.")
}

if (minimum < 0) {
  stop(
    "Negative values found; inspect depth encoding."
  )
}

# 06 | SAVE ROTTERDAM RASTER ---------------------------------

cat("\n=== SAVING ROTTERDAM FLOOD RASTER ===\n")

terra::writeRaster(
  r_mask,
  output_file,
  overwrite = TRUE,
  gdal = c(
    "COMPRESS=LZW",
    "TILED=YES"
  )
)

if (!file.exists(output_file)) {
  stop("Rotterdam GeoTIFF was not created.")
}

# 07 | TEST RESIDENTIAL POINT COVERAGE -----------------------

cat("\n=== RESIDENTIAL POINT COVERAGE ===\n")

points <- sf::st_read(
  points_file,
  layer = "rotterdam_residential_exposure_points",
  quiet = TRUE
)

if (nrow(points) != 119117L) {
  stop("Unexpected residential building count.")
}

point_vector <- terra::vect(points)

point_vector <- terra::project(
  point_vector,
  terra::crs(r_mask)
)

extracted <- terra::extract(
  r_mask,
  point_vector
)

depth_column <- names(extracted)[2]

depth_values <- extracted[[depth_column]]

valid_depth <- sum(!is.na(depth_values))
missing_depth <- sum(is.na(depth_values))

cat("Residential buildings:", nrow(points), "\n")
cat("Buildings with numerical raster values:", valid_depth, "\n")
cat("Buildings with NoData:", missing_depth, "\n")

cat(
  "Numerical raster coverage (%):",
  round(
    100 * valid_depth / nrow(points),
    2
  ),
  "\n"
)

# IMPORTANT:
# NoData is NOT automatically treated as zero depth.
# We must verify whether NoData represents dry areas,
# areas outside modeled flood scenarios, or missing data.

# 08 | SAVE SUMMARY ------------------------------------------

summary_data <- data.frame(
  source_file = basename(input_file),
  scenario = "Kleine kans",
  period = "Huidig",
  raster_min = minimum,
  raster_max = maximum,
  raster_mean_valid = average,
  residential_buildings = nrow(points),
  buildings_with_values = valid_depth,
  buildings_with_nodata = missing_depth,
  units_verified = FALSE,
  nodata_semantics_verified = FALSE,
  exposure_calculated = FALSE
)

write.csv(
  summary_data,
  summary_file,
  row.names = FALSE
)

# 09 | LOG ---------------------------------------------------

log_lines <- c(
  "SCRIPT 22 — ROTTERDAM FLOOD RASTER PREPARATION",
  paste("Source:", input_file),
  paste("Output:", output_file),
  paste("Raster minimum:", minimum),
  paste("Raster maximum:", maximum),
  paste("Raster mean:", average),
  paste("Residential buildings:", nrow(points)),
  paste("Buildings with values:", valid_depth),
  paste("Buildings with NoData:", missing_depth),
  "Flood depth units: NOT YET VERIFIED",
  "NoData semantics: NOT YET VERIFIED",
  "Exposure calculated: NO"
)

writeLines(
  log_lines,
  log_file
)

# 10 | FINAL VALIDATION --------------------------------------

cat("\n=== SCRIPT 22 VALIDATION ===\n")

cat(
  "Rotterdam raster:",
  normalizePath(
    output_file,
    winslash = "/"
  ),
  "\n"
)

cat(
  "Raster size (MB):",
  round(
    file.info(output_file)$size / 1024^2,
    2
  ),
  "\n"
)

cat("Exposure calculated: NO\n")
cat("Downloads: NONE\n")

cat("\n=== SCRIPT 22 COMPLETE ===\n")

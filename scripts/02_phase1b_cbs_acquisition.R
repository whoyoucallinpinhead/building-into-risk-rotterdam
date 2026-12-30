
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# PHASE 1B — CBS DATA ACQUISITION AND INITIAL AUDIT
# ============================================================

cat("\n=== PHASE 1B START ===\n")

# ------------------------------------------------------------
# 01 | VERIFY PROJECT
# ------------------------------------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"

project_root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

stopifnot(basename(project_root) == project_name)

raw_dir <- file.path(project_root, "data/raw/cbs")
processed_dir <- file.path(project_root, "data/processed")
logs_dir <- file.path(project_root, "logs")

stopifnot(
  dir.exists(raw_dir),
  dir.exists(processed_dir),
  dir.exists(logs_dir)
)

cat("Project: PASS\n")

# ------------------------------------------------------------
# 02 | PACKAGE CHECK
# ------------------------------------------------------------

required_packages <- c(
  "sf",
  "readxl"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

for (package in required_packages) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Required package unavailable: ", package)
  }
}

cat("Required packages: PASS\n")

# ------------------------------------------------------------
# 03 | OFFICIAL CBS DOWNLOADS
# ------------------------------------------------------------

download_sources <- data.frame(
  source_id = c(
    "CBS_BUURT_2025",
    "CBS_DEMOGRAPHIC_SERIES"
  ),
  url = c(
    paste0(
      "https://geodata.cbs.nl/files/",
      "Wijkenbuurtkaart/",
      "WijkBuurtkaart_2025_v2.zip"
    ),
    paste0(
      "https://download.cbs.nl/",
      "regionale-kaarten/",
      "Tijdreeks_wijken_en_buurten_demografie.xlsx"
    )
  ),
  filename = c(
    "WijkBuurtkaart_2025_v2.zip",
    "Tijdreeks_wijken_en_buurten_demografie.xlsx"
  ),
  stringsAsFactors = FALSE
)

download_sources$success <- FALSE
download_sources$bytes <- NA_real_

for (i in seq_len(nrow(download_sources))) {
  
  destination <- file.path(
    raw_dir,
    download_sources$filename[i]
  )
  
  if (!file.exists(destination) ||
      file.size(destination) == 0) {
    
    temporary <- tempfile()
    
    result <- tryCatch(
      suppressWarnings(
        utils::download.file(
          url = download_sources$url[i],
          destfile = temporary,
          mode = "wb",
          method = "libcurl",
          quiet = TRUE
        )
      ),
      error = function(e) 1L
    )
    
    if (identical(as.integer(result), 0L) &&
        file.exists(temporary) &&
        file.size(temporary) > 1000) {
      
      file.copy(
        temporary,
        destination,
        overwrite = TRUE
      )
    }
    
    if (file.exists(temporary)) {
      unlink(temporary)
    }
  }
  
  download_sources$success[i] <-
    file.exists(destination) &&
    file.size(destination) > 1000
  
  if (download_sources$success[i]) {
    download_sources$bytes[i] <- file.size(destination)
  }
  
  cat(
    download_sources$source_id[i],
    ":",
    if (download_sources$success[i]) "PASS" else "FAIL",
    "\n"
  )
}

write.csv(
  download_sources,
  file.path(logs_dir, "cbs_download_audit.csv"),
  row.names = FALSE
)

if (!all(download_sources$success)) {
  stop("CBS acquisition incomplete. No processing performed.")
}

# ------------------------------------------------------------
# 04 | INSPECT GEOPACKAGE ARCHIVE
# ------------------------------------------------------------

zip_file <- file.path(
  raw_dir,
  "WijkBuurtkaart_2025_v2.zip"
)

archive_files <- utils::unzip(
  zip_file,
  list = TRUE
)

gpkg_files <- archive_files$Name[
  grepl("\\.gpkg$", archive_files$Name, ignore.case = TRUE)
]

cat("GeoPackages in archive:", length(gpkg_files), "\n")

if (length(gpkg_files) != 1L) {
  stop(
    "Expected exactly one GeoPackage. ",
    "Inspect the archive before proceeding."
  )
}

extraction_dir <- file.path(
  raw_dir,
  "WijkBuurtkaart_2025_v2"
)

dir.create(
  extraction_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

utils::unzip(
  zip_file,
  files = gpkg_files,
  exdir = extraction_dir,
  overwrite = TRUE
)

gpkg_path <- file.path(
  extraction_dir,
  gpkg_files
)

if (!file.exists(gpkg_path)) {
  stop("Extracted GeoPackage not found.")
}

layer_info <- sf::st_layers(gpkg_path)

layer_audit <- data.frame(
  layer = layer_info$name,
  geometry_type = as.character(layer_info$geomtype),
  feature_count = as.numeric(layer_info$features),
  stringsAsFactors = FALSE
)

write.csv(
  layer_audit,
  file.path(logs_dir, "cbs_gpkg_layer_audit.csv"),
  row.names = FALSE
)

cat("\n=== CBS GEOPACKAGE LAYERS ===\n")
print(layer_audit, row.names = FALSE)

# ------------------------------------------------------------
# 05 | INSPECT NEIGHBORHOOD GEOMETRY
# ------------------------------------------------------------

candidate_layers <- layer_info$name[
  grepl("buurt", layer_info$name, ignore.case = TRUE)
]

if (length(candidate_layers) != 1L) {
  stop(
    "Neighborhood layer not uniquely identified. ",
    "Review the layer audit."
  )
}

buurten_all <- sf::st_read(
  gpkg_path,
  layer = candidate_layers,
  quiet = TRUE
)

cat("\n=== CBS NEIGHBORHOOD FIELD NAMES ===\n")
print(names(buurten_all))

if (sf::st_crs(buurten_all)$epsg != 28992) {
  stop("Unexpected CRS. Review source geometry.")
}

# Detect the official neighborhood code field.

code_candidates <- names(buurten_all)[
  tolower(names(buurten_all)) %in%
    c("bu_code", "statcode", "buurtcode")
]

if (length(code_candidates) != 1L) {
  stop(
    "Neighborhood code field not uniquely identified."
  )
}

code_field <- code_candidates[1]

codes <- as.character(buurten_all[[code_field]])

rotterdam_rows <- !is.na(codes) &
  grepl("^BU0599", codes)

rotterdam_buurten <- buurten_all[
  rotterdam_rows,
]

if (nrow(rotterdam_buurten) == 0L) {
  stop("No Rotterdam neighborhoods found.")
}

# Confirm that all selected codes belong to Rotterdam.

stopifnot(
  all(grepl(
    "^BU0599",
    as.character(rotterdam_buurten[[code_field]])
  ))
)

stopifnot(
  !any(sf::st_is_empty(rotterdam_buurten))
)

output_gpkg <- file.path(
  processed_dir,
  "rotterdam_buurten_2025.gpkg"
)

if (file.exists(output_gpkg)) {
  unlink(output_gpkg)
}

sf::st_write(
  rotterdam_buurten,
  output_gpkg,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

cat("Rotterdam neighborhood geometries:",
    nrow(rotterdam_buurten), "\n")
cat("CRS: EPSG:28992\n")
cat("Rotterdam GeoPackage: CREATED\n")

# ------------------------------------------------------------
# 06 | INSPECT DEMOGRAPHIC WORKBOOK
# ------------------------------------------------------------

demographic_file <- file.path(
  raw_dir,
  "Tijdreeks_wijken_en_buurten_demografie.xlsx"
)

sheet_names <- readxl::excel_sheets(
  demographic_file
)

sheet_audit <- data.frame(
  sheet_number = seq_along(sheet_names),
  sheet_name = sheet_names,
  stringsAsFactors = FALSE
)

write.csv(
  sheet_audit,
  file.path(logs_dir, "cbs_demographic_sheets.csv"),
  row.names = FALSE
)

cat("\n=== CBS DEMOGRAPHIC WORKBOOK SHEETS ===\n")
print(sheet_audit, row.names = FALSE)

# Inspect the first 10 rows of each sheet.
# This is metadata inspection, not demographic analysis.

for (i in seq_along(sheet_names)) {
  
  cat(
    "\n--- SHEET",
    i,
    ":",
    sheet_names[i],
    "---\n"
  )
  
  preview <- readxl::read_excel(
    demographic_file,
    sheet = i,
    n_max = 10,
    .name_repair = "unique"
  )
  
  cat("Columns:", ncol(preview), "\n")
  print(names(preview))
  print(utils::head(preview, 3))
}

# ------------------------------------------------------------
# 07 | UPDATE SOURCE REGISTER
# ------------------------------------------------------------

register_path <- file.path(
  project_root,
  "docs/data_source_register.csv"
)

register <- read.csv(
  register_path,
  stringsAsFactors = FALSE
)

register$verification_status[
  register$source_id == "CBS_BUURT_2025"
] <- "Downloaded; Rotterdam geometry and CRS checked"

register$verification_status[
  register$source_id == "CBS_DEMOGRAPHIC_SERIES"
] <- "Downloaded; workbook structure inspected"

write.csv(
  register,
  register_path,
  row.names = FALSE
)

# ------------------------------------------------------------
# 08 | FINAL VALIDATION
# ------------------------------------------------------------

cat("\n=== PHASE 1B VALIDATION ===\n")

cat(
  "CBS downloads:",
  sum(download_sources$success),
  "of",
  nrow(download_sources),
  "\n"
)

cat(
  "Neighborhood layer:",
  candidate_layers,
  "\n"
)

cat(
  "Rotterdam neighborhoods:",
  nrow(rotterdam_buurten),
  "\n"
)

cat(
  "Neighborhood CRS:",
  sf::st_crs(rotterdam_buurten)$epsg,
  "\n"
)

cat(
  "Demographic workbook sheets:",
  length(sheet_names),
  "\n"
)

cat(
  "Processed neighborhood GeoPackage:",
  if (file.exists(output_gpkg)) "PASS" else "FAIL",
  "\n"
)

cat("Demographic variable audit: PENDING\n")
cat("Flood scenario verification: PENDING\n")
cat("Substantive analysis: NOT STARTED\n")

cat("\n=== PHASE 1B COMPLETE ===\n")

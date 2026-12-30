
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 03 — CBS GEOGRAPHY AND DEMOGRAPHIC SOURCE AUDIT
# ============================================================
#
# Reuses the previously downloaded CBS 2025 v2 ZIP.
# Inspects actual layers and field names.
# Extracts Rotterdam neighborhoods if safely identifiable.
# Audits available demographic workbooks.
#
# No substantive analysis.
# No plots.
# ============================================================

cat("\n=== SCRIPT 03 START ===\n")

# ------------------------------------------------------------
# 01 | PROJECT VALIDATION
# ------------------------------------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"

project_root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

if (basename(project_root) != project_name) {
  stop(
    "Incorrect project. Current directory: ",
    project_root
  )
}

raw_dir <- file.path(project_root, "data", "raw", "cbs")
processed_dir <- file.path(project_root, "data", "processed")
logs_dir <- file.path(project_root, "logs")
docs_dir <- file.path(project_root, "docs")

for (directory in c(
  raw_dir, processed_dir, logs_dir, docs_dir
)) {
  if (!dir.exists(directory)) {
    stop("Required directory missing: ", directory)
  }
}

cat("Project: PASS\n")

# ------------------------------------------------------------
# 02 | PACKAGES
# ------------------------------------------------------------

required_packages <- c("sf", "readxl")

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  install.packages(missing_packages)
}

for (package in required_packages) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Package unavailable: ", package)
  }
}

cat("Packages: PASS\n")

# ------------------------------------------------------------
# 03 | VERIFY DOWNLOADED CBS ZIP
# ------------------------------------------------------------

zip_path <- file.path(
  raw_dir,
  "WijkBuurtkaart_2025_v2.zip"
)

if (!file.exists(zip_path)) {
  stop(
    "CBS ZIP not found at: ",
    zip_path,
    "\nDo not redownload automatically."
  )
}

zip_bytes <- file.size(zip_path)

expected_bytes <- 104832310

cat("ZIP bytes:", zip_bytes, "\n")

if (is.na(zip_bytes) || zip_bytes != expected_bytes) {
  stop(
    "ZIP size does not match official CBS listing. ",
    "Expected ", expected_bytes,
    "; found ", zip_bytes
  )
}

archive <- tryCatch(
  utils::unzip(zip_path, list = TRUE),
  error = function(e) {
    stop("ZIP inspection failed: ", conditionMessage(e))
  }
)

write.csv(
  archive,
  file.path(logs_dir, "03_cbs_zip_inventory.csv"),
  row.names = FALSE
)

cat("ZIP size: PASS\n")
cat("Archive entries:", nrow(archive), "\n")

# ------------------------------------------------------------
# 04 | IDENTIFY AND EXTRACT GEOPACKAGE
# ------------------------------------------------------------

gpkg_entries <- archive$Name[
  grepl("\\.gpkg$", archive$Name, ignore.case = TRUE)
]

cat("\n=== GEOPACKAGE ARCHIVE AUDIT ===\n")
print(gpkg_entries)

if (length(gpkg_entries) != 1L) {
  stop(
    "Expected one GeoPackage. Found ",
    length(gpkg_entries),
    ". Inspect the inventory."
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

gpkg_path <- file.path(
  extraction_dir,
  gpkg_entries
)

if (!file.exists(gpkg_path)) {
  utils::unzip(
    zip_path,
    files = gpkg_entries,
    exdir = extraction_dir,
    overwrite = FALSE
  )
}

if (!file.exists(gpkg_path)) {
  stop("GeoPackage extraction failed.")
}

cat("GeoPackage extraction: PASS\n")

# ------------------------------------------------------------
# 05 | INSPECT GEOPACKAGE LAYERS
# ------------------------------------------------------------

layer_info <- sf::st_layers(gpkg_path)

layer_audit <- data.frame(
  layer = layer_info$name,
  geometry_type = as.character(layer_info$geomtype),
  feature_count = as.numeric(layer_info$features),
  stringsAsFactors = FALSE
)

write.csv(
  layer_audit,
  file.path(logs_dir, "03_cbs_layer_inventory.csv"),
  row.names = FALSE
)

cat("\n=== CBS GEOPACKAGE LAYERS ===\n")
print(layer_audit, row.names = FALSE)

# ------------------------------------------------------------
# 06 | IDENTIFY NEIGHBORHOOD LAYER
# ------------------------------------------------------------

candidate_layers <- layer_info$name[
  grepl("buurt", layer_info$name, ignore.case = TRUE)
]

if (length(candidate_layers) != 1L) {
  cat(
    "Neighborhood layer identification: REVIEW REQUIRED\n"
  )
  cat("\n=== SCRIPT 03 STOPPED FOR REVIEW ===\n")
  stop(
    "Neighborhood layer is not uniquely identifiable. ",
    "Send the layer inventory."
  )
}

neighborhood_layer <- candidate_layers[1]

buurten_all <- sf::st_read(
  gpkg_path,
  layer = neighborhood_layer,
  quiet = TRUE
)

cat("\n=== NEIGHBORHOOD FIELDS ===\n")
print(names(buurten_all))

crs_epsg <- sf::st_crs(buurten_all)$epsg

cat("Source EPSG:", crs_epsg, "\n")

if (is.na(crs_epsg) || crs_epsg != 28992) {
  stop(
    "Source CRS requires review. ",
    "No automatic reprojection performed."
  )
}

# ------------------------------------------------------------
# 07 | IDENTIFY ROTTERDAM RECORDS
# ------------------------------------------------------------

field_names <- names(buurten_all)

code_candidates <- field_names[
  tolower(field_names) %in%
    c("bu_code", "statcode", "buurtcode")
]

if (length(code_candidates) != 1L) {
  stop(
    "Neighborhood code field not uniquely identified. ",
    "Review the printed field names."
  )
}

code_field <- code_candidates[1]

neighborhood_codes <- as.character(
  buurten_all[[code_field]]
)

rotterdam_filter <- !is.na(neighborhood_codes) &
  grepl("^BU0599", neighborhood_codes)

rotterdam_buurten <- buurten_all[
  rotterdam_filter,
]

cat("\n=== ROTTERDAM GEOGRAPHY AUDIT ===\n")
cat("Code field:", code_field, "\n")
cat("Rotterdam neighborhoods:",
    nrow(rotterdam_buurten), "\n")

if (nrow(rotterdam_buurten) == 0L) {
  stop("No Rotterdam neighborhoods identified.")
}

if (anyDuplicated(
  as.character(rotterdam_buurten[[code_field]])
) > 0L) {
  stop("Duplicate neighborhood codes detected.")
}

empty_count <- sum(
  sf::st_is_empty(rotterdam_buurten)
)

invalid_count <- sum(
  !sf::st_is_valid(rotterdam_buurten)
)

cat("Empty geometries:", empty_count, "\n")
cat("Invalid geometries:", invalid_count, "\n")

if (empty_count > 0L || invalid_count > 0L) {
  stop(
    "Geometry audit requires review. ",
    "No processed GeoPackage written."
  )
}

# ------------------------------------------------------------
# 08 | SAVE ROTTERDAM GEOGRAPHY
# ------------------------------------------------------------

output_path <- file.path(
  processed_dir,
  "rotterdam_buurten_2025.gpkg"
)

sf::st_write(
  rotterdam_buurten,
  output_path,
  layer = "rotterdam_buurten_2025",
  delete_dsn = TRUE,
  quiet = TRUE
)

cat("Rotterdam GeoPackage: CREATED\n")

# ------------------------------------------------------------
# 09 | DEMOGRAPHIC WORKBOOK INVENTORY
# ------------------------------------------------------------

workbook_files <- list.files(
  raw_dir,
  pattern = "\\.xlsx$",
  full.names = TRUE,
  ignore.case = TRUE
)

workbook_files <- workbook_files[
  !grepl(
    "^~\\$",
    basename(workbook_files)
  )
]

cat("\n=== DEMOGRAPHIC WORKBOOK AUDIT ===\n")

cat(
  "Excel workbooks found:",
  length(workbook_files),
  "\n"
)

if (length(workbook_files) > 0L) {
  
  workbook_audit <- data.frame(
    filename = basename(workbook_files),
    bytes = as.numeric(file.size(workbook_files)),
    stringsAsFactors = FALSE
  )
  
  print(workbook_audit, row.names = FALSE)
  
  write.csv(
    workbook_audit,
    file.path(
      logs_dir,
      "03_cbs_workbook_inventory.csv"
    ),
    row.names = FALSE
  )
  
  for (workbook in workbook_files) {
    
    cat(
      "\nWORKBOOK:",
      basename(workbook),
      "\n"
    )
    
    sheets <- tryCatch(
      readxl::excel_sheets(workbook),
      error = function(e) {
        cat(
          "Workbook inspection error:",
          conditionMessage(e),
          "\n"
        )
        character(0)
      }
    )
    
    cat("Sheets:", length(sheets), "\n")
    print(sheets)
    
    if (length(sheets) > 0L) {
      
      for (sheet in sheets) {
        
        cat("\nSHEET:", sheet, "\n")
        
        preview <- tryCatch(
          readxl::read_excel(
            workbook,
            sheet = sheet,
            n_max = 5,
            .name_repair = "unique"
          ),
          error = function(e) {
            cat(
              "Sheet inspection error:",
              conditionMessage(e),
              "\n"
            )
            NULL
          }
        )
        
        if (!is.null(preview)) {
          cat("Columns:", ncol(preview), "\n")
          print(names(preview))
          print(utils::head(preview, 3))
        }
      }
    }
  }
  
} else {
  
  cat(
    "No demographic workbook downloaded yet.\n"
  )
  
  cat(
    "Official CBS time-series page:\n"
  )
  
  cat(
    paste0(
      "https://www.cbs.nl/nl-nl/dossier/",
      "nederland-regionaal/",
      "wijk-en-buurtstatistieken/",
      "tijdreeks-wijk-en-buurtcijfers\n"
    )
  )
}

# ------------------------------------------------------------
# 10 | UPDATE DATA-SOURCE REGISTER
# ------------------------------------------------------------

register_path <- file.path(
  docs_dir,
  "data_source_register.csv"
)

if (file.exists(register_path)) {
  
  register <- read.csv(
    register_path,
    stringsAsFactors = FALSE
  )
  
  if (all(c(
    "source_id",
    "verification_status"
  ) %in% names(register))) {
    
    register$verification_status[
      register$source_id == "CBS_BUURT_2025"
    ] <- paste0(
      "2025 v2 downloaded; Rotterdam geometry ",
      "and EPSG:28992 validated"
    )
    
    register$verification_status[
      register$source_id == "CBS_DEMOGRAPHIC_SERIES"
    ] <- if (length(workbook_files) > 0L) {
      "Local workbook present; variables pending audit"
    } else {
      "Official source verified; workbook acquisition pending"
    }
    
    write.csv(
      register,
      register_path,
      row.names = FALSE
    )
  }
}

# ------------------------------------------------------------
# 11 | FINAL VALIDATION
# ------------------------------------------------------------

cat("\n=== SCRIPT 03 VALIDATION ===\n")

cat("Project: PASS\n")
cat("CBS ZIP: PASS\n")
cat("GeoPackage: PASS\n")

cat(
  "Neighborhood layer:",
  neighborhood_layer,
  "\n"
)

cat(
  "Rotterdam neighborhoods:",
  nrow(rotterdam_buurten),
  "\n"
)

cat(
  "CRS: EPSG:",
  crs_epsg,
  "\n",
  sep = ""
)

cat(
  "Processed geography:",
  if (file.exists(output_path)) "PASS" else "FAIL",
  "\n"
)

cat(
  "Demographic workbook:",
  if (length(workbook_files) > 0L) {
    "PRESENT — CONTENT AUDIT PENDING"
  } else {
    "NOT YET ACQUIRED"
  },
  "\n"
)

cat("BAG residential records: PENDING\n")
cat("Flood raster: PENDING\n")
cat("Substantive analysis: NOT STARTED\n")

cat("\n=== SCRIPT 03 COMPLETE ===\n")

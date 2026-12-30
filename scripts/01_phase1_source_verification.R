
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# PHASE 1A — FRESH PROJECT INITIALIZATION
# ============================================================
#
# PURPOSE:
# 1. Verify the correct RStudio project.
# 2. Create the complete project folder structure.
# 3. Create the official data-source register.
# 4. Download and check BAG API schemas.
# 5. Establish methodology and limitations registers.
# 6. Create a project README.
#
# No substantive analysis or plots in this phase.
#
# ============================================================

cat("\n=== PHASE 1A START ===\n")

# ------------------------------------------------------------
# 01 | VERIFY PROJECT
# ------------------------------------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"

project_root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

if (basename(project_root) != project_name) {
  stop(
    "Incorrect project directory. Expected: ",
    project_name,
    "\nCurrent: ",
    project_root
  )
}

project_file <- file.path(
  project_root,
  paste0(project_name, ".Rproj")
)

if (!file.exists(project_file)) {
  stop("The expected RStudio project file was not found.")
}

cat("Project name: PASS\n")
cat("Project directory: ", project_root, "\n")

# ------------------------------------------------------------
# 02 | CREATE FOLDERS
# ------------------------------------------------------------

directories <- c(
  "scripts",
  "data/raw/bag",
  "data/raw/cbs",
  "data/raw/flood",
  "data/processed",
  "outputs/maps",
  "outputs/figures",
  "outputs/tables",
  "docs",
  "logs"
)

for (folder in directories) {
  dir.create(
    file.path(project_root, folder),
    recursive = TRUE,
    showWarnings = FALSE
  )
}

folder_count <- sum(
  dir.exists(file.path(project_root, directories))
)

cat("Project folders:", folder_count, "of",
    length(directories), "\n")

# ------------------------------------------------------------
# 03 | OFFICIAL DATA SOURCE REGISTER
# ------------------------------------------------------------

sources <- data.frame(
  source_id = c(
    "BAG_PAND",
    "BAG_VERBLIJFSOBJECT",
    "CBS_BUURT_2025",
    "CBS_DEMOGRAPHIC_SERIES",
    "CBS_HOUSING_SERIES",
    "LIWO_FLOOD"
  ),
  provider = c(
    "Kadaster / PDOK",
    "Kadaster / PDOK",
    "CBS / Kadaster",
    "CBS",
    "CBS",
    "LIWO / Dutch water authorities"
  ),
  url = c(
    paste0(
      "https://api.pdok.nl/kadaster/bag/",
      "ogc/v2/collections/pand"
    ),
    paste0(
      "https://api.pdok.nl/kadaster/bag/",
      "ogc/v2/collections/verblijfsobject"
    ),
    paste0(
      "https://www.cbs.nl/nl-nl/dossier/",
      "nederland-regionaal/geografische-data/",
      "wijk-en-buurtkaart-2025"
    ),
    paste0(
      "https://www.cbs.nl/nl-nl/dossier/",
      "nederland-regionaal/",
      "wijk-en-buurtstatistieken/",
      "tijdreeks-wijk-en-buurtcijfers"
    ),
    paste0(
      "https://www.cbs.nl/nl-nl/dossier/",
      "nederland-regionaal/",
      "wijk-en-buurtstatistieken/",
      "tijdreeks-wijk-en-buurtcijfers"
    ),
    "https://basisinformatie-overstromingen.nl/liwo/"
  ),
  reference_period = c(
    "Current snapshot",
    "Current snapshot",
    "2025",
    "2015-2025",
    "2015-2025",
    "Scenario pending"
  ),
  verification_status = c(
    "Schema check pending",
    "Schema check pending",
    "Download pending",
    "Download pending",
    "Download pending",
    "Scenario selection pending"
  ),
  stringsAsFactors = FALSE
)

write.csv(
  sources,
  file.path(
    project_root,
    "docs/data_source_register.csv"
  ),
  row.names = FALSE
)

cat("Source register: CREATED\n")

# ------------------------------------------------------------
# 04 | DOWNLOAD BAG SCHEMAS
# ------------------------------------------------------------

bag_urls <- c(
  pand = paste0(
    "https://api.pdok.nl/kadaster/bag/",
    "ogc/v2/collections/pand/schema?f=json"
  ),
  verblijfsobject = paste0(
    "https://api.pdok.nl/kadaster/bag/",
    "ogc/v2/collections/",
    "verblijfsobject/schema?f=json"
  )
)

bag_results <- data.frame(
  dataset = names(bag_urls),
  downloaded = FALSE,
  bytes = NA_real_,
  stringsAsFactors = FALSE
)

for (i in seq_along(bag_urls)) {
  
  dataset <- names(bag_urls)[i]
  
  destination <- file.path(
    project_root,
    "data/raw/bag",
    paste0(dataset, "_schema.json")
  )
  
  temp_file <- tempfile(fileext = ".json")
  
  download_ok <- tryCatch({
    
    result <- suppressWarnings(
      utils::download.file(
        url = unname(bag_urls[i]),
        destfile = temp_file,
        method = "libcurl",
        mode = "wb",
        quiet = TRUE
      )
    )
    
    identical(as.integer(result), 0L)
    
  }, error = function(e) {
    FALSE
  })
  
  valid <- FALSE
  
  if (download_ok && file.exists(temp_file)) {
    
    if (file.size(temp_file) > 100) {
      
      contents <- paste(
        readLines(
          temp_file,
          warn = FALSE,
          encoding = "UTF-8"
        ),
        collapse = "\n"
      )
      
      valid <- grepl('"properties"', contents,
                     fixed = TRUE)
    }
  }
  
  if (valid) {
    
    copied <- file.copy(
      temp_file,
      destination,
      overwrite = TRUE
    )
    
    bag_results$downloaded[i] <- copied
    
    if (copied) {
      bag_results$bytes[i] <- file.size(destination)
    }
  }
  
  if (file.exists(temp_file)) {
    unlink(temp_file)
  }
  
  cat(
    "BAG", dataset, ":",
    if (bag_results$downloaded[i]) "PASS" else "CHECK",
    "\n"
  )
}

write.csv(
  bag_results,
  file.path(
    project_root,
    "logs/bag_schema_status.csv"
  ),
  row.names = FALSE
)

# Update source register with verified downloads.

for (i in seq_len(nrow(bag_results))) {
  
  source_id <- if (
    bag_results$dataset[i] == "pand"
  ) {
    "BAG_PAND"
  } else {
    "BAG_VERBLIJFSOBJECT"
  }
  
  sources$verification_status[
    sources$source_id == source_id
  ] <- if (bag_results$downloaded[i]) {
    "Schema downloaded; content audit pending"
  } else {
    "Schema download unsuccessful"
  }
}

write.csv(
  sources,
  file.path(
    project_root,
    "docs/data_source_register.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 05 | METHODOLOGY DOCUMENT
# ------------------------------------------------------------

methodology <- c(
  "# Building Into Risk",
  "",
  "## Subtitle",
  paste(
    "Residential Development, Demographic Change",
    "and Flood Exposure in Rotterdam"
  ),
  "",
  "## Research question",
  paste(
    "To what extent are recently constructed residential",
    "buildings in Rotterdam exposed to modeled flooding",
    "compared with older residential buildings, and how",
    "does this exposure intersect with neighborhood-level",
    "demographic change and population aging?"
  ),
  "",
  "## Geographic scope",
  "Rotterdam municipality, CBS GM0599.",
  "",
  "## Coordinate reference system",
  "EPSG:28992 (Amersfoort / RD New).",
  "",
  "## Primary analytical unit",
  "BAG residential building (pand).",
  "",
  "## Provisional construction cohorts",
  "- Before 2000",
  "- 2000-2014",
  "- 2015 onward",
  "",
  "## Demographic reference period",
  "2015-2025, subject to source validation.",
  "",
  "## Flood scenario",
  "Pending official scenario selection and validation.",
  "",
  "## Exposure definition",
  "Pending raster and building intersection audit.",
  "",
  "## Methodological principles",
  "- Distinguish hazard, exposure and vulnerability.",
  "- Distinguish buildings from individual dwellings.",
  "- Distinguish construction from occupancy year.",
  "- Do not interpret current hazard as historical hazard.",
  "- Distinguish missing raster coverage from zero depth.",
  "- Avoid individual-level demographic inference.",
  "- Report findings regardless of direction.",
  "",
  "## Analysis status",
  "Phase 1A: Project initialization.",
  "Substantive analysis not started."
)

writeLines(
  methodology,
  file.path(project_root, "docs/methodology.md")
)

# ------------------------------------------------------------
# 06 | LIMITATIONS REGISTER
# ------------------------------------------------------------

limitations <- data.frame(
  issue = c(
    "Flood hazard versus actual risk",
    "Current flood models",
    "Construction versus occupancy year",
    "Current versus historical building stock",
    "Buildings versus dwellings",
    "Mixed-use residential buildings",
    "Raster resolution",
    "Missing data versus zero exposure",
    "Historical neighborhood boundaries",
    "Neighborhood ecological inference",
    "Flood scenario sensitivity"
  ),
  treatment = c(
    "Report modeled exposure, not actual damages.",
    "Do not reconstruct historical flood conditions.",
    "Do not equate construction with occupancy.",
    "Current inventory does not capture demolished stock.",
    "Keep building and dwelling denominators distinct.",
    "Validate BAG residential-use classifications.",
    "Audit resolution before building-level interpretation.",
    "Separate NoData, outside coverage and zero depth.",
    "Validate harmonized CBS geographic definitions.",
    "Do not infer individual-level outcomes.",
    "Document dependence on chosen flood scenario."
  ),
  status = rep("Open", 11),
  stringsAsFactors = FALSE
)

write.csv(
  limitations,
  file.path(
    project_root,
    "docs/limitations_register.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 07 | README
# ------------------------------------------------------------

readme <- c(
  "# Building Into Risk",
  "",
  "## Residential Development, Demographic Change",
  "## and Flood Exposure in Rotterdam",
  "",
  "Independent GIS + R portfolio research project.",
  "",
  "### Study area",
  "Rotterdam, Netherlands.",
  "",
  "### Research themes",
  "- Residential development",
  "- Flood exposure",
  "- Population aging",
  "- Demographic change",
  "- Climate adaptation",
  "",
  "### Software",
  "- R and RStudio",
  "- QGIS 3.44",
  "",
  "### Data sources",
  "- BAG / PDOK",
  "- CBS StatLine and neighborhood geography",
  "- LIWO or validated official flood-hazard source",
  "",
  "### Current status",
  "Phase 1A: Project initialization and source checks.",
  "",
  "### Reproducibility",
  "Source data are retained in data/raw/.",
  "Processed data are stored in data/processed/.",
  "Scripts are stored in scripts/.",
  "Maps and figures are stored in outputs/.",
  "Methodology and limitations are stored in docs/.",
  "",
  "Substantive analysis begins only after data validation."
)

writeLines(
  readme,
  file.path(project_root, "README.md")
)

# ------------------------------------------------------------
# 08 | FINAL VALIDATION
# ------------------------------------------------------------

cat("\n=== PHASE 1A VALIDATION ===\n")

cat(
  "Project name: ",
  basename(project_root),
  "\n",
  sep = ""
)

cat(
  "Directories created: ",
  folder_count,
  " of ",
  length(directories),
  "\n",
  sep = ""
)

cat(
  "BAG schemas downloaded: ",
  sum(bag_results$downloaded),
  " of ",
  nrow(bag_results),
  "\n",
  sep = ""
)

cat(
  "Source register entries: ",
  nrow(sources),
  "\n",
  sep = ""
)

cat(
  "Limitations recorded: ",
  nrow(limitations),
  "\n",
  sep = ""
)

cat(
  "Methodology document: ",
  if (file.exists(
    file.path(project_root, "docs/methodology.md")
  )) "PASS" else "FAIL",
  "\n",
  sep = ""
)

cat(
  "README: ",
  if (file.exists(
    file.path(project_root, "README.md")
  )) "PASS" else "FAIL",
  "\n",
  sep = ""
)

cat("Flood scenario verified: NO\n")
cat("Substantive analysis performed: NO\n")

cat("\n=== PHASE 1A COMPLETE ===\n")

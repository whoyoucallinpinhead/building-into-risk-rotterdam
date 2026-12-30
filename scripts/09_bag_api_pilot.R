
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 09 — OFFICIAL BAG API PILOT
# ============================================================
#
# Source: PDOK / Kadaster BAG OGC API Features v2
#
# Inputs:
# data/processed/rotterdam_buurten_2025.gpkg
#
# Outputs:
# data/raw/bag/bag_pand_pilot.geojson
# data/raw/bag/bag_verblijfsobject_pilot.geojson
# logs/09_bag_api_field_audit.csv
# logs/09_bag_api_pilot_summary.csv
#
# This is a schema and connectivity validation.
# It is NOT the full Rotterdam acquisition.
# ============================================================

cat("\n=== SCRIPT 09 START ===\n")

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

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("Package 'jsonlite' is required.")
}

geo_file <- file.path(
  root,
  "data",
  "processed",
  "rotterdam_buurten_2025.gpkg"
)

bag_dir <- file.path(root, "data", "raw", "bag")
logs_dir <- file.path(root, "logs")

stopifnot(
  file.exists(geo_file),
  dir.exists(bag_dir),
  dir.exists(logs_dir)
)

# 02 | SELECT ROTTERDAM SAMPLE LOCATION ----------------------

buurten <- sf::st_read(
  geo_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

stopifnot(
  nrow(buurten) == 92L,
  sf::st_crs(buurten)$epsg == 28992
)

# Select the largest-population neighborhood with
# a usable CBS population count.
# This ensures the sample comes from a residential
# part of Rotterdam rather than a port or water area.

pop <- suppressWarnings(
  as.numeric(
    as.character(buurten$aantal_inwoners)
  )
)

pop[is.na(pop) | pop < 0] <- NA_real_

if (all(is.na(pop))) {
  stop("No valid reference population values.")
}

sample_index <- which.max(
  replace(pop, is.na(pop), -Inf)
)

sample_neighborhood <- as.character(
  buurten$buurtnaam[sample_index]
)

sample_code <- as.character(
  buurten$buurtcode[sample_index]
)

sample_polygon <- buurten[
  sample_index,
  ,
  drop = FALSE
]

# Obtain a point guaranteed to lie within the
# chosen neighborhood polygon.

sample_point <- suppressWarnings(
  sf::st_point_on_surface(
    sf::st_geometry(sample_polygon)
  )
)

sample_point_wgs84 <- sf::st_transform(
  sample_point,
  4326
)

coords <- sf::st_coordinates(
  sample_point_wgs84
)

lon <- as.numeric(coords[1, 1])
lat <- as.numeric(coords[1, 2])

# Pilot bounding box, approximately 600–900 m
# across at Rotterdam's latitude.
# This is intentionally small to avoid downloading
# a large volume before validating the schema.

bbox_values <- c(
  lon - 0.005,
  lat - 0.003,
  lon + 0.005,
  lat + 0.003
)

bbox_text <- paste(
  sprintf("%.7f", bbox_values),
  collapse = ","
)

cat("\n=== PILOT LOCATION ===\n")
cat("Neighborhood:", sample_neighborhood, "\n")
cat("Code:", sample_code, "\n")
cat("Longitude:", round(lon, 6), "\n")
cat("Latitude:", round(lat, 6), "\n")
cat("BBOX:", bbox_text, "\n")

# 03 | PDOK API CONFIGURATION --------------------------------

api_base <- paste0(
  "https://api.pdok.nl/",
  "kadaster/bag/ogc/v2"
)

collections <- c(
  pand = "pand",
  verblijfsobject = "verblijfsobject"
)

# Explicitly request JSON and limit the pilot
# to 100 returned features per collection.

make_url <- function(collection) {
  
  paste0(
    api_base,
    "/collections/",
    collection,
    "/items?",
    "bbox=", bbox_text,
    "&limit=100",
    "&f=json"
  )
}

# 04 | REQUEST AND VALIDATE ----------------------------------

options(timeout = max(120, getOption("timeout")))

request_collection <- function(collection) {
  
  url <- make_url(collection)
  
  output <- file.path(
    bag_dir,
    paste0("bag_", collection, "_pilot.geojson")
  )
  
  temporary <- tempfile(fileext = ".json")
  
  on.exit(
    if (file.exists(temporary)) unlink(temporary),
    add = TRUE
  )
  
  cat("\nRequesting:", collection, "\n")
  
  download_result <- tryCatch(
    {
      suppressWarnings(
        utils::download.file(
          url,
          destfile = temporary,
          mode = "wb",
          quiet = TRUE,
          method = "libcurl"
        )
      )
    },
    error = function(e) {
      stop(
        "PDOK request failed for ",
        collection,
        ": ",
        conditionMessage(e)
      )
    }
  )
  
  if (!identical(as.integer(download_result), 0L)) {
    stop("Download failed for: ", collection)
  }
  
  if (!file.exists(temporary) ||
      file.info(temporary)$size == 0) {
    stop("Empty response for: ", collection)
  }
  
  parsed <- tryCatch(
    jsonlite::fromJSON(
      temporary,
      simplifyVector = FALSE
    ),
    error = function(e) {
      stop(
        "Invalid JSON for ",
        collection,
        ": ",
        conditionMessage(e)
      )
    }
  )
  
  if (!identical(parsed$type, "FeatureCollection")) {
    stop(
      "Unexpected API response for ",
      collection,
      ". Response type: ",
      if (is.null(parsed$type)) {
        "MISSING"
      } else {
        as.character(parsed$type)
      }
    )
  }
  
  features <- parsed$features
  
  if (is.null(features) || length(features) == 0L) {
    stop(
      "No features returned for ",
      collection,
      ". Pilot location or query requires review."
    )
  }
  
  # Preserve the exact validated server response.
  # Do not overwrite a previous successful file
  # unless the new response passes validation.
  
  copied <- file.copy(
    temporary,
    output,
    overwrite = TRUE
  )
  
  if (!copied) {
    stop("Could not save pilot response: ", output)
  }
  
  # Audit all property names found across the
  # returned sample, not just the first feature.
  
  field_names <- sort(unique(unlist(
    lapply(features, function(feature) {
      names(feature$properties)
    }),
    use.names = FALSE
  )))
  
  if (length(field_names) == 0L) {
    stop("No feature properties found: ", collection)
  }
  
  field_audit <- data.frame(
    collection = collection,
    field_name = field_names,
    stringsAsFactors = FALSE
  )
  
  summary <- data.frame(
    collection = collection,
    returned_features = length(features),
    field_count = length(field_names),
    response_bytes = file.info(output)$size,
    response_type = as.character(parsed$type),
    number_matched = if (
      is.null(parsed$numberMatched)
    ) {
      NA_character_
    } else {
      as.character(parsed$numberMatched)
    },
    next_page_advertised = any(
      vapply(
        parsed$links,
        function(link) {
          identical(link$rel, "next")
        },
        logical(1)
      )
    ),
    stringsAsFactors = FALSE
  )
  
  list(
    fields = field_audit,
    summary = summary,
    features = features
  )
}

results <- lapply(
  collections,
  request_collection
)

# 05 | SAVE AUDIT TABLES -------------------------------------

field_audit <- do.call(
  rbind,
  lapply(results, function(x) x$fields)
)

summary_audit <- do.call(
  rbind,
  lapply(results, function(x) x$summary)
)

rownames(field_audit) <- NULL
rownames(summary_audit) <- NULL

write.csv(
  field_audit,
  file.path(
    logs_dir,
    "09_bag_api_field_audit.csv"
  ),
  row.names = FALSE
)

write.csv(
  summary_audit,
  file.path(
    logs_dir,
    "09_bag_api_pilot_summary.csv"
  ),
  row.names = FALSE
)

# 06 | REPORT FIELDS -----------------------------------------

cat("\n=== BAG PILOT SUMMARY ===\n")
print(summary_audit, row.names = FALSE)

cat("\n=== PAND FIELDS ===\n")
print(
  field_audit$field_name[
    field_audit$collection == "pand"
  ],
  quote = FALSE
)

cat("\n=== VERBLIJFSOBJECT FIELDS ===\n")
print(
  field_audit$field_name[
    field_audit$collection == "verblijfsobject"
  ],
  quote = FALSE
)

# 07 | RESIDENTIAL-USE FIELD INSPECTION ----------------------

vbo_features <- results$verblijfsobject$features

extract_property <- function(feature, name) {
  
  value <- feature$properties[[name]]
  
  if (is.null(value)) {
    return(NA_character_)
  }
  
  paste(
    unlist(value, use.names = FALSE),
    collapse = "; "
  )
}

vbo_fields <- field_audit$field_name[
  field_audit$collection == "verblijfsobject"
]

use_candidates <- grep(
  "gebruiksdoel|woonfunctie|pandidentificatie",
  vbo_fields,
  ignore.case = TRUE,
  value = TRUE
)

cat("\n=== RESIDENTIAL LINKAGE FIELD AUDIT ===\n")

cat(
  "Potential use/link fields:",
  if (length(use_candidates) > 0L) {
    paste(use_candidates, collapse = ", ")
  } else {
    "NONE IDENTIFIED"
  },
  "\n"
)

if (length(use_candidates) > 0L) {
  
  for (field in use_candidates) {
    
    observed <- unique(vapply(
      vbo_features,
      extract_property,
      character(1),
      name = field
    ))
    
    cat("\nField:", field, "\n")
    print(
      utils::head(observed, 12),
      quote = FALSE
    )
  }
}

# 08 | FINAL VALIDATION --------------------------------------

pand_fields <- field_audit$field_name[
  field_audit$collection == "pand"
]

has_construction_year <- any(
  grepl(
    "bouwjaar",
    pand_fields,
    ignore.case = TRUE
  )
)

has_use_field <- any(
  grepl(
    "gebruiksdoel|woonfunctie",
    vbo_fields,
    ignore.case = TRUE
  )
)

has_building_link <- any(
  grepl(
    "pandidentificatie|pand.*identificatie",
    vbo_fields,
    ignore.case = TRUE
  )
)

cat("\n=== SCRIPT 09 VALIDATION ===\n")
cat("PDOK pand collection: CONNECTED\n")
cat("PDOK verblijfsobject collection: CONNECTED\n")
cat("Construction-year field detected:",
    has_construction_year, "\n")
cat("Residential-use field detected:",
    has_use_field, "\n")
cat("Building-link field detected:",
    has_building_link, "\n")
cat("Raw pilot files: SAVED\n")
cat("Field audits: SAVED\n")
cat("Full Rotterdam acquisition: NOT STARTED\n")
cat("Residential classification: PENDING SCHEMA REVIEW\n")

cat("\n=== SCRIPT 09 COMPLETE ===\n")

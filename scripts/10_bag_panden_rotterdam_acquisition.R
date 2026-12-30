
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 10 — FULL BAG PAND ACQUISITION
# ============================================================
#
# Official source: PDOK BAG OGC API Features v2
# Collection: pand
#
# Input:
# data/processed/rotterdam_buurten_2025.gpkg
#
# Outputs:
# data/raw/bag/pand_tiles/*.rds
# data/processed/rotterdam_bag_panden.gpkg
# logs/10_bag_tile_manifest.csv
# logs/10_bag_pand_validation.csv
#
# Features:
# - Spatial tiling
# - Complete API pagination
# - Retry failed requests
# - Resume completed tiles
# - Deduplicate BAG building identifiers
# - Filter to Rotterdam neighborhood geography
# - Preserve construction years and statuses
#
# No residential classification yet.
# No plots.
# ============================================================

cat("\n=== SCRIPT 10 START ===\n")

# ------------------------------------------------------------
# 01 | PROJECT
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

required_packages <- c("sf", "jsonlite")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Missing package: ", pkg)
  }
}

geo_file <- file.path(
  root, "data", "processed",
  "rotterdam_buurten_2025.gpkg"
)

raw_dir <- file.path(
  root, "data", "raw", "bag"
)

tile_dir <- file.path(raw_dir, "pand_tiles")

processed_dir <- file.path(
  root, "data", "processed"
)

logs_dir <- file.path(root, "logs")

stopifnot(
  file.exists(geo_file),
  dir.exists(raw_dir),
  dir.exists(processed_dir),
  dir.exists(logs_dir)
)

dir.create(
  tile_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 02 | ROTTERDAM GEOGRAPHY
# ------------------------------------------------------------

buurten <- sf::st_read(
  geo_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

stopifnot(
  nrow(buurten) == 92L,
  sf::st_crs(buurten)$epsg == 28992,
  all(sf::st_is_valid(buurten))
)

# Dissolve all neighborhood polygons.
# This is the spatial boundary used for extraction.
# We are not substituting a city bounding box for
# the final Rotterdam geography.

rotterdam <- sf::st_union(
  sf::st_geometry(buurten)
)

# ------------------------------------------------------------
# 03 | BUILD SPATIAL QUERY TILES
# ------------------------------------------------------------

# Each grid cell is 3 km x 3 km in Dutch RD coordinates.
# Only cells intersecting Rotterdam are retained.

tile_size_m <- 3000

grid <- sf::st_make_grid(
  rotterdam,
  cellsize = tile_size_m,
  square = TRUE
)

intersects_rotterdam <- lengths(
  sf::st_intersects(grid, rotterdam)
) > 0

grid <- grid[intersects_rotterdam]

tiles <- sf::st_sf(
  tile_id = sprintf(
    "tile_%04d",
    seq_along(grid)
  ),
  geometry = grid
)

sf::st_crs(tiles) <- 28992

cat("\n=== ACQUISITION PLAN ===\n")
cat("Grid cell size:", tile_size_m, "meters\n")
cat("Tiles intersecting Rotterdam:", nrow(tiles), "\n")
cat("API collection: pand\n")
cat("Resumable tile cache: ENABLED\n")

# ------------------------------------------------------------
# 04 | API HELPERS
# ------------------------------------------------------------

api_base <- paste0(
  "https://api.pdok.nl/",
  "kadaster/bag/ogc/v2"
)

collection_url <- paste0(
  api_base,
  "/collections/pand/items"
)

options(timeout = max(180, getOption("timeout")))

# Resolve absolute and relative pagination links.
# All links must remain on the official PDOK host.

resolve_next_url <- function(href, current_url) {
  
  if (grepl("^https?://", href)) {
    resolved <- href
  } else if (startsWith(href, "//")) {
    resolved <- paste0("https:", href)
  } else if (startsWith(href, "/")) {
    resolved <- paste0(
      "https://api.pdok.nl",
      href
    )
  } else if (startsWith(href, "?")) {
    resolved <- paste0(
      sub("\\?.*$", "", current_url),
      href
    )
  } else {
    base_path <- sub(
      "/[^/?]+(\\?.*)?$",
      "/",
      current_url
    )
    resolved <- paste0(base_path, href)
  }
  
  if (!startsWith(
    resolved,
    "https://api.pdok.nl/"
  )) {
    stop("Unexpected pagination destination: ", resolved)
  }
  
  resolved
}

fetch_json <- function(url) {
  
  last_error <- NULL
  
  for (attempt in 1:3) {
    
    temp <- tempfile(fileext = ".json")
    
    response <- tryCatch(
      {
        status <- suppressWarnings(
          utils::download.file(
            url,
            temp,
            quiet = TRUE,
            mode = "wb",
            method = "libcurl"
          )
        )
        
        if (!identical(as.integer(status), 0L)) {
          stop("Nonzero download status.")
        }
        
        if (!file.exists(temp) ||
            file.info(temp)$size == 0) {
          stop("Empty response.")
        }
        
        jsonlite::fromJSON(
          temp,
          simplifyVector = FALSE
        )
      },
      error = function(e) {
        last_error <<- conditionMessage(e)
        NULL
      }
    )
    
    if (file.exists(temp)) {
      unlink(temp)
    }
    
    if (!is.null(response)) {
      if (!identical(
        response$type,
        "FeatureCollection"
      )) {
        stop("Unexpected API response type.")
      }
      
      return(response)
    }
    
    if (attempt < 3) {
      Sys.sleep(attempt * 2)
    }
  }
  
  stop(
    "API request failed after three attempts: ",
    last_error,
    "\nURL: ",
    url
  )
}

get_next_link <- function(response) {
  
  links <- response$links
  
  if (is.null(links) || length(links) == 0L) {
    return(NULL)
  }
  
  next_links <- Filter(
    function(x) {
      identical(x$rel, "next")
    },
    links
  )
  
  if (length(next_links) == 0L) {
    return(NULL)
  }
  
  href <- next_links[[1]]$href
  
  if (is.null(href) ||
      !nzchar(as.character(href))) {
    stop("Invalid pagination link.")
  }
  
  as.character(href)
}

# ------------------------------------------------------------
# 05 | TILE DOWNLOAD
# ------------------------------------------------------------

download_tile <- function(tile_index) {
  
  tile_id <- tiles$tile_id[tile_index]
  
  cache_file <- file.path(
    tile_dir,
    paste0(tile_id, ".rds")
  )
  
  # A complete tile cache contains a validation flag.
  # Incomplete or corrupt files are not accepted.
  
  if (file.exists(cache_file)) {
    
    cached <- tryCatch(
      readRDS(cache_file),
      error = function(e) NULL
    )
    
    if (
      is.list(cached) &&
      isTRUE(cached$complete) &&
      identical(cached$tile_id, tile_id) &&
      !is.null(cached$features)
    ) {
      cat(
        tile_id,
        ": cached (",
        length(cached$features),
        " records)\n",
        sep = ""
      )
      
      return(data.frame(
        tile_id = tile_id,
        feature_count = length(cached$features),
        pages = cached$pages,
        source = "cache",
        complete = TRUE,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  tile_wgs84 <- sf::st_transform(
    tiles[tile_index, ],
    4326
  )
  
  bb <- sf::st_bbox(tile_wgs84)
  
  bbox_text <- paste(
    sprintf("%.8f", as.numeric(bb)),
    collapse = ","
  )
  
  url <- paste0(
    collection_url,
    "?bbox=",
    bbox_text,
    "&limit=1000&f=json"
  )
  
  features <- list()
  page_count <- 0L
  seen_urls <- character()
  
  repeat {
    
    if (url %in% seen_urls) {
      stop(
        "Repeated pagination URL for ",
        tile_id
      )
    }
    
    seen_urls <- c(seen_urls, url)
    
    response <- fetch_json(url)
    
    page_count <- page_count + 1L
    
    page_features <- response$features
    
    if (is.null(page_features)) {
      stop("Missing features array: ", tile_id)
    }
    
    if (length(page_features) > 0L) {
      features <- c(
        features,
        page_features
      )
    }
    
    next_href <- get_next_link(response)
    
    if (is.null(next_href)) {
      break
    }
    
    url <- resolve_next_url(
      next_href,
      url
    )
    
    if (page_count > 10000L) {
      stop(
        "Unexpected pagination length: ",
        tile_id
      )
    }
  }
  
  # Atomic cache write: only completed tiles are saved.
  
  tile_data <- list(
    tile_id = tile_id,
    complete = TRUE,
    pages = page_count,
    features = features
  )
  
  temp_cache <- tempfile(
    pattern = "bag_tile_",
    tmpdir = tile_dir,
    fileext = ".rds"
  )
  
  saveRDS(
    tile_data,
    temp_cache,
    compress = TRUE
  )
  
  if (!file.rename(temp_cache, cache_file)) {
    unlink(temp_cache)
    stop("Could not save tile: ", tile_id)
  }
  
  cat(
    tile_id,
    ": ",
    length(features),
    " records, ",
    page_count,
    " pages\n",
    sep = ""
  )
  
  data.frame(
    tile_id = tile_id,
    feature_count = length(features),
    pages = page_count,
    source = "download",
    complete = TRUE,
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------
# 06 | EXECUTE ACQUISITION
# ------------------------------------------------------------

manifest_rows <- vector(
  "list",
  nrow(tiles)
)

for (i in seq_len(nrow(tiles))) {
  
  manifest_rows[[i]] <- download_tile(i)
  
  # Save the manifest after every completed tile.
  # The acquisition can resume if interrupted.
  
  manifest <- do.call(
    rbind,
    manifest_rows[!vapply(
      manifest_rows,
      is.null,
      logical(1)
    )]
  )
  
  write.csv(
    manifest,
    file.path(
      logs_dir,
      "10_bag_tile_manifest.csv"
    ),
    row.names = FALSE
  )
}

manifest <- do.call(rbind, manifest_rows)

if (
  nrow(manifest) != nrow(tiles) ||
  !all(manifest$complete)
) {
  stop("Incomplete tile acquisition.")
}

cat("\n=== TILE ACQUISITION COMPLETE ===\n")
cat("Completed tiles:", nrow(manifest), "\n")
cat(
  "Total returned records before deduplication:",
  sum(manifest$feature_count),
  "\n"
)
cat("Total API pages:", sum(manifest$pages), "\n")

# ------------------------------------------------------------
# 07 | CONVERT RAW TILES TO SPATIAL FEATURES
# ------------------------------------------------------------

# Convert one completed tile at a time to sf.
# Avoid assembling one enormous JSON response.

spatial_parts <- list()

for (i in seq_len(nrow(tiles))) {
  
  tile_id <- tiles$tile_id[i]
  
  cache_file <- file.path(
    tile_dir,
    paste0(tile_id, ".rds")
  )
  
  cached <- readRDS(cache_file)
  
  if (!isTRUE(cached$complete)) {
    stop("Incomplete cached tile: ", tile_id)
  }
  
  if (length(cached$features) == 0L) {
    next
  }
  
  feature_collection <- list(
    type = "FeatureCollection",
    features = cached$features
  )
  
  temp_geojson <- tempfile(
    fileext = ".geojson"
  )
  
  jsonlite::write_json(
    feature_collection,
    temp_geojson,
    auto_unbox = TRUE,
    null = "null",
    digits = NA
  )
  
  part <- tryCatch(
    sf::st_read(
      temp_geojson,
      quiet = TRUE
    ),
    finally = {
      unlink(temp_geojson)
    }
  )
  
  if (is.na(sf::st_crs(part))) {
    stop(
      "Missing API geometry CRS: ",
      tile_id
    )
  }
  
  part <- sf::st_transform(
    part,
    28992
  )
  
  if (!"identificatie" %in% names(part)) {
    stop(
      "Missing BAG identification field: ",
      tile_id
    )
  }
  
  spatial_parts[[length(spatial_parts) + 1L]] <-
    part
}

if (length(spatial_parts) == 0L) {
  stop("No building geometries acquired.")
}

# Normalize columns in case the API omits
# optional properties from some tiles.

all_fields <- unique(unlist(
  lapply(spatial_parts, names),
  use.names = FALSE
))

geometry_fields <- vapply(
  spatial_parts,
  function(x) attr(x, "sf_column"),
  character(1)
)

if (length(unique(geometry_fields)) != 1L) {
  stop("Inconsistent geometry column names.")
}

geometry_field <- geometry_fields[1]

for (i in seq_along(spatial_parts)) {
  
  missing_fields <- setdiff(
    all_fields,
    names(spatial_parts[[i]])
  )
  
  for (field in missing_fields) {
    spatial_parts[[i]][[field]] <- NA
  }
  
  spatial_parts[[i]] <- spatial_parts[[i]][
    ,
    all_fields,
    drop = FALSE
  ]
}

panden <- do.call(
  rbind,
  spatial_parts
)

rm(spatial_parts)
invisible(gc())

# ------------------------------------------------------------
# 08 | DEDUPLICATION AND SPATIAL FILTER
# ------------------------------------------------------------

raw_count <- nrow(panden)

panden$identificatie <- as.character(
  panden$identificatie
)

if (
  anyNA(panden$identificatie) ||
  any(!nzchar(panden$identificatie))
) {
  stop("Missing BAG building identifiers.")
}

# A building can occur in multiple overlapping
# tile queries. Deduplicate by BAG identification.

panden <- panden[
  !duplicated(panden$identificatie),
  ,
  drop = FALSE
]

unique_count <- nrow(panden)

# Retain buildings whose footprints intersect
# the Rotterdam reference neighborhood geography.

inside <- lengths(
  sf::st_intersects(
    sf::st_geometry(panden),
    rotterdam
  )
) > 0L

panden <- panden[
  inside,
  ,
  drop = FALSE
]

final_count <- nrow(panden)

if (final_count == 0L) {
  stop("No Rotterdam building footprints retained.")
}

# ------------------------------------------------------------
# 09 | CONSTRUCTION-YEAR AND STATUS AUDIT
# ------------------------------------------------------------

required_fields <- c(
  "identificatie",
  "bouwjaar",
  "status"
)

if (!all(required_fields %in% names(panden))) {
  stop("Missing essential BAG building fields.")
}

panden$bouwjaar_numeric <- suppressWarnings(
  as.numeric(
    as.character(panden$bouwjaar)
  )
)

panden$construction_cohort <- NA_character_

valid_year <- (
  !is.na(panden$bouwjaar_numeric) &
    panden$bouwjaar_numeric >= 1500 &
    panden$bouwjaar_numeric <= 2026
)

panden$construction_cohort[
  valid_year &
    panden$bouwjaar_numeric < 2000
] <- "Pre-2000"

panden$construction_cohort[
  valid_year &
    panden$bouwjaar_numeric >= 2000 &
    panden$bouwjaar_numeric <= 2014
] <- "2000-2014"

panden$construction_cohort[
  valid_year &
    panden$bouwjaar_numeric >= 2015
] <- "2015+"

# These cohorts are preliminary.
# We have not yet filtered on building status
# or confirmed residential use.

status_values <- as.character(
  panden$status
)

status_counts <- sort(
  table(
    status_values,
    useNA = "ifany"
  ),
  decreasing = TRUE
)

cat("\n=== BUILDING STATUS AUDIT ===\n")
print(status_counts)

cat("\n=== CONSTRUCTION COHORT AUDIT ===\n")
print(
  table(
    panden$construction_cohort,
    useNA = "ifany"
  )
)

# ------------------------------------------------------------
# 10 | SAVE PROCESSED BUILDINGS
# ------------------------------------------------------------

output_file <- file.path(
  processed_dir,
  "rotterdam_bag_panden.gpkg"
)

# Write to a temporary GeoPackage first.
# Replace the existing processed output only
# after the new write succeeds.

temp_output <- tempfile(
  pattern = "rotterdam_bag_panden_",
  tmpdir = processed_dir,
  fileext = ".gpkg"
)

sf::st_write(
  panden,
  temp_output,
  layer = "rotterdam_bag_panden",
  quiet = TRUE
)

if (!file.exists(temp_output)) {
  stop("GeoPackage output failed.")
}

# Close spatial objects before replacement.

if (file.exists(output_file)) {
  unlink(output_file)
}

if (!file.rename(temp_output, output_file)) {
  stop("Could not finalize BAG GeoPackage.")
}

# ------------------------------------------------------------
# 11 | VALIDATION REPORT
# ------------------------------------------------------------

validation <- data.frame(
  check = c(
    "completed_tiles",
    "total_tile_records",
    "unique_building_identifiers",
    "rotterdam_buildings",
    "removed_tile_duplicates",
    "excluded_outside_rotterdam",
    "valid_construction_years",
    "missing_or_invalid_construction_years",
    "valid_geometries",
    "duplicate_final_identifiers"
  ),
  value = as.character(c(
    nrow(manifest),
    sum(manifest$feature_count),
    unique_count,
    final_count,
    raw_count - unique_count,
    unique_count - final_count,
    sum(valid_year),
    sum(!valid_year),
    sum(sf::st_is_valid(panden)),
    sum(duplicated(panden$identificatie))
  )),
  stringsAsFactors = FALSE
)

write.csv(
  validation,
  file.path(
    logs_dir,
    "10_bag_pand_validation.csv"
  ),
  row.names = FALSE
)

cat("\n=== SCRIPT 10 VALIDATION ===\n")
print(validation, row.names = FALSE)

cat(
  "Final CRS:",
  sf::st_crs(panden)$epsg,
  "\n"
)

cat("BAG building GeoPackage: SAVED\n")
cat("Tile cache: SAVED\n")
cat("Residential classification: NOT YET APPLIED\n")
cat("Building inventory: PENDING VALIDATION REVIEW\n")

cat("\n=== SCRIPT 10 COMPLETE ===\n")

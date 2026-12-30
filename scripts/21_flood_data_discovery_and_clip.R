
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 21 — FLOOD DATA DISCOVERY & ROTTERDAM CLIP
# ============================================================
#
# Searches local flood-data folder for numerical GIS data.
# Validates CRS, coverage, and available attributes.
# Crops suitable data to Rotterdam + 500 m buffer.
#
# Does NOT estimate building exposure yet.
#
# Outputs, when a suitable dataset is available:
# data/processed/rotterdam_flood_depth_candidate.tif
# OR
# data/processed/rotterdam_flood_depth_candidate.gpkg
#
# Always writes:
# logs/21_flood_data_discovery.txt
#
# ============================================================

cat("\n=== SCRIPT 21 START ===\n")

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

flood_dir <- file.path(
  root, "data", "raw", "flood"
)

processed_dir <- file.path(
  root, "data", "processed"
)

log_file <- file.path(
  root, "logs",
  "21_flood_data_discovery.txt"
)

buurt_file <- file.path(
  processed_dir,
  "rotterdam_buurten_2025.gpkg"
)

stopifnot(
  dir.exists(flood_dir),
  dir.exists(processed_dir),
  file.exists(buurt_file)
)

log_lines <- character()

record <- function(...) {
  
  message <- paste0(..., collapse = "")
  
  cat(message, "\n")
  
  log_lines <<- c(
    log_lines,
    message
  )
  
  invisible(NULL)
}

save_log <- function() {
  writeLines(log_lines, log_file)
}

on.exit(save_log(), add = TRUE)

# 02 | ROTTERDAM STUDY AREA ----------------------------------

record("\n=== ROTTERDAM STUDY AREA ===")

buurten <- sf::st_read(
  buurt_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

if (nrow(buurten) != 92L) {
  stop("Expected 92 Rotterdam neighborhoods.")
}

if (sf::st_crs(buurten)$epsg != 28992) {
  stop("Expected EPSG:28992.")
}

municipality <- sf::st_union(
  sf::st_geometry(buurten)
)

# A small buffer prevents edge-cell omissions.
study_area <- sf::st_buffer(
  municipality,
  dist = 500
)

record("Neighborhoods: ", nrow(buurten))
record("CRS: EPSG:28992")
record("Buffer: 500 meters")

# 03 | FIND LOCAL FLOOD FILES --------------------------------

record("\n=== FLOOD FILE DISCOVERY ===")

all_files <- list.files(
  flood_dir,
  recursive = TRUE,
  full.names = TRUE
)

all_files <- all_files[
  !dir.exists(all_files)
]

extensions <- tolower(
  tools::file_ext(all_files)
)

supported <- extensions %in% c(
  "tif",
  "tiff",
  "gpkg",
  "shp"
)

candidates <- all_files[supported]

record(
  "Supported spatial files found: ",
  length(candidates)
)

if (length(candidates) > 0L) {
  
  for (i in seq_along(candidates)) {
    
    record(
      i,
      ". ",
      substring(
        candidates[i],
        nchar(root) + 2L
      )
    )
  }
}

# 04 | HANDLE MISSING FLOOD DATA -----------------------------

if (length(candidates) == 0L) {
  
  record("\n=== FLOOD DATA STATUS ===")
  
  record("No local numerical flood GIS files found.")
  
  record(
    "Expected folder: ",
    flood_dir
  )
  
  record(
    "Required source: modeled flood-depth GIS ",
    "data for the selected current, ",
    "small-probability scenario."
  )
  
  record(
    "A rendered map image or WMS screenshot ",
    "is not sufficient."
  )
  
  record(
    "Next step: obtain the official GeoTIFF ",
    "or GeoPackage and place it in data/raw/flood/."
  )
  
  record("Flood exposure calculated: NO")
  record("New downloads: NONE")
  
  record("\n=== SCRIPT 21 COMPLETE ===")
  
  save_log()
  
} else {
  
  # 05 | INSPECT AVAILABLE DATA -----------------------------
  
  record("\n=== INSPECTING SPATIAL DATA ===")
  
  # Do not silently select one of multiple files:
  # different files may represent different scenarios.
  
  inspect_candidate <- function(path) {
    
    ext <- tolower(
      tools::file_ext(path)
    )
    
    record("\nFile: ", basename(path))
    
    if (ext %in% c("tif", "tiff")) {
      
      if (!requireNamespace(
        "terra",
        quietly = TRUE
      )) {
        
        record(
          "STATUS: terra package unavailable; ",
          "raster inspection skipped."
        )
        
        return(NULL)
      }
      
      result <- tryCatch({
        
        r <- terra::rast(path)
        
        record("Type: raster")
        record("Bands: ", terra::nlyr(r))
        
        record(
          "Dimensions: ",
          terra::nrow(r),
          " rows x ",
          terra::ncol(r),
          " columns"
        )
        
        record(
          "Resolution: ",
          paste(
            round(terra::res(r), 3),
            collapse = " x "
          )
        )
        
        record(
          "Band names: ",
          paste(names(r), collapse = ", ")
        )
        
        record(
          "CRS: ",
          substr(
            terra::crs(r),
            1,
            120
          )
        )
        
        if (!nzchar(terra::crs(r))) {
          record("STATUS: missing CRS")
          return(NULL)
        }
        
        study_vector <- terra::vect(
          sf::st_sf(
            geometry = study_area
          )
        )
        
        study_vector <- terra::project(
          study_vector,
          terra::crs(r)
        )
        
        raster_extent <- terra::ext(r)
        study_extent <- terra::ext(study_vector)
        
        overlaps <- !(
          raster_extent$xmax < study_extent$xmin ||
            raster_extent$xmin > study_extent$xmax ||
            raster_extent$ymax < study_extent$ymin ||
            raster_extent$ymin > study_extent$ymax
        )
        
        record(
          "Rotterdam extent overlap: ",
          overlaps
        )
        
        if (!overlaps) {
          record("STATUS: no spatial overlap")
          return(NULL)
        }
        
        # Numerical flood-depth meaning and units
        # cannot be established from pixels alone.
        
        record(
          "STATUS: spatial candidate; ",
          "scenario, units, and NoData semantics ",
          "still require verification."
        )
        
        list(
          path = path,
          type = "raster",
          layers = names(r)
        )
        
      }, error = function(e) {
        
        record(
          "Inspection error: ",
          conditionMessage(e)
        )
        
        NULL
      })
      
      return(result)
    }
    
    # Vector files -----------------------------------------
    
    result <- tryCatch({
      
      layer_info <- sf::st_layers(path)
      
      record("Type: vector")
      
      record(
        "Layers: ",
        paste(
          layer_info$name,
          collapse = ", "
        )
      )
      
      layer_results <- list()
      
      for (layer_name in layer_info$name) {
        
        record("Inspecting layer: ", layer_name)
        
        layer <- sf::st_read(
          path,
          layer = layer_name,
          quiet = TRUE
        )
        
        record(
          "Features: ",
          nrow(layer)
        )
        
        record(
          "Fields: ",
          paste(
            names(
              sf::st_drop_geometry(layer)
            ),
            collapse = ", "
          )
        )
        
        if (is.na(sf::st_crs(layer))) {
          
          record("STATUS: missing CRS")
          next
        }
        
        layer <- sf::st_transform(
          layer,
          28992
        )
        
        bounds <- sf::st_bbox(layer)
        target <- sf::st_bbox(study_area)
        
        overlaps <- !(
          bounds["xmax"] < target["xmin"] ||
            bounds["xmin"] > target["xmax"] ||
            bounds["ymax"] < target["ymin"] ||
            bounds["ymin"] > target["ymax"]
        )
        
        record(
          "Rotterdam extent overlap: ",
          overlaps
        )
        
        if (overlaps) {
          
          layer_results[[length(layer_results) + 1L]] <-
            list(
              path = path,
              type = "vector",
              layer = layer_name
            )
          
          record(
            "STATUS: spatial candidate; ",
            "depth attributes and units ",
            "require verification."
          )
        }
      }
      
      layer_results
      
    }, error = function(e) {
      
      record(
        "Inspection error: ",
        conditionMessage(e)
      )
      
      NULL
    })
    
    result
  }
  
  found <- list()
  
  for (path in candidates) {
    
    inspected <- inspect_candidate(path)
    
    if (is.null(inspected)) {
      next
    }
    
    if (
      is.list(inspected) &&
      !is.null(inspected$type)
    ) {
      
      found[[length(found) + 1L]] <- inspected
      
    } else if (length(inspected) > 0L) {
      
      found <- c(
        found,
        inspected
      )
    }
  }
  
  # 06 | SELECTION SAFETY GATE -------------------------------
  
  record("\n=== NUMERICAL FLOOD DATA READINESS ===")
  
  record(
    "Spatially overlapping candidates: ",
    length(found)
  )
  
  if (length(found) == 0L) {
    
    record(
      "No usable spatially overlapping ",
      "candidate found."
    )
    
  } else {
    
    record(
      "One or more candidate datasets ",
      "were identified."
    )
    
    for (i in seq_along(found)) {
      
      record(
        "Candidate ",
        i,
        ": ",
        basename(found[[i]]$path),
        " | ",
        found[[i]]$type,
        if (!is.null(found[[i]]$layer)) {
          paste0(" | ", found[[i]]$layer)
        } else {
          ""
        }
      )
    }
    
    record(
      "No dataset has been approved yet ",
      "as the numerical flood-depth source."
    )
    
    record(
      "Before clipping or extraction, verify:",
      " scenario, time horizon, depth units, ",
      "and the meaning of zero/NoData."
    )
    
    record(
      "This prevents mixing flood scenarios ",
      "or interpreting missing coverage ",
      "as zero flood depth."
    )
  }
  
  record("Flood exposure calculated: NO")
  record("New downloads: NONE")
  
  record("\n=== SCRIPT 21 COMPLETE ===")
  
  save_log()
}

cat(
  "\nDiscovery log saved:\n",
  log_file,
  "\n",
  sep = ""
)

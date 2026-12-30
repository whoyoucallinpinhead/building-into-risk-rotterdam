
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 15 — RESIDENTIAL CONSTRUCTION MAP
# ============================================================
#
# MAP-01: Residential construction by building age
#
# Inputs:
# data/processed/rotterdam_bag_panden.gpkg
# data/processed/rotterdam_buurten_2025.gpkg
#
# Outputs:
# outputs/maps/MAP-01_rotterdam_residential_construction.png
# outputs/tables/MAP-01_construction_cohort_counts.csv
#
# Display: RStudio Plots pane
# No downloads. No source data modifications.
# ============================================================

cat("\n=== SCRIPT 15 START ===\n")

# 01 | PROJECT AND PACKAGES ----------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"

root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

if (basename(root) != project_name) {
  stop("Incorrect RStudio project: ", root)
}

required_packages <- c(
  "sf",
  "ggplot2"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  stop(
    "Missing packages: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(sf)
library(ggplot2)

processed_dir <- file.path(root, "data", "processed")
maps_dir <- file.path(root, "outputs", "maps")
tables_dir <- file.path(root, "outputs", "tables")

stopifnot(
  file.exists(file.path(
    processed_dir,
    "rotterdam_bag_panden.gpkg"
  )),
  file.exists(file.path(
    processed_dir,
    "rotterdam_buurten_2025.gpkg"
  )),
  dir.exists(maps_dir),
  dir.exists(tables_dir)
)

# 02 | LOAD RESIDENTIAL BUILDINGS ----------------------------

cat("\n=== LOADING RESIDENTIAL BUILDINGS ===\n")

# Filter inside GeoPackage before loading geometries.
# This avoids reading all 244,780 building polygons.

buildings <- sf::st_read(
  file.path(
    processed_dir,
    "rotterdam_bag_panden.gpkg"
  ),
  query = paste(
    "SELECT bag_id, bouwjaar,",
    "construction_cohort, geom",
    "FROM rotterdam_bag_panden",
    "WHERE residential_in_use_preliminary = 1"
  ),
  quiet = TRUE
)

# The source classification was validated in
# Scripts 12–14. The existing column retains its
# original name; no GeoPackage fields are changed.

if (nrow(buildings) != 119117L) {
  stop(
    "Unexpected residential building count: ",
    nrow(buildings)
  )
}

if (sf::st_crs(buildings)$epsg != 28992) {
  stop("Unexpected BAG CRS.")
}

if (anyDuplicated(buildings$bag_id)) {
  stop("Duplicate residential building identifiers.")
}

cat(
  "Residential buildings:",
  nrow(buildings),
  "\n"
)

# 03 | CONSTRUCTION COHORTS ----------------------------------

cohort_levels <- c(
  "Pre-2000",
  "2000-2014",
  "2015+"
)

cohort_labels <- c(
  "Before 2000",
  "2000–2014",
  "2015 onward"
)

buildings$cohort <- factor(
  as.character(buildings$construction_cohort),
  levels = cohort_levels,
  labels = cohort_labels
)

unknown_count <- sum(is.na(buildings$cohort))

cat(
  "Residential buildings without valid cohort:",
  unknown_count,
  "\n"
)

# Exclude missing construction years from the
# cohort map, but retain the audit count.

mapped <- buildings[
  !is.na(buildings$cohort),
  ,
  drop = FALSE
]

if (nrow(mapped) == 0L) {
  stop("No valid residential construction cohorts.")
}

cohort_counts <- as.data.frame(
  table(mapped$cohort),
  stringsAsFactors = FALSE
)

names(cohort_counts) <- c(
  "construction_cohort",
  "buildings"
)

cohort_counts$share_pct <- round(
  100 * cohort_counts$buildings / nrow(mapped),
  2
)

write.csv(
  cohort_counts,
  file.path(
    tables_dir,
    "MAP-01_construction_cohort_counts.csv"
  ),
  row.names = FALSE
)

cat("\n=== RESIDENTIAL CONSTRUCTION COHORTS ===\n")

print(
  cohort_counts,
  row.names = FALSE
)

# 04 | LOAD ROTTERDAM NEIGHBORHOODS --------------------------

cat("\n=== LOADING ROTTERDAM GEOGRAPHY ===\n")

buurten <- sf::st_read(
  file.path(
    processed_dir,
    "rotterdam_buurten_2025.gpkg"
  ),
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

if (nrow(buurten) != 92L) {
  stop("Unexpected Rotterdam neighborhood count.")
}

if (sf::st_crs(buurten)$epsg != 28992) {
  stop("Unexpected neighborhood CRS.")
}

# Use a dissolved municipality outline.
# All geometry operations remain in EPSG:28992.

rotterdam_outline <- sf::st_sf(
  geometry = sf::st_union(
    sf::st_geometry(buurten)
  )
)

sf::st_crs(rotterdam_outline) <- sf::st_crs(buurten)

# 05 | PREPARE BUILDING POINTS -------------------------------

cat("\n=== PREPARING MAP GEOMETRY ===\n")

# One interior point per residential building.
# This is a building-location visualization,
# not a representation of footprint area.

building_points <- suppressWarnings(
  sf::st_point_on_surface(
    sf::st_geometry(mapped)
  )
)

coordinates <- sf::st_coordinates(
  building_points
)

plot_data <- data.frame(
  x = coordinates[, 1],
  y = coordinates[, 2],
  cohort = mapped$cohort
)

# Draw older buildings first and newer buildings
# last so recent development remains visible.

plot_data <- plot_data[
  order(plot_data$cohort),
  ,
  drop = FALSE
]

# 06 | MAP DESIGN --------------------------------------------

map_colors <- c(
  "Before 2000" = "#B7C4CA",
  "2000–2014" = "#397C9E",
  "2015 onward" = "#E58A42"
)

map_title <- "Rotterdam's Residential Building Stock"

map_subtitle <- paste(
  "Construction cohorts of currently in-use",
  "residential buildings | BAG"
)

map_caption <- paste(
  "Source: BAG/PDOK building inventory;",
  "CBS Wijk- en Buurtkaart 2025.",
  "\nOne point represents one residential building.",
  "Mixed-use buildings with a registered",
  "residential function are included.",
  "\nConstruction year describes the current",
  "building stock, not historical construction",
  "or demolition activity."
)

# 07 | BUILD THE MAP -----------------------------------------

map_01 <- ggplot() +
  
  geom_sf(
    data = buurten,
    fill = "#F5F6F8",
    color = "#D5DADD",
    linewidth = 0.12
  ) +
  
  geom_point(
    data = plot_data,
    aes(
      x = x,
      y = y,
      color = cohort
    ),
    size = 0.18,
    alpha = 0.80
  ) +
  
  geom_sf(
    data = rotterdam_outline,
    fill = NA,
    color = "#34444F",
    linewidth = 0.40
  ) +
  
  scale_color_manual(
    name = "Construction period",
    values = map_colors,
    breaks = cohort_labels,
    drop = FALSE
  ) +
  
  coord_sf(
    crs = sf::st_crs(28992),
    datum = NA,
    expand = FALSE
  ) +
  
  labs(
    title = map_title,
    subtitle = map_subtitle,
    caption = map_caption
  ) +
  
  guides(
    color = guide_legend(
      override.aes = list(
        size = 3.5,
        alpha = 1
      )
    )
  ) +
  
  theme_minimal(
    base_family = "Arial",
    base_size = 12
  ) +
  
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    
    plot.title = element_text(
      size = 21,
      face = "bold",
      color = "#243746",
      margin = margin(b = 8)
    ),
    
    plot.subtitle = element_text(
      size = 11,
      color = "#52636F",
      margin = margin(b = 18)
    ),
    
    plot.caption = element_text(
      size = 8.5,
      color = "#687780",
      hjust = 0,
      lineheight = 1.25,
      margin = margin(t = 16)
    ),
    
    legend.position = "bottom",
    legend.direction = "horizontal",
    
    legend.title = element_text(
      size = 10,
      face = "bold",
      color = "#34444F"
    ),
    
    legend.text = element_text(
      size = 10
    ),
    
    legend.key.width = grid::unit(
      1.0,
      "cm"
    ),
    
    plot.margin = margin(
      22, 26, 22, 26
    )
  )

# 08 | DISPLAY AND SAVE --------------------------------------

cat("\n=== DISPLAYING MAP-01 ===\n")

# Display explicitly in the RStudio Plots pane.

print(map_01)

output_file <- file.path(
  maps_dir,
  "MAP-01_rotterdam_residential_construction.png"
)

ggplot2::ggsave(
  filename = output_file,
  plot = map_01,
  width = 12,
  height = 10,
  units = "in",
  dpi = 300,
  bg = "white",
  limitsize = TRUE
)

# 09 | FINAL REPORT ------------------------------------------

if (!file.exists(output_file)) {
  stop("Map PNG was not created.")
}

cat("\n=== MAP-01 VALIDATION ===\n")

cat(
  "Residential buildings in inventory:",
  nrow(buildings),
  "\n"
)

cat(
  "Residential buildings mapped:",
  nrow(mapped),
  "\n"
)

cat(
  "Unknown construction cohort:",
  unknown_count,
  "\n"
)

cat(
  "Rotterdam neighborhoods:",
  nrow(buurten),
  "\n"
)

cat(
  "Map saved:",
  normalizePath(
    output_file,
    winslash = "/"
  ),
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
cat("Source GeoPackages: UNCHANGED\n")

cat("\n=== SCRIPT 15 COMPLETE ===\n")

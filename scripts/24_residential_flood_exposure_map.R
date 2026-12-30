
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 24 — RESIDENTIAL FLOOD-EXPOSURE MAP
# FULL REPLACEMENT | REVISED COLOR PALETTE
# ============================================================

cat("\n=== SCRIPT 24 START ===\n")

# 01 | PROJECT -----------------------------------------------

root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

stopifnot(
  basename(root) == "Building Into Risk in Rotterdam | GIS + R"
)

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Package sf is required.")
}

points_file <- file.path(
  root,
  "data/processed/rotterdam_residential_flood_exposure.gpkg"
)

buurt_file <- file.path(
  root,
  "data/processed/rotterdam_buurten_2025.gpkg"
)

output_png <- file.path(
  root,
  "outputs/maps/MAP-04_residential_flood_exposure.png"
)

output_log <- file.path(
  root,
  "logs/24_residential_flood_exposure_map.txt"
)

stopifnot(
  file.exists(points_file),
  file.exists(buurt_file),
  dir.exists(dirname(output_png))
)

# 02 | READ DATA ---------------------------------------------

cat("\n=== LOADING MAP DATA ===\n")

points <- sf::st_read(
  points_file,
  layer = "rotterdam_residential_flood_exposure",
  quiet = TRUE
)

buurten <- sf::st_read(
  buurt_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

stopifnot(
  nrow(points) == 119117L,
  nrow(buurten) == 92L,
  sf::st_crs(points)$epsg == 28992,
  sf::st_crs(buurten)$epsg == 28992
)

required_fields <- c(
  "bag_id",
  "flood_depth_raw",
  "flood_depth_status"
)

if (!all(required_fields %in% names(points))) {
  stop("Script 23 output is missing required fields.")
}

positive <- !is.na(points$flood_depth_raw) &
  points$flood_depth_raw > 0

zero <- !is.na(points$flood_depth_raw) &
  points$flood_depth_raw == 0

nodata <- is.na(points$flood_depth_raw)

stopifnot(
  sum(positive) == 12018L,
  sum(zero) == 0L,
  sum(nodata) == 107099L,
  sum(positive | zero | nodata) == nrow(points)
)

cat("Residential buildings:", nrow(points), "\n")
cat("Positive depth:", sum(positive), "\n")
cat("Recorded zero:", sum(zero), "\n")
cat("NoData:", sum(nodata), "\n")

# 03 | GEOMETRY ----------------------------------------------

cat("\n=== PREPARING MAP GEOMETRIES ===\n")

all_xy <- sf::st_coordinates(points)

if (nrow(all_xy) != nrow(points)) {
  stop("Expected one coordinate per building.")
}

positive_xy <- all_xy[positive, , drop = FALSE]
nodata_xy <- all_xy[nodata, , drop = FALSE]

bounds <- sf::st_bbox(buurten)

full_xlim <- as.numeric(bounds[c("xmin", "xmax")])
full_ylim <- as.numeric(bounds[c("ymin", "ymax")])

# Fixed display window for urban-core detail.
# This does not restrict the analytical dataset.

core_xlim <- c(87000, 102000)
core_ylim <- c(430000, 443000)

core_box <- sf::st_as_sfc(
  sf::st_bbox(
    c(
      xmin = core_xlim[1],
      ymin = core_ylim[1],
      xmax = core_xlim[2],
      ymax = core_ylim[2]
    ),
    crs = sf::st_crs(buurten)
  )
)

if (!any(
  lengths(sf::st_intersects(buurten, core_box)) > 0
)) {
  stop("Urban-core viewport does not overlap Rotterdam.")
}

# 04 | COLOR PALETTE -----------------------------------------

ink <- "#243746"
muted <- "#52636F"

# Primary flood observation color
orange <- "#D66B42"

# Revised background building color
teal <- "#A9C4C7"

boundary <- "#D9E0E4"
background <- "#F7F9FA"

# 05 | DRAW MAP PANELS ---------------------------------------

draw_panel <- function(
    xlim,
    ylim,
    point_cex,
    heading,
    subheading
) {
  
  par(
    mar = c(0.6, 0.6, 3.8, 0.6),
    bg = "white"
  )
  
  plot(
    sf::st_geometry(buurten),
    xlim = xlim,
    ylim = ylim,
    col = background,
    border = boundary,
    lwd = 0.55,
    axes = FALSE,
    asp = 1,
    main = ""
  )
  
  # Draw NoData first.
  
  graphics::points(
    nodata_xy[, 1],
    nodata_xy[, 2],
    pch = 16,
    cex = point_cex,
    col = teal
  )
  
  # Draw positive modeled depths above NoData.
  
  graphics::points(
    positive_xy[, 1],
    positive_xy[, 2],
    pch = 16,
    cex = point_cex * 1.35,
    col = orange
  )
  
  plot(
    sf::st_geometry(buurten),
    add = TRUE,
    border = "#BFC9CF",
    col = NA,
    lwd = 0.4
  )
  
  title(
    main = heading,
    font.main = 2,
    cex.main = 1.05,
    col.main = ink,
    line = 2.2
  )
  
  mtext(
    subheading,
    side = 3,
    line = 0.65,
    cex = 0.82,
    col = muted
  )
}

draw_map <- function() {
  
  old_par <- par(no.readonly = TRUE)
  
  on.exit({
    layout(1)
    par(old_par)
  }, add = TRUE)
  
  layout(
    matrix(
      c(1, 2, 3, 3),
      nrow = 2,
      byrow = TRUE
    ),
    widths = c(1.15, 1),
    heights = c(5.3, 1.25)
  )
  
  # A | Full municipality
  
  draw_panel(
    xlim = full_xlim,
    ylim = full_ylim,
    point_cex = 0.13,
    heading = "A  |  Rotterdam Municipality",
    subheading = "All residential buildings"
  )
  
  # B | Urban-core detail
  
  draw_panel(
    xlim = core_xlim,
    ylim = core_ylim,
    point_cex = 0.22,
    heading = "B  |  Urban Core Detail",
    subheading = "Central Rotterdam and surrounding districts"
  )
  
  # C | Legend and sources
  
  par(mar = c(0, 1.5, 0, 1.5))
  
  plot.new()
  
  plot.window(
    xlim = c(0, 1),
    ylim = c(0, 1)
  )
  
  text(
    0, 0.88,
    "Residential Buildings and Modeled Flood-Depth Coverage",
    adj = c(0, 0.5),
    font = 2,
    cex = 1.12,
    col = ink
  )
  
  graphics::points(
    0.025, 0.58,
    pch = 16,
    cex = 1.35,
    col = orange
  )
  
  text(
    0.055, 0.58,
    paste0(
      "Positive modeled depth (",
      format(sum(positive), big.mark = ","),
      " buildings)"
    ),
    adj = c(0, 0.5),
    cex = 0.86,
    col = ink
  )
  
  graphics::points(
    0.48, 0.58,
    pch = 16,
    cex = 1.35,
    col = teal
  )
  
  text(
    0.51, 0.58,
    paste0(
      "NoData (",
      format(sum(nodata), big.mark = ","),
      " buildings)"
    ),
    adj = c(0, 0.5),
    cex = 0.86,
    col = ink
  )
  
  text(
    0, 0.32,
    paste(
      "Scenario: kleine kans | Current conditions.",
      "Building point-on-surface extraction.",
      "NoData is not assumed to mean zero depth."
    ),
    adj = c(0, 0.5),
    cex = 0.77,
    col = muted
  )
  
  text(
    0, 0.10,
    paste(
      "Sources: BAG residential buildings;",
      "CBS neighborhood boundaries;",
      "Climate Impact Atlas / LIWO flood-depth raster."
    ),
    adj = c(0, 0.5),
    cex = 0.73,
    col = muted
  )
}

# 06 | DISPLAY -----------------------------------------------

cat("\n=== DISPLAYING MAP-04 ===\n")

draw_map()

# 07 | EXPORT -----------------------------------------------

cat("\n=== SAVING MAP-04 WITH QUARTZ ===\n")

grDevices::quartz(
  type = "png",
  file = output_png,
  width = 14,
  height = 9.5,
  dpi = 300,
  bg = "white"
)

tryCatch(
  draw_map(),
  finally = grDevices::dev.off()
)

# 08 | VALIDATION --------------------------------------------

if (!file.exists(output_png)) {
  stop("MAP-04 PNG was not created.")
}

writeLines(
  c(
    "SCRIPT 24 — RESIDENTIAL FLOOD EXPOSURE MAP",
    paste("Date:", Sys.Date()),
    paste("Buildings:", nrow(points)),
    paste("Positive depth:", sum(positive)),
    paste("Recorded zero:", sum(zero)),
    paste("NoData:", sum(nodata)),
    "Scenario: kleine kans",
    "NoData semantics: NOT VERIFIED",
    "Depth units: NOT VERIFIED",
    "NoData color: #A9C4C7",
    "Positive depth color: #D66B42",
    paste("Output:", output_png)
  ),
  output_log
)

cat("\n=== SCRIPT 24 VALIDATION ===\n")

cat("Buildings mapped:", nrow(points), "\n")
cat("Positive depth:", sum(positive), "\n")
cat("NoData:", sum(nodata), "\n")

cat(
  "PNG size (MB):",
  round(file.info(output_png)$size / 1024^2, 2),
  "\n"
)

cat("MAP-04: OVERWRITTEN\n")
cat("RStudio Plots pane: DISPLAY REQUESTED\n")
cat("Downloads: NONE\n")

cat("\n=== SCRIPT 24 COMPLETE ===\n")

# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 17 | POPULATION AGING MAP
# Two-panel publication map with scalable typography
# ============================================================

cat("\n========== SCRIPT 17 START ==========\n")

# 01 | PACKAGES AND PROJECT ----------------------------------

required_packages <- c("sf", "terra", "grid")

for (pkg in required_packages) {
  
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Required package missing: ", pkg)
  }
  
}

library(grid)

root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

input_file <- file.path(
  root,
  "data",
  "processed",
  "rotterdam_demographic_change_2015_2025.gpkg"
)

output_file <- file.path(
  root,
  "outputs",
  "maps",
  "MAP-02_rotterdam_population_aging.png"
)

table_file <- file.path(
  root,
  "outputs",
  "tables",
  "MAP-02_population_aging_summary.csv"
)

stopifnot(
  file.exists(input_file),
  dir.exists(dirname(output_file)),
  file.exists(table_file)
)

cat("Project: PASS\n")
cat("Required packages: PASS\n")

# 02 | DEMOGRAPHIC DATA --------------------------------------

neighborhoods <- sf::st_read(
  input_file,
  layer = "rotterdam_demographic_change_2015_2025",
  quiet = TRUE
)

stopifnot(
  nrow(neighborhoods) == 92L,
  isTRUE(sf::st_crs(neighborhoods)$epsg == 28992),
  "aging_change_pp" %in% names(neighborhoods)
)

aging_values <- as.numeric(
  neighborhoods$aging_change_pp
)

valid <- is.finite(aging_values)

valid_n <- sum(valid)
missing_n <- sum(!valid)

stopifnot(
  valid_n == 85L,
  missing_n == 7L,
  round(min(aging_values, na.rm = TRUE), 2) == -35.59,
  round(max(aging_values, na.rm = TRUE), 2) == 28.02
)

cat("\n=== DEMOGRAPHIC VALIDATION ===\n")

cat("Neighborhoods:", nrow(neighborhoods), "\n")
cat("Valid comparisons:", valid_n, "\n")
cat("Unavailable comparisons:", missing_n, "\n")

# Previously verified citywide totals from Script 08.

population_2015 <- 623650
population_2025 <- 672930

age65_2015 <- 93695
age65_2025 <- 107390

share_2015 <- 100 * age65_2015 / population_2015
share_2025 <- 100 * age65_2025 / population_2025

citywide_change <- share_2025 - share_2015

# 03 | COLOR PALETTE -----------------------------------------

ink <- "#203541"
muted <- "#425563"

blue <- "#276886"
orange <- "#B84D2C"

white <- "#FFFFFF"
panel_bg <- "#F4F6F7"
stat_bg <- "#F1F5F7"

missing_color <- "#B8C0C6"
line_color <- "#CAD3D9"

scale_limit <- 36

palette_colors <- grDevices::colorRampPalette(
  c(
    "#174C70",
    "#397C9E",
    "#A6CDD9",
    "#FAFAF8",
    "#F2B49A",
    "#D66B42",
    "#A63D24"
  )
)(361)

color_index <- round(
  (aging_values + scale_limit) /
    (2 * scale_limit) * 360
) + 1

color_index <- pmax(
  1,
  pmin(361, color_index)
)

fill_colors <- rep(
  missing_color,
  length(aging_values)
)

fill_colors[valid] <- palette_colors[
  color_index[valid]
]

# 04 | PREPARE VECTOR GEOMETRY -------------------------------

cat("\n=== PREPARING VECTOR GEOMETRY ===\n")

geometry <- sf::st_geometry(neighborhoods)

if (
  any(sf::st_is_empty(geometry)) ||
  !all(sf::st_is_valid(geometry))
) {
  stop("Unexpected empty or invalid neighborhood geometry.")
}

geometry <- sf::st_cast(
  geometry,
  "MULTIPOLYGON"
)

municipal_boundary <- sf::st_cast(
  sf::st_union(geometry),
  "MULTIPOLYGON"
)

# Convert each feature into polygon paths.
# Interior rings are preserved.

prepare_path <- function(feature) {
  
  coordinates <- sf::st_coordinates(feature)
  
  ring_start <- c(
    TRUE,
    diff(coordinates[, "L1"]) != 0 |
      diff(coordinates[, "L2"]) != 0
  )
  
  list(
    x = coordinates[, "X"],
    y = coordinates[, "Y"],
    id = as.integer(cumsum(ring_start))
  )
  
}

neighborhood_paths <- lapply(
  geometry,
  prepare_path
)

boundary_paths <- lapply(
  municipal_boundary,
  prepare_path
)

stopifnot(
  length(neighborhood_paths) == 92L
)

cat("Neighborhood geometry: PASS\n")
cat("Municipal boundary: PASS\n")

# 05 | GEOGRAPHIC EXTENTS ------------------------------------

bounds <- sf::st_bbox(geometry)

# Construct a viewing extent that preserves geographic
# proportions within each map frame.

fit_extent <- function(xlim, ylim, width, height) {
  
  cx <- mean(xlim)
  cy <- mean(ylim)
  
  units_per_pixel <- max(
    diff(xlim) / width,
    diff(ylim) / height
  )
  
  list(
    x = cx + c(-1, 1) *
      units_per_pixel * width / 2,
    y = cy + c(-1, 1) *
      units_per_pixel * height / 2,
    scale = units_per_pixel
  )
  
}

# Design coordinates use a 960 by 600 canvas.

municipality_width <- 541
core_width <- 351
map_height <- 254

# The urban-core window is a cartographic enlargement.
# It does not change analytical eligibility.

core_extent <- fit_extent(
  xlim = c(85500, 101000),
  ylim = c(431000, 449000),
  width = core_width,
  height = map_height
)

municipality_extent <- fit_extent(
  xlim = range(
    as.numeric(bounds[c("xmin", "xmax")]),
    core_extent$x
  ) + c(-750, 750),
  ylim = range(
    as.numeric(bounds[c("ymin", "ymax")]),
    core_extent$y
  ) + c(-750, 750),
  width = municipality_width,
  height = map_height
)

# 06 | COMPLETE MAP DRAWING FUNCTION -------------------------

draw_publication_map <- function() {
  
  device_size <- grDevices::dev.size("in")
  
  unit_size <- min(
    device_size[1] / 960,
    device_size[2] / 600
  )
  
  # Scale all typography and line widths to the canvas.
  
  font_scale <- 72 * unit_size
  line_scale <- 96 * unit_size
  
  pushViewport(
    viewport(
      width = unit(960 * unit_size, "inches"),
      height = unit(600 * unit_size, "inches"),
      xscale = c(0, 960),
      yscale = c(0, 600),
      clip = "on"
    )
  )
  
  on.exit(popViewport(), add = TRUE)
  
  # Drawing helpers.
  
  label <- function(
    x,
    y,
    content,
    size = 15,
    color = ink,
    bold = FALSE,
    align = "centre"
  ) {
    
    grid.text(
      label = content,
      x = unit(x, "native"),
      y = unit(y, "native"),
      just = c(align, "centre"),
      gp = gpar(
        fontfamily = "sans",
        fontsize = size * font_scale,
        fontface = if (bold) "bold" else "plain",
        col = color
      )
    )
    
  }
  
  rectangle <- function(
    x,
    y,
    width,
    height,
    fill,
    border = NA,
    weight = 0.8
  ) {
    
    grid.rect(
      x = unit(x, "native"),
      y = unit(y, "native"),
      width = unit(width, "native"),
      height = unit(height, "native"),
      just = c("left", "bottom"),
      gp = gpar(
        fill = fill,
        col = border,
        lwd = weight * line_scale
      )
    )
    
  }
  
  rule <- function(
    x1,
    y1,
    x2,
    y2,
    color = line_color,
    weight = 0.9
  ) {
    
    grid.lines(
      x = unit(c(x1, x2), "native"),
      y = unit(c(y1, y2), "native"),
      gp = gpar(
        col = color,
        lwd = weight * line_scale
      )
    )
    
  }
  
  # Background.
  
  rectangle(
    0, 0,
    960, 600,
    white
  )
  
  # ---------------------------------------------------------
  # TITLE
  # ---------------------------------------------------------
  
  label(
    480, 569,
    "Where Is Rotterdam's Population Aging?",
    size = 30,
    bold = TRUE
  )
  
  label(
    480, 535,
    "Change in the share of residents aged 65 and over, 2015 to 2025",
    size = 18,
    color = muted
  )
  
  rule(
    24, 512,
    936, 512
  )
  
  # ---------------------------------------------------------
  # PANEL HEADINGS
  # ---------------------------------------------------------
  
  label(
    24, 490,
    "A   Rotterdam municipality",
    size = 19,
    bold = TRUE,
    align = "left"
  )
  
  label(
    585, 490,
    "B   Urban core",
    size = 19,
    bold = TRUE,
    align = "left"
  )
  
  # ---------------------------------------------------------
  # GEOGRAPHIC MAP PANELS
  # ---------------------------------------------------------
  
  draw_panel <- function(
    left,
    bottom,
    width,
    height,
    extent,
    show_locator = FALSE,
    scale_km = 5
  ) {
    
    rectangle(
      left,
      bottom,
      width,
      height,
      panel_bg
    )
    
    pushViewport(
      viewport(
        x = unit(left, "native"),
        y = unit(bottom, "native"),
        width = unit(width, "native"),
        height = unit(height, "native"),
        just = c("left", "bottom"),
        xscale = extent$x,
        yscale = extent$y,
        clip = "on"
      )
    )
    
    # Neighborhood fills and boundaries.
    
    for (i in seq_along(neighborhood_paths)) {
      
      p <- neighborhood_paths[[i]]
      
      grid.path(
        x = p$x,
        y = p$y,
        id = p$id,
        default.units = "native",
        rule = "evenodd",
        gp = gpar(
          fill = fill_colors[i],
          col = "#FFFFFF",
          lwd = 0.65 * line_scale,
          linejoin = "round"
        )
      )
      
    }
    
    # Municipal outline.
    
    for (p in boundary_paths) {
      
      grid.path(
        x = p$x,
        y = p$y,
        id = p$id,
        default.units = "native",
        rule = "evenodd",
        gp = gpar(
          fill = NA,
          col = "#788A94",
          lwd = 0.85 * line_scale,
          linejoin = "round"
        )
      )
      
    }
    
    # Locator rectangle matches the actual urban-core extent.
    
    if (show_locator) {
      
      grid.rect(
        x = unit(core_extent$x[1], "native"),
        y = unit(core_extent$y[1], "native"),
        width = unit(diff(core_extent$x), "native"),
        height = unit(diff(core_extent$y), "native"),
        just = c("left", "bottom"),
        gp = gpar(
          fill = NA,
          col = "#695481",
          lty = 2,
          lwd = 1.5 * line_scale
        )
      )
      
    }
    
    popViewport()
    
    # Frame border.
    
    rectangle(
      left,
      bottom,
      width,
      height,
      fill = NA,
      border = line_color,
      weight = 0.9
    )
    
    # Scale bar, calculated using RD New coordinates.
    
    length_design <- scale_km * 1000 / extent$scale
    
    sx <- if (show_locator) {
      left + 20
    } else {
      left + width - length_design - 24
    }
    
    sy <- bottom + 15
    
    rectangle(
      sx - 10,
      sy - 7,
      length_design + 20,
      35,
      "#FFFFFFF2"
    )
    
    rectangle(
      sx,
      sy,
      length_design / 2,
      4,
      ink,
      ink
    )
    
    rectangle(
      sx + length_design / 2,
      sy,
      length_design / 2,
      4,
      white,
      ink
    )
    
    label(
      sx + length_design / 2,
      sy + 16,
      paste0(scale_km, " km"),
      size = 13,
      bold = TRUE
    )
    
  }
  
  draw_panel(
    left = 24,
    bottom = 211,
    width = municipality_width,
    height = map_height,
    extent = municipality_extent,
    show_locator = TRUE,
    scale_km = 5
  )
  
  draw_panel(
    left = 585,
    bottom = 211,
    width = core_width,
    height = map_height,
    extent = core_extent,
    show_locator = FALSE,
    scale_km = 2
  )
  
  # ---------------------------------------------------------
  # SHARED LEGEND
  # ---------------------------------------------------------
  
  label(
    24, 190,
    "Change in the share aged 65+ (percentage points)",
    size = 16,
    bold = TRUE,
    align = "left"
  )
  
  legend_left <- 35
  legend_right <- 685
  legend_width <- legend_right - legend_left
  
  # Only the continuous color strip is rasterized.
  # All labels and headings are drawn directly.
  
  grid.raster(
    image = as.raster(
      matrix(palette_colors, nrow = 1)
    ),
    x = unit(legend_left, "native"),
    y = unit(159, "native"),
    width = unit(legend_width, "native"),
    height = unit(15, "native"),
    just = c("left", "bottom"),
    interpolate = TRUE
  )
  
  rectangle(
    legend_left,
    159,
    legend_width,
    15,
    fill = NA,
    border = "#A9B6BE",
    weight = 0.65
  )
  
  tick_x <- seq(
    legend_left,
    legend_right,
    length.out = 5
  )
  
  tick_labels <- c(
    "\u221236",
    "\u221218",
    "0",
    "+18",
    "+36"
  )
  
  for (i in seq_along(tick_x)) {
    
    rule(
      tick_x[i], 159,
      tick_x[i], 154,
      color = muted,
      weight = 0.8
    )
    
    label(
      tick_x[i],
      142,
      tick_labels[i],
      size = 15,
      bold = TRUE
    )
    
  }
  
  rectangle(
    735,
    157,
    24,
    19,
    missing_color,
    "#9EAAB2"
  )
  
  label(
    770, 166,
    "No valid comparison",
    size = 15,
    color = muted,
    align = "left"
  )
  
  # ---------------------------------------------------------
  # CITYWIDE STATISTICS
  # ---------------------------------------------------------
  
  rectangle(
    24,
    60,
    912,
    65,
    stat_bg,
    line_color
  )
  
  rule(
    328, 69,
    328, 116
  )
  
  rule(
    632, 69,
    632, 116
  )
  
  label(
    176, 103,
    sprintf(
      "%.2f%% to %.2f%%",
      share_2015,
      share_2025
    ),
    size = 23,
    bold = TRUE
  )
  
  label(
    176, 76,
    "Citywide share aged 65+",
    size = 15,
    color = muted
  )
  
  label(
    480, 103,
    sprintf(
      "%+.2f pp",
      citywide_change
    ),
    size = 25,
    bold = TRUE,
    color = orange
  )
  
  label(
    480, 76,
    "Citywide change, 2015 to 2025",
    size = 15,
    color = muted
  )
  
  label(
    784, 103,
    paste0(valid_n, " / 92"),
    size = 25,
    bold = TRUE,
    color = blue
  )
  
  label(
    784, 76,
    "Neighborhoods compared",
    size = 15,
    color = muted
  )
  
  # ---------------------------------------------------------
  # SOURCES AND INTERPRETATION
  # ---------------------------------------------------------
  
  label(
    24, 39,
    paste(
      "Sources: CBS demographic statistics, 2015 and 2025.",
      "CBS neighborhood boundaries, 2025."
    ),
    size = 14,
    color = muted,
    align = "left"
  )
  
  label(
    24, 17,
    paste(
      "The dashed box shows the area in panel B.",
      "Citywide changes use rounded CBS counts before percentage rounding."
    ),
    size = 14,
    color = muted,
    align = "left"
  )
  
  invisible(NULL)
  
}

# 07 | EXPORT SINGLE-PAGE PNG -------------------------------

export_map <- function() {
  
  temporary_file <- tempfile(
    pattern = "map02_validation_",
    tmpdir = dirname(output_file),
    fileext = ".png"
  )
  
  on.exit(
    unlink(temporary_file),
    add = TRUE
  )
  
  cat("\n=== EXPORTING MAP-02 ===\n")
  
  grDevices::quartz(
    type = "png",
    file = temporary_file,
    width = 16,
    height = 10,
    dpi = 300,
    pointsize = 12,
    family = "Arial",
    antialias = TRUE,
    bg = "white"
  )
  
  export_device <- grDevices::dev.cur()
  
  tryCatch(
    {
      grid.newpage()
      draw_publication_map()
    },
    finally = {
      grDevices::dev.off(which = export_device)
    }
  )
  
  stopifnot(
    file.exists(temporary_file),
    file.info(temporary_file)$size > 0
  )
  
  # ---------------------------------------------------------
  # Validate the actual exported PNG.
  # terra is used for inspection only.
  # ---------------------------------------------------------
  
  image_check <- suppressWarnings(
    terra::rast(temporary_file)
  )
  
  stopifnot(
    ncol(image_check) == 4800L,
    nrow(image_check) == 3000L,
    terra::nlyr(image_check) >= 3L
  )
  
  inspect_region <- function(
    start_row,
    number_rows,
    start_col,
    number_cols
  ) {
    
    pixels <- terra::values(
      image_check[[1:3]],
      row = start_row,
      nrows = number_rows,
      col = start_col,
      ncols = number_cols,
      mat = TRUE
    )
    
    c(
      blue = sum(
        pixels[, 3] - pixels[, 1] > 18,
        na.rm = TRUE
      ),
      orange = sum(
        pixels[, 1] - pixels[, 3] > 18,
        na.rm = TRUE
      ),
      dark = sum(
        pixels[, 1] < 150 &
          pixels[, 2] < 150 &
          pixels[, 3] < 150,
        na.rm = TRUE
      )
    )
    
  }
  
  municipality_check <- inspect_region(
    700, 1200, 140, 2650
  )
  
  core_check <- inspect_region(
    700, 1200, 2950, 1700
  )
  
  title_check <- inspect_region(
    40, 350, 150, 4500
  )
  
  footer_check <- inspect_region(
    2720, 260, 100, 4600
  )
  
  cat("\n=== EXPORTED IMAGE VALIDATION ===\n")
  
  cat("Width:", ncol(image_check), "pixels\n")
  cat("Height:", nrow(image_check), "pixels\n")
  
  cat(
    "Municipality blue pixels:",
    municipality_check["blue"], "\n"
  )
  
  cat(
    "Municipality orange pixels:",
    municipality_check["orange"], "\n"
  )
  
  cat(
    "Urban-core blue pixels:",
    core_check["blue"], "\n"
  )
  
  cat(
    "Urban-core orange pixels:",
    core_check["orange"], "\n"
  )
  
  cat(
    "Title-region dark pixels:",
    title_check["dark"], "\n"
  )
  
  cat(
    "Footer-region dark pixels:",
    footer_check["dark"], "\n"
  )
  
  if (
    municipality_check["blue"] < 1000 ||
    municipality_check["orange"] < 1000 ||
    core_check["blue"] < 1000 ||
    core_check["orange"] < 1000 ||
    title_check["dark"] < 1000 ||
    footer_check["dark"] < 1000
  ) {
    
    stop(
      "Export validation failed. ",
      "Existing MAP-02 PNG preserved."
    )
    
  }
  
  rm(image_check)
  
  if (!file.rename(temporary_file, output_file)) {
    stop("Could not replace existing MAP-02 PNG.")
  }
  
  cat("Municipality panel: PASS\n")
  cat("Urban-core panel: PASS\n")
  cat("Title presence: PASS\n")
  cat("Footer presence: PASS\n")
  cat("Validated PNG saved: YES\n")
  
}

export_map()

# 08 | DIRECT RSTUDIO DISPLAY -------------------------------

cat("\n=== DISPLAYING MAP-02 ===\n")

# Draw the map directly using grid graphics.
# Recalculate typography when the display is resized.
# Do not display a downsampled PNG through terra.

grid.newpage()

grid.record(
  paint(),
  list(paint = draw_publication_map)
)

# 09 | FINAL VALIDATION --------------------------------------

cat("\n========== MAP-02 FINAL VALIDATION ==========\n")

cat("Neighborhoods:", nrow(neighborhoods), "\n")
cat("Valid comparisons:", valid_n, "\n")
cat("Unavailable comparisons:", missing_n, "\n")

cat(
  "2015 share aged 65+:",
  round(share_2015, 2), "%\n"
)

cat(
  "2025 share aged 65+:",
  round(share_2025, 2), "%\n"
)

cat(
  "Change:",
  round(citywide_change, 2),
  "percentage points\n"
)

cat("Color scale: -36 to +36 percentage points\n")
cat("Resolution: 4800 x 3000 pixels\n")
cat("Export DPI: 300\n")
cat("Typography: DIRECT GRID RENDERING\n")
cat("Raster preview resampling: DISABLED\n")

cat(
  "PNG size (MB):",
  round(file.info(output_file)$size / 1024^2, 2),
  "\n"
)

cat("PNG:", output_file, "\n")
cat("Summary table: UNCHANGED\n")
cat("Other visualizations modified: NONE\n")
cat("Source datasets modified: NONE\n")
cat("Downloads: NONE\n")

cat("\n========== SCRIPT 17 COMPLETE ==========\n")

# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 27 — FLOOD COVERAGE AND NEWER CONSTRUCTION MAP
# FINAL VISUAL REVISION
# ============================================================
#
# Changes:
# - Much lighter neutral fill for neighborhoods without data
# - Larger panel titles and main title
# - Preserves original data, palettes and statistics
#
# Outputs:
# outputs/maps/MAP-05_flood_coverage_new_construction.png
# outputs/tables/27_neighborhood_flood_construction.csv
# logs/27_flood_coverage_new_construction.txt
#
# No downloads. Base R graphics + Quartz.
# ============================================================

cat("\n=== SCRIPT 27 START ===\n")

# 01 | PROJECT -----------------------------------------------

root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

stopifnot(
  basename(root) ==
    "Building Into Risk in Rotterdam | GIS + R"
)

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Package sf is required.")
}

input_file <- file.path(
  root,
  "data/processed/rotterdam_flood_demographic_analysis.gpkg"
)

cohort_file <- file.path(
  root,
  "outputs/tables/26_neighborhood_construction_flood_comparison.csv"
)

output_png <- file.path(
  root,
  "outputs/maps/MAP-05_flood_coverage_new_construction.png"
)

output_csv <- file.path(
  root,
  "outputs/tables/27_neighborhood_flood_construction.csv"
)

output_log <- file.path(
  root,
  "logs/27_flood_coverage_new_construction.txt"
)

stopifnot(
  file.exists(input_file),
  file.exists(cohort_file)
)

# 02 | LOAD DATA ---------------------------------------------

cat("\n=== LOADING NEIGHBORHOOD DATA ===\n")

neighborhoods <- sf::st_read(
  input_file,
  layer = "rotterdam_flood_demographic_analysis",
  quiet = TRUE
)

cohorts <- read.csv(
  cohort_file,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

stopifnot(
  nrow(neighborhoods) == 92L,
  nrow(cohorts) == 92L,
  sf::st_crs(neighborhoods)$epsg == 28992,
  !anyDuplicated(neighborhoods$buurtcode),
  !anyDuplicated(cohorts$buurtcode)
)

required_fields <- c(
  "positive_depth_share_pct",
  "residential_buildings",
  "positive_depth_buildings"
)

if (!all(required_fields %in% names(neighborhoods))) {
  stop("Script 25 output is missing required fields.")
}

if (!all(
  c("n_pre2000", "n_2000_2014", "n_2015plus") %in%
  names(cohorts)
)) {
  stop("Script 26 output is missing construction counts.")
}

# 03 | JOIN CONSTRUCTION COHORTS -----------------------------

cat("\n=== JOINING CONSTRUCTION DATA ===\n")

idx <- match(
  as.character(neighborhoods$buurtcode),
  as.character(cohorts$buurtcode)
)

if (anyNA(idx)) {
  stop("Unmatched neighborhood codes.")
}

neighborhoods$n_pre2000 <- cohorts$n_pre2000[idx]
neighborhoods$n_2000_2014 <- cohorts$n_2000_2014[idx]
neighborhoods$n_2015plus <- cohorts$n_2015plus[idx]

neighborhoods$new_construction_share_pct <- ifelse(
  neighborhoods$residential_buildings > 0,
  100 * neighborhoods$n_2015plus /
    neighborhoods$residential_buildings,
  NA_real_
)

stopifnot(
  all(
    neighborhoods$n_pre2000 +
      neighborhoods$n_2000_2014 +
      neighborhoods$n_2015plus ==
      neighborhoods$residential_buildings
  )
)

# 04 | STATISTICAL VALIDATION --------------------------------

cat("\n=== DATA COVERAGE ===\n")

valid_flood <- is.finite(
  neighborhoods$positive_depth_share_pct
)

valid_new <- is.finite(
  neighborhoods$new_construction_share_pct
)

valid_both <- valid_flood & valid_new

cat("Total neighborhoods:", nrow(neighborhoods), "\n")
cat("Valid flood coverage:", sum(valid_flood), "\n")
cat("Valid construction share:", sum(valid_new), "\n")
cat("Valid paired observations:", sum(valid_both), "\n")

if (sum(valid_both) < 60L) {
  stop("Insufficient neighborhoods for comparison.")
}

x <- neighborhoods$new_construction_share_pct[valid_both]
y <- neighborhoods$positive_depth_share_pct[valid_both]

pearson <- cor.test(x, y, method = "pearson")

spearman <- suppressWarnings(
  cor.test(
    x,
    y,
    method = "spearman",
    exact = FALSE
  )
)

cat("\n=== NEIGHBORHOOD CORRELATIONS ===\n")

cat(
  "Pearson r:",
  round(unname(pearson$estimate), 4),
  "\n"
)

cat(
  "Pearson p:",
  signif(pearson$p.value, 4),
  "\n"
)

cat(
  "Spearman rho:",
  round(unname(spearman$estimate), 4),
  "\n"
)

cat(
  "Spearman p:",
  signif(spearman$p.value, 4),
  "\n"
)

# 05 | SAVE TABLE --------------------------------------------

analysis <- sf::st_drop_geometry(neighborhoods)

write.csv(
  analysis,
  output_csv,
  row.names = FALSE
)

# 06 | COLORS ------------------------------------------------

cat("\n=== PREPARING MAP COLORS ===\n")

ink <- "#243746"
muted <- "#52636F"
boundary <- "#FFFFFF"

# Very pale warm neutral for neighborhoods with no
# residential buildings in the analytical dataset.

missing_col <- "#F7F4EF"

flood_palette <- grDevices::colorRampPalette(
  c(
    "#FFF1E7",
    "#F2B486",
    "#D66B42",
    "#A33C24"
  )
)(100)

construction_palette <- grDevices::colorRampPalette(
  c(
    "#EAF4F7",
    "#9DC6D7",
    "#397C9E",
    "#174D6D"
  )
)(100)

get_colors <- function(values, palette) {
  
  result <- rep(missing_col, length(values))
  
  valid <- is.finite(values)
  
  index <- floor(
    pmin(
      100,
      pmax(0, values[valid])
    )
  ) + 1L
  
  index <- pmin(index, 100L)
  
  result[valid] <- palette[index]
  
  result
}

flood_colors <- get_colors(
  neighborhoods$positive_depth_share_pct,
  flood_palette
)

construction_colors <- get_colors(
  neighborhoods$new_construction_share_pct,
  construction_palette
)

# 07 | LEGEND ------------------------------------------------

draw_legend <- function(palette, label) {
  
  par(mar = c(0, 0, 0, 0))
  
  plot.new()
  
  plot.window(
    xlim = c(0, 1),
    ylim = c(0, 1)
  )
  
  text(
    0.08, 0.84,
    label,
    adj = c(0, 0.5),
    font = 2,
    cex = 1.02,
    col = ink
  )
  
  for (i in seq_len(100)) {
    
    x1 <- 0.08 + (i - 1) * 0.84 / 100
    x2 <- 0.08 + i * 0.84 / 100
    
    rect(
      x1, 0.40,
      x2, 0.62,
      col = palette[i],
      border = NA
    )
  }
  
  for (v in seq(0, 100, 25)) {
    
    text(
      0.08 + v / 100 * 0.84,
      0.25,
      paste0(v, "%"),
      cex = 0.88,
      col = muted
    )
  }
}

# 08 | MAP PANELS --------------------------------------------

draw_map_panel <- function(colors, title_text) {
  
  par(mar = c(0.4, 0.5, 3.1, 0.5))
  
  plot(
    sf::st_geometry(neighborhoods),
    col = colors,
    border = boundary,
    lwd = 0.55,
    axes = FALSE,
    main = "",
    asp = 1
  )
  
  title(
    main = title_text,
    font.main = 2,
    cex.main = 1.32,
    col.main = ink,
    line = 1.55
  )
}

# 09 | COMPLETE MAP LAYOUT -----------------------------------

draw_figure <- function() {
  
  old_par <- par(no.readonly = TRUE)
  
  on.exit({
    layout(1)
    par(old_par)
  }, add = TRUE)
  
  layout(
    matrix(
      c(
        1, 2,
        3, 4,
        5, 5
      ),
      nrow = 3,
      byrow = TRUE
    ),
    widths = c(1, 1),
    heights = c(5, 1.0, 1.1)
  )
  
  draw_map_panel(
    flood_colors,
    "A  |  Positive Flood-Depth Coverage"
  )
  
  draw_map_panel(
    construction_colors,
    "B  |  Residential Construction, 2015+"
  )
  
  draw_legend(
    flood_palette,
    "Buildings with positive modeled depth"
  )
  
  draw_legend(
    construction_palette,
    "Buildings constructed in 2015 or later"
  )
  
  # Shared footer.
  
  par(mar = c(0, 1.5, 0, 1.5))
  
  plot.new()
  
  plot.window(
    xlim = c(0, 1),
    ylim = c(0, 1)
  )
  
  text(
    0, 0.83,
    "Rotterdam | Neighborhood Flood Coverage and Recent Construction",
    adj = c(0, 0.5),
    cex = 1.45,
    font = 2,
    col = ink
  )
  
  text(
    0, 0.52,
    paste0(
      "Valid paired neighborhoods: ",
      sum(valid_both),
      "  |  Pearson r = ",
      sprintf("%.2f", unname(pearson$estimate)),
      "  |  Spearman rho = ",
      sprintf("%.2f", unname(spearman$estimate))
    ),
    adj = c(0, 0.5),
    cex = 1.00,
    col = ink
  )
  
  text(
    0, 0.27,
    paste(
      "Positive flood-depth coverage uses all residential buildings.",
      "NoData is not assumed to mean zero flooding."
    ),
    adj = c(0, 0.5),
    cex = 0.88,
    col = muted
  )
  
  text(
    0, 0.07,
    paste(
      "Sources: BAG, CBS, Climate Impact Atlas / LIWO",
      "| Scenario: kleine kans",
      "| Pale neutral: no residential buildings"
    ),
    adj = c(0, 0.5),
    cex = 0.78,
    col = muted
  )
}

# 10 | DISPLAY AND SAVE --------------------------------------

cat("\n=== DISPLAYING MAP-05 ===\n")

draw_figure()

cat("\n=== SAVING MAP-05 ===\n")

grDevices::quartz(
  type = "png",
  file = output_png,
  width = 14,
  height = 9.5,
  dpi = 300,
  bg = "white"
)

tryCatch(
  draw_figure(),
  finally = grDevices::dev.off()
)

# 11 | LOG ---------------------------------------------------

writeLines(
  c(
    "SCRIPT 27 — FLOOD COVERAGE AND NEW CONSTRUCTION",
    paste("Date:", Sys.Date()),
    paste("Neighborhoods:", nrow(neighborhoods)),
    paste("Valid paired:", sum(valid_both)),
    paste(
      "Pearson r:",
      round(unname(pearson$estimate), 5)
    ),
    paste(
      "Pearson p:",
      signif(pearson$p.value, 5)
    ),
    paste(
      "Spearman rho:",
      round(unname(spearman$estimate), 5)
    ),
    paste(
      "Spearman p:",
      signif(spearman$p.value, 5)
    ),
    "NoData semantics: NOT VERIFIED",
    "Pale neutral: neighborhoods with no residential buildings.",
    "Results are descriptive, not causal.",
    paste("Map:", output_png),
    paste("Table:", output_csv)
  ),
  output_log
)

# 12 | VALIDATION --------------------------------------------

stopifnot(
  file.exists(output_png),
  file.exists(output_csv),
  nrow(neighborhoods) == 92L
)

cat("\n=== SCRIPT 27 VALIDATION ===\n")

cat("Neighborhoods:", nrow(neighborhoods), "\n")
cat("Valid comparisons:", sum(valid_both), "\n")

cat(
  "Pearson r:",
  round(unname(pearson$estimate), 4),
  "\n"
)

cat(
  "Spearman rho:",
  round(unname(spearman$estimate), 4),
  "\n"
)

cat(
  "PNG size (MB):",
  round(file.info(output_png)$size / 1024^2, 2),
  "\n"
)

cat("RStudio Plots pane: DISPLAY REQUESTED\n")
cat("Downloads: NONE\n")

cat("\n=== SCRIPT 27 COMPLETE ===\n")

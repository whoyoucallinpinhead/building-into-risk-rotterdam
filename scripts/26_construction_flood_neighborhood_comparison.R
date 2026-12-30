
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 26 — CONSTRUCTION COHORTS WITHIN NEIGHBORHOODS
# ============================================================
#
# Compares pre-2000 and 2015+ residential buildings
# within the same Rotterdam neighborhoods.
#
# Uses positive flood-depth observations / all buildings.
# NoData is NOT interpreted as zero depth.
#
# Outputs:
# outputs/figures/FIG-04_new_vs_old_construction_flood_coverage.png
# outputs/tables/26_neighborhood_construction_flood_comparison.csv
# logs/26_construction_flood_comparison.txt
#
# No downloads. Base R graphics + Quartz.
# ============================================================

cat("\n=== SCRIPT 26 START ===\n")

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

building_file <- file.path(
  root,
  "data/processed/rotterdam_residential_flood_exposure.gpkg"
)

neighborhood_file <- file.path(
  root,
  "data/processed/rotterdam_buurten_2025.gpkg"
)

output_csv <- file.path(
  root,
  "outputs/tables/26_neighborhood_construction_flood_comparison.csv"
)

output_png <- file.path(
  root,
  "outputs/figures/FIG-04_new_vs_old_construction_flood_coverage.png"
)

output_log <- file.path(
  root,
  "logs/26_construction_flood_comparison.txt"
)

stopifnot(
  file.exists(building_file),
  file.exists(neighborhood_file)
)

# 02 | READ DATA ---------------------------------------------

cat("\n=== LOADING DATA ===\n")

buildings <- sf::st_read(
  building_file,
  layer = "rotterdam_residential_flood_exposure",
  quiet = TRUE
)

neighborhoods <- sf::st_read(
  neighborhood_file,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

stopifnot(
  nrow(buildings) == 119117L,
  nrow(neighborhoods) == 92L,
  sf::st_crs(buildings)$epsg == 28992,
  sf::st_crs(neighborhoods)$epsg == 28992,
  !anyDuplicated(buildings$bag_id),
  !anyDuplicated(neighborhoods$buurtcode)
)

# 03 | VALIDATE COHORTS AND FLOOD OBSERVATIONS ---------------

cat("\n=== VALIDATING INPUTS ===\n")

years <- as.integer(as.character(buildings$bouwjaar))

if (anyNA(years)) {
  stop("Missing construction years.")
}

cohort <- ifelse(
  years < 2000,
  "Pre-2000",
  ifelse(years <= 2014, "2000-2014", "2015+")
)

cohort_levels <- c(
  "Pre-2000",
  "2000-2014",
  "2015+"
)

stopifnot(
  identical(
    as.integer(
      table(factor(cohort, levels = cohort_levels))
    ),
    c(101215L, 11150L, 6752L)
  )
)

depth <- as.numeric(buildings$flood_depth_raw)

positive <- !is.na(depth) & depth > 0
zero <- !is.na(depth) & depth == 0
nodata <- is.na(depth)

stopifnot(
  sum(positive) == 12018L,
  sum(zero) == 0L,
  sum(nodata) == 107099L
)

cat("Buildings:", nrow(buildings), "\n")
cat("Positive depth:", sum(positive), "\n")
cat("NoData:", sum(nodata), "\n")

# 04 | MATCH NEIGHBORHOODS -----------------------------------

cat("\n=== MATCHING NEIGHBORHOODS ===\n")

matches <- sf::st_intersects(
  buildings,
  neighborhoods
)

match_lengths <- lengths(matches)

if (any(match_lengths > 1L)) {
  stop("Multiple neighborhood matches detected.")
}

matched <- which(match_lengths == 1L)

neighborhood_index <- rep(
  NA_integer_,
  nrow(buildings)
)

neighborhood_index[matched] <- vapply(
  matches[matched],
  function(x) x[1],
  integer(1)
)

stopifnot(
  length(matched) == 119112L,
  sum(is.na(neighborhood_index)) == 5L
)

cat("Matched buildings:", length(matched), "\n")
cat("Unmatched buildings:", sum(is.na(neighborhood_index)), "\n")

# 05 | AGGREGATE BY NEIGHBORHOOD AND COHORT -------------------

cat("\n=== AGGREGATING COHORTS ===\n")

records <- data.frame(
  buurtcode = as.character(
    neighborhoods$buurtcode[neighborhood_index[matched]]
  ),
  construction_cohort = cohort[matched],
  positive = as.integer(positive[matched]),
  zero = as.integer(zero[matched]),
  nodata = as.integer(nodata[matched]),
  stringsAsFactors = FALSE
)

counts <- aggregate(
  cbind(
    total = rep(1L, nrow(records)),
    positive = records$positive,
    zero = records$zero,
    nodata = records$nodata
  ),
  by = list(
    buurtcode = records$buurtcode,
    construction_cohort = records$construction_cohort
  ),
  FUN = sum
)

# Complete the neighborhood x cohort grid, including
# neighborhoods where a cohort has no buildings.

grid <- expand.grid(
  buurtcode = as.character(neighborhoods$buurtcode),
  construction_cohort = cohort_levels,
  stringsAsFactors = FALSE
)

counts <- merge(
  grid,
  counts,
  by = c("buurtcode", "construction_cohort"),
  all.x = TRUE,
  sort = FALSE
)

for (field in c("total", "positive", "zero", "nodata")) {
  counts[[field]][is.na(counts[[field]])] <- 0L
}

stopifnot(
  nrow(counts) == 92L * 3L,
  sum(counts$total) == 119112L,
  sum(counts$positive) ==
    sum(positive[matched]),
  all(
    counts$total ==
      counts$positive + counts$zero + counts$nodata
  )
)

counts$positive_share_pct <- ifelse(
  counts$total > 0,
  100 * counts$positive / counts$total,
  NA_real_
)

# 06 | CREATE WIDE NEIGHBORHOOD TABLE ------------------------

cat("\n=== BUILDING COMPARISON TABLE ===\n")

result <- data.frame(
  buurtcode = as.character(neighborhoods$buurtcode),
  buurtnaam = as.character(neighborhoods$buurtnaam),
  stringsAsFactors = FALSE
)

cohort_suffixes <- c(
  "pre2000",
  "2000_2014",
  "2015plus"
)

for (k in seq_along(cohort_levels)) {
  
  label <- cohort_levels[k]
  suffix <- cohort_suffixes[k]
  
  sub <- counts[
    counts$construction_cohort == label,
  ]
  
  idx <- match(result$buurtcode, sub$buurtcode)
  
  if (anyNA(idx)) {
    stop("Missing neighborhood in completed cohort grid.")
  }
  
  result[[paste0("n_", suffix)]] <- sub$total[idx]
  
  result[[paste0("positive_", suffix)]] <-
    sub$positive[idx]
  
  result[[paste0("zero_", suffix)]] <-
    sub$zero[idx]
  
  result[[paste0("nodata_", suffix)]] <-
    sub$nodata[idx]
  
  result[[paste0("positive_pct_", suffix)]] <-
    sub$positive_share_pct[idx]
}

result$positive_pct_difference_new_minus_old <-
  result$positive_pct_2015plus -
  result$positive_pct_pre2000

# Minimum 10 buildings per cohort in each neighborhood.

minimum_buildings <- 10L

result$eligible_comparison <-
  result$n_pre2000 >= minimum_buildings &
  result$n_2015plus >= minimum_buildings &
  is.finite(result$positive_pct_pre2000) &
  is.finite(result$positive_pct_2015plus)

result$positive_pct_difference_new_minus_old[
  !result$eligible_comparison
] <- NA_real_

write.csv(
  result,
  output_csv,
  row.names = FALSE
)

# 07 | WITHIN-NEIGHBORHOOD COMPARISON -------------------------

cat("\n=== WITHIN-NEIGHBORHOOD RESULTS ===\n")

eligible <- result[result$eligible_comparison, ]

cat("Total neighborhoods:", nrow(result), "\n")
cat(
  "Eligible paired neighborhoods:",
  nrow(eligible),
  "\n"
)

if (nrow(eligible) < 10L) {
  stop("Fewer than 10 eligible paired neighborhoods.")
}

differences <-
  eligible$positive_pct_difference_new_minus_old

n_higher <- sum(differences > 0)
n_lower <- sum(differences < 0)
n_equal <- sum(differences == 0)

mean_difference <- mean(differences)
median_difference <- median(differences)

cat(
  "Newer cohort higher:",
  n_higher,
  "\n"
)

cat(
  "Older cohort higher:",
  n_lower,
  "\n"
)

cat(
  "Equal positive-depth shares:",
  n_equal,
  "\n"
)

cat(
  "Mean paired difference (pp):",
  round(mean_difference, 3),
  "\n"
)

cat(
  "Median paired difference (pp):",
  round(median_difference, 3),
  "\n"
)

# Descriptive paired comparison; exploratory p-value.

paired_test <- suppressWarnings(
  wilcox.test(
    eligible$positive_pct_2015plus,
    eligible$positive_pct_pre2000,
    paired = TRUE,
    exact = FALSE,
    conf.int = FALSE
  )
)

cat(
  "Paired Wilcoxon p:",
  signif(paired_test$p.value, 4),
  "\n"
)

# 08 | FIG-04 ------------------------------------------------

cat("\n=== CREATING FIG-04 ===\n")

ink <- "#243746"
muted <- "#52636F"
blue <- "#397C9E"
orange <- "#D66B42"
grid_col <- "#E7ECEF"

x <- eligible$positive_pct_pre2000
y <- eligible$positive_pct_2015plus

# Both axes share the same range so the equality
# line has a direct visual interpretation.

axis_max <- max(
  c(x, y, 10),
  na.rm = TRUE
)

axis_max <- min(
  100,
  ceiling(axis_max / 10) * 10
)

draw_figure <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  
  par(
    mfrow = c(1, 1),
    mar = c(5.2, 5.5, 4.5, 2),
    oma = c(2, 0, 1, 0),
    pty = "m",
    bg = "white",
    family = "sans"
  )
  
  plot(
    x,
    y,
    type = "n",
    xlim = c(0, axis_max),
    ylim = c(0, axis_max),
    xlab = "Pre-2000 buildings with positive depth (%)",
    ylab = "2015+ buildings with positive depth (%)",
    las = 1,
    col.axis = muted,
    col.lab = ink,
    cex.lab = 0.95,
    cex.axis = 0.85,
    main = ""
  )
  
  grid(
    col = grid_col,
    lty = 1,
    lwd = 0.8
  )
  
  # Equality line: y = x
  
  abline(
    a = 0,
    b = 1,
    col = "#82919A",
    lwd = 2,
    lty = 2
  )
  
  # Points above line: newer cohort has higher share.
  # Points below line: older cohort has higher share.
  
  point_colors <- ifelse(
    y > x,
    orange,
    blue
  )
  
  points(
    x,
    y,
    pch = 21,
    bg = point_colors,
    col = "white",
    lwd = 0.8,
    cex = 1.35
  )
  
  title(
    main = "Newer Construction and Modeled Flood-Depth Coverage",
    font.main = 2,
    cex.main = 1.08,
    col.main = ink,
    line = 2.5
  )
  
  mtext(
    paste0(
      "Within-neighborhood comparison | ",
      nrow(eligible),
      " Rotterdam neighborhoods"
    ),
    side = 3,
    line = 0.85,
    cex = 0.86,
    col = muted
  )
  
  legend(
    "topleft",
    legend = c(
      "Higher share among 2015+ buildings",
      "Higher or equal share among pre-2000 buildings",
      "Equal shares (dashed line)"
    ),
    pch = c(21, 21, NA),
    pt.bg = c(orange, blue, NA),
    col = c("white", "white", "#82919A"),
    lty = c(NA, NA, 2),
    lwd = c(NA, NA, 2),
    bty = "n",
    cex = 0.78,
    pt.cex = 1.2,
    text.col = ink
  )
  
  mtext(
    paste0(
      "Median paired difference (2015+ minus pre-2000): ",
      sprintf("%+.2f", median_difference),
      " percentage points"
    ),
    side = 1,
    outer = TRUE,
    line = 0.35,
    cex = 0.82,
    col = ink
  )
  
  mtext(
    paste(
      "At least 10 buildings per cohort per neighborhood.",
      "NoData is not classified as zero flood depth."
    ),
    side = 1,
    outer = TRUE,
    line = 1.15,
    cex = 0.72,
    col = muted
  )
}

# Draw in RStudio Plots pane.

draw_figure()

# Save using the working native macOS device.

grDevices::quartz(
  type = "png",
  file = output_png,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

tryCatch(
  draw_figure(),
  finally = grDevices::dev.off()
)

# 09 | LOG AND VALIDATION ------------------------------------

writeLines(
  c(
    "SCRIPT 26 — CONSTRUCTION COHORTS WITHIN NEIGHBORHOODS",
    paste("Date:", Sys.Date()),
    paste("Residential buildings:", nrow(buildings)),
    paste("Matched buildings:", length(matched)),
    paste("Unmatched buildings:", sum(is.na(neighborhood_index))),
    paste("Neighborhoods:", nrow(result)),
    paste("Minimum buildings per cohort:", minimum_buildings),
    paste("Eligible paired neighborhoods:", nrow(eligible)),
    paste("Newer higher:", n_higher),
    paste("Older higher:", n_lower),
    paste("Equal:", n_equal),
    paste("Mean paired difference (pp):", mean_difference),
    paste("Median paired difference (pp):", median_difference),
    paste("Paired Wilcoxon p:", paired_test$p.value),
    "NoData semantics: NOT VERIFIED",
    "Associations are descriptive, not causal.",
    paste("Figure:", output_png),
    paste("Table:", output_csv)
  ),
  output_log
)

stopifnot(
  file.exists(output_png),
  file.exists(output_csv),
  nrow(result) == 92L
)

cat("\n=== SCRIPT 26 VALIDATION ===\n")

cat("Neighborhoods:", nrow(result), "\n")
cat("Eligible paired comparisons:", nrow(eligible), "\n")
cat("Newer cohort higher:", n_higher, "\n")
cat("Older cohort higher:", n_lower, "\n")
cat("Equal:", n_equal, "\n")

cat(
  "Median difference (pp):",
  round(median_difference, 3),
  "\n"
)

cat(
  "Figure size (MB):",
  round(file.info(output_png)$size / 1024^2, 2),
  "\n"
)

cat("RStudio Plots pane: DISPLAY REQUESTED\n")
cat("Downloads: NONE\n")

cat("\n=== SCRIPT 26 COMPLETE ===\n")

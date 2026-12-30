
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 25 — FLOOD EXPOSURE AND POPULATION AGING
# ============================================================
#
# Outputs:
# data/processed/rotterdam_flood_demographic_analysis.gpkg
# outputs/tables/25_flood_demographic_analysis.csv
# outputs/figures/FIG-03_flood_exposure_vs_population_aging.png
# logs/25_flood_demographic_analysis.txt
#
# No downloads. Existing validated data only.
# ============================================================

cat("\n=== SCRIPT 25 START ===\n")

# 01 | PROJECT AND PACKAGES ----------------------------------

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

# 02 | INPUT AND OUTPUT PATHS --------------------------------

exposure_file <- file.path(
  root,
  "data/processed/rotterdam_residential_flood_exposure.gpkg"
)

demographic_file <- file.path(
  root,
  "data/processed/rotterdam_demographic_change_2015_2025.gpkg"
)

output_gpkg <- file.path(
  root,
  "data/processed/rotterdam_flood_demographic_analysis.gpkg"
)

output_csv <- file.path(
  root,
  "outputs/tables/25_flood_demographic_analysis.csv"
)

output_png <- file.path(
  root,
  "outputs/figures/FIG-03_flood_exposure_vs_population_aging.png"
)

output_log <- file.path(
  root,
  "logs/25_flood_demographic_analysis.txt"
)

stopifnot(
  file.exists(exposure_file),
  file.exists(demographic_file)
)

# 03 | READ SPATIAL DATA -------------------------------------

cat("\n=== LOADING SPATIAL DATA ===\n")

buildings <- sf::st_read(
  exposure_file,
  layer = "rotterdam_residential_flood_exposure",
  quiet = TRUE
)

neighborhoods <- sf::st_read(
  demographic_file,
  layer = "rotterdam_demographic_change_2015_2025",
  quiet = TRUE
)

stopifnot(
  nrow(buildings) == 119117L,
  nrow(neighborhoods) == 92L,
  sf::st_crs(buildings)$epsg == 28992,
  sf::st_crs(neighborhoods)$epsg == 28992
)

if (anyDuplicated(buildings$bag_id)) {
  stop("Duplicate building IDs.")
}

# 04 | DETECT REQUIRED FIELDS --------------------------------

cat("\n=== CHECKING REQUIRED FIELDS ===\n")

find_field <- function(data, candidates, label) {
  
  match <- candidates[candidates %in% names(data)]
  
  if (length(match) == 0L) {
    stop(
      "Cannot identify ", label,
      ". Available columns: ",
      paste(names(data), collapse = ", ")
    )
  }
  
  match[1]
}

buurt_field <- find_field(
  neighborhoods,
  c("buurtcode", "BU_CODE", "bu_code"),
  "neighborhood code"
)

name_field <- find_field(
  neighborhoods,
  c("buurtnaam", "BU_NAAM", "bu_naam"),
  "neighborhood name"
)

# Reconstruct age-65+ share change from validated
# 2015/2025 values when possible.

aging_field <- intersect(
  c(
    "aging_change_pp",
    "age65_share_change_pp",
    "age65plus_share_change_pp",
    "change_age65_share_pp",
    "share65_change_pp",
    "pct65_change_pp"
  ),
  names(neighborhoods)
)

if (length(aging_field) > 0L) {
  
  aging_change <- as.numeric(
    neighborhoods[[aging_field[1]]]
  )
  
  cat("Aging field:", aging_field[1], "\n")
  
} else {
  
  old_share_field <- find_field(
    neighborhoods,
    c(
      "age65_share_2015",
      "share65_2015",
      "pct65_2015",
      "age65plus_pct_2015"
    ),
    "2015 age-65+ share"
  )
  
  new_share_field <- find_field(
    neighborhoods,
    c(
      "age65_share_2025",
      "share65_2025",
      "pct65_2025",
      "age65plus_pct_2025"
    ),
    "2025 age-65+ share"
  )
  
  aging_change <-
    as.numeric(neighborhoods[[new_share_field]]) -
    as.numeric(neighborhoods[[old_share_field]])
  
  cat(
    "Aging fields:",
    old_share_field,
    "and",
    new_share_field,
    "\n"
  )
}

neighborhoods$aging_change_pp <- aging_change

# 05 | ASSIGN BUILDINGS TO NEIGHBORHOODS ---------------------

cat("\n=== LINKING BUILDINGS TO NEIGHBORHOODS ===\n")

matches <- sf::st_intersects(
  buildings,
  neighborhoods
)

match_count <- lengths(matches)

if (any(match_count > 1L)) {
  stop("Some building points intersect multiple neighborhoods.")
}

assigned_index <- rep(
  NA_integer_,
  nrow(buildings)
)

one_match <- which(match_count == 1L)

assigned_index[one_match] <- vapply(
  matches[one_match],
  function(x) x[1],
  integer(1)
)

cat("Matched buildings:", length(one_match), "\n")
cat(
  "Unmatched buildings:",
  sum(is.na(assigned_index)),
  "\n"
)

if (sum(is.na(assigned_index)) > 10L) {
  stop("Unexpectedly many unmatched buildings.")
}

# 06 | AGGREGATE FLOOD OBSERVATIONS --------------------------

cat("\n=== AGGREGATING FLOOD OBSERVATIONS ===\n")

depth <- as.numeric(buildings$flood_depth_raw)

positive <- !is.na(depth) & depth > 0
zero <- !is.na(depth) & depth == 0
nodata <- is.na(depth)

stopifnot(
  sum(positive) == 12018L,
  sum(zero) == 0L,
  sum(nodata) == 107099L
)

nhood_count <- nrow(neighborhoods)

totals <- integer(nhood_count)
positive_counts <- integer(nhood_count)
zero_counts <- integer(nhood_count)
nodata_counts <- integer(nhood_count)

for (i in one_match) {
  
  j <- assigned_index[i]
  
  totals[j] <- totals[j] + 1L
  
  if (positive[i]) {
    positive_counts[j] <- positive_counts[j] + 1L
  } else if (zero[i]) {
    zero_counts[j] <- zero_counts[j] + 1L
  } else {
    nodata_counts[j] <- nodata_counts[j] + 1L
  }
}

stopifnot(
  all(
    totals ==
      positive_counts +
      zero_counts +
      nodata_counts
  )
)

neighborhoods$residential_buildings <- totals
neighborhoods$positive_depth_buildings <- positive_counts
neighborhoods$recorded_zero_buildings <- zero_counts
neighborhoods$nodata_buildings <- nodata_counts

neighborhoods$positive_depth_share_pct <- ifelse(
  totals > 0,
  100 * positive_counts / totals,
  NA_real_
)

neighborhoods$nodata_share_pct <- ifelse(
  totals > 0,
  100 * nodata_counts / totals,
  NA_real_
)

cat(
  "Neighborhoods with residential buildings:",
  sum(totals > 0),
  "\n"
)

cat(
  "Positive-depth buildings assigned:",
  sum(positive_counts),
  "\n"
)

cat(
  "Unassigned positive-depth buildings:",
  sum(positive & is.na(assigned_index)),
  "\n"
)

# 07 | ANALYSIS SAMPLE ---------------------------------------

cat("\n=== ANALYSIS SAMPLE ===\n")

valid <- is.finite(
  neighborhoods$aging_change_pp
) &
  is.finite(
    neighborhoods$positive_depth_share_pct
  ) &
  neighborhoods$residential_buildings > 0

cat("Neighborhoods total:", nhood_count, "\n")
cat(
  "Neighborhoods with valid aging and exposure:",
  sum(valid),
  "\n"
)

if (sum(valid) < 60L) {
  stop("Insufficient neighborhoods for analysis.")
}

analysis <- sf::st_drop_geometry(neighborhoods)

x <- analysis$aging_change_pp[valid]
y <- analysis$positive_depth_share_pct[valid]

pearson <- cor.test(
  x,
  y,
  method = "pearson"
)

spearman <- suppressWarnings(
  cor.test(
    x,
    y,
    method = "spearman",
    exact = FALSE
  )
)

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

# 08 | SAVE DATA ---------------------------------------------

cat("\n=== SAVING ANALYSIS DATA ===\n")

write.csv(
  analysis,
  output_csv,
  row.names = FALSE
)

temp_gpkg <- file.path(
  dirname(output_gpkg),
  "25_flood_demographic_analysis_temp.gpkg"
)

if (file.exists(temp_gpkg)) {
  unlink(temp_gpkg)
}

sf::st_write(
  neighborhoods,
  temp_gpkg,
  layer = "rotterdam_flood_demographic_analysis",
  driver = "GPKG",
  quiet = TRUE
)

check <- sf::st_read(
  temp_gpkg,
  layer = "rotterdam_flood_demographic_analysis",
  quiet = TRUE
)

stopifnot(nrow(check) == 92L)

rm(check)

if (file.exists(output_gpkg)) {
  unlink(output_gpkg)
}

if (!file.rename(temp_gpkg, output_gpkg)) {
  stop("Could not finalize neighborhood GeoPackage.")
}

# 09 | FIG-03 — SCATTERPLOT ----------------------------------

cat("\n=== CREATING FIG-03 ===\n")

ink <- "#243746"
muted <- "#52636F"
blue <- "#397C9E"
orange <- "#D66B42"

draw_figure <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  
  par(
    mfrow = c(1, 1),
    mar = c(5.8, 5.5, 4.6, 1.6),
    oma = c(2.5, 0, 1.5, 0),
    bg = "white",
    family = "sans"
  )
  
  plot(
    x,
    y,
    pch = 21,
    bg = blue,
    col = "white",
    cex = 1.25,
    lwd = 0.8,
    xlab = "Change in population aged 65+ (percentage points)",
    ylab = "Buildings with positive flood depth (%)",
    main = "",
    las = 1,
    col.axis = muted,
    col.lab = ink,
    cex.lab = 0.95,
    cex.axis = 0.85
  )
  
  grid(
    col = "#E7ECEF",
    lty = 1,
    lwd = 0.8
  )
  
  points(
    x,
    y,
    pch = 21,
    bg = blue,
    col = "white",
    cex = 1.25,
    lwd = 0.8
  )
  
  model <- lm(y ~ x)
  
  abline(
    model,
    col = orange,
    lwd = 2.6
  )
  
  abline(
    v = 0,
    col = "#87949C",
    lty = 2,
    lwd = 1.1
  )
  
  title(
    main = "Population Aging and Modeled Flood-Depth Coverage",
    cex.main = 1.12,
    font.main = 2,
    col.main = ink,
    line = 2.4
  )
  
  mtext(
    "Rotterdam neighborhoods | Change in age-65+ share, 2015–2025",
    side = 3,
    line = 0.9,
    cex = 0.86,
    col = muted
  )
  
  legend(
    "topright",
    legend = c(
      paste0(
        "Pearson r = ",
        sprintf("%.2f", unname(pearson$estimate))
      ),
      paste0(
        "Spearman rho = ",
        sprintf("%.2f", unname(spearman$estimate))
      ),
      paste0("Neighborhoods = ", sum(valid))
    ),
    bty = "n",
    text.col = ink,
    cex = 0.85
  )
  
  mtext(
    paste(
      "Each point represents one neighborhood.",
      "NoData is not treated as zero flood depth."
    ),
    side = 1,
    outer = TRUE,
    line = 0.6,
    cex = 0.80,
    col = muted
  )
  
  mtext(
    "Sources: CBS, BAG, Climate Impact Atlas / LIWO.",
    side = 1,
    outer = TRUE,
    line = 1.5,
    cex = 0.75,
    col = muted
  )
}

draw_figure()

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

# 10 | LOG ---------------------------------------------------

writeLines(
  c(
    "SCRIPT 25 — FLOOD EXPOSURE AND POPULATION AGING",
    paste("Date:", Sys.Date()),
    paste("Residential buildings:", nrow(buildings)),
    paste("Neighborhoods:", nhood_count),
    paste("Valid analysis neighborhoods:", sum(valid)),
    paste(
      "Pearson r:",
      round(unname(pearson$estimate), 5)
    ),
    paste("Pearson p:", signif(pearson$p.value, 5)),
    paste(
      "Spearman rho:",
      round(unname(spearman$estimate), 5)
    ),
    paste("Spearman p:", signif(spearman$p.value, 5)),
    "NoData is not assumed to be zero exposure.",
    "Neighborhood associations are not causal.",
    paste("Figure:", output_png),
    paste("GeoPackage:", output_gpkg),
    paste("CSV:", output_csv)
  ),
  output_log
)

# 11 | VALIDATION --------------------------------------------

stopifnot(
  file.exists(output_png),
  file.exists(output_gpkg),
  file.exists(output_csv)
)

cat("\n=== SCRIPT 25 VALIDATION ===\n")

cat("Neighborhoods:", nhood_count, "\n")
cat("Valid comparisons:", sum(valid), "\n")
cat("Positive-depth buildings:", sum(positive), "\n")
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

cat("\n=== SCRIPT 25 COMPLETE ===\n")


# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 17 — POPULATION AGING MAP
# macOS QUARTZ GRAPHICS VERSION
# ============================================================

cat("\n=== SCRIPT 17 START ===\n")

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

input_file <- file.path(
  root,
  "data", "processed",
  "rotterdam_demographic_change_2015_2025.gpkg"
)

output_file <- file.path(
  root,
  "outputs", "maps",
  "MAP-02_rotterdam_population_aging.png"
)

table_file <- file.path(
  root,
  "outputs", "tables",
  "MAP-02_population_aging_summary.csv"
)

stopifnot(
  file.exists(input_file),
  dir.exists(dirname(output_file)),
  dir.exists(dirname(table_file))
)

# 02 | LOAD DATA ---------------------------------------------

cat("\n=== LOADING VALIDATED DATA ===\n")

neighborhoods <- sf::st_read(
  input_file,
  layer = "rotterdam_demographic_change_2015_2025",
  quiet = TRUE
)

stopifnot(
  nrow(neighborhoods) == 92L,
  sf::st_crs(neighborhoods)$epsg == 28992
)

# 03 | IDENTIFY AGING FIELD ----------------------------------

available <- names(neighborhoods)

candidates <- c(
  "aging_change_pp",
  "age65_share_change_pp",
  "age_65_share_change_pp",
  "share_65_plus_change_pp",
  "change_age65_share_pp",
  "change_65_plus_share_pp",
  "delta_age65_share_pp",
  "age65_pct_point_change",
  "age65_share_pp_change",
  "share_65plus_change_pp",
  "change_share_65_plus_pp",
  "age65plus_share_change_pp",
  "age_65_plus_share_change_pp",
  "share65plus_change_pp"
)

matched <- match(
  tolower(candidates),
  tolower(available)
)

matched <- matched[!is.na(matched)]

if (length(matched) > 0L) {
  
  aging_field <- available[matched[1]]
  
} else {
  
  normalized <- tolower(
    gsub("[^a-z0-9]", "", available)
  )
  
  possible <- available[
    grepl(
      "age65|65plus|share65|aging|ageing",
      normalized
    ) &
      grepl(
        "change|delta|diff",
        normalized
      ) &
      grepl(
        "pp|percentagepoint|pctpoint",
        normalized
      )
  ]
  
  if (length(possible) != 1L) {
    stop(
      "Cannot uniquely identify aging-share change.",
      "\nFields:\n",
      paste(available, collapse = "\n")
    )
  }
  
  aging_field <- possible
}

values <- suppressWarnings(
  as.numeric(neighborhoods[[aging_field]])
)

valid_n <- sum(!is.na(values))
missing_n <- sum(is.na(values))

cat("\n=== AGING DATA COVERAGE ===\n")

cat("Neighborhoods:", nrow(neighborhoods), "\n")
cat("Valid comparisons:", valid_n, "\n")
cat("Unavailable:", missing_n, "\n")

if (valid_n != 85L || missing_n != 7L) {
  stop("Unexpected aging data coverage.")
}

# 04 | SUMMARY TABLE -----------------------------------------

summary_data <- sf::st_drop_geometry(neighborhoods)

summary_data$map02_aging_change_pp <- values

write.csv(
  summary_data,
  table_file,
  row.names = FALSE
)

# 05 | COLORS ------------------------------------------------

scale_limit <- max(
  1,
  ceiling(max(abs(values), na.rm = TRUE))
)

palette_colors <- grDevices::colorRampPalette(
  c(
    "#397C9E",
    "#F5F6F8",
    "#D66B42"
  )
)(201)

color_index <- round(
  (values + scale_limit) /
    (2 * scale_limit) * 200
) + 1

color_index <- pmax(
  1,
  pmin(201, color_index)
)

fill_colors <- rep(
  "#C9CDD1",
  length(values)
)

fill_colors[!is.na(values)] <-
  palette_colors[
    color_index[!is.na(values)]
  ]

cat("\n=== AGING CHANGE DISTRIBUTION ===\n")

cat(
  "Minimum (pp):",
  round(min(values, na.rm = TRUE), 2),
  "\n"
)

cat(
  "Maximum (pp):",
  round(max(values, na.rm = TRUE), 2),
  "\n"
)

cat(
  "Scale:",
  -scale_limit,
  "to",
  scale_limit,
  "pp\n"
)

# 06 | MAP FUNCTION ------------------------------------------

draw_map <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  
  layout(
    matrix(c(1, 2, 3, 3), nrow = 2, byrow = TRUE),
    widths = c(4.6, 1.2),
    heights = c(5.5, 1.1)
  )
  
  # MAP -----------------------------------------------------
  
  par(
    mar = c(1.5, 1.5, 5.5, 0.5)
  )
  
  plot(
    sf::st_geometry(neighborhoods),
    col = fill_colors,
    border = "#FFFFFF",
    lwd = 0.45,
    axes = FALSE,
    asp = 1,
    main = ""
  )
  
  title(
    main = "Where Is Rotterdam's Population Aging?",
    cex.main = 1.25,
    font.main = 2,
    col.main = "#243746",
    line = 3.5
  )
  
  mtext(
    "Change in neighborhood share aged 65+ | 2015–2025",
    side = 3,
    line = 1.5,
    cex = 0.85,
    col = "#52636F"
  )
  
  # LEGEND --------------------------------------------------
  
  par(
    mar = c(3.5, 0.5, 5.5, 1.5)
  )
  
  plot.new()
  
  plot.window(
    xlim = c(0, 1),
    ylim = c(0, 1)
  )
  
  text(
    0, 0.91,
    "Change in 65+ share",
    adj = c(0, 0.5),
    font = 2,
    cex = 0.85,
    col = "#34444F"
  )
  
  text(
    0, 0.85,
    "Percentage points",
    adj = c(0, 0.5),
    cex = 0.75,
    col = "#52636F"
  )
  
  legend_bottom <- 0.18
  legend_top <- 0.77
  
  for (i in seq_len(201)) {
    
    y0 <- legend_bottom +
      (i - 1) / 201 *
      (legend_top - legend_bottom)
    
    y1 <- legend_bottom +
      i / 201 *
      (legend_top - legend_bottom)
    
    rect(
      0.08, y0,
      0.31, y1,
      col = palette_colors[i],
      border = NA
    )
  }
  
  rect(
    0.08,
    legend_bottom,
    0.31,
    legend_top,
    border = "#B8C1C8",
    lwd = 0.6
  )
  
  legend_ticks <- c(
    -scale_limit,
    -scale_limit / 2,
    0,
    scale_limit / 2,
    scale_limit
  )
  
  for (tick in legend_ticks) {
    
    yy <- legend_bottom +
      (tick + scale_limit) /
      (2 * scale_limit) *
      (legend_top - legend_bottom)
    
    tick_label <- if (tick > 0) {
      paste0("+", format(tick, trim = TRUE))
    } else {
      format(tick, trim = TRUE)
    }
    
    text(
      0.39,
      yy,
      tick_label,
      adj = c(0, 0.5),
      cex = 0.75,
      col = "#34444F"
    )
  }
  
  rect(
    0.08, 0.07,
    0.23, 0.11,
    col = "#C9CDD1",
    border = NA
  )
  
  text(
    0.3, 0.09,
    "No valid comparison",
    adj = c(0, 0.5),
    cex = 0.68,
    col = "#52636F"
  )
  
  # FOOTER --------------------------------------------------
  
  par(mar = c(0, 1.5, 0, 1.5))
  
  plot.new()
  
  text(
    0, 0.75,
    paste(
      "Source: CBS demographic time series",
      "(2015–2025), harmonized to 2025",
      "neighborhood boundaries; CBS geography 2025."
    ),
    adj = c(0, 0.5),
    cex = 0.78,
    col = "#52636F"
  )
  
  text(
    0, 0.48,
    paste(
      "85 of 92 neighborhoods have valid",
      "paired comparisons. Missing neighborhoods",
      "shown in gray."
    ),
    adj = c(0, 0.5),
    cex = 0.76,
    col = "#52636F"
  )
  
  text(
    0, 0.21,
    paste(
      "CBS counts are rounded.",
      "Changes are descriptive and do not",
      "establish causation."
    ),
    adj = c(0, 0.5),
    cex = 0.76,
    col = "#52636F"
  )
  
  par(mar = c(0, 0, 0, 0))
  plot.new()
}

# 07 | DISPLAY IN RSTUDIO ------------------------------------

cat("\n=== DISPLAYING MAP-02 ===\n")

draw_map()

# 08 | SAVE WITH NATIVE MACOS QUARTZ -------------------------

cat("\n=== SAVING MAP-02 WITH QUARTZ ===\n")

# Quartz is the native macOS graphics engine.
# It does not require the missing Cairo/X11 DLLs.

grDevices::quartz(
  type = "png",
  file = output_file,
  width = 12,
  height = 9,
  dpi = 300,
  bg = "white"
)

tryCatch(
  {
    draw_map()
  },
  finally = {
    grDevices::dev.off()
  }
)

# 09 | FINAL VALIDATION --------------------------------------

if (!file.exists(output_file)) {
  stop("MAP-02 PNG was not created.")
}

if (file.info(output_file)$size <= 0) {
  stop("MAP-02 PNG is empty.")
}

cat("\n=== MAP-02 VALIDATION ===\n")

cat("Neighborhoods mapped:", nrow(neighborhoods), "\n")
cat("Valid comparisons:", valid_n, "\n")
cat("Unavailable:", missing_n, "\n")

cat(
  "PNG:",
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
cat("Source datasets: UNCHANGED\n")

cat("\n=== SCRIPT 17 COMPLETE ===\n")

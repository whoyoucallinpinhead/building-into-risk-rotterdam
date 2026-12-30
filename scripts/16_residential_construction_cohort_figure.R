
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 16 — RESIDENTIAL CONSTRUCTION COHORT FIGURE
# ============================================================
#
# FIG-01: Composition of Rotterdam's currently in-use
# residential building stock by construction period.
#
# Input:
# outputs/tables/MAP-01_construction_cohort_counts.csv
#
# Output:
# outputs/figures/FIG-01_residential_construction_cohorts.png
#
# Display: RStudio Plots pane
# No downloads. No spatial processing.
# ============================================================

cat("\n=== SCRIPT 16 START ===\n")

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

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("Package 'ggplot2' is required.")
}

library(ggplot2)

input_file <- file.path(
  root,
  "outputs",
  "tables",
  "MAP-01_construction_cohort_counts.csv"
)

output_dir <- file.path(
  root,
  "outputs",
  "figures"
)

output_file <- file.path(
  output_dir,
  "FIG-01_residential_construction_cohorts.png"
)

stopifnot(
  file.exists(input_file),
  dir.exists(output_dir)
)

# 02 | READ AND VALIDATE COUNTS ------------------------------

cohorts <- read.csv(
  input_file,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

required <- c(
  "construction_cohort",
  "buildings",
  "share_pct"
)

if (!all(required %in% names(cohorts))) {
  stop("Required cohort summary fields are missing.")
}

expected <- c(
  "Before 2000",
  "2000–2014",
  "2015 onward"
)

if (
  nrow(cohorts) != 3L ||
  anyDuplicated(cohorts$construction_cohort) ||
  !setequal(cohorts$construction_cohort, expected)
) {
  stop("Unexpected construction cohort categories.")
}

cohorts <- cohorts[
  match(expected, cohorts$construction_cohort),
  ,
  drop = FALSE
]

if (
  anyNA(cohorts$buildings) ||
  any(cohorts$buildings < 0) ||
  any(cohorts$buildings != floor(cohorts$buildings))
) {
  stop("Invalid construction cohort counts.")
}

total <- sum(cohorts$buildings)

if (total != 119117L) {
  stop(
    "Expected 119117 residential buildings; found ",
    total
  )
}

cohorts$share_pct <- 100 * cohorts$buildings / total

cohorts$label <- sprintf(
  "%s  |  %.1f%%",
  format(
    cohorts$buildings,
    big.mark = ",",
    scientific = FALSE,
    trim = TRUE
  ),
  cohorts$share_pct
)

# Reverse factor order so the oldest cohort appears
# at the top of the horizontal chart.

cohorts$construction_cohort <- factor(
  cohorts$construction_cohort,
  levels = rev(expected)
)

cat("\n=== FIG-01 DATA ===\n")

print(
  data.frame(
    construction_cohort = as.character(
      cohorts$construction_cohort
    ),
    buildings = cohorts$buildings,
    share_pct = round(cohorts$share_pct, 2)
  ),
  row.names = FALSE
)

# 03 | DESIGN ------------------------------------------------

cohort_colors <- c(
  "Before 2000" = "#B7C4CA",
  "2000–2014" = "#397C9E",
  "2015 onward" = "#E58A42"
)

x_max <- max(cohorts$buildings) * 1.28

fig_01 <- ggplot(
  cohorts,
  aes(
    x = construction_cohort,
    y = buildings,
    fill = construction_cohort
  )
) +
  
  geom_col(
    width = 0.58,
    show.legend = FALSE
  ) +
  
  geom_text(
    aes(label = label),
    hjust = -0.12,
    size = 4.5,
    fontface = "bold",
    color = "#243746",
    family = "Arial"
  ) +
  
  scale_fill_manual(
    values = cohort_colors
  ) +
  
  scale_y_continuous(
    limits = c(0, x_max),
    breaks = seq(0, 100000, by = 25000),
    labels = function(x) {
      format(
        x,
        big.mark = ",",
        scientific = FALSE,
        trim = TRUE
      )
    },
    expand = expansion(mult = c(0, 0))
  ) +
  
  coord_flip(clip = "off") +
  
  labs(
    title = "When Was Rotterdam's Residential Stock Built?",
    subtitle = paste0(
      format(total, big.mark = ","),
      " currently in-use residential buildings",
      " | BAG construction cohorts"
    ),
    x = NULL,
    y = "Number of residential buildings",
    caption = paste(
      "Source: BAG/PDOK; processed Rotterdam",
      "residential building inventory.",
      "\nCounts describe surviving buildings",
      "currently in use, not annual construction",
      "activity or the number of dwellings.",
      "\nMixed-use buildings with a registered",
      "residential function are included."
    )
  ) +
  
  theme_minimal(
    base_family = "Arial",
    base_size = 12
  ) +
  
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_line(
      color = "#E8ECEF",
      linewidth = 0.35
    ),
    
    axis.text.y = element_text(
      size = 12,
      face = "bold",
      color = "#34444F"
    ),
    
    axis.text.x = element_text(
      size = 10,
      color = "#687780"
    ),
    
    axis.title.x = element_text(
      size = 10,
      color = "#52636F",
      margin = margin(t = 12)
    ),
    
    plot.title = element_text(
      size = 20,
      face = "bold",
      color = "#243746",
      margin = margin(b = 8)
    ),
    
    plot.subtitle = element_text(
      size = 11,
      color = "#52636F",
      margin = margin(b = 22)
    ),
    
    plot.caption = element_text(
      size = 9,
      color = "#687780",
      hjust = 0,
      lineheight = 1.3,
      margin = margin(t = 22)
    ),
    
    plot.margin = margin(
      22, 38, 20, 26
    )
  )

# 04 | DISPLAY AND SAVE --------------------------------------

cat("\n=== DISPLAYING FIG-01 ===\n")

print(fig_01)

ggsave(
  filename = output_file,
  plot = fig_01,
  width = 11,
  height = 6.5,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 05 | FINAL VALIDATION --------------------------------------

if (!file.exists(output_file)) {
  stop("FIG-01 PNG was not created.")
}

cat("\n=== FIG-01 VALIDATION ===\n")

cat("Total residential buildings:", total, "\n")
cat("Construction cohorts:", nrow(cohorts), "\n")

cat(
  "Cohort shares sum to:",
  round(sum(cohorts$share_pct), 4),
  "%\n"
)

cat(
  "Figure saved:",
  normalizePath(output_file, winslash = "/"),
  "\n"
)

cat(
  "PNG size (MB):",
  round(file.info(output_file)$size / 1024^2, 2),
  "\n"
)

cat("RStudio Plots pane: DISPLAY REQUESTED\n")
cat("Downloads: NONE\n")
cat("Source datasets: UNCHANGED\n")

cat("\n=== SCRIPT 16 COMPLETE ===\n")

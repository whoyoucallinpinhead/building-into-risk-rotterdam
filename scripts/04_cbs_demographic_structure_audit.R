
# ============================================================
# BUILDING INTO RISK IN ROTTERDAM | GIS + R
# SCRIPT 04 — CBS DEMOGRAPHIC STRUCTURE AUDIT
# ============================================================
#
# PURPOSE
# Inspect the official CBS demographic workbook.
# Identify its actual headers, region identifiers,
# demographic variables and year structure.
#
# No demographic calculations.
# No maps or plots.
# No assumptions about column positions.
# ============================================================

cat("\n=== SCRIPT 04 START ===\n")

# ------------------------------------------------------------
# 01 | PROJECT AND INPUT VALIDATION
# ------------------------------------------------------------

project_name <- "Building Into Risk in Rotterdam | GIS + R"

project_root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

if (basename(project_root) != project_name) {
  stop(
    "Incorrect RStudio project: ",
    basename(project_root)
  )
}

workbook <- file.path(
  project_root,
  "data/raw/cbs",
  "Tijdreeks_wijken_en_buurten_demografie.xlsx"
)

geography <- file.path(
  project_root,
  "data/processed",
  "rotterdam_buurten_2025.gpkg"
)

logs_dir <- file.path(project_root, "logs")

if (!file.exists(workbook)) {
  stop("Demographic workbook not found.")
}

if (!file.exists(geography)) {
  stop("Validated Rotterdam geography not found.")
}

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Package readxl is required.")
}

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Package sf is required.")
}

cat("Project: PASS\n")
cat("Demographic workbook: PASS\n")
cat("Rotterdam geography: PASS\n")

# ------------------------------------------------------------
# 02 | VERIFY GEOGRAPHIC IDENTIFIERS
# ------------------------------------------------------------

rotterdam <- sf::st_read(
  geography,
  layer = "rotterdam_buurten_2025",
  quiet = TRUE
)

required_fields <- c(
  "buurtcode",
  "buurtnaam",
  "gemeentecode"
)

if (!all(required_fields %in% names(rotterdam))) {
  stop("Expected geographic identifiers missing.")
}

geo_codes <- as.character(rotterdam$buurtcode)

if (anyNA(geo_codes) ||
    anyDuplicated(geo_codes) > 0L ||
    !all(grepl("^BU0599", geo_codes))) {
  stop("Geographic identifier audit failed.")
}

cat("\n=== GEOGRAPHIC REFERENCE ===\n")
cat("Rotterdam neighborhoods:", nrow(rotterdam), "\n")
cat("Unique codes:", length(unique(geo_codes)), "\n")
cat("Example codes:\n")
print(utils::head(geo_codes, 10))

# ------------------------------------------------------------
# 03 | WORKBOOK STRUCTURE
# ------------------------------------------------------------

sheets <- readxl::excel_sheets(workbook)

if (!"REGIOTABEL_STATLINE" %in% sheets) {
  stop("Expected CBS data sheet not found.")
}

cat("\n=== WORKBOOK STRUCTURE ===\n")
cat("Workbook bytes:", file.size(workbook), "\n")
cat("Sheets:\n")
print(sheets)

# ------------------------------------------------------------
# 04 | READ FIRST 35 PHYSICAL ROWS
# ------------------------------------------------------------

# Read without treating the first row as column names.
# Preserve the original physical row positions.

header_raw <- readxl::read_excel(
  workbook,
  sheet = "REGIOTABEL_STATLINE",
  col_names = FALSE,
  n_max = 35,
  col_types = "text",
  .name_repair = "minimal"
)

header_matrix <- as.data.frame(
  header_raw,
  stringsAsFactors = FALSE
)

names(header_matrix) <- paste0(
  "column_",
  seq_len(ncol(header_matrix))
)

header_matrix$excel_row <- seq_len(
  nrow(header_matrix)
)

header_matrix <- header_matrix[
  ,
  c("excel_row", paste0(
    "column_", seq_len(ncol(header_raw))
  ))
]

write.csv(
  header_matrix,
  file.path(
    logs_dir,
    "04_demographic_header_rows.csv"
  ),
  row.names = FALSE,
  na = ""
)

cat("\n=== HEADER STRUCTURE ===\n")
cat("Columns detected:", ncol(header_raw), "\n")
cat("Physical rows inspected:", nrow(header_raw), "\n")

# Print nonempty values in the first 15 rows.
# Preserve original column positions.

for (r in seq_len(min(15L, nrow(header_raw)))) {
  
  values <- as.character(
    unlist(
      header_raw[r, ],
      use.names = FALSE
    )
  )
  
  present <- which(
    !is.na(values) &
      nzchar(trimws(values))
  )
  
  cat("\nEXCEL ROW", r, "\n")
  
  if (length(present) == 0L) {
    cat("(empty)\n")
  } else {
    
    for (j in present) {
      
      value <- gsub(
        "[\r\n\t]+",
        " ",
        values[j]
      )
      
      cat(
        sprintf(
          "Column %02d: %s\n",
          j,
          substr(value, 1, 130)
        )
      )
    }
  }
}

# ------------------------------------------------------------
# 05 | SEARCH HEADER TEXT FOR TARGET VARIABLES
# ------------------------------------------------------------

target_patterns <- c(
  "bevolking",
  "inwoners",
  "leeftijd",
  "65 jaar",
  "65-jarige",
  "huishoud",
  "regio",
  "buurt",
  "gemeente",
  "jaar",
  "periode"
)

header_text <- as.matrix(
  header_matrix[
    ,
    -1,
    drop = FALSE
  ]
)

matches <- list()
match_index <- 0L

for (r in seq_len(nrow(header_text))) {
  
  for (j in seq_len(ncol(header_text))) {
    
    value <- header_text[r, j]
    
    if (is.na(value) ||
        !nzchar(trimws(value))) {
      next
    }
    
    for (pattern in target_patterns) {
      
      if (grepl(
        pattern,
        value,
        ignore.case = TRUE,
        fixed = TRUE
      )) {
        
        match_index <- match_index + 1L
        
        matches[[match_index]] <- data.frame(
          excel_row = r,
          column = j,
          pattern = pattern,
          text = substr(value, 1, 250),
          stringsAsFactors = FALSE
        )
      }
    }
  }
}

if (length(matches) > 0L) {
  
  header_matches <- do.call(
    rbind,
    matches
  )
  
} else {
  
  header_matches <- data.frame(
    excel_row = integer(),
    column = integer(),
    pattern = character(),
    text = character()
  )
}

write.csv(
  header_matches,
  file.path(
    logs_dir,
    "04_demographic_header_matches.csv"
  ),
  row.names = FALSE
)

cat("\n=== DEMOGRAPHIC HEADER MATCHES ===\n")

if (nrow(header_matches) > 0L) {
  print(
    header_matches,
    row.names = FALSE,
    right = FALSE
  )
} else {
  cat("No target header matches found.\n")
}

# ------------------------------------------------------------
# 06 | INSPECT PHYSICAL ROWS AT DIFFERENT DEPTHS
# ------------------------------------------------------------

# The workbook is large.
# Inspect small windows instead of loading all rows.
#
# read_excel(skip = N) begins at physical row N + 1
# when col_names = FALSE.

sample_starts <- c(
  36L,
  100L,
  1000L,
  10000L
)

sample_records <- list()

cat("\n=== WORKBOOK ROW SAMPLES ===\n")

for (start_row in sample_starts) {
  
  sample_data <- tryCatch(
    suppressMessages(
      readxl::read_excel(
        workbook,
        sheet = "REGIOTABEL_STATLINE",
        skip = start_row - 1L,
        n_max = 5L,
        col_names = FALSE,
        col_types = "text",
        .name_repair = "minimal"
      )
    ),
    error = function(e) {
      cat(
        "Sample error at row",
        start_row,
        ":",
        conditionMessage(e),
        "\n"
      )
      NULL
    }
  )
  
  if (is.null(sample_data) ||
      nrow(sample_data) == 0L) {
    next
  }
  
  for (i in seq_len(nrow(sample_data))) {
    
    values <- as.character(
      unlist(
        sample_data[i, ],
        use.names = FALSE
      )
    )
    
    present <- which(
      !is.na(values) &
        nzchar(trimws(values))
    )
    
    # Show up to the first 12 populated cells.
    shown <- utils::head(present, 12)
    
    cat(
      "\nEXCEL ROW",
      start_row + i - 1L,
      "\n"
    )
    
    for (j in shown) {
      
      cat(
        sprintf(
          "Column %02d: %s\n",
          j,
          substr(values[j], 1, 110)
        )
      )
    }
    
    sample_records[[
      length(sample_records) + 1L
    ]] <- data.frame(
      excel_row = start_row + i - 1L,
      populated_columns = length(present),
      first_values = paste(
        utils::head(
          values[present],
          8
        ),
        collapse = " | "
      ),
      stringsAsFactors = FALSE
    )
  }
}

if (length(sample_records) > 0L) {
  
  sample_audit <- do.call(
    rbind,
    sample_records
  )
  
  write.csv(
    sample_audit,
    file.path(
      logs_dir,
      "04_demographic_row_samples.csv"
    ),
    row.names = FALSE
  )
}

# ------------------------------------------------------------
# 07 | INSPECT DOCUMENTATION SHEET
# ------------------------------------------------------------

cat("\n=== CBS DOCUMENTATION AUDIT ===\n")

if ("Toelichting" %in% sheets) {
  
  notes <- readxl::read_excel(
    workbook,
    sheet = "Toelichting",
    col_names = FALSE,
    n_max = 35,
    col_types = "text",
    .name_repair = "minimal"
  )
  
  note_values <- as.character(
    unlist(notes, use.names = FALSE)
  )
  
  note_values <- note_values[
    !is.na(note_values) &
      nzchar(trimws(note_values))
  ]
  
  cat(
    "Nonempty documentation entries inspected:",
    length(note_values),
    "\n"
  )
  
  for (i in seq_len(
    min(12L, length(note_values))
  )) {
    
    cat(
      "NOTE",
      i,
      ":",
      substr(note_values[i], 1, 250),
      "\n"
    )
  }
  
} else {
  cat("Documentation sheet unavailable.\n")
}

# ------------------------------------------------------------
# 08 | VALIDATION SUMMARY
# ------------------------------------------------------------

cat("\n=== SCRIPT 04 VALIDATION ===\n")

cat("Project: PASS\n")
cat("Rotterdam geographic reference: PASS\n")

cat(
  "Rotterdam neighborhoods:",
  nrow(rotterdam),
  "\n"
)

cat(
  "Workbook columns:",
  ncol(header_raw),
  "\n"
)

cat(
  "Header matches:",
  nrow(header_matches),
  "\n"
)

cat(
  "Workbook row samples:",
  length(sample_records),
  "\n"
)

cat(
  "Historical variable definitions:",
  "PENDING REVIEW\n"
)

cat(
  "2015-2025 coverage:",
  "PENDING REVIEW\n"
)

cat(
  "Demographic extraction:",
  "NOT STARTED\n"
)

cat(
  "Substantive analysis:",
  "NOT STARTED\n"
)

cat("\n=== SCRIPT 04 COMPLETE ===\n")

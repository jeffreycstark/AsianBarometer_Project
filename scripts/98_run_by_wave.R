# ==============================================================================
# 98_run_by_wave.R
# Run analysis separately for each wave and save outputs
# ==============================================================================

cat("\n")
cat("╔═══════════════════════════════════════════════════════════════════╗\n")
cat("║                                                                   ║\n")
cat("║    ASIAN BAROMETER PROJECT - WAVE-BY-WAVE ANALYSIS              ║\n")
cat("║                                                                   ║\n")
cat("╚═══════════════════════════════════════════════════════════════════╝\n\n")

cat("Started at:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n\n")

# Load required packages
library(here)
library(haven)
library(dplyr)
library(purrr)
library(janitor)
library(labelled)
library(readr)
library(knitr)

# Source helper functions
source(here("functions/cleaning_functions.R"))

# Create output directory for reports
dir.create(here("output/reports"), showWarnings = FALSE, recursive = TRUE)

# Define waves to process
waves <- list(
  Wave2 = list(
    path = here("data/raw/Wave2_20250609.sav"),
    name = "Wave 2",
    country_filter = TRUE,
    country_code = 12
  ),
  Wave3 = list(
    path = here("data/raw/ABS3 merge20250609.sav"),
    name = "Wave 3",
    country_filter = TRUE,
    country_code = 12
  ),
  Wave4 = list(
    path = here("data/raw/W4_v15_merged20250609_release.sav"),
    name = "Wave 4",
    country_filter = TRUE,
    country_code = 12
  ),
  Wave6 = list(
    path = here("data/raw/W6_Cambodia_Release_20240819.sav"),
    name = "Wave 6",
    country_filter = FALSE,
    country_code = NULL
  )
)

# Initialize summary report
summary_report <- list()

# ==============================================================================
# PROCESS EACH WAVE
# ==============================================================================

for (wave_id in names(waves)) {

  cat("\n═══════════════════════════════════════════════════════════════════\n")
  cat("PROCESSING:", waves[[wave_id]]$name, "\n")
  cat("═══════════════════════════════════════════════════════════════════\n\n")

  wave_info <- waves[[wave_id]]

  # ---------------------
  # 1. LOAD DATA
  # ---------------------
  cat("1. Loading data...\n")

  if (!file.exists(wave_info$path)) {
    cat("  ✗ ERROR: File not found:", wave_info$path, "\n")
    summary_report[[wave_id]] <- list(status = "FILE NOT FOUND")
    next
  }

  wave_data <- read_sav(wave_info$path) %>%
    janitor::clean_names()

  # Filter by country if needed
  if (wave_info$country_filter) {
    wave_data <- wave_data %>%
      filter(country == wave_info$country_code)
  }

  wave_data <- wave_data %>%
    mutate(wave = wave_id)

  cat("  ✓ Loaded:", nrow(wave_data), "rows,", ncol(wave_data), "columns\n")

  # ---------------------
  # 2. EXPLORE VARIABLES
  # ---------------------
  cat("\n2. Exploring key variables...\n")

  # Check for q92-q95
  key_vars <- c("q92", "q93", "q94", "q95")
  vars_found <- key_vars[key_vars %in% names(wave_data)]
  vars_missing <- key_vars[!(key_vars %in% names(wave_data))]

  cat("  Variables found:", paste(vars_found, collapse = ", "), "\n")
  if (length(vars_missing) > 0) {
    cat("  Variables missing:", paste(vars_missing, collapse = ", "), "\n")
  }

  # ---------------------
  # 3. CLEAN VARIABLES
  # ---------------------
  cat("\n3. Cleaning variables...\n")

  if (length(vars_found) > 0) {
    wave_data_clean <- clean_multiple_vars(
      data = wave_data,
      vars = vars_found,
      suffix = "_clean",
      missing_codes = c(0, 97, 98, 99)
    )
    cat("  ✓ Created", length(vars_found), "cleaned variables\n")
  } else {
    wave_data_clean <- wave_data
    cat("  ⚠ No target variables found to clean\n")
  }

  # ---------------------
  # 4. GENERATE SUMMARY STATISTICS
  # ---------------------
  cat("\n4. Generating summary statistics...\n")

  wave_summary <- list(
    wave_name = wave_info$name,
    n_respondents = nrow(wave_data_clean),
    n_variables = ncol(wave_data_clean),
    variables_found = vars_found,
    variables_missing = vars_missing
  )

  # Get descriptive stats for found variables
  if (length(vars_found) > 0) {
    var_stats <- list()
    for (var in vars_found) {
      clean_var <- paste0(var, "_clean")
      var_stats[[var]] <- list(
        n_valid = sum(!is.na(wave_data_clean[[clean_var]])),
        n_missing = sum(is.na(wave_data_clean[[clean_var]])),
        mean = round(mean(wave_data_clean[[clean_var]], na.rm = TRUE), 2),
        median = median(wave_data_clean[[clean_var]], na.rm = TRUE),
        min = min(wave_data_clean[[clean_var]], na.rm = TRUE),
        max = max(wave_data_clean[[clean_var]], na.rm = TRUE)
      )
    }
    wave_summary$variable_stats <- var_stats
  }

  summary_report[[wave_id]] <- wave_summary

  # ---------------------
  # 5. SAVE PROCESSED DATA
  # ---------------------
  cat("\n5. Saving processed data...\n")

  output_file <- here("data/processed", paste0("cambodia_", tolower(wave_id), "_clean.rds"))
  saveRDS(wave_data_clean, output_file)
  cat("  ✓ Saved:", output_file, "\n")

  cat("\n✓", wave_info$name, "processing complete!\n")
}

# ==============================================================================
# GENERATE SUMMARY REPORT
# ==============================================================================

cat("\n═══════════════════════════════════════════════════════════════════\n")
cat("GENERATING SUMMARY REPORT\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

# Create markdown report
report_lines <- c(
  "# Asian Barometer Cambodia Analysis - Wave-by-Wave Summary",
  "",
  paste("**Generated:**", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  "",
  "---",
  ""
)

for (wave_id in names(summary_report)) {
  wave_sum <- summary_report[[wave_id]]

  if (!is.null(wave_sum$status) && wave_sum$status == "FILE NOT FOUND") {
    report_lines <- c(report_lines,
                      paste("##", wave_id),
                      "",
                      "❌ **Status:** File not found",
                      "",
                      "---",
                      "")
    next
  }

  report_lines <- c(report_lines,
                    paste("##", wave_sum$wave_name),
                    "",
                    paste("- **Respondents:**", wave_sum$n_respondents),
                    paste("- **Total Variables:**", wave_sum$n_variables),
                    "")

  # Variables found
  if (length(wave_sum$variables_found) > 0) {
    report_lines <- c(report_lines,
                      "### ✓ Variables Found and Cleaned",
                      "")
    for (var in wave_sum$variables_found) {
      stats <- wave_sum$variable_stats[[var]]
      report_lines <- c(report_lines,
                        paste("**", var, "**"),
                        paste("- Valid responses:", stats$n_valid),
                        paste("- Missing:", stats$n_missing),
                        paste("- Mean:", stats$mean),
                        paste("- Median:", stats$median),
                        paste("- Range:", stats$min, "-", stats$max),
                        "")
    }
  }

  # Variables missing
  if (length(wave_sum$variables_missing) > 0) {
    report_lines <- c(report_lines,
                      "### ✗ Variables Not Found",
                      "",
                      paste("-", paste(wave_sum$variables_missing, collapse = ", ")),
                      "")
  }

  report_lines <- c(report_lines, "---", "")
}

# Add comparison section
report_lines <- c(report_lines,
                  "## Cross-Wave Comparison",
                  "",
                  "| Wave | Respondents | q92 | q93 | q94 | q95 |",
                  "|------|-------------|-----|-----|-----|-----|")

for (wave_id in names(summary_report)) {
  wave_sum <- summary_report[[wave_id]]
  if (!is.null(wave_sum$status) && wave_sum$status == "FILE NOT FOUND") next

  row <- paste0("| ", wave_sum$wave_name, " | ", wave_sum$n_respondents, " | ")
  for (var in c("q92", "q93", "q94", "q95")) {
    if (var %in% wave_sum$variables_found) {
      row <- paste0(row, "✓ | ")
    } else {
      row <- paste0(row, "✗ | ")
    }
  }
  report_lines <- c(report_lines, row)
}

# Save markdown report
report_file <- here("output/reports/wave_by_wave_summary.md")
writeLines(report_lines, report_file)

cat("✓ Summary report saved:", report_file, "\n\n")

# Also save as text for easy viewing
text_file <- here("output/reports/wave_by_wave_summary.txt")
writeLines(report_lines, text_file)
cat("✓ Text version saved:", text_file, "\n\n")

cat("═══════════════════════════════════════════════════════════════════\n")
cat("WAVE-BY-WAVE ANALYSIS COMPLETE!\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

cat("📁 Output files:\n")
cat("  - Markdown report:", report_file, "\n")
cat("  - Text report:", text_file, "\n")
cat("  - Processed data: data/processed/cambodia_wave*.rds\n\n")

cat("Next steps:\n")
cat("  1. Review the summary report to see which variables exist in each wave\n")
cat("  2. Harmonize variable names across waves if needed\n")
cat("  3. Use individual wave files for wave-specific analysis\n\n")

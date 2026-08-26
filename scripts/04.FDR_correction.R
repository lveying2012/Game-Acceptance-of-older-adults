project_dir <- "/Users/wangping/Desktop/dataAnalysis"
fdr_dir <- file.path(project_dir, "FDR_correction")
scripts_dir <- file.path(project_dir, "scripts")

dir.create(fdr_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(scripts_dir, showWarnings = FALSE, recursive = TRUE)

r_lib <- "/Users/wangping/Documents/Codex/2026-07-09/r-lavaan-amos-r-amos-r/r_libs"
if (dir.exists(r_lib)) .libPaths(c(r_lib, .libPaths()))

required_pkgs <- c("openxlsx", "dplyr")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing required R packages: ", paste(missing_pkgs, collapse = ", "))
}

suppressPackageStartupMessages({
  library(openxlsx)
  library(dplyr)
})

main_direct_file <- file.path(project_dir, "results", "02_pairwise_path_comparisons.xlsx")
main_summary_file <- file.path(project_dir, "results", "analysis_summary.txt")

# Use the existing sensitivity files in this project. These are intentionally
# read-only inputs and are not modified by this script.
sensitivity_direct_file <- file.path(project_dir, "sensitivity_analysis", "02_sensitivity_direct_path_comparisons.xlsx")
sensitivity_summary_file <- file.path(project_dir, "sensitivity_analysis", "sensitivity_summary.txt")

input_files <- c(
  main_direct_file = main_direct_file,
  main_summary_file = main_summary_file,
  sensitivity_direct_file = sensitivity_direct_file,
  sensitivity_summary_file = sensitivity_summary_file
)

missing_inputs <- input_files[!file.exists(input_files)]
if (length(missing_inputs) > 0) {
  stop(
    "Required input file(s) missing:\n",
    paste(sprintf("- %s: %s", names(missing_inputs), missing_inputs), collapse = "\n")
  )
}

main_fdr_file <- file.path(fdr_dir, "02_pairwise_path_comparisons_FDR.xlsx")
sensitivity_fdr_file <- file.path(fdr_dir, "02_sensitivity_direct_path_comparisons_FDR.xlsx")
main_summary_fdr_file <- file.path(fdr_dir, "analysis_summary_with_FDR.txt")
sensitivity_summary_fdr_file <- file.path(fdr_dir, "sensitivity_summary_with_FDR.txt")
overview_file <- file.path(fdr_dir, "FDR_overview.xlsx")

stop_if_output_hits_original <- function(output_file) {
  originals <- normalizePath(input_files, winslash = "/", mustWork = TRUE)
  out_norm <- normalizePath(dirname(output_file), winslash = "/", mustWork = TRUE)
  out_full <- file.path(out_norm, basename(output_file))
  if (out_full %in% originals) {
    stop("Refusing to write over original input file: ", out_full)
  }
}

invisible(lapply(
  c(main_fdr_file, sensitivity_fdr_file, main_summary_fdr_file, sensitivity_summary_fdr_file, overview_file),
  stop_if_output_hits_original
))

has_required_cols <- function(dat) {
  all(c("comparison", "path", "diff_p") %in% names(dat))
}

add_fdr_cols <- function(dat) {
  dat %>%
    group_by(.data$comparison) %>%
    mutate(
      diff_p_FDR_within_comparison = p.adjust(.data$diff_p, method = "BH"),
      sig_uncorrected = !is.na(.data$diff_p) & .data$diff_p < .05,
      sig_FDR_within_comparison = !is.na(.data$diff_p_FDR_within_comparison) &
        .data$diff_p_FDR_within_comparison < .05,
      FDR_interpretation = case_when(
        .data$sig_uncorrected & .data$sig_FDR_within_comparison ~ "FDR_significant",
        .data$sig_uncorrected & !.data$sig_FDR_within_comparison ~ "uncorrected_only_exploratory",
        TRUE ~ "not_significant"
      )
    ) %>%
    ungroup()
}

process_workbook <- function(input_file, output_file) {
  sheets <- getSheetNames(input_file)
  processed <- list()
  fdr_sheets <- character()

  wb <- createWorkbook()
  for (sheet in sheets) {
    dat <- read.xlsx(input_file, sheet = sheet)
    if (has_required_cols(dat)) {
      dat <- add_fdr_cols(dat)
      fdr_sheets <- c(fdr_sheets, sheet)
    }
    processed[[sheet]] <- dat

    safe_sheet <- substr(gsub("[\\[\\]\\*\\?/\\\\:]", "_", sheet), 1, 31)
    addWorksheet(wb, safe_sheet)
    writeData(wb, safe_sheet, dat)
  }

  if (length(fdr_sheets) == 0) {
    stop("No sheet with required columns comparison, path, diff_p found in: ", input_file)
  }

  saveWorkbook(wb, output_file, overwrite = TRUE)
  list(processed = processed, fdr_sheets = fdr_sheets)
}

first_fdr_sheet <- function(processed_result) {
  processed_result$processed[[processed_result$fdr_sheets[1]]]
}

fmt_p <- function(x) {
  ifelse(is.na(x), "NA", sprintf("%.4f", x))
}

path_label <- function(dat) {
  if ("path_source" %in% names(dat)) {
    paste0(dat$path, " (", dat$path_source, ")")
  } else {
    dat$path
  }
}

format_path_lines <- function(dat) {
  if (nrow(dat) == 0) return("None.")
  labels <- path_label(dat)
  sprintf(
    "- %s: raw p = %s, FDR p = %s",
    labels,
    fmt_p(dat$diff_p),
    fmt_p(dat$diff_p_FDR_within_comparison)
  )
}

make_fdr_summary_section <- function(dat, title, method_text) {
  comparisons <- unique(dat$comparison)
  lines <- c("", title, paste(rep("=", nchar(title)), collapse = ""), "", method_text, "")

  for (comp in comparisons) {
    comp_dat <- dat %>% filter(.data$comparison == comp)
    uncorrected <- comp_dat %>% filter(.data$sig_uncorrected)
    fdr_sig <- comp_dat %>% filter(.data$sig_FDR_within_comparison)
    exploratory <- comp_dat %>%
      filter(.data$sig_uncorrected & !.data$sig_FDR_within_comparison)

    lines <- c(
      lines,
      paste0(comp, ":"),
      "",
      "Uncorrected p < .05:",
      format_path_lines(uncorrected),
      "",
      "FDR-significant:",
      format_path_lines(fdr_sig),
      "",
      "Uncorrected-only exploratory trends:",
      format_path_lines(exploratory),
      ""
    )
  }
  lines
}

main_processed <- process_workbook(main_direct_file, main_fdr_file)
sensitivity_processed <- process_workbook(sensitivity_direct_file, sensitivity_fdr_file)

main_all <- first_fdr_sheet(main_processed)
sensitivity_all <- first_fdr_sheet(sensitivity_processed)

main_summary_original <- readLines(main_summary_file, warn = FALSE, encoding = "UTF-8")
main_fdr_section <- make_fdr_summary_section(
  main_all,
  "FDR correction for direct path comparisons",
  "Direct path-difference p values were adjusted using Benjamini-Hochberg FDR correction within each pairwise comparison."
)
writeLines(c(main_summary_original, main_fdr_section), main_summary_fdr_file, useBytes = TRUE)

sensitivity_summary_original <- readLines(sensitivity_summary_file, warn = FALSE, encoding = "UTF-8")
sensitivity_fdr_section <- make_fdr_summary_section(
  sensitivity_all,
  "FDR correction for sensitivity direct path comparisons",
  "Direct path-difference p values in the sensitivity analysis were adjusted using Benjamini-Hochberg FDR correction within each pairwise comparison."
)
writeLines(c(sensitivity_summary_original, sensitivity_fdr_section), sensitivity_summary_fdr_file, useBytes = TRUE)

wb_overview <- createWorkbook()
overview_sheets <- list(
  main_all = main_all,
  main_FDR_significant = main_all %>% filter(.data$sig_FDR_within_comparison),
  main_uncorrected_only = main_all %>%
    filter(.data$sig_uncorrected & !.data$sig_FDR_within_comparison),
  sensitivity_all = sensitivity_all,
  sensitivity_FDR_significant = sensitivity_all %>% filter(.data$sig_FDR_within_comparison),
  sensitivity_uncorrected_only = sensitivity_all %>%
    filter(.data$sig_uncorrected & !.data$sig_FDR_within_comparison)
)

for (sheet in names(overview_sheets)) {
  addWorksheet(wb_overview, sheet)
  writeData(wb_overview, sheet, overview_sheets[[sheet]])
}
saveWorkbook(wb_overview, overview_file, overwrite = TRUE)

message("FDR correction completed. Original result files were not modified. New files were saved to FDR_correction.")

# Re-summarize existing indirect effects by bootstrap CI without rerunning SEM.

project_dir <- "~/Desktop/dataAnalysis"
project_dir <- path.expand(project_dir)
r_lib <- "/Users/wangping/Documents/Codex/2026-07-09/r-lavaan-amos-r-amos-r/r_libs"
if (dir.exists(r_lib)) .libPaths(c(r_lib, .libPaths()))

fallback_dir <- "/Users/wangping/Documents/Codex/2026-07-09/r-lavaan-amos-r-amos-r/outputs/dataAnalysis_continued"
target_results_dir <- file.path(project_dir, "results")
results_dir <- target_results_dir
if (!dir.exists(results_dir) || file.access(results_dir, 2) != 0) {
  results_dir <- file.path(fallback_dir, "results")
}
dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)

required_pkgs <- c("openxlsx", "dplyr", "stringr", "purrr")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) stop("Missing packages: ", paste(missing_pkgs, collapse = ", "))

suppressPackageStartupMessages({
  library(openxlsx)
  library(dplyr)
  library(stringr)
  library(purrr)
})

source_file <- file.path(project_dir, "results", "03_indirect_effects.xlsx")
if (!file.exists(source_file)) stop("Cannot find source file: ", source_file)

pick_col <- function(nms, candidates, required = TRUE) {
  lower <- tolower(nms)
  cand <- tolower(candidates)
  hit <- which(lower %in% cand)
  if (length(hit) > 0) return(nms[hit[1]])
  hit2 <- which(vapply(lower, function(x) any(vapply(cand, function(ca) grepl(ca, x, fixed = TRUE), logical(1))), logical(1)))
  if (length(hit2) > 0) return(nms[hit2[1]])
  if (required) stop("Could not identify required column among: ", paste(candidates, collapse = ", "))
  NA_character_
}

standardize_indirect_sheet <- function(dat, sheet_name) {
  nms <- names(dat)
  est_col <- pick_col(nms, c("estimate", "est"))
  se_col <- pick_col(nms, c("se", "std.error", "stderr"), required = FALSE)
  p_col <- pick_col(nms, c("p", "pvalue", "p.value"))
  lo_col <- pick_col(nms, c("ci_lower", "ci.lower", "boot.ci.lower", "lower", "lci", "ci.l"))
  hi_col <- pick_col(nms, c("ci_upper", "ci.upper", "boot.ci.upper", "upper", "uci", "ci.u"))
  dat %>%
    mutate(
      source_sheet = sheet_name,
      sig_by_p = !is.na(.data[[p_col]]) & .data[[p_col]] < .05,
      sig_by_CI = !is.na(.data[[lo_col]]) & !is.na(.data[[hi_col]]) &
        ((.data[[lo_col]] > 0 & .data[[hi_col]] > 0) |
           (.data[[lo_col]] < 0 & .data[[hi_col]] < 0)),
      significance_pattern = case_when(
        sig_by_p & sig_by_CI ~ "p_and_CI_significant",
        !sig_by_p & sig_by_CI ~ "CI_only",
        sig_by_p & !sig_by_CI ~ "p_only",
        TRUE ~ "not_significant"
      )
    )
}

sheets <- getSheetNames(source_file)
processed <- setNames(lapply(sheets, function(sh) {
  standardize_indirect_sheet(read.xlsx(source_file, sheet = sh), sh)
}), sheets)

all_processed <- bind_rows(processed)
summary_by_CI <- all_processed %>% filter(sig_by_CI)
summary_by_p <- all_processed %>% filter(sig_by_p)
summary_inconsistency <- all_processed %>% filter(significance_pattern %in% c("CI_only", "p_only"))

wb <- createWorkbook()
for (sh in names(processed)) {
  clean_name <- substr(gsub("[\\[\\]\\*\\?/\\\\:]", "_", sh), 1, 31)
  addWorksheet(wb, clean_name)
  writeData(wb, clean_name, processed[[sh]])
}
addWorksheet(wb, "summary_by_CI"); writeData(wb, "summary_by_CI", summary_by_CI)
addWorksheet(wb, "summary_by_p"); writeData(wb, "summary_by_p", summary_by_p)
addWorksheet(wb, "summary_inconsistency"); writeData(wb, "summary_inconsistency", summary_inconsistency)
saveWorkbook(wb, file.path(results_dir, "03_indirect_effects_with_CI_summary.xlsx"), overwrite = TRUE)

fmt_effect <- function(dat) {
  if (nrow(dat) == 0) return("None.")
  dat %>%
    mutate(line = sprintf(
      "%s | %s | %s: estimate = %.4f, CI [%.4f, %.4f], p = %.4f",
      comparison, condition, indirect_path, estimate, CI_lower, CI_upper, p
    )) %>%
    pull(line)
}

lines <- c(
  "Updated indirect effects summary",
  "================================",
  "",
  "This summary uses the existing 03_indirect_effects.xlsx only. No SEM models or bootstraps were rerun.",
  "",
  "Significant by p < .05:",
  fmt_effect(summary_by_p),
  "",
  "Supported by bootstrap 95% CI not containing 0:",
  fmt_effect(summary_by_CI),
  "",
  "CI_only results (p not significant, CI not crossing 0):",
  fmt_effect(summary_inconsistency %>% filter(significance_pattern == "CI_only")),
  "",
  "p_only results (p significant, CI crossing 0):",
  fmt_effect(summary_inconsistency %>% filter(significance_pattern == "p_only")),
  "",
  if (nrow(summary_by_p) == 0 && nrow(summary_by_CI) > 0) {
    "Interpretation: 按 p 值标准没有显著间接效应，但按 bootstrap 95% CI 标准，部分间接效应显示探索性支持。"
  } else {
    "Interpretation: Indirect effects should be interpreted primarily with bootstrap 95% CI. Any inconsistency between p values and CI should be treated as exploratory and interpreted cautiously."
  },
  "Because these are bootstrap-based indirect effects, CI evidence is generally more informative than relying only on p values."
)

writeLines(lines, file.path(results_dir, "indirect_effects_summary_updated.txt"), useBytes = TRUE)
message("Updated indirect-effect summary written to: ", results_dir)

# Sensitivity analysis: full-graph pairwise union models.
# This is not a model-search script. It uses only the full-graph union paths
# specified in the analysis brief and never uses modification indices.
# group.label = c("CG", "EG")

project_dir <- "~/Desktop/dataAnalysis"
project_dir <- path.expand(project_dir)
sensitivity_dir <- file.path(project_dir, "sensitivity_analysis")

results_dir <- file.path(sensitivity_dir, "results")
scripts_dir <- file.path(sensitivity_dir, "scripts")
dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(scripts_dir, showWarnings = FALSE, recursive = TRUE)

r_lib <- "/Users/wangping/Documents/Codex/2026-07-09/r-lavaan-amos-r-amos-r/r_libs"
if (dir.exists(r_lib)) .libPaths(c(r_lib, .libPaths()))

required_pkgs <- c("readxl", "openxlsx", "dplyr", "tidyr", "purrr", "stringr", "tibble", "lavaan")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) stop("Missing packages: ", paste(missing_pkgs, collapse = ", "))

suppressPackageStartupMessages({
  library(readxl)
  library(openxlsx)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(tibble)
  library(lavaan)
})

set.seed(20260709)
options(stringsAsFactors = FALSE)

data_file <- file.path(project_dir, "data.xlsx")
main_direct_file <- file.path(project_dir, "results", "02_pairwise_path_comparisons.xlsx")

acceptance_vars <- c("UB", "ITU", "PU", "PEOU", "PP", "SN", "IMG", "OQ", "RD", "ACC_total")
sem_vars <- c("UB", "ITU", "PU", "PEOU", "PP", "SN", "IMG", "OQ", "RD")
experience_vars <- c(
  "EXP_fun", "EXP_happy", "EXP_no_frustration", "EXP_cognition",
  "EXP_daily", "EXP_health", "EXP_total"
)
all_named_cols <- c("group", "id", acceptance_vars, experience_vars, "discomfort")

clean_numeric <- function(x) {
  if (is.numeric(x)) return(x)
  x <- str_trim(str_replace_all(as.character(x), ",", "."))
  suppressWarnings(as.numeric(x))
}

read_one_sheet <- function(sheet, time_value) {
  raw <- read_excel(data_file, sheet = sheet, skip = 2, col_names = FALSE)
  raw <- raw[, seq_len(min(20, ncol(raw)))]
  names(raw) <- all_named_cols[seq_len(ncol(raw))]
  raw %>%
    mutate(group = as.character(group), id = str_trim(as.character(id)), time = time_value) %>%
    filter(!is.na(id), id != "") %>%
    mutate(across(all_of(c(acceptance_vars, experience_vars)), clean_numeric)) %>%
    select(id, group, time, all_of(acceptance_vars), all_of(experience_vars), discomfort)
}

make_group_simple <- function(x) {
  x_chr <- str_trim(as.character(x))
  case_when(
    str_detect(x_chr, regex("认知|cognitive|\\bCG\\b|cog", ignore_case = TRUE)) ~ "CG",
    str_detect(x_chr, regex("运动|exer|exercise|\\bEG\\b|sport", ignore_case = TRUE)) ~ "EG",
    TRUE ~ NA_character_
  )
}

sheet_names <- excel_sheets(data_file)
pre_sheet <- sheet_names[str_detect(sheet_names, "前|pre")][1]
post_sheet <- sheet_names[str_detect(sheet_names, "后|post")][1]
if (is.na(pre_sheet) || is.na(post_sheet)) stop("Could not identify pre/post sheets.")

pre_df <- read_one_sheet(pre_sheet, "pre")
post_df <- read_one_sheet(post_sheet, "post")

long_df <- bind_rows(pre_df, post_df) %>%
  mutate(group_simple = make_group_simple(group)) %>%
  relocate(group_simple, .after = group)
if (any(is.na(long_df$group_simple))) stop("Some group values could not be mapped to CG/EG.")

wide_df <- long_df %>%
  select(-group) %>%
  pivot_wider(
    id_cols = c(id, group_simple),
    names_from = time,
    values_from = c(all_of(acceptance_vars), all_of(experience_vars), discomfort),
    names_glue = "{.value}_{time}"
  ) %>%
  rename(group = group_simple)

# Data check output.
sheet_n <- tibble(sheet = c(pre_sheet, post_sheet), time = c("pre", "post"), n = c(nrow(pre_df), nrow(post_df)))
group_n <- long_df %>% count(time, group_simple, name = "n")
id_match <- tibble(
  check = c("n_pre_ids", "n_post_ids", "n_common_ids", "pre_only_ids", "post_only_ids"),
  value = c(
    length(unique(pre_df$id)),
    length(unique(post_df$id)),
    length(intersect(unique(pre_df$id), unique(post_df$id))),
    paste(setdiff(unique(pre_df$id), unique(post_df$id)), collapse = ", "),
    paste(setdiff(unique(post_df$id), unique(pre_df$id)), collapse = ", ")
  )
)
missing_main <- long_df %>%
  group_by(time, group_simple) %>%
  summarise(across(all_of(acceptance_vars), ~ sum(is.na(.x)), .names = "missing_{.col}"), .groups = "drop")
range_check <- long_df %>%
  summarise(across(
    all_of(acceptance_vars),
    list(min = ~ min(.x, na.rm = TRUE), max = ~ max(.x, na.rm = TRUE),
         n_out_of_1_7 = ~ sum(!is.na(.x) & (.x < 1 | .x > 7))),
    .names = "{.col}_{.fn}"
  )) %>%
  pivot_longer(everything(), names_to = "variable_stat", values_to = "value")

wb0 <- createWorkbook()
addWorksheet(wb0, "sheet_n"); writeData(wb0, "sheet_n", sheet_n)
addWorksheet(wb0, "group_n"); writeData(wb0, "group_n", group_n)
addWorksheet(wb0, "id_match"); writeData(wb0, "id_match", id_match)
addWorksheet(wb0, "missing_main"); writeData(wb0, "missing_main", missing_main)
addWorksheet(wb0, "range_1_7"); writeData(wb0, "range_1_7", range_check)
saveWorkbook(wb0, file.path(results_dir, "00_sensitivity_data_check.xlsx"), overwrite = TRUE)

path_id <- function(lhs, rhs) paste(rhs, "to", lhs, sep = "_")
path_text <- function(lhs, rhs) paste(rhs, "->", lhs)
has_path <- function(paths, from, to) any(paths$rhs == from & paths$lhs == to)

comparisons <- list(
  CG_pre_vs_CG_post = list(
    type = "longitudinal", group = "CG", condition_1 = "CG_pre", condition_2 = "CG_post",
    paths = tribble(
      ~lhs, ~rhs,
      "UB", "ITU", "ITU", "PU", "UB", "PU", "ITU", "OQ", "ITU", "RD",
      "ITU", "PEOU", "PU", "SN", "PU", "IMG", "PU", "OQ", "PEOU", "PP"
    ),
    main_paths = tribble(
      ~lhs, ~rhs,
      "UB", "ITU", "ITU", "PU", "UB", "PU", "ITU", "OQ", "ITU", "RD",
      "PU", "SN", "PU", "IMG", "PEOU", "PP"
    )
  ),
  EG_pre_vs_EG_post = list(
    type = "longitudinal", group = "EG", condition_1 = "EG_pre", condition_2 = "EG_post",
    paths = tribble(
      ~lhs, ~rhs,
      "UB", "ITU", "ITU", "PU", "ITU", "PEOU", "UB", "IMG", "ITU", "IMG",
      "PU", "OQ", "PU", "RD", "PU", "PEOU", "PEOU", "PP", "PU", "SN"
    ),
    main_paths = tribble(
      ~lhs, ~rhs,
      "UB", "ITU", "ITU", "PU", "ITU", "PEOU", "UB", "IMG", "ITU", "IMG",
      "PU", "OQ", "PU", "RD", "PU", "PEOU", "PEOU", "PP"
    )
  ),
  CG_pre_vs_EG_pre = list(
    type = "multigroup", time = "pre", condition_1 = "CG_pre", condition_2 = "EG_pre",
    paths = tribble(
      ~lhs, ~rhs,
      "UB", "ITU", "ITU", "PU", "ITU", "PEOU", "ITU", "OQ", "PU", "OQ",
      "PU", "PEOU", "PU", "SN", "PU", "IMG", "UB", "IMG", "ITU", "RD",
      "PU", "RD", "PEOU", "PP"
    ),
    main_paths = tribble(
      ~lhs, ~rhs,
      "UB", "ITU", "ITU", "PU", "ITU", "PEOU", "ITU", "OQ", "PU", "OQ",
      "PU", "PEOU", "PU", "SN", "PU", "IMG", "UB", "IMG", "PEOU", "PP"
    )
  ),
  CG_post_vs_EG_post = list(
    type = "multigroup", time = "post", condition_1 = "CG_post", condition_2 = "EG_post",
    paths = tribble(
      ~lhs, ~rhs,
      "UB", "PU", "UB", "ITU", "ITU", "PU", "ITU", "PEOU", "PU", "IMG",
      "ITU", "IMG", "ITU", "RD", "PU", "OQ", "PU", "RD", "PU", "PEOU",
      "PU", "SN", "PEOU", "PP"
    ),
    main_paths = tribble(
      ~lhs, ~rhs,
      "UB", "PU", "UB", "ITU", "ITU", "PU", "ITU", "PEOU", "PU", "IMG",
      "ITU", "IMG", "ITU", "RD", "PU", "OQ", "PU", "RD", "PU", "PEOU",
      "PEOU", "PP"
    )
  )
)

path_source_one <- function(lhs, rhs, main_paths) {
  if (has_path(main_paths, rhs, lhs)) "main_solid_path" else "added_dashed_path"
}

key_indirect_specs <- list(
  c("PU", "ITU", "UB"),
  c("PEOU", "ITU", "UB"),
  c("PP", "PEOU", "ITU"),
  c("PP", "PEOU", "PU"),
  c("OQ", "PU", "ITU"),
  c("RD", "PU", "ITU"),
  c("IMG", "PU", "ITU"),
  c("RD", "ITU", "UB"),
  c("OQ", "ITU", "UB"),
  c("IMG", "ITU", "UB"),
  c("OQ", "PU", "ITU", "UB"),
  c("RD", "PU", "ITU", "UB"),
  c("IMG", "PU", "ITU", "UB"),
  c("PP", "PEOU", "ITU", "UB")
)

valid_indirect_specs <- function(paths) {
  keep <- vapply(key_indirect_specs, function(nodes) {
    all(vapply(seq_len(length(nodes) - 1), function(i) has_path(paths, nodes[i], nodes[i + 1]), logical(1)))
  }, logical(1))
  key_indirect_specs[keep]
}

build_longitudinal_model <- function(paths, indirect = FALSE) {
  lines <- character()
  for (i in seq_len(nrow(paths))) {
    lhs <- paths$lhs[i]; rhs <- paths$rhs[i]; id <- path_id(lhs, rhs)
    lines <- c(lines, sprintf("%s_pre ~ b_%s_pre*%s_pre", lhs, id, rhs))
    lines <- c(lines, sprintf("%s_post ~ b_%s_post*%s_post", lhs, id, rhs))
  }
  lines <- c(lines, sprintf("%s_pre ~~ %s_post", sem_vars, sem_vars))
  if (indirect) {
    for (nodes in valid_indirect_specs(paths)) {
      nm <- paste(nodes, collapse = "_to_")
      pre_fac <- vapply(seq_len(length(nodes) - 1), function(i) paste0("b_", path_id(nodes[i + 1], nodes[i]), "_pre"), character(1))
      post_fac <- vapply(seq_len(length(nodes) - 1), function(i) paste0("b_", path_id(nodes[i + 1], nodes[i]), "_post"), character(1))
      lines <- c(lines, sprintf("ind_%s_pre := %s", nm, paste(pre_fac, collapse = " * ")))
      lines <- c(lines, sprintf("ind_%s_post := %s", nm, paste(post_fac, collapse = " * ")))
      lines <- c(lines, sprintf("diff_ind_%s := ind_%s_pre - ind_%s_post", nm, nm, nm))
    }
  }
  paste(lines, collapse = "\n")
}

build_multigroup_model <- function(paths, indirect = FALSE) {
  lines <- character()
  for (i in seq_len(nrow(paths))) {
    lhs <- paths$lhs[i]; rhs <- paths$rhs[i]; id <- path_id(lhs, rhs)
    lines <- c(lines, sprintf("%s ~ c(b_%s_CG, b_%s_EG)*%s", lhs, id, id, rhs))
  }
  if (indirect) {
    for (nodes in valid_indirect_specs(paths)) {
      nm <- paste(nodes, collapse = "_to_")
      cg_fac <- vapply(seq_len(length(nodes) - 1), function(i) paste0("b_", path_id(nodes[i + 1], nodes[i]), "_CG"), character(1))
      eg_fac <- vapply(seq_len(length(nodes) - 1), function(i) paste0("b_", path_id(nodes[i + 1], nodes[i]), "_EG"), character(1))
      lines <- c(lines, sprintf("ind_%s_CG := %s", nm, paste(cg_fac, collapse = " * ")))
      lines <- c(lines, sprintf("ind_%s_EG := %s", nm, paste(eg_fac, collapse = " * ")))
      lines <- c(lines, sprintf("diff_ind_%s := ind_%s_CG - ind_%s_EG", nm, nm, nm))
    }
  }
  paste(lines, collapse = "\n")
}

fit_one <- function(spec, bootstrap = 0) {
  if (spec$type == "longitudinal") {
    dat <- wide_df %>% filter(group == spec$group)
    model <- build_longitudinal_model(spec$paths, indirect = bootstrap > 0)
    fit <- sem(model, data = dat, fixed.x = FALSE, missing = "listwise",
               se = if (bootstrap > 0) "bootstrap" else "standard", bootstrap = bootstrap)
  } else {
    dat <- long_df %>% filter(time == spec$time) %>% select(group = group_simple, all_of(sem_vars))
    model <- build_multigroup_model(spec$paths, indirect = bootstrap > 0)
    fit <- sem(model, data = dat, group = "group", fixed.x = FALSE, missing = "listwise",
               se = if (bootstrap > 0) "bootstrap" else "standard", bootstrap = bootstrap)
  }
  list(fit = fit, model = model)
}

fit_measures_one <- function(comp_name, fit) {
  requested <- c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "nfi")
  vals <- fitMeasures(fit, requested)
  pe <- parameterEstimates(fit)
  neg_var_n <- sum(pe$op == "~~" & pe$lhs == pe$rhs & pe$est < 0, na.rm = TRUE)
  high_se_n <- sum(!is.na(pe$se) & abs(pe$se) > 10, na.rm = TRUE)
  tibble(
    comparison = comp_name,
    converged = lavInspect(fit, "converged"),
    chisq = unname(vals["chisq"]),
    df = unname(vals["df"]),
    chisq_df = ifelse(unname(vals["df"]) > 0, unname(vals["chisq"]) / unname(vals["df"]), NA_real_),
    CFI = unname(vals["cfi"]),
    TLI = unname(vals["tli"]),
    RMSEA = unname(vals["rmsea"]),
    SRMR = unname(vals["srmr"]),
    NFI = unname(vals["nfi"]),
    negative_variance_count = neg_var_n,
    very_large_SE_count = high_se_n
  )
}

wald_one <- function(fit, constraint) {
  out <- tryCatch(lavTestWald(fit, constraints = constraint), error = function(e) NULL)
  if (is.null(out)) return(c(stat = NA_real_, p = NA_real_))
  c(stat = unname(out$stat), p = unname(out$p.value))
}

extract_direct <- function(comp_name, spec, fit) {
  pe <- parameterEstimates(fit, standardized = TRUE)
  pmap_dfr(spec$paths, function(lhs, rhs) {
    id <- path_id(lhs, rhs)
    if (spec$type == "longitudinal") {
      lab1 <- paste0("b_", id, "_pre"); lab2 <- paste0("b_", id, "_post")
      r1 <- pe %>% filter(label == lab1); r2 <- pe %>% filter(label == lab2)
      wt <- wald_one(fit, sprintf("%s == %s", lab1, lab2))
    } else {
      lab1 <- paste0("b_", id, "_CG"); lab2 <- paste0("b_", id, "_EG")
      r1 <- pe %>% filter(label == lab1, group == 1); r2 <- pe %>% filter(label == lab2, group == 2)
      wt <- wald_one(fit, sprintf("%s == %s", lab1, lab2))
    }
    tibble(
      comparison = comp_name,
      path = path_text(lhs, rhs),
      path_source = path_source_one(lhs, rhs, spec$main_paths),
      condition_1 = spec$condition_1,
      estimate_1 = r1$est[1],
      std_beta_1 = r1$std.all[1],
      p_1 = r1$pvalue[1],
      condition_2 = spec$condition_2,
      estimate_2 = r2$est[1],
      std_beta_2 = r2$std.all[1],
      p_2 = r2$pvalue[1],
      diff_test = "Wald",
      diff_statistic = wt["stat"],
      diff_p = wt["p"]
    )
  })
}

extract_indirect <- function(comp_name, spec, fit) {
  pe <- parameterEstimates(fit, boot.ci.type = "perc", standardized = TRUE)
  ind <- pe %>% filter(op == ":=")
  if (nrow(ind) == 0) return(tibble())
  ind %>%
    mutate(
      comparison = comp_name,
      condition = case_when(
        str_ends(lhs, "_pre") ~ spec$condition_1,
        str_ends(lhs, "_post") ~ spec$condition_2,
        str_ends(lhs, "_CG") ~ spec$condition_1,
        str_ends(lhs, "_EG") ~ spec$condition_2,
        str_detect(lhs, "^diff_ind_") ~ paste(spec$condition_1, "minus", spec$condition_2),
        TRUE ~ NA_character_
      ),
      indirect_path = lhs %>%
        str_remove("^diff_ind_") %>%
        str_remove("^ind_") %>%
        str_remove("_(pre|post|CG|EG)$") %>%
        str_replace_all("_to_", " -> "),
      sig_by_p = !is.na(pvalue) & pvalue < .05,
      sig_by_CI = !is.na(ci.lower) & !is.na(ci.upper) &
        ((ci.lower > 0 & ci.upper > 0) | (ci.lower < 0 & ci.upper < 0)),
      significance_pattern = case_when(
        sig_by_p & sig_by_CI ~ "p_and_CI_significant",
        !sig_by_p & sig_by_CI ~ "CI_only",
        sig_by_p & !sig_by_CI ~ "p_only",
        TRUE ~ "not_significant"
      )
    ) %>%
    transmute(
      comparison, condition, indirect_path,
      estimate = est, SE = se, CI_lower = ci.lower, CI_upper = ci.upper, p = pvalue,
      sig_by_p, sig_by_CI, significance_pattern
    )
}

standard_fits <- list()
fit_tables <- list()
direct_tables <- list()

for (nm in names(comparisons)) {
  message("Fitting sensitivity direct model: ", nm)
  res <- fit_one(comparisons[[nm]], bootstrap = 0)
  standard_fits[[nm]] <- res
  fit_tables[[nm]] <- fit_measures_one(nm, res$fit)
  direct_tables[[nm]] <- extract_direct(nm, comparisons[[nm]], res$fit)
}

fit_table <- bind_rows(fit_tables)
direct_table <- bind_rows(direct_tables)
write.xlsx(fit_table, file.path(results_dir, "01_sensitivity_full_graph_model_fit.xlsx"), overwrite = TRUE)
write.xlsx(direct_table, file.path(results_dir, "02_sensitivity_direct_path_comparisons.xlsx"), overwrite = TRUE)

indirect_tables <- list()
for (nm in names(comparisons)) {
  message("Fitting sensitivity bootstrap indirect model: ", nm)
  res_boot <- fit_one(comparisons[[nm]], bootstrap = 5000)
  indirect_tables[[nm]] <- extract_indirect(nm, comparisons[[nm]], res_boot$fit)
}
indirect_table <- bind_rows(indirect_tables)
write.xlsx(indirect_table, file.path(results_dir, "03_sensitivity_indirect_effects.xlsx"), overwrite = TRUE)

# Compare core direct-path results with the main analysis.
main_direct <- read.xlsx(main_direct_file, sheet = 1) %>%
  transmute(
    comparison, path,
    main_estimate_1 = estimate_1,
    main_estimate_2 = estimate_2,
    main_diff_p = diff_p,
    main_direction = sign(estimate_1 - estimate_2),
    main_significant = !is.na(diff_p) & diff_p < .05
  )

sensitivity_core <- direct_table %>%
  filter(path_source == "main_solid_path") %>%
  transmute(
    comparison, path,
    sensitivity_estimate_1 = estimate_1,
    sensitivity_estimate_2 = estimate_2,
    sensitivity_diff_p = diff_p,
    sensitivity_direction = sign(estimate_1 - estimate_2),
    sensitivity_significant = !is.na(diff_p) & diff_p < .05
  )

core_comparison <- main_direct %>%
  inner_join(sensitivity_core, by = c("comparison", "path")) %>%
  mutate(
    same_direction = main_direction == sensitivity_direction,
    same_significance = main_significant == sensitivity_significant
  ) %>%
  select(
    comparison, path,
    main_estimate_1, main_estimate_2, main_diff_p,
    sensitivity_estimate_1, sensitivity_estimate_2, sensitivity_diff_p,
    same_direction, same_significance
  )
write.xlsx(core_comparison, file.path(results_dir, "04_sensitivity_core_result_comparison.xlsx"), overwrite = TRUE)

summary_by_p <- indirect_table %>% filter(sig_by_p)
summary_by_CI <- indirect_table %>% filter(sig_by_CI)
summary_inconsistency <- indirect_table %>% filter(significance_pattern %in% c("CI_only", "p_only"))
wb5 <- createWorkbook()
addWorksheet(wb5, "summary_by_p"); writeData(wb5, "summary_by_p", summary_by_p)
addWorksheet(wb5, "summary_by_CI"); writeData(wb5, "summary_by_CI", summary_by_CI)
addWorksheet(wb5, "summary_inconsistency"); writeData(wb5, "summary_inconsistency", summary_inconsistency)
saveWorkbook(wb5, file.path(results_dir, "05_sensitivity_indirect_summary.xlsx"), overwrite = TRUE)

fmt <- function(x) {
  if (is.null(x) || length(x) == 0) return("None.")
  if (is.data.frame(x) && nrow(x) == 0) return("None.")
  x
}
fit_lines <- fit_table %>%
  mutate(line = sprintf(
    "%s: chisq = %.3f, df = %s, chisq/df = %.3f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f, NFI = %.3f, converged = %s, negative variances = %s, very large SE = %s",
    comparison, chisq, df, chisq_df, CFI, TLI, RMSEA, SRMR, NFI, converged,
    negative_variance_count, very_large_SE_count
  )) %>% pull(line)

stable_sig <- core_comparison %>%
  filter(main_diff_p < .05) %>%
  mutate(line = sprintf(
    "%s | %s: main p = %.4f, sensitivity p = %.4f, same_direction = %s, same_significance = %s",
    comparison, path, main_diff_p, sensitivity_diff_p, same_direction, same_significance
  )) %>% pull(line)

sens_sig_direct <- direct_table %>%
  filter(!is.na(diff_p), diff_p < .05) %>%
  mutate(line = sprintf("%s | %s (%s): Wald = %.3f, p = %.4f",
                        comparison, path, path_source, diff_statistic, diff_p)) %>% pull(line)

ind_p_lines <- summary_by_p %>%
  mutate(line = sprintf("%s | %s | %s: est = %.4f, CI [%.4f, %.4f], p = %.4f",
                        comparison, condition, indirect_path, estimate, CI_lower, CI_upper, p)) %>% pull(line)
ind_ci_lines <- summary_by_CI %>%
  mutate(line = sprintf("%s | %s | %s: est = %.4f, CI [%.4f, %.4f], p = %.4f",
                        comparison, condition, indirect_path, estimate, CI_lower, CI_upper, p)) %>% pull(line)

main_fit_file <- file.path(project_dir, "results", "01_pairwise_union_model_fit.xlsx")
fit_comparison_note <- "Main fit file was not available for direct fit comparison."
if (file.exists(main_fit_file)) {
  main_fit <- read.xlsx(main_fit_file, sheet = 1)
  fit_join <- main_fit %>%
    select(comparison, main_CFI = CFI, main_RMSEA = RMSEA, main_SRMR = SRMR) %>%
    left_join(fit_table %>% select(comparison, sensitivity_CFI = CFI, sensitivity_RMSEA = RMSEA, sensitivity_SRMR = SRMR), by = "comparison")
  fit_comparison_note <- paste(capture.output(print(fit_join)), collapse = "\n")
}

all_main_sig <- core_comparison %>% filter(main_diff_p < .05)
robust_note <- if (nrow(all_main_sig) == 0) {
  "No main-analysis significant core direct paths were available for robustness comparison."
} else if (all(all_main_sig$same_direction, na.rm = TRUE) && all(all_main_sig$same_significance, na.rm = TRUE)) {
  "Sensitivity analysis supports overall robustness of the main significant core direct-path differences."
} else if (all(all_main_sig$same_direction, na.rm = TRUE)) {
  "Core path-difference directions are preserved, but some differences no longer remain significant; exploratory and should be interpreted with caution."
} else {
  "Some core path-difference directions changed after adding dashed paths; exploratory and should be interpreted with caution."
}

summary_lines <- c(
  "Sensitivity full-graph pairwise union analysis summary",
  "====================================================",
  "",
  "Important note: This is a sensitivity analysis only. No modification indices were used and no paths were added or removed beyond the specified full-graph union paths.",
  "",
  "Model fit:",
  fit_lines,
  "",
  "Fit comparison with main analysis (higher CFI/lower RMSEA/SRMR is better):",
  fit_comparison_note,
  "",
  "Direct path differences significant in the sensitivity analysis:",
  fmt(sens_sig_direct),
  "",
  "Main-analysis significant core direct paths checked in sensitivity analysis:",
  fmt(stable_sig),
  "",
  "Indirect effects significant by p < .05:",
  fmt(ind_p_lines),
  "",
  "Indirect effects supported by bootstrap 95% CI not containing 0:",
  fmt(ind_ci_lines),
  "",
  "Numerical diagnostics:",
  sprintf("Total negative variance flags across standard sensitivity models: %s", sum(fit_table$negative_variance_count, na.rm = TRUE)),
  sprintf("Total very-large-SE flags across standard sensitivity models: %s", sum(fit_table$very_large_SE_count, na.rm = TRUE)),
  "",
  "Robustness conclusion:",
  robust_note
)
writeLines(summary_lines, file.path(results_dir, "sensitivity_summary.txt"), useBytes = TRUE)
writeLines(capture.output(sessionInfo()), file.path(results_dir, "session_info.txt"), useBytes = TRUE)

message("Sensitivity analysis complete. Outputs saved to: ", results_dir)

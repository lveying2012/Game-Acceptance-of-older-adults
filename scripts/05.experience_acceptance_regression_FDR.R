# Exploratory regressions between changes in training experience and acceptance
# dimensions. This script reads raw data only and does not run SEM/path models.

project_dir <- "/Users/wangping/Desktop/dataAnalysis"
data_file <- file.path(project_dir, "data.xlsx")
results_dir <- file.path(project_dir, "results")
scripts_dir <- file.path(project_dir, "scripts")

output_xlsx <- file.path(results_dir, "06_experience_acceptance_regression_FDR.xlsx")
output_txt <- file.path(results_dir, "06_experience_acceptance_regression_FDR_summary.txt")
script_file <- file.path(scripts_dir, "07.experience_acceptance_regression_FDR.R")

r_lib <- "/Users/wangping/Documents/Codex/2026-07-09/r-lavaan-amos-r-amos-r/r_libs"
if (dir.exists(r_lib)) .libPaths(c(r_lib, .libPaths()))

required_pkgs <- c("readxl", "dplyr", "tidyr", "purrr", "openxlsx", "stringr")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing required R packages: ", paste(missing_pkgs, collapse = ", "))
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(openxlsx)
  library(stringr)
})

dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(scripts_dir, showWarnings = FALSE, recursive = TRUE)

if (!file.exists(data_file)) stop("Raw data file not found: ", data_file)

acceptance_vars <- c("UB", "ITU", "PU", "PEOU", "PP", "SN", "IMG", "OQ", "RD", "ACC_total")
experience_vars <- c("EXP_fun", "EXP_happy", "EXP_no_frustration", "EXP_cognition",
                     "EXP_daily", "EXP_health", "EXP_total")
analysis_experience_vars <- c("EXP_happy", "EXP_no_frustration", "EXP_total")
all_named_cols <- c("group", "id", acceptance_vars, experience_vars, "discomfort")

delta_acceptance <- paste0("delta_", acceptance_vars)
delta_main_predictors <- c("delta_EXP_happy", "delta_EXP_no_frustration")
delta_total_predictor <- "delta_EXP_total"
delta_analysis_vars <- c(delta_acceptance, delta_main_predictors, delta_total_predictor)

clean_numeric <- function(x) {
  if (is.numeric(x)) return(x)
  x <- str_trim(str_replace_all(as.character(x), ",", "."))
  suppressWarnings(as.numeric(x))
}

map_group <- function(x) {
  x_chr <- str_trim(as.character(x))
  dplyr::case_when(
    str_detect(x_chr, regex("认知|cognitive|\\bCG\\b|cog", ignore_case = TRUE)) ~ "CG",
    str_detect(x_chr, regex("运动|exer|exercise|\\bEG\\b|sport", ignore_case = TRUE)) ~ "EG",
    TRUE ~ NA_character_
  )
}

read_one_sheet <- function(sheet_name, time_value) {
  raw <- read_excel(data_file, sheet = sheet_name, skip = 2, col_names = FALSE)
  raw <- raw[, seq_len(min(20, ncol(raw)))]
  names(raw) <- all_named_cols[seq_len(ncol(raw))]
  raw %>%
    mutate(
      group_raw = as.character(group),
      group = map_group(group),
      id = str_trim(as.character(id)),
      time = time_value
    ) %>%
    filter(!is.na(id), id != "") %>%
    mutate(across(all_of(c(acceptance_vars, experience_vars)), clean_numeric)) %>%
    select(id, group, group_raw, time, all_of(acceptance_vars), all_of(experience_vars), discomfort)
}

make_vif_label <- function(vif) {
  dplyr::case_when(
    is.na(vif) ~ "VIF unavailable",
    vif < 3 ~ "VIF < 3: low or acceptable multicollinearity",
    vif < 5 ~ "3 <= VIF < 5: interpret with caution",
    TRUE ~ "VIF >= 5: notable multicollinearity"
  )
}

safe_cor <- function(x, y) {
  ok <- complete.cases(x, y)
  if (sum(ok) < 3 || length(unique(x[ok])) < 2 || length(unique(y[ok])) < 2) {
    return(list(n = sum(ok), r = NA_real_, p = NA_real_))
  }
  ct <- cor.test(x[ok], y[ok], method = "pearson")
  list(n = sum(ok), r = unname(ct$estimate), p = ct$p.value)
}

vif_from_two_predictors <- function(x, y) {
  cc <- safe_cor(x, y)
  if (is.na(cc$r) || abs(cc$r) >= 1) {
    return(list(n = cc$n, r = cc$r, p = cc$p, VIF = NA_real_, tolerance = NA_real_))
  }
  vif <- 1 / (1 - cc$r^2)
  list(n = cc$n, r = cc$r, p = cc$p, VIF = vif, tolerance = 1 / vif)
}

model_p_value <- function(fit_summary) {
  fs <- fit_summary$fstatistic
  if (is.null(fs) || any(is.na(fs))) return(NA_real_)
  pf(fs[1], fs[2], fs[3], lower.tail = FALSE)
}

fit_regression <- function(dat, group_value, outcome, predictors) {
  model_dat <- dat %>%
    filter(group == group_value) %>%
    select(all_of(c(outcome, predictors))) %>%
    drop_na()

  n <- nrow(model_dat)
  if (n <= length(predictors) + 1) {
    return(tibble(
      group = group_value, outcome = outcome, predictor = predictors, n = n,
      b = NA_real_, SE = NA_real_, t = NA_real_, p = NA_real_,
      standardized_beta = NA_real_, R2 = NA_real_, adjusted_R2 = NA_real_,
      model_F = NA_real_, model_p = NA_real_
    ))
  }

  formula <- as.formula(paste(outcome, "~", paste(predictors, collapse = " + ")))
  fit <- lm(formula, data = model_dat)
  sm <- summary(fit)

  z_dat <- as.data.frame(scale(model_dat[, c(outcome, predictors)]))
  names(z_dat) <- c(outcome, predictors)
  z_fit <- lm(formula, data = z_dat)
  z_coef <- coef(summary(z_fit))

  coef_table <- coef(summary(fit))
  map_dfr(predictors, function(pred) {
    tibble(
      group = group_value,
      outcome = outcome,
      predictor = pred,
      n = n,
      b = coef_table[pred, "Estimate"],
      SE = coef_table[pred, "Std. Error"],
      t = coef_table[pred, "t value"],
      p = coef_table[pred, "Pr(>|t|)"],
      standardized_beta = z_coef[pred, "Estimate"],
      R2 = sm$r.squared,
      adjusted_R2 = sm$adj.r.squared,
      model_F = ifelse(is.null(sm$fstatistic), NA_real_, unname(sm$fstatistic[1])),
      model_p = model_p_value(sm)
    )
  })
}

fit_vif_by_model <- function(dat, group_value, outcome) {
  model_dat <- dat %>%
    filter(group == group_value) %>%
    select(all_of(c(outcome, delta_main_predictors))) %>%
    drop_na()
  vif_info <- vif_from_two_predictors(model_dat$delta_EXP_happy, model_dat$delta_EXP_no_frustration)
  tibble(
    group = group_value,
    outcome = outcome,
    predictor = delta_main_predictors,
    VIF = vif_info$VIF,
    tolerance = vif_info$tolerance
  )
}

fit_interaction <- function(dat, outcome) {
  model_dat <- dat %>%
    filter(group %in% c("CG", "EG")) %>%
    select(group, all_of(c(outcome, delta_main_predictors))) %>%
    drop_na() %>%
    mutate(group = factor(group, levels = c("CG", "EG")))

  if (nrow(model_dat) <= 6) {
    return(tibble(
      outcome = outcome,
      interaction_term = c("groupEG:delta_EXP_happy", "groupEG:delta_EXP_no_frustration"),
      b = NA_real_, SE = NA_real_, t = NA_real_, p = NA_real_, partial_eta_squared = NA_real_
    ))
  }

  formula <- as.formula(paste(
    outcome,
    "~ group + delta_EXP_happy + delta_EXP_no_frustration +",
    "group:delta_EXP_happy + group:delta_EXP_no_frustration"
  ))
  fit <- lm(formula, data = model_dat)
  coef_table <- coef(summary(fit))
  df_resid <- df.residual(fit)
  terms <- c("groupEG:delta_EXP_happy", "groupEG:delta_EXP_no_frustration")

  map_dfr(terms, function(term) {
    if (!term %in% rownames(coef_table)) {
      return(tibble(outcome = outcome, interaction_term = term, b = NA_real_, SE = NA_real_,
                    t = NA_real_, p = NA_real_, partial_eta_squared = NA_real_))
    }
    t_value <- coef_table[term, "t value"]
    tibble(
      outcome = outcome,
      interaction_term = term,
      b = coef_table[term, "Estimate"],
      SE = coef_table[term, "Std. Error"],
      t = t_value,
      p = coef_table[term, "Pr(>|t|)"],
      partial_eta_squared = (t_value^2) / (t_value^2 + df_resid)
    )
  })
}

fmt_p <- function(p) {
  ifelse(is.na(p), "NA", ifelse(p < .001, "<0.001", sprintf("%.4f", p)))
}

fmt_rows <- function(dat, fdr_col) {
  if (nrow(dat) == 0) return("None.")
  apply(dat, 1, function(row) {
    sprintf(
      "- %s | %s: %s, beta = %.3f, b = %.3f, raw p = %s, FDR p = %s",
      row[["group"]], row[["outcome"]], row[["predictor"]],
      as.numeric(row[["standardized_beta"]]), as.numeric(row[["b"]]),
      fmt_p(as.numeric(row[["p"]])), fmt_p(as.numeric(row[[fdr_col]]))
    )
  })
}

fmt_interaction_rows <- function(dat) {
  if (nrow(dat) == 0) return("None.")
  apply(dat, 1, function(row) {
    sprintf(
      "- %s | %s: b = %.3f, partial eta^2 = %.3f, raw p = %s, FDR p = %s",
      row[["outcome"]], row[["interaction_term"]],
      as.numeric(row[["b"]]), as.numeric(row[["partial_eta_squared"]]),
      fmt_p(as.numeric(row[["p"]])), fmt_p(as.numeric(row[["p_FDR_interaction_20"]]))
    )
  })
}

make_summary_lines <- function(main_results, sensitivity_results, collinearity_summary,
                               interaction_results, group_mapping, merge_summary) {
  lines <- c(
    "Exploratory regression analysis: training-experience changes and acceptance changes",
    "==================================================================================",
    "",
    "This analysis was exploratory and was conducted to examine whether changes in specific training-experience components were associated with changes in acceptance dimensions within each game group.",
    "The main regression model focused on two specific experience dimensions that showed significant group-by-time interactions: happiness and frustration-free experience.",
    "Overall training experience was not included in the main regression model because it is a composite score derived from multiple experience items and would be statistically and conceptually redundant with its component dimensions.",
    "Overall training experience was therefore examined only in a separate single-predictor sensitivity analysis.",
    "Statistical significance of the main regression coefficients was determined using Benjamini-Hochberg FDR correction within each group across the 20 predictor-level tests.",
    "Multicollinearity between happiness change and frustration-free experience change was evaluated using Pearson correlation, VIF, and tolerance.",
    "The results should be interpreted as exploratory associations, not causal effects.",
    "",
    "Data source: raw data.xlsx was read directly. No previous exploratory-analysis workbook, SEM, path comparison, indirect-effect analysis, or sensitivity SEM was rerun.",
    "",
    "Group mapping:",
    paste0("- ", group_mapping$group_raw, " -> ", group_mapping$group, collapse = "\n"),
    "",
    "Pre/post merge check:",
    paste0("- ", merge_summary$check, ": ", merge_summary$value, collapse = "\n"),
    "",
    "Main model FDR-significant predictors:",
    fmt_rows(main_results %>% filter(sig_FDR_within_group_20), "p_FDR_within_group_20"),
    "",
    "Main model uncorrected-only exploratory trends:",
    fmt_rows(main_results %>% filter(sig_uncorrected & !sig_FDR_within_group_20), "p_FDR_within_group_20"),
    "",
    "Pattern by group:",
    paste0(
      "- CG: ",
      sum(main_results$group == "CG" & main_results$sig_FDR_within_group_20, na.rm = TRUE),
      " of 20 main predictor-level tests were FDR-significant."
    ),
    paste0(
      "- EG: ",
      sum(main_results$group == "EG" & main_results$sig_FDR_within_group_20, na.rm = TRUE),
      " of 20 main predictor-level tests were FDR-significant."
    ),
    "",
    "Collinearity check:",
    apply(collinearity_summary, 1, function(row) {
      sprintf(
        "- %s: r = %.3f, p = %s, VIF = %.3f, tolerance = %.3f; %s",
        row[["group"]], as.numeric(row[["r_happy_no_frustration"]]),
        fmt_p(as.numeric(row[["p_happy_no_frustration"]])),
        as.numeric(row[["VIF"]]), as.numeric(row[["tolerance"]]), row[["interpretation"]]
      )
    }),
    "VIF interpretation rule: VIF < 3 indicates low or acceptable multicollinearity; 3 <= VIF < 5 requires caution; VIF >= 5 indicates notable multicollinearity.",
    "",
    "Overall training-experience sensitivity analysis FDR-significant predictors:",
    fmt_rows(sensitivity_results %>% filter(sig_FDR_within_group_10), "p_FDR_within_group_10"),
    "",
    "Overall training-experience sensitivity analysis uncorrected-only exploratory trends:",
    fmt_rows(sensitivity_results %>% filter(sig_uncorrected & !sig_FDR_within_group_10), "p_FDR_within_group_10"),
    "",
    "Group-difference interaction tests:",
    fmt_interaction_rows(interaction_results %>% filter(sig_FDR_interaction_20)),
    "",
    "If group-by-predictor interactions are not FDR-significant, do not interpret descriptive differences in CG and EG regression patterns as statistically significant group differences."
  )
  lines
}

# -------------------------------------------------------------------------
# 1. Read raw pre/post data and compute changes
# -------------------------------------------------------------------------
pre_df <- read_one_sheet("前测数据", "pre")
post_df <- read_one_sheet("后测数据", "post")

group_mapping <- bind_rows(pre_df, post_df) %>%
  distinct(group_raw, group) %>%
  arrange(group, group_raw)

if (any(is.na(group_mapping$group))) {
  stop("Some group values could not be mapped to CG/EG: ",
       paste(group_mapping$group_raw[is.na(group_mapping$group)], collapse = ", "))
}

wide_df <- pre_df %>%
  select(id, group_pre = group, group_raw_pre = group_raw,
         all_of(c(acceptance_vars, analysis_experience_vars))) %>%
  rename_with(~ paste0(.x, "_pre"), all_of(c(acceptance_vars, analysis_experience_vars))) %>%
  inner_join(
    post_df %>%
      select(id, group_post = group, group_raw_post = group_raw,
             all_of(c(acceptance_vars, analysis_experience_vars))) %>%
      rename_with(~ paste0(.x, "_post"), all_of(c(acceptance_vars, analysis_experience_vars))),
    by = "id"
  ) %>%
  mutate(
    group = coalesce(group_pre, group_post),
    group_match = group_pre == group_post
  ) %>%
  filter(group %in% c("CG", "EG"))

for (var in c(acceptance_vars, analysis_experience_vars)) {
  wide_df[[paste0("delta_", var)]] <- wide_df[[paste0(var, "_post")]] - wide_df[[paste0(var, "_pre")]]
}

merge_summary <- tibble(
  check = c("n_pre_ids", "n_post_ids", "n_merged_ids", "n_pre_only_ids", "n_post_only_ids",
            "n_group_mismatch_after_merge"),
  value = c(
    length(unique(pre_df$id)),
    length(unique(post_df$id)),
    nrow(wide_df),
    length(setdiff(pre_df$id, post_df$id)),
    length(setdiff(post_df$id, pre_df$id)),
    sum(!wide_df$group_match, na.rm = TRUE)
  )
)

# -------------------------------------------------------------------------
# 2. Data checks
# -------------------------------------------------------------------------
sample_n <- wide_df %>%
  count(group, name = "n") %>%
  mutate(section = "sample_size", variable = NA_character_, missing = NA_integer_,
         mean = NA_real_, sd = NA_real_, min = NA_real_, max = NA_real_) %>%
  select(section, group, variable, n, missing, mean, sd, min, max)

delta_desc <- wide_df %>%
  group_by(group) %>%
  summarise(
    across(
      all_of(delta_analysis_vars),
      list(
        missing = ~ sum(is.na(.x)),
        mean = ~ mean(.x, na.rm = TRUE),
        sd = ~ sd(.x, na.rm = TRUE),
        min = ~ min(.x, na.rm = TRUE),
        max = ~ max(.x, na.rm = TRUE)
      ),
      .names = "{.col}__{.fn}"
    ),
    .groups = "drop"
  ) %>%
  pivot_longer(-group, names_to = c("variable", ".value"), names_sep = "__") %>%
  mutate(section = "delta_descriptives", n = NA_integer_) %>%
  select(section, group, variable, n, missing, mean, sd, min, max)

merge_check_rows <- merge_summary %>%
  transmute(section = "merge_check", group = NA_character_, variable = check,
            n = as.integer(value), missing = NA_integer_, mean = NA_real_, sd = NA_real_,
            min = NA_real_, max = NA_real_)

group_mapping_rows <- group_mapping %>%
  transmute(section = "group_mapping", group = group, variable = group_raw,
            n = NA_integer_, missing = NA_integer_, mean = NA_real_, sd = NA_real_,
            min = NA_real_, max = NA_real_)

data_check <- bind_rows(sample_n, delta_desc, merge_check_rows, group_mapping_rows)

# -------------------------------------------------------------------------
# 3. Main within-group regressions and FDR correction
# -------------------------------------------------------------------------
main_results <- crossing(group = c("CG", "EG"), outcome = delta_acceptance) %>%
  pmap_dfr(function(group, outcome) fit_regression(wide_df, group, outcome, delta_main_predictors)) %>%
  group_by(group) %>%
  mutate(
    p_FDR_within_group_20 = p.adjust(p, method = "BH"),
    sig_uncorrected = !is.na(p) & p < .05,
    sig_FDR_within_group_20 = !is.na(p_FDR_within_group_20) & p_FDR_within_group_20 < .05
  ) %>%
  ungroup()

# -------------------------------------------------------------------------
# 4. Collinearity checks
# -------------------------------------------------------------------------
collinearity_summary <- map_dfr(c("CG", "EG"), function(g) {
  dat <- wide_df %>% filter(group == g)
  info <- vif_from_two_predictors(dat$delta_EXP_happy, dat$delta_EXP_no_frustration)
  tibble(
    group = g,
    n = info$n,
    r_happy_no_frustration = info$r,
    p_happy_no_frustration = info$p,
    VIF = info$VIF,
    tolerance = info$tolerance,
    interpretation = make_vif_label(info$VIF)
  )
})

VIF_by_model <- crossing(group = c("CG", "EG"), outcome = delta_acceptance) %>%
  pmap_dfr(function(group, outcome) fit_vif_by_model(wide_df, group, outcome))

# -------------------------------------------------------------------------
# 5. Overall experience single-predictor sensitivity regressions
# -------------------------------------------------------------------------
sensitivity_results <- crossing(group = c("CG", "EG"), outcome = delta_acceptance) %>%
  pmap_dfr(function(group, outcome) fit_regression(wide_df, group, outcome, delta_total_predictor)) %>%
  group_by(group) %>%
  mutate(
    p_FDR_within_group_10 = p.adjust(p, method = "BH"),
    sig_uncorrected = !is.na(p) & p < .05,
    sig_FDR_within_group_10 = !is.na(p_FDR_within_group_10) & p_FDR_within_group_10 < .05
  ) %>%
  ungroup()

# -------------------------------------------------------------------------
# 6. Supplemental group-difference interaction tests
# -------------------------------------------------------------------------
interaction_results <- map_dfr(delta_acceptance, ~ fit_interaction(wide_df, .x)) %>%
  mutate(
    p_FDR_interaction_20 = p.adjust(p, method = "BH"),
    sig_uncorrected = !is.na(p) & p < .05,
    sig_FDR_interaction_20 = !is.na(p_FDR_interaction_20) & p_FDR_interaction_20 < .05
  )

# -------------------------------------------------------------------------
# 7. Summary outputs
# -------------------------------------------------------------------------
summary_lines <- make_summary_lines(
  main_results = main_results,
  sensitivity_results = sensitivity_results,
  collinearity_summary = collinearity_summary,
  interaction_results = interaction_results,
  group_mapping = group_mapping,
  merge_summary = merge_summary
)

summary_sheet <- tibble(line = summary_lines)

wb <- createWorkbook()
addWorksheet(wb, "data_check"); writeData(wb, "data_check", data_check)
addWorksheet(wb, "main_regression_all"); writeData(wb, "main_regression_all", main_results)
addWorksheet(wb, "main_regression_FDR_sig"); writeData(wb, "main_regression_FDR_sig", main_results %>% filter(sig_FDR_within_group_20))
# Excel sheet names have a hard 31-character limit, so the two long
# requested labels are abbreviated while preserving their content.
addWorksheet(wb, "main_regression_uncorrected"); writeData(wb, "main_regression_uncorrected", main_results %>% filter(sig_uncorrected & !sig_FDR_within_group_20))
addWorksheet(wb, "collinearity_summary"); writeData(wb, "collinearity_summary", collinearity_summary)
addWorksheet(wb, "VIF_by_model"); writeData(wb, "VIF_by_model", VIF_by_model)
addWorksheet(wb, "sensitivity_total_exp_all"); writeData(wb, "sensitivity_total_exp_all", sensitivity_results)
addWorksheet(wb, "sensitivity_total_exp_FDR_sig"); writeData(wb, "sensitivity_total_exp_FDR_sig", sensitivity_results %>% filter(sig_FDR_within_group_10))
addWorksheet(wb, "sens_total_exp_uncorrected"); writeData(wb, "sens_total_exp_uncorrected", sensitivity_results %>% filter(sig_uncorrected & !sig_FDR_within_group_10))
addWorksheet(wb, "interaction_group_difference"); writeData(wb, "interaction_group_difference", interaction_results)
addWorksheet(wb, "interaction_FDR_sig"); writeData(wb, "interaction_FDR_sig", interaction_results %>% filter(sig_FDR_interaction_20))
addWorksheet(wb, "summary"); writeData(wb, "summary", summary_sheet)
saveWorkbook(wb, output_xlsx, overwrite = TRUE)

writeLines(summary_lines, output_txt, useBytes = TRUE)

cat("Exploratory regression analysis completed.\n")
cat("Output Excel:", output_xlsx, "\n")
cat("Summary text:", output_txt, "\n")
cat("Script:", script_file, "\n")

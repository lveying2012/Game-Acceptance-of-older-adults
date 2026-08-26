# Pairwise union path comparison for older adults' game acceptance study
# IMPORTANT: This script does not use modification indices and does not search
# for alternative models. All paths are fixed to the AMOS revised-model paths
# and the four pairwise union path lists provided in the analysis brief.
# group.label = c("CG", "EG")

project_dir <- "~/Desktop/dataAnalysis"
project_dir <- path.expand(project_dir)
results_dir <- file.path(project_dir, "results")
scripts_dir <- file.path(project_dir, "scripts")
r_lib <- "/Users/wangping/Documents/Codex/2026-07-09/r-lavaan-amos-r-amos-r/r_libs"

dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(scripts_dir, showWarnings = FALSE, recursive = TRUE)
.libPaths(c(r_lib, .libPaths()))

required_pkgs <- c("readxl", "openxlsx", "dplyr", "tidyr", "purrr", "stringr", "tibble", "lavaan")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop(
    "Missing R packages: ", paste(missing_pkgs, collapse = ", "),
    ". Install them first, then rerun this script."
  )
}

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

acceptance_vars <- c("UB", "ITU", "PU", "PEOU", "PP", "SN", "IMG", "OQ", "RD", "ACC_total")
sem_vars <- c("UB", "ITU", "PU", "PEOU", "PP", "SN", "IMG", "OQ", "RD")
experience_vars <- c(
  "EXP_fun", "EXP_happy", "EXP_no_frustration", "EXP_cognition",
  "EXP_daily", "EXP_health", "EXP_total"
)
all_named_cols <- c(
  "group", "id", acceptance_vars, experience_vars, "discomfort"
)

clean_numeric <- function(x) {
  if (is.numeric(x)) return(x)
  x <- as.character(x)
  x <- str_replace_all(x, ",", ".")
  x <- str_trim(x)
  suppressWarnings(as.numeric(x))
}

read_one_sheet <- function(sheet, time_value) {
  raw <- read_excel(data_file, sheet = sheet, skip = 2, col_names = FALSE)
  raw <- raw[, seq_len(min(20, ncol(raw)))]
  names(raw) <- all_named_cols[seq_len(ncol(raw))]
  raw %>%
    mutate(
      group = as.character(group),
      id = str_trim(as.character(id)),
      time = time_value
    ) %>%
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
if (is.na(pre_sheet) || is.na(post_sheet)) {
  stop("Could not identify pre/post sheets. Found: ", paste(sheet_names, collapse = ", "))
}

pre_df <- read_one_sheet(pre_sheet, "pre")
post_df <- read_one_sheet(post_sheet, "post")

long_df <- bind_rows(pre_df, post_df) %>%
  mutate(group_simple = make_group_simple(group)) %>%
  relocate(group_simple, .after = group)

if (any(is.na(long_df$group_simple))) {
  bad_groups <- unique(long_df$group[is.na(long_df$group_simple)])
  stop("Some group values could not be mapped to CG/EG: ", paste(bad_groups, collapse = ", "))
}
if (!setequal(unique(long_df$group_simple), c("CG", "EG"))) {
  stop("group_simple must contain only CG and EG. Found: ", paste(unique(long_df$group_simple), collapse = ", "))
}

wide_df <- long_df %>%
  select(-group) %>%
  pivot_wider(
    id_cols = c(id, group_simple),
    names_from = time,
    values_from = c(all_of(acceptance_vars), all_of(experience_vars), discomfort),
    names_glue = "{.value}_{time}"
  ) %>%
  rename(group = group_simple)

write.xlsx(long_df, file.path(results_dir, "long_data_cleaned.xlsx"), overwrite = TRUE)
write.xlsx(wide_df, file.path(results_dir, "wide_data_cleaned.xlsx"), overwrite = TRUE)

# -------------------------------------------------------------------------
# Data checks
# -------------------------------------------------------------------------
sheet_n <- tibble(
  sheet = c(pre_sheet, post_sheet),
  time = c("pre", "post"),
  n = c(nrow(pre_df), nrow(post_df))
)

group_n <- long_df %>%
  count(time, group_simple, name = "n") %>%
  arrange(time, group_simple)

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
  summarise(
    across(all_of(acceptance_vars), ~ sum(is.na(.x)), .names = "missing_{.col}"),
    .groups = "drop"
  )

range_check <- long_df %>%
  summarise(across(
    all_of(acceptance_vars),
    list(
      min = ~ min(.x, na.rm = TRUE),
      max = ~ max(.x, na.rm = TRUE),
      n_out_of_1_7 = ~ sum(!is.na(.x) & (.x < 1 | .x > 7))
    ),
    .names = "{.col}_{.fn}"
  )) %>%
  pivot_longer(everything(), names_to = "variable_stat", values_to = "value")

wb0 <- createWorkbook()
addWorksheet(wb0, "sheet_n"); writeData(wb0, "sheet_n", sheet_n)
addWorksheet(wb0, "group_n"); writeData(wb0, "group_n", group_n)
addWorksheet(wb0, "id_match"); writeData(wb0, "id_match", id_match)
addWorksheet(wb0, "missing_main"); writeData(wb0, "missing_main", missing_main)
addWorksheet(wb0, "range_1_7"); writeData(wb0, "range_1_7", range_check)
saveWorkbook(wb0, file.path(results_dir, "00_data_check.xlsx"), overwrite = TRUE)

# -------------------------------------------------------------------------
# Pairwise union model definitions
# Each path is written as lhs ~ rhs, meaning rhs -> lhs.
# -------------------------------------------------------------------------
comparisons <- list(
  CG_pre_vs_CG_post = list(
    type = "longitudinal", group = "CG", condition_1 = "CG_pre", condition_2 = "CG_post",
    paths = tribble(
      ~lhs, ~rhs,
      "UB", "ITU",
      "ITU", "PU",
      "UB", "PU",
      "ITU", "OQ",
      "ITU", "RD",
      "PU", "SN",
      "PU", "IMG",
      "PEOU", "PP"
    )
  ),
  EG_pre_vs_EG_post = list(
    type = "longitudinal", group = "EG", condition_1 = "EG_pre", condition_2 = "EG_post",
    paths = tribble(
      ~lhs, ~rhs,
      "UB", "ITU",
      "ITU", "PU",
      "ITU", "PEOU",
      "UB", "IMG",
      "ITU", "IMG",
      "PU", "OQ",
      "PU", "RD",
      "PU", "PEOU",
      "PEOU", "PP"
    )
  ),
  CG_pre_vs_EG_pre = list(
    type = "multigroup", time = "pre", condition_1 = "CG_pre", condition_2 = "EG_pre",
    paths = tribble(
      ~lhs, ~rhs,
      "UB", "ITU",
      "ITU", "PU",
      "ITU", "PEOU",
      "ITU", "OQ",
      "PU", "OQ",
      "PU", "PEOU",
      "PU", "SN",
      "PU", "IMG",
      "UB", "IMG",
      "PEOU", "PP"
    )
  ),
  CG_post_vs_EG_post = list(
    type = "multigroup", time = "post", condition_1 = "CG_post", condition_2 = "EG_post",
    paths = tribble(
      ~lhs, ~rhs,
      "UB", "PU",
      "UB", "ITU",
      "ITU", "PU",
      "ITU", "PEOU",
      "PU", "IMG",
      "ITU", "IMG",
      "ITU", "RD",
      "PU", "OQ",
      "PU", "RD",
      "PU", "PEOU",
      "PEOU", "PP"
    )
  )
)

path_id <- function(lhs, rhs) paste(rhs, "to", lhs, sep = "_")
path_text <- function(lhs, rhs) paste(rhs, "->", lhs)

make_path_lookup <- function(paths) {
  setNames(paths$lhs, paste(paths$rhs, paths$lhs, sep = "->"))
}

has_path <- function(paths, from, to) {
  any(paths$rhs == from & paths$lhs == to)
}

make_indirect_specs <- function(paths) {
  candidates <- list(
    c("PP", "PEOU", "ITU"),
    c("PP", "PEOU", "PU"),
    c("PP", "PEOU", "ITU", "UB"),
    c("PP", "PEOU", "PU", "ITU"),
    c("PP", "PEOU", "PU", "ITU", "UB"),
    c("PU", "ITU", "UB"),
    c("PEOU", "ITU", "UB"),
    c("PEOU", "PU", "ITU"),
    c("PEOU", "PU", "ITU", "UB"),
    c("OQ", "PU", "ITU"),
    c("OQ", "PU", "ITU", "UB"),
    c("RD", "PU", "ITU"),
    c("RD", "PU", "ITU", "UB"),
    c("IMG", "PU", "ITU"),
    c("IMG", "PU", "ITU", "UB"),
    c("RD", "ITU", "UB"),
    c("OQ", "ITU", "UB"),
    c("IMG", "ITU", "UB")
  )
  keep <- vapply(candidates, function(nodes) {
    all(vapply(seq_len(length(nodes) - 1), function(i) has_path(paths, nodes[i], nodes[i + 1]), logical(1)))
  }, logical(1))
  candidates[keep]
}

build_longitudinal_model <- function(paths, indirect = TRUE) {
  lines <- character()
  for (i in seq_len(nrow(paths))) {
    lhs <- paths$lhs[i]; rhs <- paths$rhs[i]; id <- path_id(lhs, rhs)
    lines <- c(lines, sprintf("%s_pre ~ b_%s_pre*%s_pre", lhs, id, rhs))
    lines <- c(lines, sprintf("%s_post ~ b_%s_post*%s_post", lhs, id, rhs))
  }
  # Allow repeated measures of the same construct to correlate.
  # With fixed.x = FALSE, lavaan also estimates necessary within-time covariances
  # among exogenous observed variables.
  lines <- c(lines, sprintf("%s_pre ~~ %s_post", sem_vars, sem_vars))
  if (indirect) {
    specs <- make_indirect_specs(paths)
    for (nodes in specs) {
      nm <- paste(nodes, collapse = "_to_")
      fac_pre <- vapply(seq_len(length(nodes) - 1), function(i) {
        paste0("b_", path_id(nodes[i + 1], nodes[i]), "_pre")
      }, character(1))
      fac_post <- vapply(seq_len(length(nodes) - 1), function(i) {
        paste0("b_", path_id(nodes[i + 1], nodes[i]), "_post")
      }, character(1))
      lines <- c(lines, sprintf("ind_%s_pre := %s", nm, paste(fac_pre, collapse = " * ")))
      lines <- c(lines, sprintf("ind_%s_post := %s", nm, paste(fac_post, collapse = " * ")))
      lines <- c(lines, sprintf("diff_ind_%s := ind_%s_pre - ind_%s_post", nm, nm, nm))
    }
  }
  paste(lines, collapse = "\n")
}

build_multigroup_model <- function(paths, indirect = TRUE) {
  lines <- character()
  for (i in seq_len(nrow(paths))) {
    lhs <- paths$lhs[i]; rhs <- paths$rhs[i]; id <- path_id(lhs, rhs)
    lines <- c(lines, sprintf("%s ~ c(b_%s_CG, b_%s_EG)*%s", lhs, id, id, rhs))
  }
  if (indirect) {
    specs <- make_indirect_specs(paths)
    for (nodes in specs) {
      nm <- paste(nodes, collapse = "_to_")
      fac_cg <- vapply(seq_len(length(nodes) - 1), function(i) {
        paste0("b_", path_id(nodes[i + 1], nodes[i]), "_CG")
      }, character(1))
      fac_eg <- vapply(seq_len(length(nodes) - 1), function(i) {
        paste0("b_", path_id(nodes[i + 1], nodes[i]), "_EG")
      }, character(1))
      lines <- c(lines, sprintf("ind_%s_CG := %s", nm, paste(fac_cg, collapse = " * ")))
      lines <- c(lines, sprintf("ind_%s_EG := %s", nm, paste(fac_eg, collapse = " * ")))
      lines <- c(lines, sprintf("diff_ind_%s := ind_%s_CG - ind_%s_EG", nm, nm, nm))
    }
  }
  paste(lines, collapse = "\n")
}

fit_one <- function(comp_name, spec, bootstrap = 0) {
  if (spec$type == "longitudinal") {
    dat <- wide_df %>% filter(group == spec$group)
    model <- build_longitudinal_model(spec$paths, indirect = bootstrap > 0)
    fit <- sem(
      model, data = dat, fixed.x = FALSE, missing = "listwise",
      se = if (bootstrap > 0) "bootstrap" else "standard",
      bootstrap = bootstrap
    )
  } else {
    dat <- long_df %>%
      filter(time == spec$time) %>%
      select(group = group_simple, all_of(sem_vars))
    model <- build_multigroup_model(spec$paths, indirect = bootstrap > 0)
    fit <- sem(
      model, data = dat, group = "group", fixed.x = FALSE, missing = "listwise",
      se = if (bootstrap > 0) "bootstrap" else "standard",
      bootstrap = bootstrap
    )
  }
  list(fit = fit, model = model)
}

fit_measures_one <- function(comp_name, fit) {
  requested <- c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "nfi")
  vals <- fitMeasures(fit, requested)
  tibble(
    comparison = comp_name,
    chisq = unname(vals["chisq"]),
    df = unname(vals["df"]),
    chisq_df = ifelse(unname(vals["df"]) > 0, unname(vals["chisq"]) / unname(vals["df"]), NA_real_),
    CFI = unname(vals["cfi"]),
    TLI = unname(vals["tli"]),
    RMSEA = unname(vals["rmsea"]),
    SRMR = unname(vals["srmr"]),
    NFI = unname(vals["nfi"]),
    cautious_interpretation = ifelse(
      is.na(unname(vals["cfi"])) || is.na(unname(vals["rmsea"])),
      NA_character_,
      ifelse(unname(vals["cfi"]) < .90 || unname(vals["rmsea"]) > .08 || unname(vals["srmr"]) > .08,
             "该比较模型拟合不佳，路径差异结果需谨慎解释。", "")
    )
  )
}

wald_one <- function(fit, constraint) {
  out <- tryCatch(lavTestWald(fit, constraints = constraint), error = function(e) NULL)
  if (is.null(out)) return(c(stat = NA_real_, p = NA_real_))
  c(stat = unname(out$stat), p = unname(out$p.value))
}

extract_path_comparison <- function(comp_name, spec, fit) {
  pe <- parameterEstimates(fit, standardized = TRUE)
  rows <- vector("list", nrow(spec$paths))
  for (i in seq_len(nrow(spec$paths))) {
    lhs <- spec$paths$lhs[i]; rhs <- spec$paths$rhs[i]; id <- path_id(lhs, rhs)
    if (spec$type == "longitudinal") {
      lab1 <- paste0("b_", id, "_pre")
      lab2 <- paste0("b_", id, "_post")
      r1 <- pe %>% filter(label == lab1)
      r2 <- pe %>% filter(label == lab2)
      wt <- wald_one(fit, sprintf("%s == %s", lab1, lab2))
    } else {
      lab1 <- paste0("b_", id, "_CG")
      lab2 <- paste0("b_", id, "_EG")
      r1 <- pe %>% filter(label == lab1, group == 1)
      r2 <- pe %>% filter(label == lab2, group == 2)
      wt <- wald_one(fit, sprintf("%s == %s", lab1, lab2))
    }
    rows[[i]] <- tibble(
      comparison = comp_name,
      path = path_text(lhs, rhs),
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
  }
  bind_rows(rows)
}

extract_indirect <- function(comp_name, spec, fit) {
  pe <- parameterEstimates(fit, boot.ci.type = "perc", standardized = TRUE)
  ind <- pe %>% filter(op == ":=")
  if (nrow(ind) == 0) {
    return(tibble())
  }
  value_rows <- ind %>% filter(str_detect(lhs, "^ind_")) %>%
    mutate(
      comparison = comp_name,
      condition = case_when(
        str_ends(lhs, "_pre") ~ spec$condition_1,
        str_ends(lhs, "_post") ~ spec$condition_2,
        str_ends(lhs, "_CG") ~ spec$condition_1,
        str_ends(lhs, "_EG") ~ spec$condition_2,
        TRUE ~ NA_character_
      ),
      indirect_path = lhs %>%
        str_remove("^ind_") %>%
        str_remove("_(pre|post|CG|EG)$") %>%
        str_replace_all("_to_", " -> ")
    ) %>%
    transmute(
      comparison, condition, indirect_path,
      estimate = est, SE = se, CI_lower = ci.lower, CI_upper = ci.upper, p = pvalue
    )
  diff_rows <- ind %>% filter(str_detect(lhs, "^diff_ind_")) %>%
    mutate(
      indirect_path = lhs %>%
        str_remove("^diff_ind_") %>%
        str_replace_all("_to_", " -> "),
      comparison = comp_name,
      condition = paste(spec$condition_1, "minus", spec$condition_2)
    ) %>%
    transmute(
      comparison, condition, indirect_path,
      estimate = est, SE = se, CI_lower = ci.lower, CI_upper = ci.upper, p = pvalue
    )
  bind_rows(value_rows, diff_rows)
}

standard_fits <- list()
fit_tables <- list()
path_tables <- list()

for (nm in names(comparisons)) {
  message("Fitting standard model: ", nm)
  res <- fit_one(nm, comparisons[[nm]], bootstrap = 0)
  standard_fits[[nm]] <- res
  fit_tables[[nm]] <- fit_measures_one(nm, res$fit)
  path_tables[[nm]] <- extract_path_comparison(nm, comparisons[[nm]], res$fit)
}

fit_table <- bind_rows(fit_tables)
path_table <- bind_rows(path_tables)

write.xlsx(fit_table, file.path(results_dir, "01_pairwise_union_model_fit.xlsx"), overwrite = TRUE)
write.xlsx(path_table, file.path(results_dir, "02_pairwise_path_comparisons.xlsx"), overwrite = TRUE)

# Bootstrap indirect effects. 5000 bootstrap draws follow the analysis brief.
indirect_tables <- list()
for (nm in names(comparisons)) {
  message("Fitting bootstrap indirect-effects model: ", nm)
  res_boot <- fit_one(nm, comparisons[[nm]], bootstrap = 5000)
  indirect_tables[[nm]] <- extract_indirect(nm, comparisons[[nm]], res_boot$fit)
}
indirect_table <- bind_rows(indirect_tables)
write.xlsx(indirect_table, file.path(results_dir, "03_indirect_effects.xlsx"), overwrite = TRUE)

# -------------------------------------------------------------------------
# Exploratory training-experience analyses
# -------------------------------------------------------------------------
desc_stats <- long_df %>%
  group_by(time, group_simple) %>%
  summarise(
    across(
      all_of(experience_vars),
      list(n = ~ sum(!is.na(.x)), mean = ~ mean(.x, na.rm = TRUE), sd = ~ sd(.x, na.rm = TRUE),
           median = ~ median(.x, na.rm = TRUE), min = ~ min(.x, na.rm = TRUE), max = ~ max(.x, na.rm = TRUE)),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = -c(time, group_simple),
    names_to = c("variable", ".value"),
    names_pattern = "(.+)_(n|mean|sd|median|min|max)$"
  )

delta_df <- wide_df
for (v in c(experience_vars, acceptance_vars)) {
  delta_df[[paste0("delta_", v)]] <- delta_df[[paste0(v, "_post")]] - delta_df[[paste0(v, "_pre")]]
}

key_pairs <- tribble(
  ~experience_delta, ~acceptance_delta,
  "delta_EXP_fun", "delta_PP",
  "delta_EXP_happy", "delta_PP",
  "delta_EXP_no_frustration", "delta_PEOU",
  "delta_EXP_cognition", "delta_PU",
  "delta_EXP_daily", "delta_PU",
  "delta_EXP_health", "delta_PU",
  "delta_EXP_total", "delta_ACC_total"
)

cor_rows <- pmap_dfr(key_pairs, function(experience_delta, acceptance_delta) {
  bind_rows(lapply(c("CG", "EG", "All"), function(g) {
    dat <- if (g == "All") delta_df else delta_df %>% filter(group == g)
    x <- dat[[experience_delta]]
    y <- dat[[acceptance_delta]]
    ok <- complete.cases(x, y)
    ct <- if (sum(ok) >= 3) cor.test(x[ok], y[ok], method = "pearson") else NULL
    tibble(
      group = g,
      experience_delta = experience_delta,
      acceptance_delta = acceptance_delta,
      n = sum(ok),
      r = if (is.null(ct)) NA_real_ else unname(ct$estimate),
      p = if (is.null(ct)) NA_real_ else ct$p.value,
      ci_lower = if (is.null(ct)) NA_real_ else ct$conf.int[1],
      ci_upper = if (is.null(ct)) NA_real_ else ct$conf.int[2]
    )
  }))
})

reg_rows <- pmap_dfr(key_pairs, function(experience_delta, acceptance_delta) {
  bind_rows(lapply(c("CG", "EG", "All"), function(g) {
    dat <- if (g == "All") delta_df else delta_df %>% filter(group == g)
    dat <- dat %>% select(group, all_of(experience_delta), all_of(acceptance_delta)) %>% drop_na()
    if (nrow(dat) < 3) {
      return(tibble(
        group = g, outcome = acceptance_delta, predictor = experience_delta,
        n = nrow(dat), beta = NA_real_, SE = NA_real_, t = NA_real_, p = NA_real_,
        r_squared = NA_real_
      ))
    }
    names(dat)[names(dat) == experience_delta] <- "x"
    names(dat)[names(dat) == acceptance_delta] <- "y"
    fit <- lm(y ~ x, data = dat)
    sm <- summary(fit)
    tibble(
      group = g, outcome = acceptance_delta, predictor = experience_delta,
      n = nrow(dat), beta = coef(sm)["x", "Estimate"], SE = coef(sm)["x", "Std. Error"],
      t = coef(sm)["x", "t value"], p = coef(sm)["x", "Pr(>|t|)"],
      r_squared = sm$r.squared
    )
  }))
})

post_discomfort <- long_df %>%
  filter(time == "post") %>%
  mutate(
    discomfort_text = str_trim(as.character(discomfort)),
    has_discomfort = !is.na(discomfort_text) & discomfort_text != ""
  )

discomfort_counts <- post_discomfort %>%
  count(group_simple, has_discomfort, name = "n") %>%
  group_by(group_simple) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

discomfort_test <- {
  tab <- table(post_discomfort$group_simple, post_discomfort$has_discomfort)
  if (all(dim(tab) == c(2, 2))) {
    ft <- fisher.test(tab)
    tibble(test = "Fisher exact test", p = ft$p.value, odds_ratio = unname(ft$estimate))
  } else {
    tibble(test = "Fisher exact test", p = NA_real_, odds_ratio = NA_real_)
  }
}

classify_discomfort <- function(x) {
  x <- str_trim(as.character(x))
  case_when(
    is.na(x) | x == "" ~ "无记录",
    str_detect(x, regex("腿|脚|膝|腰|酸|痛|身体|肌肉|关节", ignore_case = TRUE)) ~ "腿/脚/膝/腰/身体酸痛",
    str_detect(x, regex("疲|累|乏", ignore_case = TRUE)) ~ "疲劳/累",
    str_detect(x, regex("紧张|压力|焦虑", ignore_case = TRUE)) ~ "紧张/压力",
    str_detect(x, regex("眼|视|视觉|头晕|晕", ignore_case = TRUE)) ~ "眼睛/视觉",
    str_detect(x, regex("操作|不会|难|困难|按键|控制", ignore_case = TRUE)) ~ "操作困难",
    TRUE ~ "其他"
  )
}

discomfort_categories <- post_discomfort %>%
  mutate(category = classify_discomfort(discomfort)) %>%
  count(group_simple, category, name = "n") %>%
  group_by(group_simple) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

wb4 <- createWorkbook()
addWorksheet(wb4, "experience_desc"); writeData(wb4, "experience_desc", desc_stats)
addWorksheet(wb4, "delta_data"); writeData(wb4, "delta_data", delta_df)
addWorksheet(wb4, "key_correlations"); writeData(wb4, "key_correlations", cor_rows)
addWorksheet(wb4, "key_regressions"); writeData(wb4, "key_regressions", reg_rows)
addWorksheet(wb4, "discomfort_counts"); writeData(wb4, "discomfort_counts", discomfort_counts)
addWorksheet(wb4, "discomfort_test"); writeData(wb4, "discomfort_test", discomfort_test)
addWorksheet(wb4, "discomfort_categories"); writeData(wb4, "discomfort_categories", discomfort_categories)
saveWorkbook(wb4, file.path(results_dir, "04_experience_exploratory.xlsx"), overwrite = TRUE)

# -------------------------------------------------------------------------
# Text summary
# -------------------------------------------------------------------------
sig_paths <- path_table %>%
  filter(!is.na(diff_p), diff_p < .05) %>%
  mutate(line = sprintf("%s: %s, Wald = %.3f, p = %.4f", comparison, path, diff_statistic, diff_p)) %>%
  pull(line)

sig_indirect <- indirect_table %>%
  filter(!str_detect(condition, "minus"), !is.na(p), p < .05) %>%
  mutate(line = sprintf("%s | %s | %s: est = %.3f, p = %.4f",
                        comparison, condition, indirect_path, estimate, p)) %>%
  pull(line)

sig_indirect_diff <- indirect_table %>%
  filter(str_detect(condition, "minus"), !is.na(p), p < .05) %>%
  mutate(line = sprintf("%s | %s | %s: diff = %.3f, p = %.4f",
                        comparison, condition, indirect_path, estimate, p)) %>%
  pull(line)

sig_exp <- cor_rows %>%
  filter(!is.na(p), p < .05) %>%
  mutate(line = sprintf("%s: %s with %s, r = %.3f, p = %.4f",
                        group, experience_delta, acceptance_delta, r, p)) %>%
  pull(line)

summary_lines <- c(
  "Pairwise union lavaan analysis summary",
  "======================================",
  "",
  "Important note: No modification indices were used, no model search was performed, and paths were fixed to the provided pairwise union lists.",
  "",
  "Model fit:",
  apply(fit_table, 1, function(x) {
    sprintf(
      "%s: chisq = %.3f, df = %s, chisq/df = %.3f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f, NFI = %.3f %s",
      x[["comparison"]], as.numeric(x[["chisq"]]), x[["df"]], as.numeric(x[["chisq_df"]]),
      as.numeric(x[["CFI"]]), as.numeric(x[["TLI"]]), as.numeric(x[["RMSEA"]]),
      as.numeric(x[["SRMR"]]), as.numeric(x[["NFI"]]), x[["cautious_interpretation"]]
    )
  }),
  "",
  "Significant path differences (Wald p < .05):",
  if (length(sig_paths) == 0) "None." else sig_paths,
  "",
  "Significant indirect effects (bootstrap p < .05):",
  if (length(sig_indirect) == 0) "None." else sig_indirect,
  "",
  "Significant indirect-effect differences (bootstrap p < .05):",
  if (length(sig_indirect_diff) == 0) "None." else sig_indirect_diff,
  "",
  "Exploratory training-experience correlations (p < .05):",
  if (length(sig_exp) == 0) "None." else sig_exp,
  "",
  "Discomfort reporting:",
  capture.output(print(discomfort_counts)),
  "",
  "Interpretation caution:",
  "If a path is significant in one condition and non-significant in another, this script treats it as a difference only when the path-difference Wald test is significant."
)
writeLines(summary_lines, file.path(results_dir, "analysis_summary.txt"), useBytes = TRUE)

writeLines(capture.output(sessionInfo()), file.path(results_dir, "session_info.txt"), useBytes = TRUE)

message("Analysis complete. Outputs saved to: ", results_dir)

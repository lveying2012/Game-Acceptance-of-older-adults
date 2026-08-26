project_dir <- "/Users/wangping/Desktop/dataAnalysis"
input_file <- file.path(project_dir, "results", "06_experience_acceptance_regression_FDR.xlsx")
figure_dir <- file.path(project_dir, "Figure")

png_file <- file.path(figure_dir, "Figure_experience_acceptance_dualpanel_v4.png")
pdf_file <- file.path(figure_dir, "Figure_experience_acceptance_dualpanel_v4.pdf")
svg_file <- file.path(figure_dir, "Figure_experience_acceptance_dualpanel_v4.svg")
caption_file <- file.path(figure_dir, "Figure_experience_acceptance_dualpanel_v4_caption.txt")
script_file <- file.path(project_dir, "scripts", "08.plot_experience_acceptance_dualpanel_v4.R")

r_lib <- "/Users/wangping/Documents/Codex/2026-07-09/r-lavaan-amos-r-amos-r/r_libs"
if (dir.exists(r_lib)) .libPaths(c(r_lib, .libPaths()))

required_pkgs <- c("openxlsx", "dplyr", "ggplot2")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing required R packages: ", paste(missing_pkgs, collapse = ", "))
}

suppressPackageStartupMessages({
  library(openxlsx)
  library(dplyr)
  library(ggplot2)
})

if (!file.exists(input_file)) stop("Input file not found: ", input_file)
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(project_dir, "scripts"), showWarnings = FALSE, recursive = TRUE)

# Copy existing figure outputs into the Figure folder if they exist. This keeps
# old figures available while leaving non-figure result files untouched.
old_figures <- c(
  file.path(project_dir, "results", "Figure_experience_acceptance_dualpanel.pdf"),
  file.path(project_dir, "results", "Figure_experience_acceptance_dualpanel.png"),
  file.path(project_dir, "results", "Figure_experience_acceptance_dualpanel.svg"),
  file.path(project_dir, "results", "Figure_experience_acceptance_dualpanel_caption.txt"),
  file.path(project_dir, "results", "Figure_experience_acceptance_dualpanel_v2.pdf"),
  file.path(project_dir, "results", "Figure_experience_acceptance_dualpanel_v2.png"),
  file.path(project_dir, "results", "Figure_experience_acceptance_dualpanel_v2_caption.txt")
)
existing_old_figures <- old_figures[file.exists(old_figures)]
if (length(existing_old_figures) > 0) {
  file.copy(existing_old_figures, figure_dir, overwrite = TRUE)
}

# -------------------------------------------------------------------------
# Read existing regression results only. This script does not rerun models.
# -------------------------------------------------------------------------
plot_dat <- read.xlsx(input_file, sheet = "main_regression_all")

needed_cols <- c("group", "outcome", "predictor", "p", "standardized_beta")
missing_cols <- setdiff(needed_cols, names(plot_dat))
if (length(missing_cols) > 0) {
  stop("main_regression_all is missing required columns: ", paste(missing_cols, collapse = ", "))
}

# If FDR p values are absent, recompute within each group across the 20
# predictor-level tests (10 outcomes x 2 predictors). This does not rerun any
# regression model.
if (!"p_FDR_within_group_20" %in% names(plot_dat)) {
  plot_dat <- plot_dat %>%
    group_by(group) %>%
    mutate(p_FDR_within_group_20 = p.adjust(p, method = "BH")) %>%
    ungroup()
}

outcome_order <- c(
  "delta_ACC_total", "delta_UB", "delta_ITU", "delta_PU", "delta_PEOU",
  "delta_PP", "delta_SN", "delta_IMG", "delta_OQ", "delta_RD"
)
outcome_labels <- c(
  delta_ACC_total = "ACC",
  delta_UB = "UB",
  delta_ITU = "ITU",
  delta_PU = "PU",
  delta_PEOU = "PEOU",
  delta_PP = "PP",
  delta_SN = "SN",
  delta_IMG = "IMG",
  delta_OQ = "OQ",
  delta_RD = "RD"
)

predictor_labels <- c(
  delta_EXP_happy = "Happy",
  delta_EXP_no_frustration = "Frustration"
)

group_labels <- c(
  CG = "Cognitive Game Group",
  EG = "Exergame Group"
)

color_happiness <- "#7B73D8"
color_frustration <- "#D95F32"
not_sig_color <- "#D9D9D9"

plot_dat <- plot_dat %>%
  filter(group %in% c("CG", "EG"),
         outcome %in% outcome_order,
         predictor %in% names(predictor_labels)) %>%
  mutate(
    group = factor(group, levels = c("CG", "EG"), labels = group_labels),
    predictor_label = factor(predictor_labels[predictor],
                             levels = c("Happy", "Frustration")),
    outcome = factor(outcome, levels = rev(outcome_order)),
    y_base = as.numeric(outcome),
    y_offset = ifelse(predictor_label == "Happy", 0.12, -0.12),
    y_position = y_base + y_offset,
    # Significance classification is based entirely on within-group FDR p values:
    # FDR-significant: p_FDR_within_group_20 < .05
    # Marginal/trend: .05 <= p_FDR_within_group_20 < .10
    # Not significant: p_FDR_within_group_20 >= .10
    significance_category = case_when(
      !is.na(p_FDR_within_group_20) & p_FDR_within_group_20 < .05 ~ "FDR-significant",
      !is.na(p_FDR_within_group_20) & p_FDR_within_group_20 < .10 ~ "Marginal/trend",
      TRUE ~ "Not significant"
    ),
    significance_category = factor(
      significance_category,
      levels = c("FDR-significant", "Marginal/trend", "Not significant")
    ),
    shape_value = ifelse(predictor_label == "Happy", 16, 17),
    point_color = case_when(
      significance_category == "Not significant" ~ not_sig_color,
      predictor_label == "Happy" ~ color_happiness,
      predictor_label == "Frustration" ~ color_frustration,
      TRUE ~ not_sig_color
    ),
    color_key = case_when(
      significance_category == "Not significant" ~ "Not significant",
      predictor_label == "Happy" ~ "Happy",
      predictor_label == "Frustration" ~ "Frustration",
      TRUE ~ "Not significant"
    ),
    point_alpha = case_when(
      significance_category == "FDR-significant" ~ 1.00,
      significance_category == "Marginal/trend" ~ 0.58,
      TRUE ~ 0.48
    ),
    point_size = case_when(
      significance_category == "FDR-significant" ~ 3.0,
      significance_category == "Marginal/trend" ~ 2.9,
      TRUE ~ 2.2
    )
  )

if (nrow(plot_dat) == 0) stop("No rows available for plotting after filtering.")

point_counts <- plot_dat %>%
  count(group, significance_category, name = "n") %>%
  arrange(group, significance_category)

p <- ggplot(plot_dat, aes(x = standardized_beta, y = y_position)) +
  geom_vline(xintercept = 0, color = "grey65", linewidth = 0.4) +
  geom_segment(
    aes(x = 0, xend = standardized_beta, y = y_position, yend = y_position),
    color = "grey82",
    linewidth = 0.35,
    alpha = 0.75
  ) +
  geom_point(
    aes(
      color = color_key,
      shape = predictor_label,
      alpha = significance_category,
      size = significance_category
    ),
    stroke = 0.7
  ) +
  facet_wrap(~ group, nrow = 1) +
  coord_cartesian(xlim = c(-0.3, 1.0)) +
  scale_x_continuous(
    breaks = seq(-0.2, 1.0, by = 0.2),
    limits = NULL,
    labels = function(x) {
      x[abs(x) < 1e-10] <- 0
      sprintf("%.1f", x)
    }
  ) +
  scale_y_continuous(
    breaks = seq_along(rev(outcome_order)),
    labels = outcome_labels[rev(outcome_order)],
    expand = expansion(mult = c(0.04, 0.04))
  ) +
  scale_shape_manual(
    values = c(Happy = 16, Frustration = 17),
    name = "Predictor",
    guide = "none"
  ) +
  scale_color_manual(
    values = c(Happy = color_happiness, Frustration = color_frustration, "Not significant" = not_sig_color),
    breaks = c("Happy", "Frustration"),
    name = "Predictor"
  ) +
  scale_alpha_manual(
    values = c("FDR-significant" = 1.00, "Marginal/trend" = 0.58, "Not significant" = 0.48),
    breaks = c("FDR-significant", "Marginal/trend", "Not significant"),
    labels = c(
      "Significant",
      "Marginal trend",
      "Not significant"
    ),
    name = "Significance"
  ) +
  scale_size_manual(
    values = c("FDR-significant" = 3.0, "Marginal/trend" = 2.9, "Not significant" = 2.2),
    guide = "none"
  ) +
  labs(
    x = expression("Standardized regression coefficient (" * beta * ")"),
    y = "Acceptance outcome"
  ) +
  guides(
    color = guide_legend(order = 1, override.aes = list(shape = c(16, 17), alpha = 1, size = 3.0)),
    alpha = guide_legend(order = 2, override.aes = list(shape = 16, color = "black", size = 3.0))
  ) +
  theme_classic(base_family = "sans", base_size = 11) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    strip.background = element_blank(),
    strip.text = element_text(face = "bold", size = 11),
    axis.title.x = element_text(size = 11, margin = margin(t = 8)),
    axis.title.y = element_text(size = 11, margin = margin(r = 8)),
    axis.text = element_text(color = "black", size = 9.5),
    axis.line = element_line(color = "black", linewidth = 0.35),
    axis.ticks = element_line(color = "black", linewidth = 0.3),
    panel.spacing.x = unit(1.0, "lines"),
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 9.5),
    legend.text = element_text(size = 9),
    legend.key.height = unit(0.45, "cm"),
    legend.key.width = unit(0.55, "cm")
  )

ggsave(png_file, p, width = 7.8, height = 5.2, units = "in", dpi = 600, bg = "white")
ggsave(pdf_file, p, width = 7.8, height = 5.2, units = "in", device = "pdf", bg = "white")
svg(svg_file, width = 7.8, height = 5.2, bg = "white", family = "sans")
print(p)
dev.off()

caption <- c(
  "Suggested title: Exploratory associations between changes in training experience and changes in acceptance outcomes.",
  "",
  "Figure X. Exploratory within-group associations between changes in training experience and changes in acceptance outcomes in the cognitive game and exergame groups. Points represent standardized regression coefficients from the main regression models including Happy and Frustration as simultaneous predictors. Horizontal grey segments connect the zero reference line to each coefficient estimate. Colors and shapes indicate predictors: purple circles represent Happy and red-orange triangles represent Frustration. Filled or high-opacity symbols indicate FDR-significant associations (pFDR < .05). Semi-transparent colored symbols indicate marginal/trend associations based on FDR-corrected p values (.05 \u2264 pFDR < .10). Light grey symbols indicate non-significant associations (pFDR \u2265 .10). Frustration scores were reverse-coded, such that higher values indicate lower frustration and a more positive training experience. ACC = total acceptance score; UB = usage behavior; ITU = intention to use; PU = perceived usefulness; PEOU = perceived ease of use; PP = perceived playfulness; SN = subjective norm; IMG = image; OQ = output quality; RD = result demonstrability.",
  "",
  "Note. The plotted Frustration predictor corresponds to the original no-frustration / frustration-free experience score; therefore, positive coefficients indicate that greater increases in frustration-free experience (i.e., lower frustration) were associated with greater increases in acceptance outcomes."
)
writeLines(caption, caption_file, useBytes = TRUE)

cat("Point counts by group and significance category:\n")
print(point_counts)
cat("\nDual-panel coefficient plot v4 completed.\n")
cat("PNG:", png_file, "\n")
cat("PDF:", pdf_file, "\n")
cat("SVG:", svg_file, "\n")
cat("Caption:", caption_file, "\n")
cat("Script:", script_file, "\n")

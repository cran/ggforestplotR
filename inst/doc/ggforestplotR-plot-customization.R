## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 8.5,
  fig.height = 5.5
)

## ----setup--------------------------------------------------------------------
library(ggforestplotR)
library(ggplot2)

## ----facet-right--------------------------------------------------------------
coefs <- data.frame(
  term = c("Age", "BMI", "Smoking", "Stage II", "Stage III"),
  estimate = c(0.12, -0.10, 0.18, 0.30, 0.46),
  conf.low = c(0.03, -0.18, 0.04, 0.10, 0.18),
  conf.high = c(0.21, 0.02, 0.32, 0.50, 0.74),
  sample_size = c(120, 115, 98, 87, 83),
  p_value = c(0.04, 0.15, 0.29, 0.001, 0.075),
  section = c("Clinical", "Clinical", "Clinical", "Tumor", "Tumor")
)


ggforestplot(
  coefs,
  facet = "section",
  facet_strip_position = "right",
  striped_rows = TRUE
)

## ----labels-and-style---------------------------------------------------------
ggforestplot(
  coefs,
  term_labels = c("Smoking" = "Smoking status"),
  sort_terms = "descending",
  striped_rows = TRUE,
  stripe_fill = "grey94",
  stripe_alpha = 0.6,
  ref_colour = "grey40"
) +
  labs(x = "Coefficient (95% CI)", y = NULL) +
  theme(axis.text = element_text(size = 10))

## ----forest-theme-------------------------------------------------------------
styled_data <- data.frame(
  term = c("Treatment", "Control", "Active", "Age"),
  estimate = c(NA, NA, 1.35, 1.02),
  conf.low = c(NA, NA, 1.10, 1.01),
  conf.high = c(NA, NA, 1.66, 1.03),
  row_type = c("header", "reference", "estimate", "estimate")
)

styled_plot <- ggforestplot(
  styled_data, row_type = "row_type", exponentiate = TRUE,
  striped_rows = TRUE
) +
  forest_theme(
    base_family = "serif",
    text_size = 3.5,
    row_header_fontface = "bold",
    reference_fontface = "italic",
    reference_colour = "grey40"
  )

styled_plot +
  add_split_table(
    left_columns = "term",
    right_columns = c("estimate", "ci"),
    header_colour = "navy",
    header_text_size = 12,
    reference_text = "Ref."
  )

## ----direct-text-styles-------------------------------------------------------
add_forest_table(
  styled_plot,
  columns = c("term", "estimate"),
  text_family = "sans",
  text_fontface = "plain",
  header_fontface = "bold.italic",
  reference_fontface = "bold",
  row_header_colour = "navy"
)

## ----separators---------------------------------------------------------------
block_coefs <- data.frame(
  term = c("race_black", "race_white", "race_other", "age", "bmi"),
  label = c("Black", "White", "Other", "Age", "BMI"),
  estimate = c(0.24, 0.08, -0.04, 0.12, -0.09),
  conf.low = c(0.10, -0.04, -0.18, 0.03, -0.17),
  conf.high = c(0.38, 0.20, 0.10, 0.21, -0.01),
  variable_block = c("Race", "Race", "Race", "Age", "BMI")
)

ggforestplot(
  block_coefs,
  label = "label",
  separate_groups = "variable_block",
  separate_lines = TRUE,
  striped_rows = TRUE
)

## ----left-side-table----------------------------------------------------------
ggforestplot(
  coefs,
  facet = "section",
  facet_strip_position = "right",
  p.value = "p_value",
  striped_rows = TRUE,
  term_labels = c("Smoking" = "Smoking status")
) +
  add_forest_table(
    columns = c("term", "sample_size", "estimate", "p_value"),
    column_labels = c("term" = "Variable", "sample_size" = "N",
                      "estimate" = "Beta (95% CI)", "p_value" = "P-value")
  )

## -----------------------------------------------------------------------------
ggforestplot(
  coefs,
  n = "sample_size",
  p.value = "p_value",
  striped_rows = TRUE
) +
  add_forest_table(
    position = "left",
    grid_lines = TRUE,
    grid_line_linetype = 2,
    grid_line_colour = "red"
  )

## ----split-table--------------------------------------------------------------
ggforestplot(
  coefs,
  n = "sample_size",
  p.value = "p_value",
  striped_rows = TRUE
) +
  scale_x_continuous(limits = c(-.8,.8)) +
  add_split_table(
    left_columns = c("term","n"),
    right_columns = c("estimate","p"),
    column_labels = c("estimate" = "Beta [95% CI]"),
    estimate_fmt = "{estimate} [{conf.low}, {conf.high}]",
    estimate_digits = 2,
    interval_digits = 3,
    p_digits = 2
  )

## ----function-formatters------------------------------------------------------
format_data <- data.frame(
  term = c("Age", "BMI"),
  estimate = c(0.31, -0.24),
  conf.low = c(0.12, -0.40),
  conf.high = c(0.56, -0.08),
  p.value = c(0.0004, 0.023),
  prevalence = c(0.1543, 0.2871)
)

ggforestplot(format_data, p.value = "p.value", staple_width = 0.1) +
  add_split_table(
    left_columns = c("term", "prevalence"),
    right_columns = c("estimate", "p"),
    formatters = list(
      estimate = function(x) sprintf("%.1f", x),
      ci = function(x) sprintf("%.3f", x),
      p = function(x) ifelse(x < 0.001, "<0.001", sprintf("%.3f", x)),
      prevalence = function(x) sprintf("%.1f%%", 100 * x)
    ),
    estimate_fmt = "{estimate} [{conf.low}, {conf.high}]"
  )

## ----comparison---------------------------------------------------------------
comparison_coefs <- data.frame(
  term = rep(c("Age", "BMI", "Smoking", "Stage II", "Stage III"), 2),
  estimate = c(0.12, -0.10, 0.18, 0.30, 0.46, 0.08, -0.05, 0.24, 0.40, 0.58),
  conf.low = c(0.03, -0.18, 0.04, 0.10, 0.18, 0.00, -0.13, 0.10, 0.20, 0.30),
  conf.high = c(0.21, -0.02, 0.32, 0.50, 0.74, 0.16, 0.03, 0.38, 0.60, 0.86),
  model = rep(c("A", "B"), each = 5)
)

ggforestplot(
  comparison_coefs,
  group = "model",
  striped_rows = TRUE,
  dodge_width = 0.5
) +
  theme(legend.position = "top") +
  scale_color_manual(values = c("#1F968BFF", "#453781FF")) +
  labs(color = "Model") +
  add_forest_table(
    column_labels = c("term" = "Term",
                      "model" = "Model",
                      "estimate"  = "Estimate (95% CI)")
    )

## ----marker-sizes-------------------------------------------------------------
ggforestplot(coefs, point_size = "sample_size", point_shape = 15) +
  scale_size_area(max_size = 5) +
  labs(size = "Sample size")

## ----truncate-intervals-------------------------------------------------------
ggforestplot(coefs, ci_limits = c(-0.2, 0.6), ci_arrows = TRUE,
             striped_rows = TRUE) +
  add_forest_table(columns = c("term", "estimate"))

## ----widths-and-favors--------------------------------------------------------
publication_plot <- ggforestplot(
  coefs, p.value = "p_value", striped_rows = TRUE
) +
  theme(axis.title.y = element_blank()) +
  add_split_table(
    left_columns = "term",
    right_columns = c("estimate", "p"),
    left_width = 1,
    plot_width = 4,
    right_width = 2
  ) +
  add_favors(left = "Lower outcome", right = "Higher outcome")

publication_plot

## ----save-figure, eval=FALSE--------------------------------------------------
# ggsave("forest-plot.pdf", publication_plot, width = 10, height = 6)
# ggsave(
#   "forest-plot.png", publication_plot,
#   width = 10, height = 6, dpi = 300, bg = "white"
# )


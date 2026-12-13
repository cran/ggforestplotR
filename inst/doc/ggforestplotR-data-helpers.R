## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 8,
  fig.height = 4.5
)

## ----setup--------------------------------------------------------------------
library(ggforestplotR)
library(ggplot2)

## ----as-forest-data-----------------------------------------------------------
raw_coefs <- data.frame(
  variable = c("Age", "BMI", "Treatment"),
  beta = c(0.10, -0.08, 0.34),
  lower = c(0.02, -0.16, 0.12),
  upper = c(0.18, 0.00, 0.56),
  display = c("Age", "BMI", "Treatment"),
  section = c("Clinical", "Clinical", "Treatment"),
  sample_size = c(120, 115, 98),
  p_value = c(0.04, 0.15, 0.001)
)

forest_ready <- as_forest_data(
  data = raw_coefs,
  term = "variable",
  estimate = "beta",
  conf.low = "lower",
  conf.high = "upper",
  label = "display",
  facet = "section",
  n = "sample_size",
  p.value = "p_value",
  estimate_scale = "identity",
  effect_label = "Beta",
  conf.level = 0.95
)

## ----inspect-forest-metadata--------------------------------------------------
forest_metadata(forest_ready)[c(
  "estimate_scale", "axis_transform", "effect_label", "conf_level",
  "reference_value", "source_model", "source_package", "source_columns"
)]

## ----helper-to-plot-----------------------------------------------------------
ggforestplot(forest_ready)

## ----structured-rows----------------------------------------------------------
structured <- data.frame(
  term = c("Female", "Male", "Clinical", "Age", "", "Overall"),
  estimate = c(NA, 1.42, NA, 1.03, NA, 1.18),
  conf.low = c(NA, 1.10, NA, 1.01, NA, 1.04),
  conf.high = c(NA, 1.84, NA, 1.05, NA, 1.34),
  subgroup = c("Sex", "Sex", NA, NA, NA, NA),
  row_type = c("reference", "estimate", "header", "estimate", "spacer",
               "summary")
)

ggforestplot(
  structured,
  subgroup = "subgroup",
  row_type = "row_type",
  exponentiate = TRUE,
  striped_rows = TRUE
) +
add_split_table(
  left_columns = "term",
  right_columns = c("estimate"),
  reference_text = "Reference"
)

## ----mixed-subgroups----------------------------------------------------------
mixed_coefs <- tibble::tribble(
  ~term,    ~subgroup, ~estimate, ~conf.low, ~conf.high,
  "Age",    NA_character_, 1.03,      1.01,       1.05,
  "White",  "Race",        1.01,      0.95,       1.07,
  "Black",  "Race",        0.89,      0.80,       0.99,
  "BMI",    NA_character_, 0.97,      0.94,       1.00,
  "Female", "Sex",         0.96,      0.89,       1.04,
  "Male",   "Sex",         0.98,      0.92,       1.06
)

ggforestplot(
  mixed_coefs,
  term = "term",
  subgroup = "subgroup",
  estimate = "estimate",
  conf.low = "conf.low",
  conf.high = "conf.high",
  exponentiate = TRUE,
  striped_rows = TRUE
) +
  add_forest_table()


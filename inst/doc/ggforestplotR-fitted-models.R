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

## ----direct-model-------------------------------------------------------------
fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)
ggforestplot(fit, term_labels = c("wt" = "Weight")) +
  add_forest_table()

## ----tidy-model---------------------------------------------------------------
fit <- lm(mpg ~ wt + hp + qsec, data = mtcars)

model_ready <- as_forest_data(fit)

## ----helper-to-plot-model-----------------------------------------------------
ggforestplot(model_ready)

## ----logistic-model-----------------------------------------------------------
logit_fit <- glm(am ~ mpg + cyl, data = mtcars, family = binomial())
ggforestplot(logit_fit, striped_rows = TRUE) + add_forest_table()

## ----survival-model-----------------------------------------------------------
cox_fit <- survival::coxph(
  survival::Surv(time, status == 2) ~ ph.ecog + sex,
  data = survival::lung
)
ggforestplot(cox_fit, striped_rows = TRUE) + add_forest_table()

## ----mixed-model--------------------------------------------------------------
mixed_fit <- lme4::lmer(
  Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy
)
ggforestplot(mixed_fit) +
  add_forest_table()

## ----bind-models, fig.width=8, fig.height=4.5, dpi=300, message=FALSE---------
fit1 <- lm(mpg ~ cyl, data = mtcars)
fit2 <- lm(mpg ~ cyl + qsec, data = mtcars)
fit3 <- lm(mpg ~ cyl + qsec + wt, data = mtcars)

bound_models <- bind_forest_models(
  list(fit1, fit2, fit3),
  model_labels = c("Unadjusted", "Adjusted", "Fully Adjusted")
)

ggforestplot(bound_models, striped_rows = TRUE, p.value = "p.value") +
  scale_x_continuous(limits = c(-6, 2)) +
  theme(legend.position = "top") +
  scale_color_manual(values = c("#1F968BFF", "#453781FF", "#10A53dFF")) +
  add_forest_table(
    columns = c("term", "model", "estimate", "p.value"),
    p_digits = 4
  )

## ----model-subgroup-effects---------------------------------------------------
interaction_fit <- lm(wt ~ hp + mpg * factor(cyl) + qsec, data = mtcars)

subgroup_ready <- tidy_forest_model(
  interaction_fit,
  subgroup = "auto",
  focal = "mpg"
)

as.data.frame(subgroup_ready)[, c(
  "term", "subgroup", "estimate", "conf.low", "conf.high", "p.value"
)]

ggforestplot(subgroup_ready, striped_rows = TRUE) +
  add_forest_table(columns = c("term", "estimate", "p"))

## ----explicit-model-subgroup-effects------------------------------------------
tidy_forest_model(
  interaction_fit,
  subgroup = "cyl",
  focal = "mpg"
)

## ----model-subgroup-level-p-values--------------------------------------------
level_p_ready <- tidy_forest_model(
  interaction_fit,
  subgroup = "auto",
  focal = "mpg",
  p_method = "level"
)

ggforestplot(level_p_ready, striped_rows = TRUE) +
  add_forest_table(columns = c("term", "estimate", "p"))

## ----subgroup-categorical, message=FALSE, warning=FALSE-----------------------
fit2 <- lm(wt ~ as.factor(gear)*as.factor(cyl) + hp + am, data = mtcars)

fit2 |>
  tidy_forest_model(subgroup = "gear", focal = "cyl", p_method = "level") |>
  ggforestplot(striped_rows = TRUE) +
  theme(legend.position = "top") +
  add_forest_table(columns = c("term", "estimate", "p.value"))

## ----marginaleffects-comparisons, eval = requireNamespace("marginaleffects", quietly = TRUE), message=FALSE, warning=FALSE----
logit_fit <- glm(am ~ hp + wt + factor(cyl), data = mtcars, family = binomial())

ratios <- marginaleffects::avg_comparisons(
  logit_fit,
  comparison = "lnratioavg",
  transform = exp
)

ggforestplot(ratios, 
             subgroup = "term", 
             term_labels = c(hp = "Horsepower",
                             wt = "Weight", cyl = "Cylinders")) +
  add_forest_table(columns = c("term", "estimate", "ci", "p"))

## ----marginaleffects-by, eval = requireNamespace("marginaleffects", quietly = TRUE), message=FALSE, warning=FALSE----
interaction_lm <- lm(mpg ~ wt * factor(am) + hp, data = mtcars)

marginaleffects::avg_comparisons(interaction_lm, variables = c("wt", "hp"), 
                                 by = "am") |>
  ggforestplot(group = "am") +
  theme(legend.position = "top")

## ----emmeans-pairs, eval = requireNamespace("emmeans", quietly = TRUE), message=FALSE----
warp_fit <- lm(breaks ~ wool * tension, data = warpbreaks)
tension_means <- emmeans::emmeans(warp_fit, ~ tension | wool)

ggforestplot(pairs(tension_means), facet = "wool") +
  add_forest_table(columns = c("term", "estimate", "ci", "p"))

## ----gtsummary-merge, eval = requireNamespace("gtsummary", quietly = TRUE) && requireNamespace("broom.helpers", quietly = TRUE), message=FALSE, warning=FALSE----
trial <- gtsummary::trial
trial_vars <- trial[c("response", "age", "grade", "trt")]

crude <- gtsummary::tbl_uvregression(
  trial_vars,
  method = glm,
  y = response,
  method.args = list(family = binomial),
  exponentiate = TRUE
)
adjusted <- glm(response ~ age + grade + trt, 
                data = trial, family = binomial()) |>
  gtsummary::tbl_regression(exponentiate = TRUE)

gtsummary::tbl_merge(list(crude, adjusted), 
                     tab_spanner = c("**Crude**", "**Adjusted**")) |>
  ggforestplot(striped_rows = TRUE) +
  theme(legend.position = "top") +
  add_forest_table(columns = c("term", "group", "estimate", "ci"))


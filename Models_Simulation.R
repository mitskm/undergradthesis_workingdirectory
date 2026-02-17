library(readr)
library(dplyr)
library(cjoint)
library(survival)
library(sandwich)
library(lmtest)
library(modelsummary)
library(kableExtra)
library(broom)

df <- read.csv("simulated_conjoint_stacked.csv")

df_for_amce <- df |>
  mutate(
    Collaboration     = factor(Collaboration,     levels = c(0, 1), labels = c("Liberal", "Illiberal")),
    Economic          = factor(Economic,          levels = c(0, 1), labels = c("Liberal", "Illiberal")),
    Freedom_of_Speech = factor(Freedom_of_Speech, levels = c(0, 1), labels = c("Liberal", "Illiberal")),
    Surveillance      = factor(Surveillance,      levels = c(0, 1), labels = c("Liberal", "Illiberal"))
  )

res_amce <- amce(
  data = df_for_amce,
  formula = Y ~ Collaboration + Economic + Freedom_of_Speech + Surveillance,
  respondent.id = "Respondent ID"
)

amce_table_df <- tryCatch(
  as.data.frame(summary(res_amce)),
  error = function(e) broom::tidy(res_amce)
)

clogit_model <- clogit(
  Y ~ Collaboration + Economic + Freedom_of_Speech + Surveillance +
    strata(RespTask),
  data = df
)

logit <- glm(
  Y ~ Collaboration + Economic + Freedom_of_Speech + Surveillance +
    Age + factor(Sex) + factor(Candidate),
  data = df,
  family = binomial(link = "logit")
)

V_clust <- vcovCL(logit, cluster = df[["Respondent ID"]])

est <- coeftest(logit, vcov. = V_clust)

or_table <- data.frame(
  Term = rownames(est),
  OR = exp(est[, 1]),
  RobustSE_logodds = est[, 2],
  z = est[, 3],
  p = est[, 4],
  row.names = NULL
)

p_hat <- predict(logit, type = "response")
scale_term <- mean(p_hat * (1 - p_hat))

beta_hat <- coef(logit)
AME <- beta_hat * scale_term
AME_var <- (scale_term^2) * diag(V_clust)
AME_se <- sqrt(AME_var)

ame_table <- data.frame(
  Term = names(beta_hat),
  AME = AME,
  SE = AME_se,
  z = AME / AME_se,
  p = 2 * pnorm(-abs(AME / AME_se)),
  row.names = NULL
)

out_dir <- "tables_tex"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

amce_tex <- kbl(
  amce_table_df,
  format   = "latex",
  booktabs = TRUE,
  caption  = "AMCE estimates (respondent-clustered SEs)",
  label    = "tab:amce"
) |>
  kable_styling(latex_options = "hold_position")

writeLines(amce_tex, file.path(out_dir, "amce_table.tex"))

modelsummary(
  list("Conditional logit" = clogit_model),
  stars  = TRUE,
  fmt    = 3,
  output = file.path(out_dir, "clogit_table.tex")
)

modelsummary(
  list("Logit (clustered SEs)" = logit),
  vcov   = list("Logit (clustered SEs)" = V_clust),
  stars  = TRUE,
  fmt    = 3,
  output = file.path(out_dir, "logit_table.tex")
)

modelsummary(
  list("Logit (Odds Ratios)" = logit),
  vcov         = list("Logit (Odds Ratios)" = V_clust),
  exponentiate = TRUE,
  stars        = TRUE,
  fmt          = 3,
  output       = file.path(out_dir, "logit_oddsratios_table.tex")
)

or_tex <- kbl(
  or_table,
  format   = "latex",
  booktabs = TRUE,
  caption  = "Odds ratios (clustered SEs on log-odds scale)",
  label    = "tab:or_manual"
) |>
  kable_styling(latex_options = "hold_position")

writeLines(or_tex, file.path(out_dir, "odds_ratios_table.tex"))

ame_tex <- kbl(
  ame_table,
  format   = "latex",
  booktabs = TRUE,
  caption  = "Manual Average Marginal Effects (clustered delta-method SEs)",
  label    = "tab:ame"
) |>
  kable_styling(latex_options = "hold_position")

writeLines(ame_tex, file.path(out_dir, "ame_table.tex"))

cat("\nAll LaTeX tables saved in:", normalizePath(out_dir), "\n")
print(list.files(out_dir, pattern = "\\.tex$", full.names = TRUE))
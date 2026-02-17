library(DeclareDesign)
library(tidyverse)
library(rdss)    # for helper functions
library(cjoint)
library(readr)
# Design features
N_subjects <- 600
N_tasks <- 1

# Attributes and levels
levels_list <- list(
  collaboration = c("Liberal", "Illiberal"),
  freetrading   = c("Liberal", "Illiberal"),
  freedomofspeech  = c("Liberal", "Illiberal"),
  surveillance   = c("Liberal", "Illiberal")
)

# Conjectured utility function (Illiberal preferred, equal weights)
conjoint_utility <- function(data) {
  data |>
    mutate(
      U =
        0.25 * (collaboration == "Illiberal") +
        0.25 * (freetrading  == "Illiberal") +
        0.25 * (freedomofspeech  == "Illiberal") +
        0.25 * (surveillance   == "Illiberal") +
        uij
    )
}

# Declare conjoint design
conjoint_design_equal_illiberal <-
  declare_model(
    subject = add_level(N = N_subjects),
    task    = add_level(N = N_tasks, task = 1:N_tasks),
    profile = add_level(
      N = 2,
      profile = 1:2,
      uij = rnorm(N, sd = 1)
    )
  ) +
  declare_inquiry(
    handler = conjoint_inquiries,
    levels_list = levels_list,
    utility_fn = conjoint_utility
  ) +
  declare_assignment(
    handler = conjoint_assignment,
    levels_list = levels_list
  ) +
  declare_measurement(
    handler = conjoint_measurement,
    utility_fn = conjoint_utility
  ) +
  declare_estimator(
    choice ~ collaboration + freetrading + freedomofspeech + surveillance,
    respondent.id = "subject",
    .method = amce
  )

# Diagnose design
diagnosis_equal_illiberal <-
  diagnose_design(conjoint_design_equal_illiberal)

diagnosis_tasks_by_n <-
  conjoint_design_equal_illiberal |>
  redesign(
    N_subjects = c(500, 600, 700, 800),
    N_tasks    = c(1, 2, 3, 4)
  ) |>
  diagnose_designs()
View(reshape_diagnosis(diagnosis_tasks_by_n ))
library(tidyverse)

diag_df <- reshape_diagnosis(diagnosis_tasks_by_n)
diag_summary <- diag_df |>
  group_by(N_subjects, N_tasks) |>
  summarise(mean_power = mean(power), .groups = "drop")

ggplot(
  diag_summary,
  aes(x = N_subjects, y = mean_power, color = factor(N_tasks))
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    x = "Number of respondents",
    y = "Mean power (across attributes)",
    color = "Number of tasks",
    title = "Average power by sample size and tasks"
  ) +
  theme_minimal(base_size = 13)
View(diag_df)
library(tidyverse)

diag_clean <- diag_df |>
  # keep only rows where Power looks like a number (e.g., 0.58, 0.94)
  filter(str_detect(Power, "^\\s*\\d*\\.?\\d+\\s*$")) |>
  mutate(
    Power = as.numeric(Power),
    N_subjects = as.integer(N_subjects),
    N_tasks = as.integer(N_tasks)
  )

diag_summary <- diag_clean |>
  group_by(N_subjects, N_tasks) |>
  summarise(mean_power = mean(Power), .groups = "drop")

ggplot(
  diag_summary,
  aes(x = N_subjects, y = mean_power, color = factor(N_tasks), group = N_tasks)
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    x = "Number of respondents",
    y = "Mean statistical power",
    color = "Number of tasks"
  ) +
  theme_minimal(base_size = 13)


write.csv(diag_df,
          "all_simulated_models.csv",
          row.names = FALSE)


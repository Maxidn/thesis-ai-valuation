# =========================
# Timing ANOVA (Section 5.5)
# =========================

# Set your working directory to the folder containing the authorized input data.
library(dplyr)
library(lme4)
library(lmerTest)

# Important for Type III ANOVA with factors
options(contrasts = c("contr.sum", "contr.poly"))

# Load dataset
df2 <- read.csv("scenarioresponses_cleaned_demo_no_or_one_repeats_with_1_minus_npv.csv")

# Make sure relevant variables are numeric
df2 <- df2 %>%
  mutate(
    ic_minus_he     = as.numeric(ic_minus_he),
    human_input_time = as.numeric(human_input_time),
    ai_slider_time   = as.numeric(ai_slider_time),
    payment_time     = as.numeric(payment_time),
    scenario_time    = as.numeric(scenario_time)
  )

# Create gap groups
df_time <- df2 %>%
  mutate(
    gap_group = case_when(
      ic_minus_he < 0.2 ~ "<0.2",
      ic_minus_he > 0.5 & ic_minus_he < 0.7 ~ "0.5-0.7",
      ic_minus_he > 0.9 & ic_minus_he < 1.1 ~ "0.9-1.1",
      ic_minus_he > 1.4 ~ ">1.4",
      TRUE ~ NA_character_
    ),
    gap_group   = factor(gap_group, levels = c("<0.2", "0.5-0.7", "0.9-1.1", ">1.4")),
    screen_type = factor(screen_type),
    session_key = factor(session_key)
  ) %>%
  filter(!is.na(gap_group))

# Median time per participant x gap group
med_times <- df_time %>%
  group_by(session_key, screen_type, gap_group) %>%
  summarise(
    med_human_input = median(human_input_time, na.rm = TRUE),
    med_ai_slider   = median(ai_slider_time,   na.rm = TRUE),
    med_payment     = median(payment_time,     na.rm = TRUE),
    med_scenario    = median(scenario_time,    na.rm = TRUE),
    .groups = "drop"
  )

# Function to fit mixed model and return Type III ANOVA table
run_anova_F <- function(df, yvar) {
  f <- as.formula(paste0(yvar, " ~ screen_type * gap_group + (1 | session_key)"))
  m <- lmer(f, data = df, REML = FALSE)
  
  a <- as.data.frame(anova(m, type = 3))
  a$Effect <- rownames(a)
  rownames(a) <- NULL
  
  names(a) <- make.names(names(a))
  
  a %>%
    filter(Effect %in% c("screen_type", "gap_group", "screen_type:gap_group")) %>%
    mutate(time_metric = yvar) %>%
    select(time_metric, Effect, NumDF, DenDF, F.value, Pr...F.)
}


anova_time_F <- dplyr::bind_rows(
  run_anova_F(med_times, "med_human_input"),
  run_anova_F(med_times, "med_ai_slider"),
  run_anova_F(med_times, "med_payment"),
  run_anova_F(med_times, "med_scenario")
)

anova_time_F <- as.data.frame(anova_time_F)
anova_time_F

# Means of participant medians by screen x gap
tab <- med_times %>%
  group_by(screen_type, gap_group) %>%
  summarise(
    n_participants = n_distinct(session_key),
    mean_med_human_input = mean(med_human_input, na.rm = TRUE),
    mean_med_ai_slider   = mean(med_ai_slider,   na.rm = TRUE),
    mean_med_payment     = mean(med_payment,     na.rm = TRUE),
    mean_med_scenario    = mean(med_scenario,    na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(screen_type, gap_group)

options(width = 200)
print(tab, n = 100)

# Set your working directory to the folder containing the authorized input data.
getwd()

library(dplyr)
library(lme4)
library(lmerTest)

# =========================
# Load and prepare data
# =========================

df <- read.csv("scenarioresponses_cleaned_demo_no_or_one_repeats_with_1_minus_npv.csv")

df <- df %>%
  rename(one_minus_npv = X1.NPV)

df2 <- df %>%
  mutate(
    session_key = as.factor(session_key),
    scenario_index = as.factor(scenario_index),
    screen_type = as.factor(screen_type),

    value_human = as.numeric(value_human),
    value_ai    = as.numeric(value_ai),
    price_ai    = as.numeric(price_ai),

    prob_false_news = as.numeric(prob_false_news) / 100,

    v_fn = as.numeric(v_fn),
    v_tp = as.numeric(v_tp),
    v_fp = as.numeric(v_fp),
    v_tn = as.numeric(v_tn),

    p_tp          = as.numeric(p_tp) / 100,
    p_fp          = as.numeric(p_fp) / 100,
    PPV           = as.numeric(PPV) / 100,
    one_minus_npv = as.numeric(one_minus_npv) / 100,

    ic_minus_he = as.numeric(ic_minus_he),

    perf_pos = ifelse(screen_type == "1", p_tp, PPV),
    perf_neg = ifelse(screen_type == "1", p_fp, one_minus_npv)
  )

# Separate datasets for each screen type

df_screen1 <- df2 %>% filter(screen_type == "1")
df_screen2 <- df2 %>% filter(screen_type == "2")

# =========================
# Model helpers
# =========================

run_model_set <- function(data_full, data_s1, data_s2, outcome_name) {
  pooled_formula <- as.formula(
    paste0(
      outcome_name,
      " ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he + ",
      "screen_type:v_fn + screen_type:v_tp + screen_type:perf_pos + ",
      "screen_type:perf_neg + screen_type:ic_minus_he + ",
      "(1 + ic_minus_he | session_key)"
    )
  )

  screen_formula <- as.formula(
    paste0(
      outcome_name,
      " ~ v_fn + v_tp + perf_pos + perf_neg + ic_minus_he + ",
      "(1 + ic_minus_he | session_key)"
    )
  )

  pooled_model <- lmer(
    pooled_formula,
    data = data_full,
    REML = FALSE
  )

  screen1_model <- lmer(
    screen_formula,
    data = data_s1,
    REML = FALSE
  )

  screen2_model <- lmer(
    screen_formula,
    data = data_s2,
    REML = FALSE
  )

  list(
    pooled_interaction = pooled_model,
    screen1_only = screen1_model,
    screen2_only = screen2_model
  )
}

print_model_block <- function(model_list, label) {
  cat("\n========================================\n")
  cat(label, "- POOLED MODEL WITH SCREEN INTERACTIONS\n")
  cat("========================================\n")
  print(summary(model_list$pooled_interaction))
  cat("\n")
  print(anova(model_list$pooled_interaction, type = "3"))
  cat("\n")

  cat("========================================\n")
  cat(label, "- SCREEN TYPE 1 ONLY\n")
  cat("========================================\n")
  print(summary(model_list$screen1_only))
  cat("\n")
  print(anova(model_list$screen1_only, type = "3"))
  cat("\n")

  cat("========================================\n")
  cat(label, "- SCREEN TYPE 2 ONLY\n")
  cat("========================================\n")
  print(summary(model_list$screen2_only))
  cat("\n")
  print(anova(model_list$screen2_only, type = "3"))
  cat("\n")
}

extract_fixed_effects <- function(model, model_name, outcome_name) {
  sm <- summary(model)
  fe <- as.data.frame(sm$coefficients)
  fe$term <- rownames(fe)
  rownames(fe) <- NULL

  fe %>%
    rename(
      estimate = Estimate,
      std_error = `Std. Error`,
      df_den = df,
      t_value = `t value`,
      p_value = `Pr(>|t|)`
    ) %>%
    mutate(
      outcome = outcome_name,
      model = model_name
    ) %>%
    select(outcome, model, term, estimate, std_error, df_den, t_value, p_value)
}

# =========================
# Run models
# =========================

models_human <- run_model_set(df2, df_screen1, df_screen2, "value_human")
models_ai    <- run_model_set(df2, df_screen1, df_screen2, "value_ai")
models_wtp   <- run_model_set(df2, df_screen1, df_screen2, "price_ai")

print_model_block(models_human, "VALUE_HUMAN")
print_model_block(models_ai, "VALUE_AI")
print_model_block(models_wtp, "PRICE_AI")

# =========================
# Combined fixed-effects table
# =========================

results_tbl <- bind_rows(
  extract_fixed_effects(models_human$pooled_interaction, "pooled_interaction", "value_human"),
  extract_fixed_effects(models_human$screen1_only,       "screen1_only",       "value_human"),
  extract_fixed_effects(models_human$screen2_only,       "screen2_only",       "value_human"),

  extract_fixed_effects(models_ai$pooled_interaction,    "pooled_interaction", "value_ai"),
  extract_fixed_effects(models_ai$screen1_only,          "screen1_only",       "value_ai"),
  extract_fixed_effects(models_ai$screen2_only,          "screen2_only",       "value_ai"),

  extract_fixed_effects(models_wtp$pooled_interaction,   "pooled_interaction", "price_ai"),
  extract_fixed_effects(models_wtp$screen1_only,         "screen1_only",       "price_ai"),
  extract_fixed_effects(models_wtp$screen2_only,         "screen2_only",       "price_ai")
) %>%
  arrange(outcome, model, term)

cat("\n========================================\n")
cat("COMBINED FIXED-EFFECTS TABLE\n")
cat("========================================\n")
print(results_tbl)

write.csv(
  results_tbl,
  "mixed_models_screen_interactions_results.csv",
  row.names = FALSE
)

cat("\nResults table written to Related bibliography as mixed_models_screen_interactions_results.csv\n")

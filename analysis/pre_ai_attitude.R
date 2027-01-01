# =========================
# Pre-task AI attitude analysis
# Mixed models for value_ai and price_ai
# =========================

# Set your working directory to the folder containing the authorized input data.
library(dplyr)
library(lme4)
library(lmerTest)

# -----------------------------
# Load data
# -----------------------------
df <- read.csv("combined_scenario_responses.csv")

# -----------------------------
# Convert variables
# -----------------------------
df <- df %>%
  mutate(
    q1 = as.numeric(q1),
    q2 = as.numeric(q2),
    q3 = as.numeric(q3),
    q4 = as.numeric(q4),
    q5 = as.numeric(q5),
    value_ai = as.numeric(value_ai),
    price_ai = as.numeric(price_ai),
    ic_minus_he = as.numeric(ic_minus_he),
    screen_type = factor(screen_type),
    session_key = factor(session_key)
  )

# -----------------------------
# Create participant-level pre_ai_attitude
# q1-q5 are repeated across scenarios, so keep one row per participant
# -----------------------------
pre_attitude <- df %>%
  select(session_key, q1, q2, q3, q4, q5) %>%
  distinct(session_key, .keep_all = TRUE) %>%
  mutate(
    pre_ai_attitude = rowMeans(across(q1:q5), na.rm = FALSE)
  ) %>%
  select(session_key, pre_ai_attitude)

# Merge back into scenario-level data
df2 <- df %>%
  left_join(pre_attitude, by = "session_key") %>%
  filter(
    !is.na(pre_ai_attitude),
    !is.na(value_ai),
    !is.na(price_ai),
    !is.na(ic_minus_he),
    !is.na(screen_type)
  ) %>%
  mutate(
    pre_ai_attitude_c = as.numeric(scale(pre_ai_attitude, center = TRUE, scale = FALSE)),
    delta_ev_c = as.numeric(scale(ic_minus_he, center = TRUE, scale = FALSE))
  )

# Quick check
cat("Observations used:", nrow(df2), "\n")
cat("Participants used:", n_distinct(df2$session_key), "\n\n")

# -----------------------------
# VALUE_AI models
# -----------------------------
m_value_ai_pre <- lmer(
  value_ai ~ pre_ai_attitude_c + delta_ev_c + screen_type + (1 | session_key),
  data = df2, REML = FALSE
)

m_value_ai_pre_int <- lmer(
  value_ai ~ pre_ai_attitude_c * delta_ev_c + screen_type + (1 | session_key),
  data = df2, REML = FALSE
)

cat("========================================\n")
cat("VALUE_AI: MAIN-EFFECTS MODEL\n")
cat("========================================\n")
print(summary(m_value_ai_pre))
cat("\n")
print(anova(m_value_ai_pre, type = "3"))
cat("\n")

cat("========================================\n")
cat("VALUE_AI: INTERACTION MODEL\n")
cat("========================================\n")
print(summary(m_value_ai_pre_int))
cat("\n")
print(anova(m_value_ai_pre_int, type = "3"))
cat("\n")

cat("========================================\n")
cat("VALUE_AI: MODEL COMPARISON\n")
cat("========================================\n")
print(anova(m_value_ai_pre, m_value_ai_pre_int))
cat("\n\n")

# -----------------------------
# PRICE_AI (WTP) models
# -----------------------------
m_price_ai_pre <- lmer(
  price_ai ~ pre_ai_attitude_c + delta_ev_c + screen_type + (1 | session_key),
  data = df2, REML = FALSE
)

m_price_ai_pre_int <- lmer(
  price_ai ~ pre_ai_attitude_c * delta_ev_c + screen_type + (1 | session_key),
  data = df2, REML = FALSE
)

cat("========================================\n")
cat("PRICE_AI: MAIN-EFFECTS MODEL\n")
cat("========================================\n")
print(summary(m_price_ai_pre))
cat("\n")
print(anova(m_price_ai_pre, type = "3"))
cat("\n")

cat("========================================\n")
cat("PRICE_AI: INTERACTION MODEL\n")
cat("========================================\n")
print(summary(m_price_ai_pre_int))
cat("\n")
print(anova(m_price_ai_pre_int, type = "3"))
cat("\n")

cat("========================================\n")
cat("PRICE_AI: MODEL COMPARISON\n")
cat("========================================\n")
print(anova(m_price_ai_pre, m_price_ai_pre_int))
cat("\n")

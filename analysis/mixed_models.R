# Set your working directory to the folder containing the authorized input data.
getwd()


df <- read.csv("scenarioresponses_cleaned_demo_no_or_one_repeats_with_1_minus_npv.csv")




# 1. Load your required libraries
library(dplyr)
library(lme4)
library(tidyr)
library(lmerTest)




# Rename the column once so it is easier to use in R
df <- df %>%
  rename(one_minus_npv = X1.NPV)

# 2. Transform the dataset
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

head(df2)
summary(df2$ic_minus_he)

# VALUE_HUMAN
m_human <- lmer(
  value_human ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he + (1 | session_key),
  data = df2,
  REML = FALSE
)

m_human_int <- lmer(
  value_human ~ screen_type * (perf_pos + perf_neg) + v_fn + v_tp + ic_minus_he + (1 | session_key),
  data = df2,
  REML = FALSE
)

summary(m_human)
summary(m_human_int)
anova(m_human, m_human_int)

coefs <- fixef(m_human_int)

pos_s1 <- coefs["perf_pos"]
pos_s2 <- coefs["perf_pos"] + coefs["screen_type2:perf_pos"]

neg_s1 <- coefs["perf_neg"]
neg_s2 <- coefs["perf_neg"] + coefs["screen_type2:perf_neg"]

cat("perf_pos effect screen1:", pos_s1, "\n")
cat("perf_pos effect screen2:", pos_s2, "\n")
cat("perf_neg effect screen1:", neg_s1, "\n")
cat("perf_neg effect screen2:", neg_s2, "\n\n")

cat("Per +10pp change (multiply by 0.10):\n")
cat("perf_pos screen1:", pos_s1 * 0.10, "\n")
cat("perf_pos screen2:", pos_s2 * 0.10, "\n")
cat("perf_neg screen1:", neg_s1 * 0.10, "\n")
cat("perf_neg screen2:", neg_s2 * 0.10, "\n")


# VALUE_AI
m_ai <- lmer(
  value_ai ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he + (1 | session_key),
  data = df2,
  REML = FALSE
)

m_ai_int <- lmer(
  value_ai ~ screen_type * (perf_pos + perf_neg) + v_fn + v_tp + ic_minus_he + (1 | session_key),
  data = df2,
  REML = FALSE
)

summary(m_ai)
summary(m_ai_int)
anova(m_ai, m_ai_int)

coefs_ai <- fixef(m_ai_int)

pos_s1_ai <- coefs_ai["perf_pos"]
pos_s2_ai <- coefs_ai["perf_pos"] + coefs_ai["screen_type2:perf_pos"]

neg_s1_ai <- coefs_ai["perf_neg"]
neg_s2_ai <- coefs_ai["perf_neg"] + coefs_ai["screen_type2:perf_neg"]

cat("\nVALUE_AI: perf_pos effect screen1:", pos_s1_ai, "\n")
cat("VALUE_AI: perf_pos effect screen2:", pos_s2_ai, "\n")
cat("VALUE_AI: perf_neg effect screen1:", neg_s1_ai, "\n")
cat("VALUE_AI: perf_neg effect screen2:", neg_s2_ai, "\n")

cat("\nVALUE_AI (per +10pp):\n")
cat("perf_pos screen1:", pos_s1_ai * 0.10, "\n")
cat("perf_pos screen2:", pos_s2_ai * 0.10, "\n")
cat("perf_neg screen1:", neg_s1_ai * 0.10, "\n")
cat("perf_neg screen2:", neg_s2_ai * 0.10, "\n")


# PRICE_AI
m_price <- lmer(
  price_ai ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he + (1 | session_key),
  data = df2,
  REML = FALSE
)

m_price_int <- lmer(
  price_ai ~ screen_type * (perf_pos + perf_neg) + v_fn + v_tp + ic_minus_he + (1 | session_key),
  data = df2,
  REML = FALSE
)

summary(m_price)
summary(m_price_int)
anova(m_price, m_price_int)

coefs_price <- fixef(m_price_int)

pos_s1_price <- coefs_price["perf_pos"]
pos_s2_price <- coefs_price["perf_pos"] + coefs_price["screen_type2:perf_pos"]

neg_s1_price <- coefs_price["perf_neg"]
neg_s2_price <- coefs_price["perf_neg"] + coefs_price["screen_type2:perf_neg"]

cat("\nPRICE_AI: perf_pos effect screen1:", pos_s1_price, "\n")
cat("PRICE_AI: perf_pos effect screen2:", pos_s2_price, "\n")
cat("PRICE_AI: perf_neg effect screen1:", neg_s1_price, "\n")
cat("PRICE_AI: perf_neg effect screen2:", neg_s2_price, "\n")

cat("\nPRICE_AI (per +10pp):\n")
cat("perf_pos screen1:", pos_s1_price * 0.10, "\n")
cat("perf_pos screen2:", pos_s2_price * 0.10, "\n")
cat("perf_neg screen1:", neg_s1_price * 0.10, "\n")
cat("perf_neg screen2:", neg_s2_price * 0.10, "\n")





# ---- Choose final models (based on your anova results) ----
final_models <- list(
  value_human = m_human,      # baseline
  value_ai    = m_ai,         # baseline
  price_ai    = m_price_int   # interaction
)

# ---- Helper: extract fixed effects table from an lmer model ----
extract_fixed <- function(model, outcome_name) {
  sm <- summary(model)
  fe <- as.data.frame(sm$coefficients)
  fe$term <- rownames(fe)
  rownames(fe) <- NULL
  
  # rename columns consistently
  fe <- fe %>%
    rename(
      estimate = Estimate,
      std_error = `Std. Error`,
      t_value = `t value`
    ) %>%
    mutate(
      outcome = outcome_name,
      # interpret +10pp change for perf terms (they are proportions)
      per_10pp = ifelse(grepl("perf_pos|perf_neg", term), estimate * 0.10, NA_real_)
    ) %>%
    select(outcome, term, estimate, std_error, t_value, per_10pp)
  
  fe
}

# ---- Build combined results table ----
results_tbl <- bind_rows(
  extract_fixed(final_models$value_human, "value_human"),
  extract_fixed(final_models$value_ai,    "value_ai"),
  extract_fixed(final_models$price_ai,    "price_ai")
) %>%
  arrange(outcome, term)

results_tbl


# ANOVA to check within subject (gap group) and between subjects (screen type) 
df_anova <- df2 %>%
  mutate(
    gap_group = case_when(
      ic_minus_he < 0.2 ~ "<0.2",
      ic_minus_he > 0.5 & ic_minus_he < 0.7 ~ "0.5–0.7",
      ic_minus_he > 0.9 & ic_minus_he < 1.1 ~ "0.9–1.1",
      ic_minus_he > 1.4 ~ ">1.4",
      TRUE ~ NA_character_
    ),
    gap_group = factor(gap_group, levels=c("<0.2","0.5–0.7","0.9–1.1",">1.4")),
    screen_type = factor(screen_type),
    session_key = factor(session_key)
  ) %>%
  filter(!is.na(gap_group))

table(df_anova$gap_group)
table(df_anova$screen_type)
###############################################
#ANOVA TESTS TO COMPARE value human

m_full_h <- lmer(value_human ~ screen_type * gap_group + (1 | session_key),
                 data = df_anova, REML = FALSE)

m_no_inter_h <- lmer(value_human ~ screen_type + gap_group + (1 | session_key),
                     data = df_anova, REML = FALSE)

m_no_gap_h <- lmer(value_human ~ screen_type + (1 | session_key),
                   data = df_anova, REML = FALSE)

m_no_screen_h <- lmer(value_human ~ gap_group + (1 | session_key),
                      data = df_anova, REML = FALSE)

#COMPARE THEM

anova(m_no_inter_h, m_full_h)        # interaction (screen_type:gap_group)
anova(m_no_gap_h, m_no_inter_h)      # within-subject main effect (gap_group)
anova(m_no_screen_h, m_no_inter_h)   # between-subject main effect (screen_type)

# WHERE IS THE DIFFERENCE?

df_anova %>%
  group_by(screen_type, gap_group) %>%
  summarise(
    n = n(),
    mean_human = mean(value_human, na.rm=TRUE),
    sd_human = sd(value_human, na.rm=TRUE),
    .groups="drop"
  ) %>%
  arrange(screen_type, gap_group)

#PLOT value_human by gap group and screen type

means <- df_anova %>%
  group_by(screen_type, gap_group) %>%
  summarise(mean_human = mean(value_human, na.rm=TRUE), .groups="drop")

plot(1:4, means$mean_human[means$screen_type==1], type="b", xaxt="n",
     xlab="gap_group", ylab="Mean value_human", main="value_human by gap_group and screen_type")
axis(1, at=1:4, labels=levels(df_anova$gap_group))
lines(1:4, means$mean_human[means$screen_type==2], type="b")
legend("topright", legend=c("screen 1", "screen 2"), lty=1, pch=1)

####################################################################
#ANOVA FOR VALUE AI

m_full_ai <- lmer(value_ai ~ screen_type * gap_group + (1 | session_key),
                  data = df_anova, REML = FALSE)
m_no_inter_ai <- lmer(value_ai ~ screen_type + gap_group + (1 | session_key),
                      data = df_anova, REML = FALSE)
m_no_gap_ai <- lmer(value_ai ~ screen_type + (1 | session_key),
                    data = df_anova, REML = FALSE)
m_no_screen_ai <- lmer(value_ai ~ gap_group + (1 | session_key),
                       data = df_anova, REML = FALSE)

anova(m_no_inter_ai, m_full_ai)
anova(m_no_gap_ai, m_no_inter_ai)
anova(m_no_screen_ai, m_no_inter_ai)

####################################################################
#ANOVA FOR PRICE AI

m_full_p <- lmer(price_ai ~ screen_type * gap_group + (1 | session_key),
                 data = df_anova, REML = FALSE)
m_no_inter_p <- lmer(price_ai ~ screen_type + gap_group + (1 | session_key),
                     data = df_anova, REML = FALSE)
m_no_gap_p <- lmer(price_ai ~ screen_type + (1 | session_key),
                   data = df_anova, REML = FALSE)
m_no_screen_p <- lmer(price_ai ~ gap_group + (1 | session_key),
                      data = df_anova, REML = FALSE)

anova(m_no_inter_p, m_full_p)
anova(m_no_gap_p, m_no_inter_p)
anova(m_no_screen_p, m_no_inter_p)

###################
#difference direction for value ai
df_anova %>%
  group_by(screen_type, gap_group) %>%
  summarise(
    n = n(),
    mean_ai = mean(value_ai, na.rm=TRUE),
    sd_ai = sd(value_ai, na.rm=TRUE),
    .groups="drop"
  ) %>%
  arrange(screen_type, gap_group)

###################
#difference direction for price ai

df_anova %>%
  group_by(screen_type, gap_group) %>%
  summarise(
    n = n(),
    mean_price = mean(price_ai, na.rm=TRUE),
    sd_price = sd(price_ai, na.rm=TRUE),
    .groups="drop"
  ) %>%
  arrange(screen_type, gap_group)


#######################################################################
#Calculate for each participant median time for responses in each gap group. 
df_time <- df2 %>%
  mutate(
    gap_group = case_when(
      ic_minus_he < 0.2 ~ "<0.2",
      ic_minus_he > 0.5 & ic_minus_he < 0.7 ~ "0.5–0.7",
      ic_minus_he > 0.9 & ic_minus_he < 1.1 ~ "0.9–1.1",
      ic_minus_he > 1.4 ~ ">1.4",
      TRUE ~ NA_character_
    ),
    gap_group = factor(gap_group, levels = c("<0.2","0.5–0.7","0.9–1.1",">1.4")),
    screen_type = factor(screen_type),
    session_key = factor(session_key)
  ) %>%
  filter(!is.na(gap_group))
# Median times per participant per gap group (one row per person×gap)
med_times <- df_time %>%
  group_by(session_key, screen_type, gap_group) %>%
  summarise(
    n_trials = n(),
    med_human_input = median(human_input_time, na.rm = TRUE),
    med_ai_slider   = median(ai_slider_time,   na.rm = TRUE),
    med_payment     = median(payment_time,     na.rm = TRUE),
    med_scenario    = median(scenario_time,    na.rm = TRUE),
    .groups = "drop"
  )

head(med_times)

##########################################################
#ANOVA FUNCTION FOR ALL DIFFERENT TIMES

run_mixed_anova_time <- function(df, yvar) {
  f_full      <- as.formula(paste0(yvar, " ~ screen_type * gap_group + (1|session_key)"))
  f_no_inter  <- as.formula(paste0(yvar, " ~ screen_type + gap_group + (1|session_key)"))
  f_no_gap    <- as.formula(paste0(yvar, " ~ screen_type + (1|session_key)"))
  f_no_screen <- as.formula(paste0(yvar, " ~ gap_group + (1|session_key)"))
  
  m_full      <- lmer(f_full,      data=df, REML=FALSE)
  m_no_inter  <- lmer(f_no_inter,  data=df, REML=FALSE)
  m_no_gap    <- lmer(f_no_gap,    data=df, REML=FALSE)
  m_no_screen <- lmer(f_no_screen, data=df, REML=FALSE)
  
  out <- data.frame(
    time_metric = yvar,
    p_interaction = anova(m_no_inter, m_full)$`Pr(>Chisq)`[2],
    p_gap_group   = anova(m_no_gap, m_no_inter)$`Pr(>Chisq)`[2],
    p_screen_type = anova(m_no_screen, m_no_inter)$`Pr(>Chisq)`[2]
  )
  out
}

anova_time_results <- bind_rows(
  run_mixed_anova_time(med_times, "med_human_input"),
  run_mixed_anova_time(med_times, "med_ai_slider"),
  run_mixed_anova_time(med_times, "med_payment"),
  run_mixed_anova_time(med_times, "med_scenario")
)

anova_time_results

#get direction (means of participant medians)
med_times %>%
  group_by(screen_type, gap_group) %>%
  summarise(
    n_participants = n_distinct(session_key),
    mean_med_human_input = mean(med_human_input, na.rm=TRUE),
    mean_med_ai_slider   = mean(med_ai_slider,   na.rm=TRUE),
    mean_med_payment     = mean(med_payment,     na.rm=TRUE),
    mean_med_scenario    = mean(med_scenario,    na.rm=TRUE),
    .groups="drop"
    
  ) %>%
  arrange(screen_type, gap_group)

#MEAN TIMES

options(width = 200)

tab <- med_times %>%
  group_by(screen_type, gap_group) %>%
  summarise(
    n_participants = n_distinct(session_key),
    mean_med_human_input = mean(med_human_input, na.rm=TRUE),
    mean_med_ai_slider   = mean(med_ai_slider,   na.rm=TRUE),
    mean_med_payment     = mean(med_payment,     na.rm=TRUE),
    mean_med_scenario    = mean(med_scenario,    na.rm=TRUE),
    .groups="drop"
  ) %>%
  arrange(screen_type, gap_group)

print(tab, n = 100)

View(tab)


#####################################################
#####################################################
#####################################################
#Adding delta EV inside random effects

###VALUE HUMAN WITH IC_MINUS_HE INSIDE RANDOM EFFECT####

m_human_rs <- lmer(
  value_human ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he +
    (1 + ic_minus_he | session_key),
  data = df2, REML = FALSE
)

m_human_int_rs <- lmer(
  value_human ~ screen_type * (perf_pos + perf_neg) + v_fn + v_tp + ic_minus_he +
    (1 + ic_minus_he | session_key),
  data = df2, REML = FALSE
)

#anova(m_human, m_human_rs)
#anova(m_human_int, m_human_int_rs)

summary(m_human_rs)

summary(m_human_int_rs)

anova(m_human_rs, type = "3")
anova(m_human_int_rs, type = "3")

anova(m_human_rs, m_human_int_rs)

###VALUE AI WITH IC_MINUS_HE INSIDE RANDOM EFFECT####

# AI Valuation - Baseline Mixed-Effects Model with Random Slope
m_ai_rs <- lmer(
  value_ai ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he +
    (1 + ic_minus_he | session_key),
  data = df2, REML = FALSE
)

# AI Valuation Interaction Model with Random Slope
m_ai_int_rs <- lmer(
  value_ai ~ screen_type * (perf_pos + perf_neg) + v_fn + v_tp + ic_minus_he +
    (1 + ic_minus_he | session_key),
  data = df2, REML = FALSE
)

# ANOVA Table for Significance
anova(m_ai_rs, type = "3")

# Summary for Coefficients
summary(m_ai_rs)

# Get the ANOVA table with p-values
anova(m_ai_int_rs, type = "3")

# Check the coefficients and random effects
summary(m_ai_int_rs)

anova(m_ai_rs, m_ai_int_rs)

###PRICE AI WITH IC_MINUS_HE INSIDE RANDOM EFFECT####

m_wtp_rs <- lmer(
  price_ai ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he +
    (1 + ic_minus_he | session_key),
  data = df2, REML = FALSE
)

m_wtp_int_rs <- lmer(
  price_ai ~ screen_type * (perf_pos + perf_neg) + v_fn + v_tp + ic_minus_he +
    (1 + ic_minus_he | session_key),
  data = df2, REML = FALSE
)


# ANOVA Table for Significance
anova(m_wtp_rs, type = "3")

# Summary for Coefficients
summary(m_wtp_rs)

# Get the ANOVA table with p-values
anova(m_wtp_int_rs, type = "3")

# Check the coefficients and random effects
summary(m_wtp_int_rs)


anova(m_wtp_rs, m_wtp_int_rs)

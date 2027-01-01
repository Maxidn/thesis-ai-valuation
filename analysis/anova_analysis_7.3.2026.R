# Set your working directory to the folder containing the authorized input data.
getwd()



library(dplyr)

df_demo <- read.csv("scenarioresponses_cleaned_demo_no_or_one_repeats.csv")
str(df_demo)


df_part <- df_demo %>%
  mutate(
    session_key = as.factor(session_key),
    screen_type = as.factor(screen_type),
    
    age_group = as.factor(age_grouped),
    edu_group = as.factor(education_grouped),
    ai_fam_group = as.factor(familiarity_grouped),
    
    sensitivity = as.numeric(price_sensitivity_diff)
  ) %>%
  group_by(session_key) %>%
  summarise(
    screen_type   = first(screen_type),
    age_group     = first(age_group),
    edu_group     = first(edu_group),
    ai_fam_group  = first(ai_fam_group),
    sensitivity   = first(sensitivity),
    .groups = "drop"
  )


# Quick checks
summary(df_part$sensitivity)
table(df_part$screen_type, useNA="ifany")
table(df_part$age_group, useNA="ifany")
table(df_part$edu_group, useNA="ifany")
table(df_part$ai_fam_group, useNA="ifany")

###############################################
#ANOVA with no interactions

m_full <- lm(sensitivity ~ screen_type + age_group + edu_group + ai_fam_group, data = df_part)

anova(m_full)    # ANOVA table (main effects)
summary(m_full)  # coefficients + direction


###############################################################
#ANOVA with interactions

m_int_screen <- lm(
  sensitivity ~ screen_type * (age_group + edu_group + ai_fam_group),
  data = df_part
)

anova(m_int_screen)
summary(m_int_screen)

###########################################################
#comparison
anova(m_full, m_int_screen)


# ------------------------------------------------------------
# Direction summaries Joachim asked for: mean + SD of sensitivity
# ------------------------------------------------------------

# Education group (Higher vs Lower)
edu_summary <- df_part %>%
  group_by(edu_group) %>%
  summarise(
    n = n(),
    mean_sensitivity = mean(sensitivity, na.rm = TRUE),
    sd_sensitivity = sd(sensitivity, na.rm = TRUE),
    .groups = "drop"
  )

print(edu_summary)

# AI familiarity group (Less vs More)
ai_fam_summary <- df_part %>%
  group_by(ai_fam_group) %>%
  summarise(
    n = n(),
    mean_sensitivity = mean(sensitivity, na.rm = TRUE),
    sd_sensitivity = sd(sensitivity, na.rm = TRUE),
    .groups = "drop"
  )

print(ai_fam_summary)


###########################################
df_part %>%
  group_by(edu_group, ai_fam_group) %>%
  summarise(
    n = n(),
    mean_sensitivity = mean(sensitivity, na.rm = TRUE),
    sd_sensitivity = sd(sensitivity, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(edu_group, ai_fam_group) %>%
  print()

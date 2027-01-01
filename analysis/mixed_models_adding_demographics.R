# ============================================================
# Extended Mixed ANOVA:
# gap_group × screen_type × demographics
# ============================================================

# Set your working directory to the folder containing the authorized input data.
library(dplyr)
library(lmerTest)

# Load data
df2 <- read.csv("scenarioresponses_cleaned_demo_no_or_one_repeats_with_1_minus_npv.csv",
                stringsAsFactors = FALSE)

# Prepare data
df_anova_demo <- df2 %>%
  mutate(
    # numeric variables
    ic_minus_he = as.numeric(ic_minus_he),
    value_human = as.numeric(value_human),
    value_ai = as.numeric(value_ai),
    price_ai = as.numeric(price_ai),
    
    # factors
    session_key = factor(session_key),
    screen_type = factor(screen_type),
    age_group = factor(age_grouped),
    edu_group = factor(education_grouped),
    ai_fam_group = factor(familiarity_grouped),
    
    # gap group using plain hyphen labels to avoid encoding problems
    gap_group = case_when(
      ic_minus_he < 0.2 ~ "<0.2",
      ic_minus_he > 0.5 & ic_minus_he < 0.7 ~ "0.5-0.7",
      ic_minus_he > 0.9 & ic_minus_he < 1.1 ~ "0.9-1.1",
      ic_minus_he > 1.4 ~ ">1.4",
      TRUE ~ NA_character_
    ),
    gap_group = factor(
      gap_group,
      levels = c("<0.2", "0.5-0.7", "0.9-1.1", ">1.4")
    )
  ) %>%
  filter(!is.na(gap_group))

# Important for Type III tests
contrasts(df_anova_demo$screen_type) <- contr.sum(2)
contrasts(df_anova_demo$gap_group) <- contr.sum(4)
contrasts(df_anova_demo$age_group) <- contr.sum(2)
contrasts(df_anova_demo$edu_group) <- contr.sum(2)
contrasts(df_anova_demo$ai_fam_group) <- contr.sum(2)

# Quick checks
table(df_anova_demo$gap_group)
table(df_anova_demo$screen_type)
table(df_anova_demo$age_group)
table(df_anova_demo$edu_group)
table(df_anova_demo$ai_fam_group)


###########################################

run_extended_anova <- function(df, outcome_var) {
  
  formula_txt <- paste0(
    outcome_var,
    " ~ screen_type * gap_group * (age_group + edu_group + ai_fam_group) + ",
    "(1 | session_key)"
  )
  
  model <- lmer(
    as.formula(formula_txt),
    data = df,
    REML = FALSE
  )
  
  a <- anova(model, type = 3) %>%
    as.data.frame()
  
  a$Effect <- rownames(a)
  rownames(a) <- NULL
  
  out <- a %>%
    filter(Effect != "(Intercept)") %>%
    transmute(
      outcome = outcome_var,
      effect = Effect,
      num_df = NumDF,
      den_df = DenDF,
      F_value = `F value`,
      p_value = `Pr(>F)`
    )
  
  return(out)
}


extended_anova_results <- bind_rows(
  run_extended_anova(df_anova_demo, "value_human"),
  run_extended_anova(df_anova_demo, "value_ai"),
  run_extended_anova(df_anova_demo, "price_ai")
) %>%
  as_tibble()

print(extended_anova_results, n = 100)

extended_anova_results_clean <- extended_anova_results %>%
  mutate(
    F_value = round(F_value, 3),
    p_value_rounded = case_when(
      p_value < 0.001 ~ "<0.001",
      TRUE ~ as.character(round(p_value, 3))
    )
  )

print(extended_anova_results_clean, n = 100)



###########################################
###########################################
###########################################

# ============================================================
# Extended mixed ANOVA with demographic moderators
# Likelihood-ratio tests, same style as Table 5.1
# ============================================================

library(dplyr)
library(lme4)

# Function for LRT-based extended tests
run_extended_lrt <- function(df, outcome_var) {
  
  # Full model
  f_full <- as.formula(paste0(
    outcome_var,
    " ~ screen_type * gap_group * (age_group + edu_group + ai_fam_group) + ",
    "(1 | session_key)"
  ))
  
  m_full <- lmer(f_full, data = df, REML = FALSE)
  
  # Reduced models for key effects
  models <- list(
    
    screen_type = update(
      m_full,
      as.formula(paste0(
        ". ~ . - screen_type ",
        "- screen_type:gap_group ",
        "- screen_type:age_group ",
        "- screen_type:edu_group ",
        "- screen_type:ai_fam_group ",
        "- screen_type:gap_group:age_group ",
        "- screen_type:gap_group:edu_group ",
        "- screen_type:gap_group:ai_fam_group"
      ))
    ),
    
    gap_group = update(
      m_full,
      as.formula(paste0(
        ". ~ . - gap_group ",
        "- screen_type:gap_group ",
        "- gap_group:age_group ",
        "- gap_group:edu_group ",
        "- gap_group:ai_fam_group ",
        "- screen_type:gap_group:age_group ",
        "- screen_type:gap_group:edu_group ",
        "- screen_type:gap_group:ai_fam_group"
      ))
    ),
    
    age_group = update(
      m_full,
      as.formula(paste0(
        ". ~ . - age_group ",
        "- screen_type:age_group ",
        "- gap_group:age_group ",
        "- screen_type:gap_group:age_group"
      ))
    ),
    
    edu_group = update(
      m_full,
      as.formula(paste0(
        ". ~ . - edu_group ",
        "- screen_type:edu_group ",
        "- gap_group:edu_group ",
        "- screen_type:gap_group:edu_group"
      ))
    ),
    
    ai_fam_group = update(
      m_full,
      as.formula(paste0(
        ". ~ . - ai_fam_group ",
        "- screen_type:ai_fam_group ",
        "- gap_group:ai_fam_group ",
        "- screen_type:gap_group:ai_fam_group"
      ))
    ),
    
    screen_type_gap_group = update(
      m_full,
      . ~ . - screen_type:gap_group
      - screen_type:gap_group:age_group
      - screen_type:gap_group:edu_group
      - screen_type:gap_group:ai_fam_group
    ),
    
    gap_group_edu_group = update(
      m_full,
      . ~ . - gap_group:edu_group
      - screen_type:gap_group:edu_group
    ),
    
    gap_group_ai_fam_group = update(
      m_full,
      . ~ . - gap_group:ai_fam_group
      - screen_type:gap_group:ai_fam_group
    ),
    
    screen_type_gap_group_ai_fam_group = update(
      m_full,
      . ~ . - screen_type:gap_group:ai_fam_group
    )
  )
  
  # Compare each reduced model to full model
  results <- bind_rows(lapply(names(models), function(effect_name) {
    
    comp <- anova(models[[effect_name]], m_full)
    
    data.frame(
      outcome = outcome_var,
      effect = effect_name,
      chisq = comp$Chisq[2],
      df = comp$Df[2],
      p_value = comp$`Pr(>Chisq)`[2]
    )
  }))
  
  return(results)
}


extended_lrt_results <- bind_rows(
  run_extended_lrt(df_anova_demo, "value_human"),
  run_extended_lrt(df_anova_demo, "value_ai"),
  run_extended_lrt(df_anova_demo, "price_ai")
)

extended_lrt_results_clean <- extended_lrt_results %>%
  mutate(
    chisq = round(chisq, 2),
    p_display = case_when(
      p_value < 0.001 ~ "<0.001",
      TRUE ~ as.character(round(p_value, 3))
    )
  )

print(extended_lrt_results_clean)
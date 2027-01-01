# Statistical Analysis in R

This folder contains working R scripts used during the thesis project on human valuation, AI valuation and willingness to pay. They include exploratory and earlier model specifications as well as later analyses. The scripts have not all been verified against the final thesis tables.

## Scripts

| File | Purpose |
| --- | --- |
| `mixed_models_adding_demographics.R` | Grouped mixed models with presentation format, gap group and demographic factors. |
| `anova_analysis_7.3.2026.R` | Participant-level analysis of WTP sensitivity to the expected-value gap. |
| `mixed_models.R` | Earlier and extended mixed models and grouped comparisons. |
| `mixed_models_screen_interactions.R` | Mixed models with presentation-format interactions and models fitted separately by format. |
| `compare_old_new_models.R` | Compares baseline and interaction models; sources the screen-interactions script. |
| `pre_ai_attitude.R` | Creates an AI-attitude composite and fits exploratory mixed models. |
| `times_analysis_anova.R` | Analyzes participant-level median response times across conditions. |

## Requirements and use

The scripts use R packages including `dplyr`, `tidyr`, `lme4` and `lmerTest`. Install the packages required by the chosen script, then set the R working directory to the location of the authorized input data. Scripts reference relative filenames; those inputs are not included in this public repository. The pre-task analysis requires a combined file containing the survey items and scenario responses. The model-comparison script also requires the screen-interactions script in the working directory.

Original personal paths were replaced with relative paths. Before using any output as a thesis result, check the dataset, filters, factor levels, model specification and package versions, then compare the output with the relevant thesis table. Do not commit participant-level data or identifiers.

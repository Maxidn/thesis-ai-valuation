invisible(capture.output(source(
  "mixed_models_screen_interactions.R"
)))

m_human_baseline <- update(
  models_human$pooled_interaction,
  . ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he +
    (1 + ic_minus_he | session_key)
)
m_ai_baseline <- update(
  models_ai$pooled_interaction,
  . ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he +
    (1 + ic_minus_he | session_key)
)
m_wtp_baseline <- update(
  models_wtp$pooled_interaction,
  . ~ screen_type + v_fn + v_tp + perf_pos + perf_neg + ic_minus_he +
    (1 + ic_minus_he | session_key)
)

cat("\nHUMAN: baseline versus full interaction model\n")
print(anova(m_human_baseline, models_human$pooled_interaction))

cat("\nAI: baseline versus full interaction model\n")
print(anova(m_ai_baseline, models_ai$pooled_interaction))

cat("\nWTP: baseline versus full interaction model\n")
print(anova(m_wtp_baseline, models_wtp$pooled_interaction))

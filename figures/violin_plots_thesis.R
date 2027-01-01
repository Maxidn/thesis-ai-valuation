library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(scales)

library(ggplot2)
packageVersion("ggplot2")





# Input file
data_path <- "scenarioresponses_cleaned_demo_no_or_one_repeats_with_1_minus_npv.csv"

# Output folder
out_dir <- "r_violin_plots"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

df <- read_csv(data_path, show_col_types = FALSE) |>
  mutate(
    screen_type = factor(screen_type, levels = c(1, 2), labels = c("Screen 1", "Screen 2")),
    gap_group = case_when(
      ic_group == 1 ~ "<0.2",
      ic_group == 2 ~ "0.5-0.7",
      ic_group == 3 ~ "0.9-1.1",
      ic_group == 4 ~ ">1.4",
      TRUE ~ NA_character_
    ),
    gap_group = factor(gap_group, levels = c("<0.2", "0.5-0.7", "0.9-1.1", ">1.4"))
  ) |>
  filter(!is.na(gap_group))

plot_df <- df |>
  select(gap_group, screen_type, value_human, value_ai, price_ai) |>
  pivot_longer(
    cols = c(value_human, value_ai, price_ai),
    names_to = "outcome",
    values_to = "answer_value"
  ) |>
  mutate(
    outcome = factor(
      outcome,
      levels = c("value_human", "value_ai", "price_ai"),
      labels = c("Value Human", "Value AI", "Price AI")
    )
  )

base_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 15, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    strip.text = element_text(face = "bold", size = 11),
    axis.title.x = element_blank(),
    axis.title.y = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none",
    plot.margin = margin(10, 12, 10, 12)
  )

screen_cols <- c("Screen 1" = "#2B6C9E", "Screen 2" = "#E4862A")

make_gap_plot <- function(selected_gap) {
  ggplot(
    plot_df |> filter(gap_group == selected_gap),
    aes(x = screen_type, y = answer_value, fill = screen_type)
  ) +
    geom_violin(
      trim = FALSE,
      alpha = 0.92,
      color = "#333333",
      linewidth = 0.45
    ) +
    geom_boxplot(
      width = 0.14,
      outlier.shape = NA,
      alpha = 0.18,
      color = "#222222",
      linewidth = 0.35
    ) +
    facet_wrap(~ outcome, nrow = 1, scales = "free_y") +
    scale_fill_manual(values = screen_cols) +
    labs(
      title = paste("Gap group", selected_gap),
      y = "Answer value"
    ) +
    base_theme
}

gap_plots <- lapply(levels(plot_df$gap_group), make_gap_plot)

# Save one figure per gap group
for (i in seq_along(gap_plots)) {
  ggsave(
    filename = file.path(out_dir, paste0("violin_gap_", i, ".png")),
    plot = gap_plots[[i]],
    width = 12.5,
    height = 4.3,
    dpi = 320,
    bg = "white"
  )
}

# Combined figure similar to the Python layout: 4 rows x 3 columns
combined_plot <- wrap_plots(gap_plots, ncol = 1) +
  plot_annotation(
    title = "Distribution of answers across gap groups",
    
    theme = theme(
      plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
      plot.subtitle = element_text(size = 12, hjust = 0.5)
    )
  )

ggsave(
  filename = file.path(out_dir, "violin_gap_groups_combined.png"),
  plot = combined_plot,
  width = 12.5,
  height = 16,
  dpi = 320,
  bg = "white"
)

ggsave(
  filename = file.path(out_dir, "violin_gap_groups_combined.pdf"),
  plot = combined_plot,
  width = 12.5,
  height = 16,
  bg = "white"
)

# Optional thesis-friendly alternative: all gaps in one faceted figure
facet_plot <- ggplot(
  plot_df,
  aes(x = screen_type, y = answer_value, fill = screen_type)
) +
  geom_violin(
    trim = FALSE,
    alpha = 0.92,
    color = "#333333",
    linewidth = 0.4
  ) +
  geom_boxplot(
    width = 0.14,
    outlier.shape = NA,
    alpha = 0.18,
    color = "#222222",
    linewidth = 0.35
  ) +
  facet_grid(gap_group ~ outcome, scales = "free_y") +
  scale_fill_manual(values = screen_cols) +
  labs(
    title = "Distribution of answers by gap group and screen type",
    x = NULL,
    y = "Answer value"
  ) +
  base_theme +
  theme(
    legend.position = "top",
    legend.title = element_blank()
  )

ggsave(
  filename = file.path(out_dir, "violin_gap_groups_faceted.png"),
  plot = facet_plot,
  width = 12.5,
  height = 13.5,
  dpi = 320,
  bg = "white"
)

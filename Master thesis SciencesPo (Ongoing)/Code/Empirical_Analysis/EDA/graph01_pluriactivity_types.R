
# ======= Graph 1: Evolution of Pluriactivity Types (2015-2020) ====================
# Plots the share of 4 main pluriactivity types in the active population
# ==================================================================================

# Filter and aggregate in arrow
results_graph1 <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    date >= as.Date("2015-01-01"),
    date <= as.Date("2020-12-31"),
    indep_type %in% c("Wage + Wage", "Wage + Independent", "Independent + Wage", "Independent + Independent")
  ) |>
  group_by(date, indep_type) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

# Calculate total active population for denominator
total_active_graph1 <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    date >= as.Date("2015-01-01"),
    date <= as.Date("2020-12-31")
  ) |>
  group_by(date) |>
  summarise(total = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()  

# Join and calculate shares
results_graph1 <- results_graph1 |>
  left_join(total_active_graph1, by = "date") |>
  mutate(
    share = count / total * 100,
    se = sqrt(share * (100 - share) / total) * 1.96  # 95% CI
  )

# Create the plot
plot_graph1 <- ggplot(results_graph1, aes(x = date, y = share, color = indep_type, fill = indep_type)) +
  geom_ribbon(aes(ymin = share - se, ymax = share + se), alpha = 0.2, color = NA) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Evolution of Pluriactivity Types (2015-2020)",
    subtitle = "Share of active population by pluriactivity type",
    x = "Year",
    y = "Share of Active Population (%)",
    color = "Employment Type (indep_type)",
    fill = "Employment Type (indep_type)",
    caption = "Shaded areas represent 95% confidence intervals."
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Display the plot
print(plot_graph1)


# Save the plot
ggsave(
  file.path(output_dir, "graph1_pluriactivity_types.png"),
  plot = plot_graph1,
  width = 12,
  height = 7,
  dpi = 300
)

cat("Graph 1 completed successfully!\n")

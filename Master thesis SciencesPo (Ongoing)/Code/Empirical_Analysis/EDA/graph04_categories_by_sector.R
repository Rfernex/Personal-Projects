
# === Graph 4: Evolution of Professional Categories by Sector (2015-2020) ===
# Plots the evolution of all 6 professional categories in the top 5 sectors by share of entrepreneurs
# ===========================================================================

# Identify top 5 sectors by entrepreneur share within each sector
sector_totals <- df_arrow |>
  filter(
    date >= as.Date("2015-01-01"),
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    !is.na(nafg010n)
  ) |>
  group_by(nafg010n) |>
  summarise(total_employed = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

sector_entrepreneurs <- df_arrow |>
  filter(
    date >= as.Date("2015-01-01"),
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    !is.na(nafg010n),
    indep_type %in% c("Independent only", "Wage + Independent", "Independent + Wage", "Independent + Independent")
  ) |>
  group_by(nafg010n) |>
  summarise(total_entrepreneurs = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

top_5_sectors_data <- sector_totals |>
  left_join(sector_entrepreneurs, by = "nafg010n") |>
  mutate(
    total_entrepreneurs = coalesce(total_entrepreneurs, 0),
    entrepreneur_share = if_else(total_employed > 0, total_entrepreneurs / total_employed, NA_real_)
  )

top_5_sectors <- top_5_sectors_data |>
  arrange(desc(entrepreneur_share)) |>
  slice(1:5) |>
  pull(nafg010n)

cat("Top 5 sectors by entrepreneur share:\n")
print(top_5_sectors)

# Create professional category variable and aggregate in arrow
results_graph4 <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    date >= as.Date("2015-01-01"),
    date <= as.Date("2020-12-31"),
    nafg010n %in% top_5_sectors
  ) |>
  filter(!is.na(indep_type)) |>
  group_by(date, nafg010n, indep_type) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

# Calculate total active population by sector and date
total_active <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    date >= as.Date("2015-01-01"),
    date <= as.Date("2020-12-31"),
    nafg010n %in% top_5_sectors
  ) |>
  group_by(date, nafg010n) |>
  summarise(total = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

# Join and calculate shares
results_graph4 <- results_graph4 |>
  left_join(total_active, by = c("date", "nafg010n")) |>
  mutate(
    share = count / total * 100,
    se = sqrt(share * (100 - share) / total) * 1.96  # 95% CI
  )

# Create the faceted plot - facet by professional category, color by sector
plot_graph4 <- ggplot(results_graph4, aes(x = date, y = share, color = nafg010n, fill = nafg010n)) +
  geom_line(linewidth = 0.8) +
  geom_ribbon(aes(ymin = share - se, ymax = share + se), alpha = 0.15, color = NA) +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.6) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3, fontface = "italic") +
  facet_wrap(~indep_type, scales = "free_y", ncol = 2) +
  labs(
    title = "Evolution of Professional Categories by Sector (2015-2020)",
    subtitle = "Top 5 sectors by professional category",
    x = "Year",
    y = "Share of Active Population (%)",
    color = "Sector",
    fill = "Sector",
    caption = "Shaded areas represent 95% confidence intervals. Each panel shows one professional category across the top 5 sectors."
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_color_brewer(palette = "Set1") +
  scale_fill_brewer(palette = "Set1") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    legend.position = "bottom",
    legend.text = element_text(size = 8),
    strip.text = element_text(face = "bold", size = 10),
    plot.caption = element_text(hjust = 0, size = 7),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  ) +
  guides(color = guide_legend(nrow = 1), fill = guide_legend(nrow = 1))

# Display the plot
print(plot_graph4)


# Save the plot
ggsave(
  file.path(output_dir, "graph4_categories_by_sector.png"),
  plot = plot_graph4,
  width = 14,
  height = 10,
  dpi = 300
)

cat("Graph 4 completed successfully!\n")

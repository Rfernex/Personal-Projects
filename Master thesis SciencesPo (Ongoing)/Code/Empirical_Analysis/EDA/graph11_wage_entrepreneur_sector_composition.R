
# === Wage+Entrepreneur Population: Sector Composition Over Time ===
# Plots how the secondary activity sector (nafg010pro2n) composition of
# the Wage+Entrepreneur population evolves from 2013 to 2020.
# Sector is defined by the second job (nafg010pro2n), consistent with
# the job-2 logic used in wage_entrepreneur_outflows_robust_sector.R.
# =================================================================

cat("Starting wage+entrepreneur sector composition analysis...\n")

# Step 1: Aggregate weighted counts by quarter and sector
cat("Step 1: Aggregating by quarter and sector...\n")
we_sector <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    micro_type == "Wage + Micro",
    date >= as.Date("2013-01-01"),
    date <= as.Date("2020-12-31"),
    !is.na(nafg010pro2n)
  ) |>
  group_by(date, nafg010pro2n) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

# Total W+E per quarter (denominator: only those with non-NA nafg010pro2n)
we_total <- we_sector |>
  group_by(date) |>
  summarise(total_we = sum(count, na.rm = TRUE), .groups = "drop")

# Log coverage (how many W+E have a valid secondary sector)
we_total_all <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    micro_type == "Wage + Micro",
    date >= as.Date("2013-01-01"),
    date <= as.Date("2020-12-31")
  ) |>
  group_by(date) |>
  summarise(total_all = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

coverage <- we_total |>
  left_join(we_total_all, by = "date") |>
  mutate(coverage_pct = total_we / total_all * 100)

cat(paste("   Average quarterly coverage (non-NA nafg010pro2n):",
          round(mean(coverage$coverage_pct, na.rm = TRUE), 1), "%\n"))

# Step 2: Compute sector shares
we_shares <- we_sector |>
  left_join(we_total, by = "date") |>
  mutate(
    share     = count / total_we * 100,
    naf_label = factor(as.character(nafg010pro2n))
  )

cat(paste("   Sectors observed:", nlevels(we_shares$naf_label), "\n"))

# Step 3: Stacked area — sector composition of the W+E population
cat("Step 2: Creating sector composition plot...\n")

plot_sector_comp <- ggplot(we_shares, aes(x = date, y = share, fill = naf_label)) +
  geom_area(position = "stack", alpha = 0.85) +
  geom_vline(xintercept = as.Date("2018-01-01"),
             linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 100)) +
  scale_fill_brewer(palette = "Set3") +
  labs(
    title    = "Wage+Entrepreneur Population: Secondary Activity Sector Composition (2013-2020)",
    subtitle = "Share of Wage+Entrepreneur individuals (weighted) by nafg010pro2n sector",
    x        = "Year",
    y        = "Share of Wage+Entrepreneur (%)",
    fill     = "Sector (nafg010pro2n)",
    caption  = "Denominator: Wage+Entrepreneur individuals with non-NA nafg010pro2n (secondary activity sector)."
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    plot.caption     = element_text(hjust = 0, size = 8),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  ) +
  guides(fill = guide_legend(nrow = 2))

print(plot_sector_comp)
ggsave(
  file.path(output_dir, "graph_we_sector_composition.png"),
  plot = plot_sector_comp, width = 12, height = 7, dpi = 300
)

# Step 4: Line chart variant — easier to read individual sector trends
cat("Step 3: Creating sector trend line plot...\n")

plot_sector_lines <- ggplot(we_shares, aes(x = date, y = share, color = naf_label)) +
  geom_line(linewidth = 0.9) +
  geom_vline(xintercept = as.Date("2018-01-01"),
             linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_brewer(palette = "Set3") +
  labs(
    title    = "Wage+Entrepreneur Population: Sector Trends (2013-2020)",
    subtitle = "Share of Wage+Entrepreneur individuals (weighted) by nafg010pro2n sector",
    x        = "Year",
    y        = "Share of Wage+Entrepreneur (%)",
    color    = "Sector (nafg010pro2n)",
    caption  = "Denominator: Wage+Entrepreneur individuals with non-NA nafg010pro2n (secondary activity sector)."
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    plot.caption     = element_text(hjust = 0, size = 8),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  ) +
  guides(color = guide_legend(nrow = 2))

print(plot_sector_lines)
ggsave(
  file.path(output_dir, "graph_we_sector_trends.png"),
  plot = plot_sector_lines, width = 12, height = 7, dpi = 300
)

cat("\n========================================\n")
cat("Wage+Entrepreneur Sector Composition Summary\n")
cat("========================================\n\n")
cat("Sector variable: nafg010pro2n (secondary activity, job-2 logic)\n")
cat("Population: Wage+Entrepreneur (micro_type == 'Wage + Micro')\n")
cat("Denominator: W+E individuals with non-NA nafg010pro2n\n\n")
cat("Plots saved:\n")
cat("  1. graph_we_sector_composition.png (stacked area — 100% composition)\n")
cat("  2. graph_we_sector_trends.png      (line chart — individual sector trends)\n\n")
cat("Wage+Entrepreneur sector composition analysis completed!\n")

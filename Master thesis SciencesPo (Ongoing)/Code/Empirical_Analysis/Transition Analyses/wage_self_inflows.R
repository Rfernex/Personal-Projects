
# === Wage+Independent Inflows Decomposition Analysis (using indep_type) ===
# Plots the decomposition of wage + self inflows
# ===================================================================

cat("Starting wage_self decomposition analysis...\n")

# Step 1: Build panel with indep_type
cat("Step 1: Building panel data...\n")
panel_ws <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(indep_type)) |>
  mutate(
    individual_id = paste0(household, "_", individual)
  ) |>
  select(individual_id, date, indep_type, extri) |>
  collect()

cat(paste("   Total observations with non-NA indep_type:", nrow(panel_ws), "\n"))

# Step 2: Create lagged status and consecutive flag
cat("Step 2: Creating lagged status...\n")
panel_ws <- panel_ws |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  mutate(
    indep_type_lag = lag(indep_type, 1),
    time_diff = as.numeric(difftime(date, lag(date), units = "days")),
    is_consecutive = (time_diff >= 80 & time_diff <= 100),
    is_first_obs = row_number() == 1
  ) |>
  ungroup()

# Step 3: Filter to Wage + Independent individuals and classify their origin
cat("Step 3: Classifying Wage + Independent individuals by origin...\n")

wage_self_decomp <- panel_ws |>
  filter(indep_type == "Wage + Independent") |>
  mutate(
    origin = case_when(
      is_first_obs ~ "New entrant",
      !is_consecutive ~ "New entrant",
      is_consecutive & indep_type_lag == "Wage + Independent" ~ "Stayer",
      is_consecutive & indep_type_lag != "Wage + Independent" ~ "Transitioner"
    )
  )

# Step 4: Compute shares by quarter
cat("Step 4: Computing shares by quarter...\n")

# Total Wage + Independent by quarter
total_ws_by_quarter <- wage_self_decomp |>
  group_by(date) |>
  summarise(total_wage_self = sum(extri, na.rm = TRUE), .groups = "drop")

# Breakdown by origin
decomp_shares <- wage_self_decomp |>
  group_by(date, origin) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_ws_by_quarter, by = "date") |>
  mutate(
    share = count / total_wage_self * 100,
    year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date))
  ) |>
  arrange(date, origin)

# Also compute transitioner detail: which status did they come from?
transitioner_detail <- wage_self_decomp |>
  filter(origin == "Transitioner") |>
  group_by(date, indep_type_lag) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_ws_by_quarter, by = "date") |>
  mutate(
    share = count / total_wage_self * 100,
    year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date))
  ) |>
  arrange(date, indep_type_lag)


# Identify first quarter in data (to censor from plots — no prior data for transitions)
first_quarter_inflow <- min(decomp_shares$date)
cat(paste("   Censoring first quarter from plots:", first_quarter_inflow, "\n"))

# Step 5: Plot 1 — Stayer / Transitioner / New entrant shares
cat("Step 5: Creating decomposition plot...\n")

plot_data_decomp <- decomp_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date > first_quarter_inflow)

plot_decomp <- ggplot(plot_data_decomp, aes(x = date, y = share, color = origin, fill = origin)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Decomposition of Wage+Independent Stock by Origin (2013-2020)",
    subtitle = "Share of total Wage+Independent population each quarter",
    x = "Year",
    y = "Share of Wage+Independent (%)",
    color = "Origin",
    fill = "Origin"
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(
    values = c("Stayer" = "#377EB8", "Transitioner" = "#E41A1C", "New entrant" = "#4DAF4A")
  ) +
  scale_fill_manual(
    values = c("Stayer" = "#377EB8", "Transitioner" = "#E41A1C", "New entrant" = "#4DAF4A")
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

print(plot_decomp)
ggsave(
  file.path(output_dir, "graph_wage_self_decomposition.png"),
  plot = plot_decomp, width = 12, height = 7, dpi = 300
)

# Step 6: Plot 2 — Transitioner detail: which previous status feeds into Wage+Independent?
cat("Step 6: Creating transitioner detail plot...\n")

plot_data_detail <- transitioner_detail |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date > first_quarter_inflow)

plot_detail <- ggplot(plot_data_detail, aes(x = date, y = share, color = indep_type_lag, fill = indep_type_lag)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Transitioners into Wage+Independent: Previous Status (2013-2020)",
    subtitle = "Share of total Wage+Independent population each quarter",
    x = "Year",
    y = "Share of Wage+Independent (%)",
    color = "Previous Status",
    fill = "Previous Status"
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(
    values = c(
      "Wage only"                 = "#E41A1C",
      "Wage + Wage"               = "#FF7F00",
      "Independent only"          = "#377EB8",
      "Independent + Independent" = "#4DAF4A",
      "Independent + Wage"        = "#984EA3"
    )
  ) +
  scale_fill_manual(
    values = c(
      "Wage only"                 = "#E41A1C",
      "Wage + Wage"               = "#FF7F00",
      "Independent only"          = "#377EB8",
      "Independent + Independent" = "#4DAF4A",
      "Independent + Wage"        = "#984EA3"
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

print(plot_detail)
ggsave(
  file.path(output_dir, "graph_wage_self_transitioner_detail.png"),
  plot = plot_detail, width = 12, height = 7, dpi = 300
)

# Step 7: Plot 3 — Absolute weighted counts (to see the level, not just shares)
cat("Step 7: Creating absolute count plot...\n")

plot_data_abs <- decomp_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date > first_quarter_inflow)

plot_abs <- ggplot(plot_data_abs, aes(x = date, y = count, color = origin, fill = origin)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Wage+Independent Stock: Absolute Counts by Origin (2013-2020)",
    subtitle = "Weighted population counts each quarter",
    x = "Year",
    y = "Weighted Count",
    color = "Origin",
    fill = "Origin"
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::comma) +
  scale_color_manual(
    values = c("Stayer" = "#377EB8", "Transitioner" = "#E41A1C", "New entrant" = "#4DAF4A")
  ) +
  scale_fill_manual(
    values = c("Stayer" = "#377EB8", "Transitioner" = "#E41A1C", "New entrant" = "#4DAF4A")
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

print(plot_abs)
ggsave(
  file.path(output_dir, "graph_wage_self_absolute_counts.png"),
  plot = plot_abs, width = 12, height = 7, dpi = 300
)

# Summary
cat("\n========================================\n")
cat("Wage+Independent Decomposition Summary\n")
cat("========================================\n\n")
cat("Plots saved:\n")
cat("  1. graph_wage_self_decomposition.png (stayer/transitioner/new entrant)\n")
cat("  2. graph_wage_self_transitioner_detail.png (which status transitioners came from)\n")
cat("  3. graph_wage_self_absolute_counts.png (weighted population levels)\n\n")
cat("Wage+Independent decomposition completed!\n")

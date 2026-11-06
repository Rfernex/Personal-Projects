

# === Wage+Independent Outflows Decomposition Analysis (using indep_type) ===
# Plots the decomposition of wage + self outflows
# ===================================================================

cat("Starting wage_self outflow analysis...\n")

# Step 1: Build panel with indep_type
cat("Step 1: Building panel data...\n")
panel_out <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(indep_type)) |>
  mutate(
    individual_id = paste0(household, "_", individual)
  ) |>
  select(individual_id, date, indep_type, extri) |>
  collect()

cat(paste("   Total observations with non-NA indep_type:", nrow(panel_out), "\n"))

# Step 2: Create lead status (what happens next quarter)
cat("Step 2: Creating lead status...\n")
panel_out <- panel_out |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  mutate(
    indep_type_lead = lead(indep_type, 1),
    time_diff_next = as.numeric(difftime(lead(date), date, units = "days")),
    is_consecutive_next = (time_diff_next >= 80 & time_diff_next <= 100),
    is_last_obs = row_number() == n()
  ) |>
  ungroup()

# Step 3: Filter to Wage + Independent individuals, classify destination, KEEP ONLY LEAVERS
cat("Step 3: Classifying Wage + Independent leavers...\n")
wage_self_leavers <- panel_out |>
  filter(indep_type == "Wage + Independent") |>
  mutate(
    destination = case_when(
      is_last_obs ~ "Exited survey",
      !is_consecutive_next ~ "Exited survey",
      is_consecutive_next & indep_type_lead == "Wage + Independent" ~ "Stayer",
      is_consecutive_next & indep_type_lead != "Wage + Independent" ~ "Transitioner"
    )
  ) |>
  filter(destination != "Stayer")

# Step 4: Compute counts and shares by quarter
cat("Step 4: Computing outflow counts by quarter...\n")

# Total leavers by quarter (denominator = leavers only)
total_leavers_by_quarter <- wage_self_leavers |>
  group_by(date) |>
  summarise(total_leavers = sum(extri, na.rm = TRUE), .groups = "drop")

# Breakdown: exited survey vs transitioned
leaver_shares <- wage_self_leavers |>
  group_by(date, destination) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_leavers_by_quarter, by = "date") |>
  mutate(
    share = count / total_leavers * 100,
    year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date))
  ) |>
  arrange(date, destination)

# Transitioner detail: which status do they move to?
transitioner_dest_detail <- wage_self_leavers |>
  filter(destination == "Transitioner") |>
  group_by(date, indep_type_lead) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_leavers_by_quarter, by = "date") |>
  mutate(
    share = count / total_leavers * 100,
    year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date))
  ) |>
  arrange(date, indep_type_lead)


# Identify last quarter in data (to censor from plots — no forward data for transitions)
last_quarter_outflow <- max(leaver_shares$date)
cat(paste("   Censoring last quarter from plots:", last_quarter_outflow, "\n"))

# Step 5: Plot 1 — Share of leavers: exited survey vs transitioned
cat("Step 5: Creating leaver breakdown plot (shares)...\n")

plot_data_shares <- leaver_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date < last_quarter_outflow)

plot_leaver_shares <- ggplot(plot_data_shares, aes(x = date, y = share, color = destination, fill = destination)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Wage+Independent Leavers: Breakdown (2013-2020)",
    subtitle = "Share among those who left Wage+Independent status (excludes stayers)",
    x = "Year",
    y = "Share of Leavers (%)",
    color = "Destination",
    fill = "Destination"
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(
    values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")
  ) +
  scale_fill_manual(
    values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")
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

print(plot_leaver_shares)
ggsave(
  file.path(output_dir, "graph_wage_self_outflows.png"),
  plot = plot_leaver_shares, width = 12, height = 7, dpi = 300
)

# Step 6: Plot 2 — Transitioner detail: which status do they move to?
cat("Step 6: Creating transitioner destination detail plot...\n")

plot_data_dest <- transitioner_dest_detail |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date < last_quarter_outflow)

plot_dest <- ggplot(plot_data_dest, aes(x = date, y = share, color = indep_type_lead, fill = indep_type_lead)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Wage+Independent Leavers: Destination Status (2013-2020)",
    subtitle = "Share of all leavers each quarter (excludes stayers)",
    x = "Year",
    y = "Share of Leavers (%)",
    color = "Destination Status",
    fill = "Destination Status"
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

print(plot_dest)
ggsave(
  file.path(output_dir, "graph_wage_self_outflow_detail.png"),
  plot = plot_dest, width = 12, height = 7, dpi = 300
)

# Step 7: Plot 3 — Absolute weighted counts of leavers
cat("Step 7: Creating absolute leaver count plot...\n")

plot_data_abs <- leaver_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date < last_quarter_outflow)

plot_abs <- ggplot(plot_data_abs, aes(x = date, y = count, color = destination, fill = destination)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Wage+Independent Leavers: Absolute Counts (2013-2020)",
    subtitle = "Weighted population counts of those leaving Wage+Independent each quarter",
    x = "Year",
    y = "Weighted Count",
    color = "Destination",
    fill = "Destination"
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::comma) +
  scale_color_manual(
    values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")
  ) +
  scale_fill_manual(
    values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")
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
  file.path(output_dir, "graph_wage_self_outflows_absolute.png"),
  plot = plot_abs, width = 12, height = 7, dpi = 300
)

# Summary
cat("\n========================================\n")
cat("Wage+Independent Outflow Analysis Summary\n")
cat("========================================\n\n")
cat("Plots saved:\n")
cat("  1. graph_wage_self_outflows.png (exited vs transitioned, shares among leavers)\n")
cat("  2. graph_wage_self_outflow_detail.png (which status transitioners move to)\n")
cat("  3. graph_wage_self_outflows_absolute.png (weighted leaver counts)\n\n")
cat("Wage+Independent outflow analysis completed!\n")


# === Wage+Entrepreneur Stock Decomposition (using micro_type) ===
# Plots the evolution of the composition of people leaving the category Wage + Micro
# ============================================================================

cat("Starting wage_entrepreneur outflow analysis...\n")

# Step 1: Build full panel with micro_type
cat("Step 1: Building panel data...\n")
panel_out <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(micro_type), !is.na(salsee_annual_est)) |>
  select(individual_id, date, micro_type, extri) |>
  collect()

cat(paste("   Total observations with non-NA micro_type:", nrow(panel_out), "\n"))

# Step 2: Create lead status (what happens NEXT quarter)
cat("Step 2: Creating lead status...\n")
panel_out <- panel_out |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  mutate(
    micro_type_lead = lead(micro_type, 1),
    time_diff_next = as.numeric(difftime(lead(date), date, units = "days")),
    is_consecutive_next = (time_diff_next >= 80 & time_diff_next <= 100),
    is_last_obs = row_number() == n()
  ) |>
  ungroup()

# Step 3: Filter to wage + entrepreneur
cat("Step 3: Filtering to wage + entrepreneur...\n")
we_obs <- panel_out |>
  filter(micro_type == "Wage + Micro")

cat(paste("   Wage+entrepreneur observations:", nrow(we_obs), "\n"))

# Step 4: Classify leavers
cat("Step 4: Classifying leavers...\n")
we_leavers <- we_obs |>
  mutate(
    destination = case_when(
      is_last_obs ~ "Exited survey",
      !is_consecutive_next ~ "Exited survey",
      is_consecutive_next & micro_type_lead == "Wage + Micro" ~ "Stayer",
      is_consecutive_next & micro_type_lead != "Wage + Micro" ~ "Transitioner"
    )
  ) |>
  filter(destination != "Stayer")

# Step 5: Compute counts and shares by quarter
cat("Step 5: Computing outflow counts by quarter...\n")

total_leavers_by_quarter <- we_leavers |>
  group_by(date) |>
  summarise(total_leavers = sum(extri, na.rm = TRUE), .groups = "drop")

leaver_shares <- we_leavers |>
  group_by(date, destination) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_leavers_by_quarter, by = "date") |>
  mutate(
    share = count / total_leavers * 100,
    year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date))
  ) |>
  arrange(date, destination)

transitioner_dest_detail <- we_leavers |>
  filter(destination == "Transitioner") |>
  group_by(date, micro_type_lead) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_leavers_by_quarter, by = "date") |>
  mutate(
    share = count / total_leavers * 100,
    year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date))
  ) |>
  arrange(date, micro_type_lead)

# Censor last quarter from plots
last_quarter_outflow <- max(leaver_shares$date)
cat(paste("   Censoring last quarter from plots:", last_quarter_outflow, "\n"))

# Step 6: Plot 1 — Share of leavers: exited survey vs transitioned
cat("\nStep 6: Creating leaver breakdown plot (shares)...\n")

plot_data_shares <- leaver_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date < last_quarter_outflow)

plot_leaver_shares <- ggplot(plot_data_shares, aes(x = date, y = share, color = destination, fill = destination)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Wage+Entrepreneur Leavers: Breakdown (2013-2020)",
    subtitle = "Share among those who left Wage+Entrepreneur status (excludes stayers)",
    x = "Year",
    y = "Share of Leavers (%)",
    color = "Destination",
    fill = "Destination"
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")) +
  scale_fill_manual(values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")) +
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
  file.path(output_dir, "graph_wage_entrepreneur_outflows.png"),
  plot = plot_leaver_shares, width = 12, height = 6, dpi = 300
)

# Step 7: Plot 2 — Transitioner detail: which micro_type do they move to?
cat("Step 7: Creating transitioner destination detail plot...\n")

plot_data_dest <- transitioner_dest_detail |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date < last_quarter_outflow)

plot_dest <- ggplot(plot_data_dest, aes(x = date, y = share, color = micro_type_lead, fill = micro_type_lead)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Wage+Entrepreneur Leavers: Destination Status (2013-2020)",
    subtitle = "Share of all leavers each quarter (excludes stayers)",
    x = "Year",
    y = "Share of Leavers (%)",
    color = "Destination Status",
    fill = "Destination Status"
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(
    values = c(
      "Wage only"     = "#E41A1C",
      "Wage + Wage"   = "#FF7F00",
      "Micro only"    = "#377EB8",
      "Micro + Wage"  = "#4DAF4A",
      "Micro + Micro" = "#984EA3"
    )
  ) +
  scale_fill_manual(
    values = c(
      "Wage only"     = "#E41A1C",
      "Wage + Wage"   = "#FF7F00",
      "Micro only"    = "#377EB8",
      "Micro + Wage"  = "#4DAF4A",
      "Micro + Micro" = "#984EA3"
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
  file.path(output_dir, "graph_wage_entrepreneur_outflow_detail.png"),
  plot = plot_dest, width = 12, height = 6, dpi = 300
)

# Step 8: Plot 3 — Absolute weighted counts of leavers
cat("Step 8: Creating absolute leaver count plot...\n")

plot_data_abs <- leaver_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date < last_quarter_outflow)

plot_abs <- ggplot(plot_data_abs, aes(x = date, y = count, color = destination, fill = destination)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(
    title = "Wage+Entrepreneur Leavers: Absolute Counts (2013-2020)",
    subtitle = "Weighted population counts of those leaving Wage+Entrepreneur each quarter",
    x = "Year",
    y = "Weighted Count",
    color = "Destination",
    fill = "Destination"
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::comma) +
  scale_color_manual(values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")) +
  scale_fill_manual(values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")) +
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
  file.path(output_dir, "graph_wage_entrepreneur_outflows_absolute.png"),
  plot = plot_abs, width = 12, height = 6, dpi = 300
)

cat("\n========================================\n")
cat("Wage+Entrepreneur Outflow Analysis Summary\n")
cat("========================================\n\n")
cat("Plots saved:\n")
cat("  1. graph_wage_entrepreneur_outflows.png (exited vs transitioned, shares among leavers)\n")
cat("  2. graph_wage_entrepreneur_outflow_detail.png (destination status detail)\n")
cat("  3. graph_wage_entrepreneur_outflows_absolute.png (weighted leaver counts)\n\n")
cat("Wage+Entrepreneur outflow analysis completed!\n")

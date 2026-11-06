
# === Wage+Wage Outflow Analysis (using indep_type) ===
# Plots the composition of people leaving Wage+Wage status:
# exited survey vs transitioned, with destination detail
# =========================================================

cat("Starting wage_wage outflow analysis...\n")

# Step 1: Build panel data
cat("Step 1: Building panel data...\n")
panel_out_ww <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(indep_type)) |>
  select(individual_id, date, indep_type, extri) |>
  collect() |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  mutate(
    indep_type_lead  = lead(indep_type, 1),
    time_diff_next       = as.numeric(difftime(lead(date), date, units = "days")),
    is_consecutive_next  = (time_diff_next >= 80 & time_diff_next <= 100),
    is_last_obs          = row_number() == n()
  ) |>
  ungroup()

cat(paste("   Total observations:", nrow(panel_out_ww), "\n"))

# Step 2: Filter to Wage+Wage and classify leavers
cat("Step 2: Classifying Wage+Wage leavers...\n")
ww_obs <- panel_out_ww |>
  filter(indep_type == "Wage + Wage")

cat(paste("   Wage+Wage observations:", nrow(ww_obs), "\n"))

ww_leavers <- ww_obs |>
  mutate(
    destination = case_when(
      is_last_obs                                                               ~ "Exited survey",
      !is_consecutive_next                                                      ~ "Exited survey",
      is_consecutive_next & indep_type_lead == "Wage + Wage"       ~ "Stayer",
      is_consecutive_next & indep_type_lead != "Wage + Wage"       ~ "Transitioner"
    )
  ) |>
  filter(destination != "Stayer")

# Step 3: Compute shares by quarter
cat("Step 3: Computing outflow shares by quarter...\n")
total_leavers_ww <- ww_leavers |>
  group_by(date) |>
  summarise(total_leavers = sum(extri, na.rm = TRUE), .groups = "drop")

leaver_shares <- ww_leavers |>
  group_by(date, destination) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_leavers_ww, by = "date") |>
  mutate(share = count / total_leavers * 100) |>
  arrange(date, destination)

transitioner_dest_detail <- ww_leavers |>
  filter(destination == "Transitioner") |>
  group_by(date, indep_type_lead) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_leavers_ww, by = "date") |>
  mutate(share = count / total_leavers * 100) |>
  arrange(date, indep_type_lead)

# Censor last quarter
last_quarter_ww <- max(leaver_shares$date)
cat(paste("   Censoring last quarter:", last_quarter_ww, "\n"))

# Color palette for indep_type values
indep_type_colors <- c(
  "Wage only"                 = "#E41A1C",
  "Wage + Wage"               = "#FF7F00",
  "Wage + Independent"        = "#377EB8",
  "Independent + Wage"        = "#4DAF4A",
  "Independent + Independent" = "#984EA3",
  "Independent only"          = "#A65628"
)

# Step 4: Plot 1 — Share of leavers: exited survey vs transitioned
cat("Step 4: Creating leaver breakdown plot...\n")
plot_data_shares <- leaver_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date < last_quarter_ww)

plot_leaver_shares <- ggplot(plot_data_shares,
                             aes(x = date, y = share, color = destination, fill = destination)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  scale_color_manual(values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")) +
  scale_fill_manual(values  = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Wage+Wage Leavers: Breakdown (2013-2020)",
    subtitle = "Share among those who left Wage+Wage status (excludes stayers)",
    x        = "Year",
    y        = "Share of Leavers (%)",
    color    = "Destination",
    fill     = "Destination"
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(plot_leaver_shares)
ggsave(file.path(output_dir, "graph_wage_wage_outflows.png"),
       plot = plot_leaver_shares, width = 12, height = 6, dpi = 300)

# Step 5: Plot 2 — Transitioner destination detail
cat("Step 5: Creating transitioner destination detail plot...\n")
plot_data_dest <- transitioner_dest_detail |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date < last_quarter_ww)

plot_dest <- ggplot(plot_data_dest,
                    aes(x = date, y = share, color = indep_type_lead, fill = indep_type_lead)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  scale_color_manual(values = indep_type_colors) +
  scale_fill_manual(values  = indep_type_colors) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Wage+Wage Leavers: Destination Status (2013-2020)",
    subtitle = "Share of all leavers each quarter (excludes stayers)",
    x        = "Year",
    y        = "Share of Leavers (%)",
    color    = "Destination Status",
    fill     = "Destination Status"
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(plot_dest)
ggsave(file.path(output_dir, "graph_wage_wage_outflow_detail.png"),
       plot = plot_dest, width = 12, height = 6, dpi = 300)

# Step 6: Plot 3 — Absolute weighted counts
cat("Step 6: Creating absolute leaver count plot...\n")
plot_data_abs <- leaver_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date < last_quarter_ww)

plot_abs <- ggplot(plot_data_abs, aes(x = date, y = count, color = destination, fill = destination)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  scale_color_manual(values = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")) +
  scale_fill_manual(values  = c("Transitioner" = "#E41A1C", "Exited survey" = "#999999")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title    = "Wage+Wage Leavers: Absolute Counts (2013-2020)",
    subtitle = "Weighted population counts of those leaving Wage+Wage each quarter",
    x        = "Year",
    y        = "Weighted Count",
    color    = "Destination",
    fill     = "Destination"
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(plot_abs)
ggsave(file.path(output_dir, "graph_wage_wage_outflows_absolute.png"),
       plot = plot_abs, width = 12, height = 6, dpi = 300)

cat("\n========================================\n")
cat("Wage+Wage Outflow Analysis Summary\n")
cat("========================================\n\n")
cat("Plots saved:\n")
cat("  1. graph_wage_wage_outflows.png (exited vs transitioned, shares among leavers)\n")
cat("  2. graph_wage_wage_outflow_detail.png (destination status detail)\n")
cat("  3. graph_wage_wage_outflows_absolute.png (weighted leaver counts)\n\n")
cat("Wage+Wage outflow analysis completed!\n")

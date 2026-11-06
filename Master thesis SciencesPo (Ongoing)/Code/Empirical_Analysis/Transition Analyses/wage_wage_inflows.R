
# === Wage+Wage Stock Decomposition (using indep_type) ===
# Plots the composition of people in Wage+Wage status:
# stayers, new entrants, and transitioners (with origin detail)
# ============================================================

cat("Starting wage_wage inflow analysis...\n")

# Step 1: Build panel data
cat("Step 1: Building panel data...\n")
panel_ww <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(indep_type)) |>
  select(individual_id, date, indep_type, extri) |>
  collect() |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  mutate(
    indep_type_lag = lag(indep_type, 1),
    time_diff          = as.numeric(difftime(date, lag(date), units = "days")),
    is_consecutive     = (time_diff >= 80 & time_diff <= 100),
    is_first_obs       = row_number() == 1
  ) |>
  ungroup()

cat(paste("   Total observations:", nrow(panel_ww), "\n"))

# Step 2: Filter to Wage+Wage and classify origin
cat("Step 2: Classifying Wage+Wage individuals by origin...\n")
ww_decomp <- panel_ww |>
  filter(indep_type == "Wage + Wage") |>
  mutate(
    origin = case_when(
      is_first_obs                                              ~ "New entrant",
      !is_consecutive                                          ~ "New entrant",
      is_consecutive & indep_type_lag == "Wage + Wage"    ~ "Stayer",
      is_consecutive & indep_type_lag != "Wage + Wage"    ~ "Transitioner"
    )
  )

# Step 3: Compute shares by quarter
cat("Step 3: Computing shares by quarter...\n")
total_ww_by_quarter <- ww_decomp |>
  group_by(date) |>
  summarise(total_ww = sum(extri, na.rm = TRUE), .groups = "drop")

decomp_shares <- ww_decomp |>
  group_by(date, origin) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_ww_by_quarter, by = "date") |>
  mutate(share = count / total_ww * 100) |>
  arrange(date, origin)

transitioner_detail <- ww_decomp |>
  filter(origin == "Transitioner") |>
  group_by(date, indep_type_lag) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_ww_by_quarter, by = "date") |>
  mutate(share = count / total_ww * 100) |>
  arrange(date, indep_type_lag)

# Censor first quarter
first_quarter_ww <- min(decomp_shares$date)
cat(paste("   Censoring first quarter:", first_quarter_ww, "\n"))

# Color palette for indep_type values
indep_type_colors <- c(
  "Wage only"                 = "#E41A1C",
  "Wage + Wage"               = "#FF7F00",
  "Wage + Independent"        = "#377EB8",
  "Independent + Wage"        = "#4DAF4A",
  "Independent + Independent" = "#984EA3",
  "Independent only"          = "#A65628"
)

# Step 4: Plot 1 — Stayer / Transitioner / New entrant shares
cat("Step 4: Creating decomposition plot...\n")
plot_data_decomp <- decomp_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date > first_quarter_ww)

plot_decomp <- ggplot(plot_data_decomp, aes(x = date, y = share, color = origin, fill = origin)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  scale_color_manual(values = c("Stayer" = "#377EB8", "Transitioner" = "#E41A1C", "New entrant" = "#4DAF4A")) +
  scale_fill_manual(values  = c("Stayer" = "#377EB8", "Transitioner" = "#E41A1C", "New entrant" = "#4DAF4A")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Decomposition of Wage+Wage Stock by Origin (2013-2020)",
    subtitle = "Share of total Wage+Wage population each quarter",
    x        = "Year",
    y        = "Share of Wage+Wage (%)",
    color    = "Origin",
    fill     = "Origin"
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

print(plot_decomp)
ggsave(file.path(output_dir, "graph_wage_wage_decomposition.png"),
       plot = plot_decomp, width = 12, height = 7, dpi = 300)

# Step 5: Plot 2 — Transitioner detail: which previous status feeds into Wage+Wage?
cat("Step 5: Creating transitioner origin detail plot...\n")
plot_data_detail <- transitioner_detail |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date > first_quarter_ww)

plot_detail <- ggplot(plot_data_detail,
                      aes(x = date, y = share, color = indep_type_lag, fill = indep_type_lag)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  scale_color_manual(values = indep_type_colors) +
  scale_fill_manual(values  = indep_type_colors) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Wage+Wage Entrants: Origin Status (2013-2020)",
    subtitle = "Share of total Wage+Wage population each quarter",
    x        = "Year",
    y        = "Share of Wage+Wage (%)",
    color    = "Previous Status",
    fill     = "Previous Status"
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

print(plot_detail)
ggsave(file.path(output_dir, "graph_wage_wage_transitioner_detail.png"),
       plot = plot_detail, width = 12, height = 7, dpi = 300)

# Step 6: Plot 3 — Absolute weighted counts
cat("Step 6: Creating absolute count plot...\n")
plot_data_abs <- decomp_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"), date > first_quarter_ww)

plot_abs <- ggplot(plot_data_abs, aes(x = date, y = count, color = origin, fill = origin)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  scale_color_manual(values = c("Stayer" = "#377EB8", "Transitioner" = "#E41A1C", "New entrant" = "#4DAF4A")) +
  scale_fill_manual(values  = c("Stayer" = "#377EB8", "Transitioner" = "#E41A1C", "New entrant" = "#4DAF4A")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title    = "Wage+Wage Entrants: Absolute Counts (2013-2020)",
    subtitle = "Weighted population counts each quarter",
    x        = "Year",
    y        = "Weighted Count",
    color    = "Origin",
    fill     = "Origin"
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
ggsave(file.path(output_dir, "graph_wage_wage_absolute_counts.png"),
       plot = plot_abs, width = 12, height = 7, dpi = 300)

cat("\n========================================\n")
cat("Wage+Wage Inflow Analysis Summary\n")
cat("========================================\n\n")
cat("Plots saved:\n")
cat("  1. graph_wage_wage_decomposition.png (stayer/transitioner/new entrant)\n")
cat("  2. graph_wage_wage_transitioner_detail.png (which status transitioners came from)\n")
cat("  3. graph_wage_wage_absolute_counts.png (weighted population levels)\n\n")
cat("Wage+Wage inflow analysis completed!\n")

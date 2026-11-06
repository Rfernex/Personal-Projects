# === Micro Only Stock Decomposition (using micro_type) =====================
# Plots the evolution of the composition of the Micro only stock
# (stayers, new entrants, transitioners). Mirrors pure_entrepreneur_inflows.R
# but targets micro_type == "Micro only" (auto-entrepreneurs without
# a secondary job).
# ============================================================================

cat("Starting Micro Only stock decomposition...\n")

# Step 1: Build panel with micro_type
cat("Step 1: Building panel data...\n")
panel_mo <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(micro_type)) |>
  select(individual_id, date, micro_type, extri) |>
  collect()

cat(paste("   Total observations with non-NA micro_type:", nrow(panel_mo), "\n"))

# Step 2: Create lagged status and consecutive flag
cat("Step 2: Creating lagged status...\n")
panel_mo <- panel_mo |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  mutate(
    micro_type_lag = lag(micro_type, 1),
    time_diff = as.numeric(difftime(date, lag(date), units = "days")),
    is_consecutive = (time_diff >= 80 & time_diff <= 100),
    is_first_obs = row_number() == 1
  ) |>
  ungroup()

# Step 3: Filter to Micro only and classify origin
cat("Step 3: Classifying Micro only individuals by origin...\n")

mo_decomp <- panel_mo |>
  filter(micro_type == "Micro only") |>
  mutate(
    origin = case_when(
      is_first_obs ~ "New entrant",
      !is_consecutive ~ "New entrant",
      is_consecutive & micro_type_lag == "Micro only" ~ "Stayer",
      is_consecutive & micro_type_lag != "Micro only" ~ "Transitioner"
    )
  )

# Step 4: Compute shares by quarter
cat("Step 4: Computing shares by quarter...\n")
total_mo_by_quarter <- mo_decomp |>
  group_by(date) |>
  summarise(total_mo = sum(extri, na.rm = TRUE), .groups = "drop")

decomp_shares <- mo_decomp |>
  group_by(date, origin) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_mo_by_quarter, by = "date") |>
  mutate(share = count / total_mo * 100,
         year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date))) |>
  arrange(date, origin)

# Transitioner detail: which micro_type did they come from?
transitioner_detail <- mo_decomp |>
  filter(origin == "Transitioner") |>
  group_by(date, micro_type_lag) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  left_join(total_mo_by_quarter, by = "date") |>
  mutate(share = count / total_mo * 100,
         year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date))) |>
  arrange(date, micro_type_lag)

first_quarter_inflow <- min(decomp_shares$date)
cat(paste("   Censoring first quarter from plots:", first_quarter_inflow, "\n"))

origin_colors <- c("Stayer" = "#377EB8",
                   "Transitioner" = "#E41A1C",
                   "New entrant" = "#4DAF4A")

# Plot 1: Stayer / Transitioner / New entrant shares
cat("Step 5: Creating decomposition plot...\n")
plot_data_decomp <- decomp_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"),
         date > first_quarter_inflow)

plot_decomp <- ggplot(plot_data_decomp, aes(x = date, y = share, color = origin, fill = origin)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed",
             color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(title    = "Decomposition of Micro Only Stock by Origin (2013-2020)",
       subtitle = "Share of total Micro Only population each quarter",
       x = "Year", y = "Share of Micro Only (%)",
       color = "Origin", fill = "Origin") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(values = origin_colors) +
  scale_fill_manual(values  = origin_colors) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 11),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom",
        panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA))

print(plot_decomp)
ggsave(file.path(output_dir, "graph_micro_only_decomposition.png"),
       plot = plot_decomp, width = 12, height = 7, dpi = 300)

# Plot 2: Transitioner detail: which previous status feeds Micro only?
cat("Step 6: Creating transitioner detail plot...\n")
plot_data_detail <- transitioner_detail |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"),
         date > first_quarter_inflow)

prev_colors_micro <- c(
  "Wage only"     = "#E41A1C",
  "Wage + Wage"   = "#FF7F00",
  "Wage + Micro"  = "#F781BF",
  "Micro only"    = "#377EB8",
  "Micro + Wage"  = "#4DAF4A",
  "Micro + Micro" = "#984EA3"
)

plot_detail <- ggplot(plot_data_detail,
                      aes(x = date, y = share,
                          color = micro_type_lag, fill = micro_type_lag)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed",
             color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(title    = "Micro Only Entrants: Origin Status (2013-2020)",
       subtitle = "Share of total Micro Only population each quarter",
       x = "Year", y = "Share of Micro Only (%)",
       color = "Previous Status", fill = "Previous Status") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(values = prev_colors_micro) +
  scale_fill_manual(values  = prev_colors_micro) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 11),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom",
        panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA))

print(plot_detail)
ggsave(file.path(output_dir, "graph_micro_only_transitioner_detail.png"),
       plot = plot_detail, width = 12, height = 7, dpi = 300)

# Plot 3: Absolute weighted counts
cat("Step 7: Creating absolute count plot...\n")
plot_data_abs <- decomp_shares |>
  filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31"),
         date > first_quarter_inflow)

plot_abs <- ggplot(plot_data_abs, aes(x = date, y = count, color = origin, fill = origin)) +
  geom_area(alpha = 0.3, position = "stack") +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed",
             color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  labs(title    = "Micro Only Entrants: Absolute Counts (2013-2020)",
       subtitle = "Weighted population counts each quarter",
       x = "Year", y = "Weighted Count",
       color = "Origin", fill = "Origin") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::comma) +
  scale_color_manual(values = origin_colors) +
  scale_fill_manual(values  = origin_colors) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 11),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom",
        panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA))

print(plot_abs)
ggsave(file.path(output_dir, "graph_micro_only_absolute_counts.png"),
       plot = plot_abs, width = 12, height = 7, dpi = 300)

cat("\n========================================\n")
cat("Micro Only Inflow Analysis Summary\n")
cat("========================================\n\n")
cat("Plots saved:\n")
cat("  1. graph_micro_only_decomposition.png\n")
cat("  2. graph_micro_only_transitioner_detail.png\n")
cat("  3. graph_micro_only_absolute_counts.png\n\n")
cat("Micro only inflow analysis completed!\n")

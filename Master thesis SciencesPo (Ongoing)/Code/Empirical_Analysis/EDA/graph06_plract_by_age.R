
# ======= Graph 6: pluriactivity rate by age group (2015-2020) =================
# Share of actives with more than one job (plract == 1), by age band.
# plract stops being defined in 2021, hence the end date.
# ==============================================================================

cat("Generating pluriactivity-by-age trends plot...\n")

# --- Step 1: Build quarterly series by age group ----------------------------

age_breaks <- c(15, 25, 35, 45, 55, Inf)
age_labels  <- c("15–24", "25–34", "35–44", "45–54", "55+")
age_colors  <- c(
  "15–24" = "#E41A1C",
  "25–34" = "#FF7F00",
  "35–44" = "#4DAF4A",
  "45–54" = "#377EB8",
  "55+"   = "#984EA3"
)

base_age <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    date >= as.Date("2015-01-01"),
    date <= as.Date("2020-12-31"),
    !is.na(age),
    age >= 15, age < 65
  ) |>
  mutate(
    age_group = cut(age, breaks = age_breaks, labels = age_labels,
                    right = FALSE, include.lowest = TRUE)
  ) |>
  filter(!is.na(age_group))

# Denominator: all active workers by quarter x age group
denom <- base_age |>
  group_by(date, age_group) |>
  summarise(total = sum(extri, na.rm = TRUE), .groups = "drop")

# Numerator: pluriactive workers
numer <- base_age |>
  filter(plract == 1) |>
  group_by(date, age_group) |>
  summarise(plract_count = sum(extri, na.rm = TRUE), .groups = "drop")

series <- denom |>
  left_join(numer, by = c("date", "age_group")) |>
  mutate(
    plract_count = if_else(is.na(plract_count), 0, plract_count),
    share = plract_count / total * 100,
    se    = sqrt(share * (100 - share) / total) * 1.96,
    age_group = factor(age_group, levels = age_labels)
  )

cat(paste0("   Distinct quarters: ", n_distinct(series$date), "\n"))
cat(paste0("   Age groups: ", paste(age_labels, collapse = ", "), "\n"))

# --- Step 2: Combined plot (all age groups on one panel) --------------------
cat("Step 2: Building combined plot...\n")

plot_combined <- ggplot(series, aes(x = date, y = share,
                                    color = age_group, fill = age_group)) +
  geom_ribbon(aes(ymin = share - se, ymax = share + se),
              alpha = 0.15, color = NA) +
  geom_line(linewidth = 1.0) +
  geom_vline(xintercept = as.Date("2018-01-01"),
             linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf,
           label = "Micro reform", hjust = -0.08, vjust = 1.5,
           size = 3.5, fontface = "italic") +
  scale_color_manual(values = age_colors) +
  scale_fill_manual(values  = age_colors) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Pluriactivity Rate by Age Group (2015–2020)",
    subtitle = "Share of active population (acteu = 1) with plract = 1",
    x        = "Year",
    y        = "Share (%)",
    color    = "Age group",
    fill     = "Age group",
    caption  = "Shaded bands: 95% CI. Weighted by extri. Vertical line: 2018-Q1 micro-entrepreneur reform."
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
  guides(color = guide_legend(nrow = 1))

print(plot_combined)
ggsave(
  file.path(output_dir, "graph6_plract_by_age.png"),
  plot = plot_combined, width = 13, height = 6, dpi = 300
)

cat("Saved outputs:\n")
cat("  graph6_plract_by_age.png\n")
cat("Graph 6 (pluriactivity by age) completed successfully!\n")

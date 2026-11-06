
# === Graph 5: Gender Differential Trends in Pluriactivity (2015-2020) ===
# Plots the evolution of 4 pluriactivity types by gender
# ===========================================================================

cat("Generating gender differential trends plot...\n")

# Filter and aggregate by gender in arrow
results_gender <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    date >= as.Date("2015-01-01"),
    date <= as.Date("2020-12-31"),
    indep_type %in% c("Wage + Wage", "Wage + Independent", "Independent + Wage", "Independent + Independent"),
    !is.na(sexe),
    sexe %in% c(1, 2)
  ) |>
  mutate(
    gender = case_when(
      sexe == 1 ~ "Men",
      sexe == 2 ~ "Women",
      TRUE ~ NA_character_
    )
  ) |>
  group_by(date, gender, indep_type) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

# Calculate total active population by gender and date
total_active_gender <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    date >= as.Date("2015-01-01"),
    date <= as.Date("2020-12-31"),
    !is.na(sexe),
    sexe %in% c(1, 2)
  ) |>
  mutate(
    gender = case_when(
      sexe == 1 ~ "Men",
      sexe == 2 ~ "Women",
      TRUE ~ NA_character_
    )
  ) |>
  group_by(date, gender) |>
  summarise(total = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

# Join and calculate shares
results_gender <- results_gender |>
  left_join(total_active_gender, by = c("date", "gender")) |>
  mutate(
    share = count / total * 100,
    se = sqrt(share * (100 - share) / total) * 1.96  # 95% CI
  )

# Create the faceted plot by gender
plot_gender <- ggplot(results_gender, aes(x = date, y = share, color = indep_type, fill = indep_type)) +
  geom_line(linewidth = 1) +
  geom_ribbon(aes(ymin = share - se, ymax = share + se), alpha = 0.2, color = NA) +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf, label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  facet_wrap(~gender, ncol = 2) +
  labs(
    title = "Gender Differential Trends in Multiple Jobholding (2015-2020)",
    subtitle = "Share of active population by indep_type category and gender",
    x = "Year",
    y = "Share of Active Population (%)",
    color = "Employment Type",
    fill = "Employment Type",
    caption = "Shaded areas represent 95% confidence intervals."
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(values = c(
    "Wage + Wage"                 = "#4DAF4A",
    "Wage + Independent"          = "#984EA3",
    "Independent + Wage"          = "#FF7F00",
    "Independent + Independent"   = "#A65628"
  )) +
  scale_fill_manual(values = c(
    "Wage + Wage"                 = "#4DAF4A",
    "Wage + Independent"          = "#984EA3",
    "Independent + Wage"          = "#FF7F00",
    "Independent + Independent"   = "#A65628"
  )) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    strip.text = element_text(face = "bold", size = 12),
    plot.caption = element_text(hjust = 0, size = 8),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  ) +
  guides(color = guide_legend(nrow = 2))

# Display the plot
print(plot_gender)


# Save the plot
ggsave(
  file.path(output_dir, "graph5_gender_trends.png"),
  plot = plot_gender,
  width = 14,
  height = 7,
  dpi = 300
)

cat("Graph 5 completed successfully!\n")

# === Graph 5b: All indep_type categories by gender ===
cat("Generating gender trends by indep_type (all categories)...\n")

all_indep_cats <- c("Wage only", "Independent only")

# Independent only is BROAD: indep_type=="Independent only" OR micro_type=="Micro only".
# This guarantees Independent only ⊇ Micro only (auto-entrepreneurs not coded as
# stc==1 in indep_type are still captured via micro_type).
results_gender_all <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    date >= as.Date("2015-01-01"),
    date <= as.Date("2020-12-31"),
    !is.na(sexe),
    sexe %in% c(1, 2),
    (!is.na(indep_type) & indep_type %in% all_indep_cats) |
    (!is.na(micro_type) & micro_type == "Micro only")
  ) |>
  mutate(
    gender = case_when(
      sexe == 1 ~ "Men",
      sexe == 2 ~ "Women"
    ),
    indep_type = case_when(
      !is.na(indep_type) & indep_type == "Wage only"        ~ "Wage only",
      (!is.na(indep_type) & indep_type == "Independent only") |
        (!is.na(micro_type) & micro_type == "Micro only")    ~ "Independent only",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(indep_type)) |>
  group_by(date, gender, indep_type) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

# Reuse total_active_gender computed above
results_gender_all <- results_gender_all |>
  left_join(total_active_gender, by = c("date", "gender")) |>
  mutate(
    share = count / total * 100,
    se    = sqrt(share * (100 - share) / total) * 1.96
  )

results_gender_all$indep_type <- factor(
  results_gender_all$indep_type,
  levels = all_indep_cats
)

gender_colors <- c(
  "Men"   = "#1F78B4",
  "Women" = "#E31A1C"
)

# Facet by category (one panel per single-jobholding type) with both genders
# overlaid in each panel. `scales = "free_y"` keeps Wage only (~80%) and
# Independent only (~5-10%) on legible scales; otherwise the Independent-only
# line is visually flat against the Wage-only line.
plot_gender_all <- ggplot(results_gender_all,
                          aes(x = date, y = share,
                              color = gender, fill = gender)) +
  geom_line(linewidth = 1) +
  geom_ribbon(aes(ymin = share - se, ymax = share + se),
              alpha = 0.2, color = NA) +
  geom_vline(xintercept = as.Date("2018-01-01"),
             linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf,
           label = "Micro reform",
           hjust = -0.1, vjust = 1.5, size = 3.5, fontface = "italic") +
  facet_wrap(~indep_type, ncol = 2, scales = "free_y") +
  labs(
    title    = "Gender Differential Trends in Single Jobholding (2015-2020)",
    subtitle = "Share of active population by gender; one panel per single-jobholding type (free y-axis)",
    x        = "Year",
    y        = "Share of Active Population (%)",
    color    = "Gender",
    fill     = "Gender",
    caption  = "Shaded areas represent 95% confidence intervals. Note: y-axes differ across panels."
  ) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_color_manual(values = gender_colors) +
  scale_fill_manual(values  = gender_colors) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    legend.position  = "bottom",
    strip.text       = element_text(face = "bold", size = 12),
    plot.caption     = element_text(hjust = 0, size = 8),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(plot_gender_all)

ggsave(
  file.path(output_dir, "graph5b_gender_trends_all_types.png"),
  plot  = plot_gender_all,
  width = 14,
  height = 7,
  dpi   = 300
)

cat("Graph 5b (all indep_type by gender) completed successfully!\n")

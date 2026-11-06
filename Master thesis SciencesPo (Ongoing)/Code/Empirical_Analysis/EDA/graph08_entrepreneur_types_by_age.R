
# ======= Graph 8: entrepreneur types by age group (2015-2020) =================
# Share of actives in each micro_type category, one panel per age band.
# ==============================================================================

cat("Generating entrepreneur types by age group plot...\n")

ent_types <- c("Wage + Wage", "Wage + Micro",
               "Micro + Wage", "Micro + Micro")

ent_labels <- c(
  "Wage + Wage"   = "Wage + Wage",
  "Wage + Micro"  = "Wage + Micro",
  "Micro + Wage"  = "Micro + Wage",
  "Micro + Micro" = "Micro + Micro"
)

ent_colors <- c(
  "Wage + Wage"   = "#4DAF4A",
  "Wage + Micro"  = "#377EB8",
  "Micro + Wage"  = "#FF7F00",
  "Micro + Micro" = "#984EA3"
)

age_breaks <- c(15, 25, 35, 45, 55, Inf)
age_labels  <- c("15-24", "25-34", "35-44", "45-54", "55+")

# --- Step 1: Build quarterly series ------------------------------------------
cat("Step 1: Computing quarterly shares by age group and entrepreneur type...\n")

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

# Numerator: each entrepreneur type
numer <- base_age |>
  filter(micro_type %in% ent_types) |>
  group_by(date, age_group, micro_type) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop")

# Cross-join to keep zeros for missing type x quarter x age combinations
series <- denom |>
  tidyr::crossing(micro_type = ent_types) |>
  left_join(numer, by = c("date", "age_group", "micro_type")) |>
  mutate(
    count = if_else(is.na(count), 0, count),
    share = count / total * 100,
    se    = sqrt(share * (100 - share) / total) * 1.96,
    ent_label  = factor(ent_labels[micro_type],
                        levels = unname(ent_labels)),
    age_group  = factor(age_group, levels = age_labels)
  )

cat(paste0("   Distinct quarters: ", n_distinct(series$date), "\n"))

# --- Step 2: Plot (facet on age group, lines per entrepreneur type) -----------
cat("Step 2: Building faceted plot...\n")

plot_ent_age <- ggplot(series,
                       aes(x = date, y = share,
                           color = ent_label, fill = ent_label)) +
  geom_ribbon(aes(ymin = share - se, ymax = share + se),
              alpha = 0.12, color = NA) +
  geom_line(linewidth = 0.9) +
  geom_vline(xintercept = as.Date("2018-01-01"),
             linetype = "dashed", color = "black", linewidth = 0.75) +
  annotate("text", x = as.Date("2018-01-01"), y = Inf,
           label = "Micro reform", hjust = -0.08, vjust = 1.5,
           size = 3.0, fontface = "italic") +
  scale_color_manual(values = ent_colors) +
  scale_fill_manual(values  = ent_colors) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  facet_wrap(~ age_group, ncol = 3, scales = "free_y") +
  labs(
    title    = "Entrepreneur Types by Age Group (2015–2020)",
    subtitle = "Share of active population (acteu = 1) by micro_type; free y-axis per age group",
    x        = "Year",
    y        = "Share of Active Population (%)",
    color    = "Entrepreneur type",
    fill     = "Entrepreneur type",
    caption  = "Shaded bands: 95% CI. Weighted by extri. Vertical line: 2018-Q1 micro-entrepreneur reform."
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    plot.caption     = element_text(hjust = 0, size = 8),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    legend.position  = "bottom",
    strip.text       = element_text(face = "bold", size = 11),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  ) +
  guides(color = guide_legend(nrow = 1))

print(plot_ent_age)
ggsave(
  file.path(output_dir, "graph8_entrepreneur_types_by_age.png"),
  plot = plot_ent_age, width = 14, height = 9, dpi = 300
)

cat("Saved outputs:\n")
cat("  graph8_entrepreneur_types_by_age.png\n")
cat("Graph 8 (entrepreneur types by age) completed successfully!\n")

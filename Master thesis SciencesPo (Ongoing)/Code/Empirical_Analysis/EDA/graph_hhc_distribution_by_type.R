# ======= Distribution of weekly main hours (hhc) by job type ==================
# Wage only vs Wage + Micro vs Wage + Independent, for 0 < hhc <= 80.
# Weights extri, whole period.
# ==============================================================================

cat("Starting EDA: hhc distribution by job type...\n")

dist <- bind_rows(
  df_arrow |> filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
                     !is.na(extri), !is.na(indep_type),
                     indep_type == "Wage only") |>
    mutate(grp = "Wage only"),
  df_arrow |> filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
                     !is.na(extri), !is.na(micro_type),
                     micro_type == "Wage + Micro") |>
    mutate(grp = "Wage + Micro"),
  df_arrow |> filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
                     !is.na(extri), !is.na(indep_type),
                     indep_type == "Wage + Independent") |>
    mutate(grp = "Wage + Independent")
) |>
  filter(!is.na(hhc), hhc > 0, hhc <= 80) |>
  mutate(grp = factor(grp, levels = c("Wage only", "Wage + Micro",
                                       "Wage + Independent")))

cat("   Group sizes (0 < hhc <= 80):\n")
print(dist |> group_by(grp) |>
        summarise(n = n(),
                  mean_w = round(weighted.mean(hhc, extri), 1),
                  median = round(median(hhc), 1), .groups = "drop") |>
        as.data.frame(), row.names = FALSE)

cols3 <- c("Wage only" = "#377EB8", "Wage + Micro" = "#FF7F00",
           "Wage + Independent" = "#E41A1C")

p_overlay <- ggplot(dist, aes(hhc, weight = extri, color = grp, fill = grp)) +
  geom_density(alpha = 0.12, linewidth = 1.1) +
  scale_color_manual(values = cols3) +
  scale_fill_manual(values = cols3) +
  scale_x_continuous(breaks = seq(0, 80, 10)) +
  labs(
    title    = "Distribution of usual weekly hours (hhc) by job type",
    subtitle = "Weighted kernel density (extri)",
    x = "Usual weekly hours (hhc)", y = "Density", color = NULL, fill = NULL,
    caption  = paste0(
      "Sample: acteu = 1, age 15-64, non-AZ, 0 < hhc ≤ 80, 2014-Q2 onward. ",
      "Weighted by extri.\n",
      "Wage + Micro ⊂ Wage + Independent (micro is a sub-regime of the ",
      "broad independent category)."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    plot.caption     = element_text(hjust = 0, size = 8),
    legend.position  = "top",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

p_facet <- ggplot(dist, aes(hhc, weight = extri, fill = grp)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 2, boundary = 0,
                 alpha = 0.6, color = "white", linewidth = 0.1) +
  geom_density(linewidth = 0.9, color = "black") +
  facet_wrap(~ grp, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = cols3, guide = "none") +
  scale_x_continuous(breaks = seq(0, 80, 10)) +
  labs(
    title    = "Shape of hhc distribution by job type (faceted)",
    subtitle = "Weighted histogram + kernel density (extri)",
    x = "Usual weekly hours (hhc)", y = "Density"
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    strip.text       = element_text(face = "bold"),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out1 <- file.path(output_dir, "graph_hhc_distribution_overlay.png")
out2 <- file.path(output_dir, "graph_hhc_distribution_faceted.png")
ggsave(out1, plot = p_overlay, width = 11, height = 6, dpi = 300)
ggsave(out2, plot = p_facet,   width = 10, height = 9, dpi = 300)
cat(paste0("   Graph: ", basename(out1), "\n"))
cat(paste0("   Graph: ", basename(out2), "\n"))

cat("========================================\n")
cat("EDA: hhc distribution by job type — completed!\n")
cat("========================================\n")

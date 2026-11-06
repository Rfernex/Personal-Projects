# ======= Hours before and after the reform: Wage + Independent ================
# Main-job hours (hhc) and secondary hours (nbtot - hhc), 2016-17 vs 2018-19.
# emp2nbh (hours at the second employer) is shown as a check. Weights: extri.
# ==============================================================================

cat("Starting EDA: hours distributions pre vs post reform (Wage + Independent)...\n")

reform_date   <- as.Date("2018-01-01")
bw_start      <- as.Date("2016-01-01")
bw_end        <- as.Date("2019-12-31")

period_levels <- c("Pre-reform (2016\u201317)", "Post-reform (2018\u201319)")
period_colors <- c("Pre-reform (2016\u201317)"  = "#4393C3",
                   "Post-reform (2018\u201319)" = "#D6604D")

# ======= 1. Base sample and hours subsets ======================================

wi_base <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    age >= 15, age < 65,
    !is.na(indep_type),
    indep_type == "Wage + Independent",
    date >= bw_start,
    date <= bw_end,
    !is.na(extri)
  ) |>
  mutate(
    period = factor(
      if_else(date < reform_date, period_levels[1], period_levels[2]),
      levels = period_levels
    )
  )

# Primary hours: valid, strictly positive
wi_hhc <- wi_base |>
  filter(!is.na(hhc), hhc > 0, hhc < 99.5) |>
  select(period, hours = hhc, extri)

# Secondary hours: nbtot - hhc, strictly positive (worker reported > 0 secondary hrs)
wi_sec <- wi_base |>
  filter(
    !is.na(hhc),  hhc > 0,  hhc < 99.5,
    !is.na(nbtot), nbtot > hhc, nbtot < 99.5
  ) |>
  mutate(hours = nbtot - hhc) |>
  select(period, hours, extri)

# emp2nbh robustness: direct 2nd-employer reference-week hours, strictly positive
wi_emp2 <- wi_base |>
  filter(!is.na(emp2nbh), emp2nbh > 0, emp2nbh < 99.5) |>
  select(period, hours = emp2nbh, extri)

cat(sprintf("   Base Wage+Independent obs : %s\n", format(nrow(wi_base),  big.mark = ",")))
cat(sprintf("   Primary hours (hhc > 0)  : %s\n", format(nrow(wi_hhc),   big.mark = ",")))
cat(sprintf("   Secondary hours > 0      : %s\n", format(nrow(wi_sec),   big.mark = ",")))
cat(sprintf("   emp2nbh > 0 (robustness) : %s\n", format(nrow(wi_emp2),  big.mark = ",")))

# ======= 2. Density plot helper ================================================

plot_hours_density <- function(df, title, x_label, x_max = NA) {
  # Normalize weights within each period so densities are comparable across periods
  df <- df |>
    group_by(period) |>
    mutate(w = extri / sum(extri)) |>
    ungroup()

  n_pre  <- sum(df$period == period_levels[1])
  n_post <- sum(df$period == period_levels[2])

  p <- ggplot(df, aes(x = hours, color = period, fill = period, weight = w)) +
    geom_density(alpha = 0.20, linewidth = 0.9, adjust = 1.2) +
    scale_color_manual(values = period_colors) +
    scale_fill_manual(values = period_colors) +
    labs(
      title   = title,
      x       = x_label,
      y       = "Weighted density",
      color   = NULL,
      fill    = NULL,
      caption = paste0(
        "Sample: indep_type = 'Wage + Independent', acteu = 1, age \u2265 15. ",
        "Weights: extri (cross-sectional). Window: 2016-Q1 to 2019-Q4.\n",
        "Pre-reform n = ",  format(n_pre,  big.mark = ","),
        " | Post-reform n = ", format(n_post, big.mark = ","), "."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title       = element_text(face = "bold", size = 12),
      plot.caption     = element_text(hjust = 0, size = 7),
      legend.position  = "bottom",
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )

  if (!is.na(x_max)) p <- p + coord_cartesian(xlim = c(0, x_max))
  else               p <- p + coord_cartesian(xlim = c(0, NA))

  p
}

# ======= 3. Main panel: primary + secondary hours ==============================

cat("\n   Building primary hours density (hhc)...\n")
p_hhc <- plot_hours_density(
  wi_hhc,
  title   = "Primary job hours (hhc) \u2014 Wage + Independent workers",
  x_label = "Mean weekly primary-job hours",
  x_max   = 80
)

cat("   Building secondary hours density (nbtot \u2212 hhc)...\n")
p_sec <- plot_hours_density(
  wi_sec,
  title   = "Secondary job hours (nbtot \u2212 hhc) \u2014 Wage + Independent workers",
  x_label = "Mean weekly secondary-job hours",
  x_max   = 50
)

p_combined <- p_hhc / p_sec +
  plot_annotation(
    title    = "Hours worked pre vs post 2018 reform \u2014 Wage + Independent workers",
    subtitle = paste0(
      "Top: primary job hours (hhc) \u2502 ",
      "Bottom: secondary job hours (nbtot \u2212 hhc, strictly positive)"
    ),
    theme = theme(
      plot.title    = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10)
    )
  )

out_hours <- file.path(output_dir, "graph_hours_primary_secondary_wage_independent.png")
ggsave(out_hours, plot = p_combined, width = 11, height = 9, dpi = 300)
cat(paste0("   Saved: ", out_hours, "\n"))

# ======= 4. Robustness: emp2nbh ================================================

cat("\n   Building emp2nbh robustness density...\n")
p_emp2 <- plot_hours_density(
  wi_emp2,
  title   = "Second-employer hours (emp2nbh) \u2014 Wage + Independent workers [robustness]",
  x_label = "Reference-week hours for 2nd employer",
  x_max   = 50
)

out_emp2 <- file.path(output_dir, "graph_hours_emp2nbh_wage_independent.png")
ggsave(out_emp2, plot = p_emp2, width = 11, height = 5.5, dpi = 300)
cat(paste0("   Saved: ", out_emp2, "\n"))

cat("\n========================================\n")
cat("EDA hours distributions (Wage + Independent) \u2014 completed!\n")
cat(paste0("  ", out_hours, "\n"))
cat(paste0("  ", out_emp2,  "\n"))
cat("========================================\n")

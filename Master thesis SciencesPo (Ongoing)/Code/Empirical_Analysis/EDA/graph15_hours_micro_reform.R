# ======= Hours before and after the reform: micro-entrepreneurs ===============
# Panel A: main-job hours of Micro only. Panel B: secondary hours (nbtot - hhc)
# of Wage + Micro. 2016-17 vs 2018-19, weights extri.
# ==============================================================================

cat("Starting EDA: hours distributions pre vs post reform (micro_type)...\n")

reform_date   <- as.Date("2018-01-01")
bw_start      <- as.Date("2016-01-01")
bw_end        <- as.Date("2019-12-31")

period_levels <- c("Pre-reform (2016\u201317)", "Post-reform (2018\u201319)")
period_colors <- c("Pre-reform (2016\u201317)"  = "#4393C3",
                   "Post-reform (2018\u201319)" = "#D6604D")

# ======= 1. Base sample and hours subsets ======================================

micro_base <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    age >= 15, age < 65,
    !is.na(micro_type),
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

# Panel A: Micro only, primary hours (hhc), strictly positive
micro_hhc <- micro_base |>
  filter(
    micro_type == "Micro only",
    !is.na(hhc), hhc > 0, hhc < 99.5
  ) |>
  select(period, hours = hhc, extri)

# Panel B: Wage + Micro, secondary hours (nbtot - hhc), strictly positive
wm_sec <- micro_base |>
  filter(
    micro_type == "Wage + Micro",
    !is.na(hhc),  hhc > 0,  hhc < 99.5,
    !is.na(nbtot), nbtot > hhc, nbtot < 99.5
  ) |>
  mutate(hours = nbtot - hhc) |>
  select(period, hours, extri)

cat(sprintf("   Micro only — primary hours (hhc > 0)   : %s\n",
            format(nrow(micro_hhc), big.mark = ",")))
cat(sprintf("   Wage+Micro — secondary hours > 0        : %s\n",
            format(nrow(wm_sec),    big.mark = ",")))

# ======= 2. Density plot helper ================================================

plot_hours_density_micro <- function(df, title, x_label, sample_desc, x_max = NA) {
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
        "Sample: micro_type = '", sample_desc, "', acteu = 1, age \u2265 15. ",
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

# ======= 3. Build panels =======================================================

cat("\n   Building primary hours density (Micro only — hhc)...\n")
p_micro_hhc <- plot_hours_density_micro(
  micro_hhc,
  title       = "Primary job hours (hhc) \u2014 Micro only workers",
  x_label     = "Mean weekly primary-job hours",
  sample_desc = "Micro only",
  x_max       = 80
)

cat("   Building secondary hours density (Wage+Micro \u2014 nbtot \u2212 hhc)...\n")
p_wm_sec <- plot_hours_density_micro(
  wm_sec,
  title       = "Secondary job hours (nbtot \u2212 hhc) \u2014 Wage + Micro workers",
  x_label     = "Mean weekly secondary-job hours",
  sample_desc = "Wage + Micro",
  x_max       = 50
)

p_combined <- p_micro_hhc / p_wm_sec +
  plot_annotation(
    title    = "Entrepreneurial job hours pre vs post 2018 reform \u2014 Micro-entrepreneur workers",
    subtitle = paste0(
      "Top: primary job hours (hhc), Micro only \u2502 ",
      "Bottom: secondary job hours (nbtot \u2212 hhc, strictly positive), Wage + Micro"
    ),
    theme = theme(
      plot.title    = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10)
    )
  )

# ======= 4. Save ===============================================================

out_micro_hours <- file.path(output_dir, "graph_hours_micro_reform.png")
ggsave(out_micro_hours, plot = p_combined, width = 11, height = 9, dpi = 300)
cat(paste0("   Saved: ", out_micro_hours, "\n"))

cat("\n========================================\n")
cat("EDA hours distributions (micro_type) \u2014 completed!\n")
cat(paste0("  ", out_micro_hours, "\n"))
cat("========================================\n")

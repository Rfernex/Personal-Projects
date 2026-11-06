# ======= Income distributions before and after the reform =====================
# Part 1: densities of main and secondary earnings for Wage + Independent and
# Wage + Micro (log scale). Part 2: revenue brackets (revent) for Independent only
# and Micro only. First wave only (rga == 1), weights extridf, 2016-2019.
# ==============================================================================

cat("Starting EDA: salmee/salsee/revent pre vs post reform...\n")

reform_date <- as.Date("2018-01-01")
bw_start    <- as.Date("2016-01-01")
bw_end      <- as.Date("2019-12-31")

period_levels <- c("Pre-reform (2016–17)", "Post-reform (2018–19)")
period_colors <- c("Pre-reform (2016–17)" = "#4393C3",
                   "Post-reform (2018–19)" = "#D6604D")

# 
# PART 1: SALMEE / SALSEE DISTRIBUTIONS
# 
cat("\nPart 1: Building salmee/salsee density plots...\n")

# Helper: extract first-wave income data for one category.
# Requires BOTH salmee and salsee to be valid so both density plots come from
# the exact same sample (intersection), avoiding selection differences.
extract_income_pair <- function(type_col, cat_val) {
  df_arrow |>
    filter(
      rga == 1,
      acteu %in% ACTEU_FILTER,
      age >= 15, age < 65,
      date >= bw_start,
      date <= bw_end,
      !is.na(extridf),
      !is.na(.data[[type_col]]),
      .data[[type_col]] == cat_val,
      !is.na(salmee_gross), salmee_gross > 0, salmee < 9999998,
      !is.na(salsee_gross), salsee_gross > 0, salsee < 9999998
    ) |>
    mutate(
      period = factor(
        if_else(date < reform_date, period_levels[1], period_levels[2]),
        levels = period_levels
      )
    ) |>
    select(period, salmee_gross, salsee_gross, extridf)
}

# Helper: density plot for one income variable x one category
plot_density <- function(df, title, x_label) {
  # Normalize weights within each period so densities are comparable across periods
  df <- df |>
    group_by(period) |>
    mutate(w = extridf / sum(extridf)) |>
    ungroup()

  n_pre  <- df |> filter(period == period_levels[1]) |> nrow()
  n_post <- df |> filter(period == period_levels[2]) |> nrow()

  # Build the histogram first; then extract the *actual* bar positions and
  # heights from ggplot_build so the Δpp labels are guaranteed to track the
  # bars (no manual-binning misalignment, no missed bars). Labels are placed
  # above the taller of the pre/post bar at each bin.
  p_base <- ggplot(df, aes(x = income, color = period, fill = period, weight = w)) +
    geom_histogram(aes(y = after_stat(density)), alpha = 0.40,
                   position = "identity", binwidth = 0.05, colour = "white") +
    scale_x_log10(
      labels = scales::label_number(big.mark = ",", suffix = "€"),
      breaks = c(500, 1000, 2000, 5000, 10000, 20000)
    ) +
    scale_color_manual(values = period_colors) +
    scale_fill_manual(values  = period_colors)

  hist_data <- ggplot2::ggplot_build(p_base)$data[[1]]
  # Map ggplot's `group` integer to the period factor level (alphabetical /
  # factor-level order; both PANEL=1 here since no facetting in this helper).
  group_to_period <- levels(df$period)
  bar_data <- hist_data |>
    mutate(period = factor(group_to_period[group], levels = period_levels)) |>
    select(period, x, y) |>                # x is on the *transformed* (log10) scale
    tidyr::pivot_wider(names_from = period, values_from = y, values_fill = 0) |>
    rename(pre_y = !!period_levels[1], post_y = !!period_levels[2]) |>
    mutate(diff_pp = (post_y - pre_y) * 0.05 * 100,    # density x binwidth x 100
           x_orig  = 10^x,
           y_pos   = pmax(pre_y, post_y),
           label   = sprintf("%+.1f", diff_pp),
           text_col = if_else(diff_pp >= 0, "#1B7837", "#762A83"))

  # Drop bars where neither period has any mass at all (avoids "+0.0" clutter
  # over empty bins at the tails).
  diff_df <- bar_data |> filter(pre_y + post_y > 0)

  y_max_used <- max(diff_df$y_pos, na.rm = TRUE)

  p_base +
    geom_text(data = diff_df,
              aes(x = x_orig, y = y_pos, label = label),
              color = diff_df$text_col,
              vjust = -0.4, size = 2.5, fontface = "bold",
              inherit.aes = FALSE) +
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.18)),
                       limits = c(0, y_max_used * 1.18)) +
    labs(
      title    = title,
      x        = x_label,
      y        = "Weighted density",
      color    = NULL,
      fill     = NULL,
      caption  = paste0(
        "First-wave observations only (rga = 1). Weights: extridf. ",
        "Log₁₀ x-axis. Window: 2016-Q1 to 2019-Q4.\n",
        "Gross income: net declarations multiplied by 1.30 (salmee) or 1.30/1.67 (salsee, by regime). ",
        "Common sample: both salmee_gross and salsee_gross valid (non-missing, > 0). ",
        "Pre n = ", format(n_pre, big.mark = ","),
        " | Post n = ", format(n_post, big.mark = ","), ". ",
        "Per-bin pp change (post - pre) in green/purple above the taller of the two bars."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title      = element_text(face = "bold", size = 12),
      plot.caption    = element_text(hjust = 0, size = 7),
      legend.position = "bottom",
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )
}

# Wage + Independent (indep_type)
cat("   Extracting Wage+Independent data (common salmee/salsee sample)...\n")
wi_pair <- extract_income_pair("indep_type", "Wage + Independent")

p_wi_salmee <- plot_density(
  wi_pair |> transmute(period, income = salmee_gross, extridf),
  title   = "Primary wage income (salmee, gross) — Wage + Independent",
  x_label = "Monthly primary wage income, gross (€, log scale)"
)
p_wi_salsee <- plot_density(
  wi_pair |> transmute(period, income = salsee_gross, extridf),
  title   = "Secondary independent income (salsee, gross) — Wage + Independent",
  x_label = "Monthly secondary income, gross (€, log scale)"
)

p_wi <- p_wi_salmee / p_wi_salsee +
  plot_annotation(
    title    = "Income distributions pre vs post 2018 reform — Wage + Independent workers",
    subtitle = "Top: primary wage income (salmee) | Bottom: secondary independent income (salsee)",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10)
    )
  )

out_wi <- file.path(output_dir, "graph_salmee_salsee_wage_independent_reform.png")
ggsave(out_wi, plot = p_wi, width = 11, height = 9, dpi = 300)
cat(paste0("   Saved: ", out_wi, "\n"))

# Wage + Micro (micro_type)
cat("   Extracting Wage+Micro data (common salmee/salsee sample)...\n")
wm_pair <- extract_income_pair("micro_type", "Wage + Micro")

p_wm_salmee <- plot_density(
  wm_pair |> transmute(period, income = salmee_gross, extridf),
  title   = "Primary wage income (salmee, gross) — Wage + Micro",
  x_label = "Monthly primary wage income, gross (€, log scale)"
)
p_wm_salsee <- plot_density(
  wm_pair |> transmute(period, income = salsee_gross, extridf),
  title   = "Secondary micro-entrepreneur income (salsee, gross) — Wage + Micro",
  x_label = "Monthly secondary income, gross (€, log scale)"
)

p_wm <- p_wm_salmee / p_wm_salsee +
  plot_annotation(
    title    = "Income distributions pre vs post 2018 reform — Wage + Micro workers",
    subtitle = "Top: primary wage income (salmee) | Bottom: secondary micro-entrepreneur income (salsee)",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10)
    )
  )

out_wm <- file.path(output_dir, "graph_salmee_salsee_wage_micro_reform.png")
ggsave(out_wm, plot = p_wm, width = 11, height = 9, dpi = 300)
cat(paste0("   Saved: ", out_wm, "\n"))

# 
# PART 2: REVENT BAR CHARTS
# 
cat("\nPart 2: Building REVENT bar charts...\n")

revent_levels_ordered <- c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J")
revent_labels <- c(
  A = "<6k€", B = "6–10k€", C = "10–15k€", D = "15–20k€",
  E = "20–25k€", F = "25–30k€", G = "30–35k€", H = "35–50k€",
  I = "50–100k€", J = "≥100k€"
)

# Helper: compute weighted share of each REVENT category by period
compute_revent <- function(type_col, cat_val) {
  df_arrow |>
    filter(
      rga == 1,
      acteu %in% ACTEU_FILTER,
      age >= 15, age < 65,
      date >= bw_start,
      date <= bw_end,
      !is.na(extridf),
      !is.na(.data[[type_col]]),
      .data[[type_col]] == cat_val,
      !is.na(revent),
      revent %in% revent_levels_ordered   # exclude 8 (refusal), 9 (don't know)
    ) |>
    mutate(
      period = factor(
        if_else(date < reform_date, period_levels[1], period_levels[2]),
        levels = period_levels
      ),
      revent = factor(revent, levels = revent_levels_ordered, labels = revent_labels)
    ) |>
    group_by(period, revent) |>
    summarise(w = sum(extridf, na.rm = TRUE), .groups = "drop") |>
    group_by(period) |>
    mutate(share = w / sum(w) * 100) |>
    ungroup()
}

# Helper: REVENT bar chart
plot_revent <- function(df, title, n_pre, n_post) {
  ggplot(df, aes(x = revent, y = share, fill = period)) +
    geom_col(position = "dodge", alpha = 0.85, width = 0.7) +
    scale_fill_manual(values = period_colors) +
    labs(
      title   = title,
      x       = "Annual entrepreneurial revenue bracket",
      y       = "Weighted share within period (%)",
      fill    = NULL,
      caption = paste0(
        "First-wave observations only (rga = 1). Weights: extridf. ",
        "Window: 2016-Q1 to 2019-Q4.\n",
        "Pre n = ", format(n_pre, big.mark = ","),
        " | Post n = ", format(n_post, big.mark = ","),
        ". Excludes refusals/don't know (codes 8, 9) and missing values."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title      = element_text(face = "bold", size = 12),
      plot.caption    = element_text(hjust = 0, size = 7),
      axis.text.x     = element_text(angle = 40, hjust = 1, size = 8),
      legend.position = "bottom",
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )
}

# Helper: count raw obs per period for caption
count_n <- function(type_col, cat_val) {
  df_arrow |>
    filter(
      rga == 1, acteu %in% ACTEU_FILTER, age >= 15, age < 65,
      date >= bw_start, date <= bw_end,
      !is.na(.data[[type_col]]), .data[[type_col]] == cat_val,
      !is.na(revent), revent %in% revent_levels_ordered
    ) |>
    mutate(period = if_else(date < reform_date, period_levels[1], period_levels[2])) |>
    count(period)
}

# Independent only (indep_type)
cat("   Extracting Independent only data...\n")
indep_revent <- compute_revent("indep_type", "Independent only")
n_indep      <- count_n("indep_type", "Independent only")
n_indep_pre  <- n_indep |> filter(period == period_levels[1]) |> pull(n)
n_indep_post <- n_indep |> filter(period == period_levels[2]) |> pull(n)

p_indep_revent <- plot_revent(
  indep_revent,
  title  = "Entrepreneurial revenue (revent) — Independent only workers",
  n_pre  = n_indep_pre,
  n_post = n_indep_post
)

# Micro only (micro_type)
cat("   Extracting Micro only data...\n")
micro_revent <- compute_revent("micro_type", "Micro only")
n_micro      <- count_n("micro_type", "Micro only")
n_micro_pre  <- n_micro |> filter(period == period_levels[1]) |> pull(n)
n_micro_post <- n_micro |> filter(period == period_levels[2]) |> pull(n)

p_micro_revent <- plot_revent(
  micro_revent,
  title  = "Entrepreneurial revenue (revent) — Micro-entrepreneur only workers",
  n_pre  = n_micro_pre,
  n_post = n_micro_post
)

# Combined REVENT panel
p_revent <- p_indep_revent / p_micro_revent +
  plot_annotation(
    title    = "Entrepreneurial revenue distribution pre vs post 2018 reform",
    subtitle = "Top: independent-only workers | Bottom: micro-entrepreneur-only workers",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10)
    )
  )

out_revent <- file.path(output_dir, "graph_revent_independent_micro_reform.png")
ggsave(out_revent, plot = p_revent, width = 12, height = 10, dpi = 300)
cat(paste0("   Saved: ", out_revent, "\n"))

cat("\n========================================\n")
cat("EDA salmee/salsee/revent — completed!\n")
cat(paste0("  ", out_wi,     "\n"))
cat(paste0("  ", out_wm,     "\n"))
cat(paste0("  ", out_revent, "\n"))
cat("========================================\n")

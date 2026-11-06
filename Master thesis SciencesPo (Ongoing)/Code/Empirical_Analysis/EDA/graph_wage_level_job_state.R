
# === Graph: W+M and W+I shares among wage workers by salmee quintile ===========
# For active primary wage workers (acteu %in% ACTEU_FILTER, stc==3, age>=15) with valid
# salmee_gross, computes the share holding a secondary SE position (W+M or W+I)
# within each salmee_gross quintile, separately pre-reform and post-reform.
#
# W+M analysis : denominator = wage workers; numerator = micro_type=="Wage + Micro"
# W+I analysis : denominator = wage workers; numerator = indep_type=="Wage + Independent"
# These are two SEPARATE analyses — W+M and W+I are distinct categories.
#
# Period : pre-reform  = 2016-Q1 to 2017-Q4
#          post-reform = 2018-Q1 to 2019-Q4
# Weight : extri (normalized within quintile × period cell)
# Note   : df_arrow, script_dir, output_dir provided by run_sector_analysis.R
#          salmee_gross must be pre-computed in df_arrow (= main_parquet_parallel.R
#          or run_sector_analysis.R mutation block)
# =============================================================================

cat("Starting: W+M and W+I shares by wage quintile...\n")

win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")
reform_date <- as.Date("2018-01-01")

# =============================================================================
# 1. Build wage-worker sub-population (pooled over all quarters)
# =============================================================================

df_wage <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    !is.na(extri),
    stc == 3L,
    !is.na(salmee_gross), salmee_gross > 0, salmee_gross < 9999998,
    date >= win_start, date <= win_end
  ) |>
  mutate(
    period = factor(
      if_else(date < reform_date, "Pre-reform (2016\u201317)", "Post-reform (2018\u201319)"),
      levels = c("Pre-reform (2016\u201317)", "Post-reform (2018\u201319)")
    ),
    # Quintile computed across ALL observations (pooled pre + post)
    q5 = ntile(salmee_gross, 5)
  )

# Quintile labels: median monthly gross salary per quintile
q5_labels <- df_wage |>
  group_by(q5) |>
  summarise(
    med_gross = median(salmee_gross, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    q5_label = sprintf("Q%d\n(med. \u20ac%s/mo.)", q5,
                       format(round(med_gross, 0), big.mark = ","))
  )

cat(sprintf("  Wage worker observations: %s | Individuals: %s\n",
            format(nrow(df_wage), big.mark = ","),
            format(n_distinct(df_wage$individual_id), big.mark = ",")))

cat("\n  Quintile median gross monthly salary:\n")
print(as.data.frame(q5_labels[, c("q5", "med_gross")]), row.names = FALSE)

# =============================================================================
# 2. W+M share by quintile × period
# =============================================================================

wm_share <- df_wage |>
  mutate(y_wm = as.integer(!is.na(micro_type) & micro_type == "Wage + Micro")) |>
  group_by(period, q5) |>
  summarise(
    share_pct = weighted.mean(y_wm, extri, na.rm = TRUE) * 100,
    n_obs     = n(),
    .groups   = "drop"
  ) |>
  left_join(q5_labels[, c("q5", "q5_label")], by = "q5")

cat("\n  W+M share (%) by quintile and period:\n")
wm_wide <- wm_share |>
  select(period, q5, share_pct) |>
  tidyr::pivot_wider(names_from = period, values_from = share_pct) |>
  mutate(across(where(is.numeric), ~ round(.x, 3)))
print(as.data.frame(wm_wide), row.names = FALSE)

# =============================================================================
# 3. W+I share by quintile × period
# =============================================================================

wi_share <- df_wage |>
  mutate(y_wi = as.integer(!is.na(indep_type) & indep_type == "Wage + Independent")) |>
  group_by(period, q5) |>
  summarise(
    share_pct = weighted.mean(y_wi, extri, na.rm = TRUE) * 100,
    n_obs     = n(),
    .groups   = "drop"
  ) |>
  left_join(q5_labels[, c("q5", "q5_label")], by = "q5")

cat("\n  W+I share (%) by quintile and period:\n")
wi_wide <- wi_share |>
  select(period, q5, share_pct) |>
  tidyr::pivot_wider(names_from = period, values_from = share_pct) |>
  mutate(across(where(is.numeric), ~ round(.x, 3)))
print(as.data.frame(wi_wide), row.names = FALSE)

# =============================================================================
# 4. Plot
# =============================================================================

plot_colors <- c("Pre-reform (2016\u201317)"  = "#377EB8",
                 "Post-reform (2018\u201319)" = "#E41A1C")

caption_shared <- paste0(
  "Sample: acteu = 1, stc = 3 (primary wage), age \u2265 15, valid gross monthly salary ",
  "(salmee_gross > 0 and < 9,999,998). Salary quintiles computed across all quarters ",
  "pooled (2016\u201319). Bars show weighted shares (extri). "
)

p_wm <- ggplot(wm_share, aes(x = factor(q5), y = share_pct, fill = period)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  scale_fill_manual(values = plot_colors) +
  scale_x_discrete(labels = setNames(q5_labels$q5_label, q5_labels$q5)) +
  labs(
    title   = "Share Wage + Micro among primary wage workers, by salary quintile",
    x       = "Gross monthly salary quintile",
    y       = "Share W+M (%)",
    fill    = NULL,
    caption = paste0(caption_shared,
                     "Numerator: micro_type == \"Wage + Micro\".")
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.caption     = element_text(hjust = 0, size = 8),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

p_wi <- ggplot(wi_share, aes(x = factor(q5), y = share_pct, fill = period)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  scale_fill_manual(values = plot_colors) +
  scale_x_discrete(labels = setNames(q5_labels$q5_label, q5_labels$q5)) +
  labs(
    title   = "Share Wage + Independent among primary wage workers, by salary quintile",
    x       = "Gross monthly salary quintile",
    y       = "Share W+I (%)",
    fill    = NULL,
    caption = paste0(caption_shared,
                     "Numerator: indep_type == \"Wage + Independent\".")
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.caption     = element_text(hjust = 0, size = 8),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_wm <- file.path(output_dir, "graph_wage_level_wm_shares.png")
out_wi <- file.path(output_dir, "graph_wage_level_wi_shares.png")

ggsave(out_wm, plot = p_wm, width = 9, height = 5.5, dpi = 300)
ggsave(out_wi, plot = p_wi, width = 9, height = 5.5, dpi = 300)

cat(paste0("\n  Graph (W+M): ", basename(out_wm), "\n"))
cat(paste0("  Graph (W+I): ", basename(out_wi), "\n"))

cat("========================================\n")
cat("Wage level job-state share analysis completed!\n")
cat("========================================\n")

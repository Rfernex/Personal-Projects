
# === Graph: Share of Total Active Population with a Business in Group B ========
# For each of the 4 job states, what share of ALL active workers is in that
# state AND has their business sector in Group B (services)?
# Also plots the union (any Group B business owner) as a combined series.
#
# Denominatior : total active population (acteu %in% ACTEU_FILTER, age>=15, 2016-2019)
# Numerators   :
#   - Micro only ∩ Group B      : micro_type=="Micro only"       & nafg010n ∈ B
#   - Wage + Micro ∩ Group B    : micro_type=="Wage + Micro"      & nafg010pro2n ∈ B
#   - Independent only ∩ Group B: indep_type=="Independent only"  & nafg010n ∈ B
#   - Wage + Independent ∩ Group B: indep_type=="Wage+Independent" & nafg010pro2n ∈ B
#   - Combined (union)          : any of the above
#
# Group B: JZ, KZ, LZ, MN (Business services & finance) + OQ, RU (Public/social)
#
# Note: df_arrow, script_dir, output_dir provided by main_parquet_parallel.R / runner
# ==============================================================================

cat("Starting: share of total active pop with a Group B business...\n")

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")

group_b_codes <- c("JZ", "KZ", "LZ", "MN", "OQ", "RU")

# ── Base: total active population per quarter ─────────────────────────────────

total_active <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L, !is.na(extri),
         date >= win_start, date <= win_end) |>
  group_by(date) |>
  summarise(n_total = sum(extri, na.rm = TRUE), .groups = "drop")

# ── Helper: weighted sum of condition per quarter ────────────────────────────

wsum_q <- function(condition_expr_data) {
  condition_expr_data |>
    group_by(date) |>
    summarise(n = sum(extri, na.rm = TRUE), .groups = "drop")
}

# ── Micro only ∩ Group B (primary sector: nafg010n) ──────────────────────────

me_B <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L, !is.na(extri),
         date >= win_start, date <= win_end,
         !is.na(micro_type), micro_type == "Micro only",
         !is.na(nafg010n), nafg010n %in% group_b_codes) |>
  wsum_q() |> rename(n_me_B = n)

# ── Wage + Micro ∩ Group B (secondary sector: nafg010pro2n) ──────────────────

wm_B <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L, !is.na(extri),
         date >= win_start, date <= win_end,
         !is.na(micro_type), micro_type == "Wage + Micro",
         !is.na(nafg010pro2n), nafg010pro2n %in% group_b_codes) |>
  wsum_q() |> rename(n_wm_B = n)

# ── Independent only ∩ Group B (primary sector: nafg010n) ────────────────────

se_B <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L, !is.na(extri),
         date >= win_start, date <= win_end,
         !is.na(indep_type), indep_type == "Independent only",
         !is.na(nafg010n), nafg010n %in% group_b_codes) |>
  wsum_q() |> rename(n_se_B = n)

# ── Wage + Independent ∩ Group B (secondary sector: nafg010pro2n) ────────────

wi_B <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L, !is.na(extri),
         date >= win_start, date <= win_end,
         !is.na(indep_type), indep_type == "Wage + Independent",
         !is.na(nafg010pro2n), nafg010pro2n %in% group_b_codes) |>
  wsum_q() |> rename(n_wi_B = n)

# ── Combined union: any of the 4 conditions ──────────────────────────────────
# Note: a person could appear in both micro_type and indep_type columns (rare
# edge cases), so we mark at the individual level then aggregate.

combined_B <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L, !is.na(extri),
         date >= win_start, date <= win_end) |>
  mutate(
    in_groupB = (
      (!is.na(micro_type) & micro_type == "Micro only"      & !is.na(nafg010n)    & nafg010n    %in% group_b_codes) |
      (!is.na(micro_type) & micro_type == "Wage + Micro"     & !is.na(nafg010pro2n) & nafg010pro2n %in% group_b_codes) |
      (!is.na(indep_type) & indep_type == "Independent only" & !is.na(nafg010n)    & nafg010n    %in% group_b_codes) |
      (!is.na(indep_type) & indep_type == "Wage + Independent" & !is.na(nafg010pro2n) & nafg010pro2n %in% group_b_codes)
    )
  ) |>
  filter(in_groupB) |>
  wsum_q() |> rename(n_combined_B = n)

# ── Join and compute shares (% of total active) ───────────────────────────────

shares <- total_active |>
  left_join(me_B,       by = "date") |>
  left_join(wm_B,       by = "date") |>
  left_join(se_B,       by = "date") |>
  left_join(wi_B,       by = "date") |>
  left_join(combined_B, by = "date") |>
  mutate(across(starts_with("n_") & !c("n_total"), ~ replace_na(.x, 0))) |>
  mutate(
    pct_me_B       = 100 * n_me_B       / n_total,
    pct_wm_B       = 100 * n_wm_B       / n_total,
    pct_se_B       = 100 * n_se_B       / n_total,
    pct_wi_B       = 100 * n_wi_B       / n_total,
    pct_combined_B = 100 * n_combined_B / n_total
  )

# ── Console summary ───────────────────────────────────────────────────────────

cat("\n  Share of total active pop in [job state ∩ Group B] (%):\n")
preview <- shares |>
  mutate(quarter = paste0(year(date), "-Q", quarter(date))) |>
  select(quarter, pct_me_B, pct_wm_B, pct_se_B, pct_wi_B, pct_combined_B) |>
  mutate(across(where(is.numeric), ~ round(.x, 3)))
colnames(preview) <- c("Quarter", "ME∩B%", "W+M∩B%", "SE∩B%", "W+I∩B%", "Any∩B%")
print(as.data.frame(preview))

pre  <- shares |> filter(date <  reform_date)
post <- shares |> filter(date >= reform_date)

for (col in c("pct_me_B", "pct_wm_B", "pct_se_B", "pct_wi_B", "pct_combined_B")) {
  lbl <- switch(col,
    pct_me_B       = "Micro only ∩ B",
    pct_wm_B       = "Wage+Micro ∩ B",
    pct_se_B       = "Indep only ∩ B",
    pct_wi_B       = "Wage+Indep ∩ B",
    pct_combined_B = "Any ∩ B (union)"
  )
  cat(sprintf("  %-20s  pre=%.3f%%  post=%.3f%%  Δ=%+.3f pp\n",
              lbl,
              mean(pre[[col]],  na.rm = TRUE),
              mean(post[[col]], na.rm = TRUE),
              mean(post[[col]], na.rm = TRUE) - mean(pre[[col]], na.rm = TRUE)))
}

# ── Build long-format data for ggplot ─────────────────────────────────────────

plot_df <- shares |>
  select(date, pct_me_B, pct_wm_B, pct_se_B, pct_wi_B, pct_combined_B) |>
  pivot_longer(
    cols      = c(pct_me_B, pct_wm_B, pct_se_B, pct_wi_B, pct_combined_B),
    names_to  = "series",
    values_to = "pct"
  ) |>
  mutate(
    label = factor(case_when(
      series == "pct_me_B"       ~ "Micro only \u2229 B",
      series == "pct_wm_B"       ~ "Wage + Micro \u2229 B",
      series == "pct_se_B"       ~ "Independent only \u2229 B",
      series == "pct_wi_B"       ~ "Wage + Independent \u2229 B",
      series == "pct_combined_B" ~ "Any Group B business (union)"
    ), levels = c(
      "Micro only \u2229 B",
      "Wage + Micro \u2229 B",
      "Independent only \u2229 B",
      "Wage + Independent \u2229 B",
      "Any Group B business (union)"
    )),
    is_combined = series == "pct_combined_B"
  )

colours <- c(
  "Micro only \u2229 B"              = "#4DAF4A",
  "Wage + Micro \u2229 B"            = "#377EB8",
  "Independent only \u2229 B"        = "#FF7F00",
  "Wage + Independent \u2229 B"      = "#984EA3",
  "Any Group B business (union)"     = "#E41A1C"
)
linetypes <- c(
  "Micro only \u2229 B"              = "solid",
  "Wage + Micro \u2229 B"            = "solid",
  "Independent only \u2229 B"        = "solid",
  "Wage + Independent \u2229 B"      = "solid",
  "Any Group B business (union)"     = "dashed"
)
sizes <- c(
  "Micro only \u2229 B"              = 0.7,
  "Wage + Micro \u2229 B"            = 0.7,
  "Independent only \u2229 B"        = 0.7,
  "Wage + Independent \u2229 B"      = 0.7,
  "Any Group B business (union)"     = 1.2
)

p <- ggplot(plot_df, aes(x = date, y = pct,
                          colour = label, linetype = label, linewidth = label)) +
  geom_line() +
  geom_point(data = filter(plot_df, !is_combined), size = 1.4, alpha = 0.8) +
  geom_vline(xintercept = reform_date, linetype = "dotted",
             colour = "black", linewidth = 0.7) +
  annotate("text", x = reform_date, y = Inf,
           label = "2018-Q1", hjust = -0.07, vjust = 1.6,
           size = 2.9, fontface = "italic") +
  scale_colour_manual(values = colours) +
  scale_linetype_manual(values = linetypes) +
  scale_linewidth_manual(values = sizes) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Share of total active population with a Group B sector business",
    subtitle = "Denominator: all active workers (acteu=1, age\u226515). Dashed red = union of all 4 states.",
    x        = "Year",
    y        = "Share of total active population (%)",
    colour   = NULL, linetype = NULL, linewidth = NULL,
    caption  = paste0(
      "Group B = Business services & finance (JZ,KZ,LZ,MN) + Public/social/other (OQ,RU). ",
      "Primary owners (Micro only, Indep only): sector from nafg010n. ",
      "Secondary owners (Wage+Micro, Wage+Indep): sector from nafg010pro2n.\n",
      "Weighted by extri. Reform: 2018-Q1 (dotted)."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 12),
    plot.subtitle    = element_text(size = 9),
    plot.caption     = element_text(hjust = 0, size = 7),
    legend.position  = "bottom",
    legend.text      = element_text(size = 8),
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 8),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  ) +
  guides(colour   = guide_legend(nrow = 2),
         linetype = guide_legend(nrow = 2),
         linewidth = guide_legend(nrow = 2))

out_g <- file.path(output_dir, "graph_sector_groupB_total_active.png")
ggsave(out_g, plot = p, width = 12, height = 6, dpi = 300)
cat(paste0("\n  Graph: ", basename(out_g), "\n"))

cat("========================================\n")
cat("Group B / total active analysis completed!\n")
cat("========================================\n")

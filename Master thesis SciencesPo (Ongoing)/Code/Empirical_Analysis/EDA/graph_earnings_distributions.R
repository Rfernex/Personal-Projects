# ======= Earnings distributions (stylised fact 4) =============================
# (A) Main earnings of W, SE and Micro on the revent bracket scale: annual wages
# are binned into the same A..J brackets as entrepreneurial revenue.
# (B) Secondary earnings of WW, Wage + SE and Wage + Micro, as densities.
# Wage + SE includes Wage + Micro, so the two curves overlap.
# First wave only (rga == 1), weights extridf, 2016-2020.
# ==============================================================================

cat("Generating earnings distributions (primary brackets + secondary continuous)...\n")

bw_start    <- as.Date("2016-01-01")
bw_end      <- as.Date("2020-12-31")
reform_date <- as.Date("2018-01-01")

# 
# Helper: fine-binned bar-chart counterpart of a kernel-density figure.
# Bins are LOG-spaced (equal width on the log10 axis), so the bars have
# equal visual width on the log10-€ axis used by the density figures.
# Diagnostic: confirms that the pre/post density shift is not an artefact
# of kernel smoothing.
# 
make_finebins_bar <- function(df_pp, x_col, x_cap, log_breaks, colors_named,
                              title, subtitle, x_label, extra_notes,
                              n_bins = 60, x_floor = 100, alpha_bar = 0.40) {
  # Log-spaced break points -> equal visual width on a log axis.
  log_br <- seq(log10(x_floor), log10(x_cap), length.out = n_bins + 1L)

  # Rename the income column to a stable internal name so .data[[ ]] tricks
  # don't tangle with mutate / findInterval edge cases.
  inc <- df_pp[[x_col]]

  bins <- df_pp |>
    dplyr::mutate(.inc = inc) |>
    dplyr::filter(.inc >= x_floor, .inc <= x_cap) |>
    dplyr::mutate(
      bin_idx = pmin(findInterval(log10(.inc), log_br,
                                  rightmost.closed = TRUE),
                     length(log_br) - 1L),
      bin_lo  = 10 ^ log_br[bin_idx],
      bin_hi  = 10 ^ log_br[bin_idx + 1L],
      bin_mid = 10 ^ ((log_br[bin_idx] + log_br[bin_idx + 1L]) / 2)
    ) |>
    dplyr::group_by(state, state_chr, state_lab, period,
                    bin_idx, bin_lo, bin_hi, bin_mid) |>
    dplyr::summarise(w = sum(extridf, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(state, period) |>
    dplyr::mutate(share = w / sum(w) * 100) |>
    dplyr::ungroup()

  cat(sprintf("   bins: rows=%d, periods=%d, states=%d, share>0 rows=%d, max share=%.2f%%\n",
              nrow(bins),
              length(unique(bins$period)),
              length(unique(bins$state)),
              sum(bins$share > 0),
              if (nrow(bins) > 0) max(bins$share) else NA))

  caption <- paste0(
    "First-wave observations only (rga==1). Weights: extridf (renormalised within each state x period cell). ",
    "Sample: acteu=1, age 15-64, no agriculture. Window: 2016-Q1 to 2020-Q4. ",
    sprintf("Bins: %d log-spaced intervals on [%d€, %s€]; bars overlap with %.0f%% alpha. ",
            n_bins, x_floor, format(x_cap, big.mark = ","), 100 * alpha_bar),
    "Wage + SE is BROAD (Wage + Independent, includes Wage + Micro); Wage + Micro is a sub-distribution and curves overlap by construction. ",
    "Provided as appendix to confirm the density figure does not reflect kernel-smoothing artefacts. ",
    extra_notes
  )

  ggplot(bins) +
    geom_rect(aes(xmin = bin_lo, xmax = bin_hi,
                  ymin = 0,      ymax = share,
                  fill = state_lab, color = state_lab),
              alpha = alpha_bar, linewidth = 0.18) +
    facet_wrap(~ period, ncol = 1) +
    scale_x_log10(
      labels = scales::label_number(big.mark = ",", suffix = "€"),
      breaks = log_breaks,
      limits = c(x_floor, x_cap),
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    scale_fill_manual(values = colors_named) +
    scale_color_manual(values = colors_named) +
    labs(
      title    = title,
      subtitle = subtitle,
      x        = x_label,
      y        = "Within-(state x period) share (%)",
      color    = NULL, fill = NULL,
      caption  = caption
    ) +
    theme_minimal() +
    theme(
      plot.title       = element_text(face = "bold", size = 14),
      plot.subtitle    = element_text(size = 10),
      plot.caption     = element_text(hjust = 0, size = 7),
      strip.text       = element_text(face = "bold", size = 11),
      legend.position  = "bottom",
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )
}

# Common first-wave filter
base_filter <- function(df) {
  df |> filter(
    rga == 1,
    acteu %in% ACTEU_FILTER,
    age >= 15, age < 65,
    date >= bw_start, date <= bw_end,
    coalesce(nafg010n, "")     != "AZ",
    coalesce(nafg010pro2n, "") != "AZ",
    !is.na(extridf)
  )
}

# 
# (A) Primary earnings: bracketed comparison
# 

cat("\n[A] Primary earnings on revent bracket scale (W vs SE vs Micro)...\n")

revent_levels_ordered <- c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J")
revent_labels <- c(
  A = "<6k€",  B = "6–10k€",  C = "10–15k€", D = "15–20k€",
  E = "20–25k€", F = "25–30k€", G = "30–35k€", H = "35–50k€",
  I = "50–100k€", J = "≥100k€"
)

# Map annual € to revent letter brackets (so wages are comparable to revent).
annual_to_bracket <- function(x) {
  case_when(
    x <  6000   ~ "A",
    x < 10000   ~ "B",
    x < 15000   ~ "C",
    x < 20000   ~ "D",
    x < 25000   ~ "E",
    x < 30000   ~ "F",
    x < 35000   ~ "G",
    x < 50000   ~ "H",
    x < 100000  ~ "I",
    x >= 100000 ~ "J",
    TRUE ~ NA_character_
  )
}

primary_states  <- c("W", "SE", "Micro")
primary_colors  <- c(W = "#4DAF4A", SE = "#E41A1C", Micro = "#FF7F00")

# W: annualised primary wage, then binned
w_df <- base_filter(df_arrow) |>
  filter(
    !is.na(salmee_gross), salmee_gross > 0, salmee < 9999998,
    (!is.na(micro_type) & micro_type == "Wage only") |
    (!is.na(indep_type) & indep_type == "Wage only")
  ) |>
  mutate(
    state   = "W",
    annual  = salmee_gross * 12,
    bracket = annual_to_bracket(annual)
  ) |>
  filter(!is.na(bracket)) |>
  select(state, bracket, weight = extridf, date)

# SE (BROAD = Independent only OR Micro only: strict superset of Micro)
se_df <- base_filter(df_arrow) |>
  filter(
    (!is.na(indep_type) & indep_type == "Independent only") |
    (!is.na(micro_type) & micro_type == "Micro only"),
    !is.na(revent), revent %in% revent_levels_ordered
  ) |>
  mutate(state = "SE", bracket = as.character(revent)) |>
  select(state, bracket, weight = extridf, date)

# Micro: revent
micro_df <- base_filter(df_arrow) |>
  filter(
    !is.na(micro_type), micro_type == "Micro only",
    !is.na(revent), revent %in% revent_levels_ordered
  ) |>
  mutate(state = "Micro", bracket = as.character(revent)) |>
  select(state, bracket, weight = extridf, date)

primary_df <- bind_rows(w_df, se_df, micro_df) |>
  mutate(
    state   = factor(state, levels = primary_states),
    bracket = factor(bracket, levels = revent_levels_ordered,
                     labels = revent_labels[revent_levels_ordered]),
    period  = factor(if_else(date < reform_date, "Pre (2016--17)", "Post (2018--20)"),
                     levels = c("Pre (2016--17)", "Post (2018--20)"))
  )

# Pooled (period-agnostic) shares: used in the headline graph.
primary_shares <- primary_df |>
  group_by(state, bracket) |>
  summarise(w = sum(weight, na.rm = TRUE), .groups = "drop") |>
  group_by(state) |>
  mutate(share = w / sum(w) * 100) |>
  ungroup()

# Period-split shares: used in the pre/post comparison graph.
primary_shares_pp <- primary_df |>
  group_by(state, period, bracket) |>
  summarise(w = sum(weight, na.rm = TRUE), .groups = "drop") |>
  group_by(state, period) |>
  mutate(share = w / sum(w) * 100) |>
  ungroup()

primary_n <- primary_df |>
  group_by(state) |>
  summarise(n = n(), .groups = "drop") |>
  mutate(label = paste0(state, " (n=", format(n, big.mark = ","), ")"))

primary_n_pp <- primary_df |>
  group_by(state, period) |>
  summarise(n = n(), .groups = "drop")

cat("   Primary sample sizes (pooled):\n")
for (i in seq_len(nrow(primary_n))) {
  cat(sprintf("     %s\n", primary_n$label[i]))
}
cat("   Primary sample sizes (pre / post):\n")
for (s in primary_states) {
  npre  <- primary_n_pp$n[primary_n_pp$state == s & primary_n_pp$period == "Pre (2016--17)"]
  npost <- primary_n_pp$n[primary_n_pp$state == s & primary_n_pp$period == "Post (2018--20)"]
  if (length(npre)  == 0) npre  <- 0
  if (length(npost) == 0) npost <- 0
  cat(sprintf("     %-5s  pre n=%s   post n=%s\n",
              s, format(npre, big.mark = ","), format(npost, big.mark = ",")))
}

primary_shares <- primary_shares |>
  left_join(primary_n |> select(state, label), by = "state") |>
  mutate(state_lab = factor(label, levels = primary_n$label))

primary_lvl_colors <- setNames(primary_colors[as.character(primary_n$state)],
                               primary_n$label)

p_primary <- ggplot(primary_shares,
                    aes(x = bracket, y = share, fill = state_lab)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.78) +
  scale_fill_manual(values = primary_lvl_colors) +
  labs(
    title    = "Primary-earnings dispersion: W vs SE vs Micro",
    subtitle = "Grouped histogram on revent bracket scale; W's annual wage (salmee_gross x 12) binned to match revent.",
    x        = "Annual income bracket",
    y        = "Within-state share (%)",
    fill     = NULL,
    caption  = paste0(
      "First-wave observations only (rga==1). Weights: extridf. ",
      "acteu=1, age 15-64, no agriculture (primary or secondary). Window: 2016-Q1 to 2020-Q4. ",
      "SE is BROAD (Independent only, includes Micro only). ",
      "Wage gross-up: salmee*1.20 if net (typsal=1). ",
      "Excludes refusals/don't know in revent (codes 8, 9)."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 7),
    axis.text.x      = element_text(angle = 35, hjust = 1, size = 9),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(p_primary)
out_primary <- file.path(output_dir, "graph_earnings_primary_brackets.png")
ggsave(out_primary, plot = p_primary, width = 13, height = 7, dpi = 300)
cat(paste0("   Saved: ", out_primary, "\n"))

# 
# (A.bis) Primary earnings: pre/post comparison, faceted by period
# 

# Build per-state legend labels with pooled sample sizes.
primary_n_period <- primary_n_pp |>
  group_by(state) |>
  summarise(n_total = sum(n), .groups = "drop") |>
  mutate(state_chr   = as.character(state),
         label_short = paste0(state_chr, " (n=",
                              format(n_total, big.mark = ","), ")"))

primary_shares_pp <- primary_shares_pp |>
  mutate(state_chr = as.character(state)) |>
  left_join(primary_n_period |> select(state_chr, label_short), by = "state_chr") |>
  mutate(state_lab = factor(label_short, levels = primary_n_period$label_short))

primary_lvl_colors_pp <- setNames(
  primary_colors[primary_n_period$state_chr],
  primary_n_period$label_short
)

# Build pre->post evolution labels (Δpp), placed above the Post bars only.
primary_shares_diff <- primary_shares_pp |>
  select(state_chr, state_lab, bracket, period, share) |>
  tidyr::pivot_wider(names_from = period, values_from = share, values_fill = 0) |>
  mutate(diff_pp = `Post (2018--20)` - `Pre (2016--17)`,
         share   = `Post (2018--20)`,        # y for text placement
         period  = factor("Post (2018--20)",
                          levels = c("Pre (2016--17)", "Post (2018--20)")),
         label   = sprintf("%+.1f", diff_pp))

p_primary_pp <- ggplot(primary_shares_pp,
                       aes(x = bracket, y = share, fill = state_lab)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.78) +
  geom_text(data = primary_shares_diff,
            aes(x = bracket, y = share, label = label, group = state_lab,
                color = diff_pp > 0),
            position = position_dodge(width = 0.85),
            vjust = -0.35, size = 3.8, fontface = "bold",
            show.legend = FALSE, inherit.aes = FALSE) +
  scale_color_manual(values = c("TRUE" = "#1B7837", "FALSE" = "#762A83"),
                     guide = "none") +
  facet_wrap(~ period, ncol = 1) +
  scale_fill_manual(values = primary_lvl_colors_pp) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.16))) +
  labs(
    title    = "Primary-earnings dispersion: W vs SE vs Micro --- pre vs post reform",
    subtitle = "Grouped histogram on revent bracket scale; W's annual wage (salmee_gross x 12) binned to match revent. Reform: 2018-Q1.",
    x        = "Annual income bracket",
    y        = "Within-state share (%)",
    fill     = NULL,
    caption  = paste0(
      "First-wave observations only (rga==1). Weights: extridf. ",
      "acteu=1, age 15-64, no agriculture (primary or secondary). Window: 2016-Q1 to 2020-Q4. ",
      "SE is BROAD (Independent only, includes Micro only). ",
      "Wage gross-up: salmee*1.20 if net (typsal=1). Excludes refusals/don't know in revent (codes 8, 9). ",
      "Within-state shares re-normalised within each (state x period) cell; n's reported in the legend are pooled across periods. ",
      "Post-panel labels: change in within-state share (post - pre), in percentage points (green = increase, purple = decrease)."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 7),
    axis.text.x      = element_text(angle = 35, hjust = 1, size = 9),
    strip.text       = element_text(face = "bold", size = 11),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(p_primary_pp)
out_primary_pp <- file.path(output_dir, "graph_earnings_primary_brackets_prepost.png")
ggsave(out_primary_pp, plot = p_primary_pp, width = 13, height = 11, dpi = 300)
cat(paste0("   Saved: ", out_primary_pp, "\n"))

# 
# (B) Secondary earnings: continuous salsee densities
# 

cat("\n[B] Secondary earnings (salsee_gross) for WW vs Wage + SE vs Wage + Micro...\n")

secondary_states <- c("WW", "Wage + SE", "Wage + Micro")
secondary_colors <- c(WW = "#377EB8", `Wage + SE` = "#984EA3", `Wage + Micro` = "#FF7F00")

base_sec <- function(df) {
  base_filter(df) |>
    filter(!is.na(salsee_gross), salsee_gross > 0, salsee < 9999998)
}

# WW: secondary job is wage
ww_df <- base_sec(df_arrow) |>
  filter(
    (!is.na(indep_type) & indep_type == "Wage + Wage") |
    (!is.na(micro_type) & micro_type == "Wage + Wage")
  ) |>
  mutate(state = "WW") |>
  select(state, salsee_gross, extridf, date)

# Wage + SE (BROAD = Wage + Independent OR Wage + Micro, strict superset of Wage + Micro)
wse_df <- base_sec(df_arrow) |>
  filter(
    (!is.na(indep_type) & indep_type == "Wage + Independent") |
    (!is.na(micro_type) & micro_type == "Wage + Micro")
  ) |>
  mutate(state = "Wage + SE") |>
  select(state, salsee_gross, extridf, date)

# Wage + Micro: Wage + Micro
wmicro_df <- base_sec(df_arrow) |>
  filter(!is.na(micro_type), micro_type == "Wage + Micro") |>
  mutate(state = "Wage + Micro") |>
  select(state, salsee_gross, extridf, date)

secondary_df <- bind_rows(ww_df, wse_df, wmicro_df) |>
  mutate(state = factor(state, levels = secondary_states))

# Normalize weights within state
secondary_df <- secondary_df |>
  group_by(state) |>
  mutate(w = extridf / sum(extridf)) |>
  ungroup()

secondary_n <- secondary_df |>
  group_by(state) |>
  summarise(n = n(), .groups = "drop") |>
  mutate(label = paste0(state, " (n=", format(n, big.mark = ","), ")"))

cat("   Secondary sample sizes:\n")
for (i in seq_len(nrow(secondary_n))) {
  cat(sprintf("     %s\n", secondary_n$label[i]))
}

secondary_df <- secondary_df |>
  left_join(secondary_n |> select(state, label), by = "state") |>
  mutate(state_lab = factor(label, levels = secondary_n$label))

secondary_lvl_colors <- setNames(secondary_colors[as.character(secondary_n$state)],
                                 secondary_n$label)

p_secondary <- ggplot(secondary_df,
                      aes(x = salsee_gross, color = state_lab,
                          fill = state_lab, weight = w)) +
  geom_density(alpha = 0.18, linewidth = 0.9, adjust = 1.1) +
  scale_x_log10(
    labels = scales::label_number(big.mark = ",", suffix = "€"),
    breaks = c(100, 250, 500, 1000, 2000, 5000, 10000)
  ) +
  scale_color_manual(values = secondary_lvl_colors) +
  scale_fill_manual(values  = secondary_lvl_colors) +
  labs(
    title    = "Secondary-job earnings: WW vs Wage + SE vs Wage + Micro",
    subtitle = "Monthly gross secondary earnings (salsee_gross), 2016-Q1 to 2020-Q4",
    x        = "Monthly gross secondary earnings (€, log scale)",
    y        = "Weighted density",
    color    = NULL, fill = NULL,
    caption  = paste0(
      "First-wave observations only (rga==1). Weights: extridf. ",
      "Sample: acteu=1, age 15-64, no agriculture. ",
      "Wage + SE is BROAD (Wage + Independent, includes Wage + Micro); Wage + Micro is therefore a sub-distribution of Wage + SE and the two curves overlap by construction. ",
      "Gross-up factors in salsee_gross: 1.20 (WW), 1.25 (TNS within Wage + SE) / 1.24 (Micro within Wage + SE), 1.24 (Wage + Micro)."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 7),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(p_secondary)
out_secondary <- file.path(output_dir, "graph_earnings_secondary_density.png")
ggsave(out_secondary, plot = p_secondary, width = 11, height = 7, dpi = 300)
cat(paste0("   Saved: ", out_secondary, "\n"))

# 
# (B.bis) Secondary earnings: pre/post comparison, faceted by period
# 

cat("\n[B.bis] Secondary earnings: pre vs post reform...\n")

# Censor salsee_gross to (0, 11000] for the pre/post density: the long right
# tail compresses the bulk on the log axis and makes pre/post differences
# hard to read.
sec_cap <- 11000

secondary_df_pp <- secondary_df |>
  filter(salsee_gross > 0, salsee_gross <= sec_cap) |>
  mutate(period = factor(if_else(date < reform_date,
                                  "Pre (2016--17)", "Post (2018--20)"),
                          levels = c("Pre (2016--17)", "Post (2018--20)"))) |>
  group_by(state, period) |>
  mutate(w = extridf / sum(extridf)) |>
  ungroup()

secondary_n_pp <- secondary_df_pp |>
  group_by(state, period) |>
  summarise(n = n(), .groups = "drop")

cat("   Secondary sample sizes (pre / post):\n")
for (s in secondary_states) {
  npre  <- secondary_n_pp$n[secondary_n_pp$state == s & secondary_n_pp$period == "Pre (2016--17)"]
  npost <- secondary_n_pp$n[secondary_n_pp$state == s & secondary_n_pp$period == "Post (2018--20)"]
  if (length(npre)  == 0) npre  <- 0
  if (length(npost) == 0) npost <- 0
  cat(sprintf("     %-13s pre n=%s   post n=%s\n",
              s, format(npre, big.mark = ","), format(npost, big.mark = ",")))
}

secondary_n_period <- secondary_n_pp |>
  group_by(state) |>
  summarise(n_total = sum(n), .groups = "drop") |>
  mutate(state_chr   = as.character(state),
         label_short = paste0(state_chr, " (n=",
                              format(n_total, big.mark = ","), ")"))

secondary_df_pp <- secondary_df_pp |>
  mutate(state_chr = as.character(state)) |>
  left_join(secondary_n_period |> select(state_chr, label_short), by = "state_chr") |>
  mutate(state_lab = factor(label_short, levels = secondary_n_period$label_short))

secondary_lvl_colors_pp <- setNames(
  secondary_colors[secondary_n_period$state_chr],
  secondary_n_period$label_short
)

p_secondary_pp <- ggplot(secondary_df_pp,
                         aes(x = salsee_gross, color = state_lab,
                             fill = state_lab, weight = w)) +
  geom_density(alpha = 0.18, linewidth = 0.9, adjust = 1.1) +
  facet_wrap(~ period, ncol = 1) +
  scale_x_log10(
    labels = scales::label_number(big.mark = ",", suffix = "€"),
    breaks = c(100, 200, 500, 1000, 2000, 3000, 5000, 7500, 10000),
    limits = c(100, sec_cap),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_color_manual(values = secondary_lvl_colors_pp) +
  scale_fill_manual(values  = secondary_lvl_colors_pp) +
  labs(
    title    = "Secondary-job earnings: WW vs Wage + SE vs Wage + Micro --- pre vs post reform",
    subtitle = sprintf("Monthly gross secondary earnings (salsee_gross), censored at %s€. Reform: 2018-Q1.",
                       format(sec_cap, big.mark = ",")),
    x        = "Monthly gross secondary earnings (€, log scale)",
    y        = "Weighted density",
    color    = NULL, fill = NULL,
    caption  = paste0(
      "First-wave observations only (rga==1). Weights: extridf (renormalised within each state x period cell). ",
      "Sample: acteu=1, age 15-64, no agriculture. Window: 2016-Q1 to 2020-Q4. ",
      sprintf("salsee_gross censored to (0, %s€] to declutter the bulk; the upper tail (≤ 1–3%% of obs) is suppressed. ", format(sec_cap, big.mark = ",")),
      "Wage + SE is BROAD (Wage + Independent, includes Wage + Micro); Wage + Micro is therefore a sub-distribution and the two curves overlap by construction. ",
      "Gross-up factors in salsee_gross: 1.20 (WW), 1.25 (TNS within Wage + SE) / 1.24 (Micro within Wage + SE), 1.24 (Wage + Micro). ",
      "n's reported in the legend are pooled across periods."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 7),
    strip.text       = element_text(face = "bold", size = 11),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(p_secondary_pp)
out_secondary_pp <- file.path(output_dir, "graph_earnings_secondary_density_prepost.png")
ggsave(out_secondary_pp, plot = p_secondary_pp, width = 11, height = 11, dpi = 300)
cat(paste0("   Saved: ", out_secondary_pp, "\n"))

# 
# (B.bis2) Secondary earnings: FINE-BIN BAR CHART matching the density
#          Diagnostic: confirms density shape is not a kernel-smoothing artefact.
# 

cat("\n[B.bis2] Secondary earnings: fine-bin bar chart (200€ bins)...\n")

p_secondary_finebars <- make_finebins_bar(
  df_pp          = secondary_df_pp,
  x_col          = "salsee_gross",
  x_cap          = sec_cap,
  log_breaks     = c(100, 200, 500, 1000, 2000, 3000, 5000, 7500, 10000),
  colors_named   = secondary_lvl_colors_pp,
  title          = "Secondary-job earnings (200€ bins): WW vs Wage + SE vs Wage + Micro --- pre vs post",
  subtitle       = sprintf("Bar-chart counterpart of the secondary-density figure (linear 200€ bins, log x). Censored at %s€. Reform: 2018-Q1.",
                           format(sec_cap, big.mark = ",")),
  x_label        = "Monthly gross secondary earnings (€, log scale)",
  extra_notes    = paste0(
    "Gross-up factors in salsee_gross: 1.20 (WW), 1.25 (TNS within Wage + SE) / 1.24 (Micro within Wage + SE), 1.24 (Wage + Micro). ",
    "Compare to graph_earnings_secondary_density_prepost.png."
  )
)

out_secondary_finebars <- file.path(output_dir, "graph_earnings_secondary_density_prepost_bars.png")
ggsave(out_secondary_finebars, plot = p_secondary_finebars,
       width = 12, height = 11, dpi = 300)
cat(paste0("   Saved: ", out_secondary_finebars, "\n"))

# 
# (B.ter) Secondary earnings: pre/post BAR CHART (binned histogram)
#         Appendix variant: rules out density-smoothing artefacts.
# 

cat("\n[B.ter] Secondary earnings: pre vs post bar-chart (appendix)...\n")

# Log-spaced euro bins covering the bulk of secondary earnings.
sec_breaks <- c(0, 100, 250, 500, 1000, 2000, 5000, 10000, Inf)
sec_labels <- c("<100", "100-250", "250-500", "500-1k", "1-2k",
                "2-5k", "5-10k", ">=10k")

secondary_bins <- secondary_df_pp |>
  mutate(bin = cut(salsee_gross, breaks = sec_breaks,
                   labels = sec_labels, right = FALSE,
                   include.lowest = TRUE)) |>
  filter(!is.na(bin)) |>
  group_by(state, state_chr, state_lab, period, bin) |>
  summarise(w = sum(extridf, na.rm = TRUE), .groups = "drop") |>
  group_by(state, period) |>
  mutate(share = w / sum(w) * 100) |>
  ungroup()

# Pre-vs-post deltas to label the Post bars (parallel to the primary graph).
secondary_diff <- secondary_bins |>
  select(state, state_chr, state_lab, bin, period, share) |>
  tidyr::pivot_wider(names_from = period, values_from = share, values_fill = 0) |>
  mutate(diff_pp = `Post (2018--20)` - `Pre (2016--17)`,
         share   = `Post (2018--20)`,
         period  = factor("Post (2018--20)",
                          levels = c("Pre (2016--17)", "Post (2018--20)")),
         label   = sprintf("%+.1f", diff_pp))

p_secondary_bars <- ggplot(secondary_bins,
                           aes(x = bin, y = share, fill = state_lab)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.78) +
  geom_text(data = secondary_diff,
            aes(x = bin, y = share, label = label, group = state_lab,
                color = diff_pp > 0),
            position = position_dodge(width = 0.85),
            vjust = -0.35, size = 3.4, fontface = "bold",
            show.legend = FALSE, inherit.aes = FALSE) +
  scale_color_manual(values = c("TRUE" = "#1B7837", "FALSE" = "#762A83"),
                     guide = "none") +
  facet_wrap(~ period, ncol = 1) +
  scale_fill_manual(values = secondary_lvl_colors_pp) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.16))) +
  labs(
    title    = "Secondary-job earnings (binned): WW vs Wage + SE vs Wage + Micro --- pre vs post",
    subtitle = "Bar-chart counterpart of the kernel-density figure. Bins: log-spaced monthly gross euros. Reform: 2018-Q1.",
    x        = "Monthly gross secondary earnings bin (€)",
    y        = "Within-(state x period) share (%)",
    fill     = NULL,
    caption  = paste0(
      "First-wave observations only (rga==1). Weights: extridf (renormalised within each state x period cell). ",
      "Sample: acteu=1, age 15-64, no agriculture. Window: 2016-Q1 to 2020-Q4. ",
      "Wage + SE is BROAD (Wage + Independent, includes Wage + Micro). ",
      "Post-panel labels: change in within-state share (post - pre), in percentage points (green = increase, purple = decrease). ",
      "Provided as appendix to confirm the density figure does not reflect kernel-smoothing artefacts."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 7),
    axis.text.x      = element_text(angle = 30, hjust = 1, size = 9),
    strip.text       = element_text(face = "bold", size = 11),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(p_secondary_bars)
out_secondary_bars <- file.path(output_dir, "graph_earnings_secondary_bins_prepost.png")
ggsave(out_secondary_bars, plot = p_secondary_bars, width = 12, height = 11, dpi = 300)
cat(paste0("   Saved: ", out_secondary_bars, "\n"))

# 
# (C) Primary salary (salmee): pre/post comparison, same three multi-job
#     categories as the secondary-density figure (WW, Wage + SE, Wage + Micro).
# 

cat("\n[C] Primary salary (salmee_gross) for WW vs Wage + SE vs Wage + Micro (pre vs post)...\n")

base_pri <- function(df) {
  base_filter(df) |>
    filter(!is.na(salmee_gross), salmee_gross > 0, salmee < 9999998)
}

ww_pri <- base_pri(df_arrow) |>
  filter(
    (!is.na(indep_type) & indep_type == "Wage + Wage") |
    (!is.na(micro_type) & micro_type == "Wage + Wage")
  ) |>
  mutate(state = "WW") |>
  select(state, salmee_gross, extridf, date)

wse_pri <- base_pri(df_arrow) |>
  filter(
    (!is.na(indep_type) & indep_type == "Wage + Independent") |
    (!is.na(micro_type) & micro_type == "Wage + Micro")
  ) |>
  mutate(state = "Wage + SE") |>
  select(state, salmee_gross, extridf, date)

wmicro_pri <- base_pri(df_arrow) |>
  filter(!is.na(micro_type), micro_type == "Wage + Micro") |>
  mutate(state = "Wage + Micro") |>
  select(state, salmee_gross, extridf, date)

primary_sec_df <- bind_rows(ww_pri, wse_pri, wmicro_pri) |>
  mutate(state = factor(state, levels = secondary_states))

# Same censoring as the secondary-density figure to keep the visual scale
# consistent across the two comparison plots.
primary_sec_df_pp <- primary_sec_df |>
  filter(salmee_gross > 0, salmee_gross <= sec_cap) |>
  mutate(period = factor(if_else(date < reform_date,
                                  "Pre (2016--17)", "Post (2018--20)"),
                          levels = c("Pre (2016--17)", "Post (2018--20)"))) |>
  group_by(state, period) |>
  mutate(w = extridf / sum(extridf)) |>
  ungroup()

primary_sec_n_pp <- primary_sec_df_pp |>
  group_by(state, period) |>
  summarise(n = n(), .groups = "drop")

cat("   Primary-salary sample sizes (pre / post):\n")
for (s in secondary_states) {
  npre  <- primary_sec_n_pp$n[primary_sec_n_pp$state == s & primary_sec_n_pp$period == "Pre (2016--17)"]
  npost <- primary_sec_n_pp$n[primary_sec_n_pp$state == s & primary_sec_n_pp$period == "Post (2018--20)"]
  if (length(npre)  == 0) npre  <- 0
  if (length(npost) == 0) npost <- 0
  cat(sprintf("     %-13s pre n=%s   post n=%s\n",
              s, format(npre, big.mark = ","), format(npost, big.mark = ",")))
}

primary_sec_n_period <- primary_sec_n_pp |>
  group_by(state) |>
  summarise(n_total = sum(n), .groups = "drop") |>
  mutate(state_chr   = as.character(state),
         label_short = paste0(state_chr, " (n=",
                              format(n_total, big.mark = ","), ")"))

primary_sec_df_pp <- primary_sec_df_pp |>
  mutate(state_chr = as.character(state)) |>
  left_join(primary_sec_n_period |> select(state_chr, label_short), by = "state_chr") |>
  mutate(state_lab = factor(label_short, levels = primary_sec_n_period$label_short))

primary_sec_lvl_colors_pp <- setNames(
  secondary_colors[primary_sec_n_period$state_chr],
  primary_sec_n_period$label_short
)

p_primary_sec_pp <- ggplot(primary_sec_df_pp,
                           aes(x = salmee_gross, color = state_lab,
                               fill = state_lab, weight = w)) +
  geom_density(alpha = 0.18, linewidth = 0.9, adjust = 1.1) +
  facet_wrap(~ period, ncol = 1) +
  scale_x_log10(
    labels = scales::label_number(big.mark = ",", suffix = "€"),
    breaks = c(100, 200, 500, 1000, 2000, 3000, 5000, 7500, 10000),
    limits = c(100, sec_cap),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_color_manual(values = primary_sec_lvl_colors_pp) +
  scale_fill_manual(values  = primary_sec_lvl_colors_pp) +
  labs(
    title    = "Primary-job earnings: WW vs Wage + SE vs Wage + Micro --- pre vs post reform",
    subtitle = sprintf("Monthly gross primary wage (salmee_gross), censored at %s€. Reform: 2018-Q1.",
                       format(sec_cap, big.mark = ",")),
    x        = "Monthly gross primary wage (€, log scale)",
    y        = "Weighted density",
    color    = NULL, fill = NULL,
    caption  = paste0(
      "First-wave observations only (rga==1). Weights: extridf (renormalised within each state x period cell). ",
      "Sample: acteu=1, age 15-64, no agriculture. Window: 2016-Q1 to 2020-Q4. ",
      sprintf("salmee_gross censored to (0, %s€] for visual consistency with the secondary-density figure. ", format(sec_cap, big.mark = ",")),
      "Wage + SE is BROAD (Wage + Independent, includes Wage + Micro); Wage + Micro is therefore a sub-distribution and the two curves overlap by construction. ",
      "Wage gross-up: salmee*1.20 if net (typsal=1). ",
      "n's reported in the legend are pooled across periods."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 7),
    strip.text       = element_text(face = "bold", size = 11),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(p_primary_sec_pp)
out_primary_sec_pp <- file.path(output_dir, "graph_earnings_primary_density_prepost.png")
ggsave(out_primary_sec_pp, plot = p_primary_sec_pp, width = 11, height = 11, dpi = 300)
cat(paste0("   Saved: ", out_primary_sec_pp, "\n"))

# 
# (C.bis) Primary salary: FINE-BIN BAR CHART matching the density
#         Diagnostic: confirms density shape is not a kernel-smoothing artefact.
# 

cat("\n[C.bis] Primary salary: fine-bin bar chart (200€ bins)...\n")

p_primary_finebars <- make_finebins_bar(
  df_pp          = primary_sec_df_pp,
  x_col          = "salmee_gross",
  x_cap          = sec_cap,
  log_breaks     = c(100, 200, 500, 1000, 2000, 3000, 5000, 7500, 10000),
  colors_named   = primary_sec_lvl_colors_pp,
  title          = "Primary-job earnings (200€ bins): WW vs Wage + SE vs Wage + Micro --- pre vs post",
  subtitle       = sprintf("Bar-chart counterpart of the primary-density figure (linear 200€ bins, log x). Censored at %s€. Reform: 2018-Q1.",
                           format(sec_cap, big.mark = ",")),
  x_label        = "Monthly gross primary wage (€, log scale)",
  extra_notes    = paste0(
    "Wage gross-up: salmee*1.20 if net (typsal=1). ",
    "Compare to graph_earnings_primary_density_prepost.png."
  )
)

out_primary_finebars <- file.path(output_dir, "graph_earnings_primary_density_prepost_bars.png")
ggsave(out_primary_finebars, plot = p_primary_finebars,
       width = 12, height = 11, dpi = 300)
cat(paste0("   Saved: ", out_primary_finebars, "\n"))

cat("\n========================================\n")
cat("Earnings distributions completed!\n")
cat(paste0("  ", out_primary,             "\n"))
cat(paste0("  ", out_primary_pp,          "\n"))
cat(paste0("  ", out_secondary,           "\n"))
cat(paste0("  ", out_secondary_pp,        "\n"))
cat(paste0("  ", out_secondary_finebars,  "\n"))
cat(paste0("  ", out_secondary_bars,      "\n"))
cat(paste0("  ", out_primary_sec_pp,      "\n"))
cat(paste0("  ", out_primary_finebars,    "\n"))
cat("========================================\n")

# === ITS: Hedging rate among self-employed =====================================
# Research question:
#   Among all workers with a micro / independent activity, did the 2018 reform
#   shift the share who ALSO hold a wage job alongside it?
#
# Outcome 1 (micro): Wage+Micro  / (Micro only + Wage+Micro)
# Outcome 2 (indep): Wage+Indep  / (Indep only + Wage+Indep)
#
# Interpretation:
#   A rising hedging rate post-reform indicates workers increasingly enter
#   self-employment while keeping a wage safety net ("hybrid / hedged entry").
#
# Estimator : Prais-Winsten GLS with AR(1); quarter FE
# Windows   : 2016-Q1 – 2019-Q4 (baseline) and 2015-Q1 – 2019-Q4 (extended)
# Reform    : 2018-Q1  (T* = 9 from 2016-Q1, T* = 13 from 2015-Q1)
#
# Outputs   :
#   table_hedging_rate.tex / _standalone.tex / .pdf
#   graph_hedging_rate.png
#
# Requires  : df_arrow, script_dir, base_output_dir (from main.R)
# =============================================================================

cat("Starting ITS Hedging Rate analysis...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

out_dir <- file.path(base_output_dir, "ITS_Hedging")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

reform_date    <- as.Date("2018-01-01")
win_start_base <- as.Date("2016-01-01")
win_start_ext  <- as.Date("2015-01-01")
win_end        <- as.Date("2019-12-31")
K_PARAMS       <- 7L   # intercept + t + post + P + q2 + q3 + q4

# =============================================================================
# 1. Build quarterly hedging-rate panels
# =============================================================================

cat("  [1/4] Building quarterly panels...\n")

build_hedge_panel <- function(type_col, hedge_val, win_start) {
  ref_t <- (year(reform_date) - year(win_start)) * 4L +
            quarter(reform_date) - quarter(win_start) + 1L

  df_arrow |>
    filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
           !is.na(extri), !is.na(.data[[type_col]]),
           .data[[type_col]] %in% c(hedge_val,
             if (grepl("Micro", hedge_val)) "Micro only" else "Independent only"),
           date >= win_start, date <= win_end) |>
    group_by(date, trimester) |>
    summarise(
      denom_wt = sum(extri, na.rm = TRUE),
      numer_wt = sum(extri[.data[[type_col]] == hedge_val], na.rm = TRUE),
      .groups  = "drop"
    ) |>
    mutate(
      share = numer_wt / denom_wt * 100,
      t     = (year(date) - year(win_start)) * 4L +
               quarter(date) - quarter(win_start) + 1L,
      quarter = quarter(date),
      post  = as.integer(date >= reform_date),
      P     = pmax(0L, t - ref_t + 1L),
      q2    = as.integer(quarter == 2L),
      q3    = as.integer(quarter == 3L),
      q4    = as.integer(quarter == 4L)
    ) |>
    arrange(date)
}

panels <- list(
  micro_base = build_hedge_panel("micro_type", "Wage + Micro",        win_start_base),
  micro_ext  = build_hedge_panel("micro_type", "Wage + Micro",        win_start_ext),
  indep_base = build_hedge_panel("indep_type", "Wage + Independent",  win_start_base),
  indep_ext  = build_hedge_panel("indep_type", "Wage + Independent",  win_start_ext)
)

for (nm in names(panels)) {
  p <- panels[[nm]]
  cat(sprintf("    %s: n=%d qtrs | pre=%.2f%% post=%.2f%% | Δ=%+.2f pp\n",
              nm, nrow(p),
              mean(p$share[p$post == 0]),
              mean(p$share[p$post == 1]),
              mean(p$share[p$post == 1]) - mean(p$share[p$post == 0])))
}

# =============================================================================
# 2. Fit Prais-Winsten ITS
# =============================================================================

cat("  [2/4] Fitting Prais-Winsten ITS...\n")

fit_pw_hedge <- function(panel) {
  pw_df <- as.data.frame(select(panel, share, t, post, P, q2, q3, q4))
  mod <- tryCatch(
    prais_winsten(share ~ t + post + P + q2 + q3 + q4, data = pw_df, index = "t"),
    error = function(e) {
      warning(conditionMessage(e)); lm(share ~ t + post + P + q2 + q3 + q4, data = pw_df)
    }
  )
  ct  <- summary(mod)$coefficients
  rho <- if (!is.null(mod$rho)) as.numeric(tail(unlist(mod$rho), 1)) else NA_real_
  dw  <- tryCatch(
    dwtest(lm(share ~ t + post + P + q2 + q3 + q4, data = pw_df))$statistic,
    error = function(e) NA_real_
  )

  alpha <- ct["(Intercept)", 1]; b1 <- ct["t", 1]
  b2    <- ct["post",        1]; b3 <- ct["P", 1]

  panel_fit <- panel |>
    mutate(
      trend_pre  = ifelse(date <  reform_date, alpha + b1 * t,               NA_real_),
      trend_post = ifelse(date >= reform_date, alpha + b1 * t + b2 + b3 * P, NA_real_),
      cf_post    = ifelse(date >= reform_date, alpha + b1 * t,               NA_real_)
    )

  list(model = mod, ct = ct, rho = rho, dw = dw,
       n = nrow(pw_df), data = panel_fit)
}

fits <- lapply(panels, fit_pw_hedge)

# =============================================================================
# 3. LaTeX table
# =============================================================================

cat("  [3/4] Writing LaTeX table...\n")

lb <- " \\\\"

make_row2 <- function(label, c1, c2, c3, c4)
  c(paste0("    ", label, " & ", c1$est, " & ", c2$est, " & ", c3$est, " & ", c4$est, lb),
    paste0("    & ",             c1$se,  " & ", c2$se,  " & ", c3$se,  " & ", c4$se,  lb))

PARAMS <- c("(Intercept)", "t", "post", "P")
LABELS <- c("Intercept ($\\hat{\\alpha}$)",
            "Pre-trend ($\\hat{\\beta}_1$)",
            "Level shift ($\\hat{\\beta}_2$)",
            "Slope change ($\\hat{\\beta}_3$)")

tex <- c(
  "\\begin{table}[htbp]", "  \\centering",
  "  \\caption{ITS: Hedging rate among self-employed (Prais--Winsten GLS)}",
  "  \\label{tab:hedging_rate_its}", "  \\small",
  "  \\begin{tabular}{lcccc}",
  "    \\toprule",
  paste0("    & \\multicolumn{2}{c}{\\textit{Micro activity}} & ",
         "\\multicolumn{2}{c}{\\textit{Independent activity}}", lb),
  "    \\cmidrule(lr){2-3} \\cmidrule(lr){4-5}",
  paste0("    & \\textit{2016--2019} & \\textit{2015--2019} & ",
         "\\textit{2016--2019} & \\textit{2015--2019}", lb),
  paste0("    & \\textit{($n=16$)} & \\textit{($n=20$)} & ",
         "\\textit{($n=16$)} & \\textit{($n=20$)}", lb),
  "    \\midrule"
)

for (i in seq_along(PARAMS)) {
  if (i == 3L) tex <- c(tex, "    \\addlinespace[4pt]")
  tex <- c(tex, make_row2(
    LABELS[i],
    fmt_cell_ct(fits$micro_base$ct, PARAMS[i]),
    fmt_cell_ct(fits$micro_ext$ct,  PARAMS[i]),
    fmt_cell_ct(fits$indep_base$ct, PARAMS[i]),
    fmt_cell_ct(fits$indep_ext$ct,  PARAMS[i])
  ))
}

fmt_rho <- function(r) if (is.na(r)) "---" else sprintf("%.3f", r)
fmt_dw  <- function(d) if (is.na(d)) "---" else sprintf("%.3f", d)

pre_micro  <- mean(panels$micro_base$share[panels$micro_base$post == 0])
post_micro <- mean(panels$micro_base$share[panels$micro_base$post == 1])
pre_indep  <- mean(panels$indep_base$share[panels$indep_base$post == 0])
post_indep <- mean(panels$indep_base$share[panels$indep_base$post == 1])

tex <- c(tex,
  "    \\midrule",
  paste0("    \\textit{Seasonal controls} & \\checkmark & \\checkmark & ",
         "\\checkmark & \\checkmark", lb),
  paste0("    AR(1) $\\hat{\\rho}$ & ",
         fmt_rho(fits$micro_base$rho), " & ", fmt_rho(fits$micro_ext$rho), " & ",
         fmt_rho(fits$indep_base$rho), " & ", fmt_rho(fits$indep_ext$rho), lb),
  paste0("    Durbin--Watson & ",
         fmt_dw(fits$micro_base$dw), " & ", fmt_dw(fits$micro_ext$dw), " & ",
         fmt_dw(fits$indep_base$dw), " & ", fmt_dw(fits$indep_ext$dw), lb),
  paste0("    Pre-reform mean (\\%) & ",
         sprintf("%.2f", pre_micro), " & ", sprintf("%.2f", pre_micro), " & ",
         sprintf("%.2f", pre_indep), " & ", sprintf("%.2f", pre_indep), lb),
  paste0("    Post-reform mean (\\%) & ",
         sprintf("%.2f", post_micro), " & ", sprintf("%.2f", post_micro), " & ",
         sprintf("%.2f", post_indep), " & ", sprintf("%.2f", post_indep), lb),
  "    \\bottomrule", "  \\end{tabular}",
  "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}\\footnotesize",
  "    \\textit{Notes:} Outcome: share of workers with a self-employment activity",
  "    who also hold a wage job (\\textit{Wage~+~Micro} / (\\textit{Micro only}~+~\\textit{Wage~+~Micro})",
  "    and \\textit{Wage~+~Independent} / (\\textit{Independent only}~+~\\textit{Wage~+~Independent})).",
  "    Denominator restricted to workers with a micro/independent activity.",
  "    Estimator: Prais--Winsten GLS with AR(1) correction. Quarter FE included.",
  "    Reform: 2018-Q1. AZ sector excluded. acteu = 1, age $\\geq$ 15 and $<$ 65.",
  "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
  "  \\end{minipage}", "\\end{table}"
)

out_tex <- file.path(out_dir, "table_hedging_rate.tex")
writeLines(tex, out_tex)
cat(paste0("   Table: ", basename(out_tex), "\n"))
write_standalone_tex(tex, sub("\\.tex$", "_standalone.tex", out_tex))
compile_pdf("hedging_rate", out_dir)

# =============================================================================
# 4. Graph: quarterly hedging rates + ITS fitted lines
# =============================================================================

cat("  [4/4] Building graph...\n")

plot_df <- bind_rows(
  fits$micro_base$data |> mutate(outcome = "Micro activity",        window = "2016\u20132019"),
  fits$micro_ext$data  |> mutate(outcome = "Micro activity",        window = "2015\u20132019"),
  fits$indep_base$data |> mutate(outcome = "Independent activity",  window = "2016\u20132019"),
  fits$indep_ext$data  |> mutate(outcome = "Independent activity",  window = "2015\u20132019")
) |>
  mutate(
    outcome = factor(outcome, levels = c("Micro activity", "Independent activity")),
    window  = factor(window,  levels = c("2016\u20132019", "2015\u20132019"))
  )

p <- ggplot(plot_df, aes(x = date, color = window, group = window)) +
  geom_point(aes(y = share), size = 1.4, alpha = 0.5) +
  geom_line(aes(y = trend_pre),  linewidth = 1.0, na.rm = TRUE) +
  geom_line(aes(y = trend_post), linewidth = 1.0, na.rm = TRUE) +
  geom_line(aes(y = cf_post), linetype = "dashed", linewidth = 0.8,
            alpha = 0.65, na.rm = TRUE) +
  geom_vline(xintercept = reform_date, linetype = "dotted",
             color = "black", linewidth = 0.8) +
  annotate("text", x = reform_date, y = Inf,
           label = "2018-Q1", hjust = -0.07, vjust = 1.6,
           size = 3.0, fontface = "italic") +
  facet_wrap(~outcome, scales = "free_y", ncol = 2) +
  scale_color_manual(values = c("2016\u20132019" = "#E41A1C",
                                "2015\u20132019" = "#377EB8"),
                     name = "Window") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "ITS: Hedging rate among self-employed workers",
    subtitle = "Share of self-employed who also hold a wage job",
    x = "Year", y = "Hedging rate (%)",
    caption  = paste0(
      "Points: observed quarterly shares. Solid: ITS model fit (Prais-Winsten GLS). ",
      "Dashed: counterfactual (pre-reform trend extrapolated).\n",
      "Denominator: all workers with the respective self-employment activity. ",
      "AZ sector excluded. acteu = 1, age 15\u201364."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 8),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    strip.text       = element_text(face = "bold", size = 11),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_g <- file.path(out_dir, "graph_hedging_rate.png")
ggsave(out_g, plot = p, width = 12, height = 6, dpi = 300)
cat(paste0("   Graph: ", basename(out_g), "\n"))

cat("\n========================================\n")
cat("ITS Hedging Rate \u2014 done!\n")
cat(paste0("   ", out_dir, "/\n"))
cat("========================================\n")

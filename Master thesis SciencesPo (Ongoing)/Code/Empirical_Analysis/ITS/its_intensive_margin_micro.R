# ======= Aggregate ITS: hours of micro-entrepreneurs ==========================
# Wage + Micro: secondary hours (nbtot - hhc) and main hours (hhc, reallocation check).
# Micro only: main hours (hhc). Same ITS model, OLS with Newey-West SEs (lag 5).
# Also run on the shorter 2016Q1-2019Q4 window (tab:its_hours in the thesis).
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
cat("Starting ITS: hours intensive margin (micro_type)...\n")

script_dir <- EMP_DIR
source(file.path(script_dir, "utils", "latex_helpers.R"))

# ======= 0. Config =============================================================

reform_date    <- as.Date("2018-01-01")
baseline_start <- as.Date("2015-01-01")
baseline_end   <- as.Date("2019-12-31")
reduced_start  <- as.Date("2016-01-01")

# ======= 1. Panel builder ======================================================

# Builds a quarterly aggregated panel of mean outcome hours for one micro_type
# category. outcome_var: "sec_hours" (nbtot - hhc) or "hhc".
build_hours_panel_micro <- function(df, cat_val, start_date, end_date, ref_date,
                                    outcome_var = "hhc") {
  ref_t <- (year(ref_date) - year(start_date)) * 4 +
    (quarter(ref_date) - quarter(start_date)) + 1

  # Base filter: valid hhc required for all micro outcomes
  base <- df |>
    filter(
      acteu %in% ACTEU_FILTER, age >= 15, age < 65,
      !is.na(micro_type), micro_type == cat_val,
      date >= start_date, date <= end_date,
      !is.na(extri),
      !is.na(hhc), hhc > 0, hhc < 99.5
    )

  if (outcome_var == "sec_hours") {
    base <- base |>
      filter(!is.na(nbtot), nbtot >= hhc, nbtot < 99.5) |>
      mutate(outcome = nbtot - hhc)
  } else if (outcome_var == "hhc") {
    base <- base |> mutate(outcome = hhc)
  } else {
    stop(paste("outcome_var must be 'sec_hours' or 'hhc', got:", outcome_var))
  }

  base |>
    group_by(date) |>
    summarise(
      mean_outcome = weighted.mean(outcome, extri, na.rm = TRUE),
      n_obs        = n(),
      .groups = "drop"
    ) |>
    mutate(
      t       = (year(date) - year(start_date)) * 4 +
                (quarter(date) - quarter(start_date)) + 1,
      quarter = quarter(date),
      post    = as.integer(date >= ref_date),
      P       = pmax(0L, t - ref_t + 1L)
    ) |>
    arrange(t)
}

# ======= 2. OLS + Newey-West HAC fitter (Bartlett kernel, fixed L=5) ===========

HAC_LAG_PRIMARY_HOURS_MICRO <- 5L

fit_its_pw_hours_micro <- function(panel, ref_date) {
  df <- panel |>
    mutate(q2 = as.integer(quarter == 2L),
           q3 = as.integer(quarter == 3L),
           q4 = as.integer(quarter == 4L))

  ols_data <- as.data.frame(
    select(df, mean_outcome, t, post, P, q2, q3, q4)
  )

  model <- lm(mean_outcome ~ t + post + P + q2 + q3 + q4, data = ols_data)

  build_ct <- function(vcv) {
    se   <- sqrt(diag(vcv))
    est  <- coef(model)
    tval <- est / se
    pval <- 2 * pt(-abs(tval), df = model$df.residual)
    cbind(Estimate    = est,
          `Std. Error` = se,
          `t value`    = tval,
          `Pr(>|t|)`   = pval)
  }

  ct    <- build_ct(sandwich::NeweyWest(model, lag = HAC_LAG_PRIMARY_HOURS_MICRO,
                                         prewhite = FALSE))
  ct_L3 <- build_ct(sandwich::NeweyWest(model, lag = 3L, prewhite = FALSE))
  ct_L7 <- build_ct(sandwich::NeweyWest(model, lag = 7L, prewhite = FALSE))
  rho   <- NA_real_

  alpha <- ct["(Intercept)", 1]
  b1    <- ct["t",    1]
  b2    <- ct["post", 1]
  b3    <- ct["P",    1]

  df <- df |>
    mutate(
      trend_pre  = ifelse(date <  ref_date, alpha + b1 * t,               NA_real_),
      trend_post = ifelse(date >= ref_date, alpha + b1 * t + b2 + b3 * P, NA_real_),
      cf_post    = ifelse(date >= ref_date, alpha + b1 * t,               NA_real_)
    )

  list(model = model, ct = ct, ct_L3 = ct_L3, ct_L7 = ct_L7,
       hac_lag = HAC_LAG_PRIMARY_HOURS_MICRO, rho = rho, data = df)
}

# ======= 3. Plot builder =======================================================

make_hours_its_plot_micro <- function(result, outcome_label, y_label,
                                      sample_label, ref_date, window_label) {
  df <- result$data

  ggplot(df, aes(x = date)) +
    geom_point(aes(y = mean_outcome), size = 1.8, alpha = 0.55, color = "#377EB8") +
    geom_line(aes(y = trend_pre),  color = "#377EB8", linewidth = 1.1, na.rm = TRUE) +
    geom_line(aes(y = trend_post), color = "#377EB8", linewidth = 1.1, na.rm = TRUE) +
    geom_line(aes(y = cf_post), color = "#377EB8", linetype = "dashed",
              linewidth = 0.85, alpha = 0.70, na.rm = TRUE) +
    geom_vline(xintercept = ref_date, linetype = "dotted",
               color = "black", linewidth = 0.8) +
    annotate("text", x = ref_date, y = Inf,
             label = paste0(format(ref_date, "%Y-Q"), quarter(ref_date)),
             hjust = -0.07, vjust = 1.6, size = 3.1, fontface = "italic") +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(
      title    = paste0("ITS: ", outcome_label, " \u2014 ", sample_label, " workers"),
      subtitle = "Outcome: weighted mean weekly hours per quarter",
      x        = "Year",
      y        = y_label,
      caption  = paste0(
        "Points: observed quarterly weighted means. Solid: ITS model trend (Q1 baseline). ",
        "Dashed: counterfactual (pre-reform trend extrapolated).\n",
        "Estimator: OLS with Newey-West HAC SEs (Bartlett, L=5) and quarter FE. Window: ", window_label, ".\n",
        "Sample: micro_type = '", sample_label, "', acteu = 1, age \u2265 15. Weights: extri."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title       = element_text(face = "bold", size = 14),
      plot.subtitle    = element_text(size = 11),
      plot.caption     = element_text(hjust = 0, size = 8),
      axis.text.x      = element_text(angle = 45, hjust = 1),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )
}

# ======= 4. LaTeX table writer =================================================

write_hours_its_table_micro <- function(result, outcome_label, slug,
                                        sample_label, window_label,
                                        outcome_var, out_dir) {
  ct    <- result$ct
  rho   <- result$rho
  n_obs <- nrow(result$data)
  sm    <- summary(result$model)
  r2    <- if (!is.null(sm$r.squared)) sm$r.squared else NA_real_

  rho_str <- if (!is.na(rho)) sprintf("%.4f", rho) else "---"
  lb <- " \\\\"

  coef_rows <- list(
    list(label = "Intercept ($\\alpha$)",                           param = "(Intercept)"),
    list(label = "Pre-reform trend ($\\hat{\\beta}_1$)",            param = "t"),
    list(label = "Level shift ($\\hat{\\beta}_2$)",                 param = "post"),
    list(label = "Post-reform slope change ($\\hat{\\beta}_3$)",    param = "P"),
    list(label = "Quarter 2",                                        param = "q2"),
    list(label = "Quarter 3",                                        param = "q3"),
    list(label = "Quarter 4",                                        param = "q4")
  )

  cap_label   <- latex_escape(outcome_label)
  outcome_tex <- gsub("_", paste0("\\", "_"), outcome_var, fixed = TRUE)

  tex <- c(
    "\\begin{table}[htbp]", "  \\centering",
    paste0("  \\caption{ITS: ", cap_label,
           " --- ", latex_escape(sample_label), " workers (", window_label, ")}"),
    paste0("  \\label{tab:its_hours_", slug, "}"),
    "  \\small",
    "  \\begin{tabular}{lc}",
    "    \\toprule",
    paste0("    & \\textit{", cap_label, "}", lb),
    "    \\midrule"
  )

  for (k in seq_along(coef_rows)) {
    cell <- fmt_cell_ct(ct, coef_rows[[k]]$param)
    if (k == 2L) tex <- c(tex, "    \\addlinespace[2pt]")
    tex <- c(tex,
      paste0("    ", coef_rows[[k]]$label, " & ", cell$est, lb),
      paste0("    & ", cell$se, lb))
    if (k == 4L) tex <- c(tex,
      "    \\addlinespace[4pt]",
      paste0("    \\textit{Seasonal controls (Q2--Q4)} & Yes", lb))
  }

  tex <- c(tex,
    "    \\midrule",
    paste0("    Observations & ",   n_obs,                   lb),
    paste0("    $R^2$ & ",          sprintf("%.3f", r2),     lb),
    paste0("    HAC lag $L$ & ",    if (!is.null(result$hac_lag)) result$hac_lag else 5L, lb),
    "    \\bottomrule", "  \\end{tabular}",
    "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}", "    \\footnotesize",
    paste0("    \\textit{Notes:} OLS with Newey--West HAC SEs (Bartlett kernel, $L=5$) and quarter FE. ",
           "$L=5$ is justified by the EEC 6-quarter rotating panel with up to 5 overlapping cohorts. ",
           "Outcome: ", cap_label, " (\\texttt{", outcome_tex, "})."),
    "    $\\hat{\\beta}_1$: pre-reform quarterly trend; ",
    "    $\\hat{\\beta}_2$: level shift at reform date; ",
    "    $\\hat{\\beta}_3$: post-reform slope change.",
    paste0("    Sample: micro\\_type = `", latex_escape(sample_label),
           "', acteu = 1, age $\\geq$ 15. Window: ", window_label, "."),
    "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
    "  \\end{minipage}", "\\end{table}"
  )

  out <- file.path(out_dir, paste0("table_its_hours_", slug, ".tex"))
  writeLines(tex, out)
  cat(paste0("   Table: ", basename(out), "\n"))
  write_standalone_tex(tex, sub("\\.tex$", "_standalone.tex", out))
}

# ======= 5. Orchestrator =======================================================

run_hours_variant_micro <- function(cat_val, outcome_var, outcome_label, y_label,
                                    slug, start_date, end_date, window_label,
                                    out_dir) {
  cat(paste0("  [", cat_val, " | ", outcome_var, "]\n"))
  panel  <- build_hours_panel_micro(df_arrow, cat_val,
                                    start_date, end_date, reform_date, outcome_var)
  result <- fit_its_pw_hours_micro(panel, reform_date)

  p <- make_hours_its_plot_micro(result, outcome_label, y_label,
                                  cat_val, reform_date, window_label)
  out_g <- file.path(out_dir, paste0("graph_its_hours_", slug, ".png"))
  ggsave(out_g, plot = p, width = 12, height = 6, dpi = 300)
  cat(paste0("   Graph: ", basename(out_g), "\n"))

  write_hours_its_table_micro(result, outcome_label, slug,
                               cat_val, window_label, outcome_var, out_dir)
  invisible(result)
}

# ======= 6. Wage + Micro: secondary hours -> ITS_Micro/ =========================

wm_dir <- file.path(base_output_dir, "ITS_Aggregate")
if (!dir.exists(wm_dir)) dir.create(wm_dir, recursive = TRUE)

cat("\n=== Wage + Micro: secondary hours (nbtot \u2212 hhc) ===\n")

run_hours_variant_micro(
  cat_val       = "Wage + Micro",
  outcome_var   = "sec_hours",
  outcome_label = "Secondary job hours (nbtot \u2212 hhc)",
  y_label       = "Mean weekly secondary-job hours",
  slug          = "wm_sec",
  start_date    = baseline_start,
  end_date      = baseline_end,
  window_label  = "2015-Q1 to 2019-Q4",
  out_dir       = wm_dir
)

cat("\n=== Wage + Micro: primary hours (hhc) \u2014 reallocation check ===\n")

run_hours_variant_micro(
  cat_val       = "Wage + Micro",
  outcome_var   = "hhc",
  outcome_label = "Primary job hours (hhc) \u2014 reallocation check",
  y_label       = "Mean weekly primary-job hours",
  slug          = "wm_hhc_realloc",
  start_date    = baseline_start,
  end_date      = baseline_end,
  window_label  = "2015-Q1 to 2019-Q4",
  out_dir       = wm_dir
)

cat("\n=== Wage + Micro: secondary hours \u2014 reduced window 2016-Q1 to 2019-Q4 ===\n")

run_hours_variant_micro(
  cat_val       = "Wage + Micro",
  outcome_var   = "sec_hours",
  outcome_label = "Secondary job hours (nbtot \u2212 hhc) \u2014 reduced window",
  y_label       = "Mean weekly secondary-job hours",
  slug          = "wm_sec_reduced",
  start_date    = reduced_start,
  end_date      = baseline_end,
  window_label  = "2016-Q1 to 2019-Q4",
  out_dir       = wm_dir
)

# ======= 7. Micro only: primary hours (hhc) -> ITS_ME/ ==========================

me_dir <- file.path(base_output_dir, "ITS_Aggregate")
if (!dir.exists(me_dir)) dir.create(me_dir, recursive = TRUE)

cat("\n=== Micro only: primary hours (hhc) ===\n")

run_hours_variant_micro(
  cat_val       = "Micro only",
  outcome_var   = "hhc",
  outcome_label = "Primary job hours (hhc)",
  y_label       = "Mean weekly primary-job hours",
  slug          = "me_hhc",
  start_date    = baseline_start,
  end_date      = baseline_end,
  window_label  = "2015-Q1 to 2019-Q4",
  out_dir       = me_dir
)

cat("\n=== Micro only: primary hours \u2014 reduced window 2016-Q1 to 2019-Q4 ===\n")

run_hours_variant_micro(
  cat_val       = "Micro only",
  outcome_var   = "hhc",
  outcome_label = "Primary job hours (hhc) \u2014 reduced window",
  y_label       = "Mean weekly primary-job hours",
  slug          = "me_hhc_reduced",
  start_date    = reduced_start,
  end_date      = baseline_end,
  window_label  = "2016-Q1 to 2019-Q4",
  out_dir       = me_dir
)

cat("\n========================================\n")
cat("ITS hours (micro_type) \u2014 all outputs completed!\n")
cat("  Wage+Micro sec hours (main)  : ITS_Aggregate/graph_its_hours_wm_sec\n")
cat("  Wage+Micro realloc check     : ITS_Aggregate/graph_its_hours_wm_hhc_realloc\n")
cat("  Wage+Micro sec reduced win   : ITS_Aggregate/graph_its_hours_wm_sec_reduced\n")
cat("  Micro only hhc (main)        : ITS_Aggregate/graph_its_hours_me_hhc\n")
cat("  Micro only hhc reduced win   : ITS_Aggregate/graph_its_hours_me_hhc_reduced\n")
cat("========================================\n")

# ======= ITS robustness: standard errors (indep_type) =========================
# Same OLS estimates with four kinds of SEs: plain OLS and Newey-West with lags
# 3, 5 and 7. Lag 5 is the main choice because a respondent stays 6 quarters.
# ==============================================================================

cat("========================================\n")
cat("ITS robustness: OLS + HAC sensitivity (WSE + SE)\n")
cat(paste("Start:", Sys.time(), "\n"))
cat("========================================\n\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

reform_date    <- as.Date("2018-01-01")
win_start_base <- as.Date("2016-01-01")
win_start_ext  <- as.Date("2015-01-01")
win_end        <- as.Date("2019-12-31")
HAC_LAGS       <- c(3L, 5L, 7L)
HAC_PRIMARY    <- 5L
K_PARAMS       <- 7L

# ======= Derive working data ===================================================

cat("[1/3] Preparing data from df_arrow...\n")
t0 <- Sys.time()

df_raw <- df_arrow |>
  filter(date >= win_start_ext, date <= win_end,
         acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
         !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
         !is.na(extri)) |>
  mutate(
    is_wse = (
      !is.na(stc) & !is.na(plract) &
      !stc %in% c(2L, 4L) &
      (is.na(statuts2) | !statuts2 %in% c(2L, 4L)) &
      is.na(statuts3) & is.na(statuts4) &
      plract == 1L & stc == 3L & uneprof == 2L & statuts2 == 1L
    ),
    is_se = (
      !is.na(stc) & !is.na(plract) &
      !stc %in% c(2L, 4L) &
      (is.na(statuts2) | !statuts2 %in% c(2L, 4L)) &
      is.na(statuts3) & is.na(statuts4) &
      stc == 1L & plract == 2L
    )
  )

cat(sprintf("   Prepared: %s rows in %.0f sec\n", format(nrow(df_raw), big.mark = ","),
            as.numeric(difftime(Sys.time(), t0, units = "secs"))))
cat(sprintf("   WSE: %s obs | SE: %s obs\n",
            format(sum(df_raw$is_wse), big.mark = ","),
            format(sum(df_raw$is_se),  big.mark = ",")))

# ======= Per-target analysis ===================================================

run_ols_robustness <- function(target, out_dir) {
  cat(paste0("\n[", target, "] ===========================\n"))
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

  tgt_col   <- if (target == "WSE") "is_wse" else "is_se"
  tgt_label <- if (target == "WSE") "Wage + Independent" else "Independent only"
  tgt_slug  <- tolower(target)

  build_panel_ols <- function(df, win_start) {
    df |>
      filter(date >= win_start) |>
      group_by(date, annee, trimester) |>
      summarise(
        total_wt  = sum(extri, na.rm = TRUE),
        target_wt = sum(extri[.data[[tgt_col]]], na.rm = TRUE),
        .groups   = "drop"
      ) |>
      mutate(
        share_tgt = target_wt / total_wt * 100,
        t         = (year(date) - year(win_start)) * 4L +
                    quarter(date) - quarter(win_start) + 1L,
        quarter   = quarter(date),
        post      = as.integer(date >= reform_date),
        ref_t     = (year(reform_date) - year(win_start)) * 4L +
                    quarter(reform_date) - quarter(win_start) + 1L,
        P         = pmax(0L, t - ref_t + 1L),
        q2        = as.integer(quarter == 2L),
        q3        = as.integer(quarter == 3L),
        q4        = as.integer(quarter == 4L)
      ) |>
      arrange(date)
  }

  ITS_FML <- share_tgt ~ t + post + P + q2 + q3 + q4

  fit_one <- function(panel, label) {
    cat(paste0("   [", label, "] n=", nrow(panel), "\n"))
    df <- as.data.frame(panel); n <- nrow(df)
    ols_mod <- lm(ITS_FML, data = df)

    build_ct <- function(vcv) {
      se   <- sqrt(diag(vcv))
      est  <- coef(ols_mod)
      tval <- est / se
      pval <- 2 * pt(-abs(tval), df = ols_mod$df.residual)
      cbind(Estimate    = est,
            `Std. Error` = se,
            `t value`    = tval,
            `Pr(>|t|)`   = pval)
    }

    ct_hom <- coef(summary(ols_mod))
    ct_L3  <- build_ct(sandwich::NeweyWest(ols_mod, lag = 3L, prewhite = FALSE))
    ct_L5  <- build_ct(sandwich::NeweyWest(ols_mod, lag = 5L, prewhite = FALSE))
    ct_L7  <- build_ct(sandwich::NeweyWest(ols_mod, lag = 7L, prewhite = FALSE))

    dw_stat <- tryCatch(dwtest(ols_mod)$statistic, error = function(e) NA_real_)
    list(ct_hom = ct_hom, ct_L3 = ct_L3, ct_L5 = ct_L5, ct_L7 = ct_L7,
         dw_stat = dw_stat, n = n)
  }

  panel_base <- build_panel_ols(df_raw, win_start_base)
  panel_ext  <- build_panel_ols(df_raw, win_start_ext)
  cat(sprintf("   Baseline: %d quarters | share range: %.3f%% - %.3f%%\n",
              nrow(panel_base), min(panel_base$share_tgt), max(panel_base$share_tgt)))

  res_base <- fit_one(panel_base, "Baseline")
  res_ext  <- fit_one(panel_ext,  "Extended")

  # ---- Build LaTeX table -----------------------------------------------------
  lb <- " \\\\"
  BASE_PARAMS <- c("(Intercept)", "t", "post", "P", "q2", "q3", "q4")
  BASE_LABELS <- c("Intercept ($\\alpha$)",
                   "Pre-trend ($\\hat{\\beta}_1$)",
                   "Level shift ($\\hat{\\beta}_2$)",
                   "Slope change ($\\hat{\\beta}_3$)",
                   "Quarter 2", "Quarter 3", "Quarter 4")

  est_str <- function(ct, par)
    sprintf("$%.4f$", ct[par, 1L])
  se_str <- function(ct, par) {
    pv <- ct[par, 4L]
    stars <- if (is.na(pv)) ""
             else if (pv < .001) "$^{***}$"
             else if (pv < .01)  "$^{**}$"
             else if (pv < .05)  "$^{*}$"
             else if (pv < .10)  "$^{\\dagger}$"
             else                ""
    sprintf("(%.4f)%s", ct[par, 2L], stars)
  }

  tgt_esc <- latex_escape(tgt_label)
  dw_b <- if (!is.na(res_base$dw_stat)) sprintf("%.3f", res_base$dw_stat) else "---"
  dw_e <- if (!is.na(res_ext$dw_stat))  sprintf("%.3f", res_ext$dw_stat)  else "---"

  tex <- c(
    "\\begin{table}[htbp]", "  \\centering",
    paste0("  \\caption{ITS robustness: OLS with multi-bandwidth HAC standard errors (",
           tgt_esc, ")}"),
    paste0("  \\label{tab:", tgt_slug, "_ols_robustness}"),
    "  \\small",
    "  \\begin{tabular}{lcc}",
    "    \\toprule",
    paste0("    & \\textit{Baseline (2016-Q1--2019-Q4, $n=16$)}",
           " & \\textit{Extended (2015-Q1--2019-Q4, $n=20$)}", lb),
    "    \\midrule"
  )

  for (i in seq_along(BASE_PARAMS)) {
    par   <- BASE_PARAMS[i]
    label <- BASE_LABELS[i]

    if (i == 5L) tex <- c(tex, "    \\addlinespace[4pt]")

    tex <- c(tex,
      paste0("    ", label, " & ",
             est_str(res_base$ct_L5, par), " & ",
             est_str(res_ext$ct_L5,  par), lb),
      paste0("    \\quad Hom.\\ SE & ",
             se_str(res_base$ct_hom, par), " & ",
             se_str(res_ext$ct_hom,  par), lb),
      paste0("    \\quad HAC $L=3$ & ",
             se_str(res_base$ct_L3, par), " & ",
             se_str(res_ext$ct_L3,  par), lb),
      paste0("    \\quad HAC $L=5$ \\textit{(primary)} & ",
             se_str(res_base$ct_L5, par), " & ",
             se_str(res_ext$ct_L5,  par), lb),
      paste0("    \\quad HAC $L=7$ & ",
             se_str(res_base$ct_L7, par), " & ",
             se_str(res_ext$ct_L7,  par), lb),
      "    \\addlinespace[2pt]"
    )
  }

  tex <- c(tex,
    "    \\midrule",
    paste0("    Durbin--Watson (OLS) & ", dw_b, " & ", dw_e, lb),
    paste0("    N (quarters) & ", res_base$n, " & ", res_ext$n, lb),
    "    \\bottomrule", "  \\end{tabular}",
    "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}\\footnotesize",
    paste0("    \\textit{Notes:} Outcome: share of \\textit{", tgt_esc,
           "} workers in active population. OLS point estimates are identical across the four SE flavours; only the standard errors change. ",
           "\\textit{Hom.\\ SE}: classical homoskedastic OLS standard errors. ",
           "\\textit{HAC $L=k$}: Newey--West heteroskedasticity- and autocorrelation-consistent SE with Bartlett kernel and fixed truncation lag $k$. ",
           "$L=5$ is the primary specification, justified by the EEC 6-quarter rotating panel with up to 5 overlapping cohorts; $L=3$ and $L=7$ are bandwidth-sensitivity checks. ",
           "Significance stars are based on the SE flavour reported on the same row."),
    "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
    "  \\end{minipage}", "\\end{table}"
  )

  out <- file.path(out_dir, paste0("table_", tgt_slug, "_ols_robustness.tex"))
  writeLines(tex, out); cat(paste0("   Table: ", basename(out), "\n"))
  write_standalone_tex(tex, sub("\\.tex$", "_standalone.tex", out))
  compile_pdf(paste0(tgt_slug, "_ols_robustness"), out_dir)
}

# ======= Run for both targets ==================================================

cat("[2/3] WSE analysis...\n")
run_ols_robustness("WSE", file.path(base_output_dir, "ITS_Aggregate_Robustness"))

cat("[3/3] SE analysis...\n")
run_ols_robustness("SE",  file.path(base_output_dir, "ITS_Aggregate_Robustness"))

cat("\n========================================\n")
cat("ITS OLS+HAC robustness (WSE + SE) -- done!\n")
cat(paste("End:", Sys.time(), "\n"))
cat("========================================\n")

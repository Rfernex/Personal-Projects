# ======= ITS robustness: residuals and RESET test (indep_type) ================
# RESET test for a non-linear trend and residual plots for the aggregate ITS.
# ==============================================================================

cat("Starting ITS residual nonlinearity diagnostic (WSE + SE)...\n")

source(file.path(script_dir, "utils", "its_helpers.R"))

run_nonlinearity_check <- function(target, out_dir) {
  configure_its(target)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  output_dir <<- out_dir

  focus_cat_name <- focus_cat_default   # "Wage + Independent" or "Independent only"
  tgt_slug       <- tolower(target)

  cat(paste0("\n  [1/3] [", target, "] Building panel & fitting ITS...\n"))

  panel <- build_panel(df_arrow, "indep_type", primary_cats,
                       baseline_start, baseline_end, reform_date)

  df_tgt <- panel |>
    filter(indep_cat == focus_cat_name) |>
    arrange(t) |>
    mutate(q2 = as.integer(quarter == 2L),
           q3 = as.integer(quarter == 3L),
           q4 = as.integer(quarter == 4L))

  pw_data <- as.data.frame(select(df_tgt, share, t, post, P, q2, q3, q4))

  pw_model <- lm(share ~ t + post + P + q2 + q3 + q4, data = pw_data)
  hac_vcv  <- sandwich::NeweyWest(pw_model, lag = 5L, prewhite = FALSE)
  cat(paste0("   ITS coefficients (", focus_cat_name, ") --- OLS with HAC L=5:\n"))
  print(lmtest::coeftest(pw_model, vcov. = hac_vcv))

  # RESET test
  cat(paste0("\n  [2/3] [", target, "] Ramsey RESET test...\n"))
  ols_model    <- lm(share ~ t + post + P + q2 + q3 + q4, data = pw_data)
  reset_result <- resettest(ols_model, power = 2:3, type = "fitted")
  cat(sprintf("   RESET F-stat = %.3f, df = (%d, %d), p-value = %.4f\n",
              reset_result$statistic, reset_result$parameter[1],
              reset_result$parameter[2], reset_result$p.value))

  focus_esc <- latex_escape(focus_cat_name)
  reset_tex <- c(
    "\\begin{table}[htbp]", "  \\centering",
    paste0("  \\caption{Ramsey RESET test for nonlinearity in aggregate ITS (",
           focus_esc, ")}"),
    paste0("  \\label{tab:its_", tgt_slug, "_reset}"),
    "  \\begin{tabular}{lc}",
    "    \\toprule",
    paste0("    & ", focus_esc, " \\\\"),
    "    \\midrule",
    sprintf("    RESET $F$-statistic & %.3f \\\\", reset_result$statistic),
    sprintf("    Degrees of freedom & (%d, %d) \\\\",
            reset_result$parameter[1], reset_result$parameter[2]),
    sprintf("    $p$-value & %.4f \\\\", reset_result$p.value),
    "    \\midrule",
    sprintf("    Observations & %d \\\\", nrow(pw_data)),
    "    \\bottomrule",
    "    \\multicolumn{2}{l}{\\footnotesize RESET power 2--3 on fitted values. OLS baseline.} \\\\",
    "  \\end{tabular}", "\\end{table}"
  )
  out_reset <- file.path(out_dir, paste0("table_its_", tgt_slug, "_reset_test.tex"))
  writeLines(reset_tex, out_reset)
  cat(paste0("   Table: ", basename(out_reset), "\n"))
  write_standalone_tex(reset_tex, sub("\\.tex$", "_standalone.tex", out_reset))
  compile_pdf(paste0("its_", tgt_slug, "_reset_test"), out_dir, file_prefix = "table")

  # Residual plots
  cat(paste0("\n  [3/3] [", target, "] Residual plots...\n"))
  pt_color <- if (target == "WSE") "#377EB8" else "#E41A1C"

  diag_df <- pw_data |>
    mutate(fitted   = fitted(ols_model),
           residual = residuals(ols_model),
           date     = df_tgt$date)

  p_rf <- ggplot(diag_df, aes(x = fitted, y = residual)) +
    geom_point(size = 2.5, alpha = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
    geom_smooth(method = "loess", se = TRUE, color = pt_color, linewidth = 0.9) +
    labs(title    = paste0("ITS residuals vs fitted (", focus_cat_name, ")"),
         subtitle = "LOESS smoother to detect systematic nonlinearity",
         x = "Fitted share (%)", y = "Residual (pp)",
         caption  = "OLS ITS residuals. Window: 2015-Q1 to 2019-Q4.") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14),
          plot.caption = element_text(hjust = 0, size = 8),
          panel.background = element_rect(fill = "white", color = NA),
          plot.background  = element_rect(fill = "white", color = NA))

  out_rf <- file.path(out_dir, paste0("graph_its_", tgt_slug, "_residuals_fitted.png"))
  ggsave(out_rf, plot = p_rf, width = 10, height = 6, dpi = 300)
  cat(paste0("   Graph: ", basename(out_rf), "\n"))

  p_rt <- ggplot(diag_df, aes(x = date, y = residual)) +
    geom_point(size = 2.5, alpha = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
    geom_smooth(method = "loess", se = TRUE, color = pt_color, linewidth = 0.9) +
    geom_vline(xintercept = reform_date, linetype = "dotted",
               color = "black", linewidth = 0.8) +
    annotate("text", x = reform_date, y = Inf,
             label = "2018-Q1", hjust = -0.07, vjust = 1.6,
             size = 3.1, fontface = "italic") +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(title    = paste0("ITS residuals over time (", focus_cat_name, ")"),
         subtitle = "LOESS smoother to detect time-varying misspecification",
         x = "Year", y = "Residual (pp)",
         caption  = "OLS ITS residuals. Window: 2015-Q1 to 2019-Q4.") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14),
          plot.caption = element_text(hjust = 0, size = 8),
          axis.text.x  = element_text(angle = 45, hjust = 1),
          panel.background = element_rect(fill = "white", color = NA),
          plot.background  = element_rect(fill = "white", color = NA))

  out_rt <- file.path(out_dir, paste0("graph_its_", tgt_slug, "_residuals_time.png"))
  ggsave(out_rt, plot = p_rt, width = 10, height = 6, dpi = 300)
  cat(paste0("   Graph: ", basename(out_rt), "\n"))
}

run_nonlinearity_check("WSE", file.path(base_output_dir, "ITS_Aggregate_Robustness"))
run_nonlinearity_check("SE",  file.path(base_output_dir, "ITS_Aggregate_Robustness"))

configure_its("WSE")
output_dir <<- file.path(base_output_dir, "ITS_Aggregate_Robustness")

cat("\n========================================\n")
cat("ITS residual nonlinearity diagnostic (WSE + SE) completed!\n")
cat("  WSE: table_its_wse_reset_test.pdf / graph_its_wse_residuals_{fitted,time}.png\n")
cat("  SE:  table_its_se_reset_test.pdf  / graph_its_se_residuals_{fitted,time}.png\n")
cat("========================================\n")

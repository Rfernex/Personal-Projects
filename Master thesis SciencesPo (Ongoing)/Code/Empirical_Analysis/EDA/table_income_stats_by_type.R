# ======= Income statistics by employment type =================================
# Mean and SD of main earnings (Wage only vs Wage + Independent) and secondary
# earnings (Wage + Independent vs Wage + Micro), before and after the reform.
# First wave only (rga == 1), weights extridf, missing codes 9999998+ dropped.
# ==============================================================================

cat("Starting EDA: income statistics table by employment type...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

# ======= 0. Config =============================================================

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")

# ======= 1. Compute weighted mean, standard deviation, and N for one income variable ===

# Returns list(wmean, wsd, n) for each of "pre" and "post".
# type_col : "indep_type" or "micro_type"
# cat_val  : category string within that column
# inc_var  : "salmee" or "salsee"
income_stats <- function(type_col, cat_val, inc_var) {
  df_arrow |>
    filter(
      rga == 1L,
      acteu %in% ACTEU_FILTER,
      age >= 15L, age < 65L,
      date >= win_start,
      date <= win_end,
      !is.na(extridf),
      !is.na(.data[[type_col]]),
      .data[[type_col]] == cat_val,
      !is.na(.data[[inc_var]]),
      .data[[inc_var]] > 0,
      # sentinel guard on the original (pre-gross-up) salmee/salsee column
      (if (inc_var == "salmee_gross") salmee else salsee) < 9999998
    ) |>
    mutate(period = if_else(date < reform_date, "pre", "post")) |>
    group_by(period) |>
    summarise(
      wmean = weighted.mean(.data[[inc_var]], extridf, na.rm = TRUE),
      wvar  = weighted.mean(.data[[inc_var]]^2, extridf, na.rm = TRUE) -
              weighted.mean(.data[[inc_var]], extridf, na.rm = TRUE)^2,
      n     = n(),
      .groups = "drop"
    ) |>
    mutate(wsd = sqrt(pmax(wvar, 0))) |>
    # Ensure both periods are present even if one is empty
    (\(df) lapply(c("pre", "post"), function(p) {
        row <- filter(df, period == p)
        if (nrow(row) == 0L)
          list(wmean = NA_real_, wsd = NA_real_, n = 0L)
        else
          list(wmean = row$wmean, wsd = row$wsd, n = row$n)
      }))() |>
    setNames(c("pre", "post"))
}

# Format a numeric value for display; NA -> "---"
fmt_num  <- function(x, suffix = "") {
  if (is.na(x)) "---"
  else paste0(format(round(x), big.mark = ",", scientific = FALSE), suffix)
}
fmt_n <- function(x) format(x, big.mark = ",")

# ======= 2. Compute all cells ==================================================

cat("  Computing salmee_gross stats (Wage only, Wage + Indep., Wage + Wage)...\n")
s_wo  <- income_stats("indep_type", "Wage only",           "salmee_gross")
s_wi  <- income_stats("indep_type", "Wage + Independent",  "salmee_gross")
s_ww  <- income_stats("indep_type", "Wage + Wage",         "salmee_gross")

cat("  Computing salsee_gross stats (Wage + Indep., Wage + Micro, Wage + Wage)...\n")
sl_wi <- income_stats("indep_type", "Wage + Independent",  "salsee_gross")
sl_wm <- income_stats("micro_type", "Wage + Micro",        "salsee_gross")
sl_ww <- income_stats("indep_type", "Wage + Wage",         "salsee_gross")

# ======= 3. Build LaTeX table ==================================================

lb <- " \\\\"

data_row <- function(label, vals) {
  paste0("  ", label, " & ", paste(vals, collapse = " & "), lb)
}
sec_row <- function(label, ncols) {
  paste0(
    "  \\addlinespace[4pt]\n",
    "  \\multicolumn{", ncols + 1L, "}{l}{\\textit{", label, "}}", lb
  )
}

# Panel A cells (3 columns: Wage only, Wage + Indep., Wage + Wage)
pa_mean_pre  <- c(fmt_num(s_wo$pre$wmean,  " \u20ac"), fmt_num(s_wi$pre$wmean,  " \u20ac"), fmt_num(s_ww$pre$wmean,  " \u20ac"))
pa_sd_pre    <- c(fmt_num(s_wo$pre$wsd,    " \u20ac"), fmt_num(s_wi$pre$wsd,    " \u20ac"), fmt_num(s_ww$pre$wsd,    " \u20ac"))
pa_mean_post <- c(fmt_num(s_wo$post$wmean, " \u20ac"), fmt_num(s_wi$post$wmean, " \u20ac"), fmt_num(s_ww$post$wmean, " \u20ac"))
pa_sd_post   <- c(fmt_num(s_wo$post$wsd,   " \u20ac"), fmt_num(s_wi$post$wsd,   " \u20ac"), fmt_num(s_ww$post$wsd,   " \u20ac"))
pa_n_pre     <- c(fmt_n(s_wo$pre$n),    fmt_n(s_wi$pre$n),  fmt_n(s_ww$pre$n))
pa_n_post    <- c(fmt_n(s_wo$post$n),   fmt_n(s_wi$post$n), fmt_n(s_ww$post$n))

# Panel B cells (3 columns: Wage + Indep., Wage + Micro, Wage + Wage)
pb_mean_pre  <- c(fmt_num(sl_wi$pre$wmean,  " \u20ac"), fmt_num(sl_wm$pre$wmean,  " \u20ac"), fmt_num(sl_ww$pre$wmean,  " \u20ac"))
pb_sd_pre    <- c(fmt_num(sl_wi$pre$wsd,    " \u20ac"), fmt_num(sl_wm$pre$wsd,    " \u20ac"), fmt_num(sl_ww$pre$wsd,    " \u20ac"))
pb_mean_post <- c(fmt_num(sl_wi$post$wmean, " \u20ac"), fmt_num(sl_wm$post$wmean, " \u20ac"), fmt_num(sl_ww$post$wmean, " \u20ac"))
pb_sd_post   <- c(fmt_num(sl_wi$post$wsd,   " \u20ac"), fmt_num(sl_wm$post$wsd,   " \u20ac"), fmt_num(sl_ww$post$wsd,   " \u20ac"))
pb_n_pre     <- c(fmt_n(sl_wi$pre$n),   fmt_n(sl_wm$pre$n),  fmt_n(sl_ww$pre$n))
pb_n_post    <- c(fmt_n(sl_wi$post$n),  fmt_n(sl_wm$post$n), fmt_n(sl_ww$post$n))

tex <- c(
  "\\begin{table}[htbp]",
  "  \\centering",
  "  \\small",
  "  \\caption{Income statistics by employment type --- pre vs post 2018 reform}",
  "  \\label{tab:income_stats_by_type}",
  "  \\par\\medskip",

  # Panel A
  "  {\\itshape Panel A: Primary wage earnings, gross (\\texttt{salmee\\_gross})}\\par",
  "  \\begin{tabular}{lccc}",
  "    \\toprule",
  paste0("    & \\textit{Wage only} & \\textit{Wage + Independent} & \\textit{Wage + Wage}", lb),
  "    \\midrule",
  sec_row("Pre-reform (2016--17)", 3L),
  data_row("\\quad $\\mathbb{E}[\\texttt{salmee\\_gross}]$", pa_mean_pre),
  data_row("\\quad $\\mathrm{SD}[\\texttt{salmee\\_gross}]$", pa_sd_pre),
  data_row("\\quad $N$", pa_n_pre),
  sec_row("Post-reform (2018--19)", 3L),
  data_row("\\quad $\\mathbb{E}[\\texttt{salmee\\_gross}]$", pa_mean_post),
  data_row("\\quad $\\mathrm{SD}[\\texttt{salmee\\_gross}]$", pa_sd_post),
  data_row("\\quad $N$", pa_n_post),
  "    \\bottomrule",
  "  \\end{tabular}",

  "  \\par\\bigskip",

  # Panel B
  "  {\\itshape Panel B: Secondary earnings, gross (\\texttt{salsee\\_gross})}\\par",
  "  \\begin{tabular}{lccc}",
  "    \\toprule",
  paste0("    & \\textit{Wage + Independent} & \\textit{Wage + Micro} & \\textit{Wage + Wage}", lb),
  "    \\midrule",
  sec_row("Pre-reform (2016--17)", 3L),
  data_row("\\quad $\\mathbb{E}[\\texttt{salsee\\_gross}]$", pb_mean_pre),
  data_row("\\quad $\\mathrm{SD}[\\texttt{salsee\\_gross}]$", pb_sd_pre),
  data_row("\\quad $N$", pb_n_pre),
  sec_row("Post-reform (2018--19)", 3L),
  data_row("\\quad $\\mathbb{E}[\\texttt{salsee\\_gross}]$", pb_mean_post),
  data_row("\\quad $\\mathrm{SD}[\\texttt{salsee\\_gross}]$", pb_sd_post),
  data_row("\\quad $N$", pb_n_post),
  "    \\bottomrule",
  "  \\end{tabular}",

  "  \\par\\medskip",

  # Notes
  "  \\begin{minipage}{0.9\\linewidth}",
  "    \\footnotesize",
  "    \\textit{Notes:} First-wave observations only (\\texttt{rga} = 1). Weights: \\texttt{extridf} (wave-linked longitudinal weight).",
  "    Window: 2016-Q1 to 2019-Q4; pre-reform = 2016-Q1--2017-Q4; post-reform = 2018-Q1--2019-Q4.",
  "    Gross correction: net declarations (\\texttt{typsal}/\\texttt{typsec} = 1) multiplied by 1.30 for \\texttt{salmee} and for Wage+Micro / Wage+Wage \\texttt{salsee}; by 1.67 for traditional-independent \\texttt{salsee}.",
  "    Valid observations: original \\texttt{salmee} / \\texttt{salsee} $\\in$ (0, 9{,}999{,}998) before gross-up.",
  "    Panel A: \\texttt{indep\\_type} classification (Wage + Wage from the same column). Panel B: \\texttt{Wage + Independent} and \\texttt{Wage + Wage} from \\texttt{indep\\_type}; \\texttt{Wage + Micro} from \\texttt{micro\\_type}.",
  "    $\\mathbb{E}[\\cdot]$: weighted mean (monthly, gross \\euro{}). $\\mathrm{SD}[\\cdot]$: weighted standard deviation (monthly, gross \\euro{}), computed as $\\sqrt{\\mathbb{E}[X^2] - \\mathbb{E}[X]^2}$.",
  "  \\end{minipage}",
  "\\end{table}"
)

# ======= 4. Write output =======================================================

out_tex <- file.path(output_dir, "table_income_stats_by_type.tex")
writeLines(tex, out_tex)
cat(paste0("   Table: ", basename(out_tex), "\n"))
write_standalone_tex(paste(tex, collapse = "\n"),
                     sub("\\.tex$", "_standalone.tex", out_tex))
compile_pdf("income_stats_by_type", output_dir, file_prefix = "table")

cat("\n========================================\n")
cat("Income statistics table \u2014 completed!\n")
cat("  output/EDA/table_income_stats_by_type.pdf\n")
cat("========================================\n")

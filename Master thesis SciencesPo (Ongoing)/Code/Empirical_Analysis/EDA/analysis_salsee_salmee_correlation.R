# === Correlation & curvature: salsee vs salmee, by pluriactivity type =========
#
# Question (requested):
#   (1) Correlation between salsee (secondary earnings) and salmee (primary wage
#       earnings) for three primary-wage pluriactivity categories:
#         - Wage + Wage          (indep_type)
#         - Wage + Independent   (indep_type)
#         - Wage + Micro         (micro_type)
#   (2) Is the salsee-on-salmee relation convex or concave for each category?
#
# Method:
#   Correlation : weighted Pearson (levels), weighted Pearson (logs),
#                 weighted Spearman (rank).  Weights = extridf.
#   Curvature   : (a) quadratic OLS  salsee = a + b*salmee + c*salmee^2
#                     -> sign/significance of c  (c>0 convex, c<0 concave)
#                 (b) log-log power law  log(salsee) = alpha + beta*log(salmee)
#                     -> salsee ~ salmee^beta  (beta>1 convex, beta<1 concave),
#                     tested against H0: beta = 1.
#                 SEs are household-cluster-robust (CR1).
#
# Sample  : rga == 1 (first-wave entries), acteu == 1, age in [15,65),
#           common sample where BOTH salmee_gross and salsee_gross are valid
#           (> 0 and original salmee/salsee < 9,999,998).  Weights: extridf.
#
# This script is SELF-CONTAINED: it loads the parquet, rebuilds only the
# classification + gross-up variables it needs, then writes:
#   Output/<...>/analysis_salsee_salmee_correlation.tex   (+ _standalone.tex, .pdf)
# =============================================================================

cat("========================================\n")
cat("salsee vs salmee — correlation & curvature\n")
cat("========================================\n\n")

if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, sandwich, lmtest, tinytex)

script_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Empirical_Analysis"
source(file.path(script_dir, "utils", "latex_helpers.R"))

parquet_path <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Data (CONFIDENTIAL)/EEmploi_2002_2013/eec2010_2024.parquet"
analysis_start_date <- as.Date("2014-04-01")  # 2014-Q2 reliability lower bound

output_dir <- file.path(script_dir, "Output", "salsee_salmee_correlation")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# -----------------------------------------------------------------------------
# 1. Load minimal columns + rebuild classification / gross-up variables
# -----------------------------------------------------------------------------
cat("[1/4] Reading parquet (minimal columns)...\n")

df <- open_dataset(parquet_path, format = "parquet") |>
  rename(trimester = trim, individual = noi, household = ident) |>
  select(
    annee, trimester, household, individual, extridf, rga, acteu, age,
    nafg010n, nafg010pro2n, typsal, typsec, salmee, salsee,
    autoentb, autoentc, statuts2, statuts3, statuts4, stc, plract,
    autoent, autoenta, uneprof, nbtemp
  ) |>
  collect() |>
  mutate(date = as.Date(paste0(annee, "-", (trimester - 1) * 3 + 1, "-01"))) |>
  filter(date >= analysis_start_date)

cat(sprintf("      rows loaded: %s\n", format(nrow(df), big.mark = ",")))

cat("[2/4] Building classification + gross-up variables...\n")

df <- df |>
  mutate(
    micro_type = factor(case_when(
      !is.na(autoentb) | !is.na(autoentc)                          ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                          ~ NA_character_,
      stc == 3 & plract == 2                                       ~ "Wage only",
      autoent == 1 & plract == 2                                   ~ "Micro only",
      plract == 1 & stc == 3 & autoenta == 1                       ~ "Wage + Micro",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3       ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L,3L)~ "Wage + Wage",
      plract == 1 & autoent == 1 & autoenta == 1                   ~ "Micro + Micro",
      plract == 1 & autoent == 1 & statuts2 == 3                   ~ "Micro + Wage",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Micro only", "Wage + Wage", "Wage + Micro",
                  "Micro + Wage", "Micro + Micro")),

    indep_type = factor(case_when(
      stc %in% c(2L, 4L)                                           ~ NA_character_,
      !is.na(statuts2) & statuts2 %in% c(2L, 4L)                   ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                          ~ NA_character_,
      stc == 3 & plract == 2                                       ~ "Wage only",
      stc == 1 & plract == 2                                       ~ "Independent only",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 1       ~ "Wage + Independent",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3       ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L,3L)~ "Wage + Wage",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 1       ~ "Independent + Independent",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 3       ~ "Independent + Wage",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Independent only", "Wage + Wage",
                  "Wage + Independent", "Independent + Wage",
                  "Independent + Independent"))
  )

# AZ (agriculture/forestry/fishing) exclusion — match main.R
az_drop <- (df$nafg010n %in% "AZ") | (df$nafg010pro2n %in% "AZ")
df <- df |>
  mutate(
    micro_type = factor(if_else(az_drop, NA_character_, as.character(micro_type)),
                        levels = levels(micro_type)),
    indep_type = factor(if_else(az_drop, NA_character_, as.character(indep_type)),
                        levels = levels(indep_type))
  )

# Net-to-gross correction (match main.R)
df <- df |>
  mutate(
    salmee_gross = case_when(
      is.na(salmee) ~ NA_real_,
      typsal == 1L  ~ salmee * 1.20,
      TRUE          ~ salmee
    ),
    salsee_gross = case_when(
      is.na(salsee)                                          ~ NA_real_,
      typsec == 1L & !is.na(micro_type) &
        micro_type %in% c("Wage + Micro", "Micro only",
                          "Micro + Wage", "Micro + Micro")  ~ salsee * 1.24,
      typsec == 1L & !is.na(indep_type) &
        indep_type %in% c("Wage + Independent", "Independent only",
                          "Independent + Wage",
                          "Independent + Independent")       ~ salsee * 1.25,
      typsec == 1L & ((!is.na(indep_type) & indep_type == "Wage + Wage") |
                      (!is.na(micro_type) & micro_type == "Wage + Wage")) ~ salsee * 1.20,
      typsec == 1L                                           ~ salsee * 1.25,
      TRUE                                                   ~ salsee
    )
  )

# -----------------------------------------------------------------------------
# 2. Per-category extraction + statistics
# -----------------------------------------------------------------------------
cat("[3/4] Computing correlation & curvature per category...\n")

# Common-sample extractor for one category.
extract_pair <- function(type_col, cat_val) {
  df |>
    filter(
      rga == 1L,
      acteu == 1L,
      age >= 15L, age < 65L,
      !is.na(extridf),
      !is.na(.data[[type_col]]), .data[[type_col]] == cat_val,
      !is.na(salmee_gross), salmee_gross > 0, salmee < 9999998,
      !is.na(salsee_gross), salsee_gross > 0, salsee < 9999998
    ) |>
    transmute(
      x  = salmee_gross,         # primary wage earnings
      y  = salsee_gross,         # secondary earnings
      lx = log(salmee_gross),
      ly = log(salsee_gross),
      w  = extridf,
      household
    )
}

# Weighted Pearson correlation.
wcor <- function(a, b, w) {
  cw <- cov.wt(cbind(a, b), wt = w, cor = TRUE)
  cw$cor[1, 2]
}
# Weighted Spearman = weighted Pearson on ranks.
wcor_spearman <- function(a, b, w) {
  wcor(rank(a), rank(b), w)
}
# Cluster-robust (CR1, by household) coef table for a fitted lm.
cr_coeftest <- function(model, cluster) {
  V <- sandwich::vcovCL(model, cluster = cluster, type = "HC1")
  lmtest::coeftest(model, vcov. = V)
}

analyse <- function(type_col, cat_val) {
  d <- extract_pair(type_col, cat_val)
  n <- nrow(d)

  # --- Correlations -----------------------------------------------------------
  r_lvl <- wcor(d$x, d$y, d$w)
  r_log <- wcor(d$lx, d$ly, d$w)
  r_spr <- wcor_spearman(d$x, d$y, d$w)

  # --- Quadratic (levels): scale salmee to 1000 EUR so c is readable ----------
  d$xk <- d$x / 1000
  m_q  <- lm(y ~ xk + I(xk^2), data = d, weights = w)
  ct_q <- cr_coeftest(m_q, d$household)
  c_est <- ct_q["I(xk^2)", 1]; c_se <- ct_q["I(xk^2)", 2]; c_p <- ct_q["I(xk^2)", 4]

  # --- Log-log power law ------------------------------------------------------
  m_ll  <- lm(ly ~ lx, data = d, weights = w)
  ct_ll <- cr_coeftest(m_ll, d$household)
  b_est <- ct_ll["lx", 1]; b_se <- ct_ll["lx", 2]
  # Test H0: beta = 1
  t_b1  <- (b_est - 1) / b_se
  p_b1  <- 2 * pt(-abs(t_b1), df = m_ll$df.residual)

  # --- Verdict ----------------------------------------------------------------
  # Curvature classified as convex / concave only if BOTH diagnostics agree at
  # the 5% level; otherwise "approx. linear / inconclusive".
  quad_sig <- !is.na(c_p) && c_p < 0.05
  beta_sig <- !is.na(p_b1) && p_b1 < 0.05
  quad_dir <- if (c_est > 0) "convex" else "concave"
  beta_dir <- if (b_est > 1) "convex" else "concave"
  verdict <- if (quad_sig && beta_sig && quad_dir == beta_dir) {
    quad_dir
  } else if (quad_sig && !beta_sig) {
    paste0(quad_dir, " (quad. only)")
  } else if (!quad_sig && beta_sig) {
    paste0(beta_dir, " (power only)")
  } else if (quad_sig && beta_sig && quad_dir != beta_dir) {
    "mixed"
  } else {
    "approx. linear"
  }

  list(cat = cat_val, n = n,
       r_lvl = r_lvl, r_log = r_log, r_spr = r_spr,
       c_est = c_est, c_se = c_se, c_p = c_p,
       b_est = b_est, b_se = b_se, p_b1 = p_b1,
       verdict = verdict)
}

res_ww <- analyse("indep_type", "Wage + Wage")
res_wi <- analyse("indep_type", "Wage + Independent")
res_wm <- analyse("micro_type", "Wage + Micro")
results <- list(res_ww, res_wi, res_wm)

for (r in results) {
  cat(sprintf("   %-20s n=%5d  r_lvl=%.3f r_log=%.3f r_spr=%.3f  c=%.4f(p=%.3g) beta=%.3f  -> %s\n",
              r$cat, r$n, r$r_lvl, r$r_log, r$r_spr,
              r$c_est, r$c_p, r$b_est, r$verdict))
}

# -----------------------------------------------------------------------------
# 3. Build LaTeX table
# -----------------------------------------------------------------------------
cat("[4/4] Writing LaTeX...\n")

lb <- " \\\\"
star <- function(p) gsub("\\$", "", stars_p(p))   # bare star string

fmt_r  <- function(x) sprintf("%.3f", x)
fmt_n  <- function(x) format(x, big.mark = ",")
fmt_c  <- function(est, se, p) sprintf("$%.3f^{%s}$ \\\\ \\footnotesize{(%.3f)}",
                                       est, gsub("\\^\\{|\\}", "", stars_p(p)), se)

# coefficient cell with stars on the estimate and SE underneath (two-line)
cell_est <- function(est, p) sprintf("$%.4f%s$", est, stars_p(p))
cell_se  <- function(se)     sprintf("\\footnotesize{(%.4f)}", se)
cell_beta_est <- function(est) sprintf("$%.3f$", est)

cats <- sapply(results, function(r) latex_escape(r$cat))

row_vals <- function(f) paste(sapply(results, f), collapse = " & ")

tex <- c(
  "\\begin{table}[htbp]",
  "  \\centering",
  "  \\small",
  "  \\caption{Association between secondary and primary earnings (\\texttt{salsee} vs \\texttt{salmee}) by pluriactivity type, and curvature of the relation}",
  "  \\label{tab:salsee_salmee_corr}",
  "  \\par\\medskip",
  "  \\begin{tabular}{lccc}",
  "    \\toprule",
  paste0("    & \\textit{", paste(cats, collapse = "} & \\textit{"), "}", lb),
  "    \\midrule",
  "    \\addlinespace[2pt]",
  "    \\multicolumn{4}{l}{\\textit{Panel A: Correlation (weighted, \\texttt{extridf})}}" , lb,
  paste0("    \\quad Pearson $r$ (levels) & ",   row_vals(function(r) fmt_r(r$r_lvl)), lb),
  paste0("    \\quad Pearson $r$ (logs) & ",     row_vals(function(r) fmt_r(r$r_log)), lb),
  paste0("    \\quad Spearman $\\rho$ (rank) & ", row_vals(function(r) fmt_r(r$r_spr)), lb),
  "    \\addlinespace[4pt]",
  "    \\multicolumn{4}{l}{\\textit{Panel B: Quadratic fit\\; $\\texttt{salsee}=a+b\\,s+c\\,s^2$,\\; $s=\\texttt{salmee}/1000$}}", lb,
  paste0("    \\quad Curvature $\\hat{c}$ & ", row_vals(function(r) cell_est(r$c_est, r$c_p)), lb),
  paste0("    & ", row_vals(function(r) cell_se(r$c_se)), lb),
  "    \\addlinespace[4pt]",
  "    \\multicolumn{4}{l}{\\textit{Panel C: Power law\\; $\\log\\texttt{salsee}=\\alpha+\\beta\\,\\log\\texttt{salmee}$}}", lb,
  paste0("    \\quad Elasticity $\\hat{\\beta}$ & ", row_vals(function(r) cell_beta_est(r$b_est)), lb),
  paste0("    & ", row_vals(function(r) cell_se(r$b_se)), lb),
  paste0("    \\quad $p$-value ($H_0\\!:\\beta=1$) & ", row_vals(function(r) sprintf("%.3f", r$p_b1)), lb),
  "    \\addlinespace[4pt]",
  "    \\midrule",
  paste0("    \\textbf{Curvature verdict} & ", row_vals(function(r) paste0("\\textbf{", latex_escape(r$verdict), "}")), lb),
  paste0("    Observations $N$ & ", row_vals(function(r) fmt_n(r$n)), lb),
  "    \\bottomrule",
  "  \\end{tabular}",
  "  \\par\\medskip",
  "  \\begin{minipage}{0.95\\linewidth}",
  "    \\footnotesize",
  "    \\textit{Notes:} \\texttt{salmee} = monthly primary (wage) earnings; \\texttt{salsee} = monthly secondary earnings; both gross-corrected (net declarations grossed up by regime, see main pipeline).",
  "    Sample: first-wave entries (\\texttt{rga} = 1), \\texttt{acteu} = 1, age $\\in [15,65)$, common sample where both \\texttt{salmee\\_gross} and \\texttt{salsee\\_gross} are valid ($>0$ and original value $<9{,}999{,}998$). Weights: \\texttt{extridf}.",
  "    Wage + Wage and Wage + Independent are taken from \\texttt{indep\\_type}; Wage + Micro from \\texttt{micro\\_type}.",
  "    \\textit{Panel A:} weighted Pearson on levels and on logs, and weighted Spearman (Pearson on ranks).",
  "    \\textit{Panel B:} weighted OLS quadratic; $\\hat{c}>0$ indicates a convex (upward-curving) relation, $\\hat{c}<0$ concave. \\texttt{salmee} scaled to thousands of euros so $\\hat{c}$ is the change in slope per +1000\\,\\euro{}.",
  "    \\textit{Panel C:} weighted log-log OLS; $\\hat{\\beta}$ is the elasticity of secondary on primary earnings. $\\hat{\\beta}>1$ implies a convex (increasing-returns) relation in levels, $\\hat{\\beta}<1$ a concave one; tested against $\\beta=1$.",
  "    Standard errors (in parentheses) are household-cluster-robust (CR1). The verdict labels a category convex/concave only when both diagnostics agree at the 5\\% level.",
  "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
  "  \\end{minipage}",
  "\\end{table}"
)

out_tex <- file.path(output_dir, "analysis_salsee_salmee_correlation.tex")
writeLines(tex, out_tex)
cat(paste0("   Table: ", basename(out_tex), "\n"))
write_standalone_tex(paste(tex, collapse = "\n"),
                     sub("\\.tex$", "_standalone.tex", out_tex),
                     orientation = "portrait_compact")
compile_pdf("salsee_salmee_correlation", output_dir, file_prefix = "analysis")

cat("\n========================================\n")
cat("Done. Outputs in:\n")
cat(paste0("  ", output_dir, "\n"))
cat("========================================\n")

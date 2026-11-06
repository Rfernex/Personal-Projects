# ======= Individual ITS placebo: Wage + Micro =================================
# Refits the Wage + Micro logit with a fake break in 2016Q1 (on 2014Q2-2017Q4)
# and with the true break in 2018Q1 (on 2016Q1-2019Q4), and compares b2 and b3.
# ==============================================================================

cat("Starting Individual ITS placebo (logit): Wage + Micro...\n")

n_cores <- max(1L, detectCores() - 1L)
options(modelsummary_factory_latex = "kableExtra")

source(file.path(script_dir, "utils", "its_helpers.R"))
source(file.path(script_dir, "utils", "latex_helpers.R"))

# ======= 1. Specs (mirror aggregate placebo) ===================================

placebo_specs <- list(
  "2016-Q1 (placebo)" = list(
    win_start = as.Date("2014-04-01"),
    win_end   = as.Date("2017-12-31"),
    ref_date  = as.Date("2016-01-01")
  ),
  "2018-Q1 (true)" = list(
    win_start = as.Date("2016-01-01"),   # symmetric +/- 2yr window
    win_end   = as.Date("2019-12-31"),
    ref_date  = as.Date("2018-01-01")
  )
)

# ======= 2. Refit the W+Micro logit on a (window, ref_date) pair ===============

fit_wm_indiv <- function(win_start, win_end, ref_date) {

  T_star <- (year(ref_date) - year(win_start)) * 4L +
            quarter(ref_date)  - quarter(win_start) + 1L

  df_gee <- df_arrow |>
    filter(
      acteu %in% ACTEU_FILTER,
      !is.na(age), age >= 15L, age < 65L,
      !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
      !is.na(extri),
      date >= win_start, date <= win_end
    ) |>
    mutate(
      y          = as.integer(!is.na(micro_type) & micro_type == "Wage + Micro"),
      T_t        = (year(date) - year(win_start)) * 4L +
                   quarter(date)  - quarter(win_start) + 1L,
      D_t        = as.integer(date >= ref_date),
      post_trend = (T_t - T_star) * D_t,
      quarter    = factor(trimester, levels = 1:4),
      educ4 = factor(case_when(
        dip %in% c("10", "12", "21", "22")      ~ "High (≥ licence)",
        dip %in% c("30", "31", "32", "33")      ~ "Upper-intermediate (bac+2)",
        dip %in% c("41", "42", "43", "44")      ~ "Upper-secondary (bac)",
        dip %in% c("50", "60", "70", "71")      ~ "Lower-secondary or below",
        TRUE                                     ~ "Non renseigné"
      ), levels = c(
        "High (≥ licence)", "Upper-intermediate (bac+2)",
        "Upper-secondary (bac)", "Lower-secondary or below", "Non renseigné"
      )),
      children = as.integer(pmin(nbenfind, 4L)),
      gender   = factor(sexe, levels = c(1L, 2L), labels = c("Male", "Female")),
      underemployed = factor(
        if_else(!is.na(sousempl) & sousempl %in% c(1L, 2L, 3L), "Yes", "No"),
        levels = c("No", "Yes")
      ),
      sector = factor(case_when(
        nafg010n %in% c("AZ", "BE", "FZ", "GI")             ~ "Group A (traditional)",
        nafg010n %in% c("JZ", "KZ", "LZ", "MN", "OQ", "RU") ~ "Group B (services)",
        TRUE                                                 ~ NA_character_
      ), levels = c("Group A (traditional)", "Group B (services)")),
      w_raw      = as.numeric(extri),
      cluster_id = as.integer(factor(individual_id))
    ) |>
    arrange(cluster_id, date) |>
    mutate(w = w_raw / mean(w_raw, na.rm = TRUE))

  df2 <- df_gee |> filter(!is.na(gender), !is.na(children))
  df3 <- df_gee |> filter(!is.na(gender), !is.na(children),
                          !is.na(underemployed), !is.na(sector))

  fml1 <- as.formula("y ~ T_t + D_t + post_trend + quarter")
  fml2 <- as.formula(paste0("y ~ T_t + D_t + post_trend + quarter",
                            " + educ4 + children + gender + age + I(age^2)"))
  fml3 <- as.formula(paste0("y ~ T_t + D_t + post_trend + quarter",
                            " + educ4 + children + gender + age + I(age^2)",
                            " + underemployed + sector"))

  res1 <- fit_indiv_logit(fml1, df_gee)
  res2 <- fit_indiv_logit(fml2, df2)
  res3 <- fit_indiv_logit(fml3, df3)

  # Build coef tables (est, SE, t, p) using cluster-robust vcov.
  build_ct <- function(res) {
    if (is.null(res)) return(NULL)
    se <- sqrt(diag(res$vcov))
    est <- coef(res$model)
    common <- intersect(names(est), names(se))
    est <- est[common]; se <- se[common]
    t   <- est / se
    p   <- 2 * pnorm(-abs(t))
    cbind(Estimate = est, `Std. Error` = se, `z value` = t, `Pr(>|z|)` = p)
  }

  list(
    "(1) No controls"   = list(ct = build_ct(res1),
                               n_obs = nrow(df_gee),
                               n_indiv = n_distinct(df_gee$individual_id)),
    "(2) Demographics"  = list(ct = build_ct(res2),
                               n_obs = nrow(df2),
                               n_indiv = n_distinct(df2$individual_id)),
    "(3) Full controls" = list(ct = build_ct(res3),
                               n_obs = nrow(df3),
                               n_indiv = n_distinct(df3$individual_id))
  )
}

# ======= 3. Estimate placebo + true ============================================

cat("  [1/2] Fitting placebo (2016-Q1 break, pre-treatment window)...\n")
res_placebo <- fit_wm_indiv(placebo_specs[["2016-Q1 (placebo)"]]$win_start,
                            placebo_specs[["2016-Q1 (placebo)"]]$win_end,
                            placebo_specs[["2016-Q1 (placebo)"]]$ref_date)

cat("  [2/2] Fitting true (2018-Q1 break, ±2yr window)...\n")
res_true    <- fit_wm_indiv(placebo_specs[["2018-Q1 (true)"]]$win_start,
                            placebo_specs[["2018-Q1 (true)"]]$win_end,
                            placebo_specs[["2018-Q1 (true)"]]$ref_date)

# ======= 4. LaTeX comparison table =============================================

model_labels <- c("(1) No controls", "(2) Demographics", "(3) Full controls")
breaks       <- c("2016-Q1 (placebo)", "2018-Q1 (true)")

est_cell <- function(res_set, model_name, par) {
  ct <- res_set[[model_name]]$ct
  if (is.null(ct) || !par %in% rownames(ct)) return(list(est = "---", se = ""))
  fmt_cell(ct[par, 1], ct[par, 2], ct[par, 4])
}

n_obs_cells <- function(res_set, model_name, field)
  format(res_set[[model_name]][[field]], big.mark = ",")

lb <- " \\\\"
n_models <- length(model_labels)
n_breaks <- length(breaks)
col_spec <- paste0("l", paste(rep("c", n_models * n_breaks), collapse = ""))

# Header rows
break_hdr <- paste(
  sapply(breaks, function(b)
    paste0("\\multicolumn{", n_models, "}{c}{\\textit{", b, "}}")),
  collapse = " & "
)
cmidrules <- paste(
  sapply(seq_along(breaks), function(i)
    paste0("\\cmidrule(lr){", 1 + (i - 1) * n_models + 1, "-",
           1 + i * n_models, "}")),
  collapse = " "
)
model_hdr <- paste(rep(paste(model_labels, collapse = " & "), n_breaks),
                  collapse = " & ")

tex <- c(
  "\\begin{table}[htbp]", "  \\centering",
  "  \\caption{Individual ITS placebo (logit): Wage + Micro}",
  "  \\label{tab:its_indiv_logit_wm_placebo}",
  "  \\small",
  paste0("  \\begin{tabular}{", col_spec, "}"),
  "    \\toprule",
  paste0("    & ", break_hdr, lb),
  paste0("    ", cmidrules),
  paste0("    & ", model_hdr, lb),
  "    \\midrule"
)

# Rows for D_t and post_trend
report <- list(
  list(par = "D_t",        label = "$\\hat{\\beta}_2$ Level shift ($D_t$)"),
  list(par = "post_trend", label = "$\\hat{\\beta}_3$ Slope change (post\\_trend)")
)
for (k in seq_along(report)) {
  par   <- report[[k]]$par
  label <- report[[k]]$label
  ests <- unlist(lapply(breaks, function(b) {
    src <- if (b == "2016-Q1 (placebo)") res_placebo else res_true
    sapply(model_labels, function(m) est_cell(src, m, par)$est)
  }))
  ses  <- unlist(lapply(breaks, function(b) {
    src <- if (b == "2016-Q1 (placebo)") res_placebo else res_true
    sapply(model_labels, function(m) est_cell(src, m, par)$se)
  }))
  if (k > 1) tex <- c(tex, "    \\addlinespace[4pt]")
  tex <- c(tex,
    paste0("    ", label, " & ", paste(ests, collapse = " & "), lb),
    paste0("    & ",             paste(ses,  collapse = " & "), lb)
  )
}

# Sample-size footers
n_obs_row <- unlist(lapply(breaks, function(b) {
  src <- if (b == "2016-Q1 (placebo)") res_placebo else res_true
  sapply(model_labels, function(m) n_obs_cells(src, m, "n_obs"))
}))
n_ind_row <- unlist(lapply(breaks, function(b) {
  src <- if (b == "2016-Q1 (placebo)") res_placebo else res_true
  sapply(model_labels, function(m) n_obs_cells(src, m, "n_indiv"))
}))

tex <- c(tex,
  "    \\midrule",
  paste0("    Person-quarter obs. & ", paste(n_obs_row, collapse = " & "), lb),
  paste0("    Unique individuals & ",  paste(n_ind_row, collapse = " & "), lb),
  "    \\bottomrule",
  "  \\end{tabular}",
  "  \\begin{minipage}{\\linewidth}",
  "    \\vspace{4pt}\\footnotesize",
  paste0("    \\textit{Notes:} Weighted logit (glm, family = binomial(\"logit\")) ",
         "with cluster-robust sandwich SEs on \\texttt{individual\\_id} (HC0). ",
         "Outcome: $y_{it} = \\mathbf{1}\\{\\texttt{micro\\_type}_{it} = \\text{Wage + Micro}\\}$. ",
         "Reported coefficients are on the latent-index scale (log-odds). ",
         "\\textit{2016-Q1 placebo}: refit with a fake reform date 2 years before the true reform, ",
         "on the pre-treatment window 2014-Q2 to 2017-Q4 (7 pre / 8 post quarters). ",
         "\\textit{2018-Q1 true}: refit with the true reform date on the symmetric $\\pm$2 yr window ",
         "2016-Q1 to 2019-Q4 (8 pre / 8 post quarters). ",
         "Model (2) adds education (4 groups), children, gender, age, age$^2$. ",
         "Model (3) further adds underemployment and 1-digit NAF sector. ",
         "Sample: \\texttt{acteu} $\\in$ \\texttt{ACTEU\\_FILTER}, age $\\in$ [15, 65), classifiable \\texttt{micro\\_type}."),
  "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
  "  \\end{minipage}", "\\end{table}"
)

out_tex <- file.path(output_dir, "table_its_indiv_logit_wm_placebo.tex")
writeLines(tex, out_tex)
cat(paste0("   Table: ", basename(out_tex), "\n"))
write_standalone_tex(paste(tex, collapse = "\n"),
                     sub("\\.tex$", "_standalone.tex", out_tex),
                     orientation = "portrait_compact")
compile_pdf("its_indiv_logit_wm_placebo", output_dir, file_prefix = "table")

cat("\n========================================\n")
cat("Individual ITS placebo (Wage + Micro) -- completed!\n")
cat("========================================\n")

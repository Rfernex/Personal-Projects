# === GEE ITS vs Temporal RDD: All 4 main outcomes =============================
# Extends its_gee_vs_rdd_wage_independent.R to run the comparison for the four
# main outcomes: Wage + Independent, Independent only, Wage + Micro, Micro only.
#
# Two estimators per outcome:
#   A) GEE logit (geepack::geeglm), independence corstr, sandwich SEs
#      Spec: y ~ T_t + D_t + post_trend + quarter + controls
#            T_t        = quarter counter from 2016-Q1
#            D_t        = post-reform dummy (1 if date >= 2018-Q1)
#            post_trend = (T_t - T*) * D_t    (T* = 9)
#
#   B) Temporal RDD logit (glm + sandwich::vcovCL on individual_id)
#      Spec: y ~ R_t + D_t + R_t:D_t + quarter + controls
#            R_t        = T_t - T*   (running variable centred at 2018-Q1)
#
# GEE post_trend  <->  RDD R_t:D_t   (post-reform slope change)
# GEE D_t         <->  RDD D_t       (level shift at reform)
# Point estimates should be numerically very close; the RDD re-centres time
# at the cutoff so D_t is the interpretation-friendly jump estimate.
#
# Window: 2016-Q1 to 2019-Q4 | Reform: 2018-Q1 | Binary sector (Group A vs B)
# Outputs:
#   table_gee_vs_rdd_{wi,se,wm,me}.tex / _standalone.tex / .pdf  (per-outcome)
#   table_gee_vs_rdd_summary.tex / _standalone.tex / .pdf        (consolidated)
#   graph_gee_vs_rdd_predictions_all.png                         (4-panel facet)
#
# Requires: df_arrow, script_dir, base_output_dir (from main.R)
# =============================================================================

cat("Starting GEE ITS vs Temporal RDD: all 4 outcomes...\n")

n_cores <- max(1L, detectCores() - 1L)
options(modelsummary_factory_latex = "kableExtra")

source(file.path(script_dir, "utils", "latex_helpers.R"))

if (!exists(".WIN_OVERRIDE")) out_dir <- file.path(base_output_dir, "ITS_GEE_Logit")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

reform_date <- as.Date("2018-01-01")
win_end     <- as.Date("2019-12-31")
if (!exists(".WIN_OVERRIDE")) {
  win_start <- as.Date("2016-01-01")
  T_star    <- 9L
}

# =============================================================================
# Outcome configurations
# =============================================================================

outcomes <- list(
  list(label = "Wage + Independent",
       type_var = "indep_type", type_val = "Wage + Independent", slug = "wi"),
  list(label = "Independent only",
       type_var = "indep_type", type_val = "Independent only",   slug = "se"),
  list(label = "Wage + Micro",
       type_var = "micro_type", type_val = "Wage + Micro",       slug = "wm"),
  list(label = "Micro only",
       type_var = "micro_type", type_val = "Micro only",         slug = "me")
)

# =============================================================================
# Per-outcome function: build panel, fit, write table, collect summary rows
# =============================================================================

run_gee_vs_rdd <- function(oc) {

  cat(sprintf("\n--- %s ---\n", oc$label))

  # ── [1] Build panel (identical spec to single-outcome script) ──────────────
  df_base <- df_arrow |>
    filter(
      acteu %in% ACTEU_FILTER,
      !is.na(age), age >= 15L, age < 65L,
      !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
      !is.na(extri),
      date >= win_start, date <= win_end
    ) |>
    mutate(
      y = as.integer(!is.na(.data[[oc$type_var]]) & .data[[oc$type_var]] == oc$type_val),

      T_t        = (year(date) - year(win_start)) * 4L +
                    quarter(date) - quarter(win_start) + 1L,
      D_t        = as.integer(date >= reform_date),
      post_trend = (T_t - T_star) * D_t,
      R_t        = T_t - T_star,

      quarter = factor(trimester, levels = 1:4),

      educ4 = factor(case_when(
        dip %in% c("10", "12", "21", "22") ~ "High (\u2265 licence)",
        dip %in% c("30", "31", "32", "33") ~ "Upper-intermediate (bac+2)",
        dip %in% c("41", "42", "43", "44") ~ "Upper-secondary (bac)",
        dip %in% c("50", "60", "70", "71") ~ "Lower-secondary or below",
        TRUE                                ~ "Non renseign\u00e9"
      ), levels = c(
        "High (\u2265 licence)", "Upper-intermediate (bac+2)",
        "Upper-secondary (bac)", "Lower-secondary or below", "Non renseign\u00e9"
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

  df_base2 <- df_base |> filter(!is.na(gender), !is.na(children))
  df_base3 <- df_base |> filter(!is.na(gender), !is.na(children),
                                 !is.na(underemployed), !is.na(sector))

  n_events <- sum(df_base$y)
  cat(sprintf("   Obs: %s | Individuals: %s | y=1: %s (%.3f%%)\n",
              format(nrow(df_base),   big.mark = ","),
              format(n_distinct(df_base$individual_id), big.mark = ","),
              format(n_events, big.mark = ","),
              100 * n_events / nrow(df_base)))

  # ── [2] Fit GEE models ──────────────────────────────────────────────────────
  fml_gee1 <- y ~ T_t + D_t + post_trend + quarter
  fml_gee2 <- y ~ T_t + D_t + post_trend + quarter +
                  educ4 + children + gender + age + I(age^2)
  fml_gee3 <- y ~ T_t + D_t + post_trend + quarter +
                  educ4 + children + gender + age + I(age^2) +
                  underemployed + sector

  fit_gee <- function(fml, data, label) {
    tryCatch(
      geeglm(fml, family = binomial("logit"),
             data = data, id = cluster_id, weights = w,
             corstr = "independence"),
      error = function(e) {
        cat(sprintf("   GEE %s failed: %s\n", label, conditionMessage(e)))
        NULL
      }
    )
  }

  gee1 <- fit_gee(fml_gee1, df_base,  "Model 1")
  gee2 <- fit_gee(fml_gee2, df_base2, "Model 2")
  gee3 <- fit_gee(fml_gee3, df_base3, "Model 3")
  for (nm in c("gee1", "gee2", "gee3")) {
    obj <- get(nm)
    if (!is.null(obj))
      cat(sprintf("   GEE %s | n=%s | converged=%s\n", nm,
                  format(nrow(obj$data), big.mark = ","),
                  obj$geese$error == 0))
  }

  # ── [3] Fit RDD models ──────────────────────────────────────────────────────
  fml_rdd1 <- y ~ R_t + D_t + R_t:D_t + quarter
  fml_rdd2 <- y ~ R_t + D_t + R_t:D_t + quarter +
                  educ4 + children + gender + age + I(age^2)
  fml_rdd3 <- y ~ R_t + D_t + R_t:D_t + quarter +
                  educ4 + children + gender + age + I(age^2) +
                  underemployed + sector

  fit_rdd <- function(fml, data, label) {
    tryCatch(
      glm(fml, family = binomial("logit"), data = data, weights = w),
      error = function(e) {
        cat(sprintf("   RDD %s failed: %s\n", label, conditionMessage(e)))
        NULL
      }
    )
  }

  rdd1 <- fit_rdd(fml_rdd1, df_base,  "Model 1")
  rdd2 <- fit_rdd(fml_rdd2, df_base2, "Model 2")
  rdd3 <- fit_rdd(fml_rdd3, df_base3, "Model 3")
  for (nm in c("rdd1", "rdd2", "rdd3")) {
    obj <- get(nm)
    if (!is.null(obj))
      cat(sprintf("   RDD %s | n=%s | converged=%s\n", nm,
                  format(nrow(obj$data), big.mark = ","), obj$converged))
  }

  # ── [4] Per-outcome comparison table ────────────────────────────────────────
  models_gee <- Filter(Negate(is.null),
                       list("(1) GEE" = gee1, "(2) GEE" = gee2, "(3) GEE" = gee3))
  models_rdd <- Filter(Negate(is.null),
                       list("(1) RDD" = rdd1, "(2) RDD" = rdd2, "(3) RDD" = rdd3))
  all_models <- c(models_gee, models_rdd)

  coef_map_cmp <- c(
    "(Intercept)"  = "Intercept",
    "T_t"          = "Pre-reform slope ($T_t$ / $R_t$)",
    "R_t"          = "Pre-reform slope ($T_t$ / $R_t$)",
    "D_t"          = "Level shift at reform ($D_t$)",
    "post_trend"   = "Post-reform slope change",
    "R_t:D_t"      = "Post-reform slope change"
  )

  df_list <- list(df_base, df_base2, df_base3)
  vcov_arg <- lapply(names(all_models), function(nm) {
    if (grepl("GEE", nm)) return(NULL)
    mod_n <- as.integer(regmatches(nm, regexpr("\\d", nm)))
    cl_df <- df_list[[mod_n]]
    function(x) vcovCL(x, cluster = cl_df[["individual_id"]])
  })
  names(vcov_arg) <- names(all_models)

  if (length(all_models) > 0L) {
    ms_tex <- tryCatch({
      as.character(modelsummary(
        all_models,
        vcov      = vcov_arg,
        coef_map  = coef_map_cmp,
        coef_omit = "^quarter|^educ4|^children|^gender|^age|^underemployed|^sector",
        gof_map   = list(list(raw = "nobs", clean = "Observations", fmt = 0)),
        stars     = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
        output    = "latex",
        escape    = FALSE,
        title     = paste0("GEE ITS vs Temporal RDD \u2014 ", oc$label),
        notes     = paste0(
          "\\footnotesize ",
          "GEE: geepack::geeglm, independence corstr, sandwich SEs on individual\\_id, weighted by extri. ",
          "RDD: glm logit, clustered SEs (sandwich::vcovCL on individual\\_id), same weights. ",
          "GEE time: $T_t$ = quarter counter from 2016-Q1; RDD time: $R_t = T_t - T^*$ centred at 2018-Q1. ",
          "$D_t$ = post-reform dummy. Post-reform slope: $D_t\\cdot(T_t-T^*)$ (GEE) $\\equiv$ $R_t\\cdot D_t$ (RDD). ",
          "Seasonal controls (Q2--Q4) included but not shown. ",
          "Controls: (2) education, children, gender, age$^2$; (3) adds underemployment + binary sector. ",
          "Sample: acteu = 1, age 15--64, 2016-Q1 to 2019-Q4. ",
          "$^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$."
        )
      ))
    }, error = function(e) {
      cat("   modelsummary failed:", conditionMessage(e), "\n"); NULL
    })

    if (!is.null(ms_tex)) {
      n_cols   <- length(all_models)
      col_spec <- paste0(rep(">{\\centering\\arraybackslash}X", n_cols), collapse = "")
      ms_tex <- gsub(
        sprintf("\\\\begin\\{tabular\\}(\\[t\\])?\\{l%s\\}", strrep("c", n_cols)),
        sprintf("\\\\begin{tabularx}{\\\\linewidth}{l%s}", col_spec),
        ms_tex
      )
      ms_tex <- gsub("\\\\end\\{tabular\\}", "\\\\end{tabularx}", ms_tex)
      ms_tex <- gsub(
        sprintf("(\\\\multicolumn\\{%d\\}\\{)l(\\}\\{\\\\rule\\{0pt\\}\\{1em\\})", n_cols + 1L),
        "\\1p{\\\\linewidth}\\2", ms_tex
      )
      ms_tex <- gsub("(\\\\rule\\{0pt\\}\\{1em\\})footnotesize ",
                     "\\1\\\\footnotesize ", ms_tex)
      ms_tex <- gsub("\\$geq\\$",     "$\\\\geq$",        ms_tex)
      ms_tex <- gsub("individual_id", "individual\\\\_id", ms_tex)
      ms_tex <- sanitize_ms_tex(ms_tex)

      out_tex <- file.path(out_dir, paste0("table_gee_vs_rdd_", oc$slug, ".tex"))
      cat(ms_tex, file = out_tex)
      cat(paste0("   Table: ", basename(out_tex), "\n"))
      write_standalone_tex(paste(ms_tex, collapse = "\n"),
                           sub("\\.tex$", "_standalone.tex", out_tex))
      compile_pdf(paste0("gee_vs_rdd_", oc$slug), out_dir, file_prefix = "table")
    }
  }

  # ── [5] Extract Model 3 coefficients for summary + predictions for plot ────

  # Helper: extract (est, SE, p) for a given coef from a fitted model
  get_coef <- function(mod, param, vcov_fn = NULL) {
    if (is.null(mod)) return(c(NA, NA, NA))
    if (!is.null(vcov_fn)) {
      ct <- tryCatch(coeftest(mod, vcov = vcov_fn(mod))[, c(1, 2, 4), drop = FALSE],
                     error = function(e) NULL)
    } else {
      ct <- tryCatch(coef(summary(mod)), error = function(e) NULL)
      # GEE output: col 4 is Pr(>|W|); col 2 is Std.err
      # glm output: col 4 is Pr(>|z|); col 2 is Std. Error
    }
    if (is.null(ct) || !param %in% rownames(ct)) return(c(NA, NA, NA))
    if (ncol(ct) == 4L)  return(c(ct[param, 1], ct[param, 2], ct[param, 4]))
    if (ncol(ct) == 3L)  return(c(ct[param, 1], ct[param, 2], ct[param, 3]))
    c(NA, NA, NA)
  }

  vcov3 <- if (!is.null(rdd3)) function(x) vcovCL(x, cluster = df_base3$individual_id) else NULL

  gee3_lvl   <- get_coef(gee3, "D_t")
  gee3_slope <- get_coef(gee3, "post_trend")
  rdd3_lvl   <- get_coef(rdd3, "D_t", vcov3)
  rdd3_slope <- get_coef(rdd3, "R_t:D_t", vcov3)

  summary_row <- data.frame(
    outcome    = oc$label,
    slug       = oc$slug,
    n_events   = n_events,
    n_total    = nrow(df_base),
    gee_level_est  = gee3_lvl[1],   gee_level_se  = gee3_lvl[2],   gee_level_p  = gee3_lvl[3],
    gee_slope_est  = gee3_slope[1], gee_slope_se  = gee3_slope[2], gee_slope_p  = gee3_slope[3],
    rdd_level_est  = rdd3_lvl[1],   rdd_level_se  = rdd3_lvl[2],   rdd_level_p  = rdd3_lvl[3],
    rdd_slope_est  = rdd3_slope[1], rdd_slope_se  = rdd3_slope[2], rdd_slope_p  = rdd3_slope[3],
    stringsAsFactors = FALSE
  )

  # Predictions for combined plot (Model 3)
  preds <- list()
  obs_q <- df_arrow |>
    filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
           !is.na(.data[[oc$type_var]]),
           date >= win_start, date <= win_end, !is.na(extri)) |>
    mutate(y_obs = as.integer(.data[[oc$type_var]] == oc$type_val)) |>
    group_by(date) |>
    summarise(pct = weighted.mean(y_obs, extri, na.rm = TRUE) * 100,
              .groups = "drop") |>
    mutate(outcome = oc$label, series = "Observed")

  preds[["obs"]] <- obs_q

  if (!is.null(gee3)) {
    preds[["gee"]] <- df_base3 |>
      mutate(pred = predict(gee3, type = "response")) |>
      group_by(date) |>
      summarise(pct = mean(pred, na.rm = TRUE) * 100, .groups = "drop") |>
      mutate(outcome = oc$label, series = "GEE ITS")
  }
  if (!is.null(rdd3)) {
    preds[["rdd"]] <- df_base3 |>
      mutate(pred = predict(rdd3, type = "response")) |>
      group_by(date) |>
      summarise(pct = mean(pred, na.rm = TRUE) * 100, .groups = "drop") |>
      mutate(outcome = oc$label, series = "Temporal RDD")
  }

  list(summary_row = summary_row, preds = bind_rows(preds))
}

# =============================================================================
# Run for all 4 outcomes
# =============================================================================

all_results <- lapply(outcomes, run_gee_vs_rdd)

# =============================================================================
# Consolidated summary table
# =============================================================================

cat("\n  Writing consolidated summary table...\n")

sum_df <- do.call(rbind, lapply(all_results, `[[`, "summary_row"))

fmt_cell_from_row <- function(est, se, p) {
  if (is.na(est)) return(list(est = "---", se = ""))
  list(est = sprintf("$%.4f%s$", est, stars_p(p)),
       se  = sprintf("(%.4f)", se))
}

lb <- " \\\\"

tex <- c(
  "\\begin{table}[htbp]", "  \\centering",
  "  \\caption{GEE ITS vs Temporal RDD (Model 3, full controls) \u2014 summary across 4 outcomes}",
  "  \\label{tab:gee_vs_rdd_summary}",
  "  \\small",
  "  \\begin{tabular}{lcccc}",
  "    \\toprule",
  paste0("    & \\multicolumn{2}{c}{\\textit{Level shift at reform (}$D_t$\\textit{)}}",
         " & \\multicolumn{2}{c}{\\textit{Post-reform slope change}}", lb),
  "    \\cmidrule(lr){2-3} \\cmidrule(lr){4-5}",
  paste0("    Outcome & \\textit{GEE} & \\textit{RDD} & \\textit{GEE} & \\textit{RDD}", lb),
  "    \\midrule"
)

for (i in seq_len(nrow(sum_df))) {
  r <- sum_df[i, ]
  gl <- fmt_cell_from_row(r$gee_level_est, r$gee_level_se, r$gee_level_p)
  rl <- fmt_cell_from_row(r$rdd_level_est, r$rdd_level_se, r$rdd_level_p)
  gs <- fmt_cell_from_row(r$gee_slope_est, r$gee_slope_se, r$gee_slope_p)
  rs <- fmt_cell_from_row(r$rdd_slope_est, r$rdd_slope_se, r$rdd_slope_p)
  tex <- c(tex,
    paste0("    \\textit{", latex_escape(r$outcome), "} & ",
           gl$est, " & ", rl$est, " & ", gs$est, " & ", rs$est, lb),
    paste0("     & ", gl$se,  " & ", rl$se,  " & ", gs$se,  " & ", rs$se, lb)
  )
  if (i < nrow(sum_df)) tex <- c(tex, "    \\addlinespace[4pt]")
}

tex <- c(tex,
  "    \\midrule",
  paste0("    Events (y = 1) & ",
         paste(sapply(seq_len(nrow(sum_df)), function(i) {
           ""   # placeholder — merged into notes below to save columns
         }), collapse = " & "), lb),
  "    \\bottomrule", "  \\end{tabular}",
  "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}\\footnotesize",
  "    \\textit{Notes:} Model 3 (full controls: education, children, gender, age$^2$,",
  "    underemployment, binary sector). GEE: geepack::geeglm, independence corstr, sandwich SEs.",
  "    RDD: glm logit with sandwich::vcovCL clustered on individual\\_id. Running variable:",
  "    $R_t = T_t - T^*$ centred at 2018-Q1. Seasonal controls (Q2--Q4) included.",
  "    Events per outcome (y=1): ",
  paste(sapply(seq_len(nrow(sum_df)), function(i)
    sprintf("%s = %s", sum_df$outcome[i],
            format(sum_df$n_events[i], big.mark=","))),
    collapse = "; "), ".",
  "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
  "  \\end{minipage}", "\\end{table}"
)

out_sum <- file.path(out_dir, "table_gee_vs_rdd_summary.tex")
writeLines(tex, out_sum)
cat(paste0("   Summary: ", basename(out_sum), "\n"))
write_standalone_tex(tex, sub("\\.tex$", "_standalone.tex", out_sum))
compile_pdf("gee_vs_rdd_summary", out_dir)

# =============================================================================
# Combined predictions plot (4-panel facet)
# =============================================================================

cat("  Building combined predictions plot...\n")

pred_all <- bind_rows(lapply(all_results, `[[`, "preds")) |>
  mutate(
    outcome = factor(outcome,
                     levels = sapply(outcomes, `[[`, "label")),
    series  = factor(series,
                     levels = c("Observed", "GEE ITS", "Temporal RDD"))
  )

p_facet <- ggplot(pred_all, aes(x = date, y = pct,
                                 color = series, linetype = series)) +
  geom_point(data = filter(pred_all, series == "Observed"),
             size = 1.3, alpha = 0.75) +
  geom_line(linewidth = 0.9, na.rm = TRUE) +
  geom_vline(xintercept = reform_date, linetype = "dotted",
             color = "black", linewidth = 0.7) +
  facet_wrap(~outcome, scales = "free_y", ncol = 2) +
  scale_color_manual(values = c("Observed"     = "#555555",
                                "GEE ITS"      = "#377EB8",
                                "Temporal RDD" = "#E41A1C")) +
  scale_linetype_manual(values = c("Observed"     = "solid",
                                    "GEE ITS"      = "solid",
                                    "Temporal RDD" = "dashed")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "GEE ITS vs Temporal RDD \u2014 predicted probabilities (Model 3)",
    subtitle = "Grey: observed quarterly shares. Blue: GEE logit. Red dashed: temporal RDD.",
    x = "Year", y = "Share (%)",
    color = NULL, linetype = NULL,
    caption  = paste0(
      "GEE independence corstr with sandwich SEs (geepack). RDD: glm logit with sandwich::vcovCL ",
      "clustered on individual_id.\n",
      "Window: 2016-Q1 to 2019-Q4. Reform: 2018-Q1 (dotted). Sample: acteu = 1, age 15\u201364. ",
      "Binary sector (Group A vs B) used in Model 3."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 8),
    strip.text       = element_text(face = "bold", size = 11),
    legend.position  = "bottom",
    axis.text.x      = element_text(angle = 45, hjust = 1),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_g <- file.path(out_dir, "graph_gee_vs_rdd_predictions_all.png")
ggsave(out_g, plot = p_facet, width = 13, height = 8, dpi = 300)
cat(paste0("   Graph: ", basename(out_g), "\n"))

cat("\n========================================\n")
cat("GEE ITS vs Temporal RDD (all 4 outcomes) \u2014 done!\n")
cat(paste0("   ", out_dir, "/\n"))
cat("========================================\n")

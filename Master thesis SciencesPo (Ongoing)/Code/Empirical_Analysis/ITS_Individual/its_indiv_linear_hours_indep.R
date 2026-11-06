# ======= Individual ITS (linear): hours of independents =======================
# A: main hours (hhc) of Independent only. B: secondary hours (nbtot - hhc) of
# Wage + Independent. Weighted OLS with SEs clustered by individual,
# post_trend = (T_t - 13) D_t, models 1 to 3 as in the logits.
# ==============================================================================

cat("Starting Individual ITS (linear): hours intensive margin (indep_type)...\n")

n_cores <- max(1L, detectCores() - 1L)
cat(sprintf("  Using %d cores for parallelised steps.\n", n_cores))

options(modelsummary_factory_latex = "kableExtra")

source(file.path(script_dir, "utils", "its_helpers.R"))
source(file.path(script_dir, "utils", "latex_helpers.R"))

# ======= 0. Config =============================================================

reform_date <- as.Date("2018-01-01")
win_end     <- as.Date("2019-12-31")
if (!exists(".WIN_OVERRIDE")) {
  win_start <- as.Date("2015-01-01")
  T_star    <- 13L  # 2018-Q1 is quarter 13 since 2015-Q1
}

period_levels <- c("Pre-reform (2016\u201317)", "Post-reform (2018\u201319)")
period_colors <- c("Pre-reform (2016\u201317)"  = "#4393C3",
                   "Post-reform (2018\u201319)" = "#D6604D")

# Helper: build common covariates from df_arrow subset
build_covariates <- function(df) {
  df |>
    mutate(
      T_t        = (year(date) - year(win_start)) * 4L +
                    quarter(date) - quarter(win_start) + 1L,
      D_t        = as.integer(date >= reform_date),
      post_trend = (T_t - T_star) * D_t,
      quarter    = factor(trimester, levels = 1:4),

      educ4 = factor(case_when(
        dip %in% c("10", "12", "21", "22")      ~ "High (\u2265 licence)",
        dip %in% c("30", "31", "32", "33")      ~ "Upper-intermediate (bac+2)",
        dip %in% c("41", "42", "43", "44")      ~ "Upper-secondary (bac)",
        dip %in% c("50", "60", "70", "71")      ~ "Lower-secondary or below",
        TRUE                                     ~ "Non renseign\u00e9"
      ), levels = c(
        "High (\u2265 licence)", "Upper-intermediate (bac+2)",
        "Upper-secondary (bac)", "Lower-secondary or below", "Non renseign\u00e9"
      )),

      children = as.integer(pmin(nbenfind, 4L)),

      gender = factor(sexe, levels = c(1L, 2L), labels = c("Male", "Female")),

      underemployed = factor(
        if_else(!is.na(sousempl) & sousempl %in% c(1L, 2L, 3L), "Yes", "No"),
        levels = c("No", "Yes")
      ),

      sector = factor(case_when(
        nafg010n %in% c("AZ", "BE", "FZ", "GI")             ~ "Group A (traditional)",
        nafg010n %in% c("JZ", "KZ", "LZ", "MN", "OQ", "RU") ~ "Group B (services)",
        TRUE                                                 ~ NA_character_
      ), levels = c("Group A (traditional)", "Group B (services)")),

      w_raw    = as.numeric(extri),
      cluster_id = as.integer(factor(individual_id))
    ) |>
    arrange(cluster_id, date) |>
    mutate(w = w_raw / mean(w_raw, na.rm = TRUE))
}

# Helper: fit four weighted OLS models (M4 adds post_trend x covariate
# interactions to test heterogeneity in the post-reform slope change).
fit_gee_linear <- function(df, outcome_var) {
  fml1 <- as.formula(paste0(outcome_var, " ~ T_t + D_t + post_trend + quarter"))
  fml2 <- as.formula(paste0(
    outcome_var, " ~ T_t + D_t + post_trend + quarter",
    " + educ4 + gender + age + I(age^2)"
  ))
  fml3 <- as.formula(paste0(
    outcome_var, " ~ T_t + D_t + post_trend + quarter",
    " + educ4 + children + gender + age + I(age^2)",
    " + underemployed + sector"
  ))
  # Model 4: full controls + post_trend x covariate interactions
  fml4 <- as.formula(paste0(
    outcome_var, " ~ T_t + D_t + post_trend + quarter",
    " + educ4 + children + gender + age + I(age^2)",
    " + underemployed + sector",
    " + post_trend:educ4 + post_trend:children + post_trend:gender",
    " + post_trend:age + post_trend:I(age^2)",
    " + post_trend:underemployed + post_trend:sector"
  ))

  df2 <- df |> filter(!is.na(gender))
  df3 <- df |> filter(!is.na(gender), !is.na(children),
                       !is.na(underemployed), !is.na(sector))
  df4 <- df3   # M4 shares M3's sample

  # Returns list(model, vcov, n, converged): see utils/its_helpers.R
  fit <- function(fml, dat, label) {
    res <- fit_indiv_lm(fml, dat)
    if (is.null(res)) cat(sprintf("   lm %s failed.\n", label))
    res
  }

  list(
    m1 = fit(fml1, df,  "Model 1"),
    m2 = fit(fml2, df2, "Model 2"),
    m3 = fit(fml3, df3, "Model 3"),
    m4 = fit(fml4, df4, "Model 4"),
    df1 = df, df2 = df2, df3 = df3, df4 = df4
  )
}

# Helper: write coefficient table to tex/pdf
write_hours_table <- function(models_list, slug, analysis_label, outcome_label) {
  # Headline = M1, M2, M3 (no interactions). Full = M1..M4 (incl. interactions).
  headline_raw <- list("(1) No controls"   = models_list$m1,
                       "(2) Demographics"  = models_list$m2,
                       "(3) Full controls" = models_list$m3)
  full_raw     <- c(headline_raw,
                    list("(4) Full + interactions" = models_list$m4))
  headline_raw <- Filter(Negate(is.null), headline_raw)
  full_raw     <- Filter(Negate(is.null), full_raw)

  models_h    <- lapply(headline_raw, function(x) x$model)
  vcov_h      <- lapply(headline_raw, function(x) x$vcov)
  models_f    <- lapply(full_raw,     function(x) x$model)
  vcov_f      <- lapply(full_raw,     function(x) x$vcov)

  if (length(models_h) == 0L) return(invisible(NULL))

  coef_map_lin <- c(
    "(Intercept)" = "Intercept",
    "T_t"         = "Time trend ($T_t$)",
    "D_t"         = "Post-reform ($D_t$)",
    "post_trend"  = "Post $\\times$ slope ($D_t \\cdot (T_t - T^*)$)"
  )

  shared_notes <- paste0(
    "\\footnotesize ",
    "Weighted OLS (lm) with cluster-robust sandwich SEs on individual\\_id (sandwich::vcovCL, HC0); weights = extri (normalised to mean=1). ",
    "ITS: $T_t$ = quarter counter (1 = 2015-Q1); $D_t$ = post-reform dummy; $T^*=13$ (2018-Q1). ",
    "Seasonal controls (Q2--Q4) included in all models. ",
    "Model (2) adds education (4 groups), gender, and age$^2$. ",
    "Model (3) further adds children, underemployment, and sector. ",
    "Model (4) adds post\\_trend $\\times$ covariate interactions for every Model-(3) covariate. ",
    "Sample: acteu = 1, age $\\geq$ 15, ", analysis_label, ", 2015-Q1 to 2019-Q4. ",
    "$^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$."
  )

  # Layout/escape fix-up; n_models drives the tabularx column count and the
  # notes-row multicolumn span.
  postprocess <- function(ms_tex, n_models) {
    c_pattern <- strrep("c", n_models)
    X_cells   <- strrep(">{\\\\centering\\\\arraybackslash}X", n_models)
    span      <- as.character(n_models + 1L)
    ms_tex <- gsub(
      paste0("\\\\begin\\{tabular\\}(\\[t\\])?\\{l", c_pattern, "\\}"),
      paste0("\\\\begin{tabularx}{\\\\linewidth}{l", X_cells, "}"),
      ms_tex
    )
    ms_tex <- gsub("\\\\end\\{tabular\\}", "\\\\end{tabularx}", ms_tex)
    ms_tex <- gsub(
      paste0("(\\\\multicolumn\\{", span, "\\}\\{)l(\\}\\{\\\\rule\\{0pt\\}\\{1em\\})"),
      "\\1p{\\\\linewidth}\\2", ms_tex
    )
    ms_tex <- gsub("(\\\\rule\\{0pt\\}\\{1em\\})footnotesize ",
                   "\\1\\\\footnotesize ", ms_tex)
    ms_tex <- gsub("\\$geq\\$",     "$\\\\geq$",     ms_tex)
    ms_tex <- gsub("individual_id", "individual\\\\_id", ms_tex)
    sanitize_ms_tex(ms_tex)
  }

  # Headline table: M1-M3, ITS coefficients only
  ms_tex_main <- tryCatch({
    as.character(modelsummary(
      models_h,
      vcov      = vcov_h,
      coef_map  = coef_map_lin,
      coef_omit = "^quarter|^educ4|^children|^gender|^age|^underemployed|^sector|:",
      gof_map   = list(list(raw = "nobs", clean = "Observations", fmt = 0)),
      stars     = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
      output    = "latex",
      escape    = FALSE,
      title     = paste0("Individual ITS (linear): ", outcome_label, " (", analysis_label, ")"),
      notes     = shared_notes
    ))
  }, error = function(e) {
    cat(sprintf("   modelsummary (main) failed for %s: %s\n", slug, conditionMessage(e))); NULL
  })

  if (!is.null(ms_tex_main)) {
    ms_tex_main <- postprocess(ms_tex_main, length(models_h))
    out_tex <- file.path(output_dir, paste0("table_its_indiv_linear_", slug, ".tex"))
    cat(ms_tex_main, file = out_tex)
    cat(paste0("   Table: ", basename(out_tex), "\n"))
    write_standalone_tex(paste(ms_tex_main, collapse = "\n"),
                         sub("\\.tex$", "_standalone.tex", out_tex))
    compile_pdf(paste0("its_indiv_linear_", slug), output_dir, file_prefix = "table")
  }

  # Full table: M1-M4, all coefficients (only seasonal dummies hidden)
  ms_tex_full <- tryCatch({
    as.character(modelsummary(
      models_f,
      vcov      = vcov_f,
      coef_omit = "^quarter",
      gof_map   = list(list(raw = "nobs", clean = "Observations", fmt = 0)),
      stars     = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
      output    = "latex",
      escape    = FALSE,
      title     = paste0("Individual ITS (linear): ", outcome_label,
                         " --- full coefficients (", analysis_label, ")"),
      notes     = shared_notes
    ))
  }, error = function(e) {
    cat(sprintf("   modelsummary (full) failed for %s: %s\n", slug, conditionMessage(e))); NULL
  })

  if (!is.null(ms_tex_full)) {
    ms_tex_full <- postprocess(ms_tex_full, length(models_f))
    out_tex_full <- file.path(output_dir,
                              paste0("table_its_indiv_linear_", slug, "_full.tex"))
    cat(ms_tex_full, file = out_tex_full)
    cat(paste0("   Table: ", basename(out_tex_full), "\n"))
    write_standalone_tex(paste(ms_tex_full, collapse = "\n"),
                         sub("\\.tex$", "_standalone.tex", out_tex_full),
                         orientation = "portrait_compact")
    compile_pdf(paste0("its_indiv_linear_", slug, "_full"),
                output_dir, file_prefix = "table")
  }

  invisible(NULL)
}

# Helper: build predictions plot
make_hours_plot <- function(models_list, df_obs, outcome_var, outcome_label,
                             analysis_label, out_file) {
  obs_q <- df_obs |>
    group_by(date) |>
    summarise(obs_mean = weighted.mean(.data[[outcome_var]], extri, na.rm = TRUE),
              .groups = "drop")

  pred_rows <- list()
  if (!is.null(models_list$m1)) {
    pred_rows[["(1) No controls"]] <- models_list$df1 |>
      mutate(pred = predict(models_list$m1$model, type = "response")) |>
      group_by(date) |>
      summarise(pred_mean = mean(pred, na.rm = TRUE),
                model = "(1) No controls", .groups = "drop")
  }
  if (!is.null(models_list$m2)) {
    pred_rows[["(2) Demographics"]] <- models_list$df2 |>
      mutate(pred = predict(models_list$m2$model, type = "response")) |>
      group_by(date) |>
      summarise(pred_mean = mean(pred, na.rm = TRUE),
                model = "(2) Demographics", .groups = "drop")
  }
  if (!is.null(models_list$m3)) {
    pred_rows[["(3) Full controls"]] <- models_list$df3 |>
      mutate(pred = predict(models_list$m3$model, type = "response")) |>
      group_by(date) |>
      summarise(pred_mean = mean(pred, na.rm = TRUE),
                model = "(3) Full controls", .groups = "drop")
  }

  pred_df <- if (length(pred_rows) > 0L) bind_rows(pred_rows) else NULL

  p <- ggplot(obs_q, aes(x = date)) +
    geom_point(aes(y = obs_mean), color = "#555555", size = 2, alpha = 0.8) +
    geom_line(aes(y = obs_mean), color = "#555555", linewidth = 0.7) +
    {if (!is.null(pred_df))
      geom_line(data = pred_df,
                aes(y = pred_mean, color = model, linetype = model),
                linewidth = 1.0)
    } +
    scale_color_manual(values = c("(1) No controls"   = "#377EB8",
                                   "(2) Demographics"  = "#E41A1C",
                                   "(3) Full controls" = "#4DAF4A")) +
    scale_linetype_manual(values = c("(1) No controls"   = "solid",
                                      "(2) Demographics"  = "dashed",
                                      "(3) Full controls" = "dotdash")) +
    geom_vline(xintercept = reform_date, linetype = "dotted",
               color = "black", linewidth = 0.8) +
    annotate("text", x = reform_date, y = Inf,
             label = "2018-Q1", hjust = -0.07, vjust = 1.6,
             size = 3.1, fontface = "italic") +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(
      title    = paste0("Individual ITS (linear) \u2014 ", outcome_label),
      subtitle = paste0("Quarterly observed mean hours vs model-fitted mean (", analysis_label, ")"),
      x        = "Year",
      y        = "Mean weekly hours",
      color    = NULL, linetype = NULL,
      caption  = paste0(
        "Grey: observed quarterly weighted mean hours (extri). ",
        "Coloured lines: mean fitted hours from weighted OLS.\n",
        "Estimator: lm + sandwich::vcovCL, ",
        "clustered on individual_id. Window: 2015-Q1 to 2019-Q4.\n",
        "Sample: ", analysis_label, ", acteu = 1, age \u226515. Reform: 2018-Q1 (dotted line)."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title       = element_text(face = "bold", size = 14),
      plot.subtitle    = element_text(size = 11),
      plot.caption     = element_text(hjust = 0, size = 8),
      legend.position  = "bottom",
      axis.text.x      = element_text(angle = 45, hjust = 1),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )

  ggsave(out_file, plot = p, width = 12, height = 6, dpi = 300)
  cat(paste0("   Graph: ", basename(out_file), "\n"))
}

# ======= ANALYSIS A: Independent only: primary hours (hhc) =====================

cat("\n  [Analysis A] Independent only — primary hours (hhc)...\n")
cat("  [A-1/3] Building panel...\n")

df_se <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    !is.na(indep_type),
    indep_type == "Independent only",
    !is.na(hhc), hhc > 0, hhc < 99.5,
    !is.na(extri),
    date >= win_start, date <= win_end
  ) |>
  build_covariates() |>
  rename(hours = hhc)

cat(sprintf("   Obs: %s | Individuals: %s | Mean hhc: %.1f hrs\n",
            format(nrow(df_se), big.mark = ","),
            format(n_distinct(df_se$individual_id), big.mark = ","),
            mean(df_se$hours, na.rm = TRUE)))

cat("  [A-2/3] Fitting weighted models...\n")
models_se <- fit_gee_linear(df_se, "hours")
for (lbl in c("m1", "m2", "m3", "m4")) {
  m <- models_se[[lbl]]
  if (!is.null(m))
    cat(sprintf("   %s — n=%s | converged = %s\n",
                toupper(lbl), format(nrow(m$model), big.mark = ","),
                m$geese$error == 0))
}

cat("  [A-3/3] Writing table and plot...\n")
write_hours_table(models_se, "se_hhc",
                  "Independent only", "Primary hours (hhc)")
make_hours_plot(models_se, df_se, "hours",
                "Primary hours (hhc) \u2014 Independent only",
                "Independent only",
                file.path(output_dir, "graph_its_indiv_linear_se_hhc.png"))

# ======= ANALYSIS B: Wage + Independent: secondary hours (nbtot - hhc) =========

cat("\n  [Analysis B] Wage + Independent \u2014 secondary hours (nbtot \u2212 hhc)...\n")
cat("  [B-1/3] Building panel...\n")

df_wsi <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    !is.na(indep_type),
    indep_type == "Wage + Independent",
    !is.na(hhc),  hhc > 0,  hhc < 99.5,
    !is.na(nbtot), nbtot > hhc, nbtot < 99.5,
    !is.na(extri),
    date >= win_start, date <= win_end
  ) |>
  mutate(hours = nbtot - hhc) |>
  build_covariates()

cat(sprintf("   Obs: %s | Individuals: %s | Mean sec hrs: %.1f\n",
            format(nrow(df_wsi), big.mark = ","),
            format(n_distinct(df_wsi$individual_id), big.mark = ","),
            mean(df_wsi$hours, na.rm = TRUE)))

cat("  [B-2/3] Fitting weighted models...\n")
models_wsi <- fit_gee_linear(df_wsi, "hours")
for (lbl in c("m1", "m2", "m3", "m4")) {
  m <- models_wsi[[lbl]]
  if (!is.null(m))
    cat(sprintf("   %s — n=%s | converged = %s\n",
                toupper(lbl), format(nrow(m$model), big.mark = ","),
                m$geese$error == 0))
}

cat("  [B-3/3] Writing table and plot...\n")
write_hours_table(models_wsi, "wsi_sec",
                  "Wage + Independent", "Secondary hours (nbtot \u2212 hhc)")
make_hours_plot(models_wsi, df_wsi, "hours",
                "Secondary hours (nbtot \u2212 hhc) \u2014 Wage + Independent",
                "Wage + Independent",
                file.path(output_dir, "graph_its_indiv_linear_wsi_sec.png"))

# =============================================================================
# ANALYSIS C : Wage + Independent: primary hours (hhc, reallocation check)
# Mirror of the aggregate ITS hhc_realloc check, at the individual level.
# Tests whether primary-job hours fall when the worker holds a secondary
# independent activity (substitution / reallocation), separate from any total
# supply shift that Analysis B captures.
# =============================================================================

cat("\n  [Analysis C] Wage + Independent \u2014 primary hours (hhc, reallocation check)...\n")
cat("  [C-1/3] Building panel...\n")

df_wsi_pri <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    !is.na(indep_type),
    indep_type == "Wage + Independent",
    !is.na(hhc), hhc > 0, hhc < 99.5,
    !is.na(extri),
    date >= win_start, date <= win_end
  ) |>
  build_covariates() |>
  rename(hours = hhc)

cat(sprintf("   Obs: %s | Individuals: %s | Mean primary hrs: %.1f\n",
            format(nrow(df_wsi_pri), big.mark = ","),
            format(n_distinct(df_wsi_pri$individual_id), big.mark = ","),
            mean(df_wsi_pri$hours, na.rm = TRUE)))

cat("  [C-2/3] Fitting weighted models...\n")
models_wsi_pri <- fit_gee_linear(df_wsi_pri, "hours")
for (lbl in c("m1", "m2", "m3", "m4")) {
  m <- models_wsi_pri[[lbl]]
  if (!is.null(m))
    cat(sprintf("   %s \u2014 n=%s | converged = %s\n",
                toupper(lbl), format(nrow(m$model), big.mark = ","),
                m$geese$error == 0))
}

cat("  [C-3/3] Writing table and plot...\n")
write_hours_table(models_wsi_pri, "wsi_hhc_realloc",
                  "Wage + Independent",
                  "Primary hours (hhc) \u2014 reallocation check")
make_hours_plot(models_wsi_pri, df_wsi_pri, "hours",
                "Primary hours (hhc) \u2014 Wage + Independent (reallocation)",
                "Wage + Independent",
                file.path(output_dir, "graph_its_indiv_linear_wsi_hhc_realloc.png"))

cat("\n========================================\n")
cat("Individual ITS (linear) (hours, indep_type) \u2014 completed!\n")
cat("  Analysis A (Independent only, hhc):\n")
cat("    table_its_indiv_linear_se_hhc.{tex,pdf}\n")
cat("    graph_its_indiv_linear_se_hhc.png\n")
cat("  Analysis B (Wage+Independent, secondary hours):\n")
cat("    table_its_indiv_linear_wsi_sec.{tex,pdf}\n")
cat("    graph_its_indiv_linear_wsi_sec.png\n")
cat("  Analysis C (Wage+Independent, primary hours \u2014 reallocation):\n")
cat("    table_its_indiv_linear_wsi_hhc_realloc.{tex,pdf}\n")
cat("    graph_its_indiv_linear_wsi_hhc_realloc.png\n")
cat("========================================\n")

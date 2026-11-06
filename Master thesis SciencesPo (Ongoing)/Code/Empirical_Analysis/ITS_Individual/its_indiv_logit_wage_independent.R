# ======= Individual ITS (logit): probability of being Wage + Independent ======
# One row per person-quarter, y = 1 if Wage + Independent. Weighted logit with
# SEs clustered by individual. T_t = quarter (1 = 2015Q1), D_t = 1 from 2018Q1,
# post_trend = (T_t - 13) D_t. Model 1: time terms and quarter dummies,
# model 2 adds demographics, model 3 adds underemployment and sector,
# model 4 interacts post_trend with every covariate.
# ==============================================================================

cat("Starting Individual ITS (logit): Wage + Independent probability...\n")

# Parallel backend: leave one core free for the OS
n_cores <- max(1L, detectCores() - 1L)
cat(sprintf("  Using %d cores for parallelised steps.\n", n_cores))

# Force kableExtra backend: modelsummary 2.0+ defaults to tinytable which emits
# the talltblr environment (tabularray). write_standalone_tex uses a standard
# preamble without tabularray, so we need the kableExtra (tabular/booktabs) output.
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

# ======= 1. Build individual-level panel =======================================

cat("  [1/5] Building panel...\n")

df_gee <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),     # AZ excluded; ALL other workers included (classifiable or not)
    !is.na(extri),               # survey weight required
    date >= win_start, date <= win_end
  ) |>
  mutate(
    # --- Outcome ---
    # y = 1 if W+I, y = 0 for any other classifiable type (Wage only, W+W, etc.)
    y = as.integer(!is.na(indep_type) & indep_type == "Wage + Independent"),

    # --- ITS time variables ---
    T_t        = (year(date) - year(win_start)) * 4L +
                  quarter(date) - quarter(win_start) + 1L,
    D_t        = as.integer(date >= reform_date),
    post_trend = (T_t - T_star) * D_t,

    # --- Quarter FE (Q1 = baseline) ---
    quarter = factor(trimester, levels = 1:4),

    # --- Education: 4 groups from dip (same coding as its_composition_checks.R) ---
    # Catch-all "Non renseigné" ensures no active workers are dropped.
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

    # --- Number of dependent children (nbenfind, capped at 4) ---
    children = as.integer(pmin(nbenfind, 4L)),

    # --- Gender (1 = male, 2 = female) ---
    gender = factor(sexe, levels = c(1L, 2L), labels = c("Male", "Female")),

    # --- Underemployment: sousempl %in% {1,2,3} -> Yes, NA -> No (sans objet) ---
    # sousempl codes: 1 = part-time, wants more, searching; 2 = part-time, wants more,
    # not searching; 3 = technical/partial unemployment. NA = not underemployed.
    underemployed = factor(
      if_else(!is.na(sousempl) & sousempl %in% c(1L, 2L, 3L), "Yes", "No"),
      levels = c("No", "Yes")
    ),

    # --- Sector: 5 broad groups (same classification as its_composition_checks.R) ---
    sector = factor(case_when(
      nafg010n %in% c("AZ", "BE", "FZ", "GI")             ~ "Group A (traditional)",
      nafg010n %in% c("JZ", "KZ", "LZ", "MN", "OQ", "RU") ~ "Group B (services)",
      TRUE                                                 ~ NA_character_
    ), levels = c("Group A (traditional)", "Group B (services)")),

    # --- Survey weight (normalized to mean=1 to stabilize glm IRLS) ---
    # Normalizing preserves relative weights while preventing the score
    # equations from blowing up when extri values are in the hundreds.
    w_raw = as.numeric(extri),

    # --- Integer cluster ID (passed to sandwich::vcovCL) ---
    cluster_id = as.integer(factor(individual_id))
  ) |>
  arrange(cluster_id, date) |>
  mutate(w = w_raw / mean(w_raw, na.rm = TRUE))

cat(sprintf("   Obs: %s | Individuals: %s | y=1 (W+I): %.3f%%\n",
            format(nrow(df_gee), big.mark = ","),
            format(n_distinct(df_gee$individual_id), big.mark = ","),
            100 * mean(df_gee$y, na.rm = TRUE)))

# ======= 2. Estimation: weighted logit + cluster-robust sandwich SEs ===========

cat("  [2/5] Fitting weighted logit models...\n")

fml1 <- as.formula("y ~ T_t + D_t + post_trend + quarter")

# Model 2: light controls, educ4 never NA (catch-all), age filtered upstream
df_gee2 <- df_gee |> filter(!is.na(gender), !is.na(children))

fml2 <- as.formula(
  "y ~ T_t + D_t + post_trend + quarter + educ4 + children + gender + age + I(age^2)"
)

# Model 3: full controls, additionally children, underemployment, sector
df_gee3 <- df_gee |>
  filter(!is.na(gender), !is.na(children), !is.na(underemployed), !is.na(sector))

fml3 <- as.formula(paste0(
  "y ~ T_t + D_t + post_trend + quarter",
  " + educ4 + children + gender + age + I(age^2)",
  " + underemployed + sector"
))

# Model 4: full controls + post-trend x covariate interactions.
# Tests whether the post-reform slope change differs by demographic / job-type cell.
fml4 <- as.formula(paste0(
  "y ~ T_t + D_t + post_trend + quarter",
  " + educ4 + children + gender + age + I(age^2)",
  " + underemployed + sector",
  " + post_trend:educ4 + post_trend:children + post_trend:gender",
  " + post_trend:age + post_trend:I(age^2)",
  " + post_trend:underemployed + post_trend:sector"
))

# Weighted logit + cluster-robust sandwich SEs at individual_id.
# (Equivalent to "independence-GEE" but without the geepack machinery; see
# fit_indiv_logit() in utils/its_helpers.R.)
res1 <- fit_indiv_logit(fml1, df_gee)
res2 <- fit_indiv_logit(fml2, df_gee2)
res3 <- fit_indiv_logit(fml3, df_gee3)
res4 <- fit_indiv_logit(fml4, df_gee3)  # same sample as Model 3

m1 <- res1$model; v1 <- res1$vcov
m2 <- res2$model; v2 <- res2$vcov
m3 <- res3$model; v3 <- res3$vcov
m4 <- res4$model; v4 <- res4$vcov

if (!is.null(m1)) cat(sprintf("   Model 1 — n=%s | converged = %s\n",
                              format(nrow(df_gee),  big.mark = ","), res1$converged))
if (!is.null(m2)) cat(sprintf("   Model 2 — n=%s | converged = %s\n",
                              format(nrow(df_gee2), big.mark = ","), res2$converged))
if (!is.null(m3)) cat(sprintf("   Model 3 — n=%s | converged = %s\n",
                              format(nrow(df_gee3), big.mark = ","), res3$converged))
if (!is.null(m4)) cat(sprintf("   Model 4 — n=%s | converged = %s (post_trend interactions)\n",
                              format(nrow(df_gee3), big.mark = ","), res4$converged))

# ======= 3. LaTeX coefficient table (modelsummary) =============================

cat("  [3/5] Writing coefficient table...\n")

models_list <- Filter(Negate(is.null),
                      list("(1) No controls"        = m1,
                           "(2) Demographics"       = m2,
                           "(3) Full controls"      = m3,
                           "(4) Full + interactions"= m4))
vcov_list <- Filter(Negate(is.null), list(v1, v2, v3, v4))
n_models  <- length(models_list)
n_indiv_per_model <- c(
  n_distinct(df_gee$individual_id),
  n_distinct(df_gee2$individual_id),
  n_distinct(df_gee3$individual_id),
  n_distinct(df_gee3$individual_id)  # Model 4 same sample as Model 3
)

# Helper: convert a 3- or 4-model {tabular} to a width-constrained {tabularx},
# fix the notes-row multicolumn span, and restore stripped backslashes.
postprocess_table <- function(ms_tex, n_models) {
  c_pattern <- strrep("c", n_models)
  X_cells   <- strrep(">{\\\\centering\\\\arraybackslash}X", n_models)
  notes_span <- as.character(n_models + 1L)

  ms_tex <- gsub(
    paste0("\\\\begin\\{tabular\\}(\\[t\\])?\\{l", c_pattern, "\\}"),
    paste0("\\\\begin{tabularx}{\\\\linewidth}{l", X_cells, "}"),
    ms_tex
  )
  ms_tex <- gsub("\\\\end\\{tabular\\}", "\\\\end{tabularx}", ms_tex)
  ms_tex <- gsub(
    paste0("(\\\\multicolumn\\{", notes_span, "\\}\\{)l(\\}\\{\\\\rule\\{0pt\\}\\{1em\\})"),
    "\\1p{\\\\linewidth}\\2", ms_tex
  )
  ms_tex <- gsub("(\\\\rule\\{0pt\\}\\{1em\\})footnotesize ",
                 "\\1\\\\footnotesize ", ms_tex)
  ms_tex <- gsub("\\$geq\\$",         "$\\\\geq$",     ms_tex)
  ms_tex <- gsub("individual_id",     "individual\\\\_id", ms_tex)
  sanitize_ms_tex(ms_tex)
}

if (length(models_list) > 0L) {
  coef_map_indiv <- c(
    "(Intercept)" = "Intercept",
    "T_t"         = "Time trend ($T_t$)",
    "D_t"         = "Post-reform ($D_t$)",
    "post_trend"  = "Post $\\times$ slope ($D_t \\cdot (T_t - T^*)$)"
  )

  shared_notes <- paste0(
    "\\footnotesize ",
    "Weighted logit with cluster-robust sandwich SEs on individual\\_id (sandwich::vcovCL, HC0); weights = extri (normalised to mean=1). ",
    "ITS: $T_t$ = quarter counter (1 = 2015-Q1); $D_t$ = post-reform dummy; $T^*=13$ (2018-Q1). ",
    "Seasonal controls (Q2--Q4) included in all models. ",
    "Model (2) adds education (4 groups), children, gender, age and age$^2$. ",
    "Model (3) further adds underemployment and sector. ",
    "Model (4) adds post\\_trend $\\times$ covariate interactions for every Model-(3) covariate. ",
    "Sample: acteu = 1, age $\\geq$ 15, classifiable employment type, 2015-Q1 to 2019-Q4. ",
    "$^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$."
  )

  # Headline table: only the ITS coefficients (key reform parameters)
  # Drop Model (4) from the headline display: the post-trend x covariate
  # interactions clutter the core results without being the headline focus
  # (they live in the "full" table below).
  headline_idx     <- seq_len(min(3L, length(models_list)))
  models_headline  <- models_list[headline_idx]
  vcov_headline    <- vcov_list[headline_idx]
  n_indiv_headline <- n_indiv_per_model[headline_idx]
  n_headline       <- length(models_headline)

  ms_tex_main <- tryCatch({
    as.character(modelsummary(
      models_headline,
      vcov      = vcov_headline,
      coef_map  = coef_map_indiv,
      coef_omit = "^quarter|^educ4|^children|^gender|^age|^underemployed|^sector|:",
      gof_map   = list(list(raw = "nobs", clean = "Observations", fmt = 0)),
      stars     = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
      output    = "latex",
      escape    = FALSE,
      title     = "Individual ITS (logit): Probability of being Wage + Independent",
      notes     = shared_notes
    ))
  }, error = function(e) {
    cat("   modelsummary (main) failed:", conditionMessage(e), "\n"); NULL
  })

  if (!is.null(ms_tex_main)) {
    ms_tex_main <- postprocess_table(ms_tex_main, n_headline)
    ms_tex_main <- insert_n_individuals(ms_tex_main, n_indiv_headline)
    out_tex <- file.path(output_dir, "table_its_indiv_logit.tex")
    cat(ms_tex_main, file = out_tex)
    cat(paste0("   Table: ", basename(out_tex), "\n"))
    write_standalone_tex(paste(ms_tex_main, collapse = "\n"),
                         sub("\\.tex$", "_standalone.tex", out_tex))
    compile_pdf("its_indiv_logit", output_dir, file_prefix = "table")
  }

  # Full table: all coefficients including covariates and interactions
  ms_tex_full <- tryCatch({
    as.character(modelsummary(
      models_list,
      vcov      = vcov_list,
      coef_omit = "^quarter",  # only hide seasonal dummies; show every other coefficient
      gof_map   = list(list(raw = "nobs", clean = "Observations", fmt = 0)),
      stars     = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
      output    = "latex",
      escape    = FALSE,
      title     = "Individual ITS (logit): Wage + Independent --- full coefficients",
      notes     = shared_notes
    ))
  }, error = function(e) {
    cat("   modelsummary (full) failed:", conditionMessage(e), "\n"); NULL
  })

  if (!is.null(ms_tex_full)) {
    ms_tex_full <- postprocess_table(ms_tex_full, n_models)
    ms_tex_full <- insert_n_individuals(ms_tex_full, n_indiv_per_model)
    out_tex_full <- file.path(output_dir, "table_its_indiv_logit_full.tex")
    cat(ms_tex_full, file = out_tex_full)
    cat(paste0("   Table: ", basename(out_tex_full), "\n"))
    write_standalone_tex(paste(ms_tex_full, collapse = "\n"),
                         sub("\\.tex$", "_standalone.tex", out_tex_full),
                         orientation = "portrait_compact")
    compile_pdf("its_indiv_logit_full", output_dir, file_prefix = "table")
  }
}

# ======= 4. Average Marginal Effects ===========================================

cat("  [4/5] Computing AMEs...\n")

ame_vars <- c("T_t", "D_t", "post_trend")

ame1 <- if (!is.null(m1)) tryCatch(
  avg_slopes(m1, variables = ame_vars, vcov = v1, nthreads = n_cores),
  error = function(e) { cat("   avg_slopes Model 1 failed:", conditionMessage(e), "\n"); NULL }
) else NULL

ame2 <- if (!is.null(m2)) tryCatch(
  avg_slopes(m2, variables = ame_vars, vcov = v2, nthreads = n_cores),
  error = function(e) { cat("   avg_slopes Model 2 failed:", conditionMessage(e), "\n"); NULL }
) else NULL

ame3 <- if (!is.null(m3)) tryCatch(
  avg_slopes(m3, variables = ame_vars, vcov = v3, nthreads = n_cores),
  error = function(e) { cat("   avg_slopes Model 3 failed:", conditionMessage(e), "\n"); NULL }
) else NULL

ame4 <- if (!is.null(m4)) tryCatch(
  avg_slopes(m4, variables = ame_vars, vcov = v4, nthreads = n_cores),
  error = function(e) { cat("   avg_slopes Model 4 failed:", conditionMessage(e), "\n"); NULL }
) else NULL

if (!is.null(ame1)) { cat("\n  AME — Model 1 (log-odds → probability scale):\n"); print(summary(ame1)) }
if (!is.null(ame2)) { cat("\n  AME — Model 2:\n"); print(summary(ame2)) }
if (!is.null(ame3)) { cat("\n  AME — Model 3:\n"); print(summary(ame3)) }
if (!is.null(ame4)) { cat("\n  AME — Model 4 (with post_trend interactions):\n"); print(summary(ame4)) }

# Companion AME table (probability scale, percentage points)
cat("\n  Writing companion AME table (pp scale)...\n")
ame_models_info <- list(
  "(1) No controls"   = list(model = m1, vcov = v1,
                             n = if (!is.null(m1)) nrow(df_gee)  else NA_integer_,
                             n_indiv = n_indiv_per_model[1]),
  "(2) Demographics"  = list(model = m2, vcov = v2,
                             n = if (!is.null(m2)) nrow(df_gee2) else NA_integer_,
                             n_indiv = n_indiv_per_model[2]),
  "(3) Full controls" = list(model = m3, vcov = v3,
                             n = if (!is.null(m3)) nrow(df_gee3) else NA_integer_,
                             n_indiv = n_indiv_per_model[3])
)
ame_models_info <- Filter(function(x) !is.null(x$model), ame_models_info)
write_ame_table_logit(ame_models_info, slug = "wi",
                      output_dir = output_dir,
                      target_label = "Wage + Independent",
                      n_cores = n_cores)

# ======= 5. Predicted vs observed quarterly proportions plot ===================

cat("\n  [5/5] Building predictions plot...\n")

# Observed quarterly proportions (weighted by extri)
obs_q <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
         !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
         date >= win_start, date <= win_end, !is.na(extri)) |>
  mutate(y_obs = as.integer(!is.na(indep_type) & indep_type == "Wage + Independent")) |>
  group_by(date) |>
  summarise(obs_pct = weighted.mean(y_obs, extri, na.rm = TRUE) * 100,
            .groups = "drop")

# Model-predicted probabilities averaged per quarter
pred_rows <- list()

if (!is.null(m1)) {
  pred_rows[["(1) No controls"]] <- df_gee |>
    mutate(pred = predict(m1, type = "response")) |>
    group_by(date) |>
    summarise(pred_pct = mean(pred, na.rm = TRUE) * 100,
              model = "(1) No controls", .groups = "drop")
}
if (!is.null(m2)) {
  pred_rows[["(2) Demographics"]] <- df_gee2 |>
    mutate(pred = predict(m2, type = "response")) |>
    group_by(date) |>
    summarise(pred_pct = mean(pred, na.rm = TRUE) * 100,
              model = "(2) Demographics", .groups = "drop")
}
if (!is.null(m3)) {
  pred_rows[["(3) Full controls"]] <- df_gee3 |>
    mutate(pred = predict(m3, type = "response")) |>
    group_by(date) |>
    summarise(pred_pct = mean(pred, na.rm = TRUE) * 100,
              model = "(3) Full controls", .groups = "drop")
}

pred_df <- if (length(pred_rows) > 0L) bind_rows(pred_rows) else NULL

p_indiv <- ggplot(obs_q, aes(x = date)) +
  geom_point(aes(y = obs_pct), color = "#555555",
             size = 2, alpha = 0.8) +
  geom_line(aes(y = obs_pct), color = "#555555",
            linewidth = 0.7) +
  {if (!is.null(pred_df))
    geom_line(data = pred_df,
              aes(y = pred_pct, color = model, linetype = model),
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
    title    = "Individual ITS (logit) \u2014 Wage + Independent probability",
    subtitle = "Quarterly observed proportions vs model-predicted probabilities",
    x        = "Year",
    y        = "Share Wage + Independent (%)",
    color    = NULL, linetype = NULL,
    caption  = paste0(
      "Grey: observed quarterly weighted proportions (extri). ",
      "Coloured lines: mean predicted probability from weighted logit.\n",
      "Estimator: glm (binomial logit), cluster-robust sandwich SEs on individual_id. ",
      "Window: 2015-Q1 to 2019-Q4.\n",
      "Sample: acteu = 1, age \u226515. Reform: 2018-Q1 (dotted line)."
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

out_g <- file.path(output_dir, "graph_its_indiv_logit_predictions.png")
ggsave(out_g, plot = p_indiv, width = 12, height = 6, dpi = 300)
cat(paste0("   Graph: ", basename(out_g), "\n"))

cat("\n========================================\n")
cat("Individual ITS logit (Wage + Independent) \u2014 completed!\n")
cat(paste0("  Coefficient table : table_its_gee_logit.tex\n"))
cat(paste0("  Predictions plot  : graph_its_gee_logit_predictions.png\n"))
cat("========================================\n")


# === GEE ITS vs Temporal RDD: Wage + Independent =============================
# Outcome   : y = 1 if indep_type == "Wage + Independent", 0 otherwise
# Estimators:
#   A) GEE logit (geepack::geeglm), independence corstr, same as
#      its_gee_logit_wage_independent.R
#   B) Temporal RDD logit (glm + clustered SEs via sandwich::vcovCL)
#      Running variable: R_t = T_t − T* (centred at cutoff; = 0 at 2018-Q1)
#      Model: y ~ R_t + D_t + R_t:D_t + controls
#        R_t      = pre-reform slope (quarters from cutoff)
#        D_t      = level discontinuity at reform (RDD estimate)
#        R_t:D_t  = post-reform slope change
# Note: GEE independence = logit + cluster-robust SEs, so point estimates
#       should be very close; the RDD re-centres time at the cutoff so D_t
#       is directly the jump estimate rather than an average post effect.
# Window   : 2016-Q1 to 2019-Q4 | Reform: 2018-Q1
# Filter   : acteu %in% ACTEU_FILTER, age >= 15, age < 65, !is.na(indep_type)
# Outputs  :
#   table_gee_vs_rdd_wi.tex / _standalone.tex
#   graph_gee_vs_rdd_wi_predictions.png
# =============================================================================

cat("Starting GEE ITS vs Temporal RDD: Wage + Independent...\n")

n_cores <- max(1L, detectCores() - 1L)
options(modelsummary_factory_latex = "kableExtra")

source(file.path(script_dir, "utils", "latex_helpers.R"))

# =============================================================================
# 0. Config
# =============================================================================

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")
T_star      <- 9L   # 2018-Q1 is quarter 9 from 2016-Q1

# =============================================================================
# 1. Build individual-level panel (shared by both estimators)
# =============================================================================

cat("  [1/5] Building panel...\n")

df_base <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
    !is.na(extri),
    date >= win_start, date <= win_end
  ) |>
  mutate(
    # Outcome
    y = as.integer(!is.na(indep_type) & indep_type == "Wage + Independent"),

    # ITS time variables (GEE spec)
    T_t        = (year(date) - year(win_start)) * 4L +
                  quarter(date) - quarter(win_start) + 1L,
    D_t        = as.integer(date >= reform_date),
    post_trend = (T_t - T_star) * D_t,

    # RDD time variable: centred at cutoff
    # R_t = 0 at 2018-Q1; negative pre-reform, non-negative post-reform
    R_t        = T_t - T_star,

    # Quarter FE
    quarter = factor(trimester, levels = 1:4),

    # Controls (identical to GEE script)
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

cat(sprintf("   Obs: %s | Individuals: %s | y=1 (W+I): %.3f%%\n",
            format(nrow(df_base), big.mark = ","),
            format(n_distinct(df_base$individual_id), big.mark = ","),
            100 * mean(df_base$y)))

# =============================================================================
# 2. GEE models  (ITS parametrisation: T_t, D_t, post_trend)
# =============================================================================

cat("  [2/5] Fitting GEE ITS models...\n")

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
    cat(sprintf("   GEE %s — n=%s | converged=%s\n",
                nm, format(nrow(obj$data), big.mark = ","),
                obj$geese$error == 0))
}

# =============================================================================
# 3. Temporal RDD logit models  (R_t, D_t, R_t:D_t)
# =============================================================================

cat("  [3/5] Fitting temporal RDD logit models...\n")

# Standard glm logit; clustered SEs via sandwich::vcovCL applied in modelsummary.
# Point estimates identical to GEE independence; only SE calculation differs
# (vcovCL uses HC-type sandwich, GEE uses the geese sandwich — very close in practice).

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
    cat(sprintf("   RDD %s — n=%s | converged=%s\n",
                nm, format(nrow(obj$data), big.mark = ","),
                obj$converged))
}

# =============================================================================
# 4. Comparison coefficient table
# =============================================================================

cat("  [4/5] Writing comparison table...\n")

# vcov function for RDD models: cluster on individual_id
vcov_cl <- function(x) vcovCL(x, cluster = df_base[["individual_id"]])
vcov_cl2 <- function(x) vcovCL(x, cluster = df_base2[["individual_id"]])
vcov_cl3 <- function(x) vcovCL(x, cluster = df_base3[["individual_id"]])

vcov_list <- list(
  "(1) GEE"        = if (!is.null(gee1)) NULL else NULL,   # GEE carries its own sandwich SEs
  "(2) GEE"        = NULL,
  "(3) GEE"        = NULL,
  "(1) RDD"        = if (!is.null(rdd1)) vcov_cl  else NULL,
  "(2) RDD"        = if (!is.null(rdd2)) vcov_cl2 else NULL,
  "(3) RDD"        = if (!is.null(rdd3)) vcov_cl3 else NULL
)

models_gee <- Filter(Negate(is.null),
                     list("(1) GEE" = gee1, "(2) GEE" = gee2, "(3) GEE" = gee3))
models_rdd <- Filter(Negate(is.null),
                     list("(1) RDD" = rdd1, "(2) RDD" = rdd2, "(3) RDD" = rdd3))
all_models <- c(models_gee, models_rdd)

# Align GEE and RDD coefficients under shared display names.
# GEE uses (T_t, D_t, post_trend); RDD uses (R_t, D_t, R_t:D_t).
# T_t and R_t differ only by a constant shift: pre-reform slope is the same parameter.
# post_trend and R_t:D_t are identical up to the centering of the running variable.
coef_map_cmp <- c(
  "(Intercept)"  = "Intercept",
  "T_t"          = "Pre-reform slope ($T_t$ / $R_t$)",
  "R_t"          = "Pre-reform slope ($T_t$ / $R_t$)",
  "D_t"          = "Level shift at reform ($D_t$)",
  "post_trend"   = "Post-reform slope change",
  "R_t:D_t"      = "Post-reform slope change"
)

vcov_fn_list <- lapply(names(all_models), function(nm) {
  if (grepl("GEE", nm)) return(NULL)   # GEE: use model's own sandwich SEs
  data_nm <- switch(sub("\\(\\d\\) RDD", "", nm),
    " " = df_base, "2" = df_base2, "3" = df_base3, df_base)
  # pick correct cluster vector by model number
  mod_n <- as.integer(regmatches(nm, regexpr("\\d", nm)))
  cl_df <- switch(mod_n, df_base, df_base2, df_base3)
  function(x) vcovCL(x, cluster = cl_df[["individual_id"]])
})
names(vcov_fn_list) <- names(all_models)

# Build vcov list with NULLs for GEE (uses own sandwich) and functions for RDD
vcov_arg <- lapply(names(all_models), function(nm) {
  if (grepl("GEE", nm)) return(NULL)
  mod_n <- as.integer(regmatches(nm, regexpr("\\d", nm)))
  cl_df <- list(df_base, df_base2, df_base3)[[mod_n]]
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
      title     = "GEE ITS vs Temporal RDD — Wage + Independent",
      notes     = paste0(
        "\\footnotesize ",
        "GEE: geepack::geeglm, independence working correlation, cluster-robust sandwich SEs on individual\\_id, weighted by extri. ",
        "RDD: glm logit, clustered SEs (sandwich::vcovCL on individual\\_id), same weights. ",
        "GEE time: $T_t$ = quarter counter from 2016-Q1; RDD time: $R_t = T_t - T^*$ centred at 2018-Q1. ",
        "$D_t$ = post-reform dummy (1 if date $\\geq$ 2018-Q1). ",
        "Post-reform slope change: $D_t \\cdot (T_t - T^*)$ (GEE) $\\equiv$ $R_t \\cdot D_t$ (RDD). ",
        "Seasonal controls (Q2--Q4) included but not shown. ",
        "Controls: (2) education, children, gender, age$^2$; (3) adds underemployment, sector. ",
        "Sample: acteu = 1, age 15--64, 2016-Q1 to 2019-Q4.",
        "$^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$."
      )
    ))
  }, error = function(e) {
    cat("   modelsummary failed:", conditionMessage(e), "\n"); NULL
  })

  if (!is.null(ms_tex)) {
    # Fix tabularx layout (same patch as GEE script)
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

    out_tex <- file.path(output_dir, "table_gee_vs_rdd_wi.tex")
    cat(ms_tex, file = out_tex)
    cat(paste0("   Table: ", basename(out_tex), "\n"))
    write_standalone_tex(paste(ms_tex, collapse = "\n"),
                         sub("\\.tex$", "_standalone.tex", out_tex))
    compile_pdf("gee_vs_rdd_wi", output_dir, file_prefix = "table")
  }
}

# =============================================================================
# 5. Predictions plot: observed vs GEE vs RDD (Model 3 where available)
# =============================================================================

cat("  [5/5] Building predictions plot...\n")

obs_q <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
         !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
         date >= win_start, date <= win_end, !is.na(extri)) |>
  mutate(y_obs = as.integer(!is.na(indep_type) & indep_type == "Wage + Independent")) |>
  group_by(date) |>
  summarise(obs_pct = weighted.mean(y_obs, extri, na.rm = TRUE) * 100,
            .groups = "drop")

pred_rows <- list()

# GEE predictions (prefer Model 3, fallback to 2 then 1)
gee_pred_model <- Filter(Negate(is.null), list(
  list(obj = gee3, df = df_base3, lbl = "GEE ITS (3) Full controls"),
  list(obj = gee2, df = df_base2, lbl = "GEE ITS (2) Demographics"),
  list(obj = gee1, df = df_base,  lbl = "GEE ITS (1) No controls")
))
if (length(gee_pred_model) > 0L) {
  gm <- gee_pred_model[[1L]]
  pred_rows[["GEE ITS"]] <- gm$df |>
    mutate(pred = predict(gm$obj, type = "response")) |>
    group_by(date) |>
    summarise(pred_pct = mean(pred, na.rm = TRUE) * 100,
              model = gm$lbl, .groups = "drop")
}

# RDD predictions (prefer Model 3, fallback)
rdd_pred_model <- Filter(Negate(is.null), list(
  list(obj = rdd3, df = df_base3, lbl = "Temporal RDD (3) Full controls"),
  list(obj = rdd2, df = df_base2, lbl = "Temporal RDD (2) Demographics"),
  list(obj = rdd1, df = df_base,  lbl = "Temporal RDD (1) No controls")
))
if (length(rdd_pred_model) > 0L) {
  rm_obj <- rdd_pred_model[[1L]]
  pred_rows[["RDD"]] <- rm_obj$df |>
    mutate(pred = predict(rm_obj$obj, type = "response")) |>
    group_by(date) |>
    summarise(pred_pct = mean(pred, na.rm = TRUE) * 100,
              model = rm_obj$lbl, .groups = "drop")
}

pred_df <- if (length(pred_rows) > 0L) bind_rows(pred_rows) else NULL

model_colors    <- c("GEE ITS"      = "#377EB8",
                     "Temporal RDD" = "#E41A1C")
model_linetypes <- c("GEE ITS"      = "solid",
                     "Temporal RDD" = "dashed")

p_cmp <- ggplot(obs_q, aes(x = date)) +
  geom_point(aes(y = obs_pct), color = "#555555", size = 2, alpha = 0.8) +
  geom_line(aes(y = obs_pct), color = "#555555", linewidth = 0.7) +
  {if (!is.null(pred_df))
    geom_line(
      data = pred_df,
      aes(y = pred_pct, color = model, linetype = model),
      linewidth = 1.0
    )
  } +
  scale_color_manual(values = setNames(
    c("#377EB8", "#E41A1C"),
    unique(pred_df$model)
  )) +
  scale_linetype_manual(values = setNames(
    c("solid", "dashed"),
    unique(pred_df$model)
  )) +
  geom_vline(xintercept = reform_date, linetype = "dotted",
             color = "black", linewidth = 0.8) +
  annotate("text", x = reform_date, y = Inf,
           label = "2018-Q1", hjust = -0.07, vjust = 1.6,
           size = 3.1, fontface = "italic") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "GEE ITS vs Temporal RDD \u2014 Wage + Independent probability",
    subtitle = "Quarterly observed proportions vs model-predicted probabilities (full controls)",
    x        = "Year", y = "Share Wage + Independent (%)",
    color = NULL, linetype = NULL,
    caption  = paste0(
      "Grey: observed quarterly weighted proportions (extri). ",
      "Blue: GEE logit ITS (independence corstr, sandwich SEs). ",
      "Red dashed: Temporal RDD logit (vcovCL clustered SEs).\n",
      "Both use full controls (Model 3). Window: 2016-Q1 to 2019-Q4. ",
      "Sample: acteu = 1, age 15\u201364. Reform: 2018-Q1 (dotted)."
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

out_g <- file.path(output_dir, "graph_gee_vs_rdd_wi_predictions.png")
ggsave(out_g, plot = p_cmp, width = 12, height = 6, dpi = 300)
cat(paste0("   Graph: ", basename(out_g), "\n"))

cat("\n========================================\n")
cat("GEE ITS vs Temporal RDD (Wage + Independent) \u2014 completed!\n")
cat(paste0("  Coefficient table : table_gee_vs_rdd_wi.tex\n"))
cat(paste0("  Predictions plot  : graph_gee_vs_rdd_wi_predictions.png\n"))
cat("========================================\n")

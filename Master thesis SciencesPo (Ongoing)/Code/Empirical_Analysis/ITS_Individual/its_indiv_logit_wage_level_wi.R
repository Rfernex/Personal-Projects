
# === ITS GEE Logit: Wage + Independent probability — wage-level extension ======
# Extension of its_gee_logit_wage_independent.R that restricts the panel to PRIMARY
# WAGE WORKERS with valid gross salary (stc==3, salmee_gross valid) and adds
# log(salmee_gross) as a covariate in Model 3.
#
# Research question: does the primary wage level predict W+I status, and does
# the reform effect persist after controlling for wage level?
#
# Outcome   : y = 1 if indep_type == "Wage + Independent", 0 otherwise
# Sample    : acteu %in% ACTEU_FILTER, age>=15, stc==3, salmee_gross>0 and <9,999,998
#             (all primary wage workers with valid reported income)
# Model     : GEE logit (geepack::geeglm), independence working correlation,
#             cluster-robust sandwich SEs on individual_id
# ITS time  : T_t  — quarter counter (1 = 2016-Q1)
#             D_t  — post-reform dummy (1 if date >= 2018-Q1)
#             post_trend = (T_t - T*) * D_t,  T* = 9 (2018-Q1)
# Window    : 2016-Q1 to 2019-Q4 | Reform: 2018-Q1
# Model 1   : y ~ T_t + D_t + post_trend + quarter
# Model 2   : + educ4 + children + gender + age + I(age^2)
# Model 3   : + underemployed + sector + log(salmee_gross)
# Outputs   :
#   table_its_gee_logit_wage_level_wi.tex / _standalone.tex
#   graph_its_gee_logit_wage_level_wi_predictions.png
# Note      : df_arrow, script_dir, output_dir provided by main_parquet_parallel.R
#             salmee_gross must be pre-computed (main_parquet_parallel.R lines 229-234)
# =============================================================================

cat("Starting ITS GEE Logit (wage-level extension): Wage + Independent probability...\n")

n_cores <- max(1L, detectCores() - 1L)
cat(sprintf("  Using %d cores for parallelised steps.\n", n_cores))

options(modelsummary_factory_latex = "kableExtra")

source(file.path(script_dir, "utils", "latex_helpers.R"))

# =============================================================================
# 0. Config
# =============================================================================

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")
T_star      <- 9L   # 2018-Q1 is quarter 9 since 2016-Q1

# =============================================================================
# 1. Build panel: primary wage workers with valid salmee_gross
# =============================================================================

cat("  [1/5] Building panel...\n")

df_gee <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    stc == 3L,                                  # primary wage workers only
    !is.na(salmee_gross),                       # valid income declared
    salmee_gross > 0,
    salmee_gross < 9999998,
    !is.na(extri),
    date >= win_start, date <= win_end
  ) |>
  mutate(
    # --- Outcome: 1 if W+I, 0 for all other wage workers ---
    y = as.integer(!is.na(indep_type) & indep_type == "Wage + Independent"),

    # --- ITS time variables ---
    T_t        = (year(date) - year(win_start)) * 4L +
                  quarter(date) - quarter(win_start) + 1L,
    D_t        = as.integer(date >= reform_date),
    post_trend = (T_t - T_star) * D_t,

    quarter = factor(trimester, levels = 1:4),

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

    w_raw      = as.numeric(extri),
    cluster_id = as.integer(factor(individual_id))
  ) |>
  arrange(cluster_id, date) |>
  mutate(w = w_raw / mean(w_raw, na.rm = TRUE))

cat(sprintf("   Obs: %s | Individuals: %s | y=1 (W+I): %.3f%%\n",
            format(nrow(df_gee), big.mark = ","),
            format(n_distinct(df_gee$individual_id), big.mark = ","),
            100 * mean(df_gee$y, na.rm = TRUE)))

cat(sprintf("   salmee_gross: median = \u20ac%.0f/mo. | mean = \u20ac%.0f/mo.\n",
            median(df_gee$salmee_gross, na.rm = TRUE),
            mean(df_gee$salmee_gross, na.rm = TRUE)))

# =============================================================================
# 2. GEE estimation
# =============================================================================

cat("  [2/5] Fitting GEE models...\n")

fml1 <- as.formula("y ~ T_t + D_t + post_trend + quarter")

df_gee2 <- df_gee |> filter(!is.na(gender), !is.na(children))

fml2 <- as.formula(
  "y ~ T_t + D_t + post_trend + quarter + educ4 + children + gender + age + I(age^2)"
)

df_gee3 <- df_gee |>
  filter(!is.na(gender), !is.na(children), !is.na(underemployed), !is.na(sector))

fml3 <- as.formula(paste0(
  "y ~ T_t + D_t + post_trend + quarter",
  " + educ4 + children + gender + age + I(age^2)",
  " + underemployed + sector + log(salmee_gross)"
))

gee1 <- tryCatch(
  geeglm(fml1, family = binomial("logit"),
         data = df_gee, id = cluster_id, weights = w, corstr = "independence"),
  error = function(e) { cat("   geeglm Model 1 failed:", conditionMessage(e), "\n"); NULL }
)

gee2 <- tryCatch(
  geeglm(fml2, family = binomial("logit"),
         data = df_gee2, id = cluster_id, weights = w, corstr = "independence"),
  error = function(e) { cat("   geeglm Model 2 failed:", conditionMessage(e), "\n"); NULL }
)

gee3 <- tryCatch(
  geeglm(fml3, family = binomial("logit"),
         data = df_gee3, id = cluster_id, weights = w, corstr = "independence"),
  error = function(e) { cat("   geeglm Model 3 failed:", conditionMessage(e), "\n"); NULL }
)

if (!is.null(gee1)) cat(sprintf("   Model 1 \u2014 n=%s | converged=%s\n",
  format(nrow(df_gee),  big.mark = ","), gee1$geese$error == 0))
if (!is.null(gee2)) cat(sprintf("   Model 2 \u2014 n=%s | converged=%s\n",
  format(nrow(df_gee2), big.mark = ","), gee2$geese$error == 0))
if (!is.null(gee3)) cat(sprintf("   Model 3 \u2014 n=%s | converged=%s\n",
  format(nrow(df_gee3), big.mark = ","), gee3$geese$error == 0))

# =============================================================================
# 3. LaTeX coefficient table (modelsummary) — show log(salmee_gross) explicitly
# =============================================================================

cat("  [3/5] Writing coefficient table...\n")

models_list <- Filter(Negate(is.null),
                      list("(1) No controls"   = gee1,
                           "(2) Demographics"  = gee2,
                           "(3) Full controls" = gee3))

if (length(models_list) > 0L) {
  coef_map_gee <- c(
    "(Intercept)"       = "Intercept",
    "T_t"               = "Time trend ($T_t$)",
    "D_t"               = "Post-reform ($D_t$)",
    "post_trend"        = "Post $\\times$ slope ($D_t \\cdot (T_t - T^*)$)",
    "log(salmee_gross)" = "Log gross salary ($\\log s_{mt}$)"
  )

  ms_tex <- tryCatch({
    as.character(modelsummary(
      models_list,
      coef_map  = coef_map_gee,
      coef_omit = "^quarter|^educ4|^children|^gender|^age|^underemployed|^sector",
      gof_map   = list(list(raw = "nobs", clean = "Observations", fmt = 0)),
      stars     = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
      output    = "latex",
      escape    = FALSE,
      title     = "ITS GEE Logit: Wage + Independent probability (wage-level extension)",
      notes     = paste0(
        "\\footnotesize ",
        "GEE logit (geepack), independence working correlation, cluster-robust sandwich SEs on individual\\_id, weighted by extri (normalized to mean=1). ",
        "ITS: $T_t$ = quarter counter (1 = 2016-Q1); $D_t$ = post-reform dummy; $T^*=9$ (2018-Q1). ",
        "Seasonal controls (Q2--Q4) included but not shown. ",
        "Model (2) adds education, children, gender, age$^2$. ",
        "Model (3) further adds underemployment, sector, and $\\log$ gross monthly salary (salmee\\_gross). ",
        "Sample restricted to stc = 3 (primary wage workers) with valid reported salary income. ",
        "$^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$."
      )
    ))
  }, error = function(e) { cat("   modelsummary failed:", conditionMessage(e), "\n"); NULL })

  if (!is.null(ms_tex)) {
    ms_tex <- gsub(
      "\\\\begin\\{tabular\\}(\\[t\\])?\\{lccc\\}",
      "\\\\begin{tabularx}{\\\\linewidth}{l>{\\\\centering\\\\arraybackslash}X>{\\\\centering\\\\arraybackslash}X>{\\\\centering\\\\arraybackslash}X}",
      ms_tex
    )
    ms_tex <- gsub("\\\\end\\{tabular\\}", "\\\\end{tabularx}", ms_tex)
    ms_tex <- gsub(
      "(\\\\multicolumn\\{4\\}\\{)l(\\}\\{\\\\rule\\{0pt\\}\\{1em\\})",
      "\\1p{\\\\linewidth}\\2", ms_tex
    )
    ms_tex <- gsub("(\\\\rule\\{0pt\\}\\{1em\\})footnotesize ",
                   "\\1\\\\footnotesize ", ms_tex)
    ms_tex <- gsub("\\$geq\\$",       "$\\\\geq$",         ms_tex)
    ms_tex <- gsub("individual_id",   "individual\\\\_id", ms_tex)
    ms_tex <- gsub("salmee_gross",    "salmee\\\\_gross",  ms_tex)
    ms_tex <- gsub("indep_type",      "indep\\\\_type",    ms_tex)
    ms_tex <- sanitize_ms_tex(ms_tex)

    out_tex <- file.path(output_dir, "table_its_gee_logit_wage_level_wi.tex")
    cat(ms_tex, file = out_tex)
    cat(paste0("   Table: ", basename(out_tex), "\n"))
    write_standalone_tex(paste(ms_tex, collapse = "\n"),
                         sub("\\.tex$", "_standalone.tex", out_tex))
    compile_pdf("its_gee_logit_wage_level_wi", output_dir, file_prefix = "table")
  }
}

# =============================================================================
# 4. Average Marginal Effects
# =============================================================================

cat("  [4/5] Computing AMEs...\n")

ame_vars <- c("T_t", "D_t", "post_trend")

ame3 <- if (!is.null(gee3)) tryCatch(
  avg_slopes(gee3, variables = ame_vars, nthreads = n_cores),
  error = function(e) { cat("   avg_slopes Model 3 failed:", conditionMessage(e), "\n"); NULL }
) else NULL

if (!is.null(ame3)) { cat("\n  AME \u2014 Model 3 (probability scale):\n"); print(summary(ame3)) }

# =============================================================================
# 5. Predicted vs observed quarterly proportions plot
# =============================================================================

cat("\n  [5/5] Building predictions plot...\n")

obs_q <- df_gee |>
  group_by(date) |>
  summarise(obs_pct = weighted.mean(y, w_raw, na.rm = TRUE) * 100,
            .groups = "drop")

pred_rows <- list()
if (!is.null(gee1)) {
  pred_rows[["(1) No controls"]] <- df_gee |>
    mutate(pred = predict(gee1, type = "response")) |>
    group_by(date) |>
    summarise(pred_pct = mean(pred, na.rm = TRUE) * 100,
              model = "(1) No controls", .groups = "drop")
}
if (!is.null(gee2)) {
  pred_rows[["(2) Demographics"]] <- df_gee2 |>
    mutate(pred = predict(gee2, type = "response")) |>
    group_by(date) |>
    summarise(pred_pct = mean(pred, na.rm = TRUE) * 100,
              model = "(2) Demographics", .groups = "drop")
}
if (!is.null(gee3)) {
  pred_rows[["(3) Full controls"]] <- df_gee3 |>
    mutate(pred = predict(gee3, type = "response")) |>
    group_by(date) |>
    summarise(pred_pct = mean(pred, na.rm = TRUE) * 100,
              model = "(3) Full controls", .groups = "drop")
}

pred_df <- if (length(pred_rows) > 0L) bind_rows(pred_rows) else NULL

p_gee <- ggplot(obs_q, aes(x = date)) +
  geom_point(aes(y = obs_pct), color = "#555555", size = 2, alpha = 0.8) +
  geom_line(aes(y = obs_pct), color = "#555555", linewidth = 0.7) +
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
    title    = "ITS GEE Logit \u2014 Wage + Independent (wage-level extension)",
    subtitle = "Observed vs predicted among primary wage workers with valid salary",
    x        = "Year",
    y        = "Share Wage + Independent (%)",
    color    = NULL, linetype = NULL,
    caption  = paste0(
      "Grey: observed quarterly weighted proportions (extri). ",
      "Coloured lines: mean predicted probability from GEE logit.\n",
      "Estimator: geepack::geeglm, independence, clustered on individual_id. ",
      "Sample: stc = 3, valid salmee_gross. Model 3 includes log(salmee_gross)."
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

out_g <- file.path(output_dir, "graph_its_gee_logit_wage_level_wi_predictions.png")
ggsave(out_g, plot = p_gee, width = 12, height = 6, dpi = 300)
cat(paste0("   Graph: ", basename(out_g), "\n"))

cat("\n========================================\n")
cat("ITS GEE Logit (W+I wage-level extension) \u2014 completed!\n")
cat(paste0("  Table : table_its_gee_logit_wage_level_wi.tex\n"))
cat(paste0("  Graph : graph_its_gee_logit_wage_level_wi_predictions.png\n"))
cat("========================================\n")

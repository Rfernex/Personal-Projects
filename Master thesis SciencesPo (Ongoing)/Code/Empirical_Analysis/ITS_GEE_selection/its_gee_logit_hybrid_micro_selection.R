# === ITS GEE Logit: Micro-regime selection among WSE workers ==================
#
# Research question:
#   Among all Wage + Independent workers (indep_type == "Wage + Independent"),
#   did the 2018 reform increase the probability of choosing the micro-entrepreneur
#   regime (Wage + Micro) vs the traditional independent regime?
#
# Outcome   : y = 1 if micro_type == "Wage + Micro", 0 otherwise
# Sample    : indep_type == "Wage + Independent" — all WSE workers (indep_type classification)
# Model     : GEE logit (geepack::geeglm), independence working correlation,
#             cluster-robust sandwich SEs on individual_id
# ITS time  : T_t  — quarter counter (1 = 2016-Q1)
#             D_t  — post-reform dummy (1 if date ≥ 2018-Q1)
#             post_trend = (T_t − T*) × D_t,  T* = 9 (2018-Q1)
# Window    : 2016-Q1 to 2019-Q4 | Reform: 2018-Q1
# Models    :
#   Model 1 : y ~ T_t + D_t + post_trend + quarter
#   Model 2 : + educ4 + children + gender + age + I(age^2)
#   Model 3 : + educ4 + children + gender + age + I(age^2) + underemployed + sector
# Output    : Output/ITS_hybrid_micro_selection/
# =============================================================================

cat("Starting ITS GEE Logit: hybrid micro selection (WSE regime choice)...\n")

n_cores <- max(1L, detectCores() - 1L)
cat(sprintf("  Using %d cores for parallelised steps.\n", n_cores))

options(modelsummary_factory_latex = "kableExtra")
source(file.path(script_dir, "utils", "latex_helpers.R"))

# Override output_dir to the hybrid micro selection folder
out_dir <- file.path(base_output_dir, "ITS_hybrid_micro_selection")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# =============================================================================
# 0. Config
# =============================================================================

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")
T_star      <- 9L   # 2018-Q1 is quarter 9 since 2016-Q1

# =============================================================================
# 1. Build individual-level panel
# =============================================================================

cat("  [1/5] Building panel (all Wage + Independent workers via indep_type)...\n")

df_gee <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    !is.na(indep_type),
    indep_type == "Wage + Independent",   # all WSE workers (indep_type denom)
    !is.na(extri),
    date >= win_start, date <= win_end
  ) |>
  mutate(
    # --- Outcome: 1 = Wage + Micro, 0 = traditional Wage + Independent ---
    y = as.integer(!is.na(micro_type) & micro_type == "Wage + Micro"),

    # --- ITS time variables ---
    T_t        = (year(date) - year(win_start)) * 4L +
                  quarter(date) - quarter(win_start) + 1L,
    D_t        = as.integer(date >= reform_date),
    post_trend = (T_t - T_star) * D_t,

    # --- Quarter FE (Q1 = baseline) ---
    quarter = factor(trimester, levels = 1:4),

    # --- Education: 4 groups ---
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

    children   = as.integer(pmin(nbenfind, 4L)),
    gender     = factor(sexe, levels = c(1L, 2L), labels = c("Male", "Female")),

    underemployed = factor(
      if_else(!is.na(sousempl) & sousempl %in% c(1L, 2L, 3L), "Yes", "No"),
      levels = c("No", "Yes")
    ),

    # Sector of PRIMARY job (relevant for WSE since primary = wage)
    sector = factor(case_when(
      nafg010n == "AZ"                          ~ "Agriculture",
      nafg010n %in% c("BE", "FZ")              ~ "Industry & Construction",
      nafg010n == "GI"                          ~ "Trade/transport/hospitality",
      nafg010n %in% c("JZ", "KZ", "LZ", "MN") ~ "Business services & finance",
      nafg010n %in% c("OQ", "RU")              ~ "Public/social/other",
      TRUE                                      ~ NA_character_
    ), levels = c(
      "Agriculture", "Industry & Construction", "Trade/transport/hospitality",
      "Business services & finance", "Public/social/other"
    )),

    w_raw      = as.numeric(extri),
    cluster_id = as.integer(factor(individual_id))
  ) |>
  arrange(cluster_id, date) |>
  mutate(w = w_raw / mean(w_raw, na.rm = TRUE))

cat(sprintf("   Obs: %s | Individuals: %s | y=1 (Wage+Micro among all W+I): %.2f%%\n",
            format(nrow(df_gee), big.mark = ","),
            format(n_distinct(df_gee$individual_id), big.mark = ","),
            100 * mean(df_gee$y, na.rm = TRUE)))

# =============================================================================
# 2. GEE estimation
# =============================================================================

cat("  [2/5] Fitting GEE models...\n")

fml1 <- as.formula("y ~ T_t + D_t + post_trend + quarter")

df_gee2 <- df_gee |> filter(!is.na(gender))
fml2    <- as.formula(
  "y ~ T_t + D_t + post_trend + quarter + educ4 + gender + age + I(age^2)"
)

df_gee3 <- df_gee |>
  filter(!is.na(gender), !is.na(children), !is.na(underemployed), !is.na(sector))
fml3 <- as.formula(paste0(
  "y ~ T_t + D_t + post_trend + quarter",
  " + educ4 + children + gender + age + I(age^2)",
  " + underemployed + sector"
))

gee1 <- tryCatch(
  geeglm(fml1, family = binomial("logit"),
         data = df_gee, id = cluster_id, weights = w, corstr = "independence"),
  error = function(e) { cat("   Model 1 failed:", conditionMessage(e), "\n"); NULL }
)
gee2 <- tryCatch(
  geeglm(fml2, family = binomial("logit"),
         data = df_gee2, id = cluster_id, weights = w, corstr = "independence"),
  error = function(e) { cat("   Model 2 failed:", conditionMessage(e), "\n"); NULL }
)
gee3 <- tryCatch(
  geeglm(fml3, family = binomial("logit"),
         data = df_gee3, id = cluster_id, weights = w, corstr = "independence"),
  error = function(e) { cat("   Model 3 failed:", conditionMessage(e), "\n"); NULL }
)

for (i in 1:3) {
  g <- get(paste0("gee", i))
  if (!is.null(g))
    cat(sprintf("   Model %d — n=%s | converged=%s\n",
                i, format(nrow(get(paste0("df_gee", ifelse(i == 1, "", i)))), big.mark = ","),
                g$geese$error == 0))
}

# =============================================================================
# 3. LaTeX coefficient table
# =============================================================================

cat("  [3/5] Writing coefficient table...\n")

models_list <- Filter(Negate(is.null),
                      list("(1) No controls"  = gee1,
                           "(2) Demographics" = gee2,
                           "(3) Full controls" = gee3))

if (length(models_list) > 0L) {
  coef_map_gee <- c(
    "(Intercept)" = "Intercept",
    "T_t"         = "Time trend ($T_t$)",
    "D_t"         = "Post-reform ($D_t$)",
    "post_trend"  = "Post $\\times$ slope ($D_t \\cdot (T_t - T^*)$)"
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
      title     = "ITS GEE Logit: P(Wage + Micro $|$ Wage + Independent)",
      notes     = paste0(
        "\\footnotesize ",
        "GEE logit (geepack), independence working correlation, cluster-robust SEs on individual\\_id, weighted by extri (normalized to mean=1). ",
        "Sample: all Wage + Independent workers (indep\\_type); y=1 if also Wage+Micro (micro\\_type), y=0 otherwise. ",
        "ITS: $T_t$ = quarter counter (1=2016-Q1); $D_t$ = post-reform dummy; $T^*=9$ (2018-Q1). ",
        "Seasonal controls (Q2--Q4) included but not shown. ",
        "Model (2) adds education (4 groups), gender, age$^2$. ",
        "Model (3) further adds children, underemployment, primary-job sector. ",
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
    ms_tex <- gsub("\\$geq\\$",     "$\\\\geq$",        ms_tex)
    ms_tex <- gsub("individual_id", "individual\\\\_id", ms_tex)
    ms_tex <- gsub("wse_regime",    "wse\\\\_regime",    ms_tex)

    out_tex <- file.path(out_dir, "table_gee_logit_hybrid_micro_selection.tex")
    cat(ms_tex, file = out_tex)
    cat(paste0("   Table: ", basename(out_tex), "\n"))
    write_standalone_tex(paste(ms_tex, collapse = "\n"),
                         sub("\\.tex$", "_standalone.tex", out_tex))
    compile_pdf("gee_logit_hybrid_micro_selection", out_dir, file_prefix = "table")
  }
}

# =============================================================================
# 4. Average Marginal Effects
# =============================================================================

cat("  [4/5] Computing AMEs...\n")

ame_vars <- c("T_t", "D_t", "post_trend")
for (i in 1:3) {
  g <- get(paste0("gee", i))
  if (!is.null(g)) {
    ame <- tryCatch(
      avg_slopes(g, variables = ame_vars, nthreads = n_cores),
      error = function(e) { cat(sprintf("   AME Model %d failed: %s\n", i, conditionMessage(e))); NULL }
    )
    if (!is.null(ame)) {
      cat(sprintf("\n  AME — Model %d (log-odds → probability scale):\n", i))
      print(summary(ame))
    }
  }
}

# =============================================================================
# 5. Predicted vs observed quarterly proportions
# =============================================================================

cat("\n  [5/5] Building predictions plot...\n")

obs_q <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
         !is.na(indep_type), indep_type == "Wage + Independent",
         date >= win_start, date <= win_end, !is.na(extri)) |>
  mutate(y_obs = as.integer(!is.na(micro_type) & micro_type == "Wage + Micro")) |>
  group_by(date) |>
  summarise(obs_pct = weighted.mean(y_obs, extri, na.rm = TRUE) * 100,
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
              aes(y = pred_pct, color = model, linetype = model), linewidth = 1.0)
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
    title    = "ITS GEE Logit \u2014 P(Wage + Micro | Wage + Independent)",
    subtitle = "Share of Wage+Micro among all Wage+Independent workers (indep_type)",
    x = "Year", y = "Share Wage + Micro among W+I (%)",
    color = NULL, linetype = NULL,
    caption  = paste0(
      "Grey: observed quarterly weighted proportions (extri). ",
      "Coloured lines: mean predicted probability from GEE logit.\n",
      "Sample: all Wage + Independent workers (indep_type). y=1 if also Wage+Micro (micro_type). ",
      "Estimator: geepack::geeglm, independence working correlation, clustered on individual_id.\n",
      "Window: 2016-Q1 to 2019-Q4. Reform: 2018-Q1 (dotted line)."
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

out_g <- file.path(out_dir, "graph_gee_logit_hybrid_micro_selection_predictions.png")
ggsave(out_g, plot = p_gee, width = 12, height = 6, dpi = 300)
cat(paste0("   Graph: ", basename(out_g), "\n"))

cat("\n========================================\n")
cat("ITS GEE Logit: hybrid micro selection \u2014 completed!\n")
cat(paste0("  ", out_dir, "\n"))
cat("========================================\n")

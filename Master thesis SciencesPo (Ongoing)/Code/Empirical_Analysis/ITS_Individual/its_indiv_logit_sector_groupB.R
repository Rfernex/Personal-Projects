
# === ITS GEE Logit: Share of Total Active Pop in [Job State ∩ Group B] ======
# Outcome   : y = 1 if worker is in the specified job state AND their business
#             sector ∈ Group B (services). y = 0 for all other active workers
#             (wage only, Group A business owners, other job states, NA sector).
# Sample    : FULL active population (acteu %in% ACTEU_FILTER, age>=15). No job-state filter.
#             Other business owners remain in the sample with y=0.
# Purpose   : Did the reform shift the share of Group B business owners in the
#             total active population? 4 separate ITS models (one per job state).
#
# Sector variables:
#   Primary owners  (Micro only, Indep only) : nafg010n
#   Secondary owners (Wage+Micro, Wage+Indep): nafg010pro2n
#
# Group A (traditional) : AZ, BE, FZ, GI
# Group B (services)    : JZ, KZ, LZ, MN, OQ, RU
#
# Model     : GEE logit (geepack::geeglm), independence working correlation,
#             cluster-robust sandwich SEs on individual_id
# ITS time  : T_t = quarter counter (1 = 2016-Q1)
#             D_t = post-reform dummy (date >= 2018-Q1)
#             post_trend = (T_t - T*) * D_t,  T* = 9 (2018-Q1)
# Window    : 2016-Q1 to 2019-Q4 | Reform: 2018-Q1
# Model 1   : y ~ T_t + D_t + post_trend + quarter
# Model 2   : + educ4 + children + gender + age + I(age^2)
# Model 3   : + educ4 + children + gender + age + I(age^2) + underemployed
#             (no sector control — sector IS the outcome)
# Outputs   :
#   table_its_gee_logit_groupB_<slug>.tex / _standalone.tex   (× 4)
#   graph_its_gee_logit_groupB_predictions.png                (combined facet)
# Note      : df_arrow, script_dir, output_dir provided by main_parquet_parallel.R
# =============================================================================

cat("Starting ITS GEE Logit: Sector Group B composition...\n")

n_cores <- max(1L, detectCores() - 1L)

options(modelsummary_factory_latex = "kableExtra")

source(file.path(script_dir, "utils", "latex_helpers.R"))

# =============================================================================
# 0. Config
# =============================================================================

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")
T_star      <- 9L

group_b_codes <- c("JZ", "KZ", "LZ", "MN", "OQ", "RU")
group_a_codes <- c("AZ", "BE", "FZ", "GI")

configs <- list(
  list(
    label      = "Micro only",
    slug       = "me",
    type_var   = "micro_type",
    type_val   = "Micro only",
    sector_var = "nafg010n",
    tex_title  = "ITS GEE Logit: P(Micro only $\\cap$ Group B $\\mid$ active pop)"
  ),
  list(
    label      = "Wage + Micro",
    slug       = "wm",
    type_var   = "micro_type",
    type_val   = "Wage + Micro",
    sector_var = "nafg010pro2n",
    tex_title  = "ITS GEE Logit: P(Wage + Micro $\\cap$ Group B $\\mid$ active pop)"
  ),
  list(
    label      = "Independent only",
    slug       = "se",
    type_var   = "indep_type",
    type_val   = "Independent only",
    sector_var = "nafg010n",
    tex_title  = "ITS GEE Logit: P(Independent only $\\cap$ Group B $\\mid$ active pop)"
  ),
  list(
    label      = "Wage + Independent",
    slug       = "wi",
    type_var   = "indep_type",
    type_val   = "Wage + Independent",
    sector_var = "nafg010pro2n",
    tex_title  = "ITS GEE Logit: P(Wage + Independent $\\cap$ Group B $\\mid$ active pop)"
  )
)

# Formulas (same across all populations; Model 3 omits sector — it's the outcome)
fml1 <- as.formula("y ~ T_t + D_t + post_trend + quarter")
fml2 <- as.formula("y ~ T_t + D_t + post_trend + quarter + educ4 + children + gender + age + I(age^2)")
fml3 <- as.formula("y ~ T_t + D_t + post_trend + quarter + educ4 + children + gender + age + I(age^2) + underemployed")

coef_map_gee <- c(
  "(Intercept)" = "Intercept",
  "T_t"         = "Time trend ($T_t$)",
  "D_t"         = "Post-reform ($D_t$)",
  "post_trend"  = "Post $\\times$ slope ($D_t \\cdot (T_t - T^*)$)"
)

# Collect plot data across all populations
all_obs_q  <- list()
all_pred_q <- list()

# =============================================================================
# Loop over 4 populations
# =============================================================================

for (cfg in configs) {

  cat(sprintf("\n--- %s ---\n", cfg$label))

  # ── [1] Build panel ─────────────────────────────────────────────────────────

  cat("  [1/4] Building panel...\n")

  df_gee <- df_arrow |>
    filter(
      acteu %in% ACTEU_FILTER,
      !is.na(age), age >= 15L, age < 65L,
      !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
      !is.na(extri),
      date >= win_start, date <= win_end
      # Denominator = canonical (working actives, non-AZ); no job-state filter
    ) |>
    mutate(
      # y = 1 only if in this specific job state AND business sector ∈ Group B
      y = as.integer(
        !is.na(.data[[cfg$type_var]]) &
        .data[[cfg$type_var]] == cfg$type_val &
        !is.na(.data[[cfg$sector_var]]) &
        .data[[cfg$sector_var]] %in% group_b_codes
      ),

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

      w_raw      = as.numeric(extri),
      cluster_id = as.integer(factor(individual_id))
    ) |>
    arrange(cluster_id, date) |>
    mutate(w = w_raw / mean(w_raw, na.rm = TRUE))

  cat(sprintf("   Obs: %s | Individuals: %s | y=1 (Group B): %.3f%%\n",
              format(nrow(df_gee), big.mark = ","),
              format(n_distinct(df_gee$individual_id), big.mark = ","),
              100 * mean(df_gee$y, na.rm = TRUE)))

  # ── [2] Fit GEE models ───────────────────────────────────────────────────────

  cat("  [2/4] Fitting GEE models...\n")

  df_gee2 <- df_gee |> filter(!is.na(gender), !is.na(children))
  df_gee3 <- df_gee |> filter(!is.na(gender), !is.na(children), !is.na(underemployed))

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

  if (!is.null(gee1)) cat(sprintf("   Model 1 — n=%s | converged=%s\n",
    format(nrow(df_gee),  big.mark = ","), gee1$geese$error == 0))
  if (!is.null(gee2)) cat(sprintf("   Model 2 — n=%s | converged=%s\n",
    format(nrow(df_gee2), big.mark = ","), gee2$geese$error == 0))
  if (!is.null(gee3)) cat(sprintf("   Model 3 — n=%s | converged=%s\n",
    format(nrow(df_gee3), big.mark = ","), gee3$geese$error == 0))

  # ── [3] Coefficient table ─────────────────────────────────────────────────

  cat("  [3/4] Writing coefficient table...\n")

  models_list <- Filter(Negate(is.null),
                        list("(1) No controls"  = gee1,
                             "(2) Demographics" = gee2,
                             "(3) Full controls"= gee3))

  if (length(models_list) > 0L) {

    type_var_tex <- gsub("_", "\\_", cfg$type_var)

    ms_tex <- tryCatch({
      as.character(modelsummary(
        models_list,
        coef_map  = coef_map_gee,
        coef_omit = "^quarter|^educ4|^children|^gender|^age|^underemployed",
        gof_map   = list(list(raw = "nobs", clean = "Observations", fmt = 0)),
        stars     = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
        output    = "latex",
        escape    = FALSE,
        title     = cfg$tex_title,
        notes     = paste0(
          "\\footnotesize ",
          "GEE logit (geepack), independence working correlation, cluster-robust sandwich SEs on individual\\_id, weighted by extri (normalized to mean=1). ",
          "Outcome: $y=1$ if worker is classified as \\texttt{", type_var_tex, "} == ``", cfg$type_val, "'' AND business sector $\\in$ Group B (Business services \\& finance or Public/social/other); $y=0$ for all other active workers. ",
          "Sector source: \\texttt{", gsub("_", "\\_", cfg$sector_var), "}. ",
          "Sample: full active population (acteu = 1, age $\\geq$ 15, 2016-Q1 to 2019-Q4). ",
          "ITS: $T_t$ = quarter counter (1 = 2016-Q1); $D_t$ = post-reform dummy; $T^*=9$ (2018-Q1). ",
          "Seasonal controls (Q2--Q4) included but not shown. ",
          "Model (2) adds education (4 groups), children, gender, and age$^2$. ",
          "Model (3) further adds underemployment. ",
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
      # Restore backslashes stripped by modelsummary from notes text
      ms_tex <- gsub("\\$in\\$",                "$\\\\in$",          ms_tex)   # math \in
      ms_tex <- gsub("services & finance",      "services \\\\& finance", ms_tex) # \& escape
      ms_tex <- gsub("texttt\\{",               "\\\\texttt{",       ms_tex)   # \texttt command
      ms_tex <- gsub("micro_type",              "micro\\\\_type",    ms_tex)   # underscore
      ms_tex <- gsub("indep_type",              "indep\\\\_type",    ms_tex)   # underscore
      ms_tex <- sanitize_ms_tex(ms_tex)

      slug_key <- cfg$slug
      out_tex  <- file.path(output_dir,
                            paste0("table_its_gee_logit_groupB_", slug_key, ".tex"))
      cat(ms_tex, file = out_tex)
      cat(paste0("   Table: ", basename(out_tex), "\n"))
      write_standalone_tex(paste(ms_tex, collapse = "\n"),
                           sub("\\.tex$", "_standalone.tex", out_tex))
      compile_pdf(paste0("its_gee_logit_groupB_", slug_key), output_dir, file_prefix = "table")
    }
  }

  # ── [4] Collect plot data ─────────────────────────────────────────────────

  cat("  [4/4] Collecting plot data...\n")

  obs_q <- df_gee |>
    group_by(date) |>
    summarise(obs_pct = weighted.mean(y, w_raw, na.rm = TRUE) * 100,
              .groups = "drop") |>
    mutate(population = cfg$label)

  all_obs_q[[cfg$label]] <- obs_q

  if (!is.null(gee1)) {
    all_pred_q[[cfg$label]] <- df_gee |>
      mutate(pred = predict(gee1, type = "response")) |>
      group_by(date) |>
      summarise(pred_pct = mean(pred, na.rm = TRUE) * 100,
                .groups = "drop") |>
      mutate(population = cfg$label)
  }

}  # end loop over configs

# =============================================================================
# Combined predictions plot (faceted by job state)
# =============================================================================

cat("\nBuilding combined predictions plot...\n")

obs_all  <- bind_rows(all_obs_q)
pred_all <- bind_rows(all_pred_q)

pop_order <- c("Micro only", "Wage + Micro", "Independent only", "Wage + Independent")
obs_all$population  <- factor(obs_all$population,  levels = pop_order)
pred_all$population <- factor(pred_all$population, levels = pop_order)

p_combined <- ggplot(obs_all, aes(x = date)) +
  geom_point(aes(y = obs_pct), color = "#555555", size = 1.5, alpha = 0.8) +
  geom_line(aes(y = obs_pct),  color = "#555555", linewidth = 0.6) +
  geom_line(data = pred_all, aes(y = pred_pct),
            color = "#377EB8", linetype = "solid", linewidth = 0.9) +
  geom_vline(xintercept = reform_date, linetype = "dotted",
             color = "black", linewidth = 0.7) +
  annotate("text", x = reform_date, y = Inf,
           label = "2018-Q1", hjust = -0.07, vjust = 1.6,
           size = 2.8, fontface = "italic") +
  facet_wrap(~population, scales = "free_y", ncol = 2) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "ITS GEE Logit \u2014 Share in Group B sector by job state",
    subtitle = "Grey: observed quarterly proportions | Blue: GEE Model 1 predicted probability",
    x        = "Year",
    y        = "Share in Group B (%)",
    caption  = paste0(
      "Group B = Business services & finance + Public/social/other. ",
      "Primary owners (Micro only, Indep only): sector from nafg010n. ",
      "Secondary owners (Wage+Micro, Wage+Indep): sector from nafg010pro2n.\n",
      "GEE logit, independence corstr, clustered on individual_id. ",
      "Sample: acteu=1, age\u226515, non-missing sector, 2016-Q1 to 2019-Q4."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 7),
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 8),
    strip.text       = element_text(face = "bold", size = 10),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_g <- file.path(output_dir, "graph_its_gee_logit_groupB_predictions.png")
ggsave(out_g, plot = p_combined, width = 12, height = 8, dpi = 300)
cat(paste0("  Graph: ", basename(out_g), "\n"))

cat("\n========================================\n")
cat("ITS GEE Logit (Sector Group B) \u2014 completed!\n")
cat("  Tables:  table_its_gee_logit_groupB_{me,wm,se,wi}.tex\n")
cat("  Graph :  graph_its_gee_logit_groupB_predictions.png\n")
cat("========================================\n")

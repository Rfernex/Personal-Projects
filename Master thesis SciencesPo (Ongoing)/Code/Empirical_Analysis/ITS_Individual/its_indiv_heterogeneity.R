# === GEE ITS Heterogeneity: β3 (slope change) by subgroup =====================
# For each of 4 outcomes × 5 heterogeneity dimensions, fits:
#   A) Stratified GEE Model 3 per subgroup level → subgroup-specific β3
#   B) Interaction model with post_trend × H → joint Wald test for heterogeneity
#
# Heterogeneity dimensions:
#   - age_group    : 15-29 / 30-44 / 45-54 / 55-64
#   - educ4        : High / Bac+2 / Bac / Below bac
#   - gender       : Male / Female
#   - sector       : Group A (traditional) / Group B (services)
#   - underemployed: No / Yes
#
# Model 3 formula (controls, with H excluded from controls to avoid duplication):
#   y ~ T_t + D_t + post_trend + quarter +
#       educ4 + children + gender + age + I(age^2) + underemployed + sector
#
# Interaction formula (H added + interacted):
#   y ~ T_t + D_t + post_trend + post_trend:H + D_t:H + H + quarter + [other controls]
#
# Outputs:
#   table_its_gee_heterogeneity_{wi,se,wm,me}.tex / _standalone.tex / .pdf
#   table_its_gee_heterogeneity_summary.tex / _standalone.tex / .pdf
#   graph_its_gee_heterogeneity_forest.png
# =============================================================================

cat("Starting GEE ITS Heterogeneity analysis...\n")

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
# 1. Outcome + heterogeneity configurations
# =============================================================================

outcomes <- list(
  list(label = "Wage + Independent", type_var = "indep_type",
       type_val = "Wage + Independent", slug = "wi"),
  list(label = "Independent only",   type_var = "indep_type",
       type_val = "Independent only",   slug = "se"),
  list(label = "Wage + Micro",       type_var = "micro_type",
       type_val = "Wage + Micro",       slug = "wm"),
  list(label = "Micro only",         type_var = "micro_type",
       type_val = "Micro only",         slug = "me")
)

hetero_vars <- list(
  list(name = "age_group",     label = "Age group",
       levels = c("15-29", "30-44", "45-54", "55-64")),
  list(name = "educ4",         label = "Education",
       levels = c("High (\u2265 licence)", "Upper-intermediate (bac+2)",
                  "Upper-secondary (bac)", "Lower-secondary or below")),
  list(name = "gender",        label = "Gender",
       levels = c("Male", "Female")),
  list(name = "sector",        label = "Sector",
       levels = c("Group A (traditional)", "Group B (services)")),
  list(name = "underemployed", label = "Underemployed",
       levels = c("No", "Yes"))
)

# =============================================================================
# 2. Panel builder (one per outcome; hetero vars included)
# =============================================================================

build_panel <- function(oc) {
  df_arrow |>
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

      age_group = factor(case_when(
        age < 30 ~ "15-29",
        age < 45 ~ "30-44",
        age < 55 ~ "45-54",
        TRUE      ~ "55-64"
      ), levels = c("15-29", "30-44", "45-54", "55-64")),

      w_raw      = as.numeric(extri),
      cluster_id = as.integer(factor(individual_id))
    ) |>
    filter(!is.na(educ4), !is.na(children), !is.na(gender),
           !is.na(underemployed), !is.na(sector), !is.na(age_group),
           educ4 != "Non renseign\u00e9") |>   # drop unlabelled educ for clean strata
    droplevels() |>
    arrange(cluster_id, date) |>
    mutate(w = w_raw / mean(w_raw, na.rm = TRUE))
}

# =============================================================================
# 3. Fit helpers
# =============================================================================

# Stratified Model 3 fit for one subgroup
fit_strat <- function(df_sub, exclude_var = NULL) {
  # Base Model 3 formula
  rhs <- c("T_t", "D_t", "post_trend", "quarter",
           "educ4", "children", "gender", "age", "I(age^2)",
           "underemployed", "sector")
  # Drop the stratification variable from RHS to avoid singular design
  if (!is.null(exclude_var) && exclude_var %in% rhs)
    rhs <- setdiff(rhs, exclude_var)
  # age_group not in Model 3 RHS by default — safe to drop
  fml <- as.formula(paste("y ~", paste(rhs, collapse = " + ")))

  tryCatch(
    geeglm(fml, family = binomial("logit"),
           data = df_sub, id = cluster_id, weights = w,
           corstr = "independence"),
    error = function(e) {
      cat(sprintf("     fit failed: %s\n", conditionMessage(e)))
      NULL
    }
  )
}

# Extract β3 (post_trend) estimate, SE, p-value from a geeglm
extract_b3 <- function(mod) {
  if (is.null(mod)) return(c(NA, NA, NA, NA))
  ct <- tryCatch(coef(summary(mod)), error = function(e) NULL)
  if (is.null(ct) || !"post_trend" %in% rownames(ct)) return(c(NA, NA, NA, NA))
  c(ct["post_trend", 1], ct["post_trend", 2], ct["post_trend", 4],
    tryCatch(nrow(mod$data), error = function(e) NA_integer_))
}

# Interaction model: return joint Wald p-value for post_trend:H coefficients
fit_interaction <- function(df_full, hv_name) {
  # Formula: add H and interactions H:D_t, H:post_trend to Model 3
  rhs <- c("T_t", "D_t", "post_trend",
           paste0("D_t:", hv_name), paste0("post_trend:", hv_name),
           hv_name,
           "quarter", "educ4", "children", "gender", "age", "I(age^2)",
           "underemployed", "sector")
  # Avoid duplicating H when H is already in controls
  if (hv_name %in% c("educ4", "gender", "sector", "underemployed")) {
    rhs <- rhs[rhs != hv_name]   # already in controls
  }
  fml <- as.formula(paste("y ~", paste(rhs, collapse = " + ")))

  mod <- tryCatch(
    geeglm(fml, family = binomial("logit"),
           data = df_full, id = cluster_id, weights = w,
           corstr = "independence"),
    error = function(e) {
      cat(sprintf("     interaction fit failed: %s\n", conditionMessage(e)))
      NULL
    }
  )
  if (is.null(mod)) return(list(wald_p = NA_real_, wald_stat = NA_real_, df = NA_integer_))

  # Joint Wald test on post_trend:H* coefficients
  ct <- coef(summary(mod))
  int_rows <- grep(paste0("^post_trend:", hv_name), rownames(ct), value = TRUE)
  if (length(int_rows) == 0L) return(list(wald_p = NA_real_, wald_stat = NA_real_, df = 0L))

  # Use car::linearHypothesis if available; else manual Wald
  vc <- tryCatch(vcov(mod), error = function(e) NULL)
  if (is.null(vc)) return(list(wald_p = NA_real_, wald_stat = NA_real_, df = length(int_rows)))
  b <- coef(mod)[int_rows]
  V <- vc[int_rows, int_rows, drop = FALSE]
  stat <- tryCatch(
    as.numeric(t(b) %*% solve(V) %*% b),
    error = function(e) NA_real_
  )
  if (is.na(stat)) return(list(wald_p = NA_real_, wald_stat = NA_real_, df = length(int_rows)))
  p <- pchisq(stat, df = length(int_rows), lower.tail = FALSE)
  list(wald_p = p, wald_stat = stat, df = length(int_rows))
}

# =============================================================================
# 4. Run: stratified fits + interaction test for every (outcome × hetero)
# =============================================================================

cat("\n[1/3] Building panels and fitting models...\n")

all_strat <- list()
all_inter <- list()

for (oc in outcomes) {
  cat(sprintf("\n========== %s ==========\n", oc$label))
  panel <- build_panel(oc)
  cat(sprintf("  Panel: %s obs | %s events (%.3f%%)\n",
              format(nrow(panel), big.mark = ","),
              format(sum(panel$y), big.mark = ","),
              100 * mean(panel$y)))

  for (hv in hetero_vars) {
    cat(sprintf("\n  --- %s ---\n", hv$label))

    # (A) Stratified fits
    strat_rows <- list()
    for (lvl in hv$levels) {
      df_sub <- panel |> filter(.data[[hv$name]] == lvl)
      n_ev <- sum(df_sub$y)
      if (nrow(df_sub) < 1000 || n_ev < 30) {
        cat(sprintf("     [%s] skipped (n=%s, events=%d)\n",
                    lvl, format(nrow(df_sub), big.mark=","), n_ev))
        next
      }
      mod <- fit_strat(df_sub, exclude_var = hv$name)
      v <- extract_b3(mod)
      strat_rows[[lvl]] <- data.frame(
        outcome = oc$label, slug = oc$slug,
        hetero = hv$name, hetero_label = hv$label,
        level = lvl,
        b3_est = v[1], b3_se = v[2], b3_p = v[3],
        n_obs = nrow(df_sub), n_events = n_ev,
        stringsAsFactors = FALSE
      )
      cat(sprintf("     [%s] n=%s, events=%d, b3=%+.4f (SE=%.4f, p=%.4f)\n",
                  lvl, format(nrow(df_sub), big.mark=","), n_ev,
                  v[1], v[2], v[3]))
    }
    if (length(strat_rows) > 0L)
      all_strat[[paste(oc$slug, hv$name, sep = "_")]] <- bind_rows(strat_rows)

    # (B) Interaction model → joint Wald p-value
    int_res <- fit_interaction(panel, hv$name)
    cat(sprintf("     Joint Wald test (post_trend × %s): chi2(%d) = %.3f, p = %.4f\n",
                hv$label, int_res$df, int_res$wald_stat, int_res$wald_p))

    all_inter[[paste(oc$slug, hv$name, sep = "_")]] <- data.frame(
      outcome = oc$label, slug = oc$slug,
      hetero = hv$name, hetero_label = hv$label,
      wald_chi2 = int_res$wald_stat, wald_df = int_res$df,
      wald_p = int_res$wald_p,
      stringsAsFactors = FALSE
    )
  }
}

strat_df <- bind_rows(all_strat)
inter_df <- bind_rows(all_inter)

# =============================================================================
# 5. Summary LaTeX table
# =============================================================================

cat("\n[2/3] Writing summary table...\n")

lb <- " \\\\"

# Build one summary table: rows = (outcome, hetero, level), cols = b3, SE, p + joint test
sig_star <- function(p) {
  if (is.na(p))  return("")
  if (p < 0.001) return("^{***}")
  if (p < 0.01)  return("^{**}")
  if (p < 0.05)  return("^{*}")
  if (p < 0.1)   return("^{\\dagger}")
  return("")
}

tex <- c(
  "\\begin{table}[htbp]", "  \\centering",
  "  \\caption{GEE ITS Heterogeneity \u2014 $\\hat{\\beta}_3$ (slope change) by subgroup, Model 3 controls}",
  "  \\label{tab:gee_heterogeneity_summary}",
  "  \\small",
  "  \\begin{tabular}{llcccc}",
  "    \\toprule",
  paste0("    Outcome & Subgroup & $\\hat{\\beta}_3$ & SE & Events & Wald $p$", lb),
  "    \\midrule"
)

current_outcome <- ""
current_hetero <- ""
for (i in seq_len(nrow(strat_df))) {
  r <- strat_df[i, ]
  # Separator when outcome changes
  if (r$outcome != current_outcome) {
    if (current_outcome != "") tex <- c(tex, "    \\midrule")
    current_outcome <- r$outcome
    current_hetero  <- ""
  }
  # Hetero group header row with Wald test
  if (r$hetero != current_hetero) {
    current_hetero <- r$hetero
    inter_row <- inter_df |>
      filter(slug == r$slug, hetero == r$hetero) |>
      slice(1)
    wp <- if (nrow(inter_row) > 0) inter_row$wald_p else NA
    tex <- c(tex,
      paste0("    \\multicolumn{2}{l}{\\textit{", latex_escape(r$outcome),
             " \u2014 ", latex_escape(r$hetero_label), "}}",
             " &  &  & & ",
             if (is.na(wp)) "---" else sprintf("$%.3f%s$", wp, sig_star(wp)),
             lb))
  }
  tex <- c(tex,
    paste0("    & ", latex_escape(r$level), " & ",
           sprintf("$%+.4f%s$", r$b3_est, sig_star(r$b3_p)), " & ",
           sprintf("(%.4f)", r$b3_se), " & ",
           format(r$n_events, big.mark = ","), " & ", lb)
  )
}

tex <- c(tex,
  "    \\bottomrule", "  \\end{tabular}",
  "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}\\footnotesize",
  "    \\textit{Notes:} Each $\\hat{\\beta}_3$ estimate is from a stratified GEE logit (geepack::geeglm,",
  "    independence corstr, sandwich SEs on individual\\_id) with Model 3 controls",
  "    (education, children, gender, age$^2$, underemployment, binary sector) \u2014 the stratifying variable",
  "    itself is dropped from the RHS to avoid singular design.",
  "    Wald $p$ = joint test that all interaction coefficients \\texttt{post\\_trend} $\\times$ subgroup are zero",
  "    (from a single pooled interaction model). Subgroups with fewer than 30 events omitted.",
  "    Window: 2016-Q1 to 2019-Q4; reform: 2018-Q1. Sample: acteu = 1, age 15--64.",
  "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
  "  \\end{minipage}", "\\end{table}"
)

out_sum <- file.path(out_dir, "table_its_gee_heterogeneity_summary.tex")
writeLines(tex, out_sum)
cat(paste0("   Table: ", basename(out_sum), "\n"))
write_standalone_tex(tex, sub("\\.tex$", "_standalone.tex", out_sum))
compile_pdf("its_gee_heterogeneity_summary", out_dir)

# =============================================================================
# 6. Forest plot
# =============================================================================

cat("\n[3/3] Building forest plot...\n")

plot_df <- strat_df |>
  mutate(
    ci_lo = b3_est - 1.96 * b3_se,
    ci_hi = b3_est + 1.96 * b3_se,
    outcome = factor(outcome, levels = sapply(outcomes, `[[`, "label"))
  )

# Merge Wald p-values for facet labels
wald_labels <- inter_df |>
  transmute(
    outcome = factor(outcome, levels = sapply(outcomes, `[[`, "label")),
    hetero_label,
    wald_p,
    lbl = paste0(hetero_label, "\n(Wald p = ",
                 ifelse(is.na(wald_p), "---", sprintf("%.3f", wald_p)), ")")
  )
plot_df <- plot_df |>
  left_join(wald_labels, by = c("outcome", "hetero_label")) |>
  mutate(subgroup = factor(paste(hetero_label, level, sep = ": "),
                            levels = rev(unique(paste(hetero_label, level, sep = ": ")))))

p_forest <- ggplot(plot_df, aes(x = b3_est, y = subgroup, color = hetero_label)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50", linewidth = 0.5) +
  geom_errorbarh(aes(xmin = ci_lo, xmax = ci_hi), height = 0.2, linewidth = 0.6) +
  geom_point(size = 2.5) +
  facet_wrap(~outcome, scales = "free_x", ncol = 2) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "Heterogeneity in post-reform slope change (\u03b23) by subgroup",
    subtitle = paste0("Stratified GEE logit (Model 3 controls, binary sector). ",
                      "Error bars: 95\\% CI."),
    x = "\u03b23 (post-reform slope change, log-odds per quarter)",
    y = NULL,
    color = NULL,
    caption = "Each point = subgroup-specific \u03b23 from stratified GEE fit. Dashed vertical = no effect."
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 12),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 8),
    strip.text       = element_text(face = "bold", size = 11),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_g <- file.path(out_dir, "graph_its_gee_heterogeneity_forest.png")
ggsave(out_g, plot = p_forest, width = 13, height = 10, dpi = 300)
cat(paste0("   Graph: ", basename(out_g), "\n"))

cat("\n========================================\n")
cat("GEE ITS Heterogeneity \u2014 done!\n")
cat(paste0("   ", out_dir, "/\n"))
cat("========================================\n")

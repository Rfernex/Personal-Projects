# ======= Individual ITS rolling placebo (4 outcomes) ==========================
# For Wage + Independent, Independent only, Wage + Micro and Micro only:
# panel A moves a fake break across every quarter from 2015Q3 to 2017Q2 on
# pre-reform data, panel B shows the true 2018Q1 break. Model 3 throughout.
# ==============================================================================

cat("Starting Individual ITS rolling placebo (4 outcomes)...\n")

n_cores <- max(1L, detectCores() - 1L)
options(modelsummary_factory_latex = "kableExtra")

source(file.path(script_dir, "utils", "its_helpers.R"))
source(file.path(script_dir, "utils", "latex_helpers.R"))

# 
# 1. Outcome dictionary
# 

outcomes <- list(
  list(name = "Wage + Independent", slug = "wage_independent",
       classifier = "indep_type",   target = "Wage + Independent"),
  list(name = "Independent only",   slug = "independent_only",
       classifier = "indep_type",   target = "Independent only"),
  list(name = "Wage + Micro",       slug = "wage_micro",
       classifier = "micro_type",   target = "Wage + Micro"),
  list(name = "Micro only",         slug = "micro_only",
       classifier = "micro_type",   target = "Micro only")
)

panel_a_window <- list(win_start = as.Date("2014-04-01"),
                       win_end   = as.Date("2017-12-31"))
panel_b_window <- list(win_start = as.Date("2015-01-01"),
                       win_end   = as.Date("2019-12-31"),
                       ref_date  = as.Date("2018-01-01"))

# Candidate placebo break dates (8 quarters: 2015-Q3 .. 2017-Q2).
candidate_dates <- seq.Date(as.Date("2015-07-01"), as.Date("2017-04-01"),
                            by = "3 months")

quarter_label <- function(d) {
  paste0(format(d, "%Y"), "-Q",
         ((as.integer(format(d, "%m")) - 1L) %/% 3L) + 1L)
}

# 
# 2. Build covariate-augmented panel for one window
# 

build_indiv_panel <- function(win_start, win_end, ref_date,
                               classifier, target_label) {
  T_star <- (year(ref_date) - year(win_start)) * 4L +
            quarter(ref_date)  - quarter(win_start) + 1L

  df <- df_arrow |>
    filter(
      acteu %in% ACTEU_FILTER,
      !is.na(age), age >= 15L, age < 65L,
      !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
      !is.na(extri),
      date >= win_start, date <= win_end
    ) |>
    mutate(
      y          = as.integer(!is.na(.data[[classifier]]) &
                              .data[[classifier]] == target_label),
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

  df |> filter(!is.na(gender), !is.na(children),
               !is.na(underemployed), !is.na(sector))
}

# 
# 3. Rebuild T_t / D_t / post_trend for a different break date on the SAME
#    pre-built Panel A sample (avoids re-evaluating the costly mutate above).
# 

rebreak <- function(panel, win_start, ref_date) {
  T_star_new <- (year(ref_date) - year(win_start)) * 4L +
                quarter(ref_date)  - quarter(win_start) + 1L
  panel |>
    mutate(
      D_t        = as.integer(date >= ref_date),
      post_trend = (T_t - T_star_new) * D_t
    )
}

# 
# 4. Fit Model 3 logit on a panel and extract beta3 + cluster-robust SE
# 

fit_extract_beta3 <- function(panel) {
  fml <- as.formula(paste0("y ~ T_t + D_t + post_trend + quarter",
                           " + educ4 + children + gender + age + I(age^2)",
                           " + underemployed + sector"))
  res <- fit_indiv_logit(fml, panel)
  if (is.null(res))
    return(list(beta3 = NA_real_, se = NA_real_,
                ci_lower = NA_real_, ci_upper = NA_real_, n_obs = nrow(panel)))
  coefs <- coef(res$model)
  if (!"post_trend" %in% names(coefs))
    return(list(beta3 = NA_real_, se = NA_real_,
                ci_lower = NA_real_, ci_upper = NA_real_, n_obs = nrow(panel)))
  est <- as.numeric(coefs["post_trend"])
  se  <- as.numeric(sqrt(diag(res$vcov))["post_trend"])
  list(
    beta3    = est,
    se       = se,
    ci_lower = est - 1.959964 * se,
    ci_upper = est + 1.959964 * se,
    n_obs    = nrow(panel)
  )
}

# 
# 5. Loop over outcomes x candidate dates
# 

results_rows <- list()

for (oc in outcomes) {
  cat(sprintf("\n[Outcome: %s] -----------------------------------------\n", oc$name))

  # --- Panel A: build once, then iterate candidate dates via rebreak ----
  cat("  Panel A: building pre-reform sample (2014-Q2 to 2017-Q4)...\n")
  panel_a <- build_indiv_panel(panel_a_window$win_start,
                                panel_a_window$win_end,
                                ref_date = candidate_dates[1L],   # placeholder; rebreak adjusts
                                classifier   = oc$classifier,
                                target_label = oc$target)
  cat(sprintf("    Panel A obs: %s | individuals: %s\n",
              format(nrow(panel_a),                       big.mark = ","),
              format(n_distinct(panel_a$individual_id),   big.mark = ",")))

  # Indexed loop: `for (cd in candidate_dates)` strips the Date class on
  # the loop variable in R, which breaks format(cd, "%Y") downstream.
  for (i in seq_along(candidate_dates)) {
    cd <- candidate_dates[i]
    cat(sprintf("    [A] candidate %s ...\n", quarter_label(cd)))
    panel_cd <- rebreak(panel_a, panel_a_window$win_start, cd)
    r <- fit_extract_beta3(panel_cd)
    results_rows[[length(results_rows) + 1L]] <- data.frame(
      outcome        = oc$name,
      candidate_date = format(cd),
      beta3          = r$beta3,
      se             = r$se,
      ci_lower       = r$ci_lower,
      ci_upper       = r$ci_upper,
      n_obs          = r$n_obs,
      panel          = "A",
      stringsAsFactors = FALSE
    )
  }

  # --- Panel B: true 2018-Q1 break on headline window ------------------
  cat("  Panel B: building headline sample (2015-Q1 to 2019-Q4)...\n")
  panel_b <- build_indiv_panel(panel_b_window$win_start,
                                panel_b_window$win_end,
                                ref_date     = panel_b_window$ref_date,
                                classifier   = oc$classifier,
                                target_label = oc$target)
  cat(sprintf("    Panel B obs: %s | individuals: %s\n",
              format(nrow(panel_b),                       big.mark = ","),
              format(n_distinct(panel_b$individual_id),   big.mark = ",")))
  cat("    [B] true 2018-Q1...\n")
  r <- fit_extract_beta3(panel_b)
  results_rows[[length(results_rows) + 1L]] <- data.frame(
    outcome        = oc$name,
    candidate_date = format(panel_b_window$ref_date),
    beta3          = r$beta3,
    se             = r$se,
    ci_lower       = r$ci_lower,
    ci_upper       = r$ci_upper,
    n_obs          = r$n_obs,
    panel          = "B",
    stringsAsFactors = FALSE
  )
}

results_df <- do.call(rbind, results_rows) |>
  mutate(candidate_date = as.Date(candidate_date))

# 
# 6. Save CSV
# 

csv_path <- file.path(output_dir, "rolling_placebo_coefficients.csv")
write.csv(results_df, csv_path, row.names = FALSE)
cat(paste0("\n  CSV: ", basename(csv_path), "\n"))

# 
# 7. Plot one figure per outcome + a 2x2 combined figure
# 

# Vertical break between latest placebo (2017-Q2) and true (2018-Q1).
sep_x <- as.Date("2017-09-15")

panel_colors <- c("A" = "#4F7FA8", "B" = "#B23A48")
panel_labels <- c("A" = "Placebo (pre-reform window)",
                  "B" = "True reform (headline window)")

x_breaks <- c(candidate_dates, panel_b_window$ref_date)
x_labels <- vapply(x_breaks, quarter_label, character(1))

make_outcome_plot <- function(df_oc, outcome_name) {
  ggplot(df_oc, aes(x = candidate_date, y = beta3,
                    color = panel, shape = panel)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50",
               linewidth = 0.4) +
    geom_vline(xintercept = sep_x, linetype = "dotted", color = "grey40",
               linewidth = 0.5) +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                  width = 35, linewidth = 0.55) +
    geom_point(size = 2.6, stroke = 0.8) +
    scale_color_manual(values = panel_colors, labels = panel_labels) +
    scale_shape_manual(values = c("A" = 16, "B" = 17), labels = panel_labels) +
    scale_x_date(breaks = x_breaks, labels = x_labels) +
    labs(
      title    = paste0("Rolling placebo: ", outcome_name),
      subtitle = "Pre-reform window: 2014-Q2 to 2017-Q4 (Panel A) | True reform: 2015-Q1 to 2019-Q4 (Panel B)",
      x        = "Candidate reform date",
      y        = expression(hat(beta)[3] ~ "(post-trend, log-odds scale)"),
      color    = NULL, shape = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold"),
      plot.subtitle    = element_text(size = 9, color = "grey25"),
      axis.text.x      = element_text(angle = 30, hjust = 1),
      legend.position  = "top",
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA),
      panel.grid.minor = element_blank()
    )
}

plots <- lapply(outcomes, function(oc) {
  df_oc <- results_df |> filter(outcome == oc$name)
  list(slug = oc$slug, name = oc$name, plot = make_outcome_plot(df_oc, oc$name))
})

# Save individual PDFs
for (p in plots) {
  out <- file.path(output_dir, paste0("rolling_placebo_", p$slug, ".pdf"))
  ggsave(out, plot = p$plot, width = 8, height = 5)
  cat(paste0("  Plot: ", basename(out), "\n"))
}

# 2x2 combined panel
combined <- (plots[[1]]$plot | plots[[2]]$plot) /
            (plots[[3]]$plot | plots[[4]]$plot)
combined <- combined +
  patchwork::plot_annotation(
    title    = "Rolling placebo: 4 individual-ITS outcomes",
    subtitle = "Panel A = placebo breaks across 2015-Q3 to 2017-Q2; Panel B = true 2018-Q1 break."
  ) &
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_combined <- file.path(output_dir, "rolling_placebo_combined.pdf")
ggsave(out_combined, plot = combined, width = 14, height = 10)
cat(paste0("  Plot: ", basename(out_combined), "\n"))

cat("\n========================================\n")
cat("Rolling placebo - completed!\n")
cat("========================================\n")

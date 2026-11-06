# ======= Shared ITS functions =================================================
# Window dates, the target configurations, the quarterly panel builder, the
# ITS fit (OLS with Newey-West SEs), the plot, and the individual-level
# logit / OLS fits with clustered SEs. Needs df_arrow and output_dir.
# ==============================================================================

source(file.path(script_dir, "utils", "latex_helpers.R"))

# ======= 0. Shared config ======================================================

reform_date     <- as.Date("2018-01-01")
baseline_start  <- as.Date("2015-01-01")   # main baseline
baseline_end    <- as.Date("2019-12-31")
reduced_start   <- as.Date("2016-01-01")   # Robust A: reduced window (+/-2yr symmetric)
placebo_start   <- as.Date("2014-04-01")   # Robust B: earliest available (2014-Q2)

# Configure analysis target: "WSE" = Wage+Independent, "SE" = Independent only.
# Sets primary_col, primary_cats, primary_lbl, cat_colors_map, and the default
# single-category focus variables used by run_its_variant.
# Also sets its_slug_prefix (e.g. "se_" for SE) for output file naming.
configure_its <- function(target = "WSE") {
  if (target == "WSE") {
    primary_col        <<- "indep_type"
    primary_lbl        <<- "(excl. salaried CEOs)"
    primary_cats       <<- c("Wage + Wage", "Wage + Independent")
    cat_colors_map     <<- c("Wage + Wage" = "#377EB8", "Wage + Independent" = "#E41A1C")
    focus_cat_default  <<- "Wage + Independent"
    focus_slug_default <<- "wi_only"
    its_slug_prefix    <<- ""
  } else if (target == "SE") {
    primary_col        <<- "indep_type"
    primary_lbl        <<- "(excl. salaried CEOs)"
    primary_cats       <<- c("Wage only", "Independent only")
    cat_colors_map     <<- c("Wage only" = "#377EB8", "Independent only" = "#E41A1C")
    focus_cat_default  <<- "Independent only"
    focus_slug_default <<- "se_only"
    its_slug_prefix    <<- "se_"
  } else if (target == "WME") {
    primary_col        <<- "micro_type"
    primary_lbl        <<- "(auto-entrepreneurs)"
    primary_cats       <<- c("Wage + Wage", "Wage + Micro")
    cat_colors_map     <<- c("Wage + Wage" = "#377EB8", "Wage + Micro" = "#E41A1C")
    focus_cat_default  <<- "Wage + Micro"
    focus_slug_default <<- "wm_only"
    its_slug_prefix    <<- "wm_"
  } else if (target == "ME") {
    primary_col        <<- "micro_type"
    primary_lbl        <<- "(auto-entrepreneurs)"
    primary_cats       <<- c("Wage only", "Micro only")
    cat_colors_map     <<- c("Wage only" = "#377EB8", "Micro only" = "#E41A1C")
    focus_cat_default  <<- "Micro only"
    focus_slug_default <<- "me_only"
    its_slug_prefix    <<- "me_"
  # Broad any_type variants
  } else if (target == "WSE_any") {
    primary_col        <<- "indep_any_type"
    primary_lbl        <<- "(any secondary independent job)"
    primary_cats       <<- c("Wage + Wage", "Wage + Independent")
    cat_colors_map     <<- c("Wage + Wage" = "#377EB8", "Wage + Independent" = "#E41A1C")
    focus_cat_default  <<- "Wage + Independent"
    focus_slug_default <<- "wi_only"
    its_slug_prefix    <<- ""
  } else if (target == "SE_any") {
    primary_col        <<- "indep_any_type"
    primary_lbl        <<- "(any secondary independent job)"
    primary_cats       <<- c("Wage only", "Independent only")
    cat_colors_map     <<- c("Wage only" = "#377EB8", "Independent only" = "#E41A1C")
    focus_cat_default  <<- "Independent only"
    focus_slug_default <<- "se_only"
    its_slug_prefix    <<- "se_"
  } else if (target == "WME_any") {
    primary_col        <<- "micro_any_type"
    primary_lbl        <<- "(any secondary micro job)"
    primary_cats       <<- c("Wage + Wage", "Wage + Micro")
    cat_colors_map     <<- c("Wage + Wage" = "#377EB8", "Wage + Micro" = "#E41A1C")
    focus_cat_default  <<- "Wage + Micro"
    focus_slug_default <<- "wm_only"
    its_slug_prefix    <<- "wm_"
  } else if (target == "ME_any") {
    primary_col        <<- "micro_any_type"
    primary_lbl        <<- "(any secondary micro job)"
    primary_cats       <<- c("Wage only", "Micro only")
    cat_colors_map     <<- c("Wage only" = "#377EB8", "Micro only" = "#E41A1C")
    focus_cat_default  <<- "Micro only"
    focus_slug_default <<- "me_only"
    its_slug_prefix    <<- "me_"
  # Regime-selection variants
  # Denominator is RESTRICTED to the combined entrepreneurial sub-population
  # (wse_regime / se_regime non-NA). Call run_its_variant with
  # restrict_denom = TRUE and denom_label = "WSE workers" / "SE workers".
  } else if (target == "WSE_regime") {
    primary_col        <<- "wse_regime"
    primary_lbl        <<- "(regime: traditional independent vs micro-entrepreneur)"
    primary_cats       <<- c("Traditional independent", "Wage + Micro")
    cat_colors_map     <<- c("Traditional independent" = "#E41A1C", "Wage + Micro" = "#FF7F00")
    focus_cat_default  <<- "Wage + Micro"
    focus_slug_default <<- "wm_only"
    its_slug_prefix    <<- ""
  } else if (target == "SE_regime") {
    primary_col        <<- "se_regime"
    primary_lbl        <<- "(regime: traditional independent vs micro-entrepreneur)"
    primary_cats       <<- c("Independent only", "Micro only")
    cat_colors_map     <<- c("Independent only" = "#E41A1C", "Micro only" = "#FF7F00")
    focus_cat_default  <<- "Micro only"
    focus_slug_default <<- "me_only"
    its_slug_prefix    <<- "se_"
  } else {
    stop(paste("configure_its: unknown target '", target,
               "'. Use 'WSE', 'SE', 'WME', 'ME', 'WSE_any', 'SE_any', 'WME_any', 'ME_any', 'WSE_regime', or 'SE_regime'."))
  }
}

# Default on source: WSE config
configure_its("WSE")

# ======= 1. Core helpers =======================================================

# Build a quarterly panel for the given classification, window, and reform date.
build_panel <- function(df, type_col, cats, start_date, end_date, ref_date,
                        restrict_denom = FALSE) {
  ref_t <- (year(ref_date) - year(start_date)) * 4 +
    (quarter(ref_date) - quarter(start_date)) + 1

  # Denominator: all actives aged 15-64 outside agriculture, including workers
  # who fit none of the categories (they add 0 to every numerator).
  # Agriculture is excluded because it cannot use the micro regime.
  base <- df |>
    filter(acteu %in% ACTEU_FILTER, date >= start_date, date <= end_date,
           !is.na(age), age >= 15, age < 65,
           !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
           !is.na(extri))

  # restrict_denom = TRUE: denominator is only workers whose type is in cats
  denom_base <- if (restrict_denom) filter(base, .data[[type_col]] %in% cats) else base

  denom <- denom_base |>
    group_by(date) |>
    summarise(total = sum(extri, na.rm = TRUE), .groups = "drop")

  numer <- base |>
    group_by(date, indep_cat = .data[[type_col]]) |>
    summarise(count = sum(extri, na.rm = TRUE), .groups = "drop")

  denom |>
    crossing(indep_cat = cats) |>
    left_join(numer, by = c("date", "indep_cat")) |>
    mutate(
      count   = if_else(is.na(count), 0, count),
      share   = count / total * 100,
      t       = (year(date) - year(start_date)) * 4 +
                (quarter(date) - quarter(start_date)) + 1,
      quarter = quarter(date),
      post    = as.integer(date >= ref_date),
      P       = pmax(0L, t - ref_t + 1L)
    )
}

# Fit the ITS for one category: OLS with Newey-West SEs, lag 5 (a respondent stays
# 6 quarters, so errors up to 5 quarters apart can be correlated). SEs with lags 3
# and 7 are kept for the robustness table. The name fit_its_pw is historical
# (Prais-Winsten was dropped). Note: P = t - ref_t + 1 equals 1 in the reform
# quarter, so the fitted jump at 2018Q1 is b2 + b3, not b2 alone.
HAC_LAG_PRIMARY <- 5L

fit_its_pw <- function(panel, cat_name, ref_date) {
  df_cat <- panel |>
    filter(indep_cat == cat_name) |>
    arrange(t) |>
    mutate(q2 = as.integer(quarter == 2L),
           q3 = as.integer(quarter == 3L),
           q4 = as.integer(quarter == 4L))

  ols_data <- as.data.frame(
    select(df_cat, share, t, post, P, q2, q3, q4)
  )

  model <- lm(share ~ t + post + P + q2 + q3 + q4, data = ols_data)

  build_ct <- function(vcv) {
    se   <- sqrt(diag(vcv))
    est  <- coef(model)
    tval <- est / se
    pval <- 2 * pt(-abs(tval), df = model$df.residual)
    cbind(Estimate    = est,
          `Std. Error` = se,
          `t value`    = tval,
          `Pr(>|t|)`   = pval)
  }

  vcv_primary <- sandwich::NeweyWest(model, lag = HAC_LAG_PRIMARY,
                                      prewhite = FALSE)
  ct          <- build_ct(vcv_primary)
  ct_L3       <- build_ct(sandwich::NeweyWest(model, lag = 3L, prewhite = FALSE))
  ct_L7       <- build_ct(sandwich::NeweyWest(model, lag = 7L, prewhite = FALSE))
  rho         <- NA_real_  # back-compat; OLS+HAC has no AR(1) rho

  # Derive trend lines from the ITS model coefficients so graph and table are
  # consistent with the fitted model (not a separate simple linear regression).
  alpha <- ct["(Intercept)", 1]
  b1    <- ct["t",    1]
  b2    <- ct["post", 1]
  b3    <- ct["P",    1]

  df_cat <- df_cat |>
    mutate(
      trend_pre  = ifelse(date <  ref_date, alpha + b1 * t,               NA_real_),
      trend_post = ifelse(date >= ref_date, alpha + b1 * t + b2 + b3 * P, NA_real_),
      cf_post    = ifelse(date >= ref_date, alpha + b1 * t,               NA_real_)
    )

  list(model = model, ct = ct, ct_L3 = ct_L3, ct_L7 = ct_L7,
       hac_lag = HAC_LAG_PRIMARY, rho = rho, data = df_cat)
}

# Build the combined ggplot for one variant.
make_its_plot <- function(results, cats, cat_colors, type_col, v_label,
                          ref_date, window_label,
                          denom_label = "active population",
                          show_cats = NULL) {
  plot_df <- bind_rows(lapply(results, `[[`, "data")) |>
    mutate(indep_cat = factor(indep_cat, levels = cats))
  if (!is.null(show_cats)) {
    plot_df   <- filter(plot_df, indep_cat %in% show_cats) |> droplevels()
    cat_colors <- cat_colors[names(cat_colors) %in% show_cats]
  }
  title_sfx <- if (nchar(v_label) > 0) paste0(" \u2014 ", v_label) else ""

  ggplot(plot_df, aes(x = date, color = indep_cat, group = indep_cat)) +
    geom_point(aes(y = share), size = 1.2, alpha = 0.45) +
    geom_line(aes(y = trend_pre),  linewidth = 1.1, na.rm = TRUE) +
    geom_line(aes(y = trend_post), linewidth = 1.1, na.rm = TRUE) +
    geom_line(aes(y = cf_post), linetype = "dashed", linewidth = 0.85,
              alpha = 0.70, na.rm = TRUE) +
    geom_vline(xintercept = ref_date, linetype = "dotted",
               color = "black", linewidth = 0.8) +
    annotate("text", x = ref_date, y = Inf,
             label = paste0(format(ref_date, "%Y-Q"), quarter(ref_date)),
             hjust = -0.07, vjust = 1.6, size = 3.1, fontface = "italic") +
    scale_color_manual(values = cat_colors) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(
      title    = paste0("ITS: ", paste(cats, collapse = " vs "), title_sfx),
      subtitle = paste0("Outcome: share of ", denom_label, " in each category"),
      x = "Year", y = paste0("Share of ", denom_label, " (%)"), color = "Category",
      caption  = paste0(
        "Points: observed quarterly shares. Solid lines: ITS model trend (Q1 baseline). ",
        "Dashed: counterfactual (pre-reform trend extrapolated into post-reform period).\n",
        "Estimator: OLS with Newey-West HAC SEs (Bartlett, L=5) and quarter FE. Window: ", window_label, ". ",
        "Classification: ", type_col, ". Filter: acteu = 1, age \u2265 15."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title       = element_text(face = "bold", size = 14),
      plot.subtitle    = element_text(size = 11),
      plot.caption     = element_text(hjust = 0, size = 8),
      axis.text.x      = element_text(angle = 45, hjust = 1),
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold"),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )
}

# Orchestrate one full variant: panel -> fit -> graph -> table. Returns results.
# focus_cat  : if set and in cats, produces an additional single-category graph
# focus_slug : suffix for the single-category graph filename (e.g. "wi_only", "se_only")
run_its_variant <- function(v, start_date, end_date, ref_date,
                            window_label, slug_suffix = "",
                            restrict_denom = FALSE,
                            denom_label = "active population",
                            focus_cat = "Wage + Independent",
                            focus_slug = "wi_only",
                            show_cats = NULL) {
  type_col <- v$col
  cats     <- v$categories
  v_label  <- if (is.null(v[["label"]])) "" else v[["label"]]
  slug     <- paste0(v$slug, slug_suffix)

  cat(paste0("  [", type_col, slug_suffix, "]\n"))

  panel   <- build_panel(df_arrow, type_col, cats, start_date, end_date, ref_date,
                         restrict_denom = restrict_denom)
  results <- setNames(lapply(cats, function(cn) fit_its_pw(panel, cn, ref_date)), cats)

  # show_cats restricts which series appear in the graph and table.
  # The full cats vector is still used for panel building and denominator.
  display_cats <- if (!is.null(show_cats)) intersect(show_cats, cats) else cats

  p <- make_its_plot(results, cats, cat_colors_map[cats],
                     type_col, v_label, ref_date, window_label,
                     denom_label = denom_label,
                     show_cats = if (!is.null(show_cats)) display_cats else NULL)
  out_g <- file.path(output_dir, paste0("graph_its_", slug, ".png"))
  ggsave(out_g, plot = p, width = 12, height = 6, dpi = 300)
  cat(paste0("    Graph:  ", basename(out_g), "\n"))

  # Additional single-category focus graph: skip when show_cats already restricts to one
  if (is.null(show_cats) && !is.null(focus_cat) && focus_cat %in% cats && length(cats) > 1L) {
    p_focus <- make_its_plot(results, cats, cat_colors_map[cats],
                             type_col, v_label, ref_date, window_label,
                             denom_label = denom_label,
                             show_cats = focus_cat)
    out_g_focus <- file.path(output_dir, paste0("graph_its_", slug, "_", focus_slug, ".png"))
    ggsave(out_g_focus, plot = p_focus, width = 12, height = 6, dpi = 300)
    cat(paste0("    Graph:  ", basename(out_g_focus), "\n"))
  }

  write_its_table(results[display_cats], display_cats, type_col, v_label, slug,
                  window_label, output_dir)
  invisible(results)
}

# ======= 2. Robustness helpers  (placebo + Newey-West) =========================

# Write placebo comparison table.
# placebo_res: named list [date_label -> named list [cat_name -> fit_its_pw result]]
write_placebo_table <- function(placebo_res, cats, type_col, v_label, slug, output_dir) {
  type_col_tex <- gsub("_", paste0("\\", "_"), type_col, fixed = TRUE)
  date_labels <- names(placebo_res)
  lb    <- " \\\\"
  n_d   <- length(date_labels)
  col_spec <- paste0("ll", paste(rep("c", n_d), collapse = ""))
  col_hdr  <- paste0("    & & ",
    paste(paste0("\\textit{", date_labels, "}"), collapse = " & "), lb)

  cats_esc <- sapply(cats, latex_escape)
  cap_sfx <- if (nchar(v_label) > 0) paste0(" \u2014 ", v_label) else ""
  tex <- c(
    "\\begin{table}[htbp]", "  \\centering",
    paste0("  \\caption{Placebo test: ", paste(cats_esc, collapse = " vs "), cap_sfx, "}"),
    paste0("  \\label{tab:placebo_", slug, "}"),
    "  \\small", paste0("  \\begin{tabular}{", col_spec, "}"),
    "    \\toprule", col_hdr, "    \\midrule"
  )
  for (cn in cats) {
    tex <- c(tex,
      paste0("    \\multicolumn{", n_d + 2, "}{l}{\\textit{", latex_escape(cn), "}} ", lb))
    for (ri in c(3L, 4L)) {   # β2 = row 3, β3 = row 4 in PW coef matrix
      label <- if (ri == 3L) "$\\hat{\\beta}_2$ (level shift)"
               else           "$\\hat{\\beta}_3$ (slope change)"
      ests <- sapply(date_labels, function(dl)
        fmt_cell(placebo_res[[dl]][[cn]]$ct[ri, 1],
                 placebo_res[[dl]][[cn]]$ct[ri, 2],
                 placebo_res[[dl]][[cn]]$ct[ri, 4])$est)
      ses  <- sapply(date_labels, function(dl)
        fmt_cell(placebo_res[[dl]][[cn]]$ct[ri, 1],
                 placebo_res[[dl]][[cn]]$ct[ri, 2],
                 placebo_res[[dl]][[cn]]$ct[ri, 4])$se)
      tex <- c(tex,
        paste0("    \\quad ", label, " & & ", paste(ests, collapse = " & "), lb),
        paste0("    & & ",                    paste(ses,  collapse = " & "), lb))
    }
    tex <- c(tex, "    \\addlinespace[4pt]")
  }
  tex <- c(tex,
    "    \\bottomrule", "  \\end{tabular}",
    "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}", "    \\footnotesize",
    paste0("    \\textit{Notes:} OLS with Newey--West HAC SEs (Bartlett, $L=5$) and quarter FE. ",
           "2016-Q1 placebo uses pre-treatment data only (2014-Q2 to 2017-Q4, 7 pre / 8 post quarters) ",
           "to avoid contamination by the true reform. ",
           "True reform (2018-Q1) uses 2016-Q1 to 2019-Q4 (8 pre / 8 post quarters), matching the placebo's pre/post arithmetic. ",
           "Classification: \\texttt{", type_col_tex, "}."),
    "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
    "  \\end{minipage}", "\\end{table}"
  )
  out <- file.path(output_dir, paste0("table_placebo_", slug, ".tex"))
  writeLines(tex, out)
  cat(paste0("    Placebo: ", basename(out), "\n"))
  write_standalone_tex(tex, sub("\\.tex$", "_standalone.tex", out))
}

# Write Newey-West SE comparison table.
# nw_res: named list [cat_name -> list(pw = fit_its_pw result, nw3, nw4 = coeftest)]
write_nw_table <- function(nw_res, cats, type_col, v_label, slug, output_dir) {
  type_col_tex <- gsub("_", paste0("\\", "_"), type_col, fixed = TRUE)
  lb    <- " \\\\"
  n_est <- 3L   # PW | NW(3) | NW(4)
  n_cols <- n_est * length(cats)
  col_spec <- paste0("l", paste(rep("c", n_cols), collapse = ""))

  cat_hdr <- paste(
    sapply(cats, function(cn)
      paste0("\\multicolumn{", n_est, "}{c}{\\textit{", latex_escape(cn), "}}")),
    collapse = " & ")
  cmidrules <- paste(
    sapply(seq_along(cats), function(i)
      paste0("\\cmidrule(lr){", 1 + (i - 1) * n_est + 1, "-",
             1 + i * n_est, "}")),
    collapse = " ")
  est_hdr <- paste(rep(paste(c("PW", "NW(3)", "NW(4)"), collapse = " & "),
                       length(cats)), collapse = " & ")

  cats_esc_nw <- sapply(cats, latex_escape)
  cap_sfx <- if (nchar(v_label) > 0) paste0(" \u2014 ", v_label) else ""
  tex <- c(
    "\\begin{table}[htbp]", "  \\centering",
    paste0("  \\caption{Newey-West robustness: ", paste(cats_esc_nw, collapse = " vs "),
           cap_sfx, "}"),
    paste0("  \\label{tab:nw_", slug, "}"),
    "  \\small", paste0("  \\begin{tabular}{", col_spec, "}"),
    "    \\toprule",
    paste0("    & ", cat_hdr, lb),
    paste0("    ", cmidrules),
    paste0("    & ", est_hdr, lb),
    "    \\midrule"
  )

  report <- list(
    list(ri = 2L, label = "$\\hat{\\beta}_1$ (pre-trend)"),
    list(ri = 3L, label = "$\\hat{\\beta}_2$ (level shift)"),
    list(ri = 4L, label = "$\\hat{\\beta}_3$ (slope change)")
  )
  for (k in seq_along(report)) {
    ri    <- report[[k]]$ri
    label <- report[[k]]$label
    get_cell <- function(cn, mat, col_idx) {
      fmt_cell(mat[ri, 1], mat[ri, 2], mat[ri, 4])[[col_idx]]
    }
    ests <- unlist(lapply(cats, function(cn) c(
      get_cell(cn, nw_res[[cn]]$pw$ct,  "est"),
      get_cell(cn, nw_res[[cn]]$nw3,    "est"),
      get_cell(cn, nw_res[[cn]]$nw4,    "est")
    )))
    ses <- unlist(lapply(cats, function(cn) c(
      get_cell(cn, nw_res[[cn]]$pw$ct,  "se"),
      get_cell(cn, nw_res[[cn]]$nw3,    "se"),
      get_cell(cn, nw_res[[cn]]$nw4,    "se")
    )))
    if (k > 1) tex <- c(tex, "    \\addlinespace[2pt]")
    tex <- c(tex,
      paste0("    ", label, " & ", paste(ests, collapse = " & "), lb),
      paste0("    & ",             paste(ses,  collapse = " & "), lb))
  }

  n_obs <- sapply(cats, function(cn) nrow(nw_res[[cn]]$pw$data))
  tex <- c(tex,
    "    \\midrule",
    paste0("    Observations & ",
           paste(rep(n_obs, each = n_est), collapse = " & "), lb),
    "    \\bottomrule", "  \\end{tabular}",
    "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}", "    \\footnotesize",
    "    \\textit{Notes:} PW = Prais-Winsten AR(1) GLS; OLS/NW($L$) = OLS with Newey-West SEs ($L$ lags, no prewhitening).",
    "    All specifications include quarter FE. Baseline window: 2015-Q1 to 2019-Q4.",
    paste0("    Classification: \\texttt{", type_col_tex,
           "}. Filter: acteu = 1, age $\\geq$ 15."),
    "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
    "  \\end{minipage}", "\\end{table}"
  )
  out <- file.path(output_dir, paste0("table_nw_", slug, ".tex"))
  writeLines(tex, out)
  cat(paste0("    NW:      ", basename(out), "\n"))
  write_standalone_tex(tex, sub("\\.tex$", "_standalone.tex", out))
}

# =============================================================================
# Individual-level ITS helpers (replaces the former GEE wrapper).
# Weighted GLM/LM + cluster-robust sandwich SEs. Returns model, vcov, n.
# =============================================================================

fit_indiv_logit <- function(formula, data,
                            weights_col = "w",
                            cluster_col = "cluster_id") {
  # Inject the weights column under a stable internal name so glm's NSE
  # `weights = .w_indiv` resolves via data masking, passing the expression
  # `data[[weights_col]]` fails because glm captures the unevaluated call
  # and re-evaluates it later in a scope that no longer has `weights_col`.
  data$.w_indiv <- data[[weights_col]]
  cluster_vec <- data[[cluster_col]]

  m <- tryCatch(
    glm(formula, family = binomial("logit"), data = data, weights = .w_indiv),
    error = function(e) {
      cat(sprintf("   glm failed: %s\n", conditionMessage(e))); NULL
    }
  )
  if (is.null(m)) return(NULL)
  v <- sandwich::vcovCL(m, cluster = cluster_vec, type = "HC0")
  list(model = m, vcov = v, n = nrow(data),
       converged = isTRUE(m$converged))
}

fit_indiv_lm <- function(formula, data,
                         weights_col = "w",
                         cluster_col = "cluster_id") {
  data$.w_indiv <- data[[weights_col]]
  cluster_vec <- data[[cluster_col]]

  m <- tryCatch(
    lm(formula, data = data, weights = .w_indiv),
    error = function(e) {
      cat(sprintf("   lm failed: %s\n", conditionMessage(e))); NULL
    }
  )
  if (is.null(m)) return(NULL)
  v <- sandwich::vcovCL(m, cluster = cluster_vec, type = "HC0")
  list(model = m, vcov = v, n = nrow(data), converged = TRUE)
}

# =============================================================================
# AME (probability-scale) reporting for individual logit ITS
# Produces a compact LaTeX table with average marginal effects in pp (x100):
#   - T_t            : derivative AME via avg_slopes
#   - D_t            : two rows, derivative AME and counterfactual contrast
#                                 (avg_comparisons with c(0, 1))
#   - post_trend     : derivative AME via avg_slopes
# Columns: one per model in models_info (named list of list(model, vcov, n, n_indiv)).
# =============================================================================

write_ame_table_logit <- function(models_info, slug, output_dir, target_label,
                                  n_cores = 1L) {
  if (!requireNamespace("marginaleffects", quietly = TRUE)) {
    cat("   write_ame_table_logit: marginaleffects not installed, skipping.\n")
    return(invisible(NULL))
  }
  model_names <- names(models_info)
  if (length(model_names) == 0L) return(invisible(NULL))

  # --- Compute AMEs and counterfactual contrasts per model ---
  ame_list <- list(); cmp_list <- list()
  for (mn in model_names) {
    info <- models_info[[mn]]
    if (is.null(info) || is.null(info$model)) {
      ame_list[[mn]] <- NULL; cmp_list[[mn]] <- NULL; next
    }
    m <- info$model; v <- info$vcov
    ame_list[[mn]] <- tryCatch(
      marginaleffects::avg_slopes(m, variables = c("T_t", "D_t", "post_trend"),
                                  vcov = v, nthreads = n_cores),
      error = function(e) {
        cat(sprintf("   avg_slopes failed (%s): %s\n", mn, conditionMessage(e)))
        NULL
      })
    cmp_list[[mn]] <- tryCatch(
      marginaleffects::avg_comparisons(m,
        variables = list(D_t = c(0, 1)), vcov = v, nthreads = n_cores),
      error = function(e) {
        cat(sprintf("   avg_comparisons failed (%s): %s\n", mn, conditionMessage(e)))
        NULL
      })
  }

  # --- Cell formatter (estimate scaled to pp = x100, with stars) ---
  pp_cell <- function(obj, term) {
    if (is.null(obj)) return(list(est = "---", se = ""))
    df <- as.data.frame(obj)
    row <- df[df$term == term, , drop = FALSE]
    if (nrow(row) == 0L) return(list(est = "---", se = ""))
    fmt_cell(row$estimate[1L] * 100, row$std.error[1L] * 100, row$p.value[1L])
  }

  rows_spec <- list(
    list(label = "Time trend ($T_t$)",
         src = "ame", term = "T_t"),
    list(label = "Post-reform ($D_t$) --- derivative",
         src = "ame", term = "D_t"),
    list(label = "Post-reform ($D_t$) --- counterfactual",
         src = "cmp", term = "D_t"),
    list(label = "Post $\\times$ slope ($D_t\\cdot(T_t-T^*)$)",
         src = "ame", term = "post_trend")
  )

  n_models <- length(model_names)
  col_spec <- paste0("l", strrep("c", n_models))
  lb       <- " \\\\"
  hdr_cells <- paste(paste0("\\textit{", model_names, "}"), collapse = " & ")

  cap_label <- latex_escape(target_label)
  tex <- c(
    "\\begin{table}[htbp]", "  \\centering",
    paste0("  \\caption{Average marginal effects (pp): ", cap_label, "}"),
    paste0("  \\label{tab:ame_", slug, "}"),
    "  \\small",
    paste0("  \\begin{tabular}{", col_spec, "}"),
    "    \\toprule",
    paste0("    & ", hdr_cells, lb),
    "    \\midrule"
  )

  for (k in seq_along(rows_spec)) {
    spec  <- rows_spec[[k]]
    cells <- lapply(model_names, function(mn) {
      obj <- if (spec$src == "ame") ame_list[[mn]] else cmp_list[[mn]]
      pp_cell(obj, spec$term)
    })
    ests <- vapply(cells, `[[`, character(1), "est")
    ses  <- vapply(cells, `[[`, character(1), "se")
    if (k > 1L) tex <- c(tex, "    \\addlinespace[2pt]")
    tex <- c(tex,
      paste0("    ", spec$label, " & ", paste(ests, collapse = " & "), lb),
      paste0("    & ",                  paste(ses,  collapse = " & "), lb))
  }

  obs_row <- vapply(model_names, function(mn) {
    info <- models_info[[mn]]
    if (is.null(info) || is.null(info$model)) "---"
    else format(info$n, big.mark = ",")
  }, character(1))
  indiv_row <- vapply(model_names, function(mn) {
    info <- models_info[[mn]]
    if (is.null(info) || is.null(info$model) || is.null(info$n_indiv)) "---"
    else format(info$n_indiv, big.mark = ",")
  }, character(1))

  tex <- c(tex,
    "    \\midrule",
    paste0("    Observations & ",         paste(obs_row,   collapse = " & "), lb),
    paste0("    Unique individuals & ",   paste(indiv_row, collapse = " & "), lb),
    "    \\bottomrule",
    "  \\end{tabular}",
    "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}", "    \\footnotesize",
    paste0("    \\textit{Notes:} Probability-scale average marginal effects, ",
           "expressed in percentage points ($\\times 100$) for direct comparison ",
           "with the aggregate ITS coefficients $\\hat{\\beta}_{2,c},\\hat{\\beta}_{3,c}$. ",
           "The Time trend, Post $\\times$ slope, and Post-reform (derivative) rows ",
           "are computed via \\texttt{marginaleffects::avg\\_slopes} as ",
           "$\\widehat{\\text{AME}}_j = \\hat{\\beta}_j \\cdot \\overline{\\hat p(1-\\hat p)}$. ",
           "The Post-reform (counterfactual) row is the discrete contrast ",
           "$\\overline{\\hat p(x, D_t=1) - \\hat p(x, D_t=0)}$ from ",
           "\\texttt{marginaleffects::avg\\_comparisons}, the more natural quantity for a ",
           "0/1 reform indicator. Standard errors use the cluster-robust covariance on ",
           "\\texttt{individual\\_id} (HC0)."),
    "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
    "  \\end{minipage}",
    "\\end{table}"
  )

  out_tex <- file.path(output_dir, paste0("table_ame_", slug, ".tex"))
  writeLines(tex, out_tex)
  cat(paste0("   AME table: ", basename(out_tex), "\n"))
  write_standalone_tex(paste(tex, collapse = "\n"),
                       sub("\\.tex$", "_standalone.tex", out_tex))
  compile_pdf(paste0("ame_", slug), output_dir, file_prefix = "table")
  invisible(NULL)
}

# === ITS Sector Decomposition: shift-share + sector-stratified PW ITS =========
# For each of the 4 main categories (Micro only, Wage+Micro, Independent only,
# Wage+Independent), this script asks: which sectors drive the post-2018 change?
#
# Two complementary approaches:
#   1. Shift-share decomposition — purely descriptive accounting:
#      contribution_s = change in (N_{k,s,t} / N_total_t) from pre- to post-reform.
#      Sectors are ranked by their absolute contribution to the total change.
#
#   2. Sector-stratified Prais-Winsten ITS — identifies which sectors show a
#      statistically significant post-reform slope change (β3) on their own.
#      Denominator: active workers in that sector (primary categories) or total
#      active population (secondary job categories, where nafg010pro2n is defined
#      only for pluriactive workers).
#
# Sector variable:
#   Primary categories  (Micro only, Independent only) : nafg010n   (primary job)
#   Secondary categories (Wage+Micro, Wage+Independent): nafg010pro2n (secondary job)
#
# Window  : 2016-Q1 to 2019-Q4 | Reform: 2018-Q1 | T* = 9
# Outputs :
#   table_sector_shiftshare.tex / _standalone.tex / .pdf
#   table_sector_its_beta3.tex  / _standalone.tex / .pdf
#   graph_sector_its_beta3.png
#
# Requires: df_arrow, script_dir, base_output_dir (from main.R)
# =============================================================================

cat("Starting ITS Sector Decomposition...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

out_dir <- file.path(base_output_dir, "ITS_Sector")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")
T_star      <- 9L

sector_labels <- c(
  AZ = "Agriculture",
  BE = "Manufacturing \\& energy",
  FZ = "Construction",
  GI = "Trade, transport \\& hospitality",
  JZ = "Information \\& communication",
  KZ = "Financial \\& insurance",
  LZ = "Real estate",
  MN = "Professional \\& business services",
  OQ = "Public, education \\& health",
  RU = "Arts, recreation \\& other"
)
# Plain versions for graph axis labels
sector_labels_plain <- gsub(" \\\\& ", " & ", sector_labels)

configs <- list(
  list(label       = "Micro only",
       col_label   = "\\textit{Micro only}",
       type_var    = "micro_type",
       type_val    = "Micro only",
       sector_var  = "nafg010n",
       sector_denom = TRUE),
  list(label       = "Wage + Micro",
       col_label   = "\\textit{Wage + Micro}",
       type_var    = "micro_type",
       type_val    = "Wage + Micro",
       sector_var  = "nafg010pro2n",
       sector_denom = FALSE),
  list(label       = "Independent only",
       col_label   = "\\textit{Independent only}",
       type_var    = "indep_type",
       type_val    = "Independent only",
       sector_var  = "nafg010n",
       sector_denom = TRUE),
  list(label       = "Wage + Independent",
       col_label   = "\\textit{Wage + Independent}",
       type_var    = "indep_type",
       type_val    = "Wage + Independent",
       sector_var  = "nafg010pro2n",
       sector_denom = FALSE)
)

# =============================================================================
# 1. Compute sector contributions for each config
# =============================================================================

cat("  [1/3] Computing sector decompositions...\n")

# Total active by quarter (shift-share denominator, common to all configs)
total_by_q <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
         !is.na(extri), date >= win_start, date <= win_end) |>
  group_by(date) |>
  summarise(total_wt = sum(extri, na.rm = TRUE), .groups = "drop")

run_decomp <- function(cfg) {

  cat(sprintf("    %s...\n", cfg$label))

  # Numerator: workers in category k AND with a known sector
  numer <- df_arrow |>
    filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
           !is.na(extri), !is.na(.data[[cfg$type_var]]),
           .data[[cfg$type_var]] == cfg$type_val,
           !is.na(.data[[cfg$sector_var]]),
           date >= win_start, date <= win_end) |>
    rename(sector = !!cfg$sector_var) |>
    group_by(date, sector) |>
    summarise(cat_wt = sum(extri, na.rm = TRUE), .groups = "drop")

  # Sector-specific active population (PW denominator, primary categories)
  sec_denom <- df_arrow |>
    filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L,
           !is.na(extri), !is.na(.data[[cfg$sector_var]]),
           date >= win_start, date <= win_end) |>
    rename(sector = !!cfg$sector_var) |>
    group_by(date, sector) |>
    summarise(sector_wt = sum(extri, na.rm = TRUE), .groups = "drop")

  all_sectors <- sort(unique(numer$sector))

  ss_rows  <- list()
  its_rows <- list()

  for (s in all_sectors) {

    q_series <- total_by_q |>
      left_join(numer    |> filter(sector == s), by = "date") |>
      left_join(sec_denom |> filter(sector == s), by = "date") |>
      mutate(
        cat_wt    = if_else(is.na(cat_wt), 0, cat_wt),
        share_ss  = cat_wt / total_wt * 100,
        share_pw  = if (cfg$sector_denom) cat_wt / sector_wt * 100
                    else                  cat_wt / total_wt  * 100,
        t         = (year(date) - year(win_start)) * 4L +
                    quarter(date) - quarter(win_start) + 1L,
        quarter   = quarter(date),
        post      = as.integer(date >= reform_date),
        P         = pmax(0L, t - T_star + 1L),
        q2        = as.integer(quarter == 2L),
        q3        = as.integer(quarter == 3L),
        q4        = as.integer(quarter == 4L)
      ) |>
      arrange(date)

    # ── Shift-share ──────────────────────────────────────────────────────────
    pre_val  <- mean(q_series$share_ss[q_series$post == 0])
    post_val <- mean(q_series$share_ss[q_series$post == 1])
    ss_rows[[s]] <- data.frame(sector = s, pre = pre_val, post = post_val,
                               change = post_val - pre_val,
                               stringsAsFactors = FALSE)

    # ── PW ITS ───────────────────────────────────────────────────────────────
    n_nonzero <- sum(q_series$cat_wt > 0)
    if (n_nonzero < 8L) next

    pw_df <- as.data.frame(
      select(q_series, share_pw, t, post, P, q2, q3, q4)
    )

    mod <- tryCatch(
      prais_winsten(share_pw ~ t + post + P + q2 + q3 + q4,
                    data = pw_df, index = "t"),
      error = function(e) tryCatch(
        lm(share_pw ~ t + post + P + q2 + q3 + q4, data = pw_df),
        error = function(e2) NULL
      )
    )
    if (is.null(mod)) next
    ct  <- summary(mod)$coefficients
    rho <- if (!is.null(mod$rho)) as.numeric(tail(unlist(mod$rho), 1)) else NA_real_

    its_rows[[s]] <- data.frame(
      sector = s,
      b1_est = ct["t",    1], b1_p = ct["t",    4],
      b2_est = ct["post", 1], b2_p = ct["post", 4],
      b3_est = ct["P",    1], b3_p = ct["P",    4],
      rho    = rho,
      stringsAsFactors = FALSE
    )
  }

  list(
    ss  = bind_rows(ss_rows),
    its = if (length(its_rows) > 0) bind_rows(its_rows) else NULL
  )
}

all_res <- lapply(configs, run_decomp)
names(all_res) <- sapply(configs, `[[`, "label")

# =============================================================================
# 2. LaTeX table 1 — Shift-share decomposition
# =============================================================================

cat("  [2/3] Writing LaTeX tables...\n")

lb <- " \\\\"

# Collect all sector codes that appear across any config
all_sector_codes <- sort(unique(unlist(lapply(all_res, function(r) r$ss$sector))))

# Build the combined shift-share table
# Rows = sectors, Cols = 4 outcomes (change in pp + % of total)

ss_mat <- lapply(all_res, function(r) {
  total_chg <- sum(r$ss$change)
  r$ss |>
    mutate(pct = change / total_chg * 100) |>
    select(sector, change, pct)
})

tex_ss <- c(
  "\\begin{table}[htbp]", "  \\centering",
  "  \\caption{Sector decomposition: shift-share of post-reform change (2018-Q1)}",
  "  \\label{tab:sector_shiftshare}", "  \\small",
  "  \\begin{tabular}{lcccccccc}",
  "    \\toprule",
  paste0("    & \\multicolumn{2}{c}{\\textit{Micro only}}",
         " & \\multicolumn{2}{c}{\\textit{Wage + Micro}}",
         " & \\multicolumn{2}{c}{\\textit{Indep. only}}",
         " & \\multicolumn{2}{c}{\\textit{Wage + Indep.}}", lb),
  "    \\cmidrule(lr){2-3} \\cmidrule(lr){4-5} \\cmidrule(lr){6-7} \\cmidrule(lr){8-9}",
  paste0("    Sector & $\\Delta$pp & \\% & $\\Delta$pp & \\% & ",
         "$\\Delta$pp & \\% & $\\Delta$pp & \\%", lb),
  "    \\midrule"
)

# Order sectors by magnitude of change in first config (Micro only)
order_ref <- all_res[["Micro only"]]$ss |>
  arrange(desc(abs(change))) |>
  pull(sector)
# Include any sectors not in Micro only
remaining <- setdiff(all_sector_codes, order_ref)
sector_order <- c(order_ref, remaining)

for (s in sector_order) {
  if (!s %in% names(sector_labels)) next
  lbl <- sector_labels[s]
  cells <- sapply(ss_mat, function(mat) {
    row <- mat[mat$sector == s, ]
    if (nrow(row) == 0) return(c("---", ""))
    c(sprintf("%+.3f", row$change), sprintf("%.1f\\%%", row$pct))
  })
  # cells is 2×4 matrix: rows = (change, pct), cols = configs
  tex_ss <- c(tex_ss,
    paste0("    \\textit{", lbl, "} & ",
           cells[1,1], " & ", cells[2,1], " & ",
           cells[1,2], " & ", cells[2,2], " & ",
           cells[1,3], " & ", cells[2,3], " & ",
           cells[1,4], " & ", cells[2,4], lb)
  )
}

# Totals row
totals <- sapply(all_res, function(r) {
  c(sprintf("%+.3f", sum(r$ss$change)), "100\\%")
})
tex_ss <- c(tex_ss,
  "    \\midrule",
  paste0("    \\textbf{Total} & ",
         totals[1,1], " & ", totals[2,1], " & ",
         totals[1,2], " & ", totals[2,2], " & ",
         totals[1,3], " & ", totals[2,3], " & ",
         totals[1,4], " & ", totals[2,4], lb),
  "    \\bottomrule", "  \\end{tabular}",
  "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}\\footnotesize",
  "    \\textit{Notes:} $\\Delta$pp = average post-reform share (2018-Q1--2019-Q4) minus",
  "    average pre-reform share (2016-Q1--2017-Q4), expressed as percentage points",
  "    of the total active population. \\% = sector contribution as share of total change.",
  "    Primary category sector: \\texttt{nafg010n}. Secondary category sector: \\texttt{nafg010pro2n}.",
  "    AZ sector excluded from classification; window 2016-Q1--2019-Q4.",
  "  \\end{minipage}", "\\end{table}"
)

out_ss <- file.path(out_dir, "table_sector_shiftshare.tex")
writeLines(tex_ss, out_ss)
cat(paste0("   Table: ", basename(out_ss), "\n"))
write_standalone_tex(tex_ss, sub("\\.tex$", "_standalone.tex", out_ss))
compile_pdf("sector_shiftshare", out_dir)

# =============================================================================
# 3. LaTeX table 2 — Sector-stratified β3 (slope change)
# =============================================================================

# Collect ITS results across configs
its_mat <- lapply(all_res, function(r) r$its)

tex_b3 <- c(
  "\\begin{table}[htbp]", "  \\centering",
  "  \\caption{Sector-stratified ITS: post-reform slope change ($\\hat{\\beta}_3$) by sector}",
  "  \\label{tab:sector_its_beta3}", "  \\small",
  "  \\begin{tabular}{lcccc}",
  "    \\toprule",
  paste0("    Sector & \\textit{Micro only} & \\textit{Wage + Micro}",
         " & \\textit{Indep. only} & \\textit{Wage + Indep.}", lb),
  "    \\midrule"
)

for (s in sector_order) {
  if (!s %in% names(sector_labels)) next
  lbl <- sector_labels[s]
  cells_b3 <- sapply(its_mat, function(mat) {
    if (is.null(mat)) return("---")
    row <- mat[mat$sector == s, ]
    if (nrow(row) == 0) return("---")
    fmt_cell(row$b3_est, sqrt(.Machine$double.eps),  # SE not shown in this table
             row$b3_p)$est
  })
  tex_b3 <- c(tex_b3,
    paste0("    \\textit{", lbl, "} & ",
           paste(cells_b3, collapse = " & "), lb)
  )
}

tex_b3 <- c(tex_b3,
  "    \\bottomrule", "  \\end{tabular}",
  "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}\\footnotesize",
  "    \\textit{Notes:} Each cell shows $\\hat{\\beta}_3$ (post-reform slope change)",
  "    from a sector-specific Prais--Winsten ITS: \\textit{share} $\\sim t + post + P + $ quarter FE.",
  "    Denominator: active workers in that sector (primary categories) or",
  "    total active population (secondary categories, \\texttt{nafg010pro2n}).",
  "    Sectors with fewer than 8 non-zero quarters omitted (---).",
  "    Window: 2016-Q1--2019-Q4. Reform: 2018-Q1. AZ sector excluded from classification.",
  "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
  "  \\end{minipage}", "\\end{table}"
)

out_b3 <- file.path(out_dir, "table_sector_its_beta3.tex")
writeLines(tex_b3, out_b3)
cat(paste0("   Table: ", basename(out_b3), "\n"))
write_standalone_tex(tex_b3, sub("\\.tex$", "_standalone.tex", out_b3))
compile_pdf("sector_its_beta3", out_dir)

# =============================================================================
# 4. Graph — β3 forest plot by sector and outcome
# =============================================================================

cat("  [3/3] Building β3 forest-plot graph...\n")

plot_data <- bind_rows(lapply(seq_along(configs), function(i) {
  cfg <- configs[[i]]
  mat <- all_res[[cfg$label]]$its
  if (is.null(mat)) return(NULL)
  mat |>
    mutate(
      outcome    = cfg$label,
      label_plain = factor(sector_labels_plain[sector], levels = rev(sector_labels_plain))
    )
})) |>
  mutate(
    outcome = factor(outcome, levels = sapply(configs, `[[`, "label")),
    sig     = case_when(b3_p < 0.001 ~ "p < 0.001",
                        b3_p < 0.01  ~ "p < 0.01",
                        b3_p < 0.05  ~ "p < 0.05",
                        b3_p < 0.1   ~ "p < 0.1",
                        TRUE         ~ "n.s.")
  )

ggplot(plot_data, aes(x = b3_est, y = label_plain, color = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50", linewidth = 0.6) +
  geom_point(size = 2.8) +
  facet_wrap(~outcome, ncol = 2, scales = "free_x") +
  scale_color_manual(
    values = c("p < 0.001" = "#d73027", "p < 0.01" = "#f46d43",
               "p < 0.05" = "#fdae61", "p < 0.1"  = "#abd9e9",
               "n.s."     = "#888888"),
    name = "Significance"
  ) +
  labs(
    title    = "Post-reform slope change (\u03b23) by sector — sector-stratified PW ITS",
    subtitle = "Each point is \u03b23 from a separate ITS fitted within that sector's workforce",
    x        = "\u03b23 (pp per quarter post-reform)",
    y        = NULL,
    caption  = paste0(
      "Prais-Winsten GLS with AR(1) and quarter FE. Window: 2016-Q1 to 2019-Q4. ",
      "Reform: 2018-Q1.\n",
      "Primary categories: denominator = active workers in sector. ",
      "Secondary categories: denominator = total active population."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 12),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 7.5),
    strip.text       = element_text(face = "bold", size = 10),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_g <- file.path(out_dir, "graph_sector_its_beta3.png")
ggsave(out_g, width = 13, height = 7, dpi = 300)
cat(paste0("   Graph: ", basename(out_g), "\n"))

cat("\n========================================\n")
cat("ITS Sector Decomposition \u2014 done!\n")
cat(paste0("   ", out_dir, "/\n"))
cat("========================================\n")

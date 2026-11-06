# ======= Income statistics by employment type and sector ======================
# Same as table_income_stats_by_type.R, broken down by NAF-10 sector
# (main sector for main earnings, secondary sector for secondary earnings).
# ==============================================================================

cat("Starting EDA: income statistics by employment type x sector...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")

# NAF-10 letter codes and human labels (AZ already excluded upstream).
naf_levels <- c("BE", "FZ", "GI", "JZ", "KZ", "LZ", "MN", "OQ", "RU")
naf_label <- c(
  "BE" = "Industry (manuf., extr., util.)",
  "FZ" = "Construction",
  "GI" = "Trade, transport, hospitality",
  "JZ" = "Information \\& communication",
  "KZ" = "Finance \\& insurance",
  "LZ" = "Real estate",
  "MN" = "Specialised \\& admin services",
  "OQ" = "Public admin., education, health",
  "RU" = "Other services"
)

# ======= 1. Per-(type, sector, period) weighted mean, SD, N ====================

income_stats_by_sector <- function(type_col, cat_val, inc_var, sector_col) {
  df_arrow |>
    filter(
      rga == 1L,
      acteu %in% ACTEU_FILTER,
      age >= 15L, age < 65L,
      date >= win_start,
      date <= win_end,
      !is.na(extridf),
      !is.na(.data[[type_col]]),
      .data[[type_col]] == cat_val,
      !is.na(.data[[inc_var]]),
      .data[[inc_var]] > 0,
      (if (inc_var == "salmee_gross") salmee else salsee) < 9999998,
      !is.na(.data[[sector_col]]),
      .data[[sector_col]] != "AZ",
      .data[[sector_col]] != ""
    ) |>
    mutate(period = if_else(date < reform_date, "pre", "post")) |>
    group_by(period, sector = .data[[sector_col]]) |>
    summarise(
      wmean = weighted.mean(.data[[inc_var]], extridf, na.rm = TRUE),
      wvar  = weighted.mean(.data[[inc_var]]^2, extridf, na.rm = TRUE) -
              weighted.mean(.data[[inc_var]], extridf, na.rm = TRUE)^2,
      n     = n(),
      .groups = "drop"
    ) |>
    mutate(wsd = sqrt(pmax(wvar, 0)))
}

# ======= 2. LaTeX writers ======================================================

fmt_num <- function(x, suffix = "") {
  if (is.na(x)) "---"
  else paste0(format(round(x), big.mark = ",", scientific = FALSE), suffix)
}
fmt_n <- function(x) format(x, big.mark = ",")

# Build a 6-col data row (Pre mean, Pre SD, Pre n, Post mean, Post SD, Post n)
# for one sector.
sector_row <- function(stats_df, naf, label_text) {
  pre  <- stats_df[stats_df$period == "pre"  & stats_df$sector == naf, ]
  post <- stats_df[stats_df$period == "post" & stats_df$sector == naf, ]
  pm <- if (nrow(pre)  == 0L) NA_real_ else pre$wmean
  ps <- if (nrow(pre)  == 0L) NA_real_ else pre$wsd
  pn <- if (nrow(pre)  == 0L) 0L       else pre$n
  qm <- if (nrow(post) == 0L) NA_real_ else post$wmean
  qs <- if (nrow(post) == 0L) NA_real_ else post$wsd
  qn <- if (nrow(post) == 0L) 0L       else post$n
  paste0(
    "  ", naf, " ", label_text,
    " & ", fmt_num(pm, " €"), " & ", fmt_num(ps, " €"), " & ", fmt_n(pn),
    " & ", fmt_num(qm, " €"), " & ", fmt_num(qs, " €"), " & ", fmt_n(qn),
    " \\\\"
  )
}

write_subtable <- function(stats_df, caption_text) {
  rows <- vapply(naf_levels, function(naf) {
    sector_row(stats_df, naf, naf_label[naf])
  }, character(1))
  c(
    "  \\centering",
    paste0("  {\\itshape ", caption_text, "}\\par"),
    "  \\begin{tabular}{lrrrrrr}",
    "    \\toprule",
    "    & \\multicolumn{3}{c}{\\textit{Pre-reform (2016--17)}} & \\multicolumn{3}{c}{\\textit{Post-reform (2018--19)}} \\\\",
    "    \\cmidrule(lr){2-4} \\cmidrule(lr){5-7}",
    "    Sector & $\\mathbb{E}$ & $\\mathrm{SD}$ & $N$ & $\\mathbb{E}$ & $\\mathrm{SD}$ & $N$ \\\\",
    "    \\midrule",
    rows,
    "    \\bottomrule",
    "  \\end{tabular}",
    "  \\par\\medskip"
  )
}

# ======= 3. Compute every cell =================================================

cat("  Computing salmee_gross stats by primary sector...\n")
pa_wo <- income_stats_by_sector("indep_type", "Wage only",          "salmee_gross", "nafg010n")
pa_wi <- income_stats_by_sector("indep_type", "Wage + Independent", "salmee_gross", "nafg010n")
pa_ww <- income_stats_by_sector("indep_type", "Wage + Wage",        "salmee_gross", "nafg010n")

cat("  Computing salsee_gross stats by secondary sector...\n")
pb_wi <- income_stats_by_sector("indep_type", "Wage + Independent", "salsee_gross", "nafg010pro2n")
pb_wm <- income_stats_by_sector("micro_type", "Wage + Micro",       "salsee_gross", "nafg010pro2n")
pb_ww <- income_stats_by_sector("indep_type", "Wage + Wage",        "salsee_gross", "nafg010pro2n")

# ======= 4. Assemble full document =============================================

tex <- c(
  "\\begin{table}[htbp]",
  "  \\centering",
  "  \\small",
  "  \\caption{Income statistics by employment type and NAF-10 sector --- pre vs post 2018 reform}",
  "  \\label{tab:income_stats_by_sector}",
  "  \\par\\medskip",

  # -------- Panel A: primary earnings, primary-sector breakdown --------
  "  {\\bfseries Panel A: Primary wage earnings (\\texttt{salmee\\_gross}) by primary-job sector}\\par",
  "  \\par\\medskip",
  write_subtable(pa_wo, "Wage only"),
  write_subtable(pa_wi, "Wage + Independent"),
  write_subtable(pa_ww, "Wage + Wage"),

  "  \\clearpage",

  # -------- Panel B: secondary earnings, secondary-sector breakdown --------
  "  {\\bfseries Panel B: Secondary earnings (\\texttt{salsee\\_gross}) by secondary-job sector}\\par",
  "  \\par\\medskip",
  write_subtable(pb_wi, "Wage + Independent"),
  write_subtable(pb_wm, "Wage + Micro"),
  write_subtable(pb_ww, "Wage + Wage"),

  # -------- Notes --------
  "  \\begin{minipage}{0.95\\linewidth}",
  "    \\footnotesize",
  "    \\textit{Notes:} First-wave observations only (\\texttt{rga}=1). Weights: \\texttt{extridf}. Window: 2016-Q1 to 2019-Q4; pre = 2016-17, post = 2018-19. ",
  "    Panel A breaks by \\texttt{nafg010n} (primary-job NAF-10); Panel B breaks by \\texttt{nafg010pro2n} (secondary-job NAF-10). AZ (agriculture, forestry, fishing) is excluded across the pipeline. ",
  "    Empty / NA sector cells appear as ``---'' and are dropped from the denominator. ",
  "    Gross correction applied as in Table~\\ref{tab:income_stats_by_type}. ",
  "    $\\mathbb{E}$: weighted mean (monthly, gross \\euro{}). $\\mathrm{SD}$: weighted standard deviation (monthly, gross \\euro{}).",
  "  \\end{minipage}",
  "\\end{table}"
)

out_tex <- file.path(output_dir, "table_income_stats_by_sector.tex")
writeLines(tex, out_tex)
cat(paste0("   Table: ", basename(out_tex), "\n"))
write_standalone_tex(paste(tex, collapse = "\n"),
                     sub("\\.tex$", "_standalone.tex", out_tex),
                     orientation = "portrait_compact")
compile_pdf("income_stats_by_sector", output_dir, file_prefix = "table")

cat("\n========================================\n")
cat("Income statistics by sector — completed!\n")
cat("  output/EDA/table_income_stats_by_sector.pdf\n")
cat("========================================\n")

# === EDA: Balance tables by indep_type, pre and post reform ===================
# Two tables (pre-reform / post-reform), each comparing indep_type categories on:
#   age, gender, children, underemployment, education, CSP of primary job,
#   sector of primary job, salmee_gross, salsee_gross, revent.
# Sample   : acteu %in% ACTEU_FILTER, age >= 15, age < 65, non-NA indep_type
# Window   : 2016-Q1 to 2019-Q4 (pre = 2016-17, post = 2018-19)
# Weights  : extri (cross-sectional)
# Outputs  : table_balance_pre_reform.tex/.pdf
#             table_balance_post_reform.tex/.pdf
# =============================================================================

cat("Starting EDA: balance tables by indep_type...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

# =============================================================================
# 0. Config
# =============================================================================

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")

# Indep_type levels and abbreviated LaTeX column headers (no line breaks in \shortstack)
types <- c("Wage only", "Independent only", "Wage + Wage",
           "Wage + Independent", "Independent + Wage", "Independent + Independent")

col_headers <- c(
  "Wage\\\\only",
  "Indep.\\\\only",
  "Wage +\\\\Wage",
  "Wage +\\\\Indep.",
  "Indep. +\\\\Wage",
  "Indep. +\\\\Indep."
)

# =============================================================================
# 1. Build working data frame
# =============================================================================

cat("  Building working data frame...\n")

educ_levels <- c(
  "High ($\\geq$ licence)",
  "Upper-interm. (bac+2)",
  "Upper-sec. (bac)",
  "Lower-sec. or below",
  "Non renseign\\'{e}"
)
educ_raw <- c("High", "UpperInterm", "UpperSec", "LowerSec", "NonRens")

csp_levels <- c(
  "Agriculteurs",
  "Artisans / comm. / CEOs",
  "Cadres / PIS",
  "Prof. interm\\'{e}diaires",
  "Employ\\'{e}s",
  "Ouvriers"
)
csp_raw <- as.character(1:6)

sector_levels <- c(
  "Agriculture",
  "Industry \\& Constr.",
  "Trade / transport / hospitality",
  "Business services \\& finance",
  "Public / social / other"
)
sector_raw <- c("AZ", "BEFZ", "GI", "JZLZMN", "OQRU")  # tags only; recode below

df_base <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    !is.na(indep_type),
    !is.na(extri),
    date >= win_start, date <= win_end
  ) |>
  mutate(
    period = if_else(date < reform_date, "pre", "post"),

    female        = as.integer(sexe == 2L),
    # stplc: wants more hours (1=yes, 2=no); NA = not applicable
    underemployed_stplc   = if_else(stplc %in% c(1L, 2L),
                                    as.integer(stplc == 1L), NA_integer_),
    # sousempl: INSEE sous-emploi (1/2/3 = underemployed, NA = not underemployed)
    underemployed_sousempl = as.integer(!is.na(sousempl) & sousempl %in% c(1L, 2L, 3L)),

    educ4 = case_when(
      dip %in% c("10","12","21","22") ~ "High",
      dip %in% c("30","31","32","33") ~ "UpperInterm",
      dip %in% c("41","42","43","44") ~ "UpperSec",
      dip %in% c("50","60","70","71") ~ "LowerSec",
      TRUE                            ~ "NonRens"
    ),

    csp1 = case_when(
      as.integer(csp) %/% 10L == 1L ~ "1",
      as.integer(csp) %/% 10L == 2L ~ "2",
      as.integer(csp) %/% 10L == 3L ~ "3",
      as.integer(csp) %/% 10L == 4L ~ "4",
      as.integer(csp) %/% 10L == 5L ~ "5",
      as.integer(csp) %/% 10L == 6L ~ "6",
      TRUE                           ~ NA_character_
    ),

    sector5 = case_when(
      nafg010n == "AZ"                          ~ "AZ",
      nafg010n %in% c("BE", "FZ")              ~ "BEFZ",
      nafg010n == "GI"                          ~ "GI",
      nafg010n %in% c("JZ", "KZ", "LZ", "MN") ~ "JZLZMN",
      nafg010n %in% c("OQ", "RU")              ~ "OQRU",
      TRUE                                      ~ NA_character_
    )
  )

# =============================================================================
# 2. Compute balance stats for one period
# =============================================================================

compute_balance <- function(df_p) {
  # Helper: weighted proportion (%) within indep_type, NA-filtered per variable
  wpct <- function(df_sub, expr_chr) {
    df_sub |>
      group_by(indep_type) |>
      summarise(v = weighted.mean(!!rlang::parse_expr(expr_chr),
                                  extri, na.rm = TRUE) * 100,
                .groups = "drop")
  }

  # N (unweighted)
  n_tbl <- df_p |>
    group_by(indep_type) |>
    summarise(v = format(n(), big.mark = ","), .groups = "drop")

  # Continuous
  age_tbl <- df_p |>
    group_by(indep_type) |>
    summarise(v = sprintf("%.1f", weighted.mean(age, extri, na.rm=T)), .groups="drop")

  child_tbl <- df_p |>
    filter(!is.na(nbenfind)) |>
    group_by(indep_type) |>
    summarise(v = sprintf("%.2f", weighted.mean(nbenfind, extri, na.rm=T)), .groups="drop")

  # Binary
  fem_tbl <- df_p |>
    group_by(indep_type) |>
    summarise(v = sprintf("%.1f", weighted.mean(female, extri, na.rm=T) * 100),
              .groups="drop")

  # Underemployed — stplc (only among stplc-valid obs)
  unemp_tbl <- df_p |>
    filter(!is.na(underemployed_stplc)) |>
    group_by(indep_type) |>
    summarise(v = sprintf("%.1f", weighted.mean(underemployed_stplc, extri, na.rm=T) * 100),
              .groups="drop")

  # Underemployed — sousempl (INSEE definition; all obs included, NA = not underemployed)
  unemp_sousempl_tbl <- df_p |>
    group_by(indep_type) |>
    summarise(v = sprintf("%.1f", weighted.mean(underemployed_sousempl, extri, na.rm=T) * 100),
              .groups="drop")

  # Education
  educ_tbls <- lapply(educ_raw, function(lv) {
    df_p |>
      filter(!is.na(educ4)) |>
      group_by(indep_type) |>
      summarise(v = sprintf("%.1f", weighted.mean(educ4 == lv, extri, na.rm=T) * 100),
                .groups="drop")
  })
  names(educ_tbls) <- educ_raw

  # CSP
  csp_tbls <- lapply(csp_raw, function(lv) {
    df_p |>
      filter(!is.na(csp1)) |>
      group_by(indep_type) |>
      summarise(v = sprintf("%.1f", weighted.mean(csp1 == lv, extri, na.rm=T) * 100),
                .groups="drop")
  })
  names(csp_tbls) <- csp_raw

  # Sector
  sec_tbls <- lapply(sector_raw, function(lv) {
    df_p |>
      filter(!is.na(sector5)) |>
      group_by(indep_type) |>
      summarise(v = sprintf("%.1f", weighted.mean(sector5 == lv, extri, na.rm=T) * 100),
                .groups="drop")
  })
  names(sec_tbls) <- sector_raw

  # ── Income: salmee_gross (monthly wage, gross) ──
  # Available for wage-earners: "Wage only" and "Wage + *" categories.
  salmee_tbl <- df_p |>
    filter(!is.na(salmee_gross), salmee_gross > 0, salmee < 9999998) |>
    group_by(indep_type) |>
    summarise(v = sprintf("%.0f", weighted.mean(salmee_gross, extri, na.rm=T)),
              .groups="drop")

  # ── Income: salsee_gross (monthly secondary earnings, gross) ──
  # Available for dual jobholders with a declared secondary income.
  salsee_tbl <- df_p |>
    filter(!is.na(salsee_gross), salsee_gross > 0, salsee < 9999998) |>
    group_by(indep_type) |>
    summarise(v = sprintf("%.0f", weighted.mean(salsee_gross, extri, na.rm=T)),
              .groups="drop")

  # ── Revent: annual entrepreneurial revenue brackets ──
  # Available for solo independents (first-wave, rga == 1, extridf weights).
  revent_levels <- c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J")
  revent_tbls <- lapply(revent_levels, function(lv) {
    df_p |>
      filter(rga == 1, !is.na(extridf), !is.na(revent), revent %in% revent_levels) |>
      group_by(indep_type) |>
      summarise(v = sprintf("%.1f", weighted.mean(revent == lv, extridf, na.rm=T) * 100),
                .groups="drop")
  })
  names(revent_tbls) <- revent_levels

  # Helper: extract row of formatted values in types order
  pull_row <- function(tbl) {
    sapply(types, function(tp) {
      idx <- match(tp, tbl$indep_type)
      if (is.na(idx)) "---" else tbl$v[idx]
    })
  }

  list(
    n              = pull_row(n_tbl),
    age            = pull_row(age_tbl),
    female         = pull_row(fem_tbl),
    children       = pull_row(child_tbl),
    unemp          = pull_row(unemp_tbl),
    unemp_sousempl = pull_row(unemp_sousempl_tbl),
    educ           = lapply(educ_tbls,  pull_row),
    csp            = lapply(csp_tbls,   pull_row),
    sector         = lapply(sec_tbls,   pull_row),
    salmee         = pull_row(salmee_tbl),
    salsee         = pull_row(salsee_tbl),
    revent         = lapply(revent_tbls, pull_row)
  )
}

# =============================================================================
# 3. Write balance table as LaTeX
# =============================================================================

write_balance_tex <- function(stats, period_label, slug, output_dir) {
  lb    <- " \\\\"
  ncols <- length(types)
  col_spec  <- paste0("l", paste(rep("c", ncols), collapse = ""))
  header_cells <- paste(
    sapply(col_headers, function(h) paste0("\\shortstack{", h, "}")),
    collapse = " & "
  )

  data_row <- function(label, vals) {
    paste0("  ", label, " & ", paste(vals, collapse = " & "), lb)
  }

  sec_row <- function(label) {
    paste0("  \\addlinespace[4pt]\n",
           "  \\multicolumn{", ncols + 1L, "}{l}{\\textit{", label, "}}", lb)
  }

  tex <- c(
    "\\begin{table}[htbp]", "  \\centering", "  \\footnotesize",
    paste0("  \\caption{Balance table by pluriactivity type --- ", period_label, "}"),
    paste0("  \\label{tab:balance_", slug, "}"),
    paste0("  \\begin{tabular}{", col_spec, "}"),
    "  \\toprule",
    paste0("  & ", header_cells, lb),
    "  \\midrule",

    data_row("$N$", stats$n),

    sec_row("Demographics"),
    data_row("Age (mean)", stats$age),
    data_row("Female (\\%)", stats$female),
    data_row("Children (mean)", stats$children),
    data_row("Underemployed stplc (\\%)", stats$unemp),
    data_row("Underemployed sousempl (\\%)", stats$unemp_sousempl),

    sec_row("Education (\\%)"),
    mapply(data_row, label = paste0("\\quad ", educ_levels),
           vals = stats$educ, SIMPLIFY = FALSE, USE.NAMES = FALSE),

    sec_row("CSP of primary job (\\%)"),
    mapply(data_row, label = paste0("\\quad ", csp_levels),
           vals = stats$csp, SIMPLIFY = FALSE, USE.NAMES = FALSE),

    sec_row("Sector of primary job (\\%)"),
    mapply(data_row, label = paste0("\\quad ", sector_levels),
           vals = stats$sector, SIMPLIFY = FALSE, USE.NAMES = FALSE),

    sec_row("Income"),
    data_row("Avg.\\ salmee gross (\euro/mo)", stats$salmee),
    data_row("Avg.\\ salsee gross (\euro/mo)", stats$salsee),

    sec_row("Revenue bracket --- revent (\\%)"),
    data_row("\\quad $<$6k\euro",       stats$revent[["A"]]),
    data_row("\\quad 6--10k\euro",      stats$revent[["B"]]),
    data_row("\\quad 10--15k\euro",     stats$revent[["C"]]),
    data_row("\\quad 15--20k\euro",     stats$revent[["D"]]),
    data_row("\\quad 20--25k\euro",     stats$revent[["E"]]),
    data_row("\\quad 25--30k\euro",     stats$revent[["F"]]),
    data_row("\\quad 30--35k\euro",     stats$revent[["G"]]),
    data_row("\\quad 35--50k\euro",     stats$revent[["H"]]),
    data_row("\\quad 50--100k\euro",    stats$revent[["I"]]),
    data_row("\\quad $\\geq$100k\euro", stats$revent[["J"]]),

    "  \\bottomrule",
    "  \\end{tabular}",
    "  \\begin{minipage}{\\linewidth}",
    "    \\vspace{4pt} \\footnotesize",
    paste0("    \\textit{Notes:} Sample: acteu = 1, age $\\geq$ 15, ",
           period_label, ". Weighted by extri (cross-sectional)."),
    "    Underemployed stplc = stplc = 1 (souhaite travailler plus; stplc $\\in$ \\{1,2\\} only).",
    "    Underemployed sousempl = sousempl $\\in$ \\{1,2,3\\} (INSEE sous-emploi: part-time wanting more hours or technical unemployment; NA coded as not underemployed).",
    "    Education groups follow the EEC dip classification.",
    "    CSP: first-digit CS1 classification of primary job.",
    "    Sector: A10 NACE classification (nafg010n), 5 broad groups.",
    "    Avg.\\ salmee gross: mean monthly gross primary wage (net-to-gross corrected; excl.\\ sentinel 9999998). `---' = not available for that type.",
    "    Avg.\\ salsee gross: mean monthly gross secondary earnings (net-to-gross corrected; excl.\\ sentinel 9999998). `---' = not available for that type.",
    "    Revenue brackets (revent): annual entrepreneurial revenue, first-wave obs.\\ only (rga=1), weighted by extridf. Excludes refusals/don't-know. `---' = not available for that type.",
    "  \\end{minipage}",
    "\\end{table}"
  )
  tex <- unlist(tex)  # flatten any nested lists from mapply

  out <- file.path(output_dir, paste0("table_balance_", slug, ".tex"))
  writeLines(tex, out)
  cat(paste0("   Table: ", basename(out), "\n"))
  write_standalone_tex(paste(tex, collapse = "\n"),
                       sub("\\.tex$", "_standalone.tex", out))
  compile_pdf(slug, output_dir, file_prefix = "table_balance")
}

# =============================================================================
# 4. Run for pre and post reform
# =============================================================================

cat("  [1/2] Pre-reform balance table (2016-Q1 to 2017-Q4)...\n")
pre_stats <- compute_balance(df_base |> filter(period == "pre"))
write_balance_tex(pre_stats,
                  period_label = "Pre-reform (2016-Q1 to 2017-Q4)",
                  slug         = "pre_reform",
                  output_dir   = output_dir)

cat("  [2/2] Post-reform balance table (2018-Q1 to 2019-Q4)...\n")
post_stats <- compute_balance(df_base |> filter(period == "post"))
write_balance_tex(post_stats,
                  period_label = "Post-reform (2018-Q1 to 2019-Q4)",
                  slug         = "post_reform",
                  output_dir   = output_dir)

cat("\n========================================\n")
cat("Balance tables by indep_type \u2014 completed!\n")
cat("  output/EDA/table_balance_pre_reform.pdf\n")
cat("  output/EDA/table_balance_post_reform.pdf\n")
cat("========================================\n")

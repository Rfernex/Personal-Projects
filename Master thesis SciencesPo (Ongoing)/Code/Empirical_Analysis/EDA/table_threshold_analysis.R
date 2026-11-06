# === EDA: Threshold analysis — WSE and SE relative to auto-entrepreneur caps ===
#
# Compares secondary-job income / entrepreneurial revenue against the revenue
# thresholds that changed with the 2018 auto-entrepreneur reform:
#
#   Sector          Pre-reform    Post-reform
#   Services/BNC    33,200 €/yr   70,000 €/yr
#   Commerce        82,800 €/yr  170,000 €/yr
#
# Panel A — WSE (Wage + Self-Employed, both indep_type and micro_type):
#   Income proxy : salsee_gross × 12 (annualised gross monthly SALSEE)
#   Sector       : nafg010pro2n (secondary job sector)
#   Limitation   : SALSEE is income, not revenue; underestimates CA for
#                  traditional independents (see 1.67 gross-up caveat).
#
# Panel B — SE (Independent only / Micro only):
#   Revenue      : revent categorical (annual revenue brackets A–J)
#   Sector       : nafg010n (primary job sector; nafg010pro2n is NA for SE)
#   Limitation   : REVENT brackets do not align exactly with thresholds;
#                  ambiguous brackets are reported separately.
#
# Sector classification (both panels):
#   "Commerce"        : nafg010pro2n / nafg010n == "GI"
#                       (incl. transport — caveat noted in footnote)
#   "Services & other": AZ, BE, FZ, JZ, KZ, LZ, MN, OQ
#   "Unknown"         : "00" or NA — excluded from threshold comparison
#
# Sample   : rga == 1, acteu %in% ACTEU_FILTER, age >= 15, age < 65
# Window   : 2016-Q1 to 2019-Q4
# Weights  : extridf
# Output   : table_threshold_analysis.tex / _standalone.tex / .pdf
# =============================================================================

cat("Starting EDA: threshold analysis (WSE/SE vs reform caps)...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

# =============================================================================
# 0. Config
# =============================================================================

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")

# Annual revenue thresholds (€)
THR <- list(
  services_pre  =  33200,
  services_post =  70000,
  commerce_pre  =  82800,
  commerce_post = 170000
)

# REVENT bracket midpoints and bounds (used for SE zone assignment)
# A=<6k, B=6-10k, C=10-15k, D=15-20k, E=20-25k, F=25-30k,
# G=30-35k, H=35-50k, I=50-100k, J=>=100k
revent_valid  <- c("A","B","C","D","E","F","G","H","I","J")
revent_labels <- c(
  A="<6k", B="6–10k", C="10–15k", D="15–20k", E="20–25k",
  F="25–30k", G="30–35k", H="35–50k", I="50–100k", J="≥100k"
)

# Lower/upper bounds for each REVENT bracket (Inf for open upper)
revent_lo <- c(A=0,     B=6000,  C=10000, D=15000, E=20000,
               F=25000, G=30000, H=35000, I=50000, J=100000)
revent_hi <- c(A=6000,  B=10000, C=15000, D=20000, E=25000,
               F=30000, G=35000, H=50000, I=100000, J=Inf)

# =============================================================================
# 1. Sector assignment helper
# =============================================================================

# Returns "commerce", "services", or NA_character_ given a NAF-10 sector code.
assign_sector <- function(code_vec) {
  dplyr::case_when(
    code_vec == "GI"                                              ~ "Commerce",
    code_vec %in% c("AZ","BE","FZ","JZ","KZ","LZ","MN","OQ")    ~ "Services & other",
    TRUE                                                          ~ NA_character_
  )
}

# =============================================================================
# 2. Threshold zone for a continuous annual income (WSE)
# =============================================================================

# Given annualised gross SALSEE and sector, returns one of:
#   "Below pre-reform", "Between thresholds", "Above post-reform"
assign_zone_continuous <- function(annual, sector) {
  thr_pre  <- ifelse(sector == "Commerce", THR$commerce_pre,  THR$services_pre)
  thr_post <- ifelse(sector == "Commerce", THR$commerce_post, THR$services_post)
  dplyr::case_when(
    annual <  thr_pre  ~ "Below pre-reform",
    annual >= thr_post ~ "Above post-reform",
    TRUE               ~ "Between thresholds"
  )
}

# =============================================================================
# 3. Threshold zone for REVENT brackets (SE)
#    Returns "Below", "Ambiguous-pre", "Between", "Ambiguous-post", "Above",
#    where "Ambiguous-*" means the bracket straddles the threshold.
# =============================================================================

assign_zone_revent <- function(revent_code, sector) {
  lo   <- revent_lo[revent_code]
  hi   <- revent_hi[revent_code]
  thr_pre  <- ifelse(sector == "Commerce", THR$commerce_pre,  THR$services_pre)
  thr_post <- ifelse(sector == "Commerce", THR$commerce_post, THR$services_post)

  dplyr::case_when(
    hi  <= thr_pre               ~ "Below pre-reform",
    lo  >= thr_post              ~ "Above post-reform",
    lo  >= thr_pre & hi <= thr_post ~ "Between thresholds",
    lo  <  thr_pre & hi >  thr_pre  ~ "Ambiguous (pre-reform threshold)",
    lo  <  thr_post & hi > thr_post ~ "Ambiguous (post-reform threshold)",
    TRUE                         ~ "Between thresholds"  # fully within interval
  )
}

zone_levels <- c("Below pre-reform", "Ambiguous (pre-reform threshold)",
                 "Between thresholds", "Ambiguous (post-reform threshold)",
                 "Above post-reform")

# =============================================================================
# 4. PANEL A — WSE threshold analysis (salsee_gross annualised per individual)
# =============================================================================

cat("\nPanel A: WSE threshold analysis (annualised salsee_gross)...\n")

# SALSEE is recorded only at wave 1 (rga==1) and wave 6 (rga==6).
# Strategy:
#   Step 1 — collect all wave-1 and wave-6 WSE observations within the window.
#   Step 2 — average the monthly SALSEE across available waves PER INDIVIDUAL
#             PER PERIOD, then × 12. This reduces noise vs. a single-wave snapshot
#             and is period-specific (pre-reform obs used only for pre-reform
#             comparison, post-reform obs only for post-reform comparison).
#   Step 3 — one row per person per period for the threshold classification.
# Weight: extridf is individual-level (constant across waves); first() is used
#         after grouping — any tie-breaking is benign.

wse_raw <- df_arrow |>
  filter(
    rga    %in% c(1L, 6L),          # both waves where SALSEE is recorded
    acteu %in% ACTEU_FILTER,
    age    >= 15L, age < 65L,
    date   >= win_start,
    date   <= win_end,
    !is.na(extridf),
    (
      (!is.na(indep_type) & indep_type == "Wage + Independent") |
      (!is.na(micro_type) & micro_type == "Wage + Micro")
    ),
    !is.na(salsee_gross),
    salsee_gross > 0,
    salsee < 9999998,
    !is.na(nafg010pro2n)
  ) |>
  mutate(
    period   = factor(
      if_else(date < reform_date, "Pre-reform (2016–17)", "Post-reform (2018–19)"),
      levels = c("Pre-reform (2016–17)", "Post-reform (2018–19)")
    ),
    wse_type = case_when(
      !is.na(indep_type) & indep_type == "Wage + Independent" ~ "Wage + Independent",
      !is.na(micro_type) & micro_type == "Wage + Micro"       ~ "Wage + Micro"
    ),
    sector   = assign_sector(nafg010pro2n)
  ) |>
  filter(!is.na(sector))

# One row per person per period: within-period mean monthly SALSEE × 12
wse_indiv <- wse_raw |>
  group_by(individual_id, period, sector) |>
  summarise(
    annual_gross = mean(salsee_gross, na.rm = TRUE) * 12,
    extridf      = first(extridf),
    n_waves      = n(),              # diagnostic: 1 or 2 waves available
    .groups      = "drop"
  ) |>
  mutate(zone = assign_zone_continuous(annual_gross, sector))

cat(sprintf("   WSE: %s person-period obs (%s with 2 waves, %s with 1 wave).\n",
            format(nrow(wse_indiv), big.mark = ","),
            format(sum(wse_indiv$n_waves == 2L), big.mark = ","),
            format(sum(wse_indiv$n_waves == 1L), big.mark = ",")))

wse_table <- wse_indiv |>
  group_by(period, sector, zone) |>
  summarise(w = sum(extridf, na.rm = TRUE), n = n(), .groups = "drop") |>
  group_by(period, sector) |>
  mutate(
    total_w = sum(w),
    share   = w / total_w * 100
  ) |>
  ungroup()

cat("   WSE table computed.\n")

# =============================================================================
# 5. PANEL B — SE threshold analysis (REVENT)
# =============================================================================

cat("Panel B: SE threshold analysis (revent)...\n")

se_raw <- df_arrow |>
  filter(
    rga    == 1L,
    acteu %in% ACTEU_FILTER,
    age    >= 15L, age < 65L,
    date   >= win_start,
    date   <= win_end,
    !is.na(extridf),
    (
      (!is.na(indep_type) & indep_type == "Independent only") |
      (!is.na(micro_type) & micro_type == "Micro only")
    ),
    revent %in% revent_valid,
    !is.na(nafg010n)
  ) |>
  mutate(
    period   = factor(
      if_else(date < reform_date, "Pre-reform (2016–17)", "Post-reform (2018–19)"),
      levels = c("Pre-reform (2016–17)", "Post-reform (2018–19)")
    ),
    se_type  = case_when(
      !is.na(indep_type) & indep_type == "Independent only" ~ "Independent only",
      !is.na(micro_type) & micro_type == "Micro only"       ~ "Micro only"
    ),
    sector   = assign_sector(nafg010n),
    revent   = as.character(revent)
  ) |>
  filter(!is.na(sector)) |>
  mutate(zone = assign_zone_revent(revent, sector))

se_table <- se_raw |>
  group_by(period, sector, zone) |>
  summarise(w = sum(extridf, na.rm = TRUE), n = n(), .groups = "drop") |>
  group_by(period, sector) |>
  mutate(
    total_w = sum(w),
    share   = w / total_w * 100,
    total_n = sum(n)
  ) |>
  ungroup()

cat("   SE table computed.\n")

# =============================================================================
# 6. Helper: format one panel's data into a LaTeX sub-table block
#    Rows = zones, Cols = period × sector combinations
# =============================================================================

fmt_cell <- function(share, n) {
  if (is.na(share) || n == 0) return("---")
  paste0(sprintf("%.1f", share), "\\%")
}

build_panel_latex <- function(tbl, zones_use, panel_label, ncols_header,
                              col_header_lines) {
  # tbl must have: period, sector, zone, share, n, total_n
  periods  <- c("Pre-reform (2016–17)", "Post-reform (2018–19)")
  sectors  <- c("Services & other", "Commerce")
  col_keys <- expand.grid(period = periods, sector = sectors,
                          stringsAsFactors = FALSE)

  lb <- " \\\\"

  rows <- lapply(zones_use, function(z) {
    cells <- sapply(seq_len(nrow(col_keys)), function(i) {
      p <- col_keys$period[i]; s <- col_keys$sector[i]
      row <- tbl[tbl$period == p & tbl$sector == s & tbl$zone == z, ]
      if (nrow(row) == 0) return("---")
      fmt_cell(row$share, row$n)
    })
    paste0("    \\quad ", z, " & ", paste(cells, collapse = " & "), lb)
  })

  n_row_cells <- sapply(seq_len(nrow(col_keys)), function(i) {
    p <- col_keys$period[i]; s <- col_keys$sector[i]
    sub <- tbl[tbl$period == p & tbl$sector == s, ]
    if (nrow(sub) == 0) return("---")
    format(sub$total_n[1], big.mark = ",")
  })

  c(
    paste0("  \\textit{", panel_label, "}\\\\[2pt]"),
    paste0("  \\begin{tabular}{l", strrep("c", ncols_header), "}"),
    "    \\toprule",
    col_header_lines,
    "    \\midrule",
    unlist(rows),
    paste0("    \\addlinespace[2pt]"),
    paste0("    $N$ (unweighted) & ", paste(n_row_cells, collapse = " & "), lb),
    "    \\bottomrule",
    "  \\end{tabular}"
  )
}

# Column headers: Pre-reform × (Services | Commerce), Post-reform × (Services | Commerce)
ncols  <- 4L
hdr1   <- paste0(
  "    & \\multicolumn{2}{c}{\\textit{Pre-reform (2016--17)}}",
  " & \\multicolumn{2}{c}{\\textit{Post-reform (2018--19)}} \\\\"
)
hdr2   <- paste0(
  "    \\textit{Zone}",
  " & \\textit{Services} & \\textit{Commerce}",
  " & \\textit{Services} & \\textit{Commerce} \\\\"
)
cmidrule <- "    \\cmidrule(lr){2-3} \\cmidrule(lr){4-5}"

col_hdr <- c(hdr1, cmidrule, hdr2)

wse_zones <- c("Below pre-reform", "Between thresholds", "Above post-reform")
se_zones  <- zone_levels   # includes ambiguous brackets

panel_a <- build_panel_latex(
  wse_table, wse_zones,
  "Panel A: WSE (Wage + Self-Employed) --- annualised gross SALSEE proxy",
  ncols, col_hdr
)

panel_b <- build_panel_latex(
  se_table, se_zones,
  "Panel B: SE (Self-Employed only) --- REVENT annual revenue brackets",
  ncols, col_hdr
)

# =============================================================================
# 7. Assemble full LaTeX table
# =============================================================================

lb <- " \\\\"

tex <- c(
  "\\begin{table}[htbp]",
  "  \\centering",
  "  \\small",
  "  \\caption{Distribution of WSE and SE workers relative to auto-entrepreneur revenue thresholds}",
  "  \\label{tab:threshold_analysis}",
  "  \\\\[4pt]",
  panel_a,
  "  \\\\[8pt]",
  panel_b,
  "  \\begin{minipage}{0.95\\linewidth}",
  "    \\vspace{4pt} \\footnotesize",
  "    \\textit{Notes:} First-wave observations only (\\texttt{rga} = 1). Weights: \\texttt{extridf}.",
  "    Window: 2016-Q1 to 2019-Q4.",
  paste0(
    "    Thresholds (annual revenue, \\euro{}): Services/BNC --- pre: ",
    format(THR$services_pre, big.mark=","), "; post: ",
    format(THR$services_post, big.mark=","),
    ". Commerce --- pre: ",
    format(THR$commerce_pre, big.mark=","), "; post: ",
    format(THR$commerce_post, big.mark=","), "."
  ),
  "    \\textit{Sector}: \\texttt{GI} (Commerce de gros/détail, transports, h\\^{o}tellerie) $\\to$ Commerce threshold.",
  "    Caution: transport workers within \\texttt{GI} should use the Services threshold but cannot be separately identified.",
  "    \\textit{Panel A}: annual income proxy = mean of available wave-1 and wave-6 \\texttt{salsee\\_gross} observations within the period $\\times$ 12 (one estimate per person per period). Net declarations grossed up by 1.30 (Wage+Micro) or 1.67 (Wage+Independent). SALSEE measures income, not revenue (CA); the proxy understates true CA, particularly for traditional independents where business expenses are not reflected. $N$ = unique persons.",
  "    \\textit{Panel B}: \\texttt{revent} brackets A--J; ``Ambiguous'' rows straddle a threshold (bracket spans the cut-off). REVENT is annual revenue --- directly comparable to the thresholds.",
  "    Sector from \\texttt{nafg010n} (primary activity) since SE workers have no second profession.",
  "  \\end{minipage}",
  "\\end{table}"
)

# =============================================================================
# 8. Write output
# =============================================================================

out_tex <- file.path(output_dir, "table_threshold_analysis.tex")
writeLines(tex, out_tex)
cat(paste0("   Table: ", basename(out_tex), "\n"))
write_standalone_tex(paste(tex, collapse = "\n"),
                     sub("\\.tex$", "_standalone.tex", out_tex))
compile_pdf("threshold_analysis", output_dir, file_prefix = "table")

cat("\n========================================\n")
cat("Threshold analysis table — completed!\n")
cat("  output/EDA/table_threshold_analysis.pdf\n")
cat("========================================\n")

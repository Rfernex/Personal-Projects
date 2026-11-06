# ======= Balance table: characteristics before and after the reform ===========
# Means of demographics and job characteristics for Wage only, Independent only,
# Micro only, Wage + Wage, Wage + Independent and Wage + Micro, 2016-17 vs 2018-19.
# salmee is blanked for Micro only (no wage job). Weights extri.
# ==============================================================================

cat("Starting EDA: combined balance tables...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

# ======= 0. Config =============================================================

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")

# Label vectors shared across tables
educ_levels <- c(
  "High ($\\geq$ licence)",
  "Upper-interm. (bac+2)",
  "Upper-sec. (bac)",
  "Lower-sec. or below",
  "Non renseign\\'{e}"
)
educ_raw <- c("High", "UpperInterm", "UpperSec", "LowerSec", "NonRens")

csp_levels <- c(
  "Artisans / comm. / CEOs",
  "Cadres / PIS",
  "Prof. interm\\'{e}diaires",
  "Employ\\'{e}s",
  "Ouvriers"
)
csp_raw <- as.character(2:6)

sector_levels <- c(
  "Industry \\& Constr.",
  "Trade / transport / hosp.",
  "Business serv. \\& fin.",
  "Public / social / other"
)
sector_raw <- c("BEFZ", "GI", "JZLZMN", "OQRU")

revent_levels <- c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J")
revent_labels <- c(
  "$<$6k\\euro",
  "6--10k\\euro",
  "10--15k\\euro",
  "15--20k\\euro",
  "20--25k\\euro",
  "25--30k\\euro",
  "30--35k\\euro",
  "35--50k\\euro",
  "50--100k\\euro",
  "$\\geq$100k\\euro"
)

# ======= 1. Build working data frames (one per classification) =================

cat("  Building working data frames...\n")

make_base <- function(df, type_col) {
  df |>
    filter(
      acteu %in% ACTEU_FILTER,
      !is.na(age), age >= 15L, age < 65L,
      !is.na(.data[[type_col]]),
      !is.na(extri),
      date >= win_start, date <= win_end
    ) |>
    mutate(
      period = if_else(date < reform_date, "pre", "post"),
      cat    = .data[[type_col]],   # unified column name
      female = as.integer(sexe == 2L),
      underemployed_stplc   = if_else(stplc %in% c(1L, 2L),
                                      as.integer(stplc == 1L), NA_integer_),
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
}

df_indep <- make_base(df_arrow, "indep_type")
df_micro <- make_base(df_arrow, "micro_type")

# ======= 2. Compute balance stats for one (category, period) slice =============

compute_stats <- function(df_slice) {
  n_val  <- format(nrow(df_slice), big.mark = ",")
  w      <- df_slice$extri

  age_val   <- sprintf("%.1f", weighted.mean(df_slice$age, w, na.rm = TRUE))
  fem_val   <- sprintf("%.1f", weighted.mean(df_slice$female, w, na.rm = TRUE) * 100)

  child_sub <- df_slice |> filter(!is.na(nbenfind))
  child_val <- if (nrow(child_sub) > 0)
    sprintf("%.2f", weighted.mean(child_sub$nbenfind, child_sub$extri, na.rm = TRUE)) else "---"

  ue_sub <- df_slice |> filter(!is.na(underemployed_stplc))
  ue_val <- if (nrow(ue_sub) > 0)
    sprintf("%.1f", weighted.mean(ue_sub$underemployed_stplc, ue_sub$extri, na.rm = TRUE) * 100) else "---"

  ue_s_val <- sprintf("%.1f", weighted.mean(df_slice$underemployed_sousempl, w, na.rm = TRUE) * 100)

  educ_sub <- df_slice |> filter(!is.na(educ4))
  educ_vals <- if (nrow(educ_sub) > 0)
    sapply(educ_raw, function(lv)
      sprintf("%.1f", weighted.mean(educ_sub$educ4 == lv, educ_sub$extri, na.rm = TRUE) * 100)
    ) else setNames(rep("---", length(educ_raw)), educ_raw)

  csp_sub <- df_slice |> filter(!is.na(csp1))
  csp_vals <- if (nrow(csp_sub) > 0)
    sapply(csp_raw, function(lv)
      sprintf("%.1f", weighted.mean(csp_sub$csp1 == lv, csp_sub$extri, na.rm = TRUE) * 100)
    ) else setNames(rep("---", length(csp_raw)), csp_raw)

  sec_sub <- df_slice |> filter(!is.na(sector5))
  sec_vals <- if (nrow(sec_sub) > 0)
    sapply(sector_raw, function(lv)
      sprintf("%.1f", weighted.mean(sec_sub$sector5 == lv, sec_sub$extri, na.rm = TRUE) * 100)
    ) else setNames(rep("---", length(sector_raw)), sector_raw)

  sal_sub <- df_slice |> filter(!is.na(salmee_gross), salmee_gross > 0, salmee < 9999998)
  sal_val <- if (nrow(sal_sub) > 0)
    sprintf("%.0f", weighted.mean(sal_sub$salmee_gross, sal_sub$extri, na.rm = TRUE)) else "---"

  sal2_sub <- df_slice |> filter(!is.na(salsee_gross), salsee_gross > 0, salsee < 9999998)
  sal2_val <- if (nrow(sal2_sub) > 0)
    sprintf("%.0f", weighted.mean(sal2_sub$salsee_gross, sal2_sub$extri, na.rm = TRUE)) else "---"

  rev_sub <- df_slice |> filter(rga == 1, !is.na(extridf), !is.na(revent),
                                revent %in% revent_levels)
  rev_vals <- if (nrow(rev_sub) > 0)
    sapply(revent_levels, function(lv)
      sprintf("%.1f", weighted.mean(rev_sub$revent == lv, rev_sub$extridf, na.rm = TRUE) * 100)
    ) else setNames(rep("---", length(revent_levels)), revent_levels)

  list(n = n_val, age = age_val, female = fem_val, children = child_val,
       unemp = ue_val, unemp_sousempl = ue_s_val,
       educ = educ_vals, csp = csp_vals, sector = sec_vals,
       salmee = sal_val, salsee = sal2_val, revent = rev_vals)
}

# ======= 3. Collect stats for a list of categories =============================

# Each category is defined by: display_name, source_df, level_value
# Returns a list of lists: stats[[cat_name]][[period]] = compute_stats(...)

collect_table_stats <- function(cat_specs) {
  stats <- list()
  for (spec in cat_specs) {
    nm  <- spec$name
    src <- spec$src
    lv  <- spec$level
    for (p in c("pre", "post")) {
      slice <- src |> filter(cat == lv, period == p)
      stats[[nm]][[p]] <- compute_stats(slice)
    }
  }
  stats
}

# ======= 4. Write LaTeX table with pre/post column pairs =======================

write_combined_tex <- function(stats, cat_specs, title, slug, output_dir,
                               include_salsee     = TRUE,
                               include_revent     = TRUE,
                               salmee_blank_cats  = character(0),
                               top_groups         = NULL) {
  lb     <- " \\\\"
  ncats  <- length(cat_specs)
  ncols  <- ncats * 2  # pre + post per category

  # Optionally blank salmee for selected categories (e.g.\ Micro only, faulty
  # data: salmee should not apply to a single micro-entrepreneur).
  if (length(salmee_blank_cats) > 0L) {
    for (nm in salmee_blank_cats) {
      if (!is.null(stats[[nm]])) {
        for (p in c("pre", "post")) stats[[nm]][[p]]$salmee <- "---"
      }
    }
  }

  # Column spec: l + ncols centered columns
  col_spec <- paste0("l", paste(rep("c", ncols), collapse = ""))

  # Optional top-level group header: top_groups is a list of list(label, n)
  # where n counts consecutive categories the label spans. Sum of n's must equal ncats.
  hdr0 <- NULL; cmidrules0 <- NULL
  if (!is.null(top_groups)) {
    parts <- sapply(top_groups, function(g)
      paste0("\\multicolumn{", g$n * 2L, "}{c}{\\textbf{", g$label, "}}"))
    hdr0 <- paste0("  & ", paste(parts, collapse = " & "), lb)
    # cmidrule per group spanning its 2n columns
    pos <- 1L
    cm  <- character(0)
    for (g in top_groups) {
      lo <- 1L + pos              # +1 for label column
      hi <- pos + g$n * 2L
      cm <- c(cm, paste0("\\cmidrule(lr){", lo, "-", hi, "}"))
      pos <- pos + g$n * 2L
    }
    cmidrules0 <- paste(cm, collapse = " ")
  }

  # Header row 1: \multicolumn{2}{c}{Cat name} for each
  hdr1_parts <- sapply(cat_specs, function(s) {
    paste0("\\multicolumn{2}{c}{\\shortstack{", s$header, "}}")
  })
  hdr1 <- paste0("  & ", paste(hdr1_parts, collapse = " & "), lb)

  # cmidrule for each pair
  cmidrules <- paste(sapply(seq_along(cat_specs), function(i) {
    lo <- 2 * i
    hi <- lo + 1
    paste0("\\cmidrule(lr){", lo, "-", hi, "}")
  }), collapse = " ")

  # Header row 2: Pre & Post repeated
  hdr2_parts <- rep("Pre & Post", ncats)
  hdr2 <- paste0("  & ", paste(hdr2_parts, collapse = " & "), lb)

  # Data row builder: label + values for each (cat, period) pair
  data_row <- function(label, field, sub_field = NULL) {
    vals <- sapply(cat_specs, function(s) {
      nm <- s$name
      pre_s  <- stats[[nm]][["pre"]]
      post_s <- stats[[nm]][["post"]]
      if (is.null(sub_field)) {
        paste0(pre_s[[field]], " & ", post_s[[field]])
      } else {
        paste0(pre_s[[field]][[sub_field]], " & ", post_s[[field]][[sub_field]])
      }
    })
    paste0("  ", label, " & ", paste(vals, collapse = " & "), lb)
  }

  sec_row <- function(label) {
    paste0("  \\addlinespace[4pt]\n",
           "  \\multicolumn{", ncols + 1L, "}{l}{\\textit{", label, "}}", lb)
  }

  # Build table body
  rows <- c(
    data_row("$N$", "n"),
    sec_row("Demographics"),
    data_row("Age (mean)", "age"),
    data_row("Female (\\%)", "female"),
    data_row("Children (mean)", "children"),
    data_row("Underempl.\\ stplc (\\%)", "unemp"),
    data_row("Underempl.\\ sousempl (\\%)", "unemp_sousempl"),
    sec_row("Education (\\%)"),
    mapply(function(lv, lab) data_row(paste0("\\quad ", lab), "educ", lv),
           educ_raw, educ_levels, SIMPLIFY = FALSE, USE.NAMES = FALSE),
    sec_row("CSP of primary job (\\%)"),
    mapply(function(lv, lab) data_row(paste0("\\quad ", lab), "csp", lv),
           csp_raw, csp_levels, SIMPLIFY = FALSE, USE.NAMES = FALSE),
    sec_row("Sector of primary job (\\%)"),
    mapply(function(lv, lab) data_row(paste0("\\quad ", lab), "sector", lv),
           sector_raw, sector_levels, SIMPLIFY = FALSE, USE.NAMES = FALSE),
    sec_row("Income"),
    data_row("Avg.\\ salmee gross (\\euro/mo)", "salmee"),
    if (include_salsee) data_row("Avg.\\ salsee gross (\\euro/mo)", "salsee") else NULL,
    if (include_revent) c(
      sec_row("Revenue bracket --- revent (\\%)"),
      mapply(function(lv, lab) data_row(paste0("\\quad ", lab), "revent", lv),
             revent_levels, revent_labels, SIMPLIFY = FALSE, USE.NAMES = FALSE)
    ) else NULL
  )

  tex <- c(
    "\\begin{table}[htbp]", "  \\centering", "  \\scriptsize",
    paste0("  \\caption{", title, "}"),
    paste0("  \\label{tab:balance_", slug, "}"),
    paste0("  \\begin{tabular}{", col_spec, "}"),
    "  \\toprule",
    if (!is.null(hdr0)) c(hdr0, paste0("  ", cmidrules0)) else NULL,
    hdr1,
    paste0("  ", cmidrules),
    hdr2,
    "  \\midrule",
    unlist(rows),
    "  \\bottomrule",
    "  \\end{tabular}",
    "  \\begin{minipage}{\\linewidth}",
    "    \\vspace{4pt} \\scriptsize",
    paste0("    \\textit{Notes:} Sample: acteu = 1, age $\\geq$ 15, ",
           "2016-Q1 to 2019-Q4. Pre = 2016--17, Post = 2018--19. ",
           "Weighted by extri (cross-sectional). ",
           "Classification from indep\\_type (traditional independent) or micro\\_type (auto-entrepreneur) as applicable."),
    "    Underempl.\\ stplc = wants more hours (stplc = 1, among stplc $\\in$ \\{1,2\\}).",
    "    Underempl.\\ sousempl = INSEE sous-emploi (sousempl $\\in$ \\{1,2,3\\}; NA = not underemployed).",
    "    Avg.\\ salmee/salsee gross: mean monthly gross earnings (net-to-gross corrected; excl.\\ sentinel 9999998). `---' = not available.",
    "    Revenue brackets (revent): annual entrepreneurial revenue, first-wave obs.\\ (rga=1), weighted by extridf.",
    "  \\end{minipage}",
    "\\end{table}"
  )
  tex <- unlist(tex)

  out <- file.path(output_dir, paste0("table_balance_", slug, ".tex"))
  writeLines(tex, out)
  cat(paste0("   Table: ", basename(out), "\n"))
  write_standalone_tex(paste(tex, collapse = "\n"),
                       sub("\\.tex$", "_standalone.tex", out))
  compile_pdf(slug, output_dir, file_prefix = "table_balance")
}

# ======= 5. Define category specs for each table ===============================

# Table 1: Single jobholding
single_specs <- list(
  list(name = "Wage only",        src = df_indep, level = "Wage only",
       header = "Wage\\\\only"),
  list(name = "Independent only",  src = df_indep, level = "Independent only",
       header = "Indep.\\\\only"),
  list(name = "Micro only",        src = df_micro, level = "Micro only",
       header = "Micro\\\\only")
)

# Table 2: Multiple jobholding, wage primary
wage_multi_specs <- list(
  list(name = "Wage + Wage",        src = df_indep, level = "Wage + Wage",
       header = "Wage +\\\\Wage"),
  list(name = "Wage + Independent",  src = df_indep, level = "Wage + Independent",
       header = "Wage +\\\\Indep."),
  list(name = "Wage + Micro",        src = df_micro, level = "Wage + Micro",
       header = "Wage +\\\\Micro")
)

# ======= 6. Compute and write ==================================================

cat("  [1/1] Unified balance table (single + multi-wage-primary)...\n")
unified_specs <- c(single_specs, wage_multi_specs)
stats_unified <- collect_table_stats(unified_specs)
write_combined_tex(stats_unified, unified_specs,
  title = "Balance table --- Single and multi-wage-primary jobholding (pre vs post reform)",
  slug  = "unified", output_dir = output_dir,
  include_salsee    = TRUE,             # salsee row preserved (NA for single jobholders)
  include_revent    = FALSE,            # revent bracket section dropped
  salmee_blank_cats = c("Micro only"),  # salmee not applicable for Micro only : faulty data
  top_groups = list(
    list(label = "Single jobholders",        n = length(single_specs)),
    list(label = "Multi (wage primary)",     n = length(wage_multi_specs))
  ))

cat("\n========================================\n")
cat("Unified balance table \u2014 completed!\n")
cat("  output/EDA/table_balance_unified.pdf\n")
cat("========================================\n")

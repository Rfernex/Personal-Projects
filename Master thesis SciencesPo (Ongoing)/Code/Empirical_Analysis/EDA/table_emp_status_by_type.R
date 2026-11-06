# ======= Hours-constraint status by job type (observations) ===================
# Counts of underemployed (stplc == 1), overemployed (stmn == 1) and neither,
# by micro_type and indep_type, 2016-17 vs 2018-19. Unweighted counts.
# ==============================================================================

cat("Starting EDA: employment-status counts by type (pre vs post)...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")

base <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    date >= win_start, date <= win_end,
    !is.na(extri)
  ) |>
  mutate(
    period = factor(if_else(date < reform_date, "Pre", "Post"),
                     levels = c("Pre", "Post")),
    status = factor(case_when(
      !is.na(stplc) & stplc == 1L ~ "Underemployed",
      !is.na(stmn)  & stmn  == 1L ~ "Overemployed",
      TRUE                        ~ "Normal"
    ), levels = c("Underemployed", "Overemployed", "Normal"))
  )

n_overlap <- sum(!is.na(base$stplc) & base$stplc == 1L &
                 !is.na(base$stmn)  & base$stmn  == 1L)
cat(sprintf("   Window 2016-Q1..2019-Q4 | n = %s | overlap stplc==1 & stmn==1: %d\n",
            format(nrow(base), big.mark = ","), n_overlap))

# Wide count table for one classification variable.
status_counts <- function(type_col) {
  base |>
    filter(!is.na(.data[[type_col]])) |>
    count(category = .data[[type_col]], period, status, name = "n") |>
    tidyr::complete(category, period, status, fill = list(n = 0)) |>
    tidyr::pivot_wider(names_from = c(period, status), values_from = n,
                       names_glue = "{period}_{status}", values_fill = 0) |>
    arrange(category) |>
    transmute(
      category,
      Pre_U = Pre_Underemployed, Pre_O = Pre_Overemployed, Pre_N = Pre_Normal,
      Pre_T = Pre_Underemployed + Pre_Overemployed + Pre_Normal,
      Post_U = Post_Underemployed, Post_O = Post_Overemployed, Post_N = Post_Normal,
      Post_T = Post_Underemployed + Post_Overemployed + Post_Normal
    )
}

m_tab <- status_counts("micro_type")
i_tab <- status_counts("indep_type")
cat("   Panel A (micro_type):\n"); print(as.data.frame(m_tab), row.names = FALSE)
cat("   Panel B (indep_type):\n"); print(as.data.frame(i_tab), row.names = FALSE)

# LaTeX assembly
fmt_n  <- function(x) formatC(x, format = "d", big.mark = ",")
lb     <- " \\\\"

panel_rows <- function(tab, panel_title) {
  rows <- c(paste0("    \\multicolumn{9}{l}{\\textit{", panel_title, "}}", lb),
            "    \\addlinespace[2pt]")
  for (k in seq_len(nrow(tab))) {
    r <- tab[k, ]
    rows <- c(rows, paste0(
      "    ", latex_escape(as.character(r$category)), " & ",
      fmt_n(r$Pre_U),  " & ", fmt_n(r$Pre_O),  " & ", fmt_n(r$Pre_N),  " & ",
      fmt_n(r$Pre_T),  " & ",
      fmt_n(r$Post_U), " & ", fmt_n(r$Post_O), " & ", fmt_n(r$Post_N), " & ",
      fmt_n(r$Post_T), lb))
  }
  rows
}

tex <- c(
  "\\begin{table}[htbp]", "  \\centering",
  "  \\caption{Employment-status counts by job type, pre vs post 2018-Q1 reform}",
  "  \\label{tab:emp_status_by_type}",
  "  \\small",
  "  \\begin{tabular}{lcccc cccc}",
  "    \\toprule",
  paste0("    & \\multicolumn{4}{c}{\\textit{Pre-reform (2016--17)}} & ",
         "\\multicolumn{4}{c}{\\textit{Post-reform (2018--19)}}", lb),
  "    \\cmidrule(lr){2-5} \\cmidrule(lr){6-9}",
  paste0("    Category & Under. & Over. & Normal & Total & ",
         "Under. & Over. & Normal & Total", lb),
  "    \\midrule",
  panel_rows(m_tab, "Panel A --- micro\\_type"),
  "    \\addlinespace[4pt]", "    \\midrule",
  panel_rows(i_tab, "Panel B --- indep\\_type"),
  "    \\bottomrule",
  "  \\end{tabular}",
  "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}", "    \\footnotesize",
  paste0("    \\textit{Notes:} Unweighted observation counts. ",
         "Underemployed $=$ \\texttt{stplc}~$=1$; Overemployed $=$ \\texttt{stmn}~$=1$; ",
         "Normal $=$ neither (\\texttt{stplc} $\\in\\{2,9,\\text{NA}\\}$ and \\texttt{stmn} $\\in\\{2,\\text{NA}\\}$). ",
         "Precedence Under~$>$~Over; the stplc/stmn overlap is empty. ",
         "Sample: acteu = 1, age $\\geq$ 15, non-AZ, 2016-Q1 to 2019-Q4. ",
         "Wage only / Wage + Wage rows coincide across panels by construction."),
  "  \\end{minipage}", "\\end{table}"
)

out_tex <- file.path(output_dir, "table_emp_status_by_type.tex")
writeLines(tex, out_tex)
cat(paste0("   Table:    ", basename(out_tex), "\n"))
write_standalone_tex(paste(tex, collapse = "\n"),
                     sub("\\.tex$", "_standalone.tex", out_tex))
compile_pdf("emp_status_by_type", output_dir, file_prefix = "table")

cat("========================================\n")
cat("EDA: employment-status counts by type — completed!\n")
cat("  output/EDA/table_emp_status_by_type.pdf\n")
cat("========================================\n")

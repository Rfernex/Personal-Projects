# === Net vs gross reporting: salmee (Wage only) & salsee (Wage + Wage) ========
#
# Requested: proportion reporting NET vs GROSS for
#   - salmee among Wage only          workers  -> coded by typsal
#   - salsee among Wage + Wage        workers  -> coded by typsec
#   code 1 = net (grossed up in the pipeline), 2 = gross, else = NA/other.
#
# Sample : rga == 1, acteu == 1, age in [15,65), income valid (>0, <9,999,998).
# Reports weighted (extridf) shares + raw counts. Writes a LaTeX table.
# Self-contained.
# =============================================================================

cat("========================================\n")
cat("Net vs gross: salmee (Wage only) & salsee (Wage + Wage)\n")
cat("========================================\n\n")

if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, tidyr, tinytex)

script_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Empirical_Analysis"
source(file.path(script_dir, "utils", "latex_helpers.R"))
parquet_path <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Data (CONFIDENTIAL)/EEmploi_2002_2013/eec2010_2024.parquet"
analysis_start_date <- as.Date("2014-04-01")
output_dir <- file.path(script_dir, "Output", "salsee_salmee_correlation")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# -----------------------------------------------------------------------------
cat("[1/3] Reading parquet...\n")
df <- open_dataset(parquet_path, format = "parquet") |>
  rename(trimester = trim, individual = noi, household = ident) |>
  select(
    annee, trimester, extridf, rga, acteu, age,
    nafg010n, nafg010pro2n, typsal, typsec, salmee, salsee,
    statuts2, statuts3, statuts4, stc, plract,
    autoent, autoenta, autoentb, autoentc, uneprof, nbtemp
  ) |>
  collect() |>
  mutate(date = as.Date(paste0(annee, "-", (trimester - 1) * 3 + 1, "-01"))) |>
  filter(date >= analysis_start_date)

cat("[2/3] Building classification...\n")
df <- df |>
  mutate(
    indep_type = factor(case_when(
      stc %in% c(2L, 4L)                                           ~ NA_character_,
      !is.na(statuts2) & statuts2 %in% c(2L, 4L)                   ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                          ~ NA_character_,
      stc == 3 & plract == 2                                       ~ "Wage only",
      stc == 1 & plract == 2                                       ~ "Independent only",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 1       ~ "Wage + Independent",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3       ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L,3L)~ "Wage + Wage",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 1       ~ "Independent + Independent",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 3       ~ "Independent + Wage",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Independent only", "Wage + Wage",
                  "Wage + Independent", "Independent + Wage",
                  "Independent + Independent"))
  )
az_drop <- (df$nafg010n %in% "AZ") | (df$nafg010pro2n %in% "AZ")
df <- df |>
  mutate(indep_type = factor(if_else(az_drop, NA_character_, as.character(indep_type)),
                             levels = levels(indep_type)))

# -----------------------------------------------------------------------------
cat("[3/3] Tabulating net vs gross...\n")

# type_col/cat_val select the population; inc_var is salmee/salsee; code_var is
# typsal (for salmee) or typsec (for salsee).
breakdown <- function(type_col, cat_val, inc_var, code_var) {
  d <- df |>
    filter(rga == 1L, acteu == 1L, age >= 15L, age < 65L, !is.na(extridf),
           !is.na(.data[[type_col]]), .data[[type_col]] == cat_val,
           !is.na(.data[[inc_var]]), .data[[inc_var]] > 0, .data[[inc_var]] < 9999998) |>
    mutate(report = case_when(
      .data[[code_var]] == 1L ~ "Net",
      .data[[code_var]] == 2L ~ "Gross",
      TRUE                    ~ "NA / other"
    ))
  tot_w <- sum(d$extridf); tot_n <- nrow(d)
  d |>
    group_by(report) |>
    summarise(w = sum(extridf), n = n(), .groups = "drop") |>
    mutate(cat = cat_val, share_w = w / tot_w * 100, tot_n = tot_n)
}

res <- bind_rows(
  breakdown("indep_type", "Wage only",   "salmee", "typsal"),
  breakdown("indep_type", "Wage + Wage", "salsee", "typsec")
) |>
  mutate(report = factor(report, levels = c("Net", "Gross", "NA / other")))

labs <- c("Wage only" = "salmee, Wage only (typsal)",
          "Wage + Wage" = "salsee, Wage + Wage (typsec)")
for (cv in c("Wage only", "Wage + Wage")) {
  cat(sprintf("\n   %s (N = %s):\n", labs[cv],
              format(res$tot_n[res$cat == cv][1], big.mark = ",")))
  sub <- res |> filter(cat == cv) |> arrange(report)
  for (i in seq_len(nrow(sub)))
    cat(sprintf("      %-11s  weighted %5.1f%%   (n = %s)\n",
                as.character(sub$report[i]), sub$share_w[i],
                format(sub$n[i], big.mark = ",")))
}

# -----------------------------------------------------------------------------
# LaTeX table
# -----------------------------------------------------------------------------
get <- function(cv, rep, col) {
  v <- res[[col]][res$cat == cv & res$report == rep]
  if (length(v) == 0) 0 else v
}
fmt_pct <- function(x) sprintf("%.1f\\%%", x)
fmt_n   <- function(x) format(x, big.mark = ",")
lb <- " \\\\"

row_rep <- function(rep) {
  paste0("    ", rep, " & ",
         fmt_pct(get("Wage only", rep, "share_w")), " & ",
         fmt_n(get("Wage only", rep, "n")), " & ",
         fmt_pct(get("Wage + Wage", rep, "share_w")), " & ",
         fmt_n(get("Wage + Wage", rep, "n")), lb)
}

tex <- c(
  "\\begin{table}[htbp]",
  "  \\centering",
  "  \\small",
  "  \\caption{Earnings reported net vs gross, by variable and pluriactivity type}",
  "  \\label{tab:salmee_salsee_net_gross}",
  "  \\par\\medskip",
  "  \\begin{tabular}{lcccc}",
  "    \\toprule",
  paste0("    & \\multicolumn{2}{c}{\\textit{\\texttt{salmee}, Wage only}} & \\multicolumn{2}{c}{\\textit{\\texttt{salsee}, Wage + Wage}}", lb),
  "    \\cmidrule(lr){2-3} \\cmidrule(lr){4-5}",
  paste0("    Reporting & Share & $n$ & Share & $n$", lb),
  paste0("    (\\texttt{typsal} / \\texttt{typsec}) & & & &", lb),
  "    \\midrule",
  row_rep("Net"),
  row_rep("Gross"),
  row_rep("NA / other"),
  "    \\midrule",
  paste0("    Total & 100.0\\% & ", fmt_n(res$tot_n[res$cat == "Wage only"][1]),
         " & 100.0\\% & ", fmt_n(res$tot_n[res$cat == "Wage + Wage"][1]), lb),
  "    \\bottomrule",
  "  \\end{tabular}",
  "  \\par\\medskip",
  "  \\begin{minipage}{0.92\\linewidth}",
  "    \\footnotesize",
  "    \\textit{Notes:} First-wave observations (\\texttt{rga} = 1), \\texttt{acteu} = 1, age $\\in[15,65)$, with a valid income value ($>0$ and $<9{,}999{,}998$). Period: 2014-Q2 onward.",
  "    \\texttt{salmee} (primary wage) is coded by \\texttt{typsal}; \\texttt{salsee} (secondary) by \\texttt{typsec}. Code 1 = net of social contributions (grossed up in the pipeline); 2 = already gross; remaining cases missing/not applicable.",
  "    Shares weighted by \\texttt{extridf}; $n$ are raw counts. Both populations from \\texttt{indep\\_type}.",
  "  \\end{minipage}",
  "\\end{table}"
)

out_tex <- file.path(output_dir, "table_salmee_salsee_net_gross.tex")
writeLines(tex, out_tex)
write_standalone_tex(paste(tex, collapse = "\n"),
                     sub("\\.tex$", "_standalone.tex", out_tex),
                     orientation = "portrait_compact")
compile_pdf("salmee_salsee_net_gross", output_dir, file_prefix = "table")
cat(paste0("\n   Table: ", basename(out_tex), "\n"))

cat("\n========================================\n")
cat("Done.\n")
cat("========================================\n")

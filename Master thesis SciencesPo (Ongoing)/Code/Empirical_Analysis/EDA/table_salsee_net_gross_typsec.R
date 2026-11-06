# === salsee net vs gross reporting (typsec) — Wage+Micro & Wage+Independent ===
#
# Requested: for salsee among Wage + Micro and Wage + Independent workers, the
# proportion reporting NET vs GROSS amounts, based on typsec.
#   typsec == 1 -> net   (grossed up in the pipeline)
#   typsec == 2 -> gross
#   else        -> NA / not applicable
#
# Sample : rga == 1, acteu == 1, age in [15,65), salsee valid (>0, <9,999,998).
# Reports both weighted (extridf) shares and raw counts. Writes a LaTeX table.
# Self-contained.
# =============================================================================

cat("========================================\n")
cat("salsee net vs gross (typsec)\n")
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
    nafg010n, nafg010pro2n, typsec, salsee,
    autoentb, autoentc, statuts2, statuts3, statuts4, stc, plract,
    autoent, autoenta, uneprof, nbtemp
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
                  "Independent + Independent")),
    micro_type = factor(case_when(
      !is.na(autoentb) | !is.na(autoentc)                          ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                          ~ NA_character_,
      stc == 3 & plract == 2                                       ~ "Wage only",
      autoent == 1 & plract == 2                                   ~ "Micro only",
      plract == 1 & stc == 3 & autoenta == 1                       ~ "Wage + Micro",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3       ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L,3L)~ "Wage + Wage",
      plract == 1 & autoent == 1 & autoenta == 1                   ~ "Micro + Micro",
      plract == 1 & autoent == 1 & statuts2 == 3                   ~ "Micro + Wage",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Micro only", "Wage + Wage", "Wage + Micro",
                  "Micro + Wage", "Micro + Micro"))
  )
az_drop <- (df$nafg010n %in% "AZ") | (df$nafg010pro2n %in% "AZ")
df <- df |>
  mutate(
    indep_type = factor(if_else(az_drop, NA_character_, as.character(indep_type)),
                        levels = levels(indep_type)),
    micro_type = factor(if_else(az_drop, NA_character_, as.character(micro_type)),
                        levels = levels(micro_type))
  )

# -----------------------------------------------------------------------------
cat("[3/3] Tabulating typsec (net vs gross)...\n")

typsec_breakdown <- function(type_col, cat_val) {
  d <- df |>
    filter(rga == 1L, acteu == 1L, age >= 15L, age < 65L, !is.na(extridf),
           !is.na(.data[[type_col]]), .data[[type_col]] == cat_val,
           !is.na(salsee), salsee > 0, salsee < 9999998) |>
    mutate(report = case_when(
      typsec == 1L ~ "Net",
      typsec == 2L ~ "Gross",
      TRUE         ~ "NA / other"
    ))
  tot_w <- sum(d$extridf); tot_n <- nrow(d)
  d |>
    group_by(report) |>
    summarise(w = sum(extridf), n = n(), .groups = "drop") |>
    mutate(cat = cat_val,
           share_w = w / tot_w * 100,
           share_n = n / tot_n * 100,
           tot_n = tot_n)
}

res <- bind_rows(
  typsec_breakdown("micro_type", "Wage + Micro"),
  typsec_breakdown("indep_type", "Wage + Independent")
) |>
  mutate(report = factor(report, levels = c("Net", "Gross", "NA / other")))

# Console summary
for (cv in c("Wage + Micro", "Wage + Independent")) {
  cat(sprintf("\n   %s (N = %s):\n", cv,
              format(res$tot_n[res$cat == cv][1], big.mark = ",")))
  sub <- res |> filter(cat == cv) |> arrange(report)
  for (i in seq_len(nrow(sub))) {
    cat(sprintf("      %-11s  weighted %5.1f%%   raw %5.1f%%  (n = %s)\n",
                as.character(sub$report[i]), sub$share_w[i], sub$share_n[i],
                format(sub$n[i], big.mark = ",")))
  }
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
         fmt_pct(get("Wage + Micro", rep, "share_w")), " & ",
         fmt_n(get("Wage + Micro", rep, "n")), " & ",
         fmt_pct(get("Wage + Independent", rep, "share_w")), " & ",
         fmt_n(get("Wage + Independent", rep, "n")), lb)
}

tex <- c(
  "\\begin{table}[htbp]",
  "  \\centering",
  "  \\small",
  "  \\caption{\\texttt{salsee} reported net vs gross (\\texttt{typsec}), by pluriactivity type}",
  "  \\label{tab:salsee_typsec}",
  "  \\par\\medskip",
  "  \\begin{tabular}{lcccc}",
  "    \\toprule",
  paste0("    & \\multicolumn{2}{c}{\\textit{Wage + Micro}} & \\multicolumn{2}{c}{\\textit{Wage + Independent}}", lb),
  "    \\cmidrule(lr){2-3} \\cmidrule(lr){4-5}",
  paste0("    \\texttt{typsec} & Share & $n$ & Share & $n$", lb),
  "    \\midrule",
  row_rep("Net"),
  row_rep("Gross"),
  row_rep("NA / other"),
  "    \\midrule",
  paste0("    Total & 100.0\\% & ", fmt_n(res$tot_n[res$cat == "Wage + Micro"][1]),
         " & 100.0\\% & ", fmt_n(res$tot_n[res$cat == "Wage + Independent"][1]), lb),
  "    \\bottomrule",
  "  \\end{tabular}",
  "  \\par\\medskip",
  "  \\begin{minipage}{0.92\\linewidth}",
  "    \\footnotesize",
  "    \\textit{Notes:} First-wave observations (\\texttt{rga} = 1), \\texttt{acteu} = 1, age $\\in[15,65)$, with a valid \\texttt{salsee} ($>0$ and $<9{,}999{,}998$). Period: 2014-Q2 onward.",
  "    \\texttt{typsec} = 1 (Net) means the secondary amount is reported net of social contributions (grossed up in the pipeline); \\texttt{typsec} = 2 (Gross) means already gross; remaining cases are missing/not applicable.",
  "    Shares are weighted by \\texttt{extridf}; $n$ are raw observation counts. Wage + Micro from \\texttt{micro\\_type}; Wage + Independent from \\texttt{indep\\_type}.",
  "  \\end{minipage}",
  "\\end{table}"
)

out_tex <- file.path(output_dir, "table_salsee_net_gross_typsec.tex")
writeLines(tex, out_tex)
write_standalone_tex(paste(tex, collapse = "\n"),
                     sub("\\.tex$", "_standalone.tex", out_tex),
                     orientation = "portrait_compact")
compile_pdf("salsee_net_gross_typsec", output_dir, file_prefix = "table")
cat(paste0("\n   Table: ", basename(out_tex), "\n"))

cat("\n========================================\n")
cat("Done.\n")
cat("========================================\n")

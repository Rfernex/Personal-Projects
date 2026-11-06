# ======= Quarterly transition matrices (micro_type, 2016-2017) ================
# Same as transition_matrices_quarterly.R with the micro states.
# Unemployment is added as a state in the all-actives variant.
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
library(arrow)
library(dplyr)
library(tidyr)

include_unemployment <- exists("ACTEU_FILTER") && (2L %in% ACTEU_FILTER)

# Paths
parquet_path <- EEC_PARQUET
out_dir <- output_dir
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# Load data
raw <- open_dataset(parquet_path, format = "parquet") |>
  rename(trimester = trim, individual = noi, household = ident) |>
  select(annee, trimester, plract, stc, autoent, autoenta, autoentb, autoentc,
         statuts2, statuts3, statuts4, uneprof, nbtemp,
         nafg010n, nafg010pro2n, acteu, household, individual) |>
  mutate(date = as.Date(paste0(annee, "-", (trimester - 1) * 3 + 1, "-01"))) |>
  collect() |>
  mutate(individual_id = paste0(household, "_", individual))

# Classify micro_type (mirrors main.R + AZ exclusion)
base <- raw |>
  mutate(
    micro_type = case_when(
      !is.na(autoentb) | !is.na(autoentc)                                  ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                                   ~ NA_character_,
      stc == 3 & plract == 2                                                 ~ "Wage only",
      autoent == 1 & plract == 2                                             ~ "Micro only",
      plract == 1 & stc == 3 & autoenta == 1                                 ~ "Wage + Micro",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3L                ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)        ~ "Wage + Wage",
      plract == 1 & autoent == 1 & autoenta == 1                             ~ "Micro + Micro",
      plract == 1 & autoent == 1 & statuts2 == 3L                            ~ "Micro + Wage",
      TRUE                                                                    ~ NA_character_
    ),
    # AZ exclusion: drop if primary OR secondary sector is AZ.
    micro_type = if_else(nafg010n %in% "AZ" | nafg010pro2n %in% "AZ",
                         NA_character_, micro_type)
  )

if (include_unemployment) {
  base <- base |>
    mutate(micro_type = if_else(!is.na(acteu) & acteu == 2L,
                                "Unemployed", micro_type))
}

# States of interest
target_states <- c("Wage only", "Wage + Wage", "Wage + Micro", "Micro only")
if (include_unemployment) target_states <- c(target_states, "Unemployed")

# Compute lagged state and filter to 2016Q1-2017Q4
transitions <- base |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  mutate(prev_state = lag(micro_type, 1)) |>
  ungroup() |>
  filter(
    !is.na(prev_state),
    !is.na(micro_type),
    micro_type %in% target_states,
    prev_state %in% target_states,
    date >= as.Date("2016-01-01"),
    date <= as.Date("2017-10-01")
  ) |>
  mutate(
    quarter_label = paste0(format(date, "%Y"), "Q", ((as.integer(format(date, "%m")) - 1) %/% 3) + 1)
  )

quarter_dates <- seq.Date(as.Date("2016-01-01"), as.Date("2017-10-01"), by = "3 months")
quarter_labels <- paste0(format(quarter_dates, "%Y"), "Q",
                         ((as.integer(format(quarter_dates, "%m")) - 1) %/% 3) + 1)

build_matrix <- function(df, quarter) {
  df_q <- df |> filter(quarter_label == quarter)
  counts <- df_q |>
    count(prev_state, micro_type, name = "n") |>
    complete(prev_state = target_states,
             micro_type = target_states,
             fill = list(n = 0))
  counts |>
    pivot_wider(names_from = micro_type, values_from = n, values_fill = 0) |>
    arrange(match(prev_state, target_states)) |>
    select(prev_state, all_of(target_states))
}

matrices <- setNames(
  lapply(quarter_labels, build_matrix, df = transitions),
  quarter_labels
)

# LaTeX helpers
col_labels <- c("Wage only", "Wage + Wage", "Wage + Micro", "Micro only")
if (include_unemployment) col_labels <- c(col_labels, "Unemployed")
row_labels <- col_labels
n_states   <- length(target_states)
col_align  <- paste0("l", paste(rep("r", n_states), collapse = ""))

write_matrix_tex <- function(mat, quarter, con) {
  header_cols <- paste(col_labels, collapse = " & ")
  writeLines(c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    paste0("\\caption{Employment state transitions (micro\\_type) --- ", quarter, "}"),
    paste0("\\begin{tabular}{", col_align, "}"),
    "\\toprule",
    paste0("From $\\backslash$ To & ", header_cols, " \\\\"),
    "\\midrule"
  ), con)

  for (i in seq_len(nrow(mat))) {
    row_vals <- as.integer(mat[i, target_states])
    writeLines(
      paste0(row_labels[i], " & ",
             paste(format(row_vals, big.mark = ","), collapse = " & "),
             " \\\\"),
      con
    )
  }
  col_totals <- colSums(mat[, target_states])
  writeLines(c(
    "\\midrule",
    paste0("\\textbf{Total} & ",
           paste(paste0("\\textbf{", format(col_totals, big.mark = ","), "}"), collapse = " & "),
           " \\\\"),
    "\\bottomrule",
    "\\end{tabular}",
    "\\vspace{2mm}",
    "\\begin{minipage}{0.9\\linewidth}",
    "\\footnotesize Rows = state in previous quarter; columns = state in current quarter.",
    "Excluded if prior quarter state is undefined (first observation or previously unclassified).",
    "Classification based on \\texttt{micro\\_type}; AZ-sector observations excluded on either primary or secondary side.",
    "\\end{minipage}",
    "\\end{table}"
  ), con)
}

tex_name <- "transition_matrices_quarterly_micro.tex"
tex_path <- file.path(out_dir, tex_name)
pdf_name <- "transition_matrices_quarterly_micro.pdf"

con <- file(tex_path, open = "wt")
writeLines(c(
  "\\documentclass[11pt,a4paper]{article}",
  "\\usepackage[margin=2cm]{geometry}",
  "\\usepackage{booktabs}",
  "\\usepackage[T1]{fontenc}",
  "\\begin{document}",
  "\\begin{center}",
  "{\\large\\bfseries Quarterly Employment State Transition Matrices (micro\\_type)}\\\\[4pt]",
  "{\\normalsize 2016Q1 -- 2017Q4 $\\cdot$ \\texttt{micro\\_type} (auto-entrepreneur classification)}",
  "\\end{center}",
  "\\vspace{6pt}"
), con)
for (i in seq_along(quarter_labels)) {
  write_matrix_tex(matrices[[quarter_labels[i]]], quarter_labels[i], con)
  if (i < length(quarter_labels)) writeLines("\\clearpage", con)
}
writeLines("\\end{document}", con)
close(con)

cat("TeX written:", tex_path, "\n")
pdflatex <- Sys.which("pdflatex")
if (pdflatex == "") {
  cat("pdflatex not found - TeX file at:", tex_path, "\n")
} else {
  old_wd <- getwd(); on.exit(setwd(old_wd), add = TRUE); setwd(out_dir)
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_name))
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_name))
  pdf_path <- file.path(out_dir, pdf_name)
  if (file.exists(pdf_path)) cat("PDF compiled:", pdf_path, "\n")
}

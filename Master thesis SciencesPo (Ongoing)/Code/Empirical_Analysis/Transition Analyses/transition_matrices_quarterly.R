# ======= Quarterly transition matrices (indep_type, 2016-2017) ================
# Counts of moves between Wage only, Wage + Wage, Independent only and Wage +
# Independent from one quarter to the next. First-time respondents are excluded.
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
library(arrow)
library(dplyr)
library(tidyr)

# When the All_Actives variant is active (2L %in% ACTEU_FILTER), include the
# ILO-unemployed (acteu == 2) as a 5th state so flows in/out of unemployment
# show up in the quarterly matrices.
include_unemployment <- exists("ACTEU_FILTER") && (2L %in% ACTEU_FILTER)

# Paths
parquet_path <- EEC_PARQUET
out_dir <- output_dir  # set by main.R variant loop
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# Load data (minimal columns)
raw <- open_dataset(parquet_path, format = "parquet") |>
  rename(trimester = trim, individual = noi, household = ident) |>
  select(annee, trimester, plract, uneprof, stc, statuts2, statuts3, statuts4,
         nbtemp, acteu, household, individual) |>
  mutate(date = as.Date(paste0(annee, "-", (trimester - 1) * 3 + 1, "-01"))) |>
  collect() |>
  mutate(individual_id = paste0(household, "_", individual))

# Classify indep_type (identical logic to main_parquet_parallel.R)
base <- raw |>
  mutate(
    indep_type = case_when(
      stc %in% c(2L, 4L)                                                      ~ NA_character_,
      !is.na(statuts2) & statuts2 %in% c(2L, 4L)                             ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                                     ~ NA_character_,
      stc == 3 & plract == 2                                                   ~ "Wage only",
      stc == 1 & plract == 2                                                   ~ "Independent only",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 1L                 ~ "Wage + Independent",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3L                 ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)         ~ "Wage + Wage",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 1L                 ~ "Independent + Independent",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 3L                 ~ "Independent + Wage",
      TRUE                                                                     ~ NA_character_
    )
  )

if (include_unemployment) {
  base <- base |>
    mutate(indep_type = if_else(!is.na(acteu) & acteu == 2L,
                                "Unemployed", indep_type))
}

# States of interest
target_states <- c("Wage only", "Wage + Wage", "Independent only", "Wage + Independent")
if (include_unemployment) target_states <- c(target_states, "Unemployed")

# Compute lagged state and filter to 2016Q1-2017Q4
# Lag is computed over the full data per individual before any filtering.
# An individual is excluded for a given quarter if prev_state is NA, which covers:
#   - first observation (no prior quarter exists)
#   - prior quarter had an unclassifiable state (indep_type = NA)
transitions <- base |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  mutate(prev_state = lag(indep_type, 1)) |>
  ungroup() |>
  filter(
    !is.na(prev_state),
    !is.na(indep_type),
    indep_type %in% target_states,
    prev_state %in% target_states,
    date >= as.Date("2016-01-01"),
    date <= as.Date("2017-10-01")
  ) |>
  mutate(
    quarter_label = paste0(format(date, "%Y"), "Q", ((as.integer(format(date, "%m")) - 1) %/% 3) + 1)
  )

# Quarter sequence
quarter_dates <- seq.Date(as.Date("2016-01-01"), as.Date("2017-10-01"), by = "3 months")
quarter_labels <- paste0(format(quarter_dates, "%Y"), "Q",
                         ((as.integer(format(quarter_dates, "%m")) - 1) %/% 3) + 1)

# Build one 4x4 matrix per quarter
build_matrix <- function(df, quarter) {
  df_q <- df |> filter(quarter_label == quarter)

  counts <- df_q |>
    count(prev_state, indep_type, name = "n") |>
    complete(
      prev_state  = target_states,
      indep_type  = target_states,
      fill = list(n = 0)
    )

  mat <- counts |>
    pivot_wider(names_from = indep_type, values_from = n, values_fill = 0) |>
    arrange(match(prev_state, target_states)) |>
    select(prev_state, all_of(target_states))

  mat
}

matrices <- setNames(
  lapply(quarter_labels, build_matrix, df = transitions),
  quarter_labels
)

# LaTeX helpers
# Short column labels to keep the table narrow
col_labels <- c("Wage only", "Wage + Wage", "Indep. only", "Wage + Indep.")
if (include_unemployment) col_labels <- c(col_labels, "Unemployed")
row_labels <- col_labels
n_states   <- length(target_states)
col_align  <- paste0("l", paste(rep("r", n_states), collapse = ""))

escape_amp <- function(x) gsub("&", "\\&", x, fixed = TRUE)

write_matrix_tex <- function(mat, quarter, con) {
  header_cols <- paste(col_labels, collapse = " & ")

  writeLines(c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    paste0("\\caption{Employment state transitions --- ", quarter, "}"),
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

  # Row totals footer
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
    "Classification based on \\texttt{indep\\_type} (strict independents, stc~=~1).",
    "\\end{minipage}",
    "\\end{table}"
  ), con)
}

# Write combined .tex and compile to PDF
tex_name <- "transition_matrices_quarterly.tex"
tex_path <- file.path(out_dir, tex_name)
pdf_name <- "transition_matrices_quarterly.pdf"

con <- file(tex_path, open = "wt")

writeLines(c(
  "\\documentclass[11pt,a4paper]{article}",
  "\\usepackage[margin=2cm]{geometry}",
  "\\usepackage{booktabs}",
  "\\usepackage[T1]{fontenc}",
  "\\begin{document}",
  "\\begin{center}",
  "{\\large\\bfseries Quarterly Employment State Transition Matrices}\\\\[4pt]",
  "{\\normalsize 2016Q1 -- 2017Q4 $\\cdot$ indep\\_type (strict independents)}",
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

# Compile with pdflatex (two passes for aux files)
pdflatex <- Sys.which("pdflatex")
if (pdflatex == "") {
  cat("pdflatex not found — TeX file available at:", tex_path, "\n")
} else {
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(out_dir)
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_name))
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_name))
  pdf_path <- file.path(out_dir, pdf_name)
  if (file.exists(pdf_path)) {
    cat("PDF compiled:", pdf_path, "\n")
  } else {
    cat("Compilation failed — check", file.path(out_dir, sub("\\.tex$", ".log", tex_name)), "\n")
  }
}

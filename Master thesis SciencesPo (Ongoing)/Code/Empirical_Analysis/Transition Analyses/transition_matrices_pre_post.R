# ======= Transition matrices before and after the reform (indep_type) =========
# Quarterly moves summed over 2016-17 and over 2018-19, plus a bar chart.
# Unemployment is added as a state in the all-actives variant.
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
library(arrow)
library(dplyr)
library(tidyr)
library(ggplot2)

parquet_path <- EEC_PARQUET
out_dir      <- output_dir  # set by main.R variant loop
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

reform_date <- as.Date("2018-01-01")
pre_start   <- as.Date("2016-01-01")
pre_end     <- as.Date("2017-10-01")  # last quarter date in pre
post_start  <- as.Date("2018-01-01")
post_end    <- as.Date("2019-10-01")

include_unemployment <- exists("ACTEU_FILTER") && (2L %in% ACTEU_FILTER)

raw <- open_dataset(parquet_path, format = "parquet") |>
  rename(trimester = trim, individual = noi, household = ident) |>
  select(annee, trimester, plract, uneprof, stc, statuts2, statuts3, statuts4,
         nbtemp, nafg010n, nafg010pro2n, acteu, household, individual) |>
  mutate(date = as.Date(paste0(annee, "-", (trimester - 1) * 3 + 1, "-01"))) |>
  collect() |>
  mutate(individual_id = paste0(household, "_", individual))

base <- raw |>
  mutate(
    indep_type = case_when(
      stc %in% c(2L, 4L)                                              ~ NA_character_,
      !is.na(statuts2) & statuts2 %in% c(2L, 4L)                      ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                              ~ NA_character_,
      stc == 3 & plract == 2                                            ~ "Wage only",
      stc == 1 & plract == 2                                            ~ "Independent only",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 1L           ~ "Wage + Independent",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3L           ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)   ~ "Wage + Wage",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 1L           ~ "Independent + Independent",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 3L           ~ "Independent + Wage",
      TRUE                                                              ~ NA_character_
    ),
    # Drop AZ-sector observations (primary OR secondary).
    indep_type = if_else(nafg010n %in% "AZ" | nafg010pro2n %in% "AZ",
                         NA_character_, indep_type)
  )

# In the On_All_Actives variant, flag ILO-unemployed (acteu == 2) as an
# additional state so we can see flows in/out of unemployment.
if (include_unemployment) {
  base <- base |>
    mutate(indep_type = if_else(!is.na(acteu) & acteu == 2L,
                                "Unemployed", indep_type))
}

target_states <- c("Wage only", "Wage + Wage", "Independent only", "Wage + Independent")
if (include_unemployment) target_states <- c(target_states, "Unemployed")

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
    date >= pre_start,
    date <= post_end
  ) |>
  mutate(period = if_else(date < reform_date, "Pre", "Post"))

build_matrix <- function(df) {
  df |>
    count(prev_state, indep_type, name = "n") |>
    complete(prev_state = target_states,
             indep_type = target_states,
             fill = list(n = 0)) |>
    pivot_wider(names_from = indep_type, values_from = n, values_fill = 0) |>
    arrange(match(prev_state, target_states)) |>
    select(prev_state, all_of(target_states))
}

mat_pre  <- build_matrix(transitions |> filter(period == "Pre"))
mat_post <- build_matrix(transitions |> filter(period == "Post"))

# LaTeX output
col_labels <- c("Wage only", "Wage + Wage", "Indep. only", "Wage + Indep.")
if (include_unemployment) col_labels <- c(col_labels, "Unemployed")
row_labels <- col_labels
n_states   <- length(target_states)
col_align  <- paste0("l", paste(rep("r", n_states), collapse = ""))

write_matrix_tex <- function(mat, period_label, window_label, con) {
  header_cols <- paste(col_labels, collapse = " & ")
  writeLines(c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    paste0("\\caption{Employment state transitions --- ", period_label,
           " (", window_label, ")}"),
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
           paste(paste0("\\textbf{", format(col_totals, big.mark = ","), "}"),
                 collapse = " & "),
           " \\\\"),
    "\\bottomrule",
    "\\end{tabular}",
    "\\vspace{2mm}",
    "\\begin{minipage}{0.9\\linewidth}",
    "\\footnotesize Counts summed across the window's quarters. ",
    "Rows = state in previous quarter; columns = state in current quarter. ",
    "Classification based on \\texttt{indep\\_type} (strict independents, stc~=~1).",
    "\\end{minipage}",
    "\\end{table}"
  ), con)
}

tex_name <- "transition_matrices_pre_post.tex"
tex_path <- file.path(out_dir, tex_name)
pdf_name <- "transition_matrices_pre_post.pdf"

con <- file(tex_path, open = "wt")
writeLines(c(
  "\\documentclass[11pt,a4paper]{article}",
  "\\usepackage[margin=2cm]{geometry}",
  "\\usepackage{booktabs}",
  "\\usepackage[T1]{fontenc}",
  "\\begin{document}",
  "\\begin{center}",
  "{\\large\\bfseries Pre/Post-Reform Transition Matrices}\\\\[4pt]",
  "{\\normalsize indep\\_type (strict independents) $\\cdot$ reform = 2018-Q1}",
  "\\end{center}",
  "\\vspace{6pt}"
), con)
write_matrix_tex(mat_pre,  "Pre-reform",  "2016Q1--2017Q4", con)
writeLines("\\vspace{1cm}", con)
write_matrix_tex(mat_post, "Post-reform", "2018Q1--2019Q4", con)

# Third table: stayer (diagonal) growth pre -> post
diag_pre  <- vapply(seq_along(target_states),
                    \(i) as.integer(mat_pre[[i + 1]][i]),  integer(1))
diag_post <- vapply(seq_along(target_states),
                    \(i) as.integer(mat_post[[i + 1]][i]), integer(1))
delta     <- diag_post - diag_pre
pct_chg   <- ifelse(diag_pre == 0, NA_real_, (diag_post - diag_pre) / diag_pre * 100)

writeLines(c(
  "\\clearpage",
  "\\begin{table}[!htbp]",
  "\\centering",
  "\\small",
  "\\caption{Diagonal (stayer) growth: pre $\\to$ post}",
  "\\begin{tabular}{lrrrr}",
  "\\toprule",
  "State & Pre & Post & $\\Delta$ & \\% change \\\\",
  "\\midrule"
), con)
for (i in seq_along(target_states)) {
  writeLines(
    paste0(row_labels[i], " & ",
           format(diag_pre[i],  big.mark = ","), " & ",
           format(diag_post[i], big.mark = ","), " & ",
           format(delta[i],     big.mark = ","), " & ",
           sprintf("%+.1f", pct_chg[i]), " \\\\"),
    con
  )
}
writeLines(c(
  "\\bottomrule",
  "\\end{tabular}",
  "\\vspace{2mm}",
  "\\begin{minipage}{0.9\\linewidth}",
  "\\footnotesize Number of individuals whose state in the previous quarter equals their current-quarter state, ",
  "summed across each window. ",
  "Pre = 2016Q1--2017Q4 (8 quarters); Post = 2018Q1--2019Q4 (8 quarters).",
  "\\end{minipage}",
  "\\end{table}"
), con)

writeLines("\\end{document}", con)
close(con)

cat("TeX written:", tex_path, "\n")

pdflatex <- Sys.which("pdflatex")
if (pdflatex == "") {
  cat("pdflatex not found - TeX file at:", tex_path, "\n")
} else {
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(out_dir)
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_name))
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_name))
  pdf_path <- file.path(out_dir, pdf_name)
  if (file.exists(pdf_path)) cat("PDF compiled:", pdf_path, "\n")
}

# Bar plot: off-diagonal transitions only, pre vs post
# Diagonal stayers dwarf off-diagonal flows by 2-3 orders of magnitude, so we
# drop prev_state == indep_type to make the off-diagonal cells readable.
plot_df <- transitions |>
  filter(prev_state != indep_type) |>
  count(period, prev_state, indep_type, name = "n") |>
  complete(period     = c("Pre", "Post"),
           prev_state = target_states,
           indep_type = target_states,
           fill = list(n = 0)) |>
  filter(prev_state != indep_type) |>
  mutate(
    period     = factor(period, levels = c("Pre", "Post")),
    prev_state = factor(prev_state, levels = target_states),
    indep_type = factor(indep_type, levels = target_states)
  )

png_path <- file.path(out_dir, "transition_pre_post_barplot.png")
p <- ggplot(plot_df, aes(x = indep_type, y = n, fill = period)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = scales::comma(n)),
            position = position_dodge(width = 0.8),
            vjust = -0.3, size = 2.7) +
  facet_wrap(~ prev_state, scales = "free_y",
             labeller = labeller(prev_state = function(x) paste0("From: ", x))) +
  scale_fill_manual(values = c("Pre" = "#5B8DB8", "Post" = "#D87C4A")) +
  scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title    = "Quarter-to-quarter transition counts (off-diagonal): pre vs post reform",
    subtitle = "Pre = 2016Q1-2017Q4; Post = 2018Q1-2019Q4 (8 quarters each). Stayers (diagonal) excluded.",
    x = "Current-quarter state",
    y = "Transition count (summed across window)",
    fill = NULL,
    caption = "Source: EEC; classification = indep_type (strict). Rows of facets = previous-quarter state."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position  = "top",
    axis.text.x      = element_text(angle = 30, hjust = 1),
    strip.text       = element_text(face = "bold"),
    plot.title       = element_text(face = "bold"),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA),
    strip.background = element_rect(fill = "white", color = NA)
  )

ggsave(png_path, p, width = 11, height = 7.5, dpi = 300)
cat("Bar plot saved:", png_path, "\n")

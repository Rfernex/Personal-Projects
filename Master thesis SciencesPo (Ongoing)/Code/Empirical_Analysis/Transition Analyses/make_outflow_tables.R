# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
library(arrow)
library(dplyr)
library(lubridate)
library(tidyr)

out_dir <- output_dir  # set by main.R variant loop
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
parquet_path <- EEC_PARQUET
years <- as.character(2013:2020)

sanitize_latex <- function(x) {
  x <- gsub("\\\\", "\\\\textbackslash{}", x)
  x <- gsub("([%&_#$])", "\\\\\\1", x, perl = TRUE)
  x
}

write_layered_table <- function(det, status_col, header_label, caption, label, file_name, note_text, total_all, total_top10, total_bottom90) {
  con <- file(file.path(out_dir, file_name), open = "wt")
  on.exit(close(con), add = TRUE)

  categories <- det |>
    group_by(.data[[status_col]]) |>
    summarise(overall_total = sum(n_obs), .groups = "drop") |>
    arrange(desc(overall_total), .data[[status_col]])

  get_year_values <- function(df) {
    vals <- setNames(rep(0, length(years)), years)
    if (nrow(df) > 0) {
      tmp <- df |>
        group_by(year) |>
        summarise(n_obs = sum(n_obs), .groups = "drop")
      vals[tmp$year] <- tmp$n_obs
    }
    vals
  }

  writeLines(c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    paste0("\\caption{", caption, "}"),
    paste0("\\label{", label, "}"),
    "\\begin{tabular}{lrrrrrrrrr}",
    "\\toprule",
    paste0(header_label, " and salsee layer & 2013 & 2014 & 2015 & 2016 & 2017 & 2018 & 2019 & 2020 & Overall \\\\"),
    "\\midrule"
  ), con)

  for (i in seq_len(nrow(categories))) {
    cat_name <- categories[[status_col]][i]

    det_cat <- det |>
      filter(.data[[status_col]] == cat_name)

    det_top <- det_cat |>
      filter(salsee_layer == "Top 10% salsee")

    det_bottom <- det_cat |>
      filter(salsee_layer == "Bottom 90% salsee")

    vals_cat <- get_year_values(det_cat)
    vals_top <- get_year_values(det_top)
    vals_bottom <- get_year_values(det_bottom)

    row_cat <- paste0(
      "\\textbf{", sanitize_latex(cat_name), " --- Total} & ",
      vals_cat[["2013"]], " & ", vals_cat[["2014"]], " & ", vals_cat[["2015"]], " & ", vals_cat[["2016"]], " & ",
      vals_cat[["2017"]], " & ", vals_cat[["2018"]], " & ", vals_cat[["2019"]], " & ", vals_cat[["2020"]], " & ",
      "\\textbf{", sum(det_cat$n_obs), "} \\\\")

    row_top <- paste0(
      "\\quad Top 10\\% & ",
      vals_top[["2013"]], " & ", vals_top[["2014"]], " & ", vals_top[["2015"]], " & ", vals_top[["2016"]], " & ",
      vals_top[["2017"]], " & ", vals_top[["2018"]], " & ", vals_top[["2019"]], " & ", vals_top[["2020"]], " & ",
      sum(det_top$n_obs), " \\\\")

    row_bottom <- paste0(
      "\\quad Bottom 90\\% & ",
      vals_bottom[["2013"]], " & ", vals_bottom[["2014"]], " & ", vals_bottom[["2015"]], " & ", vals_bottom[["2016"]], " & ",
      vals_bottom[["2017"]], " & ", vals_bottom[["2018"]], " & ", vals_bottom[["2019"]], " & ", vals_bottom[["2020"]], " & ",
      sum(det_bottom$n_obs), " \\\\")

    writeLines(row_cat, con)
    writeLines(row_top, con)
    writeLines(row_bottom, con)
    writeLines("\\addlinespace[1pt]", con)
  }

  totals <- det |>
    group_by(year) |>
    summarise(n_obs = sum(n_obs), .groups = "drop")
  totals_year <- setNames(rep(0, length(years)), years)
  totals_year[totals$year] <- totals$n_obs
  lb <- " \\\\" 

  writeLines("\\midrule", con)
  writeLines(
    paste0(
      "\\textbf{Total transitioners} & \\textbf{", totals_year[["2013"]], "} & \\textbf{", totals_year[["2014"]], "} & \\textbf{", totals_year[["2015"]], "} & \\textbf{", totals_year[["2016"]], "} & \\textbf{", totals_year[["2017"]], "} & \\textbf{", totals_year[["2018"]], "} & \\textbf{", totals_year[["2019"]], "} & \\textbf{", totals_year[["2020"]], "} & \\textbf{", total_all, "}", lb
    ),
    con
  )
  writeLines(paste0("\\textbf{of which Top 10\\% salsee} & \\multicolumn{8}{r}{\\textbf{", total_top10, "}} & \\textbf{", total_top10, "}", lb), con)
  writeLines(paste0("\\textbf{of which Bottom 90\\% salsee} & \\multicolumn{8}{r}{\\textbf{", total_bottom90, "}} & \\textbf{", total_bottom90, "}", lb), con)

  writeLines(c(
    "\\bottomrule",
    "\\end{tabular}",
    "\\vspace{2mm}",
    "\\begin{minipage}{0.95\\linewidth}",
    paste0("\\footnotesize ", note_text),
    "\\end{minipage}",
    "\\end{table}"
  ), con)
}

write_simple_table <- function(det, status_col, header_label, caption, label, file_name, note_text, total_all) {
  con <- file(file.path(out_dir, file_name), open = "wt")
  on.exit(close(con), add = TRUE)

  categories <- det |>
    group_by(.data[[status_col]]) |>
    summarise(overall_total = sum(n_obs), .groups = "drop") |>
    arrange(desc(overall_total), .data[[status_col]])

  get_year_values <- function(df) {
    vals <- setNames(rep(0, length(years)), years)
    if (nrow(df) > 0) {
      tmp <- df |>
        group_by(year) |>
        summarise(n_obs = sum(n_obs), .groups = "drop")
      vals[tmp$year] <- tmp$n_obs
    }
    vals
  }

  writeLines(c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    paste0("\\caption{", caption, "}"),
    paste0("\\label{", label, "}"),
    "\\begin{tabular}{lrrrrrrrrr}",
    "\\toprule",
    paste0(header_label, " & 2013 & 2014 & 2015 & 2016 & 2017 & 2018 & 2019 & 2020 & Overall \\\\"),
    "\\midrule"
  ), con)

  for (i in seq_len(nrow(categories))) {
    cat_name <- categories[[status_col]][i]
    det_cat <- det |> filter(.data[[status_col]] == cat_name)
    vals_cat <- get_year_values(det_cat)

    row_cat <- paste0(
      sanitize_latex(cat_name), " & ",
      vals_cat[["2013"]], " & ", vals_cat[["2014"]], " & ", vals_cat[["2015"]], " & ", vals_cat[["2016"]], " & ",
      vals_cat[["2017"]], " & ", vals_cat[["2018"]], " & ", vals_cat[["2019"]], " & ", vals_cat[["2020"]], " & ",
      "\\textbf{", sum(det_cat$n_obs), "} \\\\" )

    writeLines(row_cat, con)
  }

  totals <- det |>
    group_by(year) |>
    summarise(n_obs = sum(n_obs), .groups = "drop")
  totals_year <- setNames(rep(0, length(years)), years)
  totals_year[totals$year] <- totals$n_obs
  lb <- " \\\\" 

  writeLines("\\midrule", con)
  writeLines(
    paste0(
      "\\textbf{Total transitioners} & \\textbf{", totals_year[["2013"]], "} & \\textbf{", totals_year[["2014"]], "} & \\textbf{", totals_year[["2015"]], "} & \\textbf{", totals_year[["2016"]], "} & \\textbf{", totals_year[["2017"]], "} & \\textbf{", totals_year[["2018"]], "} & \\textbf{", totals_year[["2019"]], "} & \\textbf{", totals_year[["2020"]], "} & \\textbf{", total_all, "}", lb
    ),
    con
  )

  writeLines(c(
    "\\bottomrule",
    "\\end{tabular}",
    "\\vspace{2mm}",
    "\\begin{minipage}{0.95\\linewidth}",
    paste0("\\footnotesize ", note_text),
    "\\end{minipage}",
    "\\end{table}"
  ), con)
}

compile_tables_pdf <- function(table_files, pdf_name, title_text) {
  tex_name <- sub("\\.pdf$", ".tex", pdf_name)
  tex_path <- file.path(out_dir, tex_name)

  doc <- c(
    "\\documentclass[11pt]{article}",
    "\\usepackage[margin=1in]{geometry}",
    "\\usepackage{booktabs}",
    "\\usepackage{longtable}",
    "\\usepackage[T1]{fontenc}",
    "\\begin{document}",
    paste0("\\section*{", title_text, "}")
  )

  for (i in seq_along(table_files)) {
    doc <- c(doc, paste0("\\input{", table_files[[i]], "}"))
    if (i < length(table_files)) {
      doc <- c(doc, "\\clearpage")
    }
  }

  doc <- c(doc, "\\end{document}")
  writeLines(doc, tex_path)

  pdflatex <- Sys.which("pdflatex")
  if (pdflatex == "") {
    cat("pdflatex not found; generated combined TeX only:", tex_path, "\n")
    return(invisible(FALSE))
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(out_dir)

  tex_file_local <- basename(tex_path)
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_file_local))
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_file_local))

  pdf_path <- file.path(out_dir, pdf_name)
  if (file.exists(pdf_path)) {
    cat("Compiled PDF:", pdf_path, "\n")
    invisible(TRUE)
  } else {
    cat("PDF compilation did not produce expected file:", pdf_path, "\n")
    invisible(FALSE)
  }
}

raw <- open_dataset(parquet_path, format = "parquet") |>
  rename(trimester = trim, individual = noi, household = ident) |>
  select(
    annee, trimester, plract, uneprof, stc, statuts2, statuts3, statuts4,
    autoent, autoenta, autoentb, autoentc,
    nafg010n, nafg010pro2n,
    acteu, household, individual,
    nbtemp, salsee
  ) |>
  mutate(date = as.Date(paste0(annee, "-", (trimester - 1) * 3 + 1, "-01"))) |>
  collect() |>
  mutate(individual_id = paste0(household, "_", individual))

salsee_vals <- raw |>
  filter(!is.na(salsee), salsee > 0, salsee < 9999998)

q90_monthly <- as.numeric(quantile(salsee_vals$salsee, 0.90, na.rm = TRUE))
q90_annual <- q90_monthly * 12

annual_salsee <- raw |>
  filter(!is.na(salsee), salsee > 0, salsee < 9999998) |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  summarise(salsee_monthly_avg = mean(salsee), .groups = "drop") |>
  mutate(salsee_annual_est = salsee_monthly_avg * 12) |>
  select(individual_id, salsee_annual_est)

base <- raw |>
  left_join(annual_salsee, by = "individual_id") |>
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
      TRUE ~ NA_character_
    ),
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
    micro_type = if_else(nafg010n %in% "AZ" | nafg010pro2n %in% "AZ",
                         NA_character_, micro_type)
  )

# When the All_Actives variant is active (2L %in% ACTEU_FILTER), tag the
# ILO-unemployed (acteu == 2) as "Unemployed" on both classification
# variables so that origin->Unemployed moves register as transitioners OUT.
include_unemployment <- exists("ACTEU_FILTER") && (2L %in% ACTEU_FILTER)
if (include_unemployment) {
  base <- base |>
    mutate(
      indep_type = if_else(!is.na(acteu) & acteu == 2L,
                           "Unemployed", indep_type),
      micro_type = if_else(!is.na(acteu) & acteu == 2L,
                           "Unemployed", micro_type)
    )
}

acteu_note_label <- if (include_unemployment) {
  "active + unemployed population (acteu in {1, 2})"
} else {
  "active population (acteu=1)"
}
patch_acteu_note <- function(s) {
  gsub("active population (acteu=1)", acteu_note_label, s, fixed = TRUE)
}

build_outflow_layered <- function(data, state_var, origin_state, apply_salsee_filter = FALSE) {
  det <- data |>
    filter(acteu %in% ACTEU_FILTER, !is.na(.data[[state_var]])) |>
    select(individual_id, date, state = all_of(state_var), salsee_annual_est) |>
    arrange(individual_id, date) |>
    group_by(individual_id) |>
    mutate(
      destination_status = lead(state, 1),
      is_last_obs = row_number() == n()
    ) |>
    ungroup() |>
    filter(state == origin_state) |>
    mutate(
      destination = case_when(
        is_last_obs ~ "Exited survey",
        destination_status == origin_state ~ "Stayer",
        destination_status != origin_state ~ "Transitioner"
      ),
      salsee_layer = if_else(!is.na(salsee_annual_est) & salsee_annual_est >= q90_annual, "Top 10% salsee", "Bottom 90% salsee")
    ) |>
    filter(destination == "Transitioner") |>
    filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31")) |>
    mutate(year = format(date, "%Y")) |>
    count(year, destination_status, salsee_layer, name = "n_obs") |>
    arrange(year, destination_status, salsee_layer)

  if (apply_salsee_filter) {
    det <- data |>
      filter(!is.na(salsee_annual_est), acteu %in% ACTEU_FILTER, !is.na(.data[[state_var]])) |>
      select(individual_id, date, state = all_of(state_var), salsee_annual_est) |>
      arrange(individual_id, date) |>
      group_by(individual_id) |>
      mutate(
        destination_status = lead(state, 1),
        is_last_obs = row_number() == n()
      ) |>
      ungroup() |>
      filter(state == origin_state) |>
      mutate(
        destination = case_when(
          is_last_obs ~ "Exited survey",
          destination_status == origin_state ~ "Stayer",
          destination_status != origin_state ~ "Transitioner"
        ),
        salsee_layer = if_else(salsee_annual_est >= q90_annual, "Top 10% salsee", "Bottom 90% salsee")
      ) |>
      filter(destination == "Transitioner") |>
      filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31")) |>
      mutate(year = format(date, "%Y")) |>
      count(year, destination_status, salsee_layer, name = "n_obs") |>
      arrange(year, destination_status, salsee_layer)
  }

  det
}

write_one <- function(det, status_col, header_label, caption, label, file_name, note_text_prefix) {
  note_text_prefix <- patch_acteu_note(note_text_prefix)
  totals_by_layer <- det |>
    group_by(salsee_layer) |>
    summarise(total = sum(n_obs), .groups = "drop")

  top10 <- totals_by_layer$total[totals_by_layer$salsee_layer == "Top 10% salsee"]
  bottom90 <- totals_by_layer$total[totals_by_layer$salsee_layer == "Bottom 90% salsee"]
  top10 <- ifelse(length(top10) == 0, 0, top10)
  bottom90 <- ifelse(length(bottom90) == 0, 0, bottom90)

  write_layered_table(
    det,
    status_col = status_col,
    header_label = header_label,
    caption = caption,
    label = label,
    file_name = file_name,
    note_text = paste0(
      note_text_prefix,
      " Top 10\\% defined using the 90th percentile of monthly salsee computed on !is.na(salsee), salsee>0 and salsee<9999998. ",
      "Last-observed outflow logic: a gap is not treated as exit; exit only when true last observation. ",
      "Cutoff: q90 = ", round(q90_monthly, 2), " EUR/month."
    ),
    total_all = sum(det$n_obs),
    total_top10 = top10,
    total_bottom90 = bottom90
  )

  c(total = sum(det$n_obs), top10 = top10, bottom90 = bottom90)
}

write_one_simple <- function(det, status_col, header_label, caption, label, file_name, note_text_prefix) {
  note_text_prefix <- patch_acteu_note(note_text_prefix)
  write_simple_table(
    det = det,
    status_col = status_col,
    header_label = header_label,
    caption = caption,
    label = label,
    file_name = file_name,
    note_text = paste0(
      note_text_prefix,
      " Last-observed outflow logic: a gap is not treated as exit; exit only when true last observation."
    ),
    total_all = sum(det$n_obs)
  )

  c(total = sum(det$n_obs))
}

ww <- build_outflow_layered(base, "indep_type", "Wage + Wage")
wi <- build_outflow_layered(base, "indep_type", "Wage + Independent", apply_salsee_filter = TRUE)
iw <- build_outflow_layered(base, "indep_type", "Independent + Wage")
ii <- build_outflow_layered(base, "indep_type", "Independent + Independent")
wo <- build_outflow_layered(base, "indep_type", "Wage only")
io <- build_outflow_layered(base, "indep_type", "Independent only")

ww_stats <- write_one_simple(
  ww,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Wage+Wage transitioners by destination and year (indep\\_type)",
  label = "tab:ww_outflows_yearly",
  file_name = "table_ww_outflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Wage + Wage in indep\\_type."
)

wi_stats <- write_one(
  wi,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Wage+Independent transitioners by destination, year, and salsee top-10\\% layer (indep\\_type)",
  label = "tab:wi_outflows_yearly_salsee",
  file_name = "table_wi_outflows_yearly_salsee.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Wage + Independent in indep\\_type, non-missing annual salsee estimate built with salsee>0 and salsee<9999998."
)

iw_stats <- write_one_simple(
  iw,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Independent+Wage transitioners by destination and year (indep\\_type)",
  label = "tab:iw_outflows_yearly",
  file_name = "table_iw_outflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Independent + Wage in indep\\_type."
)

ii_stats <- write_one_simple(
  ii,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Independent+Independent transitioners by destination and year (indep\\_type)",
  label = "tab:ii_outflows_yearly",
  file_name = "table_ii_outflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Independent + Independent in indep\\_type."
)

wo_stats <- write_one_simple(
  wo,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Wage only transitioners by destination and year (indep\\_type)",
  label = "tab:wo_outflows_yearly",
  file_name = "table_wo_outflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Wage only in indep\\_type."
)

io_stats <- write_one_simple(
  io,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Independent only transitioners by destination and year (indep\\_type)",
  label = "tab:io_outflows_yearly",
  file_name = "table_io_outflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Independent only in indep\\_type."
)

cat("q90 monthly salsee (salsee>0):", q90_monthly, "\n")
cat("WW total:", ww_stats[["total"]], "\n")
cat("WI total:", wi_stats[["total"]], "| Top10:", wi_stats[["top10"]], "| Bottom90:", wi_stats[["bottom90"]], "\n")
cat("IW total:", iw_stats[["total"]], "\n")
cat("II total:", ii_stats[["total"]], "\n")
cat("WO total:", wo_stats[["total"]], "\n")
cat("IO total:", io_stats[["total"]], "\n")

compile_tables_pdf(
  table_files = c(
    "table_ww_outflows_yearly.tex",
    "table_wi_outflows_yearly_salsee.tex",
    "table_iw_outflows_yearly.tex",
    "table_ii_outflows_yearly.tex",
    "table_wo_outflows_yearly.tex",
    "table_io_outflows_yearly.tex"
  ),
  pdf_name = "outflow_transition_tables.pdf",
  title_text = "Outflow Transition Tables"
)

# ============================================================================
# Micro-type counterpart: outflows from Wage + Micro, Micro only, Micro+Wage,
# Micro+Micro origin states (mirrors the indep-type analysis above).
# ============================================================================

wm_o <- build_outflow_layered(base, "micro_type", "Wage + Micro", apply_salsee_filter = TRUE)
mw_o <- build_outflow_layered(base, "micro_type", "Micro + Wage")
mm_o <- build_outflow_layered(base, "micro_type", "Micro + Micro")
mo_o <- build_outflow_layered(base, "micro_type", "Micro only")

wm_o_stats <- write_one(
  wm_o,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Wage+Micro outflow transitioners by destination, year, and salsee top-10\\% layer (micro\\_type)",
  label = "tab:wm_outflows_yearly_salsee",
  file_name = "table_wm_outflows_yearly_salsee.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Wage + Micro in micro\\_type, non-missing annual salsee estimate built with salsee>0 and salsee<9999998."
)

mw_o_stats <- write_one_simple(
  mw_o,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Micro+Wage outflow transitioners by destination and year (micro\\_type)",
  label = "tab:mw_outflows_yearly",
  file_name = "table_mw_outflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Micro + Wage in micro\\_type."
)

mm_o_stats <- write_one_simple(
  mm_o,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Micro+Micro outflow transitioners by destination and year (micro\\_type)",
  label = "tab:mm_outflows_yearly",
  file_name = "table_mm_outflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Micro + Micro in micro\\_type."
)

mo_o_stats <- write_one_simple(
  mo_o,
  status_col = "destination_status",
  header_label = "Transition destination",
  caption = "Micro only outflow transitioners by destination and year (micro\\_type)",
  label = "tab:mo_outflows_yearly",
  file_name = "table_mo_outflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), origin state Micro only in micro\\_type."
)

cat("WM outflow total:", wm_o_stats[["total"]], "| Top10:", wm_o_stats[["top10"]], "| Bottom90:", wm_o_stats[["bottom90"]], "\n")
cat("MW outflow total:", mw_o_stats[["total"]], "\n")
cat("MM outflow total:", mm_o_stats[["total"]], "\n")
cat("MO outflow total:", mo_o_stats[["total"]], "\n")

compile_tables_pdf(
  table_files = c(
    "table_wm_outflows_yearly_salsee.tex",
    "table_mw_outflows_yearly.tex",
    "table_mm_outflows_yearly.tex",
    "table_mo_outflows_yearly.tex"
  ),
  pdf_name = "outflow_transition_tables_micro.pdf",
  title_text = "Outflow Transition Tables (micro\\_type)"
)

# =============================================================================
# === First-to-Last Outflow Decomposition: Wage only and Wage+Wage origins ===
# === For each quarter Q1-2015 to Q1-2020: for individuals in the origin   ===
# === state in quarter Q, what is their last observed state in the dataset? ===
# === Unemployment: if last acteu is 2 or 3, destination = Unemployed       ===
# =============================================================================

cat("\n=== First-to-Last Outflow Analysis (Q1-2015 to Q1-2020) ===\n")

qstart_fl <- as.Date("2015-01-01")
qend_fl   <- as.Date("2020-01-01")   # Q1 2020 inclusive

# Last observation per individual in the full panel
last_obs_lookup <- base |>
  arrange(individual_id, date) |>
  group_by(individual_id) |>
  slice_tail(n = 1) |>
  ungroup() |>
  select(individual_id,
         last_date      = date,
         last_acteu     = acteu,
         last_indep_type = indep_type)

# Origin panel: each (individual, quarter) where they are active in origin state
origin_fl <- base |>
  filter(acteu %in% ACTEU_FILTER, !is.na(indep_type),
         date >= qstart_fl, date <= qend_fl) |>
  select(individual_id, date, annee, trimester, indep_type) |>
  left_join(last_obs_lookup, by = "individual_id") |>
  mutate(
    year_quarter = paste0(annee, "-Q", trimester),
    destination  = case_when(
      date == last_date              ~ "Exited survey",
      last_acteu %in% c(2L, 3L)     ~ "Unemployed/Inactive",
      is.na(last_indep_type)         ~ "Other/Unknown",
      TRUE                           ~ last_indep_type
    )
  )

# Count by (quarter, destination) for a given origin state
build_firstlast <- function(data, origin_state) {
  data |>
    filter(indep_type == origin_state) |>
    count(year_quarter, destination, name = "n_obs") |>
    arrange(year_quarter, destination)
}

# Write LaTeX table: sidewaystable (landscape), rows = quarters, cols = destinations
write_firstlast_table <- function(det, caption, label, file_name, note_text) {
  # Destination order: most common first; specials always last
  specials     <- c("Unemployed/Inactive", "Exited survey", "Other/Unknown")
  dest_counts  <- det |>
    group_by(destination) |>
    summarise(total = sum(n_obs), .groups = "drop") |>
    arrange(desc(total))
  main_dests       <- dest_counts$destination[!dest_counts$destination %in% specials]
  present_specials <- specials[specials %in% det$destination]
  dest_order       <- c(main_dests, present_specials)

  # Pivot to wide (rows = quarters, sorted chronologically)
  wide <- det |>
    tidyr::pivot_wider(names_from = destination, values_from = n_obs,
                       values_fill = 0L) |>
    dplyr::arrange(year_quarter)

  for (d in dest_order) {
    if (!d %in% names(wide)) wide[[d]] <- 0L
  }
  wide       <- wide |> dplyr::select(year_quarter, all_of(dest_order))
  wide$Total <- rowSums(wide[, dest_order, drop = FALSE])

  n_dest   <- length(dest_order)
  col_spec <- paste0("l", strrep("r", n_dest + 1))

  con <- file(file.path(out_dir, file_name), open = "wt")
  on.exit(close(con), add = TRUE)

  writeLines(c(
    "\\begin{sidewaystable}[!htbp]",
    "\\centering",
    "\\small",
    paste0("\\caption{", caption, "}"),
    paste0("\\label{", label, "}"),
    "\\resizebox{\\linewidth}{!}{%",
    paste0("\\begin{tabular}{", col_spec, "}"),
    "\\toprule",
    paste0("Quarter & ", paste(sanitize_latex(dest_order), collapse = " & "), " & \\textbf{Total} \\\\"),
    "\\midrule"
  ), con)

  for (i in seq_len(nrow(wide))) {
    row  <- wide[i, ]
    vals     <- sapply(dest_order, function(d) row[[d]])
    sep_line <- if (row$year_quarter == "2017-Q4") "\\midrule" else NULL
    writeLines(paste0(
      row$year_quarter, " & ",
      paste(vals, collapse = " & "), " & ",
      "\\textbf{", row$Total, "} \\\\"
    ), con)
    if (!is.null(sep_line)) writeLines(sep_line, con)
  }

  col_totals  <- sapply(dest_order, function(d) sum(wide[[d]]))
  grand_total <- sum(wide$Total)

  writeLines(c(
    "\\midrule",
    paste0("\\textbf{Total} & ",
           paste(paste0("\\textbf{", col_totals, "}"), collapse = " & "),
           " & \\textbf{", grand_total, "} \\\\"),
    "\\bottomrule",
    "\\end{tabular}%",
    "}",
    "\\vspace{2mm}",
    "\\begin{minipage}{\\linewidth}",
    paste0("\\footnotesize ", note_text),
    "\\end{minipage}",
    "\\end{sidewaystable}"
  ), con)

  cat("  Written:", file_name, "| Grand total:", grand_total, "\n")
}

# Compile first-to-last tables into a standalone PDF (requires rotating package)
compile_firstlast_pdf <- function(table_files, pdf_name, title_text) {
  tex_name <- sub("\\.pdf$", ".tex", pdf_name)
  tex_path <- file.path(out_dir, tex_name)

  doc <- c(
    "\\documentclass[11pt,a4paper]{article}",
    "\\usepackage[margin=2cm]{geometry}",
    "\\usepackage{booktabs}",
    "\\usepackage{rotating}",
    "\\usepackage{graphicx}",
    "\\usepackage{array}",
    "\\usepackage[T1]{fontenc}",
    "\\usepackage[utf8]{inputenc}",
    "\\begin{document}",
    paste0("\\section*{", title_text, "}")
  )

  for (i in seq_along(table_files)) {
    doc <- c(doc, paste0("\\input{", table_files[[i]], "}"))
    if (i < length(table_files)) doc <- c(doc, "\\clearpage")
  }

  doc <- c(doc, "\\end{document}")
  writeLines(doc, tex_path)

  pdflatex <- Sys.which("pdflatex")
  if (pdflatex == "") {
    cat("pdflatex not found; TeX written to:", tex_path, "\n")
    return(invisible(FALSE))
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(out_dir)

  tex_file_local <- basename(tex_path)
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_file_local))
  system2(pdflatex, c("-interaction=nonstopmode", "-halt-on-error", tex_file_local))

  pdf_path <- file.path(out_dir, pdf_name)
  if (file.exists(pdf_path)) {
    cat("Compiled PDF:", pdf_path, "\n")
    invisible(TRUE)
  } else {
    cat("PDF compilation failed:", pdf_path, "\n")
    invisible(FALSE)
  }
}

# --- Wage only ---
fl_wo <- build_firstlast(origin_fl, "Wage only")
write_firstlast_table(
  fl_wo,
  caption   = "Last-observed destination for Wage-only workers, by quarter of origin (Q1 2015--Q1 2020)",
  label     = "tab:fl_wo_outflows",
  file_name = "table_fl_wo_outflows.tex",
  note_text = paste0(
    "Unweighted counts. Sample: active workers (acteu=1) with indep\\_type = ``Wage only'' in the given quarter. ",
    "Destination = last observed indep\\_type in the full panel. ",
    "If the individual's final acteu is 2 or 3, destination is Unemployed/Inactive. ",
    "If the given quarter is the individual's last observation, destination is Exited survey."
  )
)

# --- Wage + Wage ---
fl_ww <- build_firstlast(origin_fl, "Wage + Wage")
write_firstlast_table(
  fl_ww,
  caption   = "Last-observed destination for Wage+Wage workers, by quarter of origin (Q1 2015--Q1 2020)",
  label     = "tab:fl_ww_outflows",
  file_name = "table_fl_ww_outflows.tex",
  note_text = paste0(
    "Unweighted counts. Sample: active workers (acteu=1) with indep\\_type = ``Wage + Wage'' in the given quarter. ",
    "Destination = last observed indep\\_type in the full panel. ",
    "If the individual's final acteu is 2 or 3, destination is Unemployed/Inactive. ",
    "If the given quarter is the individual's last observation, destination is Exited survey."
  )
)

cat("Wage only total observations:", sum(fl_wo$n_obs), "\n")
cat("Wage+Wage total observations:", sum(fl_ww$n_obs), "\n")

compile_firstlast_pdf(
  table_files = c(
    "table_fl_wo_outflows.tex",
    "table_fl_ww_outflows.tex"
  ),
  pdf_name   = "outflow_firstlast_tables.pdf",
  title_text = "First-to-Last Outflow Tables (Q1 2015 -- Q1 2020)"
)

cat("First-to-last outflow analysis complete.\n")

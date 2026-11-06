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
    # AZ exclusion for micro_type (mirrors main.R rule: drop if primary OR
    # secondary NAF-10 sector is AZ).
    micro_type = if_else(nafg010n %in% "AZ" | nafg010pro2n %in% "AZ",
                         NA_character_, micro_type)
  )

# When the All_Actives variant is active (2L %in% ACTEU_FILTER), tag the
# ILO-unemployed (acteu == 2) as "Unemployed" so they appear as a possible
# origin in transitioner inflow tables (i.e. Unemployed -> target_state flows).
# The override applies to BOTH classification variables.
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

build_inflow_layered <- function(data, state_var, target_state, apply_salsee_filter = FALSE) {
  det <- data |>
    filter(acteu %in% ACTEU_FILTER, !is.na(.data[[state_var]])) |>
    select(individual_id, date, state = all_of(state_var), salsee_annual_est) |>
    arrange(individual_id, date) |>
    group_by(individual_id) |>
    mutate(
      origin_status = lag(state, 1),
      is_first_obs = row_number() == 1
    ) |>
    ungroup() |>
    filter(state == target_state) |>
    mutate(
      origin = case_when(
        is_first_obs ~ "New entrant",
        origin_status == target_state ~ "Stayer",
        origin_status != target_state ~ "Transitioner"
      ),
      salsee_layer = if_else(!is.na(salsee_annual_est) & salsee_annual_est >= q90_annual, "Top 10% salsee", "Bottom 90% salsee")
    ) |>
    filter(origin == "Transitioner") |>
    filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31")) |>
    mutate(year = format(date, "%Y")) |>
    count(year, origin_status, salsee_layer, name = "n_obs") |>
    arrange(year, origin_status, salsee_layer)

  if (apply_salsee_filter) {
    det <- data |>
      filter(!is.na(salsee_annual_est), acteu %in% ACTEU_FILTER, !is.na(.data[[state_var]])) |>
      select(individual_id, date, state = all_of(state_var), salsee_annual_est) |>
      arrange(individual_id, date) |>
      group_by(individual_id) |>
      mutate(
        origin_status = lag(state, 1),
        is_first_obs = row_number() == 1
      ) |>
      ungroup() |>
      filter(state == target_state) |>
      mutate(
        origin = case_when(
          is_first_obs ~ "New entrant",
          origin_status == target_state ~ "Stayer",
          origin_status != target_state ~ "Transitioner"
        ),
        salsee_layer = if_else(salsee_annual_est >= q90_annual, "Top 10% salsee", "Bottom 90% salsee")
      ) |>
      filter(origin == "Transitioner") |>
      filter(date >= as.Date("2013-01-01"), date <= as.Date("2020-12-31")) |>
      mutate(year = format(date, "%Y")) |>
      count(year, origin_status, salsee_layer, name = "n_obs") |>
      arrange(year, origin_status, salsee_layer)
  }

  det
}

acteu_note_label <- if (include_unemployment) {
  "active + unemployed population (acteu in {1, 2})"
} else {
  "active population (acteu=1)"
}
patch_acteu_note <- function(s) {
  gsub("active population (acteu=1)", acteu_note_label, s, fixed = TRUE)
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
      "Last-observed inflow logic: previous observed status defines transition; no consecutive-quarter restriction. ",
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
      " Last-observed inflow logic: previous observed status defines transition; no consecutive-quarter restriction."
    ),
    total_all = sum(det$n_obs)
  )

  c(total = sum(det$n_obs))
}

ww <- build_inflow_layered(base, "indep_type", "Wage + Wage")
wi <- build_inflow_layered(base, "indep_type", "Wage + Independent", apply_salsee_filter = TRUE)
iw <- build_inflow_layered(base, "indep_type", "Independent + Wage")
ii <- build_inflow_layered(base, "indep_type", "Independent + Independent")
wo <- build_inflow_layered(base, "indep_type", "Wage only")
io <- build_inflow_layered(base, "indep_type", "Independent only")

ww_stats <- write_one_simple(
  ww,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Wage+Wage inflow transitioners by origin and year (indep\\_type)",
  label = "tab:ww_inflows_yearly",
  file_name = "table_ww_inflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Wage + Wage in indep\\_type."
)

wi_stats <- write_one(
  wi,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Wage+Independent inflow transitioners by origin, year, and salsee top-10\\% layer (indep\\_type)",
  label = "tab:wi_inflows_yearly_salsee",
  file_name = "table_wi_inflows_yearly_salsee.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Wage + Independent in indep\\_type, non-missing annual salsee estimate built with salsee>0 and salsee<9999998."
)

iw_stats <- write_one_simple(
  iw,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Independent+Wage inflow transitioners by origin and year (indep\\_type)",
  label = "tab:iw_inflows_yearly",
  file_name = "table_iw_inflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Independent + Wage in indep\\_type."
)

ii_stats <- write_one_simple(
  ii,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Independent+Independent inflow transitioners by origin and year (indep\\_type)",
  label = "tab:ii_inflows_yearly",
  file_name = "table_ii_inflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Independent + Independent in indep\\_type."
)

wo_stats <- write_one_simple(
  wo,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Wage only inflow transitioners by origin and year (indep\\_type)",
  label = "tab:wo_inflows_yearly",
  file_name = "table_wo_inflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Wage only in indep\\_type."
)

io_stats <- write_one_simple(
  io,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Independent only inflow transitioners by origin and year (indep\\_type)",
  label = "tab:io_inflows_yearly",
  file_name = "table_io_inflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Independent only in indep\\_type."
)

cat("q90 monthly salsee (salsee>0):", q90_monthly, "\n")
cat("WW inflow total:", ww_stats[["total"]], "\n")
cat("WI inflow total:", wi_stats[["total"]], "| Top10:", wi_stats[["top10"]], "| Bottom90:", wi_stats[["bottom90"]], "\n")
cat("IW inflow total:", iw_stats[["total"]], "\n")
cat("II inflow total:", ii_stats[["total"]], "\n")
cat("WO inflow total:", wo_stats[["total"]], "\n")
cat("IO inflow total:", io_stats[["total"]], "\n")

compile_tables_pdf(
  table_files = c(
    "table_ww_inflows_yearly.tex",
    "table_wi_inflows_yearly_salsee.tex",
    "table_iw_inflows_yearly.tex",
    "table_ii_inflows_yearly.tex",
    "table_wo_inflows_yearly.tex",
    "table_io_inflows_yearly.tex"
  ),
  pdf_name = "inflow_transition_tables.pdf",
  title_text = "Inflow Transition Tables"
)

# ============================================================================
# Micro-type counterpart: Wage + Micro / Micro only and the Micro+Wage,
# Micro+Micro states that mirror the indep_type analysis above.
# ============================================================================

wm <- build_inflow_layered(base, "micro_type", "Wage + Micro", apply_salsee_filter = TRUE)
mw <- build_inflow_layered(base, "micro_type", "Micro + Wage")
mm <- build_inflow_layered(base, "micro_type", "Micro + Micro")
mo <- build_inflow_layered(base, "micro_type", "Micro only")

wm_stats <- write_one(
  wm,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Wage+Micro inflow transitioners by origin, year, and salsee top-10\\% layer (micro\\_type)",
  label = "tab:wm_inflows_yearly_salsee",
  file_name = "table_wm_inflows_yearly_salsee.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Wage + Micro in micro\\_type, non-missing annual salsee estimate built with salsee>0 and salsee<9999998."
)

mw_stats <- write_one_simple(
  mw,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Micro+Wage inflow transitioners by origin and year (micro\\_type)",
  label = "tab:mw_inflows_yearly",
  file_name = "table_mw_inflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Micro + Wage in micro\\_type."
)

mm_stats <- write_one_simple(
  mm,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Micro+Micro inflow transitioners by origin and year (micro\\_type)",
  label = "tab:mm_inflows_yearly",
  file_name = "table_mm_inflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Micro + Micro in micro\\_type."
)

mo_stats <- write_one_simple(
  mo,
  status_col = "origin_status",
  header_label = "Transition origin",
  caption = "Micro only inflow transitioners by origin and year (micro\\_type)",
  label = "tab:mo_inflows_yearly",
  file_name = "table_mo_inflows_yearly.tex",
  note_text_prefix = "Unweighted counts. Transitioners only, active population (acteu=1), target state Micro only in micro\\_type."
)

cat("WM inflow total:", wm_stats[["total"]], "| Top10:", wm_stats[["top10"]], "| Bottom90:", wm_stats[["bottom90"]], "\n")
cat("MW inflow total:", mw_stats[["total"]], "\n")
cat("MM inflow total:", mm_stats[["total"]], "\n")
cat("MO inflow total:", mo_stats[["total"]], "\n")

compile_tables_pdf(
  table_files = c(
    "table_wm_inflows_yearly_salsee.tex",
    "table_mw_inflows_yearly.tex",
    "table_mm_inflows_yearly.tex",
    "table_mo_inflows_yearly.tex"
  ),
  pdf_name = "inflow_transition_tables_micro.pdf",
  title_text = "Inflow Transition Tables (micro\\_type)"
)

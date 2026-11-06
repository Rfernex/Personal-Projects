
# === Full-coefficient tables for 4 core ITS GEE logit models ==================
# Companion to the 4 core scripts (its_gee_logit_{me,wm,se,wi}.R).
# Those scripts hide control coefficients with coef_omit. This script re-fits
# Model 3 (full controls) for each of the 4 job states and outputs the COMPLETE
# coefficient table for sanity-checking control variable estimates.
#
# Job states:
#   me  : y = 1 if micro_type == "Micro only"         (sample: !is.na(micro_type))
#   wm  : y = 1 if micro_type == "Wage + Micro"       (sample: !is.na(micro_type))
#   se  : y = 1 if indep_type == "Independent only"   (sample: !is.na(indep_type))
#   wi  : y = 1 if indep_type == "Wage + Independent" (sample: !is.na(indep_type))
#
# Model 3 formula (all 4):
#   y ~ T_t + D_t + post_trend + quarter
#       + educ4 + children + gender + age + I(age^2)
#       + underemployed + sector
#
# Outputs (per job state):
#   table_its_gee_logit_{me,wm,se,wi}_full_coef.tex / _standalone.tex / .pdf
#
# Note: df_arrow, script_dir, output_dir provided by main_parquet_parallel.R
# =============================================================================

cat("Starting: full-coefficient tables for 4 core ITS GEE logit models...\n")

options(modelsummary_factory_latex = "kableExtra")

source(file.path(script_dir, "utils", "latex_helpers.R"))

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")
T_star      <- 9L

fml3 <- as.formula(paste0(
  "y ~ T_t + D_t + post_trend + quarter",
  " + educ4 + children + gender + age + I(age^2)",
  " + underemployed + sector"
))

# Full coef_map covering all Model 3 coefficients
coef_map_full <- c(
  # ITS variables
  "(Intercept)"                                 = "Intercept",
  "T_t"                                         = "Time trend ($T_t$)",
  "D_t"                                         = "Post-reform ($D_t$)",
  "post_trend"                                  = "Post $\\times$ slope ($D_t \\cdot (T_t - T^*)$)",
  # Seasonal
  "quarter2"                                    = "Q2 (seasonal)",
  "quarter3"                                    = "Q3 (seasonal)",
  "quarter4"                                    = "Q4 (seasonal)",
  # Education (ref = High >= licence)
  "educ4Upper-intermediate (bac+2)"             = "Educ: bac+2",
  "educ4Upper-secondary (bac)"                  = "Educ: bac",
  "educ4Lower-secondary or below"               = "Educ: lower-sec.",
  "educ4Non renseign\u00e9"                     = "Educ: non renseign\u00e9",
  # Children
  "children"                                    = "N. children",
  # Gender (ref = Male)
  "genderFemale"                                = "Female",
  # Age
  "age"                                         = "Age",
  "I(age^2)"                                    = "Age$^2$",
  # Underemployment (ref = No)
  "underemployedYes"                            = "Underemployed",
  # Sector (ref = Group A traditional: AZ+BE+FZ+GI)
  "sectorGroup B (services)"                    = "Sector: Group B (services)"
)

# Helper to build the full-coef table for one job state
run_full_coef <- function(type_var, type_val, outcome_label,
                          file_suffix, tex_title) {

  cat(sprintf("\n--- %s ---\n", outcome_label))

  # Build panel (identical to corresponding core script): denominator covers
  # all working actives (excl. agriculture); y = 0 for unclassifiable workers.
  df_panel <- df_arrow |>
    filter(
      acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L, !is.na(extri),
      !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"),
      date >= win_start, date <= win_end
    ) |>
    mutate(
      y = as.integer(!is.na(.data[[type_var]]) & .data[[type_var]] == type_val),

      T_t        = (year(date) - year(win_start)) * 4L +
                    quarter(date) - quarter(win_start) + 1L,
      D_t        = as.integer(date >= reform_date),
      post_trend = (T_t - T_star) * D_t,

      quarter = factor(trimester, levels = 1:4),

      educ4 = factor(case_when(
        dip %in% c("10", "12", "21", "22")    ~ "High (\u2265 licence)",
        dip %in% c("30", "31", "32", "33")    ~ "Upper-intermediate (bac+2)",
        dip %in% c("41", "42", "43", "44")    ~ "Upper-secondary (bac)",
        dip %in% c("50", "60", "70", "71")    ~ "Lower-secondary or below",
        TRUE                                   ~ "Non renseign\u00e9"
      ), levels = c(
        "High (\u2265 licence)", "Upper-intermediate (bac+2)",
        "Upper-secondary (bac)", "Lower-secondary or below", "Non renseign\u00e9"
      )),

      children = as.integer(pmin(nbenfind, 4L)),

      gender = factor(sexe, levels = c(1L, 2L), labels = c("Male", "Female")),

      underemployed = factor(
        if_else(!is.na(sousempl) & sousempl %in% c(1L, 2L, 3L), "Yes", "No"),
        levels = c("No", "Yes")
      ),

      sector = factor(case_when(
        nafg010n %in% c("AZ", "BE", "FZ", "GI")             ~ "Group A (traditional)",
        nafg010n %in% c("JZ", "KZ", "LZ", "MN", "OQ", "RU") ~ "Group B (services)",
        TRUE                                                 ~ NA_character_
      ), levels = c("Group A (traditional)", "Group B (services)")),

      w_raw      = as.numeric(extri),
      cluster_id = as.integer(factor(individual_id))
    ) |>
    filter(!is.na(gender), !is.na(children), !is.na(underemployed), !is.na(sector)) |>
    arrange(cluster_id, date) |>
    mutate(w = w_raw / mean(w_raw, na.rm = TRUE))

  cat(sprintf("  Obs: %s | y=1: %.3f%%\n",
              format(nrow(df_panel), big.mark = ","),
              100 * mean(df_panel$y, na.rm = TRUE)))

  gee3 <- tryCatch(
    geeglm(fml3, family = binomial("logit"),
           data = df_panel, id = cluster_id, weights = w, corstr = "independence"),
    error = function(e) {
      cat("  geeglm failed:", conditionMessage(e), "\n"); NULL
    }
  )

  if (is.null(gee3)) return(invisible(NULL))

  cat(sprintf("  Model 3 \u2014 converged=%s\n", gee3$geese$error == 0))

  # Print coefficient summary to console
  cat("\n  Coefficient summary:\n")
  print(broom::tidy(gee3) |>
          mutate(across(where(is.numeric), ~ round(.x, 4))) |>
          as.data.frame(), row.names = FALSE)

  # Build modelsummary table (single model, all coefficients)
  ms_tex <- tryCatch({
    as.character(modelsummary(
      list("(3) Full controls" = gee3),
      coef_map  = coef_map_full,
      # No coef_omit — show everything
      gof_map   = list(list(raw = "nobs", clean = "Observations", fmt = 0)),
      stars     = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
      output    = "latex",
      escape    = FALSE,
      title     = tex_title,
      notes     = paste0(
        "\\footnotesize ",
        "GEE logit (geepack), independence working correlation, cluster-robust sandwich SEs on individual\\_id, weighted by extri (normalized to mean=1). ",
        "Full Model 3 coefficient output for sanity-checking controls. ",
        "Omitted categories: education = High ($\\geq$ licence); sector = Agriculture; gender = Male; underemployed = No. ",
        "Sample: acteu = 1, age $\\geq$ 15, classifiable employment type, 2016-Q1 to 2019-Q4. ",
        "$^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$."
      )
    ))
  }, error = function(e) {
    cat("  modelsummary failed:", conditionMessage(e), "\n"); NULL
  })

  if (is.null(ms_tex)) return(invisible(NULL))

  # Fix tabular → tabularx (2 columns: label + 1 model)
  ms_tex <- gsub(
    "\\\\begin\\{tabular\\}(\\[t\\])?\\{lc\\}",
    "\\\\begin{tabularx}{\\\\linewidth}{l>{\\\\centering\\\\arraybackslash}X}",
    ms_tex
  )
  ms_tex <- gsub("\\\\end\\{tabular\\}", "\\\\end{tabularx}", ms_tex)
  ms_tex <- gsub(
    "(\\\\multicolumn\\{2\\}\\{)l(\\}\\{\\\\rule\\{0pt\\}\\{1em\\})",
    "\\1p{\\\\linewidth}\\2", ms_tex
  )
  ms_tex <- gsub("(\\\\rule\\{0pt\\}\\{1em\\})footnotesize ",
                 "\\1\\\\footnotesize ", ms_tex)
  ms_tex <- gsub("\\$geq\\$",       "$\\\\geq$",         ms_tex)
  ms_tex <- gsub("individual_id",   "individual\\\\_id", ms_tex)
  ms_tex <- sanitize_ms_tex(ms_tex)

  out_tex <- file.path(output_dir,
                       sprintf("table_its_gee_logit_%s_full_coef.tex", file_suffix))
  cat(ms_tex, file = out_tex)
  cat(paste0("  Table: ", basename(out_tex), "\n"))
  write_standalone_tex(paste(ms_tex, collapse = "\n"),
                       sub("\\.tex$", "_standalone.tex", out_tex),
                       orientation = "portrait_compact")
  compile_pdf(sprintf("its_gee_logit_%s_full_coef", file_suffix),
              output_dir, file_prefix = "table")

  invisible(NULL)
}

# =============================================================================
# Run for all 4 job states
# =============================================================================

configs <- list(
  list(type_var = "micro_type", type_val = "Micro only",
       outcome_label = "Micro only",
       file_suffix   = "me",
       tex_title     = "ITS GEE Logit (full coefficients): Micro only"),

  list(type_var = "micro_type", type_val = "Wage + Micro",
       outcome_label = "Wage + Micro",
       file_suffix   = "wm",
       tex_title     = "ITS GEE Logit (full coefficients): Wage + Micro"),

  list(type_var = "indep_type", type_val = "Independent only",
       outcome_label = "Independent only",
       file_suffix   = "se",
       tex_title     = "ITS GEE Logit (full coefficients): Independent only"),

  list(type_var = "indep_type", type_val = "Wage + Independent",
       outcome_label = "Wage + Independent",
       file_suffix   = "wi",
       tex_title     = "ITS GEE Logit (full coefficients): Wage + Independent")
)

for (cfg in configs) {
  run_full_coef(
    type_var      = cfg$type_var,
    type_val      = cfg$type_val,
    outcome_label = cfg$outcome_label,
    file_suffix   = cfg$file_suffix,
    tex_title     = cfg$tex_title
  )
}

cat("\n========================================\n")
cat("Full-coefficient tables \u2014 completed!\n")
cat("  Outputs: table_its_gee_logit_{me,wm,se,wi}_full_coef.tex\n")
cat("========================================\n")

                                                                                                                                                                        
# ======= Main analysis pipeline (reduced form) ================================
# Reads the EEC, builds every classification variable (micro_type, indep_type,
# occupation_state, sector classes, gross wages), then runs all the EDA, transition
# and ITS scripts. Runtime: about 1 hour.
# Everything is run twice, once per denominator:
#   On_Working_Actives : employed only (acteu == 1), used in the thesis
#   On_All_Actives     : employed + unemployed (acteu in 1, 2)
# Set BUILD_DF_ONLY <- TRUE before sourcing to build df_arrow and stop (used by
# the structural pipeline).
# ==============================================================================

# Variant table: drive the rest of the pipeline.
# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
if (!exists("ACTEU_VARIANTS")) {
  ACTEU_VARIANTS <- list(
    list(name = "On_Working_Actives", filter = c(1L)),
    list(name = "On_All_Actives",     filter = c(1L, 2L))
  )
}

# Defaults so utilities sourced before the variant loop get sensible values.
ACTEU_FILTER   <- ACTEU_VARIANTS[[1]]$filter
OUTPUT_VARIANT <- ACTEU_VARIANTS[[1]]$name

# Ensure pdflatex is callable from R no matter how the session was launched.
local({
  tex_bin <- "/Library/TeX/texbin"
  cur_path <- Sys.getenv("PATH")
  if (!grepl(tex_bin, cur_path, fixed = TRUE) && dir.exists(tex_bin))
    Sys.setenv(PATH = paste(tex_bin, cur_path, sep = ":"))
})

# Load required packages
cat("========================================\n")
cat("Starting analysis pipeline \n")
cat(paste("Start time:", Sys.time(), "\n"))
cat("========================================\n\n")

cat("[1/4] Loading packages...\n")
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, haven, dplyr, survey, ggplot2, tidyr, scales, lubridate, xtable, skimr,
               prais, lmtest, sandwich, tinytex,
               geepack, marginaleffects, modelsummary, broom, kableExtra,
               patchwork, gridExtra, parallel)
cat("      Packages loaded successfully!\n\n")

# Read Parquet file
cat("[2/4] Reading Parquet file...\n")
start_read <- Sys.time()
parquet_path <- EEC_PARQUET
analysis_start_date <- as.Date("2014-04-01") # 2014-Q2 lower bound (auto-entrepreneur identification reliability)

df_arrow <- open_dataset(parquet_path, format = "parquet") |>  
  rename(
    trimester = trim,
    individual = noi,
    household = ident
  ) |>
  select(
    nafemp2n, extrid, extridf, mchpub, fchpub, annee, achpub, nbtot, emp3nbh, emp2nbh,
    uneprof, schpubc, schpubb, schpuba, autoentc, autoentb, sexe, autoenta,
    nafemp3g010n, nafemp2g010n, chpubc, chpubb, plract, nafg010n, autoent,
    creaccp, hhc, empnbh, tam1b, extri, household, statutr, statut, stat2,
    stnred, sousempl, lnais, tppred, empnbh6, hhc6, cser, acteu, ddipl, dip, totnbh,
    stplc, stmn, stche, stc, statuts4, statuts3, statuts2, soub, soua, sou, raistp,
    nbtemp, echpub, dispplc, cstplc, creacc, chpubs4, chpubs3, chpubs2,
    chpub3, chpub2, chpub, autsal, am2nb, am1nb, age, nafemp3n, trimester,
    individual, inform, nafemp2g004n, nafg004n, css2, css3, css4,
    paiperc, csp, age3, salsee, nafg010pro2n, salmee, rga, revent,
    matri, nbenfind, typsal, typsec
  ) |>
  mutate(
    date = as.Date(paste0(annee, "-", (trimester - 1) * 3 + 1, "-01"))
  ) |>
  collect() |>  # Collect to data frame before non-Arrow-compatible operations
  filter(date >= analysis_start_date) |>
  mutate(
    individual_id = paste0(household, "_", individual),
    dip = case_when(
      is.na(dip) | dip == 0 ~ "",
      TRUE                  ~ sprintf("%.0f", dip)
    )
  )

# Patch dip for 2016-2017 from QC supplementary questionnaire files.
cat("      Patching dip from QC 2016/2017 supplementary files...\n")
qc_dip_path <- dirname(parquet_path)
qc_dip <- bind_rows(
  open_dataset(file.path(qc_dip_path, "qc2016.parquet")) |>
    select(ident, noi, annee, trim, dip) |> collect(),
  open_dataset(file.path(qc_dip_path, "qc2017.parquet")) |>
    select(ident, noi, annee, trim, dip) |> collect()
) |>
  mutate(
    noi   = as.double(noi),      # QC stores as char "01"; main stores as double 1
    annee = as.double(annee),
    trim  = as.double(trim),
    dip   = if_else(dip == "In", "", dip)  # recode "Inconnu" -> "" (Non renseigné)
  ) |>
  rename(household = ident, individual = noi, trimester = trim, dip_qc = dip)

df_arrow <- df_arrow |>
  left_join(qc_dip, by = c("household", "individual", "annee", "trimester")) |>
  mutate(
    dip = if_else(annee %in% c(2016, 2017), coalesce(dip_qc, dip), dip)
  ) |>
  select(-dip_qc)

n_patched <- sum(df_arrow$annee %in% c(2016, 2017) & df_arrow$dip != "" & !is.na(df_arrow$dip))
cat(sprintf("      dip patched: %s non-empty values for 2016-2017\n",
            format(n_patched, big.mark = ",")))

end_read <- Sys.time()
cat(paste("      Data loaded in", round(difftime(end_read, start_read, units = "secs"), 1), "seconds\n\n"))
cat(paste0("      Time lower bound applied: ", format(analysis_start_date), " (2014-Q2)\n\n"))

# Base output directory: top-level Output/ holds one folder per variant.
output_root <- file.path(EMP_DIR, "Output")
if (!dir.exists(output_root)) dir.create(output_root, recursive = TRUE)
base_output_dir <- file.path(output_root, OUTPUT_VARIANT)
if (!dir.exists(base_output_dir)) dir.create(base_output_dir, recursive = TRUE)
output_dir <- base_output_dir  # used by main-level outputs (e.g. dist_salsee.png)

# Create categorical variables (Arrow-optimized, already efficient)
cat("[3/4] Creating categorical variables...\n")
start_vars <- Sys.time()

df_arrow <- df_arrow |>
  mutate(

    # Microentrepreneur Classification
    # Distinguishes wage and micro-entrepreneur (auto-entrepreneur) job combinations.
    micro_type = factor(case_when(
      !is.na(autoentb) | !is.na(autoentc)                                         ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                                          ~ NA_character_,
      stc == 3 & plract == 2                                                       ~ "Wage only",
      autoent == 1 & plract == 2                                                   ~ "Micro only",
      plract == 1 & stc == 3 & autoenta == 1                                       ~ "Wage + Micro",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3                       ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)              ~ "Wage + Wage",
      plract == 1 & autoent == 1 & autoenta == 1                                   ~ "Micro + Micro",
      plract == 1 & autoent == 1 & statuts2 == 3                                   ~ "Micro + Wage",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Micro only",
                  "Wage + Wage", "Wage + Micro", "Micro + Wage", "Micro + Micro")),

    # Independent Classification
    # restrict to stc == 1 for independents (no salaried CEOs)
    indep_type = factor(case_when(
      stc %in% c(2L, 4L)                                                          ~ NA_character_,
      !is.na(statuts2) & statuts2 %in% c(2L, 4L)                                  ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                                          ~ NA_character_,
      stc == 3 & plract == 2                                                       ~ "Wage only",
      stc == 1 & plract == 2                                                       ~ "Independent only",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 1                       ~ "Wage + Independent",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3                       ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)              ~ "Wage + Wage",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 1                       ~ "Independent + Independent",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 3                       ~ "Independent + Wage",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Independent only",
                  "Wage + Wage", "Wage + Independent",
                  "Independent + Wage", "Independent + Independent")),

    # Independent Classification (with salaried CEOs)
    indep_type_broad = factor(case_when(
      !is.na(statuts3) | !is.na(statuts4)                                          ~ NA_character_,
      stc == 3 & plract == 2                                                       ~ "Wage only",
      stc %in% c(1L, 2L) & plract == 2                                             ~ "Independent only",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 %in% c(1L, 2L)            ~ "Wage + Independent",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3                       ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)              ~ "Wage + Wage",
      plract == 1 & stc %in% c(1L, 2L) & uneprof == 2 & statuts2 %in% c(1L, 2L) ~ "Independent + Independent",
      plract == 1 & stc %in% c(1L, 2L) & uneprof == 2 & statuts2 == 3            ~ "Independent + Wage",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Independent only",
                  "Wage + Wage", "Wage + Independent",
                  "Independent + Wage", "Independent + Independent")),

    # Microentrepreneur Classification (any job, broad)
    micro_any_type = factor(case_when(
      stc == 3 & plract == 2                                                              ~ "Wage only",
      autoent == 1 & plract == 2                                                          ~ "Micro only",
      plract == 1 & stc == 3 & (autoenta == 1 | autoentb == 1 | autoentc == 1)          ~ "Wage + Micro",
      plract == 1 & stc == 3 & (statuts2 == 3 | statuts3 == 3 | statuts4 == 3)         ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)                    ~ "Wage + Wage",
      plract == 1 & autoent == 1 & (autoenta == 1 | autoentb == 1 | autoentc == 1)      ~ "Micro + Micro",
      plract == 1 & autoent == 1 & (statuts2 == 3 | statuts3 == 3 | statuts4 == 3)     ~ "Micro + Wage",
      plract == 1                                                                         ~ "Pluriactive",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Micro only",
                  "Wage + Wage", "Wage + Micro", "Micro + Wage", "Micro + Micro",
                  "Pluriactive")),

    # Regime-selection variables
    wse_regime = factor(case_when(
      is.na(indep_type) | indep_type != "Wage + Independent" ~ NA_character_,
      !is.na(micro_type) & micro_type == "Wage + Micro"      ~ "Wage + Micro",
      TRUE                                                    ~ "Traditional independent"
    ), levels = c("Traditional independent", "Wage + Micro")),

    se_regime = factor(case_when(
      is.na(indep_type) | indep_type != "Independent only"   ~ NA_character_,
      !is.na(micro_type) & micro_type == "Micro only"        ~ "Micro only",
      TRUE                                                    ~ "Independent only"
    ), levels = c("Independent only", "Micro only")),

    # Independent Classification (any job, broad)
    indep_any_type = factor(case_when(
      stc %in% c(2L, 4L)                                                                 ~ NA_character_,
      !is.na(statuts2) & statuts2 %in% c(2L, 4L)                                         ~ NA_character_,
      stc == 3 & plract == 2                                                              ~ "Wage only",
      stc == 1 & plract == 2                                                              ~ "Independent only",
      plract == 1 & stc == 3 & (statuts2 == 1 | statuts3 == 1 | statuts4 == 1)         ~ "Wage + Independent",
      plract == 1 & stc == 3 & (statuts2 == 3 | statuts3 == 3 | statuts4 == 3)         ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)                    ~ "Wage + Wage",
      plract == 1 & stc == 1 & (statuts2 == 1 | statuts3 == 1 | statuts4 == 1)         ~ "Independent + Independent",
      plract == 1 & stc == 1 & (statuts2 == 3 | statuts3 == 3 | statuts4 == 3)         ~ "Independent + Wage",
      plract == 1                                                                         ~ "Pluriactive",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Independent only",
                  "Wage + Wage", "Wage + Independent",
                  "Independent + Wage", "Independent + Independent",
                  "Pluriactive"))

  )

# AZ (agriculture/forestry/fishing) exclusion
az_drop <- (df_arrow$nafg010n     %in% "AZ") |
           (df_arrow$nafg010pro2n %in% "AZ")

df_arrow <- df_arrow |>
  mutate(
    az_drop          = az_drop,
    micro_type       = factor(if_else(az_drop, NA_character_, as.character(micro_type)),
                              levels = levels(micro_type)),
    indep_type       = factor(if_else(az_drop, NA_character_, as.character(indep_type)),
                              levels = levels(indep_type)),
    indep_type_broad = factor(if_else(az_drop, NA_character_, as.character(indep_type_broad)),
                              levels = levels(indep_type_broad)),
    micro_any_type   = factor(if_else(az_drop, NA_character_, as.character(micro_any_type)),
                              levels = levels(micro_any_type)),
    indep_any_type   = factor(if_else(az_drop, NA_character_, as.character(indep_any_type)),
                              levels = levels(indep_any_type)),
    wse_regime       = factor(if_else(az_drop, NA_character_, as.character(wse_regime)),
                              levels = levels(wse_regime)),
    se_regime        = factor(if_else(az_drop, NA_character_, as.character(se_regime)),
                              levels = levels(se_regime))
  ) |>
  select(-az_drop)

# Occupation state (indep_type x micro regime, + unemployment)
# Builds on the AZ-adjusted indep_type and micro_type. Wage only, Wage + Wage
# and Unemployed (acteu == 2) carry over as before; the two "independent"
# states are each split by regime using the same rule as wse_regime/se_regime:
#   - Wage + Independent that is ALSO Wage + Micro  -> regime micro, else regime reel
#   - Independent only     that is ALSO Micro only  -> regime micro, else regime reel
# Other indep_type categories (Independent + Wage / + Independent) -> NA.
df_arrow <- df_arrow |>
  mutate(
    occupation_state = factor(case_when(
      !is.na(acteu) & acteu == 2L                       ~ "Unemployed",
      is.na(indep_type)                                 ~ NA_character_,
      indep_type == "Wage only"                         ~ "Wage only",
      indep_type == "Wage + Wage"                       ~ "Wage + Wage",
      indep_type == "Wage + Independent" &
        !is.na(micro_type) & micro_type == "Wage + Micro" ~ "Wage + Independent (régime micro)",
      indep_type == "Wage + Independent"                ~ "Wage + Independent (régime réel)",
      indep_type == "Independent only" &
        !is.na(micro_type) & micro_type == "Micro only"   ~ "Independent only (régime micro)",
      indep_type == "Independent only"                  ~ "Independent only (régime réel)",
      TRUE                                              ~ NA_character_
    ), levels = c("Wage only", "Wage + Wage",
                  "Wage + Independent (régime réel)", "Wage + Independent (régime micro)",
                  "Independent only (régime réel)",   "Independent only (régime micro)",
                  "Unemployed"))
  )

cat("      occupation_state created. Distribution:\n")
print(table(df_arrow$occupation_state, useNA = "ifany"))

# Continuous revent: geometric-mean midpoint of each annual-revenue bracket
# Contiguous bracket edges (A floored at 200, J capped at 150k); each bracket's
# geometric midpoint = sqrt of its two adjacent edges.
revent_edges  <- c(200, 6e3, 10e3, 15e3, 20e3, 25e3, 30e3, 35e3, 50e3, 100e3, 150e3)
revent_geomid <- setNames(sqrt(head(revent_edges, -1) * tail(revent_edges, -1)),
                          LETTERS[1:10])
df_arrow <- df_arrow |>
  mutate(revent_cont = unname(revent_geomid[as.character(revent)]))


# Micro-entrepreneur regime classes from sector (NA2008-10, A10)

# URSSAF social-contribution class:
#   1 BIC vente  2 BIC prestation  3 Liberal/CIPAV  4 Liberal/SSI  99 ambiguous/NA
map_soc_con <- function(code) {
  dplyr::case_when(
    code %in% "BE"                    ~ 1L,   # sale of goods
    code %in% "GI"                    ~ 1L,   # dominant: trade (G47) -> BIC vente
    code %in% c("FZ", "JZ", "KZ", "LZ") ~ 2L, # commercial/craft services
    code %in% "RU"                    ~ 3L,   # part of RU -> CIPAV
    code %in% "MN"                    ~ 3L,   # dominant: division M -> CIPAV
    code %in% "OQ"                    ~ 4L,   # dominant: health -> SSI (ex-RSI)
    TRUE                              ~ 99L   # AZ, "00", "", NA
  )
}

# CGI fiscal abatement class:
#   1 Sale 71%  2 Services 50%  3 BNC 34%  99 N/A
map_abatement <- function(code) {
  dplyr::case_when(
    code %in% "BE"                    ~ 1L,   # 71%: sale of goods/food
    code %in% "GI"                    ~ 1L,   # dominant: trade -> 71%
    code %in% c("FZ", "JZ", "KZ", "LZ") ~ 2L, # 50%: services
    code %in% "RU"                    ~ 2L,   # 50%: services
    code %in% c("MN", "OQ")           ~ 3L,   # 34%: non-commercial / liberal (BNC)
    TRUE                              ~ 99L   # AZ, "00", "", NA
  )
}

df_arrow <- df_arrow |>
  mutate(
    # Per-job assignment
    soc_con_class_main   = map_soc_con(nafg010n),
    soc_con_class_sec    = map_soc_con(nafg010pro2n),
    abatement_class_main = map_abatement(nafg010n),
    abatement_class_sec  = map_abatement(nafg010pro2n),

    # Use the secondary-job sector only for secondary-job (hybrid) micro workers.
    micro_is_secondary = !is.na(micro_type) & micro_type == "Wage + Micro",
    soc_con_class   = if_else(micro_is_secondary, soc_con_class_sec,   soc_con_class_main),
    abatement_class = if_else(micro_is_secondary, abatement_class_sec, abatement_class_main),

    # Dominant-activity ambiguity flags, on the sector actually used.
    eff_naf      = if_else(micro_is_secondary, nafg010pro2n, nafg010n),
    ambiguous_GI = as.integer(eff_naf %in% "GI"),
    ambiguous_MN = as.integer(eff_naf %in% "MN"),
    ambiguous_OQ = as.integer(eff_naf %in% "OQ")
  ) |>
  select(-micro_is_secondary, -eff_naf)
# soc_con_class / abatement_class (and their _main/_sec) are kept as INTEGER
# codes (1-4, 99) so downstream lookups can compare with == 1L etc.

cat("      soc_con_class / abatement_class created (main, sec, combined).\n")
cat("      Combined soc_con_class distribution:\n")
print(table(df_arrow$soc_con_class, useNA = "ifany"))
cat("      Combined abatement_class distribution:\n")
print(table(df_arrow$abatement_class, useNA = "ifany"))

# Net-to-gross correction for salmee and salsee
df_arrow <- df_arrow |>
  mutate(
    # Sector-specific micro contribution rate for the SECONDARY job, looked up
    # from soc_con_class_sec (the secondary-job sector). Used only for salsee,
    # because salsee/typsec describe the secondary activity.
    #   1 = BIC vente (12.8%)
    #   2 = BIC prestation (22.0%)
    #   3 = BNC CIPAV (22.2%)
    #   4 = BNC SSI (22.0%)
    #   99 = AZ or missing
    kappa_m_sec = case_when(
      soc_con_class_sec == 1L  ~ 0.128,
      soc_con_class_sec == 2L  ~ 0.220,
      soc_con_class_sec == 3L  ~ 0.222,
      soc_con_class_sec == 4L  ~ 0.220,
      TRUE                     ~ NA_real_
    ),

    # Primary job (salmee / typsal)
    # The primary job is wage employment in the types of interest (the "W" in
    # Wage only, Wage + Wage, Wage + Micro, Wage + Independent): wedge = 21.45%.
    salmee_gross = case_when(
      is.na(salmee) | salmee >= 9999998 ~ NA_real_,  # EEC missing codes 9999998/9999999
      typsal == 1L  ~ salmee / (1 - 0.2145),   # net -> gross (wage wedge)
      TRUE          ~ salmee                    # already gross, or typsal NA
    ),

    # Secondary job (salsee / typsec)
    # Wedge depends on the nature of the SECONDARY activity (the part after the
    # "+"). Micro checks precede independent checks because micro_type is a
    # subset of indep_type.
    salsee_gross = case_when(
      is.na(salsee) | salsee >= 9999998 ~ NA_real_,  # EEC missing codes 9999998/9999999
      typsec == 2L  ~ salsee,                   # already gross

      # Secondary job is WAGE (net): 21.45%
      typsec == 1L & ((!is.na(micro_type) & micro_type %in% c("Wage + Wage", "Micro + Wage")) |
                      (!is.na(indep_type) & indep_type %in% c("Wage + Wage", "Independent + Wage")))
        ~ salsee / (1 - 0.2145),

      # Secondary job is MICRO (net), sector-specific via soc_con_class_sec
      typsec == 1L & !is.na(micro_type) &
        micro_type %in% c("Wage + Micro", "Micro + Micro") &
        !is.na(kappa_m_sec)
        ~ salsee / (1 - kappa_m_sec),

      # Secondary job is MICRO (net), missing kappa: fall back to BIC prestation (22%)
      typsec == 1L & !is.na(micro_type) &
        micro_type %in% c("Wage + Micro", "Micro + Micro")
        ~ salsee / (1 - 0.220),

      # Secondary job is INDEPENDENT, regime reel (net): 45%
      typsec == 1L & !is.na(indep_type) &
        indep_type %in% c("Wage + Independent", "Independent + Independent")
        ~ salsee / (1 - 0.45),

      TRUE ~ salsee
    )
  )

end_vars <- Sys.time()
cat(paste("      Classification variables created in",
          round(difftime(end_vars, start_vars, units = "secs"), 1), "seconds\n\n"))

cat("      Category counts (active population, all quarters):\n")
for (v in c("micro_type", "indep_type", "indep_type_broad",
            "micro_any_type", "indep_any_type")) {
  cat(sprintf("      %s:\n", v))
  tbl <- sort(table(df_arrow[[v]], useNA = "ifany"), decreasing = TRUE)
  print(tbl)
  cat("\n")
}

# Annual salary estimate: mean monthly salsee_gross across observed quarters x 12.
annual_salsee <- df_arrow |>
  filter(!is.na(salsee_gross), salsee_gross > 0, salsee < 9999998) |>
  group_by(individual_id) |>
  summarise(salsee_monthly_avg = mean(salsee_gross), .groups = "drop") |>
  mutate(salsee_annual_est = salsee_monthly_avg * 12) |>
  select(individual_id, salsee_annual_est)

df_arrow <- df_arrow |>
  left_join(annual_salsee, by = "individual_id")

cat(paste0("      salsee_annual_est joined: ",
           format(sum(!is.na(df_arrow$salsee_annual_est)), big.mark = ","),
           " non-NA rows\n\n"))

# Sampling weights for variables surveyed in every quarter
svy_design <- svydesign(ids = ~household, weights = ~extri,
                        data = filter(df_arrow, !is.na(extri)))

# Sampling weigths for variables surveyed only in the first and last quarters
svy_design_long <- svydesign(ids = ~household, weights = ~extridf,
                              data = filter(df_arrow, !is.na(extridf)))

cat("      Survey design objects created:\n")
cat("        svy_design      — extri,   ~household (cross-sectional / stock)\n")
cat("        svy_design_long — extridf, ~household (longitudinal / wave-linked)\n\n")

# Downstream pipelines (e.g. Structural_Estimation) can set BUILD_DF_ONLY <- TRUE
# before sourcing this file to obtain a fully-built df_arrow without running the
# (~1h) graph/table generation below.
if (exists("BUILD_DF_ONLY") && isTRUE(BUILD_DF_ONLY)) {
  cat("BUILD_DF_ONLY = TRUE -> df_arrow is built; skipping graph/table generation.\n")
} else {

cat("[4/4] Generating graphs and tables...\n")
cat("      Running scripts sequentially to manage memory\n\n")

# Define script directory and list
script_dir <- EMP_DIR
all_scripts <- c(

  # EDA: Graphs
  "EDA/graph01_pluriactivity_types.R",
  "EDA/graph02_wage_self_only.R",
  "EDA/graph05_gender_trends.R",
  "EDA/graph06_plract_by_age.R",
  "EDA/graph07_plract_types_by_age.R",
  "EDA/graph08_entrepreneur_types_by_age.R",
  "EDA/graph09_entrepreneur_types.R",
  "EDA/graph_pluriactivity_among_micro.R",
  "EDA/graph10_salmee_salsee_revent_reform.R",
  "EDA/graph13_hours_wage_independent_reform.R",
  "EDA/graph14_underemployment_by_indep_type.R",
  "EDA/graph15_hours_micro_reform.R",
  "EDA/graph_education_by_state.R",
  "EDA/graph_csp_by_state.R",
  "EDA/graph_wage_dist_w_vs_wse.R",
  "EDA/graph_earnings_distributions.R",
  "EDA/graph_within_cell_selection.R",
  "EDA/graph_hhc_distribution_by_type.R",
  "EDA/graph_underemployment_stplc.R",
  "EDA/graph_overemployment_stmn.R",

  # EDA: Tables
  "EDA/table_entrepreneurs_by_sector.R",
  "EDA/table_entrepreneur_characteristics.R",
  "EDA/table_balance_combined.R",
  "EDA/table_income_stats_by_type.R",
  "EDA/table_income_stats_by_sector.R",
  "EDA/table_wm_primary_vs_secondary_ranking.R",
  "EDA/table_sector_composition_by_quarter.R",
  "EDA/table_emp_status_by_type.R",
  "EDA/table_emp_status_by_type_individuals.R",

  # Transition Analyses
  "Transition Analyses/transition_matrices_quarterly.R",
  "Transition Analyses/transition_matrices_quarterly_micro.R",
  "Transition Analyses/transition_matrices_pre_post.R",
  "Transition Analyses/transition_matrices_pre_post_micro.R",
  "Transition Analyses/make_inflow_tables.R",
  "Transition Analyses/make_outflow_tables.R",

  # Aggregate ITS (WSE + SE, indep_type)
  "ITS/its_extensive_margin_response.R",
  "ITS/its_intensive_margin_response.R",
  "ITS/compile_its_pdfs.R",
  "ITS/its_extensive_margin_micro.R",
  "ITS/its_intensive_margin_micro.R",
  "ITS/compile_its_micro_pdfs.R",

  # Aggregate ITS robustness (indep_type: WSE + SE)
  "ITS_Robustness/its_reduced_window.R",
  "ITS_Robustness/its_placebo.R",
  "ITS_Robustness/run_its_ols_robustness.R",
  "ITS_Robustness/its_residual_nonlinearity.R",

  # Aggregate ITS robustness (micro_type: WME + ME)
  "ITS_Robustness/its_reduced_window_micro.R",
  "ITS_Robustness/its_placebo_micro.R",
  "ITS_Robustness/run_its_ols_robustness_micro.R",
  "ITS_Robustness/its_residual_nonlinearity_micro.R",
  "ITS_Robustness/compile_its_robustness_micro_pdfs.R",

  # Individual-level ITS (weighted logit/lm + cluster-robust SEs), indep_type
  "ITS_Individual/its_indiv_logit_wage_independent.R",
  "ITS_Individual/its_indiv_logit_se_independent.R",
  "ITS_Individual/its_indiv_linear_hours_indep.R",

  # Individual-level ITS, micro_type
  "ITS_Individual/its_indiv_logit_wage_micro.R",
  "ITS_Individual/its_indiv_logit_wage_micro_placebo.R",
  "ITS_Individual/its_indiv_rolling_placebo.R",
  "ITS_Individual/its_indiv_logit_micro_only.R",
  "ITS_Individual/its_indiv_linear_hours_micro.R",

  # RDiT supplementary robustness (kink-RDD on share series)
  "ITS_RDiT/rdit_kink_share_outcomes.R"
)

# Run scripts for each variant (employed-only and total-active).
start_graphs <- Sys.time()
for (variant in ACTEU_VARIANTS) {
  ACTEU_FILTER   <<- variant$filter
  OUTPUT_VARIANT <<- variant$name
  base_output_dir <<- file.path(output_root, OUTPUT_VARIANT)
  if (!dir.exists(base_output_dir)) dir.create(base_output_dir, recursive = TRUE)

  cat(sprintf("\n========================================\n"))
  cat(sprintf("VARIANT: %s   (acteu in {%s})\n",
              OUTPUT_VARIANT, paste(ACTEU_FILTER, collapse = ", ")))
  cat(sprintf("Output dir: %s\n", base_output_dir))
  cat(sprintf("========================================\n\n"))

  # Map source-folder names to output subfolder names.
  output_subfolder_map <- list(
    "ITS"            = "ITS_Aggregate",
    "ITS_Robustness" = "ITS_Aggregate_Robustness",
    "ITS_RDiT"       = "ITS_individual_RDiT"
  )

  for (script in all_scripts) {
    src_subfolder <- dirname(script)
    subfolder     <- output_subfolder_map[[src_subfolder]]
    if (is.null(subfolder)) subfolder <- src_subfolder
    output_dir <- file.path(base_output_dir, subfolder)
    if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
    cat(paste0("   Running ", script, "...\n"))
    source(file.path(script_dir, script))
  }

  # Per-variant cleanup: prevent .aux/.log/.tex artefacts from accumulating
  # across variants and surface compilation failures via .failed.tex rename.
  cat(sprintf("\n      Cleanup for variant '%s'...\n", OUTPUT_VARIANT))
  cleanup_root <- base_output_dir
  source(file.path(script_dir, "utils", "cleanup_artifacts.R"))
  rm(cleanup_root)
}
end_graphs <- Sys.time()

cat(paste("\n      All graphs/tables (both variants) completed in",
          round(difftime(end_graphs, start_graphs, units = "mins"), 1), "minutes\n\n"))

cat("Running final cleanup of LaTeX build artifacts...\n")
source(file.path(script_dir, "utils", "cleanup_artifacts.R"))

cat("\n========================================\n")
cat("Pipeline completed successfully!\n")
cat(paste("End time:", Sys.time(), "\n"))
cat(paste("Total execution time:", round(difftime(Sys.time(), start_read, units = "mins"), 1), "minutes\n"))
cat("========================================\n")

}  # end if (!BUILD_DF_ONLY)

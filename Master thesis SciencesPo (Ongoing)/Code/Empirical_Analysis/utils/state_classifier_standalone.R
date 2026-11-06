# ======= Occupation-state classifier as a function ============================
# Copy of the micro_type / indep_type / occupation_state rules of main.R, wrapped
# in a function so build_its_targets.R can classify the raw EEC.
# Any change to the rules in main.R must be copied here.
# ==============================================================================
suppressMessages(library(dplyr))

classify_occupation_state <- function(df) {
  df <- df |>
    mutate(
      # main.R 134-146 (verbatim)
      micro_type = factor(case_when(
        !is.na(autoentb) | !is.na(autoentc)                          ~ NA_character_,
        !is.na(statuts3) | !is.na(statuts4)                          ~ NA_character_,
        stc == 3 & plract == 2                                       ~ "Wage only",
        autoent == 1 & plract == 2                                   ~ "Micro only",
        plract == 1 & stc == 3 & autoenta == 1                       ~ "Wage + Micro",
        plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3        ~ "Wage + Wage",
        plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)~ "Wage + Wage",
        plract == 1 & autoent == 1 & autoenta == 1                   ~ "Micro + Micro",
        plract == 1 & autoent == 1 & statuts2 == 3                   ~ "Micro + Wage",
        TRUE ~ NA_character_
      ), levels = c("Wage only", "Micro only",
                    "Wage + Wage", "Wage + Micro", "Micro + Wage", "Micro + Micro")),

      # main.R 150-164 (verbatim)
      indep_type = factor(case_when(
        stc %in% c(2L, 4L)                                           ~ NA_character_,
        !is.na(statuts2) & statuts2 %in% c(2L, 4L)                   ~ NA_character_,
        !is.na(statuts3) | !is.na(statuts4)                          ~ NA_character_,
        stc == 3 & plract == 2                                       ~ "Wage only",
        stc == 1 & plract == 2                                       ~ "Independent only",
        plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 1        ~ "Wage + Independent",
        plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3        ~ "Wage + Wage",
        plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)~ "Wage + Wage",
        plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 1        ~ "Independent + Independent",
        plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 3        ~ "Independent + Wage",
        TRUE ~ NA_character_
      ), levels = c("Wage only", "Independent only",
                    "Wage + Wage", "Wage + Independent",
                    "Independent + Wage", "Independent + Independent"))
    )

  # main.R 229-251: AZ (agriculture) exclusion NA-s the classification. Belt and
  # suspenders here, since the build also drops AZ rows from the base (matching
  # build_panel). Reproduced for faithfulness.
  az_drop <- (df$nafg010n %in% "AZ") | (df$nafg010pro2n %in% "AZ")
  df <- df |>
    mutate(
      micro_type = factor(if_else(az_drop, NA_character_, as.character(micro_type)),
                          levels = levels(micro_type)),
      indep_type = factor(if_else(az_drop, NA_character_, as.character(indep_type)),
                          levels = levels(indep_type))
    )

  # main.R 262-277 (verbatim)
  df |>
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
}

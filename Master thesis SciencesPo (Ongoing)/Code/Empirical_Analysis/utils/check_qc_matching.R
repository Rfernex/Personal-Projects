# === QC 2016/2017 — individual matching check ================================
# Purpose  : Verify that individuals in qc2016.parquet and qc2017.parquet can
#            be matched to the main EEC panel (eec2010_2024.parquet).
#
# Identifier logic:
#   Main file  : individual_id = paste0(ident, "_", noi)
#                (ident = household ID, noi = person number within household)
#   QC files   : same — ident and noi are present with identical format.
#   Match key  : ident + noi + annee + trim
#                The QC is administered once per year (first interview quarter),
#                so each individual appears once per year in the QC file.
#                Adding trim pins the match to the exact quarter.
#
# Output   : console report (match rates, dip distribution for matched obs)
# Run      : source this file after running convert_qc_to_parquet.R
# =============================================================================

library(arrow)
library(dplyr)

data_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Data (CONFIDENTIAL)/EEmploi_2002_2013"

cat("=== QC 2016/2017 matching check ===\n\n")

# =============================================================================
# 1. Load identifier columns from main file (2016 and 2017 only)
# =============================================================================

cat("[1/4] Reading main file identifiers for 2016-2017...\n")

main_ids <- open_dataset(file.path(data_dir, "eec2010_2024.parquet")) |>
  select(ident, noi, annee, trim) |>
  filter(annee %in% c(2016, 2017)) |>   # annee is numeric in main parquet
  collect() |>
  mutate(
    annee = as.integer(annee),
    trim  = as.integer(trim),
    noi   = as.integer(noi),   # double in main parquet; cast to integer for join
    ident = as.character(ident),
    individual_id = paste0(ident, "_", noi)
  )

cat(sprintf("  Main file: %d rows for 2016-2017 (%d unique individuals)\n",
            nrow(main_ids),
            n_distinct(main_ids$individual_id)))
cat(sprintf("  Main 2016: %d rows, %d unique individuals\n",
            sum(main_ids$annee == "2016"),
            n_distinct(main_ids$individual_id[main_ids$annee == "2016"])))
cat(sprintf("  Main 2017: %d rows, %d unique individuals\n",
            sum(main_ids$annee == "2017"),
            n_distinct(main_ids$individual_id[main_ids$annee == "2017"])))

# =============================================================================
# 2. Load QC files (identifiers + dip only)
# =============================================================================

cat("\n[2/4] Reading QC parquet files...\n")

read_qc <- function(path, year_label) {
  df <- open_dataset(path) |>
    select(ident, noi, annee, trim, dip) |>
    collect() |>
    mutate(
      annee = as.integer(annee),  # character in QC parquet; cast to match main
      trim  = as.integer(trim),
      noi   = as.integer(noi),    # character "01","02"... → integer 1,2...
      ident = as.character(ident),
      individual_id = paste0(ident, "_", noi)
    )
  cat(sprintf("  QC %s: %d rows, %d unique individuals\n",
              year_label, nrow(df), n_distinct(df$individual_id)))
  df
}

qc2016 <- read_qc(file.path(data_dir, "qc2016.parquet"), "2016")
qc2017 <- read_qc(file.path(data_dir, "qc2017.parquet"), "2017")

# =============================================================================
# 3. Match on ident + noi + annee + trim
# =============================================================================

cat("\n[3/4] Matching on ident + noi + annee + trim...\n")

check_match <- function(qc_df, main_df, year_label) {
  main_yr <- main_df |> filter(annee == as.integer(year_label))

  # Exact match: ident + noi + annee + trim
  key_qc   <- paste0(qc_df$ident, "_", qc_df$noi, "_", qc_df$annee, "_", qc_df$trim)
  key_main <- paste0(main_yr$ident, "_", main_yr$noi, "_", main_yr$annee, "_", main_yr$trim)

  n_qc        <- length(key_qc)
  n_main      <- length(unique(key_main))
  n_matched   <- sum(key_qc %in% key_main)
  pct_matched <- n_matched / n_qc * 100

  cat(sprintf("\n  --- QC %s ---\n", year_label))
  cat(sprintf("  QC rows                        : %d\n", n_qc))
  cat(sprintf("  Main rows (annee=%s)           : %d\n", year_label, nrow(main_yr)))
  cat(sprintf("  Matched (ident+noi+annee+trim) : %d (%.1f%% of QC)\n",
              n_matched, pct_matched))

  # Also check looser match: ident + noi + annee only (ignoring trim)
  key_qc2   <- paste0(qc_df$ident, "_", qc_df$noi, "_", qc_df$annee)
  key_main2 <- paste0(main_yr$ident, "_", main_yr$noi, "_", main_yr$annee)
  n_matched2   <- sum(key_qc2 %in% unique(key_main2))
  pct_matched2 <- n_matched2 / n_qc * 100
  cat(sprintf("  Matched (ident+noi+annee only) : %d (%.1f%% of QC)\n",
              n_matched2, pct_matched2))

  # dip distribution for matched rows (exact match)
  matched_qc <- qc_df[key_qc %in% key_main, ]
  cat(sprintf("\n  dip distribution for matched individuals (QC %s):\n", year_label))
  dip_tbl <- sort(table(matched_qc$dip, useNA = "ifany"), decreasing = TRUE)
  print(dip_tbl)

  invisible(list(qc = qc_df, matched_keys = key_qc[key_qc %in% key_main]))
}

res2016 <- check_match(qc2016, main_ids, "2016")
res2017 <- check_match(qc2017, main_ids, "2017")

# =============================================================================
# 4. Summary
# =============================================================================

cat("\n[4/4] Summary\n")
cat("  If match rates are high (>90%), dip from QC files can be merged into\n")
cat("  the main panel for 2016-2017 using ident + noi + annee + trim as key.\n")
cat("  The 'In' dip value should be treated as non-response (same as empty string).\n")
cat("\n=== Done ===\n")

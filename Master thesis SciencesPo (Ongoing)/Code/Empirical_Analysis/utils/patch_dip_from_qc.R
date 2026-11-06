# === Patch dip from QC 2016/2017 — NOTE: approach changed ===================
# The dip patch is now done at runtime inside main_parquet_parallel.R (after
# collect()) rather than writing a separate patched parquet. Loading the full
# main panel into a standalone R session caused OOM (exit 137); since the main
# pipeline already holds df_arrow in memory, patching there is free.
#
# This file is kept for reference and documents the matching verification.
# The actual patch logic lives in main_parquet_parallel.R immediately after
# the collect() call.
#
# Match key : household (ident) + individual (noi) + annee + trimester (trim)
#             — verified 100% match for both years in check_qc_matching.R
# dip "In"  : Inconnu (6 obs 2016, 1 obs 2017) — recoded to "" at patch time
# =============================================================================
stop("This script is superseded. The dip patch runs inside main_parquet_parallel.R.")

library(arrow)
library(dplyr)

data_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Data (CONFIDENTIAL)/EEmploi_2002_2013"

cat("=== Patching dip from QC 2016/2017 into main panel ===\n\n")

# =============================================================================
# 1. Load dip lookup tables from QC parquets
# =============================================================================

cat("[1/4] Loading dip from QC parquets...\n")

load_qc_dip <- function(path, year_label) {
  df <- open_dataset(path) |>
    select(ident, noi, annee, trim, dip) |>
    collect() |>
    mutate(
      noi   = as.integer(noi),
      annee = as.integer(annee),
      trim  = as.integer(trim),
      # Recode "In" (Inconnu, 7 obs total) to "" to match Non renseigné coding
      dip_qc = if_else(dip == "In", "", dip)
    ) |>
    select(ident, noi, annee, trim, dip_qc)
  cat(sprintf("  QC %s: %d rows loaded\n", year_label, nrow(df)))
  df
}

qc2016_dip <- load_qc_dip(file.path(data_dir, "qc2016.parquet"), "2016")
qc2017_dip <- load_qc_dip(file.path(data_dir, "qc2017.parquet"), "2017")
qc_dip     <- bind_rows(qc2016_dip, qc2017_dip)
cat(sprintf("  Combined QC lookup: %d rows\n", nrow(qc_dip)))

# =============================================================================
# 2. Load main panel
# =============================================================================

cat("\n[2/4] Loading main panel...\n")
t0 <- Sys.time()
main <- open_dataset(file.path(data_dir, "eec2010_2024.parquet")) |>
  collect() |>
  mutate(
    noi_int   = as.integer(noi),
    annee_int = as.integer(annee),
    trim_int  = as.integer(trim)
  )
cat(sprintf("  Loaded: %d rows x %d cols in %.0f sec\n",
            nrow(main), ncol(main),
            as.numeric(difftime(Sys.time(), t0, units = "secs"))))

# =============================================================================
# 3. Left-join dip_qc; patch dip where year is 2016 or 2017
# =============================================================================

cat("\n[3/4] Joining and patching dip...\n")

main_patched <- main |>
  left_join(
    qc_dip,
    by = c("ident" = "ident",
           "noi_int"   = "noi",
           "annee_int" = "annee",
           "trim_int"  = "trim")
  ) |>
  mutate(
    # For 2016-2017: replace dip with dip_qc (which is always non-NA since match=100%)
    # For all other years: keep original dip unchanged
    dip = if_else(annee_int %in% c(2016L, 2017L), dip_qc, dip)
  ) |>
  select(-noi_int, -annee_int, -trim_int, -dip_qc)

# Verification
cat("  dip coverage before/after patching:\n")
cat(sprintf("    2016 — dip empty/NA before: %.1f%% | after: %.1f%%\n",
            mean(main$dip[main$annee_int == 2016] %in% c("", NA)) * 100,
            mean(main_patched$dip[main_patched$annee == 2016] %in% c("", NA)) * 100))
cat(sprintf("    2017 — dip empty/NA before: %.1f%% | after: %.1f%%\n",
            mean(main$dip[main$annee_int == 2017] %in% c("", NA)) * 100,
            mean(main_patched$dip[main_patched$annee == 2017] %in% c("", NA)) * 100))
cat(sprintf("    2018 — dip empty/NA (should be unchanged): %.1f%%\n",
            mean(main_patched$dip[main_patched$annee == 2018] %in% c("", NA)) * 100))

# =============================================================================
# 4. Write patched parquet
# =============================================================================

out_path <- file.path(data_dir, "eec2010_2024_dip_patched.parquet")
cat(sprintf("\n[4/4] Writing patched parquet to:\n  %s\n", out_path))
t1 <- Sys.time()
write_parquet(main_patched, out_path)
cat(sprintf("  Written in %.0f sec | Size: %.0f MB\n",
            as.numeric(difftime(Sys.time(), t1, units = "secs")),
            file.info(out_path)$size / 1e6))

cat("\n=== Done. Update parquet_path in main_parquet_parallel.R to use the patched file. ===\n")

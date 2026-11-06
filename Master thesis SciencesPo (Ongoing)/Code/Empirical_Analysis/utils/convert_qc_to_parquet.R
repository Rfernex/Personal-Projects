# ======= Convert the 2016 and 2017 complementary questionnaires to parquet (run once) ===
# Used to fill in the diploma variable (dip) for 2016-2017 in main.R.
# Inputs are read from ~/Downloads, outputs go next to the EEC parquet.
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
library(haven)
library(arrow)

data_dir <- DATA_DIR

convert_qc <- function(dta_path, parquet_path) {
  cat(paste0("Reading ", basename(dta_path), "...\n"))
  t0 <- Sys.time()
  df <- read_dta(dta_path)
  cat(sprintf("  Read: %d rows x %d cols in %.1f sec\n",
              nrow(df), ncol(df),
              as.numeric(difftime(Sys.time(), t0, units = "secs"))))

  # Strip Stata labels so Arrow can write cleanly
  df <- zap_labels(df)

  cat(paste0("Writing ", basename(parquet_path), "...\n"))
  t1 <- Sys.time()
  write_parquet(df, parquet_path)
  cat(sprintf("  Written in %.1f sec\n",
              as.numeric(difftime(Sys.time(), t1, units = "secs"))))
  cat(sprintf("  File size: %.1f MB\n",
              file.info(parquet_path)$size / 1e6))
  invisible(NULL)
}

convert_qc(
  dta_path     = "~/Downloads/qc2016.dta",
  parquet_path = file.path(data_dir, "qc2016.parquet")
)

convert_qc(
  dta_path     = "~/Downloads/qc2017.dta",
  parquet_path = file.path(data_dir, "qc2017.parquet")
)

cat("\nDone. Both files written to:\n")
cat(paste0("  ", data_dir, "/qc2016.parquet\n"))
cat(paste0("  ", data_dir, "/qc2017.parquet\n"))

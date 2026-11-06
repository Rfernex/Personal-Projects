# ======= Convert the EEC Stata file to parquet (run once) =====================
# Parquet reads much faster than .dta.
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
cat("========================================\n")
cat("Converting .dta to .parquet format\n")
cat("========================================\n\n")

if (!require("pacman")) install.packages("pacman")
pacman::p_load(parquetize)

# Input and output paths
dta_path <- file.path(DATA_DIR, "eec2010_2024.dta")
parquet_path <- EEC_PARQUET

cat("Converting Stata file to Parquet format...\n")
cat("This may take 20-40 minutes for a 23GB file...\n\n")
start_time <- Sys.time()

# Direct conversion using parquetize - more memory efficient
table_to_parquet(
  path_to_file = dta_path,
  path_to_parquet = parquet_path,
  compression = "snappy"
)

write_time <- Sys.time()
cat(paste("\n  Conversion completed in", round(difftime(write_time, start_time, units = "mins"), 1), "minutes\n\n"))

# Check file sizes
dta_size <- file.info(dta_path)$size / 1024^3  # GB
parquet_size <- file.info(parquet_path)$size / 1024^3  # GB

cat("========================================\n")
cat("Conversion completed!\n")
cat(paste("Original .dta size:", round(dta_size, 2), "GB\n"))
cat(paste("Parquet size:", round(parquet_size, 2), "GB\n"))
cat(paste("Compression ratio:", round(dta_size / parquet_size, 2), "x\n"))
cat(paste("Total time:", round(difftime(write_time, start_time, units = "mins"), 1), "minutes\n"))
cat("========================================\n\n")

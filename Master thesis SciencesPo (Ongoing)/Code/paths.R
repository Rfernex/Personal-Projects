# ======= Project paths ========================================================
# Every folder the pipeline reads from or writes to is defined here, once.
# To run the package on another machine, set the environment variable
# THESIS_CODE_ROOT to the "Code" folder (or edit the default below).
# ==============================================================================

CODE_ROOT <- Sys.getenv(
  "THESIS_CODE_ROOT",
  unset = "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"
)

# Code folders
EMP_DIR    <- file.path(CODE_ROOT, "Empirical_Analysis")
STRUCT_DIR <- file.path(CODE_ROOT, "Structural_Estimation")

# Confidential EEC data (not shipped with the package, see README)
DATA_DIR    <- file.path(dirname(CODE_ROOT), "Data (CONFIDENTIAL)", "EEmploi_2002_2013")
EEC_PARQUET <- file.path(DATA_DIR, "eec2010_2024.parquet")

# === Compile all LaTeX tables to PDF ==========================================
# Run AFTER the main pipeline. Finds every table_*.tex in output/,
# generates standalone wrappers if missing, compiles to PDF,
# then removes all .tex, .aux, .log files.
# =============================================================================

cat("========================================\n")
cat("Compiling all LaTeX tables to PDF\n")
cat(paste("Start:", Sys.time(), "\n"))
cat("========================================\n\n")

library(tinytex)

# Ensure TeX is on PATH (macOS TeX Live)
old_path <- Sys.getenv("PATH")
Sys.setenv(PATH = paste("/Library/TeX/texbin", old_path, sep = ":"))
on.exit(Sys.setenv(PATH = old_path))

# Source write_standalone_tex helper
source(file.path(script_dir, "utils", "latex_helpers.R"))

output_root <- file.path(script_dir, "output")

# ── Step 1: Create standalone wrappers for any .tex that doesn't have one ─────
base_files <- list.files(output_root, pattern = "^table_.*\\.tex$",
                         recursive = TRUE, full.names = TRUE)
base_files <- base_files[!grepl("_standalone\\.tex$", base_files)]

n_created <- 0L
for (bf in base_files) {
  sa <- sub("\\.tex$", "_standalone.tex", bf)
  if (!file.exists(sa)) {
    tex_content <- readLines(bf, warn = FALSE)
    write_standalone_tex(tex_content, sa)
    n_created <- n_created + 1L
    cat(sprintf("  Created standalone: %s\n", basename(sa)))
  }
}
if (n_created > 0) cat(sprintf("  → %d new standalone wrappers created.\n\n", n_created))

# ── Step 2: Compile all standalone tex files ──────────────────────────────────
standalone_files <- list.files(output_root, pattern = "_standalone\\.tex$",
                               recursive = TRUE, full.names = TRUE)

cat(sprintf("Found %d standalone .tex files to compile.\n\n", length(standalone_files)))

n_ok   <- 0L
n_fail <- 0L

for (sa in standalone_files) {
  # Target PDF: table_foo_standalone.tex → table_foo.pdf
  pdf_out <- sub("_standalone\\.tex$", ".pdf", sa)
  cat(sprintf("  Compiling: %s\n", basename(sa)))
  tryCatch({
    tinytex::pdflatex(sa, pdf_file = pdf_out, clean = FALSE)
    n_ok <- n_ok + 1L
    cat(sprintf("       → %s\n", basename(pdf_out)))
  }, error = function(e) {
    n_fail <<- n_fail + 1L
    cat(sprintf("    ✗ FAILED: %s\n", conditionMessage(e)))
  })
  # Clean aux/log even if compilation succeeded or failed
  for (ext in c(".aux", ".log")) {
    f <- sub("\\.tex$", ext, sa)
    if (file.exists(f)) file.remove(f)
  }
}

cat(sprintf("\nCompilation: %d succeeded, %d failed.\n", n_ok, n_fail))

# ── Cleanup: remove ALL .tex, .aux, .log files from output/ ──────────────────
cat("\nCleaning up .tex, .aux, .log files...\n")

cleanup_exts <- c("\\.tex$", "\\.aux$", "\\.log$")
n_removed <- 0L

for (pat in cleanup_exts) {
  files <- list.files(output_root, pattern = pat, recursive = TRUE, full.names = TRUE)
  if (length(files) > 0) {
    file.remove(files)
    n_removed <- n_removed + length(files)
    cat(sprintf("  Removed %d %s files\n", length(files), gsub("\\\\", "", pat)))
  }
}

cat(sprintf("\nDone! Removed %d files total. Only PDFs and images remain.\n", n_removed))
cat(paste("End:", Sys.time(), "\n"))

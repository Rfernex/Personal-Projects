# ======= Compile the ITS tables to PDF ========================================
# The analysis scripts only write *_standalone.tex files. This script compiles
# them at the end so a LaTeX error never stops the pipeline.
# ==============================================================================

cat("Starting ITS PDF compilation...\n")

its_output_dir <- file.path(base_output_dir, "ITS_Aggregate")

# Ensure the system TeX binary is on PATH (R's inherited PATH may omit it)
old_path <- Sys.getenv("PATH")
tex_bin  <- "/Library/TeX/texbin"
if (!grepl(tex_bin, old_path, fixed = TRUE))
  Sys.setenv(PATH = paste(tex_bin, old_path, sep = ":"))

standalone_files <- sort(list.files(
  its_output_dir, pattern = "_standalone\\.tex$", full.names = TRUE
))

if (length(standalone_files) == 0L) {
  cat("  No standalone .tex files found in", its_output_dir, "\n")
} else {
  cat(paste0("  Found ", length(standalone_files), " standalone files to compile.\n\n"))
}

n_ok   <- 0L
n_fail <- 0L
failed <- character(0)

for (tex_file in standalone_files) {
  # Output PDF has same base name but without "_standalone"
  pdf_file <- sub("_standalone\\.tex$", ".pdf", tex_file)
  log_file <- sub("\\.tex$", ".log", tex_file)
  base     <- basename(tex_file)

  tryCatch({
    # clean = FALSE keeps .log so we can inspect failures
    tinytex::pdflatex(tex_file, pdf_file = pdf_file, clean = FALSE)

    # On success: remove .aux, .log, and the _standalone.tex intermediate
    for (ext in c(".aux", ".log")) {
      f <- sub("\\.tex$", ext, tex_file)
      if (file.exists(f)) file.remove(f)
    }
    if (file.exists(tex_file)) file.remove(tex_file)

    n_ok <- n_ok + 1L
    cat(paste0("  OK:     ", basename(pdf_file), "\n"))

  }, error = function(e) {
    n_fail  <<- n_fail + 1L
    failed  <<- c(failed, base)
    cat(paste0("  FAILED: ", base, "\n"))
    cat(paste0("    ", conditionMessage(e), "\n"))

    # Extract and print the LaTeX error lines from the .log for immediate diagnosis
    if (file.exists(log_file)) {
      log_lines <- readLines(log_file, warn = FALSE)
      err_idx   <- grep("^!", log_lines)
      if (length(err_idx) > 0L) {
        cat("    LaTeX errors:\n")
        for (idx in err_idx[seq_len(min(5L, length(err_idx)))]) {
          cat(paste0("      ", log_lines[idx], "\n"))
          if (idx + 1L <= length(log_lines))
            cat(paste0("      ", log_lines[idx + 1L], "\n"))
        }
      }
      cat(paste0("    Full log printed above.\n"))
    }
    cat(paste0("    Source:  ", tex_file, "\n"))
    # Remove aux/log to avoid clutter
    for (ext in c(".aux", ".log")) {
      f <- sub("\\.tex$", ext, tex_file)
      if (file.exists(f)) file.remove(f)
    }
  })
}

Sys.setenv(PATH = old_path)

cat(paste0("\nITS PDF compilation complete: ",
           n_ok, " succeeded, ", n_fail, " failed.\n"))
if (n_fail > 0L) {
  cat("  Failed files (inspect _standalone.tex and .log for details):\n")
  for (f in failed) cat(paste0("    ", f, "\n"))
}

# Final sweep: remove any remaining _standalone.tex, .aux, and .log files
# (covers failed-then-fixed cases and any files not caught per-loop).
leftovers <- list.files(
  its_output_dir,
  pattern = "(_standalone\\.tex|\\.aux|\\.log)$",
  full.names = TRUE
)
if (length(leftovers) > 0L) {
  file.remove(leftovers)
  cat(paste0("  Cleaned up ", length(leftovers),
             " leftover intermediate file(s) (.tex/_standalone.tex/.aux/.log).\n"))
}

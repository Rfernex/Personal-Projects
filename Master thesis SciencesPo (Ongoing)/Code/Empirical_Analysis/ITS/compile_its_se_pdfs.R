# === Compile ITS_SE standalone .tex files to PDF =============================
# Mirrors ITS/compile_its_pdfs.R for the ITS_SE output folder.
# =============================================================================

cat("Starting ITS_SE PDF compilation...\n")

se_output_dir <- file.path(base_output_dir, "ITS_SE")

old_path <- Sys.getenv("PATH")
tex_bin  <- "/Library/TeX/texbin"
if (!grepl(tex_bin, old_path, fixed = TRUE))
  Sys.setenv(PATH = paste(tex_bin, old_path, sep = ":"))

standalone_files <- sort(list.files(
  se_output_dir, pattern = "_standalone\\.tex$", full.names = TRUE
))

if (length(standalone_files) == 0L) {
  cat("  No standalone .tex files found in", se_output_dir, "\n")
} else {
  cat(paste0("  Found ", length(standalone_files), " standalone files to compile.\n\n"))
}

n_ok <- 0L; n_fail <- 0L; failed <- character(0)

for (tex_file in standalone_files) {
  pdf_file <- sub("_standalone\\.tex$", ".pdf", tex_file)
  log_file <- sub("\\.tex$", ".log", tex_file)
  base     <- basename(tex_file)

  tryCatch({
    tinytex::pdflatex(tex_file, pdf_file = pdf_file, clean = FALSE)
    for (ext in c(".aux", ".log")) {
      f <- sub("\\.tex$", ext, tex_file)
      if (file.exists(f)) file.remove(f)
    }
    if (file.exists(tex_file)) file.remove(tex_file)
    n_ok <- n_ok + 1L
    cat(paste0("  OK:     ", basename(pdf_file), "\n"))
  }, error = function(e) {
    n_fail <<- n_fail + 1L; failed <<- c(failed, base)
    cat(paste0("  FAILED: ", base, "\n"))
    cat(paste0("    ", conditionMessage(e), "\n"))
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
    }
    for (ext in c(".aux", ".log")) {
      f <- sub("\\.tex$", ext, tex_file); if (file.exists(f)) file.remove(f)
    }
  })
}

Sys.setenv(PATH = old_path)

cat(paste0("\nITS_SE PDF compilation complete: ",
           n_ok, " succeeded, ", n_fail, " failed.\n"))
if (n_fail > 0L) {
  cat("  Failed files:\n")
  for (f in failed) cat(paste0("    ", f, "\n"))
}

leftovers <- list.files(
  se_output_dir,
  pattern = "(_standalone\\.tex|\\.aux|\\.log)$",
  full.names = TRUE
)
if (length(leftovers) > 0L) {
  file.remove(leftovers)
  cat(paste0("  Cleaned up ", length(leftovers), " leftover intermediate file(s).\n"))
}

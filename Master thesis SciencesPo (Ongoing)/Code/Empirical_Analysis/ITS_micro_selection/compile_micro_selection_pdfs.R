# === Compile micro-selection standalone .tex files to PDF ====================
# Compiles PDFs for both ITS_hybrid_micro_selection/ and ITS_micro_selection/
# output folders. Mirrors the logic of ITS/compile_its_pdfs.R.
# =============================================================================

cat("Starting PDF compilation: micro-selection outputs...\n")

old_path <- Sys.getenv("PATH")
tex_bin  <- "/Library/TeX/texbin"
if (!grepl(tex_bin, old_path, fixed = TRUE))
  Sys.setenv(PATH = paste(tex_bin, old_path, sep = ":"))

compile_folder <- function(folder_path) {
  standalone_files <- sort(list.files(
    folder_path, pattern = "_standalone\\.tex$", full.names = TRUE
  ))
  if (length(standalone_files) == 0L) {
    cat(paste0("  No standalone .tex files found in ", folder_path, "\n"))
    return(invisible(NULL))
  }
  cat(paste0("  Found ", length(standalone_files),
             " standalone files in ", basename(folder_path), "\n"))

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
      n_fail <<- n_fail + 1L
      failed <<- c(failed, base)
      cat(paste0("  FAILED: ", base, "\n  ", conditionMessage(e), "\n"))
      if (file.exists(log_file)) {
        log_lines <- readLines(log_file, warn = FALSE)
        err_idx   <- grep("^!", log_lines)
        if (length(err_idx) > 0L)
          for (idx in err_idx[seq_len(min(3L, length(err_idx)))]) {
            cat(paste0("    ", log_lines[idx], "\n"))
            if (idx + 1L <= length(log_lines))
              cat(paste0("    ", log_lines[idx + 1L], "\n"))
          }
      }
      for (ext in c(".aux", ".log")) {
        f <- sub("\\.tex$", ext, tex_file)
        if (file.exists(f)) file.remove(f)
      }
    })
  }

  cat(paste0("  ", basename(folder_path), ": ",
             n_ok, " succeeded, ", n_fail, " failed.\n"))

  leftovers <- list.files(folder_path,
    pattern = "(_standalone\\.tex|\\.aux|\\.log)$", full.names = TRUE)
  if (length(leftovers) > 0L) file.remove(leftovers)
}

compile_folder(file.path(base_output_dir, "ITS_hybrid_micro_selection"))
compile_folder(file.path(base_output_dir, "ITS_micro_selection"))

Sys.setenv(PATH = old_path)

cat("\n========================================\n")
cat("Micro-selection PDF compilation \u2014 completed!\n")
cat("========================================\n")

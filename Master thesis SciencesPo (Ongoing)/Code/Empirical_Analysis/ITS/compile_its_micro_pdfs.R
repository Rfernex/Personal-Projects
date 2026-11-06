# ======= Compile the micro ITS tables to PDF ==================================
# Same as compile_its_pdfs.R for the micro-entrepreneur tables.
# ==============================================================================

cat("Starting ITS Micro PDF compilation...\n")

# Ensure the system TeX binary is on PATH
old_path <- Sys.getenv("PATH")
tex_bin  <- "/Library/TeX/texbin"
if (!grepl(tex_bin, old_path, fixed = TRUE))
  Sys.setenv(PATH = paste(tex_bin, old_path, sep = ":"))

compile_dir <- function(dir_path) {
  if (!dir.exists(dir_path)) {
    cat(paste0("  Directory not found, skipping: ", dir_path, "\n"))
    return(list(ok = 0L, fail = 0L, failed = character(0)))
  }

  standalone_files <- sort(list.files(
    dir_path, pattern = "_standalone\\.tex$", full.names = TRUE
  ))

  if (length(standalone_files) == 0L) {
    cat(paste0("  No standalone .tex files found in ", basename(dir_path), "/\n"))
    return(list(ok = 0L, fail = 0L, failed = character(0)))
  }
  cat(paste0("  [", basename(dir_path), "/] Found ",
             length(standalone_files), " file(s) to compile.\n"))

  n_ok   <- 0L
  n_fail <- 0L
  failed <- character(0)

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
      n_fail  <<- n_fail + 1L
      failed  <<- c(failed, base)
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
        f <- sub("\\.tex$", ext, tex_file)
        if (file.exists(f)) file.remove(f)
      }
    })
  }

  # Final sweep for any remaining intermediates
  leftovers <- list.files(
    dir_path, pattern = "(_standalone\\.tex|\\.aux|\\.log)$", full.names = TRUE
  )
  if (length(leftovers) > 0L) {
    file.remove(leftovers)
    cat(paste0("  Cleaned up ", length(leftovers), " leftover(s) in ",
               basename(dir_path), "/\n"))
  }

  list(ok = n_ok, fail = n_fail, failed = failed)
}

res <- compile_dir(file.path(base_output_dir, "ITS_Aggregate"))

Sys.setenv(PATH = old_path)

cat(paste0("\nITS Micro PDF compilation complete: ",
           res$ok, " succeeded, ", res$fail, " failed.\n"))
if (res$fail > 0L) {
  cat("  Failed files:\n")
  for (f in res$failed) cat(paste0("    ", f, "\n"))
}

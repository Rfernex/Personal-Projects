# ======= Remove LaTeX build files =============================================
# Deletes .aux and .log files, deletes a .tex only if its .pdf exists, and
# renames a .tex without a .pdf to .failed.tex so failed compilations stay visible.
# Works on cleanup_root if it is set, otherwise on the whole project.
# ==============================================================================

if (exists("cleanup_root", inherits = TRUE) &&
    is.character(cleanup_root) && nzchar(cleanup_root)) {
  scan_root <- cleanup_root
} else {
  # Default: project root (two levels above script_dir: Code/ -> Empirical Analysis/)
  scan_root <- dirname(dirname(script_dir))
}

cat("cleanup_artifacts: scanning ", scan_root, "\n", sep = "")

aux_files <- list.files(scan_root, pattern = "\\.aux$",
                        recursive = TRUE, full.names = TRUE)
log_files <- list.files(scan_root, pattern = "\\.log$",
                        recursive = TRUE, full.names = TRUE)
log_files <- log_files[!grepl("(main_run|rerun_[^/]+_scripts)\\.log$",
                              basename(log_files))]
tex_files <- list.files(scan_root, pattern = "\\.tex$",
                        recursive = TRUE, full.names = TRUE)
# Don't reprocess files we already flagged in a prior cleanup pass.
tex_files <- tex_files[!grepl("\\.failed\\.tex$", tex_files)]

# Aux: always drop.
n_aux <- length(aux_files)
if (n_aux > 0L) file.remove(aux_files)

# Log: always drop (except the shell-tee pipeline logs filtered above).
n_log <- length(log_files)
if (n_log > 0L) file.remove(log_files)

# Tex: drop if a sibling .pdf exists. Otherwise:
#   * if the file is a fragment (no \documentclass), it was meant to be
#     \input{} into another doc; just drop it silently.
#   * if it's a full standalone (has \documentclass), rename to .failed.tex
#     so a real compilation failure stays visible.
pdf_companion <- function(tex_path) {
  base <- sub("_standalone\\.tex$", "", tex_path)
  base <- sub("\\.tex$",            "", base)
  paste0(base, ".pdf")
}
is_full_document <- function(tex_path) {
  # Read just the first ~50 lines to find \documentclass. Avoids slurping huge
  # files. Use suppressWarnings to silence the "incomplete final line" warning.
  head_txt <- tryCatch(
    suppressWarnings(readLines(tex_path, n = 50L, warn = FALSE)),
    error = function(e) character()
  )
  any(grepl("\\\\documentclass", head_txt))
}
n_tex_drop      <- 0L
n_tex_fragment  <- 0L
n_tex_failed    <- 0L
for (tex in tex_files) {
  if (file.exists(pdf_companion(tex))) {
    if (file.remove(tex)) n_tex_drop <- n_tex_drop + 1L
  } else if (!is_full_document(tex)) {
    # Fragment that's \input{} elsewhere; safe to delete.
    if (file.remove(tex)) n_tex_fragment <- n_tex_fragment + 1L
  } else {
    failed <- sub("\\.tex$", ".failed.tex", tex)
    if (file.rename(tex, failed)) n_tex_failed <- n_tex_failed + 1L
  }
}

cat(sprintf("cleanup_artifacts: removed %d .aux, %d .log, %d .tex (with PDF), %d fragments. ",
            n_aux, n_log, n_tex_drop, n_tex_fragment))
cat(sprintf("Renamed %d .tex without PDF to .failed.tex.\n", n_tex_failed))

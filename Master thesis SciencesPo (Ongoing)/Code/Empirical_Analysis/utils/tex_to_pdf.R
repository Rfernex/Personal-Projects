# utils/tex_to_pdf.R
# Compile one or more LaTeX table fragments into a single PDF.
#
# Usage:
#   source("utils/tex_to_pdf.R")
#
#   # Single table
#   compile_tex_to_pdf(list(my_tex_vec), "my_table", out_dir)
#
#   # Multiple tables combined into one PDF
#   compile_tex_to_pdf(
#     list(tex_A, tex_B, tex_C),
#     filename_base = "all_tables_ws",
#     out_dir       = output_dir,
#     title         = "Wage+Self Regression Tables"
#   )
#
# Each element of `fragments` is a character vector of LaTeX lines
# (the table environment only — no \begin{document} wrapper needed).
# The function writes <filename_base>.tex and <filename_base>.pdf to out_dir.
# =============================================================================

compile_tex_to_pdf <- function(fragments,
                                filename_base,
                                out_dir,
                                title      = NULL,
                                landscape  = FALSE,
                                font_size  = 11) {

  stopifnot(is.list(fragments), length(fragments) > 0)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

  geometry_opts <- if (landscape) {
    "a4paper, landscape, margin=1.5cm"
  } else {
    "a4paper, margin=2cm"
  }

  header <- c(
    sprintf("\\documentclass[%dpt]{article}", font_size),
    "\\usepackage[utf8]{inputenc}",
    "\\usepackage[T1]{fontenc}",
    sprintf("\\usepackage[%s]{geometry}", geometry_opts),
    "\\usepackage{booktabs}",
    "\\usepackage{amsmath}",
    "\\usepackage{amssymb}",
    "\\usepackage{caption}",
    "\\usepackage{lmodern}",
    "\\usepackage{parskip}",
    "\\setlength{\\parskip}{6pt}",
    "\\begin{document}"
  )

  title_block <- if (!is.null(title)) {
    c(
      sprintf("\\begin{center}{\\Large\\bfseries %s}\\end{center}", title),
      "\\vspace{8pt}"
    )
  } else character(0)

  # Separate tables with a small vertical gap
  body <- unlist(lapply(seq_along(fragments), function(i) {
    c(fragments[[i]], if (i < length(fragments)) "\\vspace{16pt}" else character(0))
  }))

  doc <- c(header, title_block, body, "\\end{document}")

  # Write .tex to a temp dir for compilation (pdflatex writes aux/log there)
  tmp_dir  <- tempfile()
  dir.create(tmp_dir)
  tmp_base <- file.path(tmp_dir, filename_base)
  tmp_tex  <- paste0(tmp_base, ".tex")
  writeLines(doc, tmp_tex)

  # Also write the .tex to the final output dir for reference
  writeLines(doc, file.path(out_dir, paste0(filename_base, ".tex")))

  # Locate pdflatex — prefer system installation, fall back to tinytex
  pdflatex_bin <- Sys.which("pdflatex")
  if (nchar(pdflatex_bin) == 0 && requireNamespace("tinytex", quietly = TRUE)) {
    pdflatex_bin <- tinytex::tinytex_root()
    if (nchar(pdflatex_bin) > 0)
      pdflatex_bin <- file.path(pdflatex_bin, "bin", "x86_64-darwin", "pdflatex")
  }

  if (nchar(pdflatex_bin) == 0) {
    message("   compile_tex_to_pdf: pdflatex not found — .tex saved, PDF skipped.")
    message("   Install MacTeX (brew install --cask mactex-no-gui) or tinytex::install_tinytex().")
    return(invisible(NULL))
  }

  # Run pdflatex twice (cross-references, though unlikely needed here)
  cmd <- sprintf('"%s" -interaction=nonstopmode -output-directory="%s" "%s"',
                 pdflatex_bin, tmp_dir, tmp_tex)
  ret1 <- system(cmd, ignore.stdout = TRUE, ignore.stderr = TRUE)
  ret2 <- system(cmd, ignore.stdout = TRUE, ignore.stderr = TRUE)  # second pass

  tmp_pdf <- paste0(tmp_base, ".pdf")

  if (ret2 == 0 && file.exists(tmp_pdf)) {
    dest_pdf <- file.path(out_dir, paste0(filename_base, ".pdf"))
    file.copy(tmp_pdf, dest_pdf, overwrite = TRUE)
    cat(paste0("   PDF saved: ", dest_pdf, "\n"))
  } else {
    # Try to surface the first error from the log
    log_file <- paste0(tmp_base, ".log")
    if (file.exists(log_file)) {
      log_lines <- readLines(log_file, warn = FALSE)
      errors    <- grep("^!", log_lines, value = TRUE)
      if (length(errors) > 0)
        message("   pdflatex errors:\n", paste("   ", errors[seq_len(min(5, length(errors)))], collapse = "\n"))
    }
    message("   compile_tex_to_pdf: compilation failed — .tex saved, check log at: ", log_file)
  }

  invisible(dest_pdf)
}

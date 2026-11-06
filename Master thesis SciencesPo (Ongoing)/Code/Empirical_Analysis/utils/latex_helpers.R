# ======= Shared LaTeX helpers =================================================
# Escaping, significance stars and standalone .tex writers used by the ITS tables.
# ==============================================================================

# String escaping
# Escapes LaTeX special characters in display text (captions, headers, labels).
# Does NOT touch & used as tabular column separators, apply only to bare strings.
# paste0("\\", x) builds one literal backslash + x at runtime,
# avoiding the "unrecognized escape" error that "\\x" gives in R strings.
latex_escape <- function(s) {
  s <- gsub("&", paste0("\\", "&"), s, fixed = TRUE)   # & -> \&
  s <- gsub("%", paste0("\\", "%"), s, fixed = TRUE)   # % -> \%
  s <- gsub("#", paste0("\\", "#"), s, fixed = TRUE)   # # -> \#
  s
}

# Significance stars
stars_p <- function(pv) {
  ifelse(pv < .001, "^{***}", ifelse(pv < .01, "^{**}",
  ifelse(pv < .05,  "^{*}",   ifelse(pv < .1,  "^{\\dagger}", ""))))
}

# Cell formatters

# fmt_cell(est, se, pval): positional, used by ITS Prais-Winsten scripts
# where est/se/pval are extracted individually before calling.
fmt_cell <- function(est, se, pval) {
  list(est = sprintf("$%.4f%s$", est, stars_p(pval)),
       se  = sprintf("(%.4f)", se))
}

# fmt_cell_ct(ct, param): coef-table version, pass the full coef matrix and
# a parameter name; returns list(est, se) or list("---", "") if param absent.
fmt_cell_ct <- function(ct, param) {
  if (is.null(ct) || !param %in% rownames(ct)) return(list(est = "---", se = ""))
  fmt_cell(ct[param, 1L], ct[param, 2L], ct[param, 4L])
}

# Standard ITS row labels
row_labels_its <- c(
  "Intercept ($\\alpha$)",
  "Pre-reform trend ($\\hat{\\beta}_1$)",
  "Level shift ($\\hat{\\beta}_2$)",
  "Post-reform slope change ($\\hat{\\beta}_3$)",
  "Quarter 2", "Quarter 3", "Quarter 4"
)

# Standalone .tex writer
# Wraps a table fragment in a complete compilable standalone LaTeX document.
# - Forces [H] float placement so the table never defers off-page.
# - Escapes Unicode >= / <= that pdflatex cannot handle outside math mode.
# - Includes amsmath so \text{} and math macros work in captions/notes.
write_standalone_tex <- function(tex_fragment, out_tex,
                                 orientation = c("landscape", "portrait_compact")) {
  orientation <- match.arg(orientation)
  frag <- gsub("\\\\begin\\{table\\}(\\[.*?\\])?",
               "\\\\begin{table}[H]", tex_fragment, perl = TRUE)
  frag <- gsub("\u2265", "$\\\\geq$", frag)   # >=
  frag <- gsub("\u2264", "$\\\\leq$", frag)   # <=
  frag <- gsub("\u2212", "$-$",       frag)   # - (Unicode minus)
  frag <- gsub("\u2014", "---",       frag)   # : (em dash)
  frag <- gsub("\u2502", "|",         frag)   # │ (box-drawing pipe)
  if (orientation == "portrait_compact") {
    # Wrap the table in a \scriptsize group so coefficient rows shrink enough
    # to fit on a single portrait page; tighten row spacing too.
    frag <- sub("\\\\begin\\{table\\}\\[H\\]",
                "\\\\begin{table}[H]\n\\\\scriptsize\n\\\\renewcommand{\\\\arraystretch}{0.92}",
                frag)
    geom_line <- "\\usepackage[a4paper, portrait, margin=1.2cm]{geometry}"
    docclass  <- "\\documentclass[10pt]{article}"
  } else {
    geom_line <- "\\usepackage[a4paper, landscape, margin=1.5cm]{geometry}"
    docclass  <- "\\documentclass[11pt]{article}"
  }

  writeLines(c(
    docclass,
    "\\usepackage[utf8]{inputenc}",
    "\\usepackage[T1]{fontenc}",
    geom_line,
    "\\usepackage{amsmath}",
    "\\usepackage{amssymb}",
    "\\usepackage{booktabs}",
    "\\usepackage{float}",
    "\\usepackage{graphicx}",
    "\\usepackage{multirow}",
    "\\usepackage{tabularx}",
    "\\usepackage{tabularray}",
    "\\usepackage{siunitx}",
    "\\usepackage{eurosym}",
    "\\begin{document}",
    "\\thispagestyle{empty}",
    frag,
    "\\end{document}"
  ), out_tex)
}

# PDF compiler
# Compiles <output_dir>/<file_prefix>_<slug>_standalone.tex to
#          <output_dir>/<file_prefix>_<slug>.pdf
# Keeps .log on failure for diagnosis; removes .aux and .log on success.
compile_pdf <- function(slug, output_dir, file_prefix = "table") {
  old <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste("/Library/TeX/texbin", old, sep = ":"))
  on.exit(Sys.setenv(PATH = old))
  sa  <- file.path(output_dir, paste0(file_prefix, "_", slug, "_standalone.tex"))
  pdf <- file.path(output_dir, paste0(file_prefix, "_", slug, ".pdf"))
  tryCatch(
    { tinytex::pdflatex(sa, pdf_file = pdf, clean = FALSE)
      cat(paste0("   PDF: ", basename(pdf), "\n")) },
    error = function(e) cat("   PDF failed:", conditionMessage(e), "\n")
  )
  for (ext in c(".aux", ".log")) {
    f <- sub("\\.tex$", ext, sa); if (file.exists(f)) file.remove(f)
  }
}

# Sanitize modelsummary LaTeX output
# modelsummary strips single backslashes from the `notes =` argument, which
# turns `post\_trend $\times$` into `post_trend $times$` and breaks pdflatex.
# It also leaves raw variable names like `T_t`, `D_t`, `post_trend`,
# `I(age^2)`, and interaction rows `post_trend x foo` unescaped in "full"
# coefficient tables. This helper restores the escapes / wraps bare math
# symbols in `$...$` so the resulting .tex compiles.
sanitize_ms_tex <- function(ms_tex) {
  # 1) Restore backslashes that modelsummary stripped from the notes block.
  ms_tex <- gsub("post_trend \\$times\\$",
                 "post\\\\_trend $\\\\times$", ms_tex)
  ms_tex <- gsub("\\$geq\\$",   "$\\\\geq$",   ms_tex)
  ms_tex <- gsub("\\$leq\\$",   "$\\\\leq$",   ms_tex)
  ms_tex <- gsub("\\$times\\$", "$\\\\times$", ms_tex)

  # 2) Fix bare row labels in tabular rows. Process line-by-line so we only
  # touch the row label (text before the first " & ").
  lines <- strsplit(ms_tex, "\n", fixed = TRUE)[[1]]
  fix_row_label <- function(line) {
    if (!grepl(" & ", line, fixed = TRUE)) return(line)
    parts <- strsplit(line, " & ", fixed = TRUE)[[1]]
    label <- parts[1]
    # Always pre-replace I(age^2) with math version anywhere in the label
    # (handles both bare and interaction-suffix occurrences).
    label <- gsub("I\\(age\\^2\\)", "$I(\\\\mathrm{age}^2)$", label)
    if (label == "T_t")             label <- "$T_t$"
    else if (label == "D_t")        label <- "$D_t$"
    else if (label == "post_trend") label <- "post\\_trend"
    else if (grepl("^post_trend × ", label)) {
      rest <- sub("^post_trend × ", "", label)
      # Escape underscores in suffix that aren't already inside math.
      rest <- gsub("_", "\\\\_", rest, fixed = FALSE)
      label <- paste0("post\\_trend $\\times$ ", rest)
    } else if (grepl("_", label, fixed = TRUE) && !grepl("\\$", label, fixed = TRUE)) {
      label <- gsub("_", "\\\\_", label, fixed = FALSE)
    }
    paste(c(label, parts[-1]), collapse = " & ")
  }
  lines <- vapply(lines, fix_row_label, character(1))
  paste(lines, collapse = "\n")
}

# Insert "Unique individuals" row into modelsummary LaTeX output
# Adds a row after the "Observations" line in modelsummary's LaTeX table.
# n_indiv_vec: integer vector of unique individual counts, one per model column.
insert_n_individuals <- function(ms_tex, n_indiv_vec) {
  indiv_cells <- paste(sprintf("\\num{%d}", n_indiv_vec), collapse = " & ")
  row_tex     <- paste0("Unique individuals & ", indiv_cells, "\\\\")
  gsub("(Observations[^\\\\]+\\\\\\\\)",
       paste0("\\1\n", row_tex), ms_tex, perl = TRUE)
}

# Standard ITS coefficient table
# Writes a multi-column ITS coefficient table to .tex and _standalone.tex.
# results     : named list [cat_name -> list(model, ct, rho, data)]
# cats        : character vector of category names (= column headers)
# type_col    : classification variable name (shown in Notes)
# v_label     : variant label appended to caption (use "" to suppress)
# slug        : unique identifier used in filename and \label
# window_label: date window string (e.g. "2016-Q1 to 2019-Q4")
# output_dir  : directory for output files
# file_prefix : prefix for the output filename (default "its" -> table_its_<slug>.tex)
# label_prefix: prefix for the LaTeX \label (default "its" -> \label{tab:its_<slug>})
write_its_table <- function(results, cats, type_col, v_label, slug,
                            window_label, output_dir,
                            file_prefix = "its", label_prefix = "its") {
  type_col_tex <- gsub("_", paste0("\\", "_"), type_col, fixed = TRUE)
  lb       <- " \\\\"
  n_cols   <- length(cats)
  col_spec <- paste0("l", paste(rep("c", n_cols), collapse = ""))
  cats_esc <- sapply(cats, latex_escape)
  col_hdr  <- paste0("    ",
    paste(paste0("& \\textit{", cats_esc, "}"), collapse = " "), lb)

  cells    <- lapply(cats, function(cn) {
    ct <- results[[cn]]$ct
    lapply(seq_len(nrow(ct)), function(i) fmt_cell(ct[i, 1L], ct[i, 2L], ct[i, 4L]))
  })
  n_obs    <- sapply(cats, function(cn) nrow(results[[cn]]$data))
  r2_vals  <- sapply(cats, function(cn) {
    sm <- summary(results[[cn]]$model)
    if (!is.null(sm$r.squared)) sm$r.squared else NA_real_
  })
  hac_lags <- vapply(cats, function(cn) {
    lag <- results[[cn]]$hac_lag
    if (is.null(lag) || is.na(lag)) NA_integer_ else as.integer(lag)
  }, integer(1))

  cap_sfx <- if (nchar(v_label) > 0) paste0(" \u2014 ", v_label) else ""
  tex <- c(
    "\\begin{table}[htbp]", "  \\centering",
    paste0("  \\caption{ITS: ", paste(cats_esc, collapse = " vs "),
           cap_sfx, " (", window_label, ")}"),
    paste0("  \\label{tab:", label_prefix, "_", slug, "}"),
    "  \\small", paste0("  \\begin{tabular}{", col_spec, "}"),
    "    \\toprule", col_hdr, "    \\midrule"
  )
  for (i in seq_along(row_labels_its)) {
    tex <- c(tex,
      if (i == 2L) "    \\addlinespace[2pt]",
      paste0("    ", row_labels_its[i], " & ",
        paste(sapply(seq_len(n_cols), function(j) cells[[j]][[i]]$est),
              collapse = " & "), lb),
      paste0("    & ",
        paste(sapply(seq_len(n_cols), function(j) cells[[j]][[i]]$se),
              collapse = " & "), lb),
      if (i == 4L) c("    \\addlinespace[4pt]",
                     paste0("    \\textit{Seasonal controls} & & ", lb))
    )
  }
  tex <- c(tex,
    "    \\midrule",
    paste0("    Observations & ", paste(n_obs,                      collapse = " & "), lb),
    paste0("    $R^2$ & ",        paste(sprintf("%.3f", r2_vals),   collapse = " & "), lb),
    paste0("    HAC lag $L$ & ",  paste(ifelse(is.na(hac_lags), "---", as.character(hac_lags)), collapse = " & "), lb),
    "    \\bottomrule", "  \\end{tabular}",
    "  \\begin{minipage}{\\linewidth}", "    \\vspace{4pt}", "    \\footnotesize",
    paste0("    \\textit{Notes:} OLS with Newey--West HAC standard errors (Bartlett kernel, fixed bandwidth $L=5$); quarter FE. ",
           "$L=5$ is justified by the EEC 6-quarter rotating panel with up to 5 overlapping cohorts. ",
           "Classification: \\texttt{", type_col_tex, "}."),
    "    $\\hat{\\beta}_1$: pre-reform quarterly trend; ",
    "    $\\hat{\\beta}_2$: level shift at reform; ",
    "    $\\hat{\\beta}_3$: post-reform slope change.",
    paste0("    Sample: ", window_label, "; acteu = 1, age $\\geq$ 15."),
    "    $^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$, $^{\\dagger}p<0.1$.",
    "  \\end{minipage}", "\\end{table}"
  )
  out <- file.path(output_dir, paste0("table_", file_prefix, "_", slug, ".tex"))
  writeLines(tex, out)
  cat(paste0("   Table:    ", basename(out), "\n"))
  write_standalone_tex(tex, sub("\\.tex$", "_standalone.tex", out))
}

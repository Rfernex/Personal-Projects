# Generate a LaTeX recap of every estimated distribution (per cell) for inspection.
suppressMessages({library(jsonlite)})
data_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Data"
out_dir  <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Output"
j <- read_json(file.path(data_dir, "ability_params.json"))
g <- function(l, f) sapply(l, function(e){ v <- e[[f]]; if (is.null(v)) NA else v })

cellc <- function(x) paste0("\\texttt{", gsub("\\|", "|", x), "}")
num   <- function(x, d=3) ifelse(is.na(x), "---", formatC(x, format="f", digits=d))
lb <- " \\\\"

# ── Wage primary ────────────────────────────────────────────────────────────────
wp <- j$wage_primary
mu<-g(wp,"mu"); s2<-g(wp,"sigma_sq"); muse<-g(wp,"mu_se"); s2se<-as.numeric(g(wp,"sigma_sq_se"))
thin<-g(wp,"is_thin"); sigfix<-g(wp,"sigma_fixed")
flag <- ifelse(isTRUE_v<-sapply(sigfix,isTRUE), "$\\sigma^2$ fixed",
        ifelse(mu<0 | muse>0.5, "\\textbf{unsound}",
        ifelse(sapply(thin,isTRUE), "thin", "ok")))
rows_wp <- paste0("  ", cellc(g(wp,"cell")), " & ", num(mu), " & ", num(s2), " & ",
  num(muse), " & ", num(s2se), " & ", num(exp(mu),1), " & ",
  formatC(g(wp,"N_unweighted"),format="d",big.mark=","), " & ", flag, lb)

# ── Wage secondary ────────────────────────────────────────────────────────────
ws <- j$wage_secondary
mu2<-g(ws,"mu"); s22<-g(ws,"sigma_sq"); thin2<-g(ws,"is_thin")
flag2 <- ifelse(sapply(thin2,isTRUE), "thin", "ok")
rows_ws <- paste0("  ", cellc(g(ws,"cell")), " & ", num(mu2), " & ", num(s22), " & ",
  num(g(ws,"mu_se")), " & ", num(g(ws,"sigma_sq_se")), " & ", num(exp(mu2),1), " & ",
  formatC(g(ws,"N_unweighted"),format="d",big.mark=","), " & ", flag2, lb)

# ── Entrepreneurial ─────────────────────────────────────────────────────────────
e <- j$entrepreneurial
emu<-g(e,"mu"); est<-g(e,"sigma_total_sq"); ese<-g(e,"sigma_SE_sq")
mdex<-g(e,"mean_diff_exceeds_threshold"); thine<-g(e,"is_thin")
flage <- paste0(ifelse(sapply(mdex,isTRUE),"WSE-gap","ok"),
                ifelse(sapply(thine,isTRUE)," ,thin",""))
rows_e <- paste0("  ", cellc(g(e,"cell")), " & ", num(emu), " & ", num(est), " & ",
  num(ese), " & ", num(g(e,"mu_se")), " & ", num(exp(emu),1), " & ",
  g(e,"se_count"), " & ", g(e,"wse_count"), " & ", num(g(e,"mean_diff"),2), " & ", flage, lb)

s <- j$scalars
scal <- function(n) num(as.numeric(s[[n]]), 4)

tex <- c(
"\\documentclass[10pt]{article}",
"\\usepackage[utf8]{inputenc}\\usepackage[T1]{fontenc}",
"\\usepackage[a4paper,landscape,margin=1.4cm]{geometry}",
"\\usepackage{booktabs}\\usepackage{amsmath}\\usepackage{amssymb}\\usepackage{array}\\usepackage{eurosym}",
"\\renewcommand{\\arraystretch}{1.15}",
"\\begin{document}",
"\\thispagestyle{empty}",
"\\begin{center}{\\large\\bfseries Estimated ability distributions by cell --- inspection recap}\\end{center}",
"\\small",
"All distributions are lognormal in the relevant hourly-earnings variable: $X\\sim\\mathrm{LogN}(\\mu,\\sigma^2)$, so the median is $e^{\\mu}$ (\\euro/h) and the mean $e^{\\mu+\\sigma^2/2}$. Cells are \\texttt{age\\_band|educ|sexe} (24 cells). $N$ is unweighted unique individuals; estimation is \\texttt{extri}-weighted.",
"\\vspace{4pt}",

# Panel A
"\\noindent\\textbf{Panel A. Primary wage ability} (W $\\cup$ WSE; left-truncated lognormal at SMIC = 10.03\\,\\euro/h)\\par\\vspace{2pt}",
"\\begin{tabular}{lrrrrrrl}",
"\\toprule",
"Cell & $\\mu_W$ & $\\sigma_W^2$ & $\\mathrm{se}(\\mu)$ & $\\mathrm{se}(\\sigma^2)$ & $e^{\\mu}$ & $N$ & flag" , lb,
"\\midrule", rows_wp, "\\bottomrule",
"\\end{tabular}",
"\\par\\footnotesize \\textit{flag:} `unsound' = $\\mu<0$ or $\\mathrm{se}(\\mu)>0.5$ (SMIC floor-bunching runaway); `$\\sigma^2$ fixed' = $\\sigma_W^2$ imposed at the pooled value (0.466), only $\\mu$ estimated. \\normalsize",
"\\vspace{8pt}",

# Panel B
"\\noindent\\textbf{Panel B. Secondary wage ability} (WW; untruncated lognormal)\\par\\vspace{2pt}",
"\\begin{tabular}{lrrrrrrl}",
"\\toprule",
"Cell & $\\mu_{W2}$ & $\\sigma_{W2}^2$ & $\\mathrm{se}(\\mu)$ & $\\mathrm{se}(\\sigma^2)$ & $e^{\\mu}$ & $N$ & flag", lb,
"\\midrule", rows_ws, "\\bottomrule",
"\\end{tabular}",
"\\newpage",

# Panel C
"\\noindent\\textbf{Panel C. Entrepreneurial ability} (\\textbf{SE workers only}; left-truncated lognormal at 1\\,\\euro/h)\\par\\vspace{2pt}",
"WSE is excluded from the MLE (no reliable continuous entrepreneurial-revenue measure for the WSE secondary leg); WSE workers are assumed to draw from this SE-only per-cell distribution. $\\sigma_{SE}^2 = \\sigma_{\\text{total}}^2 - \\sigma_y^2$ with imputed within-person $\\sigma_y^2 = 0.300$ ($=\\kappa^2\\sigma_{W,obs}^2$, $\\kappa=2.5$).\\par\\vspace{2pt}",
"\\begin{tabular}{lrrrrrrrrl}",
"\\toprule",
"Cell & $\\mu_{SE}$ & $\\sigma_{\\text{tot}}^2$ & $\\sigma_{SE}^2$ & $\\mathrm{se}(\\mu)$ & $e^{\\mu}$ & $n_{SE}$ & $n_{WSE}$ & $\\Delta\\overline{\\log y}$ & flag", lb,
"\\midrule", rows_e, "\\bottomrule",
"\\end{tabular}",
"\\par\\footnotesize $n_{SE}$ is the estimation sample; $n_{WSE}$ is shown for reference only (not in the MLE). \\textit{flag:} `WSE$\\neq$SE gap' = $|\\Delta\\overline{\\log y}|>0.3$ (documents how far the excluded WSE leg sits from the SE distribution: \\texttt{revent} brackets for SE vs \\texttt{salsee} for WSE). \\normalsize",
"\\vspace{10pt}",

# Scalars
"\\noindent\\textbf{Panel D. Scalar parameters}\\par\\vspace{2pt}",
"\\begin{tabular}{llr}",
"\\toprule Parameter & Meaning & Estimate (se) \\\\ \\midrule",
paste0("$\\rho_{12}$ & primary--secondary wage-ability corr. & ", scal("rho_12"), " (", scal("rho_12_se"), "), $N$=", s$rho_12_N, lb),
paste0("$\\varrho$ & wage--entrepreneurial ability coupling & ", scal("varrho"), " (", scal("varrho_se"), "), $N$=", s$varrho_N, lb),
paste0("$\\sigma_{W,obs}^2$ & within-person wage log-variance (obs.) & ", scal("sigma_W_y_obs_sq"), " (", scal("sigma_W_y_obs_sq_se"), ")", lb),
paste0("$\\sigma_y^2$ & imputed within-person entrep.\\ variance & ", scal("sigma_y_sq"), lb),
"\\bottomrule \\end{tabular}",
"\\end{document}"
)

out_tex <- file.path(out_dir, "distributions_recap.tex")
writeLines(tex, out_tex)
cat("written:", out_tex, "\n")

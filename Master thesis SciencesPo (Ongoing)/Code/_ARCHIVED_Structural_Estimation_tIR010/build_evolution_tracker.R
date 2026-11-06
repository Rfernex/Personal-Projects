# ==== Build the cumulative model-evolution tracker PDF =========================
# Reads Data/evolution_results.rds (appended to by each step12_lever*.R) and
# regenerates Output/model_evolution_tracker.{tex,pdf}: a moment-by-moment table
# across stages + a per-stage parameter/fit summary. Run after each lever.
# =============================================================================
SD <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
ev <- readRDS(file.path(SD,"Data","evolution_results.rds"))
stages <- ev$stages[order(as.numeric(names(ev$stages)))]
md <- ev$m_data
# Clear, self-explanatory moment labels (LaTeX-ready; override whatever is stored in the rds).
MN <- c("Solo SE share",
        "Dual share (WW+WSE)",
        "Hybrid (WSE) share of dual",
        "Var.\\ log 2nd-job hours (constr.\\ WW)",
        "Var.\\ log SE hours",
        "Mean log SE hours (micro regime)",
        "Mean log SE hours (réel regime)",
        "Micro share: goods sales (71\\%)",
        "Micro share: services (50\\%)",
        "Micro share: liberal/BNC (34\\%)",
        "Mean log SE earnings")
f <- function(x,d=3) ifelse(is.na(x)|!is.finite(x), "--", formatC(x, format="f", digits=d))
g <- function(x) ifelse(is.na(x)|!is.finite(x), "--", formatC(x, format="g", digits=3))

L <- c("\\documentclass[11pt]{article}",
"\\usepackage[margin=0.8in]{geometry}\\usepackage{amsmath,booktabs,array,xcolor,longtable}",
"\\usepackage{hyperref}\\hypersetup{colorlinks=true,linkcolor=blue!50!black}",
"\\setlength{\\tabcolsep}{4pt}\\renewcommand{\\arraystretch}{1.12}",
"\\title{\\textbf{4-State Model --- Evolution Tracker}\\\\\\large Cumulative moment-matching as each lever is added}",
"\\date{\\today}\\begin{document}\\maketitle\\vspace{-1.8em}",
"\\noindent This document accumulates the fit as we add elements to the model in sequence. Base model:",
"$\\gamma_{MH}$ as an additive dual-job cost, $\\chi$ hours-matched (sane scale), $\\sigma=0.9$, and a soft",
"choice-consistent imputation. Each subsequent stage adds one lever. All fits: 2000-worker solver sample,",
"diagonal bootstrap GMM weight, soft-cc $\\lambda=1$.\\\\[4pt]",
sprintf("\\textbf{Data targets:} W $=%.3f$, dual $=%.3f$, SE $=%.3f$, mean $\\log y_{SE}=%.3f$.\\\\[6pt]", 1-md[1]-md[2], md[2], md[1], md[11]))

# ---- Stage summary table ----
hdr <- paste(sapply(stages, function(s) sprintf("S%s", s$stage)), collapse=" & ")
leg <- paste(sapply(stages, function(s) sprintf("\\textbf{S%s}~=~%s", s$stage, gsub("_","\\\\_",s$name))), collapse=";\\quad ")
L <- c(L, "\\section*{Stage summary}",
       paste0("{\\footnotesize\\emph{Stages:}~ ", leg, ".\\par}\\vspace{4pt}"),
       "\\begin{center}\\footnotesize\\setlength{\\tabcolsep}{4pt}",
       paste0("\\begin{tabular}{l", paste(rep("c",length(stages)),collapse=""), "}"),
       "\\toprule", paste0("metric & ", hdr, " \\\\"),
       "\\midrule")
rowf <- function(lab, fn) paste0(lab, " & ", paste(sapply(stages, fn), collapse=" & "), " \\\\")
L <- c(L,
  rowf("obj (weighted SSQ)", function(s) g(s$obj)),
  rowf("W share",  function(s) f(s$shares["W"])),
  rowf("dual share", function(s) f(s$shares["dual"])),
  rowf("SE share", function(s) f(s$shares["SE"])),
  rowf("P(SE$\\mid$obs W)",  function(s) f(s$sorting["W"])),
  rowf("P(SE$\\mid$obs SE)", function(s) f(s$sorting["SE"])),
  rowf("U share (non-empl.)", function(s) if(is.null(s$u_share)) "--" else f(s$u_share)),
  "\\midrule",
  rowf("$\\gamma$",     function(s) f(s$theta$gamma,2)),
  rowf("$\\gamma_{MH}$",function(s) f(s$theta$gamma_MH,2)),
  rowf("$\\phi$",       function(s) f(s$theta$phi,2)),
  rowf("$\\eta_{se}$",  function(s) f(s$theta$eta_se,2)),
  rowf("$S_L$",         function(s) f(s$theta$S_L,0)),
  rowf("$S_H$",         function(s) f(s$theta$S_H,0)),
  rowf("$\\tau$",       function(s) f(s$theta$tau,2)),
  rowf("$\\lambda_L$ (logit scale)", function(s) if(is.null(s$theta$lambda_L)) "--" else f(s$theta$lambda_L,2)),
  rowf("$\\sigma_{me}$ (hours ME)",  function(s) if(is.null(s$theta$me_pri)) "--" else f(sqrt(max(s$theta$me_pri,0)),2)),
  rowf("$\\delta_{sel}$ (sel.corr.)",function(s) if(is.null(s$theta$delta_sel)) "--" else f(s$theta$delta_sel,2)),
  rowf("$\\bar u_U$ (U value)",      function(s) if(is.null(s$theta$u_bar)) "--" else f(s$theta$u_bar,1)),
  "\\bottomrule\\end{tabular}\\end{center}")

# ---- Moment-by-moment table ----
L <- c(L, "\\section*{Moment-by-moment fit (data vs.\\ model)}", "\\begin{center}\\footnotesize\\setlength{\\tabcolsep}{4pt}",
       paste0("\\begin{tabular}{l c ", paste(rep("c",length(stages)),collapse=""), "}"),
       "\\toprule", paste0("moment & data & ", hdr, " \\\\"), "\\midrule")
for(i in 1:11){
  L <- c(L, paste0(gsub("_","\\\\_",MN[i]), " & ", f(md[i]), " & ",
                   paste(sapply(stages, function(s) f(s$mm[i])), collapse=" & "), " \\\\")) }
L <- c(L, "\\bottomrule\\end{tabular}\\end{center}",
"\\vspace{4pt}\\footnotesize\\noindent\\emph{Reading:} closer to the \\textbf{data} column is better. ",
"Watch the SE/dual shares, the sorting rows (P(SE$\\mid$obs SE) should sit above P(SE$\\mid$obs W)), ",
"and the hours-variance / SE-earnings moments as the relevant lever is switched on.\\\\[2pt]",
"\\emph{Glossary:} states are $W$ (wage-only), $WW$ (two wage jobs), $WSE$ (wage $+$ self-employment), ",
"$SE$ (solo self-employment). The three micro-share moments are the fraction of self-employed in each ",
"\\textbf{micro-entrepreneur sector} --- goods sales (71\\% allowance), services (50\\%), liberal/BNC ",
"(34\\%) --- who are taxed under the \\emph{micro} (vs.\\ \\emph{réel}) regime. ",
"``Var/Mean log hours'' and ``log SE earnings'' are taken over the indicated group.",
"\\end{document}")
writeLines(L, file.path(SD,"Output","model_evolution_tracker.tex"))
old <- setwd(file.path(SD,"Output"))
for(i in 1:2) system("pdflatex -interaction=nonstopmode -halt-on-error model_evolution_tracker.tex > /tmp/tracklatex 2>&1")
setwd(old)
ok <- file.exists(file.path(SD,"Output","model_evolution_tracker.pdf"))
cat(sprintf("[tracker] %s stages -> model_evolution_tracker.pdf %s\n", length(stages), if(ok)"OK" else "FAILED (see /tmp/tracklatex)"))

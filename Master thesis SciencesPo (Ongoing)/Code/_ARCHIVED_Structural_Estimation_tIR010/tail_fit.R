# =============================================================================
# tail_fit.R -- Stage 1 of the right-tail sensitivity: estimate the Pareto tail
# index alpha of entrepreneurial revenue from the bracketed revent variable.
# No model re-estimation, no scenarios. Foundational fit only.
# Bracket edges and top-open-bracket treatment located in main.R:286 /
# diag_interval.R:32. Data: panel_step2_v6.parquet (revent codes A..J, extri).
# =============================================================================
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages({library(arrow);library(dplyr)})
options(width=140)
RPT<-character(0); say<-function(...){l<-sprintf(...);cat(l,"\n");RPT<<-c(RPT,l)}
hr<-function(t){cat("\n");say("## %s",t)}
STOPm<-function(m){cat("\n[STOP MISSING] ",m,"\n");RPT<<-c(RPT,paste0("[STOP MISSING] ",m));writeLines(gsub(";",",",gsub("—","-",RPT)),file.path(SD,"tail_fit_report.md"));quit(save="no",status=1)}

# ---- located bracket structure (annual euros). A..J, J right-open. ----
LET<-LETTERS[1:10]
edge_lo<-c(A=200,B=6e3,C=10e3,D=15e3,E=20e3,F=25e3,G=30e3,H=35e3,I=50e3,J=100e3)
edge_hi<-c(A=6e3,B=10e3,C=15e3,D=20e3,E=25e3,F=30e3,G=35e3,H=50e3,I=100e3,J=Inf)   # J right-open
if(length(edge_lo)!=10||!is.infinite(edge_hi["J"])) STOPm("bracket edge vector malformed or top bracket J not right-open")
say("# Pareto tail-index fit for entrepreneurial revenue (bracketed revent)")
say("located bracket edges (annual euros), J right-open at floor %.0f:", edge_lo["J"])

PF<-file.path(SD,"Data","panel_step2_v6.parquet"); if(!file.exists(PF)) STOPm(paste("panel file",PF))
p<-read_parquet(PF)
need<-c("model_state","revent","individual_id","date","extri")
miss<-need[!need%in%names(p)]; if(length(miss)) STOPm(paste("panel missing columns:",paste(miss,collapse=",")))

# ---- STEP 1: bracket structure + extri-weighted counts (modal valid bracket per worker) ----
hr("STEP 1  Bracket structure and extri-weighted counts")
modal_tab<-function(states){
  s<-p|>filter(model_state%in%states, revent%in%LET)|>arrange(individual_id,date)
  if(nrow(s)==0) return(NULL)
  modal<-s|>group_by(individual_id)|>summarise(bracket=names(sort(table(revent),decreasing=TRUE))[1],
            extri=first(extri),.groups="drop")|>filter(is.finite(extri),extri>0)
  modal }
se<-modal_tab("SE"); if(is.null(se)) STOPm("no SE workers with a valid A..J revent bracket")
wse<-modal_tab("WSE")
n_wse<-if(is.null(wse)) 0L else nrow(wse)
say("solo SE workers with a valid A..J bracket: %d ; WSE-with-observed-revenue: %d", nrow(se), n_wse)
if(n_wse==0) say("DEVIATION: WSE workers carry no valid A..J revent code in this panel (consistent with the note that WSE has no reliable secondary-leg revenue). Primary population = solo SE. WSE-inclusive column will equal the SE column.")
pop<-bind_rows(se, if(!is.null(wse)) wse else NULL)   # SE + WSE-with-revenue

cnt<-function(df) sapply(LET,function(k) sum(df$extri[df$bracket==k],na.rm=TRUE))
m_se<-cnt(se); m_all<-cnt(pop); N_se<-sum(m_se); N_all<-sum(m_all)
tab<-data.frame(bracket=LET, lo=edge_lo, hi=edge_hi,
                extri_SE=m_se, extri_SEpWSE=m_all,
                share_SEpWSE=m_all/N_all)
say("bracket | lo | hi | extri(SE) | extri(SE+WSE) | share(SE+WSE)")
for(i in 1:10) say("  %s | %7.0f | %9s | %12.1f | %12.1f | %.4f", tab$bracket[i], tab$lo[i],
                   ifelse(is.infinite(tab$hi[i]),"+Inf",sprintf("%.0f",tab$hi[i])), tab$extri_SE[i], tab$extri_SEpWSE[i], tab$share_SEpWSE[i])
say("total extri mass: SE=%.1f ; SE+WSE=%.1f", N_se, N_all)
say("CONFIRM top bracket J is right-open with floor = %.0f euros (annual). Its observed mass share = %.4f", edge_lo["J"], m_all["J"]/N_all)

# ---- STEP 2: Pareto fit to the CLOSED upper brackets ----
hr("STEP 2  Pareto tail fit to closed upper brackets (exclude open J)")
# Survival S(t)=P(rev>t) at each internal edge t (lower edge of B..J), from extri counts.
# These are exact from the bracket counts. t=100k (J floor) is the PREDICTED point -> excluded from the fit.
m<-m_all; N<-N_all
surv<-function(t){ sum(m[edge_lo>=t-1e-9])/N }          # mass in brackets whose lower edge >= t
thr_all<-edge_lo[2:10]                                   # 6k,10k,...,100k (lower edges of B..J)
S_all<-sapply(thr_all,surv)
say("survival S(t)=P(rev>t) at internal edges (t=100k is the open-J floor, the prediction target):")
for(i in seq_along(thr_all)) say("  t=%7.0f : S=%.5f  logt=%.3f logS=%.3f%s", thr_all[i], S_all[i], log(thr_all[i]), log(S_all[i]), ifelse(thr_all[i]==edge_lo["J"]," <- PREDICTED (excluded)",""))

fit_window<-function(tset){
  t<-tset; S<-sapply(t,surv); ok<-S>0
  t<-t[ok]; S<-S[ok]; x<-log(t); y<-log(S)
  fit<-lm(y~x); cf<-summary(fit)$coefficients
  list(t=t,S=S,x=x,y=y,slope=cf["x","Estimate"],slope_se=cf["x","Std. Error"],
       intercept=cf["(Intercept)","Estimate"],r2=summary(fit)$r.squared,fit=fit) }

# closed-bracket thresholds = lower edges of B..I (exclude J floor 100k). Full set and upper-tail set.
thr_closed<-edge_lo[2:9]                                 # 6k..50k (8 points)
thr_uppertail<-edge_lo[5:9]                              # 20k,25k,30k,35k,50k (5 points, the upper tail)
F_full<-fit_window(thr_closed); F_up<-fit_window(thr_uppertail)
say("\nFIT A (all 8 closed upper-bracket thresholds 6k..50k):")
say("  alpha_hat = %.4f (SE %.4f) ; intercept=%.3f ; R2=%.4f ; thresholds=%s", -F_full$slope, F_full$slope_se, F_full$intercept, F_full$r2, paste(F_full$t,collapse=","))
say("FIT B (upper-tail thresholds 20k..50k, 5 points -- the brackets nearest the ceilings):")
say("  alpha_hat = %.4f (SE %.4f) ; intercept=%.3f ; R2=%.4f ; thresholds=%s", -F_up$slope, F_up$slope_se, F_up$intercept, F_up$r2, paste(F_up$t,collapse=","))

# linearity diagnostic: residuals of the full fit, and slope drift lower-half vs upper-half
res<-residuals(F_full$fit)
lo_half<-fit_window(thr_closed[1:4]); hi_half<-fit_window(thr_closed[5:8])
curv<-(-hi_half$slope)-(-lo_half$slope)   # alpha(upper)-alpha(lower) ; >0 => steeper tail at top => concave logS, thinner than Pareto in far tail ; <0 => convex => fatter
say("\nLINEARITY check (full-fit log-log residuals): max|resid|=%.4f ; residuals=%s", max(abs(res)), paste(sprintf("%+.3f",res),collapse=","))
say("  slope drift: alpha(lower half 6k-20k)=%.3f vs alpha(upper half 25k-50k)=%.3f ; curvature(alpha_up - alpha_lo)=%+.3f", -lo_half$slope, -hi_half$slope, curv)
lin_ok<-(F_full$r2>0.97 && max(abs(res))<0.25 && abs(curv)<0.6)
say("  log-log approximately linear (R2>0.97, max|resid|<0.25, |curvature|<0.6): %s", lin_ok)

ALPHA<-(-F_up$slope); ALPHA_SE<-F_up$slope_se   # central from the upper-tail fit (nearest the ceilings)
say("\nCENTRAL alpha_hat (upper-tail fit) = %.4f (SE %.4f)", ALPHA, ALPHA_SE)

# ---- STEP 3: consistency check vs observed top-bracket mass ----
hr("STEP 3  Consistency check vs observed open-bracket mass")
S_obs_top<-m["J"]/N                                      # observed S(100k)=mass(J)/N
# predicted S(100k) by extrapolating the FITTED line (use upper-tail fit, its own intercept)
predS<-function(F,t) exp(F$intercept + F$slope*log(t))
S_pred_top_up<-predS(F_up, edge_lo["J"]); S_pred_top_full<-predS(F_full, edge_lo["J"])
say("observed top-bracket (J) mass share above %.0f = %.5f", edge_lo["J"], S_obs_top)
say("predicted S(100k) from upper-tail fit = %.5f ; ratio observed/predicted = %.3f", S_pred_top_up, S_obs_top/S_pred_top_up)
say("predicted S(100k) from full fit       = %.5f ; ratio observed/predicted = %.3f", S_pred_top_full, S_obs_top/S_pred_top_full)
# mass-matched (local) tail index between last closed edge (50k) and the open floor (100k)
S50<-surv(edge_lo["I"])   # S(50k)
alpha_match<- -log(S_obs_top/S50)/log(edge_lo["J"]/edge_lo["I"])
say("mass-matched FATTER anchor: alpha between 50k and 100k from observed masses = %.4f  (S(50k)=%.5f, S(100k)=%.5f)", alpha_match, S50, S_obs_top)
fatter<-S_obs_top/S_pred_top_up>1.15
say("observed top mass materially exceeds Pareto prediction (ratio>1.15): %s -> %s", fatter, ifelse(fatter,"tail is FATTER than closed brackets imply, shift central toward lower alpha","fitted tail coherent with the data"))

# ---- STEP 4: propose scenario band (report only) ----
hr("STEP 4  Proposed scenario band (report only, NOT run)")
# anchor the tail at the last fully-closed-bracket survival S(50k); extrapolate S(t)=S(50k)*(t/50k)^(-alpha) for t>=50k.
tref<-edge_lo["I"]; Sref<-S50
S_at<-function(t,al) Sref*(t/tref)^(-al)
ceil<-c(`BNC old 33.2k`=33200,`BNC new 70k`=70000,`BIC old 82.8k`=82800,`BIC new 170k`=170000)
# central, thinner (+1,+2 SE), fatter (-1,-2 SE, and mass-matched)
band<-c(`thinner +2SE`=ALPHA+2*ALPHA_SE, `thinner +1SE`=ALPHA+ALPHA_SE, `central`=ALPHA,
        `fatter -1SE`=ALPHA-ALPHA_SE, `fatter -2SE`=ALPHA-2*ALPHA_SE, `mass-matched fatter`=alpha_match)
say("anchor for the band: S(50k)=%.5f (empirical) ; S(t)=S(50k)*(t/50k)^(-alpha) for t>=50k", Sref)
say("NOTE: 33.2k is below the 50k anchor (inside the observed body), so its share is the empirical S(33.2k)=%.5f and is alpha-independent. Reported per-alpha shares below use the Pareto extrapolation consistently for comparability.", surv(30e3))   # nearest edge note
say("\nalpha scenario | value | share>33.2k | share>70k | share>82.8k | share>170k")
for(nm in names(band)){ al<-band[[nm]]
  say("  %-20s %.4f | %.5f | %.5f | %.5f | %.5f", nm, al, S_at(33200,al), S_at(70000,al), S_at(82800,al), S_at(170000,al)) }
say("\nreform margin per sector (mass between OLD and NEW ceiling = potentially un-constrained), central alpha=%.4f:", ALPHA)
say("  BIC: S(82.8k)-S(170k) = %.5f - %.5f = %.5f", S_at(82800,ALPHA), S_at(170000,ALPHA), S_at(82800,ALPHA)-S_at(170000,ALPHA))
say("  BNC: S(33.2k)-S(70k)  = %.5f - %.5f = %.5f  (33.2k via empirical body, 70k via tail)", surv(30e3), S_at(70000,ALPHA), surv(30e3)-S_at(70000,ALPHA))

# ---- STEP 5: verdict ----
hr("STEP 5  Verdict")
ratio_top<-S_obs_top/S_pred_top_up
consistent<-(ratio_top>=0.7 && ratio_top<=1.5)
good<-lin_ok && consistent
say("Pareto linearity OK = %s ; top-mass consistency ratio = %.3f (in [0.7,1.5] = %s)", lin_ok, ratio_top, consistent)
if(good){
  say("VERDICT: Pareto tail is a GOOD fit. Central alpha_hat = %.4f (SE %.4f). Proposed band [%.3f thinner .. %.3f fatter, mass-matched %.3f]. CLEAR to run the frozen-parameter tail sweep.",
      ALPHA, ALPHA_SE, ALPHA+2*ALPHA_SE, ALPHA-2*ALPHA_SE, alpha_match)
} else if(lin_ok && !consistent){
  say("VERDICT: log-log is linear but the open bracket holds %s mass than the Pareto line predicts (ratio %.3f). The tail is %s than the closed brackets imply. Use the mass-matched alpha=%.4f as the central/fatter anchor and run the sweep around it, but report the discrepancy.",
      ifelse(ratio_top>1,"MORE","LESS"), ratio_top, ifelse(ratio_top>1,"FATTER","THINNER"), alpha_match)
} else {
  say("VERDICT: Pareto is a POOR tail model here (non-linear log-log: R2=%.4f, max|resid|=%.4f, curvature=%+.3f). Do NOT force a Pareto sweep. Recommend a lognormal upper tail (the production ability step already fits a left-truncated lognormal per cell) or a direct mass-reallocation sweep that moves observed open-bracket mass without assuming Pareto.",
      F_full$r2, max(abs(res)), curv)
}
say("\nECHO: alpha_hat=%.4f (SE %.4f) ; consistency ratio=%.3f ; mass-matched alpha=%.4f ; band={thin %.3f/%.3f, central %.3f, fat %.3f/%.3f}",
    ALPHA, ALPHA_SE, ratio_top, alpha_match, ALPHA+2*ALPHA_SE, ALPHA+ALPHA_SE, ALPHA, ALPHA-ALPHA_SE, ALPHA-2*ALPHA_SE)

writeLines(gsub(";",",",gsub("—","-",RPT)), file.path(SD,"tail_fit_report.md"))
say("\n=== tail_fit_report.md written ===")

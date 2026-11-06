# =============================================================================
# diag_interval.R
# Test whether the flat SE margin is a bracket-midpoint artifact. Re-estimate the
# SE ability distribution per cell under INTERVAL censoring (not midpoint), then
# re-draw a^SE (CRN-preserving) and re-read the deterministic SE margin. Theta held
# at converged values (varrho=0.23, reconciled basis, delta_sel=-0.584). The only
# change vs the existing Step 3.4 is point-density -> interval probability.
# =============================================================================
SD <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R")))
suppressMessages({library(arrow);library(jsonlite);library(dplyr)})
options(width=130)
RPT<-character(0); say<-function(...){l<-sprintf(...);cat(l,"\n");RPT<<-c(RPT,l)}; hr<-function(t){cat("\n");say("## %s",t)}
STOPm<-function(m){cat("\n[STOP] ",m,"\n");RPT<<-c(RPT,paste0("\n[STOP] ",m));writeLines(RPT,file.path(SD,"diag_interval.md"));quit(save="no",status=1)}
wmean<-function(x,w){ok<-is.finite(x)&is.finite(w)&w>0;sum(x[ok]*w[ok])/sum(w[ok])}
wq<-function(x,w,p){ok<-is.finite(x)&is.finite(w)&w>0;x<-x[ok];w<-w[ok];o<-order(x);cw<-cumsum(w[o])/sum(w);x[o][which(cw>=p)[1]]}
wvar<-function(x,w){ok<-is.finite(x)&is.finite(w)&w>0;m<-wmean(x[ok],w[ok]);sum(w[ok]*(x[ok]-m)^2)/sum(w[ok])}
wcov<-function(x,y,w){ok<-is.finite(x)&is.finite(y)&is.finite(w)&w>0;mx<-wmean(x[ok],w[ok]);my<-wmean(y[ok],w[ok]);sum(w[ok]*(x[ok]-mx)*(y[ok]-my))/sum(w[ok])}
wslope<-function(y,z,w,g){ok<-is.finite(y)&is.finite(z)&is.finite(w)&w>0;y<-y[ok];z<-z[ok];w<-w[ok];g<-g[ok];dm<-function(v)v-ave(v*w,g,FUN=sum)/ave(w,g,FUN=sum);wcov(dm(z),dm(y),w)/wvar(dm(z),w)}
RPT<-c(RPT,"# Interval-censored SE ability: midpoint-artifact test","",
  "Theta held at converged values. varrho=0.23, delta_sel=-0.584, all else stage 5. SE ability distribution re-estimated under interval censoring. CRN preserved.","")

hr("Setup and located objects")
ev<-readRDS(file.path(SD,"Data","evolution_results.rds")); if(is.null(ev$stages[["5"]])) STOPm("evolution_results.rds stage 5 missing.")
th5<-ev$stages[["5"]]$theta; SIG<-0.90; ext<-ext_sigma(SIG)
ap<-read_json(file.path(SD,"Data","ability_params_v3.json")); varrho_old<-as.numeric(ap$scalars$varrho); sigma_y_sq<-as.numeric(ap$scalars$sigma_y_sq)
getmap<-function(lst,key) setNames(sapply(lst,function(e){v<-e[[key]];if(is.null(v))NA_real_ else v}),sapply(lst,function(e)e$cell))
muW_k<-getmap(ap$wage_primary,"mu");sigW_k<-sqrt(getmap(ap$wage_primary,"sigma_sq"))
muSE_old<-getmap(ap$entrepreneurial,"mu");sigSE_old<-sqrt(getmap(ap$entrepreneurial,"sigma_SE_sq"))
sigtot_old<-getmap(ap$entrepreneurial,"sigma_total_sq")
Y_MIN<-1.0
revent_edges<-c(A=200,B=6e3,C=10e3,D=15e3,E=20e3,F=25e3,G=30e3,H=35e3,I=50e3,J=100e3,top=150e3)  # 11 edges A..J
say("located: bracket edges A..J (annual, euros) = %s", paste(revent_edges[1:10],collapse=","))
say("located: top edge of J (old midpoint cap) = %.0f ; truncation floor Y_MIN = %.1f (hourly) ; sigma_y_sq = %.4f ; baseline varrho = %.4f",
    revent_edges["top"], Y_MIN, sigma_y_sq, varrho_old)
say("DEVIATION (printed): per the brief, bracket J is treated as RIGHT-OPEN (y_hi=+Inf) in the interval MLE. The old midpoint code capped J at 150k for its geometric midpoint.")

hr("STEP 1  Recover bracket edges per SE worker (modal valid A..J)")
p<-read_parquet(file.path(SD,"Data","panel_step2_v6.parquet"))
LET<-LETTERS[1:10]
# modal valid bracket per SE worker (first-wave/alphabetical tiebreak), + cell, h_pri, extri, midpoint y_i
sev<-p|>filter(model_state=="SE")|>arrange(individual_id,date)
modal<-sev|>filter(revent%in%LET)|>group_by(individual_id)|>
  summarise(bracket=names(sort(table(revent),decreasing=TRUE))[1],.groups="drop")
wk<-sev|>group_by(individual_id)|>summarise(cell=first(cell),h_pri=first(h_pri_ann_mean),extri=first(extri),
        revent_cont_mean=mean(revent_cont[is.finite(revent_cont)]),.groups="drop")|>
  inner_join(modal,by="individual_id")|>
  mutate(y_i=ifelse(is.finite(h_pri)&h_pri>0, revent_cont_mean/h_pri, NA_real_),
         lo_ann=revent_edges[bracket], hi_ann=ifelse(bracket=="J", Inf, revent_edges[match(bracket,LET)+1]),
         y_lo=pmax(lo_ann/h_pri, Y_MIN), y_hi=ifelse(is.infinite(hi_ann), Inf, hi_ann/h_pri))|>
  filter(!is.na(y_i), y_i>0, y_i>=Y_MIN, cell%in%names(muSE_old))
say("SE workers with a valid A..J bracket and y_i>=Y_MIN: %d (existing Step 4 sample basis). %.1f%% of SE workers report a single A..J code across waves; we use the MODAL valid bracket. Non-response codes 8/9/blank excluded (matches the existing !is.na(y_i) filter).",
    nrow(wk), 100*mean((p|>filter(model_state=="SE",revent%in%LET)|>group_by(individual_id)|>summarise(nd=n_distinct(revent),.groups="drop"))$nd==1))
say("five workers (bracket, [y_lo,y_hi] hourly, old midpoint y_i) -- edges must straddle the midpoint:")
ex<-head(wk,5)
for(i in 1:nrow(ex)) say("  bracket %s : [%.2f, %s]  midpoint y_i=%.2f", ex$bracket[i], ex$y_lo[i], ifelse(is.infinite(ex$y_hi[i]),"+Inf",sprintf("%.2f",ex$y_hi[i])), ex$y_i[i])

hr("STEP 2  Interval-censored, left-truncated lognormal MLE per cell")
# Bounded L-BFGS-B (mu in a generous range, sigma floored away from 0), started at the
# midpoint MLE estimate. DEVIATION (printed below): the first pass used unbounded BFGS,
# which diverged to sigma->0 in 6 cells; bounding the optimizer is a numerical fix, not a
# change to the estimand. An optimum at a bound is flagged.
logsubexp<-function(la,lb){ r<-la+log1p(-exp(lb-la)); r[!is.finite(r)]<- -745; r }   # log(exp(la)-exp(lb)), la>=lb
mle_cell<-function(d, mu0, sig0){
  ll_lo<-log(d$y_lo); ll_hi<-ifelse(is.infinite(d$y_hi),Inf,log(d$y_hi)); lYM<-log(Y_MIN)
  nll<-function(par){ mu<-par[1]; sig<-exp(par[2])
    a<-(ll_hi-mu)/sig; b<-(ll_lo-mu)/sig                       # a>=b ; a=Inf for top bracket
    # log(Phi(a)-Phi(b)) in a stable branch: upper-tail when b>=0, lower-tail otherwise
    lp_u<-logsubexp(pnorm(b,lower.tail=FALSE,log.p=TRUE), pnorm(a,lower.tail=FALSE,log.p=TRUE))
    lp_l<-logsubexp(pnorm(a,log.p=TRUE),                  pnorm(b,log.p=TRUE))
    log_pr<-ifelse(b>=0, lp_u, lp_l)
    log_tr<-pnorm((lYM-mu)/sig, lower.tail=FALSE, log.p=TRUE)   # log(1-Phi((logYmin-mu)/sig))
    val<- -sum(d$extri*(log_pr - log_tr))
    if(!is.finite(val)) return(1e12); val }
  lo_b<-c(-1, log(0.05)); hi_b<-c(6, log(2.5))
  st<-c(min(max(mu0,-0.5),5.5), log(min(max(sig0,0.1),2.4)))
  fit<-tryCatch(optim(st,nll,method="L-BFGS-B",lower=lo_b,upper=hi_b,hessian=TRUE,control=list(maxit=500)),error=function(e)NULL)
  if(is.null(fit)) return(list(ok=FALSE,conv=99,mineig=NA))
  ev2<-tryCatch(eigen(fit$hessian,only.values=TRUE)$values,error=function(e)NA)
  atbnd<-any(abs(fit$par-lo_b)<1e-4)||any(abs(fit$par-hi_b)<1e-4)
  list(ok=fit$convergence==0 && all(is.finite(ev2)) && min(ev2)>1e-8 && !atbnd,
       mu=fit$par[1], sigma=exp(fit$par[2]), conv=fit$convergence, mineig=min(ev2), atbnd=atbnd) }
say("DEVIATION (printed): the per-cell interval MLE uses bounded L-BFGS-B started at the existing midpoint estimate. A first unbounded-BFGS pass diverged (sigma->0) in several cells, a numerical issue. Bounding the optimizer does not change the estimand. An optimum hitting a bound is treated as a failure.")
cells<-sort(unique(wk$cell)); fitI<-list(); failc<-character(0)
for(ck in cells){ d<-wk|>filter(cell==ck); if(nrow(d)<5){ failc<-c(failc,paste0(ck," (n<5)")); next }
  f<-mle_cell(d, muSE_old[ck], sqrt(sigtot_old[ck])); fitI[[ck]]<-f
  if(!isTRUE(f$ok)) failc<-c(failc, sprintf("%s (conv=%s mineig=%.2e atbnd=%s)",ck,f$conv,f$mineig,isTRUE(f$atbnd))) }
say("%-14s %8s %8s %10s %8s %8s %10s","cell","mu_old","mu_new","sigtot_old","sigtot_new","n","sigma up?")
for(ck in cells){ f<-fitI[[ck]]; if(is.null(f)) next; n<-sum(wk$cell==ck)
  say("%-14s %8.3f %8.3f %10.3f %8.3f %8d %10s", ck, muSE_old[ck], f$mu, sqrt(sigtot_old[ck]), f$sigma, n, ifelse(f$sigma^2>sigtot_old[ck]+0.01,"YES","no")) }
if(length(failc)>0) STOPm(paste0("interval MLE failed / singular Hessian in cells: ", paste(failc,collapse="; ")))
say("all cells converged with PD Hessian.")
muSE_new<-sapply(cells,function(ck) fitI[[ck]]$mu); names(muSE_new)<-cells
sigtot_new<-sapply(cells,function(ck) fitI[[ck]]$sigma^2); names(sigtot_new)<-cells
sigSE_new_sq<-sigtot_new - sigma_y_sq
if(any(sigSE_new_sq<=0)) say("FLAG: sigma_SE_sq<=0 after decomposition in cells: %s (set to small floor for the draw)", paste(names(sigSE_new_sq)[sigSE_new_sq<=0],collapse=","))
sigSE_new<-sqrt(pmax(sigSE_new_sq,1e-4)); names(sigSE_new)<-cells

hr("STEP 3  Re-draw a^SE (CRN), re-solve, re-read margin")
delta_sel<- -0.5841; lambda_L<-th5$lambda_L; extri<-meta$extri
cellv<-dat$cell; sectorv<-ifelse(is.na(dat$abatement_class),"none",as.character(dat$abatement_class)); fe_sc<-paste(cellv,sectorv,sep="|")
th<-list(gamma=th5$gamma,gamma_MH=th5$gamma_MH,phi=th5$phi,eta_w_2=th5$eta_w_2,eta_se=th5$eta_se,S_L=th5$S_L,S_H=th5$S_H,tau=th5$tau,delta_SE=delta_sel)
drawn<-dat$model_state%in%c("W","WW")
muSEi_o<-muSE_old[dat$cell];sigSEi_o<-sigSE_old[dat$cell];muWi<-muW_k[dat$cell];sigWi<-sigW_k[dat$cell]
# reconstruct stored z from the ORIGINAL draw params (old muSE, old sigSE, old varrho)
zr<-(dat$log_aSE - muSEi_o - varrho_old*(sigSEi_o/sigWi)*(dat$log_aW-muWi))/(sigSEi_o*sqrt(1-varrho_old^2))
say("CRN check: max|reconstructed - stored| over drawn (old params) = %.2e", max(abs((muSEi_o+varrho_old*(sigSEi_o/sigWi)*(dat$log_aW-muWi)+sigSEi_o*sqrt(1-varrho_old^2)*zr)-dat$log_aSE)[drawn],na.rm=TRUE))
# helper to build a solved o for a given (muSE map, sigSE map, varrho)
solve_with<-function(muSE_map,sigSE_map,v){
  mS<-muSE_map[dat$cell]; sS<-sigSE_map[dat$cell]
  laSE<-dat$log_aSE; laSE[drawn]<-(mS + v*(sS/sigWi)*(dat$log_aW-muWi) + sS*sqrt(1-v^2)*zr)[drawn]
  d2<-dat; d2$log_aSE<-laSE; rescaleP(solve_inner_par(th,d2,ext,pre=precompute_inner(d2,ext))$out, lambda_L) }
# OLD basis (varrho=0.23, old interval-free muSE/sigSE) and NEW (interval muSE/sigSE)
oOLD<-solve_with(muSE_old, sigSE_old, 0.23)
oNEW<-solve_with(muSE_new, sigSE_new, 0.23)
laSE_new<-{mS<-muSE_new[dat$cell];sS<-sigSE_new[dat$cell];x<-dat$log_aSE;x[drawn]<-(mS+0.23*(sS/sigWi)*(dat$log_aW-muWi)+sS*sqrt(1-0.23^2)*zr)[drawn];x}
Dread<-function(o){ o$V_SE - pmax(o$V_W,o$V_WW,o$V_WSE) }
det_share<-function(o){ V<-cbind(o$V_W,o$V_WW,o$V_WSE,o$V_SE); wmean(as.numeric(max.col(V,ties.method="first")==4),extri) }
DO<-Dread(oOLD); DN<-Dread(oNEW)
mmO<-model_moments_cc(oOLD,meta,cc_weights(oOLD,meta,1),0,0,delta_sel)
mmN<-model_moments_cc(oNEW,meta,cc_weights(oNEW,meta,1),0,0,delta_sel)
gradN<-wslope(oNEW$P_SE, laSE_new-dat$log_aW, extri, fe_sc)
m11_data<-m_data[11]; cf_delta_new<-m11_data - wmean(laSE_new, extri*oNEW$P_SE)
say("D = V_SE - max(others): OLD median=%.3f IQR[%.3f,%.3f] | NEW median=%.3f IQR[%.3f,%.3f]",
    wq(DO,extri,.5),wq(DO,extri,.25),wq(DO,extri,.75), wq(DN,extri,.5),wq(DN,extri,.25),wq(DN,extri,.75))
detO<-det_share(oOLD); detN<-det_share(oNEW)
say("deterministic SE argmax share: OLD=%.4f  NEW=%.4f  (brief reference old approx 0.0047)", detO, detN)
say("logit SE share at lambda_L=2.13: OLD=%.4f  NEW=%.4f  (brief reference old approx 0.080)", mmO[1], mmN[1])
say("within sector-by-cell sorting gradient NEW = %.5f (must stay positive)", gradN)
say("m11_data=%.4f ; m11_model NEW (selection-weighted log a^SE) = %.4f ; implied 1-D delta_sel (no re-estimation of rest) = %.4f",
    m11_data, wmean(laSE_new, extri*oNEW$P_SE), cf_delta_new)

hr("STEP 4  Verdict")
dclose<-wq(DO,extri,.5)-wq(DN,extri,.5)   # how much median D rose (closed) old->new (positive = closed)
artifact<- detN>0.02 && dclose>2
genuine <- detN<0.015 && wq(DN,extri,.5) < -4
verdict<- if(gradN<=0) "ESCALATE (gradient flipped on interval basis)" else if(artifact) "ARTIFACT" else if(genuine) "GENUINE" else "INTERMEDIATE"
say("det SE NEW=%.4f (ARTIFACT if >0.02) ; median D closed by %.3f utils (ARTIFACT if >2) ; median D NEW=%.3f (GENUINE if < -4)", detN, dclose, wq(DN,extri,.5))
say(""); say("VERDICT: %s", verdict)
if(verdict=="ARTIFACT") say("  -> the flat margin was a midpoint artifact. Adopt the interval-censored ability step as production Step 3.4, re-draw, and launch the real-sample GMM on it. Returns support a higher SE share once revenue is treated as interval-censored.")
if(verdict=="GENUINE")  say("  -> the flatness is not a midpoint artifact, it survives interval censoring and reflects the genuine return structure. Proceed to the real-sample run on the midpoint basis and write the limitation as verified, not assumed.")
if(verdict=="INTERMEDIATE") say("  -> interval censoring moves the margin partially but not past the thresholds. Report both, lean to the genuine-flatness framing while noting interval censoring as a secondary improvement.")
say(""); say("Five numbers: median D old=%.3f new=%.3f | det SE old=%.4f new=%.4f | gradient new=%.5f", wq(DO,extri,.5), wq(DN,extri,.5), detO, detN, gradN)
writeLines(RPT, file.path(SD,"diag_interval.md"))
cat("\n================  VERDICT:", verdict, " ================\n")

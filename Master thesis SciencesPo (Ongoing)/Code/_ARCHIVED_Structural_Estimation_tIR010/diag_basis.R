# =============================================================================
# diag_basis.R
# Pre-check before the full real-sample GMM. Two config changes (varrho=0.23,
# reconciled SE-ability basis), then re-estimate delta_sel ALONE (1-D) holding
# every other parameter at its converged value. CRN preserved (z reconstructed
# from the stored draws). Writes diag_basis_report.md and echoes the verdict.
# =============================================================================
SD <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R")))
suppressMessages({library(jsonlite); library(dplyr)})
options(width=130)
RPT <- character(0)
say <- function(...){ l<-sprintf(...); cat(l,"\n"); RPT<<-c(RPT,l) }
hr  <- function(t){ cat("\n"); say("## %s", t) }
STOPm <- function(m){ cat("\n[STOP] ",m,"\n"); RPT<<-c(RPT,paste0("\n[STOP] ",m)); writeLines(RPT,file.path(SD,"diag_basis_report.md")); quit(save="no",status=1) }
wmean <- function(x,w){ ok<-is.finite(x)&is.finite(w)&w>0; sum(x[ok]*w[ok])/sum(w[ok]) }
wvar  <- function(x,w){ ok<-is.finite(x)&is.finite(w)&w>0; m<-wmean(x[ok],w[ok]); sum(w[ok]*(x[ok]-m)^2)/sum(w[ok]) }
wcov  <- function(x,y,w){ ok<-is.finite(x)&is.finite(y)&is.finite(w)&w>0; mx<-wmean(x[ok],w[ok]); my<-wmean(y[ok],w[ok]); sum(w[ok]*(x[ok]-mx)*(y[ok]-my))/sum(w[ok]) }
wslope<- function(y,z,w,g){ ok<-is.finite(y)&is.finite(z)&is.finite(w)&w>0; y<-y[ok];z<-z[ok];w<-w[ok];g<-g[ok]
  dm<-function(v) v - ave(v*w,g,FUN=sum)/ave(w,g,FUN=sum); wcov(dm(z),dm(y),w)/wvar(dm(z),w) }
RPT <- c(RPT,"# Basis reconciliation and 1-D delta_sel pre-check","",
  "Theta held at converged values, except varrho set to 0.23 and delta_sel re-estimated alone. CRN preserved by reconstructing the stored standard normals.","")

hr("Setup: converged theta, baseline draws, functions")
ev<-readRDS(file.path(SD,"Data","evolution_results.rds")); if(is.null(ev$stages[["5"]])) STOPm("evolution_results.rds stage 5 missing.")
th5<-ev$stages[["5"]]$theta; SIG<-0.90; ext<-ext_sigma(SIG)
for(fn in c("rescaleP","model_moments_cc","precompute_inner","solve_inner_par","cc_weights")) if(!exists(fn)) STOPm(paste0("missing function: ",fn))
ap<-read_json(file.path(SD,"Data","ability_params_v3.json")); varrho0<-as.numeric(ap$scalars$varrho)
getmap<-function(lst,key) setNames(sapply(lst,function(e){v<-e[[key]]; if(is.null(v))NA_real_ else v}),sapply(lst,function(e) e$cell))
muW_k<-getmap(ap$wage_primary,"mu"); sigW_k<-sqrt(getmap(ap$wage_primary,"sigma_sq"))
muSE_k<-getmap(ap$entrepreneurial,"mu"); sigSE_k<-sqrt(getmap(ap$entrepreneurial,"sigma_SE_sq"))
th<-list(gamma=th5$gamma,gamma_MH=th5$gamma_MH,phi=th5$phi,eta_w_2=th5$eta_w_2,eta_se=th5$eta_se,S_L=th5$S_L,S_H=th5$S_H,tau=th5$tau,delta_SE=th5$delta_sel)
lambda_L<-th5$lambda_L; delta_sel_old<-th5$delta_sel; m11_data<-m_data[11]; R_draws<-length(unique(dat$draw_id))
extri<-meta$extri; cellv<-dat$cell; sectorv<-ifelse(is.na(dat$abatement_class),"none",as.character(dat$abatement_class)); fe_sc<-paste(cellv,sectorv,sep="|")
say("baseline varrho=%.4f ; delta_sel_old=%.4f ; lambda_L=%.4f ; m11_data=%.4f", varrho0, delta_sel_old, lambda_L, m11_data)
say("DEVIATION (printed): varrho is changed from %.4f to 0.23 per the brief. ability_params_v3.json used (file the draws were built from).", varrho0)
det_share<-function(o){ V<-cbind(o$V_W,o$V_WW,o$V_WSE,o$V_SE); am<-max.col(V,ties.method="first"); wmean(as.numeric(am==4),extri) }

# BEFORE: baseline solve (varrho baseline, delta_sel_old)
PRE0<-precompute_inner(dat,ext); o0<-rescaleP(solve_inner_par(th,dat,ext,pre=PRE0)$out, lambda_L)
det_SE_before<-det_share(o0)
say("BEFORE: deterministic (lambda->0) SE argmax share = %.4f (brief expects approx 0.005)", det_SE_before)

hr("STEP 1(a)  varrho = 0.23, CRN-preserving re-draw of a^SE")
drawn<-dat$model_state %in% c("W","WW")
muSEi<-muSE_k[dat$cell]; sigSEi<-sigSE_k[dat$cell]; muWi<-muW_k[dat$cell]; sigWi<-sigW_k[dat$cell]
zr<-(dat$log_aSE - muSEi - varrho0*(sigSEi/sigWi)*(dat$log_aW-muWi))/(sigSEi*sqrt(1-varrho0^2))
v1<-0.23
laSE_new<-dat$log_aSE
laSE_new[drawn]<-(muSEi + v1*(sigSEi/sigWi)*(dat$log_aW-muWi) + sigSEi*sqrt(1-v1^2)*zr)[drawn]
chk<-(muSEi + varrho0*(sigSEi/sigWi)*(dat$log_aW-muWi) + sigSEi*sqrt(1-varrho0^2)*zr)
say("CRN check: max|reconstructed - stored| log a^SE over drawn workers = %.2e (must be ~0)", max(abs(chk-dat$log_aSE)[drawn],na.rm=TRUE))
dat2<-dat; dat2$log_aSE<-laSE_new; PRE2<-precompute_inner(dat2,ext)
o2<-rescaleP(solve_inner_par(th,dat2,ext,pre=PRE2)$out, lambda_L)   # at delta_sel_old, for the basis read
laSE2<-dat2$log_aSE

hr("STEP 1(b)  Reconcile the SE-ability basis (common reference R_SE)")
R_SE<-wmean(laSE2, extri)
sel_mean<-wmean(laSE2, extri*o2$P_SE)
obs_SE_mean<-m11_data                                    # extri-weighted mean of observed SE log a^SE = the data moment
G_model_R<-sel_mean - R_SE
G_data_R <-obs_SE_mean - R_SE
say("common reference R_SE (extri-weighted mean drawn log a^SE, full panel, varrho=0.23) = %.4f", R_SE)
say("G_model (selection-weighted mean %.4f - R_SE) = %.4f  [sign %d]", sel_mean, G_model_R, sign(G_model_R))
say("G_data  (observed SE mean %.4f - R_SE)        = %.4f  [sign %d]", obs_SE_mean, G_data_R, sign(G_data_R))
# show the old per-cell mu_SE^k artifact vs the common reference
wcell<-draws|>distinct(individual_id,model_state,cell,log_aSE)|>filter(model_state=="SE",is.finite(log_aSE),cell%in%names(muSE_k))
gd_old<-wcell|>group_by(cell)|>summarise(n=n(),gap_mu=mean(log_aSE)-muSE_k[first(cell)],.groups="drop")
say("OLD per-cell gap [mean obs - mu_SE^k]: median=%.3f range [%.3f,%.3f] (near-uniform offset = the basis artifact, now removed by using R_SE for both sides)",
    median(gd_old$gap_mu), min(gd_old$gap_mu), max(gd_old$gap_mu))
say("like-with-like sign test on the common reference: signs %s",
    ifelse(sign(G_model_R)==sign(G_data_R),"AGREE","still DISAGREE (see interpretation)"))

hr("STEP 2  Re-estimate delta_sel alone (1-D), varrho=0.23, other params fixed")
m11_of<-function(d){ thd<-th; thd$delta_SE<-d
  od<-rescaleP(solve_inner_par(thd,dat2,ext,pre=PRE2)$out, lambda_L)
  sum(extri*od$P_SE*(laSE2+d),na.rm=TRUE)/sum(extri*od$P_SE,na.rm=TRUE) }
rootf<-function(d) m11_of(d)-m11_data
br<-c(-2.0,0.5)
fa<-rootf(br[1]); fb<-rootf(br[2])
if(fa*fb>0) STOPm(sprintf("1-D delta_sel not bracketed on [%.1f,%.1f]: f=%.3f,%.3f", br[1],br[2],fa,fb))
sol<-uniroot(rootf, br, tol=1e-5); delta_sel_new<-sol$root
say("delta_sel_old = %.4f   ->   delta_sel_new = %.4f   (1-D match of m11, with entry feedback)", delta_sel_old, delta_sel_new)
# AFTER solve at delta_sel_new
thN<-th; thN$delta_SE<-delta_sel_new
oN<-rescaleP(solve_inner_par(thN,dat2,ext,pre=PRE2)$out, lambda_L)
mmN<-model_moments_cc(oN,meta,cc_weights(oN,meta,1),0,0,delta_sel_new)
objN<-sum(Wdiag*(mmN-m_data)^2,na.rm=TRUE)
det_SE_after<-det_share(oN)
grad_after<-wslope(oN$P_SE, laSE2-dat2$log_aW, extri, fe_sc)
say("objective at (varrho=0.23, delta_sel_new) = %.1f   vs baseline 1728.7", objN)
say("deterministic SE argmax share: BEFORE=%.4f  AFTER=%.4f  (brief threshold for GREEN: AFTER>0.02)", det_SE_before, det_SE_after)
say("within sector-by-cell sorting gradient AFTER = %.5f  (must stay strictly positive)", grad_after)

hr("STEP 3  Verdict")
TOL<-25
cond_delta<-abs(delta_sel_new)<0.25
cond_detse<-det_SE_after>0.02
cond_grad <-grad_after>0
cond_obj  <-objN<=1728.7+TOL
gradflip  <-grad_after<0
say("conditions: |delta_sel_new|<0.25 : %s (%.3f) ; det SE>0.02 : %s (%.4f) ; gradient>0 : %s (%.5f) ; obj<=1728.7+%d : %s (%.1f)",
    cond_delta, abs(delta_sel_new), cond_detse, det_SE_after, cond_grad, grad_after, TOL, cond_obj, objN)
verdict <- if(gradflip) "RED" else if(cond_delta && cond_detse && cond_grad && cond_obj) "GREEN" else "AMBER"
say("")
say("VERDICT: %s", verdict)
if(verdict=="GREEN") say("  -> proceed to the full real-sample GMM with varrho=0.23 and the reconciled basis.")
if(verdict=="AMBER") say("  -> the SE-share noise-support is structural, not a basis artifact. Proceed to the real-sample run anyway, disclose it as a limitation, and lean on the cost ratio rather than levels in the counterfactual.")
if(verdict=="RED")   say("  -> stop and report: the sorting gradient flips sign on the reconciled basis, a genuine inversion surfacing once the basis is clean.")

say("")
say("Four numbers: delta_sel_old=%.3f delta_sel_new=%.3f | det SE before=%.4f after=%.4f | objective=%.1f (base 1728.7) | gradient after=%.5f",
    delta_sel_old, delta_sel_new, det_SE_before, det_SE_after, objN, grad_after)
writeLines(RPT, file.path(SD,"diag_basis_report.md"))
cat("\n================  VERDICT:", verdict, " ================\n")

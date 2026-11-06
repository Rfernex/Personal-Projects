# ======= GMM warm start, stage 3: selection shift delta_sel =======================
# mu_SE was estimated on observed entrepreneurs, who are positively selected, so it
# is too high for the population. delta_sel shifts every log entrepreneurial
# ability by the same amount, in the solver and in moment 11.
# Output: stage 3 in Data/evolution_results.rds
# ==============================================================================
# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
source(file.path(STRUCT_DIR, "est_common.R"))
SIG<-0.9; CCL<-1.0; ext<-ext_sigma(SIG); PRE<-precompute_inner(dat,ext)
pn8<-c("gamma","gamma_MH","phi","eta_w_2","eta_se","S_L","S_H","tau")
lo8<-c(0.2,0.0,0.1,0.05,0.5,0,50,0.0); hi8<-c(2.0,12.0,1.0,5.0,3.5,200,600,1.0)

evalfit<-function(th8,lamL,me_pri,me_sec,dsel){
  th<-as.list(setNames(th8,pn8)); th$delta_SE<-dsel
  o<-tryCatch(solve_inner_par(th,dat,ext,pre=PRE)$out,error=function(e) NULL); if(is.null(o)) return(list(obj=1e12))
  o<-rescaleP(o,lamL); wt<-cc_weights(o,meta,CCL); mm<-model_moments_cc(o,meta,wt,me_pri,me_sec,dsel)
  g<-mm-m_data; g[!is.finite(g)]<-0; list(obj=sum(Wdiag*g^2), mm=mm, sort=sorting_diag(o,wt,meta)) }

# Start from stage 2
ev<-readRDS(RESF); s2<-ev$stages[["2"]]$theta
s2v<-c(s2$gamma,s2$gamma_MH,s2$phi,s2$eta_w_2,s2$eta_se,s2$S_L,s2$S_H,s2$tau)
warm<-c(s2v, s2$lambda_L, s2$me_pri, s2$me_sec, -0.4)   # delta_sel starts at -0.4
lo<-c(lo8,0.3,0,0,-2.0); hi<-c(hi8,4.0,1.5,1.5,0.5)   # adds lambda_L, me_pri, me_sec, delta_sel
cat(sprintf("[L3] warm start from Stage 2 (obj=%.3g). Stage 3: + mu_SE selection correction...\n", ev$stages[["2"]]$obj))
b<-fit_ms(function(v){ if(any(v<lo)||any(v>hi)) return(1e12); evalfit(v[1:8],v[9],v[10],v[11],v[12])$obj }, lo, hi, K=5, maxit=120, starts=list(warm))
r<-evalfit(b$par[1:8],b$par[9],b$par[10],b$par[11],b$par[12])
theta<-c(setNames(as.list(b$par[1:8]),pn8), list(lambda_L=b$par[9], me_pri=b$par[10], me_sec=b$par[11], delta_sel=b$par[12]))
rec<-list(stage=3, name="+ mu_SE selection corr.", sigma=SIG, cc_lambda=CCL, theta=theta,
          shares=c(W=1-r$mm[1]-r$mm[2], dual=r$mm[2], SE=r$mm[1], WSEd=r$mm[3]),
          sorting=c(W=unname(r$sort["W"]), SE=unname(r$sort["SE"])), mm=r$mm, obj=r$obj)
append_stage(rec)
cat(sprintf("   obj=%.3g | W=%.3f dual=%.3f SE=%.3f | delta_sel=%.3f | m11 %.3f(data %.3f) | PSE W/SE=%.3f/%.3f\n",
            r$obj, rec$shares["W"],rec$shares["dual"],rec$shares["SE"], b$par[12], r$mm[11], m_data[11], rec$sorting["W"],rec$sorting["SE"]))
cat("[L3] done.\n")

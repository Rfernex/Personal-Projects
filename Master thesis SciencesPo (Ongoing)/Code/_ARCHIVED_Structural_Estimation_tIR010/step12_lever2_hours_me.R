# ==== Lever 2: measurement error in hours (cumulative on Lever 1) ==============
# Stage 2 = Stage 1 (+logit scale) + measurement-error variances me_pri, me_sec
# added to the model var.logh moments (m5 SE primary hours, m4 constrained-WW
# secondary hours). 11 params: 8 theta + lambda_L + me_pri + me_sec. sigma=0.9, cc=1.
# Appends Stage 2 to Data/evolution_results.rds. Run: Rscript step12_lever2_hours_me.R
# =============================================================================
source("/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/est_common.R")
SIG<-0.9; CCL<-1.0; ext<-ext_sigma(SIG); PRE<-precompute_inner(dat,ext)
pn8<-c("gamma","gamma_MH","phi","eta_w_2","eta_se","S_L","S_H","tau")
lo8<-c(0.2,0.0,0.1,0.05,0.5,0,50,0.0); hi8<-c(2.0,12.0,1.0,5.0,3.5,200,600,1.0)

evalfit<-function(th8,lamL,me_pri,me_sec){
  th<-as.list(setNames(th8,pn8)); th$delta_SE<-0
  o<-tryCatch(solve_inner_par(th,dat,ext,pre=PRE)$out,error=function(e) NULL); if(is.null(o)) return(list(obj=1e12))
  o<-rescaleP(o,lamL); wt<-cc_weights(o,meta,CCL); mm<-model_moments_cc(o,meta,wt,me_pri,me_sec)
  g<-mm-m_data; g[!is.finite(g)]<-0; list(obj=sum(Wdiag*g^2), mm=mm, sort=sorting_diag(o,wt,meta)) }

lo<-c(lo8,0.3,0,0); hi<-c(hi8,4.0,1.5,1.5)   # +lambda_L, me_pri, me_sec
# warm start from Stage 1 (carry its theta + lambda_L; seed me at the data-model gap)
ev<-readRDS(RESF); s1<-ev$stages[["1"]]$theta
s1v<-c(s1$gamma,s1$gamma_MH,s1$phi,s1$eta_w_2,s1$eta_se,s1$S_L,s1$S_H,s1$tau)
r1<-evalfit(s1v, s1$lambda_L, 0, 0)
warm<-c(s1v, s1$lambda_L, max(m_data[5]-r1$mm[5],0), max(m_data[4]-r1$mm[4],0))
cat(sprintf("[L2] warm start from Stage 1 (obj=%.3g; me seed pri=%.3f sec=%.3f)\n", r1$obj, warm[10], warm[11]))
cat("[L2] Stage 2: + measurement error in hours...\n")
b<-fit_ms(function(v){ if(any(v<lo)||any(v>hi)) return(1e12); evalfit(v[1:8],v[9],v[10],v[11])$obj }, lo, hi, K=5, maxit=110, starts=list(warm))
r<-evalfit(b$par[1:8],b$par[9],b$par[10],b$par[11])
theta<-c(setNames(as.list(b$par[1:8]),pn8), list(lambda_L=b$par[9], me_pri=b$par[10], me_sec=b$par[11]))
rec<-list(stage=2, name="+ hours meas. error", sigma=SIG, cc_lambda=CCL, theta=theta,
          shares=c(W=1-r$mm[1]-r$mm[2], dual=r$mm[2], SE=r$mm[1], WSEd=r$mm[3]),
          sorting=c(W=unname(r$sort["W"]), SE=unname(r$sort["SE"])), mm=r$mm, obj=r$obj)
append_stage(rec)
cat(sprintf("   obj=%.3g | W=%.3f dual=%.3f SE=%.3f | lamL=%.2f me_pri=%.3f me_sec=%.3f | PSE W/SE=%.3f/%.3f\n",
            r$obj, rec$shares["W"],rec$shares["dual"],rec$shares["SE"], b$par[9],b$par[10],b$par[11], rec$sorting["W"],rec$sorting["SE"]))
cat(sprintf("   var.logh: m4 %.3f->%.3f(data %.3f) ; m5 %.3f->%.3f(data %.3f)\n",
            r$mm[4]-b$par[11], r$mm[4], m_data[4], r$mm[5]-b$par[10], r$mm[5], m_data[5]))
cat("[L2] done.\n")

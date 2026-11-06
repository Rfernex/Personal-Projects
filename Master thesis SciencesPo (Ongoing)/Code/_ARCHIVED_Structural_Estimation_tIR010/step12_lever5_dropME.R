# ==== Lever 5: DROP hours measurement error (restore over-identification) =======
# Sets me_pri = me_sec = 0 and re-estimates the remaining 10 parameters
# (8 structural + lambda_L + delta_sel) against the SAME 11 moments. Rationale:
# the two ME params only touched the two down-weighted hours-variance moments,
# absorbed ~99% noise (structural var.logh ~ 0.004), overshot the data, and pushed
# the count to 12 params > 11 moments (J-test undefined). Dropping them -> 10 params,
# 11 moments -> df = 1, over-identified. Warm-start from Stage 3. Appends Stage 5.
# Run: Rscript step12_lever5_dropME.R
# =============================================================================
source("/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/est_common.R")
SIG<-0.9; CCL<-1.0; ext<-ext_sigma(SIG); PRE<-precompute_inner(dat,ext)
pn8<-c("gamma","gamma_MH","phi","eta_w_2","eta_se","S_L","S_H","tau")
lo8<-c(0.2,0.0,0.1,0.05,0.5,0,50,0.0); hi8<-c(2.0,12.0,1.0,5.0,3.5,200,600,1.0)

# me_pri = me_sec = 0 FIXED throughout
evalfit<-function(th8,lamL,dsel){
  th<-as.list(setNames(th8,pn8)); th$delta_SE<-dsel
  o<-tryCatch(solve_inner_par(th,dat,ext,pre=PRE)$out,error=function(e) NULL); if(is.null(o)) return(list(obj=1e12))
  o<-rescaleP(o,lamL); wt<-cc_weights(o,meta,CCL); mm<-model_moments_cc(o,meta,wt,0,0,dsel)
  g<-mm-m_data; g[!is.finite(g)]<-0; list(obj=sum(Wdiag*g^2), mm=mm, sort=sorting_diag(o,wt,meta)) }

ev<-readRDS(RESF); s3<-ev$stages[["3"]]$theta
s3v<-c(s3$gamma,s3$gamma_MH,s3$phi,s3$eta_w_2,s3$eta_se,s3$S_L,s3$S_H,s3$tau)
warm<-c(s3v, s3$lambda_L, s3$delta_sel)                 # drop me_pri, me_sec from the Stage-3 vector
lo<-c(lo8,0.3,-2.0); hi<-c(hi8,4.0,0.5)                 # +lamL, delta_sel  (NO me)
cat(sprintf("[L5] warm start from Stage 3 (obj=%.3g, with ME). Re-fitting 10 params, ME=0...\n", ev$stages[["3"]]$obj))
b<-fit_ms(function(v){ if(any(v<lo)||any(v>hi)) return(1e12); evalfit(v[1:8],v[9],v[10])$obj }, lo, hi, K=6, maxit=140, starts=list(warm))
r<-evalfit(b$par[1:8],b$par[9],b$par[10])
theta<-c(setNames(as.list(b$par[1:8]),pn8), list(lambda_L=b$par[9], me_pri=0, me_sec=0, delta_sel=b$par[10]))

# Over-identification: 11 moments, 10 estimated -> df = 1. Objective ~ standardized J-stat
# (diagonal inverse-variance weight; exact only under moment independence -> approximate).
nmom<-11; npar<-10; df<-nmom-npar
Jstat<-r$obj; chi2crit<-qchisq(0.95, df); pval<-pchisq(Jstat, df, lower.tail=FALSE)

rec<-list(stage=5, name="drop hours ME (over-id)", sigma=SIG, cc_lambda=CCL, theta=theta,
          shares=c(W=1-r$mm[1]-r$mm[2], dual=r$mm[2], SE=r$mm[1], WSEd=r$mm[3]),
          sorting=c(W=unname(r$sort["W"]), SE=unname(r$sort["SE"])), mm=r$mm, obj=r$obj,
          jtest=c(J=Jstat, df=df, chi2_95=chi2crit, p=pval))
append_stage(rec)
cat(sprintf("   obj=%.4g (was %.4g) | W=%.3f dual=%.3f SE=%.3f | delta_sel=%.3f lambda_L=%.3f\n",
            r$obj, ev$stages[["3"]]$obj, rec$shares["W"],rec$shares["dual"],rec$shares["SE"], b$par[10], b$par[9]))
cat(sprintf("   moments vs data:\n"))
for(i in 1:11) cat(sprintf("     %-18s model %.4f  data %.4f\n", MNAMES[i], r$mm[i], m_data[i]))
cat(sprintf("   OVER-ID TEST: J=%.1f  df=%d  chi2_.95=%.2f  p=%.2g  -> %s (df now DEFINED; was undefined at 12>11)\n",
            Jstat, df, chi2crit, pval, ifelse(Jstat>chi2crit,"rejects","does not reject")))
cat("[L5] done.\n")

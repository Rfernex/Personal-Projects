# ==== Lever 6: DATA-PINNED measurement error from the rotating panel ============
# Instead of estimating sigma_me (which overshot and broke identification) or zeroing
# it (which claims hours are measured perfectly), we PIN it to the noise component
# measured directly from the EEC rotating panel's repeated within-person hours reports.
#
# Panel decomposition (panel_step2_v6, ~5 waves/person; moments use the 5-wave mean):
#   SE hours (m5):  within-person var 0.0259, n_bar 4.9 -> noise-in-moment = 0.0066
#   sec.  hours(m4): within-person var 0.2312, n_bar 4.3 -> noise-in-moment = 0.0679
# These are FIXED (calibrated from data), not estimated -> df stays 11-10 = 1.
# 10 free params (8 struct + lambda_L + delta_sel), warm-start from Stage 5. Appends Stage 6.
# Run: Rscript step12_lever6_panelME.R
# =============================================================================
source("/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/est_common.R")
SIG<-0.9; CCL<-1.0; ext<-ext_sigma(SIG); PRE<-precompute_inner(dat,ext)
ME_PRI <- 0.0066   # panel-measured noise-in-moment for SE hours (m5)
ME_SEC <- 0.0679   # panel-measured noise-in-moment for secondary-wage hours (m4)
pn8<-c("gamma","gamma_MH","phi","eta_w_2","eta_se","S_L","S_H","tau")
lo8<-c(0.2,0.0,0.1,0.05,0.5,0,50,0.0); hi8<-c(2.0,12.0,1.0,5.0,3.5,200,600,1.0)

evalfit<-function(th8,lamL,dsel){
  th<-as.list(setNames(th8,pn8)); th$delta_SE<-dsel
  o<-tryCatch(solve_inner_par(th,dat,ext,pre=PRE)$out,error=function(e) NULL); if(is.null(o)) return(list(obj=1e12))
  o<-rescaleP(o,lamL); wt<-cc_weights(o,meta,CCL)
  mm<-model_moments_cc(o,meta,wt,ME_PRI,ME_SEC,dsel)        # PINNED me added to m5,m4
  g<-mm-m_data; g[!is.finite(g)]<-0; list(obj=sum(Wdiag*g^2), mm=mm, sort=sorting_diag(o,wt,meta)) }

ev<-readRDS(RESF); s5<-ev$stages[["5"]]$theta
s5v<-c(s5$gamma,s5$gamma_MH,s5$phi,s5$eta_w_2,s5$eta_se,s5$S_L,s5$S_H,s5$tau)
warm<-c(s5v, s5$lambda_L, s5$delta_sel)
lo<-c(lo8,0.3,-2.0); hi<-c(hi8,4.0,0.5)
cat(sprintf("[L6] warm start from Stage 5 (obj=%.4g). Pinning ME from panel: me_pri=%.4f me_sec=%.4f\n", ev$stages[["5"]]$obj, ME_PRI, ME_SEC))
b<-fit_ms(function(v){ if(any(v<lo)||any(v>hi)) return(1e12); evalfit(v[1:8],v[9],v[10])$obj }, lo, hi, K=3, maxit=110, starts=list(warm))
r<-evalfit(b$par[1:8],b$par[9],b$par[10])
theta<-c(setNames(as.list(b$par[1:8]),pn8), list(lambda_L=b$par[9], me_pri=ME_PRI, me_sec=ME_SEC, delta_sel=b$par[10]))
nmom<-11; npar<-10; df<-nmom-npar; Jstat<-r$obj
rec<-list(stage=6, name="data-pinned ME (panel)", sigma=SIG, cc_lambda=CCL, theta=theta,
          shares=c(W=1-r$mm[1]-r$mm[2], dual=r$mm[2], SE=r$mm[1], WSEd=r$mm[3]),
          sorting=c(W=unname(r$sort["W"]), SE=unname(r$sort["SE"])), mm=r$mm, obj=r$obj,
          jtest=c(J=Jstat, df=df, chi2_95=qchisq(0.95,df), p=pchisq(Jstat,df,lower.tail=FALSE)))
append_stage(rec)
cat(sprintf("   obj=%.4g (Stage5 was %.4g) | W=%.3f dual=%.3f SE=%.3f | delta_sel=%.3f lambda_L=%.3f\n",
            r$obj, ev$stages[["5"]]$obj, rec$shares["W"],rec$shares["dual"],rec$shares["SE"], b$par[10], b$par[9]))
cat(sprintf("   m4(sec var) model=%.4f data=%.4f | m5(SE var) model=%.4f data=%.4f\n", r$mm[4],m_data[4],r$mm[5],m_data[5]))
cat("[L6] done.\n")

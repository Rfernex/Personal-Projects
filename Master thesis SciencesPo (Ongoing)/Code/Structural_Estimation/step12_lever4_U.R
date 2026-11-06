# ======= Side branch, stage 4: an unemployment state U =============================
# Adds a fifth state with a common value u_bar, set so that 9% choose U. Because of
# IIA, the employed moments do not change. Not used by the final estimate.
# Output: stage 4 in Data/evolution_results.rds
# ==============================================================================
# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
source(file.path(STRUCT_DIR, "est_common.R"))
SIG<-0.9; CCL<-1.0; U_TARGET<-0.09
ext<-ext_sigma(SIG); PRE<-precompute_inner(dat,ext)
pn8<-c("gamma","gamma_MH","phi","eta_w_2","eta_se","S_L","S_H","tau")
ev<-readRDS(RESF); s3<-ev$stages[["3"]]$theta
th<-list(gamma=s3$gamma,gamma_MH=s3$gamma_MH,phi=s3$phi,eta_w_2=s3$eta_w_2,eta_se=s3$eta_se,
         S_L=s3$S_L,S_H=s3$S_H,tau=s3$tau,delta_SE=s3$delta_sel)
o<-solve_inner_par(th,dat,ext,pre=PRE)$out
lamL<-s3$lambda_L; me_pri<-s3$me_pri; me_sec<-s3$me_sec; dsel<-s3$delta_sel

# Share choosing U as a function of u_bar, then solve for u_bar by bisection
Ushare<-function(uU){ o5<-rescaleP(o,lamL,uU=uU); weighted.mean(o5$P_U, meta$extri) }
lo<- -300; hi<- max(c(o$V_W,o$V_WW,o$V_WSE,o$V_SE),na.rm=TRUE)+50
for(k in 1:80){ mid<-(lo+hi)/2; if(Ushare(mid)>U_TARGET) hi<-mid else lo<-mid }; ubar<-(lo+hi)/2
cat(sprintf("[L4] calibrated u_bar=%.2f -> U share=%.4f (target %.2f)\n", ubar, Ushare(ubar), U_TARGET))

# Moments among the employed (divide by 1 - P_U), identical to stage 3 by IIA
o5<-rescaleP(o,lamL,uU=ubar); denom<-1-o5$P_U
oe<-o5; oe$P_W<-o5$P_W/denom; oe$P_WW<-o5$P_WW/denom; oe$P_WSE<-o5$P_WSE/denom; oe$P_SE<-o5$P_SE/denom
wt<-cc_weights(oe,meta,CCL); mm<-model_moments_cc(oe,meta,wt,me_pri,me_sec,dsel)
g<-mm-m_data; g[!is.finite(g)]<-0; obj<-sum(Wdiag*g^2)
srt<-sorting_diag(oe,wt,meta)
# Check that the moments are indeed unchanged
d_iia<-max(abs(mm - ev$stages[["3"]]$mm), na.rm=TRUE)
cat(sprintf("[L4] IIA check: max|mm(stage4)-mm(stage3)| = %.2e (should be ~0)\n", d_iia))

theta<-c(th[pn8], list(lambda_L=lamL, me_pri=me_pri, me_sec=me_sec, delta_sel=dsel, u_bar=ubar))
rec<-list(stage=4, name="+ restore U (entry margin)", sigma=SIG, cc_lambda=CCL, theta=theta,
          shares=c(W=1-mm[1]-mm[2], dual=mm[2], SE=mm[1], WSEd=mm[3]),
          sorting=c(W=unname(srt["W"]), SE=unname(srt["SE"])), mm=mm, obj=obj, u_share=Ushare(ubar))
append_stage(rec)
cat(sprintf("   obj=%.3g | W=%.3f dual=%.3f SE=%.3f | u_bar=%.1f U=%.3f | PSE W/SE=%.3f/%.3f\n",
            obj, rec$shares["W"],rec$shares["dual"],rec$shares["SE"], ubar, rec$u_share, rec$sorting["W"],rec$sorting["SE"]))
cat("[L4] done. (static fit == Stage 3 by IIA; U adds the reform entry margin)\n")

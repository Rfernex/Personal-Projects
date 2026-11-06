# ======= GMM warm start, stage 0 and 1: logit scale ===============================
# Quick estimation on the 2,000-worker subsample with a diagonal weight matrix.
# Stage 0 fits the 8 structural parameters with lambda_L = 1.
# Stage 1 adds the logit scale lambda_L.
# Chain to the final estimate: lever 1 -> 2 -> 3 -> 5 -> estimation_full.R
# Output: stages 0 and 1 in Data/evolution_results.rds
# ==============================================================================
# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
source(file.path(STRUCT_DIR, "est_common.R"))
# sigma = 0.9, choice-consistent weight exponent = 1, parameter bounds
SIG <- 0.9; CCL <- 1.0
ext <- ext_sigma(SIG); PRE <- precompute_inner(dat, ext)
pn8 <- c("gamma","gamma_MH","phi","eta_w_2","eta_se","S_L","S_H","tau")
lo8 <- c(0.2,0.0,0.1,0.05,0.5,0,50,0.0); hi8 <- c(2.0,12.0,1.0,5.0,3.5,200,600,1.0)

# Solve the model at 8 parameters, then the weighted squared distance to the data
solve_o <- function(th8){ th<-as.list(setNames(th8,pn8)); th$delta_SE<-0
  tryCatch(solve_inner_par(th,dat,ext,pre=PRE)$out, error=function(e) NULL) }
evalfit <- function(th8, lamL){ o<-solve_o(th8); if(is.null(o)) return(list(obj=1e12))
  o<-rescaleP(o,lamL); wt<-cc_weights(o,meta,CCL); mm<-model_moments_cc(o,meta,wt)
  g<-mm-m_data; g[!is.finite(g)]<-0
  list(obj=sum(Wdiag*g^2), mm=mm, sort=sorting_diag(o,wt,meta)) }

# Store one stage (parameters, shares, fit) in a list
mk_record <- function(stage, name, par, lamL){
  th8<-par[1:8]; r<-evalfit(th8,lamL)
  theta<-c(setNames(as.list(th8),pn8), list(lambda_L=lamL))
  list(stage=stage, name=name, sigma=SIG, cc_lambda=CCL, theta=theta,
       shares=c(W=1-r$mm[1]-r$mm[2], dual=r$mm[2], SE=r$mm[1], WSEd=r$mm[3]),
       sorting=c(W=unname(r$sort["W"]), SE=unname(r$sort["SE"])), mm=r$mm, obj=r$obj) }

# Stage 0: 8 parameters, lambda_L fixed at 1
cat("[L1] Stage 0: baseline (lambda_L=1)...\n")
b0 <- fit_ms(function(v){ if(any(v<lo8)||any(v>hi8)) return(1e12); evalfit(v,1)$obj }, lo8, hi8, K=4, maxit=70)
rec0 <- mk_record(0, "baseline: gamma_MH+Xi+sigma0.9+cc", b0$par, 1.0)
append_stage(rec0)
cat(sprintf("   obj=%.3g | W=%.3f dual=%.3f SE=%.3f | PSE W/SE=%.3f/%.3f\n",
            rec0$obj, rec0$shares["W"],rec0$shares["dual"],rec0$shares["SE"], rec0$sorting["W"],rec0$sorting["SE"]))

# Stage 1: 9 parameters, lambda_L estimated
cat("[L1] Stage 1: + logit scale lambda_L...\n")
lo9<-c(lo8,0.3); hi9<-c(hi8,4.0)
b1 <- fit_ms(function(v){ if(any(v<lo9)||any(v>hi9)) return(1e12); evalfit(v[1:8],v[9])$obj }, lo9, hi9, K=5, maxit=90)
rec1 <- mk_record(1, "+ logit scale (lambda_L)", b1$par[1:8], b1$par[9])
append_stage(rec1)
cat(sprintf("   obj=%.3g | W=%.3f dual=%.3f SE=%.3f | lambda_L=%.2f gamma_MH=%.2f | PSE W/SE=%.3f/%.3f\n",
            rec1$obj, rec1$shares["W"],rec1$shares["dual"],rec1$shares["SE"], b1$par[9], b1$par[2], rec1$sorting["W"],rec1$sorting["SE"]))
cat("[L1] done. -> Data/evolution_results.rds\n")

# ============================================================================
#  4-STATE SANDBOX :: 11_a_and_preferences.R
#  Does the disutility scale `a` neutralise the preferences gamma, phi, gamma_MH?
#  We measure each preference's LEVERAGE over the shares (how much the relevant
#  share moves as the parameter spans its range) under different (sigma, a) calibs:
#    - sigma in {0.7, 0.9}
#    - a = FOC-calibrated (matches observed median hours)  vs  5x higher
#  gamma  -> SE share ; phi -> WSE share & WSE/dual ; gamma_MH (additive) -> dual.
#  Run:  Rscript 11_a_and_preferences.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))
set.seed(11)
w1med<-as.numeric(.calib$w_1_P50); hobs<-as.numeric(.calib$h_med_P50)
# FOC calibration: a matches the median worker's OPTIMAL hours = observed median.
ext_cal <- function(sig, amult=1){ e<-EXT; e$sigma<-sig; e$eta_w_1<-1/0.33-sig
  e$a <- amult * w1med^(1-sig)/hobs^(sig+e$eta_w_1); e }

# corrected-abilities population (post imputation-fix: low opportunities for most)
N<-6000
pop <- make_workers(w1=exp(rnorm(N,log(12.7),0.45)), mu_y=exp(rnorm(N,log(6),0.6)),
                    w2=exp(rnorm(N,log(2),0.5)), constrained=rbinom(N,1,0.4))
shr <- function(th, ext){ o<-solve_inner(th,pop,ext)$out
  P<-as.matrix(o[,c("P_W","P_WW","P_WSE","P_SE")]); s<-colMeans(P)
  c(W=s[1],WW=s[2],WSE=s[3],SE=s[4], dual=s[2]+s[3], WSEofDual=s[3]/(s[2]+s[3])) }

leverage <- function(ext, label){
  base <- shr(BASELINE_THETA, ext)
  # gamma in [0.3,1.5] -> SE share
  gs <- sapply(c(0.3,1.5), function(g){th<-BASELINE_THETA;th$gamma<-g; shr(th,ext)["SE.P_SE"]})
  # phi in [0.2,1.0] -> WSE share and WSE-of-dual
  ps <- sapply(c(0.2,1.0), function(p){th<-BASELINE_THETA;th$phi<-p; shr(th,ext)["WSE.P_WSE"]})
  pd <- sapply(c(0.2,1.0), function(p){th<-BASELINE_THETA;th$phi<-p; shr(th,ext)["WSEofDual.P_WSE"]})
  # gamma_MH in [0,6] -> dual share
  ms <- sapply(c(0,6), function(g){th<-BASELINE_THETA;th$gamma_MH<-g; shr(th,ext)["dual.P_WW"]})
  cat(sprintf("\n--- %s ---\n", label))
  cat(sprintf("baseline shares: W=%.3f WW=%.3f WSE=%.3f SE=%.3f (dual=%.3f)\n",
              base[1],base[2],base[3],base[4],base[5]))
  cat(sprintf("LEVERAGE (share range as the parameter spans its range):\n"))
  cat(sprintf("  gamma   [0.3->1.5] : SE  share %.3f -> %.3f   (|span|=%.3f)\n", gs[1],gs[2],abs(diff(gs))))
  cat(sprintf("  phi     [0.2->1.0] : WSE share %.3f -> %.3f   (|span|=%.3f) ; WSE/dual %.3f -> %.3f\n",
              ps[1],ps[2],abs(diff(ps)), pd[1],pd[2]))
  cat(sprintf("  gammaMH [0  ->6  ] : dual share %.3f -> %.3f  (|span|=%.3f)\n", ms[1],ms[2],abs(diff(ms))))
  invisible(c(g=abs(diff(gs)), p=abs(diff(ps)), m=abs(diff(ms))))
}

cat("==== Preference leverage under different (sigma, a) calibrations ====\n")
cat("(a FOC-calibrated to observed median hours; '5x a' = deliberately inflated)\n")
leverage(ext_cal(0.7, 1), "sigma=0.7, a=FOC")
leverage(ext_cal(0.7, 5), "sigma=0.7, a=5x  (inflated)")
leverage(ext_cal(0.9, 1), "sigma=0.9, a=FOC")
leverage(ext_cal(0.9, 5), "sigma=0.9, a=5x  (inflated)")
# implied median optimal W hours under each, as a calibration sanity check
hopt <- function(ext){ w<-w1med; (w^(1-ext$sigma)/ext$a)^(1/(ext$eta_w_1+ext$sigma)) }
cat(sprintf("\nmedian W optimal hours (target observed=%.0f): sigma0.7 FOC=%.0f, 5x=%.0f ; sigma0.9 FOC=%.0f, 5x=%.0f\n",
            hobs, hopt(ext_cal(0.7,1)), hopt(ext_cal(0.7,5)), hopt(ext_cal(0.9,1)), hopt(ext_cal(0.9,5))))
cat("\n[11] done.\n")

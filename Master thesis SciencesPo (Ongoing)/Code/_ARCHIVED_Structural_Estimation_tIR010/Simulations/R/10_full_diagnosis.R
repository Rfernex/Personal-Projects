# ============================================================================
#  4-STATE SANDBOX :: 10_full_diagnosis.R  — the full proposed stack, and a
#  definitive test of whether gamma_MH must be re-specified.
#
#  Built on a SYNTHETIC economy with KNOWN true abilities (w1, w2, a^SE), so we
#  can separate genuine model behaviour from imputation artefacts.
#  A. choice-consistent imputation of BOTH w2 and a^SE
#  B. sigma sweep in [0.5,1] (Chetty), a recalibrated by the W-FOC each time
#  C. homogeneous U intercept u_bar, calibrated to a target non-employment share
#  D. logit scale lambda (unobserved heterogeneity / coexistence)
#  E. VERDICT on gamma_MH: its authority over the dual share in the full stack
#  F. full-stack target match
#  Run:  Rscript 10_full_diagnosis.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))
set.seed(1010)

w1med <- as.numeric(.calib$w_1_P50); hobs <- as.numeric(.calib$h_med_P50)
# custom ext for a given sigma: eta_w1 = 1/0.33 - sigma; a re-pinned by the W-FOC
ext_sigma <- function(sig){ e<-EXT; e$sigma<-sig; e$eta_w_1<-1/0.33 - sig
  e$a <- w1med^(1-sig)/hobs^(sig+e$eta_w_1); e }
EXT09 <- ext_sigma(0.90)   # working ext for most of the diagnosis

# 5-state logit with homogeneous U intercept u_bar and scale lambda
shares5 <- function(V, uU=-Inf, lambda=1, w=NULL){
  M <- cbind(V$V_W, V$V_WW, V$V_WSE, V$V_SE, rep(uU, nrow(V)))/lambda
  M[!is.finite(M) & M!=-Inf] <- -1e9
  vmax <- apply(M,1,max); P <- exp(M-vmax); P <- P/rowSums(P)
  if (is.null(w)) w <- rep(1,nrow(P))
  setNames(c(weighted.mean(P[,1],w),weighted.mean(P[,2],w),weighted.mean(P[,3],w),
             weighted.mean(P[,4],w),weighted.mean(P[,5],w)), c("W","WW","WSE","SE","U"))
}
# calibrate u_bar to hit a target U share (bisection)
calib_uU <- function(V, lambda, targetU, w=NULL){
  f <- function(u) shares5(V,u,lambda,w)["U"] - targetU
  lo<- -200; hi<- max(c(V$V_W,V$V_WW,V$V_WSE,V$V_SE),na.rm=TRUE)+50
  for(k in 1:60){ mid<-(lo+hi)/2; if(f(mid)>0) hi<-mid else lo<-mid }; (lo+hi)/2
}
Vof <- function(theta, wk, ext=EXT09){ o<-solve_inner(theta,wk,ext)$out
  data.frame(V_W=o$V_W,V_WW=o$V_WW,V_WSE=o$V_WSE,V_SE=o$V_SE,
             dom=max.col(as.matrix(o[,c("V_W","V_WW","V_WSE","V_SE")]),"first")) }

# ---- synthetic economy with TRUE abilities ---------------------------------
N<-8000
Cor <- matrix(c(1,0.30,0.20, 0.30,1,0.25, 0.20,0.25,1),3,3); L<-chol(Cor)
Z <- matrix(rnorm(3*N),N,3) %*% L
logw1 <- log(w1med) + 0.45*Z[,1]
logw2 <- log(2.5)   + 0.60*Z[,2]     # TRUE second-wage opportunity (low for most)
logaSE<- 2.0        + 0.85*Z[,3]
con   <- rbinom(N,1,0.4)
mkw <- function(lw1,lw2,laSE) make_workers(w1=exp(lw1), mu_y=exp(laSE+0.5*S2Y), w2=exp(lw2), constrained=con)
TH <- BASELINE_THETA

cat("================ A. choice-consistent imputation of w2 AND a^SE ================\n")
Vtrue <- Vof(TH, mkw(logw1,logw2,logaSE)); strue <- shares5(Vtrue)
cat(sprintf("TRUE economy shares (sigma=0.9, no U): W=%.3f WW=%.3f WSE=%.3f SE=%.3f\n",
            strue["W"],strue["WW"],strue["WSE"],strue["SE"]))
wage_side <- Vtrue$dom==1                      # workers who truly choose W
cat(sprintf("  true wage-only workers: %.0f%%\n", 100*mean(wage_side)))
# NAIVE imputation: for wage-only workers, replace w2 & a^SE by SELECTION-inflated
# draws (w2 ~ the WW-workers' high mean; a^SE ~ entrepreneurs' high mean).
lw2_naive  <- logw2;  laSE_naive <- logaSE
lw2_naive[wage_side]  <- log(6)  + 0.5*rnorm(sum(wage_side))   # WW-selected secondary wage
laSE_naive[wage_side] <- 2.5     + 0.6*rnorm(sum(wage_side))   # SE-selected entre ability
snaive <- shares5(Vof(TH, mkw(logw1,lw2_naive,laSE_naive)))
# CHOICE-CONSISTENT: accept-reject draws so the imputed worker still chooses W
lw2_cc<-logw2; laSE_cc<-logaSE; todo<-which(wage_side)
for(r in 1:40){ if(!length(todo))break
  cand2 <- log(6)+0.5*rnorm(length(todo)); candS <- 2.5+0.6*rnorm(length(todo))
  dom <- Vof(TH, mkw(logw1[todo],cand2,candS))$dom
  ok <- dom==1; lw2_cc[todo[ok]]<-cand2[ok]; laSE_cc[todo[ok]]<-candS[ok]; todo<-todo[!ok] }
lw2_cc[todo]<-log(1.2); laSE_cc[todo]<-1.2     # rare leftovers: low
scc <- shares5(Vof(TH, mkw(logw1,lw2_cc,laSE_cc)))
cat(sprintf("NAIVE imputation  : W=%.3f WW=%.3f WSE=%.3f SE=%.3f   <- WW & SE flood, W collapses\n",
            snaive["W"],snaive["WW"],snaive["WSE"],snaive["SE"]))
cat(sprintf("CHOICE-CONSISTENT : W=%.3f WW=%.3f WSE=%.3f SE=%.3f   <- recovers the truth\n",
            scc["W"],scc["WW"],scc["WSE"],scc["SE"]))
cat("-> the WW and SE floods are largely an IMPUTATION artefact; conditioning on the observed choice removes it.\n")

# Use the choice-consistent (truth-like) economy from here on.
WKc <- mkw(logw1,lw2_cc,laSE_cc)

cat("\n================ B. sigma sweep [0.5,1] on the corrected economy ================\n")
B <- do.call(rbind, lapply(c(0.5,0.6,0.7,0.8,0.9,1.0-1e-3), function(sg){
  s <- shares5(Vof(TH, WKc, ext_sigma(sg))); data.frame(sigma=round(sg,2),
    W=round(s["W"],3),WW=round(s["WW"],3),WSE=round(s["WSE"],3),SE=round(s["SE"],3)) }))
print(B, row.names=FALSE)

cat("\n================ C+D. add U intercept and logit scale lambda ================\n")
targetU <- 0.085
CD <- do.call(rbind, lapply(c(1,2,4,8), function(lam){
  V <- Vof(TH, WKc, EXT09); u <- calib_uU(V, lam, targetU)
  s <- shares5(V, u, lam); data.frame(lambda=lam, u_bar=round(u,1),
    W=round(s["W"],3),WW=round(s["WW"],3),WSE=round(s["WSE"],3),SE=round(s["SE"],3),U=round(s["U"],3)) }))
cat(sprintf("(sigma=0.9, U calibrated to %.1f%%)\n", 100*targetU)); print(CD, row.names=FALSE)

cat("\n================ E. VERDICT: gamma_MH's authority over the dual share ================\n")
# full stack: sigma=0.9, U on (calibrated), lambda=2. Sweep gamma_MH in [0,1].
lam<-2
E <- do.call(rbind, lapply(seq(0,1,by=0.2), function(g){
  th<-TH; th$gamma_MH<-g; V<-Vof(th, WKc, EXT09); u<-calib_uU(V,lam,targetU); s<-shares5(V,u,lam)
  data.frame(gamma_MH=g, dual=round(s["WW"]+s["WSE"],4), WW=round(s["WW"],4), WSE=round(s["WSE"],4),
             WSE_share_of_dual=round(s["WSE"]/(s["WW"]+s["WSE"]),3)) }))
print(E, row.names=FALSE)
rng <- range(E$dual); cat(sprintf("\n-> over its WHOLE feasible range gamma_MH moves the dual share within [%.4f, %.4f] (span=%.4f).\n",
            rng[1], rng[2], diff(rng)))
cat(sprintf("   data dual share to hit ~0.026. gamma_MH %s reach it.\n",
            if(rng[1]<=0.026 & 0.026<=rng[2]) "CAN" else "CANNOT"))

cat("\n================ F. full-stack target match (search) ================\n")
TGT <- c(W=0.80, WW=0.025, WSE=0.005, SE=0.085, U=0.085)
rand_th <- function() list(gamma=runif(1,.2,1.2), gamma_MH=runif(1,0,1), phi=runif(1,.1,1),
  eta_w_2=runif(1,.5,3.5), eta_se=runif(1,1,3.5), S_L=runif(1,0,400), S_H=runif(1,200,600),
  tau=runif(1,0,1), delta_SE=0)
NS<-120; best<-NULL; bd<-Inf
for(i in 1:NS){ sg<-runif(1,0.5,1.0); lam<-runif(1,1,5); th<-rand_th()
  V<-tryCatch(Vof(th, WKc, ext_sigma(sg)), error=function(e) NULL); if(is.null(V)) next
  u<-calib_uU(V,lam,TGT["U"]); s<-shares5(V,u,lam)
  d<-sqrt(sum((s[c("W","WW","WSE","SE")]-TGT[c("W","WW","WSE","SE")])^2))
  if(is.finite(d)&&d<bd){bd<-d; best<-list(sigma=sg,lambda=lam,u=u,th=th,sh=s,d=d)} }
cat(sprintf("target: W=%.3f WW=%.3f WSE=%.3f SE=%.3f U=%.3f\n", TGT["W"],TGT["WW"],TGT["WSE"],TGT["SE"],TGT["U"]))
cat(sprintf("BEST  : W=%.3f WW=%.3f WSE=%.3f SE=%.3f U=%.3f   (L2=%.3f)\n",
            best$sh["W"],best$sh["WW"],best$sh["WSE"],best$sh["SE"],best$sh["U"], best$d))
cat(sprintf("  sigma=%.2f lambda=%.2f u_bar=%.1f | gamma=%.2f gamma_MH=%.2f phi=%.2f eta_se=%.2f S_L=%.0f S_H=%.0f tau=%.2f\n",
            best$sigma,best$lambda,best$u,best$th$gamma,best$th$gamma_MH,best$th$phi,best$th$eta_se,best$th$S_L,best$th$S_H,best$th$tau))
# is gamma_MH identified at the optimum? perturb it, see if the fit degrades.
Vb<-Vof(best$th, WKc, ext_sigma(best$sigma))
sens <- sapply(c(0,0.5,1), function(g){ th<-best$th; th$gamma_MH<-g
  V<-Vof(th, WKc, ext_sigma(best$sigma)); u<-calib_uU(V,best$lambda,TGT["U"]); s<-shares5(V,u,best$lambda)
  sqrt(sum((s[c("W","WW","WSE","SE")]-TGT[c("W","WW","WSE","SE")])^2)) })
cat(sprintf("  objective at gamma_MH = 0 / 0.5 / 1 (others at best): %.3f / %.3f / %.3f  -> gamma_MH %s identified\n",
            sens[1],sens[2],sens[3], if(diff(range(sens))>0.01) "IS" else "is NOT (flat)"))
cat("\n[10] full diagnosis complete.\n")

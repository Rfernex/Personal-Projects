# ============================================================================
#  4-STATE SANDBOX :: 09_scale_sigma.R
#  Two experiments behind the modelling discussion:
#   (1) Point 2 — the reel substitute is NOT free: in a micro-favourable sector
#       (retail), more SE workers stay micro & bunch at the ceiling, so the SE
#       reform response is larger than in a micro-neutral sector.
#   (2) Point 4 — is the inertness of gamma/gamma_MH a SCALE problem? Raise sigma
#       (recalibrating a by the W-FOC each time) and test whether gamma_MH within
#       its own [0,1] bound starts to move the W/WW split. If it does, the current
#       arrangement is salvageable without re-specifying gamma_MH.
#  Run:  Rscript 09_scale_sigma.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))
set.seed(2026)

# ---- (1) reform response by sector (micro-neutral vs micro-favourable) ------
N <- 6000
w1b <- exp(rnorm(N, log(12.7), 0.45)); muyb <- exp(rnorm(N, log(14), 0.7))
w2b <- pmin(exp(rnorm(N, log(3), 0.5)), 2); conb <- rbinom(N, 1, 0.6)
reform_by_sector <- function(sector) {
  s0 <- solve_workers(BASELINE_THETA, make_workers(w1=w1b, mu_y=muyb, w2=w2b, constrained=conb, M=M0_DEFAULT, sector=sector))
  s1 <- solve_workers(BASELINE_THETA, make_workers(w1=w1b, mu_y=muyb, w2=w2b, constrained=conb, M=M1_DEFAULT, sector=sector))
  se0 <- s0$dom_state=="SE"; micro <- se0 & s0$regime_model_SE=="micro"
  data.frame(sector=sector,
             rho_m = round(rho_from_sector(SECTORS[[sector]]$c_cost, SECTORS[[sector]]$a_s, SECTORS[[sector]]$kappa_m)$rho_m,3),
             rho_r = round(rho_from_sector(SECTORS[[sector]]$c_cost, SECTORS[[sector]]$a_s, SECTORS[[sector]]$kappa_m)$rho_r,3),
             pct_micro = round(100*mean(s0$regime_model_SE[se0]=="micro")),
             pct_bunch_of_SE = round(100*mean(se0 & s0$h_se_in_SE>=0.98*s0$bar_m)/mean(se0)),
             SE_pre=round(agg_shares(s0)["SE"],3), SE_post=round(agg_shares(s1)["SE"],3),
             dSE=round(agg_shares(s1)["SE"]-agg_shares(s0)["SE"],4),
             dWSE=round(agg_shares(s1)["WSE"]-agg_shares(s0)["WSE"],4))
}
cat("================ (1) reform response by sector (Point 2) ================\n")
r1 <- rbind(reform_by_sector("services_BIC"), reform_by_sector("retail_BIC"), reform_by_sector("liberal_BNC"))
print(r1, row.names=FALSE)
cat("-> where micro genuinely dominates reel (retail: rho_m>>rho_r), more SE workers stay micro & bunch,\n   so the ceiling binds and the SE reform response is larger. The reel option is NOT a free substitute.\n")

# ---- (2) does raising sigma make gamma_MH matter within [0,1]? (Point 4) ----
# recalibrate a by the unconstrained-W FOC so the median worker's optimal hours
# stay at the observed median, for each sigma: a(sigma)=w1^(1-sigma)/h*^(sigma+eta_w1).
w1med <- as.numeric(.calib$w_1_P50); hobs <- as.numeric(.calib$h_med_P50)
ext_sigma <- function(sig) { e <- EXT; e$sigma <- sig; e$eta_w_1 <- 3.03 - sig
  e$a <- w1med^(1-sig) / hobs^(sig + e$eta_w_1); e }
# population where W could plausibly survive (moderate w2, mix of constrained)
P_w1 <- exp(rnorm(N, log(12.7), 0.45)); P_w2 <- exp(rnorm(N, log(6), 0.55))
P_muy<- exp(rnorm(N, log(8), 0.6));     P_con<- rbinom(N, 1, 0.4)
pop <- make_workers(w1=P_w1, mu_y=P_muy, w2=P_w2, constrained=P_con)
solve_ext <- function(theta, workers, ext) {  # like solve_workers but custom ext
  o <- solve_inner(theta, workers, ext)$out
  P <- as.matrix(o[,c("P_W","P_WW","P_WSE","P_SE")])
  c(W=mean(P[,1]), WW=mean(P[,2]), WSE=mean(P[,3]), SE=mean(P[,4]))
}
cat("\n========== (2) sigma x gamma_MH: can higher sigma revive gamma_MH? (Point 4) ==========\n")
grid <- expand.grid(sigma=c(0.70,0.80,0.90,0.95), gamma_MH=c(0,0.5,1.0))
res <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i){
  e <- ext_sigma(grid$sigma[i]); th <- BASELINE_THETA; th$gamma_MH <- grid$gamma_MH[i]
  sh <- solve_ext(th, pop, e)
  data.frame(sigma=grid$sigma[i], eta_w1=round(e$eta_w_1,2), a=signif(e$a,3),
             gamma_MH=grid$gamma_MH[i], W=round(sh["W"],3), WW=round(sh["WW"],3),
             WSE=round(sh["WSE"],3), SE=round(sh["SE"],3))
}))
print(res, row.names=FALSE)
# effect of gamma_MH 0->1 on the W share, at each sigma
cat("\nW-share gain from gamma_MH 0->1, by sigma (does the lever wake up?):\n")
for (sg in c(0.70,0.80,0.90,0.95)) {
  w0 <- res$W[res$sigma==sg & res$gamma_MH==0]; w1 <- res$W[res$sigma==sg & res$gamma_MH==1]
  cat(sprintf("  sigma=%.2f : W goes %.3f -> %.3f  (delta=%.3f)\n", sg, w0, w1, w1-w0))
}
cat("\n[09] done.\n")

# ============================================================================
#  4-STATE SANDBOX :: 07_diagnosis.R  — structural diagnosis of the mismatch
#  A. WW vs W: why gamma_MH (and the hours floor) cannot stop the WW flood, and
#     how large a FIXED dual-job cost (kappa_WW) would need to be to restore the
#     wage-only majority.  (the lever gamma_MH was meant to be)
#  B. SE reform decomposition: what fraction of SE workers are even on the
#     reform margin (micro & ceiling-bunching) -> why the SE share barely moves.
#  C. Parameter search on the REAL ability draws: can ANY theta reproduce the
#     data shares? does adding kappa_WW and an ability shift delta_SE help?
#  Run:  Rscript 07_diagnosis.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))
set.seed(2026)

# data target shares (from GMM moments: solo SE 0.084, dual 0.026, WSE=0.16*dual)
TARGET <- c(W = 0.890, WW = 0.022, WSE = 0.004, SE = 0.084)

# logit shares from a V matrix with an optional FIXED dual-job cost kappa_WW
shares_from_V <- function(VW, VWW, VWSE, VSE, kappa = 0, w = NULL, ids = NULL) {
  V <- cbind(VW, VWW - kappa, VWSE, VSE); V[!is.finite(V)] <- -1e9
  vmax <- apply(V, 1, max); P <- exp(V - vmax); P <- P / rowSums(P)
  if (!is.null(ids)) {
    d <- data.frame(ids, P_W=P[,1], P_WW=P[,2], P_WSE=P[,3], P_SE=P[,4]) |>
      dplyr::group_by(ids) |> dplyr::summarise(dplyr::across(dplyr::starts_with("P_"), mean), .groups="drop")
    wm <- w[match(d$ids, names(w))]
    return(c(W=weighted.mean(d$P_W,wm), WW=weighted.mean(d$P_WW,wm),
             WSE=weighted.mean(d$P_WSE,wm), SE=weighted.mean(d$P_SE,wm)))
  }
  if (is.null(w)) w <- rep(1, nrow(P))
  c(W=weighted.mean(P[,1],w), WW=weighted.mean(P[,2],w),
    WSE=weighted.mean(P[,3],w), SE=weighted.mean(P[,4],w))
}

# ---- synthetic population (same construction as 03) ------------------------
N <- 6000
P_w1  <- exp(rnorm(N, log(12.7), 0.45)); P_w2 <- exp(rnorm(N, log(7), 0.55))
P_muy <- exp(rnorm(N, log(9), 0.65));    P_con <- rbinom(N, 1, 0.40)
pop   <- make_workers(w1=P_w1, mu_y=P_muy, w2=P_w2, constrained=P_con)

cat("================ A. WW vs W ================\n")
# (i) gamma_MH: sweep WELL beyond its [0,1] bound; does it ever rescue W?
gA <- do.call(rbind, lapply(c(0,0.5,1,2,5,10,20,50), function(g){
  th <- BASELINE_THETA; th$gamma_MH <- g
  s <- solve_workers(th, pop); sh <- agg_shares(s)
  data.frame(gamma_MH=g, W=sh["W"], WW=sh["WW"], WSE=sh["WSE"], SE=sh["SE"])
}))
cat("gamma_MH sweep (W share should stay ~0 across its whole feasible range):\n"); print(gA, digits=3, row.names=FALSE)

# (ii) a FIXED dual-job utility cost kappa_WW (the lever gamma_MH was meant to be)
sbase <- solve_workers(BASELINE_THETA, pop)
gK <- do.call(rbind, lapply(seq(0, 8, by=0.5), function(k){
  sh <- shares_from_V(sbase$V_W, sbase$V_WW, sbase$V_WSE, sbase$V_SE, kappa=k)
  data.frame(kappa_WW=k, W=sh["W"], WW=sh["WW"], WSE=sh["WSE"], SE=sh["SE"])
}))
k_star <- gK$kappa_WW[which.min(abs(gK$W - 0.85))]
cat(sprintf("\nfixed dual-job cost kappa_WW that restores W~0.85: kappa_WW = %.1f utils\n", k_star))
print(gK, digits=3, row.names=FALSE)
# Lale's flow cost ~17%% of earnings, in utils, for the median worker:
cmed <- median(P_w1) * 1820; lale_utils <- 0.17 * cmed * cmed^(-SIGMA)
cat(sprintf("Lale-implied fixed cost (17%% of earnings x marginal utility) ~ %.1f utils\n", lale_utils))
gKlong <- tidyr::pivot_longer(gK, c(W,WW,WSE,SE), names_to="state", values_to="share") |>
  dplyr::mutate(state=factor(state, levels=c("W","WW","WSE","SE")))
ggsave(file.path(OUT_DIR,"diag_A_WW_fixed_cost.png"),
  ggplot(gKlong, aes(kappa_WW, share, colour=state)) + geom_line(linewidth=1.1) +
    geom_vline(xintercept=lale_utils, linetype="dashed", colour="grey40") +
    geom_hline(yintercept=0.85, linetype="dotted", colour="grey40") +
    scale_colour_manual(values=STATE4_COLORS) + scale_y_continuous(labels=scales::percent_format(1)) +
    labs(title="(A) A FIXED dual-job cost restores the wage-only majority; gamma_MH cannot",
         subtitle=sprintf("dashed = Lale-implied cost (~%.1f utils); dotted = data W share. gamma_MH (multiplying tiny hours-disutility) is ~1000x too weak.", lale_utils),
         x="fixed dual-job utility cost kappa_WW (subtracted from V_WW)", y="population share", colour="state") +
    theme_bw(base_size=11), width=9, height=4.8, dpi=140)
cat("[07A] -> diag_A_WW_fixed_cost.png\n")

cat("\n================ B. SE reform decomposition ================\n")
# population with entrepreneurship live (low second wage)
w1b<-exp(rnorm(N,log(12.7),0.45)); muyb<-exp(rnorm(N,log(14),0.7)); conb<-rbinom(N,1,0.6)
mkB <- function(M) make_workers(w1=w1b, mu_y=muyb, w2=pmin(exp(rnorm(N,log(3),0.5)),2), constrained=conb, M=M)
set.seed(99); s0 <- solve_workers(BASELINE_THETA, mkB(M0_DEFAULT))
set.seed(99); s1 <- solve_workers(BASELINE_THETA, mkB(M1_DEFAULT))
se0 <- s0$dom_state=="SE"
cat(sprintf("pre-reform SE workers: %d ; of those micro=%.0f%% reel=%.0f%%\n",
            sum(se0), 100*mean(s0$regime_model_SE[se0]=="micro"), 100*mean(s0$regime_model_SE[se0]=="reel")))
# ceiling-bunching among micro-SE: optimal hours within 2% of the cap bar_m
microSE <- se0 & s0$regime_model_SE=="micro"
bunch <- s0$h_se_in_SE[microSE] >= 0.98 * s0$bar_m[microSE]
cat(sprintf("micro-SE workers bunching at the ceiling (only these have dV^SE/dM>0): %.0f%% of micro-SE, %.1f%% of ALL SE\n",
            100*mean(bunch), 100*sum(microSE & c(s0$h_se_in_SE>=0.98*s0$bar_m))/sum(se0)))
cat(sprintf("aggregate SE share: pre=%.3f post=%.3f (delta=%.4f)  |  WSE: pre=%.3f post=%.3f (delta=%.4f)\n",
            agg_shares(s0)["SE"], agg_shares(s1)["SE"], agg_shares(s1)["SE"]-agg_shares(s0)["SE"],
            agg_shares(s0)["WSE"], agg_shares(s1)["WSE"], agg_shares(s1)["WSE"]-agg_shares(s0)["WSE"]))
cat("interpretation: pure-SE high earners use the UNCAPPED reel regime, so the micro ceiling barely binds them;\n")
cat("low earners are below the cap. Few SE workers bunch -> dV^SE/dM ~ 0 for most -> SE share is reform-insensitive.\n")

cat("\n================ C. parameter search on REAL draws ================\n")
panel <- arrow::read_parquet(file.path(DATA_DIR,"panel_pre_4state.parquet"))
draws <- arrow::read_parquet(file.path(DATA_DIR,"draws_4state_v2.parquet"))
wk <- panel |> dplyr::group_by(individual_id) |> dplyr::arrange(date,.by_group=TRUE) |>
  dplyr::summarise(extri=dplyr::first(extri), .groups="drop")
set.seed(11); ids <- sample(wk$individual_id, 5000)
datR <- draws |> dplyr::filter(individual_id %in% ids)
extri_map <- setNames(wk$extri[match(unique(datR$individual_id), wk$individual_id)], unique(datR$individual_id))

eval_theta <- function(p, kappa=0) {  # p = named theta list (incl delta_SE)
  o <- solve_inner(p, datR, EXT)$out
  shares_from_V(o$V_W, o$V_WW, o$V_WSE, o$V_SE, kappa=kappa, w=extri_map, ids=datR$individual_id)
}
dist <- function(sh) sqrt(sum((sh - TARGET)^2))
rand_theta <- function() list(gamma=runif(1,.2,2), gamma_MH=runif(1,0,1), phi=runif(1,.1,1),
  eta_w_2=runif(1,.5,3.5), eta_se=runif(1,.5,3.5), S_L=runif(1,0,400), S_H=runif(1,200,600),
  tau=runif(1,0,1), delta_SE=0)
NS <- 150
search <- function(use_kappa, use_delta) {
  best <- NULL; bd <- Inf
  for (i in seq_len(NS)) {
    th <- rand_theta()
    if (use_delta) th$delta_SE <- runif(1,-3,0.5)
    k <- if (use_kappa) runif(1,0,8) else 0
    sh <- tryCatch(eval_theta(th, k), error=function(e) rep(NA,4))
    d <- dist(sh); if (is.finite(d) && d < bd) { bd <- d; best <- list(theta=th, kappa=k, shares=sh, dist=d) }
  }
  best
}
cat(sprintf("target shares: W=%.3f WW=%.3f WSE=%.3f SE=%.3f\n", TARGET["W"],TARGET["WW"],TARGET["WSE"],TARGET["SE"]))
for (mode in list(c(F,F), c(T,F), c(T,T))) {
  b <- search(mode[1], mode[2])
  lbl <- paste0("theta only", if(mode[1])" + kappa_WW", if(mode[2])" + delta_SE")
  cat(sprintf("\n[%s]  best L2=%.3f\n  shares: W=%.3f WW=%.3f WSE=%.3f SE=%.3f\n",
              lbl, b$dist, b$shares["W"],b$shares["WW"],b$shares["WSE"],b$shares["SE"]))
  cat(sprintf("  theta: gamma=%.2f gMH=%.2f phi=%.2f eta_w2=%.2f eta_se=%.2f S_L=%.0f S_H=%.0f tau=%.2f delta_SE=%.2f kappa_WW=%.1f\n",
      b$theta$gamma,b$theta$gamma_MH,b$theta$phi,b$theta$eta_w_2,b$theta$eta_se,b$theta$S_L,b$theta$S_H,b$theta$tau,b$theta$delta_SE,b$kappa))
}
cat("\n[07] diagnosis complete.\n")

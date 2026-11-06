# ============================================================================
#  4-STATE SANDBOX :: 08_choice_consistent_imputation.R
#  A fix for the selection problem that stays TRUE TO THE MODEL.
#
#  The current pipeline imputes a^SE for a wage worker from a^W alone, via the
#  unconditional conditional law a^SE | a^W (the rho formula). That throws away
#  the most informative fact: the worker CHOSE a wage state over entrepreneurship,
#  which reveals a^SE is LOW. We show that imputing from the model-consistent
#  posterior — a^SE | (a^W, observed choice = wage) — restores the separation
#  that the naive imputation destroys, using nothing but the model itself.
#
#  Demonstration in a synthetic economy where we KNOW the truth.
#  Run:  Rscript 08_choice_consistent_imputation.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))
set.seed(808)

N <- 8000
muW<-log(12.7); sigW<-0.45; muSE<-2.1; sigSE<-0.85; rho<-0.30
zW<-rnorm(N); zSE<-rnorm(N)
logaW  <- muW  + sigW*zW
logaSE <- muSE + sigSE*(rho*zW + sqrt(1-rho^2)*zSE)         # TRUE entrepreneurial ability
con    <- rbinom(N,1,0.5)
mk <- function(laSE) make_workers(w1=exp(logaW), mu_y=exp(laSE+0.5*S2Y), w2=1.2, constrained=con)

# truth: who actually chooses a wage state vs entrepreneurship
chosen   <- solve_workers(BASELINE_THETA, mk(logaSE))$dom_state
wage_side <- !(chosen %in% c("SE","WSE"))
cat(sprintf("[08] truth: wage-side=%.0f%% entre=%.0f%% ; mean TRUE log a^SE  wage=%.2f entre=%.2f\n",
            100*mean(wage_side), 100*mean(!wage_side), mean(logaSE[wage_side]), mean(logaSE[!wage_side])))

# ---- (1) NAIVE imputation: a^SE | a^W (ignores the choice) ------------------
imp_mean <- muSE + rho*(sigSE/sigW)*(logaW - muW)
naive <- imp_mean + sqrt(1-rho^2)*sigSE*rnorm(N)

# ---- (2) CHOICE-CONSISTENT imputation: a^SE | (a^W, chose wage) -------------
# accept-reject: draw a^SE|a^W, KEEP only draws under which the model's argmax is
# a wage state (consistent with the observed choice). Pure model logic, no data.
idxW <- which(wage_side); cc <- rep(NA_real_, N)
todo <- idxW
for (round in 1:40) {
  if (!length(todo)) break
  cand <- imp_mean[todo] + sqrt(1-rho^2)*sigSE*rnorm(length(todo))
  wcand <- make_workers(w1=exp(logaW[todo]), mu_y=exp(cand+0.5*S2Y), w2=1.2, constrained=con[todo])
  dom <- solve_workers(BASELINE_THETA, wcand)$dom_state
  ok <- !(dom %in% c("SE","WSE"))           # candidate consistent with choosing wage
  cc[todo[ok]] <- cand[ok]; todo <- todo[!ok]
}
cc[is.na(cc) & wage_side] <- imp_mean[is.na(cc) & wage_side] - sigSE   # rare leftovers: low value
cat(sprintf("[08] accept-reject left %d wage-workers unmatched (set to low a^SE)\n", length(todo)))
cat(sprintf("[08] mean log a^SE among wage-side workers:  TRUE=%.2f  NAIVE-imputed=%.2f  CHOICE-CONSISTENT=%.2f\n",
            mean(logaSE[wage_side]), mean(naive[wage_side]), mean(cc[wage_side])))
cat(sprintf("     (entrepreneurs' observed a^SE mean = %.2f ; good imputation keeps wage-side BELOW this)\n",
            mean(logaSE[!wage_side])))

# ---- figure: densities of a^SE for wage-side workers, three imputations -----
dens <- rbind(
  data.frame(logaSE=logaSE[wage_side],  grp="wage-side: TRUE"),
  data.frame(logaSE=naive[wage_side],   grp="wage-side: NAIVE imputation (a^SE | a^W)"),
  data.frame(logaSE=cc[wage_side],      grp="wage-side: CHOICE-CONSISTENT (a^SE | a^W, chose wage)"),
  data.frame(logaSE=logaSE[!wage_side], grp="entrepreneurs: observed"))
dens$grp <- factor(dens$grp, levels=c("wage-side: TRUE","wage-side: NAIVE imputation (a^SE | a^W)",
                                      "wage-side: CHOICE-CONSISTENT (a^SE | a^W, chose wage)","entrepreneurs: observed"))
g <- ggplot(dens, aes(logaSE, fill=grp)) + geom_density(alpha=0.5, colour=NA) +
  scale_fill_manual(values=c("wage-side: TRUE"="#4682B4",
                             "wage-side: NAIVE imputation (a^SE | a^W)"="#fdae6b",
                             "wage-side: CHOICE-CONSISTENT (a^SE | a^W, chose wage)"="#31a354",
                             "entrepreneurs: observed"="#d95f02")) +
  labs(title="A model-consistent imputation fixes the selection problem",
       subtitle="NAIVE imputation (orange) pushes wage-workers' a^SE up onto the entrepreneurs (red) -> inversion.\nConditioning on the observed CHOICE (green) keeps them low, matching the truth (blue). Same model, more information.",
       x="log entrepreneurial ability a^SE (wage-side workers)", y="density", fill=NULL) +
  theme_bw(base_size=11) + theme(legend.position="bottom", legend.direction="vertical")
ggsave(file.path(OUT_DIR,"diag_choice_consistent_imputation.png"), g, width=9.5, height=6, dpi=140)
cat("[08] -> diag_choice_consistent_imputation.png\n")

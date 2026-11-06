# ============================================================================
#  4-STATE SANDBOX :: 05_reform.R
#  The 2018 reform = raising the micro turnover ceiling M0 -> M1. On a synthetic
#  population, who switches, and how do aggregate shares move? Analogue of the
#  Julia reform-incidence plots (dP flows + pre/post shares).
#  Run:  Rscript 05_reform.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))

# Population where entrepreneurship is actually on the table: cap the second
# wage low so the reform margin (W/WSE/SE) is visible (otherwise WW absorbs all).
set.seed(303); N <- 6000
w1  <- exp(rnorm(N, log(12.7), 0.45))
muy <- exp(rnorm(N, log(14),  0.7))
w2  <- pmin(exp(rnorm(N, log(3), 0.5)), 2)     # low second-wage -> SE/WSE live
con <- rbinom(N, 1, 0.6)
mk  <- function(M) make_workers(w1=w1, mu_y=muy, w2=w2, constrained=con, M=M)

s0 <- solve_workers(BASELINE_THETA, mk(M0_DEFAULT))
s1 <- solve_workers(BASELINE_THETA, mk(M1_DEFAULT))
sh0 <- agg_shares(s0); sh1 <- agg_shares(s1)

cat(sprintf("[05] pre-reform  (M0=%d): W=%.3f WW=%.3f WSE=%.3f SE=%.3f\n", M0_DEFAULT, sh0["W"],sh0["WW"],sh0["WSE"],sh0["SE"]))
cat(sprintf("[05] post-reform (M1=%d): W=%.3f WW=%.3f WSE=%.3f SE=%.3f\n", M1_DEFAULT, sh1["W"],sh1["WW"],sh1["WSE"],sh1["SE"]))

# (1) pre/post aggregate shares
shdf <- rbind(data.frame(scenario=sprintf("pre (M=%d)",M0_DEFAULT),  state=names(sh0), share=as.numeric(sh0)),
              data.frame(scenario=sprintf("post (M=%d)",M1_DEFAULT), state=names(sh1), share=as.numeric(sh1))) |>
  mutate(state=factor(state, levels=c("W","WW","WSE","SE")),
         scenario=factor(scenario, levels=c(sprintf("pre (M=%d)",M0_DEFAULT), sprintf("post (M=%d)",M1_DEFAULT))))
g1 <- ggplot(shdf, aes(scenario, share, fill=state)) +
  geom_col() + scale_fill_manual(values=STATE4_COLORS) +
  scale_y_continuous(labels=scales::percent_format(1)) +
  labs(title="Reform: aggregate shares pre vs post", x=NULL, y="share", fill="state") +
  theme_bw(base_size=11)

# (2) probability flows: mean dP by state, and the dominant-state transition matrix
dP <- data.frame(state=c("W","WW","WSE","SE"),
                 dP=c(mean(s1$P_W-s0$P_W), mean(s1$P_WW-s0$P_WW),
                      mean(s1$P_WSE-s0$P_WSE), mean(s1$P_SE-s0$P_SE))) |>
  mutate(state=factor(state, levels=c("W","WW","WSE","SE")))
g2 <- ggplot(dP, aes(state, dP, fill=state)) + geom_col() +
  geom_hline(yintercept=0, colour="grey50") +
  scale_fill_manual(values=STATE4_COLORS, guide="none") +
  scale_y_continuous(labels=scales::percent_format(0.1)) +
  labs(title="Mean probability flow dP per state (post - pre)", x=NULL, y="mean dP") +
  theme_bw(base_size=11)

if (requireNamespace("patchwork", quietly=TRUE)) {
  ggsave(file.path(OUT_DIR,"reform_incidence.png"), patchwork::wrap_plots(g1,g2,ncol=2),
         width=11, height=4.6, dpi=140)
} else {
  ggsave(file.path(OUT_DIR,"reform_shares.png"), g1, width=6, height=4.6, dpi=140)
  ggsave(file.path(OUT_DIR,"reform_dP.png"),     g2, width=6, height=4.6, dpi=140)
}

# dominant-state transition counts (who moves where)
tr <- table(pre=s0$dom_state, post=s1$dom_state)
cat("[05] dominant-state transitions (rows=pre, cols=post):\n"); print(tr)
cat("[05] -> reform_incidence.png\n")

# ============================================================================
#  4-STATE SANDBOX :: 04_mechanisms.R
#  The four mechanisms that govern the model, each isolated on synthetic data:
#   (A) rare-but-lucrative: with WW off, P(SE) rises with mu_y and the tail
#       enters; with WW on, SE never appears (overwritten by the second wage).
#   (B) WW domination: sweep the secondary wage w2 -> sharp WW takeover ~w2=2.
#   (C) labour-disutility scale: disutility is a tiny % of consumption utility,
#       so adding hours/jobs is almost free -> the WW flood.
#   (D) logit determinism: the gap between best and 2nd-best V is tens of utils
#       (Gumbel scale = 1), so choice is effectively argmax, not probabilistic.
#  Run:  Rscript 04_mechanisms.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))

# ── (A) rare-but-lucrative: sweep mu_y, WW off vs WW on ──────────────────────
muy <- 10^seq(log10(2), log10(200), length.out = 80)
sweep_muy <- function(w2, constrained) {
  s <- solve_workers(BASELINE_THETA, make_workers(w1=12.7, mu_y=muy, w2=w2, constrained=constrained))
  data.frame(mu_y=muy, P_W=s$P_W, P_WW=s$P_WW, P_WSE=s$P_WSE, P_SE=s$P_SE,
             setting=sprintf("w2=%.0f, %s", w2, ifelse(constrained==1,"constrained","unconstrained")))
}
fA <- rbind(sweep_muy(1, 1L), sweep_muy(8, 0L)) |>
  pivot_longer(c(P_W,P_WW,P_WSE,P_SE), names_to="state", values_to="P") |>
  mutate(state=factor(sub("P_","",state), levels=c("W","WW","WSE","SE")))
gA <- ggplot(fA, aes(mu_y, P, colour=state)) + geom_line(linewidth=1.1) +
  facet_wrap(~setting) + scale_x_log10() + scale_colour_manual(values=STATE4_COLORS) +
  scale_y_continuous(labels=scales::percent_format(1)) +
  labs(title="(A) Rare-but-lucrative: does the entrepreneurial-ability tail enter?",
       subtitle="LEFT (second wage shut off): P(SE) rises with mu_y, the tail enters, micro->reel switch. RIGHT (realistic w2=8): WW eats everything.",
       x="mean hourly entrepreneurial revenue mu_y (log)", y="choice probability", colour="state") +
  theme_bw(base_size=11)
ggsave(file.path(OUT_DIR,"mech_A_rare_but_lucrative.png"), gA, width=10, height=4.8, dpi=140)
cat("[04A] -> mech_A_rare_but_lucrative.png\n")

# ── (B) WW domination: sweep w2 at a few mu_y levels ─────────────────────────
w2g <- seq(0.3, 20, length.out = 100)
fB <- do.call(rbind, lapply(c(8, 30, 90), function(my) {
  s <- solve_workers(BASELINE_THETA, make_workers(w1=12.7, mu_y=my, w2=w2g, constrained=0L))
  data.frame(w2=w2g, mu_y=sprintf("mu_y=%d", my), P_W=s$P_W, P_WW=s$P_WW, P_WSE=s$P_WSE, P_SE=s$P_SE)
})) |> pivot_longer(c(P_W,P_WW,P_WSE,P_SE), names_to="state", values_to="P") |>
  mutate(state=factor(sub("P_","",state), levels=c("W","WW","WSE","SE")))
gB <- ggplot(fB, aes(w2, P, colour=state)) + geom_line(linewidth=1.1) +
  facet_wrap(~mu_y) + scale_colour_manual(values=STATE4_COLORS) +
  geom_vline(xintercept=2, linetype="dotted", colour="grey40") +
  scale_y_continuous(labels=scales::percent_format(1)) +
  labs(title="(B) WW domination: the secondary wage governs the choice",
       subtitle="As soon as w2 exceeds ~2 euros/hr (dotted line), WW takes over regardless of entrepreneurial ability.",
       x="secondary wage w2 (euros/hr)", y="choice probability", colour="state") +
  theme_bw(base_size=11)
ggsave(file.path(OUT_DIR,"mech_B_WW_domination.png"), gB, width=10, height=4.2, dpi=140)
cat("[04B] -> mech_B_WW_domination.png\n")

# ── (C) labour-disutility scale: disutility as % of u(c) over hours ──────────
a<-EXT$a; ew1<-EXT$eta_w_1; om<-1-SIGMA; w1<-12.7
hh <- seq(200, 3848, length.out=200)
fC <- data.frame(h=hh,
                 pct = 100 * (a*hh^(1+ew1)/(1+ew1)) / ((w1*hh)^om/om))
gC <- ggplot(fC, aes(h, pct)) + geom_line(linewidth=1.1, colour="#d95f02") +
  labs(title="(C) Labour disutility is a small fraction of consumption utility",
       subtitle=sprintf("psi(h)/u(c) for a w1=%.1f worker. With a=%.2g, even at full time the disutility is a few %% of u(c):\nworking more (incl. a second job) is almost free -> the model piles everyone into WW.", w1, a),
       x="annual hours h", y="labour disutility as % of u(consumption)") +
  theme_bw(base_size=11)
ggsave(file.path(OUT_DIR,"mech_C_disutility_scale.png"), gC, width=8.5, height=4.5, dpi=140)
cat("[04C] -> mech_C_disutility_scale.png\n")

# ── (D) logit determinism: gap between best and 2nd-best V across a population ─
set.seed(7)
N<-4000
pop <- make_workers(w1=exp(rnorm(N, log(12.7), 0.45)),
                    mu_y=exp(rnorm(N, log(9), 0.6)),
                    w2=exp(rnorm(N, log(7), 0.5)),
                    constrained=rbinom(N,1,0.4))
sp <- solve_workers(BASELINE_THETA, pop)
Vm <- as.matrix(sp[,c("V_W","V_WW","V_WSE","V_SE")]); Vm[!is.finite(Vm)] <- -1e9
gap <- apply(Vm, 1, function(v){ vs<-sort(v, decreasing=TRUE); vs[1]-vs[2] })
fD <- data.frame(gap=pmin(gap, 60))
gD <- ggplot(fD, aes(gap)) + geom_histogram(bins=50, fill="#7570b3", colour="white") +
  geom_vline(xintercept=2, linetype="dashed") +
  labs(title="(D) The logit is effectively deterministic",
       subtitle="Distribution of (best V - 2nd-best V) across a synthetic population, in utils. The Gumbel scale is 1,\nso a gap >> a few utils means P(winner) ~ 1. Dashed line = 2 utils. Choice is argmax, not a smooth mixture.",
       x="best minus second-best indirect utility (utils, capped at 60)", y="workers") +
  theme_bw(base_size=11)
ggsave(file.path(OUT_DIR,"mech_D_logit_determinism.png"), gD, width=8.5, height=4.5, dpi=140)
cat(sprintf("[04D] median V-gap = %.1f utils (logit scale = 1) -> %.0f%% of workers have gap>5\n",
            median(gap), 100*mean(gap>5)))
cat("[04D] -> mech_D_logit_determinism.png\n")

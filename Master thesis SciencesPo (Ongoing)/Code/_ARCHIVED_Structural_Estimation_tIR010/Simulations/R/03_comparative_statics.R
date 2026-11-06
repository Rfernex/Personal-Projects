# ============================================================================
#  4-STATE SANDBOX :: 03_comparative_statics.R
#  Aggregate predicted shares of a SYNTHETIC population as each lever is swept
#  one at a time (all else at baseline). Analogue of the Julia comparative-
#  statics figures, at the population level.
#  Run:  Rscript 03_comparative_statics.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))

# A synthetic population (controllable, no confidential data). Rough calibration:
# w1 ~ median 12.7; w2 present for most; mu_y dispersed; ~40% constrained.
set.seed(2026)
N <- 6000
POP_w1  <- exp(rnorm(N, log(12.7), 0.45))
POP_w2  <- exp(rnorm(N, log(7),    0.55))
POP_muy <- exp(rnorm(N, log(9),    0.65))
POP_con <- rbinom(N, 1, 0.40)
base_pop <- function(M = M0_DEFAULT)
  make_workers(w1=POP_w1, mu_y=POP_muy, w2=POP_w2, constrained=POP_con, M=M)

sweep <- function(name, label, grid, kind=c("theta","M","w2cap")) {
  kind <- match.arg(kind)
  do.call(rbind, lapply(grid, function(v){
    th <- BASELINE_THETA; pop <- base_pop()
    if (kind=="theta") th[[name]] <- v
    if (kind=="M")     pop <- base_pop(M=v)
    if (kind=="w2cap") { pop <- make_workers(w1=POP_w1, mu_y=POP_muy,
                                             w2=pmin(POP_w2, v), constrained=POP_con) } # cap secondary wage
    sh <- agg_shares(solve_workers(th, pop))
    data.frame(param=label, value=v, W=sh["W"], WW=sh["WW"], WSE=sh["WSE"], SE=sh["SE"])
  }))
}
cat("[03] sweeping levers on a synthetic population (N=6000)...\n")
cs <- rbind(
  sweep("gamma",   "gamma",          seq(0.2,2.0,length.out=10), "theta"),
  sweep("S_L",     "S_L",            seq(0,400,length.out=10),   "theta"),
  sweep("S_H",     "S_H",            seq(200,600,length.out=10), "theta"),
  sweep("tau",     "tau",            seq(0,1,length.out=10),     "theta"),
  sweep("delta_SE","delta_SE",       seq(-2,0.5,length.out=10),  "theta"),
  sweep("M",       "M (reform)",     c(20000,33200,50000,70000,100000,150000,200000), "M"),
  sweep("w2cap",   "secondary-wage cap", seq(0.5,12,length.out=10), "w2cap"))

f <- cs |> pivot_longer(c(W,WW,WSE,SE), names_to="state", values_to="share") |>
  mutate(state=factor(state, levels=c("W","WW","WSE","SE")))
g <- ggplot(f, aes(value, share, colour=state)) + geom_line(linewidth=1) +
  facet_wrap(~param, scales="free_x", ncol=3) +
  scale_colour_manual(values=STATE4_COLORS) +
  scale_y_continuous(labels=scales::percent_format(1)) +
  labs(title="Comparative statics of aggregate predicted shares (synthetic population)",
       subtitle="Each panel sweeps one lever, all else at baseline. The 'secondary-wage cap' panel shows that capping w2 is what frees SE/WSE.",
       x="parameter value", y="population share", colour="state") +
  theme_bw(base_size=11)
ggsave(file.path(OUT_DIR,"comparative_statics.png"), g, width=11, height=8, dpi=135)
cat("[03] -> comparative_statics.png\n")
cat(sprintf("[03] baseline population shares: W=%.2f WW=%.2f WSE=%.3f SE=%.3f\n",
            agg_shares(solve_workers(BASELINE_THETA, base_pop()))["W"],
            agg_shares(solve_workers(BASELINE_THETA, base_pop()))["WW"],
            agg_shares(solve_workers(BASELINE_THETA, base_pop()))["WSE"],
            agg_shares(solve_workers(BASELINE_THETA, base_pop()))["SE"]))

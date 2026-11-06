# ============================================================================
#  4-STATE SANDBOX :: 01_worker_types.R
#  Named synthetic archetypes (current-model units) + full anatomy: indirect
#  utilities V_j, choice probabilities P_j, optimal hours and regime per type.
#  Analogue of the Julia worker-type table + baseline_shares panel.
#  Run:  Rscript 01_worker_types.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))

# Archetypes spanning the characteristic space. w1,w2,mu_y in euros/hr.
# (chosen to land in different states given the mechanics: w2 & constrained
#  drive the wage-vs-WW margin, mu_y drives entrepreneurship.)
ARCHETYPES <- dplyr::bind_rows(
  data.frame(lab="A.WageOnly",     w1=22, mu_y=5,   w2=2,  constrained=1L),
  data.frame(lab="B.Moonlighter",  w1=14, mu_y=5,   w2=16, constrained=0L),
  data.frame(lab="C.HybridEntre",  w1=20, mu_y=28,  w2=1.5,constrained=1L),
  data.frame(lab="D.SoloMicro",    w1=11, mu_y=22,  w2=1,  constrained=1L),
  data.frame(lab="E.HighAbilSE",   w1=15, mu_y=95,  w2=2,  constrained=1L),
  data.frame(lab="F.TopEarner",    w1=60, mu_y=20,  w2=10, constrained=0L))

wk <- make_workers(w1=ARCHETYPES$w1, mu_y=ARCHETYPES$mu_y, w2=ARCHETYPES$w2,
                   constrained=ARCHETYPES$constrained, label=ARCHETYPES$lab)
s  <- solve_workers(BASELINE_THETA, wk)
s$lab <- ARCHETYPES$lab

cat("\n[01] archetype anatomy at baseline theta:\n")
show <- s |> transmute(lab, w1=round(exp(log_aW),1), w2=round(exp(log_aW2),1),
                       mu_y=round(mu_y,1), constrained,
                       V_W=round(V_W,1), V_WW=round(V_WW,1), V_WSE=round(V_WSE,1), V_SE=round(V_SE,1),
                       P_W=round(P_W,2), P_WW=round(P_WW,2), P_WSE=round(P_WSE,2), P_SE=round(P_SE,2),
                       chosen=as.character(dom_state), regime=ifelse(dom_state=="SE", regime_model_SE,
                                                       ifelse(dom_state=="WSE", regime_model_WSE, "-")))
print(show, row.names = FALSE)

# ── Figure: indirect utilities (top) and choice probabilities (bottom) per type
Vlong <- s |> select(lab, V_W, V_WW, V_WSE, V_SE) |>
  pivot_longer(-lab, names_to="state", values_to="V") |>
  mutate(state=factor(sub("V_","",state), levels=c("W","WW","WSE","SE")),
         V=ifelse(is.finite(V), V, NA))
Plong <- s |> select(lab, P_W, P_WW, P_WSE, P_SE) |>
  pivot_longer(-lab, names_to="state", values_to="P") |>
  mutate(state=factor(sub("P_","",state), levels=c("W","WW","WSE","SE")))

gV <- ggplot(Vlong, aes(lab, V, fill=state)) +
  geom_col(position="dodge") +
  scale_fill_manual(values=STATE4_COLORS) +
  labs(title="A. Indirect utility V_j by archetype", x=NULL, y="V (utils)", fill="state") +
  theme_bw(base_size=11) + theme(axis.text.x=element_text(angle=20, hjust=1))
gP <- ggplot(Plong, aes(lab, P, fill=state)) +
  geom_col(position="stack") +
  scale_fill_manual(values=STATE4_COLORS) +
  scale_y_continuous(labels=scales::percent_format(1)) +
  labs(title="B. Choice probabilities P_j (note: near-deterministic — the winner takes ~all)",
       x=NULL, y="probability", fill="state") +
  theme_bw(base_size=11) + theme(axis.text.x=element_text(angle=20, hjust=1))
if (requireNamespace("patchwork", quietly=TRUE)) {
  ggsave(file.path(OUT_DIR,"archetypes_anatomy.png"), patchwork::wrap_plots(gV,gP,ncol=1),
         width=8.5, height=8, dpi=140)
} else {
  ggsave(file.path(OUT_DIR,"archetypes_V.png"), gV, width=8.5, height=4.2, dpi=140)
  ggsave(file.path(OUT_DIR,"archetypes_P.png"), gP, width=8.5, height=4.2, dpi=140)
}
cat("[01] -> archetypes_anatomy.png\n")

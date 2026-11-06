# ============================================================================
#  4-STATE SANDBOX :: 06_sorting_and_imputation.R
#  THE diagnosis, in a controlled synthetic setting:
#   (1) When entrepreneurial ability a^SE has genuine cross-sectional SIGNAL,
#       the model sorts CORRECTLY — high a^SE workers choose SE, the tail
#       enters, "rare but lucrative" emerges.
#   (2) The estimation pipeline never sees a^SE for non-entrepreneurs; it
#       IMPUTES it from a^W via the conditional (rho) formula. We reproduce that
#       imputation and show it COLLAPSES the signal: imputed a^SE for wage-
#       choosers overlaps the entrepreneurs' a^SE, so a model re-sorting on
#       assigned abilities can no longer recover who is really an entrepreneur.
#  This is the synthetic analogue of the real-data inversion (observed-SE
#  P(SE) ~ 0, observed-W P(SE) ~ 0.31).
#  Run:  Rscript 06_sorting_and_imputation.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))

set.seed(606)
N <- 8000
muW <- log(12.7); sigW <- 0.45          # wage ability
muSE <- 2.1;      sigSE <- 0.85         # entrepreneurial ability (more dispersed)
rho  <- 0.30                            # true correlation of the two abilities

# TRUE bivariate-normal log abilities
zW  <- rnorm(N); zSE <- rnorm(N)
logaW  <- muW  + sigW  * zW
logaSE <- muSE + sigSE * (rho * zW + sqrt(1 - rho^2) * zSE)

# Put entrepreneurship on the table: low second wage, half constrained.
mk <- function(laSE) make_workers(w1 = exp(logaW), mu_y = exp(laSE + 0.5 * S2Y),
                                  w2 = 1.2, constrained = rbinom(N, 1, 0.5))
s_true <- solve_workers(BASELINE_THETA, mk(logaSE))
chosen <- s_true$dom_state

cat(sprintf("[06] TRUE sorting: shares W=%.2f WW=%.2f WSE=%.2f SE=%.2f\n",
            mean(chosen=="W"), mean(chosen=="WW"), mean(chosen=="WSE"), mean(chosen=="SE")))
wage_side <- !(chosen %in% c("SE","WSE"))   # W or WW: did NOT choose entrepreneurship
cat(sprintf("[06] mean TRUE log a^SE: wage-choosers=%.2f  entrepreneurs=%.2f  (entrepreneurs really do have higher a^SE)\n",
            mean(logaSE[wage_side]), mean(logaSE[!wage_side])))

# ── (1) correct sorting: scatter + P(SE) vs true a^SE ───────────────────────
df1 <- data.frame(logaW, logaSE, chosen, P_entre = s_true$P_SE + s_true$P_WSE)
gP1 <- ggplot(df1, aes(logaW, logaSE, colour=chosen)) +
  geom_point(alpha=0.35, size=0.6) + scale_colour_manual(values=STATE4_COLORS) +
  labs(title="(1A) TRUE sorting in ability space",
       subtitle="With real a^SE signal, entrepreneurs (red=SE, green=WSE) sit HIGH on a^SE: clean comparative advantage.",
       x="log wage ability a^W", y="log entrepreneurial ability a^SE", colour="chosen") +
  theme_bw(base_size=11)
gP2 <- ggplot(df1, aes(logaSE, P_entre)) +
  geom_point(alpha=0.2, size=0.5, colour="#d95f02") +
  geom_smooth(se=FALSE, method="loess", span=0.5, colour="black", linewidth=1) +
  scale_y_continuous(labels=scales::percent_format(1)) +
  labs(title="(1B) P(entrepreneurship = SE or WSE) rises with TRUE a^SE",
       subtitle="the entrepreneurial-ability tail enters (pure-SE alone dips at the very top as those workers prefer hybrid WSE)",
       x="log entrepreneurial ability a^SE", y="model P(SE or WSE)") +
  theme_bw(base_size=11)

# ── (2) imputation collapses the signal ─────────────────────────────────────
# Pipeline observes a^SE only for entrepreneurs (SE/WSE). For wage-choosers it
# imputes a^SE | a^W via the conditional formula used in step 5.
is_entre <- chosen %in% c("SE","WSE")
logaSE_imp <- logaSE
imp_mean <- muSE + rho * (sigSE / sigW) * (logaW - muW)
logaSE_imp[!is_entre] <- imp_mean[!is_entre] + sqrt(1 - rho^2) * sigSE * rnorm(sum(!is_entre))

cat(sprintf("[06] mean IMPUTED log a^SE for wage-choosers = %.2f  vs entrepreneurs' observed = %.2f\n",
            mean(logaSE_imp[wage_side]), mean(logaSE[is_entre])))
cat("[06]   -> after imputation the wage-choosers are ASSIGNED an a^SE almost as high as the\n")
cat("[06]      real entrepreneurs': the signal that separated them in truth is gone.\n")

dens <- rbind(
  data.frame(logaSE = logaSE[wage_side],           grp = "wage-choosers: TRUE a^SE"),
  data.frame(logaSE = logaSE_imp[wage_side],       grp = "wage-choosers: IMPUTED a^SE"),
  data.frame(logaSE = logaSE[is_entre],            grp = "entrepreneurs: observed a^SE"))
gD <- ggplot(dens, aes(logaSE, fill=grp)) + geom_density(alpha=0.45, colour=NA) +
  scale_fill_manual(values=c("wage-choosers: TRUE a^SE"="#4682B4",
                             "wage-choosers: IMPUTED a^SE"="#9ecae1",
                             "entrepreneurs: observed a^SE"="#d95f02")) +
  labs(title="(2) The imputation destroys the entrepreneurial-ability signal",
       subtitle="In TRUTH wage-choosers have low a^SE (blue) vs entrepreneurs (orange). After imputing a^SE from a^W\n(light blue), wage-choosers are handed an a^SE overlapping the entrepreneurs' -> sorting can no longer be recovered.",
       x="log entrepreneurial ability a^SE", y="density", fill=NULL) +
  theme_bw(base_size=11)

if (requireNamespace("patchwork", quietly=TRUE)) {
  top <- patchwork::wrap_plots(gP1, gP2, ncol=2)
  ggsave(file.path(OUT_DIR,"sorting_and_imputation.png"),
         patchwork::wrap_plots(top, gD, ncol=1, heights=c(1,1)),
         width=11, height=9, dpi=135)
} else {
  ggsave(file.path(OUT_DIR,"sorting_true_space.png"), gP1, width=6.5, height=4.5, dpi=140)
  ggsave(file.path(OUT_DIR,"sorting_pSE_vs_aSE.png"), gP2, width=6.5, height=4.5, dpi=140)
  ggsave(file.path(OUT_DIR,"sorting_imputation_density.png"), gD, width=9, height=4.5, dpi=140)
}
cat("[06] -> sorting_and_imputation.png\n")

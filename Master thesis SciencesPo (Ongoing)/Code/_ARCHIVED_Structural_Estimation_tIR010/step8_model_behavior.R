# ==== Structural Estimation — Step 8: model-behaviour simulations & figures ====
# PURPOSE: understand how the 4-state model BEHAVES, not to estimate. Produces a
# set of figures that answer three questions the user raised:
#   (1) Does the model endogenously generate "rare but lucrative" SE from the
#       ability tail? -> Fig 1 (P_j vs entrepreneurial ability) + Fig 6 (hours/
#       earnings of entrants).
#   (2) Is the sorting inverted, and if so does it live in the ability ASSIGNMENT
#       rather than the preferences? -> Fig 2 (ability by observed state, P_SE by
#       observed state) + Fig 3 (sorting in (a^W, a^SE) space).
#   (3) What does each lever actually do? -> Fig 4 (S_L/S_H are NOT lump-sum;
#       they sit inside the convex disutility) + Fig 5 (comparative statics of the
#       aggregate shares in gamma, S_L, the reform M, and delta_SE).
# Read-only on all Data/ inputs. Figures -> Output/model_behavior/.
# Evaluated at a BASELINE theta (reasonable, not the broken v3), delta_SE = 0.
# =============================================================================
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite, statmod, ggplot2, tidyr, scales)
has_patch <- requireNamespace("patchwork", quietly = TRUE)

structural_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
data_dir <- file.path(structural_dir, "Data")
fig_dir  <- file.path(structural_dir, "Output", "model_behavior")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
source(file.path(structural_dir, "step6_inner_solver.R"))   # solve_inner / _par
theme_set(theme_bw(base_size = 12))
options(solver_ncores = max(1, parallel::detectCores() - 2))

# ── load calibration, abilities, draws, panel (for extri) ────────────────────
calib <- read_json(file.path(data_dir, "calib_scalars_4state.json"))$calib
ap    <- read_json(file.path(data_dir, "ability_params_v3.json"))
draws <- read_parquet(file.path(data_dir, "draws_4state_v2.parquet"))
panel <- read_parquet(file.path(data_dir, "panel_pre_4state.parquet"))

sigma <- as.numeric(calib$sigma); s2y <- as.numeric(ap$scalars$sigma_y_sq)
gh <- statmod::gauss.quad(9, "hermite")
ext <- list(sigma = sigma, eta_w_1 = as.numeric(calib$eta_w_1), sigma_y_sq = s2y,
            T = as.numeric(calib$T), underline_h = as.numeric(calib$underline_h),
            a = as.numeric(calib$a), gh_z = gh$nodes, gh_w = gh$weights)

# BASELINE theta (the step-6 self-test point; reasonable, delta_SE = 0).
theta0 <- list(gamma = 1.0, gamma_MH = 0.3, phi = 0.7, eta_w_2 = 1.5, eta_se = 2.0,
               S_L = 200, S_H = 500, tau = 0.10, delta_SE = 0)

# observed state + extri at worker level
wkr <- panel |> group_by(individual_id) |> arrange(date, .by_group = TRUE) |>
  summarise(obs_state = as.character(first(model_state)), extri = first(extri), .groups = "drop")

cat(sprintf("[setup] a=%.3g sigma=%.2f eta_w_1=%.3f s2y=%.3f T=%.0f uh=%.0f\n",
            ext$a, sigma, ext$eta_w_1, s2y, ext$T, ext$underline_h))
cat(sprintf("[setup] %d workers x 25 draws ; figures -> %s\n", nrow(wkr), fig_dir))

DATA_SHARES <- c(W = NA, WW = 0.0263, WSE = NA, SE = 0.0838)  # data moments (m1,m2 anchors)

# =============================================================================
# FIG 1 — choice probabilities vs entrepreneurial ability (does the tail enter?)
# Controlled experiment: one representative UNCONSTRAINED worker at median a^W,
# sweep log_aSE across (and beyond) its empirical support; recompute mu_y & the
# regulatory cap bar_m = M0/mu_y consistently. Everything else held fixed.
# =============================================================================
cat("[fig1] choice probabilities vs entrepreneurial ability...\n")
# template: a real unconstrained W draw row near the median primary ability
medW <- median(draws$log_aW[draws$model_state == "W"])
tmpl_id <- draws |> filter(model_state == "W", constrained == 0) |>
  mutate(d = abs(log_aW - medW)) |> arrange(d) |> slice(1)
M0 <- tmpl_id$bar_m * tmpl_id$mu_y                         # recover the pre-reform threshold
grid_aSE <- seq(quantile(draws$log_aSE, 0.005), quantile(draws$log_aSE, 0.999) + 1.0, length.out = 160)
mk_template <- function(aSE_vec) {
  n <- length(aSE_vec); muy <- exp(aSE_vec + 0.5 * s2y)
  data.frame(individual_id = "TMPL", draw_id = seq_len(n), model_state = "W",
             log_aW = tmpl_id$log_aW, log_aW2 = tmpl_id$log_aW2, log_aSE = aSE_vec,
             mu_y = muy, bar_m = M0 / muy, constrained = 0L,
             h_pri_ann_mean = tmpl_id$h_pri_ann_mean,
             rho_m_SE_i = tmpl_id$rho_m_SE_i, rho_r_SE_i = tmpl_id$rho_r_SE_i,
             rho_m_WSE_i = tmpl_id$rho_m_WSE_i, rho_r_WSE_i = tmpl_id$rho_r_WSE_i,
             stringsAsFactors = FALSE)
}
o1 <- solve_inner(theta0, mk_template(grid_aSE), ext)$out
# x-axis in interpretable units: expected annual entrepreneurial revenue at the
# pre-reform regulatory cap is M0; show mean hourly ability mu_y and the implied
# percentile in the actual a^SE distribution.
f1 <- data.frame(log_aSE = grid_aSE,
                 muy = exp(grid_aSE + 0.5 * s2y),
                 P_W = o1$P_W, P_WW = o1$P_WW, P_WSE = o1$P_WSE, P_SE = o1$P_SE) |>
  pivot_longer(c(P_W, P_WW, P_WSE, P_SE), names_to = "state", values_to = "P") |>
  mutate(state = factor(sub("P_", "", state), levels = c("W","WW","WSE","SE")))
aSE_pctile <- ecdf(draws$log_aSE)
g1 <- ggplot(f1, aes(log_aSE, P, colour = state)) +
  geom_line(linewidth = 1.1) +
  geom_rug(data = data.frame(x = quantile(draws$log_aSE, c(.25,.5,.75,.9,.99))),
           aes(x = x), inherit.aes = FALSE, sides = "b", linewidth = 0.4) +
  scale_colour_manual(values = c(W="#1b9e77", WW="#7570b3", WSE="#e7298a", SE="#d95f02")) +
  scale_y_continuous(labels = percent_format(1)) +
  labs(title = "Fig 1. Choice probabilities vs entrepreneurial ability (one representative worker)",
       subtitle = sprintf("Unconstrained worker at median a^W; sweep log a^SE. Rug marks = p25/50/75/90/99 of the actual a^SE distribution.\nbaseline theta (gamma=%.1f, S_L=%.0f, S_H=%.0f, tau=%.2f); a^W, regime returns held fixed",
                           theta0$gamma, theta0$S_L, theta0$S_H, theta0$tau),
       x = "log entrepreneurial ability  (log a^SE)", y = "choice probability", colour = "state")
ggsave(file.path(fig_dir, "fig1_prob_vs_ability.png"), g1, width = 9.5, height = 5.5, dpi = 140)
# where does P_SE cross 0.5, and what percentile is that?
cross <- f1 |> filter(state == "SE")
aSE50 <- if (any(cross$P > 0.5)) min(cross$log_aSE[cross$P > 0.5]) else NA
cat(sprintf("[fig1] P_SE reaches 0.5 at log_aSE=%.2f (%.0f-th pctile of actual a^SE); P_SE at p99 ability=%.2f\n",
            aSE50, if (is.na(aSE50)) NA else 100*aSE_pctile(aSE50),
            cross$P[which.min(abs(cross$log_aSE - quantile(draws$log_aSE, .99)))]))

# =============================================================================
# Solve the model on a worker subsample for the data-based figures (2,3,6).
# =============================================================================
set.seed(20260611)
N_SUB <- 12000
sub_ids <- sample(wkr$individual_id, N_SUB)
datS <- draws |> filter(individual_id %in% sub_ids)
cat(sprintf("[solve] baseline theta on %d workers (%d rows)...\n", N_SUB, nrow(datS)))
oS <- solve_inner_par(theta0, datS, ext)$out
oS$obs_state <- datS$model_state
oS$log_aSE <- datS$log_aSE; oS$log_aW <- datS$log_aW
oS$mu_y <- datS$mu_y
# per-worker means (collapse 25 draws), attach extri + observed state
perW <- oS |> group_by(individual_id) |>
  summarise(P_SE = mean(P_SE), P_W = mean(P_W), P_WW = mean(P_WW), P_WSE = mean(P_WSE),
            log_aSE = first(log_aSE), log_aW = first(log_aW),
            obs_state = first(obs_state), .groups = "drop") |>
  left_join(wkr |> select(individual_id, extri), by = "individual_id")

# =============================================================================
# FIG 2 — the sorting inversion (assignment vs preferences)
# 2A: distribution of assigned log a^SE by OBSERVED state (is the SE tail on the
#     right people?). 2B: model P_SE vs assigned a^SE coloured by observed state.
#     2C: mean model P_SE by observed state (the headline inversion number).
# =============================================================================
cat("[fig2] sorting inversion...\n")
g2a <- ggplot(perW, aes(log_aSE, fill = obs_state)) +
  geom_density(alpha = 0.45, colour = NA) +
  scale_fill_manual(values = c(W="#1b9e77", WW="#7570b3", WSE="#e7298a", SE="#d95f02")) +
  labs(title = "2A. Assigned entrepreneurial ability by OBSERVED state",
       subtitle = "a^SE is observed for SE/WSE workers, imputed (via rho-conditioning on a^W) for W/WW workers",
       x = "log a^SE (assigned)", y = "density", fill = "observed")
g2b <- ggplot(perW, aes(log_aSE, P_SE, colour = obs_state)) +
  geom_point(alpha = 0.25, size = 0.6) +
  geom_smooth(se = FALSE, method = "loess", span = 0.6, linewidth = 1) +
  scale_colour_manual(values = c(W="#1b9e77", WW="#7570b3", WSE="#e7298a", SE="#d95f02")) +
  scale_y_continuous(labels = percent_format(1)) +
  labs(title = "2B. Model P(SE) vs assigned ability", x = "log a^SE (assigned)",
       y = "model P(SE)", colour = "observed")
inv <- perW |> group_by(obs_state) |>
  summarise(meanP_SE = weighted.mean(P_SE, extri), meanP_W = weighted.mean(P_W, extri),
            median_aSE = median(log_aSE), n = n(), .groups = "drop")
g2c <- ggplot(inv, aes(obs_state, meanP_SE, fill = obs_state)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = percent(meanP_SE, 0.1)), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = c(W="#1b9e77", WW="#7570b3", WSE="#e7298a", SE="#d95f02"), guide = "none") +
  scale_y_continuous(labels = percent_format(1), expand = expansion(c(0,0.12))) +
  labs(title = "2C. Mean model P(SE) by observed state",
       subtitle = "If sorting were right, observed-SE bar should be HIGH, observed-W bar LOW",
       x = "observed state", y = "mean model P(SE)")
if (has_patch) {
  g2 <- patchwork::wrap_plots(g2a, g2b, g2c, ncol = 1) +
        patchwork::plot_annotation(title = "Fig 2. The sorting inversion lives in the ability ASSIGNMENT")
  ggsave(file.path(fig_dir, "fig2_sorting_inversion.png"), g2, width = 9.5, height = 12, dpi = 135)
} else {
  ggsave(file.path(fig_dir, "fig2a_ability_by_state.png"), g2a, width = 9, height = 4.5, dpi = 140)
  ggsave(file.path(fig_dir, "fig2b_pSE_vs_ability.png"),   g2b, width = 9, height = 4.5, dpi = 140)
  ggsave(file.path(fig_dir, "fig2c_meanpSE_by_state.png"), g2c, width = 7, height = 4.5, dpi = 140)
}
cat("[fig2] mean model P(SE) by observed state:\n"); print(as.data.frame(inv), digits = 3)

# =============================================================================
# FIG 3 — sorting in (a^W, a^SE) space: who does the model place in SE?
# =============================================================================
cat("[fig3] sorting in ability space...\n")
g3 <- ggplot(perW, aes(log_aW, log_aSE)) +
  geom_point(aes(colour = P_SE), alpha = 0.5, size = 0.7) +
  scale_colour_viridis_c(option = "plasma", labels = percent_format(1), name = "model P(SE)") +
  geom_point(data = perW |> filter(obs_state == "SE"),
             aes(log_aW, log_aSE), shape = 21, colour = "black", fill = NA, size = 1.4, stroke = 0.3) +
  labs(title = "Fig 3. Model P(SE) in ability space; black rings = workers OBSERVED as SE",
       subtitle = "Comparative advantage would place SE entrants up-and-left (high a^SE, lower a^W). Are the rings where the model puts SE?",
       x = "log wage ability (a^W)", y = "log entrepreneurial ability (a^SE)")
ggsave(file.path(fig_dir, "fig3_sorting_space.png"), g3, width = 9, height = 6.5, dpi = 140)

# =============================================================================
# FIG 4 — S_L / S_H are NOT lump-sum: they sit inside the convex disutility.
# Plot total disutility gamma*(h+S)^(1+eta)/(1+eta) and MARGINAL disutility
# gamma*(h+S)^eta vs productive hours h, for S_L (micro) vs S_H (reel) vs S=0.
# =============================================================================
cat("[fig4] fixed-cost shape...\n")
ese <- theta0$eta_se; gg <- theta0$gamma; aa <- ext$a
hgrid <- seq(0, 2500, length.out = 400)
disu <- function(h, S) aa * gg * (h + S)^(1 + ese) / (1 + ese)
mdis <- function(h, S) aa * gg * (h + S)^ese
f4 <- bind_rows(
  data.frame(h = hgrid, S = "S=0 (no fixed cost)",  total = disu(hgrid, 0),          marg = mdis(hgrid, 0)),
  data.frame(h = hgrid, S = sprintf("S_L=%.0f (micro)", theta0$S_L), total = disu(hgrid, theta0$S_L), marg = mdis(hgrid, theta0$S_L)),
  data.frame(h = hgrid, S = sprintf("S_H=%.0f (reel)",  theta0$S_H), total = disu(hgrid, theta0$S_H), marg = mdis(hgrid, theta0$S_H)))
g4a <- ggplot(f4, aes(h, marg, colour = S)) + geom_line(linewidth = 1.1) +
  scale_colour_manual(values = c("#999999", "#1b9e77", "#d95f02")) +
  labs(title = "4A. MARGINAL disutility of the first productive hours",
       subtitle = "A higher fixed cost S starts the entrepreneur on the STEEP part of the curve:\nthe unpaid admin commitment raises the cost of every additional productive hour (NOT lump-sum).",
       x = "productive entrepreneurial hours h_se (annual)", y = "marginal disutility  gamma*(h+S)^eta", colour = "regime")
g4b <- ggplot(f4, aes(h, total, colour = S)) + geom_line(linewidth = 1.1) +
  scale_colour_manual(values = c("#999999", "#1b9e77", "#d95f02"), guide = "none") +
  labs(title = "4B. Total entrepreneurial disutility", x = "productive entrepreneurial hours h_se (annual)",
       y = "total disutility")
if (has_patch) {
  g4 <- patchwork::wrap_plots(g4a, g4b, ncol = 1)
  ggsave(file.path(fig_dir, "fig4_fixed_cost_shape.png"), g4, width = 9, height = 8, dpi = 140)
} else {
  ggsave(file.path(fig_dir, "fig4a_marginal_disutility.png"), g4a, width = 9, height = 4.5, dpi = 140)
  ggsave(file.path(fig_dir, "fig4b_total_disutility.png"),   g4b, width = 9, height = 4.5, dpi = 140)
}

# =============================================================================
# FIG 5 — comparative statics of aggregate shares.
# Re-solve on a smaller subsample at grids of gamma, S_L, the reform multiplier
# on M (scales bar_m), and delta_SE. Extri-weighted aggregate predicted shares.
# =============================================================================
cat("[fig5] comparative statics...\n")
set.seed(11)
cs_ids <- sample(sub_ids, 5000)
datC <- draws |> filter(individual_id %in% cs_ids)
extriC <- wkr |> filter(individual_id %in% cs_ids) |> select(individual_id, extri)
agg_shares <- function(o, ids) {
  d <- data.frame(individual_id = ids, P_W = o$P_W, P_WW = o$P_WW, P_WSE = o$P_WSE, P_SE = o$P_SE) |>
    group_by(individual_id) |> summarise(across(starts_with("P_"), mean), .groups = "drop") |>
    left_join(extriC, by = "individual_id")
  c(W = weighted.mean(d$P_W, d$extri), WW = weighted.mean(d$P_WW, d$extri),
    WSE = weighted.mean(d$P_WSE, d$extri), SE = weighted.mean(d$P_SE, d$extri))
}
sweep_param <- function(name, grid, mutate_theta = NULL, scale_barm = FALSE) {
  preC <- precompute_inner(datC, ext)
  rows <- lapply(grid, function(v) {
    th <- theta0; datc <- datC
    if (!is.null(mutate_theta)) th[[mutate_theta]] <- v
    if (scale_barm) { datc$bar_m <- datC$bar_m * v }   # reform: scale the regulatory cap
    pp <- if (scale_barm) precompute_inner(datc, ext) else preC
    o <- solve_inner(th, datc, ext, pre = pp)$out
    s <- agg_shares(o, datc$individual_id)
    data.frame(param = name, value = v, t(s))
  })
  bind_rows(rows)
}
cs <- bind_rows(
  sweep_param("gamma (entre. disutility)",    seq(0.2, 2.0, length.out = 12), mutate_theta = "gamma"),
  sweep_param("S_L (micro fixed cost)",       seq(0, 200, length.out = 12),   mutate_theta = "S_L"),
  sweep_param("M multiplier (the reform)",    seq(0.5, 3.0, length.out = 12),  scale_barm = TRUE),
  sweep_param("delta_SE (ability shift)",     seq(-2.0, 0.5, length.out = 12), mutate_theta = "delta_SE"))
f5 <- cs |> pivot_longer(c(W, WW, WSE, SE), names_to = "state", values_to = "share") |>
  mutate(state = factor(state, levels = c("W","WW","WSE","SE")))
g5 <- ggplot(f5, aes(value, share, colour = state)) +
  geom_line(linewidth = 1) +
  facet_wrap(~param, scales = "free_x") +
  scale_colour_manual(values = c(W="#1b9e77", WW="#7570b3", WSE="#e7298a", SE="#d95f02")) +
  scale_y_continuous(labels = percent_format(1)) +
  labs(title = "Fig 5. Comparative statics of aggregate predicted shares",
       subtitle = "Each panel sweeps one lever, all else at baseline. delta_SE/gamma/S_L move the level; the M panel is the reform.",
       x = "parameter value", y = "predicted population share", colour = "state")
ggsave(file.path(fig_dir, "fig5_comparative_statics.png"), g5, width = 11, height = 7.5, dpi = 135)

# =============================================================================
# FIG 6 — are the model's SE entrants "lucrative"? hours & implied earnings of
# workers with high model P(SE), vs the rest.
# =============================================================================
cat("[fig6] hours & earnings of entrants...\n")
oS$ann_earn_SE <- oS$mu_y * oS$h_se_in_SE            # expected annual entrepreneurial revenue
entr <- oS |> mutate(grp = ifelse(P_SE > 0.5, "model picks SE (P_SE>0.5)", "rest")) |>
  filter(is.finite(h_se_in_SE), h_se_in_SE > 0)
g6a <- ggplot(entr, aes(h_se_in_SE, fill = grp)) +
  geom_density(alpha = 0.5, colour = NA) +
  scale_fill_manual(values = c("model picks SE (P_SE>0.5)" = "#d95f02", "rest" = "#999999")) +
  labs(title = "6A. Optimal entrepreneurial hours", x = "h_se (annual, in SE state)", y = "density", fill = NULL)
g6b <- ggplot(entr, aes(ann_earn_SE, fill = grp)) +
  geom_density(alpha = 0.5, colour = NA) + scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  scale_fill_manual(values = c("model picks SE (P_SE>0.5)" = "#d95f02", "rest" = "#999999"), guide = "none") +
  labs(title = "6B. Implied expected annual entrepreneurial revenue (mu_y x h_se)",
       subtitle = "'lucrative' = the SE-picked group should sit to the right", x = "expected annual revenue (log scale)", y = "density")
if (has_patch) {
  g6 <- patchwork::wrap_plots(g6a, g6b, ncol = 1)
  ggsave(file.path(fig_dir, "fig6_entrant_hours_earnings.png"), g6, width = 9, height = 8, dpi = 140)
} else {
  ggsave(file.path(fig_dir, "fig6a_entrant_hours.png"),    g6a, width = 9, height = 4.5, dpi = 140)
  ggsave(file.path(fig_dir, "fig6b_entrant_earnings.png"), g6b, width = 9, height = 4.5, dpi = 140)
}

# =============================================================================
# SUMMARY (printed)
# =============================================================================
base_shares <- agg_shares(oS, datS$individual_id)
cat("\n==================== MODEL-BEHAVIOUR SUMMARY ====================\n")
cat(sprintf("Baseline predicted shares: W=%.3f WW=%.3f WSE=%.3f SE=%.3f\n",
            base_shares["W"], base_shares["WW"], base_shares["WSE"], base_shares["SE"]))
cat(sprintf("Data shares (anchors):     WW=%.3f  SE=%.3f\n", DATA_SHARES["WW"], DATA_SHARES["SE"]))
cat("\nThe inversion (mean model P(SE) by observed state):\n")
print(as.data.frame(inv), digits = 3)
cat(sprintf("\nFig 1 tail test: P_SE crosses 50%% at the %.0f-th percentile of a^SE.\n",
            if (is.na(aSE50)) NA else 100*aSE_pctile(aSE50)))
cat(sprintf("Figures written to %s\n", fig_dir))
cat("=================================================================\n")

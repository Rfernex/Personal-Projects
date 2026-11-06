# ============================================================================
#  4-STATE SANDBOX :: 02_state_heatmaps.R
#  Dominant-state heatmaps over a 2-D characteristic plane, with sensitivity
#  facets — the analogue of the Julia `plot_state_heatmaps`. x-axis is always
#  mu_y (mean hourly entrepreneurial revenue, log scale); y-axis is a chosen
#  worker characteristic; panels sweep one model parameter.
#
#  Colour = the dominant occupational state (argmax P), with the micro/reel
#  regime split inside SE and WSE (6 categories, same palette as the old suite).
#  Run:  Rscript 02_state_heatmaps.R
# ============================================================================
.here <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations/R"
if (!exists("EXT")) source(file.path(.here, "00_setup.R"))

# grids
MUY_GRID <- 10^seq(log10(1.5), log10(200), length.out = 60)   # x-axis (log)
NY       <- 55

# Build a heatmap data frame: x = mu_y, y = yvar, optional facet over a parameter.
#  yvar    : "w2" | "w1" | "constrained-mix" handled by caller via fixed list
#  fixed   : list(w1=, w2=, constrained=, M=, sector=) defaults for non-axis vars
#  facet   : NULL, or list(kind="theta"|"worker", name=, values=, label=)
heatmap_df <- function(yvar, ygrid, theta = BASELINE_THETA,
                       fixed = list(w1 = 12.7, w2 = 8, constrained = 0L, M = M0_DEFAULT, sector = DEFAULT_SECTOR),
                       facet = NULL) {
  grid <- expand.grid(mu_y = MUY_GRID, y = ygrid)
  build <- function(g, th, fx) {
    args <- list(mu_y = g$mu_y, w1 = fx$w1, w2 = fx$w2, constrained = fx$constrained,
                 M = fx$M, sector = fx$sector)
    args[[yvar]] <- g$y                       # the y-axis variable overrides the fixed value
    wk <- do.call(make_workers, args)
    s  <- solve_workers(th, wk)
    data.frame(mu_y = g$mu_y, y = g$y, state_code = s$state_code)
  }
  if (is.null(facet)) {
    out <- build(grid, theta, fixed); out$facet <- "baseline"
  } else {
    out <- do.call(rbind, lapply(facet$values, function(v) {
      th <- theta; fx <- fixed
      if (facet$kind == "theta") th[[facet$name]] <- v else fx[[facet$name]] <- v
      d <- build(grid, th, fx)
      d$facet <- factor(sprintf("%s = %s", facet$label, format(v)),
                        levels = sprintf("%s = %s", facet$label, format(facet$values)))
      d
    }))
  }
  out
}

plot_heatmap <- function(df, yvar, ylab, title, subtitle = NULL, file, facet = FALSE,
                         anchors = NULL, width = 7.4, height = 5.6) {
  g <- ggplot(df, aes(mu_y, y, fill = state_code)) +
    geom_raster() +
    scale_fill_manual(values = STATE_CODE_COLORS, drop = FALSE, name = "dominant\nstate") +
    scale_x_log10(labels = label_number(accuracy = 1)) +
    labs(title = title, subtitle = subtitle,
         x = "mean hourly entrepreneurial revenue  mu_y  (euros/hr, log scale)", y = ylab) +
    theme_bw(base_size = 11)
  if (!is.null(anchors))
    g <- g + geom_point(data = anchors, aes(mu_y, y), inherit.aes = FALSE,
                        shape = 21, fill = "white", colour = "black", size = 5) +
             geom_text(data = anchors, aes(mu_y, y, label = lab), inherit.aes = FALSE, size = 3)
  if (facet) g <- g + facet_wrap(~facet)
  ggsave(file.path(OUT_DIR, file), g, width = width, height = height, dpi = 140)
  cat(sprintf("  -> %s\n", file))
}

cat("[02] building state heatmaps...\n")

# ── PLANE 1: mu_y x w2  (the secondary wage governs everything) ──────────────
w2_grid <- seq(0.5, 20, length.out = NY)
plot_heatmap(heatmap_df("w2", w2_grid),
             "w2", "secondary wage  w2  (euros/hr)",
             "State map over (mu_y, w2) — baseline",
             "The WW region (orange) takes over for w2 above ~2: a cheap, riskless second wage beats entrepreneurship.\nSE/WSE only survive at very low w2. Unconstrained worker, w1=12.7.",
             "state_heatmap_muy_w2_baseline.png")
# sensitivity facets on (mu_y x w2)
for (fc in list(
  list(kind="theta",  name="gamma",   values=c(0.4,1.0,1.6,2.0), label="gamma"),
  list(kind="theta",  name="S_L",     values=c(0,100,200,400),    label="S_L"),
  list(kind="theta",  name="tau",     values=c(0,0.3,0.6,1.0),    label="tau"),
  list(kind="theta",  name="delta_SE",values=c(-1.5,-0.5,0,0.5),  label="delta_SE"),
  list(kind="worker", name="M",       values=c(M0_DEFAULT, M1_DEFAULT, 120000, 200000), label="M"),
  list(kind="worker", name="constrained", values=c(0L,1L), label="constrained"))) {
  plot_heatmap(heatmap_df("w2", w2_grid, facet = fc),
               "w2", "secondary wage  w2  (euros/hr)",
               sprintf("State map over (mu_y, w2) — sensitivity to %s", fc$label), NULL,
               sprintf("state_heatmap_muy_w2_by_%s.png", fc$name), facet = TRUE,
               width = 9, height = 7)
}

# ── PLANE 2: mu_y x w1, with the second wage SUPPRESSED (w2=1) so the W / WSE /
#    SE structure is visible (otherwise WW floods everything). ────────────────
w1_grid <- seq(6, 60, length.out = NY)
fixed_noWW <- list(w1 = 12.7, w2 = 1, constrained = 1L, M = M0_DEFAULT, sector = DEFAULT_SECTOR)
plot_heatmap(heatmap_df("w1", w1_grid, fixed = fixed_noWW),
             "w1", "primary wage  w1  (euros/hr)",
             "State map over (mu_y, w1) with WW suppressed (w2=1), constrained worker",
             "With the second wage shut off, the wage-vs-entrepreneurship margin appears: high mu_y -> SE (red),\nand the micro->reel switch (crimson->orchid) as scale rises. This is the 'rare but lucrative' region the model CAN produce.",
             "state_heatmap_muy_w1_noWW.png")
for (fc in list(
  list(kind="theta", name="gamma", values=c(0.4,1.0,1.6,2.0), label="gamma"),
  list(kind="theta", name="S_L",   values=c(0,100,200,400),   label="S_L"),
  list(kind="worker",name="M",     values=c(M0_DEFAULT, M1_DEFAULT, 120000, 200000), label="M"))) {
  plot_heatmap(heatmap_df("w1", w1_grid, fixed = fixed_noWW, facet = fc),
               "w1", "primary wage  w1  (euros/hr)",
               sprintf("State map over (mu_y, w1), WW suppressed — sensitivity to %s", fc$label), NULL,
               sprintf("state_heatmap_muy_w1_noWW_by_%s.png", fc$name), facet = TRUE,
               width = 9, height = 6.5)
}

cat("[02] done. Figures in Outputs/.\n")

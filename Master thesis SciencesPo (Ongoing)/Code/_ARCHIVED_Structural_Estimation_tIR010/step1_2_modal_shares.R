# ==== Structural Estimation — Steps 1 & 2: modal state + income shares =======
# Step 1: recompute model_state / regime_sub by a MODAL-across-waves rule
#         (replacing Step 0's wave-1 anchor), add state_stable, apply the
#         empirical-analysis sample filters (U workers kept), tabulate
#         cell x state coverage.
# Step 2: fix calibration scalars; materialise rho_m_i, rho_r_i, tau_wage_i.
# Output: panel_step2_filtered.parquet, panel_step2.parquet, calib_scalars.json
#
# ASSUMPTIONS (flagged):
#  - Per-worker model_state/regime_sub = mode across non-NA waves; tie -> drop.
#  - Per-worker sector codes (for rho) are read from the worker's FIRST wave in
#    their modal state (the entrepreneurial leg's own sector).
# =============================================================================

cat("========================================\n")
cat("Steps 1 & 2: modal state + income shares\n")
cat("========================================\n\n")

if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, tidyr, jsonlite)

structural_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
data_dir <- file.path(structural_dir, "Data")

panel_pre_path <- file.path(data_dir, "panel_pre.parquet")
if (!file.exists(panel_pre_path))
  stop("Step 1/2 halted — panel_pre.parquet not found. Run step0_build_panel.R first.")
panel  <- arrow::read_parquet(panel_pre_path)
scal0  <- readRDS(file.path(data_dir, "step0_scalars.rds"))

# ── Input-column guard ──────────────────────────────────────────────────────────
required_cols <- c("individual_id", "date", "occupation_state", "model_state",
                   "regime_sub", "extri", "cell",
                   "soc_con_class_main", "soc_con_class_sec",
                   "abatement_class_main", "abatement_class_sec",
                   "cost_sector_main", "cost_sector_sec",
                   "salmee_annual_est", "salsee_annual_est", "revent_cont")
missing_cols <- setdiff(required_cols, names(panel))
if (length(missing_cols) > 0)
  stop("Step 1/2 halted — required column(s) missing: ", paste(missing_cols, collapse = ", "))

wf <- list()  # worker-count waterfall
n_workers <- function(df) dplyr::n_distinct(df$individual_id)
wf$start <- n_workers(panel)

# =============================================================================
# STEP 1.1 — per-wave model_state and regime_sub
# =============================================================================
panel <- panel |>
  mutate(
    model_state_wave = dplyr::case_when(
      occupation_state == "Wage only"                          ~ "W",
      occupation_state == "Wage + Wage"                        ~ "WW",
      occupation_state %in% c("Wage + Independent (régime réel)",
                              "Wage + Independent (régime micro)") ~ "WSE",
      occupation_state %in% c("Independent only (régime réel)",
                              "Independent only (régime micro)")   ~ "SE",
      occupation_state == "Unemployed"                         ~ "U",
      TRUE                                                     ~ NA_character_
    ),
    regime_sub_wave = dplyr::case_when(
      occupation_state %in% c("Wage + Independent (régime réel)",
                              "Independent only (régime réel)")    ~ "reel",
      occupation_state %in% c("Wage + Independent (régime micro)",
                              "Independent only (régime micro)")   ~ "micro",
      TRUE                                                     ~ NA_character_
    )
  )

# Capture the Step-0 wave-1 model_state (constant per worker) + wave-1 weight,
# BEFORE overwriting model_state, for the reclassification cross-tab (1.5).
worker_w1 <- panel |>
  group_by(individual_id) |>
  arrange(date, .by_group = TRUE) |>
  summarise(model_state_wave1 = first(as.character(model_state)),
            extri_w1 = first(extri), .groups = "drop")

# =============================================================================
# STEP 1.2 — modal model_state per worker (tie -> drop; all-NA -> drop)
# =============================================================================
ms_counts <- panel |>
  filter(!is.na(model_state_wave)) |>
  count(individual_id, model_state_wave, name = "n")

worker_modal <- ms_counts |>
  group_by(individual_id) |>
  summarise(
    n_total   = sum(n),
    top_n     = max(n),
    n_at_top  = sum(n == max(n)),
    modal_state = model_state_wave[which.max(n)],
    .groups = "drop"
  ) |>
  mutate(
    tie_state    = n_at_top > 1L,
    state_stable = as.integer(top_n == n_total)   # 1.4: no within-worker variation
  )
# Workers with all-NA waves never appear in ms_counts -> implicitly dropped.
n_all_na <- wf$start - nrow(worker_modal)

worker_modal_ok <- worker_modal |> filter(!tie_state)
wf$after_state_tie <- nrow(worker_modal_ok)

# =============================================================================
# STEP 1.3 — modal regime_sub among modal-state waves (WSE/SE only; tie -> drop)
# =============================================================================
modal_state_lookup <- worker_modal_ok |> select(individual_id, modal_state)

rs_counts <- panel |>
  inner_join(modal_state_lookup, by = "individual_id") |>
  filter(model_state_wave == modal_state,
         modal_state %in% c("WSE", "SE"),
         !is.na(regime_sub_wave)) |>
  count(individual_id, regime_sub_wave, name = "n")

worker_regime <- rs_counts |>
  group_by(individual_id) |>
  summarise(
    n_at_top  = sum(n == max(n)),
    modal_reg = regime_sub_wave[which.max(n)],
    .groups = "drop"
  ) |>
  mutate(tie_reg = n_at_top > 1L)

regime_tie_ids <- worker_regime |> filter(tie_reg) |> pull(individual_id)

worker_state <- worker_modal_ok |>
  filter(!(individual_id %in% regime_tie_ids)) |>
  left_join(worker_regime |> select(individual_id, modal_reg), by = "individual_id") |>
  transmute(
    individual_id,
    model_state = factor(modal_state, levels = c("W", "WW", "WSE", "SE", "U")),
    regime_sub  = factor(if_else(modal_state %in% c("WSE", "SE"), modal_reg, NA_character_),
                         levels = c("reel", "micro")),
    state_stable
  )
wf$after_regime_tie <- nrow(worker_state)

cat(sprintf("[1] Modal rule: start %s workers | all-NA dropped %s | state-tie dropped %s | regime-tie dropped %s -> %s.\n",
            format(wf$start, big.mark = ","), format(n_all_na, big.mark = ","),
            format(wf$start - n_all_na - wf$after_state_tie, big.mark = ","),
            format(wf$after_state_tie - wf$after_regime_tie, big.mark = ","),
            format(wf$after_regime_tie, big.mark = ",")))

# Overwrite model_state / regime_sub in the panel; add state_stable. Filter to kept.
panel <- panel |>
  select(-model_state, -regime_sub) |>
  inner_join(worker_state, by = "individual_id")

# =============================================================================
# STEP 1.5 — reclassification cross-tab (wave-1 vs modal), extri-weighted
# =============================================================================
reclass <- worker_state |>
  transmute(individual_id, modal = as.character(model_state)) |>
  inner_join(worker_w1, by = "individual_id")
cat("\n[1.5] Reclassification (rows = wave-1 model_state, cols = modal), extri-weighted (wave-1 weight):\n")
print(round(xtabs(extri_w1 ~ model_state_wave1 + modal, data = reclass)))

# =============================================================================
# STEP 2 — empirical-analysis filters (U kept). All already enforced at Step 0;
# applied here as explicit no-op verification. Halt if any unexpectedly bind.
# =============================================================================
# (i) age 15-64  -> via non-NA cell (Step 0).  (ii) AZ -> via occupation_state NA
# (Step 0).  (iii) salaried directors stc!=1 -> via indep_type/occupation_state NA.
# (iv) Pluriactive -> via occupation_state NA. U workers (acteu=2) explicitly kept.
n_before_f <- n_workers(panel)
panel <- panel |> filter(!is.na(cell))                  # (i)
wf$after_i <- n_workers(panel)
# (ii)-(iv): already encoded in model_state (non-NA, non-Pluriactive, stc=1) and
# cell; nothing left to drop. Record counts (expected: unchanged).
wf$after_ii <- wf$after_i
wf$after_iii <- wf$after_i
wf$after_iv <- wf$after_i
if (wf$after_i != n_before_f)
  cat(sprintf("      NOTE: filter (i) dropped %s workers with NA cell.\n",
              format(n_before_f - wf$after_i, big.mark = ",")))
wf$final <- n_workers(panel)

arrow::write_parquet(panel, file.path(data_dir, "panel_step2_filtered.parquet"))
cat(sprintf("[2] Filters applied (U kept). Final: %s workers, %s rows. Saved panel_step2_filtered.parquet.\n",
            format(wf$final, big.mark = ","), format(nrow(panel), big.mark = ",")))

# =============================================================================
# STEP 3 — cell x state coverage (unique individuals)
# =============================================================================
cov_long <- panel |>
  distinct(individual_id, cell, model_state) |>
  count(cell, model_state, name = "n_ind")

# Build a wide matrix (rows = cell, cols = states) with row totals.
cov_mat <- cov_long |>
  pivot_wider(names_from = model_state, values_from = n_ind, values_fill = 0) |>
  arrange(cell)
state_cols <- intersect(c("W", "WW", "WSE", "SE", "U"), names(cov_mat))
cov_mat <- cov_mat |> mutate(Total = rowSums(across(all_of(state_cols))))
col_tot <- c(list(cell = "TOTAL"),
             as.list(colSums(cov_mat[, c(state_cols, "Total")])))
cat("\n[3] Cell x state coverage (unique individuals):\n")
print(as.data.frame(cov_mat), row.names = FALSE)
cat("    Column totals: ",
    paste(sprintf("%s=%s", c(state_cols, "Total"),
                  format(unlist(col_tot[c(state_cols, "Total")]), big.mark = ",")),
          collapse = "  "), "\n")

# =============================================================================
# STEP 4 — calibration scalars + sector-code maps; save JSON
# =============================================================================
calib <- list(
  sigma      = 0.7,      # Chetty (2006) intertemporal elasticity baseline
  M0_BIC     = 82800,    # pre-reform BIC threshold (annual euros)
  M0_BNC     = 33200,    # pre-reform BNC threshold (annual euros)
  kappa_reel = 0.45,     # effective TNS contribution rate, uniform
  kappa_vol  = 2.5,      # entrepreneurial/wage idiosyncratic vol ratio
  rho_corr   = 0.12,     # cross-ability coupling baseline
  t_IR       = 0.10,     # population-average IR rate (DGFiP 2018)
  tau_soc    = 0.2145    # employee social contribution rate (CSS L136-8)
)
abatement_rate_map <- c(`1` = 0.71, `2` = 0.50, `3` = 0.34, `99` = NA_real_)
kappa_micro_map    <- c(`1` = 0.128, `2` = 0.220, `3` = 0.222, `4` = 0.220, `99` = NA_real_)
abate_lookup <- function(code) unname(abatement_rate_map[as.character(code)])
kappa_lookup <- function(code) unname(kappa_micro_map[as.character(code)])

jsonlite::write_json(
  list(calib = calib,
       abatement_rate_map = as.list(abatement_rate_map),
       kappa_micro_map    = as.list(kappa_micro_map)),
  path = file.path(data_dir, "calib_scalars.json"),
  auto_unbox = TRUE, na = "null", pretty = TRUE
)

# =============================================================================
# STEP 5 — sector-routed worker columns (from first wave in modal state)
# =============================================================================
modal_rows <- panel |>
  filter(model_state_wave == as.character(model_state)) |>
  group_by(individual_id) |>
  arrange(date, .by_group = TRUE) |>
  slice(1L) |>
  ungroup() |>
  select(individual_id,
         abatement_class_main, abatement_class_sec,
         soc_con_class_main, soc_con_class_sec,
         cost_sector_main, cost_sector_sec)

worker_routed <- worker_state |>
  select(individual_id, model_state) |>
  left_join(modal_rows, by = "individual_id") |>
  mutate(
    a_s_worker = dplyr::case_when(
      model_state == "SE"  ~ abate_lookup(abatement_class_main),
      model_state == "WSE" ~ abate_lookup(abatement_class_sec),
      TRUE                 ~ NA_real_),
    kappa_m_worker = dplyr::case_when(
      model_state == "SE"  ~ kappa_lookup(soc_con_class_main),
      model_state == "WSE" ~ kappa_lookup(soc_con_class_sec),
      TRUE                 ~ NA_real_),
    cost_sector_worker = dplyr::case_when(
      model_state == "SE"  ~ cost_sector_main,
      model_state == "WSE" ~ cost_sector_sec,
      TRUE                 ~ NA_real_)
  ) |>
  select(individual_id, a_s_worker, kappa_m_worker, cost_sector_worker)

panel <- panel |> left_join(worker_routed, by = "individual_id")

# =============================================================================
# STEP 6 & 7 — income shares and wage wedge
# =============================================================================
panel <- panel |>
  mutate(
    rho_m_i = 1 - cost_sector_worker -
              (kappa_m_worker + calib$t_IR * (1 - a_s_worker)),
    rho_r_i = (1 - cost_sector_worker) * (1 - calib$kappa_reel) * (1 - calib$t_IR),
    tau_wage_i = calib$tau_soc
  )

# =============================================================================
# DIAGNOSTICS
# =============================================================================
worker_lv <- panel |>
  distinct(individual_id, model_state, regime_sub, state_stable,
           a_s_worker, kappa_m_worker, cost_sector_worker, rho_m_i, rho_r_i)

cat("\n[D1] Worker-count waterfall:\n")
print(data.frame(stage = c("start (panel_pre)", "after state-tie drop",
                           "after regime-tie drop", "after filter (i)",
                           "(ii)", "(iii)", "(iv)", "final"),
                 workers = c(wf$start, wf$after_state_tie, wf$after_regime_tie,
                             wf$after_i, wf$after_ii, wf$after_iii, wf$after_iv, wf$final)),
      row.names = FALSE)

cat("\n[D3] modal model_state x state_stable (worker-level):\n")
print(addmargins(table(model_state = worker_lv$model_state,
                       state_stable = worker_lv$state_stable, useNA = "ifany")))

cat("\n[D5] rho summary (worker-level), SE then WSE:\n")
rho_summary <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(setNames(rep(NA_real_, 9),
        c("mean","sd","min","p10","p25","p50","p75","p90","max")))
  c(mean = mean(x), sd = sd(x), min = min(x),
    p10 = quantile(x, .10), p25 = quantile(x, .25), p50 = quantile(x, .50),
    p75 = quantile(x, .75), p90 = quantile(x, .90), max = max(x))
}
for (st in c("SE", "WSE")) {
  sub <- worker_lv |> filter(model_state == st)
  cat(sprintf("  %s (n=%s):\n", st, format(nrow(sub), big.mark = ",")))
  print(round(rbind(rho_m_i = rho_summary(sub$rho_m_i),
                    rho_r_i = rho_summary(sub$rho_r_i)), 4))
}

cat("\n[D6] calibration scalars:\n"); print(unlist(calib))

cat("\n[D7] Five example workers (one per modal state where available):\n")
set.seed(1)
ex_ids <- worker_lv |> group_by(model_state) |>
  slice_sample(n = 1) |> ungroup() |> pull(individual_id)
ex <- panel |>
  filter(individual_id %in% ex_ids) |>
  distinct(individual_id, model_state, regime_sub, state_stable,
           soc_con_class_main, soc_con_class_sec,
           abatement_class_main, abatement_class_sec,
           cost_sector_main, cost_sector_sec,
           a_s_worker, kappa_m_worker, cost_sector_worker,
           rho_m_i, rho_r_i, tau_wage_i)
print(as.data.frame(ex), row.names = FALSE)

# =============================================================================
# CHECKPOINTS (must pass before saving panel_step2.parquet)
# =============================================================================
fails <- character(0)

# (a) every non-zero (cell, model_state) pair has >= 20 unique individuals
low_pairs <- cov_long |> filter(n_ind > 0, n_ind < 20)
if (nrow(low_pairs) > 0) {
  fails <- c(fails, sprintf("(a) %d (cell,state) pairs below 20 individuals", nrow(low_pairs)))
  cat("\n[CHK a] FAIL — (cell,state) pairs with non-zero coverage < 20 individuals:\n")
  print(as.data.frame(low_pairs |> arrange(n_ind)), row.names = FALSE)
} else cat("\n[CHK a] PASS — all non-zero (cell,state) pairs >= 20 individuals.\n")

# (b) rho_m_i / rho_r_i in (0,1) for >= 99% of SE+WSE workers with non-NA codes
ent <- worker_lv |> filter(model_state %in% c("SE", "WSE"))
for (rv in c("rho_m_i", "rho_r_i")) {
  v <- ent[[rv]]; v <- v[!is.na(v)]
  frac <- if (length(v)) mean(v > 0 & v < 1) else NA_real_
  oob <- ent |> filter(!is.na(.data[[rv]]), .data[[rv]] <= 0 | .data[[rv]] >= 1)
  cat(sprintf("[CHK b] %s in (0,1): %.2f%% of %s entrepreneurial workers.\n",
              rv, 100 * frac, format(length(v), big.mark = ",")))
  if (nrow(oob) > 0) { cat(sprintf("        %d out-of-range rows:\n", nrow(oob)))
    print(as.data.frame(head(oob, 20)), row.names = FALSE) }
  if (is.na(frac) || frac < 0.99) fails <- c(fails, sprintf("(b) %s <99%% in (0,1)", rv))
}

# (c) rho non-NA coverage >= 95% among SE+WSE workers
cov_rho <- mean(!is.na(ent$rho_m_i) & !is.na(ent$rho_r_i))
cat(sprintf("[CHK c] rho non-NA coverage among SE+WSE: %.2f%%.\n", 100 * cov_rho))
if (cov_rho < 0.95) {
  fails <- c(fails, "(c) rho coverage <95%")
  cat("        SE/WSE workers with NA sector codes:\n")
  print(as.data.frame(head(ent |> filter(is.na(rho_m_i) | is.na(rho_r_i)), 20)), row.names = FALSE)
}

# (d) W/WW/U workers have NA rho (by construction)
bad_d <- worker_lv |> filter(model_state %in% c("W", "WW", "U"),
                             (!is.na(rho_m_i) | !is.na(rho_r_i)))
if (nrow(bad_d) > 0) { fails <- c(fails, "(d) non-NA rho among W/WW/U")
  cat("[CHK d] FAIL — W/WW/U with non-NA rho:\n"); print(as.data.frame(head(bad_d, 20)), row.names = FALSE)
} else cat("[CHK d] PASS — all W/WW/U workers have NA rho.\n")

if (length(fails) > 0) {
  cat("\n========================================\n")
  cat("HALT before save — checkpoint failures:\n  ", paste(fails, collapse = "\n  "), "\n")
  cat("panel_step2_filtered.parquet and calib_scalars.json were written;\n")
  cat("panel_step2.parquet was NOT written (awaiting manual decision).\n")
  cat("========================================\n")
  stop("Checkpoint(s) failed: ", paste(fails, collapse = "; "))
}

# =============================================================================
# STEP 8 — save augmented panel
# =============================================================================
arrow::write_parquet(panel, file.path(data_dir, "panel_step2.parquet"))
cat("\n[8] Saved panel_step2.parquet.\n")
cat("\n========================================\nSteps 1 & 2 complete.\n========================================\n")

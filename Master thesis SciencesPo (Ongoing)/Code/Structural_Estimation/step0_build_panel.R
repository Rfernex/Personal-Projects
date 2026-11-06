# ======= Step 0: pre-reform worker panel =======================================
# Keeps workers observed only before the reform (2015Q1 to 2017Q4) and gives each
# one a single occupational state: the state they are in most often (modal state).
# Also builds hours, hourly wages, the hours-constraint flag, the demographic cell,
# and the two hours bounds T (time endowment) and h_underline (wage-job floor).
# Example: a worker seen as W, W, W, WW, W, W is coded W. A 3-3 tie is dropped.
# Output: panel_pre.parquet (5 states, with U) and panel_pre_4state.parquet (no U).
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
cat("========================================\n")
cat("Step 0: build pre-reform structural panel (modal model_state)\n")
cat("========================================\n\n")

code_root      <- CODE_ROOT
structural_dir <- file.path(code_root, "Structural_Estimation")
data_dir       <- file.path(structural_dir, "Data")
if (!dir.exists(data_dir)) dir.create(data_dir, recursive = TRUE)

if (!exists("df_arrow") || !is.data.frame(df_arrow) || !"cost_sector_main" %in% names(df_arrow)) {
  cat("df_arrow (with cost_sector) not in session -> sourcing main.R...\n\n")
  source(file.path(structural_dir, "main.R"))
}

if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr)

required_cols <- c("individual_id", "date", "occupation_state", "hhc", "nbtot",
                   "salmee_gross", "salsee_gross", "salsee_annual_est",
                   "stplc", "stmn", "age", "dip", "sexe", "revent_cont", "extri")
missing_cols <- setdiff(required_cols, names(df_arrow))
if (length(missing_cols) > 0)
  stop("Step 0 halted — required column(s) missing from df_arrow: ",
       paste(missing_cols, collapse = ", "))

# Small helpers: mean and max that return NA on empty input, weighted quantile
mean_or_na <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else mean(x) }
max_or_na  <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else max(x) }
wtd_quantile <- function(x, w, p) {
  ok <- !is.na(x) & !is.na(w) & w > 0; x <- x[ok]; w <- w[ok]
  if (!length(x)) return(NA_real_)
  o <- order(x); x <- x[o]; w <- w[o]; x[which(cumsum(w) >= p * sum(w))[1]]
}

# ======= 1. Keep workers whose whole spell is pre-reform =======================
WIN_LO <- as.Date("2015-01-01"); WIN_HI <- as.Date("2017-10-01")
worker_window <- df_arrow |>
  group_by(individual_id) |>
  summarise(min_date = min(date), max_date = max(date), .groups = "drop") |>
  filter(min_date >= WIN_LO, max_date <= WIN_HI)
panel <- df_arrow |> semi_join(worker_window, by = "individual_id")
cat(sprintf("[1] Fully pre-reform: %s workers, %s worker-quarter rows (from %s total).\n",
            format(nrow(worker_window), big.mark = ","), format(nrow(panel), big.mark = ","),
            format(nrow(df_arrow), big.mark = ",")))

# ======= 2. Modal state and modal regime per worker =============================
# Map the detailed occupation_state of each wave to the model states
to_model_state <- function(os) dplyr::case_when(
  os == "Wage only" ~ "W", os == "Wage + Wage" ~ "WW",
  os %in% c("Wage + Independent (régime réel)", "Wage + Independent (régime micro)") ~ "WSE",
  os %in% c("Independent only (régime réel)", "Independent only (régime micro)")     ~ "SE",
  os == "Unemployed" ~ "U", TRUE ~ NA_character_)
to_regime_sub_wave <- function(os) dplyr::case_when(
  os %in% c("Wage + Independent (régime réel)", "Independent only (régime réel)")   ~ "reel",
  os %in% c("Wage + Independent (régime micro)", "Independent only (régime micro)") ~ "micro",
  TRUE ~ NA_character_)

panel <- panel |>
  mutate(model_state_wave = to_model_state(as.character(occupation_state)),
         regime_sub_wave   = to_regime_sub_wave(as.character(occupation_state)))

N_pre <- dplyr::n_distinct(panel$individual_id)
# Modal state per worker (ties and all-NA workers are dropped)
ms_counts <- panel |> filter(!is.na(model_state_wave)) |> count(individual_id, model_state_wave, name = "n")
worker_modal <- ms_counts |> group_by(individual_id) |>
  summarise(n_total = sum(n), top_n = max(n), n_at_top = sum(n == max(n)),
            modal_state = model_state_wave[which.max(n)], .groups = "drop") |>
  mutate(tie_state = n_at_top > 1L, state_stable = as.integer(top_n == n_total))
n_all_na <- N_pre - nrow(worker_modal)
worker_modal_ok <- worker_modal |> filter(!tie_state)
# Modal regime (micro or reel) for entrepreneurs, counted on their modal-state waves
rs_counts <- panel |>
  inner_join(worker_modal_ok |> select(individual_id, modal_state), by = "individual_id") |>
  filter(model_state_wave == modal_state, modal_state %in% c("WSE", "SE"), !is.na(regime_sub_wave)) |>
  count(individual_id, regime_sub_wave, name = "n")
worker_regime <- rs_counts |> group_by(individual_id) |>
  summarise(n_at_top = sum(n == max(n)), modal_reg = regime_sub_wave[which.max(n)], .groups = "drop") |>
  mutate(tie_reg = n_at_top > 1L)
regime_tie_ids <- worker_regime |> filter(tie_reg) |> pull(individual_id)
worker_state <- worker_modal_ok |>
  filter(!(individual_id %in% regime_tie_ids)) |>
  left_join(worker_regime |> select(individual_id, modal_reg), by = "individual_id") |>
  transmute(individual_id,
            model_state = factor(modal_state, levels = c("W","WW","WSE","SE","U")),
            regime_sub  = factor(if_else(modal_state %in% c("WSE","SE"), modal_reg, NA_character_),
                                 levels = c("reel","micro")),
            state_stable)
cat(sprintf("[2] Modal rule: %s workers -> all-NA dropped %s, state-tie %s, regime-tie %s -> %s kept.\n",
            format(N_pre, big.mark=","), format(n_all_na, big.mark=","),
            format(nrow(worker_modal) - nrow(worker_modal_ok), big.mark=","),
            format(nrow(worker_modal_ok) - nrow(worker_state), big.mark=","),
            format(nrow(worker_state), big.mark=",")))
cat("    modal model_state distribution:\n"); print(table(worker_state$model_state, useNA = "ifany"))

# Keep only workers with a well-defined modal state
panel <- panel |> semi_join(worker_state, by = "individual_id")

# ======= 3. Demographic cell (age band x education x sex), first wave ===========
educ_low  <- c("60", "70", "71")
educ_mid  <- c("41", "42", "43", "44", "50")
educ_high <- c("10", "12", "21", "22", "30", "31", "32", "33")
worker_demo <- panel |>
  group_by(individual_id) |> arrange(date, .by_group = TRUE) |> slice(1L) |> ungroup() |>
  transmute(
    individual_id, dip_w = as.character(dip),
    age_band = cut(age, breaks = c(15, 35, 45, 55, 65), right = FALSE,
                   labels = c("15-34", "35-44", "45-54", "55-64")),
    educ_3lvl = factor(dplyr::case_when(
      dip_w %in% educ_low ~ "low", dip_w %in% educ_mid ~ "mid",
      dip_w %in% educ_high ~ "high", TRUE ~ NA_character_), levels = c("low","mid","high")),
    sexe_f = factor(sexe, levels = c(1, 2), labels = c("M", "F"))) |>
  mutate(
    # Under 35, low and mid education are merged because there are too few
    # entrepreneurs. This gives 22 cells (4 young cells + 6 x 3 older cells).
    educ_cell = dplyr::case_when(
      is.na(educ_3lvl)                                   ~ NA_character_,
      age_band == "15-34" & educ_3lvl %in% c("low","mid") ~ "low_mid",
      TRUE                                               ~ as.character(educ_3lvl)),
    cell = factor(if_else(is.na(age_band) | is.na(educ_cell) | is.na(sexe_f),
                          NA_character_, paste(age_band, educ_cell, sexe_f, sep = "|"))))
cat("\n[3] dip x educ_3lvl contingency (worker-level, first wave):\n")
print(table(dip = worker_demo$dip_w, educ_3lvl = worker_demo$educ_3lvl, useNA = "ifany"))

panel <- panel |>
  left_join(worker_state, by = "individual_id") |>
  left_join(worker_demo |> select(individual_id, age_band, educ_3lvl, cell), by = "individual_id")

# ======= 4. Annual hours (weekly hours x 52) ====================================
panel <- panel |>
  mutate(h_pri_ann = 52 * hhc,
         h_sec_ann = if_else(is.na(hhc) | is.na(nbtot), NA_real_, pmax(52 * (nbtot - hhc), 0)))

# ======= 5. Hourly wage per wave (only waves 1 and 6 report earnings) ============
panel <- panel |>
  mutate(w_1_obs = if_else(is.na(salmee_gross) | salmee_gross == 0 | is.na(h_pri_ann) | h_pri_ann == 0,
                           NA_real_, (12 * salmee_gross) / h_pri_ann),
         w_2_obs = if_else(is.na(salsee_gross) | salsee_gross == 0 | is.na(h_sec_ann) | h_sec_ann == 0,
                           NA_real_, (12 * salsee_gross) / h_sec_ann))

# ======= 6. Worker-level hourly wages (annual earnings / mean annual hours) ======
worker_agg <- panel |>
  group_by(individual_id) |>
  summarise(salmee_annual_est = mean_or_na(salmee_gross) * 12,
            h_pri_ann_mean = mean_or_na(h_pri_ann),
            h_sec_ann_mean = mean_or_na(h_sec_ann), .groups = "drop")
panel <- panel |> left_join(worker_agg, by = "individual_id") |>
  mutate(w_1 = if_else(is.na(salmee_annual_est) | salmee_annual_est == 0 |
                       is.na(h_pri_ann_mean) | h_pri_ann_mean == 0,
                       NA_real_, salmee_annual_est / h_pri_ann_mean),
         w_2 = if_else(is.na(salsee_annual_est) | salsee_annual_est == 0 |
                       is.na(h_sec_ann_mean) | h_sec_ann_mean == 0,
                       NA_real_, salsee_annual_est / h_sec_ann_mean))

# ======= 7. Hours-constrained flag ==============================================
# A worker is constrained if, in any wave, they want more hours (stplc) or fewer
# hours (stmn). Solo entrepreneurs and the unemployed are unconstrained by assumption.
panel <- panel |>
  mutate(constrained_obs = dplyr::case_when(
    is.na(stplc) & is.na(stmn) ~ NA_integer_,
    (!is.na(stplc) & stplc == 1) | (!is.na(stmn) & stmn == 1) ~ 1L, TRUE ~ 0L))
worker_constr <- panel |> group_by(individual_id) |>
  summarise(c_any = max_or_na(constrained_obs), .groups = "drop")
panel <- panel |> left_join(worker_constr, by = "individual_id") |>
  mutate(constrained = if_else(model_state %in% c("SE", "U"), 0L, as.integer(c_any))) |>
  select(-c_any)

# ======= 8. Hours bounds: T = P99 of total hours, h_underline = P1 of W hours ====
T_hours <- 52 * wtd_quantile(panel$nbtot, panel$extri, 0.99)
hhc_W   <- panel$hhc[!is.na(panel$model_state) & panel$model_state == "W"]
extri_W <- panel$extri[!is.na(panel$model_state) & panel$model_state == "W"]
h_underline <- 52 * wtd_quantile(hhc_W, extri_W, 0.01)
step0_scalars <- list(T = T_hours, h_underline = h_underline)
cat(sprintf("\n[8] Scalars: T = %.1f (99th pct nbtot x52); h_underline = %.1f (1st pct hhc among W x52).\n",
            step0_scalars$T, step0_scalars$h_underline))

# ======= 9. Drop workers missing the earnings needed for their state ============
# W needs w_1, WW needs w_1 and w_2, WSE needs w_1 and business income, SE needs revenue
worker_meta <- panel |>
  group_by(individual_id) |>
  summarise(model_state = first(model_state), cell = first(cell),
            w_1 = first(w_1), w_2 = first(w_2),
            h_pri_ann_mean = first(h_pri_ann_mean), h_sec_ann_mean = first(h_sec_ann_mean),
            revent_cont_mean = mean_or_na(revent_cont),
            salsee_gross_mean = mean_or_na(salsee_gross), .groups = "drop") |>
  mutate(
    # Hourly entrepreneurial income, built exactly as in Step 5:
    # SE uses annual revenue / annual hours, WSE uses 12 x monthly salsee / secondary hours
    y_SE  = if_else(is.finite(h_pri_ann_mean) & h_pri_ann_mean > 0,
                    revent_cont_mean / h_pri_ann_mean, NA_real_),
    y_WSE = if_else(is.finite(h_sec_ann_mean) & h_sec_ann_mean > 0,
                    (12 * salsee_gross_mean) / h_sec_ann_mean, NA_real_),
    # Must be strictly positive because Step 5 takes logs
    keep = dplyr::case_when(
      is.na(model_state)   ~ FALSE,
      is.na(cell)          ~ FALSE,
      model_state == "W"   ~ !is.na(w_1) & w_1 > 0,
      model_state == "WW"  ~ !is.na(w_1) & w_1 > 0 & !is.na(w_2) & w_2 > 0,
      model_state == "WSE" ~ !is.na(w_1) & w_1 > 0 & !is.na(y_WSE) & y_WSE > 0,
      model_state == "SE"  ~ !is.na(y_SE) & y_SE > 0,
      model_state == "U"   ~ TRUE, TRUE ~ FALSE))
panel_pre <- panel |> semi_join(filter(worker_meta, keep), by = "individual_id")
cat(sprintf("\n[9] Anchor drops (modal state): kept %s of %s workers (%s -> %s rows).\n",
            format(sum(worker_meta$keep), big.mark=","), format(nrow(worker_meta), big.mark=","),
            format(nrow(panel), big.mark=","), format(nrow(panel_pre), big.mark=",")))
cat("    retained modal model_state:\n")
print(table(worker_meta$model_state[worker_meta$keep], useNA = "ifany"))

# ======= 10. Save the 5-state panel =============================================
panel_pre <- panel_pre |> select(-regime_sub_wave)   # model_state_wave is kept for Step 1
arrow::write_parquet(panel_pre, file.path(data_dir, "panel_pre.parquet"))
saveRDS(step0_scalars, file.path(data_dir, "step0_scalars.rds"))
write.csv(data.frame(parameter = c("T", "h_underline"),
                     value = c(step0_scalars$T, step0_scalars$h_underline)),
          file.path(data_dir, "step0_scalars.csv"), row.names = FALSE)
cat("\n[10] Saved panel_pre.parquet, step0_scalars.{rds,csv}.\n")

# ======= 11. 4-state panel used by the estimation (drop the unemployed) ==========
# The final model has no U state, so the unemployed are dropped and T, h_underline
# are recomputed on the employed sample.
panel_pre_4state <- panel_pre |> filter(as.character(model_state) %in% c("W","WW","WSE","SE"))
n5 <- dplyr::n_distinct(panel_pre$individual_id)
n4 <- dplyr::n_distinct(panel_pre_4state$individual_id)
cat(sprintf("\n[11] 4-state filter: %s workers -> %s (dropped %s U workers).\n",
            format(n5, big.mark=","), format(n4, big.mark=","), format(n5 - n4, big.mark=",")))
cat("    4-state model_state distribution:\n")
print(table(droplevels(factor(as.character(panel_pre_4state$model_state),
                               levels = c("W","WW","WSE","SE"))), useNA = "ifany"))

# Recompute the hours bounds on the 4-state sample
T_hours_4     <- 52 * wtd_quantile(panel_pre_4state$nbtot, panel_pre_4state$extri, 0.99)
hhc_W4        <- panel_pre_4state$hhc[as.character(panel_pre_4state$model_state) == "W"]
extri_W4      <- panel_pre_4state$extri[as.character(panel_pre_4state$model_state) == "W"]
h_underline_4 <- 52 * wtd_quantile(hhc_W4, extri_W4, 0.01)
step0_scalars_4state <- list(T = T_hours_4, h_underline = h_underline_4)
cat(sprintf("[11] 4-state scalars: T = %.1f (99th pct nbtot x52); h_underline = %.1f (1st pct hhc among W x52).\n",
            T_hours_4, h_underline_4))

arrow::write_parquet(panel_pre_4state, file.path(data_dir, "panel_pre_4state.parquet"))
saveRDS(step0_scalars_4state, file.path(data_dir, "step0_scalars_4state.rds"))
write.csv(data.frame(parameter = c("T", "h_underline"),
                     value = c(T_hours_4, h_underline_4)),
          file.path(data_dir, "step0_scalars_4state.csv"), row.names = FALSE)
cat("[11] Saved panel_pre_4state.parquet, step0_scalars_4state.{rds,csv}.\n")
cat("========================================\nStep 0 complete.\n========================================\n")

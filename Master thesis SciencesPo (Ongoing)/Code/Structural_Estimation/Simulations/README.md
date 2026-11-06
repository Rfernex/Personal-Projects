# 4-State Model — Synthetic Simulation Sandbox

A self-contained set of R scripts to **see how the current 4-state occupational-choice
model behaves**, on fully synthetic, hand-controllable workers (no confidential EEC
data). It mirrors the design language of the old Julia `Model Simulations` suite
(state heatmaps, comparative statics, reform incidence) but targets the *current*
model (states W / WW / WSE / SE, CRRA utility, externally-calibrated disutility
scale `a`, micro/réel regime split, Gauss-Hermite income integration).

Everything is driven by the real inner solver (`../step6_inner_solver.R`) and the
real calibration scalars, but the **workers are synthetic**: you choose their wage
ability, entrepreneurial ability, second-wage option, and whether their primary
hours are constrained. That lets you isolate one force at a time.

## How to run

```bash
cd Simulations/R
Rscript 01_worker_types.R          # archetype anatomy (V, P, hours, regime)
Rscript 02_state_heatmaps.R        # dominant-state maps over characteristic planes
Rscript 03_comparative_statics.R   # population shares vs each lever
Rscript 04_mechanisms.R            # the 4 mechanisms, each isolated
Rscript 05_reform.R                # the 2018 reform (M0 -> M1) incidence
Rscript 06_sorting_and_imputation.R# why the estimation sorting inverts
```
Figures land in `Simulations/Outputs/`. Each script sources `00_setup.R` (the engine).

## The engine (`00_setup.R`)

- `make_workers(w1, mu_y, w2, constrained, h_pri, M, sector)` — build solver-ready
  synthetic workers from interpretable inputs (euros/hr). Vectorised: pass vectors
  to build a whole grid/population. Converts to the model's log-abilities and sets
  the regulatory cap `bar_m = M / mu_y`.
- `solve_workers(theta, workers)` — runs the model, returns `V_j`, `P_j`, optimal
  hours, regime tags, the dominant state, and a 6-category `state_code`
  (W / WW / WSE-micro / WSE-réel / SE-micro / SE-réel).
- `rho_from_sector(...)`, `SECTORS`, `BASELINE_THETA`, the state palette, `agg_shares`.

Units (current model): abilities are **log**; `mu_y` is mean **hourly** entrepreneurial
revenue; hours are **annual** (T≈3848); the income lognormal is integrated by 9-node
Gauss-Hermite *inside* the solver, so one synthetic worker = one row (no MC income draws).

## What the sandbox shows (headline findings)

1. **The logit is effectively deterministic.** The gap between the best and 2nd-best
   indirect utility is ~18 utils on average (Gumbel scale = 1), so `P(winner) ≈ 1`.
   The model is a hard sorting machine, not a smooth mixture. (`04_mechanisms`, panel D)

2. **Labour disutility is tiny relative to consumption utility** (a few % at full time),
   because the calibrated scale `a ≈ 2.9e-9` is very small. Working more — including a
   second job — is almost free. (`04_mechanisms`, panel C)

3. **WW is a near-universal attractor.** As soon as the secondary wage `w2` exceeds
   ~2 €/hr, dual wage employment dominates *every* worker regardless of entrepreneurial
   ability — a cheap, riskless second wage beats the risky entrepreneurial states. Since
   the estimation imputes a secondary-wage ability of ~5–10 for everyone, almost everyone
   is pushed into WW: **this is the corner-WW flood** seen in estimation. (`02` heatmaps,
   `04` panels A–B)

4. **The model CAN produce "rare but lucrative" SE** — when the second wage is shut off,
   `P(SE)` rises with `mu_y`, the entrepreneurial-ability tail enters, and you see the
   micro→réel switch. It is simply overwritten by WW whenever a realistic second wage is
   available. (`02` WW-suppressed plane, `04` panel A)

5. **The estimation's sorting inversion comes from the ability *assignment*, not the
   preferences.** In a synthetic economy where `a^SE` carries genuine signal, the model
   sorts correctly (entrepreneurs have high `a^SE`). But the pipeline never observes
   `a^SE` for non-entrepreneurs — it imputes it from `a^W` via the ρ-conditioning. That
   imputation collapses the signal: imputed wage-chooser `a^SE` (≈2.10) overlaps the real
   entrepreneurs' (≈2.31), where in truth they were well separated (1.80 vs 2.31). A model
   re-sorting on assigned abilities therefore cannot recover who is really an entrepreneur.
   (`06_sorting_and_imputation`)

## Script-by-script

| Script | Produces | Question it answers |
|---|---|---|
| `01_worker_types.R` | `archetypes_anatomy.png` | What does each worker type choose, and why (V/P/hours/regime)? |
| `02_state_heatmaps.R` | `state_heatmap_muy_w2_*`, `state_heatmap_muy_w1_noWW_*` | Which state wins across a 2-D characteristic plane, and how it shifts with each parameter? |
| `03_comparative_statics.R` | `comparative_statics.png` | How do aggregate population shares respond to each lever? |
| `04_mechanisms.R` | `mech_A..D_*.png` | The four core forces, each isolated. |
| `05_reform.R` | `reform_incidence.png` | Who switches when the micro ceiling M doubles? |
| `06_sorting_and_imputation.R` | `sorting_and_imputation.png` | Why does the estimation sort the wrong people into SE? |

## Notes / knobs

- `BASELINE_THETA` in `00_setup.R` is a *reasonable* preference vector with `delta_SE = 0`
  (not the estimated `theta_hat`, which is degenerate). Change it to explore.
- All inputs to `make_workers` are vectors — fan out any grid/population you like.
- Read-only on `../Data/`. Safe to delete `Outputs/` and regenerate.

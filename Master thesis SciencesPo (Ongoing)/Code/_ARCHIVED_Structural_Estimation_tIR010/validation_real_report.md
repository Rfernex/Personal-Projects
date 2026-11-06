=== PART 0: production estimate (theta_hat_full.json) ===
  gamma_se     1.2591 (spec ~1.490) CHECK
  gamma_MH    10.7923 (spec ~11.600) CHECK
  phi          0.7082 (spec ~0.758) match
  eta_w2       1.7786 (spec ~1.850) match
  eta_se       1.9507 (spec ~1.900) match
  S_L        233.3091 (spec ~195.000) CHECK
  S_H        325.6663 (spec ~360.000) CHECK
  tau          0.0448 (spec ~0.069) match
  lambda_L     2.2282 (spec ~2.300) match
  delta_sel   -0.4296 (spec ~-0.410) match
S WEAK-ID flagged: S_L,S_H
config: midpoint ability basis, varrho=0.23, sigma_cost=0.07 (calibrated), additive gamma_MH, 5 states (W,WW,WSE,SE,U; u_bar bisection), sigma_me=0, lambda_imp=1
REMINDER: S_L,S_H structurally unidentified -> every magnitude here is S-dependent and PROVISIONAL pending the Part 5 S sweep.

=== PART 1: ITS targets ===  five-state fitted-2019Q4 sum=0.9788
observed_Delta_s (fitted2019Q4 - pre_mean):
  SE        Delta=+0.0095 (SE 0.0015)
  WW        Delta=-0.0016 (SE 0.0008)
  WSE       Delta=+0.0025 (SE 0.0005)
  W         Delta=+0.0033 (SE 0.0022)
  U         Delta=-0.0147 (SE 0.0014)
  SE_micro  Delta=+0.0089 (SE 0.0008)
  SE_reel   Delta=+0.0007 (SE 0.0013)
  WSE_micro Delta=+0.0024 (SE 0.0004)

frame ready at 0.00h. M-flip ratio: BIC=2.053 BNC=2.108

=== PART 2: baseline (M0) and reform (M1) at S=(195,360), 0.00h ===
solved M0 at 0.03h
solved M1 at 0.07h
baseline shares: SE=0.0992 dual=0.0267 hybrid-of-dual=0.2733 W=0.8741 (in-sample anchors ~0.106/0.020/0.294)
Model_Delta_s: SE=+0.0002 dual=-0.0000 WSE=-0.0000 W=-0.0002 (U held fixed: model U is the calibrated outside option, 4-state choice)

=== PART 3: eligibility-cap incidence (baseline M0) ===
at-cap fraction among micro SE workers = 0.084
  turnover low : at-cap frac=0.000 (of micro mass 0.215)
  turnover mid : at-cap frac=0.000 (of micro mass 0.326)
  turnover high: at-cap frac=0.182 (of micro mass 0.459)
CAP mini-verdict: CAP-SLACK (cap barely binds at baseline; reform acts via regime-boundary crossings, response small, read with the flat-gradient miss)

=== PART 4: turnover/scale composition of induced SE+WSE entry ===  total induced mass=194279.2135
  turnover low : 0.0% of induced entry
  turnover mid : 0.0% of induced entry
  turnover high: 100.0% of induced entry
  sector class 1: 1.8% of induced entry
  sector class 2: 6.0% of induced entry
  sector class 3: 92.3% of induced entry
  induced entry in micro regime at M1: 100.0%
COMPOSITION mini-verdict: CONCENTRATED (high-turnover share of induced=100.0%) response sits where the ceiling bound

=== PART 5: S-robustness (re-run M0/M1 across the S band) ===
  S=(100,250) solved at 0.14h
  S=(300,450) solved at 0.22h
  S=(400,550) solved at 0.29h
S band results:
  S=(100,250): Model_dSE_SE=+0.0003 dSE_dual=-0.0000 at-cap=0.090 hi-turn-induced=100.0%
  S=(195,360): Model_dSE_SE=+0.0002 dSE_dual=-0.0000 at-cap=0.084 hi-turn-induced=100.0%
  S=(300,450): Model_dSE_SE=+0.0003 dSE_dual=-0.0000 at-cap=0.087 hi-turn-induced=100.0%
  S=(400,550): Model_dSE_SE=+0.0002 dSE_dual=-0.0000 at-cap=0.085 hi-turn-induced=100.0%
Model_Delta_s[SE] range over S band: [+0.0002, +0.0003] ; sign stable=TRUE

=== PART 6: compare, rank, verdict ===
SE  : model_Delta=+0.0002 observed_Delta=+0.0095 sign-agree=TRUE ratio=0.02
dual: model_Delta=-0.0000 observed_Delta=+0.0010 sign-agree=FALSE ratio=-0.01
ranking: model SE Delta=+0.0002 vs WSE Delta=-0.0000 -> model says SE>WSE ; aggregate ITS has SE(0.0095)>WSE(0.0025) -> SE>WSE
m11 carry-through: mean log SE earnings model 2.070 vs data 1.931 (over-predicts by 0.14 log pts)

VERDICT: CONDITIONAL GO
  reconcile in text: magnitude ratio 0.02 outside [0.5,2.0] (attenuation / base difference: model 4-state employed base vs ITS all-actives)

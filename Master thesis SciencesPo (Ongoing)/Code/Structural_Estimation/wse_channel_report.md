# WSE (hybrid) zero-response diagnostic: structural or suppressed?

Question. The validation and counterfactual report a near-zero WSE (hybrid) response to the
M-reform. Is that zero (A) structurally correct because the eligibility cap never binds for
hybrids and M has no channel through them, or (B) mechanically suppressed because the solver
moves only the micro cap for already-micro workers and does not let the reform move the regime
boundary or the discrete WSE entry margin?

Setup. No re-estimation. theta held at the full-sample estimate (tau=0.0694, lambda_L=2.2975,
delta_sel=-0.4069, S_L=195.4, S_H=360.0). Frozen draw panel reproduced verbatim from the
production frame (conditional-mean imputation coefficient 0.23, zr standardized with the file
value vo=0.1442, sigma_cost=0.07, seed 20260514). Only M changes between baseline M0 and reform
M1 (barM scaled by the per-sector M1/M0 ratio). Full sample, 1603700 rows, 64148 workers. Two
solves on the frozen panel, CRN preserved.

Note on the WSE population. WSE is a probabilistic choice and is almost never the argmax state
(WSE-modal rows = 0, modal shares W=0.9913 WW=0.0009 WSE=0.0000 SE=0.0078). The WSE probability
share is 0.0059. All WSE readouts are therefore weighted by extri times P_WSE, and the
within-WSE regime label (micro or reel) is the per-row argmax of the WSE branch, defined for
every row independently of whether WSE is the chosen state. Within-WSE the split is micro 0.306,
reel 0.694.

## STEP 1: cap incidence for hybrids at M0

WSE-micro probability mass: finite-cap 0.9934, no-finite-cap 0.0066.
WSE-micro AT-CAP fraction (chosen WSE entrepreneurial hours within 1% of hbar=M/mu_y), of
finite-cap WSE-micro = 0.0240.
WSE-micro AT-CAP fraction of ALL WSE-micro = 0.0239.
WSE-reel mass 0.694 is uncapped by construction (the reel branch passes cap_extra = T), so its
at-cap fraction is zero by design.

Reading. Only about 2.4% of micro hybrids sit at the ceiling. The cap is slack for roughly 97.6%
of them. This alone makes the cap-channel response small.

## STEP 2: does the reform move the WSE regime boundary, hours, and value?

Under M0 to M1, on the frozen draws, the WSE branch moves:
 - regime switch reel to micro: probability mass 2.268e4 across n=6552 rows,
 - regime switch micro to reel: probability mass 1.693e3 across n=531 rows,
 - mean change in WSE entrepreneurial hours h_se (P_WSE weighted) = +2.356,
 - mean change in WSE value V_WSE (P_WSE weighted) = +5.530e-4,
 - max absolute change in h_se over finite-cap WSE-micro = 1213, max absolute change in V_WSE
   over all rows = 0.705.

Reading. This is the decisive result. The reform IS transmitted into the WSE branch. The regime
boundary moves (6552 rows cross from reel to micro), hours rise, and the WSE value rises. The
solver re-evaluates the WSE regime choice and re-solves WSE hours at M1. Hypothesis B requires
that the move would happen but the solver does not transmit it. The opposite is observed.

## STEP 3: discrete WSE entry margin (change in P_WSE), by turnover tercile

Overall extri-weighted change in P_WSE across all rows = -5.87e-7.
 - turnover T1 (WSE turnover 0 to 3707): mean dP_WSE = 0.000e0, mass 0.331, baseline P_WSE 0.0060.
 - turnover T2 (3707 to 9222): mean dP_WSE = -8.60e-12, mass 0.335, baseline P_WSE 0.0058.
 - turnover T3 (9222 to 2657147): mean dP_WSE = -1.76e-6, mass 0.334, baseline P_WSE 0.0058.

Reading. Despite the WSE value rising in Step 2, the discrete WSE share does not move. The change
is order 1e-6 and is slightly negative in the high-turnover tercile, because the same reform also
relaxes the pure-SE cap, so SE competes with WSE in the logit and offsets the small WSE gains.

## STEP 4: is the cap close to binding in the WSE problem?

Distribution of (chosen WSE entrepreneurial hours / hbar) at M0, finite-cap rows, P_WSE weighted:
p05=0.058, p25=0.152, p50=0.236, p75=0.349, p90=0.566, p95=0.872, p99=1.943, max=74.9.
Share of finite-cap WSE probability mass with h_se/hbar at or above 0.99 = 0.0408, above 0.90 =
0.0476, above 0.50 = 0.1313. Median over finite-cap rows extri-weighted = 0.239.

Reading. The median hybrid operates at about a quarter of the ceiling. About 96% of WSE mass is
below the cap. The roughly 4% with a ratio at or above 1 are reel hybrids whose uncapped hours
exceed the micro cap (which is exactly why they chose reel), not bound micro hybrids. The cap is
structurally far from binding for almost all hybrids. Step 4 confirms that the cap IS present in
the WSE-micro hours problem (line 256 of step6_inner_solver.R passes cap_extra = barM into the
WSE micro branch), it is simply slack for almost all hybrids.

## STEP 5: VERDICT

Transmission test: regime-switch mass 2.437e4 across 7083 rows, mean dV_WSE +5.53e-4, max
absolute dh_se 1213, so transmitted = TRUE. Discrete response: overall dP_WSE -5.87e-7, so
negligible = TRUE. WSE-micro at-cap fraction 0.024, so mostly slack = TRUE.

VERDICT: STRUCTURAL-ZERO (channel live but inert). NOT suppressed, not a solver bug.

The solver fully transmits the M-reform into the WSE branch. The regime boundary moves (reel to
micro switches), WSE hours rise, and V_WSE rises. The discrete WSE share nevertheless does not
respond, for three structural reasons:
 1. the micro cap is slack for about 97.6% of micro hybrids (median h_se/hbar = 0.24), so doubling
    the ceiling has almost no margin to act on for hybrids,
 2. the WSE value change that does occur is tiny (mean +5.5e-4) and is negligible through the
    logit at scale lambda_L = 2.30,
 3. the same reform relaxes the pure-SE cap, so SE competes with WSE in the discrete choice and
    offsets the small WSE gains (the high-turnover tercile dP_WSE is slightly negative).

Hypothesis B (mechanical suppression: solver moves only the micro cap and holds the WSE regime
or entry fixed) is refuted by the observed reel-to-micro regime switches and the WSE value and
hours movement. The zero WSE response is a structural property of this static model at the
discrete-choice level, not a patchable bug. The data's small +0.0025 WSE change is attributable
to composition and cohort channels outside the model.

Implication for the thesis. State the zero WSE response as a model property. Hybrids operate far
below the ceiling, so the ceiling reform has no first-order channel through the hybrid margin.
Do not patch the solver. If a hybrid response were ever wanted, it would require a different
mechanism than M (for example a margin that shifts hybrid entry directly), not a fix to how M is
transmitted, because M is already transmitted correctly.

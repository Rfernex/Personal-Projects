# Basis reconciliation and 1-D delta_sel pre-check

Theta held at converged values, except varrho set to 0.23 and delta_sel re-estimated alone. CRN preserved by reconstructing the stored standard normals.

## Setup: converged theta, baseline draws, functions
baseline varrho=0.1442 ; delta_sel_old=-0.5328 ; lambda_L=2.1250 ; m11_data=1.9309
DEVIATION (printed): varrho is changed from 0.1442 to 0.23 per the brief. ability_params_v3.json used (file the draws were built from).
BEFORE: deterministic (lambda->0) SE argmax share = 0.0053 (brief expects approx 0.005)
## STEP 1(a)  varrho = 0.23, CRN-preserving re-draw of a^SE
CRN check: max|reconstructed - stored| log a^SE over drawn workers = 8.88e-16 (must be ~0)
## STEP 1(b)  Reconcile the SE-ability basis (common reference R_SE)
common reference R_SE (extri-weighted mean drawn log a^SE, full panel, varrho=0.23) = 2.1571
G_model (selection-weighted mean 2.5145 - R_SE) = 0.3574  [sign 1]
G_data  (observed SE mean 1.9309 - R_SE)        = -0.2262  [sign -1]
OLD per-cell gap [mean obs - mu_SE^k]: median=-0.296 range [-0.600,-0.081] (near-uniform offset = the basis artifact, now removed by using R_SE for both sides)
like-with-like sign test on the common reference: signs still DISAGREE (see interpretation)
## STEP 2  Re-estimate delta_sel alone (1-D), varrho=0.23, other params fixed
delta_sel_old = -0.5328   ->   delta_sel_new = -0.5841   (1-D match of m11, with entry feedback)
objective at (varrho=0.23, delta_sel_new) = 1740.5   vs baseline 1728.7
deterministic SE argmax share: BEFORE=0.0053  AFTER=0.0047  (brief threshold for GREEN: AFTER>0.02)
within sector-by-cell sorting gradient AFTER = 0.07215  (must stay strictly positive)
## STEP 3  Verdict
conditions: |delta_sel_new|<0.25 : FALSE (0.584) ; det SE>0.02 : FALSE (0.0047) ; gradient>0 : TRUE (0.07215) ; obj<=1728.7+25 : TRUE (1740.5)

VERDICT: AMBER
  -> the SE-share noise-support is structural, not a basis artifact. Proceed to the real-sample run anyway, disclose it as a limitation, and lean on the cost ratio rather than levels in the counterfactual.

Four numbers: delta_sel_old=-0.533 delta_sel_new=-0.584 | det SE before=0.0053 after=0.0047 | objective=1740.5 (base 1728.7) | gradient after=0.07215

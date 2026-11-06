# SE-margin decomposition: setup cost S versus flat returns

Theta held at converged values. varrho=0.23 (re-drawn CRN-preserving), delta_sel=-0.584 (reconciled 1-D), all else at stage 5. S zeroed only in the counterfactual. No re-draw in the S step.

## Setup (converged reconciled config)
config: varrho 0.23 (baseline 0.1442), delta_sel=-0.5841, lambda_L=2.1250, S_L=169 S_H=326 (hours-equivalent)
DEVIATION (printed): D is computed at the (worker,draw) row level, not collapsed per worker, so the share(D>0) reproduces the deterministic SE argmax share exactly. ability_params_v3.json used.
CRN check: max|reconstructed - stored| over drawn = 8.88e-16
## STEP 1  Decompose the deterministic SE gap
D = V_SE - max(V_W,V_WW,V_WSE), extri-weighted over (worker,draw):
  median=-5.847  IQR=[-7.050, -4.634]  share(D>0)=0.0047  (confirms deterministic SE share ~0.005: yes)
near-margin rows (D in [-2,0]): 1305 of 50000, extri-weight 0.027
  median setup-cost piece  (V_SE gain from S->0)  = 0.287 utils
  median residual gap after S->0 (D at S=0)        = -1.220 utils
  reading: of the median near-margin gap -1.478, S accounts for 0.287 and flat returns leave -1.220 still below the margin.
## STEP 2  Counterfactual S_L=S_H=0 (no re-estimation, CRN preserved)
deterministic (lambda->0) SE argmax share : before=0.0047  after=0.0058
logit SE share at lambda_L=2.13            : before=0.0795  after=0.0875  (brief reference before approx 0.082)
within sector-by-cell sorting gradient after = 0.07888 (must stay positive)
## STEP 3  Verdict
deterministic SE after S->0 = 0.0058  (SETUP-DRIVEN if >0.03 ; RETURNS-FLAT if <0.015)

VERDICT: RETURNS-FLAT
  -> entrepreneurial returns are genuinely flat in this data. The observed SE rate cannot be reproduced by deterministic returns. Frame the thesis as modeling the margin of response rather than the level of self-employment, and proceed to the real run on that framing.

Six numbers: D median=-5.847 share(D>0)=0.0047 | det SE before=0.0047 after=0.0058 | logit SE before=0.0795 after=0.0875 | gradient after=0.07888

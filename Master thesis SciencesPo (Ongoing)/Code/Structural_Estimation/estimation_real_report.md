---
output:
  pdf_document: default
  html_document: default
---
# Production two-step GMM, 3000-individual subsample (confirmation run)

DEVIATION (printed per hard rules): per user direction this is a 3000-individual SUBSAMPLE confirmation run, not the full 64,148-individual sample. Data moments, the B=500 bootstrap weight (resampling individual_id within the subsample), and the model simulation are all on the same seed-20260514 subsample. N=3000 for sandwich SEs. This supersedes PART 0.1.

## PART 0  Verify and subsample
converged theta (warm start): gamma_se=1.210 gamma_MH=10.180 phi=0.746 eta_w2=1.675 eta_se=1.946 S_L=169.100 S_H=325.563 tau=0.275 lambda_L=2.125 delta_sel=-0.533
calibrated: sigma=0.90 eta_w1=2.130 a=1.56e-10 u_bar(recal later) kappa=2.5 rho_12=-0.0056 ; sigma_me=0 ; lambda_imp(CCL)=1 ; additive gamma_MH (verified) ; 5-state (U via bisection)
subsample: 3000 individuals, 75000 (worker,draw) rows, R=25
## PART 1  Lock varrho=0.23, CRN re-draw, freeze
varrho: file=0.1442 -> locked 0.23 (WSE-based). printed change.
CRN check: max|reconstructed - stored| over drawn = 8.88e-16
5-worker sanity (state, log_aW, log_aSE): SE/1.70/-1.05 ; W/2.37/2.61 ; WSE/2.98/3.10 ; WW/2.18/1.98
data moments (subsample) and B=500 bootstrap weight built. cond(S_hat)=2.54e+03
## PART 2  Stage-1 GMM (diagonal weight), warm + 4 Sobol (leaner confirmation)
stage-1 objective: warm=133.4 best=128.6 ; multistart spread [133.4, 3478] ; #starts within 5% of best=1
## CHECKPOINT  stage-1 moment table
#   moment                    model       data |g|/bootSE      tag 
m1  Solo SE share            0.0838     0.0917       1.35  trusted
m2  Dual share (WW+WSE)      0.0279     0.0250       1.04  trusted
m3  Hybrid (WSE) share of dual     0.2603     0.2504       0.20  trusted
m4  Var log 2nd-job hours (WW)     0.0798     0.8266       4.47 known-miss
m5  Var log SE hours         0.0037     0.3641       4.73 known-miss
m6  Mean log SE hours (micro)     7.7270     7.1545       5.58  trusted
m7  Mean log SE hours (reel)     7.6851     7.7515       1.49  trusted
m8  Micro share: goods sales     0.0000     0.2080       3.83 known-miss
m9  Micro share: services     0.3703     0.2272       3.86  trusted
m10 Micro share: liberal/BNC     0.3966     0.1890       4.08  trusted
m11 Mean log SE earnings     1.9803     1.7777       1.90  trusted
trusted moments missing by >2 bootstrap SE: 3 (halt gate fires at >=3)

[STOP] stage-1 halt gate: 3 trusted moments miss by >2 SE. See table above.

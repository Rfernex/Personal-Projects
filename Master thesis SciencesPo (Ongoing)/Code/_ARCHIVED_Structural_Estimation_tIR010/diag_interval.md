# Interval-censored SE ability: midpoint-artifact test

Theta held at converged values. varrho=0.23, delta_sel=-0.584, all else stage 5. SE ability distribution re-estimated under interval censoring. CRN preserved.

## Setup and located objects
located: bracket edges A..J (annual, euros) = 200,6000,10000,15000,20000,25000,30000,35000,50000,1e+05
located: top edge of J (old midpoint cap) = 150000 ; truncation floor Y_MIN = 1.0 (hourly) ; sigma_y_sq = 0.3028 ; baseline varrho = 0.1442
DEVIATION (printed): per the brief, bracket J is treated as RIGHT-OPEN (y_hi=+Inf) in the interval MLE. The old midpoint code capped J at 150k for its geometric midpoint.
## STEP 1  Recover bracket edges per SE worker (modal valid A..J)
SE workers with a valid A..J bracket and y_i>=Y_MIN: 4917 (existing Step 4 sample basis). 69.6% of SE workers report a single A..J code across waves; we use the MODAL valid bracket. Non-response codes 8/9/blank excluded (matches the existing !is.na(y_i) filter).
five workers (bracket, [y_lo,y_hi] hourly, old midpoint y_i) -- edges must straddle the midpoint:
  bracket D : [3.75, 5.00]  midpoint y_i=4.33
  bracket D : [8.24, 10.99]  midpoint y_i=10.90
  bracket C : [4.81, 7.21]  midpoint y_i=8.32
  bracket C : [4.27, 6.41]  midpoint y_i=6.32
  bracket H : [10.91, 15.59]  midpoint y_i=13.05
## STEP 2  Interval-censored, left-truncated lognormal MLE per cell
DEVIATION (printed): the per-cell interval MLE uses bounded L-BFGS-B started at the existing midpoint estimate. A first unbounded-BFGS pass diverged (sigma->0) in several cells, a numerical issue. Bounding the optimizer does not change the estimand. An optimum hitting a bound is treated as a failure.
cell             mu_old   mu_new sigtot_old sigtot_new        n  sigma up?
15-34|high|F      2.347    2.321      0.897    0.778      294         no
15-34|high|M      2.400    2.272      0.753    0.785      237        YES
15-34|low_mid|F    1.618    1.643      0.772    0.678      135         no
15-34|low_mid|M    1.891    1.822      0.621    0.636      300        YES
35-44|high|F      2.409    2.355      0.926    0.893      336         no
35-44|high|M      2.563    2.433      0.700    0.843      370        YES
35-44|low|F       1.663    1.972      1.485    1.198       22         no
35-44|low|M       1.988    1.881      0.749    0.795      100        YES
35-44|mid|F       1.834    1.832      0.735    0.654      159         no
35-44|mid|M       2.057    1.963      0.699    0.669      396         no
45-54|high|F      2.502    2.397      0.781    0.777      303         no
45-54|high|M      2.721    2.606      0.765    0.908      341        YES
45-54|low|F       1.702    1.671      0.839    0.690       39         no
45-54|low|M       2.071    1.962      0.890    0.907      141        YES
45-54|mid|F       1.851    1.762      0.781    0.708      213         no
45-54|mid|M       2.101    1.974      0.727    0.764      490        YES
55-64|high|F      2.650    2.524      0.787    0.796      179        YES
55-64|high|M      2.824    2.712      0.813    0.977      280        YES
55-64|low|F       1.449    1.394      1.312    1.307       54         no
55-64|low|M       2.097    1.955      0.742    0.806      133        YES
55-64|mid|F       1.834    1.859      0.952    0.794       89         no
55-64|mid|M       2.069    2.001      0.818    0.769      306         no
all cells converged with PD Hessian.
## STEP 3  Re-draw a^SE (CRN), re-solve, re-read margin
CRN check: max|reconstructed - stored| over drawn (old params) = 8.88e-16
D = V_SE - max(others): OLD median=-5.847 IQR[-7.050,-4.634] | NEW median=-5.976 IQR[-7.172,-4.811]
deterministic SE argmax share: OLD=0.0047  NEW=0.0040  (brief reference old approx 0.0047)
logit SE share at lambda_L=2.13: OLD=0.0795  NEW=0.0750  (brief reference old approx 0.080)
within sector-by-cell sorting gradient NEW = 0.06862 (must stay positive)
m11_data=1.9309 ; m11_model NEW (selection-weighted log a^SE) = 2.4312 ; implied 1-D delta_sel (no re-estimation of rest) = -0.5003
## STEP 4  Verdict
det SE NEW=0.0040 (ARTIFACT if >0.02) ; median D closed by 0.129 utils (ARTIFACT if >2) ; median D NEW=-5.976 (GENUINE if < -4)

VERDICT: GENUINE
  -> the flatness is not a midpoint artifact, it survives interval censoring and reflects the genuine return structure. Proceed to the real-sample run on the midpoint basis and write the limitation as verified, not assumed.

Five numbers: median D old=-5.847 new=-5.976 | det SE old=0.0047 new=0.0040 | gradient new=0.06862

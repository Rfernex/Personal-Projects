# Pareto tail-index fit for entrepreneurial revenue (bracketed revent)
located bracket edges (annual euros), J right-open at floor 100000:
## STEP 1  Bracket structure and extri-weighted counts
solo SE workers with a valid A..J bracket: 5493 , WSE-with-observed-revenue: 10
bracket | lo | hi | extri(SE) | extri(SE+WSE) | share(SE+WSE)
  A |     200 |      6000 |     713564.1 |     716531.6 | 0.2282
  B |    6000 |     10000 |     283445.8 |     284047.9 | 0.0905
  C |   10000 |     15000 |     375155.4 |     375155.4 | 0.1195
  D |   15000 |     20000 |     353145.9 |     353145.9 | 0.1125
  E |   20000 |     25000 |     340079.4 |     340923.0 | 0.1086
  F |   25000 |     30000 |     204577.8 |     205587.7 | 0.0655
  G |   30000 |     35000 |     216133.9 |     217207.0 | 0.0692
  H |   35000 |     50000 |     289634.8 |     289634.8 | 0.0923
  I |   50000 |    100000 |     261895.3 |     261895.3 | 0.0834
  J |  100000 |      +Inf |      95476.3 |      95476.3 | 0.0304
total extri mass: SE=3133108.6 , SE+WSE=3139605.0
CONFIRM top bracket J is right-open with floor = 100000 euros (annual). Its observed mass share = 0.0304
## STEP 2  Pareto tail fit to closed upper brackets (exclude open J)
survival S(t)=P(rev>t) at internal edges (t=100k is the open-J floor, the prediction target):
  t=   6000 : S=0.77178  logt=8.700 logS=-0.259
  t=  10000 : S=0.68130  logt=9.210 logS=-0.384
  t=  15000 : S=0.56181  logt=9.616 logS=-0.577
  t=  20000 : S=0.44933  logt=9.903 logS=-0.800
  t=  25000 : S=0.34074  logt=10.127 logS=-1.077
  t=  30000 : S=0.27526  logt=10.309 logS=-1.290
  t=  35000 : S=0.20608  logt=10.463 logS=-1.579
  t=  50000 : S=0.11383  logt=10.820 logS=-2.173
  t= 100000 : S=0.03041  logt=11.513 logS=-3.493 <- PREDICTED (excluded)

FIT A (all 8 closed upper-bracket thresholds 6k..50k):
  alpha_hat = 0.8808 (SE 0.1268) , intercept=7.697 , R2=0.8894 , thresholds=6000,10000,15000,20000,25000,30000,35000,50000
FIT B (upper-tail thresholds 20k..50k, 5 points -- the brackets nearest the ceilings):
  alpha_hat = 1.5090 (SE 0.0816) , intercept=14.196 , R2=0.9913 , thresholds=20000,25000,30000,35000,50000

LINEARITY check (full-fit log-log residuals): max|resid|=0.3398 , residuals=-0.293,+0.032,+0.196,+0.226,+0.146,+0.093,-0.060,-0.340
  slope drift: alpha(lower half 6k-20k)=0.438 vs alpha(upper half 25k-50k)=1.613 , curvature(alpha_up - alpha_lo)=+1.175
  log-log approximately linear (R2>0.97, max|resid|<0.25, |curvature|<0.6): FALSE

CENTRAL alpha_hat (upper-tail fit) = 1.5090 (SE 0.0816)
## STEP 3  Consistency check vs observed open-bracket mass
observed top-bracket (J) mass share above 100000 = 0.03041
predicted S(100k) from upper-tail fit = 0.04170 , ratio observed/predicted = 0.729
predicted S(100k) from full fit       = 0.08683 , ratio observed/predicted = 0.350
mass-matched FATTER anchor: alpha between 50k and 100k from observed masses = 1.9042  (S(50k)=0.11383, S(100k)=0.03041)
observed top mass materially exceeds Pareto prediction (ratio>1.15): FALSE -> fitted tail coherent with the data
## STEP 4  Proposed scenario band (report only, NOT run)
anchor for the band: S(50k)=0.11383 (empirical) , S(t)=S(50k)*(t/50k)^(-alpha) for t>=50k
NOTE: 33.2k is below the 50k anchor (inside the observed body), so its share is the empirical S(33.2k)=0.27526 and is alpha-independent. Reported per-alpha shares below use the Pareto extrapolation consistently for comparability.

alpha scenario | value | share>33.2k | share>70k | share>82.8k | share>170k
  thinner +2SE         1.6721 | 0.22574 | 0.06485 | 0.04897 | 0.01471
  thinner +1SE         1.5906 | 0.21832 | 0.06665 | 0.05103 | 0.01625
  central              1.5090 | 0.21115 | 0.06851 | 0.05317 | 0.01796
  fatter -1SE          1.4274 | 0.20421 | 0.07041 | 0.05541 | 0.01984
  fatter -2SE          1.3458 | 0.19751 | 0.07237 | 0.05773 | 0.02193
  mass-matched fatter.J 1.9042 | 0.24824 | 0.05998 | 0.04356 | 0.01107

reform margin per sector (mass between OLD and NEW ceiling = potentially un-constrained), central alpha=1.5090:
  BIC: S(82.8k)-S(170k) = 0.05317 - 0.01796 = 0.03521
  BNC: S(33.2k)-S(70k)  = 0.27526 - 0.06851 = 0.20675  (33.2k via empirical body, 70k via tail)
## STEP 5  Verdict
Pareto linearity OK = FALSE , top-mass consistency ratio = 0.729 (in [0.7,1.5] = TRUE)
VERDICT: Pareto is a POOR tail model here (non-linear log-log: R2=0.8894, max|resid|=0.3398, curvature=+1.175). Do NOT force a Pareto sweep. Recommend a lognormal upper tail (the production ability step already fits a left-truncated lognormal per cell) or a direct mass-reallocation sweep that moves observed open-bracket mass without assuming Pareto.

ECHO: alpha_hat=1.5090 (SE 0.0816) , consistency ratio=0.729 , mass-matched alpha=1.9042 , band={thin 1.672/1.591, central 1.509, fat 1.427/1.346}

Step 8.1 ITS targets build. Denominator: all-actives five-state base (acteu in {1,2}, age 15-64, AZ excluded, U included). Classification mirrors main.R verbatim.
read 2004334 EEC rows over 2015-2019 (raw, pre-filter)
all-actives base: 990994 person-quarter rows, 20 quarters, 275367 unique individuals
eight series: W, WW, WSE, SE, U, SE_reel, SE_micro, WSE_micro

20 x 8 quarterly weighted-share table (fractions):
t	W	WW	WSE	SE	U	SE_reel	SE_micro	WSE_micro
1	0.7591	0.0324	0.0055	0.0738	0.1084	0.0575	0.0163	0.0037
2	0.7686	0.0309	0.0060	0.0737	0.1011	0.0573	0.0164	0.0037
3	0.7723	0.0296	0.0055	0.0727	0.0998	0.0564	0.0163	0.0036
4	0.7634	0.0305	0.0054	0.0736	0.1060	0.0574	0.0162	0.0032
5	0.7628	0.0297	0.0060	0.0741	0.1075	0.0579	0.0162	0.0035
6	0.7735	0.0294	0.0058	0.0746	0.0963	0.0580	0.0165	0.0035
7	0.7719	0.0293	0.0056	0.0763	0.0964	0.0580	0.0183	0.0036
8	0.7660	0.0287	0.0058	0.0747	0.1040	0.0573	0.0174	0.0039
9	0.7685	0.0295	0.0056	0.0753	0.1005	0.0572	0.0181	0.0040
10	0.7759	0.0297	0.0062	0.0769	0.0903	0.0578	0.0191	0.0042
11	0.7773	0.0285	0.0061	0.0758	0.0926	0.0572	0.0186	0.0039
12	0.7764	0.0296	0.0057	0.0766	0.0924	0.0575	0.0190	0.0039
13	0.7676	0.0310	0.0064	0.0757	0.0991	0.0572	0.0185	0.0046
14	0.7730	0.0310	0.0064	0.0786	0.0899	0.0582	0.0203	0.0042
15	0.7726	0.0317	0.0067	0.0781	0.0910	0.0568	0.0213	0.0040
16	0.7702	0.0308	0.0072	0.0785	0.0929	0.0563	0.0222	0.0048
17	0.7674	0.0306	0.0075	0.0803	0.0935	0.0582	0.0221	0.0053
18	0.7753	0.0294	0.0077	0.0830	0.0836	0.0586	0.0244	0.0055
19	0.7739	0.0283	0.0081	0.0824	0.0859	0.0582	0.0242	0.0061
20	0.7716	0.0278	0.0082	0.0850	0.0864	0.0578	0.0272	0.0061

adding-up (W+WW+WSE+SE+U) per quarter: min=0.9786 max=0.9806
CHECKPOINT adding-up PASS (all quarters in [0.97,1.0]); residual=0.0194..0.0214 unclassifiable

fitting four-term ITS per series (fit_indiv_lm, cluster=individual_id, HC1):
  W         fitted2019Q4=0.7730 (delta SE 0.0022) pre_mean=0.7697  xcheck|d|=6.88e-15  Delta_s=+0.0033
  WW        fitted2019Q4=0.0282 (delta SE 0.0008) pre_mean=0.0298  xcheck|d|=4.09e-16  Delta_s=-0.0016
  WSE       fitted2019Q4=0.0083 (delta SE 0.0005) pre_mean=0.0058  xcheck|d|=7.46e-17  Delta_s=+0.0025
  SE        fitted2019Q4=0.0844 (delta SE 0.0015) pre_mean=0.0748  xcheck|d|=4.44e-16  Delta_s=+0.0095
  U         fitted2019Q4=0.0849 (delta SE 0.0014) pre_mean=0.0996  xcheck|d|=2.50e-16  Delta_s=-0.0147
  SE_reel   fitted2019Q4=0.0581 (delta SE 0.0013) pre_mean=0.0575  xcheck|d|=1.39e-17  Delta_s=+0.0007
  SE_micro  fitted2019Q4=0.0263 (delta SE 0.0008) pre_mean=0.0174  xcheck|d|=1.42e-16  Delta_s=+0.0089
  WSE_micro fitted2019Q4=0.0061 (delta SE 0.0004) pre_mean=0.0037  xcheck|d|=4.42e-17  Delta_s=+0.0024

residual diagnostic (aggregate 4-term fit, 20 points): max|resid| vs 2*resid-SD per series:
  W         max|resid|=0.0067  2*SD=0.0072  ok
  WW        max|resid|=0.0015  2*SD=0.0013  FLAG (outside band)
  WSE       max|resid|=0.0004  2*SD=0.0004  ok
  SE        max|resid|=0.0014  2*SD=0.0015  ok
  U         max|resid|=0.0063  2*SD=0.0074  ok
  SE_reel   max|resid|=0.0013  2*SD=0.0011  FLAG (outside band)
  SE_micro  max|resid|=0.0010  2*SD=0.0011  ok
  WSE_micro max|resid|=0.0006  2*SD=0.0005  FLAG (outside band)

observed_Delta_s (fitted2019Q4 - pre_reform_mean), sign expectation SE/SE_micro/WSE/WSE_micro POSITIVE:
  W         Delta_s=+0.0033
  WW        Delta_s=-0.0016
  WSE       Delta_s=+0.0025
  SE        Delta_s=+0.0095
  U         Delta_s=-0.0147
  SE_reel   Delta_s=+0.0007
  SE_micro  Delta_s=+0.0089
  WSE_micro Delta_s=+0.0024

residual-band flags: WW,SE_reel,WSE_micro
OUTPUT written: /Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation/Data/its_fitted_2019q4.csv

## Deviations (flagged per the hard rules)

1. Classifier reproduced verbatim (the authorized option 2). The estimation's state classifier
is inline in main.R and not importable, so it was reproduced verbatim in a new standalone file
Code/Empirical_Analysis/utils/state_classifier_standalone.R, reviewed line by line against
main.R lines 134-277 (micro_type, indep_type, the AZ exclusion, occupation_state). main.R was
not modified. This is a deliberate duplication, flagged here rather than done silently.

2. HC1 versus HC0. The reused estimator fit_indiv_lm defaults to vcovCL type HC0. The locked
plan asks for HC1, so the delta-method SE uses sandwich::vcovCL(model, cluster=individual_id,
type="HC1") computed on the same reused lm fit. HC1 is HC0 times n/(n-k), a small-sample
rescale. The point estimates are identical, only the SE scale differs marginally.

3. Denominator rebuilt on the all-actives five-state base. Shares are sum(extri in state) over
sum(extri over all actives that quarter), acteu in {1,2}, U included, age 15-64, AZ excluded on
both NAF fields, classification not used as a sample-selection filter (unclassifiable rows stay
in the denominator as the residual). This matches build_panel's On_All_Actives logic and the
structural model's five-state base. Shares are fractions (0 to 1), not percent, to match the
model shares the validation compares against.

4. Residual-band flags (report-only, marginal). WW, SE_reel, WSE_micro have max absolute
residual slightly above two residual SDs in the aggregate 20-point fit. These are tiny-magnitude
series (all residuals below 0.0015 in share units), and with 20 points the largest residual sits
near two SDs by chance, so these are conservative flags from a max-residual proxy rather than the
LOESS, not evidence of misspecification. The two load-bearing series SE and SE_micro are within
band.

## Verdict

BUILD COMPLETE. its_fitted_2019q4.csv written with eight rows on the validation-keyed labels.
Adding-up check PASS (0.9786 to 0.9806 per quarter). Individual-versus-aggregate cross-check
PASS for all eight series (|difference| < 1e-14). The four reform-margin series carry the
expected POSITIVE sign: SE +0.0095, SE_micro +0.0089, WSE +0.0025, WSE_micro +0.0024. The signal
is concentrated in the micro channel (SE_reel essentially flat at +0.0007), and unemployment
falls (-0.0147), both consistent with a ceiling relaxation pulling people into micro
self-employment. The validation can now consume this file.

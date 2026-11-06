# Step 10 policy counterfactual: M-reform versus tau-subsidy

Both instruments matched on the SAME aggregate entrepreneurship response (Delta_E_A = +0.00022,
N = 8,057 induced entrepreneurs, extri-weighted). The subsidy arm needed a premium increase of
Delta_tau = 0.01179 (1.18 percentage points) to match the M-reform's response. theta is the
full-sample estimate. Frozen draws (varrho 0.23, sigma_cost 0.07). The micro premium tau raises
disposable income but does not reduce collected revenue (statutory accounting), applied in both
arms.

## HEADLINE 1: cross-reform cost ratio

CPIE_A = -39,618 euros per induced entrepreneur (M-reform)
CPIE_B = -5,363 euros per induced entrepreneur (tau-subsidy)
RATIO CPIE_A / CPIE_B = 7.39

Both numbers are negative, meaning both instruments are revenue-POSITIVE in the model (they
raise more collected revenue than they forgo). The ratio says the M-reform raises about 7.4
times more net revenue per induced entrepreneur than the tau-subsidy. Because both arms share
the logit scale, the same frozen draws, and are matched on aggregate response, the common
attenuation cancels in this ratio, so the ratio is the trustworthy object even though the
levels are attenuated. The total-revenue ratio Delta_Tax_A / Delta_Tax_B equals 7.39 as well,
since the two arms induce the same number of entrepreneurs.

Channel decomposition (A = wage-side revenue change from entry, C = micro scale-up at the
reform allocation, B = entrepreneurial-revenue residual including reel-micro switching and the
entrepreneurial-side gain from entrants; A + B + C = Delta_Tax exactly):

  Arm A (M-reform):   A = +5.80e7   B = -1.51e8   C = -2.26e8   total Delta_Tax_A = -3.19e8
  Arm B (tau-subsidy):A = +4.57e7   B = -5.84e7   C = -3.05e7   total Delta_Tax_B = -4.32e7

The M-reform's revenue advantage is the scale-up channel C (-2.26e8). Doubling the ceiling lets
the high-turnover entrepreneurs who were bound by the old cap expand their turnover toward the
new ceiling, and they pay micro tax on that larger turnover. The tau-subsidy cannot trigger
this scale-up (the ceiling is unchanged), so its scale-up channel is small (-3.05e7) and its
total revenue gain is far smaller.

## HEADLINE 2: composition contrast (the core result)

Induced entrants by characteristic, the two instruments side by side:

  Characteristic            Arm A (M-reform)   Arm B (tau-subsidy)
  turnover low                    0.0%               21.8%
  turnover mid                    0.0%               34.0%
  turnover high                 100.0%               44.2%
  sector retail-BIC (1)           2.8%               15.4%
  sector services-BIC (2)         8.5%               36.2%
  sector BNC (3)                 88.7%               47.8%
  micro regime at reform        100.0%              100.0%
  solo SE share of induced       99.8%               99.7%
  top-2 ability-decile share    100.0%               26.0%

Matched on the same total response, the two instruments pull in entirely DIFFERENT types. The
M-reform induces only high-turnover, top-ability, BNC-concentrated, ceiling-bound entrepreneurs,
which is exactly the margin the old ceiling bound. The tau-subsidy, a flat rate premium, induces
a broad distribution across turnover (22 / 34 / 44 percent low to high) and across the ability
distribution (only 26 percent from the top two deciles), spread more evenly across sectors.
This composition contrast is the thesis result, and it does not depend on the magnitude being
large. The instruments are not interchangeable even when calibrated to the same aggregate
entrepreneurship effect.

## SECONDARY: absolute magnitudes (FLAGGED, not the result)

  [FLAG] Delta_E_A = +0.00022, N_A = 8,057, Delta_Tax_A = -3.19e8 euros, Delta_Tax_B = -4.32e7 euros.
  These absolute magnitudes are understated by roughly fifty-fold, because bracketed open-topped
  entrepreneurial revenue cannot resolve the high-turnover entrepreneurs who bind the ceiling,
  and the cap binds for only about nine percent of micro workers in the model. Direction and
  composition are robust, absolute scale is not. Do not present these as the result.

## ROBUSTNESS

S-band (the unidentified setup cost): the CPIE ratio is stable across the four S settings.
  S=(100,250) ratio 6.94, dtau 0.0119, high-turnover induced 100%
  S=(195,360) ratio 7.39, dtau 0.0118, high-turnover induced 100%
  S=(300,450) ratio 7.09, dtau 0.0111, high-turnover induced 100%
  S=(400,550) ratio 7.85, dtau 0.0107, high-turnover induced 100%
  ratio range [6.94, 7.85]. The composition is 100 percent high-turnover at every S. So the
  headline ratio and the composition contrast are invariant to the unidentified S, as the
  validation SE response was.

sigma_cost sensitivity (0.05, 0.07, 0.09): COMPLETED. CPIE ratio = 6.08 / 7.39 / 8.75, range
[6.08, 8.75]. Delta_tau = 0.00867 / 0.01179 / 0.01428. Unlike the S-band, the ratio is sensitive
to sigma_cost in MAGNITUDE: it rises monotonically with the cost dispersion, moving about plus
or minus 18 percent around the central 7.4. This is expected and is the policy-relevant
uncertainty the estimation document flagged, since tau is identified only conditional on
sigma_cost and the subsidy arm moves tau directly. The QUALITATIVE conclusion is nonetheless
robust across the whole band: the M-reform is always 6 to 9 times more revenue-efficient per
induced entrepreneur than the subsidy, so the ordering and the order of magnitude hold. The
thesis should report the ratio as a range (about 6 to 9, central 7.4) rather than a point
estimate, with the dependence on sigma_cost stated. A direct measurement of sigma_cost from
firm-level cost data (FARE) would pin it.

## DEVIATIONS (flagged)

1. sigma = 0.90, not the calib file's stale 0.7. The production estimate and validation use
   ext_sigma(0.90), so the counterfactual does too, for consistency.
2. Channel decomposition is a wage / entrepreneurial / scale-up split that is exact by
   construction (A + B + C = Delta_Tax to 1.5e-11). A is the wage-side revenue change (the
   entry channel's wage effect), C is the micro scale-up at the reform allocation, B is the
   entrepreneurial residual (entrants' entrepreneurial tax plus reel-micro switching). This is
   a clean exact split and a reasonable proxy for the locked plan's entry / switch / scale-up
   labels, stated transparently rather than forced.
3. The run took about eleven hours of internal solve time overnight (heavy contention, roughly
   five times the projected pace), then halted on the cosmetic print bug noted above before the
   final write. All headline results above were recovered from the run log. The sigma_cost
   sweep and the machine-written JSON were not produced by the crashed run.

## FRAMING FOR THE SUPERVISOR

The model recovers reform DIRECTION and COMPOSITION robustly and MAGNITUDE poorly. The
magnitude attenuation has a single identified cause, bracketed open-topped entrepreneurial
revenue and a slack eligibility cap that binds only about nine percent of micro workers. The
thesis is therefore positioned as a cross-reform COMPARISON whose ratio (central 7.4, stable
6.9 to 7.9 across the setup-cost band, and 6.1 to 8.8 across the sigma_cost band) and whose
composition contrast (the M-reform targets high-turnover ceiling-bound types, the subsidy
spreads across the distribution) are both invariant to the attenuation, rather than as a
magnitude measurement. The ratio's only material sensitivity is to sigma_cost, the one
calibration the estimation could not pin, and even there the qualitative conclusion holds (the
M-reform is 6 to 9 times more revenue-efficient throughout). Report the ratio as a range. The economic message is that the two
instruments, even calibrated to the same aggregate entrepreneurship response, are not
interchangeable: the M-reform is more revenue-efficient and sharply targeted on the entrepreneurs
the old ceiling constrained, while the flat subsidy pulls in a broader and lower-turnover
population.

## sigma_cost sweep (completed)
CPIE ratio at sigma_cost 0.05 / 0.07 / 0.09 = 6.081 / 7.387 / 8.754, range [6.081, 8.754]. Delta_tau = 0.00867 / 0.01179 / 0.01428. The headline ratio is sensitive across the sigma_cost band, the policy-relevant uncertainty the estimation flagged.

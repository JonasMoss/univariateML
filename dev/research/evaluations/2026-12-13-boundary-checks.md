# Numerical checks for moving endpoints and convolution limits

13 December 2026. Use NumPy and SciPy from the repository root.
Both programs set seed 20261213. The [Tukey program](2026-12-13-tukey-check.py)
uses simulated samples and paired reference statistics. The
[second program](2026-12-13-convolution-check.py) works directly
with the limiting laws. Neither calls a package fitter.

## Tukey location

Run `python3 dev/research/evaluations/2026-12-13-tukey-check.py`.
Fix location zero and scale one. Compare 512 paired draws per row.
Write $\Delta$ for the log likelihood at the positive contact minus
that at the negative contact, and $w$ for the width of the feasible
location interval in original units.

* At $\lambda=.75$ compare $\lambda n^\lambda\hat\mu$ with the
  [fractional Poisson root](2026-12-13-tukey-fractional.md).
* At $\lambda=1.25$ compare $n^{1/4}\Delta$ with the
  [Poisson difference](2026-12-13-tukey-contact.md).
* At $\lambda=1.5,1.75$ compare $\Delta/(w c_n)$ with the location
  score at truth divided by $c_n$, using $c_n=\sqrt{n\log n}$
  and $\sqrt n$ respectively. These are two statistics on the same
  finite sample. The Gaussian limit SDs are .70711 and .53710.

| Shape | Size | Positive | Opposite signs | Median absolute difference | Sample SD of first statistic |
|---:|---:|---:|---:|---:|---:|
| .75 | 1024 | 265 | 19 | .06467 | .61634 |
| .75 | 8192 | 269 | 9 | .03789 | .57357 |
| 1.25 | 1024 | 268 | 38 | .22172 | .79995 |
| 1.25 | 8192 | 267 | 21 | .14145 | .92115 |
| 1.5 | 1024 | 263 | 114 | .30885 | .47007 |
| 1.5 | 8192 | 257 | 110 | .27916 | .53087 |
| 1.75 | 1024 | 265 | 70 | .13390 | .48953 |
| 1.75 | 8192 | 262 | 34 | .08716 | .53105 |

The critical case stands out. At $n=8192$ the sign of the score
still disagreed with the winning contact in 110 of 512 samples.
At this shape the score itself has infinite second moment. Its
normalized weak limit is Gaussian, with slow logarithmic scaling.

The first two pairs of rows use the same exponential spacings to form
the sample and the two point processes. Truncating at 8192 arrivals
per side instead of 32768 changed the reference statistics by median
.00812 and .03141 respectively. The sample calculation interpolates
in log distance to the nearest endpoint. At the intervening grid
points the maximum absolute error was below $5\cdot10^{-12}$ for
log density or for the score scaled by the larger of one and its
absolute value. This check gives no certified uniform error bound.

## How often does a finite fit improve on a hard boundary?

Run `python3 dev/research/evaluations/2026-12-13-convolution-check.py`.
The 4096 paired draws compare a strict improvement with the fitted
hard boundary. See the [knot law](2026-12-13-dblpareto-faces.md)
and the [smoothing theorem](2026-12-13-smoothing.md).

| Model and truth | Coarse wins | Refined wins | Refined fraction | Monte Carlo SE |
|---|---:|---:|---:|---:|
| Double Pareto at either one-sided law | 135 | 135 | .032959 | .002790 |
| EMG at translated exponential | 120 | 121 | .029541 | .002646 |
| Bhattacharjee at uniform, centre free | 15 | 15 | .003662 | .000944 |
| Bhattacharjee at uniform, centre held | 107 | 107 | .026123 | .002492 |

For double Pareto the scan includes positive knot indices through
256 and 2046. The [martingale bound](2026-12-13-dblpareto-faces.md#truncating-the-limiting-comparison)
controls later winners. For Gaussian smoothing the two grids use 17
and 33 widths between 1.6 and 20, divided by two for the held centre.
The calculation optimizes each free displacement by its score and
uses up to 384 centered marks, skipping remote normal tails. A grid
can miss a positive gain and truncating penalties can inflate it.
Standard errors describe sampling only. The free-centre estimate
rests on just 15 wins.

EMG uses the same draws as the [skew-normal check](2026-12-13-soft-faces.md).
For held centre the calculation pools both arrival streams, so the draws
differ. The equality of the three limiting probabilities follows from
the proof, independently of the numerical estimates.

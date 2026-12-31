# Silent failures, December 2026

Four searches looked for finite wrong answers that carried no warning: in the
Boost-backed functions, the other continuous families, the discrete families
and the fitters. This page lists what was wrong and what is still open. Each
script beside it regenerates the references behind the regression tests.

## What was wrong

| where | cause | example, before and after |
|---|---|---|
| `bnbinom` p, q | alternating series cancelled, at ordinary shapes | upper tail at 146 with (76.738, 61.437, 90.722): 0.204, now 0.1155 |
| `hyper` p, q | log taken of an underflowed sum when the support exceeds 4096 | log p at 1500 with (5000, 10000, 5000): -Inf, now -826.59 |
| `skellam` p, q | Boost stopped at its iteration cap and we ignored it | median at rates 1e11: 49, now 0 |
| `binom`, `nbinom` p | Boost loses digits at large shapes and reports nothing | relative 1.5e-7 at size 1e13, now rounding level |
| `bbinom`, `bnbinom`, `cmb` d | differences of large log gammas | log mass -769 against -239 at beta 1e17 |
| `st` p, q | quadrature asked for more digits than its integrand had | median at alpha 30, nu 1000: NaN, now 0.6747 |
| `gev`, `gpd`, `triang`, `huber` | an intermediate overflowed | `pgev` near its median: 1, now 0.500006 |
| `pareto4` d | two large terms cancelled | log density -768, now -693.08 |
| `lst`, `ht`, `std`, `naka` deep log tails | cancellation, or the log of a subnormal | up to 0.5 off in log p |
| `lomax` fit and relatives | the polish left the certified peak (#103) | log likelihood -6.89, now 1.23 |
| `gpd` fit, `mu` held | scale rounded down, largest observation outside the support | likelihood zero in 907 of 2998 samples |
| `logitnorm` fit | log odds near one cancelled | sigma wrong in the sixth digit |
| `slash` fit, `sigma` held | uniqueness claimed at an exact tie | both maxima are now returned |
| `hyper`, `bbinom`, `nhyper` fits | a spent search budget returned the best point so far | stops and names the better limit |
| `bbinom` with size free | a rising profile stopped at the grid cap | [size bounds](../../research/evaluations/2026-12-29-bbinom-size.md) give 564234131 trials with beta held at 1e9 and certify negative-binomial limits with alpha held |
| `st` fit | starts in units of the range missed the peak beside an outlier | log likelihood -110.0, now -79.4 |

Hangs went too: `phyper`, `pnhyper`, `dpig`, and the free `dgamma` fit.

## Rules this left behind

- Boost's evaluation errors become NaN or a fallback, through
  `special::checked()`. That does not catch lost digits that Boost does not
  report, so large shapes use our own beta code.
- A search that ends without a proof may return its best point only if that
  point beats the limit models. Otherwise it stops and names the limit.
- Shared kernels are also tested with double intermediates. That is the
  arithmetic of WebAssembly and ARM Macs, where several of these errors were
  far larger.

## Slash uniqueness

The [derivative bounds](../../research/evaluations/2026-12-29-slash-curvature.md)
behind the `slash` uniqueness flag now have a proof for every real residual
([#125](https://github.com/JonasMoss/univariateML/issues/125)). An
[integer check](../../research/evaluations/2026-12-29-slash-curvature.py)
handles degrees 0 through 31 of the power series. A geometric bound
handles every higher degree.

## Wide Student samples

For `x = c(0, 1, 2, 3, 1e9)`, `mllst(x)` and `mlst(x, alpha = 0)`
previously stopped without a fit. Both now certify the unique Cauchy
maximum with log likelihood $-49.91912091954641$. The
[proof](../../research/evaluations/2026-12-29-wide-student.md) separates
the location and scale check from the comparison with larger degrees of
freedom ([#121](https://github.com/JonasMoss/univariateML/issues/121)).
For `c(0:199, 1e12)`, the conditional Cauchy fit loses to a point at
two degrees of freedom. Both fitters report the unresolved shape search.
Run `python3 dev/validation/silent-failures/student.py` to reproduce the
high-precision [references](student.py).

## Joint negative hypergeometric fits

The joint `nhyper` search now shares calculations across populations and
stopping counts. On the sample 500 through 550 the native fit took 0.15 s,
down from 65.85 s. It still flags the exhausted budget. The
[paired checks and held-subset census](../../research/evaluations/2026-12-29-nhyper-speed.md)
record the results for [#123](https://github.com/JonasMoss/univariateML/issues/123).

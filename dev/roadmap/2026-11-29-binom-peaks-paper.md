# Paper idea: the binomial size profile is not unimodal

Not scheduled. Jonas, 2026-11-29: "this is significant research"; the programme ran on gpt-6.2-sol high
(TASK-588 to TASK-595).

## Claim

For iid binomial counts with both size $N$ and probability $p$ unknown, the profile likelihood in $N$ is not
unimodal, contrary to DeRiggi (1983, JASA), repeated by Raftery (1988) and the Johnson–Kemp–Kotz handbook, and
preceded by the endpoint rule of the Olkin–Petkau–Zidek 1980 report. It has at most two strict peaks, and both can be
interior. No earlier bimodal sample was found (Wang 1995 refuted the proof step only).

## Contents and evidence

1. Counterexamples: one 0 and 177 copies of 100 (peaks 100 and 103, MLE 103); 178 copies (endpoint wins);
   two interior peaks (one 0, 3766 copies of 1999, 150 copies of 2000). Lean-verified by exact integer
   comparison: `UnivariateML.BP1BinomialPeaks`.
2. Theorem: at most two strict peaks, via a Laplace-transform representation of the increment and the
   variation-diminishing property; sharp. [Theory](../research/evaluations/2026-11-29-binom-peaks-theory-report.md),
   [review](../research/evaluations/2026-11-29-binom-peaks-review-report.md), and an independent proof in
   [the search report](../research/evaluations/2026-11-29-binom-peaks-search-report.md).
3. Where bimodality lives: two-valued samples with $1/2<d<d_0\approx0.5425$; minimum lengths (integer: 46 to 94,
   two-valued 94; continuous 24); the map in the search data folder.
4. Software: CRAN univariateML `mlbinom` (endpoint Newton gate) and Montoya (2022, `optimize`) fail in opposite
   directions on the two witnesses. [Literature report](../research/evaluations/2026-11-29-binom-peaks-lit-report.md)
5. A certified algorithm: Poisson-witness tail cutoff plus interval branch-and-bound, with the sample-checkable
   one-sign-change tests as a fast path. [Fitter](../research/evaluations/2026-11-29-binom-scan-report.md)

## Peak separation (coordinator scan, 29 November)

In the search job's two-valued integer map ($n\le240$, 17,578 bimodal histograms) the interior peak sits 2, 3 or 4
sizes above the endpoint peak. For larger samples it moves out in proportion to the range $h=b-a$. One 0 and $k$
copies of $h$, with $d=h/(k+1)$ held near a fixed value, gives these interior offsets $N-h$ (60-digit mpmath,
[script and output](../research/evaluations/2026-11-29-binom-peak-gap-data/)):

| $h$ | $d\approx0.51$ | $0.52$ | $0.53$ | $0.54$ |
|---:|---:|---:|---:|---:|
| 1,000 | none | 6 | 15 | 25 |
| 3,000 | none | 28 | 52 | 79 |
| 10,000 | 37 | 103 | 180 | 269 |
| 30,000 | 126 | 317 | 547 | 811 |

Offset over $h$ settles near a constant $c(d)$ that increases with $d$. Not proved; deriving $c(d)$ from the
fixed-$d$ asymptotics is open.

## Open before writing

- The exact minimum length for integer bimodality (between 46 and 94).
- Whether separated exact co-winners exist.
- How often bimodality occurs under genuine binomial sampling, and its effect on estimator risk compared with the
  stabilized estimators (a simulation study).
- Venue: The American Statistician or Statistics & Probability Letters.

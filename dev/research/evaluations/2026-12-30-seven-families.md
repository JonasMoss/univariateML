# Seven additional likelihood families

[Issue #167](https://github.com/JonasMoss/univariateML/issues/167) covers
65 nonempty free subsets in the [supplement](../existence-atlas/supplement.csv).
These written results receive no formal grades. Partial entries concern
specific samples or parameter values. The attainment and fixed-truth entries
summarize the [Lean guide](../asymptotics-coverage/seven-families.md), which
gives the exact statements and hypotheses.

A fully held evaluation has exactly one feasible parameter vector.
All other singleton claims require separate arguments below. Statements
assume nonempty samples in the stated support.

## powbend

The [power-bend dossier](../../../univariateML-cpp/include/cppunivariate/distributions/powbend/README.md)
gives the exposed-point and adjacent-pair paths. One or two consecutive
ranks reproduce the empirical measure only in the limit when both
coefficients are free. Otherwise the empirical mean of the log rank and
rank lies strictly inside the polygon obtained by including every rank
through the observed maximum plus one. This excludes escape to infinity.
Divergence of the normalizer excludes every finite improper boundary.
The zeta side with exponent above one is a proper member and can win.

No nonzero linear combination of log rank and rank is constant on the
full support. Strict Hölder inequality gives strict convexity of the
log normalizer between distinct finite parameter vectors, even on the
zeta side. This proves uniqueness at every attained maximum. With one
coefficient free the monotone score limits give a finite fit unless
the sample contains only ones. Then either free coefficient can concentrate
at rank one. In the positive-cutoff interior the covariance of the two
statistics is finite and positive definite.

## poilog

For the [Poisson–lognormal](../../../univariateML-cpp/include/cppunivariate/distributions/poilog/README.md)
a positive count excludes diverging log standard deviation by the
probability bound in the dossier. With bounded standard deviation a
diverging log mean sends the probability of that count to zero.
Continuity then gives attainment. With fixed standard deviation the
convolution in log mean is log concave, analytic and nonconstant, so an
attained maximum is unique. With free log mean all-zero data require a
limit. At fixed log mean and zero data, pairing opposite normal draws gives
the endpoint comparison in the dossier. When zero standard deviation
wins, it is the unique finite solution.

For observations on adjacent counts with positive mean the Poisson
tangent comparison in the dossier is strict against any nondegenerate
mixture. A free log mean can match the sample mean exactly at zero
standard deviation. These facts justify the other certified paths.
The heat equation gives a vanishing first derivative in standard
deviation at zero.

With log mean held, ten zeros and one 2 have [two global fits](../seven-families/poilog-uniqueness.md)
at some held value between $-0.11$ and $-0.09$, and a finite procedure lists
every maximizer. With both coefficients free the same note gives a finite
procedure and partial uniqueness results. Whether two fits can tie is open.

## sichel

The [Sichel analysis](../../../univariateML-cpp/include/cppunivariate/distributions/sichel/README.md)
uses a GIG mixing density with strictly positive chi and psi. Concentration
of the intensity can reach a Poisson limit when at least two coefficients
are free. Adjacent counts with positive mean then select this limit by the
same tangent comparison. Other limits include negative binomial and
Poisson–inverse-gamma mixtures. With free index or free psi an all-zero
sample has supremum one, unattained. Only the fully held evaluation
asserts a singleton. Every proper free subset has an integer sample with
[two global fits](../seven-families/sichel-uniqueness.md) at some held value.
A finite procedure lists every maximizer with one coefficient free or with
only the index held. It is missing when the index is free with one of the
other coefficients. With everything free uniqueness is open.

## pearson4

The [Pearson IV inventory](2026-11-08-pearson4-theory-data/subsets.md)
gives a variational attainment criterion for each hold pattern, including
sample collapse, the normal limit and the two orientations of a translated
inverse gamma law. The [theory report](2026-11-08-pearson4-theory-report.md)
gives the interior differentiability argument. The free exponent is
restricted to at least one precisely when location and scale are both
free. With both held, the log quadratic and the angle are linearly
independent modulo constants. Strict concavity in the two shapes gives
uniqueness for every attained shape fit, including either scalar restriction.
At exponent one and zero skew the Cauchy fitter supplies the decision.
Its maximizing sets lift by adjoining the two held coefficients.

The [fitter](../../../univariateML-cpp/include/cppunivariate/distributions/pearson4/mle.hpp)
uses normal and inverse gamma witnesses to reject inferior proposals.
A finite search over thresholds cannot exclude every inverse gamma
competitor. With location or scale free, global ties are
[null in the sample](../seven-families/pearson4-uniqueness.md) from four
distinct levels, or three when the power is held. A numerical search still
reports unknown cardinality for a given binary64 sample.

## zipfmand

The [finite Zipf–Mandelbrot model](../../../univariateML-cpp/include/cppunivariate/distributions/zipfmand/README.md)
has positive mass on every allowed rank. A free support size is uniquely
the largest observation for any fixed finite pair of regular coefficients.
With at least two ranks and a held shift, the variance of log shifted
rank is positive. The log likelihood is strictly concave in the exponent,
and only samples entirely at an endpoint can require infinite exponent.
With two ranks and a held nonzero exponent the odds are strictly monotone
in shift. Any interior solution of the empirical odds equation is unique.
A single rank or a zero exponent can give a flat parameter set. The
two-rank odds equation with both shapes free gives a curve, even with
unequal frequencies. The `two_rank_odds` relation stores the reduced
frequency ratio exactly. For each shift $v>-1$ the fitted exponent is
$\log(n_1/n_2)/\log(1+1/(1+v))$, so the entire curve attains the
empirical Bernoulli likelihood. The equal-frequency case gives $s=0$
for every shift. General numerical shift profiles can miss peaks.

With the exponent held, the counts $(1,5,0,0,4)$ have
[two global shifts](../seven-families/zipfmand-uniqueness.md) at some held
value between $-0.205$ and $-0.19$, and a finite procedure lists every
maximizer. If the exponent is held at $-1$ and an odd $N$ is held with every
observation at the middle rank, every shift is a maximizer and the laws
differ. With both shapes free the fitted law is unique for three ranks.
For four or more ranks real weights can tie, and integer samples are open.

## gk

The [g-and-k transform](../../../univariateML-cpp/include/cppunivariate/distributions/gk/README.md)
uses the conventional constant 0.8 and the globally increasing branch
with nonnegative k. With free median, scale and tail, shrinking scale
exponentially while increasing the tail linearly produces an unbounded
likelihood. The argument permits any held finite skew. The shared
conditional search asserts a singleton only when all coordinates are
held. The normal member delegates its Gaussian decisions.

## gandh

For [Tukey g-and-h](../../../univariateML-cpp/include/cppunivariate/distributions/gandh/README.md)
the dossier gives explicit diverging paths for every unrestricted
sample and every single hold. One path aligns a datum with the median.
Another uses the finite endpoint at zero h while increasing the absolute
skew. For other holds the spikes depend on multiplicities and which side
of the median has observations. The same conditional search and normal
delegation as for g-and-k apply. No generic uniqueness claim follows from
a positive local information matrix.

## Reproduction

Run the C++ distribution tests and the R tests with the family filter
below. Each family folder contains the independent probability references
in truth.py and truth.json and its fixed regression sample in golden.json.

~~~sh
just cpp-test
UMVL_TEST_FAMILIES=powbend,poilog,sichel,pearson4,zipfmand,gk,gandh just test
just quality powbend poilog sichel pearson4 zipfmand gk gandh
PYTHONPATH=dev/validation python3 -m unittest test_maximizer_sets
python3 dev/validation/strict-uniqueness.py
python3 dev/tools/board.py --check
~~~

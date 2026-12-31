# Two remaining density proposals

**Status:** banked, 2026-10-31. No implementation is authorized by this entry.
The other proposals of that date have landed:
[exponentiated Weibull](../../univariateML-cpp/include/cppunivariate/distributions/expweibull/README.md),
[GIG](../../univariateML-cpp/include/cppunivariate/distributions/gig/README.md), [ordinary PGW](../../univariateML-cpp/include/cppunivariate/distributions/pgw/README.md) and
[sinh-arcsinh](../../univariateML-cpp/include/cppunivariate/distributions/sas/README.md).
The assessments below are planning observations, not existence analyses.

## Prentice generalized gamma

For Q != 0, let G ~ Gamma(Q^(-2),1) and
X = exp(mu + sigma*log(Q^2*G)/Q). At Q=0 use lognormal(mu,sigma).
Positive Q is `trgamma`, negative Q is `invtrgamma`. A unified fit can cross
the lognormal surface instead of reporting a branch-specific escape.

The difficult region is small |Q|: gamma shape diverges and direct log-density
terms cancel. A small-Q expansion or a demonstrably accurate uniform method
is needed, including smooth derivatives if used in optimization. An arbitrary
cutoff that simply substitutes lognormal may distort the score. Existing
branch fitters provide starts and comparison evidence, not a proof of a
unified global fit. Large-|Q| limits, held sets and concentration failures
still require analysis. Constant data collapse through Q=0, sigma tending to zero.

Reuse gamma tails with correct tail reversal for Q<0, explicit lognormal at
zero, and stable near-zero evaluation of density/CDF/quantile/random transforms.
Sampling also suffers cancellation in log(Q^2*G)/Q near zero. Smooth coordinates
alone establish neither regularity nor valid Wald inference; consult the
[inference plan](2026-10-30-inference-and-dqm.md) before inference work.

Reference: the [flexsurv definition and mappings](https://chjackson.github.io/flexsurv/reference/GenGamma.html).

## Adapted power generalized Weibull

A separate model from the ordinary PGW, with different coordinates
([Burke, Jones and Noufaily](https://arxiv.org/abs/1901.03212)). Settle its
exact parameterization and its proper-distribution domain first, and compare
the two on representative profiles before adding a second name. Check the
proposed Gompertz, log-logistic and Burr limits separately, and exclude
regimes with mass at infinity.

## Trigger to revisit

When choosing the next family beyond the current catalogue.

## Verification

Follow the [validation guide](../validation/README.md) and the
[completion rules](../COMPLETION.md).

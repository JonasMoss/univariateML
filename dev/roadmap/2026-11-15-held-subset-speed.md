# Speed of slow held-subset fits

Tracked in [#123](https://github.com/JonasMoss/univariateML/issues/123).

The [2026-12-29 census](../research/evaluations/2026-12-29-nhyper-speed.md#held-subset-census)
covers 688 calls across 97 families. The joint negative hypergeometric
search now reuses terms across urns. The next priorities are
[Tukey lambda with only shape free](https://github.com/JonasMoss/univariateML/issues/160),
[skew-t](https://github.com/JonasMoss/univariateML/issues/161) and
[Student fits with scale held](https://github.com/JonasMoss/univariateML/issues/162).

## Original timing evidence

The census of 2026-11-06 ([report](../research/evaluations/2026-11-06-slow-held-report.md),
`census-baseline.tsv` in its data dir; n = 500 golden, default controls) found st free 15.5 s,
st with xi or omega held 3 to 10 s, std with sd held 7.7 s, slash free 6.3 s, lst with sigma held
5.2 s, tlambda free 3.0 s. The timings predate several accuracy and speed jobs (acc-allfree,
acc-fb-t, acc-fb-cont, dpq-skew).
Related: [tlambda inverse table](2026-11-08-tlambda-pregenerated-inverse-table.md).

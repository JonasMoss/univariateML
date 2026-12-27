# Benchmark evidence and adoption criteria

[Handbook](README.md) · [Roadmap](roadmap.md)

[Evaluation issue #97](https://github.com/JonasMoss/univariateML/issues/97) asks which methods warrant integration. The existing experiments support further testing. They cover different samples, baselines and fallback policies, so they do not establish a package-wide speed or certification rate. A single false acceptance blocks adoption of the affected method.

## What the checks established

The linked reports include reproduction commands. Counts below come from those reports. A native deferral means the C++ pilot returned no coefficients. Where available, the Python driver can retry with Arb on the original inputs. A proved overflow is a resolved outcome.

| Native check | Observations | How to interpret the result |
|---|---|---|
| [Rescaling](../validation/rounding/certificates/rescaling.md) | Lean accepted 960/960 ordinary and 640/640 stress pairs. All 3,200 words matched Arb. | The focused test also accepted 10 extra pairs and rejected 15 altered records. |
| [Joint audit](../validation/rounding/certificates/joint-audit.md) | Native words matched Arb on all 960 ordinary and 640 stress fits. Lean accepted 960 ordinary and 560 stress pairs. | The 80 extreme samples motivated the rescaling follow-up. |
| [Paired joint trial](../validation/rounding/certificates/improvements.md) | The adaptive probe producer passed 960/960 ordinary and 381/640 stress requests across five joint fits | The last 320 ordinary fits were held out for the adaptive probe follow-up. Nearly constant inputs can still defeat the fixed grids. |
| [U1 campaign](../validation/rounding/certificates/campaign.md) | 4,161 of 4,175 proposals accepted on 5,568 requests, with 1,393 deferrals | Arb matched every available word on ordinary and stress profiles, including 14 rejected witnesses. The controlled strata include repeated and deliberately invalid cases. |
| [Rounding cells](../validation/rounding/native/certification64.md#reproduce) | 81,870 interval decisions compared with exact rationals | Tests cell logic, including asymmetric gaps and signed zero. Each fitter must also justify its input enclosure. |
| [13 additional fits](../validation/rounding/native/exact64.md#final-three-configurations) | 299 cases matched Lean, C++ and exact Python controls | 254 certified, 28 invalid, seven overflows, five unbounded, four multiple and one unattained. Of the certified results, 24 rounded outside the domain. |
| [Joint normal replay](../validation/rounding/native/exact64.md#joint-normal-replay) | 86 samples matched across Lean, C++ and exact Python controls | 79 certified pairs, three unbounded and four invalid. Three certified pairs had zero rounded sd. The independent Lean theorem applies to the model. |
| [14 exact configurations](../validation/rounding/native/exact64.md#reproduction) | Both optimized and UBSan builds matched 83 moment triples and 1,156 fit cases against their references | 1,015 certified, 81 invalid, 42 unbounded, 12 overflows, five ties and one unattained limit. Of the certified results, 93 fell outside the model domain after rounding. |
| [Lean Weibull replay](../validation/rounding/profiles.md#lean-weibull-replay) | Four native pairs accepted and 28 negative checks passed | The rational witness checker verifies both coordinates independently of native error estimates. |
| [Lean Gumbel and Fréchet replay](../validation/rounding/profiles.md#lean-gumbel-and-frechet-replay) | Eight native pairs accepted and 72 negative checks passed | Rounding one Fréchet excess before fitting changed the shape by one binary64 step. |
| [Lean logistic and log-logistic replay](../validation/rounding/logistic.md#lean-rectangle-replay) | 11 native pairs accepted and 111 negative checks passed | Includes logistic ties in both directions, exact zero and invalid pairings with repeated values. |
| [Weibull, Gumbel and fixed-threshold Fréchet](../validation/rounding/native/binary64.md#replay-and-performance) | 1,397 of 1,473 pairs certified natively. Arb certified 74 more and found two Fréchet overflows. | All 1,397 pairs matched both Arb words and enclosed both reference intervals. The two paths share the mathematical profile argument. |
| [Logistic](../validation/rounding/logistic.md#evidence-and-reproduction) | 1,052 of 1,114 runs certified natively. All 62 retries agreed with the profile oracle. | Counts include forward and reverse orders per build. |
| [Log-logistic](../validation/rounding/llogistic.md#reproduction-and-observations) | 1,064 of 1,136 runs certified natively. All 72 retries matched the profile. | As for logistic, the scalar and vector builds reuse samples. |
| [Log-normal and logit-normal](../validation/rounding/native/logtransform64.md) | 206 requests matched Python. | Lean accepted 169 finite fits and ten unbounded cases and rejected 397 alterations. |
| [Logarithmic series](../validation/rounding/native/lgser64.md) | 90 requests matched Python. | Lean accepted 80 finite fits and five unattained suprema and rejected 298 alterations. |
| [Gamma, inverse gamma, log-gamma and Nakagami](../validation/rounding/native/gamma64.md) | 188 requests matched Python. | Lean verified 104 finite fits, ten overflows and nine unbounded likelihoods and rejected 219 alterations. |
| [Beta](../validation/rounding/native/beta64.md) | 51 requests and 315 campaign fits matched Python. | Lean verified 31 finite fits and two unbounded likelihoods and rejected 95 alterations. |
| [Five fixed beta maps](../validation/rounding/native/betatransfer64.md) | 80 requests and 141 comparison fits matched Arb. | Lean accepted 32 pairs and five unbounded cases and rejected 133 alterations. |
| [Transformed and inverse transformed gamma](../validation/rounding/native/trgamma64.md) | 48 requests and 80 comparison fits matched Arb. | Lean accepted 14 finite fits and two overflows and rejected 64 alterations. |
| [Fixed power with scale free](../validation/rounding/native/powergamma64.md) | 78 requests and a 130-case comparison matched Arb. | Lean accepted 22 fits and two unbounded cases and rejected 72 alterations. |
| [Burr and inverse Burr](../validation/rounding/native/burrrate64.md) | 46 requests and 88 campaign cases matched Arb. | Lean accepted 14 fits and rejected 56 alterations. |
| [Conditional Gompertz](../validation/rounding/native/gompertzheld64.md) | 33 requests and 88 comparison cases matched Arb. | Lean accepted 15 outcomes and rejected 35 alterations. |
| [Yule–Simon](../validation/rounding/native/yule64.md) | 82 seeded fits passed exact comparisons. | Lean accepted 13 checks and rejected 22 changes. |
| [Zeta](../validation/rounding/native/zeta64.md) | 46 fits matched Arb at both cuts. | Lean replayed one high exponent and an all-ones boundary. |
| [Inverse Pareto](../validation/rounding/native/invpareto64.md) | 178 fits, 17 overflows and 22 invalid requests. | Lean accepted 90 fits and rejected 94 alterations. |
| [Pareto II](../validation/rounding/native/pareto264.md) | 47 fixed and 192 seeded requests checked. | Lean accepted 19 fits and rejected 19 alterations. |
| [CMP](../validation/rounding/native/cmp64.md) and [CMB](../validation/rounding/native/cmb64.md) | All 200 seeded fits certified with dispersion held. | CMB also holds size. Lean accepted 22 fixed examples and rejected 22 alterations. |
| [Pareto III](../validation/rounding/native/pareto364.md) | 58 fixed cases and 120 certified seeded fits. | Fixed threshold throughout. |
| [Paralogistic and inverse](../validation/rounding/native/paralogis64.md) | 90 fixed cases and 160 certified seeded fits. | Joint and held shape. |
| [Held scale](../validation/rounding/native/paralogis_shape64.md) | 42 fixed cases and 120 certified seeded fits. | Includes competing maxima. |
| [Urn laws](../validation/rounding/native/urn64.md) | 45 fixed and 519 campaign requests, including 44 finite ties in the campaign. | Lean accepted 28 fixed and 211 campaign outcomes and rejected 553 alterations. |
| [Beta count laws](../validation/rounding/native/betacount64.md) | 78 fixed and 320 seeded requests. | Lean accepted 51 trial-count fits and two overflows and rejected 181 mutations. |
| [GED](../validation/rounding/native/ged64.md) | 56 fixed, 168 seeded and 12 scale stress cases. | Lean accepted 43 fixed, all seeded and all stress requests. It rejected 309 mutations. |
| [Folded normal](../validation/rounding/native/foldnorm64.md) | 50 fixed and 240 seeded. | 239 certified and one unbounded in the campaign. |
| [Triangular](../validation/rounding/native/triang64.md) | 63 fixed and 320 seeded. | Lean accepted 362 outcomes, including 75 tied sets, and rejected 619 mutations. |
| [GPD and GEV](../validation/rounding/native/extremevalue64.md) | 110 fixed and 288 seeded. | Lean accepted 321 outcomes and rejected 634 mutations across both families. |
| [Generalized gamma](../validation/rounding/native/gengamma64.md) | 82 fixed and 150 seeded. | Lean accepted 200 requests including all 150 seeded fits and rejected 341 mutations. |
| [Shifted Gompertz](../validation/rounding/native/sgomp64.md) | 61 fixed and 240 seeded. | Lean accepted 277 outcomes and rejected 455 mutations. |
| [Skellam](../validation/rounding/native/skellam64.md) | 57 fixed and 240 seeded. | All seeded fits certified, including 80 joint single-magnitude fits. |
| [Two Weibull extensions](../validation/rounding/native/weibullextra64.md) | 98 fixed and 256 seeded. | All seeded fits certified, including 64 joint scale and shape pairs. |
| [Skew normal and GED](../validation/rounding/native/skewged64.md) | 104 fixed and 240 seeded. | Six fixed intervals and all seeded fits certified. Lean accepted 47 fits at shape one and 180 above one, rejecting 241 and 285 mutations respectively. |
| [Skew Student](../validation/rounding/native/sstd64.md) | 43 fixed and 144 seeded. | One fixed pair of tied means and all seeded fits certified. |
| [Azzalini skew normal](../validation/rounding/native/sn64.md) | 58 fixed and 200 seeded. | All seeded fits certified across five configurations. |
| [Azzalini skew-t](../validation/rounding/native/st64.md) | 67 fixed and 192 seeded. | Lean accepted 163 outcomes and rejected 388 mutations. |
| [Bhattacharjee](../validation/rounding/native/bhatt64.md) | 66 fixed and 200 seeded. | All seeded fits certified across five configurations. |
| [EMG](../validation/rounding/native/emg64.md) | 54 fixed and 216 seeded. | All seeded fits certified. |
| [NIG](../validation/rounding/native/nig64.md) and [slash](../validation/rounding/native/slash64.md) | 88 fixed and 204 seeded. | 60 NIG and 144 slash seeded fits certified. |
| [Tukey lambda](../validation/rounding/native/tlambda64.md) | 109 fixed and 320 seeded. | Lean accepted 399 outcomes and rejected 1,065 mutations. |
| Native [discretized normal](../validation/rounding/native/dnorm64.md), [gamma](../validation/rounding/native/dgamma64.md) and [discrete Weibull](../validation/rounding/native/dweibull64.md) | 311 certified pairs and 19 unattained suprema across 330 seeded cases. | Conditional moments recovered the Python gamma deferral. |
| Python [Discretized normal](../validation/rounding/dnorm_joint.md), [gamma](../validation/rounding/dgamma_joint.md) and [discrete Weibull](../validation/rounding/dweibull_joint.md) | 310 certified pairs, 19 unattained suprema and one deferral across 330 seeded cases. | Arb verification only. |
| [Double Pareto](../validation/rounding/native/doublepareto64.md) | 41 requests and 160 campaign cases matched rational rank or high-precision rate checks. | Lean accepted 14 outcomes and rejected 35 alterations. |
| [Digamma](../validation/rounding/native/digamma.md) | 63 enclosures matched Arb. | Lean checked all 63 and rejected 126 alterations. |
| [Inverse exponential and inverse Gaussian](../validation/rounding/native/inverse64.md) | 196 requests matched exact fractions. | Lean accepted 143 finite fits, 19 unbounded cases and two overflows. |
| [Continuous and discrete uniform](../validation/rounding/native/uniform64.md) | 273 requests matched Python. | Lean accepted 176 fits, six collapses and 70 incompatible holds. |
| [Pareto and power](../validation/rounding/native/power64.md) | 292 requests matched Python. Arb checked 1,524 log enclosures. | Lean accepted 250 pairs and eight unbounded cases. |
| [Held Lomax](../validation/rounding/native/lomax64.md) | 217 requests matched Python, including 17 rates rounded to +0, 18 overflows and 22 invalid requests. | Lean replay covers 88 finite results and all 18 overflows. |
| [Kumaraswamy](../validation/rounding/native/kumar64.md) | 208 requests matched Arb, including 161 certified fits and 31 overflows. | Lean checked 14 ordinary finite fits, all 31 overflows and nine finite pairs near the transition. |
| [Joint PIG and negative binomial](../validation/rounding/native/count_pairs.md) | 48 certified pairs agreed across three C++ paths, Python and two control precisions. Eight Poisson limits, two multiple maxima and two work deferrals. | Direct search beat the full seeded path on all ten large samples in two runs. Neither path certifies the likelihood value. |
| [Lean held replay](../validation/rounding/held.md#lean-held-replay) | 30 native words accepted and 237 negative checks passed | Lean also certified four exact logistic centers where the native pilot deferred. |
| [Ten held configurations](../validation/rounding/held.md#reproduction) | 374 of 446 runs certified natively. Arb resolved 72. | Ten additional 1,001-point cases passed natively and were checked at the public cuts. |

Hard cases should remain in the evaluation even if most ordinary fits certify on the first attempt. Of the 76 deferrals in the three-family profile experiment, 75 exceeded the native input bounds and one involved cancellation near zero. A [logistic](../validation/rounding/logistic.md#evidence-and-reproduction) location with symmetry broken by a least subnormal required 1,536 bits. A cap of 96 bits left it inconclusive. The [profile witnesses](../validation/rounding/profiles.jsonl) also include deliberate budget exhaustion, excluded candidates and overflow. Keep these outcomes separate in every summary.

## What the timings measure

The table gives median microseconds per fit on the recorded hosts. Compare within rows. The profile and logistic rows exclude Python retries and use one repeated sample per size. The normal rows use 64 standard normal samples per size.

| Experiment | n | Baseline | Certified fit |
|---|---:|---:|---:|
| [Normal](../validation/rounding/native/normal64.md) | 10 | Package 0.092 | Exact search 44.04, checked proposal 2.95 |
| [Normal](../validation/rounding/native/normal64.md) | 100,000 | Package 1,395 | Exact search 4,685, checked proposal 4,482 |
| [Weibull](../validation/rounding/native/speed64.md#results) | 1,000 | Newton 99.506 | Scalar 453.056, AVX-512 134.100 |
| [Gumbel](../validation/rounding/native/speed64.md#results) | 1,000 | Newton 105.702 | Scalar 301.877, AVX-512 123.345 |
| [Fixed-threshold Fréchet](../validation/rounding/native/speed64.md#results) | 1,000 | Newton 155.370 | Scalar 489.994, AVX-512 199.012 |
| [Logistic](../validation/rounding/logistic.md#evidence-and-reproduction) | 1,000 | AVX proposal 230 | AVX full 313 |
| [Log-logistic](../validation/rounding/llogistic.md#reproduction-and-observations) | 1,000 | AVX proposal 234 | AVX full 394 |

The normal proposal is a benchmark experiment. It must pass exact midpoint checks or fall back to exact search. Both words matched exact search on all 640 standard and offset samples, with a separate Python check of all 1,280 words. The package baseline includes log likelihood and targets its own tolerance. A difference of one binary64 step alone says little about that contract. The [raw CSV](../validation/rounding/native/normal64.csv) records batch summaries. Its separately timed accumulation diagnostic cannot be subtracted reliably from total time. [Faster accumulation #98](https://github.com/JonasMoss/univariateML/issues/98) remains low priority.

## Reproduction and remaining work

Start with the [exact fixture replay](../validation/rounding/README.md#replay) from the repository root. For each experiment, use the working directory and strict compiler flags in its report. The [vector comparison](../validation/rounding/native/speed64.md#reproduce) requires AVX-512F. The [scalar driver](../validation/rounding/native/binary64.md#replay-and-performance) can save deferrals on standard error. The [normal benchmark](../validation/rounding/native/normal64.md#reproduction) uses seed 97, but standard libraries can generate different normal draws from that seed.

To complete [#97](https://github.com/JonasMoss/univariateML/issues/97) for each family and held mask, use the following checks.

1. Freeze exact input and held words, integer counts and wrong proposals alongside seeds. Include boundary cases and small, medium and large ordinary samples. Record the revision, compiler, flags, CPU, floating-point mode and reference versions.
2. Run paired package, proposal, verification, complete fit and retry measurements on identical inputs. Report sample passes, retries, precision reached, median and tail times, including end-to-end fallback cost. State explicitly whether each path computes log likelihood.
3. Count certified fits, excluded proposals, unresolved cases and overflows separately. Retain every false acceptance as a blocking regression. Record invalid samples, nonattainment, unbounded likelihoods, multiple maximizers and rounded domain failures independently.
4. Use the [paired joint count results](../validation/rounding/count_fit.md) from #96 as bounded reference checks. Seeding reduced score evaluations on every certified pair. The [native joint pilot](../validation/rounding/native/count64.md) times both searches with 21 repetitions per sample and mode. The [native held-size fit](../validation/rounding/native/exact64.md) has a different scope.
5. Publish recommendations in [#90](https://github.com/JonasMoss/univariateML/issues/90) distinguishing methods suitable for integration, reference oracles and open mathematical questions. Attach the proof assumptions and remaining implementation checks to each recommendation.

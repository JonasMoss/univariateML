# Uniform Wilks sets near model boundaries

A self-contained paper-in-progress. Started 2027-01-01. Everything about when Wilks sets keep their coverage
uniformly goes in this folder. Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

**Question.** A Wilks set keeps the parameter values whose likelihood is within a cutoff of the maximum over the model *closure*. When does it have
its nominal coverage uniformly over the model, and what is the right cutoff when the usual one fails?

**Answer so far.** Zoom in at the local scale, with the information as the metric. Let $k$ be the dimension of the interest parameter.

| Local geometry | Uniformly valid cutoff |
|---|---|
| Projecting onto the null never leaves the model | $\chi^2_k$, the usual one |
| Any model where far fits lose and suprema are nearly attained on finite nets | the largest 95 percent quantile over the [limit experiments](limits.md), each a Gaussian part times a Poisson part |
| At most $m$ flat faces, interest gradient [linearly independent](criterion.md#when-the-null-touches-a-corner) of their normals | quantile of $\tfrac14\chi^2_{m+k-2}+\tfrac12\chi^2_{m+k-1}+\tfrac14\chi^2_{m+k}$, and this is sharp |
| Any shape, $d$ local coordinates | $\chi^2_d$ |
| No Gaussian limit, [one-parameter exponential family](rare.md) | 7.38 at every $n$; at least 5.99 if there is an atom at an end |
| [Location model, log-concave in $\theta\in\mathbb R^d$](location.md) | $\chi^2_{2d}$ at every $n$: 5.99 for a location, or for a scale with the other parameters known |
| An index that may vanish, as $n\to\infty$ | 5.99 for the scale, if the density of its logarithm is log-concave, the index is the only other parameter and the part of the density that locates the scale keeps its shape ([general theorem](vanishing-index.md); [gamma](gamma.md), [Lomax](lomax.md)) |
| [Generalized Pareto](generalized-pareto.md) with known threshold, shape at least $-1$ | 3.84 for the shape, 5.99 for the endpoint, 7.05 for the scale, the mean and a fixed quantile. The worst truth is the uniform |
| Hellinger balls with [uniformly polynomial bracketing numbers](finiteness.md), far fits under control | finite, for every parameter. Proved for the whole transformed gamma, Burr and ex-Gaussian and for the Student t with $\nu\ge1$ |
| [Negative binomial with a free extra zero mass](finiteness.md#too-few-informative-observations) | $\infty$ for the size, the success probability and the parent mean, although the likelihood is bounded |
| [Skew normal](skew-normal.md), all three parameters free | 3.84 for the mean and the SD, 5.14 for $\omega$, about 6.5 for $\xi$ and 7.0 for the slant (simulated values of proved limits) |
| [Negative binomial](counts.md), both parameters free | mean: at least 5.99, and enough by proof plus computation. Size and success probability: at least 6.185 |
| [Student t](student-t.md), degrees of freedom at least 1 | 3.84 for $\mu$, $\nu$ and the SD, 3.85 for $\sigma$, 4.02 for the 99% quantile |
| Same, no lower bound on the degrees of freedom | infinite for every parameter if the location is free; $\nu\ge1/(n-1)$ is the exact threshold |
| Gamma, other functions, as $n\to\infty$ | 3.84 for a fixed quantile, 6.06 for $P(X>x_0)$ (computed), [7.81 for everything at once](interest.md#the-gamma) |
| [Lomax](lomax.md#every-function), other functions | 3.84 for the mean and the median, 3.86 for the 99% quantile, at least 6.06 for $P(X>x_0)$, 7.81 for everything at once |
| Gamma scale and mean at sample size $n$ | [exactly](gamma-finite.md) $5.99\,n/(n-1)$ |
| The vanishing index with an unknown knee width | finite near that edge, [proved](lost-knee.md#a-finite-cutoff) for three families; 6.4 to 7.0 for one parameter and 8.4 to 8.5 for the scale and the width together, [by simulation](knee-cutoffs.md) |
| [GB2 with a vanishing tail](gb2-knee.md), all four parameters free, the other shape bounded below | finite near that edge; at least 7.81 for the scale, the power and that shape together, and 9.49 for all four |

For a scalar parameter at 95 percent the second row gives

| Faces $m$ | 0 | 1 | 2 | 3 | 4 | 5 |
|---|---:|---:|---:|---:|---:|---:|
| Cutoff | 3.84 | 4.23 | 6.25 | 8.02 | 9.66 | 11.23 |
| Worst size of 3.84 | .05 | .06 | .16 | .28 | .43 | .57 |

The cutoffs are proved for all $m$. In the last row the values for $m\ge3$ are proved as lower bounds only, because the theorem needs a cutoff of at least $m+1$. Numerically they are also the upper bounds to two decimals.

## Chapters

1. [The criterion](criterion.md): setup, when no correction is needed, one face and its correlation, edges in our families.
2. [Several boundaries](faces.md): the sharp bound and its proof.
3. [Interest parameters](interest.md): smooth functions such as means and quantiles, and the uniform coverage theorem for them. Then [Theorem 27](interest.md#any-function-one-limit-per-family): one set of limits per family settles every function.
4. [Gompertz](gompertz.md): uniform coverage over a whole base family.
5. [Truncated normal](truncated-normal.md) over its whole parameter space.
6. [GB2](gb2.md) near the lognormal.
7. [Survey](survey.md): all 105 families sorted by edge and cutoff, each with its basis. $3.84$ is enough for 18, clearly more is needed for 52, at most $4.23$ for 4, none exists for 16 and 15 are undecided.
8. [Vanishing information](rare.md): rare counts and tiny shapes.
9. [Gamma](gamma.md) over its whole parameter space, with an adaptive cutoff.
10. [Log-concave location models](location.md): 5.99 at every sample size.
11. [Lomax](lomax.md) over its whole parameter space.
12. [Vanishing index](vanishing-index.md): one theorem behind chapters 9 and 11, near that edge.
13. [Scale and knee width lost together](lost-knee.md): transformed gamma, Burr and ex-Gaussian. A proof that a finite cutoff exists near the edge, the limit law that determines it, and its size by simulation.
14. [Generalized Pareto](generalized-pareto.md) with known threshold over its whole parameter space: an endpoint and a shape that meet a boundary at the uniform.
15. [When is the cutoff finite?](finiteness.md) A general theorem, and families with a bounded likelihood and no finite cutoff.
16. [Skew normal](skew-normal.md) over its whole parameter space. The singular point matters only for $\omega$; the half-normal end is a lost knee.
17. [Count families](counts.md): exact cutoffs for one-parameter families at each $n$, and the negative binomial.
18. [Student t](student-t.md): harmless when the degrees of freedom are bounded below, no finite cutoff when they are not.
19. [The gamma at every sample size](gamma-finite.md): the exact cutoff $5.99\,n/(n-1)$, for every shape and every level.
20. [The cutoffs near the lost knee](knee-cutoffs.md): accurate values, and a proof that 5.99 is too small.
21. [GB2 with a vanishing tail](gb2-knee.md): four lost parameters, a finite cutoff, and a nuisance parameter that makes the others easier.
22. [The cutoff is a supremum over limit experiments](limits.md): the general statement behind the chapters, the condition it needs, and a model where it fails.
23. [A recipe for any function of any family](recipe.md): easy conditions that put each limit of a family under one of a few types, and the families this completes. [Check](check_recipe.py).

Checks: [faces](check_faces.py), [truncated normal](check_truncated_normal.py), [interest parameters and Gompertz](check_interest.py), [survey](check_face_survey.py) and its [correlations](survey.py), [GB2](check_gb2.py), [counts](check_counts.py), [gamma](check_gamma.py), [Lomax and location models](check_lomax.py), [vanishing index](check_index.py), [knee width](check_knee.py), [generalized Pareto](check_generalized_pareto.py), [finiteness](check_finiteness.py), [skew normal](check_skew_normal.py), [count families](check_count_cutoffs.py), [Student t](check_student_t.py), [gamma at every n](check_gamma_finite.py), [knee cutoffs](check_knee_cutoffs.py), [GB2 with a vanishing tail](check_gb2_knee.py), [limit experiments](check_limits.py) and [the engine](engine.py), which computes cutoffs from limit experiments, each under about two minutes by default.

## Status

The proofs are written. In Lean are Lemma 1 of chapter 22, the 7.38 bound of chapter 8, the three cutoffs of the gamma chapter, Theorem 23 on the gamma at every sample size, Theorem 27 (with one hypothesis stated as a coupling) and the tail bound of Theorem 7 for one dimension, see the [plan](../../roadmap/2027-01-01-uniform-inference.md#lean). Chapters 1 to 6 and 9 to 21 have been through one review by independent AI agents. They found no false theorem, and their corrections to the surrounding text are included. No person has reviewed the proofs. Chapter 22 has too; its review found two false side statements, now corrected. The sorting in chapter 7 has been reviewed too; two conclusions were false and are corrected. Theorem 27 in chapter 3 has been reviewed: the theorem stands, and its introduction claimed too much and is corrected. Theorem 28 in chapter 12, the functions of the Lomax in chapter 11, chapter 23 and Theorems 33 and 34 in chapters 13 and 21 were reviewed on 2027-01-02. In chapter 23 two parts of a lemma were false and are corrected; no cutoff changed. Proposition D in chapter 2 and chapter 8 are newer than the first reviews and unreviewed.
Chapter 6 on GB2 assumes its limit experiment. The numbers are checked by quadrature and simulation.

## Open

Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

- Tips that are not made of finitely many flat sides, such as a zero covariance matrix: [Proposition D](faces.md#bounds-in-terms-of-the-dimension) gives $\tfrac12\chi^2_{d-1}+\tfrac12\chi^2_d$ when the truth is on the boundary or the null is unbounded. A bounded null with the truth inside is open.
- The 15 families the [survey](survey.md) leaves undecided, and the 7 it places by analogy only.
- Cutoffs that use the estimated information matrix and distances, compared with the constant above.
- More families over their whole parameter space. Gompertz, the gamma, the Lomax, the generalized Pareto, the skew normal and the Student t with at least one degree of freedom are done; log-concavity in linear coordinates makes the next ones easiest.
- The conditions of [Theorem 27](interest.md#any-function-one-limit-per-family) for the families not yet in [the recipe](recipe.md#not-claimed), and a proof that 6.06 is enough for a tail probability of the gamma.
- Estimated truncation bounds.

## Prior work

Searched 2027-01-01. Papers marked * were not available in full and are known from an abstract or through another paper. The papers in the first group have been read (Andrews and Guggenberger only in the parts on size correction and the examples), and none contains Theorem A. That is a search result, not a proof that the theorem is new.

*The cutoff and the sharp bound*

- Andrews and Guggenberger ([2009](https://doi.org/10.3982/ecta7015)) define the size-corrected cutoff, the supremum of the limiting quantiles over local parameters (3.2), and prove that it gives correct asymptotic size (Theorem 2). That is our uniform cutoff, and $c(\hat\rho)$ is their plug-in version (Theorem 3). They compute the supremum numerically, example by example, and work out no likelihood ratio at a boundary.
  In their example of 2010 ([doi](https://doi.org/10.1017/S0266466609100051), Table 1) the symmetric $t$-test built on the constrained estimator has size 5.0 percent with one face, whatever the correlation. There the Wald set needs no correction and the Wilks set does.
- Batlle et al. ([2024](https://arxiv.org/abs/2310.02461), [2025](https://arxiv.org/abs/2510.11708)) study the same statistic for constrained Gaussian problems. They refute the conjecture that $\chi^2_1$ suffices. Lemma 5.2 of 2025 shows that $\chi^2_d$ is the smallest dominating law within the gamma family, and
  Section 5.2.1 says that no general result is known for where the worst case lies. Theorem A is a sharp tail bound at a fixed cutoff and counts faces. Neither result implies the other.
- Perlman ([1969](https://doi.org/10.1214/aoms/1177697723), Theorems 6.2 and 8.3) has $\tfrac12\chi^2_{p-1}+\tfrac12\chi^2_p$, with an estimated covariance, as the sharp bound over covariances in two cases: a point null inside a cone, and a cone as null inside the whole space.
  Theorem A is the mixed case, where the cone constrains both fits.
- Raubertas, Lee and Nordheim ([1986](https://doi.org/10.1080/03610928608829280)) study our statistic for nested polyhedral cones and call its general law intractable. They find conditions under which it increases stochastically as the truth moves along the null (Theorem 3.6), and so where the worst case lies. There is no bound by number of faces and no supremum over cones.
- Kopylev and Sinha ([2011](https://doi.org/10.1007/s13571-011-0022-z)) have the law at the corner for one interest and one nuisance parameter, both nonnegative, with correlation $\rho\ge0$ (Theorem 2.1). Its limit as $\rho\to1$ is $\kappa_2$, which they do not note. With three parameters they simulate, and they consider no truth away from the corner.
- Menéndez, Rueda and Salvador ([1992](https://doi.org/10.1214/aos/1176348904)) have [Theorem 1](criterion.md#case-1-no-correction) for convex cones with null $C\cap L$: same condition (Lemma 2.1) and same pointwise bound (2.9). They also find the exact size, that of testing $L$ against $\overline{C+L}$.
  Menéndez and Salvador ([1991](https://doi.org/10.1214/aos/1176348126)) did acute cones first, and show in a planar example that the bound fails for a non-acute cone. Neither paper bounds the size when the condition fails, which is the subject of Theorem A.

*Uniform inference near boundaries*

- Cavaliere, McCloskey, Pedersen and Rahbek ([2025](https://arxiv.org/abs/2507.19603)): uniform adaptive cutoffs by simulation and a Bonferroni step. Cox ([2024](https://arxiv.org/abs/2409.09962)): a uniform interval for one inequality, never longer than the usual one.
- Shedden and Ekvall ([2026](https://arxiv.org/abs/2610.33912)) and Ekvall and Bottai ([2022](https://arxiv.org/abs/2103.10236)): uniform sets from score statistics, the latter also at singular information.
- Self and Liang (1987), Drton (2009) and Bertinelli Salucci ([2026](https://arxiv.org/abs/2601.03909)): limits at a fixed truth. Brazzale and Mameli ([2024](https://arxiv.org/abs/2206.15178)) review nonregular likelihood ratios.
- Bei and Navjeevan ([2026](https://arxiv.org/abs/2602.07377)): functions with vanishing gradient, without a boundary. We found nothing on a level set tangent to a face.
- Gleser and Hwang (1987): when a valid set must be unbounded.

*Log-concave locations and vanishing indices*

- Lovász and Vempala ([2003 report](https://www.microsoft.com/en-us/research/wp-content/uploads/2016/02/tr-2003-04.pdf), journal version* [2007](https://doi.org/10.1002/rsa.20135)) have the geometric half of [Theorem 7](location.md): $P(f(X)\le c)\le c/\max f$ for a log-concave density on the line (Lemma 3.5a), and in $\mathbb R^d$ a bound proved by comparison with the $\Gamma(d)$ tail (Lemma 3.11). They call most such facts folklore.
- Fradelizi, Madiman and Wang ([2016](https://arxiv.org/abs/1508.04093)), sharpening Bobkov and Madiman ([2011](https://arxiv.org/abs/1012.5457)), bound the deviation of $\log f(X)$ from its mean, with the same extremal laws. Their bound from the maximum (Corollary 4.7) is the Chernoff form of the $\Gamma(d)$ tail. Nothing is said about likelihoods.
- Pereyra ([2017](https://arxiv.org/abs/1602.08590), Theorem 3.1) uses such a bound to enclose highest-posterior-density sets for log-concave posteriors. This is the closest statistical use we found. It is Bayesian, and has looser constants that need a large dimension.
- Hora and Buehler ([1966](https://doi.org/10.1214/aoms/1177699458), read in part) have the exact confidence statement for groups, with location as Example 3.1.
- Marchand et al. ([2008](https://arxiv.org/abs/0809.1027)): with a symmetric log-concave location bounded below, the flat-prior credible set can fall to coverage near $1-\tfrac32\alpha$. The set with the constant cutoff of Theorem 7 keeps its bound there.
- Liu, Martin and Syring ([2017](https://arxiv.org/abs/1302.1884)): $-\alpha\log X$ tends to an exponential as the gamma shape $\alpha\to0$, the limit behind the corner law in [gamma](gamma.md). They use it for simulation.
- Gamma mean with unknown shape: Grice and Bain* ([1980](https://doi.org/10.1080/01621459.1980.10477574)), Fraser, Reid and Wong* ([1997](https://doi.org/10.2307/3315359)), Krishnamoorthy and León-Novelo* ([2014](https://doi.org/10.1002/env.2261)). Known by title or abstract only, so a uniform statement in them is not excluded.
- We found no uniform cutoff for the gamma scale or mean, no corner law, and nothing on the Lomax scale as the index tends to zero.

*Rare counts and special edges*

- Poor coverage of constant-cutoff Poisson intervals at small means is known: Heinrich* (2003) at the 68 percent level, and Patil and Kulkarni* ([2012](https://doi.org/10.57805/revstat.v10i2.117)). Wang* (2007) gives exact minimum coverage for the binomial.
  We have not seen the values 16 percent and 6.2 in print. Chen ([2007](https://arxiv.org/abs/0707.2814), Theorem 11) reduces the Poisson infimum to the interval endpoints.
- Hogg* ([1956](https://doi.org/10.1214/aoms/1177728276)): the exact $\chi^2_2$ law for endpoints. Griffiths and Hill* ([2025](https://doi.org/10.25071/1874-6322.40621)): the GB2 test of the lognormal has no $\chi^2$ limit.
- Hjort and Pollard (1993), *Asymptotics for minimisers of convex processes*, is the source of the convexity argument in chapter 4. Cited from memory.

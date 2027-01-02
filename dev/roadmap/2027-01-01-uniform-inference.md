# Uniform likelihood inference: a subprogram

**Status:** under way, 2027-01-01. Issue: [#181](https://github.com/JonasMoss/univariateML/issues/181).
Theory: [Uniform Wilks sets](../research/uniform-wilks/README.md). It takes over the uniformity items of
[Inference beyond first-order asymptotics](2026-12-01-inference-beyond-asymptotics.md) (11 to 14 and the second item 17), and later its items 8 to 10.

## The question

**For each family and each parameter, which likelihood confidence set can be trusted everywhere in the model, and at what cutoff?**

The set is always the same: keep every value whose profile likelihood, over the **closed** model, is within $c$ of the maximum. The limit laws are part of the model, so a set can contain "normal" or "Poisson" as a value.
One number then summarizes each parameter.

> **The uniform cutoff** $c^*$ is the smallest constant $c$ such that the worst coverage over the whole model tends to at least 95 percent. It can be $\infty$.

Usual practice assumes $c^*=3.84$. The program finds out where that is true. The value $c^*$ depends on the free set, on what is held, and on the level, but not on how the parameter is transformed.

## What we know already

| Model and parameter | $c^*$ | Evidence |
|---|---:|---|
| Normal, mean and SD; any location-scale model with regular likelihood | 3.84 | invariance and the usual limit |
| Gompertz, $b$ and the mean | 3.84 | [written proof](../research/uniform-wilks/gompertz.md) |
| Gompertz, $a$ | 3.85 | same |
| Normal truncated to a half-line, mean and SD | 3.84 | [written proof](../research/uniform-wilks/truncated-normal.md) |
| Normal truncated to a bounded window, mean | 4.23 | same |
| Uniform on $(0,\theta)$, $\theta$ | 5.99 | exact: $D=2n\log(\theta/\max x)\sim\chi^2_2$ |
| Poisson, mean | 6.19 | [exact sums](../research/uniform-wilks/check_counts.py) |
| Any one-parameter exponential family | at most 7.38 | [proved, at every $n$](../research/uniform-wilks/rare.md) |
| Gamma, scale and mean | 5.99 | [written proof](../research/uniform-wilks/gamma.md) |
| Gamma, shape | 3.84 | same |
| Lomax, scale | 5.99 | [written proof](../research/uniform-wilks/lomax.md) |
| Lomax, index | 3.84 | same |
| Any scale with log-concave $\log X$, other parameters known | at most 5.99 | [written proof, at every $n$](../research/uniform-wilks/location.md) |
| Generalized Pareto with known threshold, shape | 3.84 | [written proof](../research/uniform-wilks/generalized-pareto.md) |
| Same, endpoint | 5.99 | same |
| Same, scale, mean and a fixed quantile | 7.05 | same |
| Transformed gamma, Burr, ex-Gaussian, every parameter | finite | [written proof](../research/uniform-wilks/finiteness.md) |
| Negative binomial with a free extra zero mass: size, success probability, parent mean | $\infty$ | same; the likelihood is bounded |
| Student t with $\nu\ge1$ | 3.84 to 3.85, up to 4.02 for the 99% quantile | [written proof](../research/uniform-wilks/student-t.md) |
| Gamma scale and mean at every $n$ | $5.99\,n/(n-1)$ | [proved in Lean](../research/uniform-wilks/gamma-finite.md) |
| Skew normal, mean and SD | 3.84 | [written proof](../research/uniform-wilks/skew-normal.md) |
| Same, $\omega$ | 5.14 | same |
| Same, $\xi$ and the slant | about 6.5 and 7.0 | same; the limits are proved, their quantiles simulated |
| Negative binomial, mean | 5.99 | [lower bound proved](../research/uniform-wilks/counts.md), upper bound in part computed |
| Same, size and success probability | at least 6.185 | same |
| Three-parameter lognormal, threshold and sdlog | $\infty$ | the likelihood is unbounded, so the set is empty. For meanlog $D$ is undefined |

**The Poisson mean is a warning.** The total count is Poisson with mean $n\mu$, so a small mean with $n\mu$ bounded never becomes normal. At $n\mu$ just above $1.92$ the value is rejected whenever all counts are zero, which has
probability $e^{-1.92}=.147$. The worst size of $3.84$ is $16\%$ **at every $n$**. This is larger than anything found at the regular edges.

**So is the gamma.** With $n\cdot$shape bounded the scale and the mean have the same trouble without any atom: $3.84$ has worst size $14.7\%$, and $5.99$ works.

## What we expect to learn

Guesses, stated so that they can fail. The scouting round on 2027-01-01 already changed four of them.

1. **Regular edges hardly matter.** With one face $c^*\le4.23$, and the gain is invisible at ordinary $n$. Mostly confirmed.
2. **Vanishing information matters most.** Where the total information about a parameter can stay bounded, $c^*$ is at least $5.99$. *First version: every count mean needs at least 6.2. Wrong for the negative binomial with free size, where an all-zero sample rejects nothing.*
3. **Moving endpoints are tractable.** Finite $c^*$, $5.99$ for one endpoint, more for functions of two. The width of a uniform appears to need $9.49$.
4. **Singular information is harmless for some parameters and not for others.** At zero slant the skew normal location and slant are fine, and $\omega$ needs $5.14$. *Confirmed. But near the half-normal the location and the slant need about 6.5 and 7.0, because a knee width is lost there.*
5. **Lost identifiability is the real enemy.** Where a parameter disappears at an edge, $c^*$ is large or infinite, and another statistic is needed. *Half right. Losing a parameter is not enough: the transformed gamma keeps a finite cutoff. But with a bounded likelihood $c^*$ can be infinite, as for the [negative binomial with a free zero mass](../research/uniform-wilks/finiteness.md#too-few-informative-observations).*
6. **Means are easier than native coefficients at regular edges only.** For the gamma the mean is hard and the shape is easy.

## Win conditions

1. **Theory.** The theorems in the folder survive independent review. Each local type in the [asymptotics map](../research/asymptotics-coverage/README.md) has a theorem giving $c^*$, or an example showing that no general one exists.
   Types: regular, face, vanishing information (rare counts, tiny shapes), moving endpoint, singular information, lost identifiability.
2. **Map.** Every base family with all coefficients free has an entry for each native parameter: a value of $c^*$, two-sided bounds, or a proof that it is infinite. For an infinite value the entry names the edge that causes it and gives $c^*$ away from that edge.
   An entry that covers only some of the edges is marked partial. Held subsets come next, then modifiers.
3. **Honest finite samples.** For each finite $c^*$, computed worst coverage over the parameter space at $n=20$, $100$ and $500$, so that nobody mistakes a limit for a guarantee.
4. **Use.** A decision on whether `confint()` should offer this set, with the edge named in the output and a clear statement where no valid set exists. This is separate from the 2.0 release.
5. **Paper.** One theorem, one map and a few surprising examples.

**What would count as failure.** If most parameters have $c^*=\infty$ or are irregular in ways specific to one family, a constant cutoff is the wrong idea. Then we keep the map of why and move to another statistic.

## Order of work

**Stage 0. Foundations.** The proofs have had one agent review. A [first literature search](../research/uniform-wilks/README.md#prior-work) is done, and the closest papers have been read. None has the sharp bound for $m$ faces. Both halves of the location bound are known, but we have not found them combined.

**Stage 1. First problems**, by value per effort.

1. *Exponential families.* The [7.38 bound](../research/uniform-wilks/rare.md) is proved, and the smallest valid cutoffs of the count families are [tabulated](../research/uniform-wilks/counts.md).
2. *Gamma over its whole space.* [Written](../research/uniform-wilks/gamma.md): 3.84 for the shape, 5.99 for the scale and the mean, and a cutoff that uses $n\cdot$(estimated shape) and is right everywhere. The [Lomax](../research/uniform-wilks/lomax.md) is written too. A [general theorem](../research/uniform-wilks/vanishing-index.md) covers an index next to one scale. With a knee width that is lost too, as in the transformed gamma and the Burr, [simulation](../research/uniform-wilks/lost-knee.md) gives cutoffs of 6.4 to 7.0, and a finite cutoff is proved to exist near that edge. The limit law behind the numbers is proved too. The [GB2](../research/uniform-wilks/gb2-knee.md), with a fourth lost parameter, also has a finite cutoff there. Next: the GB2 with both shapes small.
3. *Cusps.* When the interest parameter contains a fractional power of a regular coordinate, the null collapses locally. Expected cutoffs are 3.84, 4.23 or 5.14 by parity. Cases: skew normal, folded normal, EMG.

Next: pivotal families with the lognormal and Weibull means, zero-modified families, and functions of two endpoints.

**Pilot: eleven models, one per difficulty.**

| Model | What it tests | State |
|---|---|---|
| normal | the trivial case | done |
| Gompertz | regular face, whole space | written |
| truncated normal | uniform corner | written for known bounds |
| uniform endpoint | moving support | exact |
| Poisson | rare counts | computed; bounds proved |
| gamma | tiny shape | written |
| three-parameter lognormal | unbounded likelihood | immediate |
| negative binomial | rare counts and a face together, with a nuisance | partly written |
| Student t with free scale, df at least 1 | regular faces at both ends | written |
| skew normal | singular information and a one-sided limit | written |
| generalized Pareto with known threshold, shape at least $-1$ | endpoint that turns on as the shape changes | written |

**Decision point.** Review the guesses above against the pilot, then decide whether to do all families.

**Stage 2. All base families**, grouped by local type rather than one by one.

**Stage 3. Functions and accuracy.**

- *Functions of the parameters:* means, variances, quantiles and survival probabilities. The [theory](../research/uniform-wilks/interest.md) for regular edges is written. [A recipe](../research/uniform-wilks/recipe.md) covers every function in about 35 families, and an [engine](../research/uniform-wilks/engine.py) computes the cutoffs from the limits.
- *Bartlett correction.* It improves accuracy away from edges, but assumes an expansion that fails near them. The questions are whether the factor stays bounded up to an edge, whether correcting can make the worst case worse, and what replaces it there.
  At $n=200$ the Gompertz error from the normal approximation is already larger than the error from the edge, so this is where the practical gains are. Counts cannot be corrected this way because of their lattice.
- *Simulated cutoffs.* Whether simulating $D$ under each null value (a test-inversion bootstrap) has uniform coverage. It can fail where a nuisance parameter is near an edge.
- *Cutoffs that depend on the data*, such as $c(\hat\rho)$.

## Lean

Scoped 2027-01-02 by reading the statements in our library, the vendored libraries and Mathlib at our pin. Stages 1 and 2 of the order below are done. Of the modules named under *Reuse*, none has been built here yet.

**The main gap.** `Asymptotics` proves limits at a *fixed* truth. Uniform coverage needs truths that move with $n$. `IIDSample P ν` is fine, since $P$ and $\nu$ may differ for each $n$, but the local theorems fix one pair.
Outside the families only 13 files work with rows, mostly in [Uniform](../lean/Asymptotics/Uniform). They give a [row central limit theorem](../lean/Asymptotics/Uniform/CLT.lean), [coverage over compact parameter sets](../lean/Asymptotics/Uniform/Coverage.lean)
and likelihood ratio limits for regular exponential families and the Poisson with its mean in a compact subset of $(0,\infty)$. They stop short of every edge in this programme.

**What is there and what is missing**

| Needed | Have | Missing |
|---|---|---|
| Cutoff as a supremum over limit laws (Lemma 1) | probability laws on a compact space are compact (Mathlib); portmanteau | done, in [Cutoff](../lean/Asymptotics/Uniform/Cutoff.lean) |
| Limits are limit experiments (Theorem 26) | finite-dimensional convergence tools | converging together in $[0,\infty]$; the nets. With convergence on the nets assumed this is short |
| Proposition 1, the Gaussian and Poisson form | Lindeberg for rows; rare cells with moving probabilities; joint laws of edges and scores at a fixed truth | mostly available, see *Reuse*. Still to prove: every subsequential limit has this form, and the mass lost at infinity |
| Flat faces (Theorems 1, 2, A) | projections on convex sets; the one-face law for a point null; Gaussian measure of planar sectors | the law with a linear null, the angular integral, monotonicity in the distance, $\kappa_N$ |
| Regular edges, uniformly (Theorems 4, 6) | expansions, localization and cones at a fixed truth; concave maxima on random domains | the same for rows. The concave case is the cheapest |
| Location models (Theorem 7) | one-dimensional log-concave bounds | $d=1$ is done, in [Location](../lean/Asymptotics/Uniform/Location.lean), as the tail bound. For $d>1$ Prékopa–Leindler, see *Reuse* |
| Gamma (chapter 9) | bounds for digamma and trigamma; uniqueness of Laplace transforms | the moments of $W$ and a uniform normal limit for the shape. The tail bound of Lemma 1 and the independence of the mean and $W$ are [done](../lean/Asymptotics/Uniform/GammaCorner.lean) |
| Knees and walls (Theorems 9 to 12) | Poisson windows at a fixed edge law | edge laws that change with $n$, and the knee likelihood as their limit |
| Finiteness (Theorem 13) | covering numbers, chaining; bracketing, see *Reuse* | the floor argument, and brackets for likelihood ratios in Hellinger distance |
| Numbers such as 6.85 | interval certificates for deterministic functions | certified bounds on quantiles of suprema of Poisson functionals. Leave these simulated |

**Reuse.** Our two vendored libraries contain much of the general theory at the commits we already pin, so these modules need copying but no porting ([how to add them](../lean/Vendor/README.md)). I read the statements of the modules marked with a star, and only the module descriptions of the others.

| Module | Gives | New files |
|---|---|---|
| `PaperLib.Probability.CentralLimitTheorem.TriangularArrayCLT`* | i.i.d. rows in $\mathbb R^d$ converge to a given infinitely divisible law if and only if jump measure, truncated covariance and drift do. Each row has its own probability space | 49 |
| `PaperLib.Probability.CentralLimitTheorem.BerryEsseen.Rate`* | Berry–Esseen with constant 27 | 31 |
| `PaperLib.Statistics.Asymptotic.CompositeWilks`* | Wilks with nuisance parameters, for rows, given the quadratic expansions | 20 |
| `PaperLib.Statistics.Asymptotic.Contiguity.LeCamThird` | contiguity and Le Cam's third lemma | 8 |
| `PaperLib.Statistics.Sufficiency.Basu`* | Basu's theorem | 3 |
| `PaperLib.Probability.EmpiricalProcess.{L2Bracketing, SieveMLE}` | $L^2$ and uniform brackets; Shen and Wong's rate for sieve maximum likelihood | 2 and 18 |
| `TauCeti.MeasureTheory.Integral.PrekopaLeindler.Basic`* | Prékopa–Leindler in $\mathbb R^d$ | 8 |
| `TauCeti.Probability.Distributions.ChiSquared.Quantile` | the chi-square law and its quantiles | 7 |

Newer TauCeti commits also have Poisson random measures on general spaces and the one-dimensional Lévy–Khintchine theorem, but they use Lean 4.37 or later. The [asymptotic statistics library](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory) of Wei, Zheng, Fang and Lu has contiguity, local asymptotic normality and Donsker theorems under Lean 4.29, so using it means porting. We found no formalized theorem on uniform validity of likelihood ratio sets.

**Technical choices to settle first**

1. *The statistic.* Define $D$ in `ℝ≥0∞` from suprema in `EReal` over the closed model, and require the free supremum to be finite. Otherwise $\infty-\infty$ gets a junk value and a theorem can be true for the wrong reason.
2. *Measurability.* State size with the measure of the event, which Lean reads as outer measure. Lemma 1 as proved needs measurable $D$, so show that for each model, by a countable dense subset or by lower semicontinuity.
3. *Uniformity.* State results as $\limsup_n\sup_\theta P_\theta(D>c)\le\alpha$ over the whole parameter space, and reduce to sequences once, in general. No compactness is needed.
4. *Rows.* Add a row version of the local theorems with the fixed truth as a special case. Do not copy the fixed-truth files.
5. *Subsequences instead of rates.* The written gamma proof uses Berry–Esseen. The row central limit theorem along subsequences gives the same conclusion with less to import.
6. *Independence in the gamma.* Basu's theorem is available but needs completeness and sufficiency first. A direct argument is shorter. $W$ is scale invariant, and changing the rate tilts the density by a function of the sum. So $E\{f(W)e^{-sS}\}=Ef(W)\,Ee^{-sS}$ for $s\ge0$, and uniqueness of Laplace transforms gives independence.

**Order**

1. *Foundations, done:* the [definitions and Lemma 1](../lean/Asymptotics/Uniform/Cutoff.lean) and the [statistic](../lean/Asymptotics/Uniform/LikelihoodRatio.lean). An undefined statistic counts as $\infty$, so as a rejection.
2. *Finite-sample results, done:* the [7.38 bound](../lean/Asymptotics/Uniform/ExpTail.lean) for closed one-parameter exponential families, and [Theorem 7 for $d=1$](../lean/Asymptotics/Uniform/Location.lean). Both hold at every $n$. A point mass at an end of the range is included as a truth; an end without an atom has no density and is not.
   *Theorem 27, done up to one step:* [any function of the parameters](../lean/Asymptotics/Uniform/AnyFunctionCutoff.lean), [Lemma 2](../lean/Asymptotics/Uniform/Visible.lean) and [Proposition 6](../lean/Asymptotics/Uniform/LevelSet.lean). (H1) is assumed as a coupling. It is constructed when the likelihood depends on the data through a [statistic that converges in law](../lean/Asymptotics/Uniform/AnyFunctionStatistic.lean). Deriving it from hypo-convergence in law in general is open. No family has been put in yet.
3. *The first whole family, done:* the gamma with both parameters unknown, over every shape and scale. The smallest uniformly valid 95 percent cutoff is $2\log20$ for the [mean](../lean/Asymptotics/Uniform/GammaMean.lean) and the [scale](../lean/Asymptotics/Uniform/GammaScale.lean), and the $\chi^2_1$ quantile for the [shape](../lean/Asymptotics/Uniform/GammaShapeCutoff.lean). The limit laws between the corner and the regular case are not identified in Lean; the cutoffs need only tail bounds.
   *At every sample size, done:* for $n\ge2$ the exact 95 percent cutoff is $2\log20\cdot n/(n-1)$, for the [mean](../lean/Asymptotics/Uniform/GammaFiniteLemma.lean) and the [scale](../lean/Asymptotics/Uniform/GammaFiniteScale.lean).
4. *Theorem 26* with convergence on nets as a hypothesis, then Theorems 1 and 2 for the geometry.
5. *Rows for concave likelihoods,* then Gompertz.
6. *Moving edge laws,* then Theorem 9. Most of the survey's entries at $5.99$ rest on it or on rare counts.
7. Later: Theorems A, 10 to 13 and 15 to 21.

The [survey](../research/uniform-wilks/survey.md) as a whole is not a target. It is a table of separate claims, many of them guesses, and only rows with a written proof can be formalized.

## Out of scope for now

Misspecification, dependence, regression, model selection before inference, and sets that are not based on the likelihood. Shortest or optimal sets belong to the [geometry program](../research/geometry/README.md) and [#81](https://github.com/JonasMoss/univariateML/issues/81).
Intervals tailored to one irregular family stay in [#139](https://github.com/JonasMoss/univariateML/issues/139).

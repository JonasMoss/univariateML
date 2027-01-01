# Uniform likelihood inference: a subprogram

**Status:** proposal, 2027-01-01, waiting for Jonas. Issue: [#181](https://github.com/JonasMoss/univariateML/issues/181).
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
| Poisson, mean | about 6.2 | [exact sums](../research/uniform-wilks/check_counts.py) |
| Three-parameter lognormal, any parameter | $\infty$ | the likelihood is unbounded, so the set is empty |

**The Poisson mean is a warning.** The total count is Poisson with mean $n\mu$, so a small mean with $n\mu$ bounded never becomes normal. At $n\mu$ just above $1.92$ the value is rejected whenever all counts are zero, which has
probability $e^{-1.92}=.147$. The worst size of $3.84$ is $16\%$ **at every $n$**. This is larger than anything found at the regular edges, and the same corner should appear in every count family with a small mean.

## What we expect to learn

Guesses, stated so that they can fail.

1. **Regular edges hardly matter.** With one face $c^*\le4.23$, and the gain is invisible at ordinary $n$. Mostly confirmed.
2. **Rare counts matter most.** Every count family whose mean can tend to zero has $c^*\ge6.2$ for the mean. If right, this is the most useful practical finding.
3. **Moving endpoints are tractable.** They have their own limits, with finite $c^*$ near $5.99$.
4. **Singular information often does no harm.** $D$ does not depend on the coordinates, so when the information vanishes only because a parameter enters through its cube, $D$ can still be $\chi^2_1$. The skew normal at zero slant is the test.
5. **Lost identifiability is the real enemy.** Where a parameter disappears at an edge, $c^*$ is large or infinite, and another statistic is needed.
6. **Means are easier than native coefficients.** True at regular edges. Rare counts show that it is not true in general.

## Win conditions

1. **Theory.** The theorems in the folder survive independent review. Each local type in the [asymptotics map](../research/asymptotics-coverage/README.md) has a theorem giving $c^*$, or an example showing that no general one exists.
   Types: regular, face, rare counts, moving endpoint, singular information, lost identifiability.
2. **Map.** Every base family with all coefficients free has an entry for each native parameter: a value of $c^*$, two-sided bounds, or a proof that it is infinite. For an infinite value the entry names the edge that causes it and gives $c^*$ away from that edge.
   An entry that covers only some of the edges is marked partial. Held subsets come next, then modifiers.
3. **Honest finite samples.** For each finite $c^*$, computed worst coverage over the parameter space at $n=20$, $100$ and $500$, so that nobody mistakes a limit for a guarantee.
4. **Use.** A decision on whether `confint()` should offer this set, with the edge named in the output and a clear statement where no valid set exists. This is separate from the 2.0 release.
5. **Paper.** One theorem, one map and a few surprising examples.

**What would count as failure.** If most parameters have $c^*=\infty$ or are irregular in ways specific to one family, a constant cutoff is the wrong idea. Then we keep the map of why and move to another statistic.

## Order of work

**Stage 0. Foundations.** The proofs have had one agent review. The literature search remains.

**Stage 1. Pilot: ten models, one per difficulty.**

| Model | What it tests | State |
|---|---|---|
| normal | the trivial case | done |
| Gompertz | regular face, whole space | written |
| truncated normal | uniform corner | written for known bounds |
| uniform endpoint | moving support | exact |
| Poisson | rare counts | computed, needs a proof |
| three-parameter lognormal | unbounded likelihood | immediate |
| negative binomial | rare counts and a face together, with a nuisance | open |
| Student t with free scale | regular face, and very heavy tails at the other end | open |
| skew normal | singular information and a one-sided limit | open |
| generalized Pareto | endpoint that turns on as the shape changes | open |

**Decision point.** Review the guesses above against the pilot, then decide whether to do all families.

**Stage 2. All base families**, grouped by local type rather than one by one.

**Stage 3. Functions and accuracy.**

- *Functions of the parameters:* means, variances, quantiles and survival probabilities. The [theory](../research/uniform-wilks/interest.md) for regular edges is written.
- *Bartlett correction.* It improves accuracy away from edges, but assumes an expansion that fails near them. The questions are whether the factor stays bounded up to an edge, whether correcting can make the worst case worse, and what replaces it there.
  At $n=200$ the Gompertz error from the normal approximation is already larger than the error from the edge, so this is where the practical gains are. Counts cannot be corrected this way because of their lattice.
- *Simulated cutoffs.* Whether simulating $D$ under each null value (a test-inversion bootstrap) has uniform coverage. It can fail where a nuisance parameter is near an edge.
- *Cutoffs that depend on the data*, such as $c(\hat\rho)$.

## Out of scope for now

Misspecification, dependence, regression, model selection before inference, and sets that are not based on the likelihood. Shortest or optimal sets belong to the [geometry program](../research/geometry/README.md) and [#81](https://github.com/JonasMoss/univariateML/issues/81).
Intervals tailored to one irregular family stay in [#139](https://github.com/JonasMoss/univariateML/issues/139).

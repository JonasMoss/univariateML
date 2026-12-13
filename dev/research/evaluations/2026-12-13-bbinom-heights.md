# Beta-binomial existence and exact face comparisons

2026-12-13 · [#67](https://github.com/JonasMoss/univariateML/issues/67) and
[#75](https://github.com/JonasMoss/univariateML/issues/75)

For a nonempty count sample, let $H_N$ be the supremum of the ordinary
beta-binomial likelihood at a feasible integer size $N$, optimizing both
positive shapes. **Every $H_N$ is algebraic**, even when the supremum is
unattained or the maximizing shapes are nonunique. For positive total it
differs from the fitted Poisson height. Both results are unconditional.

## Why a field derivation works

The [written compact square argument](2026-11-25-bbinomfree-math-report.md#L126)
uses real closed field elimination. Lean can use the existing exhaustive
face results instead. This avoids computing an optimizer or proving that
the set of stationary points is finite.

Let $D$ be any field derivation of the reals over the rationals. If $y$
is transcendental there is such a $D$ with $Dy=1$. Indeed, include $y$
in a transcendence basis, and send every basis element $u$ to
$u+\varepsilon$ in the dual numbers, where $\varepsilon^2=0$. This
defines a map on the polynomial algebra whose reduction is the inclusion.
The fraction field is a localization and the extension from there to the
reals is separable algebraic. Formal smoothness therefore lifts the identity
on the reals through reduction modulo $\varepsilon$, extending the map.
The coefficient of $\varepsilon$ is the desired derivation.
See [algebraic_of_derivations_zero](../../lean/UnivariateML/Generic/AlgebraicDerivations.lean).

At an interior maximum $(a,b)$, move along the line
$(a+tDa,b+tDb)$ for small real $t$. For a positive affine factor $f$
in the rising products its log derivative along the line at zero is
$Df/f$. For the combinatorial factors it is zero. Summing these terms
gives $D L/L$ for the ordinary likelihood $L$, by the product and quotient
rules. Equivalently, $u\mapsto D(\exp u)/\exp u$ is additive, so the
identity for the log likelihood follows term by term. Fermat's theorem
forces $D L=0$ for every $D$. Thus $L$ is algebraic. The proof assumes
neither continuity of $D$ nor an exponential chain rule for $D$.
See [critical_derivation_zero](../../lean/UnivariateML/Family/BBinomCritical.lean).

For $N=0$ the only feasible sample is all zeros and the likelihood is one.
At positive size the positive shapes have positive rising factors.
The [held-size theorems](../../lean/UnivariateML/Family/D7BBinom.lean)
give all remaining suprema in the absence of an interior maximum.
A point mass gives one. An endpoint mixture gives the fitted Bernoulli
likelihood of the recoded endpoints. An interior count in the
nonattaining case gives the fitted binomial likelihood. The proportions
are rational and all these ordinary heights are algebraic.
See [held_size_height_isAlgebraic](../../lean/UnivariateML/Family/AlgebraicBBinomHeights.lean).

## What changes for free size

Let $\mu,V$ denote the empirical mean and variance with divisor $n$.
The [earlier review](2026-11-28-atlas-coverage42-report.md#source-scope-and-arithmetic)
identified the missing strict comparison at $V=\mu$. For positive total
$S$, the Poisson likelihood is a positive rational multiple of $e^{-S}$.
[Integer exponential transcendence](../../lean/UnivariateML/Generic/D8ExpInteger.lean)
and the preceding proof exclude equality with every $H_N$.

[AlgebraicBBinomHeights.all_free_criterion](../../lean/UnivariateML/Family/BBinomStrict.lean)
puts this together
with the [existing criterion](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L983).
It preserves the constant, binary and mixed-endpoint cases. Otherwise
there is a strictly positive observation below another observed count.
In the following tests the witness is an attained fixed-size profile.

| Dispersion | Existence if and only if some witness satisfies | Assumption |
|---|---|---|
| $V<\mu$ | $N<\mu^2/(\mu-V)$ and height at least the best binomial height | None |
| $V=\mu$ | Height strictly above fitted Poisson | None |
| $V>\mu$ | Height at least the fitted negative-binomial height | None |
| $V>\mu$ | Height strictly above the fitted negative-binomial height | Real Schanuel |

The last row uses [negative-binomial stationary heights](../../lean/UnivariateML/Family/TranscendenceNegBinomial.lean).
The proof passes real Schanuel explicitly. A positive stationary shape $a$
has $s=\log(1+\mu/a)>0$ rational in $a$ by the score. If the height
were algebraic, then $s,nas$ and both exponentials would be algebraic
over $\mathbb Q(a)$, forcing $na$ rational under Schanuel. This contradicts
transcendence of $a$. Separate from this stronger assertion, the entire
three-branch atlas criterion is unconditional.

The equality exclusions concern **optimized** heights. An arbitrary
feasible point could equal a face while a better finite fit exists.
The proof takes a global maximizer before upgrading the comparison.
No claim is made about ties across finite sizes or an effective stopping
rule in every tail case.

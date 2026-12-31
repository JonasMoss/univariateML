# Pearson IV: the global fit is unique for almost every sample

[Issue #176](https://github.com/JonasMoss/univariateML/issues/176) ·
[Attainment and sampling laws](../asymptotics-coverage/seven-families.md#pearson-type-iv) ·
[Check](pearson4_uniqueness_check.py)

**Result.** Fix the multiplicities and let the distinct levels vary. In each
of the twelve hold patterns that leave location or scale free, the set of
samples with two different global maximizers is Lebesgue-null once there are
at least four distinct levels. Three levels suffice when the power is held.
With location and scale both held, every attained fit is unique without
exception, by [strict concavity](../evaluations/2026-12-30-seven-families.md#pearson4).
All statements are conditional on attainment.

This settles uniqueness for all 15 free subsets under the
[completion rules](../../COMPLETION.md#mathematical-results). The proof is
written. It is not in Lean.

## Proof

Write $\lambda$ for location, $\alpha>0$ for scale, $q>1/2$ for the power
(the coefficient `m`) and $\nu$ for skew. The derivative of the log density in
the observation is

$$
g_\theta(x)=-\frac{N_\theta(x)}{D_\theta(x)},\qquad
N_\theta(x)=2q(x-\lambda)+\nu\alpha,\qquad
D_\theta(x)=(x-\lambda)^2+\alpha^2 .
$$

**The score determines the parameters.** Suppose $N_\theta/D_\theta$ and
$N_{\theta'}/D_{\theta'}$ are the same rational function. Each $D$ is monic and
irreducible over the reals. Each $N$ has degree exactly one because $q>0$, so
it is coprime to $D$. Both fractions are therefore in lowest terms with monic
denominators, which gives $D_\theta=D_{\theta'}$ and $N_\theta=N_{\theta'}$.
The first equality gives $\lambda=\lambda'$ and $\alpha=\alpha'$. The second
then gives $q=q'$ and $\nu=\nu'$.

**Distinct parameters agree at three levels at most.** The two scores agree
at $x$ exactly when $P(x)=0$, where
$P=N_\theta D_{\theta'}-N_{\theta'}D_\theta$ is a polynomial of degree at most
three with leading coefficient $2(q-q')$. For $\theta\ne\theta'$ it is not the
zero polynomial, so it has at most three real roots. If $q=q'$ the cubic term
cancels and there are at most two.

**Comparison.** The density is positive and smooth on the whole line and
jointly analytic in the observation and the parameters. The fitted domains
($q>1/2$, or $q\ge1$ when location, scale and power are all free) and their
coordinate sections are locally compact and second countable. The
[comparison theorem](../evaluations/2026-11-27-uniq-generic-math-report.md#the-theorem)
applies in the chart of distinct levels. Outside a null set, all global
maximizers of a sample have the same sample gradient. The component at level
$x_j$ is the multiplicity of $x_j$ times $g_\theta(x_j)$, and the
positive multiplicities cancel. Two different maximizers would then have
scores that agree at every level. This is impossible with four levels, or with
three when $q$ is held. $\square$

## Scope

* The argument does not use stationarity, so holding coefficients only removes
  competitors. The boundary $q=1$ of the fitted domain is included.
* "Almost every" cannot be dropped. With $q=1$ and $\nu=0$ held this is the
  Cauchy model, and two equally frequent levels give a
  [continuum of joint location and scale fits](../asymptotics-coverage/seven-families.md#pearson-type-iv).
  Location alone can tie on symmetric samples.
* The bounds of four and three levels are what the argument needs. Samples with fewer
  levels are not classified here.
* The result compares global maximizers. The likelihood can still have
  several local maxima. An example with
  [two local maxima in scale](../evaluations/2026-11-08-pearson4-theory-data/proofs.md)
  is known, so the fitter still has to search globally. Nothing here
  certifies a numerical fit or resolves a tie in binary64.

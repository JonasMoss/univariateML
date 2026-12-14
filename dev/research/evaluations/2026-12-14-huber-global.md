# Global Huber likelihood at both limiting laws

Written proof, 14 December 2026 · [Normal truth](2026-12-14-huber-normal.md) ·
[Laplace truth](2026-12-14-huber-laplace.md)

## The fitted problem

Take iid observations and estimate all three coefficients in the
[Huber dossier](../../../univariateML-cpp/include/cppunivariate/distributions/huber/README.md),
including the tuning constant $e=\epsilon$. The loss in units of
$\sigma$ is
$$
 \rho_e(z)=\tfrac12 z^2-\tfrac12(|z|-e)_+^2.
$$
The density is proportional to $\exp(-\rho_e((x-\mu)/\sigma))$.
Use the actual normalizing integral, including its shape dependence.
Adjoin the normal and Laplace limits with finite location and positive
scale. For every nonconstant sample, a measurable maximizing choice in
this closure exists and the maximum equals the ordinary supremum.
Under either limiting law every such estimator is strongly consistent.
At the normal this means $(\mu,\sigma)$ approach the true mean and SD
and $e\to\infty$. At the Laplace law $(\mu,\sigma/e)$ approach the
true location and Laplace scale and $e\to0$. The same conclusions hold
for vanishing average log likelihood slack, in the same mode as the
slack. The companion proofs treat the finer localization and actual
choice among ordinary and boundary fits.

## A common scale

Use $s=\sigma/\min(e,1)$ and $z=(x-\mu)/s$. For $1\le e\le\infty$
use the displayed loss with $\rho_\infty(z)=z^2/2$. For $0<e\le1$
put $h=e^2$. The loss becomes
$$
 \rho_e(z/e)=|z|-h/2+k_h(z),\qquad
 k_h(z)=\frac{(h-|z|)_+^2}{2h}.
$$
At zero use $k_0=0$ and the loss $|z|$. As $0\le k_h\le h/2$,
both formulas extend continuously, jointly in $(z,e)$, to the
compact shape interval $[0,\infty]$. They agree at one. Both losses
are at least $|z|-1/2$, using monotonicity in $e$ above one.
They are bounded above on $|z|\le1$. Their exponential kernels
therefore have positive continuous integrals by domination and
the normalized densities satisfy
$$
             p_{\mu,s,e}(x)\le (C/s)\exp(-|x-\mu|/s).
$$
This also gives pointwise approximation to either face at fixed
$\mu,s$ and proves normalization of each extension. The scale at
zero is the mean absolute deviation from the Laplace center.

## Existence and consistency

The average log likelihood is bounded above by
$\log(C/s)-\overline{|X-\mu|}/s$. For nonconstant data the
average absolute deviation is bounded away from zero uniformly in
$\mu$, by the range divided by $n$. Every upper level set above a
finite benchmark thus confines $s$ to a compact positive interval,
then $\mu$ to a bounded interval. Continuity gives existence and
approachability gives equality to the ordinary supremum. Use the
continuous maximum theorem on a countable exhaustion by compact boxes
and choose from the first attaining the countable supremum. This
gives a measurable estimator, with a fallback for constants.

At either truth the true log density is integrable. The same
confinement holds on deterministic boxes eventually almost surely
for all trials within one unit of truth in average log likelihood
or better. Use the strong law at truth, convergence of the empirical
first absolute moment, and two separated intervals with positive
limiting sample fractions for the lower deviation bound. On each
box the log density is jointly continuous with an absolute bound
$C'(1+x^2)$, since on the upper chart the loss is at most $z^2/2$
and on the lower chart at most $|z|$. This is integrable for both
laws. The uniform strong law follows by finite covers and dominated
convergence of the local moduli of continuity.

The only maximizer of the expected log density is the true law by
relative entropy. The unique mode identifies $\mu$. A normal has
quadratic log tails, a Laplace density a cusp at the center, and
a finite Huber density a quadratic center with linear log tails.
These properties separate all three types, and the scale within
either boundary type is identified. Compactness now gives the
assertions for all maximizing choices. For convergence in probability
apply the pathwise argument to further subsequences with almost surely
vanishing average slack.

The results concern exact optimization. In particular a likelihood
comparison whose tolerance grows with $n$ need not resolve the
order-one gains over the fitted normal or Laplace law.

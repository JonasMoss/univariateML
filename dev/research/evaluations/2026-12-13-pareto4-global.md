# Global Pareto IV fits at shifted Pareto truth

Written proof, 13 December 2026 · [Estimator laws](2026-12-13-pareto4-fit.md) ·
[Coverage map](../asymptotics-coverage/README.md)

## Two experiments in three rows

For [Pareto IV](../../../univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md)
hold the minimum parameter $\mu$ fixed. Translation of the observations by
$-\mu$ gives exactly [Burr](../../../univariateML-cpp/include/cppunivariate/distributions/burr/README.md).
Write $\alpha,\gamma,\sigma$ for `shape1`, `shape2` and `scale`.
Take iid observations with
$$
 Y=\log(X-\mu)=b_0+\mathrm{Exp}(\lambda_0),\qquad
 b_0=\log\sigma_0,\qquad \lambda_0>0 .
$$
The Pareto **support endpoint** on the original scale is
$\mu+\sigma_0$. It differs from the held threshold $\mu$.
The transformed likelihood omits a parameter-independent Jacobian.

Free both shapes. Either fit $\sigma$ too or hold it at $\sigma_0$.
In the coverage map limit 4 with `min` held is the first experiment.
Limits 4 and 5 with `min+scale` held name the same second experiment.
The limit-4 description lists the general path and limit 5 records
a specific detector. A different held scale does not place the
same truth on this face.

Use
$$
 b=\log\sigma,\qquad \tau=1/\gamma,\qquad
 \lambda=\alpha\gamma,\qquad g(x)=\log(1+e^x).
$$
The log density of $Y$ for finite coefficients is
$$
 \log\lambda-\lambda(y-b)-(1+\lambda\tau)g((b-y)/\tau).
                                                               \tag{1}
$$
At $\tau=0$ take the sharp exponential of rate $\lambda$ beginning at
$b$, including the full right-hand density there when $b$ is free.
The other possible face with free scale is log Weibull, as shown below.

**Theorem.** Under the specified sampling, almost surely for $n\ge2$
the supremum over the ordinary coefficients equals a measurable
maximum over these fits and their accessible faces. For $n\ge4$ the
maximizing law is almost surely unique. Along all sequences competitive
with truth up to $o(n)$ total log gap the Weibull face is eventually
excluded and
$$
          b\to b_0,\qquad \tau\to0,\qquad\lambda\to\lambda_0.
$$
This holds almost surely for almost sure slack and in probability for
slack of that mode. With scale held the sharp fit alone already
dominates the entire ordinary family for each sample strictly above
the endpoint. With scale free the [spacing comparison](2026-12-13-pareto4-fit.md)
is needed.

## Compactness and consistency

We give the reduction to the [log GB2 compactification](2026-12-13-gb2-consistency.md)
explicitly since optimization over all GB2 would introduce additional
competing models. Take **only** its slice $p=1$, $q=\alpha$, $m=b$,
$t=\tau$. For independent unit-rate gammas of shapes $1,\alpha$,
$$
 Y=b+\tau(\log G_1-\log G_\alpha).
$$
Let $\psi,\psi_1$ be digamma and trigamma. The mean and SD are
$$
 l=b+\tau(\psi(1)-\psi(\alpha)),\qquad
 s=\tau\sqrt{\psi_1(1)+\psi_1(\alpha)} .
$$
At positive finite $s$ and finite $l$, the only shape coordinate needed
is $\alpha\in[0,\infty]$. The graph weight in the cited proof is
determined by $\alpha$, including at the ends.

* At $\alpha\downarrow0$, $\psi(\alpha)=-1/\alpha+O(1)$ and
  $\psi_1(\alpha)\sim1/\alpha^2$. Thus $\tau\to0$,
  $\lambda=\alpha/\tau\to1/s$ and $b\to l-s$ for fixed $(l,s)$,
  and the law tends to $l-s+s\,\mathrm{Exp}(1)$.
* At $\alpha\to\infty$, $\tau\to s/\sqrt{\psi_1(1)}>0$ and
  $b-\tau\log\alpha\to l-s\psi(1)/\sqrt{\psi_1(1)}$.
  The limiting law is $B+T\log G_1$ for this shift $B$ and width
  $T=s/\sqrt{\psi_1(1)}$, the logarithm of a Weibull.
  It would require $b\to\infty$, so cannot occur when scale is held.

The formulas hold also for converging means and SDs. With fixed $b$,
take the graph closure of the restriction. This forces $l-s=b$ on
the sharp face. Conversely each sharp fit is reachable in law by
taking $\alpha=\lambda\tau$, $\tau\downarrow0$. An interior parameter
is uniquely recovered from the shape, mean and SD.

The [density control lemma](2026-12-13-gb2-consistency.md#density-control-including-moving-contact)
applies on this closed slice. The densities are jointly upper
semicontinuous with the stated inclusive endpoint convention, and
the average log likelihood at any trial is at most
$$
             \log(C/s)-c\,\overline{|Y-l|}/s
$$
for absolute $c,C>0$. For a nonconstant sample the mean absolute
deviation is bounded below uniformly in $l$ by a positive constant.
Thus every upper level set above a finite benchmark has $s$ bounded
away from zero and infinity and $l$ bounded. It is compact and the
maximum exists.

This maximum is the ordinary supremum. At a log Weibull use local
density convergence on its whole support. At a sharp point with
$b<\min_i Y_i$ use (1) directly. At $b=\min_i Y_i$ with free scale,
first move $b$ down by $\sqrt\tau$ in (1), so the endpoint contact
penalty vanishes. With scale held, contact has probability zero and
cannot be dropped on arbitrary tied data. In fact at $y=b$ the
log penalty in (1) tends to $\log 2$ for fixed positive rate.
On samples strictly above the held endpoint the last term in (1)
is always negative. The sharp fit of that same rate beats each finite
trial strictly. Its best rate is $1/(\bar Y-b)$ and yields the
ordinary supremum without attainment.

For measurable selection, use compact boxes on the ordinary and
log Weibull parameters, the continuous maximum theorem there, and
the explicit sharp optimum ($b=\min_iY_i$ when free). The countable
supremum is measurable. Choose the first piece attaining it and
assign a fallback outside the probability-one set.

For growing samples, the same boxes in $(l,s)$ suffice eventually
with deterministic bounds for all trials within one average log unit
of truth or better. Indeed two separated intervals have positive
asymptotic fractions of observations, the first absolute moment
converges, and the average true log likelihood tends to a finite limit.
On each converging competitive subsequence apply upper semicontinuous
Portmanteau to the empirical measure times the point mass at the
chart coordinates. The log density is uniformly bounded above on
the box, hence the limiting upper criterion is at most the population
log likelihood of the limit point. Only the true law attains the
population optimum by relative entropy. The finite and log Weibull
laws have full support on the log scale. Thus $\alpha\to0$ and
$(l,s)\to(b_0+1/\lambda_0,1/\lambda_0)$, giving the stated
convergences. The usual subsequence argument gives the version in
probability.

## Almost sure uniqueness

For free scale, on each strict sample ordering the best sharp log
likelihood is smooth. Every optimized ordinary or log Weibull
log likelihood on a compact parameter box is locally Lipschitz in
the data by bounded spatial derivatives on compact sets. Apply
Rademacher's theorem to the maxima of all pairs of these functions
over a countable compact exhaustion, including identical boxes.
At a tie, the winning fixed-parameter log likelihoods or the profiled
sharp value touch the common differentiable envelope from below
outside one null set. Hence their data derivatives coincide.

For two smooth winners use all $n$ observations. Their one-observation
derivatives have one of the forms
$$
 \frac{1/\tau-\lambda e^{(y-b)/\tau}}{1+e^{(y-b)/\tau}},
 \qquad \frac{1-e^{(y-B)/T}}{T}.
$$
After clearing denominators their difference is a linear combination
of at most four real exponentials with distinct exponents after
grouping. A nonzero such sum has at most three distinct zeros by
iterated division by the lowest exponential and Rolle's theorem.
Thus for $n\ge4$ distinct observations the derivatives agree everywhere,
forcing identical normalized densities. For finite Pareto IV the
two limits of the derivative give $1/\tau$ and $-\lambda$, then
its unique zero determines $b$. The log Weibull derivative tends
to $-\infty$ on the right, has left limit $1/T$ and zero $B$.
Thus the smooth parameters are unique as well. Against the sharp optimum,
use the nonminimum observations. Their sharp derivatives are all
$-1/(\bar Y-\min_iY_i)$ while either displayed function is strictly
decreasing, precluding a tie. The held-scale case was already exact.

## Relation to earlier formal results

The [Burr global limit](../../lean/Asymptotics/Families/Disc2BurrGlobalLimit.lean)
uses a measurable estimator with successful closed fits of probability
tending to one. The [earlier report](2026-12-05-asymp-disc2-report.md)
states this premise explicitly.
[ParetoIVAttainment](../../lean/Asymptotics/Families/ParetoIVAttainment.lean)
now supplies this premise for the translated sample. With probability
tending to one, [every Weibull competitor loses](../../lean/Asymptotics/Families/ParetoIVWeibull.lean).
[ParetoIVSelection](../../lean/Asymptotics/Families/ParetoIVSelection.lean)
gives the joint estimator law and the probabilities of sharp and finite
attainment. The stronger finite-sample uniqueness argument above remains
written. With scale held, [ParetoIVSharp](../../lean/Asymptotics/Families/ParetoIVSharp.lean)
proves strict dominance and the exact Gamma pivot for every positive
sample size.

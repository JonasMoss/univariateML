# Tukey lambda on the fitted branch at bounded truths

Written proof, 13 December 2026. The [Lean results](../asymptotics-coverage/two-endpoints.md#tukey-uniform-aliases)
include global localization and the [full joint law](../asymptotics-coverage/two-endpoints.md#global-clearance-limit)
at either uniform representation. At a given tolerance the Lean lower
trial enlarges the uniform radius by a small fixed multiple of $1/n$.
Folding both sides together for a held center permits the weaker
$o_P(n\sqrt n)$ spacing estimate in place of (8). This suffices for
the estimator law. The almost sure attainment statement, sharper
spacing bound and uniqueness argument remain written.

At a uniform truth, fitting shape and scale together selects **exactly
shape one** with limiting probability $1/2$. Otherwise the shape falls
below one by order $n^{-1/2}$. A support boundary that would touch a
sample extreme under the uniform fit instead clears it by order
$n^{-3/2}$. The $n$-scale endpoint law is unchanged. This holds both
with free location and with location held at truth.

## Global consistency

Use the [Tukey lambda](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md)
quantile $\mu+\sigma Q_\lambda(u)$, with $\sigma>0$ and
$$
 Q_\lambda(u)=\frac{u^\lambda-(1-u)^\lambda}{\lambda},\qquad
 D_\lambda(u)=Q_\lambda'(u)=u^{\lambda-1}+(1-u)^{\lambda-1}.
$$
At zero take the continuous logistic quantile. On the interior the
density at this quantile is $1/(\sigma D_\lambda(u))$. For positive
shape the support is $[\mu-\sigma/\lambda,\mu+\sigma/\lambda]$.
At either endpoint use zero density below shape one and the inclusive
uniform density at one.

**Claim.** Take iid data with $1/2\le\lambda_0\le1$. Hold any specified
coefficients at truth. When free, shape ranges over $[-1,1]$ if
location is free and $(-\infty,1]$ if location is held. Almost surely,
eventually a global maximizer exists and every sequence with log
likelihood at least that of truth minus $o(n)$ converges to truth.
This includes the two uniform rows studied below, the critical and
fractional rows with all parameters free, only location held or only
scale held, and the fractional row with only shape held.

The result uses the principal representation. A uniform truth given
at shape two and scale $\sigma_2$ has principal shape one and scale
$\sigma_2/2$. For the two uniform rows with scale free, replace the
generating coefficients by these principal ones throughout. Shape
two cannot itself be estimated on this branch. See the exact
[alias identity](../../lean/Asymptotics/Families/TukeyPrincipalAlias.lean).

### Compactness of competitive fits

The truth has bounded support and bounded density. Its expected absolute
log density is finite by integrating $f|\log f|$ on that support.
Use the strong law at truth. All exclusions below can be made with
a fixed positive gap per observation.

First suppose location is held and $\lambda=-a<0$. At every observation
distinct from $\mu_0$, writing $v=\min(u,1-u)$ gives
$$
 a|Q_{-a}(u)|\le v^{-a},\qquad D_{-a}(u)\ge v^{-a-1},\qquad
 f_{\mu_0,\sigma,-a}(x)\le\frac{1}{2a|x-\mu_0|}.
$$
The sample avoids $\mu_0$ almost surely and $\log|X-\mu_0|$ is
absolutely integrable by bounded density and support. The log bound
and the strong law exclude $a$ beyond a fixed constant uniformly in
scale. This uses the same shape bound as
[TukeyLambdaHeldMuConfine](../../lean/Asymptotics/Families/TukeyLambdaHeldMuConfine.lean).

It now suffices to handle $-A\le\lambda\le1$ for fixed $A\ge1$.
All densities are bounded by $1/(2\sigma)$, excluding large scale.
For a bound uniform down to small scale set
$\beta=1-1/(2(A+1))$ and $r=1/\beta>1$. Put $k=1-\lambda$.
For $v\le w\le1/2$,
$$
 D_\lambda(w)\le 2w^{-k}
 \le 2v^{-\beta k} w^{-1/2}.
$$
Integrating up to the median gives
$|Q_\lambda(u)|\le C D_\lambda(u)^\beta$, so for $x\ne\mu$,
$$
 f_{\mu,\sigma,\lambda}(x)\le C'\sigma^{r-1}|x-\mu|^{-r}.
$$
The bounds include the uniform endpoints by continuity and hold
outside the support with density zero. They exclude unbounded location
once scale is bounded above.

Choose $\eta>0$ so that eventually, uniformly over $\mu$, the fraction
of observations within $\eta$ of $\mu$ is at most
$\rho<(r-1)/r$. This follows from bounded truth density and uniform
empirical distribution function convergence. For $\sigma<1$, use the
peak bound there and the radial bound elsewhere. The average log
likelihood is at most $C_\eta+(r-1-r\rho)\log\sigma$, excluding
collapse. This proves compact confinement including the held-location
exception.

### Passage to the population comparison

The density is jointly upper semicontinuous on the confined parameter
set times the data space. For interior inverse probabilities this
follows from continuity of the quantile and its positive derivative.
At a positive-shape boundary below one the inverse probabilities
approach an endpoint on any feasible approach, forcing the density
to zero. At shape one the peak bound suffices at contact. At shapes
at most zero, inverse probabilities stay interior for bounded arguments
by bracketing between two fixed interior quantiles. These observations
also handle sequences crossing zero.

Thus on the compact set maxima exist. For any convergent subsequence
of competitive parameters apply the upper semicontinuous Portmanteau
bound to the empirical law times the point mass at the parameter and
the log density, bounded above and allowed to equal $-\infty$.
Almost sure empirical weak convergence and the strong law at truth
force equality in the population log inequality. The limiting density
therefore equals the true density almost everywhere. The support
identifies positivity of shape, location and halfwidth
$b=\sigma/\lambda$. With these endpoints fixed the quantile distance
from the lower edge divided by $b$ is
$u^\lambda+1-(1-u)^\lambda$. Its log divided by $\log u$ tends to
$\lambda$ for all $0<\lambda\le1$. Thus shape and scale are identified.
Compactness proves the claim simultaneously for all competitive choices.

Measurable maximizing choices are available. Exhaust the fitted domain
by compact boxes, keeping scale away from zero on each. The maximum
likelihood on each box is upper semicontinuous in the sample. Compare
these countably many maxima to their supremum, then on the first
attaining box choose successively the first closed dyadic subbox with
the same maximum. The nested limit maximizes by upper semicontinuity.
Use any fixed fallback if there is no attaining box.

## Uniform truth with scale and shape free

Let $b_0$ be the true halfwidth. Work with
$Y_i=1+(X_i-\mu_0)/b_0$, uniform on $[0,2]$, and put
$Y_{iL}=Y_i$, $Y_{iR}=2-Y_i$, $m_j=\min_i Y_{ij}$.
By consistency we may work at positive fitted shape. Write
$\tau=1-\lambda\ge0$, and use outward displacements $h_L,h_R$ so
the fitted support is $[-h_L,2+h_R]$. The parameter conversion is
$$
 W=2+h_L+h_R,\quad
 (\mu-\mu_0)/b_0=(h_R-h_L)/2,\quad
 b/b_0=W/2,\qquad \sigma/b_0=(1-\tau)W/2 .
$$
Location held imposes $h_L=h_R$. Use groups $J$ of endpoints with a
common displacement $h_J$. With location free these are the two
singletons, and with location held there is one group of size two.
Define
$$
 k_J=|J|,\quad m_J=\min_{j\in J} m_j,\quad
 t_J=m_J+h_J,\qquad W_H=2-\sum_J k_J m_J .
$$
The best fit at $\tau=0$ has all $t_J=0$ and width $W_H$. Each $t_J$
measures clearance on the binding side of its group. Write $L_H$ for
the log likelihood of that fit.

Put $U_i=Y_i/2$ and
$$
 S(u)=1+\tfrac12\log(u(1-u)),\qquad
 I=1-\pi^2/12,\qquad Z_n=n^{-1/2}\sum_i S(U_i).
$$
Let $E_L,E_R$ be independent exponentials of rate $1/2$,
$E_J=\min_{j\in J}E_j$, and take $Z\sim N(0,I)$ independent of both.
Write $V=\max(Z,0)/I$.

**Theorem.** With probability tending to one the exact global fit is
unique. On the same high-probability event it is exactly the best
uniform fit when $Z_n<0$, and has $\hat\tau>0$ with all clearances
strictly positive when $Z_n>0$. The following limits are joint,
including the indicator of the uniform choice, whose limit is
$1_{\{Z<0\}}$.
$$
 \begin{aligned}
 (n m_L,n m_R,Z_n)&\Rightarrow(E_L,E_R,Z),\\
 \sqrt n\,\hat\tau&\Rightarrow V,\qquad
 n\hat h_J\Rightarrow-E_J,\qquad
 n^{3/2}\hat t_J\Rightarrow V/k_J,\\
 2(L_{\max}-L_H)&\Rightarrow (\max(Z,0))^2/I .
 \end{aligned} \tag{1}
$$
Thus the last law has mass $1/2$ at zero and weight $1/2$ on
$\chi^2_1$. In the original coordinates $n(\hat b/b_0-1)$ tends to
$-\sum_J k_J E_J/2$ and $\sqrt n(\hat\sigma/b_0-1)$ tends to $-V$.
For free location $n(\hat\mu-\mu_0)/b_0$ tends to $(E_L-E_R)/2$.
These formulas center the scale at the principal value $b_0$.
Conditioning on either selection event restricts $Z$ to the
corresponding half-line and leaves the exponential laws unchanged.

### 1. Density bounds at fixed endpoints

Write $x=(Y+h_L)/W$ for the fitted fraction of the support, and define
$g_\tau$ as the log density relative to the uniform on that support,
$$
 x=\tfrac12(1+u^\lambda-(1-u)^\lambda),\qquad
 g_\tau(x)=-\log\big[(\lambda/2)(u^{-\tau}+(1-u)^{-\tau})\big].
$$
Here $g_0=0$. A contact at $\tau>0$ gives zero likelihood.
For interior observations the exact gain is
$$
 L-L_H=-n\log(W/W_H)+\sum_i g_\tau(x_i). \tag{2}
$$

We record the uniform derivative estimates used below. Restrict
$0\le\tau\le\tau_0<1/2$. By symmetry work on $0<x\le1/2$. Put
$s=\log u$, $q=\log x$,
$$
 a=\lambda u^\tau\int_0^1(1-ru)^{-\tau}\,dr,\qquad
 c=(u/(1-u))^\tau .
$$
Then
$$
 q=\lambda s+\log(1+a)-\log 2,\qquad
 g_\tau=\tau s-\log(\lambda/2)-\log(1+c),\qquad
 q_s=\lambda(1+c)/(1+a).
$$
In particular $q_s$ is bounded above and away from zero, and
$|s|\le C(1+|q|)$. Derivatives of $a,c$ in $s,\tau$ up to order
three are bounded by polynomials in $1+|s|$, since $u\le1/2$.
The same holds for $q,g_\tau$. To differentiate at fixed $x$ use
$\partial_\tau-(q_\tau/q_s)\partial_s$, and for $x\partial_x$ use
$q_s^{-1}\partial_s$. Consequently the first three fixed-$x$ shape
derivatives and $x\partial_x\partial_\tau g_\tau$ are bounded by
$C(1+|\log x|^k)$ for some fixed $k$. Use the reflected bounds on
the right half.

For the spatial derivatives,
$$
 \partial_s g_\tau=\tau\left(1-\frac{c}{(1-u)(1+c)}\right).
$$
It lies between zero and $\tau$. Also $\partial_{ss}g_\tau=O(\tau)$
and $q_{ss}=O(1)$ by the formulas above. Therefore
$$
 |x g_\tau'(x)|+|x^2 g_\tau''(x)|\le C\tau. \tag{3}
$$
When $x,\tau\downarrow0$ with $\tau|\log x|\to0$,
$a,c,q_s\to1$, $q_{ss}\to0$ and
$\partial_{ss}g_\tau/\tau\to0$ by direct differentiation. Hence
$$
 xg_\tau'(x)/\tau\to1/2,\qquad
 x^2g_\tau''(x)/\tau\to-1/2. \tag{4}
$$
Without the log restriction we still have $xg_\tau'(x)\ge c_0\tau$
for small $x$, with $c_0>0$, because $c\le1$ and $u\to0$.

At $\tau=0$ the shape derivative at fixed $x$ is $S(x)$, the
negative of the [Lean derivative in lambda](../../lean/Asymptotics/Families/TukeyUniformShapeScore.lean).
It has mean zero and variance $I$ by
$\int_0^1\log u\log(1-u)\,du=2-\pi^2/6$ and the first two moments
of $\log U$. The mean second derivative is $-I$ by differentiating
$\int_0^1 e^{g_\tau(x)}dx=1$ twice from the right, justified by the
log bounds and $e^{g_\tau}\le1/\lambda$. The LLN and Taylor expansion
thus give
$$
 \sum_i g_\tau(U_i)=
 \tau\sqrt n\,Z_n-\tfrac n2\tau^2(I+o_p(1))+O_p(n\tau^3). \tag{5}
$$
For the comparisons below it suffices that the remainder after the
quadratic term is bounded by $\varepsilon n\tau^2$ uniformly in a
small deterministic neighborhood, eventually almost surely for each
$\varepsilon>0$. The [Lean proof](../asymptotics-coverage/two-endpoints.md#fixed-support-expansion-at-uniform-truth)
obtains this directly by a uniform strong law for second divided differences.
It leaves the explicit cubic rate in (5) to the written argument.

The first line of (1) follows by the CLT jointly with the two rare
tail counts. For fixed $a,b>0$ the event $nm_L>a,nm_R>b$ deletes
intervals of total uniform mass $(a+b)/(2n)$. In the one-observation
characteristic function the integral of
$\exp(i t S/\sqrt n)-1$ on these intervals is $o(1/n)$ by Cauchy–Schwarz
and square integrability. Taking the $n$th power gives the Gaussian
characteristic function times $e^{-(a+b)/2}$.

### 2. Localization and the exact decision

Let $T=\sum_J k_J t_J$, $H=\max_j |h_j|$, so $W=W_H+T$ and
$H\le T+\max m_j$. Consistency puts all maximizers in any fixed
small neighborhood of truth with high probability. To bound the
possible improvement from moving the endpoints, write
$d_i=\min(U_i,1-U_i)$. The normalized distance to the nearer endpoint
changes by at most $CH$. The log density increases toward the center,
so (3) gives the following one-sided estimate even at tiny clearances,
with $\gamma=3/4$,
$$
 \sum_i (g_\tau(x_i)-g_\tau(U_i))
 \le C\tau\sum_i\log(1+CH/d_i)
 \le C'\tau H^\gamma\sum_i d_i^{-\gamma}.
$$
The last sum divided by $n$ converges to a finite constant. The bound
is uniform and requires no lower bound on the trial clearances.
Combining (2) and (5) gives, for positive constants $c_1,c_2$,
$$
 L-L_H\le -c_1 nT+\tau\sqrt n\,(Z_n+o_p(1))-c_2 n\tau^2 . \tag{6}
$$
Indeed $n(\max m_j)^\gamma=o_p(\sqrt n)$, and $C\tau T^\gamma$
can be absorbed into small multiples of $\tau^2$ and $T$ by Young's
inequality and $2\gamma>1$. The neighborhood can be chosen small
beforehand since the third derivative envelope has a finite mean.
This proves $T=O_p(1/n)$ and $\tau=O_p(n^{-1/2})$ at every maximizer.
If $Z_n$ is bounded away from zero on the negative side, (6) forces
the exact uniform fit up to vanishing failure probability.

Write $v=\sqrt n\tau$. On bounded sets of $v,nT$ the same upper
estimate on the spatial gain is $o_p(1)$. Thus
$$
 L-L_H\le -nT/2+vZ_n-Iv^2/2+o_p(1). \tag{7}
$$
For a matching lower trial take $v=\max(Z_n,0)/I$ and all
$t_J=n^{-3/2}$. Here the absolute spatial gain is $o_p(1)$.
In detail, truncate $H$ at a large constant times $1/n$ and $v$ at
a large constant. Within distance $C/n$ of the true endpoints there
are $O_p(1)$ observations, each with a log distance change
$O_p(\log n)$ since the trial gaps are at least $n^{-3/2}$ and the
true minima are of order $1/n$ with tight scaled reciprocals.
Outside these layers, taking $C$ sufficiently large, the sum of
absolute log distance changes is bounded by a constant times
$n^{-1}\sum_{d_i>C/n}d_i^{-1}=O_p(\log n)$ by expectation.
Use (3) and $\tau=O_p(n^{-1/2})$, then remove the truncations.
The strictly quadratic bound (7) and this trial give simultaneously
at all maximizers
$$
 \sqrt n\,\hat\tau=\max(Z_n,0)/I+o_p(1),\qquad
 n\hat T=o_p(1),\qquad
 2(L_{\max}-L_H)=\max(Z_n,0)^2/I+o_p(1).
$$
For $Z_n$ positive and separated from zero the gain is positive with
high probability, requiring $\hat\tau>0$ and interior support.
The probability lost by discarding $|Z_n|\le\eta$ tends to zero as
$\eta\downarrow0$ by the nondegenerate normal limit.

### 3. The remaining clearance and uniqueness

On the positive branch restrict $Z_n$ to a compact subinterval of
$(0,\infty)$. At every maximizing fit, with arbitrarily high
probability, $\tau$ is then between two positive multiples of
$n^{-1/2}$. There is one binding observation per group, namely the
extreme realizing $m_J$, unique almost surely. The other distances
to the corresponding endpoints satisfy
$$
 \sum_{i,j}^{*} (Y_{ij}-m_{J(j)})^{-1}=O_p(n\log n), \tag{8}
$$
where $J(j)$ contains $j$, and the star excludes only the binding
observation-endpoint pairs. Indeed for each endpoint, conditional on
its minimum the remaining spacings are unordered uniforms from zero
to $2-m_j$. With probability tending to one none falls below $n^{-2}$
and their truncated inverse sum is $O_p(n\log n)$ by expectation on
$m_j\le1$. Replacing $m_j$ by the smaller group minimum only improves
those bounds. If the center is held there is one additional term
$1/|m_L-m_R|=O_p(n)$ by the independent continuous limits in (1).

Put $x_{ij}=(Y_{ij}+h_j)/W$. For each observation use the nearer
fitted side $j$, writing $x=x_{ij}\le1/2$. This choice is only for
evaluating derivatives at a point. Symmetry lets either formula
extend smoothly across the middle. The contribution to the spatial
part of the score for group $J$ is
$$
 g_\tau'(x)\,(\mathbf 1_{\{j\in J\}}-k_Jx)/W.
$$
By (3) and (8) all nonbinding contributions total $O_p(\tau n\log n)$.
Each other group's binding point contributes $O(\tau)$ since its
numerator is proportional to $x$. The binding point for $J$ has
$x=t_J/W$ and gives a positive term between two constant multiples
of $\tau/t_J$ by section 1. At a smooth maximum the sum must equal
$nk_J/W$ by (2). Thus $t_J$ is between two positive multiples of
$n^{-3/2}$ with high probability. We may now use (4), giving
$$
 0=-nk_J/W+(1/2+o_p(1))\,\tau/t_J+o_p(n).
$$
As $W\to_p2$ this proves the clearance and endpoint laws in (1).

For uniqueness work on the convex box just obtained, with fixed
positive lower and upper bounds for $\sqrt n\,\tau$ and all
$n^{3/2}t_J$. The following Hessian estimates are uniform there.
The shape diagonal divided by $n$ tends in probability to $-I$.
Indeed the shape derivative bounds in section 1 apply through order
three. On the fixed interior of the true support use continuity and
the LLN. To discard a small tail, for $d_i>C/n$ use the integrable
log-power envelope at $d_i$, since fitted distances are comparable
there on $H\le C' /n$ with $C$ large relative to $C'$. The remaining
$O_p(1)$ points have log distances $O(\log n)$ throughout the box.
As before one may take $C'$ arbitrarily large.

For the clearance block each binding point contributes
$-(1/2+o_p(1))\tau/t_J^2$ on its own diagonal by (4). In any other
entry its contribution is $O(\tau/t_J+\tau)$ since the first
derivative of $x$ in other groups is $O(x)$ and the second derivatives
are bounded. The same $O(\tau/t_J)$ bound handles the own-coordinate
term with a second derivative of $x$. All nonbinding terms together
are $O_p(\tau(n\log n)^2)$ by (3), (8) and the bound of a sum of
squares by the squared sum. The width term contributes $O(n)$.
For a mixed shape-clearance entry the log-power bounds give
$O_p((1+\log^k n)(n^{3/2}+n\log n))$, using (8) and the binding
gaps. Hence rescaling the Hessian by congruence with $n^{-1/2}$
on shape and $n^{-5/4}$ on clearances gives a negative diagonal
bounded away from zero plus $o_p(1)$. Strict concavity throughout
the box forces uniqueness there. Removing the truncations of $Z_n$
completes the proof.

The result concerns exact likelihood maximizers. It does not supply
a numerical certificate for distinguishing a small positive clearance
from contact, or assert uniformity for sequences of true shapes
approaching one. For the different endpoint laws at fixed shapes
below one see the [joint analysis](2026-12-13-tukey-joint.md#limit-experiment-and-theorem).

## Additional corollary for shape only

This [implemented hold pattern](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/certificate.hpp)
is outside the coverage count. Hold both $\mu,\sigma$ at truth and fit
$\lambda\in(-\infty,1]$. Use the exact likelihood, without a numerical
gap tolerance. Standardize the observations by the known location
and scale. Write $f_l$ here for the resulting density at shape $l$.

* At $\lambda_0=1$ every nonempty sample in $[-1,1]$ gives the
  **unique exact fit one**. Shape one attains density $1/2$ at every
  observation. At $l<1$ the interior denominator $D_l$ is strictly
  greater than two and any support boundary gives zero. In original
  units the upper bound is $1/(2\sigma)$. If the data instead come
  from the uniform representation at two with this same held scale,
  the sample is also in $[-1,1]$ and gives that same answer. In this
  last case the principal representation would require halving the
  held scale, so the fitted family does not contain the true law.
* At $1/2\le\lambda_0<1$ apply the
  [common displacement result](2026-12-13-tukey-joint.md#additional-corollary-for-shape-only).
* At **every finite $\lambda_0<1/2$**, including zero and arbitrary
  negative shapes, any measurable global maximizing choice satisfies
  $$
    \sqrt n(\hat\lambda-\lambda_0)=J^{-1}V_n+o_p(1),\qquad
    2(L_{\max}-L_{\rm truth})=V_n^2/J+o_p(1),
  $$
  where $S=\partial_l\log f_l|_{\lambda_0}$ on the truth interior,
  $J=E_0 S^2\in(0,\infty)$, and $V_n=n^{-1/2}\sum_i S(X_i)$ for the
  standardized data tends to $N(0,J)$.

Here is a proof of the last assertion. Global consistency and existence
follow by the proof above with no scale or location exclusions needed.
For unbounded truths the log integrability assertions still hold.
At $X=Q_{\lambda_0}(u)$ with $v=\min(u,1-u)$,
$\log D_{\lambda_0}(u)$ and $\log^+|X|$ are $O(1+|\log v|)$ by
the quantile formula. The negative part of $\log|X|$ is integrable
by the density bound. Thus the same shape escape bound, compact
upper semicontinuity and log comparison apply. For identification
the continuous density at zero is $2^{l-2}$, strictly increasing in $l$.

Fix a compact shape interval around $\lambda_0$ with upper end below
$1/2$ and put $B$ equal to the larger of that upper end and zero.
Dots denote shape derivatives and primes quantile-argument derivatives.
Implicit differentiation in the support interior gives
$$
 S_l(Q_l(u))=-\dot D_l(u)/D_l(u)+D'_l(u)\dot Q_l(u)/D_l(u)^2.
$$
The first term is bounded by $C(1+|\log v|)$, and
$|D'_l|/D_l\le C/v$. Integrating $\dot D_l$ from the median gives
$|\dot Q_l(u)|\le C(1+|\log v|^2)\max(1,v^l)$, since
$\int_v^{1/2}w^{l-1}|\log w|\,dw$ has this bound. Using
$D_l\ge v^{l-1}$ yields
$$
 |S_l(Q_l(u))|\le C(1+|\log v|^2)v^{-B}.                       \tag{8}
$$
The right side is square integrable in $u$. All formulas include
$l=0$ by integrating $D_l$ from the median. The score at zero data
equals $\log 2$, so information is positive by continuity.

Put $s_l=\sqrt{f_l}$ and $d_l=s_l S_l/2$ on the support interior,
zero elsewhere. Then $d_l$ is continuous in $L^2(dx)$ as a function
of $l$. Indeed its squared norm is continuous by (8) in quantile
coordinates. In physical coordinates pointwise convergence off the
limiting endpoints and bounded $L^2$ norms imply weak $L^2$ convergence
by testing first against bounded functions of compact support.
Convergence of norms gives the claim. Also
$s_{l'}-s_l=\int_l^{l'}d_z\,dz$ almost everywhere. For each fixed
nonzero observation the support condition cuts off at most once as
shape increases. The density root extends continuously by zero there
and is smooth on the interior. Its derivative is absolutely integrable
in shape for almost every observation by Fubini and the uniform
$L^2$ bound, giving the identity even across a cutoff. Consequently
$s_l$ is continuously differentiable in $L^2$ with derivative $d_l$.
Differentiating the unit squared norm gives $E_0 S=0$.

For clarity the likelihood argument can be done directly on this
one-dimensional path. Under truth write
$R_t=s_{\lambda_0+t}/s_{\lambda_0}-1$ at each observation and use
$\mathbb C_n H=\sum_i(H(X_i)-E_0H)$. Then
$$
 E_0R_t=-\tfrac12\|s_{\lambda_0+t}-s_{\lambda_0}\|_2^2
       =-Jt^2/8+o(t^2),\qquad
 E_0\sup_{|t|\le r}|\mathbb C_n R_t|\le C\sqrt n\,r .
$$
The first identity includes any mass beyond the true support. For
the second, integrate the centered derivative sum over $[-r,r]$,
using its standard deviation bound $\sqrt n\|d_{\lambda_0+t}\|_2$.
Log likelihood gain is bounded above by $2\sum_i R_t(X_i)$, also
when a likelihood vanishes. On $r/2\le|t|\le r$ for small $r$,
the probability of any nonnegative gain is at most $C/(\sqrt n r)$
by Markov's inequality. Summing over doubling shells starting at
$M/\sqrt n$ and using consistency proves root-$n$ tightness.

For fixed $K$ let $r=K/\sqrt n$. Replacing $R_t$ by
$R_t-tS/2$ in the centered derivative bound gives $o(1)$ since
$\sup_{|t|\le r}\|d_{\lambda_0+t}-d_{\lambda_0}\|_2=o(1)$.
Also
$$
 E_0\sum_i\sup_{|t|\le r}|R_t(X_i)-tS(X_i)/2|^2
 \le 4nr^2\sup_{|t|\le r}\|d_{\lambda_0+t}-d_{\lambda_0}\|_2^2=o(1)
$$
by Cauchy–Schwarz on the integral. Hence $\max_i\sup|R_t(X_i)|=o_p(1)$
on this window since $\max_i |S(X_i)|/\sqrt n=o_p(1)$.
The squared sums are $nt^2 J/4+o_p(1)$ uniformly by the LLN.
Expanding $2\sum_i\log(1+R_t(X_i))$ now gives
$\sqrt n\,tV_n-nt^2J/2+o_p(1)$ uniformly. Comparing with the
quadratic maximizer and then increasing $K$ proves both assertions.

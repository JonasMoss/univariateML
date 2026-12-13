# A compact shape space for the log GB2 family

Written proof, 13 December 2026. This supplies global existence and
consistency for the [edge laws](2026-12-13-gb2-edges.md) and
[lognormal law](2026-12-13-gb2-normal.md). The same proof applies to
[GB2](../../../univariateML-cpp/include/cppunivariate/distributions/gb2/README.md)
with all coefficients free and [Feller–Pareto](../../../univariateML-cpp/include/cppunivariate/distributions/fpareto/README.md)
with only the minimum held. Work with $Y=\log(X-\mu)$, taking
$\mu=0$ for GB2. The Jacobian is independent of every fitted parameter.
Use $q,a,p$ for the public shapes in order and $b$ for the scale.
These correspond to $\alpha,\gamma,\tau,\sigma$ in the Feller–Pareto
dossier. Write $m=\log b$ and $t=1/a$.

## Exact compactification

For independent unit-rate gamma variables of shapes $p,q$,
$$
 Y=m+t(\log G_p-\log G_q).
$$
Indeed the ratio has the beta-prime density. Let $\psi,\psi_1$ denote
digamma and trigamma, so $\log G_p$ has mean $\psi(p)$ and variance
$v(p)=\psi_1(p)$ by differentiating the gamma integral. Set
$$
 l=m+t(\psi(p)-\psi(q)),\qquad s=t\sqrt{v(p)+v(q)},\qquad
 w=\sqrt{v(p)/(v(p)+v(q))}.
$$
These are log-scale mean, SD and the left component's SD fraction.
For positive finite shapes the first two coordinates can vary freely.
Take the closure of the shape graph $(p,q,w)$ in
$[0,\infty]^2\times[0,1]$, keeping $l\in\mathbb R,s>0$.
The extended law is
$$
 Y=l+s\{w Z_p-\sqrt{1-w^2} Z_q'\},                             \tag{1}
$$
with independent standardized log gamma variables $Z_p,Z_q'$,
using $Z_0=1-\mathrm{Exp}(1)$ and $Z_\infty=N(0,1)$.

To see continuity, $v(p)\sim p^{-2}$ and $\psi(p)=-1/p+O(1)$
at zero by the gamma recurrence. For $x>0$ integrate the gamma
density to $e^{-x/p}$, squeezing the exponential factor between
$\exp(-e^{-x/p})$ and one. Thus $-p\log G_p$ converges to a standard
exponential. At infinity $v(p)\sim1/p$ and
$\psi(p)=\log p+O(1/p)$ by Stirling's formulas. The gamma CLT follows
by expanding its moment generating function and the log transform
gives the stated Gaussian. Finite shapes are continuous by the
gamma density. The variance asymptotics show the graph closure
allows arbitrary $w$ when both shapes tend to zero or both to
infinity. In every other boundary case the weight is forced.

Here are all possible shapes in (1), apart from the finite interior.

* At two infinite shapes one obtains a Gaussian.
* With one infinite and one positive finite shape one obtains log
  gamma or its reflection with arbitrary location and positive scale.
* When a shape tends to zero, the active components are centered
  exponentials, with signs as in (1). If both weights are nonzero
  this gives asymmetric Laplace, the log of double Pareto. A single
  active component gives a translated exponential or its reflection.

Repeated representations of the same law are identified. Every law
has a log-concave density, using the inclusive value at a finite
endpoint. In the interior this follows directly from
$$
 \log f(y)=\mathrm{constant}+p(y-m)/t
       -(p+q)\log(1+\exp((y-m)/t)).
$$
For the remaining laws it follows from their explicit densities.
All are nondegenerate with mean $l$ and SD $s$.

## Density control including moving contact

We record two details so that weak convergence of shapes can be used
in the likelihood comparison. For any of these densities of mean zero
and variance one,
$$
 f(x)\le C e^{-c|x|}                                          \tag{2}
$$
with absolute positive constants. Indeed let $M$ be the peak at $u$.
Chebyshev on $[-2,2]$ gives a positive absolute lower bound for $M$.
At $u\pm 3/M$ the value must be at most $M/2$ by the integral bound
and log concavity. Beyond these points interpolate the log density
from the mode to the point in question to get
$f(u+x)\le 2M\exp(-M|x|\log(2)/3)$, valid also inside. Integrating
$x^2$ against this bound gives $1+u^2\le C'/M^2$, proving (2).

For chart points converging with $s$ positive and finite, the densities
converge locally uniformly in the interior of the limiting support.
On any compact interval there, take two disjoint short intervals
strictly bracketing it inside the support. Weak convergence gives
positive mass on both, hence a uniform lower bound at some point
of each. Log concavity and the peak bound give uniform upper and
lower bounds on log density between these points. On the inner
compact interval the secant inequalities for concave functions
give equicontinuity. Every uniform subsequential limit agrees with
the limiting density by weak convergence. Finally, if $x_n\to x$
and $z$ is a fixed interior point, log concavity gives
$$
 f_n(x_n)^{1-r}f_n(z)^r\le f_n((1-r)x_n+rz),\qquad 0<r<1.
$$
At an endpoint take limits and then $r\downarrow0$ to bound the
upper limit by the inclusive value. Strictly outside the support,
a positive upper limit would force positive mass on an interval
outside by the same interpolation, contradicting weak convergence.
Thus the densities are jointly upper semicontinuous everywhere.

## Global estimator

For every nonconstant sample the exact maximum exists in this chart
and equals the supremum over ordinary GB2 fits. Indeed (2) gives
the average log bound
$$
 \log(C/s)-c\, n^{-1}\sum_i|Y_i-l|/s .
$$
This excludes $s\to0$, $s\to\infty$ and $|l|\to\infty$ with
bounded scales, since the average absolute deviation about any centre
is bounded below away from zero. Use compactness and upper
semicontinuity. Every positive boundary value can be approached.
First shift a finite support endpoint outward by an arbitrarily
small amount, if needed, then approximate by interior shapes and
use local density convergence at each observation. Measurable
maximizers exist by compact-section selection on a countable exhaustion,
since the supremum can be computed over a dense countable interior set.

For iid data at any stated truth the same bound confines every
competitive fit to a common compact set eventually almost surely.
Two separated intervals of positive mass give the required deviation
bound, and empirical first absolute moments converge. At the Gaussian
and exponential or asymmetric Laplace truths the log density has
finite absolute expectation. Use the strong law at truth and apply
upper semicontinuous Portmanteau to the empirical law times the point
mass at a converging sequence of parameters. Since log density is
bounded above on this set, a log likelihood within $o(n)$ of the
supremum forces the limit to attain the population optimum. Relative
entropy then forces equality of densities. This proof works on any
coupling with the same empirical weak and moment convergence, including
ordered quantile couplings. For the latter use the strong law on
exponential spacings and the summable fourth-moment bounds for the
two empirical averages, whose summands have finite fourth moments.

## Which coordinates converge?

The log tails distinguish the listed types. Finite GB2 has two
finite nonzero exponential tail rates and a smooth strictly concave
log density. The asymmetric Laplace has a kink. Log gamma has one
superexponential and one exponential tail, Gaussian has quadratic
log tails on both sides, and the one-sided laws have a finite
endpoint. Thus every cluster point has the indicated type and
identified parameters. The following convergences hold for **all**
competitive fits as above, in the indicated extended coordinates.

* **Double Pareto.** Both shapes go to zero with both weights
  nonvanishing. Set $L=p/t$ and $R=q/t$. Then
  $t\to0$, $L\to L_0$, $R\to R_0$ and $m\to m_0$, where
  $L_0,R_0$ are the left and right log rates and $m_0$ the kink.
  Indeed $t/p\sim sw$ and $t/q\sim s\sqrt{1-w^2}$ are the
  two exponential means in (1), and
  $l=m-1/L+1/R+o(1)$. At $t=0$ use the exact asymmetric Laplace
  coordinates.
* **Pareto.** For a right exponential starting at $e$ with rate
  $R_0$, $q\to0$, $w\to0$, $s\to1/R_0$, $l\to e+1/R_0$.
  On interior trials this implies $t\to0$, $R\to R_0$,
  $h=t/p\to0$ and
  $c=m+t\log(1+p)\to e$. Indeed
  $|\psi(p)-\log(1+p)|\le C(1+1/p)$ and $t\sqrt{v(p)}\to0$.
  The same local chart includes reflected log gamma at $h=0,t>0$
  with $Y=c-t\log G_q$, $q=Rt$, and asymmetric Laplace at
  $t=0,h>0$ with kink $c$ and left rate $1/h$. At $t=h=0$
  use the hard exponential with endpoint $c$. These formulas and
  convergences follow either directly from (1) or by the same
  digamma expansions on each face. No other distinct law can
  accumulate here. For **power** reflect $Y$ and interchange $p,q$.
* **Lognormal.** Both shapes go to infinity, possibly with one
  already infinite. The mean and SD tend to their true values.
  A regular chart for their remaining shape effects is derived in
  the [normal proof](2026-12-13-gb2-normal.md).

These assertions concern exact closed estimators and the indicated
near-optimal sequences. There is no assumption that a solver detects
every competing component.

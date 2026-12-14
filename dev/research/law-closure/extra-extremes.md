# One free coefficient in the extreme-value families

[Law inventory](README.md) · [Closure](elementary.md#extreme-value-coordinates) ·
[GEV dossier](../../../univariateML-cpp/include/cppunivariate/distributions/gev/README.md) ·
[GPD dossier](../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md)

**Written pointwise results.** These four [additional masks](slices.csv)
use iid data from a nonconstant law in the indicated slice. Hold the
specified coordinates at truth. Use the right density at a lower
contact and the left density at an upper contact. Results describe
all exact global choices in the density-bearing model, with arbitrary
definitions on exceptional samples of vanishing probability.

| Family | Held | Free | Range of shape |
|---|---|---|---|
| gev | mu+sigma | xi | $[-1,1]$ |
| gev | mu+xi | sigma | any fixed finite shape |
| gev | sigma+xi | mu | any fixed finite shape |
| gpd | sigma+xi | mu | any fixed finite shape |

The held cases include the mathematical extensions outside the free
shape bounds, without making claims about software acceptance. The
quantile argument in the closure chapter leaves no further nonconstant
truth on these slices. Scale collapse at held location in GEV gives
an atom outside the density experiment.

## GPD with scale and shape held

Let $m=\min_i X_i$, $M=\max_i X_i$. For $\xi>-1$ the density
decreases strictly with excess on the support. Increasing $\mu$ to
$m$ keeps every observation feasible under compatible sampling and
increases the likelihood. The unique optimum is $m$ and
$n(m-\mu_0)/\sigma\Rightarrow\mathrm{Exp}(1)$ by the density at zero.
For $\xi=-1$ the full maximizing set is $[M-\sigma,m]$. Center its
two ends at $\mu_0$ and multiply by $n/\sigma$ to obtain the joint
limit $(-E_1,E_2)$ for independent unit exponentials. Indeed the
joint probability that both extreme gaps exceed $\sigma u/n$ and
$\sigma v/n$, respectively, is $(1-(u+v)/n)^n$ for fixed $u,v\ge0$
and sufficiently large $n$. For $\xi<-1$ the width
$W=-\sigma/\xi$ exceeds $M-m$ almost surely. Take $\mu$ down to
$M-W$ from above. At the maximum the negative density power diverges
and all other factors have positive limits. No finite MLE exists.

## GEV classification

Denote the free reported coefficient by $\theta$. For $\xi_0\ge-1$
the [global compactness proof](../asymptotics-coverage/gev.md)
applies directly to these held slices, including its extended tail
bound for held $\xi>1$. In particular all maximizers exist eventually
almost surely and converge to truth simultaneously.

* **$\xi_0>-1/2$.** With $I_\theta$ the variance of the free score
  at truth, the root-$n$ error converges to $Z\sim N(0,I_\theta^{-1})$,
  except when **free shape** is at $+1$. In that case the limit is
  $\min(0,Z)$ jointly with indicator $\mathbf1_{\{Z>0\}}$ of exact
  upper-bound selection.
* **$-1<\xi_0\le-1/2$.** Use upper endpoint $e=\mu-\sigma/\xi$,
  scale $a=-\sigma/\xi$, exponent $\alpha=-1/\xi$ and
  $c=\alpha_0/a_0^{\alpha_0}$. At $\alpha_0=2$,
  $\sqrt{n\log n}(\hat e-e_0)\Rightarrow N(0,2/c)$.
  For $1<\alpha_0<2$, $n^{1/\alpha_0}(\hat e-e_0)$ tends to
  the unique root in $z>-\min T_j$ of
  $$
   \lim_{K\to\infty}\left\{(\alpha_0-1)
       \sum_{T_j\le K}\frac{1}{T_j+z}-cK^{\alpha_0-1}\right\}=0,
  $$
  where the Poisson points have intensity
  $c t^{\alpha_0-1}dt$ on $t>0$. In either case divide the endpoint
  limit by $e'(\theta_0)$ for the coefficient error at the same rate.
  The derivatives for free $\mu,\sigma,\xi$ respectively are
  $1,\alpha_0,\sigma_0/\xi_0^2$.
* **$\xi_0=-1$.** With shape held, the fitted endpoint is exactly
  $M$ eventually almost surely, and
  $n(\hat e-e_0)/\sigma_0\Rightarrow-\mathrm{Exp}(1)$.
  The free location or scale has this same scaled error. With
  **only shape free**, $\hat\xi=-1$ eventually almost surely.
* **Held $\xi<-1$.** The likelihood is unbounded eventually almost
  surely. With location free, move the upper endpoint down to $M$
  at fixed scale. With scale free the same path uses
  $\sigma=(e-\mu)/\alpha$ once $M>\mu$, which fails with probability
  $e^{-n}$. The scale then has positive finite limit for that sample.
  The maximum factor diverges like $(e-M)^{\alpha-1}$, with all other
  factors positive.

## One upper-endpoint argument for all three GEV curves

For negative shape near truth let $h=e-e_0$. This local coordinate
is invertible on each slice. The functions $\alpha(h),a(h)$ are
smooth with positive values and bounded derivatives near zero. In
particular for free shape $\alpha(h)=\alpha_0+h/\sigma$ and
$a(h)=a_0+h$. For $Y=e_0-X$ and $d=Y+h>0$, the log density is
$$
 \ell(h,Y)=\log\alpha-\alpha\log a+(\alpha-1)\log d-(d/a)^\alpha.
$$
The variable $(Y/a_0)^{\alpha_0}$ is standard exponential.

### Jump at the shape bound

At fixed $\alpha=1$ and fixed scale the derivative in $h$ is $-1/a$.
With scale free it is $-1/a-1/a+\bar d/a^2$ for the mean log
likelihood. Near truth this is strictly negative eventually almost
surely by $\bar Y\to a_0$. Consistency forces exact contact, and
$\min Y_i$ gives the stated exponential law.

For free shape at $\alpha_0=1$ only $h\ge0$ is feasible locally.
Writing $T=Y/a_0$, the derivative at zero multiplied by $\sigma$
is $(1-T)\log T-1+T$. Its mean is $-1$ by integration against the
exponential density. This negative slope persists on a fixed small
one-sided neighborhood eventually almost surely. Indeed
$(\alpha-1)/d=h/(\sigma d)\le1/\sigma$, and the $\log d$ term
has positive coefficient. The remaining terms have integrable
upper bounds by powers of $1+Y$ since $\alpha\ge1$.
The supremum of the derivative on $[0,\epsilon]$ therefore has
expectation tending to $-1/\sigma$ as $\epsilon\downarrow0$ by
monotone convergence after subtraction from the upper bound.
It is bounded below by the integrable derivative at zero. Apply
the strong law for one sufficiently small $\epsilon$ and use
consistency. The endpoint cannot follow the sample maximum in
this slice because the allowed movement is outward.

### Strict concavity and the regular negative-shape limit

For $\alpha_0>1$, restrict the chart to $\alpha\ge1+\epsilon$
for some $\epsilon>0$. Uniformly near contact,
$$
 \ell''(h,Y)=-(\alpha-1)d^{-2}
     +O(d^{-1}+1+d^{\epsilon-1}(1+|\log d|^2)).
$$
Away from contact all derivatives through order three admit polynomial
bounds at infinity. Thus $\ell''$ has an integrable upper envelope,
including at arbitrarily small feasible gaps. At zero its mean is
$-\infty$ for $\alpha_0\le2$, and otherwise minus the strictly positive
endpoint score variance $I_h$. Indeed differentiation of the density
and integration gives the centered score for $\alpha_0>1$ and the
information identity for $\alpha_0>2$. In coordinates $(d,\alpha,a)$
the $d$ derivatives integrate to boundary terms. The density vanishes
at zero for $\alpha>1$, and its first derivatives there vanish for
$\alpha>2$, while the fixed-support shape and scale derivatives
integrate by domination by powers times logarithms. The score has
a nonzero pole $(\alpha_0-1)/Y$.

The [one-sided Hessian lemma](../asymptotics-coverage/pareto.md#a-local-selection-lemma-allowing-infinite-curvature)
gives strict concavity throughout a fixed feasible neighborhood
eventually almost surely. Consistency and vanishing contact density
put the global choice at the unique interior score zero there.
For $\alpha_0>2$ its error is $O_P(n^{-1/2})$ by the score CLT
and the negative Hessian bound. With probability tending to one,
$\sqrt n\min Y_i$ exceeds any fixed constant by the edge power.
Thus throughout each bounded root-$n$ window the gaps are at least
half their true values. There the Hessian is dominated by
$C(1+Y^m+Y^{-2})$ for a fixed large $m$, integrable under truth.
Taking the supremum of the Hessian difference over the shrinking
window with this gap restriction gives expectation tending to zero
by dominated convergence. Taylor expansion of the score yields
the Gaussian limit in $h$, hence in $\theta$ by the delta method.

### Critical and fractional limits

For clarity we verify why the local
[endpoint calculation](../evaluations/2026-12-02-smith-write-report.md#1-single-lower-endpoint--local-theorem-proved-under-hypotheses)
survives a shape that changes with the endpoint. Compare to the
auxiliary shift with $\alpha,a$ held at truth in $\ell$ and with the
same $d=Y+h$. Its log likelihood process in $h=z/r$ is that of a
Weibull lower edge shifted by $-z/r$, with
$r=\sqrt{n\log n}$ at $\alpha_0=2$ and $r=n^{1/\alpha_0}$
otherwise. The density of $Y$ has leading term
$cY^{\alpha_0-1}$, log remainder $-(Y/a_0)^{\alpha_0}$, and
polynomial derivative bounds at infinity. Thus the fixed-shape
calculation applies.

More directly, at each fixed $z$ use the scaled sample score on
$\min rY_i+z>0$. The difference of the actual and auxiliary scores,
divided by $r$, tends to zero in probability there. At $h=0$ the
difference per observation is a fixed linear combination of the
centered shape and scale scores at fixed endpoint. Their second
moments are finite, so the total divided by $r$ is
$O_P(\sqrt n/r)$. On $Y>2(|z|+1)/r$ the change in this difference
per observation from zero to $h$ is bounded by
$$
 C|h|(1+Y^m+Y^{-1})
$$
for fixed large $m$. Indeed the only extra pole in the difference
is $(\alpha(h)-\alpha_0)/d$, the derivatives of $\log d$ give
$1/d$, and derivatives of $d^{\alpha-1}$ with log factors are
bounded by $C/d$ near zero. The bound sums to $O_P(n/r^2)$ after
division by $r$, since $EY^{-1}<\infty$. In the remaining range
the count is tight. Discard the event of an observation with
$rY_i$ within $\eta$ of zero or $-z$, whose limsup probability
tends to zero with $\eta$ by the edge power. Then the per-point
difference is $O_\eta(1+\log r)$ on feasibility.

For the auxiliary score the single-observation derivative is
$(\alpha_0-1)/d-\alpha_0 d^{\alpha_0-1}/a_0^{\alpha_0}$.
At the critical exponent the truncated CLT and curvature calculation
in [Section 1.2](../evaluations/2026-12-02-smith-write-report.md#12-critical-edge-alpha2)
give convergence in distribution of the scaled score to $G-cz/2$ with
$G\sim N(0,c/2)$, and feasibility holds with probability tending
to one. For $1<\alpha_0<2$ the points $rY_i\le K$ converge to the
Poisson points there by multinomial convergence. The scaled score
on that interval tends to the sum displayed in the classification,
before compensation, jointly with feasibility for $K>|z|+1$,
using the same small exclusions. Outside $K>2(|z|+1)$, the score
at zero has scaled variance bounded by
$C K^{\alpha_0-2}+o(1)$ by integrating $Y^{-2}$ from $K/r$ to
one. Its scaled expectation is $-cK^{\alpha_0-1}+o(1)$ by centering
and integration over the omitted interval. The expected absolute
scaled change from zero to $z/r$ outside $K$ is at most
$C_z K^{\alpha_0-2}+o(1)$ by the same bound on curvature.
Taking $K\to\infty$ gives the stated compensated score with the
feasibility indicator. Its unique zero and strict decrease follow
from the [Poisson calculation](../evaluations/2026-12-02-smith-write-report.md#11-poisson-experiment-1alpha2)
after reflection.

At every continuity point $z$ of the limiting root distribution,
the fitted shift times $r$ exceeds $z$ exactly when the trial is
infeasible or its score is positive, on the strict-concavity and
consistency event for large $n$. The limiting score ties on feasibility
only when the root equals $z$. This proves convergence of the
global root and justifies conversion back to each free coefficient.

## Positive and zero GEV shapes

At $\xi_0>0$ use the [positive shape proof](../asymptotics-coverage/gev.md#limit-at-positive-unit-shape).
For any such truth choose a compact local interval of $1/\xi$ with
lower endpoint $l>0$. In the density and square-root derivative
estimates replace the right tail powers $3/2$ and $3/4$ by $1+l$
and $(1+l)/2$, respectively. The smallest distance from the lower
endpoint exceeds $a_0/(2\log n)^{\xi_0}$ with probability tending
to one. This suffices for the same localization and Hessian bounds.
The chart Jacobian is invertible, so a single free coordinate
retains positive information. Only free shape at $+1$ needs the
one-sided projection.

At $\xi_0=0$ the [reported Gumbel theorem](../../lean/Asymptotics/Families/GEVSeamReported.lean)
allows an injection of the single free coordinate. Equivalently,
one can apply the same affinity localization directly as follows.
Use $z=(x-\mu)/\sigma$ and $u=\log(1+\xi z)/\xi$ with continuous
extension through zero. Then
$$
 f=\sigma^{-1}\exp(-(1+\xi)u-e^{-u}),\qquad
 z=(e^{\xi u}-1)/\xi .
$$
In a small box with $|\xi|\le1/16$ and positive scale bounded away
from zero, $|z|\le |u|e^{|u|/16}$,
$\partial_z u=e^{-\xi u}$ and
$|\partial_\xi u|\le u^2 e^{|u|/16}/2$ at fixed $z$ by Taylor.
These bounds imply a common $C(1+|x|)^{-2}$ envelope for the
first derivatives of the square root density and of the density.
Indeed at positive $u$ the decay of the square root beats both
the derivative factors and $(1+|x|)^2$, and at negative $u$
the double exponential dominates. The first derivatives vanish
at moving contact, consistent with extension by zero. At truth
the three scores for $\mu,\sigma,\xi$ are respectively
$$
 (1-e^{-z})/\sigma,\quad [-1+z(1-e^{-z})]/\sigma,\quad
 -z+z^2(1-e^{-z})/2 .
$$
All are nonconstant, centered with finite second moments. The
expected second log derivative equals minus the score variance.
For example differentiate normalization twice using the same density
bound. Indeed $u=z\int_0^1(1+t\xi z)^{-1}dt$, so at fixed $z$
the second shape derivative is bounded by
$2|z|^3\max(1,e^{-3\xi u})$, and the corresponding location and scale
derivatives follow from $\partial_z u$. These bounds still give
integrable density derivatives and zero boundary terms.

Thus the square-root differentiation and affinity covering argument
from the positive shape proof localize all maximizers to
$O_P(\sqrt{\log n/n})$. At truth all observed $z$ lie between
$-\log(2\log n)$ and $2\log n$ with probability tending to one by
the Gumbel CDF. In that neighborhood in parameters the denominators
in the integral representation stay above $1/2$ and $u-z_0=o(1)$
uniformly over observations with standardized values $z_0$ at
truth. The first three log derivatives are then bounded by fixed
powers of $\log n$, since $e^{-u}=O(\log n)$. The Hessian divided
by $n$ tends uniformly to $-I_\theta$ by the LLN and the mean
value theorem.
The interior score equation yields the claimed Gaussian law.

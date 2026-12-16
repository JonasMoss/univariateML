# A moving endpoint at the lower shape bound

[Pointwise map](README.md) · [GEV](../../../univariateML-cpp/include/cppunivariate/distributions/gev/README.md) · [GPD](../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md)

The Poisson score-root law at $-1<\xi<-1/2$ stops at $\xi=-1$.
At that bound, allowing shape to move inward can cost very little
likelihood even though **exact contact then gives zero density**.
The limit below separates the location of the endpoint from the event
of contact. Use the fitted lower bound and the inclusive density at
$\xi=-1$. These are written results for iid data and every measurable
selection of the exact global maximum.

**Lean scope.** The [fixed-shape GEV fit and joint law](pointwise-tools.md#unit-negative-shape)
and [joint GPD law at arbitrary width](pointwise-tools.md#joint-gpd-at-uniform-truth)
are proved, including exact selection. At the GEV lower bound every measurable
exact fit is consistent under the stated holds. With location free,
[endpoint balance](pointwise-tools.md#gev-with-scale-held) gives
asymptotic agreement of the exact contact and shape selection events.
With scale held, Lean also proves the [joint law in reported coordinates](../../lean/Asymptotics/Families/GEVUnitReported.lean)
and both limiting half probabilities. [With location held](pointwise-tools.md#gev-with-location-held)
the same selection law holds with the score for the exponent at fixed
endpoint. The [full GEV proof](pointwise-tools.md#gev-with-all-coefficients-free)
profiles distance scale and recovers its error jointly with the
projection, clearance and exact selection. It uses coordinates
$(a,\alpha)$ in place of $(\alpha,\log a)$ below. The corresponding
first-order log-scale error is the distance-scale error divided by $a_0$.

## A joint law for GEV and GPD

Set $\alpha=-1/\xi$, $a=\alpha\sigma$ and $e=\mu+a$ near the true
$\alpha_0=1$. For $d=e-X>0$ the log density is
$$
 \log\alpha-\alpha\log a+(\alpha-1)\log d-B(d/a)^\alpha ,
$$
where $B=1$ for GEV and $B=0$ for GPD with fixed lower endpoint
$\mu$ and $X\ge\mu$. At $d=0$ use $0\log 0=0$ for the unit shape.
Let $v$ consist of the independent regular coordinates below, using
the displayed substitution in the log density **before** differentiating.

| Family | Held | $v$ | Scale relation |
|---|---|---|---|
| GEV | none | $(\alpha,\log a)$ | $a$ free |
| GEV | $\mu$ | $\alpha$ | $a=e-\mu$ |
| GEV | $\sigma$ | $\alpha$ | $a=\alpha\sigma$ |
| GEV | $\xi$ | $\log a$ | $\alpha=1$ |
| GPD | $\mu$ | $\alpha$ | $a=e-\mu$ |
| GPD | $\mu,\xi$ | empty | $a=e-\mu,\ \alpha=1$ |

Let $I$ be the covariance of the $v$-score at fixed $e=e_0$ and
$Z\sim N(0,I)$. Define $V$ as the projection of $I^{-1}Z$ in the
$I$ metric onto $V_\alpha\ge0$ when shape is fitted. Omit the constraint
for held shape and omit the Gaussian entirely if $v$ is empty.
Write $M=\max_i X_i$. Then, jointly,
$$
 \left(\frac{n(e_0-M)}{a_0},\ \sqrt n(\hat v-v_0),\
       \frac{n^{3/2}(\hat e-M)}{a_0}\right)
 \ \Longrightarrow\ (E,V,V_\alpha),
 \qquad E\sim\operatorname{Exp}(1),\quad E\perp Z ,
$$
with $V_\alpha=0$ for held shape. Thus the fitted endpoint has the
same first-order law as the maximum. When shape is free, exact
$\hat\xi=-1$ and exact contact occur together with limiting probability
$1/2$. When held at $-1$, contact is certain. Report the coefficients
using $\xi=-1/\alpha,\ \sigma=a/\alpha,\ \mu=e-a$. The root-$n$
change of $e$ vanishes, so one must keep its separate $n$-rate law.

## Proof

**Global control.** For GEV use [compact exclusion and consistency](gev.md).
For GPD at fixed threshold the true excess is uniform on $(0,a_0)$.
The nonincreasing excess density is bounded by $1/x$ at excess $x>0$,
by $1/\sigma$, and for $\xi>0$ by $1/(\xi x)$. For $\xi\le K$ with
$K>0$, monotonicity of survival in shape gives the further bound
$2(1+Kx/(2\sigma))^{-1/K}/x$ by integrating from $x/2$ to $x$.
These bounds exclude large scale, large positive shape and then
small scale uniformly on any fixed interior interval. Elsewhere
$|\log x|$ bounds log density from above and is integrable. The strong
law therefore confines all competitors to a deterministic compact
set eventually. On it log density is upper semicontinuous including
contact and bounded above. Compactness gives attainment. Along any
convergent sequence of fits apply upper Portmanteau to the empirical
law times the parameter point mass. The population contrast is strictly
negative off truth by identifiability. This gives consistency. The
same reasoning works for the held restrictions. See also the
[original compactness argument](../evaluations/2026-12-02-smith-write-report.md#41-gev-and-gpd).

**Regular block.** Write $D_i=e_0-X_i$. Its true law is exponential
of mean $a_0$ for GEV and uniform on $(0,a_0)$ for GPD. At fixed $e_0$
the support is fixed. The GEV scores before restrictions, in order
$\alpha,\log a$, are $1+(1-T)\log T,T-1$ for $T=D/a_0$.
They are linearly independent, and each indicated restriction has
full column rank. The GPD shape score is $1+\log T$. The likelihood
derivatives through order three in $v$ are bounded locally by
$C(1+D^3)(1+|\log D|^3)$, integrable at truth. Differentiation of
normalization is justified by a small negative power envelope near
zero and a bound $C\exp(-c\sqrt D)$ at infinity for GEV. Thus the log likelihood at $e_0$ has, for $w=v-v_0=o_P(1)$,
increment
$$
 \sqrt n\, Z_n^T w-\tfrac n2 w^T Iw+o_P(n\|w\|^2),
$$
where $Z_n$ is the normalized score sum. Its Gaussian limit is
independent of $n\min D_i/a_0$. Indeed for every fixed $t\ge0$ insert
the indicator $D>a_0t/n$ in the one-observation characteristic
function of the score divided by $\sqrt n$. The removed term is
$t/n+o(1/n)$ by Cauchy–Schwarz and absolute continuity of the score
second moment. Taking the $n$th power gives the factor $e^{-t}$.

**Endpoint comparison.** Put $h=e-e_0\ge-\min D_i$.
Apart from the singular term
$$
 (\alpha-1)\sum_i\log(1+h/D_i),                                      \tag{1}
$$
the change from $e_0$ at the same $v$ is
$(-1/a_0+o_P(1))nh$ uniformly along consistent fits. Indeed the
endpoint derivative of the remaining part has mean $-1/a_0$ at
truth, including when $a=e-\mu$ since the GEV log-scale score is
centered. The derivatives converge pointwise for $D>0$ and are
bounded on the feasible neighborhood by $C(1+D^3)$ since
$\alpha\ge1$. Apply the LLN to shrinking neighborhood suprema,
then integrate along the segment.

For $h\le0$ expression (1) is nonpositive. For $h>0$ take
$1/2<s<1$. Its upper bound is $O_P(n)\|w\| h^s$ by
$\log(1+x)\le C_s x^s$ and $E D^{-s}<\infty$. This is
$o_P(n)(\|w\|^2+h)$ as $h\to0$. Since the negative part of $h$
is $O_P(1/n)$, comparison to truth gives
$\sqrt n\|w\|+n|h|=O_P(1)$ for all maximizing choices.

For the matching lower bound take $e=M+a_0/n^2$ at any bounded
root-$n$ perturbation of $v$. On $a_0/n^2\le\min D_i\le C/n$
(the lower cutoff costs $O(1/n)$ in probability), terms with
$D_i>2C/n$ have total absolute log change $O_P(\log n)$ by the
truncated first inverse moment. The other $O_P(1)$ terms cost at
most $O(\log n)$ each since the gaps are at least $a_0/n^2$.
Take $C$ arbitrarily large. Thus (1) is $o_P(1)$ there. The upper
bound and this feasible comparison force $n(\hat e-M)=o_P(1)$
and the projected Gaussian limit by strict quadratic separation.

**Exact selection and clearance.** At shape one the objective is
strictly decreasing in $e$ near truth with high probability. For
held shape in the table the global profiles give $e=M$ directly.
At fixed $e$ near truth the regular block is strictly concave in a
neighborhood with high probability, uniformly over feasible $e$.
Indeed (1) is linear in shape and the remaining Hessians admit
the same integrable continuity argument, with $d^\alpha\log^j d$
extended by zero. At $e=M$ only shape one is feasible at positive
likelihood when shape is free.

For $M<e$ and $|h|\le C/n$, maximize first over the remaining
regular coordinate at shape one, if present. In GEV its fitted
$a=e-\bar X$. Its normalized error in log scale is
$I_{rr}^{-1}Z_{n,r}+o_P(1)$ uniformly, writing $r=\log a$.
The normalized derivative into $\alpha>1$ there is at most
$$
 Z_{n,\alpha}-I_{\alpha r}I_{rr}^{-1}Z_{n,r}+o_P(1),
$$
omitting the second term if $r$ is absent. For (1) use the same
positive-shift bound divided by $\sqrt n$, discarding all negative
increments. Changes of the remaining shape derivative are
$O_P(n|h|^s)$ before normalization, since $d^\alpha\log d$ is
uniformly Hölder of order $s$ near zero with polynomial control
at infinity. Thus a strictly negative efficient score, bounded
away from zero, forces the contact fit. A strictly positive score
forces an interior shape by the quadratic comparison. Let the
margin tend to zero and $C$ to infinity.

At an interior winner the endpoint score gives
$$
 \frac{\alpha-1}{e-M}
 +(\alpha-1)\sum_{X_i<M}(e-X_i)^{-1}=n/a_0+o_P(n).
$$
The sum is $O_P(n\log n)$ by conditioning on the minimum distance.
The residual gaps have bounded density near zero on $\min D_i<a_0/2$.
Cut off at $n^{-2}$ with exceptional probability $O(1/n)$ and
use the truncated expectation. The second term is therefore $o_P(n)$.
This proves the claimed clearance, jointly with the selection event.

## Remaining GPD masks and exterior shapes

[Lean now covers four GPD fits](pointwise-tools.md#gpd-at-and-above-the-uniform-boundary)
with shape or scale held. The classification below holds almost surely
for every sample size from two onward. With threshold held and both
shape and scale free, [the joint theorem](../../lean/Asymptotics/Families/GPDUnitLimit.lean)
applies to every measurable exact selection. A measurable maximizer
exists for every positive sample size almost surely.

* With $\sigma$ held, $\xi\ge-1$, every factor is bounded by
  $1/\sigma$. At uniform truth equality holds at $\xi=-1$ with
  every feasible $\mu\in[M-\sigma,\min X_i]$, or at the held true
  $\mu$. No other shape ties for nonconstant data. With $\xi=-1$
  held and both other coefficients free, fit the sample range and
  minimum. The two inward extreme gaps times $n/\sigma_0$ converge
  jointly to independent standard exponentials, giving also the
  rescaled endpoints of the entire maximizing interval.
* When all GPD coefficients are free the likelihood is unbounded
  for every nonempty sample by the [threshold collapse](../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md).
* If the shape is **held** below $-1$ in either family's mapped
  masks, bring the upper endpoint down to $M$ with positive
  noncollapsing scale. In GPD use the held lower endpoint or one
  strictly below the sample. On nonconstant compatible data the
  negative power at the maximum diverges and the other factors
  stay positive. These exterior truths are incompatible with
  estimating shape on the fitted branch.

## Numerical check of the interior comparison

Run `python3 dev/research/asymptotics-coverage/check_jump.py` with NumPy.
At $\mu=0$, $a_0=1$ and $\alpha_0=1$, use the positive-score
replicates among 512 samples per size and family. Put
$v=Z_n/I>0$. Evaluate the exact log likelihood at $\alpha=1+v/\sqrt n$,
$e=M+v/n^{3/2}$, $a=e$. The predicted gain over unit contact
is $Z_n v/2$ up to vanishing error. The endpoint derivative divided
by $n$ should tend to zero. The script uses the truth to construct a
comparison point. It tests the two expansions without fitting a model.

| Family | $n$ | Positive scores | Median absolute gain error | Median absolute endpoint derivative per observation |
|---|---:|---:|---:|---:|
| GPD | 256 | 266 | 0.288 | 0.205 |
| GPD | 4,096 | 250 | 0.098 | 0.108 |
| GPD | 65,536 | 271 | 0.032 | 0.032 |
| GEV | 256 | 270 | 0.206 | 0.175 |
| GEV | 4,096 | 268 | 0.071 | 0.070 |
| GEV | 65,536 | 261 | 0.023 | 0.027 |

# A global likelihood gap for Birnbaum–Saunders fits

[Coverage map](README.md) · [Family dossier](../../../univariateML-cpp/include/cppunivariate/distributions/fatigue/README.md) · [Existence atlas](../existence-atlas/atlas.csv)

## Theorem

Take iid observations from a fixed Birnbaum–Saunders law with
$\theta_0=(\alpha_0,\beta_0,\mu_0)$, positive shape and scale, and finite
threshold. Write $L_n$ for the total log likelihood. Let $H$ be the union
of the three planes in the parameter domain where **at least one**
coordinate equals its true value. Almost surely, for every neighbourhood
$U$ of truth,
$$
 \limsup_{n\to\infty}\ \sup_{\theta\in H\setminus U}
 n^{-1}\{L_n(\theta)-L_n(\theta_0)\}<0.                       \tag{1}
$$

Thus for **each specified nonempty proper subset of held coordinates**
the ordinary finite global maximum exists eventually almost surely and
all maximizers converge to truth. In the order of the free coordinates
$F$, every measurable choice satisfies
$$
 \sqrt n(\hat\theta_F-\theta_{0,F})\ \Rightarrow
 N(0,(I_{FF})^{-1}),\qquad
 I=\operatorname{Cov}_0\{\nabla\log f_{\theta_0}(X)\}.
$$
The same law holds with $o_P(1)$ **total** log likelihood loss on events
of probability tending to one. This covers the six held interior rows.
The choice of which coordinates to hold is fixed before fitting. The
normal limit concerns each such fit separately.

With **all three free**, every nonempty sample has unbounded likelihood.
The local Gaussian result in this case describes a fit near truth.
Some moving-threshold fits in the theorem are unavailable in the package.

## Lean result and proof route

[FatigueGlobal](../../lean/Asymptotics/Families/FatigueGlobal.lean) uses the
order $(\mu,\alpha,\beta)$. The embedding `e` lists the **free**
coordinates. The condition `∃ i, i ∉ range e` includes the three one-free
and three two-free fits, in either order for a pair. The remaining
coordinates equal their true values. The all-free obstruction is in
[FatigueObstruction](../../lean/Asymptotics/Families/FatigueObstruction.lean).

* `planes_gap` gives a deterministic positive per-observation margin
  outside any sufficiently small fixed ball, simultaneously on all
  three planes, on events of probability tending to one.
* `exists_global_rule` gives a measurable rule on finite **physical**
  samples. It selects a global maximizer whenever one exists.
  `freeChart_eq` ensures that only the held entries of the reference
  vector matter. `exists_global_fit` establishes attainment with
  probability tending to one under iid sampling.
* `global_near_limit` and `global_limit` apply to every measurable
  near or exact fit on the full slice. They prove consistency,
  positive definiteness of the free information block and the
  displayed Gaussian limit. The proof starts from physical observations.
  It uses log excesses only to invoke the earlier compact theorem.
  No preliminary consistency, score equation or uniqueness is assumed.

The formal proof uses convergence in probability. Eventual almost sure
attainment in the written theorem is stronger. The formal comparison
also takes a different route. With shape or scale held, the
[envelope](../../lean/Asymptotics/Families/FatigueExterior.lean)
bounds $\alpha^2\beta$ above and away from zero and confines the threshold.
The [sample conditions](../../lean/Asymptotics/Families/FatigueExteriorSample.lean)
use the empirical true log likelihood and three tail counts.
With threshold held, put $u=1/(\alpha\sqrt\beta)$ and $v=\beta u$.
Up to terms depending only on the excess $x>0$, the log density is

$$
\log(xu+v)-\frac{(xu-v)^2}{2x}.
$$

This is concave on the positive quadrant. The
[path](../../lean/Asymptotics/Families/FatigueExteriorPath.lean) from
truth to a distant competitive fit in these coordinates crosses a
prescribed sphere in physical coordinates while remaining competitive.
Consequently [one compact comparison](../../lean/Asymptotics/Families/FatigueComparison.lean)
excludes all three kinds of escape.

## Proof of the gap

For $t=x-\mu>0$, let $r=t/\beta$ and $d=r+r^{-1}-2$. The log density is
$$
 \ell_\theta(x)=C-\log\alpha-\log t+
          \tfrac12\log(4+d)-d/(2\alpha^2),\qquad
 C=-\log(2\sqrt{2\pi}).
                                                               \tag{2}
$$
It is $-\infty$ for $t\le0$. Write bars for sample averages.
The true excess $T=X-\mu_0$ has all positive and negative moments by
the two exponential penalties in (2). Work on the probability-one event
of empirical weak convergence, convergence of the first moments of
$T,1/T,|\log T|$ and the true log density, and $X_{(1)}\to\mu_0$.
To prove (1), consider any subsequence and fitted candidates outside
an open neighbourhood with average log likelihood at least the true
sample average minus $o(1)$. Pass to one fixed held plane.

### Shape held

For $\alpha=\alpha_0$, (2) gives positive constants $c$ and finite $C_1$
such that
$$
 \bar\ell_\theta\le C_1-\log\beta-c\bar t/\beta .
$$
Indeed the logs of $r$ and $4+d$ can be absorbed by a fraction of the
penalty in $r+1/r$. Feasibility gives $\bar t\ge\bar X-X_{(1)}$,
and the right side tends to $E_0 T>0$. This confines $\beta$ away from both zero
and infinity, then bounds $\bar t$ above and hence $\mu$ below.
Also $\mu<X_{(1)}$.

### Scale held

Let $\beta=\beta_0$. Maximizing in $\alpha$ with $D=\bar d>0$ gives
$\alpha^2=D$ and the upper bound
$$
 \bar\ell_\theta\le C-\tfrac12-\tfrac12\log D+
        \overline{g(t)},\qquad
 g(t)=-\log t+\tfrac12\log(4+d).                               \tag{3}
$$
Nonconstant samples give $D>0$. If $\mu\to-\infty$ then all $t$
tend uniformly to infinity, $D\to\infty$ and $g(t)$ is bounded above.
So the candidate thresholds lie in a bounded interval.

The difficulty is a candidate arbitrarily close to the sample minimum.
Choose $\delta>0$ with $P_0(T<2\delta)<1/3$. Eventually the sample
fraction $\rho$ with $t<\delta$ is bounded by a constant $\rho_*<1/3$
uniformly over feasible thresholds, since $\mu<X_{(1)}<\mu_0+\delta$.
For $t\ge\delta$ the function $g$ is bounded above. On the remaining
points $1/t\le (4+d)/\beta_0$. Jensen's inequality on those points gives
$$
 \overline{g(t)}\le C_2+\tfrac32\rho\log((4+D)/\rho)
 \le C_3+\tfrac32\rho_*\log(4+D)
$$
with the zero-fraction term understood by continuity. Hence (3) excludes
$D\to\infty$. The factor $1/3$ also occurs in the finite-sample
minimum multiplicity criterion.

Moreover $D$ stays away from zero. Along a convergent subsequence of
thresholds, the limit is at most $\mu_0$ and $\liminf D$ is at least
the expectation of $d$ at that limit, strictly positive by
nondegeneracy of the law. Here extend $d$ by $+\infty$ off $t>0$
and apply Portmanteau to the empirical law paired with the candidate
threshold. With $D$ bounded above and below, (2) and the bound on
$\overline{g(t)}$ confine $\alpha$ to a compact subinterval of $(0,\infty)$.

### Threshold held

Now $t=T$ and a compact set in the original coordinates is less
convenient. Put
$$
 u=(\alpha\sqrt{2\beta})^{-1},\quad v=\beta u,\qquad
 f_\theta(x)=\frac{u+v/t}{2\sqrt{\pi t}}\,
          \exp(-u^2t-v^2/t+2uv).
$$
The negative quadratic term in the average log density is
$-(u^2\bar T+v^2\overline{1/T}-2uv)$. Its matrix before negation is
eventually bounded below by $cI$ for some $c>0$ since
$(E_0 T)(E_0(1/T))>1$. The remaining terms are bounded above by
$C_4+\log(u+v)$ using $\overline{|\log T|}$. This confines $(u,v)$ to
a compact subset of the closed quadrant away from the origin.
On each axis the displayed formula has total mass $1/2$, by direct
Gaussian integration in $\sqrt t$ or $1/\sqrt t$. Its expected log
density is therefore below the true one by at least $\log 2$.
Along every convergent subsequence in this compact set the empirical
log density average converges to the limit's expectation. Indeed the
quadratic terms converge by the moment laws, and the log prefactor is
continuous for $t>0$ with absolute bound $C_5+C_6|\log t|$.
The empirical first moment convergence gives the required tail control.
Thus neither axis can compete. In the open quadrant the inverse map
is continuous, with $\beta=v/u$ and $\alpha^2=1/(2uv)$.

### Identification and attainment

In the first two cases, pass to a limit in the compact interior
parameter set just obtained. The extended log density is jointly upper
semicontinuous and uniformly bounded above there, including at moving
support contact by (2). Portmanteau bounds the limiting upper average
by the expected log density of the limit. In all three cases the
Kullback–Leibler inequality forces equality of the limiting law and
truth. The support recovers $\mu$, then the coefficients of $-t$ at
infinity and $-1/t$ at zero in the log density recover $u^2$ and $v^2$.
This contradicts remaining outside the neighbourhood and proves (1).

Take a small closed ball in any specified free slice, centred at truth
and contained in the parameter domain. The log likelihood attains on
it by upper semicontinuity and is finite at truth. By (1) applied to
its interior, eventually this is a global maximum and every global
maximizer lies inside. Shrinking the ball gives strong consistency.
Measurable choices exist, for example by taking a countable exhaustion
of the slice by compact boxes, choosing on each by the measurable
maximum theorem for the continuous ordinary likelihood, then using
the first box reaching the full supremum and an arbitrary fallback
if none does.

## Transfer and the unrestricted exception

The [compact theorem](../../lean/Asymptotics/Families/FatigueMovingLimit.lean)
`Asymptotics.FatigueMoving.compact_slice_limit` permits any injection of
free coordinates into $(\mu,\alpha,\beta)$ and any sufficiently small
closed ball in that slice. Use the injection in the desired reporting
order. Its data variable is $y=\log(X-\mu_0)$ and its extended objective
`fitLog` is precisely (2) at $x=\mu_0+e^y$, including infeasibility.
By (1) any specified near-maximizing sequence lies inside this ball with
probability tending to one and has at most the same total slack there.
These are exactly the compact theorem's comparison hypotheses. This
proves the stated limit. The global argument here is written only.

Finally let $m$ be the sample minimum and take
$\beta=\varepsilon$, $\alpha^2=1/\varepsilon$,
$\mu=m-\varepsilon^2$. In the $(u,v)$ formula,
$u=1/\sqrt2$ and $v=\varepsilon/\sqrt2$. Each observation equal to $m$
has density of order $\varepsilon^{-2}$, while all others have positive
finite limiting density. This proves the unrestricted claim even with
ties, in agreement with `UnivariateML.Shape2Fatigue.all_free_threshold_path`.

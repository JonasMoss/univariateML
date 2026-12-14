# When does a local Pareto maximum survive at a unit edge?

Written proof, 13 December 2026. This continues the [unit-edge branch analysis](2026-12-05-asymp-lroot-report.md#continuation-round-10--2026-12-06-unit-edge-branch-classification-and-full-genbeta-conditional-confinement).
The theorem below has not been formalized in Lean.

**Result.** At a unit edge with a free exponent, asymptotically half the
samples have a strict local maximum near the truth. On that branch there
is also a saddle, exponentially closer to the sample minimum. The other
half have no stationary point nearby. The unrestricted likelihood is
unbounded on both branches.

## Model and scope

Write the log density at distance $y=x-\mu>0$ as
$$
 \ell_\theta(y)=A(\theta)+\delta\log y-H_\theta(y),\qquad
 H_\theta(y)=(p+q)\log(1+(y/s)^\gamma),
$$
where $\gamma,p,q,s>0$, $\delta=\gamma p-1$ and
$A=\log\gamma-\log B(p,q)-(1+\delta)\log s$.
The threshold $\mu$ is free. Any subset of the other coordinates may
be held at truth, provided at least one of $\gamma,p$ is free.
The true parameter has $\delta_0=0$. There are no further constraints.
Take independent observations from this law and consider finite stationary
points in the open positive-likelihood region $\mu<X_{(1)}$.

| Family | Coordinates | Applicable held masks |
|---|---|---:|
| [Feller–Pareto](../../../univariateML-cpp/include/cppunivariate/distributions/fpareto/README.md) | $(q,\gamma,p,s)$ = (shape1, shape2, shape3, scale) | 12 |
| [Pareto IV](../../../univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md) | $p=1$, $(q,\gamma,s)$ = (shape1, shape2, scale) | 4 |
| [Pareto III](../../../univariateML-cpp/include/cppunivariate/distributions/pareto3/README.md) | $p=q=1$, $(\gamma,s)$ = (shape, scale) | 2 |

Replace one free factor of $\gamma p$ by $\delta$, retaining the other
if free. Denote these free coordinates by $\theta$, with $\delta$ first,
and its unit vector by $e$. This smooth chart makes the entire singular
part of the log density linear in the parameters. All scores and information
below refer to this chart **at fixed threshold**.

## Statement

Let $Y_i=X_i-\mu_0$, $m=\min Y_i$, $t=X_{(1)}-\mu$ and $u=\log t$.
Define
$$
 S_n=n^{-1/2}\sum_i \nabla\ell_{\theta_0}(Y_i),\qquad
 I=\operatorname{Var}(\nabla\ell_{\theta_0}(Y)),\qquad
 V_n=I^{-1} S_n,\quad Z_n=e^T V_n,\quad v=e^TI^{-1}e.
$$
Put $c=\exp A_0$, $g=\gamma_0$, $K=(p_0+q_0)g s_0^{-g}$.
Define $r=\max(3/2,1/(2g))$ and the strictly increasing function on $w>0$
$$
 F(w)=
 \begin{cases}
 cw & g>1/3,\\
 cw+K w^g & g=1/3,\\
 K w^g & g<1/3 .
 \end{cases}
$$

**Theorem.** In any sufficiently small fixed open ball about truth,
with probability tending to one the following classification holds.

* If $Z_n<0$ there is no stationary point.
* If $Z_n>0$ there are exactly two. One is a strict local maximum
  and the other is a nondegenerate saddle with one positive direction.

In particular, the probability of a local maximum there tends to $1/2$.
Condition on the event of exactly two stationary points there, a strict
maximum and a saddle, with the maximum at greater clearance. Denote
the maximum by hats and the saddle by tildes. Then
$$
 \left(\sqrt n(\hat\theta-\theta_0),\ n(\hat\mu-\mu_0),\ n^r\hat t,
 \ \sqrt n(\tilde\theta-\theta_0),\ -\frac{\log\tilde t}{\sqrt n}\right)
 \Rightarrow
 \left(V,E,F^{-1}(Z), V-I^{-1}e Z/v, Z/v\right)\ \big|\ Z>0,
$$
where $V\sim N(0,I^{-1})$, $Z=e^TV$, and $E$ is independent
exponential with rate $c$. Also $n(\tilde\mu-\mu_0)\Rightarrow E$ on
that branch, jointly with the display. Apply the Jacobian of the inverse
chart to the two nuisance vectors to recover the named coefficients.

The ball is fixed before drawing data. This also classifies any sequence
of consistent local maxima on events of nonvanishing probability. It says
nothing about distant stationary points. A free exponent permits an
arbitrarily small downward perturbation from one and then a divergent
likelihood at contact. We count only finite positive likelihood maxima.
If the density is defined at contact, subunit contact can give $+\infty$.
A finite contact at $\delta=0$ is exceeded in every neighborhood by
interior subunit spikes. There is no finite unrestricted global MLE.

## Proof

### 1. Fixed-threshold information and sample bounds

On a small compact coordinate ball about truth, parameter derivatives of
$\ell$ through order three are bounded by $C(1+|\log y|)$, using exponential
decay of the logistic derivatives in $|\log(y/s)|$. The same derivatives
through order two are uniformly Lipschitz in $\log y$. The densities have
common integrable power bounds at both ends, even after multiplication
by any fixed power of $|\log y|$. Thus the score is centered, the mean
Hessian is $-I$, and the usual LLN and CLT apply.

For rank, set $z=\log(y/s)$ and $W=(1+\exp(-\gamma z))^{-1}$.
A vanishing directional score vanishes everywhere by continuity. Its
form is a linear combination of
$1,z,\log(1+\exp(\gamma z)),W,zW$.
At $-\infty$ the affine terms vanish identically. Divide by $W$ and
take the same limit to eliminate the $zW$ coefficient, since the log
term divided by $W$ tends to one. That ratio is nonconstant, so all
coefficients vanish. These identities force in turn the variations of
$\delta, p+q,\gamma,s$ to vanish and hence those of $p,q$. This gives
positive information on every slice.

The minimum is unique almost surely. We have
$(V_n,nm)\Rightarrow(V,E)$ with independence. Indeed for fixed $x>0$
and any score test vector $h$, the joint characteristic function with
the indicator $nm>x$ is the $n$th power of
$$
 E[\exp(i h^T\nabla\ell_{\theta_0}(Y)/\sqrt n)\,1_{Y>x/n}]
 =1-(h^TIh/2+cx)/n+o(1/n).
$$
The discarded interval has mass $cx/n+o(1/n)$ and its exponential
can be replaced by one there with error $o(1/n)$ by Cauchy–Schwarz
and square integrability.

Write $d_i=Y_i-m$, using a prime on sums to omit the minimum.
For every fixed $0<b<1$,
$$
 n^{-1}\sum_i' d_i^{-b}\ \longrightarrow_p\ E[Y^{-b}].
 \tag{1}
$$
Given $m$, the remaining unordered distances have the iid translated
tail law with density $f_0(m+d)/P(Y>m)$, uniformly bounded when $m$
is small. Truncating near zero therefore costs at most $C\epsilon^{1-b}$
in conditional mean. For the bounded truncation use conditional variance
and convergence of the translated law. This also gives a positive
limiting fraction of spacings in any fixed interior interval.

Fix $b=3/4$. In particular $\sum' d_i^{-1}\le(\sum' d_i^{-b})^{1/b}
=O_p(n^{4/3})$. For a displacement from $Y_i$ to $d_i+t$ the aggregate
absolute log change off the minimum is bounded by
$$
 C(m^b+t^b)\sum_i' d_i^{-b},
 \tag{2}
$$
by $\log(1+x)\le C x^b$. This bound handles both directions of threshold
motion without an assumed rate for the fitted threshold.

### 2. Every nearby stationary point is localized

Let $L(\theta,u)=\sum_i\ell_\theta(d_i+\exp u)$.
On a sufficiently small fixed coordinate ball and $0<t\le\epsilon$,
with probability tending to one,
$$
 -C n\,\mathrm{Id}\preceq L_{\theta\theta}\preceq -c_1 n\,\mathrm{Id}
 \tag{3}
$$
for positive deterministic constants. Indeed the fixed-threshold
Hessian obeys a uniform LLN by the third derivative bound. Apply (1)–(2)
to the remaining observations and shrink $\epsilon$. At the minimum
the singular term $\delta u$ has zero nuisance Hessian and the rest
has bounded Hessian down to $t=0$. The omitted true contribution is
$O_p(1+|\log m|)=O_p(\log n)$.

Write $R=\|\theta-\theta_0\|$. At a stationary point,
$$
 \delta\left(t^{-1}+\sum_i'(d_i+t)^{-1}\right)
 = H'_\theta(t)+\sum_i'H'_\theta(d_i+t)\ge c_2 n,
 \tag{4}
$$
where primes on $H$ differentiate distance. The lower bound follows
from a fixed interior interval. In particular $\delta>0$. Take the
inner product of the nuisance score equation with $\theta-\theta_0$
and use (3). The singular contact term contributes $\delta u\le0$
for $\epsilon<1$. By (2), the remaining score at truth has norm at
most $O_p(\sqrt n)+C n t^b$ uniformly, since $nm^b=o_p(\sqrt n)$.
Consequently
$$
 R\le O_p(n^{-1/2})+C t^b. \tag{5}
$$
The constants multiplying $t^b$ here and below can be chosen deterministic
on events of probability tending to one by (1).

For $1/n\le t\le\epsilon$, the parenthesis in (4) divided by $n$ is
at most $1+C t^{b-1}$, by $(d+t)^{-1}\le d^{-b}t^{b-1}$.
Multiplication by (5) bounds the left side of (4) divided by $n$ by
$O_p(n^{1/2-b})+C'\epsilon^{2b-1}$. Choose $\epsilon$ small enough
to contradict (4). Thus $t<1/n$ with high probability at every such
point, and $R=O_p(n^{-1/2})$. The retained inverse sum times $\delta$
is now $O_p(n^{4/3-1/2})=o_p(n)$. Equation (4) gives
$t=O_p(n^{-3/2})$. Finally the nuisance score equation in direction
$e$, using (2), (3) and the bounded smooth contact score, gives
$|u|=O_p(\sqrt n)$. All these bounds are simultaneous over stationary
points. In particular no unexamined slower scale can supply a consistent
root. An ordinary sufficiently small fixed ball in $(\mu,\theta)$
is covered by the argument since $t=m+\mu_0-\mu$ and $m=o_p(1)$.

### 3. A single smooth nuisance profile

Work first with fixed large $D,T$ on
$$
 -D\sqrt n\le u\le\log(T n^{-3/2}). \tag{6}
$$
The probability of missing any nearby stationary point can be made
arbitrarily small by increasing these constants, by step 2. Uniformly
on (6), $L_\theta(\theta_0,u)=\sqrt n S_n+e u+o_p(\sqrt n)$
by (2) and the contact calculation. By (3) a maximum on the closed
nuisance ball is interior, unique and $O_p(n^{-1/2})$ from truth
uniformly. Indeed the linear gain is bounded by $O_p(\sqrt n)R$
and the quadratic loss is at least $c_1 n R^2/2$. Denote it by
$\theta(u)$, a smooth function by the implicit function theorem.
The normalized Hessian along the segments to these fits tends uniformly
to $-I$ by the same estimates as (3). Thus
$$
 \sqrt n(\theta(u)-\theta_0)=V_n+I^{-1} e\,u/\sqrt n+o_p(1).
 \tag{7}
$$
In particular the singular contact term can change the nuisance limit
on the exponential scale.

Set $G(u)=L_u(\theta(u),u)$. Unless indicated otherwise all subsequent
derivatives of $L$ are partial derivatives at this fit. The profile obeys
$$
 G'=L_{uu}-L_{u\theta}L_{\theta\theta}^{-1}L_{\theta u}.
 \tag{8}
$$
Put $B_\theta(t)=tH'_\theta(t)=(p+q)\gamma t^\gamma/(s^\gamma+t^\gamma)$.
The term from the minimum in $G$ is $\delta-B_\theta(t)$, and its
contribution to $L_{uu}$ is $-\gamma B_\theta(t)/(1+(t/s)^\gamma)$.

Here are the uniform estimates for the retained observations. With
$y_i=d_i+t$,
$$
 \frac1n\sum_i'H'_\theta(y_i)=c+o_p(1),\qquad
 \frac1n\sum_i' t |H''_\theta(y_i)|=o_p(1),\qquad
 \frac1n\sum_i'\|\nabla H'_\theta(y_i)\|=O_p(1). \tag{9}
$$
Indeed, for $a\in(0,\min(g,1))$ in a sufficiently small neighborhood,
$|H'|+y|H''|+\|\nabla H'\|\le C(1+y^{a-1})$ by differentiation
(the slack in $a$ absorbs logs). Truncate small spacings as in (1),
using $t\le y_i$ and $y_i\ge d_i$. Away from zero use continuity on
compacts, bounded tails and the LLN, with $m,t\to0$ and
$\theta(u)\to\theta_0$ uniformly in probability. The first limit is
$E H'_0(Y)=c$ by integrating $-f'_0$ at the unit edge.

Write $J=\sum_i't/y_i=O_p(t n^{4/3})=o_p(1)$ uniformly by (1).
The retained singular terms in $G,L_{uu}$ have magnitudes bounded by
$|\delta|J$, which is $o_p(nt)$ since $|\delta|=O_p(n^{-1/2})$.
Their contribution to $L_{\theta u}$ is $eJ$. The remaining mixed
derivatives are bounded by (9) times $nt$ for the retained terms and
$O(t^a)$ for the smooth contact term. Hence $L_{\theta u}=e+o_p(1)$.
Combining (7)–(9) gives, uniformly on (6),
$$
 \begin{aligned}
 G(u)&=\delta(u)-B_{\theta(u)}(t)-(c+o_p(1))nt,\\
 G'(u)&=(v+o_p(1))/n
  -\frac{\gamma B_{\theta(u)}(t)}{1+(t/s)^\gamma}
  -(c+o_p(1))nt.
 \end{aligned} \tag{10}
$$
The positive term $v/n$ in the second line comes from fitting the
nuisance parameters. It is decisive extremely close to contact.

### 4. Count the zeros

Fix a small $h>0$ and a large $M$. Restrict attention to
$h\le |Z_n|\le M$ and take $D v>M+1$, $cT>M+1$.
Choose $B>\max(3,2/g,r)$, increasing it if necessary so $Ba>1$.
Split (6) at $u=-B\log n$.

**Exponential range.** For $u\le -B\log n$, the last two terms in
$G'$ in (10) are $o_p(1/n)$ uniformly. Thus $G$ is strictly increasing
with high probability. By (7) and (10) the scaled values $\sqrt n G$
at the left and right ends are $Z_n-vD+o_p(1)$ and $Z_n+o_p(1)$.
There is exactly one zero for positive $Z_n$ and none for negative
$Z_n$, up to a vanishing exceptional probability. At the zero
$-u/\sqrt n=Z_n/v+o_p(1)$. The nuisance Hessian is negative definite
and the Schur complement $G'$ is positive, giving a saddle.

**Polynomial range.** For $u\ge -B\log n$ in (6),
$|\gamma-g|\,|u|=o_p(1)$, so $B_{\theta(u)}(t)=(K+o_p(1))t^g$.
With $Q_n(t)=\sqrt n(cnt+Kt^g)$, we obtain
$$
 \sqrt n G = Z_n-Q_n(t) + o_p(1)(1+Q_n(t)).
 \tag{11}
$$
For negative $Z_n$ this is strictly negative throughout with high
probability. For positive $Z_n$ the signs at the two endpoints are
positive and negative. Every zero lies in $h/2\le Q_n(t)\le 2M$ with
high probability. This is an interval because $Q_n$ increases.
Throughout it $\sqrt n G'$ is strictly negative with high probability
by (10), since the two negative terms together have scaled magnitude
at least $\min(1,g)h/2-o_p(1)$. Hence there is exactly one zero, a
strict maximum by (3) and (8).

Uniformly on compact positive $w$ intervals, $Q_n(n^{-r}w)\to F(w)$.
The bounds on $Q_n$ confine $n^r\hat t$ to such a compact interval by
monotonicity. Thus $n^r\hat t=F^{-1}(Z_n)+o_p(1)$ on this branch.
For $g=1/3$ the single closest observation and the rest of the sample
both contribute at leading order. For $g<1/3$ the closest observation
determines the leading smooth loss.

Finally take $h$ arbitrarily small and $M,D,T$ sufficiently large.
The normal limit has no atom at zero, and step 2 controls the probability
of additional roots outside (6). Both constructed points converge to
truth and hence lie inside the original ball with high probability.
This proves the classification. All root counts and selections can
be made measurable. For example exhaust the open ball intersected
with the feasible set by compact subsets with rational box bounds and
positive clearance from its boundary. Existence of a zero on such a box
is tested by the minimum of the continuous score norm, evaluated by
a countable dense set. Disjoint boxes count distinct zeros. On the
two-point event order them by clearance and use shrinking rational
boxes to select them, with a fixed fallback elsewhere. The two-point
event differs from $\{Z_n>0\}$ with probability tending to zero.
Equation (7), $n\hat t,n\tilde t\to_p0$ on this branch, and the joint
limit of step 1 give the stated conditional law. $\square$

## The likelihood difference

Conditionally on the two-point event, twice the difference in log
likelihood between the local maximum and saddle tends to $\chi^2_1$.
This compares two stationary heights within the same model.

Indeed integrate $G$ from $\tilde u$ to $\hat u$. On the exponential
range, (7) and (10) give
$G=Z_n/\sqrt n+v u/n+o_p(n^{-1/2})$ uniformly over length
$O_p(\sqrt n)$. The integral up to $-B\log n$ is
$Z_n^2/(2v)+o_p(1)$. From there to the peak $Q_n$ is bounded in
probability by monotonicity, so (11) contributes only
$O_p(\log n/\sqrt n)$. The same truncation in $h,M,D,T$ as above
justifies the bounds conditionally. Squaring a centered normal
standardized by its standard deviation gives the same law on either
sign branch.

## Relation to earlier work

The [previous positive-branch theorem](../../lean/Asymptotics/Families/ParetoClanUnitJointProbability.lean)
gave an eventual probability lower bound of $1/8$. The
[negative-branch theorem](../../lean/Asymptotics/Families/ParetoClanUnitNegativeBranch.lean)
excludes a bounded root-$n$ inward window. Step 2 removes both window
restrictions. The exponential range explains why first-order control
of the nuisance score alone cannot identify every stationary point
with the ordinary Gaussian fit. The [unboundedness theorem](../../lean/Asymptotics/Families/ParetoClanUnitUnbounded.lean)
continues to apply on every sample.

## Reproducible check

Run the [Python check](2026-12-13-pareto-unit-check.py) from the repository root.

```sh
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 dev/research/evaluations/2026-12-13-pareto-unit-check.py
```

Here $q=s=1$ and $\gamma=g$ is held. The free lower shape has exact
fixed-clearance fit $\hat p=n/\sum_i\log(1+(d_i+t)^{-g})$.
Under truth $Y=(\exp(gE)-1)^{-1/g}$ for $E$ standard exponential.
Thus $c=v=1$, $K=1+g$ and $Z_n=\sum(1-E_i)/\sqrt n$.
This gives an independent scalar profile for checking the two scales.
The check brackets two crossings on a prescribed grid and checks
their score residuals and opposite curvature signs. A missed bracket
is inconclusive. The saddle exponent may round to exactly one. For example, on the
eleventh sample at $g=1,n=1024$, the maximum has clearance about
$7.4\times10^{-5}$ and the saddle about $6.2\times10^{-26}$. The latter
gap disappears if subtracted from the sample minimum in double precision.
To reproduce the profile plot with Matplotlib, run

```sh
python3 -c 'import runpy; runpy.run_path("dev/research/evaluations/2026-12-13-pareto-unit-check.py")["plot_example"]("pareto-unit.png")'
```

| $g$ | $n$ | Replicates | Positive $Z_n$ | Pairs found | Median peak error | Median saddle error | Median gap error |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1 | 1,024 | 512 | 259 | 171 | 0.249 | 0.162 | 0.376 |
| 1 | 16,384 | 256 | 139 | 116 | 0.086 | 0.052 | 0.130 |
| 1 | 131,072 | 64 | 32 | 29 | 0.046 | 0.028 | 0.065 |
| 1/3 | 1,024 | 512 | 251 | 140 | 0.218 | 0.160 | 0.513 |
| 1/3 | 16,384 | 256 | 126 | 109 | 0.074 | 0.058 | 0.131 |
| 1/3 | 131,072 | 64 | 27 | 25 | 0.027 | 0.026 | 0.048 |
| 1/5 | 1,024 | 512 | 258 | 98 | 0.345 | 0.179 | 1.165 |
| 1/5 | 16,384 | 256 | 135 | 95 | 0.144 | 0.067 | 0.308 |
| 1/5 | 131,072 | 64 | 35 | 27 | 0.069 | 0.025 | 0.112 |

Errors on bracketed pairs are $|F(n^r\hat t)-Z_n|$,
$|{-\log\tilde t}/\sqrt n-Z_n|$ and $|2(L_{\rm peak}-L_{\rm saddle})-Z_n^2|$.
These finite-sample diagnostics
illustrate slow convergence, particularly below the transition. They
do not establish completeness of root enumeration or any asymptotic claim.

# Global selection with a moving Pareto threshold

[Pointwise map](README.md) · [Local theorems](../evaluations/2026-12-05-asymp-lroot-report.md#feller-pareto-pareto-iii-and-pareto-iv) · [Free unit exponent](../evaluations/2026-12-13-pareto-unit.md)

**Written theorem.** One argument identifies all global maximizers in
the 24 originally local rows with fixed lower exponent above one and
at most one other coefficient free. It also gives the unit law in the
same eight fitting regimes. The key step is one-sided control of the
observed Hessian. It works even when its mean in the threshold
direction is minus infinity.

[Lean status](pointwise-tools.md#one-free-endpoint).
With only the threshold free and $a>1$, Lean proves finite-sample
attainment, measurable selection, uniqueness with probability tending
to one and all three global laws. This covers nine rows. Lean also proves
the joint laws with either [scale](pointwise-tools.md#pareto-threshold-and-scale)
or [upper shape](pointwise-tools.md#pareto-threshold-and-upper-shape)
free, including independence in both mixed-rate regimes. This completes
all 24 rows above one. For the joint fits, Lean gives attainment and
uniqueness with probability tending to one. The stronger almost sure
eventual assertion below remains a written result.

At $a=1$ the [inclusive contact results](pointwise-tools.md#inclusive-contact)
cover all three threshold-only fits and the three joint fits for Pareto
III and IV. The [full-sample proof](pointwise-tools.md#full-sample-at-contact)
covers the two Feller–Pareto fits with either scale or upper shape free
for every held $\gamma,p>0$ satisfying $\gamma p=1$.

## Scope and result

For $y=x-\mu>0$ write
$$
 f_{\mu,\eta}(x)=C y^{a-1}(1+(y/s)^\gamma)^{-(p+q)},\qquad
 a=\gamma p,\quad b=\gamma q,\quad
 C=\frac{\gamma}{B(p,q)s^a}.
$$
Take the right limit at zero and density zero below support. The
threshold $\mu$ is free. Unless otherwise specified take $\gamma,p>0$
fixed and **at most one** of $s,q>0$ free. Write $\eta$ for this free
coefficient, omitting it when absent. Observations are iid at fixed
finite truth, subscript zero, with all holds at their true values.

| Family | Parameters | Possible free blocks in this theorem |
|---|---|---|
| [Feller–Pareto](../../../univariateML-cpp/include/cppunivariate/distributions/fpareto/README.md) | $(q,\gamma,p,s)$ in dossier order | $\mu$, $(\mu,q)$, $(\mu,s)$ |
| [Pareto IV](../../../univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md) | $p=1$, $(q,\gamma,s)$ | $\mu$, $(\mu,q)$, $(\mu,s)$ |
| [Pareto III](../../../univariateML-cpp/include/cppunivariate/distributions/pareto3/README.md) | $p=q=1$, $(\gamma,s)$ | $\mu$, $(\mu,s)$ |

Of the 28 free-threshold masks in these three families, the eight
above have finite global fits eventually for each of the four
strata $a=1$, $1<a<2$, $a=2$, $a>2$. The other 20 masks allow
a spike or a simultaneous collapse at **every** truth. Together
with the eight remaining subunit cases this accounts for 32 finite
and 108 unbounded rows in the [map](coverage.csv).

For $a\ge1$ in the table an ordinary finite maximizer exists and is unique eventually
almost surely. Every maximizing selection is consistent. At $a=1$ the
conclusion uses the inclusive endpoint convention. Under strict support
this is a closure maximum. The following limits apply to any measurable
selection, defined arbitrarily on exceptional samples.

* **$a>2$.** Multiply the whole estimation error by $\sqrt n$. Its law
  tends to $N(0,I^{-1})$ for the Fisher information in the free block.
* **$a=2$.** The threshold error times $\sqrt{n\log n}$ tends to
  $N(0,2/C_0)$.
* **$1<a<2$.** The threshold error times $(nC_0/a)^{1/a}$ tends to
  $-Z$. For Poisson points $T_j$ of intensity $a t^{a-1}dt$ on the
  positive half-line, $Z$ is the unique zero on $z>-\min_j T_j$ of
  $$
   \lim_{M\to\infty}
   \left\{(a-1)\sum_{T_j<M}\frac1{T_j+z}-aM^{a-1}\right\}.
  $$
  Take $M$ through the positive integers. The sign converts a shift
  outward from the support to the reported
  lower endpoint.
* **$a=1$.** The threshold equals the sample minimum and
  $n(\hat\mu-\mu_0)$ tends to an exponential of rate $C_0$.

For $1\le a\le2$ the joint limit includes an independent
$N(0,I_{\eta\eta}^{-1})$ for $\sqrt n(\hat\eta-\eta_0)$ when present.
Here $I_{\eta\eta}$ is the variance of the coefficient score with
threshold fixed.

## Uniform exclusion of distant fits

Put $Y_i=X_i-\mu_0$. Almost surely the minimum of these excesses
tends to zero, and the mean log likelihood at truth tends to a finite
value by the power bounds on the density at both ends. The following
bounds apply simultaneously to all positive likelihood trials. In
particular $\mu\le X_{(1)}$. All constants denoted by $K$ may change
between bounds.

* With $q$ fixed, $f\le K/s$ since $a\ge1$, excluding large $s$.
  For small $s$, choose $\delta>0$ so a fraction greater than
  $\rho>1/(1+b)$ of the data have $Y_i>2\delta$ eventually, by
  the strong law. These trials have $X_i-\mu>\delta$ on this
  fraction and hence $f\le K_\delta s^b$ there. On the rest use
  $K/s$. The upper bound on the mean log likelihood is
  $K_\delta+(\rho b-(1-\rho))\log s$, tending to $-\infty$.
* With $s$ fixed and $q$ free, the factor
  $y^{a-1}(1+(y/s)^\gamma)^{-p}$ is bounded. The reciprocal beta
  factor is $O(q)$ at zero and $O(q^p)$ at infinity by the gamma
  ratio. A fixed positive fraction with $X_i-\mu>\delta$ adds
  at least a fixed positive multiple of $q$ to the average negative
  log likelihood beyond the normalization bound. This excludes
  both ends of the $q$ range.
* With $s,q$ in positive compact intervals, the density vanishes
  uniformly at infinity by the tail powers, excluding $\mu\to-\infty$.

Consequently a deterministic compact box inside the parameter domain
contains every fit reaching even the true mean log likelihood minus one
eventually almost surely. The box can be enlarged to contain truth in
its interior. The log density extended by $-\infty$ is jointly upper
semicontinuous in observation and parameters and bounded above there.
This proves attainment. For any converging subsequence of competitive
parameters, the empirical distribution times the point mass at these
parameters converges weakly to the true law times the point mass at
their limit. Portmanteau bounds the limsup of the mean log likelihood
by the corresponding population value. Thus even $o(n)$ total log
loss from the supremum forces equality of laws at the limit by KL.
The support identifies $\mu$, the right tail power identifies $q$,
and $C$ then identifies $s$. This gives simultaneous consistency and
a strict eventual gap in mean log likelihood outside every fixed
neighborhood of truth. For measurability one can maximize the
continuous likelihood in the coordinates $X_{(1)}-\mu\ge0$ and
$\eta>0$ on increasing compact boxes, taking a measurable maximizer
on the first box attaining the countable supremum when one exists.

## A local selection lemma allowing infinite curvature

Suppose the feasible open part of a fixed ball at truth is convex for
each sample, the log density is twice continuously differentiable on
each observation's open feasible set there, and truth is strictly
feasible almost surely. Suppose every unit directional Hessian is
bounded above on this set by a common integrable envelope. If its
expectation at truth is strictly negative for every unit direction,
allowing $-\infty$, then on a smaller deterministic ball the empirical
mean Hessian is bounded above by $-c\,\mathrm{Id}$ for some $c>0$
eventually almost surely throughout the feasible open part.

Indeed for a fixed unit direction, take the supremum over nearby unit
directions and feasible parameters near truth. As both radii decrease
to zero these suprema decrease almost surely to the directional
Hessian at truth by continuity. They are measurable by countable
dense subsets of the open sets. Subtract from the envelope and use
monotone convergence. For small enough radii the supremum has negative
mean, even after truncating from below at a sufficiently negative
constant. Cover the unit sphere by finitely many such neighborhoods,
take the smallest parameter radius and apply the strong law to the
truncated suprema. This proves the assertion. In particular, if all
maximizers eventually lie in this open feasible part, strict concavity
identifies them with any local maximum there.

### Application for $a>1$

The feasible open part is cut out by $\mu<X_{(1)}$ and positivity.
At contact the likelihood vanishes. Uniformly near the true parameters,
as $y=x-\mu\downarrow0$, the Hessian $H$ of the log density satisfies
$$
 H_{\mu\mu}=-(a-1)y^{-2}+O(y^{\gamma-2}),\qquad
 H_{\mu\eta}=O(y^{\gamma-1}),\qquad H_{\eta\eta}=O(1).
$$
Indeed the only singular logarithm is $(a-1)\log y$ with fixed
coefficient. Differentiating the remaining log factor in $y$ brings
down $\gamma y^{\gamma-1}/(s^\gamma+y^\gamma)$. On $y$ bounded away
from zero the Hessian is bounded even at infinity. At zero completing
the square against the negative first entry bounds the extra nuisance
curvature above by $O(y^{2\gamma})$. Thus a constant envelope suffices
for the upper directional bound.

If $1<a\le2$, every direction having a nonzero threshold component
has expectation $-\infty$ by the first term. In a pure nuisance
direction the expected Hessian is minus the strictly positive score
variance. For $a>2$ the full mean Hessian is minus the information.
These identities follow by integrating derivatives of the density.
For nuisance derivatives the tails are bounded by a fixed integrable
power times at most two logarithms and the support is fixed.
For threshold derivatives the boundary terms $f,f'$ vanish at both
ends when $a>2$, as does the mixed derivative's boundary term
$\partial_\eta f$. The threshold score has a pole of order one at
zero while the nuisance score stays bounded there and is nonconstant
in $y$ (a log factor for $q$, a multiple of $y^\gamma/(s^\gamma+y^\gamma)$
plus a constant for $s$). This gives the required strictness. The
lemma proves eventual uniqueness.

### Transfer of the limit laws

Use the existing local theorems on the **same observations**. For
$a>2$, maximize on a sufficiently small closed ball about truth.
The global solution agrees eventually with this compact solution by
consistency and uniqueness. Apply
[ParetoClanJoint.compact_slice_limit](../../lean/Asymptotics/Families/ParetoClanJointLimit.lean)
to $\log Y_i$ with zero slack and the injection of the free coordinates
into $(\mu,\gamma,p,q,s)$.

For $a=2$ use [ParetoClanCriticalFit](../../lean/Asymptotics/Families/ParetoClanCriticalFit.lean)
and for $1<a<2$ use [ParetoClanFractionalJoint](../../lean/Asymptotics/Families/ParetoClanFractionalJoint.lean).
In each case use the sample $Y_i$ and the injection of the free
nuisance coordinates into $(\gamma,p,q,s)$, including the empty
injection for threshold alone. The results named
**joint_fit_limit** and **feasible_fit_probability** give, with
probability tending to one, a feasible local maximum of the actual
log likelihood in outward shift and centered nuisance coordinates.
Those coordinates are an invertible affine change on the slice.
**reported_fit_limit** gives the displayed laws and hence consistency
of that selected local maximum. Its probability of being in the
strictly concave region with the global maximum tends to one.
They therefore coincide with probability tending to one. The Poisson
normalization uses the [edge scale](../../lean/Asymptotics/Edge/General.lean)
with CDF coefficient $C_0/a$ and the [compensated score](../../lean/Asymptotics/Endpoint/PowerBeta.lean).
The argument identifying the selected local fit with the global one
is written only.

## Unit edge with fixed exponent

For $a=1$ every density decreases strictly in the excess, so the
maximum occurs at the minimum. Put $m=\min_i Y_i$. Then
$nm\Rightarrow\mathrm{Exp}(C_0)$ since the lower CDF is $C_0 y+o(y)$.
For any free nuisance coefficient, the score at truth based on $Y_i-m$
differs in sum from that based on $Y_i$ by $O_P(1)$. Indeed, for
$Y_i>2m$ the difference per term is at most
$K m(1+Y_i^{\gamma-1}\mathbf 1_{Y_i\le1})$ by differentiation, with
integrable factor. For $Y_i\le2m$ the count is tight by $m=O_P(1/n)$
and the linear lower CDF, and the score is bounded near zero. The
nuisance Hessian extends continuously through contact and is uniformly
bounded on a compact neighborhood, with negative mean at truth.
Consequently its empirical mean near truth stays strictly negative
eventually almost surely and converges to $-I_{\eta\eta}$ along
consistent trials. This follows by dominated convergence and the
strong law applied to neighborhood suprema and infima, replacing
$Y_i-m$ by $(Y_i-m)_+$ when forming the bounds. This proves uniqueness
and yields the stated nuisance limit by the score equation.

For independence let $U$ be the ordinary nuisance score. For fixed
$t\ge0$ and real $u$, the characteristic function with the additional
indicator $nm>t$ is
$$
 \left(E[e^{iuU/\sqrt n}\mathbf1_{Y>t/n}]\right)^n
 \longrightarrow \exp(-u^2 I_{\eta\eta}/2-C_0t).
$$
The term removed from the ordinary characteristic function is
$C_0t/n+o(1/n)$ by boundedness at zero. This gives the joint limit.

## When the unrestricted likelihood is unbounded

For any nonempty finite sample, if a subunit $a$ is allowed, fix
such a value and move $\mu$ up to the minimum from below. Each
minimum factor diverges and the other factors tend to positive
values. This applies even at superunit truth if $\gamma$ or $p$ is
free. With $a<1$ fixed the likelihood increases toward contact.

There is a second escape even for fixed $a\ge1$ if both $q,s$ are
free. Take $s=e^{-j}$, $q=1/j$ and $\mu=X_{(1)}-s$.
Each minimum factor is of order $q/s$ and each other factor is of
order $q\,s^{\gamma q}$, hence of order $q$. Their product diverges.
This includes **fixed unit exponent with both nuisance coefficients
free**, in Pareto IV and Feller–Pareto. Conditional fits given an
extreme and the nearby branch laws at free unit exponent address
different estimators. None gives a finite global maximizer in either
unbounded case.

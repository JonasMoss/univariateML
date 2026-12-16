# Weak closure of beta transforms and two Weibull extensions

This is a classification of probability laws on the real line for
`beta`, `nsbeta`, `genbeta`, `kumar`, `expweibull` and `pgw`.
Every table adds to the ordinary finite-parameter laws. Take the union
of applicable rows. A free coordinate can also stay fixed. Every symbol
retained from the ordinary parameterization respects its held value,
and otherwise ranges freely in its stated domain. All scales, rates
and shapes are positive. Write $G_c$ for a unit-rate gamma of shape
$c$, $E$ for a unit exponential, $Z$ for a standard normal. Gamma
variables in ratios are independent.

The proof repeatedly uses two observations.

* If $T_n\Rightarrow T$ with a continuous nonconstant law, every tight
  nondegenerate limit of $m_n+s_nT_n$, $s_n>0$, comes from finite limits
  of the shifts and strictly positive finite limits of the multipliers
  along a subsequence. The same rule after exponentiation describes
  all limits other than point masses. Indeed when $s_n\to\infty$ the
  probability of **any** fixed-length interval tends uniformly to zero,
  by uniform convergence of distribution functions. After exponentiation
  the only possible tight limit then is zero almost surely. Bounded
  multipliers give the result directly, allowing $m_n\to-\infty$
  for collapse to zero. A positive point mass requires $s_n\to0$
  and $m_n$ converging to the log of that point.
* As $c\downarrow0$, $-c\log G_c\Rightarrow E$, by integrating the
  gamma density up to $e^{-x/c}$ for $x>0$. As $c\to\infty$,
  $(G_c-c)/\sqrt c\Rightarrow Z$ by the gamma moment generating
  function. We may take subsequences with every positive parameter
  and every displayed ratio converging in the extended half-line.
  In particular all exclusions below also apply to oscillating paths.

## Beta and nonstandard beta

Write $V=G_p/(G_p+G_q)$ and $X=L+wV$, $w=U-L>0$. The shapes
$p,q$ are `shape1`, `shape2`. Ordinary beta has $L=0,U=1$ held.

| Additional law | Required freedom |
|---|---|
| $(1-\rho)\delta_L+\rho\delta_U$, $0<\rho<1$ | Both shapes free |
| $L+sG_p$ | $U,q$ free |
| $U-sG_q$ | $L,p$ free |
| $m+sZ$, $m\in\mathbb R$ | All four free |

For point masses the following is exhaustive.

| Held endpoints | Possible point locations |
|---|---|
| Both | Either endpoint if at least one shape is free, also every interior point if both shapes are free |
| $L$ alone | $L$, also every $x>L$ if at least one shape is free |
| $U$ alone | $U$, also every $x<U$ if at least one shape is free |
| Neither | Every real number |

**Proof.** With finite positive limiting shapes use the affine rule on
$V$. With $p$ finite positive and $q\to\infty$, $qV\Rightarrow G_p$,
so use the same rule with multiplier $w/q$. Reflection exchanges the
roles. With $p,q\to\infty$ put $r=p/(p+q)$,
$h=\sqrt{pq/(p+q)^3}$. Then $(V-r)/h\Rightarrow Z$ by expanding the
numerator $q(G_p-p)-p(G_q-q)$ and using $(G_p+G_q)/(p+q)\to_p1$.
Both $r/h$ and $(1-r)/h$ diverge, hence both endpoints must diverge
for a nondegenerate normal limit.

If both shapes vanish with $p/(p+q)\to\rho\in(0,1)$ then $V$ tends
to a Bernoulli law, by its mean and $E[V(1-V)]\to0$. Two separated
clusters force bounded width for tightness. The remaining small-shape
case up to reflection is $p\to0$, $p/q\to0$. Here $V\to_p0$ and
$$
 p\log V+p\log(1+q)\Rightarrow -E .
$$
Indeed $p\log(G_q/(1+q))\to_p0$ in all three regimes for $q$,
and $\log(1+G_p/G_q)\to_p0$. Consequently $wV$ has vanishing
probability in every fixed bounded interval away from zero, uniformly
also for intervals of fixed length escaping to infinity. A diverging
negative $L$ cannot cancel it to yield tightness. With bounded $L$,
tightness forces $wV\to_p0$. This proves exhaustion.

For witnesses choose $w=sq$ for the gamma row, reflect for the next,
or $w=s/h$, $L=m-wr$ for the normal. With fixed endpoints vary one
shape to zero or infinity for endpoint collapse, or send both to
infinity at a prescribed proportion for interior collapse. Free
endpoints can coalesce or one can place the free endpoint at a target
and concentrate there by varying one shape. The four nondegenerate
types are separated by support and atomicity. The ordinary shapes
are identified by the two endpoint powers.

## Generalized beta

Use $X=bV^{1/a}$ with $(p,q,a,b)$ in the order `shape1`, `shape2`,
`shape3`, `scale`. The rules cover **all 15** nonempty free subsets,
including the power $a$ alone with $b,p,q$ held, absent from the
[pointwise map](../asymptotics-coverage/coverage.csv). Define
$P(s,\lambda)$ to be the law of $s\exp(-E/\lambda)$.

| Additional law or representation | Required freedom |
|---|---|
| $s G_p^{1/a}$, arbitrary $s$ | $q,b$ free |
| $b\exp(-G_q/\lambda)$, arbitrary $\lambda$ | $p,a$ free |
| $P(b,\lambda)$, arbitrary $\lambda$ even when $q\ne1$ is held | $p,a$ free |
| $P(s,\lambda)$ with $0<s<b$, arbitrary $\lambda$ | $p,q,a$ free |
| $\exp(m+sZ)$, $m\in\mathbb R$ | All four free |
| $\rho\delta_b+(1-\rho)P(b,\lambda)$, $0<\rho<1$, arbitrary $\lambda$ | $p,q,a$ free |
| $(1-\rho)\delta_0+\rho\delta_b$, $0<\rho<1$ | $q$ free and at least one of $p,a$ free |

The point $0$ is reachable for every nonempty free subset. Positive
point masses require at least one of $p,q,a$ free. Then $b$ itself
is reachable, hence every positive point if $b$ is free. With $b$
held, points strictly between zero and $b$ require and suffice that
$q$ and at least one of $p,a$ are free.

### Ordinary and diffuse limits

Set $t=1/a$, $m=\log b$. The exact log variable is
$$
 \log X=m-tD,\qquad D=-\log V=\log(1+G_q/G_p).
$$
Here are the continuous limits of $(D-u)/v$ used in the affine rule.

| Shape path | $u$ | $v$ | Limit |
|---|---:|---:|---|
| Both finite positive | $0$ | $1$ | $-\log V$ at limiting shapes |
| $p$ finite positive, $q\to\infty$ | $\log q$ | $1$ | $-\log G_p$ |
| $p\to\infty$, $q$ finite positive | $0$ | $1/p$ | $G_q$ |
| Both $\to\infty$ | $\log(1+q/p)$ | $\sqrt{q/[p(p+q)]}$ | $Z$ |
| $p\to0$, $p/q\to0$ | $\log(1+q)$ | $1/p$ | $E$ |

The gamma ratio gives the first three entries directly. For the
normal row apply the preceding beta CLT to $V/r$ and expand the log.
The last row follows from the small-shape proof above. Use shift
$m-tu$ and multiplier $tv$ with the negative of the limit variable.
For the normal row $u/v\to\infty$ (use $\log(1+x)\ge x/(1+x)$),
so positive finite dispersion forces $b\to\infty$ as well as $a\to0$.
For the last row nonzero finite dispersion requires $a p\to\lambda$.
At held $b$, a positive shift in the distance requires
$t\log(1+q)\to\log(b/s)>0$, hence $q\to\infty$.
These restrictions give exactly the first five rows of the law table.

To realize them respectively, take $b=s q^{1/a}$, or $a=\lambda/p$
with $p\to\infty$, or the same $a$ with $p\downarrow0$ at fixed
$q$. To move the power endpoint inward in this last construction use
$q=\exp(\log(b/s)/t)$. For the normal take $t=s/v$ and
$\log b=m_*+tu$ for the desired log location $m_*$.

### The two small-shape mechanisms

It remains to analyze $q\to0$ with $p/q$ bounded away from zero.
These cases can retain atoms, so affine classification with a single
continuous limiting shape would be insufficient.

First suppose $p\to0$ with $p/q\to r\in(0,\infty)$.
On a coupling with almost sure gamma log limits,
$$
 p\log(G_q/G_p)\to A=E_1-rE_2,\qquad pD\to A_+ ,
$$
where the exponentials are independent. The event $A<0$ has
probability $r/(1+r)$, and conditional on $A>0$, $A$ is exponential
of rate one. If $t/p$ has a finite positive limit $1/\lambda$ this
is exactly the mixture of a power and an endpoint atom. If $t/p\to0$
the distance tends to zero. In both cases tightness requires $b$
bounded. When $t/p\to\infty$, the distance $tD$ diverges on
$A>0$. On $A<0$,
$$
 p\log(tD) = p\log t + A + o(1).
$$
Taking $p\log t\to c\in[0,\infty]$ gives $tD\to0$ on $A<-c$
and $tD\to\infty$ on the rest, up to null sets.

Finally suppose $q\to0$, $q/p\to0$. Now
$q\log(G_p/p)\to_p0$, and $G_q/G_p\to_p0$
(the small-$p$ case follows by the gamma log limits).
Consequently
$$
 q\log(tD)-q\log(t/p)\Rightarrow -E .
$$
If $q\log(t/p)\to c$ the limiting probability of distance zero is
$P(E>c)$, the remaining probability going to infinite distance,
with the same interpretation for infinite $c$. For bounded $b$ these
two calculations leave only point masses or the two-point row.

For clarity, $m=\log b\to\infty$ cannot create another positive
component in the diverging-distance cases. A compact log observation
would require $tD\in[m-K,m+K]$. On $A>0$ in the comparable case
divide by $t/p\to\infty$, obtaining a shrinking interval against a
continuous conditional limit. On $A<0$ take $p$ times logs and subtract
$p\log t$, again with continuous conditional limit. In the last case
use $q$ times logs and subtract $q\log(t/p)$. Each probability tends
to zero, hence a tight limit can only be $\delta_0$.

For any $0<\rho<1$ use $r=\rho/(1-\rho)$ in the comparable case,
with $t=p/\lambda$ for the power mixture or $t$ fixed for the two
atoms. With $p$ held, take $t=p\exp(-\log(\rho)/q)$ as $q\to0$
for the two atoms. These paths also show why a held $a$ does not
preclude a two-point limit when both shapes vary.

### Point masses and intersections

For collapse to zero one may send $b,p$ or $a$ individually to zero,
or $q$ to infinity. For collapse to $b$ send $p$ or $a$ to infinity,
or $q$ to zero. If $b$ is held, a strictly interior point $x$ requires
$tD\to\log(b/x)>0$. In the continuous table this requires
$tv\to0$ and $tu\to\log(b/x)$, possible only with $q$ and at least
one of $p,a$ free. The small-shape cases give no additional point.
For witnesses use $p,q\to\infty$ with proportion $(x/b)^a$, or
$q\to\infty$ at fixed $p$ with $t=\log(b/x)/\log q$.

The finite-model density at the upper edge identifies $q$ and the
lower power identifies $ap$. For $q\ne1$ the remaining factor
$(1-(x/b)^a)^{q-1}$ then identifies $a$, by taking its ratio to
the value at zero. For $q=1$ the ordinary law is $P(b,ap)$ and
every allowed factorization represents it. The gamma-distance row
equals a power exactly at $q=1$. No other gamma-distance law equals
a finite generalized beta, since in log distance its exponential tail
has an extra nonzero polynomial power. The generalized gamma row has
an unbounded upper support with stretched exponential tail, distinct
from lognormal. Its tail and the lower power identify $a,s,p$.
The atomic parts distinguish the remaining rows.

## Kumaraswamy

Use the generalized beta result with $p=b_{\rm endpoint}=1$,
$q=$ Kumaraswamy `b` and power $a=$ `a`. With both shapes free the
additional laws are every point mass in $[0,1]$ and every two-point
mixture on $\{0,1\}$. With exactly one free shape only the two
individual point masses at zero and one are added. In particular
no continuous face arises from either of the two small-shape paths.

## Exponentiated Weibull and power generalized Weibull

Use $(A,B,C)$ for `scale`, `shape`, `exponent` in both families.
Write $H=\log(1+E)$. Their log quantile representations, in law, are
$$
 \log X=\log A+B^{-1}F_C,qquad
 F_C=\begin{cases}
 \log[-\log(1-e^{-E/C})] &\text{exponentiated Weibull},\\
 \log(\exp(H/C)-1)&\text{power generalized Weibull}.
 \end{cases}
$$
The first uses the uniform $e^{-E}$ in the inverse CDF, the second
sets cumulative hazard to $E$. The additional nonpoint laws are

| Family | Law | Required freedom |
|---|---|---|
| Exponentiated Weibull | $P(A,k)$, arbitrary $k$ | $B,C$ free |
| Exponentiated Weibull | $sE^{-1/k}$, arbitrary $s,k$ (inverse Weibull) | All three free |
| Power generalized Weibull | $A(1+E)^{1/k}$, arbitrary $k$ (conditional Weibull) | $B,C$ free |
| Power generalized Weibull | $s H^{1/B}$, arbitrary $s$ (power-transformed Gompertz) | $A,C$ free |

Here a scale that appears as $A$ must equal the held scale if supplied.
The last row keeps precisely the supplied shape if $B$ is held.

For both families $\delta_0$ is possible exactly when at least one
of $A,C$ is free. Positive point locations are as follows.

| Model | $A$ free | $A$ held |
|---|---|---|
| Exponentiated Weibull | All positive points if $B$ or $C$ free, otherwise none | None if $B$ held, only $A$ if just $B$ free, all $x\ge A$ if $B,C$ free |
| Power generalized Weibull | All positive points if $B$ free, otherwise none | None if $B$ held, only $A$ if just $B$ free, all $0<x\le A$ if $B,C$ free |

**Proof.** At finite positive $C$ the affine rule applies directly.
At either end use the following almost sure limits of $(F_C-u)/v$,
which follow by expansion of the two elementary quantiles at fixed
$0<E<\infty$.

| Family | End | $u$ | $v$ | Limit |
|---|---|---:|---:|---|
| Exponentiated Weibull | $C\downarrow0$ | $0$ | $1/C$ | $-E$ |
| Exponentiated Weibull | $C\to\infty$ | $\log\log C$ | $1/\log C$ | $-\log E$ |
| Power generalized Weibull | $C\downarrow0$ | $0$ | $1/C$ | $H$ |
| Power generalized Weibull | $C\to\infty$ | $-\log C$ | $1$ | $\log H$ |

Apply the affine rule with shift $\log A+u/B$ and multiplier $v/B$.
At zero exponent a nondegenerate limit needs $BC\to k$ and $A$
tending to the desired endpoint. At infinite exponent the exponentiated
Weibull needs $B\log C\to k$ with $A=s(\log C)^{-1/B}$ up to a
factor tending to one. The power generalized Weibull needs $B$ tending
to a finite positive number with $A=s C^{1/B}$ up to the same tolerance.
These prescriptions are witnesses. For positive collapse with $A$
free choose $v/B\to0$ and $A=x\exp(-u/B)$. With $A$ fixed and
$B\to\infty$ the shifts $u/B$ at infinite exponent can realize
any finite nonnegative value in the first family and any finite
nonpositive one in the second. The table gives all other restrictions
on positive collapse. For zero collapse send $A$ to zero or send $C$
to zero in the first model and infinity in the second. When only $B$
varies the fixed $F_C$ has positive probability on either side of
zero, excluding this collapse.

Each ordinary model is identifiable. For exponentiated Weibull the
upper tail identifies $B,A$ by $-\log P(X>x)\sim(x/A)^B$, then
the CDF identifies $C$. For power generalized Weibull the cumulative
hazard is asymptotic to $C(x/A)^B$ at zero and $(x/A)^{BC}$ at
infinity. The new laws have distinctive finite endpoints or tail
orders within each model. In particular the Gompertz cumulative hazard
$\exp((x/s)^B)-1$ grows faster than any power. At $C=1$ each
ordinary model reduces to a Weibull. In the exponentiated model this
is also immediate by its CDF. In the power generalized model the two
orders above coincide only at $C=1$.

## Comparison with the pointwise inventory

The [asymptotics map](../asymptotics-coverage/README.md) labels
candidate fitting regimes and their named truths. Its rows do not
enumerate this whole weak closure. The following comparison lists
types of laws, without treating two paths to one law as distinct truths.

* **Beta and Kumaraswamy** add no density-bearing faces. Their two-point
  and point limits are absent from the ordinary interior rows.
* **Nonstandard beta** adds shifted gamma and reflected shifted gamma
  under the two freedoms in the first table, and a normal when all
  coordinates vary. Neither these distributions nor the discrete
  limits have separate map rows. With one endpoint held and its
  opposite moving, the gamma face requires the **moving** endpoint's
  shape to be free. The spike argument in the
  [global beta proof](../asymptotics-coverage/beta.md#unbounded-likelihood)
  still applies almost surely at such a gamma truth, and to the all-free
  normal truth.
* **Generalized beta** at held $b$ has the named gamma-distance and
  shifted power cases in the map. At held $q\ne1$ and held $b$ with
  $p,a$ free, the same-endpoint power also occurs. The
  [held-shape proof](../evaluations/2026-12-13-genbeta-held.md)
  treats it separately. When $b$ varies, the tables add generalized
  gamma, lognormal, gamma distance and power cases without explicit
  face rows. The $q=1$ representations can already be finite truths.
  For free $b,q$ the endpoint spike settles global nonexistence under
  every positive continuous truth. For free $b,p,a$ and held $q>1$,
  the [two moving-endpoint proofs](beta-fits.md) give the
  gamma-distance and power laws.
  The [finite-truth localization proof](../asymptotics-coverage/beta.md)
  uses the strict gap from both faces and cannot settle their own truth
  cases. For held $q<1$ the spike remains. For held $q=1$ both faces
  are ordinary powers. Two-point and mixed laws are additional truths
  outside the density-only analysis. The missing power-only fit
  ($p,q,b$ held) adds no continuous boundary law. The [power-only proof](#generalized-beta-with-only-the-power-free) supplies the ordinary interior limit.
* **Exponentiated Weibull** has both nonpoint escape types mapped,
  including the held-scale power. **Power generalized Weibull** has
  both all-free limits mapped but lacks separate entries for the
  held-scale conditional Weibull and the held-shape Gompertz limit.
  The two [pointwise corollaries](#three-pointwise-corollaries) below cover these held cases. Both models also admit the point collapses above.

A weak limit alone gives no prescription for a likelihood at an atom,
or for comparing densities with a mixed law. The statements about
nonexistence above use the original unrestricted likelihood at samples
from the indicated continuous truths.

## Three pointwise corollaries

These written results supplement the map. They concern iid samples and
the exact mathematical fit under the indicated holds, with no claim
about a numerical procedure. Use any measurable maximizer, defined
arbitrarily if attainment fails. In the arguments using eventual
confinement, measurable selection follows by taking the first compact
box in a countable exhaustion on which the full supremum is attained
and selecting a compact maximizer there.

### Held scale at conditional Weibull truth

Hold the power generalized Weibull scale $A$ and fit $B,C$. At
$X=A(1+E)^{1/k_0}$ every observation has $z=\log(X/A)>0$ almost
surely. Put $k=BC$ and $l=\log(1+e^{-Bz})$. Relative to the sharp
conditional Weibull at the **same** $k$, the one-observation log
density difference is
$$
 (C-1)l-e^{kz}(e^{Cl}-1)\le -l<0 .
$$
As $B\to\infty$ at fixed $k$ it tends to zero. Thus the supremum
is never attained at finite coefficients, and the unique best law in
this closure is the conditional Weibull maximizing
$$
 n\log k+k\sum_i z_i-\sum_i(e^{kz_i}-1).
$$
This is strictly concave and tends to $-\infty$ at either end.
Every maximizing sequence must approach the unique maximizing $\hat k$
and have $B\to\infty$, by the strict per-observation bound. Moreover
$$
 \sqrt n(\hat k-k_0)\Rightarrow
 N\left(0,\left[k_0^{-2}+E_{k_0}(z^2e^{k_0z})\right]^{-1}\right).
$$
Indeed the score has zero mean and variance equal to the displayed
information by differentiation of the normalized density. Derivatives
on compact positive intervals are integrable since $e^{k_0 z}=1+E$.
The score law of large numbers at $k_0\pm\epsilon$ gives consistency
by strict monotonicity, then use its CLT and the local Hessian law of
large numbers.

### Held shape at power-transformed Gompertz truth

Hold $B$ and put $Y=X^B$, $r=C/A^B$, $t=1/C$. With $y>0$ define
$$
 H=\log(1+t r y)/t,\qquad H|_{t=0}=ry.
$$
The survival function is $\exp(1-e^H)$. The density on $Y$ is
$r\exp(H+1-e^H)/(1+t r y)$. The face $t=0$ is the Gompertz truth
at $r_0=s^{-B}$. Fit $r>0,t\ge0$, thereby including this face.

For global localization, the log-observation density equals
$$
 y f_{r,t}(y)=\frac{1-e^{-tH}}{t}\exp(H+1-e^H)
$$
with prefactor $H$ at zero. The density is bounded above by a
constant and also by $1/t$ for $t>0$, so competitive fits have bounded
$t$ eventually almost surely. Indeed the true expected log density
on the log scale is finite, since $Y=\log(1+E)/r_0$. At bounded
$t\le T$, the bounds
$\log(1+T r y)/T\le H\le r y$ imply that the density tends uniformly
to zero on a fixed compact interval of positive $y$ as $r\to0$
or $r\to\infty$. That interval can be chosen to have positive
limiting sample frequency. Hence all competitors lie eventually in a
compact parameter box, including $t=0$. This works on each fixed
finite positive sample as well. A finite maximum over the closure
exists and equals the open-model supremum by continuity. Uniform
convergence of the mean log likelihood on the box follows from
continuity and the integrable bound
$K(1+|\log Y|+Y+\exp(KY))$. Relative entropy identifies the truth,
since equality of $H$ as a function of $y$ identifies $r$ and $t$
by its first two derivatives at zero. Hence every maximizer converges
almost surely to $(r_0,0)$.

Write $I$ for the covariance of the score in $(r,t)$ at truth.
For $u=r_0Y$ this score is
$$
 \left(\frac{1+u(1-e^u)}{r_0},\;-u-\frac{u^2}{2}(1-e^u)\right).
$$
It is centered with positive definite covariance, and the expected
Hessian equals $-I$. Indeed the two scores are linearly independent
by the limit at $u=0$ and the second score is nonconstant. To justify
differentiation, use
$H=\int_0^{ry}(1+t v)^{-1}\,dv$.
All derivatives through order three of $H$ and $\log(1+t r y)$
are bounded by a polynomial in $y$ in a compact neighborhood with
$t\ge0$. The log-density derivatives thus have an integrable envelope
under truth by $H\le K y$. The density derivatives themselves through
order two are Lebesgue integrably dominated there. Indeed they are
bounded by a polynomial in $y$ times
$K\exp(3H-e^H)$, which at infinity decays faster than any reciprocal
power since $e^H\ge (1+T r_{\min}y)^{1/T}$. This also proves the
right derivative identities at $t=0$.

Let $S$ be centered Gaussian with covariance $I$ and
$J=I_{tt}-I_{tr}^2/I_{rr}>0$. Then the joint limit of
$\sqrt n(\hat r-r_0,\hat t)$ is
$$
 v=\max\{0,(S_t-I_{tr}S_r/I_{rr})/J\},\qquad
 (u_*,v)=((S_r-I_{rt}v)/I_{rr},v)
$$
in the indicated order $(u_*,v)$. The probability of exact face
selection tends to $1/2$. To see both assertions, the uniform Hessian
law and consistency give strict concavity on a small convex
neighborhood containing all global fits eventually almost surely.
The normalized score sum $S_n$ at truth converges to $S$ by the CLT.
A uniform negative Hessian bound of order $n$ and the linear score
bound $O_p(\sqrt n)$ give root-$n$ tightness. Taylor expansion on
bounded local windows gives $S_n^T h-h^T I h/2+o_p(1)$ uniformly
for $h_t\ge0$. Its maximizer is the displayed formula with $S_n$,
and positive definiteness bounds the quadratic loss below by a
positive multiple of squared displacement from that maximizer.
The actual maximizer therefore differs by $o_p(1)$ in local units.
For the exact decision maximize first on $t=0$. At that fit the
inward score divided by $\sqrt n$ is
$S_{n,t}-I_{tr}S_{n,r}/I_{rr}+o_p(1)$ by the same expansion of the
gradient. Its nonpositive sign is necessary and sufficient for
the global face choice on the localization event. Its limit is a
nondegenerate centered normal.

When $v>0$ on the limiting finite branch the corresponding limits
of $C/\sqrt n$ and $A/n^{1/(2B)}$ are $1/v$ and
$(r_0v)^{-1/B}$. On the face report the scale $r^{-1/B}$, with the
ordinary delta transform of $u_*$ conditional on face selection.
At a face win only a supremum is available in the open model.

### Generalized beta with only the power free

For fixed $p,q,b$ use $Y=\log(b/X)$. The density is
$a f(aY)$ with
$f(u)=e^{-pu}(1-e^{-u})^{q-1}/B(p,q)$ on $u>0$.
On the log observation scale the density is $u f(u)$, $u=aY$.
It is bounded and tends to zero at both ends, since it behaves as
$u^q/B(p,q)$ at zero and $u e^{-pu}/B(p,q)$ at infinity.
Thus a maximum exists for each positive sample in $Y$. The same
positive-frequency compact interval argument as above confines
all competitive fits to a compact positive interval eventually almost
surely. On this interval log density and its first three derivatives
in $\log a$ are dominated by $K(1+|\log Y|+Y)$, by smoothness of
$\log((1-e^{-u})/u)$ at zero and exponential tail bounds.
The population optimum is unique by the identifiable scale, so
all maximizers are strongly consistent. With $U=a_0Y$,
$$
 \sqrt n(\hat a-a_0)\Rightarrow N(0,a_0^2/I),\qquad
 I=E\left[\left(1-pU+(q-1)\frac{U}{e^U-1}\right)^2\right]>0 .
$$
The displayed score is nonconstant. Normalization differentiates
twice under the integral, using a multiple of $y^{q-1}$ near zero
and polynomial times exponential decay at infinity on compact
parameter intervals. Thus the score CLT and the uniform Hessian law
give the stated limit, including when $q=1$.

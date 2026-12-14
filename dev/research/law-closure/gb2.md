# Weak closure of the GB2 and shifted GB2 families

[Pointwise inventory](../asymptotics-coverage/coverage.csv) · [Standardized log gamma proof](../evaluations/2026-12-13-gb2-consistency.md#exact-compactification) · [Interior MLEs](../asymptotics-coverage/gb2.md)

For the nine families below every weak probability limit on the real line
is an ordinary member, a [finite-threshold limit](#finite-threshold-limits),
a [limit with threshold going to minus infinity](#threshold-going-to-minus-infinity)
or a [point mass](#point-masses). These lists give necessary and sufficient
conditions for reachability, including exact holds. Every nonconstant limit
is absolutely continuous. In particular there are no nontrivial mixtures
of an endpoint atom and a continuous law.

An example outside the pointwise map is Pareto III. With power $n$, scale
$n$ and threshold $-n$, the fitted family contains the laws of
$n(\exp(L/n)-1)$ for standard logistic $L$. They converge to the logistic
law even though each distribution is bounded below.

## Coordinates and holds

Let $G_p,G'_q$ be independent unit-rate gamma variables of shapes $p,q$.
The change of variable from their ratio to $X$ gives the dossier densities
in the common form
$$
 X=\mu+b(G_p/G'_q)^t,\qquad b,p,q,t>0.
$$
Here $b$ is always `scale`. A number in the table is fixed. Write $h_i$
for `shape` with suffix $i$ and $h$ for `shape` without a suffix.

| Dossier | $\mu$ | $p$ | $q$ | $t$ | Inventoried fitting masks |
|---|---|---|---|---|---:|
| gb2 | 0 | $h_3$ | $h_1$ | $1/h_2$ | 7 |
| fpareto | `min` | $h_3$ | $h_1$ | $1/h_2$ | 21 |
| burr | 0 | 1 | $h_1$ | $1/h_2$ | 7 |
| invburr | 0 | $h_1$ | 1 | $1/h_2$ | 7 |
| pareto3 | `min` | 1 | 1 | $1/h$ | 7 |
| pareto4 | `min` | 1 | $h_1$ | $1/h_2$ | 15 |
| betapr | 0 | $h_1$ | $h_2$ | 1 | 7 |
| paralogis | 0 | 1 | $h$ | $1/h$ | 3 |
| invparalogis | 0 | $h$ | 1 | $1/h$ | 3 |

In the first seven rows keep every held coordinate fixed at its specified
value. A shape can tend to zero or infinity only if free. Free positive
coordinates range independently. For the last two rows see
[tied shapes](#tied-shapes). The rules include every subset of holds, so
also all 15 GB2 and 31 Feller–Pareto nonempty free blocks, including the
8 and 10 respectively absent from the 77-mask inventory. An all-held
model is a singleton.

## Reduction to three scales

Put $v=\psi_1$ (trigamma), $D=\sqrt{v(p)+v(q)}$,
$w=\sqrt{v(p)}/D$ and $u=\sqrt{1-w^2}$. Define
$$
 c=b\exp\{t(\psi(p)-\psi(q))\},\quad s=tD,\quad
 Z_r=(\log G_r-\psi(r))/\sqrt{v(r)},\quad W=wZ_p-uZ'_q .
$$
Thus $X=\mu+c\exp(sW)$. Pass to subsequences on which $p,q$ have
extended limits and $w$ has a limit. Use the same letters for limits in
descriptions of the resulting laws. By the
[log gamma argument](../evaluations/2026-12-13-gb2-consistency.md#exact-compactification),
$Z_0=1-E$, $E\sim\mathrm{Exp}(1)$, and $Z_\infty$ is standard normal.
Indeed $-r\log G_r$ tends to $E$ at zero, while the gamma CLT and delta
method apply at infinity. We use
$$
 \psi(r)=-1/r+O(1),\quad v(r)\sim r^{-2}\quad(r\downarrow0),
 \qquad
 \psi(r)=\log r+O(1/r),\quad v(r)\sim 1/r\quad(r\to\infty).
$$
Independence gives convergence of $W$ to the indicated standardized
combination. The limiting weight is forced by these formulas except when
both shapes tend to zero or both to infinity. In either case every weight
is possible by varying their ratio. At two infinite shapes the law is
always normal. Each limit has a continuous strictly increasing quantile
on $(0,1)$, since its density is positive inside an interval.

Suppose the laws of $X_n$ converge weakly. Every fixed interior quantile
is bounded by tightness. Pass to a further subsequence with $s_n$ converging
in $[0,\infty]$. Write $z_n(r)$ for quantiles of $W_n$, which converge at
every $0<r<1$.

* If $s_n\to s\in(0,\infty)$, subtract two quantiles of $X_n$.
  Their bounded difference forces $c_n$ bounded, and then $\mu_n$
  bounded. Along a subsequence the limit is $\mu+c\exp(sW)$, possibly
  $c=0$.
* If $s_n\to\infty$, for $r<r'$ the ratio
  $\exp(s_n(z_n(r')-z_n(r)))$ diverges. The bounded difference of
  the corresponding quantiles forces $c_n\exp(s_nz_n(r))\to0$.
  This works for every $r<1$, so the excess converges in probability
  to zero and the only possible limit is a point at a finite threshold.
* If $s_n\to0$, subtract two quantiles again and use the first-order
  exponential expansion. Now $c_n s_n$ and $\mu_n+c_n$ are bounded.
  Taking subsequential limits $H\ge0$ and $m$ respectively gives
  $m+HW$, since $W_n$ is tight. If $H>0$, necessarily
  $c_n\to\infty$ and $\mu_n\to-\infty$.

Conversely each convergent set of coordinates in these cases produces
the asserted weak limit (in the second case require the excess to vanish).
This proves exhaustion and reduces reachability to scalar choices.

## Finite threshold limits

For the first seven families take $\mu$ fixed if held and arbitrary finite
otherwise. Add it to each excess below. $d>0$ is arbitrary except for
the indicated restrictions. In a row involving $G_r$ take $r$ positive
finite and respect its hold, and likewise respect a held $t$.
The ordinary family is always included.

| Additional excess law | Conditions | Restriction on $d$ |
|---|---|---|
| $d G_p^t$ | $q,b$ free | none |
| $d (G'_q)^{-t}$ | $p,b$ free | none |
| $d\exp(sN)$, $N$ standard normal, $s>0$ | $p,q,t$ free | none |
| $d\exp(-A E)$, power | $p,t$ free | if $b$ held, $d=b$ for held $q$, $0<d\le b$ for free $q$ |
| $d\exp(B E')$, Pareto | $q,t$ free | if $b$ held, $d=b$ for held $p$, $d\ge b$ for free $p$ |
| $d\exp(-A E+B E')$, double Pareto | $p,q,t$ free | if $b$ held, $d=b$ |

Here $A,B$ are arbitrary positive numbers, and $E,E'$ are independent
standard exponentials. Rows describe representations, so take the union
of laws and identify duplicates.

**Proof.** For nonconstant limits at finite threshold we need
$s_n\to s>0$ finite and $c_n\to c>0$ finite.

* Both shapes positive finite force a finite positive $t$ and $b$.
  With just $q\to\infty$ and $p$ positive finite we still need $t$
  positive finite. The effective scale $b q^{-t}$ must tend to $d$.
  Since $G'_q/q\to1$ in probability, taking $b=d q^t$ works. Interchange
  shapes and reverse the power for the other case.
* When both shapes diverge, $t\to\infty$ is required. For fixed $b$
  take $q=n$, $t=s\sqrt{n/2}$, $p=n\exp(\log(d/b)/t)$.
  Then $tD\to s$ and $c\to d$. This construction works also with free
  scale.
* When at least one shape tends to zero, $t\to0$. For a vanishing
  shape $p$ take $A=\lim t/p$ along a subsequence, and similarly
  $B=\lim t/q$ for $q$. Use zero for a nonvanishing shape. Both limits
  are finite, and $A^2+B^2=s^2$. The random terms in log excess from
  the vanishing shapes converge to $-A E$ and $B E'$ respectively.
  Finite positive shapes contribute zero. A diverging $q$ contributes
  $-t\log q+o_P(1)$ and a diverging $p$ contributes $t\log p+o_P(1)$.
  This proves the scale restrictions. For sufficiency use $p=t/A$ or
  $q=t/B$ for each active term. Keep an inactive shape fixed for $d=b$,
  or use $q=(b/d)^{1/t}$ for $d<b$ on the power row and
  $p=(d/b)^{1/t}$ for $d>b$ on the Pareto row. With free $b$ simply
  set it to $d$ and keep any inactive shape fixed.

At a free threshold a Pareto limit has a possible interior alias.
For excess $d\exp(BE')$ the actual lower endpoint is $\mu+d$.
At that threshold it equals the ordinary $p=1,t=1,q=1/B,b=d$
model if the holds permit. To see necessity, match its finite positive
density at contact and finite nonzero right derivative. The ordinary
density in distance $x$ from contact is proportional to
$x^{p/t-1}(1+(x/b)^{1/t})^{-p-q}$, forcing $p/t=1$, then $1/t=1$.
The tail index and scale fix $q,b$. A held threshold cannot make this
translation.

## Threshold going to minus infinity

This section requires free `min`. Every resulting nonconstant law is
$m+HW$, $m\in\mathbb R$, $H>0$, with $W$ from the standardized shape
graph above. The following are all choices.

| Scale | Reciprocal power | Permitted limiting shapes, respecting holds |
|---|---|---|
| free | free | entire shape graph |
| held | free | $p\to\infty$, any $q$ |
| either | held | $p,q\to\infty$ |

In particular, with both scale and reciprocal power free one gets affine
copies of the log of the ordinary GB2 excess, log gamma and its reflection,
normal, asymmetric Laplace, and exponential in either direction, subject
to the shape holds. With $p=1$ and $q=1$ the log ratio is logistic.

**Proof.** Necessarily $s\to0$ and $cs\to H$. With free $b,t$ take any
shape path and set $t=1/(nD)$ and $b=(H/s)\exp(-t(\psi(p)-\psi(q)))$.
A fixed $t$ forces both shapes to infinity. With held $b$, divergence of
$c$ forces $p\to\infty$. Indeed $t/ q\to0$ if $q\to0$ and $t\to0$ if
$p$ stays bounded, so no unbounded positive contribution to $\log c$
is possible with bounded $p$.

For $p,q\to\infty$ take a fixed admissible $t$, any admissible $b$,
$q=n$ and $p=q(H\sqrt q/(bt))^{1/t}$. Then $s\sim t/\sqrt q$ and
$cs\to H$. For $q$ tending to a finite value, possibly zero, and $b$
held, take $t\downarrow0$ with $t\sqrt{v(q)}\to0$, and use
$$
 p=\exp\!\left(\psi(q)+\frac1t\log\frac{H}{b t\sqrt{v(q)}}\right).
$$
Then $p\to\infty$, $D\sim\sqrt{v(q)}$ and again $cs\to H$. Set
$\mu=m-c$ throughout. These choices realize all the listed laws.

## Point masses

For the first seven rows, when $\mu$ is free, every real point is reachable
if at least one other coordinate is free. With only $\mu$ free no point
mass is reachable, since the quantile differences are constant and positive.

For fixed $\mu$ use the following complete test.

* A point at $\mu$ is possible exactly when at least one of $b,p,q$
  is free.
* A point at $\mu+d$, $d>0$, requires either free $t$ or **both** shapes
  $p,q$ free. Subject to that requirement any $d>0$ works when $b$ is free
  or both shapes are free. With held $b$ and just $p$ free among the two
  shapes, take $d\ge b$. With just $q$ free take $d\le b$. With both
  shapes held take $d=b$.

For zero excess, send $b\downarrow0$, $p\downarrow0$ or $q\to\infty$
separately. With just $t$ variable, the event $G_p>G'_q$ has fixed positive
probability and then the excess exceeds $b$. Positive constant excess
requires $s\to0$ and $c\to d$. For fixed $t$ this requires both shapes
diverging, and any $p/q\to(d/b)^{1/t}$ works. For free $t$ take
$t\downarrow0$ and fixed shapes for $d=b$. With one shape held, $t\to0$
is necessary. A shape tending to zero has negligible contribution since
$tD\to0$, so the only possible nonzero changes to log scale come from
diverging shapes with the stated signs. Taking $p=(d/b)^{1/t}$ for
$d>b$ or $q=(b/d)^{1/t}$ for $d<b$ suffices. The free-threshold assertion
now follows by translating a collapse.

## Tied shapes

For the two paralogistic laws the only nonconstant limits are ordinary
members obeying the holds. With free scale the origin is reachable, and
with free shape all positive points are reachable if scale is free,
or only $b$ if held. At held scale the origin is additionally reachable
for inverse paralogistic with free shape only.

Indeed as $h\to\infty$ one has $s\to0$ and $c/b\to1$ in either family.
As $h\downarrow0$ one has $s\to\infty$. At fixed scale $h^2\log(X/b)$
converges to $E$ for paralogistic and $-E$ for inverse paralogistic,
giving divergence and collapse respectively. Allowing scale to vary
cannot produce a nonconstant limit at either end by the quantile argument.
For positive finite limiting shape the only possible collapse uses
$b\downarrow0$.

## Comparison with the pointwise map

The count here concerns additional **nonconstant** laws or representations
in inventoried masks. It counts a mask once even if it admits many new
laws. Point masses are separate. The [18 masks outside the atlas](extra-gb2.md)
have their own global proofs, including [held scale](extra-gb2-scale.md).
For unrestricted masks no global finite MLE may exist even at ordinary
truth. Law reachability alone makes no assertion about that decision.

* **GB2 and Feller–Pareto with fixed threshold.** In each family the two
  masks holding just $q$ or just $p$ among the four coefficients need
  expansion. Holding $q$ gives inverse transformed gamma for arbitrary
  held $q$ (inverse Weibull at one), and also power. Holding $p$ gives
  transformed gamma for arbitrary held $p$ (Weibull at one), and also
  Pareto. Other fixed-threshold masks in these two inventories have no
  further nonconstant types.
* **Free threshold.** These masks have no separate law-face entries in
  the map. Let a letter stand for freedom of that coordinate. Additional
  finite-threshold representations occur exactly for
  $(b\lor t)\land(p\lor q)$. Additional affine representations occur
  exactly for $(t\land(b\lor p))\lor(p\land q)$. Applying these formulas
  to the held masks gives the counts below.
* **Other masks.** Beta prime, Burr, inverse Burr, the two tied-shape
  families and fixed-threshold Pareto III and IV need no additional
  nonconstant law types relative to the listed faces. The two shifted
  Pareto entries with `min+scale` held in Pareto IV describe one law
  family.

| Free-threshold family | Masks | Additional finite-threshold | Affine | Union |
|---|---:|---:|---:|---:|
| Feller–Pareto | 16 | 9 | 8 | 11 |
| Pareto III | 4 | 0 | 1 | 1 |
| Pareto IV | 8 | 3 | 2 | 4 |

Thus 20 existing masks have additional nonconstant cases, four with fixed
threshold and sixteen with free threshold. This classifies weak limits.
In all sixteen free-threshold cases the
[unboundedness proof](../asymptotics-coverage/pareto.md#when-the-unrestricted-likelihood-is-unbounded)
applies to every nonempty sample. Indeed either $p$ or $t$ is free,
allowing $p/t<1$, or both scale and $q$ are free, allowing their
joint collapse. The [fixed-threshold fit theorem](gb2-fits.md)
gives the estimator laws and exact selection in the other four
cases by reflection on the log scale.

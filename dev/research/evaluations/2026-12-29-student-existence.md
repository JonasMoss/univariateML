# Deciding Student attainment from the sample

29 December 2026 · [#134](https://github.com/JonasMoss/univariateML/issues/134) ·
[Location-scale Student](../../../univariateML-cpp/include/cppunivariate/distributions/lst/README.md)

For `lst` with all three coefficients free, including $\nu=1$, a finite
maximum can lose to the fitted normal as $\nu\to\infty$. Here is a
sufficient test in each direction. The new part is an upper bound for
**every** location, scale and finite shape using pairwise distances. It
applies to asymmetric samples. Computing it requires no likelihood fit,
score root or special function. The tests concern existence. They give
no coefficient estimates or uniqueness claim.

## The two tests

Let $n$ be the sample size, $k$ the largest multiplicity and $z_i$ the
ordered observations standardized to mean zero and mean square one.
Assume $2k<n$. This excludes constants and ensures that the normal is
the only competing limit. By the
[attainment criterion](2026-11-27-tfree-atlas-math-report.md#lst-held-all-free),
a finite point reaching the optimized normal value suffices, including
equality. If $2k>n$ the likelihood is unbounded. At $2k=n$ retain the
[critical collapse comparison](2026-11-27-checkable-math-report.md#lst-held-all-free).
These tests use the ordinary scale and the restriction $\nu\ge1$.
The standard-deviation parametrization `std` has a different boundary.

**Finite fit.** If $m_4=n^{-1}\sum z_i^4>3$, a maximum exists.
The derivative of the mean log likelihood at the fitted normal, moving
inward in $x=1/\nu$, is $(m_4-3)/4$. Even keeping both nuisance
parameters there gives a strict improvement for small positive $x$.
See the [normal expansion](2026-11-04-t-cert-data/derivation.md#normal-seam-expansion-including-nuisance-refitting).
A negative derivative alone cannot decide the outcome.

**Normal escape.** Form two probability vectors on unordered pairs $i<j$,

$$
 p_{ij}=\frac{(z_j-z_i)^2}{n^2},\qquad
 b_{ij}\ \propto\ \big[(j-i)(n-j+i)\big]^2 .
$$

Use the normalization $\sum_{i<j} b_{ij}=1$. For a mixing fraction
$0\le l\le1$, put $q=(1-l)p+lb$ and
$D_l=\sum_{i<j}q_{ij}\log(q_{ij}/p_{ij})$.
Use zero for a zero numerator and infinity for positive mass on a zero
denominator. The specified $b$ therefore defers escape decisions with ties.
Write $v_i=z_i^2-1$, $g(y)=(1+y)\log(1+y)-y$ for $y>-1$, with
$g(-1)=1$. At $0<x<1$ define

$$
 y_i=-\frac{x(1-l)}{1-x}v_i,\qquad
 F_l(x)=\frac{D_l}{x}+\frac{1-x}{x^2}\overline{g(y_i)},\qquad
 B(x)=1-\frac{x}{6}-\frac{x^3}{20}.
$$

A bar means the sample average. Require $y_i\ge-1$ throughout.
At zero use only $l=0$ and $F_0(0)=(m_4-1)/2$.
At one use only $l=1$ and $F_1(1)=D_1$.

Partition $[0,1]$. For **each** interval find **one and the same** $l$
with $F_l<B$ at both endpoints and admissible $y_i$. Different intervals
may use different fractions. If every interval passes, the normal limit
strictly beats every finite Student fit. If neither test succeeds, keep
the full likelihood comparison. The choice of partition and fractions
affects how often this happens.

## Eliminating location and scale

Write $s>0$ for ordinary scale in standardized units, $a=s\sqrt\nu$ and
$m$ for location. Set
$$
 M=\frac1a\begin{pmatrix}1&-m\\-m&m^2+a^2\end{pmatrix},\qquad
 u_i=(z_i,1)^\top,\quad u_\infty=(1,0)^\top,\quad L_i=u_i^\top M u_i .
$$
Then $\det M=1$. Give each observation weight $r_i=(1+x)/n$ and
the additional index weight $r_\infty=1-x$. With
$c(\nu)=\log\Gamma((\nu+1)/2)-\log\Gamma(\nu/2)-\tfrac12\log\pi$,
the mean log likelihood is exactly
$$
 \ell=c(\nu)-\frac{1}{2x}\sum_i r_i\log L_i ,
$$
where this sum includes infinity. Indeed $L_i=((z_i-m)^2+a^2)/a$
and $L_\infty=1/a$.

For $A=\sum_i r_i u_i u_i^\top/L_i$ we have $\operatorname{tr}(MA)=2$.
The eigenvalues of $M^{1/2}AM^{1/2}$ are nonnegative, so their product
is at most one. Expanding the determinant by Cauchy–Binet gives
$$
 1\ge\det A=\sum_{i<j}
 \frac{r_i r_j\det(u_i,u_j)^2}{L_iL_j}.
$$
For any probability distribution $P$ on these pairs whose incident masses
are $r_i$, apply the weighted arithmetic-geometric mean inequality to the
positive-weight terms, dividing each by its weight. Thus
$$
 \sum_i r_i\log L_i\ \ge\
 \sum_{i<j} P_{ij}\log\frac{r_i r_j\det(u_i,u_j)^2}{P_{ij}} .
$$

The incident masses of $p$ are $(1+z_i^2)/n$ by standardization.
Those of $b$ equal $2/n$ by cyclic invariance of the weights. This also
explains why any other probability vector with those same incident masses
can replace $b$. Take
$$
 P_{ij}=x q_{ij}\quad(j\ne\infty),\qquad
 P_{i\infty}=(1-x)(1+y_i)/n .
$$
At $x=1,l=1$ use zero mass at infinity. These masses have exactly the
required sums and are nonnegative by the test. Since the squared
determinants are the squared spacings and one respectively, the lower
bound becomes
$$
 (1+x)\log(1+x)-x\log x-xD_l-(1-x)\overline{g(y_i)} .
$$
Here $\overline{y_i}=0$. With $\ell_N=-\tfrac12\log(2\pi e)$ and
$C=c(\nu)-\tfrac12\log\nu+\tfrac12\log(2\pi)$, substitution gives
$$
 \frac{2(\ell-\ell_N)}x \le F_l(x)-
 \frac{(1+x)\log(1+x)/x-1-2C}{x}.
$$
The [gamma ratio bound](2026-11-04-t-cert-data/derivation.md) gives
$2C\le-x/2+x^3/12$. The alternating series for
$(1+x)\log(1+x)/x-1$ is bounded below on $[0,1]$ by
$x/2-x^2/6+x^3/12-x^4/20$. Hence the subtracted term is at least $B(x)$.

## Why two endpoint checks suffice

Admissibility is the linear constraint $1-x[1+(1-l)v_i]\ge0$.
The integral remainder for $g$ gives
$$
 \frac{1-x}{x^2}g(y_i)=(1-l)^2 v_i^2
 \int_0^1 \frac{1-t}{1-x[1+t(1-l)v_i]}\,dt .
$$
For fixed $l$ each integrand is convex in $x$ wherever the denominator
is positive. Use the continuous limit when $y_i=-1$. The term $D_l/x$
is convex since relative entropy is nonnegative. The endpoint conventions
follow by limits, using $\overline{v_i^2}=m_4-1$ at zero. Thus $F_l-B$
is convex. A negative value at both ends bounds the entire interval
strictly below zero. Taking the union of the intervals proves strict loss
for all $0<x\le1$, including the Cauchy member.

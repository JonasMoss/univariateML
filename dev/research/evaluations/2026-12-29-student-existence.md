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

## Exact examples

The [rational checks](2026-12-29-student-existence-exact.py) use four
asymmetric or symmetric integer samples. For a positive rational $r$,
$\log r\le2(r-1)/(r+1)$ below one and
$\log r\le(r-1/r)/2$ above one, by differentiation. For a lower
bound use $j=\lfloor\log_2 r\rfloor$ from integer comparisons and
$\log r\ge\min(2j/3,3j/4)$ since $2/3\le\log 2\le3/4$.
All signs below can therefore be checked with fractions.

* On $(0,1,2,3,30)$ the fourth moment is $17215061/5359538>3$.
* On $(0,1,2,4)$ take four equal intervals and fractions
  $0,1/2,3/4,1$ in order. Even the rational upper bounds leave
  $B-F_l>1/50$ at every endpoint. Thus an asymmetric four-point
  sample escapes. The [earlier symmetry test](2026-11-27-checkable-math-report.md#symmetric-normal-escape)
  does not apply.
* On each of the following two samples $m_4<3$ and the rank weights
  give $D_1>47/60=B(1)$. The specified pair test must defer, regardless
  of partition. Their actual outcomes differ.

For $(-101,-99,-4,-3,-2,-1,1,2,3,4,99,101)$ a **finite maximum exists**.
Divide by 100 and take $(m,s,\nu)=(0,1/3,3)$ in those units.
The [exact comparison](2026-11-04-t-cert-data/exact.py) puts the total
gain over the fitted normal above $0.49$. Rescaling preserves that gain.

For $(-101,-100,100,102)$ the **normal wins**. To prove it separately,
use different balanced weights, $1/4$ for each pair crossing from the
lower two observations to the upper two and zero otherwise.
Use $l=0$ up to $x=1/4$ and $l=1$ from there to one. The rational
upper bounds leave margins above $9/10$ and $3/4$ respectively.
This second choice illustrates how the weights can affect coverage.
The experiment below uses only the fixed rank formula.

## How often the tests decide

On the [November pilot](2026-11-27-checkable-math-data/simulation.csv)
the earlier tests left 511 of 1,800 Student samples undecided.
Replaying the same draws preserved the 1,289 finite decisions and
classified 313 of the remaining samples as normal escapes. The undecided
fraction fell from 28.4% to 11.0%.

In the [C++ comparison](2026-12-29-student-existence-compare.py) at
`79d098b67` the full fitter certified normal escape on all 313 new decisions. Of the
1,289 finite decisions, it certified 1,197 finite fits and gave no
certified decision on 92. Existence alone leaves the maximizing
coefficients to be found. Among the 198 deferred samples the fitter
certified 181 normal limits and 17 finite fits. Thus all 1,510 cases
decided by both methods agreed. This comparison tests the implementation
on those draws and is separate from the proof. The
[subsequent fitter change](2026-12-29-student-cert.md) certified the
remaining 92 fits on the same draws.

A separate run used 1,000 fresh samples per cell, standard location and
scale, and a Gaussian control. The table reports the **percentage
undecided**, with all [counts](2026-12-29-student-existence.csv) saved.
The outcome concerns the realized sample. For instance, a sample from
a finite Student law can select the normal limit.

| Generating law | $n=10$ | $n=30$ | $n=100$ |
|---|---:|---:|---:|
| Cauchy | 14.0% | 0.4% | 0.0% |
| Student, 3 df | 22.0% | 7.0% | 0.5% |
| Student, 12 df | 24.7% | 14.6% | 16.5% |
| Normal | 24.2% | 16.5% | 24.2% |

Across this equally weighted design, 7,249 samples passed the finite
test, 3,105 passed the normal test and 1,646 remained undecided (13.7%).
The Monte Carlo standard error is at most 1.59 percentage points per
fresh cell. A zero observed fraction gives no universal guarantee.

## Reproduction and scope

The [simulation](2026-12-29-student-existence.py) uses the same grid for
the partition endpoints and the candidate mixing fractions,

$$
 \{0\}\ \cup\ \{2^{-j}:6\le j\le12\}\ \cup\ \{j/32:1\le j\le32\}.
$$

It requires a margin above $10^{-9}$ for $m_4-3$ or for both endpoint
slacks in each interval and requires $1+y_i>10^{-9}$ at interior grid
points. The simulations use binary64 arithmetic with these margins.
They measure the numerical implementation of the tests. Only the
examples above use exact arithmetic. Computing the pair divergences
once per fraction gives a cost of $O(Gn^2+G^2n)$ for $G$ grid points.
The sample-only tests run independently of the public solver.

Use Python 3 with NumPy and SciPy. The replay used NumPy 2.3.5 and
SciPy 1.17.0, seeds 42520261127 and 13420261229. The first command
checks the saved counts. Use `--write` to regenerate them. The last
command also needs a C++17 compiler and Boost headers and reuses the
[original pilot](2026-11-27-checkable-math-data/pilot.py) one draw at a time.

~~~sh
python3 dev/research/evaluations/2026-12-29-student-existence.py
python3 dev/research/evaluations/2026-12-29-student-existence-exact.py
python3 dev/research/evaluations/2026-12-29-student-existence-compare.py
~~~

# Public shape and scale from an asymmetric logistic rectangle

[Lean proof](../../../lean/UnivariateML/Family/AsymmetricLogisticPublic.lean) ·
[Executable checks](../../../validation/rounding/AsymmetricPublicChecks.lean) ·
[Rectangle checker](../../../lean/UnivariateML/Family/AsymmetricLogisticCheck.lean)

The free coefficients are **shape2 and scale**, in that order.
Write them as $k,s>0$. The table gives the two fixed shapes of
the transformed loss and the fixed threshold $m$. Each row uses
the corresponding dossier's interior log density.

| Model | $A$ | $B$ | $m$ |
|---|---|---|---|
| [GB2](../../../../univariateML-cpp/include/cppunivariate/distributions/gb2/README.md) | shape1 | shape3 | 0 |
| [F-Pareto](../../../../univariateML-cpp/include/cppunivariate/distributions/fpareto/README.md) | shape1 | shape3 | min |
| [Burr](../../../../univariateML-cpp/include/cppunivariate/distributions/burr/README.md) | shape1 | 1 | 0 |
| [Pareto IV](../../../../univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md) | shape1 | 1 | min |
| [Inverse Burr](../../../../univariateML-cpp/include/cppunivariate/distributions/invburr/README.md) | 1 | shape1 | 0 |

For $y=x-m>0$ put $t=k(\log y-\log s)$. Each log density equals

$$
\log k-[(A+B)\log(1+e^t)-Bt]+C-\log y.
$$

Here $C$ is the negative log beta function for GB2 and F-Pareto
and the log of shape1 for the other models. For inverse Burr,
$\log(1+e^{-t})=\log(1+e^t)-t$ gives the reversed shapes.
The last two terms are independent of $k,s$. Thus location and
spread on the log data are $\log s,1/k$. The inverse change of
coordinates recovers both free coefficients of the unique maximizer
when the observations are nonconstant and both held shapes are positive.

`Public.certified` starts with binary64 observations and rational holds.
It checks exact excesses and their logarithm boxes, verifies the four
faces and encloses the exponential of the log-scale interval. Acceptance
proves nearest-even rounding of both coordinates of the same unique
public maximum. The executable examples use observations 1/2 and 2, or
3/2 and 3 with minimum 1. Shape1 is 2 and shape3, where present, is 1.
They also test changed holds and one-ulp changes to both words.

The checker requires strictly positive excesses. Endpoint observations
and constant samples need separate classifications. The proof assumes
rational holds supplied directly. U1 decodes those from the fixed words.

## Producing a rectangle

The [C++ proposal](../../../validation/rounding/certificates/asymmetric.hpp)
uses the log excesses centered at their midrange and divided by their
half-range. With these normalized observations $w_i$, write
$t_i=a+bw_i$ for intercept $a$ and positive slope $b$.
Set $p_i=(A e^{t_i}-B)/(1+e^{t_i})$ and $d_i=(A+B)e^{t_i}/(1+e^{t_i})^2$.
The negative log likelihood has gradient
$(\sum p_i,\sum w_i p_i-n/b)$ and Hessian

$$
\sum_i d_i
\begin{pmatrix}1&w_i\\w_i&w_i^2\end{pmatrix}
+\begin{pmatrix}0&0\\0&n/b^2\end{pmatrix}.
$$

Damped Newton steps keep $b$ positive and limit each change in $t_i$.
The producer converts the result to location $c=\log s$ and precision
$k$. To choose half-widths $\delta_c,\delta_k$ it uses the first-order
interval constraints

$$
\frac{\sum |t_i|d_i}{\sum d_i} <
\frac{k^2\delta_c}{\delta_k} <
\frac{n+\sum t_i^2d_i}{\sum (|p_i|+|t_i|d_i)}.
$$

The left inequality reserves room for precision uncertainty on the
vertical faces. The right reserves room for location uncertainty in
both factors of the spread score on the horizontal faces. This width
rule guides the search only. The producer checks the four actual score
signs with rational interval arithmetic. Lean independently verifies
the logarithms, exponentials, score bounds and both rounding cells.

### Splitting the vertical faces

All terms on a vertical face share one precision. When the first-order
width interval is empty for unequal shapes, bisect the precision range.
The half with the larger uncertainty now needs a first-order lower
bound of

$$
\frac{\sum_i |t_i|d_i+|\sum_i t_i d_i|}{2\sum_i d_i}.
$$

This is the larger of the positive and negative weighted contributions
divided by the total derivative. For example, the
[GB2 stress case](../../../validation/rounding/certificates/stress_six.md)
with held shapes 2 and 3 and observations 5.625, 6.5625 and 0.375 has
full-face lower bound 1.02013 and upper bound 1.01157. Bisection drops
the lower bound to about 0.71021.

Both halves use the same transmitted exponential boxes. Suppose the full
argument interval is $[a,b]$, the half-face interval is $[c,d]$ and
the exponential enclosure is $[L,U]$. For an argument in both intervals,
$e^v\ge 1+v$ implies the enclosure

$$
\left[L(1+\max(0,c-a)),\; U/(1+\max(0,b-d))\right].
$$

The checker uses these bounds to verify both location signs on each
closed half. Their union covers every admissible precision.

### Splitting the horizontal faces

Large ratios of held shapes can leave the width interval empty even
after vertical bisection. At fixed precision the spread score is

$$
S(c,k)=\sum_i (z_i-c)p_i-n/k,\qquad
\partial_c S=-\sum_i p_i-\sum_i t_i d_i.
$$

At the solution the first sum vanishes. Evaluating both factors of
each product independently loses this cancellation. For a nonzero
signed derivative sum, the producer can try the limiting upper bound

$$
\frac{n+\sum_i t_i^2d_i}{|\sum_i t_i d_i|}.
$$

This is a width heuristic. For each fixed precision endpoint the
producer checks the spread sign across the entire location interval.
If the interval test fails, it bisects the interval and checks both
closed halves, to depth six. Each part reuses the full-face exponential
witness with the same supporting-line bounds as above. Lean proves
that every location belongs to a passing part and bounds the spread
there. No split decisions are transmitted. See the
[held-shape campaign](../../../validation/rounding/certificates/stress_shapes.md).

### Pairing log boxes

For $A=B$ and equal counts at two levels, the width inequalities above
meet at a single ratio. Independent interval evaluation loses the shared
precision on the two vertical faces. We can remove the lower bound on
the width ratio by proving both location signs for every $k>0$.

Sort log boxes by lower endpoint and pair the list with its reverse.
For each pair require the entire sum interval to lie in $[2c_L,2c_U]$.
Then $k(z_i-c_L)\ge -k(z_j-c_L)$ for the true log excesses.
Since $\psi_{A,A}$ is odd and increasing, the two responses sum to
a nonnegative value. The upper face gives the reverse inequality.
Summing counts the score twice because both lists are permutations.
This argument allows repeats and odd sample sizes. It needs no exact
log equality. Lean's `paired_signs` proves these bounds. The producer
uses half the upper width ratio and still checks both spread signs.

For equal counts at $s/2$ and $2s$, the scale is $s$ and the spread
equation reduces to $At\tanh(t/2)=1$ with $t=k\log 2$. The
[regression cases](../../../validation/rounding/certificates/check_six.py)
use 90-digit decimal bisection on $[0,4]$ for $A=1,2$ as an independent
word check. Lean verifies the actual certificates.

### Near-constant and wide data

An error $\delta$ in a log box moves the standardized argument by
$k\delta$. With adjacent observations near one, $k$ is of order
$10^{16}$. Even a log error of $10^{-29}$ can then obscure a score
sign. For $k>10^8$, $k<10^{-7}$ or a fitted $|t_i|>10$, the producer
switches from 30 to 48 decimal places.
The same grid applies to moderately wide inputs, subject to the
range reduction below. Without binary reduction Lean uses 48 Taylor terms
and reduction factor 64, including for the final scale. This matters
for inverse Burr, where the wide example has scale near $5.32\times10^{-15}$.

Two independent calculations supplied the regression words.

* For excesses $1,1,1+2^{-52}$, set $d=k\log(1+2^{-52})$ and
  $t(v)=\log((B+v)/(A-v))$. The location and spread scores require
  responses $-3/(2d)$ at each low observation and $3/d$ at the high one.
  Bisect $t(3/d)-t(-3/(2d))=d$ between $\max(3/A,3/(2B))$ and 100
  at 90 decimal digits. The log scale is $-t(-3/(2d))/k$.
* For $2^{-80},1,2^{80}$, solve the two public log-scale and precision
  scores with 90-digit arithmetic from $(33(A-B),0.04)$. For the two
  shifted controls, first round each shifted observation to binary64,
  then subtract the held minimum $-2^{-81}$ in high precision. With
  minimum $-1/4$ the smallest observation rounds to the threshold. The U1 checker proves
  `invalid` by comparing the original finite words as rationals. The
  fit requires a positive excess even when the density is defined at
  the endpoint.

These checks cover $(A,B)=(2,1)$ and $(1,2)$. Lean replay establishes
rounding independently of these numerical calculations. The producer
limits standardized face arguments to magnitudes below 16 (64 for
`asymfine`), and precision to
values below $10^{20}$. Newton iteration stops after 96 steps.
See the [wire format](../../../validation/rounding/certificates/FORMAT.md)
for encoding and the [replay instructions](../../../validation/rounding/certificates/README.md)
for verification. This research producer leaves installed fitters unchanged.

### Binary range reduction

For large log excesses, write $y=2^j u$. The existing
[log checker](../../../lean/UnivariateML/Generic/RationalExp.lean)
verifies the enclosure using $\log u+j\log 2$ with rational bounds on
$\log 2$. Each observation keeps its original log coordinates for
the score checks. No subtraction of binary64 threshold words is rounded
in the Lean verifier.

For the fitted log scale $c$, the producer chooses the binary exponent
$e$ of its scale proposal. Lean verifies an enclosure of
$\exp(c-e\log 2)$ then rescales both endpoints by the exact factor
$2^e$. The [proof](../../../lean/UnivariateML/Family/AsymmetricLogisticPublic.lean)
allows any integer exponent that passes the checks. The wire restricts
it to the finite binary64 range. C++ uses this route for log excesses
or log scales of magnitude at least 64 and for log scales above 40 in
magnitude when $k\le10^8$. At large exponents with $k>10^8$, the producer combines
binary reduction with the 48-place grid. Multiplication by $k$ amplifies
log enclosure errors even when the public scale is restored exactly.
In this mode Lean uses 48 series terms, with reduction factor 16 on
the score faces and 2 on the reduced scale.

The [regressions](../../../validation/rounding/certificates/check_six.py)
include $(2^{-1000},1,2^{1000})$ and a shifted version with minimum
$-2^{-1000}$. Independent 100-digit root solves start at
$(c,k)=(410(A-B),0.0024)$ for the corresponding two score equations.

### Scalar bracket for reciprocal excesses

For two excesses $1/2,2$ in that order write $h=k\log 2$.
The [score equations](../../../lean/UnivariateML/Family/AsymmetricPairScore.lean)
at the unique maximum force the responses at $t_\pm=\pm h-kc$
to be $\pm 1/h$. Hence $Ah>1$, $Bh>1$ and

$$
\frac{Ah-1}{Ah+1}\frac{Bh-1}{Bh+1}e^{2h}=1.
$$

Every factor is strictly increasing and positive on the stated
domain. The [bracket checker](../../../lean/UnivariateML/Family/AsymmetricPairBracket.lean)
bounds the root by clearing the denominators and comparing at two
rational endpoints. A lower endpoint at or below either singularity
needs no exponential. At the upper endpoint $u$, the checker can use
$e^{64}$ when the interval straddles 32, $e^{128}$ for $u\ge64$ and
$e^{256}$ for $u\ge128$ as lower bounds on $e^{2u}$. This avoids evaluating exponentials with enormous results.
For endpoints near zero the exact rational Taylor bounds retain small
differences from one. The separate 200-place grid for $h$ resolves
powers far below the previous absolute grid.

The [public checker](../../../lean/UnivariateML/Family/AsymmetricPair.lean)
encloses $k=h/\log 2$. For $A<B$ it uses
$t_-=\log((B-1/h)/(A+1/h))$ and $c=-\log 2-t_-/k$.
For $A>B$ it uses $t_+=\log((B+1/h)/(A-1/h))$ and
$c=\log 2-t_+/k$. This selects the response away from saturation.
Equal shapes force $c=0$. The scale check then uses the same exact
binary restoration as the wide rectangles. The
[held-shape campaign](../../../validation/rounding/certificates/stress_shapes.md)
reports replay and numerical comparisons for this particular pair.

### Arbitrary pairs and the overflow cut

For two distinct positive excesses, let $u<v$ be their ordered logs.
Set $d=(v-u)/2$ and $h=kd$. The two scores again imply opposite
responses of magnitude $1/h$. The scalar equation and its monotonicity
are independent of $u,v$. Only the map back to public parameters changes.
Lean checks $k=h/d$ and recovers the log scale as

$$
c=\begin{cases}
(u+v)/2 & A=B,\\
u-\log((B-1/h)/(A+1/h))/k & A<B,\\
v-\log((B+1/h)/(A-1/h))/k & A>B.
\end{cases}
$$

The [general checker](../../../lean/UnivariateML/Family/AsymmetricGeneralPair.lean)
tests both possible input orders. It checks the sorted log boxes against
the exact rational differences between observations and the threshold.
For adjacent levels the log gap can be small enough that a tiny change
in its enclosure moves the power across a rounding cut. The producer
therefore uses 60 decimal places for log endpoints. When the smaller
shape is at most $1/128$, the general proposal can use a relative upper
margin of $10^{-38}$ above the singular endpoint. The capped comparison
still has to prove the upper inequality.

For equal shapes, $s^2$ equals the exact product of the two excesses.
The `asymtie` checker compares this product with the square of a positive
cut owned by the proposed word. The same scalar witness certifies the
power. See the [midpoint classification](../../../research/transcendence/asymmetric-rounding.md)
for shifted examples of both parities and the separate general argument
using real Schanuel.

For gaps below $10^{-35}$ relative to the smaller excess, the
pair producer first tries `asymscaled`. The verifier computes a
[log range enclosure](../../../lean/UnivariateML/Family/AsymmetricScaledPair.lean)
from exact input differences. Equal shapes use squared scale cuts.
Unequal shapes use the [response zero](../../transcendence/asymmetric-rounding.md#unequal-shapes)
and the verified lower power bound to enclose scale. For larger
samples `asymreflect` combines the tail power probes with an involution
pairing equal products. Strict monotonicity of the location score makes
the common geometric center the unique scale at the fitted power.

The same enclosure of $c$ verifies scale boundaries without computing
$\exp(c)$. If $c\le -1075\log 2$, the positive scale rounds to +0,
including the midpoint by ties-to-even. If $c\ge1024\log 2$, the scale
exceeds the final finite rounding cut. This upper test is sufficient
and can miss values between the cut and $2^{1024}$. Both checks retain
the rounding proof for $k$.

For any nonconstant sample, the location score vanishes at the maximum.
Writing $p_i=\psi(k(z_i-c))$ gives, for every real $w$,

$$
1/k=\frac{1}{n}\sum_i (z_i-w)p_i.
$$

The [overflow proof](../../../lean/UnivariateML/Family/AsymmetricPairOverflow.lean)
checks exact excesses in $[2^{-1074},2^{1025}]$, hence $|z_i|\le2048$.
Use $w=\min_i z_i$ if $A\le B$ and $w=\max_i z_i$ otherwise. Since $-B<p_i<A$,
each summand is at most $4096\min(A,B)$. Write $m=\min(A,B)$, $K=2^{1024}$ and let $L,U$ be the smallest
and largest excesses. Thus $4096mK\le1$ suffices across the whole
range. If $U\le64L$ replace 4096 by 6 since $\log 64\le6$.
For narrow samples the sharper bound
$1/k\le m\log(U/L)\le m(U-L)/L$ is often useful.

An interior pivot can improve on all three range tests. Choose any
observed excess $p$ and subtract $\log p$ in the spread identity.
For $t\ge1$, the inequality $u\le\sinh u$ at $u=\log t$ gives
$\log t\le D(t)=(t-1/t)/2$. Using the upper shape on the right and
the lower shape on the left gives

$$
\frac{n}{k}\le
\sum_{x_i\ge p} A D(x_i/p)+\sum_{x_i<p} B D(p/x_i),
$$

where $x_i$ denotes an excess. The right side is rational. If it
is at most $n/K$, then $k\ge K$, strictly above the last finite
rounding cut. C++ tries the empirical $A/(A+B)$ quantile since it
minimizes the corresponding weighted absolute log distances. Lean
checks for a qualifying pivot directly. The test gives no scale
word. The [randomized tests](../../../validation/rounding/certificates/stress_random.md)
include subnormal shape pairs whose full log range is too wide
but which pass at an interior pivot.

### Two levels with multiplicities

Let $u<v$ be the log excesses with counts $m,n$ respectively.
Write $P=2n/(m+n)$ and $Q=2m/(m+n)$. For $h=k(v-u)/2$, eliminating
the location score from the spread score gives

$$
P\psi_{A,B}(k(v-c))=1/h,\qquad Q\psi_{A,B}(k(u-c))=-1/h.
$$

Multiplying a response by a positive number scales both of its shapes.
Write $a=PA$, $b=QB$, $d=PB$, $e=QA$. Subtract the two inverse log odds
to eliminate $c$. On $h>\max(1/a,1/b)$ the equation becomes

$$
\frac{ah-1}{eh+1}\frac{bh-1}{dh+1}\exp(2h)=1.
$$

Both fractions are positive and strictly increasing there. The
[bracket](../../../lean/UnivariateML/Family/AsymmetricPairBracket.lean)
therefore needs just two endpoint comparisons. The C++ bisection uses
the equivalent tanh equation and $ab=de$ to avoid subtracting two large
quadratic terms. For $a\le b$ use $t=\log((b-1/h)/(e+1/h))$ and
$c=u-t/k$. Otherwise use $t=\log((d+1/h)/(a-1/h))$ and $c=v-t/k$.

The [checker](../../../lean/UnivariateML/Family/AsymmetricLevels.lean)
derives both counts from the original sample. It proves uniqueness and
checks the power word along with the scale word or a scale boundary.
The scalar proof allows any positive multiplicities. The portable
format limits total sample size to 64. Insufficient precision near a
singular endpoint can still prevent a certificate.

### Profiling out location for general samples

The [profile checker](../../../lean/UnivariateML/Family/AsymmetricProfile.lean)
works for any number of distinct levels above one. Write $z_i$ for log
excess, $c$ for log scale, $k$ for power, and $r_i=\psi(k(z_i-c))$.
Use the location and spread scores

$$
L(c,k)=\sum_i r_i,\qquad S(c,k)=\sum_i ((z_i-c)r_i-1/k).
$$

For positive $k$, $L$ decreases strictly in $c$. At two proposed powers
$a,b$ enclose a zero of $L$ in a separate interval for each power.
Each response decreases with location, so the endpoint exponential
bounds give a response interval at the unknown zero. The checker
evaluates $S$ on that narrow interval. It requires a nonpositive
spread at $a$ and a nonnegative spread at $b$.

The key [score lemma](../../../lean/UnivariateML/Generic/ScoreBracket.lean)
is `spread_lt`. Along location zeros, $S$ increases strictly in $k$.
The proof sums products of argument and response differences. Both
location sums cancel, and the reciprocal term gives strictness.
Comparing each probe with the unique maximum therefore brackets its
power. No derivative of the implicit location is needed.

To recover location, let $[l,u]$ enclose the location zero at $a$.
For each observation the checker verifies, over $k\in[a,b]$,

$$
k(z_i-c_{\rm lo})\ge a(z_i-l),\qquad
k(z_i-c_{\rm hi})\le a(z_i-u).
$$

Monotonicity transfers the location signs to the fitted power. This
gives a public scale enclosure even when the endpoint location boxes
are disjoint. The final step checks a binary64 cell or a scale limit.
The existence and uniqueness proof still uses the original public
likelihood. C++ uses joint Newton to propose the powers and scalar
Newton to refine the two locations. Neither iteration is trusted.
See the [replay sweep](../../../validation/rounding/certificates/stress_profile.md).
The [extreme shape study](../../../validation/rounding/certificates/stress_extreme.md)
uses a separate numerical control centered at the response zero.
In 98 cases a fitted argument exceeds the original profile range.

### Extreme held shapes

The [pivoted proof](../../../lean/UnivariateML/Family/AsymmetricTailProfile.lean)
subtracts one observed log excess $z_j$ from every $z_i$ and from
$c$. Both scores are invariant. When observations coincide the
difference is exactly zero. This matters because the power can be
of order $10^{300}$, making even a tiny independent log enclosure
useless. Add $z_j$ back only after bracketing the fitted offset.

One can sometimes avoid adding the pivot log back entirely. Let $M$
be the exact pivot excess and $s$ the fitted scale. If $2nA<B$, balance
gives $\sum_i (A-\psi(t_i))=nA$. All terms are positive. If $s\ge M$,
the pivot alone contributes at least $(A+B)/2>nA$, a contradiction.
This [strict upper bound](../../../lean/UnivariateML/Family/AsymmetricMidpoint.lean)
uses only the location score. If the transported interval for
$\log s-\log M$ has lower endpoint $d$, then $M(1+d)\le s<M$
by the exponential tangent inequality. The [tail checker](../../../lean/UnivariateML/Family/AsymmetricTailProfile.lean)
can therefore verify a rounding cell whose upper midpoint equals $M$,
even if that midpoint belongs to the next word.

For $2nB<A$ reflect the location and the log excesses and interchange
the shapes. This negates the location score and gives $M<s$ in the
original coordinates. If $d$ now bounds $\log(s/M)$ from above and
$d<1$, then $M/s\ge1-d$. Thus the checker accepts the rounding cell
with cuts $l,r$ when $l\le M<r(1-d)$. Both inequalities place the
fitted value strictly inside the cell, independent of tie ownership.

For a nonpivot log difference the producer bounds its displacement
from the proposed value using both transmitted log intervals. Multiply
that radius by $k$ to obtain $u$. When $u\le 0.1$, the derivative of
the reduced exponential is at most $2\exp(u)<3$ throughout the interval.
The producer pads each exponential by at least $3u$ and only proposes
saturation when the whole argument interval clears its cutoff. Lean
checks the transmitted endpoints independently.

The [response bound](../../../lean/UnivariateML/Family/AsymmetricTail.lean)
uses monotonicity of $\psi(t)=A-(A+B)/(1+e^t)$. At $t\ge 2048\log 2$
the response lies in $[A-(A+B)/(1+2^{2048}),A]$. The corresponding
negative interval is $[-B,A-(A+B)/(1+2^{-2048})]$. If the argument reaches
$2304\log 2$ in absolute value the checker uses 2304 in place of 2048.
This matters when $B/A$ or $A/B$ approaches $2^{2024}$. The original
bound then leaves only about 24 bits relative to the smaller shape. For other arguments, verify a
reduced exponential and restore an integer power of two. Taking the
lower response at the right location endpoint and the upper response
at the left encloses each response at the location root. The previous
spread comparison and transport proof then apply unchanged.

For equal shapes, $\psi(t)=A\tanh(t/2)$. Let $m_j$ denote empirical
central moments of the logs and $u=2/(A m_2)$. The linear term gives
$c=\bar z$ and $k^2=u$. Inserting the cubic correction once suggests

$$
c=\bar z-u m_3/12,\qquad k=\sqrt{u}\,(1+u m_4/(24m_2)).
$$

These expressions only seed a rectangle. For relative power radius
$\epsilon$, linearizing the interval scores suggests a location radius
between $\epsilon D$ and $\epsilon m_2/D$, where $D$ is the mean absolute
deviation about the mean. C++ tries their midpoint at several precisions.
The [balanced checker](../../../lean/UnivariateML/Family/AsymmetricBalanced.lean)
uses rational exponential enclosures for the original scores. Computing
them directly preserves the difference from one even for tiny arguments.
Acceptance requires bounds that check all faces and both binary64 cells.
These are sufficient tests and can still fail on other samples.

### Small unequal shapes and the median gap

When the standardized arguments are large, responses below the pivot
approach $-B$ and those above approach $A$. Balance therefore selects
an empirical $A/(A+B)$ quantile. The producer compares $jB$ with
$(n-j)A$ to avoid forming a ratio that may round to one. When the split
falls strictly inside the mass at the pivot, those tied observations
can supply the remaining response. At an exact split the limiting
location equation is flat throughout a gap.

For equal shapes and an even sample, let $t_i=k(z_i-c)$ and let
$D(v)=2A/(1+e^v)$. A negative argument contributes $-A+D(-t_i)$,
and a positive one contributes $A-D(t_i)$. With equal counts the
constant terms cancel. Pick one negative argument $t_j=-v$. For
each positive argument $u$, find a rational lower bound $g$ on
$u-v$ with $g\ge0$. Since $v\ge0$,

$$
\frac{D(u)}{D(v)}\le\frac{1+e^v}{1+e^v e^g}
\le\frac{2}{1+e^g}\le\frac{2}{1+(1+g/4)^4}.
$$

The last step applies the tangent bound to $e^{g/4}$ four times.
When these rational bounds sum to at most one, the single correction
$D(v)$ covers all subtractions. All other observations assigned to
the negative side contribute at least $-A$. Negating the arguments
gives the opposite sign by oddness. The [Lean proof](../../../lean/UnivariateML/Family/AsymmetricGap.lean)
uses only argument boxes, so it never needs to evaluate the common
exponentially small factor. The usual location, spread, transport and
rounding checks still apply. For reflected data a separate pairing
test can establish the two location signs by monotonicity alone.

At an exact split with unequal shapes the same proof uses limiting
responses $-B$ and $A$, and $D(v)=(A+B)/(1+e^v)$. Negating the
arguments also exchanges the shapes since $\psi_{B,A}(-t)=-\psi_{A,B}(t)$.
Use a common upper bound $v$ for the absolute arguments of any
selected nonpositive terms. Each contributes at least $D(v)$ above
its limiting response, so the sum of rational bounds may now be as
large as the number of selected terms. This is essential when both
edges of a gap are repeated. All comparisons use the endpoints of
the transmitted boxes, including the exact rational shape balance.

### Unequal counts at a gap

Suppose the nearest observations on the left and right have counts
$L$ and $R$ and log excesses $l<r$. Balancing their leading corrections
$L e^{-k(c-l)}$ and $R e^{-k(r-c)}$ suggests

$$
c=\frac{l+r}{2}+\frac{\log(L/R)}{2k}.
$$

This approximation seeds the local boxes. For standardized half gaps
from 90 through 1600 the producer retains nearby observations by using
$L(k)=\sum_{z_i\le l}\exp(k(z_i-l))$ and
$R(k)=\sum_{z_i\ge r}\exp(k(r-z_i))$ in place of $L,R$.
It drops terms with exponents below −1600 and recomputes both sums
at each power endpoint. This approximation is only used for proposing
a location. The checker verifies both score signs. The
[randomized replay](../../../validation/rounding/certificates/stress_random.md)
includes a case where the edge counts alone lose hundreds of binary64
steps in the fitted scale.

The signed gap $g$ may
now be negative. When $v\ge100$ and $1/10\le|g|\le2$, use

$$
\frac{D(u)}{D(v)}\le(1+e^{-v})e^{-g}\le(1+10^{-26})e^{-g}.
$$

Indeed $e^v\ge2^{100}>10^{26}$. Lean bounds the final exponential
by halving the argument, using a 28-term rational series and squaring.
This includes the log count correction for a 3-to-1 split. Outside this window the original
polynomial bound still applies for nonnegative gaps. A negative gap
outside the window can therefore cause deferral. At a gap of one,
the new comparison also proves that one negative correction covers
two positive corrections, since $2(1+10^{-26})/e<1$.

### Two enormous unequal shapes

Write $d=\log(B/A)$, the exact response zero. The
[shifted checker](../../../lean/UnivariateML/Family/AsymmetricHuge.lean)
works in the location $y=c+d/k$ and uses
$\phi(t)=\psi_{A,B}(t+d)$. The arguments satisfy
$k(z_i-y)+d=k(z_i-c)$. The new spread score is the old one minus
$d/k$ times the location score. Consequently both equations still
vanish at the maximum, and strict monotonicity of the translated
response gives the same rectangle argument.

The derivative at zero is $S=AB/(A+B)$. For empirical log variance
$m_2$, C++ proposes $y=\bar z$ and $k=1/\sqrt{S m_2}$. These
linearized values only seed the search. On each face Lean encloses
$\exp(t)$ by rational bounds and multiplies by the exact rational
$B/A$ before applying the original response. It checks the log shift
separately and recovers $c=y-d/k$ by interval arithmetic. A tiny
power can make $|c|$ enormous even when the log observations are
ordinary. Comparing $c$ with binary64 log limits avoids computing
the scale in that regime.

### Refinement for intermediate shapes

When the linearized starting values need refinement, divide $\phi$
by $S$ and put $q=B/(A+B)$, $w=\operatorname{expm1}(t)$. The resulting
response is $w/(1+qw)$ with derivative $(1+w)/(1+qw)^2$. For
$u_i=z_i-\bar z$ write $t_i=b+k u_i$ with $b=k(\bar z-y)$. Solve
the two normalized equations in $b,k$,

$$
\sum_i \phi(t_i)/S=0,\qquad
\sum_i u_i\phi(t_i)/S=n/(Sk).
$$

The second equation uses the first to change the origin. Newton's
Jacobian is symmetric in these coordinates. Neither convergence nor
linearization enters the proof. Lean checks order-ten exponential
enclosures on the original rectangle faces after the shift, recovers
$c=y-d/k$, then verifies a scale rounding cell or a boundary. A
one-word change in a large hold can matter because $d$ is divided by
a very small power.

### Constant samples

For common positive excess $y$, choose scale $s=y$. Each log density
then equals $\log k$ plus a fixed constant. The
[typed checker](../../../lean/UnivariateML/Family/AsymmetricLogisticPublic.lean)
constructs a positive power exceeding any proposed log-likelihood bound
and proves `unbounded` on exact equality of the observations.

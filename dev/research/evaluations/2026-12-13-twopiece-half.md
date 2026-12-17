# Translated half-GED and half-Student fits

Written proof, 13 December 2026. This continues the
[half-family report](2026-12-06-asymp-half-report.md) and uses the
[global consistency and contact proof](2026-12-13-half-consistency.md).
The [Lean proof of the Poisson optimization](../asymptotics-coverage/written.md#confinement-and-the-poisson-winner)
covers existence, uniqueness and eventual equality on growing windows
in (2). The [sample bound and compact field limit](../asymptotics-coverage/written.md#from-arrivals-to-iid-samples)
handle the crossing penalties in (8) and the approximating field in (9).
The [held-shape estimator theorem](../asymptotics-coverage/written.md#global-fit-with-shape-held)
proves (3) in Lean in oriented units for SGED 7 and 8 and SSTD 20.
The proof includes measurable selection, attainment with probability
tending to one, exclusion of the opposite half and the indicator of
exact zero width. Conversion to public coefficients below is written.
With shape free, the [global estimator theorem](../asymptotics-coverage/written.md#global-fit-with-interior-shape)
proves (3) for the interior parts of SGED 26 and 27 and SSTD 58 and 59.
The join, width, hard indicator and first depth have the same limiting
joint law as with shape held. The [boundary theorem](../asymptotics-coverage/written.md#global-fit-at-the-shape-bound)
completes all four rows at GED shape one and Student df two. Exact
selection of the shape bound has limiting probability one half and is
asymptotically independent of the width decision. Student df two is a
closure fit.

The [held-mean and held-shape theorem](../asymptotics-coverage/written.md#global-fit-with-mean-and-shape-held)
covers SGED 14 and 15 and SSTD 33 in Lean. Both widths now have rate $n$.
The exact hard decision, join and narrow width retain the same joint
limiting law as with only shape held.
The [SD and shape theorem](../asymptotics-coverage/written.md#global-fit-with-sd-and-shape-held)
covers SGED 19 and 20 and SSTD 39. It sharpens (5) for the broad
width when its first derivative vanishes. The [single-moment theorem](../asymptotics-coverage/written.md#global-fit-with-one-moment-held)
covers SGED 2, 3, 5 and 6 and SSTD 11 and 16. With mean held,
Student df two is allowed. With SD held, every Student competitor
must have df above two. The [two-moment theorem](../asymptotics-coverage/written.md#global-fit-with-both-moments-held)
completes SGED 12 and 13 and SSTD 29, including the
[half-Laplace exception](../asymptotics-coverage/written.md#half-laplace-selection).
All 22 rows now have Lean estimator laws in oriented units.

**Main result.** The same two-variable Poisson optimization gives the
join and the disappearing width, regardless of which surviving
parameters must be estimated. The regular coordinates have an
independent Gaussian limit, projected onto a half-space if shape is
at its lower bound. There is one exception. For the half-Laplace
with both moments held and shape free, the join fits the extreme
observation exactly and the narrow side has **positive** width,
with probability tending to one.

## Scope

These are the fourteen [SGED](../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md)
and eight [SSTD](../../../univariateML-cpp/include/cppunivariate/distributions/sstd/README.md)
coverage rows at finite half-family shape. Entries are atlas limit
numbers. Paired numbers are right and left in that order. A single
Student row covers both orientations. Center the coordinates of the
last column at truth to obtain the regular parameter vector $\eta$.

| Held | SGED | SSTD | Regular parameters before centering |
|---|---|---|---|
| None | 26, 27 | 58, 59 | $\log b,\nu$ |
| Mean | 2, 3 | 11 | $\nu$ |
| SD | 5, 6 | 16 | $\nu$ |
| Shape | 7, 8 | 20 | $\log b$ |
| Mean and SD | 12, 13 | 29 | none |
| Mean and shape | 14, 15 | 33 | none |
| SD and shape | 19, 20 | 39 | none |

All holds are at truth. The fitted GED shape $\nu$ ranges from one
upwards if free, and can be any positive constant if held. Student
df exceeds two. We also include the limiting df two when both df
and reported SD are free. Infinite-shape truths and the rows holding
both moments **and** shape are outside this result. See the
[earlier report](2026-12-06-asymp-half-report.md) for those distinct
constraints.

### Coordinates

For the true endpoint $e$ and broad kernel scale $B>0$, transform
the data once to $X_i=s(X_i^{\rm orig}-e)/B$, with $s=1$ for a
right half and $s=-1$ for a left half. Use the join $d$ and left
and right kernel scales $a,b$ in these units. Thus the truth is
$(d,a,b,\nu)=(0,0,1,\nu_0)$. Use the losses
$$
 \phi_\nu(x)=x^\nu\quad\hbox{or}\quad
 \phi_\nu(x)=\frac{\nu+1}{2}\log(1+x^2/\nu),\qquad
 c_\nu^{-1}=\int_0^\infty e^{-\phi_\nu(x)}\,dx
$$
for GED and Student respectively. Write $c=c_{\nu_0}$. The true
$X_i$ are iid with density $c\exp(-\phi_{\nu_0}(x))$ on $x\ge0$.
Let $H,J$ be the first and second raw moments under the corresponding
unit half law at $\nu$ and put $g=J-H^2$. Explicitly,
$$
\begin{array}{c|cc}
 &H&J\\ \hline
 {\rm GED}&\Gamma(2/\nu)/\Gamma(1/\nu)&\Gamma(3/\nu)/\Gamma(1/\nu)\\
 {\rm Student}&
 \sqrt{\nu}\,\Gamma((\nu-1)/2)/(\sqrt\pi\,\Gamma(\nu/2))&
 \nu/(\nu-2)
\end{array}
$$
At Student df two the SD is infinite. In normalized units the
oriented mean and the SD are
$$
 m=d+H(b-a),\qquad S=\sqrt{g(b-a)^2+Jab}.                     \tag{1}
$$
The public coefficients are $\mu=e+s B m$, $\sigma=B S$ and
$\xi^{-2s}=a/b$, with the limiting skew interpreted in the extended
line. In particular $b$ is the ordinary Student scale on the occupied
side in these units.

Take the maximum in the closure with contact allowed as in the
[global result](2026-12-13-half-consistency.md#which-contacts-are-attainable).
A zero thin width requires $d\le X_{(1)}$. A half-family maximum need
not be attained with finite skew. We use exact likelihood comparisons
and make no assertion about a floating-point solver.

## The limiting experiment

Define the edge coordinates and marks by
$$
 D=nc d,\quad A=na,\qquad Y_{i,n}=nc X_{(i)} .
$$
Take $E_1,E_2,\ldots$ to be the ordered arrivals of a rate-one Poisson
process. For $A>0$ maximize
$$
 F(D,A)=D-A-\sum_{i\ge1}
    \phi_{\nu_0}\left(\frac{(D-E_i)_+}{c A}\right),\qquad D\in\mathbb R . \tag{2}
$$
Include $F(D,0)=D$ for $D\le E_1$ and $-\infty$ otherwise.
Only finitely many terms contribute at finite $D$. Write $(D_*,A_*)$
for the almost surely unique maximum point, $F_*$ for the value.
Both $A_*=0$ and $A_*>0$ have [positive probability](../asymptotics-coverage/written.md#both-width-decisions-have-positive-probability).
$(D_*-E_1,A_*,F_*-E_1)$ is independent of $E_1$.

For the regular coordinates form the unit-half log density
$$
 l(x;\theta)=-\log b+\log c_\nu-\phi_\nu(x/b),\qquad
 \theta=(\log b,\nu).
$$
Write $\theta_0=(0,\nu_0)$ and $\theta(d,a,\eta)$ for the local
solution of the holds and the table's coordinate choices. The
construction is given below. Put
$$
 P=\partial_\eta\theta(0,0,0),\quad
 W(x)=P^T\nabla_\theta l(x;\theta_0),\quad I=E[W(X)W(X)^T] .
$$
Thus the two unconstrained scores are
$-1+x\phi'_{\nu_0}(x)$ and
$\partial_\nu(\log c_\nu-\phi_\nu(x))|_{\nu_0}$. Use just the
indicated columns after imposing the holds. Let $\mathcal C$ be
the whole regular space except that a free regular shape at its
lower bound must have nonnegative increment. Independently of the
Poisson process draw $Z\sim N(0,I)$ and set
$$
 V=\arg\max_{v\in\mathcal C}\{v^T Z-v^TIv/2\}.
$$
This is the projection of $I^{-1}Z$ in the information metric. With
no regular coordinates use zero for this contribution.

**Theorem.** Except in the half-Laplace case with both moments held,
for any measurable global closed fit, jointly,
$$
 \begin{aligned}
 &(Y_{1,n},\widehat D,\widehat A,\sqrt n\,\widehat\eta,
       \mathbf1_{\{\widehat a=0\}},\ \ell_{\max}-\ell_{\rm true})\\
 &\qquad\Longrightarrow
 (E_1,D_*,A_*,V,\mathbf1_{\{A_*=0\}},\ F_*+V^T I V/2).
 \end{aligned}                                                \tag{3}
$$
Here $\ell$ is total log likelihood. In particular the physical join
error multiplied by $n$ has limit $sB D_*/c$, and
$\sqrt n\,\widehat\xi^{-s}\Rightarrow\sqrt{A_*}$. With probability
tending to one, every fit with zero thin width has its join exactly at
the first observation in this orientation. The strict gain above the
best matching half fit has limit $F_*-E_1$ on the positive-width
branch, and the probability of a tie between those components
tends to zero.

If a **regular** shape coordinate is at its lower bound, append
$\mathbf1_{\{\widehat\nu=\nu_0\}}\Rightarrow
 \mathbf1_{\{V_\nu=0\}}$ jointly. This event has limiting probability
one half and is independent of (2). Shape one is allowed for GED.
Student df two is itself an excluded end. Thus, up to events of
vanishing probability, finite attainment requires and suffices that
the thin width be positive and, at that Student corner, df exceed two.

**Exception.** For SGED with $\nu_0=1$ and both moments held,
with probability tending to one every closed maximizer has
$\widehat\nu=1$, $\widehat d=X_{(1)}$, $\widehat a>0$. Jointly
$$
 (Y_{1,n},\widehat D,\widehat A,n(\ell_{\max}-\ell_{\rm true}))
 \ \Longrightarrow\ (E_1,E_1,E_1,E_1^2).                     \tag{4}
$$
This case permits a finite fit. The first-order contrast alone has
an interval of maximizers. With probability tending to one the actual
maximizer is unique. The variance constraint at shape one gives
$\widehat b^2+\widehat a^2=1$, so jointly with (4),

$$
 n^2(\widehat b-1)\Rightarrow-E_1^2/2,\qquad
 \sqrt{n\widehat a/\widehat b}\Rightarrow\sqrt{E_1}.
$$

The [Lean proof](../../lean/Asymptotics/Families/EdgeBothLapWidth.lean)
retains the common arrival in all six coordinates. The
[interior conversion](../../lean/Asymptotics/Families/EdgeBothWidth.lean)
covers the broad width and skew ratio for the other truths with
both moments held.

### Conversion with held moments

The following prescription gives the remaining limits in the original
coefficients, including the order-$1/n$ terms when the regular block is empty.
In the local chart let $R(d,a,\eta)$ be any smooth vector of reported
quantities, for instance $(m,S,\nu,b)$ from (1), dropping $S$ at the
Student corner. Write $R_0=R(0,0,0)$. Jointly with (3),
$$
 \begin{aligned}
 \sqrt n(\widehat R-R_0)&\Rightarrow R_\eta V,\\
 n\{\widehat R-R(0,0,\widehat\eta)\}
     &\Rightarrow R_dD_*/c+R_aA_* .
 \end{aligned}                                                \tag{5}
$$
All derivatives are at truth. Use $D_*=A_*=E_1$ in (4). In particular
the second line applies directly to $\widehat R-R_0$ with no regular
parameters, or on selection of the sole regular coordinate at its
true bound. To evaluate the derivatives use
$$
 \delta m=\delta d+H(\delta b-\delta a)+H'\,\delta\nu,\qquad
 2\sqrt g\,\delta S=2g\,\delta b+(J-2g)\,\delta a+g'\,\delta\nu ,
$$
setting the differentials of held entries to zero. Multiply mean
errors by $sB$ and SD errors by $B$. At Student truth $\nu_0=2$,
$n^{-1/4}\widehat\sigma/B\Rightarrow\sqrt{2/V_\nu}$, with infinity
at zero. This follows directly from (1) and the df limit.

**Second order with SD and shape held.** For $q=J/g-2$ the exact
constraint is $b^2+qab+a^2=1$. Expanding its positive root near zero
gives, jointly with (3),
$$
n^2(\widehat b-1+q\widehat a/2)
  \Rightarrow \frac{(q/2)^2-1}{2}A_*^2 .
$$
The [gamma comparison](../../lean/Asymptotics/Families/EdgeSDRatio.lean)
shows that $q$ increases strictly with shape in both families. It
vanishes precisely at GED shape one and Student df four. At these
truths the broad width has a nonconstant $n^2$ limit after centering
at one. This calculation holds shape fixed. Equation (4) concerns
the different constraint with both moments held and shape free.

## Proof

### 1. Local coordinates

When neither moment is held take $b,\nu$ directly with any held shape
fixed. With only the mean held among the moments, solve
$b=a+(H_0-d)/H$ where subscript zero denotes truth. With only SD
held, solve (1) smoothly for $b$ since the derivative of $S^2$ in
$b$ is $2g_0>0$. In all three cases the regular coordinates in the
table are independent of $d,a$ and $P$ has full column rank.

With both moments held first eliminate $b$ by SD. At $a=0$ the
required join is $d=H_0-H\sqrt{g_0/g}$. Its shape derivative is
strictly negative. Indeed $H/\sqrt g$ increases with $H^2/J$, whose
logarithmic derivative is strictly positive for both families.
For GED, differentiating with respect to $r=1/\nu$ gives
$4\psi(2r)-\psi(r)-3\psi(3r)<0$, where $\psi$ is digamma. In its
partial fraction series the summands are
$-2kr/[(k+r)(k+2r)(k+3r)]$ for $k\ge0$.
For Student the derivative in $\nu$ is
$$
 \frac1{\nu-2}+\psi((\nu-1)/2)-\psi(\nu/2)>0.
$$
Indeed for $z=(\nu-1)/2>1/2$ the positive digamma difference
$\psi(z+1/2)-\psi(z)$ equals
$\int_0^\infty e^{-zu}/(1+e^{-u/2})\,du<1/(2z-1)$ by comparison
to $e^{-(z-1/2)u}/2$. This proves smooth local inversion for
$\theta(d,a)$ by the implicit function theorem, initially ignoring
the shape bound. For an interior shape all small $d$ and $a\ge0$
are available.

At the GED lower bound with both moments held, $H_0=g_0=1$ and
$J_0=2$. Writing the required join as $d=j(a,\nu)$ gives
$$
 j(a,1)=1+a-\sqrt{1-a^2},\qquad j_\nu(0,1)=-1/2 .              \tag{6}
$$
The derivative follows from the gamma ratios
$H'(1)=\gamma-2$, $g'(1)=2\gamma-5$, with Euler's constant
$\gamma$. The allowed region is $d\le j(a,1)$. This is exactly
the exception in (4).

### 2. Broad-side expansion and ordered depths

For fixed $x>0$ the unit half density is smooth in $\theta$.
On a small compact neighborhood the log density and its first three
parameter derivatives have an integrable envelope under truth.
For GED positive powers times up to three logarithms are bounded
near zero and grow at most polynomially at infinity. For Student
the log loss and its derivatives are bounded by
$C(1+\log(1+x))$, even across df two using the ordinary scale.
The corresponding density derivatives are dominated in Lebesgue
integration by multiplying these polynomial or logarithmic bounds
by the uniform stretched exponential or integrable Student tail.
Thus the scores have mean zero and finite covariance $I_0$ before
restriction, and the expected Hessian is $-I_0$. The scores are
linearly independent. For GED the shape score has an extra log factor
in the tail, and for Student the shape score diverges while the
scale score is bounded and nonconstant. Consequently $I_0$ and
every nonempty $I=P^TI_0P$ are positive definite.

Write $\mathcal B_n(d,\theta)=\sum_i l((X_i-d)_+;\theta)$ and
$Z_{0n}=n^{-1/2}\sum_i\nabla_\theta l(X_i;\theta_0)$.
For any shrinking neighborhood, uniformly there,
$$
 \begin{split}
 \mathcal B_n(0,\theta)-\mathcal B_n(0,\theta_0)
   &=\sqrt n\,Z_{0n}^T\delta-\tfrac n2\delta^T I_0\delta
     +o_p(n\|\delta\|^2),\qquad \delta=\theta-\theta_0,\\
 \mathcal B_n(d,\theta)-\mathcal B_n(0,\theta)&=n d(c+o_p(1)).
                                                               \tag{7}
 \end{split}
$$
The first line follows by Taylor expansion and the LLN. In the second
the per-observation quotient tends at every $x>0$ to
$\phi'_{\nu_0}(x)$, whose expectation is $c$ by integrating the
negative derivative of the true density. For free GED restrict
$\nu\ge1$ and use the polynomial derivative bound on the whole
clipped segment. This also works for held shape at least one and
for Student with bounded spatial derivative. At fixed GED $\nu<1$,
the absolute quotient is bounded by $C x^{\nu-1}$ even across the
join, since $1-(1-u)_+^\nu\le u$ for $u\ge0$. This is integrable.
Apply dominated convergence to the supremum of the absolute errors
on the shrinking sets, then Markov's inequality to the empirical
average. The same bounds give an $O_p(n|d|)$ change for the
$\theta$ gradient in the coordinates needed below. At held subunit
shape only the scale derivative is needed. For free GED the mixed
spatial and shape derivative near zero has an additional logarithm.
For the difference quotient on $[0,x]$ use the derivative bound
$C(1+|\log x|)$ on $[x/2,x]$ when $0<d<x/2$. For $d\ge x/2$
use the bound $C x(1+|\log x|)$ on the shape-dependent loss over
$[0,x]$ for small $x$. Negative shifts use the derivative on
$[x,x+|d|]$. These envelopes are again integrable.

Here are details of the joint probabilistic argument. Generate the
ordered sample using the true quantile function applied to
$T_i/T_{n+1}$, where $T_i$ are partial sums of independent standard
exponentials. The strong law and the positive endpoint density give
$Y_{i,n}\to T_i$ at fixed indices and $Y_{i,n}/i\to1$ along
$i\to\infty$, $i=o(n)$. The score $Z_{0n}$ has a Gaussian limit
independent of every fixed arrival prefix. To check this, use
disjoint bounded intervals of scaled depth. Each cell has
probability its length divided by $n$ plus $o(1/n)$, and on the
cells the single-observation score characteristic factor differs
from one by $O(n^{-1/2})$ since the scores are bounded near zero.
Thus the cross term is $o(1/n)$ before taking the $n$th power.
The resulting independent limiting counts and Gaussian identify the
joint limit of every ordered prefix and score.

For precision, the following subsequence argument allows pathwise
bounds at random indices. Include $(T_i/i)_{i\ge1}$ in the space of
convergent sequences with sup norm. Its law is fixed and tight, and
its finite coordinates have the same joint limits with $Z_{0n}$
as $(Y_{i,n}/i)$ at fixed indices. Therefore its joint limit with
the score is the product, by tightness and coordinate determination.
By [global consistency](2026-12-13-half-consistency.md) choose
deterministic neighborhoods shrinking sufficiently slowly to include
all maximizing fits with probability tending to one and every fixed
box in the scaled coordinates eventually. This also works for the
restricted maximum at $a=0$ since truth remains feasible. Use the
Skorokhod representation along subsequences, including the indicators
of failure of these bounds and the vanishing LLN and uniform errors
above. Include the LLNs for the integrable derivative envelopes and
the sample mass on a fixed interior interval of positive probability.
The ordered data are recovered from the sequence at each $n$.
On the resulting coupling all stated limits hold almost surely with
$T_i$ replaced in the limit by $E_i$, and the intermediate-index
property survives by sup norm convergence. We may thus use (7)
pathwise and write $P^T Z_{0n}\to Z$.

### 3. Confining all optimizers

The exact contrast relative to truth is
$$
 \mathcal B_n(d,\theta)-\mathcal B_n(0,\theta_0)
  -n\log(1+a/b)
  -\sum_{i=1}^n\phi_\nu\left(\frac{(D-Y_{i,n})_+}{c A}\right),       \tag{8}
$$
using the hard constraint at $A=0$. The first line of (7) is
bounded above by $C_1-\epsilon n\|\delta\|^2$ for a finite
path-dependent $C_1$ and some $\epsilon>0$. The remaining terms
before the thin-side penalty are $D-A+o(|D|+A)$.
Since truth is feasible, a maximizer has nonnegative contrast.

Suppose along such fits $h=|D|+A\to\infty$. Consistency gives
$h=o(n)$. Pass to limits $D/h\to x$, $A/h\to y$. If $x<y$
the preceding bound already excludes competition. For $x\ge y$
we have $x>0$. With $y=0$ the penalty divided by $h$ diverges,
since a positive fraction of $h$ observations have depth less
than $hx/2$. With $y>0$, its liminf is at least
$$
 \int_0^x \phi_{\nu_0}((x-v)/(cy))\,dv > x-y .
$$
The first assertion follows by Fatou on the step functions of
index $\lfloor hv\rfloor+1$ and the intermediate-index property.
For the strict inequality use $\phi\ge1-e^{-\phi}$ and
$\int_0^\infty e^{-\phi_{\nu_0}(v/(cy))}\,dv=y$, with positive
tail beyond $x$. This is again a contradiction. Consequently
$D,A$ stay bounded, and then so does $\sqrt n\,\delta$ by (7).
The same proof works for the best matching half fit with $a=0$.

On these bounded sequences, smooth inversion in step 1 gives
$\sqrt n\,\delta=P\sqrt n\,\eta+o(1)$. If $(D,A,\sqrt n\,\eta)$
converges to $(D',A',v)$ with $A'>0$, (8) tends to
$$
 F(D',A')+v^TZ-v^TIv/2 .                                    \tag{9}
$$
Only a bounded number of marks can cross the join. If $A'=0$
a strict support violation costs infinity, and otherwise dropping
the penalties gives (9) as an upper bound. Outside the exception
all fixed positive-width trials and Gaussian cone coordinates are
available. For a hard trial use $A=0$ and clip $D$ to the sample
first mark. This recovers the bound including contact.

### 4. Uniqueness and probabilities in (2)

The confinement proof works verbatim for limiting trials above the
hard value $E_1$ with $E_i/i\to1$. The upper bound at $A=0$ and
continuity at $A>0$ therefore give existence. The best hard trial
is $(E_1,0)$. Every competitive positive-width trial has
$D>E_1$ and $q=D-A>E_1$, by its strictly positive first penalty.

For each $k\ge2$ restrict to $D\le E_k$. Condition on the ratios
$E_i/E_k$ for $i<k$. The remaining scale $E_k$ has a density by
the exponential spacing law. In coordinates $(D/E_k,A/E_k)$
the feasible set and penalties are fixed. The maximum value is
a finite convex function of $E_k$, being the supremum of affine
functions. At a differentiability point every maximizing affine
function has the same slope $(D-A)/E_k$. Therefore all maximizers
have the same $q$ almost surely, excluding any hard and positive
tie. This argument allows contacts even at a power below one.

To distinguish positive winners vary $E_1$ conditionally on
$E_2,\ldots,E_k$. Its law is uniform on $(0,E_2)$. The maximum
value is nondecreasing in $E_1$, so differentiable almost everywhere.
Each positive maximizing trial touches it from below with first
mark strictly crossed. Its derivative is
$$
 \frac{u}{c}\phi'_{\nu_0}\left(\frac{1+(q-E_1)u}{c}\right),
 \qquad u=1/A .
$$
At fixed $q>E_1$ this increases strictly with $u$. For GED it
is proportional to $u(1+w)^{\nu_0-1}$ with $w=(q-E_1)u$, whose
derivative has sign $1+\nu_0w$. For Student it is proportional to
$u(1+w)/(\nu_0 c^2+(1+w)^2)$, with derivative of sign
$(1+2w)\nu_0 c^2+(1+w)^2$. Thus $A$ and then $D$ agree.
The values used here are measurable by dense positive-width trials
and the hard option. Take the countable intersection over $k$.
Since all global winners lie below some $E_k$, uniqueness follows.
This and the strict concavity in the regular variables justify
argmax transfer from (9) by subsequences. On the cone,
$V^TZ=V^TIV$ by varying its scale. The matching hard problem has
the same regular contribution.

Translate the arrivals by $-E_1$ and subtract $E_1$ from $D$.
This proves the asserted independence. To see that a positive-width
win has positive probability, choose $D=E_1+x$, $A=x/2$, with
$x/2>\phi_{\nu_0}(2/c)$, and require $E_2-E_1>x$. For a hard win, put
$$
 K=\inf_{r>1}\frac{\int_0^r\phi_{\nu_0}(u/c)\,du}{r-1}>1 .
$$
The strict integral bound in step 3 holds at every $r>1$, and
the ratio diverges at both ends. For $1<k<K$, the event
$E_{i+1}-E_1\le ki$ for all $i\ge1$ has positive probability.
The walk of subsequent spacings minus $k$ has negative drift and
finite supremum almost surely. Force enough initial spacings below
$k/2$ so the independent future supremum stays within the resulting
margin with positive probability. On this event for $x=D-E_1>A>0$
a left Riemann sum bounds the penalty below by
$(A/k)\int_0^{x/A}\phi_{\nu_0}(u/c)\,du>x-A$. This excludes every
competitive positive trial.

### 5. Exact selection

Outside the exception, suppose a sequence of maximizing fits has
$A>0$ but $A\to0$. Then $D\to E_1$ and the total thin penalty must
tend to zero by the value comparison. Hence
$h=(D-Y_{1,n})_+=o(A)$. Compare to a hard trial at the same
$\eta$ and with $D'=\min(D,Y_{1,n})$. The normalizer saves
$A(1+o(1))$ and the thin penalty disappears. Changing $\theta$
costs at most $o(A+h)$ by smoothness of the chart and the broad
score bound $o(n)$ from (7) and its gradient estimates. At fixed
$\theta$ the clipped broad sum loses at most $O(h)$ from the join
change. For powers at least one and Student use the bounded empirical
average derivative envelope. For held powers below one the minimum
observation is clipped at both joins. The next mark is separated,
so for all remaining observations the positive residual along the
segment is at least a path-dependent positive fraction of $X_i$,
by $Y_{2,n}\to E_2>E_1$. The average of $X_i^{\nu_0-1}$ is bounded
in probability by integrability, and can be included in the coupling
with its LLN limit. The comparison thus strictly improves the value,
a contradiction.

When $A=0$, raising $D$ to $Y_{1,n}$ at fixed $\eta$ strictly
improves a smaller local displacement. Indeed the broad sum at fixed
$\theta$ increases by at least a positive constant times the scaled
increment, already from observations on a fixed compact interval
inside $(0,\infty)$ of positive probability, and the rate of change
through $\theta$ is negligible as above. These comparisons prove
the exact edge indicator and contact assertions. They apply to any
sequence of maximizers. In particular hard and positive winners
cannot coexist along an infinite subsequence on the coupling.

For the lower bound of a regular shape, the gradient in $\eta$
of (8) divided by $\sqrt n$ at a winning sequence tends to
$Z-IV$. This follows from the Hessian LLN at zero join, the
$O_p(n|d|)$ change in the broad score, and the smooth chart.
Derivatives of the normalizer correction are $O(A)$ before
division. Only finitely many thin terms occur with bounded
arguments by the bounded penalty. Their shape derivatives are
bounded even at zero. The hard support constraint at fixed $d$
does not depend on $\eta$. When $V_\nu=0$, the limiting gradient
in its shape coordinate is strictly negative almost surely, by
projection of a nonsingular Gaussian and absence of mass on the
separating hyperplane. Therefore that bound is selected exactly.
When $V_\nu>0$ it is eventually inactive. This finishes (3) and
the additional indicator claim. Formula (5) follows by Taylor
expansion in the chart, first at zero and then at fixed fitted
regular coordinates.

### 6. Half-Laplace with both moments held

The [Lean proof](../../lean/Asymptotics/Families/EdgeBothLaplace.lean)
also establishes uniqueness with probability tending to one. Its
[direct comparison](../../lean/Asymptotics/Families/EdgeBothLapCompare.lean)
uses $z^u\ge z-(u-1)$ for $u\ge1$ and $z\ge0$. This handles
arbitrarily small crossings in one step. The argument below instead
differentiates the penalty along a feasible segment.

Now $c=1$ and (6) forces $D\le A$ in the limiting experiment.
Thus $D-A$ minus nonnegative penalties cannot improve on truth.
The maximizing set is $0\le D=A\le E_1$. By the bounds in step 3,
all winning sequences have all their limit points there. In
particular $n(\nu-1)\to0$ by (6).

First, a winner with $d\le0$ other than truth is impossible
eventually. In this region (6) gives $a=O(\nu-1)$, and
$|d|+\|\delta\|=O(\nu-1)$. The smooth broad profile at zero join
contributes $o(n(\nu-1))$ by (7). The join and thin normalizer
contribute $n(d-a)+o(n(\nu-1))=-n(\nu-1)/2+o(n(\nu-1))$.
At $\nu=1$ feasibility with $d\le0$ forces $a=d=0$.

For $d>0$ and $\nu>1$ lower $\nu$ to one at fixed $d$, solving
(6) for the thin width. Along this short segment
$\partial_\nu a\to1/2$. The derivative of the contrast excluding
thin penalties is $-n/2+o(n)$ by the broad score bound and
$-n\log(1+a/b)$. If no observation is crossed the change strictly
improves the fit. If one is crossed, only the minimum can be
crossed eventually, and $na\to E_1>0$ along that subsequence.
The ratio $z=(d-X_{(1)})/a$ tends to zero uniformly on the segment
since $n(\nu-1)\to0$. The derivative of $z^\nu$ has magnitude
at most $z^\nu|\log z|+O(n z^\nu)=o(n)$. Thus the same strict
improvement holds. This rules out positive shape increments.

It remains to optimize at $\nu=1$. Here
$b=\sqrt{1-a^2}$, $d=1+a-b$. Up to first contact the contrast
over truth is
$$
 C_n(a)=-n\log(a+b)+nd/b+(1-1/b)\sum_i X_i .
$$
The linear coefficient vanishes and
$C_n(a)/n=(3-\bar X)a^2/2+O((1+\bar X)a^3)$ with the corresponding
differentiated expansion by smoothness. Since $\bar X\to1$, the
contrast strictly increases for small positive $a$ and is positive
at contact. This excludes truth itself. If a maximizing sequence
crossed the minimum, $na\to E_1$ and no second mark could be
crossed. Over the segment from contact to such a fit the broad
contrast is $C_n(a)-(d-X_{(1)})/b$, with bounded derivative.
The subtracted thin penalty $(d-X_{(1)})/a$ has derivative
$$
 \frac{a\,\partial_a d-d+X_{(1)}}{a^2}\ge\frac{X_{(1)}}{a^2},
$$
of order $n$ there, by convexity of $d(a)$. Contact therefore
strictly wins. Substitution into the expansion of $C_n$ proves (4).
$\square$

## Numerical diagnostic

The [seeded comparison](2026-12-13-twopiece-half-check.py) checks for
strict improvement over hard in (2) using the same 4,096 Poisson
draws at each shape, seed 20261213. Counts at successive maximum
displacements beyond first contact were

| Kernel | Shape | 32 | 128 | 512 |
|---|---:|---:|---:|---:|
| GED | 0.5 | 133 | 133 | 133 |
| GED | 1 | 132 | 132 | 132 |
| GED | 2 | 127 | 128 | 128 |
| GED | 4 | 121 | 129 | 129 |
| Student | 3 | 99 | 99 | 99 |
| Student | 5 | 108 | 108 | 108 |
| Student | 10 | 119 | 119 | 119 |

At GED shape one the script also checks the
[double Pareto knot rule](2026-12-13-dblpareto-faces.md) on the
same windows. Indeed profiling (2) over $A$ subtracts twice the
square root of the sum of crossed distances. These checks use
floating-point interval screening and finite windows. They do not
control later displacements or prove the selection probabilities.
The half-Laplace exception (4) uses a different feasible set.

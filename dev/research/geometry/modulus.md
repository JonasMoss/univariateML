# When does the local modulus give the statistical rate?

[Programme](README.md) · [Functional decision theorem](functionals.md) ·
[Proof status](sources.md) · 14 December 2026

Fix the model and the question we want to answer. No estimator or
normalization has been chosen. Define
$$
 w_P(r)=\max_{H(P,Q)\le r}\rho_Y(\tau(P),\tau(Q)),\qquad
 r_n=n^{-1/2},\qquad w_n(P)=w_P(r_n).
$$
Here $H^2=1-\int\sqrt{pq}$. We use the [compact model assumptions](functionals.md#what-to-retain)
throughout. The laws form a Hellinger-compact, uniformly locally
doubling space $X$, sampling is iid on a standard Borel space, and
$\tau$ is continuous into a metric space. Maxima therefore exist.
The set of laws in a ball includes all possible nuisance changes.

Three questions have different answers.

| Question | Criterion |
|---|---|
| Can honest confidence sets have diameter of order $w_n(P)$ uniformly over the unknown truth? | A uniform upper bound on growth when the radius doubles, with the confidence quantifier specified below |
| Can we normalize by this order and retain nonconstant, continuous target information in every local limit? | Also require a uniform decrease in oscillation under some fixed reduction of radius |
| Can we consistently learn a normalization of this order from the data? | The eventual comparison of rates over a bounded magnified ball must have a bound independent of how large the fixed ball is |

The first two requirements concern **oscillations of the target**.
The covering assumption concerns the number of hypotheses around
each law. Different targets on a regular one-dimensional Gaussian model
already give different answers.

## If the neighborhood is given

There is a simpler unconditional answer first. Suppose the
statistician is told $P$ and promised that the true law is within
$tr_n$ of $P$, for a fixed $t>0$. Then
$$
 \frac{1-\sqrt{1-(1-t^2/n)^{2n}}}{2}\,w_P(tr_n)
 \le \inf_{\widehat\tau}\sup_{H(P,Q)\le tr_n}
 E_Q\rho_Y(\widehat\tau,\tau(Q))
 \le w_P(tr_n)
$$
for $n>t^2$. The upper bound uses the constant report $\tau(P)$.
For the lower bound take $P$ and a maximizing alternative. Integrate
the sum of the two losses against the smaller of their product
densities. The triangle inequality gives their target separation
times one minus their total variation distance, then use the
affinity bound below. The displayed coefficient has a positive
limit for every fixed $t$. This argument needs no covering
assumptions and works with approximate maximizers.

The harder question is what a **single** procedure can achieve
when it has to work around every possible center and the desired
benchmark always uses $t=1$.

## An exact criterion for honest diameter rates

Call the following condition upper doubling of the modulus. For some
$K<\infty$ and $r_0>0$,
$$
 w_P(2r)\le K w_P(r) \qquad (P\in X,\ 0<r\le r_0).                 \tag{1}
$$
We may take $K\ge2$. This includes zero oscillations by using
inequalities without dividing.

**Theorem.** Condition (1) holds if and only if for every fixed
$0<\alpha<1$ there are confidence sets $C_n$ for $\tau$ with
uniform asymptotic coverage at least $1-\alpha$ and
$$
 \lim_{M\to\infty}\limsup_n\sup_P
 \Pr_P\{\operatorname{diam} C_n>M w_n(P)\}=0.                      \tag{2}
$$
Here $\Pr_P$ includes the sample and any randomization. The sets
may depend on $\alpha$. In the necessity direction it suffices to
have (2) and uniform asymptotic honesty at **95 percent alone**.
Hence existence at 95 percent, existence at every fixed level
with a possibly different rule, and (1) are equivalent. The
[iid overlap lemma](overlap.md) supplies the needed margin.
No sharp boundary on the confidence level is asserted.

Under (1) we get more. A single plug-in estimator has error of
this order in probability uniformly, and the sets can have honest
coverage at **every** sample size. For any $0<\alpha<1/2$ there
are constants $b,p>0$ such that every uniformly asymptotically
honest sequence at that level satisfies, for all sufficiently
large $n$ and all $P$,
$$
 \Pr_P\{\operatorname{diam} C_n\ge b w_n(P)\}\ge p.                \tag{3}
$$
Thus the order is forced even at an individual law by honesty at
neighboring truths. This does not lower bound the pointwise error
of every estimator at that law.

**Upper bound.** Use the [finite-net estimator](decisions.md#two-uses-of-a-preliminary-estimate)
with $\sup_P E_P\sqrt n H(P,\widehat P_n)\le C_X$. For confidence
report the target image of the closed Hellinger ball of radius
$A r_n$ about $\widehat P_n$, with $A\ge C_X/\alpha$. Markov's
inequality gives the stated coverage. This rule is measurable
because the estimator has finite range. On
$H(P,\widehat P_n)\le u r_n$ its diameter is at most
$2w_P((A+u)r_n)$, and the plug-in error is at most $w_P(u r_n)$.
For each fixed $u\ge1$ iteration of (1) bounds both by a constant
times $w_n(P)$ for all large $n$. The exceptional probability is
at most $C_X/u$. This proves (2) even when $w_n(P)=0$.

**Lower bound.** For $H(P,Q)\le t/\sqrt n$ the chance under $P$ of
covering both target values is at least
$$
 1-2\alpha-o(1)-\operatorname{TV}(P^n,Q^n)
 \ \ge\ 1-2\alpha-o(1)-\sqrt{1-(1-t^2/n)^{2n}},                    \tag{4}
$$
for large $n$, uniformly in the pair. Use honesty at $P$ and $Q$,
then Cauchy–Schwarz on the difference of the root densities times
their sum and tensorization of affinity. Choose a small fixed
$t>0$ giving a positive limiting bound. Take a maximizing $Q$ at
radius $tr_n$. By iteration of (1),
$w_P(tr_n)\ge K^{-\lceil\log_2(1/t)\rceil}w_n(P)$ for $t<1$.
This proves (3). The same pair forces at least one of the two
estimation error probabilities at half the separation to be at
least $(1-\operatorname{TV}(P^n,Q^n))/2$ when the separation is
positive, by testing with the closer target.

**Necessity.** At $\alpha=0.05$ take $t>1$ from the
[iid overlap lemma](overlap.md). Use the first expression in (4),
which is at least $0.102-2\alpha-o(1)$, hence bounded below by
some $p>0$. The elementary square-root bound in (4) alone would
only suffice when $2\alpha<1-\sqrt{1-e^{-2}}$.
Together (2) and this two-truth bound imply $w_P(tr_n)\le M w_P(r_n)$ for a common
$M$, all centers and all sufficiently large $n$. Otherwise take a
maximizing pair and contradict (2) with tail bound below $p$.
For any $1<s<t$ and small $r$, choose $n$ with
$r_n\le r<r_{n-1}$. Then $sr\le tr_n$ eventually because consecutive
radii have ratio tending to one. Monotonicity gives
$w_P(sr)\le M w_P(r)$. Iterating to a factor at least two proves (1).

**Moment version.** If additionally $w_P(r)>0$ for all centers and
positive radii, the upper construction controls every fixed positive
moment of diameter and plug-in error after division by $w_n(P)$.
Indeed (1) extends to all radii. To see this, cover $X$ by finitely
many balls of radius $r_0/4$. At each center choose a pair at
positive target distance inside that ball. Both points lie within
$r_0/2$ of every law in the same ball. Thus $w_P(r_0/2)$ is bounded
below uniformly by half the smallest of these separations. The
target image is bounded. Increasing $K$ if necessary now gives
(1) globally. With $U=\sqrt n H(P,\widehat P_n)$, the two ratios
are bounded by a constant times $(1+A+U)^{\log_2 K}$ by iteration.
The [testing estimator](../evaluations/2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound)
has all fixed moments of $U$ bounded uniformly by its exponential
tail. For confidence diameter, (3) gives the corresponding lower
order in every positive moment when $\alpha<1/2$.

For the sharp minimax constant in expected diameter see the
[localization theorem](expected-diameter.md#the-theorem).
For real targets with positive oscillation it uses (1) directly.

## When the rate gives a nondegenerate limit

Now suppose $w_P(r)>0$ at every center and every positive radius.
We treat [flat regions](#where-the-criteria-can-fail) separately.
In addition to (1), consider
$$
 w_P(r/L)\le\theta w_P(r),\qquad L>1,\quad 0<\theta<1,               \tag{5}
$$
uniformly at small radii. This excludes arbitrarily slow relative
decay. By iteration, (1) and (5) together are equivalent to bounds
$$
 c\,s^b\le \frac{w_P(sr)}{w_P(r)}\le C\,s^a
 \quad(0<s\le1,\ 0<r\le r_0),\qquad 0<a\le b<\infty.                \tag{6}
$$
For example, round $\log_2(1/s)$ up for (1) and $\log_L(1/s)$
down for (5). Conversely use $s=1/2$ for the lower bound and a
sufficiently small fixed $s$ for the upper bound in (6).

**Theorem.** The following are equivalent.

1. The modulus satisfies (6).
2. Some positive continuous normalizers $a_n(P)$ satisfy the
   [three scale conditions](functionals.md#conditions-on-the-scale),
   and in **every** limit along arbitrary moving centers the
   normalized target pseudometric is nonzero somewhere.

Every normalization in 2 has $a_n(P)^{-1}\asymp w_n(P)$ uniformly.
Nondegeneracy means there is target information at some finite
distance from the origin. It does not require every displacement
to change the target.

### Constructing the normalization from the laws

Hard balls can admit an entire new cluster of laws at once. To
prevent jumps, average over a fixed range of radii on a log scale.
For $L$ in (5) put
$$
 W_P(r)=\frac1{\log L}\int_1^L w_P(ur)\,\frac{du}{u},\qquad
 a_n(P)=1/W_P(r_n).                                                \tag{7}
$$
Use this for sufficiently large $n$ and arbitrary positive continuous
normalizers in the finite initial rows. The integral exists by
monotonicity, and $w_P(r)\le W_P(r)\le w_P(Lr)\lesssim w_P(r)$.

For fixed $P$, $W_P(e^v)$ is locally absolutely continuous in $v$
and has derivative $(w_P(Le^v)-w_P(e^v))/\log L$ almost everywhere.
By (5) the logarithmic derivative of $W_P(e^v)$ lies between
$(1-\theta)/\log L$ and a finite constant from (1). Integration
shows that for $N\ge n$ large
$$
 a_N(P)/a_n(P)\ge (N/n)^{(1-\theta)/(2\log L)} .
$$
This supplies the strict growth for transferring a hard diameter
cap with a small sample size increase.

To check variation in the center, write $H(P,Q)=tr$ with
$0<t\le1/2$. Triangle inequalities give for $1\le u\le L$
$$
 w_P((u-t)r)-w_P(tr)
 \le w_Q(ur)\le
 w_P((u+t)r)+w_P(tr).
$$
After integrating, the total error of shifting the radius is
$O(t)w_P((L+1)r)$. Indeed the integral of the nonnegative
difference $w_P((u+t)r)-w_P((u-t)r)$ with respect to $du/u$
is bounded by its integral with respect to $du$, which cancels
except for endpoint strips of length $2t$. Thus
$$
 |W_Q(r)-W_P(r)|\le C'(t+t^a)w_P(r).                               \tag{8}
$$
This proves continuity and uniform control of log ratios for
small $t$. On a ball of radius $Rr$, the moduli at any two
centers are comparable with constants depending on $R$, by
$w_Q(r)\le 2 w_P((1+R)r)$ and the reverse inequality for
$H(P,Q)\le Rr$. This supplies bounded log ratios. Target changes
on that ball divided by $W_P(r)$ are bounded by (1). Between
two points at distance $tr$ there, they are $O_R(t^a)$ for
$0<t\le1$ by (6) at the first point and comparison of centers.
These are exactly the boundedness and equicontinuity requirements.
Finally a maximizer in the unit magnified ball gives normalized
separation bounded below uniformly. Its matches have a converging
subsequence by properness, so every limit has a nonzero target.

### Why the conditions are necessary

Suppose 2 holds. There are $R\ge1$ and $\delta>0$ with
$a_n(P)w_P(Rr_n)\ge\delta$ for all centers and all sufficiently
large $n$. Otherwise take $n_j\to\infty$ and centers with this
quantity less than $1/j$ at radius $jr_{n_j}$. Compactness of $X$
and the [extraction argument](functionals.md#conditions-on-the-scale)
give a limit with zero target distances everywhere by the triangle
inequality. This contradicts 2.

Given small $r$, take $n=\lceil (R/r)^2\rceil$, so
$Rr_n\le r\le2Rr_n$. Boundedness on radius $4R$ gives
$w_P(2r)\lesssim1/a_n(P)$ and the preceding lower bound gives
$w_P(r)\ge\delta/a_n(P)$. This proves (1). Equicontinuity gives
$a_n(P)w_P(sr)\le\omega_{2R}(2Rs)$ using the common modulus in
the functional theorem for the normalized target at the center.
Choose $s$ small enough that this bound is below $\delta/2$.
This proves (5). At the original sample size, (1) transports the
radius $R$ lower bound back to radius one. Together with boundedness,
this proves the claimed comparison. The necessity argument did
not need strict growth of the candidate normalizer.

Thus (7) gives a choice of units directly from the laws and target.
Different comparable choices can change sharp constants and even
the normalized target in a limit. If $w_P(r_n)$ itself is positive
and continuous in $P$, its log ratios are equicontinuous on the
magnified balls and its reciprocal has the strict growth in the
functional theorem, one can use the raw reciprocal directly.
Condition (6) alone does not ensure that last property.

## Can the data learn the scale?

Call $a_n$ learnable if there are positive statistics $T_n$ with
$T_n/a_n(P)\to1$ in probability uniformly over truths. Given
positive continuous $a_n$, this holds exactly when for every
fixed $R<\infty$,
$$
 \sup_{\sqrt n H(P,Q)\le R}|\log a_n(P)-\log a_n(Q)|\to0.           \tag{9}
$$
For sufficiency plug the preliminary estimate into $a_n$ and use
uniform tightness of its magnified error. For necessity a violation
gives pairs with separated log normalizations. A uniformly consistent
statistic tests the two laws by the midpoint of the log values
with vanishing errors. But the product affinity is at least
$(1-R^2/n)^n\to e^{-R^2}>0$, contradicting the total variation
bound in (4). This explains why the [adaptive diameter proof](functionals.md#honesty-when-the-scale-can-be-learned)
uses exactly (9).

There is also a criterion for the existence of **some** learnable
normalization of the correct order. Under (6) this is equivalent to
$$
 \sup_{R<\infty}\limsup_{n\to\infty}
 \sup_{\sqrt n H(P,Q)\le R}
 \left|\log\frac{w_n(P)}{w_n(Q)}\right|<\infty.                    \tag{10}
$$
The order of the quantifiers matters. The bound can begin at a
sample size depending on $R$. The eventual bound itself must work
for all fixed $R$. Necessity follows from (9) and uniform
comparability to $1/w_n$. We show sufficiency while preserving
all three conditions of the functional theorem.

Start with $b_n(P)=\log(1/W_P(r_n))$ from (7). There are constants
$A,B$ independent of $n,P,Q$ such that, for $d=\sqrt n H(P,Q)$,
$$
 |b_n(P)-b_n(Q)|\le A+B\log(1+d).                                  \tag{11}
$$
Indeed use the ball inclusion above and iterate (1) to radius
$(1+d)r_n$, using the global extension proved in the moment
argument.

Assuming (10), the differences in (11) are eventually bounded by a single
$M$ on every fixed $d$ ball. For each integer $j\ge1$ take $R_j$
large enough that $A+B\log(1+d)\le d/j$ beyond $R_j$. Choose
increasing integers $N_j$ so the $M$ bound holds for $d\le R_j$
whenever $n\ge N_j$. For $n\ge N_1$ define
$$
 j(n)=\max\{j:N_j\le n\},\qquad
 l_n=\max_{N_1\le m\le n}\frac{\sqrt m}{j(m)},\qquad
 b_n^*(P)=\inf_{Q\in X}\{b_n(Q)+l_n H(P,Q)\}.
$$
The coefficients $l_n$ are nondecreasing and $l_n/\sqrt n\to0$.
Indeed the terms for $m<N_J$ contribute a fixed bound divided
by $\sqrt n$, and the others contribute at most $1/J$.
Since $l_n H(P,Q)\ge d/j(n)$, (11) controls every term in the
infimum with $d>R_{j(n)}$. For smaller $d$ the $M$ bound applies.
Consequently $b_n(P)-M\le b_n^*(P)\le b_n(P)$. The infimum is $l_n$-Lipschitz
in $P$, proving (9) for $\exp b_n^*$. Since the penalty is
nondecreasing in $n$, taking infima preserves the uniform lower
increment bound for $b_N-b_n$ from (7). Comparability preserves
boundedness, the target modulus and nondegeneracy. The Lipschitz
bound gives the log modulus. Thus this normalization qualifies
for the full [adaptive conclusion](functionals.md#honesty-when-the-scale-can-be-learned).

For learnability alone the same criterion works under (1) and
positivity, without (5). Use $b_n(P)=-\log w_n(P)$ in (11).
It need not be continuous, but the infimum still gives a finite
Lipschitz function. The proof of comparability and (9) is unchanged.
No nondegenerate limit or strict growth is implied in that case.

## What the criteria recover

### The squared normal mean

For $N(\mu,1)$ with $|\mu|\le1$, the Hellinger ball allows shifts
up to $u(r)=\sqrt{-8\log(1-r^2)}$ in either direction before
clipping to the parameter interval. For $\tau=\mu^2$, whenever
the outward direction fits, the exact modulus is
$$
 w_\mu(r)=2|\mu|u(r)+u(r)^2.
$$
Near an outer endpoint an inward move of length $u(r)$ instead
gives $2|\mu|u(r)-u(r)^2$, comparable for small $r$. Thus
$w_\mu(r)\asymp r(|\mu|+r)$ uniformly, satisfying (6) with
$a=1,b=2$. At zero the rate is $1/n$. At each fixed nonzero
mean it is $1/\sqrt n$.

At $\mu=h/\sqrt n$ the ratio $w_\mu(r_n)/w_0(r_n)$ tends to
$1+|h|/\sqrt2$. Every fixed $h$ is visible at bounded magnified
distance. The ratios grow without bound as we increase $|h|$,
violating (10). **No normalization of the correct uniform order
can be learned to vanishing relative error.** This is compatible
with honest diameter tightness and with the earlier
[obstruction at zero](functionals.md#squaring-a-normal-mean).

### Changing nuisance freedom changes the rate

Consider the [folded normal and Bhattacharjee comparison](../evaluations/2026-12-14-geometry-compensation.md#the-two-point-metric)
near zero width $h$, using its small compact coordinate boxes.
The metric is comparable to Euclidean distance in coordinates
including $z$, where the width has the form $h=Bz^{1/k}$.
With Gaussian scale held, take $z=(h/\sigma)^2$, $k=2$ and
$B=\sigma$. With scale free, take $z=D(h/s)^4$, $k=4$ and
$B=sD^{-1/4}$ in the notation of that study. Here $B$ stays
positive, bounded and Lipschitz in the remaining coordinates.

For a nondegenerate width coordinate $0\le z\le z_0$,
$$
 w_P(r)\asymp r(z+r)^{1/k-1}.
$$
Indeed changing $z$ by at most a constant times $r$ gives this
upper bound by the power difference, separating $z\lesssim r$
from $z\gg r$. Varying $B$ adds only $O(r)$. For the lower bound
move $z$ alone by a sufficiently small fixed multiple of $r$ in
a feasible direction. The derivative of $z^{1/k}$ along the
segment is bounded below by a constant times $(z+r)^{1/k-1}$.
This also follows by integration when the segment touches zero.

This gives (6) with $a=1/k,b=1$. At zero width the rate changes
from $n^{-1/4}$ to $n^{-1/8}$ solely through the change of
admissible neighboring laws. Condition (10) fails in both cases
by comparing $z=0$ with $z=Rr_n$ for increasing fixed $R$.
No likelihood expansion is needed for this rate argument.

### A learnable scale with changing exponents

On the compact [power-beta rectangle](functionals.md#power-beta-with-a-moving-endpoint-and-unknown-shape)
the target is $\log b$. The earlier analysis verifies the three
scale conditions and (9) for
$$
 A_n(q)=\sqrt{n q\int_{n^{-1/q}}^1 x^{q-3}\,dx}.
$$
To verify nondegeneracy uniformly, keep shape $q$ fixed and move
the log endpoint by $1/A_n(q)$ in a feasible direction. This fits
eventually since $\inf_q A_n(q)\to\infty$. The joint metric bound
and $K_q(1/A_n)\asymp A_n^2/(nq)$ there put this alternative in a
common bounded magnified ball. Its normalized target displacement
is one. Hence the converse above gives $w_n(P)\asymp1/A_n(q)$
uniformly through shape two, and (10) holds. A changing exponent
alone need not prevent estimation of the scale.

## Where the criteria can fail

**Even a smooth target can grow too fast.** Consider $N(\mu,1)$
on $0\le\mu\le1$ with $\tau(0)=0$, $\tau(\mu)=e^{-1/\mu}$ for
$\mu>0$. At zero $w_0(r)=e^{-1/u(r)}$ for small $r$, so (1)
fails. In fact at this law alone no uniformly asymptotically
honest sets at any fixed positive coverage have diameter tight
relative to $w_n(0)$.

To prove it, choose a short interval of fixed positive $h$ values
strictly above $\sqrt8$. Take $m$ distinct $h_i$ in the interval.
Their targets at means $h_i/\sqrt n$ have pairwise separations
divided by $w_n(0)$ tending to infinity, since
$\sqrt n\,u(r_n)\to\sqrt8$. Under zero, tightness would make the
chance of covering two such targets tend to zero. The same holds
under the first alternative by Cauchy–Schwarz, since its likelihood
ratio against zero has second moment $e^{h_1^2}$. Yet by taking
the interval sufficiently short, total variation between any two
alternative samples is smaller than half the required coverage,
by Gaussian sufficiency. Under the first alternative the expected
number covered is then at least $m$ times half that coverage up
to $o(1)$. Choose $m$ large enough for a contradiction.

**Local plateaus.** On $[-1,1]$ the target $\max(\mu,0)$ is
constant on one side. At a negative center with distance to zero
strictly between $u(r)$ and $u(2r)$ the first modulus is zero
and the doubled one is positive. In contrast, if $w_P(r)=0$
somewhere under (1), iterating shows that $\tau$ is constant
throughout a ball of fixed radius $r_0$ about that center.
A whole separated component with constant target can admit
zero diameter with high probability. No finite reciprocal
normalization is claimed there.

**The rate may work while the limit theorem does not.** Take unit
normal laws with means in the Cantor set
$\{\sum_{j\ge1}4b_j5^{-j}:b_j\in\{0,1\}\}$. This compact model
is doubling by comparison with the Euclidean metric. If the first
differing digit is $j$, the mean separation is between $3\cdot5^{-j}$
and $5\cdot5^{-j}$. As target take the digit sequence with
ultrametric distance $1/j$ at the first difference, zero for
equal sequences. It is continuous. Changing just digit $j$
and using the separation bounds gives, uniformly,
$w_P(r)\sim1/\log_5(1/r)$ as $r\downarrow0$. This satisfies
(1) but fails (5) for every fixed $L$. Honest tightness holds.
There is no normalization meeting the functional theorem with
a nonconstant target in every limit.

**Why average the raw modulus?** On the same model instead target
the mean itself. The same digit bounds give $w_P(r)\asymp r$.
Nonetheless at zero, whenever $5^{-j}\le u(r)<3\cdot5^{-j}$
the largest allowed mean equals $5^{-j}$, obtained by filling all
digits after $j$ with ones. Choose $n_j$ nearest to $2\cdot25^j$.
Then $u(r_{n_j})/5^{-j}\to2$ and $u(r_{2n_j})/5^{-j}\to\sqrt2$.
The raw reciprocal is unchanged on doubling those sample sizes,
violating strict growth. Formula (7) eliminates this problem
without changing the order.
## Checks and scope

Run `python3 dev/research/geometry/check_modulus.py` from the
repository root. The [replay](check_modulus.py) checks the
squared-mean comparison on 804 pairs of centers and sample sizes,
including clipped balls. It evaluates the flat-target ratio on
a log scale. At $n=10^6$ doubling the radius at zero increases
that modulus by a factor over $10^{76}$. It also compares the
raw Cantor normalization with log-radius quadrature at $L=5$.
At zero $u(r)/3\le w_0(r)\le u(r)$ for small $r$, so
$w_0(r/5)\le(3/5)w_0(r)$. The computed growth factor on doubling
sample size is about $1.37$ after averaging, versus exactly one
before averaging on the displayed sequence. These are floating
point checks. Uniform conclusions use the written proofs.

The results identify orders. Optimal constants depend on the
chosen units and decision problem. The [functional theorem](functionals.md)
supplies a minimax characterization once the units are chosen.
The literature comparison and external proof review remain open in the
[source guide](sources.md).

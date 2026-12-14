# Optimal expected diameter when the scale is unknown

[Programme](README.md) · [Local modulus](modulus.md) · [Proof status](sources.md) · 14 December 2026

Can we attain the best expected size of an honest confidence set
when its appropriate unit of length depends on the truth and cannot
be estimated consistently? We charge for size on **every** outcome,
including misses. The answer below is a local minimax theorem. One
sequence attains the bounds near every law. It can use the entire
sample for both localization and inference.

There are two steps. First, a uniform bound on the growth of target
distances lets us reduce the problem to fixed sampling neighborhoods.
Second, a covering condition lets us read their sharp asymptotic
value from limiting experiments. Both steps work for the raw local
modulus of a real target with positive, uniformly doubling oscillation.
For the [squared normal mean](#squaring-the-usual-interval), the
95 percent optimal constant is $1.385904$ in those units.
A [separate tail result](#how-often-must-a-report-exceed-a-given-size)
shows how often a report must exceed a chosen cutoff.

## Question and assumptions

Take the [compact iid setting](decisions.md#the-decision-theorem).
The model $X$ is Hellinger compact and uniformly locally doubling,
observations are standard Borel, $H^2=1-\int\sqrt{pq}$ and
$d_n=\sqrt n H$. The continuous target $\tau:X\to Y$ takes values
in a metric space with distance $\rho_Y$. Take $Y=\tau(X)$ by
intersection, or allow interval hulls for real reports. The latter
preserve diameter and can only increase coverage. Reports are
randomized closed sets, including the empty set of diameter zero.
We use the compact hyperspace of closed subsets of $Y$ with the
empty set isolated.

Fix $0<\alpha<1$ and positive finite weights $a_n(Q)$ in inverse
target units. Use
$$
 R_n(Q,C)=a_n(Q) E_Q\operatorname{diam} C,\qquad
 L_P(C)=\lim_{\eta\downarrow0}\limsup_n
       \sup_{H(Q,P)\le\eta} R_n(Q,C_n).
$$
Thus $L_P$ tests all sequences of truths approaching $P$, including
those approaching more slowly than $1/\sqrt n$. For nonempty
$A\subset X$ define
$$
 v_n(A)=\inf_C\left\{\sup_{Q\in A} R_n(Q,C):
    \inf_{Q\in A}\Pr_Q\{\tau(Q)\in C\}\ge 1-\alpha\right\}.
$$
All rules use $n$ observations. The weight at the unknown truth
appears only in the criterion. Set $v_n(\varnothing)=0$.

**Growth.** Assume there are $K,p<\infty$, both positive, such that
$$
 a_n(Q)\rho_Y(\tau(Q),\tau(S))\le K(1+d_n(Q,S))^p                  \tag{1}
$$
for all $Q,S$ and all sufficiently large $n$. Initial rows can
always report $Y$. No continuity in $n$ or strict increase of the
weights is needed.

**Local covering.** For a center $S$ put
$$
 D_{n,S}(Q,Q')=a_n(S)\rho_Y(\tau(Q),\tau(Q')),\qquad
 g_{n,S}(Q)=\log(a_n(Q)/a_n(S)).
$$
On each fixed $d_n$ ball $B_n(S,R)$ assume $|g_{n,S}|$ bounded
uniformly over centers and large $n$. Require uniformly bounded
covering numbers at every fixed positive mesh in $D_{n,S}$ on
that ball. Equivalently, given the log bound, we can take a net
of uniformly bounded cardinality **inside** the ball in the metric
$$
 m_{n,S}(Q,Q')=d_n(Q,Q')+D_{n,S}(Q,Q')
                +|g_{n,S}(Q)-g_{n,S}(Q')|.                        \tag{2}
$$
Indeed intersect small cells in the three coordinates, using
doubling for $d_n$, and keep one representative per occupied cell.

### When the raw modulus works

Take $a_n(Q)=1/w_Q(1/\sqrt n)$ with
$w_Q(r)=\sup_{H(Q,S)\le r}\rho_Y(\tau(Q),\tau(S))$. Assume positive
oscillation at all centers and radii, and uniform upper doubling
$w_Q(2r)\le K_0 w_Q(r)$ at small radii. The
[moment argument](modulus.md#an-exact-criterion-for-honest-diameter-rates)
extends doubling to all radii. Iteration gives (1), and the
inclusion bound $w_Q(r)\le2w_S((1+R)r)$ for $H(Q,S)\le Rr$
and its reverse bound the log ratios. For real or fixed finite
dimensional Euclidean targets the covering condition follows
immediately from (1) by covering a bounded box. In general metric
targets it also follows under the [two power bounds](modulus.md#when-the-rate-gives-a-nondegenerate-limit)
since then $D_{n,S}(Q,Q')\lesssim_R d_n(Q,Q')^a$ for some $a>0$
at distances at most one.

Thus for scalar targets we can keep the exact modulus even when it
jumps, decays slowly or stays flat over some scales. Smoothing
or changing its constant can change the optimization problem.

## The theorem

Write
$$
 B(P)=\sup_{0<R<\infty}\lim_{\eta\downarrow0}\limsup_n
         \sup_{H(S,P)\le\eta}v_n(B_n(S,R)).                         \tag{3}
$$
The radius is fixed **before** taking sample limits.

Under (1) the following hold.

1. Every uniformly asymptotically honest sequence (limiting lower
   coverage at least $1-\alpha$ uniformly over $X$) has
   $L_P(C)\ge B(P)$ at every $P$.
2. There is one sequence $C^*$ with coverage at least $1-\alpha$
   at **every sample size and every law** and $L_P(C^*)=B(P)$ for
   all $P$. In particular
   $$
    \limsup_n v_n(X)=\limsup_n\sup_Q R_n(Q,C_n^*)=\max_P B(P)<\infty .
   $$

Under local covering as well, the same number has the description
$$
 \boxed{B(P)=\sup_V v_\alpha(V)}.                                 \tag{4}
$$
Here $V$ ranges over all **finite limiting experiments** at bounded
magnified distance from centers approaching $P$, with target distances
and relative scales retained as specified [below](#the-limit-decision-problem).
Equivalently one can take the full limiting experiments with all their
labels. In particular (4) gives a sharp value even when the scale
changes across indistinguishable truths.

The equality is for a local worst-case limit superior. It does not
assert simultaneous optimality of the expected length at each
individual truth, convergence of finite-sample values or a
nonrandomized optimizer in every model.

## Localization with the whole sample

Use the finite-valued [testing estimate](../evaluations/2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound)
$\widehat Q$ with $U=d_n(Q,\widehat Q)$ having moments of every fixed
order bounded uniformly in $n,Q$. Compactness extends local doubling
to all radii, so the polynomial packing hypothesis there holds.

**Coverage repair.** The image of $B_n(\widehat Q,A)$ has coverage
at least $1-\alpha/2$ for large fixed $A$ by the pilot bound.
Its diameter in truth units is at most $2K(1+A+U)^p$ by (1).
Write $M$ for a uniform bound on its expected cost. Thus all
$v_n$ are bounded by $M$ for large $n$. Whenever a rule misses
with probability at most $\alpha+e$ on a given set of truths,
mix it with this reference rule with probability
$e/(e+\alpha/2)$. This restores exact honesty there and increases
cost by at most $2Me/\alpha$ at each truth. No estimate of
$a_n(Q)$ is used.

For the lower bound, apply the repair with the positive part of
the uniform excess miss probability, which tends to zero. Each
fixed-radius ball about a center approaching $P$ lies in every
fixed neighborhood of $P$ eventually. Its minimax value is at
most the repaired rule's worst cost there. This proves part 1.

### A bound for combining local rules

For any nonempty $A\subset X$ and $R\ge 4$ we construct an honest
rule on $A$ whose cost at each $Q\in A$ satisfies
$$
 R_n(Q,C)\le
 \sup_{d_n(Q,S)\le3R}v_n(A\cap B_n(S,3R))+\epsilon(R),
 \qquad \epsilon(R)\to0.                                         \tag{5}
$$
The error is independent of $A,Q,n$ for large $n$. The construction
uses no limit experiments.

Choose a maximal finite $R$-separated net $S_i$ in $d_n$. At most
$J$ centers lie within $3R$ of any point, by doubling. Use weights
$$
 t_i(x)=(2R-d_n(x,S_i))_+,\qquad
 p_i(x)=t_i(x)/\sum_j t_j(x).
$$
The denominator is at least $R$. Each $t_i$ is 1-Lipschitz, and
the union of the two supports has at most $2J$ indices. Consequently
$|p_i(x)-p_i(y)|\le(1+2J)d_n(x,y)/R$.

For each $i$ take an honest rule within $1/R$ of the value on
$A\cap B_n(S_i,3R)$. Intersect its report with the compact image
of $B_n(S_i,3R)$, preserving that coverage. Use the empty report
for an empty patch. Intersection with a fixed compact set is Borel
by testing hits of compact sets. Given the **same** data, choose
rule $i$ with probability $p_i(\widehat Q)$, then use its kernel
at those data.

Here is why selection does not spoil the expected size. On
$U\le\sqrt R$, only indices within $3R$ of $Q$ can be selected.
Their weights are at most $p_i(Q)+(1+2J)/\sqrt R$. For any such
index, the unconditional expected cost of its rule at $Q$ is
bounded by the supremum in (5) plus $1/R$. Multiply the nonnegative
conditional costs by the **deterministic** upper bounds on the
weights, sum and take expectations, dropping the good-event
indicator. The sum of the upper weights is at most
$1+J(1+2J)/\sqrt R$. The same argument for conditional miss
probabilities gives a good-event contribution at most
$\alpha(1+J(1+2J)/\sqrt R)$. This uses no conditional validity
given selection.

On $U>\sqrt R$, every selected report still lies in a patch image.
All laws generating that image are within $5R+U$ of $Q$ in $d_n$.
Hence the bad-event contribution to expected cost is at most
$$
 2K E_Q[(1+5R+U)^p\mathbf1\{U>\sqrt R\}]=o_R(1)
$$
uniformly, by the pilot moments and $R<U^2$ there. Its contribution
to the miss probability is at most $\Pr_Q(U>\sqrt R)=o_R(1)$.
Apply coverage repair to the combined rule. Since the local values
are bounded by $M$, this proves (5), also for a growing $R$.
In fact $\epsilon(R)=O(R^{-1/2})$ by using the moment of order
$2p+1$ on the bad event.

### Two applications of the bound

If nonempty sets $A_n$ shrink to $P$ in the sense that
$\sup_{Q\in A_n}H(Q,P)\to0$, use (5) with fixed $R$. All relevant
centers are within $3R/\sqrt n$ of $A_n$ and hence approach $P$.
Enlarging intersections to whole balls increases the value. Take
the limit superior in $n$ and then let $R$ grow to get
$\limsup_n v_n(A_n)\le B(P)$.

Now use (5) on $X$ with $R_n=n^{1/4}$ for large $n$. For any
$Q_n\to P$, choose centers approaching the right-hand supremum
within $1/n$. Their $3R_n$ balls shrink to $P$, so the preceding
argument gives $\limsup_n R_n(Q_n,C_n^*)\le B(P)$. The rule in
this second application is independent of $P$. Taking all such
sequences is equivalent to $L_P$ by diagonal selection. This proves
part 2. Finally $P\mapsto L_P(C^*)$ is upper semicontinuous by
neighborhood inclusion. Extract converging subsequences of nearly
worst truths by compactness and apply part 1 to near-minimax
sample rules to get the claimed global equalities.

## The limit decision problem

Choose $n_j\to\infty$, $S_j\to P$, and a fixed finite nonempty
list of laws $Q_{j,i}$ with $d_{n_j}(S_j,Q_{j,i})$ bounded. Keep
subsequential limits of

* the joint indexed experiment $Q_{j,i}^{\otimes n_j}$, with a
  common simulation kernel in each direction and vanishing maximum
  total variation error,
* the matrix $D_{n_j,S_j}(Q_{j,i},Q_{j,k})\to D(i,k)$,
* the numbers $g_{n_j,S_j}(Q_{j,i})\to g_i$.

Such a subsequence always exists. Extract the
[statistical tangent](tangents.md#compactness-theorem) and then
convergent matched labels in its proper bounded balls. Total
variation continuity and the common comparison kernels give the
first convergence. The other entries are bounded by the assumptions.
Keep distinct list entries even if their observation laws coincide.

Write $F_i$ for the resulting laws and $I$ for the index list.
In the limit report a subset $J\subset I$ of labels. Define
$$
 v_\alpha(V)=\inf_{J(\cdot)}\max_{i\in I}
       e^{g_i}E_{F_i}\operatorname{diam}_D J
 \quad\text{subject to}\quad
       \Pr_{F_i}(i\in J)\ge 1-\alpha\quad(i\in I).                 \tag{6}
$$
In particular $e^{g_i}$ multiplies the diameter even when $i\notin J$.
Changing the center's unit cancels between $D$ and $e^{g_i}$.
On a finite sample list any target report gives the subset of labels
covered, with no larger diameter in the corresponding units.
Conversely return the targets of a reported subset. Thus the two
formulations have the same value, including for repeated targets.

**Finite-list convergence.** The sample list values converge to (6).
Transport a rule by the common kernels. The uniform discrepancy in
coverage tends to zero. The action set is finite and normalized
costs converge uniformly and stay bounded, so cost errors tend to
zero as well. Mix in the full list with probability $e/(\alpha+e)$
to correct an excess miss probability $e$. Applying this in both
directions proves convergence. This boundedness argument applies to
a fixed list, whereas total variation alone cannot transfer arbitrary
unbounded sizes over the entire model.

**Lower bound in (4).** Every list lies in a fixed-radius ball of
its row. Its value is bounded above by the ball value. Take limits
and then the supremum over lists.

**Upper bound in (4).** Fix a radius $R$, and take rows and centers
realizing the corresponding double limit in (3) by diagonal
selection. Take a net of mesh $0<\delta<1$ in (2) inside the ball.
After padding by repetitions its size is fixed along the rows.
Extract a limiting list $V$. Run a near-optimal sample list rule
and replace each reported index by the closed target ball of
radius $\delta/a_n(S)$ around its target, taking the union.

For any truth $Q$ in the row ball pick a net representative $Q_i$
within mesh. If $i$ is reported then $\tau(Q)$ is covered.
Product total variation between $Q$ and $Q_i$ is at most
$\sqrt2\delta$. Thus the miss probability is at most
$\alpha+\sqrt2\delta$. The enlarged diameter in center units
increases by at most $2\delta$, the ratio of the two truth weights
is at most $e^\delta$, and all costs on this ball are bounded by
a constant depending only on $R$ by (1) and the log bound. Therefore
the expected cost at $Q$ is at most the list cost at $Q_i$ plus
$O_R(\delta)$, including the total variation error. Coverage repair
adds $O(\delta)$. The ball limit is at most
$\sup_V v_\alpha(V)+O_R(\delta)$. Send $\delta$ to zero first,
then take the supremum over $R$. This proves (4).

**How large a list is needed?** Let $B_r(P)$ denote the expression
inside the supremum in (3). Apply the first use of (5) to shrinking
balls realizing $B_s(P)$ for any fixed $s$, keeping $R$ fixed in
(5). This gives $B_s(P)\le B_{3R}(P)+\epsilon(R)$ independently
of $s$. Thus the preceding net proof yields, uniformly in $P$,
$$
 0\le B(P)-\sup_{V\text{ of radius }\le3R,\ |I|\le N(3R,\delta)}
             v_\alpha(V)
 \le O(R^{-1/2})+O_R(\delta),
$$
where radius refers to the realizing row lists about their centers,
and $N$ is the uniform net size in (2). Choose $R$ first. This
bounds how many truths one must compare at a time for a prescribed
accuracy. The collection of candidate lists can still be infinite.

### A formula for finite lower bounds

Let $f_i$ be the densities of the $F_i$ relative to their uniform
mixture $M$. For a probability vector $\pi$ and nonnegative numbers
$u_i$, put $b=\sum_i\pi_i e^{g_i} f_i$. Then (6) equals
$$
 \sup_{\pi,u}\left[
 (1-\alpha)\sum_i u_i -
 \int\max_{J\subset I}\left\{
     \sum_{i\in J} u_i f_i - b\operatorname{diam}_D J
 \right\}\,dM\right].                                             \tag{7}
$$
Indeed the vector of costs and coverages of randomized rules
ranges over a compact convex set. One proof uses weak-star
compactness of the finitely many conditional action probabilities
in $L^\infty(M)$, with the simplex constraints weak-star closed
and each $f_i\in L^1(M)$. Minimize a common cost bound subject to
the individual cost and coverage inequalities. Strict feasibility
holds by reporting the full list and taking a sufficiently large
bound. Finite dimensional convex duality gives multipliers $\pi_i$
for costs summing to one by minimization over that bound, and
$u_i$ for coverage. Minimizing the remaining Lagrangian pointwise
over actions gives (7), with measurable ties resolved by a fixed
order. For scalar targets it suffices to consider the empty set
and intervals of sorted target values. Filling in intervening
labels preserves diameter and cannot reduce the reward.

### Relation to whole limiting experiments

For the [continuous local limits](functionals.md#what-to-retain)
with equicontinuous target and log scale, use their whole space
$T$, observation laws $F_x$, target pseudometric $D$ and log
weight $g$. Report a closed label set $J\subset T$ in (6),
taking the supremum over all $x$. Its value equals the supremum
of (6) on finite sublists. Intersecting a report with a finite
list can only help there. Conversely a finite report is already
a closed set in $T$. Use the [compact rule argument](decisions.md#finite-restrictions-suffice-for-the-lower-bound),
adjoining infinity to every closed report and ignoring it when
computing diameter. At a fixed truth miss loss is lower
semicontinuous. Diameter is lower semicontinuous too, since any
pair of finite points in the limit report is approximated by
pairs from the converging reports. Apply the argument first to
diameter truncated at each integer, then intersect all constraints.
The finite intersection property gives attainment when the value
is finite. No uniform integrability of candidate limit rules is
required.

For discontinuous marks take the net construction of the
[metric compactness proof](tangents.md#the-metric-argument) using
the metric (2). Its bounded balls admit uniform finite nets
by local covering. Conversely a fixed $d_n$ ball is inside a fixed
$m_{n,S}$ ball by (1) and the log bound. On countable net labels
extract all three summands (keeping signed $g$ separately) and
the matched locations in a simultaneous ordinary statistical
tangent. Complete in the sum metric to obtain a proper label space.
The components extend by their Lipschitz bounds in that metric.
Pull observation laws back from the ordinary tangent by the
location map, which is 1-Lipschitz since $d_n\le m_{n,S}$.
Distinct limiting labels can give identical observations.

Every bounded row list can be included in this extraction and
every finite list in the completed limit can be approximated by
row lists by taking net precision to zero slowly. The common
kernels and total variation continuity give the required convergence
on each such list. The compact rule argument applies unchanged
since the pulled-back laws are total variation continuous.
This proves the whole-space interpretation of (4). In particular
one must retain scale information even when two labels merge in
the ordinary Hellinger tangent.

## Squaring the usual interval

Observe iid $N(\mu,1)$ and target $\mu^2$. First allow the entire
real line. This calculation is direct and uses no extension of
the compact theorem. With $n\ge2$ set
$$
 h=\sqrt n\mu,\quad Z=\sqrt n\bar X\sim N(h,1),\quad
 b_n=\sqrt{-8n\log(1-1/n)},\qquad z=\Phi^{-1}(1-\alpha/2).
$$
By sufficiency and independent Gaussian residuals all randomized
rules can be studied using $Z$. The raw modulus at $1/\sqrt n$
is exactly $(b_n^2+2b_n|h|)/n$ because the allowed shift in $h$
is $b_n$. Write $b=b_n$ for now.

**Claim.** Write $\varphi,\Phi$ for the standard normal density and
CDF, and set
$$
 A(z)=(1+z^2)(2\Phi(z)-1)+4z\varphi(0)+2z\varphi(z).
$$
If $A(z)\le2zb$, the exact minimax expected diameter divided by the
raw modulus is $2z/b$. This includes 95 and 99 percent since
$b_n\ge\sqrt8$. An attaining interval is the image of the ordinary
Gaussian interval under squaring,
$$
 C_n=\frac1n\left[(|Z|-z)_+^2,\ (|Z|+z)^2\right].                 \tag{8}
$$
It has at least the required coverage for every mean.

**Upper bound.** The diameter multiplied by $n$ is
$$
 L(Z)=4z|Z|+(z-|Z|)_+^2.
$$
It is $4z$-Lipschitz. With $G\sim N(0,1)$, integrating the second
term over $[0,z]$ and its reflection using $\varphi'(x)=-x\varphi(x)$
gives $E L(G)=A(z)$. Thus
$$
 E_h L(Z)\le A(z)+4z|h|
 \le \frac{2z}{b}(b^2+2b|h|).
$$
In fact for any level the worst ratio of (8) is exactly
$\max\{A(z)/b^2,2z/b\}$. The first inequality bounds it by this
maximum and the two values occur at zero and in the limit
$|h|\to\infty$, respectively, since $L(Z)-4z|Z|$ is bounded.

**Lower bound for every honest rule.** Rescale its target report
by $n$ and let $D$ be the resulting diameter. Put a uniform prior
on $h\in[M,M+\sqrt M]$. The set of covered means in that interval
has length at most $D/(2M)$ since squaring there expands distances
by at least $2M$. Given $Z$ the posterior is $N(Z,1)$ truncated
to the prior interval. The mean total variation error of dropping
the truncation is $o(1)$ as $M\to\infty$. Indeed a strip of width
$M^{1/4}$ at the two ends has vanishing prior mass, and outside
it the sum of observation noise and independent posterior noise
exits the interval with vanishing probability.

A set of length $l$ has unrestricted posterior probability at
most $G_0(l)=2\Phi(l/2)-1$, by centering the interval. Apply this
conditionally on the data and rule randomization. Concavity on
$l\ge0$ gives
$$
 1-\alpha\le E G_0(D/(2M))+o(1)
              \le G_0(E D/(2M))+o(1).
$$
Infinite expectation already gives the lower bound. Otherwise
$E D\ge 2M(2z-o(1))$. Divide by the maximum denominator
$b^2+2b(M+\sqrt M)$ on the prior interval and let $M\to\infty$.
Thus the worst normalized expected diameter is at least $2z/b$,
even allowing disconnected reports and randomization.

**When the ordinary image loses optimality.** For the full line the
condition $A(z)\le2zb$ is also necessary for (8) to be minimax.
Otherwise the upper bound $(A(z)+4z|h|)/(b^2+2b|h|)$ is strictly
decreasing in $|h|$. On $5z/4\le|Z|\le3z/2$ raise the lower
endpoint in scaled units to $(3z/4)^2$ with small probability
$\lambda>0$. Only $z/4\le |h|\le3z/4$ could lose coverage.
For $0<|h|<z$ the original coverage is
$\Phi(z)+\Phi(z+2|h|)-1$, with a strictly positive minimum
surplus over $1-\alpha$ on that closed subinterval. Choose
$\lambda$ below this surplus. The expected length decreases
strictly and continuously near zero, so the supremum decreases
strictly as well, using the strict gap outside any neighborhood
of zero. This proves suboptimality in that regime without solving
for the new optimum.

This also shows why the radius convention matters. Choosing the
Hellinger radius that permits exactly one standard error in the
mean gives $b=1$ instead. The same proof now makes (8) suboptimal
even at 95 percent, since $A(z)\approx7.956>2z\approx3.920$.
Both normalizations have the same rate.

### What happens on a compact interval?

Restrict to $|\mu|\le1$ and intersect (8) with $[0,1]$. For the
same levels satisfying $A(z)\le2z\sqrt8$, the local
worst-case value near **every** law is
$$
 B(P)=2z/\sqrt8\quad\text{(approximately 1.385904 at 95 percent).}
$$
Indeed $b_n\to\sqrt8$. When an outward move of $b_n$ fits,
the preceding upper bound applies unchanged. For
$|h|>\sqrt n-b_n$ an inward move gives scaled oscillation at
least $2b_n|h|-b_n^2$ for large $n$, with ratio to the full
denominator tending to one uniformly there.

For the lower bound take a prior on $|h|\in[M_n,M_n+\sqrt{M_n}]$
with sign fixed and $M_n\to\infty$. Near zero take $M_n=n^{1/4}$.
Near $0<|\mu|<1$ take $M_n=\sqrt n|\mu|$ and the corresponding
sign. At either endpoint take $M_n=\sqrt n-2n^{1/4}$ with that
sign. All these intervals eventually fit and their laws approach
the specified center uniformly. The posterior argument tolerates
an $o(1)$ coverage shortfall, and clipping the model can only
reduce the denominator. This gives the lower bound on each
$L_P$ and also on the limit inferior of the global sample values.

The least favorable sequences near zero can therefore have
$\mu\to0$ and $\sqrt n|\mu|\to\infty$. At zero itself (8) has
limiting normalized expected length about $0.99452$ at 95 percent.
The [impossibility of learning the scale](modulus.md#the-squared-normal-mean)
coexists with minimax expected size. The answer uses a specified
normalization and a specified loss. A hard size cutoff, a different
radius in the modulus or optimization at a single truth is a
different question.

## How often must a report exceed a given size?

Fix a cutoff $c>0$. In this section replace expected diameter by
$$
 R_n^c(Q,C)=\Pr_Q\{a_n(Q)\operatorname{diam} C>c\},
$$
keeping the **separate** coverage constraint at $1-\alpha$.
An oversized miss counts toward both probabilities. This differs
from [charging for their union](functionals.md#a-simultaneous-decision-theorem).
Use $B^c(P)$ for (3) with this cost. Write $T(P,c)$ for the
supremum of finite limit values (6) with objective
$\max_i\Pr_{F_i}\{e^{g_i}\operatorname{diam}_D J>c\}$.

**Corollary.** Under the same growth and local covering conditions,
the localization and simultaneous attainment conclusions hold for
$B^c(P)$, with one rule sequence per cutoff. Moreover
$$
 T(P,c)\le B^c(P)\le\lim_{s\uparrow c} T(P,s).
$$
If for each $\lambda>1$,
$$
 \liminf_n\inf_Q a_{\lceil\lambda n\rceil}(Q)/a_n(Q)>1,             \tag{9}
$$
then $B^c(P)=T(P,c)$ at **every** positive cutoff. This condition
concerns changing sample size at the same truth. It does not
require a learnable scale.

**Proof.** Coverage repair works with $M=1$, even using the full
target image. The proof of (5) applies unchanged on the good event,
since clipping can only reduce diameter. Charge at most one on
the bad event. This gives (3) and its simultaneous attainment.

For a fixed convergent list, if a subset is oversized at a limit
truth, it is eventually oversized at the corresponding row truth.
There are only finitely many such comparisons. Transport a sample
rule back to the finite limit, restrict to the list and repair
coverage. This proves the lower bound, including equality cases
where the limit report is counted as small.

For the upper bound, fix $0<s<c$ and use the net proof on a fixed
ball. Start with a limit list rule at cutoff $s$ and simulate it
from the sample. Whenever a subset is small at a net label in the
limit, the corresponding enlarged report at a represented truth
has normalized diameter at most
$$
 e^\delta(s+o(1))+2\delta\exp(\sup |g_{n,S}|).
$$
Here the last supremum is on the fixed ball. Take a sufficiently
fine mesh and then sufficiently large rows along the extracted
subsequence. This is at most $c$. The variation and coverage
errors are $O(\delta)+o(1)$ as before. Let the mesh vanish and
take the supremum over fixed radii, then send $s$ up to $c$.

Under (9), fix $\lambda>1$ and $N=\lceil\lambda n\rceil$.
For a ball of fixed $n$-radius $R$ use the larger $N$-row ball
of radius $(\sqrt\lambda+1)R$ at the same center. This contains
the former for large $n$. Use the preceding net argument with
limit cutoff $c$ and row cutoff $(1+\kappa)c$ in $N$ units, where
$1+\kappa$ is strictly between one and the lower limit in (9).
Thus every report small in those units is small at cutoff $c$
in the required $n$ units. The comparison lists at sample size
$N$ still contribute to $T(P,c)$.

To use just $n$ observations append $N-n$ draws from the
[testing estimate](decisions.md#two-uses-of-a-preliminary-estimate)
based on those $n$ observations. Total variation error is at most
$C_X\sqrt{2(N-n)/n}$ uniformly. Both probabilities change by at
most this error. Repair the resulting coverage shortfall. Letting
the mesh go to zero gives an excess cost over $T(P,c)$ of at most
$(1+2/\alpha)C_X\sqrt{2(\lambda-1)}$ in the limit superior,
independently of $R$. Let $\lambda\downarrow1$. The auxiliary
draws compare values on bounded balls only. The simultaneous
procedure still uses (5) on the actual sample.

### A difference visible at 95 percent

For the compact squared-mean problem above, (9) holds. The clipped
modulus is uniformly equivalent **with ratio tending to one** to
$2|\mu|b_n/\sqrt n+b_n^2/n$ by the endpoint bound. The latter
shrinks by a factor at least $\sqrt{N/n}$ from $n$ to $N\ge n$
since $b_n$ decreases. Take the optimal expected-size constant
$c=2z/\sqrt8$ at 95 percent as the cutoff.

* **Away from zero, $B^c(P)=0$.** In (8) use $z_n=z-n^{-1/4}$
  for large $n$ and repair the $O(n^{-1/4})$ coverage shortfall
  with the full target image. On every neighborhood bounded away
  from zero, $|h|$ is bounded below by a positive multiple of
  $\sqrt n$. Before repair the ratio is bounded above by
  $2z_n/b_n+O_{\Pr}(n^{-1/2})$ uniformly there, by the length
  formula and the inward modulus bound. The gap of order $n^{-1/4}$
  dominates, and the repair probability vanishes.
* **At zero, even the pointwise exceedance probability has a
  positive lower bound.** Consider $h=1$ and $h=3.5$. The two
  scaled targets differ by $11.25>c\cdot8\approx11.0872$.
  Covering both therefore forces an oversized report in zero's
  units for large $n$. By honesty and the Gaussian total variation
  formula, under $h=1$ the chance of covering both is at least
  $q-o(1)$ with $q=1.9-2\Phi(1.25)$. Of all events of probability
  $q$ under $N(1,1)$, the upper tail has least probability under
  $N(0,1)$ by the monotone likelihood ratio, also allowing
  randomization. Hence every uniformly asymptotically honest
  sequence satisfies
  $$
   \liminf_n R_n^c(0,C_n)\ge\Phi(\Phi^{-1}(q)-1)
        \approx 0.01322.
  $$

These comparisons use different objectives. Reporting the entire
target image on a vanishing fraction of samples can be cheap for
an exceedance probability and expensive for expected diameter.
The exact tail optimum at zero remains open.

## Can the singularity itself raise the optimum?

Yes. In the squared-mean example the lower bound on expected size
comes from means many standard errors from zero. Here are two
experiments with **identical Hellinger geometry and identical target
at every point**. In one the regular lower bound is sharp all the
way to the singularity. In the other, the singularity alone forces
a strictly higher price.

For $0\le t\le1$ take $n$ iid observations from either
$$
 P_t=N(2\sqrt t,1),\qquad Q_t=\operatorname{Pois}(t),
 \qquad \tau(t)=t^3.
$$
For the count model this target is the third factorial moment.
The Gaussian affinity formula and the exponential series for the
Poisson affinity give exactly
$$
 \rho(P_s,P_t)=\rho(Q_s,Q_t)=\exp[-(\sqrt s-\sqrt t)^2/2].
$$
Consequently every target modulus agrees, including at radii
where the ball hits either endpoint. Both models meet the theorem's
assumptions. In $u=2\sqrt t\in[0,2]$ the distance is comparable
to Euclidean distance, and the target is $u^6/64$. At radius $r$
the allowed shift before clipping is $v=\sqrt{-8\log(1-r^2)}$.
For small $r$ the oscillation is comparable to $v(u+v)^5$
uniformly, by expanding the outward increment when it fits and
using the inward increment when $u>2-v$. This gives positivity
and uniform upper doubling. At $t=0$ the rate is $n^{-3}$.
At fixed positive $t$ it is $n^{-1/2}$.

Use $z=\Phi^{-1}(0.975)$ and $b_n$ as defined above (8). Write $h=\sqrt n\,u$.
Multiplying the target by $64n^3$ gives $h^6$. Near zero the modulus
at $1/\sqrt n$ in those units is $(h+b_n)^6-h^6$. On every
sequence where the outward move does not fit, $h\to\infty$ and
the inward difference $h^6-(h-b_n)^6$ is asymptotic to the
outward difference uniformly. The values below concern $B(0)$,
the best worst-case limit superior over all approaches to zero.

### Gaussian observations

The exact asymptotic value is $2z/\sqrt8=1.3859038\ldots$.
In scaled units observe $Z=\sqrt n\bar X=h+G$ with $G$ standard
normal. Apply the monotone function $x\mapsto(x_+)^6$ to the
usual Gaussian interval, then intersect with the target range.
This covers with probability at least 0.95. Its scaled length
before intersection has expectation
$$
 6\int_{-z}^z E(h+G+y)_+^5\,dy
 \le 6\int_{-z}^z E\big[(h+(G+y)_+)^5\big]\,dy .
$$
Expand it as a polynomial in $h$. The $h^5$ term is $6(2z)h^5$.
For $2\le j\le6$ the coefficient of $h^{6-j}$ is
$$
 {6\choose j} E[(G+z)_+^j-(G-z)_+^j]
 \le {6\choose j} (E(G+z)^6)^{j/6}
 \le {6\choose j} b_n^j.
$$
Indeed $z<2$ and $E(G+2)^6=499<512=(\sqrt8)^6$.
Since $2z/b_n>1$ eventually, comparison with the binomial expansion
bounds expected length by $(2z/b_n)((h+b_n)^6-h^6)$.
This works throughout the transition. The preceding clipping
comparison also gives the same upper limit at the far endpoint.

For the matching lower bound use the [diffuse prior argument](#squaring-the-usual-interval)
on $h\in[M,M+\sqrt M]$ with $M=n^{1/4}$. All these truths
approach zero. The derivative of $h^6$ there is at least $6M^5$,
so an expected scaled diameter of at least $6M^5(2z-o(1))$ is
required. The largest scaled modulus there is asymptotic to
$6M^5\sqrt8$. This gives the claimed value.

### A shared observation forces long reports

There is a general test behind this argument. At a reference law
$F_0$, define the smallest inclusion probability for each possible
scalar answer $v$ by
$$
 b(v)=\inf_{0\le\psi\le1}\{E_{F_0}\psi:
       E_F\psi\ge1-\alpha\text{ for every }F\text{ with target }v\}.
$$
Here $F$ denotes the law of the whole observation. Any honest
procedure supplies such a test by taking the conditional probability
of reporting $v$ given the data. By Tonelli, integrating any
measurable nonnegative lower bound on $b(v)$ in $v$ lower bounds
expected Lebesgue measure of the report at $F_0$, hence its expected
diameter. In general the best tests for different $v$ need not
jointly produce intervals.

Suppose $F_0$ always outputs $y_0$. Write $p(v)$ for the supremum
of the probabilities of that same outcome under laws with target
$v$. Honesty then implies
$$
 \Pr\{v\in C(y_0)\}\ge (1-\alpha/p(v))_+ ,
$$
taking zero for $p(v)=0$. This equals $b(v)$ since one can always
include $v$ on other observations. When the target range is a
compact interval and $p(v)$ decreases continuously from one at
the left endpoint, use a common uniform draw and include each $v$
at $y_0$ if the draw is at most $b(v)$. This gives an initial
interval or the empty report and attains the integrated bound.
Report the whole range elsewhere. This last construction
optimizes only at the specified truth.

For the Poisson observations put $x=nt$. The complete sample is
all zeros with probability $e^{-x}$, and with certainty at zero.
Multiplying the target by $n^3$ gives $x^3$. Thus for $L=\log20$,
every uniformly asymptotically honest procedure satisfies
$$
 \begin{aligned}
 \liminf_n n^3 E_0\operatorname{diam} C_n
 &\ge \int_0^L 3x^2(1-0.05e^x)\,dx\\
 &=L^3-3(L^2-2L+2-0.1).
 \end{aligned}
$$
An $o(1)$ coverage shortfall contributes $o(1)$ on this fixed
integration interval. For exact coverage the pointwise bound is
attained for $n\ge L$ by reporting
$[0,((\log(U/0.05))_+/n)^3]$ on all zeros, with $U$ uniform on
$(0,1)$ and the positive part taken after the logarithm, and
$[0,1]$ elsewhere.

At zero $n^3w_0(1/\sqrt n)=[-2n\log(1-1/n)]^3\to8$.
Consequently
$$
 B_{\rm Poisson}(0)\ \ge\ 1.5295116\ldots
 \quad >\quad 1.3859038\ldots\ =\ B_{\rm Gaussian}(0).
$$
Even the expected diameter **at zero** in the count model exceeds
the optimal local worst-case benchmark in the Gaussian model after
normalization. The exact local minimax value for the count model
remains open. With deterministic reports the all-zero sample alone
would instead force a limiting lower bound of $L^3/8$.

The rate, the entire modulus and even all pairwise affinities of the
sample laws agree. They do not determine this sharp confidence cost.
At the boundary the two experiments in the variable $x=nt$ reduce
exactly to observing $N(2\sqrt x,1)$ or $\operatorname{Pois}(x)$.
The latter puts all mass at one observation when $x=0$. This is
why the transfer theorem keeps the observation laws as well as the
metric and the target.

## Checks and scope

Run `python3 dev/research/geometry/check_expected_diameter.py`.
It checks normal interval lengths, finite decision problems and
the equal-geometry comparison by separate calculations.
These are tests of formulas. The proofs
are written arguments pending independent review, literature
comparison and Lean verification. General attainment is existential
and does not make the required local optimizations computationally
efficient.

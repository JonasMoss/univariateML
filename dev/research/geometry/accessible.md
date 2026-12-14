# Which experiments can appear near one law?

[Programme](README.md) · [Stability](stability.md) ·
[Sources and proof status](sources.md) · 14 December 2026

Stand at a law $P$. Let both the sample size and the truth change,
requiring only that the sample size tend to infinity and the truth
tend to $P$ in Hellinger distance. Keep **every** limit of the local
statistical problems. What can this collection look like?

Three conclusions organize the answer.

1. If every sequence of these magnifications has a convergent
   subsequence, the collection is **compact and connected**.
   If two inequivalent experiments occur, a continuum must occur.
   The model itself can be disconnected.
2. A fixed limit at $P$ supplies some of the answers by moving its
   origin. The error of approximation at $P$ controls how far we
   can move while keeping that description. [A rate theorem](#how-far-can-we-trust-the-fixed-limit)
   turns a fixed-radius bound into a growing range of centers.
3. [One explicit model](#all-limits-in-the-interval-and-gaussian-example)
   exhibits the sharp transition. The fixed limit is homogeneous
   and Gaussian. At Hellinger distances of order $n^{-1/4}$ an
   interval starts to carry information that the Gaussian experiment
   cannot reproduce. The metric tangent stays exactly the same.

## The collection and its topology

Use the [iid conventions](tangents.md#start-with-the-laws) with
$H^2=1-\rho$. Write $\mathcal E_n(Q)$ for the whole model magnified
by $\sqrt n$ with origin $Q$ and observation $S^{\otimes n}$ at $S$.
Set
$$
 \mathcal A(P)=\{V:\mathcal E_{n_j}(Q_j)\to V,\quad
                 n_j\to\infty,\quad H(Q_j,P)\to0\}.
$$
Use proper limits, meaning compact closed balls, and identify limits
by pointed isometry and equivalence of experiments on bounded sets.
The center can stay at $P$. Write $\mathcal F(P)$ for the subset
of limits obtained by always doing so. These are subsequential
limits throughout.

For the compactness statements assume **every** sequence of rows
as above has a further converging subsequence. By the
[compactness theorem](tangents.md#compactness-theorem) uniform local
doubling suffices. It is enough to have that covering bound for
small balls with centers in a neighborhood of $P$, since every
fixed magnified ball eventually lies there, as do centers used
in the finite covering iterations.

It helps to put a number on agreement. Use the
[pointed comparisons](tangents.md#comparing-neighborhoods-with-different-points)
with radius slack, distance distortion and both simulation errors
in total variation bounded by $\epsilon$. Define
$$
 D(U,V)=\inf\big(\{1\}\cup
 \{\epsilon\in(0,1): U,V\text{ agree to }\epsilon
                       \text{ on radius }1/\epsilon\}\big).
$$
This is a pseudometric on the rows and limits under consideration.
Indeed suppose two successive comparisons cost $e,f$ with $e+f<1$.
Compose from either end on radius $R=1/(e+f)$. The intermediate
radii fit since $R+e\le1/f$ and $R+f\le1/e$. Keep chains with at
least one end inside radius $R$. Errors add by the triangle
inequality and contraction under kernels. Taking infima proves
the triangle inequality. Restricting a comparison to smaller radii
in the same way shows that $D$ gives exactly our convergence.
On proper limits satisfying the [total variation modulus](tangents.md#compactness-theorem),
zero distance means the stated identification by the
[uniqueness argument](tangents.md#comparing-neighborhoods-with-different-points).
Thus $D$ is a metric on the resulting classes of limits.

## Why the collection is connected

**Theorem.** Under the subsequence assumption, both $\mathcal A(P)$
and $\mathcal F(P)$ are nonempty compact connected metric spaces.

**Compactness.** For the $j$th member of any sequence in $\mathcal A(P)$
choose a realizing row with $n\ge j$, $H(Q,P)\le1/j$ and comparison
distance less than $1/j$. A subsequential limit of these rows belongs
to $\mathcal A(P)$ and is a limit of the corresponding members. The
same proof works with fixed centers. Also the distance of *any*
admissible row sequence to its collection tends to zero, since
otherwise a further convergent subsequence gives a contradiction.

**Small steps in sample size.** Uniformly over $Q$,
$$
 D(\mathcal E_n(Q),\mathcal E_{n+1}(Q))\longrightarrow0.
$$
On a fixed radius $R$ match each law to itself on the union of the
two balls. Distortion is at most $2R(\sqrt{1+1/n}-1)$, which also
bounds the radius excess. Drop the last observation in one direction.
In the other append an independent draw from $Q$. Under any matched
law $S$ the cost is at most $\sqrt2 H(Q,S)\le\sqrt2 R/\sqrt n$.
The kernels are the same for the entire ball. At the same sample
size $m$, the [identity comparison](stability.md#where-is-stability-automatic)
also gives
$$
 D(\mathcal E_m(Q),\mathcal E_m(P))\le\sqrt{2m}\,H(Q,P).
$$

**Connecting two answers.** Realize them by rows $(n_j,Q_j)$ and
$(k_j,S_j)$. Choose $m_j\to\infty$ below both sample sizes, slowly
enough that $\sqrt{m_j}(H(Q_j,P)+H(S_j,P))\to0$. Form a finite chain.

* Decrease $n_j$ one observation at a time to $m_j$ at center $Q_j$.
* At $m_j$ switch to $P$ and then to $S_j$.
* Increase the sample size one observation at a time to $k_j$.

The largest step tends to zero. Moreover **every** row on the chain
is close to the collection, uniformly as $j$ grows. Otherwise select
one violating row from each offending chain. Its sample size still
diverges and its center still tends to $P$, contradicting compactness
as above. A disconnection would separate the compact collection into
two nonempty compact sets a positive distance apart. Chains between
the two sets with vanishing steps cannot stay arbitrarily close to
their union. This proves connectedness. With both centers fixed the
same proof applies to $\mathcal F(P)$.

In particular, for any distinct answers $U,V$, the function
$W\mapsto D(U,W)$ takes every value between zero and $D(U,V)$
on the collection. This guarantees a continuum of distinct answers.
The argument gives neither a continuous path between them nor a
specific interpolation of their probability laws.

## What moving the origin explains

For $U=(T,d,o,F)$ write $U_x=(T,d,x,F)$ for the same experiment
centered at $x$. Then
$$
 \mathcal C(P)=\overline{\{U_x:U\in\mathcal F(P),\ x\in T_U\}}
 \ \subseteq\ \mathcal A(P),                                      \tag{1}
$$
where $T_U$ denotes the index space of $U$ and closure uses $D$.
Indeed the set before closure is exactly what can appear when
$\sqrt n H(Q,P)$ remains bounded. Extract a fixed-center limit
along the chosen rows and use the [recentering argument](stability.md#how-far-can-the-center-move)
along that subsequence. Conversely choose row matches of any fixed
$x$. Compactness then gives (1). The same reasoning makes
$\mathcal A(P)$ itself closed under changing the origin. It is
also closed under the [change of scale](stability.md#how-many-scales-must-we-check)
by any constant sample size ratio $a>0$, keeping the same centers.

There is a useful distinction even for centers that leave every
bounded magnified ball. Suppose $\mathcal E_n(P)\to U$. Then some
$L_n\to\infty$ with $L_n=o(\sqrt n)$ has the following property.
The collection over centers $\sqrt n H(Q,P)\le L_n$ is **exactly**
$\mathcal C(P)$. In fact this holds for any such $L_n$ for which
the fixed-center comparison on radius $2L_n$ has vanishing errors.
Such radii exist by a slow diagonal choice. Match $Q$ to $x$ in
that comparison. Balls of any fixed radius about $Q,x$ fit inside
the comparison eventually. Restrict the same matches and kernels
there, with the same errors, so the resulting rows have distance
tending to zero from $U_x$, even when $x$ varies. For the reverse
inclusion every fixed $x$ occurs within the window eventually, and
the window's collection is closed by the same diagonal proof as above.

A limit outside $\mathcal C(P)$ therefore requires divergence of
$\sqrt n H(Q,P)$ along its realizing sequence. Divergence alone
does not imply a new experiment.

## How far can we trust the fixed limit?

Here is a way to obtain expanding windows using only **one fixed
radius**. The error for the simulations in this result is measured in
Hellinger distance. Taking $k$ independent copies increases this
bound by at most $\sqrt k$. If only
a total variation bound $\delta$ is available, use $H\le\sqrt\delta$.

**Rate theorem.** Suppose the full fixed limit is $U$ and the
comparison of $\mathcal E_N(P)$ with $U$ on radius two costs at most
$e_N\to0$ in radius slack, distortion and both Hellinger simulation
errors. For centers $Q_n\to P$ put $h_n=H(P,Q_n)$. Along any sequence
with $\sqrt n h_n\to\infty$ take
$$
 N=\lfloor h_n^{-2}\rfloor,\qquad k=\lfloor n/N\rfloor .
$$
If $\sqrt k\,e_N\to0$, the distance from $\mathcal E_n(Q_n)$ to
a possibly $n$-dependent recentering of $U$ tends to zero.
In particular, if $e_N=O(N^{-\alpha})$ for $\alpha>0$, this conclusion holds whenever
$$
 H(P,Q_n)=o\!\left(n^{-1/(2+4\alpha)}\right).                       \tag{2}
$$
This includes bounded magnified displacements. No compactness of
arbitrary moving rows is needed for this comparison.

**Proof.** At sample size $N$ the new center is within one unit
of $P$. Match it to $x$ in $U$. Raise the two simulations to $k$
independent copies, using the same label in each block. By affinity
tensorization each product error in Hellinger distance is at most
$\sqrt k\,e_N$, hence at most $\sqrt{2k}\,e_N$ in total variation.
Multiply all index distances by $\sqrt k$. The distortion becomes
at most $\sqrt k\,e_N$. The two compared problems are now
$\mathcal E_{kN}(Q_n)$ and $(T,\sqrt k\,d,x,F^{\otimes k})$
on the matched region. Every fixed radius $R$ about these origins
fits eventually since $1+e_N+R/\sqrt k<2$. Keeping pairs with
at least one new radius at most $R$ bounds the new slack by
$\sqrt k\,e_N$.

By the [full sequence criterion](tangents.md#which-experiments-occur-along-the-full-sequence)
the second problem is equivalent to $U_{D_kx}$ for a similarity
$D_k$ of ratio $\sqrt k$. For each $k$ we only need equivalence
on a bounded set, possibly far from $o$. The comparison kernels
can be chosen to arbitrary accuracy there.

Finally $0\le n-kN<N$. On the union of the radius $R$ balls for
$n$ and $kN$ match identical laws. Discard the remainder or fill it
with independent draws from $Q_n$. This costs at most
$\sqrt2 R/\sqrt k$ in total variation, with distortion at most
$2R(\sqrt{1+1/k}-1)$. Thus replacing $kN$ by $n$ has vanishing cost.
For the polynomial bound the block error is
$O(\sqrt n\,h_n^{1+2\alpha})$, proving (2) for diverging magnified
displacements. Every sequence admits further subsequences with
bounded or diverging magnified displacements. In the bounded case
use the original fixed limit directly. This proves the assertion.

### When every approach is explained by recentering

Assume the compactness hypothesis and a full fixed limit $U$.
An exact test for $\mathcal A(P)=\mathcal C(P)$ is
$$
 \lim_{\delta\downarrow0}\limsup_{n\to\infty}
 \ \sup_{H(P,Q)\le\delta}\ \inf_{x\in T}
 D(\mathcal E_n(Q),U_x)=0 .                                       \tag{3}
$$
Indeed a violating sequence has a converging subsequence a positive
distance from the closure, and conversely any additional limit
violates (3). Thus (3) tests approximations to a single known
experiment. It allows the recentering and the kernels to depend
on $Q$.

Here is a sufficient condition stated entirely for **one observation**.
Suppose there is a bijection $\phi$ of neighborhoods of $P$ and $o$
in the model and $T$, respectively, taking $P$ to $o$, continuous
in both directions at those points. For every small $\delta>0$
and every center $Q$ in the Hellinger $\delta$ ball suppose there
are kernels $K_Q,L_Q$ in opposite directions such that for every
$S$ in that ball,
$$
 \max\{H(K_Q S,F_{\phi(S)}), H(L_Q F_{\phi(S)},S)\}
 \le \eta(\delta)H(Q,S),\qquad \eta(\delta)\to0.                    \tag{4}
$$
The kernels may depend on $\delta$. This requires exact simulation
at the center, with errors small relative to each displacement.
Exact local copies of the limit laws satisfy (4) with zero error.

To verify sufficiency let $Q_n\to P$. Compare on radius $R$ using
the graph of $\phi$ and the target metric $\sqrt n\,d$. Both balls
eventually fit in the graph, and all their partners tend uniformly
to the respective origins by continuity at $P,o$. Take $\delta_n$
decreasing slowly to zero so all involved model points fit. Write
$H_F(S,S')=H(F_{\phi(S)},F_{\phi(S')})$. Contraction and (4) give
$$
 |H_F(S,S')-H(S,S')|\le
 \eta(\delta_n)\{H(Q_n,S)+H(Q_n,S')\}.
$$
With $S'=Q_n$ this implies both radii are bounded in magnified
units on the union of the two balls, since
$H_F=\sqrt{1-e^{-d^2}}$ and this is asymptotic to $d$ at zero.
For arbitrary pairs the same inequality gives vanishing distortion
after multiplication by $\sqrt n$, including the replacement of
$H_F$ by $d$. It also bounds the radius slack. Taking $n$ copies of
the kernels costs $o(1)$ by (4) and tensorization. As above the
target is equivalent to $U_{D_n\phi(Q_n)}$. This proves (3).
The condition is sufficient only. It is more restrictive than
convergence of the local experiments on bounded balls.

## All limits in the interval and Gaussian example

Recall the [interval and Gaussian model](stability.md#one-metric-and-many-experiments).
The laws are indexed by $t\in\mathbb R$ with
$H^2(P_t,P_u)=1-e^{-|t-u|}$. Let
$$
 \psi(z)=\max(0,\min(1,2-2|z|)),\qquad
 s_j=2^{-j},\quad r_j=s_j^2/8,\quad
 a(t)=\int_0^t\sum_{j\ge1}\psi((v-s_j)/r_j)\,dv .
$$
The sum consists of disjoint trapezoids. Each law observes a random
interval about $a(t)$ with independent unit exponential gaps, and
independently a Gaussian shift indexed by $t-a(t)$.

At center $t_n$ use $t=t_n+h/n$. All metric limits are the line
with distance $\sqrt{|h-k|}$. By the [exact reduction](stability.md#exact-reduction-of-the-observations),
the observation at label $h$ is equivalent to the same experiment
with the interval part indexed by
$$
 A_n(h)=n\{a(t_n+h/n)-a(t_n)\}
$$
and the Gaussian part by $h-A_n(h)$. Locally uniform convergence to
$A$ gives convergence of the experiments. The limiting functions
identify the experiments up to $A(h)\mapsto-A(-h)$. Call $A$ the
split. The zero split gives only Gaussian information, the identity
only interval information.

### Complete list at zero

There are exactly two types of splits in $\mathcal A(P_0)$.

* **Constant proportions.** $A(h)=ph$ for every $0\le p\le1$.
* **One visible trapezoid.** For $0<w<\infty$ and $c\in\mathbb R$,
  $$
   A_{w,c}(h)=\int_0^h \psi((u-c)/w)\,du.
  $$
  Reflection identifies $c$ with $-c$. The derivative's support
  recovers its width and center up to that reflection.

Here $w$ is the half-width in local labels and $c$ the position of
the bump relative to the truth. The two types have different
behavior as $|h|$ grows. A single visible bump has nonzero but
bounded total change, whereas a positive constant proportion
continues indefinitely.

More precisely put $b_n=n^{1/4}H(P_{t_n},P_0)$, where $t_n\to0$.
The table lists all attainable **subsequential** limits for each
regime, allowing the centers and sample sizes to vary.

| Approach | Possible splits |
|---|---|
| $b_n\to0$ | Only zero |
| $b_n\to b\in(0,\infty)$ | Zero or a single trapezoid with $w=b^4/8$ |
| $b_n\to\infty$ | All constant proportions, including zero and one |

**Proof of the first row and sharpness of the rate.** At center
zero $a(t)=O(t^2)$ near zero by summing the widths, hence
$A_n(h)=O_R(1/n)$ on $|h|\le R$. The affinity of the reduced
observation with the zero-split law at the same label is
$e^{-2|A_n(h)|}$. Thus the Hellinger simulation cost is
$O_R(n^{-1/2})$ using the sufficient observations and their reverse
kernels. The metric distortion for bounded labels is $O_R(1/n)$
by expanding $\sqrt{n(1-e^{-|h-k|/n})}$, and bounded magnified
radii imply bounded labels. Matching identical labels in the union
of the balls gives the same order of radius slack. The fixed
limit is homogeneous, so (2) with $\alpha=1/2$ proves the first
row. The second row shows the little-oh in (2) cannot in general
be replaced by big-oh at this exponent.

**Proof of the other rows.** We have $b_n^2\sim\sqrt n\,|t_n|$
when $t_n\ne0$. For $t_n<0$ in either remaining regime the
local interval $t_n+[-R,R]/n$ lies below zero eventually, giving
zero split. Pass to positive centers otherwise. Now $nt_n\to\infty$.
If every bounded local interval eventually misses all bump supports,
the limit is again zero. Otherwise pass to a subsequence on which
one fixed bounded interval meets a bump indexed by $j=j(n)$.
Then $s_j\sim t_n$ since $r_j=o(s_j)$ and $1/n=o(t_n)$.
Adjacent centers are separated by at least $s_j/2$ and their widths
are negligible relative to $s_j$. Thus every bounded local interval
can eventually see only that same bump. On each such interval
$$
 A_n(h)=\int_0^h \psi((u-c_n)/w_n)\,du,\qquad
 c_n=n(s_j-t_n),\qquad w_n=nr_j\sim b_n^4/8.
$$

When $b_n\to b$ positive and finite, the intersection makes $c_n$
bounded. Extract $c_n\to c$ to get the listed split. When
$b_n\to\infty$, $w_n\to\infty$ and $-c_n/w_n$ stays bounded.
Extract a limit $z$ of that ratio. Uniform continuity gives the
constant proportion $p=\psi(z)$. The functions $A_n$ always have
locally uniformly converging subsequences, so this exhausts the
experiments.

**Attainment.** For any finite $w>0$ take $n_j$ nearest to $w/r_j$
and $t_{n_j}=s_j-c/n_j$. This gives $b_{n_j}\to(8w)^{1/4}$ and
the specified trapezoid. Negative centers $-b^2/\sqrt n$ give zero
at any positive finite $b$. For constant proportions let
$n_j=2^{3j}$ and $t_{n_j}=s_j+zr_j$ with $\psi(z)=p$. Then
$w_{n_j}\to\infty$ and $b_{n_j}\to\infty$, as required.

### What would fixed-law studies miss?

At every fixed law the split is linear, because $a$ is differentiable
everywhere. All of those fixed limits are homogeneous. Their
recenterings and limits as the law varies still have linear splits,
by compactness of $[0,1]$. Yet a single visible trapezoid gives
a nonlinear split. Thus **even collecting the fixed limits at all
neighboring laws and moving their origins can miss entire experiments**.

There is a further distinction here between convergence along a
subsequence and convergence along every integer sample size with
a freely chosen approaching center. Only the linear splits can
occur in the latter sense. Indeed a nonzero finite width $w$ would
require $nr_{j(n)}\to w$ along all $n$. To see this, a nonzero limit
must see a bump on some common bounded interval eventually, since
otherwise a subsequence gives zero. The first row rules out
subsequences with $b_n\to0$ and the last rules out divergence to
infinity. Every remaining accumulation width equals $w$ by
identification. But along $n=4^m$ the widths lie in
$\{4^l/8:l\in\mathbb Z\}$ and along $n=2\cdot4^m$ in its double.
These discrete sets have no common positive limit. Conversely,
for any $p$ use $j(n)=\lfloor(\log_2 n)/3\rfloor$ for large $n$
and $t_n=s_{j(n)}+zr_{j(n)}$ with $\psi(z)=p$. This gives the
linear split for the full sequence.

### A difference in optimal testing error

The extra experiments have decision consequences even for two
simple tests. Consider the critical split with $w=1/2$ and $c=0$.
This occurs at $t=s_j$ and $n=4^{j+1}$. Compare the center to
$h=1/4$ and separately to $h=1$, corresponding to intrinsic
distances $1/2$ and one. In each test give both hypotheses prior
probability $1/2$ and charge one for an error.

**Every fixed-law limit in this model misstates the optimal error
by more than four percentage points on at least one of the two
tests.** The bound also holds after any pointed isometric relabeling.

For $h>0$ and interval displacement $a=A(h)$, the optimal error is
$$
 B(h,a)=e^{-a}\Phi(-\sqrt{2(h-a)}).
$$
Indeed with probability $1-e^{-a}$ the interval excludes the
other hypothesis, so one can decide perfectly. On the overlap the
two interval densities agree. The remaining equal-prior Gaussian
test has mean separation $\sqrt{8(h-a)}$, giving the formula.
For fixed $h$ the error increases with $a$. For
$z=\sqrt{2(h-a)}>0$ its derivative is
$e^{-a}(\varphi(z)/z-\Phi(-z))>0$ by integrating
$u\varphi(u)/z$ over $u>z$. Use continuity at $a=h$.

The critical split has $A(1/4)=1/4$ and $A(1)=3/8$ from the plateau
and the linear fall to zero. A fixed limit has $A(h)=ph$. Both
splits are odd so reflection makes no difference. Compare at $p=0.9$.

| Alternative | Critical error | Linear error at $p=0.9$ | Consequence |
|---|---:|---:|---|
| $h=1/4$ | $0.3894$ | $0.3286$ | For $p\le0.9$ the linear error is too small by over $0.060$ |
| $h=1$ | $0.0906$ | $0.1331$ | For $p\ge0.9$ the linear error is too large by over $0.042$ |

Thus the Le Cam distance on these three matched labels is greater
than $0.04$, by [transport of bounded risks](stability.md#what-counts-as-the-same-answer).
This is a lower bound with the hypotheses aligned by intrinsic
distance. It does not give the same numerical lower bound for $D$,
which permits distortion. Nor is it a coverage bound.

Run `python3 dev/research/geometry/check_tangents.py` from the
repository root. The [replay](check_tangents.py) checks both signs
of the critical split using the original trapezoid integrals for
four sample sizes. It bounds each error by rational arithmetic using
$B=e^{-a}\operatorname{erfc}(\sqrt{h-a})/2$, alternating series for
the exponential and the integrated exponential, and
$333/106<\pi<355/113$. The argument for the whole range of $p$
uses monotonicity.

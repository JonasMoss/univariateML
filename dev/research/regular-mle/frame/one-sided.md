# One-sided control for ordinary likelihood at one truth

The [intrinsic extension](intrinsic-plus.md) works on Hellinger balls and accounts for mass outside the true support.

Paper theorem and stress tests. This strengthens the [submodel application
theorem](submodel.md) on the true support. The result below has not been
formalized in Lean. No priority claim is intended.

## The check

Use the setup of the [submodel theorem](submodel.md#application-theorem).
In particular $X_i$ are IID from $P=p\,d\mu$, $q_0=p$, and $q_h$ are specified
normalized density versions in an open neighborhood of zero in $\mathbb R^k$.
On $S=\{p>0\}$ write
$$
 a_h=2(\sqrt{q_h/p}-1),\qquad R_h=a_h-h^\top s,\qquad
 I=Pss^\top\succ0,\quad s\in L^2(P)^k .
$$
Use standard Borel data, jointly Borel versions and outer probability
bounds as needed. Write $P g=\int g\,dP$. The score candidate $s$ need
not initially be defined by pointwise differentiation.

**One-sided test.** For every small $r>0$ find a measurable $W_r\ge0$ such that
$$
 \boxed{\quad PW_r^2=o(r^2),\qquad
 R_h\le W_r\ \ (\|h\|\le r),\qquad
 \sup_{\|h\|\le r}P(-W_r-R_h)_+=o(r^2).\quad} \tag{U+}
$$
The upper inequality holds simultaneously on one full $P$-measure set
for each radius. The last supremum is **outside** the integral.
One can put $W_r$ over both signs of a regular error and leave an
arbitrarily deep downward excursion below it. The cost of filling that
excursion is paid separately for each candidate.

Keep finite VC-subgraph dimension of the local roots on $S$ and
$Q_{tv}(S^c)=o(t^2)$ along a countable dense set of fixed directions
$v$ as $t\downarrow0$. The complexity check can instead be made on
the clipped class as specified below. No pointwise derivative or common
radial Lipschitz bound is needed in addition to (U+).

Let $L_n(h)$ be the **total** log likelihood relative to truth, allowing
$-\infty$. Assume a measurable feasible fit up to events of vanishing
probability, with $o_P(1)$ total loss against every competitor simultaneously.
Assume it is consistent, or use [exterior exclusion](submodel.md#application-theorem)
outside one sufficiently small fixed ball. Then
$$
 Z_n=n^{-1/2}\sum_i s(X_i)\Rightarrow N(0,I),\qquad
 \sqrt n\hat h_n=I^{-1}Z_n+o_P(1),\qquad
 2L_n(\hat h_n)=Z_n^\top I^{-1}Z_n+o_P(1).
$$
The parameter limit has covariance $I^{-1}$ and the gain limit is
$\chi^2_k$. This statement assumes a fit and supplies no selection theorem.
As before, capture in that fixed ball and separate comparisons to truth
and each fixed dense trial $v/\sqrt n$ suffice.

### Three ways to verify it

1. **The old radial test implies (U+).** Under pointwise differentiability
   and $|a_h|\le\|h\|F$ simultaneously, $PF^2<\infty$, take
   $W_r=\sup_{\|h\|\le r}|R_h|$. Dominated convergence applies to $W_r/r$.
   The supremum is universally measurable by projection, so take a
   measurable version on a common full set. The filling cost is zero.
2. **A moving exceptional set.** If $R_h=B_h-D_h$ with $D_h\ge0$,
   $P\sup_{\|h\|\le r}|B_h|^2=o(r^2)$ and $PD_h=o(\|h\|^2)$,
   use the common bound for $B_h$. In particular a bounded drop on a
   moving set of probability $o(\|h\|^2)$ costs little regardless of
   the probability of the union. All bounds are as $h\to0$ over the
   whole patch. For this decomposition one can check complexity just
   for $B_h$ if it satisfies the process estimate below, directly using
   $B_h$ as the upper approximation in the proof.
3. **A scalar clipping test.** Given pointwise differentiability and
   $\|\sup_{\|h\|\le r}(R_h)_+\|_2=o(r)$, it suffices to find $F\ge0$
   in $L^2(P)$ with $\sup_{\|h\|\le r}P(R_h^--rF)_+=o(r^2)$.
   Add $\sup_{\|h\|\le r}\min(R_h^-,rF)$ to the positive envelope.
   Its norm is $o(r)$ by dominated convergence. Here $R^- =(-R)_+$.

## Proof

### 1. Deterministic trials and mean curvature

Put $T_{h,r}=\max(R_h,-W_r)$, $D_{h,r}=T_{h,r}-R_h$ and
$e_r=\sup_{\|h\|\le r}PD_{h,r}=o(r^2)$. Then $|T_{h,r}|\le W_r$.
In fact
$$
 \sup_{\|h\|\le r}P R_h^2=o(r^2). \tag{1}
$$
Indeed $0\le D_{h,r}\le2+r\|s\|$ since $a_h\ge-2$.
On $r\|s\|\le1$ use $D^2\le3D$ and on its complement use
$D^2\le9r^2\|s\|^2$. Integrability proves (1). In the alternative
decomposition of check 2, $PD_h=o(r^2)$ uniformly, and
$D_h\le2+r\|s\|+|B_h|$. Use $D_h^2\le 2D_h(2+r\|s\|)+B_h^2$
and Cauchy–Schwarz to obtain the same conclusion.

For $H^2=\int(\sqrt{q_h}-\sqrt p)^2d\mu$ the exact identities are
$$
 Pa_h=-H^2,\qquad H^2=Pa_h^2/4+Q_h(S^c).
$$
By (1), $Pa_h^2=h^\top I h+o(\|h\|^2)$, hence
$H^2\ge c\|h\|^2$ locally for some $c>0$. Along the good rays
$H^2=t^2v^\top I v/4+o(t^2)$. Divide $Pa_{tv}=-H^2$ by $t$ and
use (1) and density to obtain $Ps=0$.

For $h=v/\sqrt n$ on a good ray, $\sum_i R_h(X_i)^2=o_P(1)$ by
(1). Thus $\max_i |a_h(X_i)|=o_P(1)$ by the square-integrable score
tail bound, and $\sum_i a_h(X_i)^2=v^\top I v+o_P(1)$ by the LLN.
The centered residual sum has variance $o(1)$. Taylor expansion of
$2\log(1+a_h/2)$ gives
$L_n(v/\sqrt n)=v^\top Z_n-v^\top I v/2+o_P(1)$.

### 2. The upper empirical bound

Write $\mathbb G_n=\sqrt n(P_n-P)$. For every $n$,
$$
 E^*\sup_{\|h\|\le r}|\mathbb G_n T_{h,r}|=o(r)
 \quad\text{uniformly in }n. \tag{2}
$$
To see this, put $G_r=r\|s\|+W_r$. First floor $a_h$ at $-G_r$.
This is a fixed pointwise transformation preserving VC-subgraph for
each $r$, with uniform dimension and envelope $G_r$ because $R_h\le W_r$.
Subtract $h^\top s$ and take the maximum with $-W_r$. The result is
exactly $T_{h,r}$ since $-G_r-h^\top s\le-W_r$. The last maximum
is a contraction. For any empirical measure $M$ on the common full
set, combining the VC covering bound with the Euclidean linear net gives
$$
 N(t\|G_r\|_{M,2},\{T_{h,r}\},L^2(M))\le (A/t)^V,\qquad 0<t<1
$$
for constants independent of $M,r$. This bound alone suffices in place
of VC. In the zero norm case the class vanishes. Conditional Rademacher
chaining starts at zero, with empirical radius $\|W_r\|_{P_n,2}$.
The [entropy calculation](submodel.md#3-why-the-application-checks-suffice)
bounds the left side of (2) by
$C\sqrt{\|G_r\|_{P,2}\|W_r\|_{P,2}}=o(r)$.

The essential one-sided inequality is
$$
 \boxed{\quad\sup_{\|h\|\le r}\mathbb G_nR_h
 \le \sup_{\|h\|\le r}|\mathbb G_nT_{h,r}|+\sqrt n\, e_r.\quad} \tag{3}
$$
It uses only $P_nD_{h,r}\ge0$. For check 2 substitute $B_h$ for $T_{h,r}$
and its own filling cost. Centering is why the population cost cannot
simply be deleted.

**A distinction from the earlier theorem.** Equation (3) allows a
$\sqrt n\,o(r^2)$ term. It does not prove the earlier uniform-in-$n$
$O(r)$ process hypothesis for the original residual. We absorb the cost
into the quadratic drift in the rate proof itself.

### 3. Rate and sharp upper bound

Since $2\log(1+a/2)\le a$, on $r/2<\|h\|\le r$,
$$
 L_n(h)\le \sqrt n\, r\|Z_n\|
 +\sqrt n\sup_{\|u\|\le r}|\mathbb G_n T_{u,r}|
 +n e_r-cn r^2/4.
$$
Choose the capture radius $b$ small enough that the estimates hold to
$2b$ and $e_r\le cr^2/8$ there. Markov's inequality bounds the chance
that the first two terms exceed $cn r^2/16$ by $O(1/(\sqrt n r))$.
Summing the dyadic shells from $M/\sqrt n$ through $b$ costs $O(1/M)$.
Capture and comparison to truth yield $\sqrt n\hat h_n=O_P(1)$.

Now fix $M$ and take $r=M/\sqrt n$. Put $b_h=h^\top s+T_{h,r}\ge a_h$.
Uniformly, $\sum_i b_h(X_i)$ is bounded above by
$\sqrt n h^\top Z_n-nh^\top I h/4+o_P(1)$ by (1)–(3) and
$P b_h\le-H^2+e_r$. Also $\sum_i W_r(X_i)^2=o_P(1)$ by Markov.
Thus uniformly $\max_i|b_h(X_i)|=o_P(1)$ and
$\sum_i b_h(X_i)^2=nh^\top I h+o_P(1)$ by the score LLN.
Monotonicity allows Taylor expansion at the **filled** ratios even if
an actual density is zero. Therefore
$$
 L_n(h)\le\sum_i 2\log(1+b_h(X_i)/2)
 \le\sqrt n h^\top Z_n-\tfrac12 n h^\top I h+o_P(1).
$$
For check 2 use $b_h=h^\top s+B_h$ here. Compare with a finite mesh
of good fixed rays on a large bounded ball. Their lower expansions
approximate the maximum of $u^\top Z_n-u^\top Iu/2$ to within
$\|I\|$ times half the squared mesh width on the event its maximizer
is in the ball. Sending the mesh width to zero and the radius to infinity
gives the gain and, by strict quadratic curvature, the parameter conclusion.

## A shortcut for normalized likelihoods

Suppose a regular comparison family $p_h$ with the same truth and support
$S$ satisfies the local checks above. Suppose simultaneously on $S$
$$
 q_h\le (1+\epsilon_h)p_h,\qquad 0\le\epsilon_h=o(\|h\|^2).
$$
Keep the exterior or consistency check for the actual fit and the
good-ray leakage condition for $q_h$. No complexity bound on $q_h$ is
required. Indeed the actual log gain is bounded by the comparison gain
plus $n\epsilon_h$. Shrink the rate neighborhood to absorb this into
the negative shell drift, and on root-$n$ balls it is $o(1)$. On each
good ray the $L^1$ distance of the densities is at most
$2(\epsilon_h+Q_h(S^c))=o(\|h\|^2)$ by integrating the positive part.
Thus the corresponding doubled roots differ by $o(\|h\|)$ in $L^2(\mu)$
and the fixed-trial expansions agree by step 1. This argument uses only
the comparison family's upper shell bounds, upper local expansion and
good-ray DQM.

In particular one can delete a fraction $0\le d_h(x)\le1$ from $p_h$ and
renormalize. If $m_h=\int d_h p_h\,d\mu=o(\|h\|^2)$, the multiplier is
$1/(1-m_h)$. The deleted sets can have arbitrarily complicated geometry.
For a radial comparison family the same conclusion follows from check 2.
Use the root of $p_h/(1-m_h)$ as the upper approximation. Its change
from the comparison root is a deterministic $o(\|h\|^2)$ multiplier,
so its residual still has a common $o(r)$ envelope in $L^2(P)$ and
satisfies (2) by the comparison estimate and the linear score bound.
The root filling cost is at most
$2(1-m_h)^{-1/2}\int d_h\sqrt{p p_h}\,d\mu$. By Cauchy–Schwarz the
integral is at most $m_h+\sqrt{m_h}H(P,P_h)=o(\|h\|^2)$.

## Stress tests with an ordinary global maximizer

Take a fair sign $Y$ and independent $U\sim\mathrm{Unif}[0,1]$ as truth
and reference measure. Fit $t\in[-.01,.01]$. The regular comparison
density is $p_t=1+tY$, with $s=Y$, $I=1$. For $t>0$ define
$$
 H_t(u)=(1-2|u-t|/w_t)_+,\qquad
 q_t=(1+tY)\frac{1-d_t H_t(U)}{1-d_t w_t/2}.
$$
Use $q_t=p_t$ for $t\le0$. All widths below are at most $t$,
so the triangle has integral $w_t/2$. All densities are positive and
uniformly bounded above and away from zero. The parameter sections are
continuous even at zero, by eventual disappearance at each fixed $u$.
The sign marginal identifies $t$. Compactness and continuity give an
attained measurable maximum. Compactness, bounded log sections and
dominated convergence of their local oscillations give a uniform LLN
by finite covers. Strict KL separation gives consistency. The classes
are VC-subgraph by definability in the real exponential field (for signs,
split into two pieces). All comparisons use the same versions.

### 1. A strict gain over the radial test

Take $w_t=t^3$ and $d_t=1/2$. The deleted mass is $t^3/4$. The shortcut
applies. Directly, away from the triangle $R_t=O(t^2)$ uniformly and
the downward error is bounded on a set of probability $t^3$. Thus
$W_r=Cr^2$ works in (U+). At $t=u$ the root drop tends to a nonzero
constant as $u\downarrow0$. Any common radial envelope must dominate
$c/u$ near zero, which is not square integrable. Even
$P\sup_{|t|\le r}|R_t|^2\gtrsim r$, far larger than $r^2$.
One can use a countable dense set of parameters and continuity to reach
the same contradiction for separately almost sure radial bounds.

This distinction affects sample expansions. With probability tending to
one some $U_i\in[1/(2\sqrt n),1/\sqrt n]$. At $t=U_i$ the log gain
relative to the regular criterion is at most $\log(1/2)+O(n^{-1/2})$.
Uniform two-sided LAN fails although the ordinary MLE and Wilks limits hold.

### 2. Reverse the sign and a sample point can buy a fixed gain

Replace the minus signs in the triangular factor and its denominator
by plus signs with the same $w_t=t^3$ and $d_t=1/2$. This has ordinary
DQM, pointwise differentiation, VC complexity and the same tiny average
perturbation. Both the root squared error and the absolute first moment
of the bump contribution are $O(t^3)$. At the smallest observed $U_i$,
$t=O_P(1/n)$ and the sign log gain is $o_P(1)$. The log normalizer
cost is $o_P(1)$, while the bump gives at least $\log(3/2)$ with high
probability. Twice the maximized gain therefore cannot approach
$\chi^2_1$, which puts positive mass below $2\log(3/2)$. Candidate-wise
smallness on the positive side is insufficient.

### 3. An arbitrarily small quadratic filling budget can break normality

Return to downward holes. Fix **any** $0<c\le1/4$ and set
$$
 w_t=t^2\log(1/t),\qquad d_t=2c/\log(1/t) .
$$
Now $d_t w_t/2=ct^2$. Pointwise differentiation holds, the positive
remainder is bounded by $Cr^2$ on $|t|\le r$, and DQM holds since
$d_t^2w_t=o(t^2)$. There is no support leakage. Taking $W_r=Cr^2$
large enough to cover the ordinary smooth part, the cost is at most
$(1+o(1))cr^2$ by expanding $2(1-\sqrt{1-d_t H_t})$ uniformly. Thus
even a small fixed multiple in place of little-oh would admit this example.

Write $Z_n=\sum_iY_i/\sqrt n$ and use $v=\sqrt n t$. Uniformly for
bounded $v$,
$$
 L_n(v/\sqrt n)\le F_n(v)+o(1),\qquad F_n(v)=v Z_n-v^2/2+c(v_+)^2.
$$
Here $F_n$ denotes just the quadratic terms. The upper bound is attained
up to $o(1)$ for $v\le0$ and wherever the triangle contains no data.
The deterministic Taylor error on bounded sets is uniform in the signs.

**Empty intervals.** Put $a=1/2$ and $\delta=c/4$. With probability
tending to one there is an empty trial with
$v\in[a+\delta/2,a+\delta]$. Indeed the corresponding interval of centers
has length $\delta/(2\sqrt n)$. Here $n w_t\le(1/5)\log n$ eventually
since $(a+\delta)^2/2<1/5$. Pack at least $C_c\sqrt n/\log n$ disjoint
intervals of length $\log n/(5n)$ with centers in that range. Each is
empty with probability $n^{-1/5+o(1)}$. The empty indicators have
nonpositive pairwise covariance since $(1-2w)^n\le(1-w)^{2n}$ for
common length $w$. Their count has diverging expectation and variance
at most its expectation. Chebyshev proves the claim.

**Every maximizing choice fails the predicted limit.** If
$Z_n>(1-2c)a+\delta$, the best $F_n$ on $[-a,a]$ is at $a$.
At every such empty trial the improvement over $F_n(a)$ is at least
$3\delta^2/8$, since for $x\in[\delta/2,\delta]$ it is at least
$\delta x-x^2/2$. If $Z_n<-a-\delta$, the best on $[-a,a]$ is at
$-a$ and the negative trial $-a-\delta$ improves it by at least
$\delta^2/2$. Thus, for $Z\sim N(0,1)$,
$$
 \liminf_n\Pr(|\sqrt n\hat t_n|>a)
 \ge \Pr(Z>a-3c/4)+\Pr(Z<-a-c/4)>\Pr(|Z|>a).
$$
The last inequality follows from the strictly decreasing normal density
on the positive half-line. This disproves the parameter limit itself.
It also explains why throwing away a negative residual **after centering**
is unsafe. The maximizing trial avoids the holes while retaining the
normalization bonus.

### 4. The deleted-mass shortcut can be conservative

For comparison take $w_t=t$ and $d_t=2ct$ with the same $c$. This
also deletes $ct^2$, but the drop is uniformly $O(t)$ and is zero
eventually for each fixed observation. The old radial criterion holds,
and so does (U+) with the actual supremal absolute error. This example
only violates the simple deleted-mass shortcut. It is the expense of
filling the **uncontrolled** part that matters.

### 5. What else can still fail?

The [support atom](submodel.md#drop-leakage-control-entirely-the-limit-covariance-changes)
passes (U+) on $S$ with a smooth error but violates the good-ray check.
The [half-bin model](../ordinary-stress.md#3-central-control-alone-fails-even-with-one-continuous-parameter)
passes (U+) with no filling cost and breaks Wilks without complexity
control. The [escaping curve](submodel.md#drop-recovery-even-an-exact-global-fit-escapes)
passes the local checks and fails capture. No conclusion here removes
those separate obligations.

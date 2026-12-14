# Stability across scales and moving centers

[Programme](README.md) · [Comparison and compactness](tangents.md) ·
[Sources and proof status](sources.md) · 14 December 2026

A limit at one law describes what we see when we keep centering
there. How much of the answer survives if we change the sample
size or move the center? We will specify the allowed changes each
time. In particular, **stability under moving centers** asks whether
we can use the same limiting experiment at nearby truths. This is a
strong requirement. A changing but predictable family of limits can
also be useful for inference.

## What counts as the same answer?

Write $\mathcal E_n(P)$ for the entire space of laws magnified by
$\sqrt n$ in Hellinger distance, centered at $P$, with observation
$Q^{\otimes n}$ at $Q$. Use the [pointed comparison](tangents.md#comparing-neighborhoods-with-different-points)
on every bounded radius, including its small slack at the boundary.
Match the centers and nearby hypotheses with small distance distortion.
Require one simulation in each direction working to small total
variation error **simultaneously** over those matches. Limits have
compact closed balls. Two answers count as the same if a pointed
isometry identifies their experiments up to zero Le Cam distance
on bounded sets.

For intuition, a simulation with error $\epsilon$ lets us transport
any randomized rule with loss in $[0,1]$ at a cost of at most
$\epsilon$ in risk at each matched hypothesis, provided the loss
agrees across the match. This follows by composing the rule with
the simulation and applying the definition of total variation.
The simulations may depend on the center. We have yet to construct
one procedure for an unknown center.

Here are three distinct questions at $P$.

| What changes? | What must converge to the same pointed answer? |
|---|---|
| Scale | $\mathcal E_n(P)$ along all integer sample sizes |
| Center within sampling distance | $\mathcal E_n(P_n)$ whenever $\sqrt n H(P_n,P)$ stays bounded |
| Center at any speed | $\mathcal E_n(P_n)$ whenever $H(P_n,P)\to0$ |

Each successive requirement implies the preceding one. The
[examples below](#one-metric-and-many-experiments) separate them.
The [generic stability theorem](#where-is-stability-automatic)
shows that when all fixed limits exist in a complete model, all
three answers agree at a topologically large set of laws.

## How far can the center move?

Suppose $\mathcal E_n(P)$ converges to $(T,d,o,F)$. Then

* If $\sqrt n H(P_n,P)\to0$, the same answer follows automatically.
* If $\sqrt n H(P_n,P)$ stays bounded, all possible subsequential
  answers, allowing the sequence of centers to vary, are precisely
  $(T,d,x,F)$ for $x\in T$.
* Consequently stability within sampling distance holds **if and
  only if** the symmetries of the experiment act transitively on
  $T$. Here a symmetry is a surjective isometry preserving the
  experiment up to equivalence on bounded sets.

**Proof.** Match the new centers in expanding relations. Their
partners have a convergent subsequence by properness. If the partners
tend to $x$, add the pair $(P_n,x)$ along this subsequence. Distortion
increases by at most the distance of the old partner to $x$, and
the added simulation error is at most $\sqrt2$ times that distance
by the [continuity estimate](tangents.md#compactness-theorem).
Restrict from a larger ball to the two new radius $R$ balls, retaining
pairs with at least one coordinate inside. This proves convergence
after recentering. Every $x$ can be obtained by choosing its row
matches. For a vanishing displacement only $o$ can occur. In the
bounded case the pointed answers agree precisely when each $x$ is
the image of $o$ under a symmetry. If all such limits agree, any
subsequence on which comparison fails at some fixed radius would
have a further converging subsequence, a contradiction.

For example the [coin at all tails](gaussian.md#a-coin-with-two-geometrically-identical-ends)
has a full limit, a ray with a Poisson count. Moving the center one
unit into the ray puts it at a point whose removal disconnects the
ray. No isometry sends the endpoint there. The limiting experiment
as an unpointed family stays the same, while the position of the
truth in it changes.

## Where is stability automatic?

**Generic stability theorem.** Suppose the space $X$ of laws is
complete in Hellinger distance and the joint limit $U(P)$ along all
sample sizes exists at **every** fixed $P\in X$. Then there is a
dense countable intersection of open sets $G\subseteq X$ such that
$$
 P\in G,\quad P_n\in X,\quad H(P_n,P)\to0
 \quad\Longrightarrow\quad \mathcal E_n(P_n)\longrightarrow U(P).
$$
In particular the symmetries of $U(P)$ act transitively for $P\in G$.
The exceptional set is meagre. This says nothing about its measure
or about worst-case coverage. The assumption includes points added
in taking a completion if they belong to $X$.

**Proof.** Say two pointed problems agree to $\epsilon$ on radius
$R$ if the comparison above has radius slack, distortion and
simulation errors all at most $\epsilon$. Two elementary facts
allow the usual Baire category argument to work without choosing a
metric on the class of problems.

1. Comparisons on radius $R+1$ compose on radius $R$ with errors
   added, provided the sum is less than one. Follow matches in
   either direction from each radius $R$ ball. Distortion relative
   to the center bounds each intermediate radius by $R$ plus the
   accumulated error. Keep only chains starting or ending inside
   radius $R$. Compose the kernels using contraction in total
   variation.
2. At fixed $n$, $\mathcal E_n(P)$ and $\mathcal E_n(Q)$ agree on
   every radius to $\sqrt{2n}H(P,Q)$. Use identity matches on the
   union of the two balls and add the pair $(P,Q)$. Its distance
   distortion and radius excess cost at most $\sqrt n H(P,Q)$.
   The identity simulation costs at most $\sqrt{2n}H(P,Q)$ on
   that pair and zero on the others.

For each integer $l\ge1$ use $\epsilon=1/(10l)$. Let $B_N$ be the
set of centers where all pairs of rows $n,m\ge N$ agree to
$\epsilon$ on radius $l+1$. Their union covers $X$ by pointwise
convergence, composing through the limit on a larger ball.
The open set
$$
 G_l=\bigcup_N \operatorname{int}\overline{B_N}
$$
is dense. Otherwise some nonempty open set would be covered by
countably many relatively closed sets with empty relative interior,
contrary to Baire's theorem.

Fix $P\in G_l$ and choose $N$ with a neighborhood of $P$ inside
$\overline{B_N}$. For $P_n\to P$ and sufficiently large $n$, pick
$Q_n\in B_N$ so close to $P_n$ that the fixed-row comparison in
step 2 costs at most $\epsilon$ in rows $n$ and $N$. Then $Q_n\to P$.
Likewise pick $S_n\in B_N$ close enough to $P$ for those same
two rows. Now compare in both directions along
$$
 \begin{aligned}
 \mathcal E_n(P_n)&\ \leftrightarrow\ \mathcal E_n(Q_n)
 \ \leftrightarrow\ \mathcal E_N(Q_n)
 \ \leftrightarrow\ \mathcal E_N(S_n)\\
 &\ \leftrightarrow\ \mathcal E_n(S_n)
 \ \leftrightarrow\ \mathcal E_n(P)
 \ \leftrightarrow\ U(P).
 \end{aligned}
$$
Each comparison costs at most $\epsilon$ on radius $l+1$
eventually. The middle comparison uses that $N$ is now fixed
and both approximants tend to $P$. The last uses convergence at
$P$. Step 1 gives total error at most $6/(10l)$ on radius $l$.
Intersect the $G_l$ and let $l$ grow. This proves the theorem.

The same argument works relative to any Baire set of centers where
the fixed limits exist, with the approaching centers restricted to
that set. The transitivity conclusion uses access to all nearby
centers in the model. For example, restricting the allowed centers
to a face may exclude motion into the interior.

## How many scales must we check?

**Two sequences suffice.** At a fixed law, convergence of the joint
metric and statistical problems along $2^j$ and along $3^k$ is
necessary and sufficient for convergence along all sample sizes.
There is no need to assume the two limits agree. The same result
holds for any two integer bases above one with irrational ratio of
logarithms.

**Change of scale.** Suppose $\mathcal E_{n_j}(P)$ converges to
$(T,d,o,F)$ and $m_j/n_j\to a\in(0,\infty)$. Then
$\mathcal E_{m_j}(P)$ converges to a limit determined solely by
$a$ and the original answer. Its metric is $\sqrt a\,d$. On any
finite list of labels its weighted affinities are those of $F$
raised to the power $a$.

Indeed the original expanding matches work after rescaling, choosing
a larger starting radius if needed. The [compactness argument](tangents.md#the-statistical-argument)
gives further statistical limits with these matches along every
subsequence. Take fixed matched labels. Their one-observation
weighted affinity $b_j$ gives product affinities $b_j^{n_j}$ and
$b_j^{m_j}=(b_j^{n_j})^{m_j/n_j}$. Passing to the limit is valid
by continuity and data processing in both directions. The
[identification theorem](../evaluations/2026-12-14-tangent.md#weighted-affinities-and-compact-parameter-sets)
uses every weight vector, including those on faces. It gives
uniqueness on finite lists and hence on bounded sets by finite nets.
Thus all subsequences give the same answer, proving the assertion.
This argument only needs the existence of the starting limit.

**Proof of the two-sequence test.** Call the limits along powers
of two and three $U$ and $V$. For every $a\in[1,2]$ choose
$j,k\to\infty$ with $3^k/2^j\to a$. This follows from density
modulo one of $k\log_2 3$ since the logarithm is irrational.
The change of scale from $U$ by $a$ therefore gives $V$ for every
such $a$, including $a=1$. For arbitrary $n\to\infty$ take
$j=\lfloor\log_2 n\rfloor$. Extract a subsequence on which $n/2^j$
converges in $[1,2]$. Its answer must be $V$. This works on every
subsequence, proving full convergence.

### A sufficient bound without knowing the limit

Assume the [compactness condition](tangents.md#compactness-theorem)
or just subsequential compactness at this center. For each base
$b=2,3$ and each fixed $R$, compare successive rows at $b^j$ and
$b^{j+1}$ on radius $R+1$. If the radius slack, distortion and
two simulation errors are all bounded by $\epsilon_j$ with
$\sum_j\epsilon_j<\infty$ for that base and radius, the full
sequence converges.

Start where the remaining sum is less than one. By step 1 of
the [preceding proof](#where-is-stability-automatic), the error
between any two rows in that tail on radius $R$ is at most the
tail sum. To compare to a subsequential limit,
compose through an arbitrarily late converging row, working with
one extra unit of initial radius throughout. This proves convergence
along each base, and the two-sequence test applies.

Just having successive errors tend to zero is insufficient. In
the [rotating arc](gaussian.md#one-metric-tangent-and-a-continuum-of-statistical-tangents)
the angle changes by $o(1)$ under each fixed multiplication of
sample size. The common radius labels and the sufficient sums
therefore give vanishing comparison errors on bounded sets, yet
the angle has a continuum of accumulation points.

## One metric and many experiments

We can see all three distinctions in a single construction. The
observation combines a random interval and Gaussian white noise.
Moving along the model divides a displacement between these two
observations. **The entire Hellinger metric is independent of how
we divide it.**

Let $a:\mathbb R\to\mathbb R$ be nondecreasing and 1-Lipschitz,
$a(0)=0$, and put $b(t)=t-a(t)$. Write $w_r$ for the signed
indicator from zero to $r$, positive on $(0,r]$ if $r>0$ and
negative on $(r,0]$ if $r<0$. Under law $P_t$ observe independently

* $[a(t)-E_1,a(t)+E_2]$ with independent unit exponential gaps,
* a Gaussian shift of mean $\sqrt8\,w_{b(t)}$ with unit noise in
  the coordinates of an orthonormal basis of $L^2(\mathbb R)$.

The interval density on intervals containing its location equals
the exponential of minus the interval length. Integrating over
intervals containing both locations gives affinity
$e^{-|a(t)-a(u)|}$. The Gaussian affinity is $e^{-|b(t)-b(u)|}$
since $\|w_r-w_s\|^2=|r-s|$. Both functions are nondecreasing, so
$$
 \rho(P_t,P_u)=e^{-|t-u|},\qquad H^2(P_t,P_u)=1-e^{-|t-u|}.
$$
At **every** sequence of centers $P_{t_n}$ the metric tangent is
the real line with distance $\sqrt{|h-k|}$ and origin zero. Indeed
use $t=t_n+h/n$. The magnified distances are
$\sqrt{n(1-e^{-|h-k|/n})}$, tending uniformly on bounded sets to
the stated distance, with bounded radii implying bounded $h$.

### Exact reduction of the observations

Define the functions
$$
 A_n(h)=n\{a(t_n+h/n)-a(t_n)\}.
$$
At sample size $n$ the experiment on the labels $h$ is exactly
equivalent to one observation of the above form with $a$ replaced
by $A_n$ and $b(h)$ by $h-A_n(h)$.

For the intervals take the intersection, subtract $a(t_n)$ and
multiply by $n$. The two minimum gaps are independent exponentials
of rate $n$. To invert, undo the scaling and translation. For
each end independently pick a uniform index attaining that extreme
and add independent outward unit exponential gaps to the other
endpoints, by memorylessness. For the normals take the scaled sum,
subtract its mean at the center and use the unitary change
$g(s)\mapsto n^{-1/2}g(b(t_n)+s/n)$. This sends the mean difference
to $\sqrt8\,w_{h-A_n(h)}$. Gaussian residuals allow inversion. The
change of basis can equivalently be justified by equality of the
Gaussian Gram matrices on finite sets and finite nets on each ball.

The functions $A_n$ are nondecreasing, 1-Lipschitz and vanish at zero.
Every subsequence has a further locally uniformly converging
subsequence by Arzelà–Ascoli. If $A_n\to A$ locally uniformly, the
limit experiment is the one with split $A$. Indeed at label $h$
the two reduced laws have affinity $e^{-2|A_n(h)-A(h)|}$, so their
total variation distance is at most $2\sqrt{|A_n(h)-A(h)|}$.

The split can be recovered up to reflection. The mass under $h$
singular to the law at $k$ equals
$$
 1-e^{-|A(h)-A(k)|}.
$$
It is the probability that the interval misses the other location.
Gaussian shifts here are mutually absolutely continuous. This mass
is invariant under equivalence by the limit of binary weighted
affinities as the weight on $k$ decreases to zero. The only pointed
isometries are identity and reflection, since squaring the distance
recovers ordinary Euclidean distance. Monotonicity and $A(0)=0$
therefore identify $A$ up to $A(h)\mapsto-A(-h)$. Reflection really
does give equivalence by reflecting the intervals and changing the
Gaussian coordinates.

### An exact criterion for each kind of stability

At a fixed $t$ the three questions now have elementary answers.

| Requirement | Necessary and sufficient condition on $a$ at $t$ |
|---|---|
| Full sequence at the fixed center | Both one-sided derivatives exist |
| Same limit for all centers within sampling distance | The ordinary derivative exists |
| Same limit for all centers tending to $t$ | The strict derivative exists |

The **strict derivative** $p$ means that
$(a(v)-a(u))/(v-u)\to p$ whenever $u,v\to t$ and $u\ne v$.
In particular the two endpoints of the secant can move independently.

**Fixed center.** One-sided derivatives give locally uniform
convergence to $A(h)=p_+h$ for $h\ge0$ and $A(h)=p_-h$ for $h<0$
by the Lipschitz bound. Conversely, if the pointed experiment
converges, at most two functions can be subsequential limits, by
identification up to reflection. For $t_n=t$,
$$
 \sup_{|h|\le R}|A_{n+1}(h)-A_n(h)|\le 2R/(n+1).
$$
Two distinct limits would differ at some $h$. Steps tending to
zero would force an intermediate accumulation value there, giving
a third function by compactness. So $A_n$ converges. Its values at
$1,-1$ give the one-sided slopes along steps $1/n$. Arbitrary
positive steps between $1/(n+1)$ and $1/n$ give the same limits
by the Lipschitz bound and the ratio tending to one.

**Within sampling distance.** The limit for equal slopes is
homogeneous under translations by the interval and Gaussian
changes above. Unequal slopes make zero the unique point where
the left and right local rates of singular mass differ. An
experiment symmetry must preserve this point. Apply the
[recentering theorem](#how-far-can-the-center-move).

**At any speed.** Strict differentiability gives $A_n(h)\to ph$
locally uniformly for every $t_n\to t$. Conversely the previous
step gives a common slope $p$. The linear function $ph$ is fixed
by reflection, hence every such sequence has $A_n\to ph$. Given
$u_j<v_j$ approaching $t$, take integers $n_j$ nearest to
$1/(v_j-u_j)$ and centers $u_j$. Then $h_j=n_j(v_j-u_j)\to1$
and the secant slopes equal $A_{n_j}(h_j)/h_j\to p$ with these
centers. We may extract strictly increasing sample sizes on any
putative violating subsequence. This proves the criterion.

### Three ways a stronger conclusion can fail

* **One sequence of scales can miss oscillation.** Take
  $a(t)=t(1/2+\cos(2\pi\log_2|t|)/32)$ off zero, with $a(0)=0$.
  Its derivative differs from $1/2$ by at most
  $(1+2\pi/\log 2)/32<1/2$ off zero. At zero the split is exactly
  the same function at every $n=2^j$. Along $n=3\cdot2^{j-1}$
  the cosine acquires a different phase. Already the singular mass
  at $h=1$ differs, and reflection leaves both odd functions fixed.
* **A fixed limit can distinguish its origin.** Take
  $a(t)=\max(t,0)$ at zero. The negative side uses only Gaussian
  displacement, the positive side only interval displacement.
  Recenter inside either side and the location of the change moves.
* **Even homogeneous limits at every fixed law can fail for moving
  centers.** Let $s_j=2^{-j}$, $r_j=s_j^2/8$ for $j\ge1$. Put a
  continuous trapezoidal bump of height one on each
  $[s_j-r_j,s_j+r_j]$, equal to one on the central half and
  linear down to zero on the outer quarters. Let $a(t)$ be the
  integral from zero to $t$ of the sum of these disjoint bumps.
  At zero $a(t)=O(t^2)$ as $t\downarrow0$, by summing the widths
  for $s_j\le2t$. It is zero on the negative side. Thus $a$ is
  differentiable everywhere with derivative zero at zero and one
  at $s_j$. At zero the limit is purely Gaussian. Take $n_j=2^{3j}$
  and center at $s_j$. Since $n_jr_j\to\infty$, on every fixed
  bounded set eventually $A_{n_j}(h)=h$. The limit now observes
  only a random interval, after dropping common noise. The centers
  approach zero but their magnified distances from zero diverge.

The last example is the reason to specify the speed of approach.
Even the metric of the entire model and all its moving metric
tangents cannot reveal these changes in the observation. The [complete list of limits](accessible.md#all-limits-in-the-interval-and-gaussian-example)
includes the transition between the two extremes and its effect on
optimal testing error.

### Checking the moving centers

Run `python3 dev/research/geometry/check_tangents.py` from the
repository root. The [check](check_tangents.py) integrates the
trapezoids using rational arithmetic. Compare $h=1$ against $h=0$
at sample size $n=2^{3j}$ with $j\ge4$. The product affinity is
exactly $e^{-1}$ for both centers. At zero, $1/n$ is the midpoint
of bump $3j$, so the area up to it equals half that bump's area
plus the geometric tail. This gives $na(1/n)=5/(32n)$. At $s_j$
the displacement lies entirely in the plateau and the corresponding
increment is one. At $n=262144$ the probabilities under the alternative
of an interval excluding the center are approximately $0.000000596$
and $0.632121$, respectively.

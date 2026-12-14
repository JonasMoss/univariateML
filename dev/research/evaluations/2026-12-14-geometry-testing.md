# From an endpoint modulus to honest confidence sets

14 December 2026 · Written argument · [Geometry programme](../geometry/README.md)

A two-point bound can yield inference even when maximizing the likelihood
fails. Here is a sufficient metric condition and a proof with deliberately
conservative constants. We use the testing approach of Le Cam and Birgé,
with a bounded square-root contrast as in robust testing
(see the [literature notes](2026-12-14-geometry-literature.md)).
There is no novelty or practical calibration claim for this construction.

Write $H^2(P,Q)=1-\int\sqrt{pq}$ for probability densities with respect to
a common measure. A confidence set for laws gives a parameter set by taking
the entire inverse image. Any nonidentifiability must survive that step.

## Endpoint packing bound

Consider a compact identifiable parameter patch with one moving endpoint
coordinate $b$ and $k$ other coordinates $v$, one of which is the edge
exponent $a\in[a_-,a_+]$, with $a_->0$. A fixed exponent also works.
Assume the map to laws is continuous, with the following uniform comparison
for all sufficiently close pairs, writing $t=|b-b'|$,
$$
 H^2(P_{b,v},P_{b',v'})\asymp \|v-v'\|^2+\Psi_a(t),\qquad
 \Psi_a(t)=t^a+t^2 I_a(t),\qquad I_a(t)=\int_t^1 x^{a-3}\,dx . \tag{1}
$$
Use zero at $t=0$ for the modulus. These are the hypotheses supplied by
the [moving-edge result](2026-12-14-geometry-edge.md) on its identifiable
compact patches. In power beta use **log endpoint** for $b$ here.

For every $0<m<\min(2,a_-)$ there is a finite constant $C$ such that
every $H$-ball of radius $r$ in the patch contains at most
$$
 C(r/\varepsilon)^{k+2/m}                                      \tag{2}
$$
points separated by more than $\varepsilon$, for $0<\varepsilon\le r$.
This is an upper bound. It need not be the sharp dimension.

**Proof.** Replace $\Psi_a$ by $F_a(t)=t^2(1+I_a(t))$ on $0<t\le1$.
The inequality $t^a\le t^2+2t^2 I_a(t)$ follows from
$t^{a-2}=1+(2-a)I_a(t)$. For $t\le1/2$ the integral over $[1/2,1]$
is bounded below uniformly, and for $t\ge1/2$ use $t^a\gtrsim t^2$.
This gives uniform equivalence. Also $F_a'(t)=t(1+aI_a(t))>0$.
For $0<s\le1$ split the integral at $t$ to obtain
$$
 F_a(st)=s^2F_a(t)+t^a s^2 I_a(s)\le C_m s^m F_a(t),           \tag{3}
$$
since $I_a(s)\le I_m(s)\le s^{m-2}/(2-m)$. At a fixed scale $t$,
$F_{a'}(t)/F_a(t)$ lies between $t^{|a-a'|}$ and $t^{-|a-a'|}$.

By compactness and injectivity, small $H$-balls have uniformly small
parameter diameters. Center one at $(b_0,v_0)$ with exponent $a_0$.
By (1), every point satisfies $\|v-v_0\|\le C_1r$ and
$|b-b_0|\le T=F_{a_0}^{-1}(C_2r^2)$ for suitable fixed constants.
By (3) applied at scale one, $T\gtrsim r^{2/m}$. Hence
$r|\log T|$ is bounded. Throughout this ball $F_a(T)\lesssim r^2$,
even when $a_0$ drifts through two. Divide the box into cells of side
$c\varepsilon$ in $v$ and $cT(\varepsilon/r)^{2/m}$ in $b$. By (3)
and (1) each occupied cell has diameter at most $\varepsilon$ for
$c$ small enough. Counting cells gives (2). Comparing exponents at
the **coarse** scale $T$ before refining avoids a factor involving
$r|\log\varepsilon|$, which need not be small. A fixed finite cover by
small balls gives (2) for larger $r$, enlarging $C$ if necessary. $\square$

### Intrinsic dimension on a full box

For a nondegenerate compact rectangular patch with all $k+1$ parameters
varying, (1) gives a sharp conclusion about geometry alone. The infimum
of admissible exponents in a uniform bound (2), the **Assouad dimension**,
is
$$
 k+\frac{2}{\min(2,a_-)} .
$$
Indeed the upper bound follows by taking $m$ up to the threshold.
If $a_-<2$, fix any $q$ strictly between $a_-$ and $\min(2,a_+)$
and take a small subbox with $a\le q$. At every pair there,
$H\gtrsim\|v-v'\|+|b-b'|^{q/2}$. Independent grids of respective
steps $C'\varepsilon$ and $(C'\varepsilon)^{2/q}$ pack at least
a constant times $\varepsilon^{-(k+2/q)}$ points in a fixed ball.
Let $q\downarrow a_-$. If $a_-\ge2$, the Euclidean grid lower bound
follows from $F_a(t)\ge t^2$. For a held exponent the proof is the
same with $a_-=a_+=a$ and $q=a$ when $a<2$, counting only the
remaining $k$ nuisance coordinates. This dimension is an infimum,
so it can miss the critical logarithm. At held $a=2$ the endpoint
interval alone requires order $\varepsilon^{-1}\sqrt{\log(1/\varepsilon)}$
balls at scale $\varepsilon$ on a fixed short interval, by inversion
of $t\sqrt{1+\log(1/t)}$.

## A uniform finite-sample bound

Let a totally bounded class of laws satisfy (2) with constants $C,D$
in place of $C,k+2/m$. Assume iid sampling from a law $R$ in the class.
Fix a maximal set of points separated by more than $\delta=n^{-1/2}$,
which is finite and covers at radius $\delta$. Use any deterministic order.

For two distinct net points $P,Q$, put $d=H(P,Q)$ and
$$
 T(x)=\frac{\sqrt q-\sqrt p}{\sqrt q+\sqrt p}(x),
 \qquad M=\tfrac12(E_PT+E_QT),
$$
with $0/0=0$. Choose $Q$ when the sample mean exceeds $M$ and $P$
otherwise. Each pair plays once. For either side, if $R$ is within
$d/10$ of that side, the probability of losing is at most
$\exp(-nd^2/32)$.

Indeed $|T|\le1$, $E_QT-E_PT=2d^2$ and $E_PT^2\le2d^2$.
Writing $\eta=H(R,P)$ and expanding the density difference through
its square roots gives
$$
 |E_RT-E_PT|\le 4d\eta+2\eta^2,\qquad
 (E_RT^2)^{1/2}\le\sqrt2(d+\eta).
$$
Thus for $\eta\le d/10$ the margin is at least $d^2/2$, the variance
is at most $3d^2$ and centered observations are bounded by 2. Bernstein's
inequality gives the stated bound. Exchanging the sides handles the
other case, including a possible tie.

For each net point record its largest distance to any opponent beating it,
or zero if undefeated. Let $\widehat P$ minimize that number, breaking
ties by the chosen order. Fix a covering point $P_0$ within $\delta$ of
$R$. For $u\ge10$, the probability that some opponent farther than
$u\delta$ beats $P_0$ is at most
$$
 B(u)=\sum_{j\ge0} C(2^{j+1}u)^D\exp(-4^j u^2/32),              \tag{4}
$$
by shells and (2). On the complementary event both $P_0$ and $\widehat P$
have largest defeat distance at most $u\delta$. Their mutual contest
forces their distance to be at most $u\delta$. Consequently
$$
 \inf_R P_R^n\{H(R,\widehat P)\le(1+u)/\sqrt n\}\ge1-B(u).     \tag{5}
$$
The event is measurable since the net is fixed and finite.
For any target error $\beta>0$ choose $u$ with $B(u)\le\beta$,
possible by the exponential tail. Equation (5) supplies an honest lower
coverage bound, with no asymptotic exchange of supremum and limit.

## Power beta with both parameters unknown

Take $X/b_*\sim\mathrm{Beta}(1,a)$ with **physical** endpoint $b_*>0$
and unknown $a$ in a specified compact positive interval. All endpoint
scales can be covered. With $n\ge2$ use the maximum $M_1$ of the first
$l=\lfloor n/2\rfloor$ observations. Uniformly,
$$
 P\{b_* > eM_1\}=[1-(1-e^{-1})^a]^l
 \le [1-(1-e^{-1})^{a_+}]^l .
$$
If this bound exceeds $\beta/2$ return the entire parameter space.
Otherwise divide the independent remaining data by $M_1$ and apply
(5) to the fixed patch $0\le\log(b_*/M_1)\le1$, with error $\beta/2$.
Undo the scaling of the resulting ball intersected with the patch.
Conditioning on the first sample and adding the two failure probabilities
gives coverage at least $1-\beta$ uniformly in both parameters.

On the coverage event, for large $n$ every reported candidate has
shape error $O(n^{-1/2})$ and log endpoint error at most
$F_a^{-1}(C_\beta/n)$ by the triangle inequality and (1), evaluated
at the **true** exponent. In particular the endpoint scales for fixed
$a$ are $n^{-1/a}$ below two, $(n\log n)^{-1/2}$ at two and $n^{-1/2}$
above two. The inverse formula remains valid for sequences. There is
no switch on an estimated exponent. The construction can include
$a<1$, where contact makes ordinary likelihood maximization problematic.

These local orders cannot generally be improved by honest sets. Fix
$\beta<1/2$ and choose a second law at the same shape and log endpoint
distance $F_a^{-1}(c/n)$ from the first. By scale invariance and (1),
$nH^2\le Cc$. The product affinity identity and Cauchy–Schwarz bound
the total variation distance of the two sample laws by $\sqrt{2Cc}$.
Under the first law any uniformly honest set contains both points
with probability at least $1-2\beta-\sqrt{2Cc}$, positive for small
fixed $c$. The same argument with a shape displacement of order
$n^{-1/2}$ applies wherever that coordinate can move. This lower
bound concerns diameter with positive probability.

**Limits of the result.** The packing constants, net and test thresholds
must be available to run the procedure. Existence of finite constants in
(1) does not supply numerical values. Exhaustive pair testing can be
expensive. This gives a mathematical benchmark for width and coverage.
Sharp calibration of an implementable likelihood method, including the
[drifting-shape regime](2026-12-14-geometry-transition.md), is a separate
question.

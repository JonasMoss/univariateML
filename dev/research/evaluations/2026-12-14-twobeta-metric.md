# Two moving beta endpoints in Hellinger distance

Written theorem and proof, 14 December 2026 ·
[One moving edge](2026-12-14-geometry-edge.md) ·
[Testing construction](2026-12-14-geometry-testing.md) ·
[Local likelihood branches](2026-12-13-beta-edges.md)

**Result.** On each compact positive shape rectangle, the two endpoints
have separate resolutions, each controlled by its adjacent shape.
A shape crossing one can destroy a likelihood maximum without a
transition in the form of the Hellinger modulus. The metric transition
is at two. We give a confidence set attaining both endpoint orders and
the two shape orders simultaneously, allowing arbitrary locations and
positive widths. The construction is a mathematical benchmark. No Lean
verification, calibrated numerical routine or claim of optimal constants
for inference is made.

## Coordinates and uniform comparison

Take the [nonstandard beta](../../../univariateML-cpp/include/cppunivariate/distributions/nsbeta/README.md)
with shapes $p=(p_1,p_2)$ in $K=[a_1,A_1]\times[a_2,A_2]\subset(0,\infty)^2$
and endpoints $l<r$. Write $w=r-l$. Normalize **both** laws of a pair
by the same map $x\mapsto(x-l)/w$. The reference support is $[0,1]$.
Write the other endpoints as $[-h_1,1+h_2]$ in these units, so
$h_1=(l-l')/w$, $h_2=(r'-r)/w$. Put $u=p'-p$, $y_1=x$, $y_2=1-x$,
$W=1+h_1+h_2$, $C(p)=1/B(p_1,p_2)$ and $D(p)=p_1+p_2-1$.
For general shape $p$ the density on the shifted open interval is
$$
 f_{h,p}(x)=C(p) W^{-D(p)}
       (y_1+h_1)^{p_1-1}(y_2+h_2)^{p_2-1}.
$$
Use zero off it. Values on the endpoints do not affect the laws.
Denote the two laws by $P=P_{0,p}$ and $Q=P_{h,p'}$ and use
$H^2(P,Q)=1-\int\sqrt{f_{0,p}f_{h,p'}}$.

For $0<t\le1$ set
$$
 J_a(t)=\int_t^1 z^{a-3}\,dz,\qquad
 \Psi_a(t)=t^a+t^2J_a(t),\qquad F_a(t)=t^2(1+J_a(t)).
$$
Take $\Psi_a(0)=F_a(0)=0$. The two moduli are uniformly comparable
for exponents in compact positive intervals. $F_a$ is strictly
increasing. See the [packing argument](2026-12-14-geometry-testing.md#endpoint-packing-bound).

**Theorem 1.** Uniformly for $\|h\|+\|u\|$ sufficiently small,
$$
 H^2(P,Q)\asymp\|u\|^2+\sum_{j=1}^2 \Psi_{p_j}(|h_j|).          \tag{1}
$$
The comparison constants depend only on $K$. One can use either
member of the pair as the reference. This also describes every
sufficiently small Hellinger ball, uniformly in its center.
Holding any coefficients fixed restricts the comparison to that slice.

## Sharp leading form

Take any sequence of pairs with $p\to k\in K$ and $h,u\to0$. Partition
the indices $j$ according as $k_j<2$, $k_j=2$ or $k_j>2$, and let
$R=\{j:k_j>2\}$. For $0<a<2$ define
$$
 K_0(a)=\frac{1}{a}+
 \int_0^\infty\left[(1+z)^{(a-1)/2}-z^{(a-1)/2}\right]^2dz .
$$
Define $\mathcal I$ at $P_{0,k}$ as the covariance of the two
shape scores and the outward endpoint scores for $j\in R$,
$$
 S_{p_j}=\log y_j-E_k\log y_j,\qquad
 S_{h_j}=(k_j-1)/y_j-D(k).
$$
Write $z=(u,(h_j)_{j\in R})$ in this order, and $t_j=|h_j|$. Then
$$
 \begin{aligned}
 8H^2(P,Q)={}&z^T\mathcal I z\\
 &+4C(k)\sum_{k_j<2}K_0(k_j)t_j^{p_j}\\
 &+C(k)\sum_{k_j=2}t_j^2 J_{p_j}(t_j)
     +o\!\left(\|u\|^2+\sum_j\Psi_{p_j}(t_j)\right).          \tag{2}
 \end{aligned}
$$
Use zero when an endpoint is unchanged. The varying exponents
$p_j$ must be retained inside the powers and integrals. The two
approaches to two need not occur at comparable speeds.

For the entries of $\mathcal I$ put $s=k_1+k_2$ and $D=s-1$.
Write $\psi_1$ for the trigamma function. Include only entries
whose endpoint indices occur in $R$.
$$
 \begin{aligned}
 \mathcal I_{p_i p_j}&=\mathbf1_{i=j}\psi_1(k_i)-\psi_1(s),\\
 \mathcal I_{h_i p_i}&=-k_{3-i}/(k_i-1),&
 \mathcal I_{h_i p_{3-i}}&=1,\\
 \mathcal I_{h_i h_i}&=D k_{3-i}/(k_i-2),&
 \mathcal I_{h_1 h_2}&=-D .
 \end{aligned}
$$
Indeed differentiate $E_k[y_1^v y_2^w]=B(k_1+v,k_2+w)/B(k_1,k_2)$
at zero and the required negative integer shifts, using the gamma
recurrence. These scores are centered. A vanishing linear combination
holds everywhere in $(0,1)$ by continuity. Multiplying by $y_j$ and
taking the limit at the corresponding edge kills all but that pole.
The remaining logs are independent modulo constants by their separate
divergences. This proves positive definiteness, also when $R$ is empty.

### Proof of (2)

Write $q_{h,p}=\sqrt{f_{h,p}}$ as an element of $L^2(dx)$.
Separate the change in shape at the final endpoints from the endpoint
change at the initial shape. The former is
$$
 q_{h,p+u}-q_{h,p}
 =\tfrac12 q_{0,k}\sum_j u_j S_{p_j}+o_{L^2}(\|u\|).
$$
At fixed support the derivative in shape is continuous by integrable
bounds using powers with positive shape lower bounds times log squares.
Transport to the final support by the unitary translation and dilation
$g(x)\mapsto W^{-1/2} g((x+h_1)/W)$. This operator converges strongly
to the identity by approximation with continuous compactly supported
functions, giving the asserted expansion.

Split the remaining change into two differences $D_1,D_2$, shifting
first the left endpoint and then the right. In each step the opposite
endpoint is fixed for that pair. Near the moving endpoint, in distance
$y$ from its current position, the root takes the form
$$
 y^{(p_j-1)/2}\sqrt{C(p)}\,W^{-D(p)/2}
              (W-y)^{(p_{3-j}-1)/2},
$$
with $W$ now the current width. The factor after the power has limit
$\sqrt{C(k)}$ as $y\to0$ and the parameters converge, with bounded
first derivatives in $W,y$ on $0\le y\le1/4$ for all large indices.
Away from the moving edge the change in root has norm $O(t_j)$
uniformly even for a subunit opposite exponent. Indeed on the common
support a fixed distance from the moving edge its log derivative
in that endpoint is bounded, and integration uses the unit norm of
each intermediate root. The opposite support boundary stays fixed
throughout that step.

Consequently the strip and common-interval integrals in
[the one-edge proof](2026-12-14-geometry-edge.md#proof-and-leading-constants)
apply along these sequences. For $k_j<2$ they give
$\|D_j\|_2^2\sim C(k) K_0(k_j)t_j^{p_j}$ and for $k_j=2$ they give
$\|D_j\|_2^2\sim C(k)t_j^2 J_{p_j}(t_j)/4$ on indices with $t_j>0$.
In both cases the normalized difference concentrates at its own edge.
Its norm outside any fixed neighborhood there tends to zero since
$t_j/\|D_j\|_2\to0$. Thus it converges weakly to zero, and the two
normalized concentrating differences have inner product tending to zero
by disjoint neighborhoods.

For $k_j>2$ the derivative in $h_j$ is continuous in $L^2$ through
the sequence of changes in both endpoints. In unit support coordinates
it is the transported root times
$((p_j-1)/y_j-D(p))/(2W)$, with $y_j$ now in those coordinates.
The inverse-square integral is uniformly finite with shape bounded
away from two on the right. Dominated convergence and the same strong
continuity of transport give continuity. Integration along the endpoint
segment gives
$D_j=h_j q_{0,k} S_{h_j}/2+o_{L^2}(t_j)$. This integration also holds
across a support contact since the root vanishes there with positive
power and is absolutely continuous along the segment for almost every
observation. Combining the regular columns and the concentrating
differences proves (2), since $8H^2=4\|q_{h,p+u}-q_{0,p}\|_2^2$.

### Uniform comparison and small balls

For $k_j<2$, $\Psi_{p_j}(t_j)/t_j^{p_j}\to1+1/(2-k_j)$
along nonzero displacements. At $k_j=2$ the integral term dominates,
using $J_{p_j}(t_j)\to\infty$ and
$t_j^{p_j-2}/J_{p_j}(t_j)=1/J_{p_j}(t_j)-(p_j-2)$.
Above two $\Psi_{p_j}(t_j)/t_j^2\to1/(k_j-2)$.
Positive definiteness and compact subsequences now give (1).

Conversely $H\to0$ forces $\|h\|+\|u\|\to0$ uniformly. In reference
units, total variation tends to zero. Unit beta laws on $K$ assign
uniformly vanishing mass to intervals of vanishing length by the
integrable envelope $C_0 x^{a_1-1}(1-x)^{a_2-1}$ on $(0,1)$.
Hence neither $W\to0$ nor $W\to\infty$ is possible along a subsequence,
by considering the shorter support under the wider law. The supports
must overlap, so the normalized endpoints are bounded. Take convergent
subsequences and use continuity of the transported roots in $L^2$.
Equal limiting laws have equal supports and then equal shapes by
independence of the two logs modulo constants. This proves the claim.

## Packing and dimension

Write $T_a(\rho)=F_a^{-1}(\rho^2)$ for $0\le\rho\le1$ and let $k_0$
be the number of nondegenerate shape intervals in $K$. Both endpoints
are free. Let $N(P,\rho,\epsilon)$ denote the maximum number of laws
in the Hellinger ball of radius $\rho$ centered at $P$ that are pairwise
more than $\epsilon$ apart. This also bounds covering numbers at
radius $\epsilon$ by maximal packing. A packing at $2\epsilon$ gives
the reverse bound.

**Theorem 2.** For $0<m_j<\min(2,a_j)$, uniformly over all centers
and $0<\epsilon\le\rho$ sufficiently small,
$$
 N(P,\rho,\epsilon)\le C_m(\rho/\epsilon)^{k_0+2/m_1+2/m_2}.     \tag{3}
$$
For a more precise local formula, fix $B_0<\infty$. Uniformly when
$\rho|\log\epsilon|\le B_0$,
$$
 N(P,\rho,\epsilon)\asymp
 (\rho/\epsilon)^{k_0}\prod_{j=1}^2
 \frac{T_{p_j}(\rho)}{T_{p_j}(\epsilon)}.                       \tag{4}
$$
For two held shapes (4) holds at every refinement depth.
The Assouad dimension on any full rectangular patch of endpoints
with positive widths bounded away from zero, compact endpoint ranges
of positive lengths and the specified shape box is
$$
 k_0+\frac2{\min(2,a_1)}+\frac2{\min(2,a_2)}.                    \tag{5}
$$
The infimum of these dimensions over neighborhoods of a given law
in the model replaces $a_j$ by $p_j$. For unrestricted locations
no global finite packing bound holds at radius one, since infinitely
many disjoint translates fit there.

**Proof.** Work in the units of the center. By (1) small Hellinger
balls lie between two boxes with sides of order $\rho$ in the free
shapes and $T_{p_j}(\rho)$ in endpoint $j$, intersecting shapes with
$K$. To justify constant changes of radius, recall the uniform bounds
from the [one-edge packing proof](2026-12-14-geometry-testing.md#endpoint-packing-bound)
for $0<s,t\le1$ and $a,a'$ in the $j$th interval,
$$
 s^2 F_a(t)\le F_a(st)\le C_m s^{m_j} F_a(t),\qquad
 t^{|a-a'|}\le F_{a'}(t)/F_a(t)\le t^{-|a-a'|}.                 \tag{6}
$$
In particular $T_a(c\rho)\asymp T_a(\rho)$ for any fixed positive
$c$ at small $\rho$, and $T_a(\rho)\gtrsim\rho^{2/m_j}$. Widths
of all trials in a small ball are between $1/2$ and $2$, so using
center units for pairwise endpoint differences costs at most a
constant by (6).

Throughout the outer box the $j$th shape differs from $p_j$ by
$O(\rho)$. Thus $F_{p'_j}(T_{p_j}(\rho))\asymp \rho^2$ by (6)
since $\rho|\log T_{p_j}(\rho)|$ stays bounded. Partition into
cells of side $c\epsilon$ for each shape and
$c T_{p_j}(\rho)(\epsilon/\rho)^{2/m_j}$ for endpoint $j$.
Equation (6) bounds each within-cell squared distance by
$C(c^2+\sum_j c^{m_j})\epsilon^2$. Taking $c$ small proves (3).
If $\rho|\log\epsilon|\le B_0$ the same comparison of exponents
holds at $T_{p_j}(\epsilon)$, so endpoint mesh
$c T_{p_j}(\epsilon)$ suffices. Conversely place a grid in the
inner box with large constant multiples of these meshes and
of $\epsilon$ in free shapes. Distinct grid points differ in at
least one coordinate by its full mesh. The lower bound in (1),
monotonicity and (6) give separation greater than $\epsilon$.
One point in a direction suffices when its mesh exceeds the box
length. Clipping at a shape boundary retains at least half the
small interval. This proves (4), including held shapes where no
change of exponents occurs.

For (5) take the infimum in (3). On a compact patch finitely many
small balls cover the larger scales. For the lower bound choose a
center with both shapes at their minima and endpoints interior.
Let $\epsilon=\rho^2$ and send $\rho\downarrow0$. At fixed $a<2$,
$T_a(\rho)\asymp\rho^{2/a}$, at two it is comparable to
$\rho/\sqrt{\log(1/\rho)}$, and above two it is comparable to
$\rho$. Thus (4) forces at least the exponent in (5).
Shrinking the shape intervals to a point through relative neighborhoods
proves the local dimension assertion. The dimension alone misses
the logarithms in (4).

## Honest sets over all locations and widths

Fix $0<\beta<1$. There are confidence sets $\mathcal C_n$ for the
four parameters satisfying
$$
 \inf_{l<r,\ p\in K}P_{l,r,p}^n\{(l,r,p)\in\mathcal C_n\}
     \ge1-\beta                                                \tag{7}
$$
at every $n$. On the coverage event for sufficiently large $n$,
their coordinate diameters obey
$$
 \begin{aligned}
 \operatorname{diam}_{p_j}\mathcal C_n&\le C_\beta n^{-1/2},\\
 \operatorname{diam}_{l}\mathcal C_n&\le C_\beta w T_{p_1}(n^{-1/2}),\\
 \operatorname{diam}_{r}\mathcal C_n&\le C_\beta w T_{p_2}(n^{-1/2}).
 \end{aligned}                                                 \tag{8}
$$
The ratios to these rates are also asymptotically uniformly tight without
conditioning on coverage. Constants may depend on $K$.
For an empty set take all diameters to be zero.

### Construction and proof

Let $m=\lfloor n/2\rfloor$, $N=n-m$ and
$$
 \delta=\min_{p\in K}\min\{P_{0,p}(X\le1/4),
                           P_{0,p}(X\ge3/4)\}>0
$$
in unit support coordinates, by positivity and continuity.
If $m<2$ or $2(1-\delta)^m>\beta/2$ return the full parameter space.
Otherwise let $L,R$ be the minimum and maximum of the first $m$
observations. Return the full space if $R=L$, a null event.
With probability at least $1-2(1-\delta)^m$ the pilot sample meets
both outside quarters. Then $R-L\ge w/2$, and after rescaling by
$x\mapsto(x-L)/(R-L)$ the true endpoints belong to the fixed patch
$$
 [-1/2,0]\times[1,3/2].
$$
The shape still belongs to $K$.

Apply the [finite-net test bound](2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound)
on this patch times $K$, using the remaining $N$ independent data
in the pilot units. Compactness and (3) supply its packing hypotheses.
Specifically, use a fixed maximal $N^{-1/2}$-separated net, choose
the point minimizing its largest distance to an opponent that beats
it, and intersect the patch with the Hellinger ball of radius
$(1+u_\beta)/\sqrt N$ at that point. Choose $u_\beta\ge10$ so that
the bound (4) of the linked proof is at most $\beta/2$.
Return the inverse affine image in the original observation units.
Ties are settled by a fixed net order. Each possible ball in pilot
coordinates is deterministic and compact, so membership and diameters
after the affine transformation are measurable. Conditional on a
successful pilot the probability of missing truth is at most $\beta/2$.
Adding pilot failure proves (7).

If the set covers, every retained law is within $2(1+u_\beta)/\sqrt N$
of truth in $H$. Apply (1) in true units and then (6), giving (8).
For unconditional tightness the pilot failure probability tends to
zero uniformly. On pilot success the same estimator satisfies the
testing bound at **every** $u\ge u_\beta$. The probability that its
distance from truth exceeds $(1+u)/\sqrt N$ tends uniformly to zero
as $u$ grows. Use the triangle inequality and the same inversion for
each fixed $u$ before taking $u$ large.

### Matching lower bound

Let $\beta<1/2$. For any sequence of true laws in this class, every
joint set with asymptotic uniform lower coverage $1-\beta$ must
simultaneously attain at least a constant times each rate in (8)
for the free coordinates with probability bounded away from zero.
Indeed take a second law with both outward displacements
$h_j=T_{p_j}(\lambda/\sqrt n)$ in true units and both free shapes
changed by $\lambda/\sqrt n$ toward the farther end of their
respective intervals. This is feasible uniformly for large $n$.
Equation (1) gives $nH^2\le C\lambda^2$, so the product total variation
distance is at most $\sqrt{2n}H\le C'\lambda$ by multiplication of
affinities. Under the original law the probability of including both
laws is at least $1-2\beta-C'\lambda-o(1)$. Choose $\lambda>0$
small and fixed. By (6) the endpoint separations are comparable to
the claimed scales. This argument also works for each marginal
confidence set separately by requiring it to cover the corresponding
two coordinate values.

At the uniform law the two physical endpoint orders are both $w/n$.
They coexist with root-$n$ shape orders even though the unrestricted
likelihood is unbounded and the probability of a nearby local maximum
tends to only [0.36156](2026-12-13-beta-edges.md).

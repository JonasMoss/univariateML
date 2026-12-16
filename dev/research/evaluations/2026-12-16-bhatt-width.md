# Bhattacharjee fits can have any positive number of global maxima

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Hold the Gaussian scale $\sigma>0$, fit the uniform half-width $a\ge0$, and either fit or hold the location $\mu$. The observations form a nonempty real sample. The normal member $a=0$ is included. See the [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/bhatt/README.md#details).

**Results.** Every sample has finitely many global maximizers, and **every positive integer occurs as their exact number** in each of the two models. All winners in the construction are isolated, strict local maxima of different laws. The samples can be chosen with all observations distinct and without reflection symmetry. For a fixed sample shape, increasing the spread relative to $\sigma$ gives a strictly ordered succession of positive optimal widths, with only finitely many exceptional spreads. The rule below gives the entire succession, the exceptional spreads and every winner at them by monotone equations. It includes degenerate stationary points and widths winning only at a single spread.

These are unconditional written results. The characterization uses exact real numbers. It does not supply an arithmetic decision procedure for every input, a binary64 tie or a new numerical fitter. Letting $\sigma$ vary in the optimization is a separate problem.

## Classification on a ray

Use units of $\sigma$ and write $x_i=c+\sigma t y_i$ with $t\ge0$. For held location take $c=\mu$. For free location choose $c$ as the sample mean and center the $y_i$. Write $V=\overline{y^2}$. This includes every sample and hold. Equivalently fix the data and vary the held scale, with $t$ proportional to $1/\sigma$. All width comparisons on a ray refer to $k=a/\sigma$.

Write $u=(\mu-c)/\sigma$, fixed at zero or optimized. At each $k$ there is exactly one conditional $u$, and the fitted coefficients are $a=\sigma k$, $\mu=c+\sigma u$. For $V=0$ only the normal wins, as also for $t\le t_0=1/\sqrt V$ when $V>0$. This is the [normal comparison](2026-11-09-bhatt-allfree-report.md#proved-normal-domination-with-sigma-held). Assume $V>0$ below.

Let $P(t,k)$ denote the mean log likelihood at that conditional location, omitting $-\log\sigma$. Construct the following functions for the fixed vector $y$.

1. At each $k>0$, solve the strictly increasing equation $P_k(t,k)=0$ in $t>0$. Write its solution $t=C(k)$. Split this analytic curve at its strict turning points, retaining its increasing arcs in order of $k$. Omit turning points. Keep horizontal inflections inside their arcs. Write $k_i(t)$ for the inverse on arc $i$, on its open range $I_i$.
2. Start on the first arc just above $t_0$. For a current arc $i$ winning immediately to the right of $s$, and each later arc $j$, take the unique zero, if present, of
   $$
     A_{ij}(t)=\int_{k_i(t)}^{k_j(t)}P_k(t,v)\,dv
                  =P(t,k_j(t))-P(t,k_i(t))
   $$
   on $I_i\cap I_j\cap(s,\infty)$. Every such function is strictly increasing. Equivalently, a zero exists on a nonempty overlap exactly when the one-sided endpoint limits strictly bracket zero.
3. If there are no zeros, arc $i$ wins alone forever. Otherwise let $s'$ be the earliest zero. On $(s,s')$ only $k_i(t)$ wins. At $s'$ return $k_i(s')$ and **every** $k_j(s')$ whose equation vanishes there. The count is one plus the number of those later arcs. Restart at $s'$ on their largest index.

Thus there are no returns to a previously abandoned arc. If there are $m$ increasing arcs there are at most $m-1$ exceptional spreads, and the rule uses at most $\binom m2$ single-crossing comparisons for the entire ray. The first and last winning widths at a switch are the left and right limits. Taking those limits alone can miss arbitrarily many intermediate winners.

## Strict ordering after fitting location

Put $z_i=t y_i-u$ and
$$
 D(z,k)=\Phi(z+k)-\Phi(z-k),\qquad
 f(z,k)=D(z,k)/(2k),\qquad f(z,0)=\phi(z).
$$
Then $P=\overline{\log f(z_i,k)}$. The conditional optimizer and the profile are analytic at every finite $t,k$, also across zero by even extension in $k$. Indeed the normal average is positive analytic, strict location curvature is shown below, and location escape loses. This is also the [conditional fit argument](2026-11-25-bhatt-math-report.md#finite-stationary-width-criterion-proved).

For $k>0$ let $m=m(z,k)$ be the mean of a standard normal truncated to $(z-k,z+k)$. Then $\partial_z\log f=-m$. Set
$$
 L=\frac{\phi(z-k)}D(m-z+k),\qquad
 R=\frac{\phi(z+k)}D(z+k-m).
$$
Differentiating the truncated mean at each endpoint gives $m_z=L+R>0$ and $m_k=R-L$. The key fact is that
$$
 q(z,k)=-m_k/m_z=(L-R)/(L+R)
$$
is odd and strictly increasing in $z$. To see this, let $W=z-Z$ for this truncated normal $Z$ and $w=EW=z-m$. Its density on $(-k,k)$ is proportional to $\phi(W)e^{zW}$, so $w_z=\operatorname{Var}(W)$. Hence
$$
 \frac LR=e^{2kz}\frac{k-w}{k+w},\qquad
 \partial_z\log(L/R)=2k\left(1-\frac{\operatorname{Var}(W)}{k^2-w^2}\right)>0
$$
because $E W^2<k^2$.

At free location $\overline{m}=0$ and therefore $u_k=-\overline{m_z q}/\overline{m_z}$. By the envelope formula $P_t=-\overline{y m}$. Differentiation yields
$$
 P_{tk}=\overline{m_z}\operatorname{Cov}_{m_z}(y,q)>0,
$$
where the weights are proportional to $m_z(z_i,k)$. For $t,k>0$ the covariance is strictly positive by the ordering just proved. At held location $P_{tk}=\overline{y m_z q}>0$ by oddness and $V>0$. This proves strict increasing differences in spread and width, including comparisons to width zero by integration.

In particular if $t_1<t_2$, every winning width at $t_1$ is at most every winning width at $t_2$. Otherwise the larger width's advantage strictly increases, a contradiction. A common positive winner is impossible because $P_k$ increases strictly with $t$.

## Why the rule is exhaustive

At $t=0$ the density is the average of $\phi$ over $[-k,k]$, so its width derivative is strictly negative at each $k>0$. At fixed $k>0$,
$$
 P_k=\overline{\frac{\phi(z_i-k)+\phi(z_i+k)}{D(z_i,k)}}-1/k
$$
tends to positive infinity with $t$. Indeed at least one absolute residual grows at least linearly (use half the sample range at free location), and the corresponding summand is at least $|z_i|-k$ once $|z_i|>k$, by the Gaussian tail bound. This proves existence and uniqueness of $C(k)$, analytic by $P_{tk}>0$. At zero, expanding the normal average at the conditional normal center gives
$$
 P_k(t,k)/k=(t^2 V-1)/3+O(k^2)
$$
locally uniformly in $t$. The location moves by $O(k^2)$ by evenness. Thus $C$ extends analytically to $C(0)=t_0$ by the implicit function theorem. As $k\to\infty$, $C(k)\to\infty$ since on every bounded spread interval $u$ lies within the sample hull when fitted and the mass derivative term is exponentially small.

The graph of $C$ is definable in the Pfaffian closure of the real field. Both $\exp$ and $\Phi$ are definable there by their first order differential equations, and the conditional optimum and the unique score zero have definable graphs. By [Speissegger's o-minimality theorem](https://arxiv.org/abs/math/9710220), the definable zero set of $C'$ has finitely many components. Analyticity and divergence exclude intervals. In particular all arc constructions are finite, with a uniform finite bound on the number of arcs for each fixed number of occupied levels, even with varying positive weights, by definable cell decomposition.

Since $\operatorname{sign}P_k(t,k)=\operatorname{sign}(t-C(k))$, a positive width is a local maximum exactly on an increasing arc. A strict turning point of $C$ has the same score sign on both sides and cannot win. The positive winners as $t\downarrow t_0$ converge to zero. This follows from continuity, normal uniqueness there and local uniform compactness of all winning widths by $f\le1/(2k)$ and the normal benchmark. Consequently the initial arc increases and wins alone just above $t_0$.

Each pair difference $A_{ij}$ has derivative $P_t(t,k_j)-P_t(t,k_i)>0$ away from horizontal inflections. By continuity and the finite exceptional set it is strictly increasing throughout the overlap. To see why the first zero rule works, start where a branch wins alone on a right neighborhood. Until the first exit from sole optimality its widths increase. At any finite exit spread the limiting width is a winner by compactness and continuity, hence lies strictly inside its arc. There must be a second winner there, since otherwise all nearby winners would be in that arc by compactness and local invertibility as a strictly monotone map. By the ordering it must be on a later arc. Conversely, any earlier pair zero with the current winner would already violate sole optimality. At the first switch the largest tied width wins alone on a right neighborhood, since winners immediately to the right converge to that width by ordering and compactness and there is just one nearby local maximum. This proves each restart and termination. A ray with an exceptional spread thus has a strict jump there. Polar integration also gives almost-everywhere uniqueness on every free-level count stratum, using location and centered directions separately when location is free. Constants have already been covered.

## Every positive integer occurs

Fix $p\ge1$. We construct samples with exactly $p$ maximizing widths at $\sigma=1$ and with location held at zero or free. Translation and rescaling give any other holds. Use symmetric observations with the same count at each sign. Symmetry and strict location concavity fix the center at zero for every width. The construction uses a large spatial scale $M$, and $v=a/M$.

### A profile with prescribed multiplicity

First construct positive constants $b_i$ and distances $d_i$ such that
$$
 F(v)=-\log v-\tfrac12\sum_{i=1}^p b_i(d_i-v)_+^2
$$
has exactly $p$ global peaks on $v\ge d_0$ for a suitable $d_0>0$. They have common height $H$, strictly negative second derivative, and positions
$$
 d_0<v_1<d_1<v_2<d_2<\dots<v_p<d_p.
$$

Begin at the right with $d_p=3/2$, $b_p=2$. Then $v_p=1$, $H=-1/4$. The derivative before $3/2$ is $-1/v+3-2v$, with a minimum of the profile at $1/2$ and a maximum at $1$. Moving left from that minimum, the profile crosses $H$ at some $r>0$, with negative derivative there. On $(r,\infty)$ only the prescribed peak reaches $H$.

For the induction write $G$ for the profile so far. It has a left crossing $r$ with $G'(r)<0$ strictly below all existing knots and peaks in the width coordinate. Choose $w<r$ sufficiently close to $r$ and set
$$
 e=G(w)-H,\qquad d=w-2e/G'(w),\qquad b=G'(w)^2/(2e).
$$
Then $e,b>0$, $d=r+(r-w)+o(r-w)$ and $b\to\infty$ as $w\uparrow r$. Choose $d$ below all previous peaks and knots, with $G'(d)<0$. Subtract $b(d-v)_+^2/2$ from $G$. The new profile touches $H$ at $w$ with derivative zero and strictly negative curvature $G''(w)-b$, since $G''(w)$ stays bounded. To the right of $d$ the old result is unchanged. On $(0,d)$ the new derivative has the form $-1/v+A-Bv$ with $B>0$. Since $w$ is a simple downward zero and the derivative starts negative, the only other zero there is a strict minimum to its left. The profile tends to positive infinity at zero. Thus there is a new left crossing with negative derivative preceding that minimum and no unlisted peaks to its right. Use $(w,d,b)$ as the next triple. After $p$ peaks choose $d_0$ strictly between the leftmost minimum and the first peak.

Keep $d_0$ and the $b_i$ fixed and allow $D=(d_1,\ldots,d_p)$ to vary near the constructed vector $D^*$. By the strict curvatures the nearby peak heights $H_i(D)$ are differentiable. Their Jacobian at $D^*$ is
$$
 \frac{\partial H_i}{\partial d_j}=-b_j(d_j-v_i)_+ .
$$
It is upper triangular with nonzero diagonal. Thus even the absolute heights can be prescribed independently near the tie.

### Ordinary samples with exactly equal peak heights

Take integer $M\to\infty$. At **each** sign use $M^4$ observations in total, with $\lfloor b_i M^2\rfloor$ at $\pm M d_i$ for $1\le i\le p$ and all remaining observations at $\pm M d_0$. The latter count is positive for large $M$. Denote the fractions at each radius by $q_i$, so $q_0\to1$ and $M^2 q_i\to b_i$ for $i>0$. The mean log likelihood plus $\log(2M)$ at $v>0$ is
$$
 F_M(v,D)=-\log v+\sum_{i=0}^p q_i\log\big[\Phi(M(d_i+v))-\Phi(M(d_i-v))\big].
$$

On small closed width intervals around the $v_i$ and a fixed small closed neighborhood of $D^*$ the functions $F_M$ converge to $F$ with two derivatives in $(v,D)$. Indeed, all distances from the knots are bounded below. On the inside $d_i<v$ the interval mass differs from one by exponentially small terms even after two derivatives. On the outside put $z=M(d_i-v)>0$. The upper endpoint tail divided by the lower endpoint tail and its first two derivatives are exponentially small, since the squared arguments differ by $4M^2 d_i v$. For the upper tail probability $Q(z)=1-\Phi(z)$,
$$
 \log Q(z)=-z^2/2-O(\log z),\qquad
 (\log Q)'(z)=-z-1/z+O(z^{-3}),\qquad
 (\log Q)''(z)=-1+O(z^{-2}).
$$
The first two follow from $Q(z)/\phi(z)=1/z-1/z^3+O(z^{-5})$ by integration by parts, and the last from differentiating the exact ratio $\phi/Q$. Multiplication by $q_i$ now gives the claimed convergence. The bulk at $d_0$ is strictly inside all peak widths.

Shrink the intervals and the parameter neighborhood if necessary. Strict negative curvature and opposite endpoint derivatives give unique nearby peaks $v_{M,i}(D)$, with height map $H_M$ converging in $C^1$ to the vector $H_\infty=(H_i)_{i=1}^p$ by the envelope formula and uniform convergence of the roots. For large $M$ there is a vector $D_M\to D^*$ with
$$
 H_M(D_M)=(H,\ldots,H).
$$
Indeed, with $J=H_\infty'(D^*)$, the map $D\mapsto D-J^{-1}(H_M(D)-H\mathbf 1)$ has derivative norm at most $1/2$ on a sufficiently small fixed closed ball about $D^*$, and its displacement at the center tends to zero. It is eventually a contraction into that ball.

To exclude other global winners it suffices to test sequences with $F_M(v,D_M)\ge H$ outside the peak intervals. The bound $-\log v$ excludes large $v$. For $v\le d_0-\epsilon$, including zero width, the density at the bulk is at most $\phi(M\epsilon)$ by averaging Gaussian densities, and all other densities are at most $\phi(0)$. Even after adding $\log(2M)$ these widths lose. Thus any such sequence has a subsequence tending to $v_*\ge d_0$. Drop the nonpositive bulk log mass and bound each other interval mass by $\exp[-M^2(d_i-v)_+^2/2]$. This gives
$$
 \limsup F_M(v,D_M)\le F(v_*,D^*)<H
$$
by the exclusion of the peak intervals. This contradiction proves the exact count, with integer multiplicities on just $p+1$ radii. Distinct widths give different variances $1+a^2/3$.

### Stability and scope

For fixed sufficiently large $M$, each peak is nondegenerate even when location is free. The location curvature is strictly negative, the cross derivative vanishes by symmetry and the width curvature is strictly negative. The Jacobian of the $p$ heights remains invertible. Thus the $p-1$ differences from the last peak have full rank. In a neighborhood the equal-height samples form a smooth set of codimension $p-1$ in the observation coordinates. Indeed, the grouped radius perturbations already witness full rank. No new global contenders enter, by the strict compact gap, the bound $1/(2a)$ for large width and confinement of the conditional location to the sample hull. Every strict ordering of the $p$ peaks occurs arbitrarily close to the tie.

**All observations distinct.** For each location mask separately, add small individual offsets to the observations, adjusting $D$ to keep all $p$ absolute heights fixed by the implicit function theorem. In each group at one signed radius the adjustment of $D$ translates the whole group, so within-group gaps depend only on the offsets. Choose distinct offsets in each group, with different first and last gaps of the ordered sample (both extreme groups have at least two observations for large $M$). Small perturbations preserve separation between groups and the strict gap outside the peak neighborhoods. Thus the exact count persists for samples with neither repeated observations nor reflection symmetry.

**Integer near ties at fixed scale.** For each $M$ round the radii $M d_i^*$, including $M d_0$, to the nearest integers, retaining the symmetric counts. The scaled distances still tend to their prescribed limits, so the same local convergence gives $p$ strict local peaks of heights $H+o(1)$. The same subsequence bound outside their neighborhoods excludes all other global contenders. Thus each peak is within $o(1)$ of the best mean log likelihood, even with integer observations and $\sigma=1$. This does not establish a rational exact tie.

**Illustration.** The [mpmath check](2026-12-16-bhatt-width/check.py) uses $p=3$, $(v_1,v_2,v_3)=(0.1,0.285,1)$ and $d_0=0.085$. It checks the limiting peak equations and solves the three height and three score equations numerically at $M=10^4$. The scaled widths are about $0.099997,0.284998,1.000000$, with respective curvatures about $-60.17,-9.72,-1.00$. This illustrates the construction without certifying exact equality or globality at this particular $M$.

The result strengthens the earlier [two-way crossing](2026-11-25-bhatt-math-report.md#held-sigma-with-exactly-two-widths-proved) and [generic uniqueness](2026-11-27-uniq-locscale-math-report.md#bhatt-held-sigma). The finite number of arcs for fixed support size is consistent with unbounded multiplicity as the support grows. Effective arithmetic isolation of all exceptional spreads remains open.

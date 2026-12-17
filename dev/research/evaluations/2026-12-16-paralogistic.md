# A paralogistic fit can have as many global maxima as distinct observations

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Consider a nonempty sample on $k$ positive levels, with positive integer counts, in the [paralogistic](../../../univariateML-cpp/include/cppunivariate/distributions/paralogis/README.md) or [inverse paralogistic](../../../univariateML-cpp/include/cppunivariate/distributions/invparalogis/README.md) family.

* **Free shape and scale.** For each $k\ge2$, there are samples with exactly $k$ global fits, all nondegenerate. The same counts on nearby levels give any number from one to $k$. Arbitrarily many winners are also possible with no repeated observations if we allow a larger number of levels. The [upper bounds](2026-12-16-paralogistic-bounds.md) prove sharpness for two levels and for a class of count patterns at every level count. For each fixed $k$ the [spread theorem](2026-12-16-paralogistic-clusters.md) proves the same upper bound for all counts at sufficiently large mean absolute deviation of the log data. The least sample size for a tie is eight. [Three winners require at least 45 observations and occur with 114](2026-12-16-paralogistic-three.md). As the observations are raised to a common increasing positive power, the winning shapes strictly decrease. There are only finitely many powers with a tie, but the number of successive switches is unbounded even for integer starting data.
* **Sharp thresholds with both parameters free.** The [count and range tests](2026-12-16-paralogistic-counts.md) determine which ordered counts admit a tie for some spacings, and how much log range any tie requires. On [two levels](2026-12-16-paralogistic-folds.md) there is at most one spacing with a tie. The [shape ratios](2026-12-16-paralogistic-width.md) are strictly below two for stationary fits and $\sqrt e$ for global fits.
* **Free shape with scale held.** Take powers relative to the held scale. Here too there are only finitely many powers with a tie, including on one-level samples. The ordering uses a different coordinate. At any one power at most $2\cdot 3^k$ shapes can win.
* The rules below specify **all** winners at every power and imply almost-everywhere uniqueness on every fixed-count stratum with attainment. They extend the [two-level examples](2026-11-25-paralogis-math-report.md). These are unconditional written results. The rules use exact real comparisons and implicit roots. Deciding exact equalities on machine data is a separate problem.

## Log coordinates

Write $E$ for empirical averaging, $h(z)=\log(1+e^z)$, $p=h'$, $q=p'$. Let $a>0$ be shape, $s>0$ scale. For free scale write $y_i=\log x_i$, $b=-a\log s$ and take data $x_i^t$, $t>0$. For held scale use $y_i=\log(x_i/s)$, $b=0$ and data $s(x_i/s)^t$. The mean log likelihood after dropping a data term is
$$
 L=2\log a+E[z-(1+a)h(z)],\qquad z=at y+b .
$$
For inverse paralogistic negate the log data and invert the scale in the parent fit. This commutes with both experiments and preserves every height difference. Distinct shapes give distinct laws by the tail exponents.

We use [o-minimality of the real exponential field](https://doi.org/10.1090/S0894-0347-96-00216-0). All the functions, implicit solutions and comparisons below are definable with the sample as parameters. In particular isolated zeros of a definable function are finite, and we can split a definable curve into finitely many monotone pieces. No decidability assumption enters.

## Free scale and the order of all winning shapes

Constants give unbounded likelihood. Otherwise maximize in $b$ by the strictly monotone equation $A E p=1$, with $A=1+a$. Denote the resulting analytic profile by $P(a,t)$. It tends to $-\infty$ at both shape ends, locally uniformly for $t>0$, by the [log-density bound](../../../univariateML-cpp/include/cppunivariate/distributions/paralogis/README.md#details). Thus the stationary list is finite by analyticity and definability. It contains all winners.

Put $K=E[y(Ap-1)]$. Then
$$
 P_t=-aK,\qquad K>0,\qquad K_a>0,\qquad K_t>0.
$$
Indeed $K$ is a positive covariance. The derivative of $Ap$ in $a$ has mean zero. Dividing it by $Aq$ gives
$$
 1/[A(1-p)]+ty+b_a,
$$
strictly increasing in $y$. Hence $K_a$ is $A E q$ times a positive covariance under the weights proportional to $q$. Similarly $K_t=Aa E[q(y-E_q y)^2]$. Consequently $P_{at}=-K-aK_a<0$. Between two powers **every** winner at the later power is smaller than every earlier winner. Weak order follows by integrating the strict inequality over a rectangle. The same shape cannot win twice since its score decreases strictly.

Here is a scalar construction of the whole diagram.

1. For each $a>0$ solve $P_a(a,t)=0$ for $t=C(a)$. At $t=0$ the score is $2/a-\log(1+1/a)>0$. For $t\ge1$, $P_{at}\le-K(a,1)<0$. Thus the root exists uniquely and depends analytically on $a$. For fixed $t>0$ the score is positive near zero and negative near infinity, by the two profile limits and finiteness of its zeros. So $C$ goes from infinity to zero.
2. Keep the strictly decreasing arcs of $C$, excluding strict turns and retaining horizontal inflections. Invert them at the requested power. These are exactly the local maxima since $P_a$ has the sign of $C(a)-t$. There are finitely many arcs, by definability and the absence of constant intervals.
3. On the common range of two such inverses $a_i(t)<a_j(t)$, the height difference $P(a_j(t),t)-P(a_i(t),t)$ decreases strictly by the envelope derivative. This holds across the finitely many points of singular inverse derivative by continuity. Record the unique zero if the endpoint limits straddle zero strictly. Between the recorded powers and arc endpoints, the highest active arc is constant in rank. At each cut compare all active arcs at the cut itself, retaining every highest one. This includes a shape winning only at that power. Each winning shape supplies its unique scale.

This gives a finite tie set on each power path. In log-level space, radial disintegration gives a Lebesgue-null exceptional set for every fixed count vector. Exponentiating preserves this conclusion by local smoothness.

## Held scale and the exceptional powers

Set $u=at$, $\lambda=1/t$. Apart from a constant in $u$ we maximize
$$
 B(u)-\lambda C(u),\quad
 B(u)=2\log u-Eh(-uy),\qquad C(u)=uEh(uy).
$$
Every winner gives shape $a=\lambda u$. The criterion tends to $-\infty$ at both ends. At infinity any negative $y$ suffices for loss through $B$ and otherwise $C\ge u\log 2$. For increasing $\lambda$, both $C$ and $B$ of any winning point are nonincreasing, by the two optimality inequalities. Equal $C$ at different settings requires equal $B$.

### A finite rule at any power

At the requested $\lambda$, let $J=B-\lambda C$. Its score has finitely many roots, and all roots can be specified by monotone scalar equations. In fact
$$
 J''=-2/u^2-E[y^2q(uy)]-\lambda E[2y p(uy)+u y^2q(uy)] .
$$
Multiply by $u^2\prod_i(1+e^{u y_i})^2$, one factor per level. The result is a sum of at most $3^k$ real exponentials times polynomials of degree at most three. It is nonzero by its value at zero. With $m$ terms the zero bound is $4m-1$ by repeated Rolle. Divide by the first exponential and differentiate four times to remove that polynomial. The other polynomial factors remain nonzero after merging distinct exponents. Recurse, then recover the roots at each stage by monotonicity between derivative roots, also testing those roots themselves. Endpoint signs at infinity follow from the leading nonvanishing terms. This gives all zeros of $J''$, and then all zeros of $J'$ by one further monotone inversion. Here $J'(0+)=+\infty$ and $J'(\infty)<0$, allowing $-\infty$. Compare $J$ at all these roots. There are at most $4\cdot3^k$ score roots, giving at most $2\cdot3^k$ winners by Rolle between tied peaks.

### Why a tie cannot persist

The maximum value as a function of $\lambda$ is convex and definable. At a differentiability point every winner supplies the same slope $-C$, hence the same $B$. Only finitely many nondifferentiability points occur. It remains to handle different $u$ with identical $(B,C)$.

If all $y\ge0$, $B$ increases strictly. Otherwise $B$ is strictly concave with two tails going to $-\infty$, so any repeated pair must lie on opposite sides of its unique maximum. On the open range below the maximum, the two inverse branches of $B$ are analytic. We show their $C$ values are not identically equal. Hence by definability only finitely many pairs exist. If any $y\ge0$, $C$ tends to infinity on the right and zero on the left.

For the remaining case write $d=-y>0$, $D=Ed$, $G(u)=Eh(-du)$. Then $B=2\log u-Du-G(u)$ and $C=uG(u)$. Match $v\to0$ to $u\to\infty$ by $B(v)=B(u)$. We get
$$
 v\sim\sqrt2\,u e^{-Du/2},\quad
 C(v)\sim\sqrt2\log(2)\,u e^{-Du/2},\quad
 C(u)\sim w_* u e^{-d_* u},
$$
where $d_*=\min d$ and $w_*$ is its frequency fraction. Equality of the leading terms would require $d_*=D/2$ and $w_*=\sqrt2\log 2$. Even allowing real weights, this cannot make the functions identical. Indeed
$$
 \frac{C(v)}{u e^{-Du/2}}=G(v)\exp((Dv+G(v)-G(u))/2)
 =\sqrt2\log 2+\sqrt2 D(\log(2)/4-1/2)v+o(v),
$$
using $G(u)=o(v)$ in the matched case. The coefficient is strictly negative, whereas $C(u)/(u e^{-Du/2})\ge w_*(1-e^{-Du/2}/2)=w_*-o(v)$.

Each repeated pair can win at most once, since $B'$ on either open branch is nonzero and $B'=\lambda C'$ determines at most one $\lambda$. This completes the finite-exception proof. The same radial argument applies for any level count, including one. For the zero log vector the unique optimal shape is $2/\log 2$.

## Constructing exactly k joint winners

Here $t=1$. The following construction generalizes the [two-level hard profile](2026-11-25-paralogis-math-report.md#global-exclusion-by-a-profile-bound). Fix $k\ge2$. Set
$$
 y_i=-d_i/\epsilon^2,\qquad d_1>\cdots>d_k=0,\qquad
 p_i=\epsilon w_i\ (i<k),\quad p_k=1-\epsilon W_{k-1},
 \qquad W_i=\sum_{j\le i}w_j\ (i<k),\quad W_0=0.
$$
Here $p_i$ denotes frequency, each $w_i>0$, and $\epsilon>0$ is small. Write $a=\epsilon r$. Subtract $2\log\epsilon$ from the profiled objective. Replacing $h(z)$ by $z_+=\max(z,0)$ gives the upper bound
$$
 U_\epsilon(r)=\max_i \{2\log r-B_i r-D_i^\epsilon r^2\},
 \quad B_i=\sum_{j<i}w_j(d_j-d_i),\quad
 D_i^\epsilon=\sum_{j>i}p_j(d_i-d_j).
$$
Indeed the piecewise linear intercept objective maximizes at a knot $z_i=0$, where lower logits cost $-z_j$ and upper ones cost $a z_j$. As $\epsilon\to0$ the quadratic coefficients tend to $d_i$. These bounds tend uniformly to $-\infty$ at both ends for parameters near any fixed strictly ordered construction. At infinity use $D_1^\epsilon$ bounded away from zero and $B_i$ bounded away from zero for $i>1$.

### Placing the limiting peaks

Choose $1=r_1<\cdots<r_k=\sqrt e$ and require
$$
 d_i=\frac{1-2\log r_i}{r_i^2},\qquad
 B_i=\frac{4\log r_i}{r_i}.
$$
The $i$th limiting branch is strictly concave, with maximum $-1$ at $r_i$. To realize the specified coefficients set
$$
 W_i=\frac{B_{i+1}-B_i}{d_i-d_{i+1}},\quad w_i=W_i-W_{i-1}\qquad (i<k).
$$
These choices work since $B_1=0$ and the desired recursion for $B$ follows by subtraction. Along the displayed parametric curve $d$ decreases strictly and $dB/dd=-r$, so $r_i<W_i<r_{i+1}$. In particular the weights are positive. Each peak strictly dominates the other branches at its own location. The limiting envelope is strictly below $-1$ outside any neighborhoods of these $k$ points, with a uniform gap by the tails.

### Passing from knots to smooth maxima

Take disjoint closed intervals about the $r_i$, with each $r_i$ in the interior. Keep them small enough that $W_{i-1}<r<W_i$ for branch $i<k$ and $r>W_{k-1}$ for the last. These inequalities persist under small changes of $w,d$. In each interval center the intercept at its own knot by writing
$$
 z_j=v+r(d_i-d_j)/\epsilon .
$$
The scale equation is $E[1-p(z)]=\epsilon r/(1+\epsilon r)$. For $i<k$, divide by $\epsilon$ to get the limiting equation
$$
 W_{i-1}+w_i(1-p(v))=r.
$$
For $i=k$ put $v=-\log\epsilon+V$ and the limiting equation is $W_{k-1}+e^{-V}=r$. Each has a bounded solution with strictly negative derivative of the left side in the intercept coordinate, uniformly separated from zero on the chosen compact neighborhoods.

More explicitly, on bounded intercept-coordinate sets, every off-knot logit has magnitude at least $c/\epsilon$ for some $c>0$. Replacing its logistic by the corresponding zero or one and its softplus by its positive part makes errors tending to zero even after division by $\epsilon$ and any fixed number of derivatives in $r,d,w$ and the intercept coordinate. Exponential decay dominates the resulting inverse powers of $\epsilon$. At the last knot $(1-p(v))/\epsilon=e^{-V}/(1+\epsilon e^{-V})$. Thus bracketing the limiting intercept and implicit differentiation give uniform convergence through two derivatives to the stated solutions.

Substitution into the objective gives convergence in $C^2$ to $2\log r-B_i r-d_i r^2$ on each interval, also in the level and weight variables. In detail, the off-knot terms contribute the stated linear and quadratic costs plus an intercept term with coefficient $\sum_{j<i}p_j-a\sum_{j>i}p_j=O(\epsilon)$. The knot term is $O(\epsilon)$ for $i<k$ and $O(\epsilon(1+|\log\epsilon|))$ for $i=k$ by $h(v)=v+h(-v)$ there, with the same bounds on derivatives. Strict concavity and inward score signs now give exactly one local maximum per interval. Its height converges in $C^1$ to the maximum of the corresponding limiting branch. The upper bound excludes all competitors elsewhere by the uniform gap. These statements hold for all sufficiently small $\epsilon$ and nearby coefficients. The optimizing intercept has strict negative curvature, so each joint peak is nondegenerate by the Schur complement.

### Equalizing the heights with integer counts

We need the $k-1$ height differences relative to the last peak to have nonsingular derivative in $d_1,\ldots,d_{k-1}$ at **fixed** weights. Here is a choice of the $r_i$ that ensures it. For $i<k$ set $r_i=1+(i-1)\eta$ with $\eta>0$ sufficiently small, keeping $r_k=\sqrt e$.

Let $v_i$ be level perturbations with $v_k=0$. By the envelope theorem the negatives of the limiting peak-height derivatives in this direction are $r_i V(r_i)$, where $V(0)=0$ is continuous piecewise linear with slope $v_i$ on $(W_{i-1},W_i)$ and slope zero after $W_{k-1}$. Indeed
$$
 V(r_i)=\sum_{j<i} w_j v_j+(r_i-W_{i-1})v_i.
$$
If all these derivatives vanish, forward substitution gives $v_i=0$ for every $i$. Otherwise a kernel vector for the differences can be rescaled so that $V(r_i)=1/r_i$ throughout.

This would force $v_1=1$. For $2\le i<k$, $W_{i-1}$ lies asymptotically halfway between $r_{i-1}$ and $r_i$, since it is the average of $r$ weighted by $-d'(r)$ there, with continuous weight positive at one. The secant of $1/r$ on that interval tends to $-1$. Consequently the first $k-1$ equations determine slopes tending alternately to $1,-3,1,-3,\ldots$ by the recursion $(v_{i-1}+v_i)/2\to-1$. But $W_{k-1}\to 2/\sqrt e$, so
$$
 V(r_k)=1/r_{k-1}+(W_{k-1}-r_{k-1})v_{k-1}
 \longrightarrow 2/\sqrt e\quad\text{or}\quad 4-6/\sqrt e.
$$
Neither equals $1/\sqrt e$ (use $4\sqrt e<7$). This also covers $k=2$ directly. Thus the required derivative is invertible.

Fix such a spacing. Take positive rational $w_i$ sufficiently close to the chosen weights, and a sufficiently small positive rational $\epsilon$. The exact differences have a zero at nearby $d$ with nonsingular derivative. To see this, write $J$ for the original invertible derivative and $H$ for the perturbed difference vector. On a small closed ball about the original $d$, the map $d\mapsto d-J^{-1}H(d)$ has derivative norm below $1/2$ by the $C^1$ convergence, and center displacement below half the radius. Its fixed point suffices. Clear the rational probability denominators. The $k$ tied peaks are now exactly all the winners of an ordinary sample. With these same integer counts the inverse function theorem lets us prescribe nearby height differences freely, retaining any selected nonempty subset at the top.

### Removing every repetition

The height-difference Jacobian in the $k-1$ free group centers is still invertible at the exact tie. Give each observation its own small log offset within its group. For offsets and centers near the construction, the $k$ nondegenerate peaks continue smoothly and remain the only possible global winners. Indeed the tail bound for positive log spread is locally uniform, and on the remaining compact shape set we have strict separation outside the peak neighborhoods. The implicit function theorem adjusts the $k-1$ free centers to restore equality of all heights for every sufficiently small choice of the offsets. Choose distinct offsets within each group. The groups remain separated, so all observations are now distinct.

In particular these samples lie on a smooth local tie locus of codimension exactly $k-1$ in the full log sample space. The $k-1$ independent center directions still give full rank for the height differences and, in this neighborhood, all $k$ peaks win exactly when those differences vanish.

### Arbitrarily many switches on integer starting data

At such a tie let $s_i$ be the derivatives in the common power $t$ of the continued peak heights at $t=1$. They are strictly decreasing in $i$ by $P_{at}<0$. Perturb the levels to give the heights at one the differences of $-\delta s_i^2$ for small $\delta>0$. At $t=1+\delta u$ the height differences divided by $\delta$ converge to the differences of $u s_i-s_i^2$. At $u=2s_i$ peak $i$ therefore wins alone. All winners stay in these same $k$ bands on the short interval by the strict gap, compactness, uniform tails and nondegeneracy. In increasing power order the tests visit the bands from $k$ to one. Strict ordering gives exactly one two-way exchange between consecutive tests, with no other winner between them.

The strict tests and localization persist after rational approximation of the observations. Multiplying by a common denominator makes them integers. After taking powers this applies a common scale factor, preserving all shape comparisons. For the inverse family first reciprocate the rational observations and then clear denominators. This yields at least $k-1$ switches for integer starting data in either orientation. The data at an intervening crossing need not be rational.

## Numerical check

Run [check.py](2026-12-16-paralogistic/check.py) with Python and mpmath. It constructs rational counts and solves the simultaneous intercept, shape and equal-height equations in log coordinates for two through five levels. At five levels with $\epsilon=10^{-10}$ the scaled shapes are approximately $1,1.01,1.02,1.03,1.64872$. This checks local curvature and equation residuals. The proof above uses sufficiently small parameters and does not certify those particular numerical examples.

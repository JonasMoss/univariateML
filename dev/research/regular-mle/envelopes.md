# Verifying the local bounds

How to check the hypotheses of [the pointwise theorems](theorems.md) from calculations on a
density. The bounds are local at one truth and hold in any finite parameter dimension unless stated.
The central question is how to move a supremum over trials inside an integral. **Energy** controls the
largest individual $L^2$ remainder. **Length** controls the price of the supremum.

Throughout, $w_h(x)$ is an actual square-root density or an unnormalized real kernel, $\|\cdot\|_2$ is
in $L^2(\mu)$, and (U) is the chart condition
$$
 \Bigl\|\sup_{|h|\le r}|w_h-w_0-Ah|\Bigr\|_2=o(r). \tag{U}
$$

## 1. Differentiability from energy

### Along segments

**Segment criterion.** Take a ball in a finite-dimensional chart, a sigma-finite observation measure, a jointly measurable real kernel $w$ with $w_0\in L^2$, and a jointly measurable gradient $G$ (zero where undefined). Suppose

1. For every trial $h$, the ordinary parameter derivative exists for almost every observation. For every parameter segment the sections are absolutely continuous along it for almost every observation.
2. At almost every $x$ with $A(x)=G(0,x)\ne0$, $G(h,x)\to A(x)$ as $h\to0$.
3. With $J(h)=\int |G(h,x)|^2d\mu(x)$,
   $\limsup_{h\to0} J(h)\le J(0)<\infty$.

Then $w$ is locally Lipschitz into $L^2$ near zero, passes the ray test with prediction $v\mapsto A\cdot v$, and is DQM. For an unnormalized kernel apply smooth normalization afterward.

**Proof.** Write $G_h=G(h,\cdot)$. The vector identity
$$
[|G_h-A|^2+2(|A|^2-|G_h|^2)]_+=[4|A|^2-|G_h+A|^2]_+
$$
has right side bounded by $4|A|^2$ and tending to zero almost everywhere. Integration and assumption 3 imply $\|G_h-A\|_2\to0$. This step only uses domination at the truth, even for moving singularities. Fubini along each chosen segment and assumption 1 give, almost everywhere in $x$,
$$
w_k-w_h=\int_0^1 G_{h+s(k-h)}\cdot(k-h)\,ds.
$$
Thus Jensen gives a Lipschitz constant $\sqrt{\sup J}$ on a smaller ball. Along $0$ to $tv$, the squared norm of the divided increment is at most $\int_0^1\|G_{stv}\cdot v\|_2^2 ds\to\|A\cdot v\|_2^2$. This is exactly the input to the ray theorem. In fact subtracting $A$ inside the segment identity gives DQM directly. Under these stronger hypotheses the segment proof stands on its own.

### Along rays

Let $w$ map a neighborhood of zero in $\mathbb R^d$ into $L^2(\mu)$, with actual versions $f(h,x)$. Fix a continuous linear map $A$ into that space. Assume

* $\|w(h)-w(k)\|_2\le L|h-k|$ locally.
* For each fixed $|v|\le1$, at almost every $x$ with $(Av)(x)\ne0$, the derivative of $t\mapsto f(tv,x)$ at zero is $(Av)(x)$.

The exceptional set can depend on $v$. The derivative in the Lean statement is two-sided.

**Theorem.** Under these assumptions,
$$
w(h)=w(0)+Ah+o_{L^2}(|h|)
\quad\Longleftrightarrow\quad
\forall |v|\le1,\qquad
\limsup_{t\downarrow0}\frac{\|w(tv)-w(0)\|_2^2}{t^2}\le\|Av\|_2^2 .
$$
There is no uniformity requirement on the directional upper bounds. For $w=2\sqrt{p_h}$ with normalized densities, the numerator is $4H^2(p_{tv},p_0)=8(1-\int\sqrt{p_{tv}p_0}\,d\mu)$. Thus pairwise affinities can supply both the Lipschitz and energy checks.

**Proof.** Necessity follows by substitution. For sufficiency take any sequence $t_n\downarrow0$ (positivity and convergence suffice), fix $v$, and write $u_n=(w(t_nv)-w(0))/t_n$, $a=Av$. Countably many version equalities hold simultaneously. The identity
$$
[(u_n-a)^2+2(a^2-u_n^2)]_+=[4a^2-(u_n+a)^2]_+
$$
gives an integrable bound $4a^2$. The expression tends to zero wherever $a\ne0$ by differentiation and vanishes wherever $a=0$. Integrate and apply the one-sided bound to get $\|u_n-a\|_2\to0$.

Put $R(h)=w(h)-w(0)-Ah$. If uniform convergence failed, choose nonzero $h_n\to0$ with $\|R(h_n)\|_2/|h_n|$ bounded below by a positive constant. Pass to a subsequence with $v_n=h_n/|h_n|\to v$. For $t_n=|h_n|$,
$$
\|R(h_n)\|_2/t_n\le (L+\|A\|)|v_n-v|+\|R(t_nv)\|_2/t_n\to0.
$$

**Gradient option.** If the secant is the average of $g_t(s,x)$ over a probability law on $s$, Jensen bounds its squared norm by the average of $\int g_t(s,x)^2\,d\mu(x)$. For an absolutely continuous segment take $s$ uniform on $[0,1]$ and $g_t(s,x)=D_v f(stv,x)$. The integrated directional bound must hold along each ray. An essential bound over ambient parameter volume can miss a whole ray in dimension two or higher. Keep the thin-box argument for the ambient trace hypothesis.

#### Example. Normal mean and scale

This example is a written calculation. Standardize the truth to $N(0,1)$ and take $p_h=N(m,e^{2s})$ for $h=(m,s)$. For the doubled square root, differentiation gives
$$
A(a,b)(x)=\sqrt{p_0(x)}\,[ax+b(x^2-1)],\qquad \|A(a,b)\|_2^2=a^2+2b^2.
$$
Completing the square gives the affinity between $h$ and $k=(m',s')$,
$$
\rho(h,k)=\cosh(s-s')^{-1/2}
  \exp\!\left(-\frac{(m-m')^2}{4(e^{2s}+e^{2s'})}\right).
$$
For $|s|,|s'|\le c$, use $1-e^{-u}\le u$ for $u\ge0$ and $\log\cosh z\le z^2/2$ (integrate $\tanh z\le z$ on the positive half-line). Then
$$
8(1-\rho(h,k))\le 2(s-s')^2+e^{2c}(m-m')^2.
$$
This supplies the local Lipschitz constant. Along $h=t(a,b)$ with $k=0$, the second-order expansion gives
$$
-8\log\rho(h,0)=t^2(a^2+2b^2)+o(t^2).
$$
The upper bound $8(1-\rho)\le-8\log\rho$ finishes the ray check. This verifies DQM. The selector and projection steps have their own hypotheses.

### From an ambient essential bound

Let $w_h(x)$ be the actual square-root density or a nonzero unnormalized kernel, jointly definable on a parameter ball and the observation line, with $w_0\in L^2(\mu)$. It suffices that

* outside one common null set, $h\mapsto w_h(x)$ is continuous throughout the ball,
* $E_0=\int|A|^2d\mu<\infty$ and, writing $G(h,x)$ for the ordinary gradient where defined and zero elsewhere, with $A(x)=G(0,x)$,
$$
\limsup_{r\downarrow0}\ \operatorname*{ess\,sup}_{0<|h|<r}\int|G(h,x)|^2d\mu(x)\le E_0.
$$

Then $h\mapsto w_h$ is differentiable at zero into $L^2$ with derivative $h\mapsto A\cdot h$ and satisfies (U) as a kernel. In defining energy, assign zero to the **entire gradient** wherever the full Fréchet derivative fails to exist. This convention only makes the upper-limit test harder at the truth. If the ordinary gradient exists almost everywhere at the truth, this is just the usual energy there.

For the absolute continuity step below, a continuous definable function on a compact segment has only finitely many monotone smooth pieces. Integrating its derivative on each open piece and passing to the endpoints gives the full increment and a finite absolute integral. Summing proves absolute continuity.

The essential supremum uses Lebesgue measure on parameters. Continuity of the integrated energy at the truth is a convenient sufficient check. There is no assumption of pointwise continuous gradients around the truth or gradient existence almost surely at every nearby parameter.

**Pairwise bound.** For each good observation, the continuous definable section is differentiable Lebesgue-a.e. by cell decomposition and absolutely continuous along every compact segment by piecewise monotonicity and piecewise smoothness. Fix any two endpoints in a smaller ball. Translate their segment by a generic small vector. By Fubini over translations, segment time and observations, for almost every translation the directional derivative agrees almost everywhere with the gradient pairing and the integrated energy is bounded by a common constant $M^2$ at almost every segment time. The fundamental theorem and Minkowski give $\|w_{h+z}-w_{k+z}\|_2\le M|h-k|$ for these translations $z$. Take such $z\to0$ and apply Fatou using the common continuity set. This gives the bound for every pair and ensures all sections are in $L^2$.

**Differentiability at truth.** The Lipschitz bound and the energy bound now suffice, by the following selection of one low-energy line per coordinate direction. (Weak convergence of the blown-up gradients and Poincaré's inequality on the ball give another proof.)

#### Thin boxes

Use a local $L^2$ Lipschitz constant $L$. The [segment argument](#along-segments) supplies one under its hypotheses. Assume the reference measure is sigma finite. We prove
$$
 \|w_h-w_0-A\cdot h\|_2=o(|h|).
$$

Fix any sequence $h_n\ne0$ tending to zero and any accuracy $\eta>0$. Put $r_n=|h_n|$. Choose an orthonormal frame $e_{n1},\ldots,e_{nd}$ with $e_{n1}=h_n/r_n$. No convergence of these frames is necessary. Take a rectangular box with one corner at zero and side lengths
$$
 l_{n1}=r_n,\qquad l_{nj}=\tau r_n\quad (j>1),
$$
along the frame, where $\tau>0$ is fixed so small that $2L\sqrt{d-1}\,\tau\le\eta$. Ignore finitely many boxes outside the chart. For a formal sequence one can repeat a later box on this finite prefix.

**Averaging.** Parameterize the box from the uniform unit cube by $H_n(y)=\sum_j l_{nj}y_je_{nj}$. For each $j$ take the directional gradient component $g_{nj}(y,x)=G(H_n(y),x)\cdot e_{nj}$. The frame preserves the sum of squares. The box is full dimensional, so the essential upper bound holds for almost every box point. This gives
$$
 \limsup_n \sum_j\int_{[0,1]^d}\!\int |g_{nj}(y,x)|^2\,d\mu(x)\,dy
 \le\int E\,d\mu.
$$
Replacing $y_j$ by an independent uniform $t$ preserves the box law. By Fubini and absolute continuity, for almost every parallel line and almost every $x$ the kernel increment between its endpoints divided by $l_{nj}$ is the integral of $g_{nj}$ along that line. Exceptional derivatives on the particular segment from $0$ to $h_n$ do not matter.

**Selection.** By Jensen and averaging, choose one parallel line for each $n,j$ with secant $s_{nj}$ of squared $L^2$ norm at most that direction's average energy. Different coordinates may use different lines. Thus $W_n(x)=\sum_j s_{nj}(x)^2$ has integrated limsup at most $\int E$. On the set where $E>0$, ordinary differentiability at zero implies
$$
 s_{nj}(x)-A(x)\cdot e_{nj}\longrightarrow0 .
$$
Indeed both endpoints have norm $O(r_n)$ and each edge length is a fixed positive multiple of $r_n$. The constants may depend on $\tau$. Consequently $W_n\to E$ there. Countably many chosen edges allow a single null exception.

**No escape of energy.** Write $u_n=s_{n1}$ and $v_n=A\cdot e_{n1}$. The component bounds give a useful positive-part estimate.
$$
 0\le D_n=\big[(u_n-v_n)^2+2(E-W_n)\big]_+\le4E .
$$
It follows from $u_n^2\le W_n$ and $v_n^2\le E$. On $E>0$, $D_n\to0$ by pointwise regularity. On $E=0$, $D_n=0$ identically. Dominated convergence and the integrated upper bound give
$$
 \int (u_n-v_n)^2\le\int D_n+2\left(\int W_n-\int E\right)\longrightarrow0
$$
in the sense that the right side has limsup at most zero and bounds a nonnegative quantity. This proof needs neither pointwise convergence of nearby gradients nor any pointwise limit of the secants on the exceptional set.

**Return to the target displacement.** The selected first line runs from $z_n$ to $h_n+z_n$, with $|z_n|\le\sqrt{d-1}\,\tau r_n$. Translating the endpoints costs at most $2L|z_n|$ in $L^2$. Hence
$$
 \frac{\|w_{h_n}-w_0-A\cdot h_n\|_2}{r_n}
 \le \eta+\|u_n-v_n\|_2 .
$$
First pass to the limsup for this fixed aspect ratio. Then let $\eta$ decrease to zero. Shrinking the aspect ratio with $n$ would invalidate the simple pointwise differentiability argument for the short sides.

**Differentiability at nearby trials can fail.** A direct argument from almost-everywhere convergence of nearby gradients is not available under the ambient hypotheses.

On $0<x<1$ let
$$
w_{u,v}(x)=1+u x+v-2\min\{(v-u^2x)_+,u^2\}.
$$
Near zero this positive kernel has derivative $(x,1)$ at zero, but the $v$ derivative along $v=u^2$ is $-1$ for every $0<x<1$. Its square is one a.e. in $x$ at every parameter and the $u$ derivative is $x+O(|u|)$. The integrated energy is continuous at zero. No observation has a $C^1$ neighborhood of zero. The remainder is directly bounded by $2u^2$. This is an example for the unnormalized kernel criterion.

### Strict differentiability

Write $B_r$ for the closed parameter ball centered at zero. For a linear map $A$ define
$$
 e(r)=\sup_{h\ne k\in B_r}
 \frac{\|w_h-w_k-A(h-k)\|_2}{|h-k|}.
$$
Strict differentiability means $e(r)\to0$. Assume joint measurability, $w_0\in L^2$, ordinary section differentiability for almost every observation at **each** parameter, and absolute continuity on each parameter segment for almost every observation. Write $G_h(x)$ for the gradient, zero where missing, $G_0\in L^2$, $Av=G_0\cdot v$, $J(h)=\int|G_h|^2$. Assume nearby roots are in $L^2$, which also follows from a local energy bound by integration on segments.

**Equivalence.** With $m(r)=\sup_{h\in B_r}\|G_h-G_0\|_{L^2(\mu;\mathbb R^d)}$, for balls inside the chart,
$$
 e(r)\le m(r)\le\sqrt d\, e(2r).
$$
Indeed integrate the gradient difference along the segment and apply Jensen and Fubini as in the [segment proof](#along-segments). Conversely fix $h\in B_r$. Take scalar difference quotients from $h$ in each coordinate, with step tending to zero inside $B_{2r}$. Fatou bounds each integrated squared coordinate error by $e(2r)^2$. Sum. This direction does not require DQM at nearby trials.

Consequently strict differentiability is equivalent to strong gradient continuity at the truth. If also $G_h(x)\to G_0(x)$ almost everywhere on $\{G_0\ne0\}$, both are equivalent to
$$
 \limsup_{h\to0}J(h)\le J(0).
$$
Necessity follows from norm continuity and sufficiency from the positive-part identity in the segment proof. Without pointwise convergence one can instead check the same upper bound and $\liminf_{h\to0}\int G_h\cdot G_0\ge J(0)$, by expanding the square. All these tests use ordinary limits over trials.

**Stress test.** Energy alone misses changes of orientation. In [the folded kernel](#from-an-ambient-essential-bound) the $v$ derivative is $-1$ at $(u,u^2)$ for $u\ne0$, versus $+1$ at zero. Thus $e(2|(u,u^2)|)\ge2$ by the single-coordinate Fatou argument, despite continuous energy and a uniform quadratic remainder. This is a raw kernel example.

For a full-rank normalized example on $(0,1)$ put $a(x)=2x-1$, $\phi(z)=(1-z^2)_+^2$ and
$$
 w_t=1+ta+t^2\phi((x-t)/t^4)\quad(t>0),\qquad w_t=1+ta\quad(t\le0),
 \qquad q_t=w_t/\|w_t\|_2.
$$
For small $t$ the positive bump has norm $O(t^4)$ and integral $O(t^6)$. The normalizer is $1+O(t^2)$ with derivative $O(t)$ by substitution. Thus $q'_0=a$, the pointwise remainder is uniformly $O(t^2)$, and (U) holds. With $z=(x-t)/t^4$ the bump derivative is $2t\phi-t^{-2}\phi'-4tz\phi'$. Its norm tends to $\|\phi'\|_{L^2(-1,1)}>0$ while its support shrinks. Normalization preserves this discrepancy. The derivatives are bounded in norm, so the chart is Lipschitz, yet strict differentiability fails. Even the **law-space** secant condition below fails for the natural tangent line. The derivative's component perpendicular to $a$ stays bounded away from zero since the concentrating derivative pairs with $a$ by $o(1)$. Sufficiently short secants approximate these derivatives at each positive trial.

## 2. From individual remainders to the supremum

### Short selectors

Use the [doubled chord convention](theorems.md), $d_q=2(\sqrt q-\sqrt p)$, so $\|d_q\|_2=2H(p,q)$. Fix a tangent space $T$ with projection $\Pi$, actual simultaneous versions of the projected chords, and $R_q=(1-\Pi)d_q$. Write $B_r=\{q:H(p,q)\le r\}$ within the fitted model.

**Short selector hypothesis.** On each sufficiently small ball a countable list of trials determines the supremum of $|R_q(x)|$ outside a common null set. Every finite sublist can be visited in some order, possibly with extra visits from the list, with total chord length at most $Cr$. The order may depend on the finite sublist. No measurable choice of a path as a function of the data is needed.

Under this hypothesis,
$$
 \boxed{\quad \sup_{q\in B_r}\|R_q\|_2=o(r)
 \quad\Longleftrightarrow\quad
 \left\|\sup_{q\in B_r}|R_q|\right\|_2=o(r).\quad}
$$
The right side means (U-H), with measurable majorants permitted. The left side is a deterministic statement about distance to the tangent space.

**Proof.** A path $f_0,\ldots,f_m$ in $L^2$ of length $\ell$ with $\|f_i\|_2\le a$ satisfies
$$
 \int\max_i |f_i|^2\,d\mu
 \le \|f_0\|_2^2+\sum_{i=1}^m\|f_i-f_{i-1}\|_2\|f_i+f_{i-1}\|_2
 \le a^2+2a\ell.
$$
Telescope the squares and apply Cauchy–Schwarz. Orthogonal removal of the tangent is a contraction, so the projected remainder path has length at most the chord path length. Apply the estimate with $a=\sup_{B_r}\|R_q\|_2$ and $\ell\le Cr$. Monotone convergence over finite subsets gives the result. The reverse implication follows by integrating any one trial. The countable reduction is what permits replacing actual residuals by $L^2$ representatives along paths.

### Tame geometry supplies length

Suppose a maximizing displacement $b_r(x)\in\mathbb R^d$ has norm at most $Mr$. For every coordinate $j$ and threshold $t$, suppose $\{x:b_{r,j}(x)>t\}$ is a union of at most $K$ order-connected sets, uniformly in $r,j,t$. On a sorted list this indicator changes at most $2K$ times. Integrating the cut count from $-Mr$ to $Mr$ gives variation at most $4KMr$ per coordinate. The sum of Euclidean step lengths is at most $4dKMr$. A chord map with Lipschitz constant $A$ on the selected image gives $C=4AdKM$.

Choose a dense sequence in the selected image and one observation preimage per point. Sorting any finite prefix of preimages supplies the path. Pointwise continuity of the absolute residual on that image outside one common null set makes the dense sequence envelope-determining. The selector itself can jump.

For a compact definable chart ball and jointly definable, sectionwise continuous remainder, definable choice of a maximizer and uniform finiteness of definable subsets of the line give the required selector. The VC criterion for pairwise density comparisons and this level-set criterion for the maximizing **coordinates** are separate checks. A bound on one is not a proof of the other.

**Definable charts.** Suppose the observation is real, $F(h,x)$ is jointly definable in one o-minimal expansion of the real field with $F(0,\cdot)=0$, sections are continuous in $h$ near zero off one common null set, and $\|F_h-F_k\|_2\le L|h-k|$ on $B_r$. With $a(r)=\sup_{B_r}\|F_h\|_2$ there is a constant $C$ depending only on the definable family such that
$$
 \int\sup_{|h|\le r}|F(h,x)|^2\,d\mu(x)\le C\,L\,r\,a(r).
$$
Take the lexicographically first maximizer of $|F(\cdot,x)|$ on $B_r$ as selector. The sorted finite paths, started at zero, have length at most $(1+4dK)r$, and the path estimate gives $C=2(1+4dK)$. A definable observation subset needs a definable extension in the observation variable.

Consequently, for jointly definable square roots with these continuous sections and a local $L^2$ Lipschitz bound, **ordinary quadratic-mean differentiability at truth is equivalent to (U)**. The derivative has a definable representative, by right limits of the coordinate difference quotients and $L^2$ convergence along a subsequence. A remainder of order $r^{1+\eta}$ in norm gives a supremal remainder of order $r^{1+\eta/2}$. Quadratic-mean differentiability in a neighborhood with locally bounded Fisher information gives the Lipschitz bound, by the mean value inequality for scalar projections. A bound at truth alone does not.

## 3. Empirical control from oscillations

The useful assumption for the empirical process is a bound **on every small cell**. It can replace a separate VC verification. Here $B_r$ is again a parameter ball. For a real residual class $F_h$, $F_0=0$, define for $c\in B_r$, $0<\delta\le 2r$
$$
 W(c,\delta)=\sup_{h\in B_r,\ |h-c|\le\delta}|F_h-F_c|.
$$
Use common versions, measurable envelopes and pointwise separability, for instance parameter continuity off a common null set. Suppose under the sampling law $P$
$$
 \|W(0,r)\|_{P,2}\le a,\qquad
 \|W(c,\delta)\|_{P,2}\le L\delta.
$$
Then with $b=\min(a,Lr)$ and $\mathbb G_n=\sqrt n(P_n-P)$,
$$
 \boxed{\quad\sup_{n\ge1} E\sup_{h\in B_r}|\mathbb G_n F_h|
 \ \le C_d\sqrt{b Lr}.\quad}
$$
Thus $L=O(1)$ and $a=o(r)$ suffice. With $L=o(1)$ the second bound alone gives $o(r)$. The same argument works on a subset containing zero in a finite-dimensional ball. Bounds for the full root remainder transfer to the observed quotient by division by $\sqrt p$ on its positive support. Off-support mass still needs control, which the full root envelope supplies.

### Nested upper brackets

Here is the [Lean proof](#8-what-lean-checks). More generally index square-integrable functions $f_i$ by points $z_i$ in a finite-dimensional ball of radius $R$, allowing repeated points. Assume a common envelope of norm at most $b$ and, on each ball of radius $0<\delta\le R$, a common approximation $m$ with $|f_i-m|\le W$ and $\|W\|_2\le L\delta$. Both $m,W$ are square-integrable. Each domination holds simultaneously almost everywhere. The conclusion uses an integrable majorant, so no measurability of the supremum is needed. For the centered-ball assumptions above, a cell centered outside the index set can use any representative in it and twice its radius, costing a factor two in $L$.

Choose $D>0$ with $D\ge b$ and $D^2\ge bLR$. Put $a=2D$. Iterating a finite radius-$1/16$ cover of the unit ball gives covers at radii $R/16^k$ with log cardinality at most $c2^k$ for a space-dependent $c$. Assign each index to a covering ball. Use $m+W$ or the global envelope as an upper bracket, choosing the better norm bound for the gap to $f_i$. This gives
$$
 \|u_k(i)-f_i\|_2\le 2\min(b,LR/16^k)\le a/4^k.
$$

Start with the global envelope $U_0$ and set $U_{k+1}(i)=\min(U_k(i),u_{k+1}(i))$. The new gap still satisfies the level bound. **Every update is nonpositive** and its absolute value is bounded by the previous gap. The log number of possible histories through level $k$ is at most $2c2^k$ by summation, so the log number of updates is at most $6c2^k$ by counting pairs of successive histories.

For $g\le0$ with $\|g\|_2\le t$, $t>0$, the inequality $e^y\le1+y+y^2$ for $y\le0$ gives
$$
 P\exp(g/(t\sqrt n))\le \exp(Pg/(t\sqrt n)+1/n).
$$
Centering and independence give $E\exp(\mathbb G_n g/t)\le e$. For at most $e^s$ such functions, $s\ge0$, a nonnegative majorant of all their centered processes is
$$
 t\left(s+\sum_g \exp(\mathbb G_n g/t-s-1)\right).
$$
Indeed $v\le e^{v-1}$. Its expectation is at most $t(s+2)$. Thus the total expected cost of the updates is bounded by
$$
 \sum_{k\ge0} (a/4^k)(6c2^k+2)\le a(12c+4).
$$
The starting cost is at most $a$ by the variance bound. Stop at deterministic depth $4^k\ge\sqrt n$. Since $P_n(f_i-U_k(i))\le0$ simultaneously, only the population gap remains, at most $\sqrt n\,a/4^k\le a$ after scaling. This proves the one-sided bound $a(12c+6)$. Adding the majorants for both signs gives $(48c+24)D$. Take $D=\sqrt{bLR}$ when $0<b\le LR$. For $b=0$ use the vanishing common envelope directly.

### Supplying the cell bound

Apply the [path inequality](#short-selectors) to $F_h-F_c$. Suppose $F$ is $L^2$ Lipschitz with constant $M$ and on **every** clipped cell a countable envelope-determining list can be traversed on finite prefixes with parameter length at most $C\delta$. Then
$$
 \|W(c,\delta)\|_2^2\le (M\delta)^2+2M\delta\,MC\delta.
$$
This gives $L=\sqrt{1+2C}\,M$. A selector only for balls centered at truth does not directly supply this hypothesis. For a continuous definable residual on the observation line, choose a maximizing parameter for the absolute increment on the compact clipped ball. Uniform finiteness applies with $c,r,\delta$ as extra parameters. Its coordinates vary within $\delta$ of the center, so the [ordered selector argument](#tame-geometry-supplies-length) gives $C=4dK$. On exceptional observations choose the center when no maximum exists. Treat a nondefinable normalizer after the raw calculation.

* **Strict route.** Take $F_h=w_h-w_0-Ah$, $M=e(r)$. This gives (U) and the empirical remainder bound from the same cell argument.
* **Ordinary route.** DQM and local Lipschitz continuity give $M=O(1)$. On the central ball replace $M r$ in the individual norm bound by $a_0=\sup\|F_h\|_2=o(r)$. The path inequality gives $a\le\sqrt{a_0^2+2a_0 MCr}=o(r)$. The finite-sample proof still applies. Thus removing the VC check does not require strict differentiability.
* **One parameter.** On an interval with a.e. continuous sections, sort any finite list. Its length is at most $2\delta$. No observation order, definability or VC assumption is needed. This applies to a scalar chart even on a multivariate observation space.
* **Smooth envelope.** If the derivative difference has a common $L^2$ envelope of norm $o(1)$, the mean value inequality directly supplies $L=o(1)$. This includes the marginal and exponential routes after their existing reductions.
* **Intrinsic route.** On the projected graph the residual Lipschitz constant tends to zero. If the cell traversal property holds in those coordinates with the required actual versions, apply the same proof there. Definability of an integral projection is unnecessary when using the original chart.

For normalization $q_h=c(h)w_h$, the residual equals $c(h)F_h+(c(h)-c(0))Ah+(c(h)-c(0)-Dc(0)h)w_0$. A bounded scalar multiplier factors out of the empirical supremum bound. The last two terms have coefficients $o(r)$ against finitely many fixed square-integrable functions. Smooth restrictions work by the same finite-dimensional argument. For the intrinsic residual subtract the tangent projection of the chart error, again a finite sum with uniformly $o(r)$ coefficients when chart displacement is $O(r)$ and $A$ takes values in $T$. Finally adding back the linear part gives the $O(r)$ full-process bound. These are the inputs to [likelihood localization](theorems.md#2-two-sided-theorem-on-hellinger-balls). Consistency, reachability and the estimator comparison remain separate.

### A fixed Lipschitz envelope handles moving kinks

The [Lean proof](#8-what-lean-checks) needs only a pointwise Lipschitz envelope in $L^2$ and derivative zero for the remainder at truth almost everywhere. Two written tests illustrate the boundary.

* **Laplace location.** Set $w_h(x)=e^{-|x-h|/2}$. For $|h|,|k|\le a$ the reverse triangle inequality and the scalar mean value theorem on the two absolute distances give
  $|w_h-w_k|\le \tfrac12 e^{a/2}e^{-|x|/2}|h-k|$.
  The linear term has slope bounded by the same envelope. Doubling it suffices for the remainder. Its derivative at truth vanishes for every $x\ne0$, even though many observations encounter a kink somewhere in the patch.
* **Moving power edge.** For $w_h(x)=(x-h)_+^\gamma$ near the edge and $1/2<\gamma<1$, a common finite pointwise Lipschitz constant fails at every $x$ in the interior of the displacement interval. Compare $h=x$ with $k=x-t$ to obtain $t^{\gamma-1}$. Subtracting a finite linear slope cannot fix this divergence. Yet the squared derivative is locally integrable since $2\gamma-2>-1$. This explains why the selector proof still matters, for example at a moving beta endpoint with shape strictly between two and three and a smooth positive remaining factor.

### One parameter

**One parameter has a shorter proof.** For a path $F_t$, $|t|\le r$, $F_0=0$, let $a=\sup_t\|F_t\|_2$ and let $V$ be total variation in $L^2$ over this interval. If the sections are continuous off a common null set, then
$$
 \left\|\sup_t|F_t|\right\|_2^2\le a^2+2aV,\qquad
 E\sup_t|\mathbb G_n F_t|^2\le a^2+2aV
$$
when the norm uses the sampling law. The first inequality also holds with a reference measure. For the second, $f\mapsto\mathbb G_n f$ is a linear contraction from $L^2(P)$ to $L^2(P^n)$ by independence and centering. Apply the very same telescope of squares to the **random functions** on the sample space. Pass from finite sorted lists to a countable dense set and then use continuity, including continuity of means by domination from the first bound. For a root residual first divide on observed support, a contraction into $L^2(P)$. Thus $a=o(r)$ and $V=O(r)$ give both bounds. This even permits non-Lipschitz paths. The contraction trick requires a common short traversal of the whole index set. A selector maximizing at a single observation need not maximize a sample sum.

### A smooth envelope

**Smooth alternative.** On a common full-measure set suppose $q_h(x)$ is continuously differentiable throughout a ball and $\sup_h |\nabla q_h|\le H\in L^2(\mu)$. Then $H_r=\sup_{|h|\le r}|\nabla q_h-\nabla q_0|$ tends to zero in $L^2$ by domination. The mean value bound gives (U). For the empirical bounds $E^*\sup_{|h|\le r}|\mathbb G_ng_h|=O(r)$ and $E^*\sup_{|h|\le r}|\mathbb G_nD_h|=o(r)$, with $g_h=2(q_h/q_0-1)$ and $D_h=g_h-h^Ts$ on $S$, the parameter Lipschitz coefficients of $g$ and $D$ on $S$ are bounded by $2H/q_0$ and $2H_r/q_0$. For any such class $f_h$ vanishing at zero with Lipschitz coefficient $J$, symmetrization gives an upper bound twice the expected supremum of the absolute signed sums $n^{-1/2}\sum_i\epsilon_i f_h(X_i)$ with independent fair signs. Conditional on the sample, increments are sub-Gaussian with scale at most $|h-k|\sqrt{P_n J^2}$ by the product cosh bound. Use successive nets of meshes $2^{-j}r$ and cardinalities at most $(1+2^{j+1})^d$, starting with zero. Join each point to a nearest parent. A union bound and integration of the tails give expected maximal increment at level $j$ at most $C_d 2^{-j}r\sqrt{j+1}\sqrt{P_nJ^2}$. Sum, pass by continuity and take expectations to get $C'_d r\|J\|_{P,2}$. Thus both bounds follow without a VC assumption.

### Comparisons and VC dimension

[FlatModel.gaussian_of_crossing](../../lean/Asymptotics/Intrinsic/Crossing.lean#L233) takes the hypotheses of the countably approximable VC limit with one change. On a single Hellinger ball around truth, give a uniform bound on the length of a strictly alternating subsequence of pairwise comparisons. A length of three means two changes of winner. Observations with tied densities can be skipped. The check uses actual density versions, and monotonicity transfers the bound to the square roots.

| Available evidence | VC-subgraph dimension bound | Lean theorem |
|---|---:|---|
| Each strict comparison is the union of at most $K$ order-connected pieces | $2K$ | [ComparisonIntervals.vc](../../lean/Asymptotics/Intrinsic/Crossing.lean#L103) |
| A continuous sign witness with at most $K$ zeros on an interval containing all strict comparisons | $K+1$ | [ComparisonRoots.vc](../../lean/Asymptotics/Intrinsic/Crossing.lean#L169) |

The [local coverage lemma](../../lean/Asymptotics/Intrinsic/Crossing.lean#L213) accepts an arbitrary indexing family. Prove its alternation bound once and show that every density version in the ball equals some family member. This allows nonunique parametrizations and restrictions to held coordinates. The original paired-supremum route is also available via `LocalCrossing.vc`.

#### Four log-density forms

[LogCrossing](../../lean/Asymptotics/Intrinsic/LogCrossing.lean) verifies two zeros at most for the log differences of unequal pairs, giving **VC dimension at most three**. Off the indicated support all versions must agree. The intercept absorbs any normalizing constant. These lemmas concern complexity alone.

| Family | Log density on the support | Reason |
|---|---|---|
| [Beta](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L102) | $a+b\log x+c\log(1-x)$ on $(0,1)$ | Multiply the derivative by $x(1-x)$. |
| [Gamma](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L125) | $a+b\log x+cx$ on $(0,\infty)$ | Multiply the derivative by $x$. |
| [Normal](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L142) | $a+bx+cx^2$ on the line | The derivative is affine. |
| [Weibull](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L193) | $a+(k-1)\log x-bx^k$ on $(0,\infty)$ with $k,b>0$ | Rescale the derivative as below. |

The first three are instances of [log_pair_roots](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L58). For $a+bF+cH$, two distinct stationary points of a difference force equal coefficients of $F,H$ if their derivative vectors at those points are linearly independent. A constant difference is handled separately. Rolle's theorem rules out three zeros of a nonconstant difference.

For Weibull compare shapes $k,l$ and power coefficients $b,c$. The derivative of the log ratio multiplied by $x^{1-l}$ is
$$
 (k-l)x^{-l}-bk x^{k-l}+cl.
$$
For $k>l$ it decreases strictly and for $k<l$ it increases strictly. At equal shapes a stationary point forces $b=c$. This gives the same two-zero certificate even though the powers depend on the family member.

#### Sharpness

[comparison_sharp](../../lean/Asymptotics/Intrinsic/Crossing.lean#L174) proves that the interval bound $2K$ is optimal for ordered function classes. On a chain of $2K$ points every binary labelling is available, and each adjacent pair contributes at most one interval to a comparison.

The following extension to normalized densities is a written argument. For $K\ge1$ take $2K+1$ successive half-open unit bins with baseline height $h=1/(2K+1)$. Give each of the first $2K$ bins an independent perturbation $\pm\epsilon$ and subtract their sum on the last bin, with $0<2K\epsilon<h$. Use zero outside. Midpoints of the first $2K$ bins are shattered at root threshold $\sqrt h$. To have $K+1$ positive runs a pair must have positive differences on every odd bin and nonpositive differences on every even bin. The differences on odd bins before the last are $2\epsilon$, while those on even bins are at least $-2\epsilon$. Their total before the last is nonnegative, so normalization forbids a positive last difference. The interval bound thus remains sharp for densities. All examples can lie in an arbitrarily small ball about one of these densities by shrinking $\epsilon$.

The zero bound $K+1$ is sharp for real function classes by polynomial interpolation of arbitrary signs at $K+1$ distinct points using polynomials of degree at most $K$. These sharpness examples do not establish the exact VC dimension of any of the four normalized parametric families.

## 4. Normalization, restriction, marginalization and projection

**Normalizers.** If $q_h=c(h)w_h$ with a positive locally Lipschitz scalar $c$ differentiable at zero, (U) and the Lipschitz bound pass between $q$ and $w$. The product remainder is
$$
 c(h)R_w(h)+(c(h)-c(0))Dw_0h+(c(h)-c(0)-Dc_0h)w_0 .
$$
The constant need not be definable. When $q_h=w_h/\|w_h\|_2$ and $w$ is differentiable at zero and locally Lipschitz into $L^2$, the reciprocal norm has these properties wherever the norm is nonzero. In a VC argument let the scalar vary freely in an enlarged class.

**Marginalization under the smooth alternative.** Suppose $w_h(x,z)$ is a nonnegative joint square root, with a fixed conditional integration measure $\nu_x(dz)$ and outer measure $\mu(dx)$. Assume the smooth alternative on this product and strictly positive marginal norms throughout the local parameter ball for almost all $x$ in the common support. Then $q_h(x)=\|w_h(x,\cdot)\|_{L^2(\nu_x)}$ is continuously differentiable there. Indeed Fubini and dominated convergence give $C^1$ dependence into the fiber Hilbert space, and the derivative of the norm at a nonzero vector is its unit-vector pairing. Hence $|\nabla q_h(x)|\le\|H(x,\cdot)\|_{L^2(\nu_x)}$, a square-integrable bound. Common identically zero fibers can be discarded. This covers fixed binning, sums over counts and continuous latent variables. No observed information rank conclusion follows just from this contraction.

**Restriction.** A fixed invertible data transformation transports (U) by change of measure. For a differentiable parameter map $h=\phi(k)=Bk+o(|k|)$, the new remainder is $R_{\phi(k)}+A(\phi(k)-Bk)$, hence (U) persists. In the empirical bounds take a supremum on a larger ball plus $o(r)|\mathbb G_n s|$ for the remainder. The new information is $B^T I B$. This allows smooth, even nondefinable, reported coordinates and held slices. Restrict information before inversion.

### Projection without expanding coefficients

The [Lean transfer](#8-what-lean-checks) gives a shorter argument for the projected graph setting. Let $D\subset L^2(\mu)$ be a fixed finite-dimensional space with linear evaluations $e_x$ giving the chosen versions, and assume $x\mapsto\|e_x\|$ belongs to $L^2(\mu)$. Include the baseline, raw derivative range and tangent frame in $D$. For example one can evaluate in a fixed orthonormal basis of actual versions. The squared evaluation norm is then the sum of the squared basis functions.

Write the raw root as $w_y=b+Jy+F_y$ with $b\ne0$, $b,Jy\in D$ and $\|F_y\|_2=o(\|y\|)$. The usual normalizer is harmless since
$$
 \|w_y\|_2\ge\|b\|_2-(\|J\|+1)\|y\|\ge\|b\|_2/2
$$
locally. More generally suppose each law at Hellinger distance at most $r$ has
$\sqrt q=c_q(F_y+e_\cdot w)$ with $\|y\|\le Mr$, $|2c_q|\le M$ and $w\in D$. Write $\sqrt p=e_\cdot b_0$ and the projected chord as $e_\cdot j_q$. Then its normal remainder is exactly
$$
 N_q=2c_qF_y+e_\cdot u_q,\qquad u_q=2c_q w-2b_0-j_q.
$$
Flat secants give $\|N_q\|_2=o(r)$ uniformly. Hence
$$
 \|u_q\|\le\|N_q\|_2+M\|F_y\|_2=o(r).
$$
This controls the **sum** of all normalization and projection corrections. It requires no expansions of their coefficients.

For the empirical bound use coordinates $(y,2rc_q,u_q)$ with the maximum norm. Write $B$ for a common raw envelope of norm at most $tr$ and $W$ for a raw cell width of norm at most $L\delta$. In a nonempty cell of radius $\delta\le Mr$, the scalar center divided by $r$ has magnitude at most $2M$. Approximate by that scalar times the raw cell approximation plus the evaluation of the correction center. A valid width is
$$
 2M W+(\delta/r)B+\delta\|e_\cdot\|.
$$
Its norm is at most $(2ML+1+\|\|e_\cdot\|\|_2)\delta$ for $t\le1$. The global envelope $MB+(1+M)tr\|e_\cdot\|$ is arbitrarily small relative to $r$ by shrinking the patch. Thus [nested upper brackets](#nested-upper-brackets) apply in the enlarged fixed dimension. Either [raw constructor](#8-what-lean-checks) suffices. No definability of the integral coefficients enters.

### From a chart to Hellinger balls

There are two ways to use the result. For an intrinsic displacement, only an approximation of the chord to within $\eta r$ by a scaled first secant is needed. Its target component must belong to $T$, and the scaling must be $O(r)$. The energy argument gives the small normal component by best approximation. The [path bound](#short-selectors) applies if the projected residual itself has a short selector.

For a chart, apply the [path bound](#short-selectors) to the **raw** remainder $F_h=w_h-w_0-A\cdot h$ on the parameter ball. Its Lipschitz bound is $L+\|A\|$. With a tame maximizer this gives (U). A normalized chart may first require the product-rule transfer for [normalization](#4-normalization-restriction-marginalization-and-projection).

To get (U-H), use doubled root units and cover the entire Hellinger ball of radius $r$ with displacements of size at most $Mr$. Suppose $F_h=d_q-u_h$ in actual versions, $u_h\in T$. Represent tangent evaluation by $e_x:T\to\mathbb R$ with $\int\|e_x\|^2d\mu<\infty$, as supplied by any finite orthonormal basis with fixed versions. If $G$ majorizes the raw absolute remainder, projection gives
$$
 |d_q(x)-e_x(\Pi d_q)|\le G(x)+\|e_x\|\,\|G\|_2 .
$$
Indeed $\|\Pi d_q-u_h\|_2\le\|d_q-u_h\|_2$. The new envelope is $o(r)$ in $L^2$. Thus the chart route needs no definability of integrals defining $\Pi$. A local inverse bound on a single chart does not by itself establish coverage of every nearby law.

### Projected graphs

Fix $T$ finite dimensional with orthogonal projection $\Pi$. Use $d_Q=2(\sqrt q-\sqrt p)$, $v_Q=\Pi d_Q$, $R_Q=d_Q-v_Q$. In this section $B_r$ denotes the Hellinger ball around $P$ within the fitted laws. Define
$$
 \alpha(r)=\sup_{Q\ne Q'\in B_r}
 \frac{\|R_Q-R_{Q'}\|_2}{\|d_Q-d_{Q'}\|_2}.
$$
Take empty suprema as zero. The following two properties are equivalent.

1. $\alpha(r)\to0$.
2. Locally the chords form a graph $v+b(v)$ over a subset of $T$ containing zero, $b(0)=0$, $b(v)\perp T$, and the Lipschitz constant of $b$ on shrinking projected neighborhoods tends to zero.

Indeed Pythagoras gives $\|v_Q-v_{Q'}\|\ge\sqrt{1-\alpha(r)^2}\|d_Q-d_{Q'}\|$. Projection is injective for small $r$ and the graph slope is at most $\alpha(r)/\sqrt{1-\alpha(r)^2}$. Fix one such ball before shrinking. Taking one endpoint at truth shows that small projected radii within that graph imply small chord radii. The converse follows by contraction of projection.

**When does an open chart exist?** Exactly when the projected image of this local graph contains a neighborhood of zero in $T$. Then $v\mapsto v+b(v)$ is a strictly differentiable chart with derivative inclusion. In the opposite direction suppose a strictly differentiable chart of doubled chords has derivative $A$ onto $T$ with least singular value $s>0$, and its sufficiently small parameter neighborhoods cover Hellinger neighborhoods. Within $B_r$ in parameter space, chord distances are at least $(s-e(r))|h-k|$, and normal differences at most $e(r)|h-k|$. This proves the secant condition. To realize a small $v$, solve
$$
 h=A^{-1}\big[v-\Pi(d(h)-Ah)\big].
$$
This is a contraction on the closed parameter ball for $e(r)<s$ and $\|v\|\le(s-e(r))r$. Hence every sufficiently small projected vector occurs. In particular the reachability part of (G) follows by taking $v=u/\sqrt n$. A constrained subset still needs its own reachability check.

**Failure of the converse without filling.** Restrict the fair coin chart to probabilities $1/2$ and $1/2\pm2^{-j}$, $j\ge2$. Strict secant control descends from the smooth ambient chart and the tangent cone is the full line. A countable projection contains no interval. The [scale obstruction](counterexamples.md#geometry-and-vc-without-an-envelope) also prevents (G). Even (G) plus secant control does not give an open chart. Replace $2^{-j}$ by $1/j$ for $j\ge3$. For any nonzero target scalar $c$, choosing $j$ nearest $\sqrt n/|c|$ gives scaled probability displacement tending to $c$ with the appropriate sign. The projected set remains countable.

## 5. Curvature from log increments

Fix a truth $p$ in a normed parameter space and a reference measure $\mu$ on a fixed carrier. In a neighborhood of $p$ let $f_q=\exp(\ell_q)$ be measurable probability densities with real log densities. Write $h=q-p$ and $u=\ell_q-\ell_p$. Suppose that almost everywhere $\ell$ is Fréchet differentiable **at $p$** with derivative $A_x$, with measurable evaluations $x\mapsto A_x h$. Assume that for some integrable $W$ and all sufficiently small $h$, almost everywhere

$$
\max(f_p,f_q) u^2 \le W\|h\|^2.
$$

Then
$$
E_p[\ell_{p+h}-\ell_p] =
-\tfrac12 E_p[(A_X h)^2]+o(\|h\|^2).
$$

The Lean statement `Contrast.quadratic` also asks explicitly for $f_p(A_xh)^2\le W\|h\|^2$. This follows on paper by applying the first inequality to $h/n$ and passing to the limit for each fixed $h$. Only a countable union of null sets is involved for that $h$. No common null set over all directions is needed. The Lean lemma `secants` supplies both bounds together whenever $f_t\le D$ and $\|D\ell_t\|^2\le B$ on a parameter ball, by the mean value theorem with $W=DB$. Take both bounds at the same observation, with separate suprema over trial parameters. A bound on $f_t\|D\ell_t\|^2$ at matching parameters alone does not imply this argument.

### Proof

Use $g(u)=e^u-1-u$. The inequalities $e^u\ge 1+u$ and $e^{-u}\ge1-u$ give

$$
0\le g(u)\le u(e^u-1)\le \max(1,e^u)u^2.
$$

For the last step bound the exponential derivative on the segment from zero to $u$. Thus $f_p g(u)$ is integrable, and so is $f_p u=f_q-f_p-f_p g(u)$. Normalization gives $-E_p u=E_p g(u)$. Pointwise, $u=A_xh+o(\|h\|)$ and $g(u)=u^2/2+O(|u|^3)$. Hence

$$
\frac{f_p[g(u)-(A_xh)^2/2]}{\|h\|^2}\to0,
\qquad
\left|\frac{f_p[g(u)-(A_xh)^2/2]}{\|h\|^2}\right|\le 2W.
$$

Apply dominated convergence. This proves a full neighborhood limit, including changing directions. It requires neither a derivative of the score nor a separate centering argument. Centering and a score CLT remain relevant to the random linear term of an MLE theorem.

### Marginalization

In the proof the actual requirement is $f_p g(u)\le W\|h\|^2$, together with the linear term bound. The latter follows with $2W$ by taking directional limits as above. The distinction matters because the maximum of two densities times a squared log ratio need not behave well under averaging.

Write $k_t(x,y)$ for a positive joint density on fixed fibers and $f_t(x)=\int k_t(x,y)\,dy$. At fixed $x$ take expectation under the conditional law with weights $k_p(x,y)/f_p(x)$. Put $U=\log(k_q/k_p)$ and $v=\log(f_q/f_p)$. Then $E[e^U\mid x]=e^v$. Convexity of $r-1-\log r$ gives

$$
f_p(x)g(v)\le\int k_p(x,y)g(U)\,dy\le\|h\|^2\int W(x,y)\,dy.
$$

This proves the needed domination for the observed contrast by Tonelli. The conditional integral is well defined almost everywhere because the joint bound is integrable. On a small box let $D$ dominate joint densities and $B$ dominate squared joint log derivatives with $D(1+B)$ integrable. Then $D\sqrt B$ dominates the joint density derivatives. Differentiate under the fiber integral almost everywhere and divide by $f_p>0$ to get the observed log derivative. Conditional Cauchy–Schwarz bounds its squared evaluation times $f_p$ by $\|h\|^2\int DB\,dy$.

When arbitrarily close trials remove a set of positive true probability the expected log contrast is minus infinity. A Hellinger expansion can still make sense there.

## 6. Score identities without a score derivative

### One bound for the information identity

Let $p$ be the truth in a finite-dimensional Euclidean parameter space, $K$ a neighborhood of $p$, $\mu$ a fixed measure and $P=f_p\mu$. The Lean theorem `dominatedScore` takes measurable observation sections of $f_q$ and $s_q$ for each parameter $q\in K$ and of $H_p$ at the truth. For every $q\in K$ assume nonnegative normalized densities and, at every observation, the Fréchet derivatives
$$
 Df_q[h]=f_q\langle s_q,h\rangle,\qquad Ds_q[h]=H_qh.
$$
Require a single $W\in L^1(\mu)$ with
$$
 f_q(x)\big(1+\|s_q(x)\|^2+\|H_q(x)\|\big)\le W(x)\qquad(q\in K).
$$
The result gives integrability of the score, its outer product and the Hessian under $P$, together with
$$
 E_P s_p=0,\qquad E_P H_p=-E_P[s_p\otimes s_p].
$$

The same trial $q$ occurs in all factors of the bound. This permits compensation between density and derivative sizes. It does not require a fourth moment, a continuous Hessian, or invertible information. The original likelihood arguments still use their own continuity, rank and consistency results.

**Proof.** The envelope bounds the norm of the first derivative since $t\le1+t^2$ for $t\ge0$. Differentiate the normalizing integral at every interior point of $K$. Its derivative vanishes. Commuting the inner product with the integral gives $\int f_qs_q\,d\mu=0$ near $p$. Now differentiate that identity at $p$. The derivative is $f_q(H_q+s_q\otimes s_q)$, again bounded by $W$ since $\|s\otimes s\|=\|s\|^2$. Separate the two integrals using their individual integrability. The lemmas `ScoreIdentities.coord_sq` and `ScoreIdentities.matrix` recover coordinate second moments and the library's matrix representation in any dimension.

### A score that is only Lipschitz

On a closed ball about $p$, assume measurable observation sections, normalized nonnegative densities, $Df_q=f_q s_q^*$, $f_q\le M$, $\|s_q\|\le L$ and $\|s_q-s_p\|\le L\|q-p\|$. Require $M(L+L^2)$ integrable and a measurable $H_p$ with $Ds_p=H_p$ almost everywhere under the reference measure. The density derivative bound gives $|f_q-f_p|\le ML\|q-p\|$, hence
$$
 \|f_q s_q-f_p s_p\|\le M(L+L^2)\|q-p\|.
$$
Differentiate normalization at each interior point to center the weighted score. Differentiate that zero integral only at $p$ using hasFDerivAt_integral_of_dominated_loc_of_lip'. This gives the mean Hessian identity. The radial bound implies $\|H_p\|\le L$ almost everywhere. The existing exponent margin $a-2b>1/2$ suffices for this route in any dimension.

This is `lipschitzScore` in [LipschitzScore](../../lean/Asymptotics/Basic/LipschitzScore.lean), for a convex neighborhood in any finite Euclidean dimension.

### Centering from the affinity

[Affinity](../../lean/Asymptotics/Intrinsic/Affinity.lean) proves score centering by differentiating twice the affinity with the true law. The parameter lives in Euclidean space of any finite dimension. On a neighborhood $K$ of the truth $p$ assume positive normalized densities relative to $\mu$, measurable observation sections, and
$$
 Df_q(x)=f_q(x)s_q(x)^*,\qquad f_q(x)\|s_q(x)\|^2\le W(x),\qquad W\in L^1(\mu).
$$
The Lean statement also takes a measurable, integrable score at the truth under $P_p=f_p\mu$. This integrability already appears in both applications. Neither a Hessian nor measurability of all trial scores is required.

For each observation, differentiate $2\sqrt{f_q}$ by [doubledRootScore](../../lean/Asymptotics/Intrinsic/ScoreChart.lean). The derivative norm is at most $\sqrt W$. Hence
$$
 A(q)=2\int\sqrt{f_p f_q}\,d\mu
$$
has derivative integrand bounded by $\sqrt{f_p}\sqrt W$, integrable by Cauchy–Schwarz. The inequality $2\sqrt{f_p f_q}\le f_p+f_q$ gives $A(q)\le 2=A(p)$. Evaluating the derivative at this interior maximum yields $0=DA(p)=E_p[s_p]^*$.

### Centering from two-sided reach

[centered_of_reach](../../lean/Asymptotics/Intrinsic/Centering.lean) uses no derivative or common support assumption. Let $Q$ consist of normalized nonnegative measurable densities relative to $\mu$, with $p\in Q$. Write $r=\sqrt p$ and $c(q)=2(\sqrt q-r)$. Let $J$ be a real linear isometry from $\mathbb R^d$ to $L^2(\mu)$ such that $Ju=\sqrt p\langle s,u\rangle$ almost everywhere for every $u$. Assume that for each $u$ and $\delta>0$, every sufficiently large $n$ admits $q\in Q$ with $\|\sqrt n c(q)-Ju\|<\delta$.

Normalization gives the exact identity
$$
\langle c(q),r\rangle=-\|\sqrt q-r\|^2.
$$
Every scaled chord is therefore in the closed half-space $\langle z,r\rangle\le0$. Lean proves the needed inequality by $2\sqrt{pq}\le p+q$. By reachability both $Ju$ and $-Ju$ are in this half-space, so $\langle Ju,r\rangle=0$. Using the frame representation gives
$$
E_p\langle s,u\rangle=0.
$$
This proof uses both signs. At a boundary with only one-sided reach, the half-space argument alone does not give equality.

### The squared score controls the doubled root

Take a density chart $h\mapsto f_h$ on a closed ball about zero in a real normed space, with $p=f_0$. Off one common null set assume that for every $h$ in the ball,
$$
f_h(x)>0,\qquad Df_h(x)=f_h(x)s_h(x),\qquad
f_h(x)\|s_h(x)\|^2\le W(x),\qquad W\in L^1(\mu).
$$
Here $s_h(x)$ is a continuous linear functional on directions. The envelope controls a product at the same parameter. It need not separately dominate the supremum of each factor.

The chain rule gives
$$
D(2\sqrt{f_h(x)})=\sqrt{f_h(x)}s_h(x).
$$
The squared operator norm is exactly the bounded product. The mean value inequality on the ball, followed by squaring, gives
$$
\big[2(\sqrt{f_h(x)}-\sqrt{p(x)})\big]^2\le W(x)\|h\|^2 .
$$
In particular no factor of four is lost. Density differentiability also gives the observation-wise continuity on the ball. Neither step differentiates the score.

This is `of_score` in [ScoreChart](../../lean/Asymptotics/Intrinsic/ScoreChart.lean).

### A fixed reference law

Fix a truth $p$. Choose a single law $P_r$ that dominates every $P_q$ on a neighborhood of $p$. Use $P_r$ as the base measure in `dominatedScore` and take $R_q=dP_q/dP_r$ as its density. The reference point $r$ stays fixed when differentiating, so $D R_q[h]=R_q\langle s_q,h\rangle$. In particular the score is unchanged. If $R_q\le D$ and $\|s_q\|,\|H_q\|\le E$ throughout the neighborhood, a single integrable bound suffices,
$$
 R_q(1+\|s_q\|^2+\|H_q\|)\le D(1+E^2+E).
$$
It suffices that $E\in L^2(P_r)$ because $P_r$ is a probability law. This choice permits the exact same normalization argument for counts and continuous observations. The fitted likelihood is still the original likelihood. The reference law only enters the population calculations.

## 7. Moving powers and the two-point bound

Fix $0<a\le1$. Take either $g(x)=|x|^a$ or $g(x)=(x_+)^a$. For every
$x\ne0$ and every displacement $h$,

$$
|g(x-h)-g(x)|\le |x|^{a-1}|h|.
$$

The coefficient is sharp on the positive side by taking $h=x$. For two
nonnegative arguments $x>0,y\ge0$, compare $y^a$ with $x^{a-1}y$ using
the decreasing power $a-1$. Subtract $x^a$ in the appropriate order. The
absolute power follows by the reverse triangle inequality. For the
positive part, if $x<0<y$, split at $y=|x|$. On the smaller side bound
$y^a$ by $|x|^a$, on the larger by $|x|^{a-1}y$. Both bounds fit
$|x|^{a-1}(y+|x|)$.

### Sharp local threshold

For every $r>0$, each of the two functions satisfies

$$
\exists W\in L^1(-r,r),\quad
\forall |h|\le r,\quad
(g(x-h)-g(x))^2\le W(x)h^2\quad\text{a.e. in }x
\quad\Longleftrightarrow\quad a>1/2.
$$

For sufficiency use $W(x)=|x|^{2a-2}$ away from zero. For necessity,
**the exceptional set may depend on the displacement**. Intersect the
good sets for countably many dense displacements, then use continuity to
pass to all displacements at each remaining observation. Only now take
$h=x$ for $0<x<r$. This forces $W(x)\ge x^{2a-2}$.

For a moving endpoint with density factor $(x_+)^{b-1}$, the root power
has $a=(b-1)/2$. The theorem treats the singular-slope range $1<b\le3$
and gives the cutoff $b>2$ there. For $b>3$ the slope is locally bounded.
A fixed endpoint involves no translation and imposes no such condition.
Smooth prefactors, normalization and other free coordinates need their
own estimates.

### GED over the entire line

Write the root as $K\exp(-b|x|^a)$, $b>0$. For $|h|\le r$,
subadditivity gives $|x|^a\le |x-h|^a+r^a$. The larger exponential
is therefore at most $\exp(br^a-b|x|^a)$. Apply the exponential secant
bound and the power estimate. A valid envelope for the **squared doubled**
root increment divided by $h^2$ is

$$
(2|K|b e^{br^a})^2 |x|^{2a-2} e^{-2b|x|^a}.
$$

Lean proves its integrability for $1/2<a\le1$. The GED application
uses kernel width $w>0$, $b=1/(2w^a)$, the actual normalizing constant
and translation by the true location. It concerns a fixed exponent
and width, including fixed exponents below the free-fit constraint.

### Two displaced trials

The [square-root test](theorems.md) uses a second displacement. For either
power above and $1/2\le a\le1$, Lean proves, for every $x\ne0$,
$$
 |g(x-h)-g(x-k)|^2
 \le 3 |x|^{2a-2} (|h|+|k|)|h-k|.
$$
Anchor the secant at the larger of the two displaced distances, $z$.
Write $D=|h-k|$ and $R=|h|+|k|$. The case $z=0$ is trivial.
If $z\ge|x|$, use $D\le R$. Otherwise use $D\le2z$ and
$|x|\le z+R$ to get $D|x|\le3Rz$. Then $z^{2a-1}\le|x|^{2a-1}$
gives the bound. The radial necessity proof still applies with $k=0$.
The same exponential secant as above gives the two-point GED bound
with three times the displayed squared envelope.

### Passing the inequality through a chart

Write $\Delta=\|h-k\|$ and $R=\|h\|+\|k\|$. A common root slope
$B(x)$ in $L^2$ suffices since $\Delta^2\le R\Delta$. A locally
Lipschitz reparameterization fixing truth multiplies the right side
by at most the squared Lipschitz constant. A fixed invertible change of
observation variable multiplies the root and its envelope by the
square root Jacobian.

For raw roots $w_h$ with $0<\|w_0\|_2<\infty$, suppose
$|w_h-w_k|\le B\sqrt{R\Delta}$. Their norms stay bounded below
locally by the case $k=0$, and
$|\|w_h\|_2-\|w_k\|_2|\le\|B\|_2\sqrt{R\Delta}$.
Subtraction of the two normalized roots gives the same estimate
with envelope $C(B+|w_0|)$ since $|w_k|\le |w_0|+\|k\|B$.
For a marginal root $\|w_h(x,\cdot)\|_2$ the reverse triangle
inequality instead gives envelope $\|B(x,\cdot)\|_2$, square
integrable by Tonelli. This covers all M rows using the **joint**
majorants in the [application calculations](applications.md).
Use common section versions for the fiber integrals. Positivity on
the fixed support and the joint derivative bounds justify
differentiation of these norms. Rank is checked after marginalization.

### Features that move with several parameters

Near a feature at $m(h)$ with Lipschitz constant at most $K\ge1$,
put $d_h=|x-m(h)|$ and $d=d_0$. After subtracting a smooth common
height, suppose the remainder satisfies $|g_h|\le C d_h^a$ and its
parameter derivatives on the smooth pieces are bounded by
$C d_h^{a-1}$, $1/2<a<1$. Take a slightly smaller exponent to absorb
logarithms. Work locally and omit the single point $d=0$.

* If $d>2KR$, integrate the slope to get $C d^{a-1}\Delta$.
* Always $|g_h-g_k|\le C'\Delta^a$. If $d_h\le2K\Delta$, both
  distances are $O(\Delta)$. Otherwise the segment stays at least
  $K\Delta$ from the feature, and integration gives the claim.
  For $d\le2KR$ use
  $\Delta^{2a}\le \Delta R^{2a-1}\le C\Delta R d^{2a-2}$.

The squared envelope $C(1+d^{2a-2})$ is integrable near the feature.
For P and B the moving density power $b-1$ gives root exponent
$(b-1)/2$, requiring $b>2$ only at the moving edge. For GED and SGED
the exponent is the shape itself, with threshold $1/2$ for moving
knots. A fixed reported mean can still move the physical knot. For
a genuinely fixed knot the nuisance slopes suffice. Away from these
features use the tail bounds in [P, B and J](applications.md).
For a translated pure power, [power_pair](../../lean/Asymptotics/Intrinsic/PowerFeature.lean)
gives the explicit squared envelope $3|x|^{2a-2}$ for $1/2\le a\le1$.
The envelope loses integrability at equality. Necessity for that
power follows already from the radial threshold.

## 8. What Lean checks

| Step | Declaration |
|---|---|
| Path inequality, short selectors | `iff_normalSmall` ([Energy](../../lean/Asymptotics/Intrinsic/Energy.lean)), `OrderedSelector.short` ([Selector](../../lean/Asymptotics/Intrinsic/Selector.lean)) |
| Thin boxes to a uniform remainder, with box data as input | `BoxTest.uniformFlat` ([Box](../../lean/Asymptotics/Intrinsic/Box.lean)) |
| Projection of a chart envelope | `ChartFlat.project` ([ChartEnvelope](../../lean/Asymptotics/Intrinsic/ChartEnvelope.lean)) |
| Ray equivalence | `rayUpper_iff_differentiable` ([Rays](../../lean/Asymptotics/Intrinsic/Rays.lean)) |
| Strict differentiability and energy | `strict_iff_continuous`, `strict_iff_energy` ([Strict](../../lean/Asymptotics/Intrinsic/Strict.lean)) |
| Secants, graphs and charts | `flatSecants_iff_graph`, `strictChart_iff` ([Graph](../../lean/Asymptotics/Intrinsic/Graph.lean)) |
| Scalar paths | `PathBound.maximal`, `gaussian_of_path` ([PathProcess](../../lean/Asymptotics/Intrinsic/PathProcess.lean)) |
| Nested brackets, oscillation | `BracketChain.maximal` ([Brackets](../../lean/Asymptotics/Intrinsic/Brackets.lean)), `Oscillation.maximal` ([Oscillation](../../lean/Asymptotics/Intrinsic/Oscillation.lean)) |
| Lipschitz remainder to oscillation | `LipschitzRemainder.rawOscillation` ([RawOscillation](../../lean/Asymptotics/Intrinsic/RawOscillation.lean)) |
| Normalization and projection by cancellation | `RawKernelCover.gaussian` ([RawKernel](../../lean/Asymptotics/Intrinsic/RawKernel.lean)) |
| Contrast curvature | `Contrast.quadratic`, `quadratic_of_gap`, `secants`, `marginal_gap` in the research file [Contrast.lean](lean/Contrast.lean), with a Student and a Laplace instance |
| Centering | `centered_of_reach` ([Centering](../../lean/Asymptotics/Intrinsic/Centering.lean)), [Affinity](../../lean/Asymptotics/Intrinsic/Affinity.lean) |
| Two-point power bound | `power_pair` ([PowerFeature](../../lean/Asymptotics/Intrinsic/PowerFeature.lean)) |

### Inputs that Lean does not derive

The input `GradientBox` explicitly supplies a measure-preserving line parametrization for each direction, the fundamental theorem along almost every line, the moving frame trace identity, the integrated energy bound, and regularity of the secants on positive-energy observations. `BoxTest` and `ChartBoxes` ask for such data along arbitrary approaching sequences, with a displacement comparison. These inputs have no conclusion about convergence in L². The automatic construction of the rotated boxes from the Euclidean model, the translated-segment Lipschitz argument, and the derivation of linewise absolute continuity from definability are written arguments. Neither a formal o-minimal cell decomposition theorem nor an automatic definable selector is assumed available in Lean. The comparison-set VC check and the selector-coordinate check remain distinct.

For a chart application, use the chart version if the law-space orthogonal projection or the Hellinger ball itself has unknown definability. Prove the raw envelope on ordinary parameter balls, handle any normalization, then verify the coverage and actual version equalities for `ChartFlat.project`. No chart inverse, attainment or global consistency follows from this calculation alone.

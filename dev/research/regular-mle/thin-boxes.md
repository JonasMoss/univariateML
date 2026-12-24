# Thin boxes and short selectors

At one truth, the local envelope problem splits into **energy** and **length**. Energy controls the largest individual $L^2$ remainder. Length controls the price of moving the supremum inside the integral. Both arguments allow arbitrary finite parameter dimension. Only the construction of a short selector uses an ordered observation space.

This note gives an alternative to the blow-up and Poincaré argument in [theory, Section 3](theory.md#3-an-energy-criterion). The proof below uses one low-energy line in each coordinate direction. The [Lean status](lean-plan.md#energy-and-selectors) distinguishes the checked implications from the geometric input.

## 1. The intrinsic equivalence

Use the [doubled chord convention](intrinsic.md), $d_q=2(\sqrt q-\sqrt p)$, so $\|d_q\|_2=2H(p,q)$. Fix a tangent space $T$ with projection $\Pi$, actual simultaneous versions of the projected chords, and $R_q=(1-\Pi)d_q$. Write $B_r=\{q:H(p,q)\le r\}$ within the fitted model.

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

### How tame geometry supplies length

Suppose a maximizing displacement $b_r(x)\in\mathbb R^d$ has norm at most $Mr$. For every coordinate $j$ and threshold $t$, suppose $\{x:b_{r,j}(x)>t\}$ is a union of at most $K$ order-connected sets, uniformly in $r,j,t$. On a sorted list this indicator changes at most $2K$ times. Integrating the cut count from $-Mr$ to $Mr$ gives variation at most $4KMr$ per coordinate. The sum of Euclidean step lengths is at most $4dKMr$. A chord map with Lipschitz constant $A$ on the selected image gives $C=4AdKM$.

Choose a dense sequence in the selected image and one observation preimage per point. Sorting any finite prefix of preimages supplies the path. Pointwise continuity of the absolute residual on that image outside one common null set makes the dense sequence envelope-determining. The selector itself can jump.

For a compact definable chart ball and jointly definable, sectionwise continuous remainder, definable choice of a maximizer and uniform finiteness of definable subsets of the line give the required selector. The VC criterion for pairwise density comparisons and this level-set criterion for the maximizing **coordinates** are separate checks. A bound on one is not a proof of the other.

## 2. Getting the energy bound without nearby gradient convergence

Let $w_h$ be a real kernel near $0\in\mathbb R^d$, $d\ge1$, with $w_0\in L^2(\mu)$. Write $G(h,x)$ for its gradient in the chart, using zero where the full derivative does not exist. Set $A(x)=G(0,x)$ and $E(x)=|A(x)|^2$. Assume $E$ integrable, the common section continuity and linewise absolute continuity in [Section 3](theory.md#3-an-energy-criterion), joint measurability, and
$$
 \limsup_{r\downarrow0}\ \mathop{\rm ess\,sup}_{0<|h|<r}
   \int |G(h,x)|^2\,d\mu(x)\le\int E\,d\mu .
$$
Use a local $L^2$ Lipschitz constant $L$. The translated-segment argument in Section 3 supplies one under its hypotheses. Assume the reference measure is sigma finite. We prove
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

## 3. Returning to Hellinger balls

There are two ways to use the result. For an intrinsic displacement, only an approximation of the chord to within $\eta r$ by a scaled first secant is needed. Its target component must belong to $T$, and the scaling must be $O(r)$. The energy argument gives the small normal component by best approximation. Section 1 applies if the projected residual itself has a short selector.

For a chart, apply Section 1's path bound to the **raw** remainder $F_h=w_h-w_0-A\cdot h$ on the parameter ball. Its Lipschitz bound is $L+\|A\|$. With a tame maximizer this gives (U). A normalized chart may first require the product-rule transfer in [Section 2](theory.md#2-the-statistical-theorem).

To get (U-H), use doubled root units and cover the entire Hellinger ball of radius $r$ with displacements of size at most $Mr$. Suppose $F_h=d_q-u_h$ in actual versions, $u_h\in T$. Represent tangent evaluation by $e_x:T\to\mathbb R$ with $\int\|e_x\|^2d\mu<\infty$, as supplied by any finite orthonormal basis with fixed versions. If $G$ majorizes the raw absolute remainder, projection gives
$$
 |d_q(x)-e_x(\Pi d_q)|\le G(x)+\|e_x\|\,\|G\|_2 .
$$
Indeed $\|\Pi d_q-u_h\|_2\le\|d_q-u_h\|_2$. The new envelope is $o(r)$ in $L^2$. Thus the chart route needs no definability of integrals defining $\Pi$. A local inverse bound on a single chart does not by itself establish coverage of every nearby law.

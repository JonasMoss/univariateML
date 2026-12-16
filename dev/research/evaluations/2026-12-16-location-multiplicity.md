# How many locations can maximize a Cauchy or Student likelihood?

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Written proofs and [exact checks](2026-12-16-location-multiplicity/count.py). Use a nonempty sample on the real line with $k$ distinct levels $x_i$ and positive integer counts $m_i$, of sum $n$. Fit just the location. The three widths in this result are

| Model | Fixed coefficients | Squared width $b$ |
| --- | --- | --- |
| [Cauchy](../../../univariateML-cpp/include/cppunivariate/distributions/cauchy/README.md) | scale | $\mathrm{scale}^2$ |
| [Location-scale Student](../../../univariateML-cpp/include/cppunivariate/distributions/lst/README.md) | df and sigma | $\mathrm{df}\,\sigma^2$ |
| [Standardized Student](../../../univariateML-cpp/include/cppunivariate/distributions/std/README.md) | nu and sd | $(\nu-2)\mathrm{sd}^2$ |

Assume positive scales, positive df and $\nu>2$ in the standardized model. No conjecture or genericity assumption is needed.

1. **Exact multiplicity on arbitrary inputs.** Formula (1) below gives a polynomial sign condition on the levels and $b$ for **each** possible number of winners. It uses no polynomial root isolation or critical-height comparisons. It handles repeated critical points and simultaneous ties below the optimum. Formula (2) specifies every location.
2. **Sharp range.** At most $k$ locations can win. For each $1\le r\le k$ some integer histogram on $k$ real levels has exactly $r$ winners, all nondegenerate. Its levels can be algebraic at unit width. For $k\ge3$ the examples can have $r-1$ independent tie conditions in the level coordinates at fixed counts. But for $k\ge3$ with **equal counts** the upper bound drops to at most $k-1$.
3. **Higher ties have higher codimension.** If $k\ge2r-1$, the locus of at least $r$ winners at any fixed counts has codimension at least $r-1$. The bound is sharp.
4. **Three distinct global maxima already occur for five observations.** There is an explicit algebraic transition from one to three to two winners. It is detailed below.

These results extend the [one- and two-level rules](2026-11-27-uniq-generic-math-report.md#student-with-df-and-sd-held) and [generic uniqueness at three or more levels](2026-11-27-uniq-locscale-math-report.md#cauchy-held-scale). They concern the mathematical estimator. There are no changes to the numerical fitters.

## A coefficient criterion for each multiplicity

In all three models the likelihood is a positive constant times a strictly negative power of

$$
 P(t)=\prod_{i=1}^k q_i(t)^{m_i},\qquad
 q_i(t)=(t-x_i)^2+b.
$$

Thus the MLEs are precisely the real global minima of $P$. They exist by coercivity and lie in the sample hull by the signs of the outer derivatives. Write

$$
 S(t)=n^{-1}\sum_i m_i(t-x_i)\prod_{j\ne i}q_j(t),\quad d=2k-1.
$$

This is monic of degree $d$ and $P'=2nS\prod_i q_i^{m_i-1}$. Between two global minima there is at least one additional critical point, so $r$ winners imply $2r-1\le d$. This also bounds the count of nondegenerate or degenerate local minima by $k$.

Here is a direct sign formula for the count. It only needs symmetric matrices of order $d$ and coefficient arithmetic. To evaluate it, use the algebra $A=\mathbb R[t]/S$ and write $H(f)$ for its symmetric trace matrix

$$
 H(f)_{ij}=\operatorname{Tr}_A(M_{t^{i+j}f}),\quad 0\le i,j<d,
$$

where $M_g$ multiplies by $g$. All matrix entries use just the companion matrix of $S$. If $a$ is an array of signs, let $V(a)$ count sign changes after zeros are deleted and put

$$
 D(a)=V(a)-V(((-1)^j a_j)_j).
$$

For a symmetric matrix $B$ use the sign array of the coefficients of $\det(zI-B)$, in descending order starting at index zero. Then $D$ is exactly the signature (positive minus negative inertia). Indeed Descartes' rule bounds the positive and negative root counts by the two variations. Their sum is at most the degree after removing zero roots, by counting across each gap between nonzero coefficients. All roots are real, forcing equality.

Form the following two symmetric matrix polynomials in a scalar $y$:

$$
 B_1(y)=yH(1)-H(P),\qquad
 B_2(y)=y^2H(1)-2yH(P)+H(P^2).
$$

Take the nonleading characteristic coefficients of each matrix in order. Substitute $y=P(t)$ and reduce modulo $S$ to get a list $g_1,\ldots,g_{2d}$. For a sign word $a\in\{-1,0,1\}^{2d}$ put

$$
 J(a)=D(1,a_1,\ldots,a_d)+D(1,a_{d+1},\ldots,a_{2d}).
$$

Use $L_0(z)=1-z^2$ and $L_{\pm1}(z)=(z^2\pm z)/2$. Define rational coefficients $c_e$ by the universal polynomial

$$
 \sum_{e\in\{0,1,2\}^{2d}} c_e Z^e
 =\sum_{a:J(a)=0}\prod_{j=1}^{2d}L_{a_j}(Z_j).
$$

Then the exact cardinality is

$$
 \boxed{r=\sum_e c_e\,\operatorname{sig} H\left(\prod_j g_j^{e_j}\right).} \tag{1}
$$

In particular the exceptional locus of any given multiplicity is explicitly a union of polynomial sign conditions **in the input alone**. Signatures on the right are $D$ applied to characteristic coefficient signs. Only positive powers of $n$ need clearing in the data-dependent coefficients. To describe the maximizing set itself, use

$$
 \boxed{S(t)=0,\qquad J\big((\operatorname{sign} g_j(t))_j\big)=0 .} \tag{2}
$$

This is a local test at a proposed location. There is no other location variable. For exact algebraic inputs, if desired isolate the roots of $S$ and test (2) to list the coefficients. For arbitrary reals the sign statements are mathematical equivalences requiring exact comparisons.

**Proof.** For any real polynomial $f$,

$$
 \operatorname{sig}H(f)=\sum_{s\text{ distinct real root of } S}\operatorname{sign} f(s).
$$

Indeed decompose the algebra by real coprime primary factors. At a real root of multiplicity $h$, the form on $u,v$ is $hf(s)u(s)v(s)$, since only the diagonal of multiplication in the local power basis contributes. A nonreal conjugate pair contributes $2h\operatorname{Re}(f(s)u(s)v(s))$ on complex evaluations, which is either zero or has one positive and one negative direction. All nilpotent directions lie in the radical. No squarefree hypothesis enters.

At a real root $t$ of $S$, apply this identity to $P(t)-P$ and $(P(t)-P)^2$. Each distinct real critical point with strictly smaller $P$ contributes two to the sum of signatures, and every other point contributes zero. This proves (2). The polynomial in the definition of $c_e$ indicates precisely the sign words with $J=0$. Summing its values at the real roots and using the trace identity once more proves (1). In particular complex stationary points with real critical values cannot create spurious winners.

### Evaluating the formula without exponential expansion

At most $d$ sign words occur on the real roots, even after any initial segment of the list. Start with the empty word and the unit monomial. Maintain the realized words as columns and a basis of monomials whose signs on them form an invertible square matrix. For each new form append $-1,0,1$ to each column and multiply each row monomial by the new form to powers $0,1,2$. With $0^0=1$ the expanded matrix is the Kronecker product with an invertible three-point Vandermonde matrix. Its product with the vector of word counts is exactly the vector of trace signatures for the expanded monomials. Solve, discard zero-count columns and select independent rows for the next step. Finally sum the counts with $J=0$.

This takes at most $6d^2$ signature queries. Polynomial reductions, characteristic coefficients and the sign-array linear algebra use polynomially many field operations in $k$ and $\log(1+n)$, since repeated squaring evaluates $P\bmod S$ and every power inside a trace is reduced. This is an **arithmetic** bound. The bit sizes can be large. No practicality claim for a floating-point fitter follows.

## How exceptional are higher ties?

Fix the counts and width. On the ordered $k$-level chart, if $k\ge 2r-1$ then the locus of **at least** $r$ global winners has codimension at least $r-1$. More precisely it lies in a countable union of smooth submanifolds of that codimension. In particular a triple tie costs at least two coordinates once there are five distinct levels. The bound is attained for suitable integer counts by the construction below. This generalizes [pairwise gradient separation](2026-11-27-uniq-locscale-math-report.md#cauchy-held-scale) to simultaneous ties, including degenerate critical points.

Indeed pick $r$ distinct winning locations $t_j$. Partition their incidence set with the levels according to the multiplicities $h_j$ as roots of $S$. Each equation $S^{(h_j-1)}(t_j)=0$ has a simple root. The implicit function theorem gives local smooth functions of the levels for the locations, valid for the incidence set with those multiplicities. They need not remain stationary off that set.

Take the differences from the first of the $r$ log products evaluated on these graphs. At the incidence point the terms from differentiating the locations vanish by stationarity. A dependence of these $r-1$ gradients would give coefficients $c_j$ not all zero with $\sum_j c_j=0$ such that, upon dividing by the nonzero counts and the common factor two,

$$
 \sum_{j=1}^r c_j\frac{z-t_j}{(z-t_j)^2+b}=0
 \quad\text{at every }z=x_i .
$$

The numerator after clearing denominators has degree at most $2r-2$ by the zero sum, and is nonzero by the distinct complex poles. This contradicts $k\ge2r-1$. Thus the zero set of the height differences is locally smooth of codimension $r-1$. Second countability gives a countable subcover on each multiplicity stratum in the incidence space, and dropping the location coordinates on each graph gives the claimed covering in level space.

## A three-winner sample

Use $b=1$ and the five observations $(-\sqrt t,-\sqrt t,0,\sqrt t,\sqrt t)$ for $t>0$. Let $T$ be the unique positive zero of

$$
 256T^5-1973T^4-7292T^3-4310T^2-1100T-125=0.
$$

Then $10<T<11$. The full answer is

| Data | Winning locations |
| --- | --- |
| $0<t<T$ | $0$ |
| $t=T$ | $0$ and $\pm\sqrt{z_+(t)}$ |
| $t>T$ | $\pm\sqrt{z_+(t)}$ |

Here $z_+(t)$ is the larger root of $5z^2+(10-6t)z+t^2-2t+5=0$. To prove the rule put $z$ equal to the squared location. Minimize

$$
 F_t(z)=(1+z)((z+1+t)^2-4zt)^2,\qquad z\ge0.
$$

Its derivative is the displayed quadratic times the positive factor $(z+1+t)^2-4zt$. The derivative is positive at zero for every $t$, so there is at most one competing positive local minimum, necessarily $z_+$. At $t=1$ the origin wins alone. At $t=16$ the candidate $z=16$ already beats the origin. The order can change only through a tie. Indeed strict uniqueness at zero persists locally by positive derivative there, compactness of the rest of any bounded interval and coercivity uniform for $t$ in compact sets. A strict improvement over zero likewise persists.

At a tie the quartic $(F_t(z)-F_t(0))/z$ has a multiple root. Its discriminant equals $-(1+t)^4$ times the displayed quintic, by the [symbolic check](2026-12-16-location-multiplicity/count.py). Descartes' rule and the endpoint signs give only one possible positive transition. The required tie must therefore occur there, establishing the entire table. Its real-algebraic construction makes no claim of binary64 representability.

## Why equal counts cannot give k winners for k at least three

Divide out the common count and scale to $b=1$. If $P$ attained its minimum $c>0$ at $k$ points, $P-c$ would be the square of a monic real degree-$k$ polynomial $R$ by the double roots. The conjugate factors $R\pm i\sqrt c$ select one root each from every pair $x_j\pm i$ of $P$, as the latter roots are simple. Write the selected roots of the first factor as $x_j+i\epsilon_j$ with $\epsilon_j=\pm1$.

Newton's identities make the power sums up through degree $k-1$ real. Taking imaginary parts successively gives

$$
 \sum_j\epsilon_j x_j^m=0,\qquad m=0,\ldots,k-2.
$$

Indeed in degree $m+1$ the leading term is $(m+1)\sum_j\epsilon_j x_j^m$, with lower powers already zero. Thus the two sign groups have size $k/2$ each, impossible for odd $k$. For even $k\ge4$, $k/2\le k-2$, so their first $k/2$ power sums agree. Newton's identities again force identical multisets, contradicting distinct levels.

## Every multiplicity occurs with integer counts

Use unit width throughout. The cases $k=1,2$ follow from the [one- and two-level rules](2026-11-27-uniq-generic-math-report.md#student-with-df-and-sd-held). Take $k\ge3$. We first allow positive real frequencies $w_i$ of sum one. At widely separated levels $R u_i$ we equalize all $k$ valley heights by adjusting the weights. A rank argument then lets us keep the heights equal after replacing those frequencies by rationals.

### Equalizing the minima

Fix distinct ordered $u_i$. Put $h=1/\log R$ and $s=1/R=e^{-1/h}$ for $h>0$, extended by zero for $h\le0$. For $t=R u_i+v$, half the weighted mean log product is

$$
 (1-w_i)\log R+G_i(v),\qquad
 G_i(v)=\tfrac12 w_i\log(1+v^2)
 +\tfrac12\sum_{j\ne i}w_j\log\left((u_i-u_j+sv)^2+s^2\right).
$$

At $s=0$ there is a nondegenerate minimum of $G_i$ at $v=0$. For $u,w$ near the chosen levels and uniform weights, the implicit function theorem continues it smoothly for small $s$, with optimized value

$$
 g_i(u,w,s)=\sum_{j\ne i}w_j\log|u_i-u_j|+O(s)=:C_i(u,w)+O(s).
$$

The expansion also holds after one derivative in $u$ at fixed $w,s$, by smoothness. These $k$ distinct strict minima exhaust all possible winners, since the same reduced-score degree bound applies to positive real weights.

Write $\Pi$ for subtracting the coordinate mean, $w^0=\mathbf 1/k$. Equal heights are equivalent to

$$
 w-w^0=h\Pi g(u,w,s).
$$

On the sum-one hyperplane the derivative of the left side minus the right side at $h=0$ is the identity in $w$. Thus for small $h>0$ we have positive solutions
$w=w^0+h\Pi C(u,w^0)+O(h^2)$.

### Varying the gaps at fixed weights

The vector of centered height derivatives in the levels is $\Pi D_u g$, keeping the chosen weights fixed. We show it can have rank $k-1$. At $h=0$,

$$
 (D_u C(u,w^0)v)_i
   =\frac1k\sum_{j\ne i}\frac{v_i-v_j}{u_i-u_j}.
$$

For $v_i=u_i^m$, $1\le m\le k-1$, this is evaluation of a polynomial of degree $m-1$ with leading coefficient $(k-m)/k$, by expanding the divided difference and removing the diagonal. Hence after centering the $m=2,\ldots,k-1$ columns span the centered polynomial evaluations through degree $k-2$. The missing direction is detected by

$$
 L(z)=\sum_i z_i/\prod_{j\ne i}(u_i-u_j),
$$

the leading interpolation coefficient. This annihilates constants and every evaluation of degree at most $k-2$.

Choose $u$ so $L(C(u,w^0))\ne0$. To see this is possible let $u_1=0$, $u_2=\epsilon$ and keep all others fixed, distinct and positive. Set $Q(t)=\prod_{j\ge3}(t-u_j)$. The two singular terms of $kL(C)$ combine to

$$
 \frac{1/Q(\epsilon)-1/Q(0)}{\epsilon}\log\epsilon
 +\frac{\log|Q(\epsilon)|/Q(\epsilon)-\log|Q(0)|/Q(0)}{\epsilon}.
$$

The second quotient stays bounded and the coefficient of $\log\epsilon$ tends to $(1/Q)'(0)\ne0$, since $\sum_{j\ge3}1/u_j>0$. The remaining terms stay bounded. Fix such a sufficiently small positive $\epsilon$ before taking $h$ small.

The scaling column $v=u$ at our equalizing weights satisfies

$$
 \Pi D_u g\,u=\Pi(\mathbf 1-w)+O(s)
 =-h\Pi C(u,w^0)+O(h^2).
$$

Indeed scaling all gaps differentiates each log gap to one. Divide this column by $h$. Its limit is outside the span of the previous $k-2$ limiting columns by the choice of $u$. Thus the centered derivative has full rank $k-1$ at all sufficiently small positive $h$. Translation always lies in the kernel, so the $k-1$ gaps are valid independent coordinates.

### Returning to actual samples

Fix a sufficiently large finite $R$. By the implicit function theorem one can now perturb the weights to positive rationals of sum one and adjust the gaps to retain equality and full rank. Clear denominators to obtain integer counts. Still at fixed counts, the centered height vector ranges over a neighborhood of zero. Assign any $r$ entries the same smallest value, all other entries slightly larger, and center. The $r$ winners are exactly the selected local minima. Near such an example the $r-1$ differences of winning heights are independent, so the tie has local codimension $r-1$ at fixed counts. This statement concerns the constructed strata, not every possible singular tie.

Finally the construction with these counts can use algebraic levels. The existence of $k$ ordered levels with $k$ nondegenerate local minima, a specified pattern of equalities and strict inequalities of their products, and full rank of the centered optimal heights is semialgebraic over the rationals. Indeed require vanishing score and positive second derivative at the $k$ ordered minima. For rank use the level derivatives at fixed minimizing location by stationarity, namely $w_j(x_j-t)/((x_j-t)^2+1)$ for the half mean log product. All these conditions use rational functions with positive denominators or polynomials. Nonemptiness over the reals transfers to the real algebraic numbers. Scaling levels by $\sqrt b$ transfers each example to any required positive width.

## Replay

Run from the repository root with Python 3 and SymPy, with assertions enabled.

~~~sh
nice -n 10 python3 dev/research/evaluations/2026-12-16-location-multiplicity/count.py
~~~

The checker verifies the discriminant identity, then evaluates the polynomial sign formula directly by the incremental method. It also compares the answer to exact real-root computations on symmetric samples. These checks exercise the finite formula. The arbitrary-multiplicity result uses the analytic argument above.

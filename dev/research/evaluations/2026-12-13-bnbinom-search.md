# A scalar search for the all-free beta negative binomial

For [#80](https://github.com/JonasMoss/univariateML/issues/80). The [finiteness theorem](2026-12-13-bnbinom-finite.md) gives more than isolation. Its mixed derivative inequality applies to just **two** of the three score equations. This makes the larger of the two interchangeable shapes a coordinate for the entire canonical stationary set.

* For every finite integer sample we give an effective compact search region and a terminating way to bound the number of stationary points from above. Simple roots can all be isolated if every root is simple. A strict winning height then decides the fit, up to the known swap.
* We certify **all** stationary points on two integer histograms with competing local maxima. Both have exactly three canonical stationary points and five labeled ones. On one histogram there are exactly two labeled global maxima, on the other exactly one.
* When one frequency varies continuously between the two histograms, there is a global tie between different laws. This last theorem concerns real weights. Whether an ordinary integer sample admits such an all-free tie remains open.

These are mathematical and computer-assisted results. The certificates cover the two specified examples. There is no change to the numerical fitter and no use of Schanuel.

## One graph and one residual

Use $a=\alpha$, $r=\mathrm{size}$, $b=\beta$ and $r\le b$, with $u=a+r$, $v=a+b$, $C=a+r+b$. Let $X$ follow the empirical law, $w_j=\Pr(X>j)$, $w=w_0$, $m=EX$, $V=\operatorname{Var}X$. Assume $w>0$ since all zeros have no stationary point or finite fit. Put
$$
 \Delta(x,y)=\psi(x+y)-\psi(x),\quad P=\psi',\quad
 R(x)=E\Delta(x,X)=\sum_j w_j/(x+j),\quad J=-R'.
$$
The [joint score equations](2026-12-13-bnbinom-finite.md#reduction-to-a-mixed-derivative) are
$$
 E_1=\Delta(a,r)-R(b)=0,\quad
 F=E\psi(C+X)-\psi(v)-R(b)=0,\quad
 U=R(r)-\Delta(a,b)=0 .
$$
The first two alone are equivalent to $S_a=S_b=0$, where $S$ denotes the mean log likelihood score.

Fix $b>0$. At every $r>0$ the first equation gives a unique analytic $a=a(r,b)$, increasing in each argument. Indeed $\Delta(a,r)$ decreases from infinity to zero in $a$. Write $F_b(r)$ for $F$ after this substitution. As $r\downarrow0$, $a\to0$ and $r=O(a^2)$ by $r/(a(a+r))\le R(b)$. Thus
$$
 F_b(r)=-aJ(b)+O(a^2)<0 .
$$
At every zero in $0<r\le b$, with $H=E P(C+X)$,
$$
 F_b'(r)=\frac{P(a)H-P(u)P(v)}{P(a)-P(u)}>0 .
$$
The [strict inequality proof](2026-12-13-bnbinom-finite.md#proof-of-the-strict-trigamma-inequality) uses precisely $E_1=F=0$ and $r\le b$. No assumption about $U$ is needed. Hence **there is a solution precisely when $F_b(b)\ge0$, and it is unique**. At equality this solution is the seam $r=b$. With a strict positive endpoint sign, bracketing uses the order of the signs, without requiring global monotonicity.

This defines an analytic graph $r=r_*(b)$ on its domain, locally extendible through every endpoint before imposing $r\le b$. The only remaining equation is $U=0$ on the graph. Distinct canonical stationary points always have different $b$. The seam test $F_b(b)=0$ itself gives a full stationary point by symmetry.

Let $L$ denote the mean log likelihood after maximizing in $a$. Along the graph $L_b=0$, $U=L_r$ and $L_{rb}<0$ by the same inequality. Thus
$$
 r_*'=-L_{bb}/L_{rb},\qquad
 \frac{dU}{db}=-\frac{\det\nabla^2 L}{L_{rb}} .
$$
In particular a downward crossing with strictly negative derivative is a saddle. A nondegenerate maximum crosses upward. At a seam endpoint the crossing is on the analytic extension. Only the sign on the feasible side is needed for the canonical count. The full Hessian is nonsingular exactly when $dU/db\ne0$, by the strictly negative alpha curvature and the Schur complement.

## Effective search bounds

Here are details turning the compactness argument into a terminating search for bounds. They allow conservative cutoffs. All interval searches in this section can enumerate rational boxes and precision in parallel.

**Small shapes.** At the seam put $a=kb$. Then $b\Delta(kb,b)$ lies between $1/(k(k+1))$ and that quantity plus $2b^2$, by the trigamma series after the leading term. Choose a positive rational $k_0$ slightly below the solution of $1/(k(k+1))=w$, with
$$
 \frac{1}{(k_0+1)(k_0+2)}-w\frac{k_0+1}{k_0+2}<0 .
$$
The inequality is strict at the solution. Choose a small rational $\delta>0$ so $\delta R(\delta)<1/(k_0(k_0+1))$ and the last displayed inequality remains strict on adding $2\delta^2$. For $b\le\delta$, $bR(b)$ is nondecreasing, so $a(b,b)>k_0b$. Bounding $R(C)-R(b)$ by its $j=0$ term gives $bF_b(b)$ at most the displayed left side plus $2b^2$. Thus no canonical point occurs.

For $b\ge\delta$, $E_1=0$ gives
$$
 r/[a(a+r)]\le m/\delta,\qquad b/a\le b(e^{R(b)}-1)/r\le m e^{m/\delta}/r.
$$
For $r\le\delta/(2m)$ the first inequality forces $a\ge r$, then $a^2\ge r\delta/(2m)$. At $U=0$ we would need
$$
 w\le r/a+r\log(1+b/a)
 \le\sqrt{2mr/\delta}+r\log(1+m e^{m/\delta}/r).
$$
The right side increases from zero, giving a computable positive lower bound $l$ on $r$.

**Large shapes.** Put $s=1/r$, $t=1/b$, $\lambda=rb/a$. For all sufficiently large $b$, effectively $m/2\le\lambda\le2m$. Indeed
$$
 \frac{m}{b+\max X}\le R(b)\le m/b,\quad
 a\ge l(b/m-1),\quad r/(a+r)\le R(b)\le (r/a)(1+1/a).
$$
On the compact rectangle $0\le s\le1/l$, $m/2\le\lambda\le2m$, the [smooth likelihood formula](2026-12-13-bnbinom-finite.md#compactness-of-the-stationary-set) gives computable interval enclosures for derivatives through order three down to $t=0$. For clarity, in its integral for $K$ write $g(y)=y/(1-e^{-y})$. On $[0,1]$ evaluate $g$ as the reciprocal of $\int_0^1 e^{-zy}\,dz$, bounded below before inversion by $e^{-1}$. For $y\ge1$ the denominator is at least $1-e^{-1}$. Differentiating gives computable bounds $|g^{(i)}(y)|\le c_i(1+y)$ for $i\le3$. Hence the tail after differentiating under the integral is bounded by integrating an explicit polynomial times $e^{-q}$. Compact quadrature by interval subdivision handles the rest, including the rectangle integral.

At $t=0$ the only possible common score zero is $s=0,\lambda=m,V=m$, by the NB irrationality argument and the Poisson derivative. If $V=m$, first remove a small neighborhood of this point. In the coordinates $h=s+t$, $\theta=s/h$, the cited Taylor calculation gives, uniformly for $0\le\theta\le1$,
$$
 |\ell_\lambda-(m/\lambda-1)|\le B h,\qquad
 \ell_h\le(\lambda-m)^2/2+2h Q_\lambda(\theta,1-\theta)+D h^2 .
$$
Take computable upper bounds $B,D$ from the derivative enclosures on $0\le h\le1$. By $Q_m\le-m^2/12$ find a rational neighborhood of $m$ where $Q_\lambda<-m^2/24$. At a root $|\lambda-m|\le2mBh$. For $(2m^2B^2+D)h<m^2/12$ this forces $\ell_h<0$ when $h>0$. These strict bounds define the required neighborhood. Cover the remaining compact face by boxes each excluding zero in some derivative, and shrink the positive $t$ width until the exclusions hold throughout the collar. Equivalently search for a finite open cover of the face by the derivative tests and the exceptional neighborhood. Compactness and strictness guarantee termination. This yields an upper bound for $b$ and hence for $r$. The preceding bounds and $R(b)\le r(1/a+1/a^2)$ now bound $a$ away from zero and infinity.

**What can be computed on this box.** For any requested positive diameter, a terminating search produces a cover of all canonical roots by boxes below that diameter with a finite integer upper bound on the number of roots in each. To see this, use strict score exclusions away from roots. At a root use a parameter-dependent contraction for $(E_1,F)$ in $(a,r)$ over a short $b$ interval, as in the examples below. The invertible two-by-two derivative ensures success on sufficiently small neighborhoods. On that graph $U$ has finite order, since an identically zero analytic germ would give infinitely many labeled stationary points, even if part of the extension leaves the canonical half. Implicit differentiation and interval evaluation therefore certify $U^{(j)}\ne0$ throughout a sufficiently small interval for some $j\ge1$. Rolle's theorem bounds the number by $j$. Enumerate all these open certificates with increasing derivative order and precision until a finite cover is verified. Derivatives of digamma at positive arguments are computable by the polygamma series with integral tail bounds. Overlaps can overcount, which is harmless for an upper bound.

If all roots are simple, disjoint full-system contraction boxes with existence and uniqueness plus strict exclusions elsewhere terminate by the same compactness argument. Use the full labeled domain and swap-invariant boxes centered on the seam or disjoint reflected pairs off it. This resolves the exact label count without rounded equality. Compare the finitely many canonical heights and the best face by refinement. A strict greatest entry is eventually recognized. The cover theorem alone cannot distinguish a repeated zero from nearby distinct zeros, or decide equal heights. No general running-time bound is asserted.

## Two complete integer examples

Take 87000 zeros, $k$ ones, 4000 eights and one count of 1000. The [local certificates](2026-12-13-bnbinom-swap.md#two-strict-local-modes-above-the-best-face) give two strict maxima above every boundary fit for each histogram, with rigorously separated heights. The global count below proves that those are the only two canonical local maxima. Coordinates in the table are within $10^{-5}$ of the winning triple.

| $k$ | Canonical winner $(r,b,a)$ | All labeled winners |
|---:|---|---|
| 8000 | $(0.06519288,113.532144,19.1012007)$ | This triple and its swap |
| 9000 | $(0.38634201,0.38634201,1.15461393)$ | This seam point alone |

**End exclusions.** The small-$b$ test above works at $k_0=2.2$, $\delta=1/16$ for both histograms, since $0.12<w<0.131$ and $\sum_{j\ge1}w_j/j<0.11$. For the other end we use a shorter bound specific to these samples. Define
$$
 K(x,r)=(x+r)\Delta(x,r)-r,\quad M(z)=zR(z),\quad
 G=C F-u E_1=K(v,r)-K(a,r)+M(C)-M(b).
$$
This $K$ is local notation. Since $1/x<P(x)\le1/x+1/(2x^2)+1/(6x^3)$, integration gives
$$
 0<K(x,r)\le\frac{r(r+1)}{2x}+\frac{r(x+r)}{6x^3}.
$$
For the log term use $(1+y)\log(1+y)-y\le y^2/2$.

For $b\ge2048$ test $r=1/20$ on $E_1=0$. Then $a/b\ge r(1/m-1/b)>0.118$ since $m<0.42$. Hence $bK(a,r)<0.23$, whereas
$$
 b(M(C)-M(b))=b(a+r)\sum_j\frac{jw_j}{(b+j)(C+j)}
 > \frac{0.118\cdot6.1}{1.49(1.49+0.118)}>0.30,
$$
using $\sum jw_j>6.1$ and $j<1000$. Therefore $F_b(1/20)>0$ and the only possible root has $r<1/20$. There $r/a\le m/(b-m)<0.00021$ and $b/a<0.421/r$, so $r\Delta(a,b)<0.00021+0.05\log(1+0.421/0.05)<0.12$. This contradicts $rR(r)\ge w$.

**Middle cover.** The [stationary-point checker](2026-12-13-bnbinom-search-data/roots.py) verifies the following statements. The first cut is $b_0=0.354285$ for 8000 and $0.386340$ for 9000.

| Range | Necessary at every canonical full root |
|---|---|
| $[1/16,b_0]$ | No roots, since $F_b(b)<0$ |
| $[b_0,1]$ | $U'>0$ and $r_*'<1$ |
| $[1,20]$ | $r_*<b$ and $U'<0$ |
| $[20,2048]$ | $r_*<b$ and $U'>0$ |

These signs suffice to count the roots. Every zero of $F_b(b)$ is a seam root and has positive derivative in $b$, since the derivative is $F_b'(r_*)(1-r_*')$ with the first factor denoting the partial in $r$. Thus the known seam point is the only one. The graph exists continuously from it to 2048. There can be at most one root per derivative-sign band, with no root at the shared endpoints. The local certificates already supply an upward crossing in the first and last bands. Between them continuity forces a downward crossing. Its negative derivative certifies a saddle. Hence there are exactly three canonical roots in each example. The strict height comparisons now give the table of global winners. A [separate check using the original mass formula](2026-12-13-bnbinom-review.md#direct-check-of-the-stationary-triples) encloses all six canonical triples across the two samples, including both saddles.

### How the cover is checked

On $[1/16,b_0]$ the seam equation $E_1=0$ is solved by bisection at the endpoints and midpoint. Its root $a(b,b)$ increases, with derivative $(P(v)+J(b))/(P(a)-P(v))$. For $H=E P(a+2b+X)$, the seam derivative of $F$ is $(H-P(v))a'+2H-P(v)+J(b)$. Use a midpoint mean-value enclosure or a positive derivative with negative upper-end value. Each histogram takes 27 subintervals.

For $b_0\le b\le2048$ use $Y=(E_1,G)$ and $z=(a,r)$, with the last residual $U$. The transformation to $G$ reduces cancellation at large $b$. All derivatives are bounded by endpoints. In particular $M'=\sum jw_j/(z+j)^2$ decreases. For $K$, $K_x$ increases in $x$ and decreases in $r$, while $K_r$ decreases in $x$ and increases in $r$. Indeed
$$
 K_r=\Delta(x,r)+(x+r)P(x+r)-1,\qquad
 K_{xr}=P(x+r)-P(x)+(zP(z))'|_{z=x+r}.
$$
The function $zP(z)$ is decreasing and convex by integrating the trigamma Laplace integral by parts, giving 1 plus the Laplace transform of the positive derivative of $y/(1-e^{-y})$. Thus $K_{xr}<0$ and increases in $x$. Integrate from $K_x(x,0)=0$. Finally $K_{rr}=2P(z)+zP'(z)=2\sum_{j\ge0}j/(z+j)^3>0$ at $z=x+r$.

At interval midpoint $b_c$ use a proposed center $z_c$ and affine predictor $z_c+d(b-b_c)$. In the maximum norm scaled by the two positive coordinates of $z_c$, take radius $\epsilon$ equal to the interval radius divided by $b_c$ (rounded outward). Let $N$ enclose the inverse of $Y_z$ at the center. Over the whole predicted region including this radius, bound
$$
 q=\|I-NY_z\|,\qquad
 e=\|NY(z_c,b_c)+N(Y_z d+Y_b)(b-b_c)\|.
$$
The second expression uses interval derivatives along the predictor. Check $q<1$ and $e/(1-q)<\epsilon$. The contraction $z\mapsto z-NY(z,b)$ then encloses a root for every $b$ within $e/(1-q)$ of its predictor. Newton proposals alone never accept a box.

If this root may exceed $r=b$, the checker also bounds $\det Y_z<0$ between the seam and any such root. To cover that segment it brackets $a(b,b)$ below by a test with positive $E_1$ at the lower endpoint of $b$, then uses monotonicity of $a(r,b)$ in $r$. Along $E_1=0$, the derivative of $G$ in $r$ equals $\det Y_z/(E_1)_a>0$ there. Hence a root above the seam forces $F_b(b)<0$, excluding any missed canonical solution.

Finally evaluate $U$ by the mean-value bound along the predictor plus the enclosed displacement. Whenever zero remains possible, implicit differentiation $z'=-Y_z^{-1}Y_b$ verifies the required signs. Recursive subdivision accepted 659 intervals for 8000 and 637 for 9000. The trigamma enclosures use recurrence and the [same alternating bounds](2026-12-13-bnbinom-finite.md#polynomial-verification-and-reproduction) through $B_{16}$ and $B_{18}$.

## A tie for real histogram weights

Let $k$ now be a **real weight** in $[8000,9000]$. There is some interior weight at which at least two distinct laws globally maximize the all-free likelihood. The argument does not specify a rational weight or an integer sample with a tie.

First, the fixed seam witness $(r,b,a)=(0.35428664,0.35428664,1.07183950)$ exceeds the best face by more than $0.0004$ in mean log likelihood at both endpoints, as checked in [weights.py](2026-12-13-bnbinom-search-data/weights.py). For each fixed face law the **total** log likelihood difference is affine in $k$. Thus the strict margin holds throughout, even against the optimized face. The [boundary classification](2026-11-25-bnbinom-math-report.md#faces-and-the-finite-versus-face-test) now confines all winners uniformly to a compact interior set. Indeed, along any escaping sequence take a subsequence with converging weights and masses on the four support counts. A zero limiting mass forces log likelihood to minus infinity since every weight stays positive. Otherwise the limiting face contradicts the margin. The same argument shows that finite maxima exist at every weight.

Second, the checker follows a continuous seam branch of strict local maxima through the two certified endpoint seam roots. Set $t=(k-8000)/1000$ and use the quadratic center in `center`, with coordinate radius $1/50000$ in $(d,a)$ for $r=b=d$. On each of 256 equal intervals it bounds the Jacobian $J_0$ of the two seam scores $s=(S_r,S_a)$ in these coordinates. The restricted Hessian is $\operatorname{diag}(2,1)J_0$. Its leading entry is negative and determinant positive. The antisymmetric curvature $P(a+d)-J(d)$ is strictly negative as well. For the midpoint inverse $N$ and center $z(t)$, the contraction check bounds $Ns(z(t),k)$ from its midpoint value and derivative $N(J_0 z'(t)+1000\,\partial_k s)$. The derivative in weight is the single-count-one score minus the mean score, divided by total weight. The bound plus the radius times the row sum of $|I-NJ_0|$ is strictly below the radius in each row. This proves a unique root in each moving box. Adjacent intervals agree at their shared endpoint, and the earlier endpoint root enclosures lie inside these boxes.

The set of weights where this seam branch wins is closed by continuity. It contains a neighborhood of 9000 and excludes a neighborhood of 8000. Indeed whenever the branch is the sole winner, compactness and the locally unique stationary point given by its nonsingular Hessian keep it the sole winner nearby. At the smallest winning weight it must therefore share the maximum. The other point gives a different law since the seam has only one label. Its location and the exact count at the tie are undetermined.

There is also an integer-sample consequence. Approach that smallest weight from below by rationals, then clear denominators. The strict seam local maximum loses but its **mean** log likelihood deficit tends to zero by continuity of the compact maximum. The fitted law stays separated from the winning set in parameter space by local uniqueness near the crossing. This gives arbitrarily close competitions with ordinary integer frequencies, without inferring an exact tie from a small gap.

For the **total** log likelihood there is a dichotomy. If the first winning weight is rational, clearing its denominator gives an exact tie on an ordinary sample. If it is irrational, use infinitely many lower continued-fraction convergents $p/q$ with error below $1/q^2$. Before clearing denominators the total optimal height is locally Lipschitz in $k$, since it is the maximum over a fixed compact interior set of affine functions with uniformly bounded slopes. The seam height is smooth. Thus after multiplying the histogram by $q$, the strictly positive total deficit is $O(1/q)$. In the latter case even the ordinary likelihood ratio of this losing fit to the winner tends to one.

## Reproduction

With `python-flint==0.9.0` and assertions enabled, run from the repository root.

~~~sh
p=dev/research/evaluations
nice -n 10 python3 "$p/2026-12-13-bnbinom-swap-data/modes.py"
nice -n 10 python3 "$p/2026-12-13-bnbinom-search-data/roots.py"
nice -n 10 python3 "$p/2026-12-13-bnbinom-search-data/weights.py"
~~~

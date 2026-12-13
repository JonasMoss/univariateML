# Feller–Pareto stationary components at a held threshold

2026-12-13 · Written proof for the base-atlas `fpareto,min` criterion

**Result.** On every nonconstant sample strictly above the held threshold,
the full finite stationary set has finitely many connected components.
The likelihood is constant on each. This includes stationary points below
the greatest escaping height and ties at that height. No genericity of the
data or nonsingularity of the Hessian is required.

The [previous argument](2026-11-27-lsheld-atlas-math-report.md#fpareto-held-min)
uses an o-minimal expansion defining the gamma function. Here we give a
different proof using only a planar zero-set argument and one-variable
complex analysis. The main reductions are an entropy identity excluding
large power and two moment identities excluding the corners of the normal
end. Thus every remaining boundary chart needs asymptotic control in just
one variable.

This is a mathematical proof. The [existing Lean criterion](../../lean/UnivariateML/Family/GB4FellerPareto.lean#L111)
already proves the stationary-witness equivalence, including equality.
The [compactness theorem](../../lean/UnivariateML/Family/MC3FellerPareto.lean#L78)
concerns closed height cutoffs strictly above the escaping height.
The final section links the completed formalization.

## A two-coordinate stationary set

Write $y_i=\log(x_i-\mu)$, with held threshold $\mu$, and use $E$ for the
empirical mean, $Y=y-Ey$, $V=E Y^2>0$ and $M_j=E Y^j$. The parameters
are power $a>0$, log scale $c\in\mathbb R$ and beta shapes $p,q>0$.
Put $N=p+q$, $m=p/N$ and $t_i=\sigma(a(y_i-c))$ with logistic $\sigma$.
Up to the fixed Jacobian the mean log likelihood is

$$
 \log a-\log B(p,q)+p E\log t+q E\log(1-t).
$$

Differentiating in $c,a,p,q$ gives the four stationary equations

$$
 E t=m,\qquad a N C=1,\qquad
 E\log t=\psi(p)-\psi(N),\qquad
 E\log(1-t)=\psi(q)-\psi(N),
 \qquad C=E(tY),
$$

where $\psi$ is the digamma function. The second equation uses the first.
Strict increase in $y$ gives $C>0$ by the pairwise covariance formula.

For each $(a,m)\in(0,\infty)\times(0,1)$ the first two equations
determine $c,N$ uniquely. To see how this elimination behaves on the
closed edges, put

$$
 w_i=h e^{aY_i},\qquad
 T_i=\frac{w_i-1}{1+m(w_i-1)},\qquad
 t_i=\frac{m w_i}{1+m(w_i-1)}=m+m(1-m)T_i .
$$

Solve $E T=0$ for $h>0$. The derivative in $h$ is strictly positive
and the signs at small and large $h$ differ, also for $m=0,1$.
All denominators are positive. The solution is real analytic near each
finite $a\ge0$, $0\le m\le1$ by the analytic implicit function theorem,
and $h(0,m)=1$. In the interior
$\log h= a(Ey-c)-\log(m/(1-m))$. With $g=a E(TY)$ we have

$$
 1/p=(1-m)g,\qquad 1/q=mg,\qquad 1/N=m(1-m)g .
$$

At finite $a>0$, $g>0$ even on the two closed $m$ edges, again by
strict increase of $T$ in $y$. The map from the remaining two score
zeros back to the full stationary set is an analytic graph in the
interior, with continuous inverse given by $(a,p/(p+q))$.

Write $U(s)=-\log s-\psi(1/s)$ for $s>0$. The two equations left to
solve are

$$
 \begin{aligned}
 L&=-E\log(1+(1-m)T)=U((1-m)g)-U(m(1-m)g),\\
 R&=-E\log(1-mT)=U(mg)-U(m(1-m)g).
 \end{aligned}
$$

We will count the zeros of the sum of the squares of the two residuals,
denoted by $F(a,m)$. The complex extension uses ordinary squares.
Only on the real domain do we identify the zero set with the joint scores.

## No stationary sequence has unbounded power

Let $H(t)=-t\log t-(1-t)\log(1-t)$ with its continuous endpoint
values. The scores imply

$$
 E H(t)=\psi(1+N)-m\psi(1+p)-(1-m)\psi(1+q),\qquad
 a(Ey-c)=\psi(p)-\psi(q).
$$

Indeed replacing $t$ by its mean in the two terms of $-H$ removes
$E[(t-m)\log(t/(1-t))]=aC=1/N$. The identity
$\psi(1+z)=\psi(z)+1/z$ absorbs that correction. The second equation
is the difference of the two log scores.

Suppose $a\to\infty$ along stationary points and extract a subsequence
on which $m$ and all $t_i$ converge. If $m\to0$, all $t_i\le n m\to0$.
For a level below the maximum its odds divided by the maximum odds tend
to zero, so the weights $t_i/\sum_j t_j$ concentrate on the maxima.
Hence $C/m\to\max y-Ey>0$, and $p=m/(aC)\to0$.

Now $E H(t)/m\ge\log(1/(nm))$. On the other hand the model expression
divided by $m$ is at most $\log(1+N)+O(1)$. Indeed
$\psi(1+N)-\psi(1+p)\le\log(1+N)-\psi(1)$ by monotonicity and
$\psi(x)\le\log x$ from log convexity of gamma. The remaining term is

$$
 \frac{1-m}{m}\big[\psi(1+N)-\psi(1+q)\big]
 \le q\psi'(1+q)\le1
$$

by the trigamma series $\psi'(1+q)=\sum_{k\ge1}(q+k)^{-2}$ and
integral comparison. This contradicts $m(1+N)=m+p\to0$.
The reflection $(y,c,t,p,q)\mapsto(-y,-c,1-t,q,p)$ excludes $m\to1$.

For an interior limiting $m$, the limiting $t_i$ cannot all agree.
A common interior value contradicts the diverging log-odds span.
Thus $C$ has positive limit by covariance, and $N$ is of order $1/a$.
Taylor expansion at one gives

$$
 E H(t)=2\psi'(1)m(1-m)N+O(N^2).
$$

This is bounded above and below by positive multiples of $1/a$. Each
$t_i$ tends to a value $b_i\in\{0,1\}$. In fact
$t_i-b_i=o(1/a)$ since $H(t)/|t-b_i|\to\infty$ there. Hence
$m=E b+o(1/a)$ and $C=E(bY)+o(1/a)$. The second identity above and
$\psi(z)=-1/z+\psi(1)+O(z)$ give

$$
 c=Ey-\frac{(2m-1)C}{m(1-m)}+O(a^{-2})=c_0+o(1/a)
$$

for a fixed $c_0$. Any observation equal to $c_0$ would have
$t_i\to1/2$. Otherwise every log-odds magnitude grows at least linearly
in $a$ and $E H(t)$ decays exponentially, contradicting its lower bound.
This proves a finite power bound for the entire stationary set.

## Only the central part of the normal end can remain

Suppose $a\downarrow0$ along stationary points. All estimates below are
uniform for $0<m<1$. Put $d=1-2m$. Analyticity of $h$ on a neighborhood
of the compact zero-power edge gives $T=O(a)$. Expanding

$$
 \log(1+(1-m)T)-\log(1-mT)=\log h+aY
$$

and centering yields
$T=aY+d a^2(Y^2-V)/2+O(a^3)$. Multiplying the same identity by $T$
and averaging gives

$$
 g=E T^2-\frac d2 E T^3+\frac{1-3m(1-m)}3 E T^4+O(a^5)
   =a^2 V+O(a^3).
$$

Use $U(s)=s/2+s^2/12+O(s^4)$ at zero, justified below. The two log
scores after division by their squared weights become

$$
 \begin{aligned}
 \frac{E T^2}2-\frac{1-m}3 E T^3+\frac{(1-m)^2}4 E T^4
 &=\frac g2+\frac{1-m^2}{12}g^2+O(a^5),\\
 \frac{E T^2}2+\frac m3 E T^3+\frac{m^2}4 E T^4
 &=\frac g2+\frac{1-(1-m)^2}{12}g^2+O(a^5).
 \end{aligned}
$$

The log series have zero mean linear term. After division by $(1-m)^2$
or $m^2$, their remainders remain $O(a^5)$ and the digamma remainders
are $O(g^4)$, since each argument contains the corresponding weight.

Take the first equation with weight $\lambda=m+3d/4$ and the second
with weight $1-\lambda$. Subtracting $g/2$ by the expansion above
cancels the quadratic and cubic terms and leaves
$E T^4/48=g^2/16+O(a^5)$. Therefore $M_4=3V^2$.
The first equation minus the second gives

$$
 0=-\frac{a^3}3 M_3+
 d a^4\left(-\frac{M_4}4+\frac{5V^2}{12}\right)+O(a^5).
$$

Indeed $E T^3=a^3 M_3+3d a^4(M_4-V^2)/2+O(a^5)$.
First $M_3=0$, then the parenthesis is $-V^2/3\ne0$, so
$m\to1/2$. This excludes both corners regardless of the sample.
It does not assume that the exceptional moment matching is impossible.

## Sector estimates for the two remaining ends

We record the needed analytic facts explicitly. For $r=1$ or $2$, use a
sector $0<|x|<\epsilon$, $|\arg x|<\theta$ with
$\pi/(2r)<\theta<\pi/r$, and a transverse complex disk about a real
point $y_0$. Here $x,y$ denote local coordinates. The estimate needed
for a holomorphic function $f$ is a uniform expansion

$$
 \left|f(x,y)-\sum_{j<k} f_j(y)x^j\right|
 \le C A^k (k!)^{1/r}|x|^k\qquad(k\ge0)
 \tag{1}
$$

with holomorphic coefficients. Smaller disks or sectors are allowed,
keeping the strict lower bound on the angle.

**Digamma estimate.** On a closed subsector $|\arg s|\le\pi-\delta$
near zero, $U$ has (1) with $r=1$ in $s$. For completeness,
Euler summation for the digamma series, followed by integration by
parts, gives for $z=1/s$ and $l\ge1$

$$
 U(s)=\frac{1}{2z}+\sum_{j=1}^l\frac{B_{2j}}{2j z^{2j}}
       -\int_0^\infty\frac{B_{2l}(\{t\})}{(z+t)^{2l+1}}\,dt ,
$$

where $B_j(u)$ are Bernoulli polynomials and $B_j=B_j(0)$.
Indeed for $z>0$ use
$\psi(z)=\lim_{k\to\infty}(\log(z+k)-\sum_{j=0}^{k-1}1/(z+j))$.
Summation on each unit interval gives $U=1/(2z)-\int_0^\infty
B_1(\{t\})(z+t)^{-2}dt$. Integrating successively with
$B_j'=j B_{j-1}$ gives the displayed expression since the endpoint
values agree for $j\ge2$ and odd $B_j$ vanish for $j>1$.
Analytic continuation gives the formula off the negative real axis
with the principal logarithm. Cauchy estimates on the generating function
$w e^{uw}/(e^w-1)$ for $|w|=1$ give $|B_j(u)|\le C j!$ on $[0,1]$.
Since $|z+t|\ge\sin(\delta/2)(|z|+t)$, the integral is bounded by
$C A^{2l}(2l)!|s|^{2l}$. Choosing $2l$ the smallest positive even
integer at least $k$ and discarding the extra terms proves (1), absorbing
a polynomial factor in $A^k$.

In particular $U(x^r W(x,y))$ satisfies (1) whenever $W$ is analytic
at $(0,y_0)$ and positive there. Take $\delta=(\pi-r\theta)/2>0$
and shrink the disk and sector radius until $|\arg W|<\delta$.
Then $|\arg(x^r W)|<\pi-\delta$ uniformly. Truncate the expansion
in $s$ at $j<\lceil k/r\rceil$. Its remainder is bounded as in (1)
by $\lceil k/r\rceil!\le C A^k(k!)^{1/r}$, using $(2j)!\ge(j!)^2$.
For $r=2$ and $k=2j+1$, $(j+1)!\le(j+1)\sqrt{k!}$ suffices.
In each retained term truncate $W^j$ to powers below $k-rj$.
On a fixed smaller disk the Taylor remainder is bounded by
$2\sup |W|^j (|x|/\rho)^{k-rj}$ using a fixed Cauchy radius $\rho$.
Summing with the factorial coefficient bounds gives (1) again.

At a finite positive power and $m=0$, take $x=m$, $y=a$, $r=1$.
The argument $(1-m)g$ stays positive at the center. The other two
arguments are $x$ times analytic positive units. Reflection handles
$m=1$. At the remaining normal point take $x=a$, $y=m$, $r=2$.
All three arguments are $x^2$ times analytic positive units since
$g/a^2$ extends with value $V$ there. All sample terms are analytic
at these centers. Thus $F$ has (1) in each chart by the rules below.

## A planar zero-set lemma

Suppose $f$ satisfies (1) and is real on the real slice. In some
rectangle $0<x<\epsilon'$, $|y-y_0|<\rho'$ the real zero set is
either the whole rectangle or a finite union of real analytic graphs
over $x$, possibly empty. The following proof also works for ordinary
analytic functions near $(0,y_0)$, which satisfy (1) by Cauchy estimates.

**Stability of the estimate.** Put $M_k=(k!)^{1/r}$. Taking limits
after subtracting successive truncations gives $|f_k|\le C A^k M_k$.
Sums and products preserve (1). For products first truncate one factor,
then truncate the other after each retained term to the remaining order
and use $M_j M_{k-j}\le M_k$. Division by a fixed power of $x$ when
the corresponding initial coefficients vanish merely shifts indices,
absorbing polynomial losses in the exponential bound. Differentiation
in $y$ on smaller disks and integration on fixed circles preserve the
estimate by Cauchy's formula and uniformity.

On sets where $|f_0|$ is bounded below, so is $|f|$ for small $x$,
and the reciprocal satisfies (1). In detail the formal reciprocal
coefficients satisfy $b_0=1/f_0$ and
$b_k=-b_0\sum_{j=1}^k f_j b_{k-j}$. Induction gives
$|b_k|\le C' D^k M_k$ on taking $D>A$ large enough that
$\sup|b_0| C\sum_{j\ge1}(A/D)^j<1$. Multiply the truncated reciprocal
by $f$, truncating $f$ to order $k-j$ in each term $b_j x^j$.
The polynomial terms sum to one for $k>0$ and the same product estimate
bounds the error. Division by $f$ proves the assertion.

**Uniqueness for a zero expansion.** If all coefficients vanish, take
$k=\lfloor c |x|^{-r}\rfloor$ with $A c^{1/r}<1/2$ in (1) and use
$k!\le k^k$. This gives $|f|\le C'\exp(-c'|x|^{-r})$. Fix $y$ and
choose $b>1$ with $b\pi/(2r)<\theta$. For large positive $R$ the
function $g(z)=f((R+z)^{-b/r},y)$ is holomorphic on a neighborhood of
the closed right half-plane and satisfies
$|g(z)|\le C'\exp(-c'|R+z|^b)$ there on $\Re z\ge0$.
Apply the maximum modulus principle on growing right half-disks to
$e^{Lz}g(z)$ for each $L>0$. The circular bound tends to zero, while
on the imaginary axis the bound is $C'$ independently of $L$. Letting
$L\to\infty$ proves $g=0$ in the open half-plane. Analytic continuation
gives $f=0$. In particular a scalar function satisfying (1) either
vanishes identically or is nonzero for every sufficiently small positive
$x$ by its first nonzero coefficient.

**Counting roots without a preparation theorem.** Unless $f=0$, divide
out the initial power of $x$ so $f_0(y)$ is not identically zero. Choose
a small circle around $y_0$ on and inside which $f_0$ has no zero except
possibly $y_0$. Uniform convergence makes $f$ nonzero on the circle for
all small $x$. For $k\ge0$ form

$$
 s_k(x)=\frac{1}{2\pi i}\oint y^k\frac{\partial_y f(x,y)}{f(x,y)}\,dy .
$$

These scalar functions satisfy (1) by stability on the circle. For fixed
$x$, they equal $\sum_j n_j z_j^k$ for the distinct interior zeros $z_j$
with multiplicities $n_j$. Indeed factor out their finite product of
linear powers and apply Cauchy's formula to each simple pole, with the
remaining logarithmic derivative holomorphic on the disk. Thus $s_0$ is
a constant integer $D$ by continuity. If $D=0$ there are no zeros.

For $1\le l\le D$ consider
$\Delta_l=\det(s_{i+j})_{0\le i,j<l}$. Each satisfies (1).
With exactly $d$ distinct complex roots, determinants above $d$ vanish
by the rank bound from the power sums, while
$\Delta_d=(\prod_j n_j)\prod_{i<j}(z_i-z_j)^2\ne0$ by the Vandermonde
factorization. The largest index with nonzero determinant is therefore
the distinct root count. By scalar uniqueness this count is constant on
some interval $0<x<\epsilon'$.

At each point of this interval put disjoint small disks about all distinct
roots. Locally each retains its positive total multiplicity by the same
integral for $s_0$. The constant distinct count forces one distinct root
in each disk. For nearby complex $x$ the local quotient $s_1/s_0$ is holomorphic.
For nearby real $x$ it gives the position of the single distinct root,
even for a multiple root. Conjugation preserves the roots for real $x$,
so a real root stays real by choosing its disk symmetric, and nonreal
roots stay nonreal locally. The real count is locally constant and hence
constant on the interval. Ordering the real roots glues them into finitely
many analytic graphs. Taking $\rho'$ the circle radius proves the lemma.

## Global conclusion and formalization scope

Take a closed rectangle in $(a,m)$ from zero to a power strictly above
the stationary bound, with $0\le m\le1$. At each interior point the
ordinary analytic version of the lemma covers both sides of the vertical
line through it. On that line a one-variable analytic zero set locally
consists of one point, the whole interval or the empty set. At the
remaining edges use the sector charts, counting only the open physical
domain. Every other boundary point has a neighborhood free of stationary
points by the two end exclusions.

Choose a finite subcover of the closed rectangle using the ambient open
neighborhoods for these descriptions, then restrict to the open physical
domain. This covers the stationary set by finitely many connected
pieces, each a graph, a segment, a rectangle or a point. Lifting by the
analytic formulas for the parameters preserves these properties of
connectedness and piecewise differentiable path access. The chain rule
makes the likelihood constant along each such piece. Each piece belongs
to a single connected component, so there are only finitely many components.
Their height images are connected subsets of a finite set and thus singletons.
Applying the stationary-witness equivalence proves the claimed criterion.
This argument gives no effective bound on the number of components or
algorithm for comparing their heights.

### What Lean checks

[Stationary component heights](../../lean/UnivariateML/Family/FellerParetoComponents.lean)
proves constancy without any boundary estimates. An analytic scalar function
has at most countably many [critical values](../../lean/UnivariateML/Generic/AnalyticCriticalValues.lean).
At a critical point with a first nonzero derivative of order $k+1$, the
order-$k$ zero set is locally contained in an analytic hypersurface. Restrict
to it and induct on dimension, using second countability at each order.
At points with all positive-order derivatives zero the function is locally
constant. A connected subset of a countable set of reals is a singleton.
This gives the component comparison including equality.

The following parts of the finiteness argument have separate Lean proofs.

- [Half-plane uniqueness](../../lean/UnivariateML/Generic/HalfPlaneDecay.lean)
  and the [expansion dichotomy](../../lean/UnivariateML/Generic/FlatExpansion.lean)
  give the scalar alternatives under an all-orders estimate on a sector.
  The power substitution and its coverage of the positive ray near zero
  are checked in `of_sector`. Raising (1) to power $r$ leaves a single factorial.
- [Hankel determinants](../../lean/UnivariateML/Generic/HankelRootCount.lean)
  give the eventual distinct root count from power sums and fixed total
  multiplicity, given either analytic moments or the determinant expansions.
- [Compact gluing](../../lean/UnivariateML/Generic/ComponentCover.lean) and
  `finite_of_local_pieces` reduce the global component count to a power
  bound and finite local covers over the closed $(a,m)$ rectangle.

The [second Lean pass](2026-12-13-fpareto-normal-end-lean-report.md) verifies
the score reduction, the whole zero-power exclusion up to the central point,
and the identification of the contour moments with the root power sums.

The [power and sector proofs](2026-12-13-fpareto-power-sector-lean-report.md)
bound the powers of all stationary points and identify the scalar equation
on the real slice. The isolated Stirling build supplies the all-orders
estimate for the reciprocal digamma gap on closed sectors.

The [chart and counting proofs](2026-12-13-fpareto-charts-lean-report.md)
give real analytic recovery, the zero-power normalization, uniform digamma
substitution, contour estimates and stable distinct complex counts for
sector germs. The theorem `finite_of_zeros` reduces the last step to
finite local covers of the planar zeros.

### Completion in Lean

The [final proof](2026-12-13-fpareto-complete-lean-report.md) extends the
charts holomorphically and handles all three singular charts and the
ordinary interior points. A continuous local section through each root,
together with compactness in the transverse coordinate, makes the
projection of each component open and relatively closed in the interval.
One finite slice then meets all components. This suffices for
`finite_of_zeros` without globally labeling the real roots.
The [unconditional criterion](../../lean/Vendor/stirling/FellerParetoComplete.lean)
uses the separate Stirling build.

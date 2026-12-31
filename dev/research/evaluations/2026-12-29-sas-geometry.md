# Sinh–arcsinh likelihood limits and geometry

[Conditional limits #154](https://github.com/JonasMoss/univariateML/issues/154)
· [Coverage #151](https://github.com/JonasMoss/univariateML/issues/151)
· [Family dossier](../../../univariateML-cpp/include/cppunivariate/distributions/sas/README.md)
· [Original likelihood derivation](2026-12-29-sas.md)

Let $U=\operatorname{asinh} Z$ for standard normal $Z$. Its density
is $\exp(g(u))/\sqrt{2\pi}$ with
$g(u)=\log\cosh u-\sinh^2(u)/2$. Write $H=-g'=\sinh^2 u\tanh u$,
a strictly increasing odd function. The model has quantile transform
$X=\mu+\sigma\sinh((U+\epsilon)/\delta)$ for $\sigma,\delta>0$.
At $x_i$ write $y_i=x_i-\mu$, $h_i=\sqrt{\sigma^2+y_i^2}$,
$a_i=\operatorname{asinh}(y_i/\sigma)$, $u_i=\delta a_i-\epsilon$.
The average log likelihood apart from $-\log(2\pi)/2$ is
$$
 \log\delta-\overline{\log h}+\overline{g(u)}.
$$

### Results at a glance

* [Attainment](#attainment-under-all-holds) reduces every hold pattern
  to a spike, a finite optimum or comparison with up to two kinds of
  [limiting laws](#which-laws-are-in-the-closure). The next two
  sections give direct tests used by the fitter.
* [Generic uniqueness](#generic-uniqueness-for-larger-samples) holds
  for finite fits above twice the number of free coefficients.
  Two separated observations can give an actual tie.
* [Local geometry](#intrinsic-geometry) gives different rates near
  the same affine law under different holds. [Global selection](#what-an-exact-fit-selects)
  gives probability one half of nonattainment at a one-sided truth.
  At an affine truth it gives one half with location held and zero
  with scale held, in the limit as the sample grows.
* [Uniform widths](#uniform-confidence-widths-on-compact-sets) and
  [numerical checks](#evidence-and-implementation-scope) have separate
  roles. The global distributional results concern exact likelihoods.

## Two-level comparisons

These tests concern **held location and free scale**, without hits.
First let $\delta$ be free. If all distances equal $r>0$, put
$a=\operatorname{asinh}(r/\sigma)>0$, $t=\delta a$.
Then $\delta/h_i=(t/r)\tanh(a)/a$ and $u_i=\operatorname{sign}(y_i)t-\epsilon$.
At fixed $t,\epsilon$ the factor $\tanh(a)/a<1$ approaches one
as scale diverges. The supremum is the likelihood of
$$
 X=\mu+b(\epsilon+U),\qquad b=r/t .
$$
It is finite with held $\epsilon$ or with both signs observed,
by strict concavity of $\log t+\overline{g(\operatorname{sign}(y)t-\epsilon)}$
and the [shape coercivity argument](2026-12-29-sas.md#shape-parameters).
With free $\epsilon$ and only one sign this is the original constant
sample spike. The held-asymmetry root equates
$t[pH(t+\epsilon)+(1-p)H(t-\epsilon)]$ to one, where $p$ is the
fraction below $\mu$. The derivative changes sign between zero
and $|\epsilon|+2$.

Now let both shapes be free and consider two levels $l<h$ of
frequencies $p,q=1-p$. Write $a_l=m-t,\ a_h=m+t$ with $t>0$.
Optimizing the two shapes amounts to choosing ordered values of
$u_l,u_h$. Apart from constants this gives
$$
 \max_{A+B>0}\{\log(A+B)+p g(-A)+q g(B)\}
 -\log(2t h_l^p h_h^q).
$$
The unique solution has $A,B>0$ and
$p H(A)=q H(B)=1/(A+B)$. For $p\ge q$ eliminate $B=1/(pH(A))-A$.
The remaining difference $qH(B)-pH(A)$ is strictly decreasing
from infinity to a negative value by $A=2$. Exchange the two
roles when $q>p$. The same two numbers give the location-scale
fit of $U$ to any ordered pair, with scale equal to its gap divided
by $A+B$ and location $A$ scales above the lower level.

Put $z=\tanh t$, $K=(l+h-2\mu)/(h-l)=\tanh m/\tanh t$. Since
$h-l=2\sigma\cosh m\sinh t$, the quantity to **minimize** is
$$
 F=\frac{2t h_l^p h_h^q}{h-l}
   =\frac{\operatorname{atanh} z}{z}(1-Kz^2)^p(1+Kz^2)^q .
$$

* If the levels straddle $\mu$ with ratio of larger to smaller
  distance at most $3/2$, then $|K|\le1/5$. Therefore
  $F\ge(1+z^2/3)(1-z^2/5)>1$ at every finite scale. The infimum
  one is approached at infinite scale. The fitted limit is $M+bU$
  with location and scale given by the two-level fit above.
* If both are on the same side, reflect if necessary to take
  $\mu<l$. Suppose $p\ge1/2$. For equal weights the same expression
  is
  $$
  \frac{t}{\sinh t}\sqrt{1+\frac{\sinh^2 t}{\cosh^2 m}}.
  $$
  As $\sigma$ decreases to zero, $2t$ increases to
  $\log((h-\mu)/(l-\mu))$ by integrating $1/\sqrt{y^2+\sigma^2}$
  over the gap. Also $m\to\infty$. The first factor decreases
  strictly and the second exceeds one with limit one. For larger
  $p$ multiply by $[(1-Kz^2)/(1+Kz^2)]^{p-1/2}$, also nonincreasing.
  Only the zero-scale limit can win. Fit $M+bU$ to log distances,
  so the limiting variable is $\mu+\exp(M+bU)$ or its reflection
  about $\mu$. The log likelihood includes the log-distance Jacobian.

## Small log range

Keep location held outside the sample, $\delta$ held, and
$\sigma,\epsilon$ free. Reflect to use $r_i=|y_i|>0$ on the
positive side. The best zero-scale limit has
$\log r=M+U/\delta$. Put $v_i=\delta(\log r_i-M)$ at the optimum,
so $\sum H(v_i)=0$. This determines a unique $M$ between the extreme
log distances, including their common value for constant data.

At finite scale set
$$
 D_i=\log((1+\sqrt{1+\sigma^2/r_i^2})/2),\qquad
 E_i=\tfrac12\log(1+\sigma^2/r_i^2).
$$
Then $0<D_i<E_i$ and $u_i=v_i+\delta D_i+c$ for a common shift
$c$. Concavity bounds the gain in total log likelihood over the
limit by $\sum(-\delta H(v_i)D_i-E_i)$, strictly negative if
$\delta H(w)\le1$ for $w=\delta\log(r_{\max}/r_{\min})$.
The fitter uses $w\le1/2$ and $\delta w^3\le1/4$,
since $H(w)\le2w^3$ there. This includes constant data. The
limiting likelihood is approached by taking
$\epsilon=\delta(\log(2/\sigma)+M)$ after reflection to the positive
side. Failing this sufficient test says nothing about attainment.

## Which laws are in the closure?

Use weak convergence of probability measures on the real line.
Write the increasing transform applied to $U$ as
$$
 T(u)=\mu+P e^{ku}-Q e^{-ku},\qquad
 k=1/\delta,\quad P=\tfrac12\sigma e^{k\epsilon},\quad
 Q=\tfrac12\sigma e^{-k\epsilon}.
$$
The finite labels are identifiable. Equality in law gives equality
of these functions at all $u$ by continuity of quantiles. Their two
tails determine $k,P,Q$ and then $\mu$. The normal reduction has
the same property. Put
$$
 m=\mu+P-Q,\quad b=k(P+Q),\quad c=k(P-Q)/(P+Q),\quad d=k^2 .
$$
Here $m$ is the median and $b=T'(0)$. The following are all the
additional non-atomic laws, with $M$ real and $B>0$.

| Limit law | Required freedom | Remaining restrictions |
|---|---|---|
| $L\pm\exp(M+B U)$ | $\sigma,\epsilon$ free | $L=\mu$ if held, $B=1/\delta$ if held |
| $M+B U$ | $\delta,\sigma$ free | $M=\mu+B\epsilon$ if both $\mu,\epsilon$ held |
| $M+B U$ with held $\sigma$ | $\delta,\mu,\epsilon$ free | None |

Reflection uses the symmetry of $U$. To prove exhaustiveness,
tightness bounds the transform at each fixed $u$, in particular $m$.
Its increments from $-u$ to $u$ equal $2(P+Q)\sinh(ku)$. Take a
subsequence on which $k$ tends to a positive finite value, infinity
or zero.

1. At positive finite $k$ the two amplitudes stay bounded. Either
   both remain positive in the limit, both vanish, or exactly one
   vanishes. The last case requires free scale and skewness by
   $\sigma=2\sqrt{PQ}$ and $\epsilon=\log(P/Q)/(2k)$. Conversely
   keep one amplitude positive and send the other to zero.
2. At $k\to\infty$ use the increment at $2u$ to see that the one
   at $u>0$ tends to zero. Only an atom remains, requiring free
   $\sigma$.
3. At $k\to0$ the slope $b$ stays bounded. The identity
   $$
   T(u)=m+b\left\{\frac{\sinh(ku)}k+
               c\,\frac{\cosh(ku)-1}{k^2}\right\},\qquad |c|\le k,
   $$
   yields an affine limit. For positive limiting slope and held
   $\epsilon$, $(m-\mu)/b=\tanh(k\epsilon)/k\to\epsilon$ and
   $\sigma=b/(k\cosh(k\epsilon))$ diverges. If $\mu$ is held,
   $P-Q$ must stay bounded, also forcing diverging scale.
   Conversely with free scale and held $\epsilon$ use this formula
   for $\sigma$ at $b=B$ and choose a free $\mu$ for the desired
   median. With free $\epsilon$ and scale set $P+Q=B/k$ and
   $P-Q=M-\mu$. With held scale choose
   $P-Q=\pm\sqrt{(B/k)^2-\sigma^2}$ and compensate by location.

For point masses, if scale is free one can collapse at any compatible
location. With scale held collapse requires free $\delta$ and
$k\to0$. In this case a held $\epsilon$ again forces the atom to
be at the limiting location. With $\delta,\epsilon$ both free,
any point is possible even with both $\mu,\sigma$ held. Choose
$\epsilon=\operatorname{asinh}((m-\mu)/\sigma)/k$ and let $k\to0$.
These rules also cover zero slope with free scale by the same
construction. With scale and tail both held no atom is accessible.

All nondegenerate convergences here also hold in Hellinger distance.
On the interior of the limiting support the inverses and their
derivatives converge by local uniform convergence of $T,T'$ with
positive limiting derivative. The densities thus converge pointwise
there. Integrate their minimum with the limit density by domination.
Atoms have distance one from every ordinary law in the convention
$H^2=1-\int\sqrt{f_1 f_2}$. The one-sided laws and affine laws have
unique labels within their respective forms by their supports and
quantiles. Different paths can give the same label.

## Attainment under all holds

For a **nonconstant** finite sample apply the following rules in order.

1. If $\sigma,\delta$ are both free and location is free or held at a
   data point, the [spike](2026-12-29-sas.md#the-spike) makes the
   likelihood unbounded even with $\epsilon$ held.
2. Otherwise take the supremum of the likelihoods in the compatible
   non-atomic rows of the closure table. Assign zero likelihood to
   a one-sided fit unless the threshold is strictly beyond the
   sample on the appropriate side. An empty list gives zero.
3. The likelihood is bounded. It attains if and only if there is a
   finite candidate at least matching the benchmark in step 2.
   Equality suffices. In particular, with no positive competitor
   attainment is automatic.

For the affine $U$ comparison write $t=1/B$, $v=M/B$. The objective
is $n\log t+\sum g(t x_i-v)$ plus a constant, with the optional
constraint $v=\mu t+\epsilon$. For a fixed compatible threshold
replace observations by log distances and add the log Jacobian
$-\sum\log|x_i-L|$. Respect held $B$ on that side. Both comparisons
have a unique optimizer by the shape proof. A free threshold in a
non-spiking model requires held $\delta$. In that case also optimize
over the threshold on each side. Escape of this threshold to
infinity loses by the Jacobian. Contact with the nearest observation
loses because the increasing range of log distances costs exponentially
in that range through $g$, whereas the Jacobian grows only linearly.
This leaves a one-dimensional global comparison on each side.

### Why these are all the escapes

The argument works for a fixed nonconstant empirical measure.
It will also localize estimators as the empirical measure changes.
Put
$$
 S=\sqrt{1+\mu^2+\sigma^2},\qquad \lambda=\delta/S.
$$
Use two separated bounded observation intervals each carrying mass
at least $\rho>0$. Throughout their convex hull $h(x)\le C S$.
On at least one of the intervals $h(x)\ge c_0 S$ uniformly, using
separation for bounded $\mu$ and the triangle inequality for large
$|\mu|$. The ranges of $u(x)$ on these two groups are separated
by at least $c_1\lambda$ since $u'(x)=\delta/h(x)$.

The average log likelihood apart from the common constant is
$\log\lambda+\overline{\log(S/h)}+\overline{g(u)}$.
If $\delta$ is held choose a reference observation in the group
with $h\ge c_0 S$ and average the following inequality over that
group. Since $\log\cosh$ is Lipschitz,
$$
 \log(S/h_i)\le C+(|u_i|+|u_{\rm ref}|)/\delta.
$$
Consequently the positive correction averaged over the sample is
bounded by a constant plus half the average of $-g$, using its
superlinear growth. If $\delta$ is free, either $\sigma$ is held,
giving $S/h_i\le C(1+|x_i|)$, or $\mu$ is held off every observation,
giving $S/h_i\le C(1+1/|x_i-\mu|)$. These log bounds are finite.
Thus competitive fits, meaning fits above any fixed lower bound on
average log likelihood, obey
$$
 0<c_2\le\lambda\le C_2,\qquad \overline{-g(u)}\le C_3 .
$$
Indeed $\log\lambda$ loses at zero and the separated groups force
at least mass $\rho$ to have $|u|\ge c_1\lambda/2$, dominating
$\log\lambda$ at infinity.

On a fixed sample every $u_i$ is now bounded. If $S$ diverges,
$h(x)/S\to1$ uniformly on bounded observation sets. Along a
subsequence $u(x)$ tends to an affine function of positive slope
since its value at one observation stays bounded. Thus the quantile
transform tends to the affine law in the table and the likelihood
converges to its ordinary density product. If $S$ stays bounded,
$\delta$ stays in a compact positive interval. With $\sigma$ away
from zero all coordinates stay compact. As $\sigma\to0$ the
$a_i$ must have bounded range. The limiting location must lie
strictly outside the data. Opposite signs force divergence and so
does contact with an extreme, by integrating $1/h$ between a
contact and a separated level. The large-argument expansion of
asinh then gives precisely the one-sided limit, with free
$\epsilon$. Conversely all listed positive likelihoods arise
by the paths in the closure proof. This proves boundedness and
the comparison criterion by taking maximizing subsequences.

### Constants

For observations all equal to $x_0$, first check whether $\mu$ can
equal $x_0$. If so a free scale or free $\delta$ gives divergence.
With both held there is a unique solution in the remaining
coordinates. For free location use $a=\operatorname{asinh}((x_0-\mu)/\sigma)$
as coordinate, giving the strictly concave term $-\log\cosh a$
in addition to $g(\delta a-\epsilon)$. This also settles joint
location and skewness, with optimum $a=\epsilon=0$.

With location held elsewhere, freeing both shapes gives divergence.
With just scale and skewness free the finite supremum is on the
one-sided limit. With just scale and $\delta$ free it is on the
affine limit. Both are unattained by the comparisons above.
Any single free parameter gives a unique optimum. For scale use
$a=\operatorname{asinh}(|x_0-\mu|/\sigma)>0$. The variable terms
$\log\tanh a+g(\delta a-\operatorname{sign}(x_0-\mu)\epsilon)$
are strictly concave with both ends losing. For either shape use
the original shape proof.

## Uniqueness and actual ties

The [shape result](2026-12-29-sas.md#shape-parameters) and the
constant cases give exact uniqueness whenever those fits attain.
There are additional unique fits when both shapes are held.

**Zero skewness, scale only.** Fix location and take $\epsilon=0$.
In $t=-\log\sigma$ the contribution apart from a constant is
$$
 t-\tfrac12\log(1+y^2 e^{2t})
 +g(\delta\operatorname{asinh}(|y| e^t)).
$$
The inner asinh is convex and nonnegative with second derivative
$|y| e^t/(1+y^2e^{2t})^{3/2}$. Since $g$ is concave and decreasing
on the positive half-line, the last term is concave. The middle term
gives strict concavity whenever $y\ne0$.

**Zero skewness and $\delta\ge1$.** For a standardized argument
$w=\sinh a$, write $r=\tanh a$. The negative second derivative of
the standardized log density in $w$, multiplied by $\cosh^2 a$, is
$$
 1-2r^2+\delta^2 H'(\delta a)-\delta r H(\delta a)
 \ \ge\ 1-2r^2+\sinh^2 a>0 .
$$
Indeed $H'(u)\ge2\sinh^2u$ and $|H(u)|\le\sinh^2u$.
The likelihood is strictly log concave in $(1/\sigma,-\mu/\sigma)$
by the log inverse scale and the standardized contributions.
Either location or scale held gives an affine restriction. Hence
the finite solution is unique. These two concavity results justify
the global classification on successful numerical solves. The
normal submodel also has its closed form.

**Ties on an open set.** With scale held at one, $\epsilon=0$ and
$0<\delta<1/2$ held, the same curvature expression is negative for
large positive $a$ since $H'/H\to2$ and $r\to1$. For two observations
far enough apart, reflection about their midpoint preserves the
location likelihood. The midpoint is a strict local minimum, so
there are at least two global maxima. This example persists under
small changes of both observations.

### Generic uniqueness for larger samples

For any fixed holds with $j$ free coordinates and $n>2j$, almost
every real sample has **at most one finite global maximizer**.
This includes every non-spiking conditional fit once $n\ge7$.
It does not eliminate a tie with a limiting law.

Exhaust the open parameter domain by countably many compact sets.
On each compact the maximum log likelihood is locally Lipschitz
in the observations by smoothness and bounded derivatives on compact
sets. Outside a null set it is differentiable by Rademacher's
theorem. Any maximizing likelihood touches this function from below
and therefore has the same gradient in the sample. Two distinct
maximizers $\theta,\eta$ on the same compact would require
$$
 D(x_i;\theta,\eta)=0\quad\text{for all }i,\qquad
 D=\partial_x(\log f_\theta-\log f_\eta).
$$
For a distinct pair this analytic function of $x$ is not identically
zero, by normalization and identifiability. Each root has a finite
positive multiplicity $m_i$. On a fixed multiplicity stratum use the
equations $\partial_x^{m_i-1}D(x_i;\theta,\eta)=0$. Their sample
Jacobian is diagonal and invertible. By the implicit function theorem
the stratum is locally contained in a smooth graph over the $2j$
parameters. A countable cover suffices, and the images in sample space
have measure zero for $n>2j$. Take the countable union over
multiplicities and compacts. Any two ordinary global maximizers lie
together on one of the compacts. The same argument applies to a fixed
smooth positive law on the sample space as a sampling distribution.

## Intrinsic geometry

Use the [Hellinger convention](../geometry/guide.md#distance-conventions)
above. Work locally near any fixed non-atomic law, also allowing
the base and alternative to move. The coordinates below are
essential at the affine limit. For example the public scale and
tail weight can both diverge while the law approaches a regular
finite-dimensional experiment.

### Coordinates up to the boundary

At finite positive $k$, use $(\mu,P,Q,k)$, allowing $P$ or $Q$,
but not both, to be zero. This also covers either one-sided law.
With a held location or tail simply delete that coordinate at a
one-sided law. The other two public parameters must be free.

At $k=0$ use $(m,b,c,d)$ introduced above. The domain has
$b>0,\ d\ge c^2$. Its interior is the original family and
$d=c^2>0$ describes a one-sided law. Use the power series in $d$
in the transform formula, in particular
$$
 T(u)=m+b\left(u+\frac{cu^2}{2}+\frac{du^3}{6}
                      +O_u(|cd|+d^2)\right).
$$
The local closures under holds follow from $c=d(m-\mu)/b$ and,
for held $\epsilon$, $c=k\tanh(k\epsilon)$.

| Holds at the affine law | Coordinates | Remaining relations near the law |
|---|---|---|
| None | $m,b,c,d$ | $d\ge c^2$ |
| $\mu$ | $m,b,d$ | $c=d(m-\mu)/b,\ d\ge0$ |
| $\epsilon$ | $m,b,d$ | $c=\sqrt d\tanh(\epsilon\sqrt d),\ d\ge0$ |
| $\mu,\epsilon$ | $b,d$ | Previous $c$ and $m=\mu+bc/d$ by continuous extension |
| $\sigma$ | $m,b,c$ | $c^2=d-\sigma^2d^2/b^2$, use the small root in $d$ |

These are exactly the permitted holds. The last chart is smooth
across $c=0$ by the implicit function theorem. Both signs are
possible, and $d=c^2+O(c^4)$. In the two-held row the derivatives
in $d$ of $c$ and $m$ at zero are $\epsilon$ and
$-b\epsilon^3/3$, respectively. Each displayed chart has full
column rank as a map into the unrestricted chart. The classification
of weak limits shows that convergence to a non-atomic law forces
convergence in its chart. For instance approaching $M+BU$ forces
$k\to0$, $m\to M$ and $b\to B$ by the increment formulas.

### Distances and information

For any one of these charts write $\theta$ for its coordinates,
$T$ for its increasing transform and
$$
 v_j(u)=\frac{\partial_j T(u)}{T'(u)},\qquad
 S_j(u)=-v_j'(u)+H(u)v_j(u),\qquad I=E[S(U)S(U)^\top].
$$
The formula follows by differentiating the log of
$f_\theta(T(u))=f_U(u)/T'(u)$ at fixed observation. It gives
ordinary Fisher information in the interior and the continuous
extension from the allowed side at a face. At the affine law the
four transform derivatives are $1,u,bu^2/2,bu^3/6$.
For any two distinct labels approaching the same law $\theta_*$,
$$
 8H^2(f_\theta,f_{\theta'})=
 (\theta-\theta')^\top I_* (\theta-\theta')
       +o(\|\theta-\theta'\|^2).
$$
The matrix $I_*$ is positive definite. Constants for local upper
and lower bounds can be chosen uniformly on compact chart pieces
bounded away from atomic degeneration.

Here are details addressing the moving support. For $k$ bounded
away from zero at least one amplitude is bounded below locally.
Thus $1/T'(u)\le C e^{C|u|}$. In the affine chart,
$T'=b(\cosh(ku)+(c/k)\sinh(ku))\ge b e^{-k|u|}$.
The power series or exponential formulas bound $T$ and each fixed
finite number of derivatives by $C e^{C|u|}$, uniformly on small
chart neighborhoods. For the series this follows by differentiating
termwise and bounding the resulting polynomial factors in the
summation index by an exponential. The same bounds hold for $v,S$
and fixed-order derivatives of log density at $T(u)$, using
$\partial_j u=-v_j$. The density of $U$ decays faster than any
exponential in $|u|$.

Consequently square roots and their first parameter derivatives,
extended by zero off support, are bounded by $C_N(1+|x|)^{-N}$
for any fixed $N$. Indeed at $x=T(u)$ multiply the root density
by the score divided by two, then use $|T(u)|\le C e^{C|u|}$.
The bounds tend to zero also at any finite end of support as the
inverse escapes. These functions converge pointwise at interior
support points by inversion. At or beyond a moving finite endpoint
the inverse must escape or the point lies outside. Thus the
derivatives are continuous in $L^2$ by domination. Integrate along
line segments in the convex ambient domains, or approximate a
segment on the boundary by interior ones. Restrict by smooth
substitution for holds. This proves the pairwise expansion even
when the separation is much smaller than the distance to a face.

If some linear combination of scores vanishes, the corresponding
$v$ satisfies $(f_U v)'=0$. The tail bound forces $v=0$ everywhere.
At positive $k$ the functions
$1,e^{ku},-e^{-ku},u(Pe^{ku}+Qe^{-ku})$ are independent even
when one amplitude vanishes, by their growth at the two ends.
At zero use the four polynomials above. This proves the rank claim,
including at the ordinary normal reduction and after restricting
to any allowed holds.

### Separation, nuisance parameters and moving experiments

Near a smooth face write the chart as $(\eta,s)$ with $s$ the
additional coordinate. Use the vanishing amplitude at a one-sided
law, $d$ for the affine law with location or skewness held, and
signed $c$ with scale held. After minimizing over the compatible
face nuisance coordinates, the squared distance to the face is
equivalent to
$$
 \tfrac18 J s^2,\qquad
 J=I_{ss}-I_{s\eta}I_{\eta\eta}^{-1}I_{\eta s}>0 .
$$
Indeed the matching nuisance point costs $O(s^2)$. Hence by the
lower bound and chart convergence only $O(|s|)$ adjustments can
improve it, and completing the square gives the result. With no
holds, use $d-c^2$ for distance to the boundary including one-sided
laws. For distance to just the affine subfamily use the two-coordinate
Schur complement for $(c,d)$. For a location or other smooth scalar
functional of the labels, the corresponding local modulus follows
by the same quadratic minimization. For instance $m$ has local
change at most $\sqrt{8(I^{-1})_{mm}}\,H+o(H)$ when it is a chart
coordinate.

The visible scales for $n$ independent observations are therefore

* $Q$ of order $n^{-1/2}$ on a positive one-sided law (exchange
  amplitudes on reflection), so $\sigma=2\sqrt{PQ}$ is of order
  $n^{-1/4}$ for fixed positive limiting $P$.
* $d$ of order $n^{-1/2}$ with location or skewness held at an
  affine law. Thus $k$ is of order $n^{-1/4}$ and $\delta$ of
  order $n^{1/4}$.
* Signed $c$ of order $n^{-1/2}$ with scale held there. Here
  $k\sim|c|$ and $\delta$ is of order $\sqrt n$. In particular
  fitting the same limiting law under different holds changes
  the visible rate of the public parameter.

For labels at chart differences $h/\sqrt n$ from moving base
labels tending to $\theta_*$, the experiments on any finite list
of feasible bounded converging offsets have the Gaussian shift
limit. Under the base law the log likelihood ratios converge
jointly to
$$
 h^\top Z-\tfrac12 h^\top I_* h,\qquad Z\sim N(0,I_*).
$$
One proof uses the continuous root derivatives above. The
linearization remainder has squared norm $o(1/n)$ and the linear
scores satisfy Lindeberg by the uniform moment bounds. Any mass
outside base support is $o(1/n)$ since base derivatives vanish
there. Expanding twice the log root ratio gives the displayed
drift and covariance. In particular no extra point count survives
the loss of support. Pairwise product affinities tend to
$\exp[-(h-h')^\top I_*(h-h')/8]$.

At a nonnegative coordinate $s$ with $\sqrt n s_n\to a$ the
centered local constraint tends to $h_s\ge-a$, dropping out for
$a=\infty$. With held scale the entire $c$ axis is available in
the closure. In the unrestricted affine chart one can use
$(m,b,c,d-c^2)$ to obtain the same half-space statement. Thus the
two one-sided directions meet along a curved boundary in the
original coordinates. On small compact neighborhoods the local
covering and packing numbers at Hellinger resolution $r$ in a
ball of radius $R$ are of order $(R/r)^j$ for chart dimension
$j$ and $0<r<R$. This follows by the two-sided metric bound and
rectangular grids after flattening the boundary. None of these
local facts repairs the unrestricted sample spike.

## What an exact fit selects

Take iid observations at a fixed compatible non-atomic law, including
the limits above. If $\mu,\sigma,\delta$ are all free, every sample
has unbounded likelihood. There is no global MLE law in that case.
For **every other choice of holds**, compare ordinary parameters
with the compatible non-atomic limits, keeping their likelihoods
as specified above. A finite candidate represents an ordinary SAS
fit. A winning face without a finite tie means the supremum is
unattained in the ordinary family.

With probability tending to one there is a unique winner in this
enlarged space of laws. The winner is consistent. Its coordinate
error multiplied by $\sqrt n$ converges to the maximizer of
$$
 h^\top Z-\tfrac12 h^\top I h
$$
over the local constraint at truth, with the same coordinates,
$Z$ and $I$ as in the experiment. More explicitly,

* At an ordinary finite truth, there is eventually a finite MLE
  almost surely. Its scaled free-coordinate error tends in law to
  $N(0,I^{-1})$, using the public coordinates and their information
  if desired.
* At either one-sided limit use $s\ge0$ for the missing amplitude.
  At the affine law with location held use $s=d\ge0$. The scaled
  inward coordinate tends to $\max(0,N/\sqrt J)$ for standard
  normal $N$, and the probability of **nonattainment tends to
  one half**. The other coordinates follow the information-metric
  projection of the joint Gaussian. For truths with
  $\sqrt n s_n\to a<\infty$ and nuisance changes of order
  $1/\sqrt n$ from this face point, the selection probability
  tends to $\Phi(-a\sqrt J)$. The limit of $\sqrt n\,\hat s$ is
  $\max(0,a+N/\sqrt J)$.
* At the affine law with scale held use **signed** $c$. The
  scaled error is jointly normal, with probability tending to one
  of finite attainment. The two escaping orientations occur with
  limiting probabilities one half each. In particular
  $\hat\delta/\sqrt n$ tends in law to $1/|G_c|$ with
  $G\sim N(0,I^{-1})$. The fitted laws are consistent though the
  public coefficients diverge.

With a fixed truth these statements use the exact optimizers.
There is no requirement that a numerical optimizer locate them.

### Global consistency including face truths

All these sampling distributions have bounded densities, moments of
all positive orders and integrable absolute log density. This follows
from the quantile formulas and the tails of $U$. In particular hits
at a held location have probability zero, and
$\log(1+1/|X-\mu|)$ is integrable for held $\mu$.

Work on a probability-one event with weak empirical convergence, the
strong laws for these moment and log bounds and two fixed separated
groups of positive limiting frequency. The true average log likelihood
is eventually bounded below, and a limiting law's positive sample
likelihood can be approximated by finite parameters, for each sample.
A sequence approaching or beating that average therefore satisfies
the same uniform bounds on $\lambda,\overline{-g}$ as in
[the escape argument](#why-these-are-all-the-escapes).
In particular within any fixed group of positive limiting frequency
one can choose an observation with bounded $|u|$.

If $S\to\infty$, a bounded reference point with bounded $|u|$
again gives a subsequential affine limit by the derivative bound.
If $S$ stays bounded and scale stays positive away from zero,
the reference gives bounded $\epsilon$ and a finite convergent
subsequence. In the remaining case take $\sigma\downarrow0$ with
$\mu\to L$ and $\delta$ tending to a positive finite value.
Choose a group bounded away from $L$. Bounded $|u|$ at a reference
there forces $\epsilon$ to compensate the term of size
$\delta\log(2/\sigma)$ with the appropriate sign, up to a bounded
offset. A positive frequency on the other side is impossible.
Taking a convergent subsequence of offsets gives exactly the
one-sided limit. The same conclusions apply to sequences of
limiting candidates by ordinary approximation. In detail, approximate
each by an ordinary law within $1/n$ in Hellinger distance with the
average log likelihood changed by at most $1/n$, using the explicit
paths on that finite sample.

Along any of these subsequences the densities converge uniformly
on compact observation sets. This follows from chart convergence
and the continuous root bounds, including at a moving threshold.
The log densities are uniformly bounded **above** along the
subsequence. Truncate them from below at $-K$. On compacts the
truncated functions converge uniformly, and tightness controls the
complement. Weak empirical convergence followed by $K\to\infty$
bounds the limsup of average log likelihood by the population log
likelihood of the limiting law. Strict KL separation forces equality
of this law with the truth. This pathwise argument allows data-dependent
sequences and shows consistency of every maximizing selection.
The finite-sample comparisons ensure a winner exists in the enlarged
model. At ordinary truths the non-atomic boundary cannot approach
the true interior label, giving eventual ordinary attainment.

### Localization and exact boundary selection

Use any of the smooth charts appropriate to a non-spiking fit.
Each is locally an open set or a half-space after taking the
closure. Center at the true label $\theta_0$ and write
$R_\theta=\sqrt{f_\theta/f_0}$ on its support. From the root
derivative bound,
$$
 |R_\theta-R_{\theta'}|
 \le \|\theta-\theta'\|\, A(x),\qquad
 A(x)=C(1+|x|)^{-2}/\sqrt{f_0(x)},\qquad E_0 A^2<\infty.
$$
On a ball of radius $r$ the expected supremum of the absolute
centered sums of $R_\theta-1$ is $O(\sqrt n\,r)$.
For detail, symmetrize by an independent copy and independent
random signs. Conditional on observations the signed increments
are sub-Gaussian with scale bounded by the coordinate increment
times $(\sum A(X_i)^2)^{1/2}$. Chain grids of mesh $r2^{-l}$.
Each of $O(2^{lj})$ grid edges to the preceding grid at depth $l$
has this scale times $O(r2^{-l})$ when the common factor is
$(\sum A(X_i)^2)^{1/2}$. Maximizing costs $O(\sqrt{1+l})$,
summable after the mesh factor. Take expectations by Cauchy–Schwarz.

Now $\log(f_\theta/f_0)\le2(R_\theta-1)$ and
$E_0(R_\theta-1)=-H^2(f_\theta,f_0)$. On the annulus from
$r/2$ to $r$ the negative drift is at least a constant times
$n r^2$ in magnitude. Markov's inequality and the centered bound
give probability $O(1/(\sqrt n\,r))$ of beating truth. Summing
over doubling radii starting at $M/\sqrt n$ and using consistency
outside the chart proves root-$n$ localization of **all** winners.

For fixed $M$, with probability tending to one every observation
is in the support throughout the local box. In fact under truth
$\max_i|U_i|\le 2\log\log n$ with probability tending to one by
the normal tails of $\sinh U$. Along segments of length
$O(M/\sqrt n)$ the inverse stays within one of its initial value,
by the differential equation $\partial_j u=-v_j$ and its exponential
bound up to the first exit. All log likelihood derivatives through
order three per observation are then bounded by a fixed power of
$\log n$. The mean Hessian at truth is $-I$, by differentiating
normalization twice. Density derivatives also vanish to all needed
orders at moving support ends by the root bounds and their higher
derivative analogues. Hence the strong law at the center and the
third derivative bound give uniform convergence in probability of
the average Hessian to $-I$ on these boxes. Taylor's formula and
the score central limit theorem yield the quadratic limit and
strict concavity there with high probability. Let $M$ increase
after $n$ for the global assertion.

For an actual boundary decision a limit distribution with an atom
at zero alone is insufficient. Optimize first on the face in the
local box. The fitted inward score divided by $\sqrt n$ is
$$
 Z_{n,s}-I_{s\eta}I_{\eta\eta}^{-1}Z_{n,\eta}+o_P(1),
 \qquad Z_n=n^{-1/2}\sum S(U_i).
$$
The face estimator is localized by the same bound. Except with
vanishing probability the score sign decides the winner by strict
concavity, with negative sign giving a face. Its continuous limit
has variance $J$. For the stated moving truths the finite-label
likelihood ratio limit has expectation one after exponentiation,
giving contiguity and the Gaussian tilt by Le Cam's third lemma.
This changes the efficient score mean to $aJ$ and proves the
probability formula. In the signed chart a face winner would
require zero signed score, an event with probability tending to
zero by the same continuous limit.

An accessible atomic truth gives a constant sample for every $n$.
Every such atom produces unbounded likelihood in its own fitting
domain. Indeed a free scale permits collapse at a compatible location,
a free tail parameter does the same at a hit, and an atom displaced
from a held location requires both shapes free. This concerns actual
atoms, distinct from limits of continuous sampling experiments.

## Uniform confidence widths on compact sets

Fix a compact set of compatible **non-atomic laws**, possibly
including faces. Let $0<\alpha<1/2$. Retain every law in that set
whose CDF lies within
$\sqrt{\log(2/\alpha)/(2n)}$ in supremum norm of the empirical CDF.
The Dvoretzky–Kiefer–Wolfowitz inequality with Massart's constant
gives coverage at least $1-\alpha$ for every $n$, uniformly over
this set. Project to any stated target and take the interval hull.
An empty confidence set has diameter zero.

In these charts the CDF metric is locally equivalent to Hellinger
distance. Indeed the root expansion gives an $L^1$ expansion of
densities by multiplying the root difference by the root sum.
The induced CDF derivative is injective since an indefinite integral
vanishing identically implies its integrand vanishes almost
everywhere, and the information has full rank. The derivative
therefore has a positive minimum supremum norm over unit directions.
Continuity and compactness give uniform local comparisons. Pairs
remaining apart in Hellinger distance also remain apart in CDF
distance by compactness and identifiability.

Thus the Hellinger diameter is deterministically $O(n^{-1/2})$,
as are diameters in smooth chart coordinates on compact neighborhoods.
At an affine law with location held, extending $k$ by zero gives
width $O(n^{-1/4})$ for $k=\sqrt d$. With scale held, the small-root
formula gives $k=|c|$ times a smooth positive function and width
$O(n^{-1/2})$. The public $\sigma$ extended by zero at the
one-sided law has width $O(n^{-1/4})$ there.

These orders cannot be improved to little-oh in probability at the
face while maintaining the stated coverage on a compact neighborhood
containing the corresponding inward paths. Compare the face with
a small fixed multiple of $1/\sqrt n$ in the relevant regular
coordinate, respecting the chart constraints. The product total
variation is at most $\sqrt{1-(1-H^2)^{2n}}$, with limsup less than
$1-2\alpha$ for a small enough multiple. Under the face law both
targets must therefore be covered together with probability bounded
away from zero. A reciprocal such as $\delta=1/k$ need not even
have finite upper endpoint near $k=0$. This is a theoretical
construction independent of the numerical fitting method.

## Evidence and implementation scope

The direct finite-limit comparisons above are in the
[core](../../../univariateML-cpp/include/cppunivariate/distributions/sas/limits.hpp).
In particular the former constant-sample nonattainment with held
location off the observations, held $\delta$ and free scale and skewness
now carries a named one-sided model, coefficients and likelihood.
For the one-sided form the returned `log_median` and `log_scale`
are $M$ and $B$ in $\log|X-L|=M+BU$. The latter is the positive
scale **on the log-distance axis**. The affine form returns
`location` and `scale` in $X=M+BU$. These names describe limiting
laws without standalone package fitters.

Run `python3 dev/research/evaluations/2026-12-29-sas-geometry.py`
with mpmath, NumPy and SciPy. The script uses 50-digit differentiation
of the limiting likelihood independently of the core scores. At
held location zero, the sample $(-1,1)$ gives $B=1.01218119511023$
and log likelihood $-2.35079110126438$. With $\delta=1$ held the
sample $(1,1.1,1.2)$ gives one-sided $M=0.09116220971091$ and
log likelihood $-3.034481866804996$. The respective likelihood gaps
in log units at scales $10^7$ and $10^{-7}$ were $6.67$ and $12.60$
times $10^{-15}$. At held unit scale, zero skewness and $\delta=1/4$
the observations $(-10,10)$ have a local minimum at zero and local
maxima near $\pm9.93957$.

The independent distance calculation integrates root differences
using exact inverse transforms. At the affine base $U$ use the
charts with held location zero or held scale one. At $\exp(U)$
hold the threshold at zero and free the other coordinates. In
each case evaluate a raw perturbation and one with first-order
nuisance compensation. At step $10^{-7}$ the results were

| Direction | Raw information | Efficient information | $8H^2$ divided by efficient prediction |
|---|---:|---:|---:|
| $d$ with held location | 0.65848 | 0.18176 | 0.99999990 |
| $c$ with held scale | 2.35488 | 1.04975 | 1.00000000 |
| $Q$ from a positive one-sided law | 446.344 | 171.325 | 0.99999347 |

A separate simulation holds $\mu=\epsilon=0$ and fits the affine
scale under the boundary restriction. The proportion with nonpositive
inward score in 1,600 replications was 0.590 at $n=256$ and 0.525
at $n=2048$ on the face. At $d=2/\sqrt n$ it was 0.274 and 0.231
against a predicted limit of 0.197. This checks the local sign
calculation only.

The proofs here are written arguments awaiting independent review.
They have no Lean grade. The generic fit still uses numerical local
optimization outside the proved reductions. A complete global
comparison routine, an exhaustive small-sample tie classification
and software confidence intervals based on the compact construction
are outside this evidence under [#151](https://github.com/JonasMoss/univariateML/issues/151).

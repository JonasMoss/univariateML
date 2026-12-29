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

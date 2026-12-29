# q-Gaussian fits across the two endpoint thresholds

For [#151](https://github.com/JonasMoss/univariateML/issues/151).
Use the public $(\mu,\sigma,\eta)$ parameters and the actual
[fitting restrictions](../../../univariateML-cpp/include/cppunivariate/distributions/qgauss/README.md).
The [earlier theory](2026-11-12-qgauss-theory-report.md#every-hold-subset)
gives finite attainment criteria for each hold pattern. The
[implementation](2026-12-27-qgauss-fit.md) compares profile bounds.
Here we study the exact maximizer and the statistical experiment.
No statement about an exact optimum guarantees that the numerical
search reaches it.

## Which model?

Estimate a free $\eta$ over $[-1,1]$ with both nuisance coordinates
free and over $[-1,\infty)$ if either is held. A held $\eta$ can be
any finite real number. Write $z=(x-\mu)/\sigma$.
For $\eta>0$ use a Student density of degrees of freedom $1/\eta$.
At zero use the normal. For $\eta<0$ put
$$
 m=-(1+\eta)/(2\eta),\quad h=\sigma\sqrt{1+2m},\qquad
 l=\mu-h,\quad r=\mu+h,\quad D=r-l.
$$
Then $Y=(X-l)/D$ has density $[y(1-y)]^m/B(m+1,m+1)$ on the unit
interval. The endpoint density is zero for $m>0$, the inside value
for uniform $m=0$ and infinite for held $m<0$. The last case has
no finite likelihood optimum when sampling from the model and
estimating location or scale. A fixed scale permits approaching
an extreme observation with a pole because the sample range is
strictly smaller than the width almost surely. A free scale permits
the same approach at the furthest residual.

With positive held shape, $k$ hits at an admissible location and a
free scale, the collapse exponent is $(n-k)/\eta-k$. Negative gives
unboundedness. Equality needs the
[critical comparison](2026-11-12-qgauss-theory-report.md#student-scale-collapse).
In particular a single hit with known location and free shape and scale
permits choosing $\eta>n-1$. With all coefficients free the worst
exponent is $n-2k$. These phenomena disappear eventually under a fixed
continuous sampling law in the fitting model, except for the held
endpoint poles just described.

## Closure and aliases

For all seven subsets the admissible model is Hellinger closed.
Weak closure adds just point masses at admissible locations when
scale is free. Identifiability follows from symmetry about a unique
center, then support and endpoint power, or Student tail power versus
normal tails, then scale. On bounded shapes the standardized densities
are continuous in $L^1$ by almost everywhere convergence and Scheffé,
including at zero by the gamma ratio expansion. Here a held spiking
shape is treated separately as a single standardized law. Tightness
forces bounded centers by symmetry. At bounded shapes it also bounds
scales by a positive uniform lower bound on a central quantile spread.
Scale tending to zero gives exactly the stated atoms.

The remaining possibility is $\eta\to+\infty$. For $Z$ standardized
the density of $\log |Z|$ is
$2e^v C_\eta(1+\eta e^{2v})^{-(1+\eta)/(2\eta)}$,
bounded by $2 C_\eta/\sqrt\eta\sim1/\eta$.
Every bounded log interval therefore loses its mass after **any**
scale change. A tight limit must be the atom at the limiting center.
This requires shrinking scale since $C_\eta\to0$ bounds the height of
the standardized density. Atoms are excluded from Hellinger closure
by absolute continuity. The upper shape bound when both nuisance
coefficients are free is important for the likelihood even though
the same argument would identify the weak escapes without it.

## Generic uniqueness with four observations

For any fixed admissible holds and almost every real sample of
$n\ge4$, an attained positive finite maximum is unique except for
the prescribed uniform location interval at held scale. The assertion
is about global maximizers, including the shape choice. It allows
ties on special samples and gives no way to skip a profile comparison.

Indeed a nonuniform finite optimum puts every observation strictly
inside support. Its observation derivative is
$$
 D_\theta(x)=-\frac{(1+\eta)(x-\mu)}
                       {\sigma^2+\eta(x-\mu)^2}.
$$
On a small compact parameter neighborhood and a small open data box
strict support persists. Use countably many rational boxes relative
to the allowed holds and shape bounds. The restricted maximum on the
union of **two** such compact neighborhoods is locally Lipschitz in
the data by the bounded derivatives. Outside one null set all these
maxima are differentiable where applicable. Two global optima would
touch the same restricted maximum from below and have the same
observation derivatives at all data. Cross multiplication gives a
polynomial of degree at most three. Four distinct observations force
identity. The numerator has its only zero at $\mu$ and no cancellation
with the denominator. The common center, the slope at that center and
the coefficient $\eta/\sigma^2$ in the rescaled denominator recover
the law, including the linear case $\eta=0$.

At fixed scale, if uniform is feasible and shape free, it dominates
every nonuniform member by the strict height bound in the
[original report](2026-11-12-qgauss-theory-report.md#exact-uniform-solutions-and-a-useful-mode-bound).
With shape held uniform the only possible tie is the specified
location interval. At free scale the best uniform value is smooth
on almost every sample cell with specified extremes (or a specified
furthest residual when location is held). Include this value in the
restricted Lipschitz maximum above. Its derivatives vanish except
at at most two observations. At least two distinct observations
would have to be the single zero of $D_\theta$, an impossibility.
The null sets in this argument apply to fixed holds chosen before
seeing the sample.

## Global localization

Assume iid observations from a fixed admissible truth with $m\ge0$
if bounded. Every global maximizer is strongly consistent almost
surely, including every choice from a uniform interval. A finite
maximum exists eventually by the finite-sample criteria and absence
of ties and held-center hits. Here are details for consistency.

The standardized densities are unimodal, so $f(x)\le1/(2|x-\mu|)$
off center. For a free location and diverging center the likelihood
loses on a fixed bounded interval. To control the rest, after deleting
the nearest observation the positive log of this bound has negligible
empirical average on shrinking neighborhoods uniformly in the center
by the [spacing argument](2026-12-29-gh-geometry.md#fixed-interior-truth).
At held location direct integrability suffices. The deleted observation
costs at most $\log^+(1/\sigma)+O(1)$ in the sum by the bounded height
of every fitted standardized law.

Diverging scale loses uniformly. For diverging shape use the
log-radius bound on all observations at held location, or the vanishing
height when scale is held. For shrinking scale with bounded shapes
a positive fraction stays at distance at least $\epsilon>0$ from
every proposed center. There $f\le C_\epsilon\sigma^\kappa$ for
some $\kappa>0$. Indeed choose a common bounded positive absolute
moment of the standardized variable on the compact shape range
using the beta and Student moments, then integrate the monotone
density between half the residual and the residual. This loss
outweighs the single possible gain at the nearest observation and
the bounded remaining average positive part. Thus the parameters
are confined to a compact subset eventually on the likelihood level
of the truth.

Along any converging subsequence inside this compact set use empirical
weak convergence on compact observation sets avoiding the at most two
limiting endpoints, with log densities truncated below. The common
height bound controls the omitted sets from above. This gives limsup
of average log likelihood at most the limiting expected log density,
also for a uniform limit or incompatible support. The average true log
density converges to its finite expectation. The information inequality
and identifiability give consistency.

## Regular shapes and the normal transition

At $\eta>-1/3$ use the free block of the positive Fisher information
in the [local calculations](2026-11-12-qgauss-theory-report.md#inference-regimes).
For bounded converging offsets $u,v$ in the root-$n$ chart, $n H^2$
tends to $(u-v)^\top I(u-v)/8$ with $H^2=1-\int\sqrt{fg}$.
The scaled exact estimate tends to $I^{-1}Z$, $Z\sim N(0,I)$,
except at the active upper bound $\eta=1$ when all coordinates are
free. There take the information projection onto $u_\eta\le0$.
The bound wins with limiting probability one half by the efficient
score sign at the constrained nuisance fit. With a nuisance hold
this same shape is an ordinary interior point whenever estimated.

For positive shapes, log derivatives through order three near truth
are bounded by $C(1+\log(1+|x|))$ from the Student formula, integrable
also below one degree of freedom. Uniform local Hessian convergence
and the usual score argument apply. For the bounded regular case
see the endpoint argument below. At zero there is a potential support
change. In $(\mu,\log\sigma,\eta)$ at standard normal truth the
scores are $z,z^2-1,(z^4-2z^2-1)/4$. The last has information $7/2$
if scale is held and $3/2$ after scale projection. Location is
orthogonal to both. In a ball of radius $R$ around truth, on
$|z|\le c/\sqrt R$ with small fixed $c$, all third derivatives have
a common polynomial bound. Expand $\log(1+\eta z^2)$ on
$|\eta z^2|<1/2$ and use the differentiated gamma ratio expansion
from both sides for the normalizing constant. Equivalently expand
the log kernel there to third order and normalize by integration,
using uniformly bounded high moments to make the omitted mass
$o(R^3)$. This gives the expected Hessian identity and the
second-order likelihood expansion. Outside the central interval the
log density is bounded above, so the upper Taylor error is at most
$CR^3(1+|z|^K)$ by taking $K$ large. As in the
[normal localization argument](2026-12-29-hyperbolic-geometry.md#scores-in-the-closed-chart)
this first gives root-$n$ tightness and then a two-sided expansion
since the sample maximum absolute residual is $O_P(\sqrt{\log n})$.
Thus selecting a positive estimated shape at the normal truth has
limiting probability one half whenever shape is free.

## Two moving endpoints

At a bounded truth write $L_i=X_i-l$, $R_i=r-X_i$ and
$$
 C=\frac{1}{D^{m+1} B(m+1,m+1)}.
$$
The density of either distance is equivalent to $C x^m$ at zero.
Use outward endpoint displacements $A,B$ so that $l'=l-A$ and
$r'=r+B$, and shape increment $e=m'-m$. The feasible coordinates
for **every hold pattern** are obtained by intersecting the following
equalities for held parameters, omitting all others.

| Held coordinate | Exact restriction | Leading restriction when $0\le m\le1$ |
| --- | --- | --- |
| $\mu$ | $A=B$ | $u=v$ |
| $\eta$ | $e=0$ | no shape score |
| $\sigma$ | $e=((D+A+B)^2-D^2)/(8\sigma^2)$ | no independent shape score |

Here $u,v$ are the scaled endpoint displacements. With scale held
the actual shape rate is the endpoint rate, with leading scaled
increment $D(u+v)/(4\sigma^2)$. At uniformity also impose $e\ge0$
if shape is free, hence $u+v\ge0$ when scale is held. If both shape
and scale are held then $u+v=0$. When allowed, the independent
shape increment is $e=s/\sqrt n$ at fixed endpoints. For $m>1$
use the ordinary linearization of every equality at root $n$.

### Moving-pair distances

For $-1/2<m<1$ let $p=m+1$ and define
$$
 K_m=\int_{\mathbb R}\big[(z+1)_+^{m/2}-z_+^{m/2}\big]^2 dz ,
$$
where $z_+^\alpha$ means $z^\alpha$ on the positive half-line and
zero elsewhere, also for nonpositive $\alpha$. The integral is finite
by $m>-1$ at each singularity and the $O(z^{m-2})$ bound at infinity.
In particular $K_0=1$. Use endpoint divisor $b_n=n^{1/p}$.
With $A=u/b_n,\ B=v/b_n$ and the shape convention above,
two bounded convergent local alternatives satisfy
$$
 n H^2\longrightarrow
 \tfrac12 C K_m\big(|u-u'|^p+|v-v'|^p\big)
 +J(s-s')^2/8,\qquad
 J=\operatorname{Var}(\log[Y(1-Y)]) .
$$
Omit the last term unless shape can vary independently.
For a held spiking shape this still describes the experiment, despite
the likelihood pole. At $m=1$ instead put $b_n=\sqrt{n\log n}$ and
replace the endpoint term by $C((u-u')^2+(v-v')^2)/16$.

Indeed, in a fixed small strip at each endpoint, factor the square
root into the singular power and a smooth multiplier tending to
$\sqrt C$. Rescaling distance by the endpoint change gives $K_m$.
The smooth factors change by $O(1/b_n)$ in norm. At one the integral
of the squared power difference from displacement $a$ out to a
fixed radius is $(a^2/4)\log(1/|a|)+O(a^2)$. The complement gives
$O(a^2)$ in squared norm. Endpoint increments scaled by $\sqrt n$
are bounded in norm and tend to zero away from the endpoints,
so are asymptotically orthogonal to the regular shape direction.
At fixed endpoints the shape derivative has finite squared integral
by the log moments of a beta law, continuous in $L^2$ under small
translations, dilations and changes of shape. Expanding the shape
last gives the claim for moving pairs. Thus for $m<1$ a free
endpoint interval of length $r$ has local packing of order
$r/\epsilon^{2/p}$ when $0<\epsilon^{2/p}\ll r$ at fixed shape.
At one replace the separation unit by
$\epsilon/\sqrt{\log(1/\epsilon)}$. These calculations give two-point
lower bounds at the stated rates, since small fixed offsets have
product total variation bounded away from one.

### Exact log ratios

Put $F(m)=\log B(m+1,m+1)$. Relative to truth the sample log ratio is
$$
 e\sum_i\log[Y_i(1-Y_i)]-n\{F(m+e)-F(m)\}
 +(m+e)\sum_i\{\log(1+A/L_i)+\log(1+B/R_i)\}
 -n(2m+2e+1)\log(1+(A+B)/D).
$$
Use minus infinity for incompatible support. For positive $m$ the
mean inverse distance is $(2m+1)/(mD)$. Consequently on bounded
local sets with $b_n/\sqrt n\to\infty$, away from the random
support walls, the criterion separates into
$sZ-Js^2/2$ with $Z\sim N(0,J)$ when applicable, and the two endpoint
processes. To verify the separation, $F''=J$ and the first term
after linear centering has the usual normal limit. Products of shape
increment and linear endpoint sums are $O_P(\sqrt n/b_n)$, by
integrability of inverse distance. The second-order length term is
$O(n/b_n^2)$. We give the endpoint limits and the maximizing argument
next.

### Below the information threshold

Suppose $0<m<1$. Take two independent Poisson measures $N_L,N_R$
with intensity $\nu(dz)=C z^m dz$ on $z>0$. For either let $M$ be
the least point and define, for $u>-M$,
$$
 Q_N(u)=m u\int_0^\infty z^{-1}(N-\nu)(dz)
       +m\int_0^\infty\{\log(1+u/z)-u/z\}\,N(dz).
$$
Use minus infinity at or below the wall. The first integral is
absolutely integrable near zero and compensated in mean square on
the tail. The second is absolutely convergent at infinity. The
limiting law of the scaled exact fit is the unique maximizer of
$$
 Q_{N_L}(u)+Q_{N_R}(v)+sZ-Js^2/2
$$
on the stated linear restrictions, with independent $Z$ and the
usual omission for linked or held shape. This description includes
a common endpoint change with known center and opposite changes
with both scale and shape held.

For the convergence, counts of $b_n L_i,b_n R_i$ on bounded disjoint
intervals at the two ends have independent Poisson limits by the
multinomial formula and the density equivalent. The centered linear
term uses the exact inverse-distance mean above. The contribution
from distances below $\epsilon$ in scaled units to the linear term
has mean absolute bound $O(\epsilon^m)$. Above $K$ its variance is
$O(K^{m-1})$. The nonlinear tail on each compact parameter interval
has the same $O(K^{m-1})$ expectation bound since
$|\log(1+u/z)-u/z|\le C_1/z^2$ there for $z$ large. On a truncated
window one can couple the ordered points to converge almost surely.
This gives convergence on compact sets away from the walls and
the upper limit minus infinity at a wall by its single nearest
point. The deletion of the window has negligible effect on the
shape central limit theorem since its observation count is tight
and its score sum is $O_P(\log n)$ there. Conditioning on these
counts and points gives independence, then remove the truncations.

Each $Q$ is strictly concave on its domain and tends to minus infinity
at the wall. As $u$ increases its derivative is a finite random
constant minus $m\int u/[z(z+u)]\,N(dz)$, which tends to minus infinity
almost surely: the mean integral of $1/z$ on the tail diverges and
its compensated integral converges. The resulting criterion has a
unique finite maximizer even under the linked restrictions. The
Poisson experiment under moving endpoints has respective intensities
$C(z+u)_+^m$ and $C(z+v)_+^m$ on the whole rescaled line. A likelihood
ratio on data from the base truth captures only the part observable
there. For example, extension beyond the old support can create
observations of positive limiting probability where the base law
has none. Equivalently the moving-truth laws follow by recentering
the calculation at that truth: on the indicated local scale the
change of exponent times $\log n$ vanishes and all truncation bounds
remain uniform. This avoids assuming mutual contiguity.

### Logarithmic threshold

At $m=1$ let $b_n=\sqrt{n\log n}$. With probability tending to one
every distance exceeds $K/b_n$ for any fixed $K$, since the chance
of a violation is $O(K^2/\log n)$. Truncate inverse distances at
$b_n$. The sum of the omitted means divided by $b_n$ is $O(1/\log n)$
and the truncated second moment is asymptotic to $C\log b_n$.
The centered sums divided by $b_n$ converge to two independent
normals of variance $C/2$ by Lindeberg: the top fraction
$[\epsilon b_n,b_n]$ contributes only $O(\log(1/\epsilon)/\log n)$
to the normalized variance. The cross moment of inverse distances
and the cross moments with log shape score are finite, so these
normals are independent of the shape normal as well. The sums of
squared inverse distances divided by $b_n^2$ tend to $C/2$ in
probability by the truncated fourth moment bound $O(b_n^2)$.
The maximum individual scaled inverse distance tends to zero, so
the Taylor remainder is negligible on bounded sets. The two endpoint
processes become $uZ_L-Cu^2/4$ and $vZ_R-Cv^2/4$. Use the same
constrained maximization as below the threshold.

### Localization of the exact fit for positive exponent

For clarity, the local-process conclusions above use the following
global step. With probability tending to one the log likelihood is
strictly concave on the feasible part of a sufficiently small
neighborhood in the **independent** coordinates of the table.
If scale is held eliminate $e$ by its displayed quadratic relation.
If both scale and shape are held eliminate one endpoint. All other
constraints are linear. The feasible part for $m>0$ is the intersection
with two strict endpoint inequalities.

For $0<m\le1$ each negative diagonal endpoint curvature divided by
$n$ has a term at least a constant times
$\overline{1/(L+A)^2}$ or its right counterpart. Their infima
diverge as the neighborhood shrinks and $n$ grows by first truncating
to distances exceeding a fixed positive cutoff. Each inverse first
moment divided by the square root of its corresponding second
moment vanishes uniformly in this same order of limits: outside a
small fixed endpoint strip use boundedness, inside use Cauchy–Schwarz
and the small empirical fraction. These estimates absorb mixed
terms with the independent shape block, whose negative curvature
is $F''(m+e)$, bounded below by a positive constant. With linked
shape all added terms from the first derivatives of the link are
bounded by constants times the inverse first moments plus a constant.
The link's second derivative adds a multiple of the shape score,
bounded above since $\log[Y'_i(1-Y'_i)]\le-\log4$ and the link
is convex. For the mixed terms involving an inverse first moment
times an endpoint increment, apply the ratio bound separately
to that endpoint before absorbing by its diagonal curvature. These
observations give the strict concavity claim.

For $m>1$ the true expected Hessian is negative definite by regularity.
On distances exceeding a fixed cutoff the empirical derivatives
converge uniformly on small neighborhoods. On the omitted strips
retain the negative inverse-square terms. An inverse-distance cross
term can cost at most a constant times the squared parameter increment
per observation after absorbing half the corresponding negative term,
by completing the square. The linked second derivative again costs
at most a constant per observation. The fraction omitted can be made
arbitrarily small and the omitted true Hessian has integrable entries.
This proves the same upper curvature bound by a negative definite
matrix. On bounded root-$n$ sets the minimum distance times $\sqrt n$
diverges in probability, by the $x^m$ density. Thus the empirical
Hessian converges there by truncation and domination by the
integrable squared inverse distances. This proves the regular
expansion used earlier.

In each regime global consistency places all maximizers inside the
concave neighborhood. The limiting criteria tend to minus infinity
at infinity on the allowed subspace. Choose a large sphere in scaled
coordinates where with arbitrarily high probability every feasible
value is below the origin. The compact convergence and wall upper
bound transfer this assertion; equivalently use a convergent
subsequence of putative violating points on that sphere. Concavity
along segments excludes any better fit outside. The compact argmax
then proves the asserted estimator laws.

## Uniform truth

Here $m=0$, with support length $D$. Put $G_L=\min_i L_i$,
$G_R=\min_i R_i$. Then
$$
 n(G_L,G_R)\Rightarrow (E_L,E_R)
$$
with independent exponentials of rate $1/D$. This follows by taking
the $n$th power of $1-(u+v)/(nD)$ in the joint survival probability.
The variables are asymptotically independent of the normalized
shape score
$Z_n=n^{-1/2}\sum(\log[Y_i(1-Y_i)]-F'(0))\Rightarrow N(0,J)$
by the same truncation as at positive exponent, using square
integrability of the log terms.

**Held scale.** With shape held uniform, or with shape free and scale
held, the best shape is exactly uniform whenever the sample fits
the uniform support. This happens almost surely under the stated
truth. With free location the entire maximizing interval relative to
the true center is $[-G_R,G_L]$, so multiplying by $n$ gives the
limiting random interval $[-E_R,E_L]$. With held location the free
shape equals zero in $m$ coordinates. This is a boundary selection
of probability one.

**Free scale.** If location is free use
$(A_*,B_*)=(-G_L,-G_R)$, and otherwise take both equal to
$-\min(G_L,G_R)$. These minimize width subject to support. With
shape held uniform the solution is exact. With shape also estimated,
$$
 n(\hat A-A_*,\hat B-B_*)\ \longrightarrow_P\ (0,0),
 \qquad \sqrt n\,\hat m\ \Rightarrow\ \max(0,Z/J).
$$
The probability of **exact uniform selection** tends to one half.
In particular the support width and the public scale need not have
the same rate: $\sigma'= (D+A+B)/(2\sqrt{1+2e})$.

To prove this, compare to the tightest uniform fit. Put
$T=A+B-A_*-B_*\ge0$ so each of the two endpoint excesses lies in
$[0,T]$. Locally the uniform loss in log likelihood is at least
$c_1 nT$. The gain at fixed endpoints from increasing $m$ to $e$
is bounded above by
$$
 e\{\sqrt n Z_n+O_P(n(T^a+n^{-a}))\}-c_2 n e^2,
 \qquad 1/2<a<1 ,
$$
uniformly. Indeed positive changes of log residuals are bounded
by $(T/L_i)^a/a$ and its right analogue, with integrable inverse
powers. The length contribution to the shape score is bounded above
by $O_P(1)$ since the width cannot shrink by more than $O_P(1/n)$.
The negative curvature is from $F''$. Since $T^{2a}=o(T)$ and global
consistency holds, absorption gives $T=O_P(1/n)$ and $e=O_P(1/\sqrt n)$.

On these scales the shape score is at most $\sqrt n Z_n+o_P(\sqrt n)$.
For a matching lower bound take $A=A_*+n^{-2}, B=B_*+n^{-2}$.
The change of each extreme log term is $O_P(\log n)$. For the
others condition on the two distinct sample extremes. The remaining
points are uniform between them. The expected total absolute decrease
is $O_P(\log n)$ since integrating $\log(1+G/x)$ over a bounded
interval costs $O(G(1+|\log G|))$ at gap $G=O_P(1/n)$.
The lower bound follows by conditional Markov, with negligible
width loss. Strict quadratic maximization in the shape coordinate
and the linear width penalty give the joint limits. On
$Z_n<-\epsilon$ the uniform upper bound on the shape score excludes
all positive maximizing shapes with probability tending to one on
this event. On $Z_n>\epsilon$ the constructed competitor wins.
Let $\epsilon\downarrow0$ to obtain the exact selection probability.

For completeness, the finite-list local experiment at uniformity
has independent Poisson points at the two ends with intensities
$D^{-1}1_{\{z>-u\}}$ and $D^{-1}1_{\{z>-v\}}$ on the rescaled line,
and the normal shape shift of information $J$ when independently
available. For bounded local offsets retain fixed scaled windows of
width $K$ exceeding all shifts. Their binomial cells converge jointly
to independent Poisson counts, and conditional rescaled positions
converge in total variation to the normalized step intensities.
On the common interior away from both windows the endpoint
dependence of the **conditional** density vanishes in product
Hellinger distance. Indeed only powers $e=O(1/\sqrt n)$ of shifted
residuals remain after conditioning, with log differences uniformly
$O(|e|)$ and mean square $O(e^2/n)$ by integrating
$1/(n^2 L^2)+1/(n^2 R^2)$ there. The conditional shape score has
the same normal limit by its finite log moments. This argument
includes the linked held-scale case, where shape movement is only
of order $1/n$ and the independent score is absent.

## Approaching the logarithmic threshold

Take bounded truths with $m_n=1+\xi_n/\log n$, $\xi_n\to\xi$,
and endpoints tending to a nondegenerate finite pair. Use compatible
holds. With $b_n=\sqrt{n\log n}$ the endpoint experiment remains
Gaussian, but each endpoint information becomes
$$
 C_1\,\frac{1-e^{-\xi/2}}{\xi},\qquad
 C_1=\frac{1}{D^2 B(2,2)} ,
$$
using the limiting width and continuous value $C_1/2$ at zero.
The rate and the link restrictions are the same as at one, and
the independent shape block, if present, uses $J$ at one.

Indeed the probability that any observation falls within $K/b_n$
of an endpoint is $O_K(1/\log n)$. The normalized truncated
second moment is given by
$$
 \frac{C_n}{\log n}\int_{1/b_n}^{c_0}x^{m_n-2}\,dx
 \ \longrightarrow\ C_1(1-e^{-\xi/2})/\xi
$$
for fixed small $c_0$, with bounded error before division by
$\log n$ from the opposite endpoint factor. The Lindeberg, fourth
moment and omitted first moment bounds at one stay valid up to a
bounded multiplier since $b_n^{|m_n-1|}$ stays bounded. The same
integral in the distance proof gives the moving-pair coefficient.
The estimator argument also applies: standardize the compact truths
by their endpoints and couple by common uniforms through beta
quantiles. Empirical weak convergence and convergence of average
true log density follow in probability by bounded second log moments.
The shrinking-interval bound used for consistency holds uniformly
by the uniformly bounded densities, as do the fixed-cutoff curvature
bounds. This gives the same constrained maximization with the
displayed information. It is a transition for bounded $\xi_n$,
without a uniform assertion over arbitrary sequences of exponents.

## Evidence and scope

Run `python3 -W error dev/research/evaluations/2026-12-29-qgauss-geometry.py`
from the repository root with NumPy, SciPy and mpmath.
The [checks](2026-12-29-qgauss-geometry.py) integrate translations
of the exact beta density on $[-1,1]$, use beta affinities at fixed
endpoints, and recover the normal score by central differences across
the two families with 65 decimal digits. In the table, divide the
squared location distance by $d^{m+1}$ below one, $d^2\log(1/d)$
at one and $d^2$ above, with $d=10^{-28}$.

| $m$ | Ratio | Leading coefficient |
| ---: | ---: | ---: |
| $-0.25$ | 0.490705 | 0.490705 |
| $0$ | 0.500000 | 0.500000 |
| $0.5$ | 0.786894 | 0.786894 |
| $1$ | 0.384187 | 0.375000 |
| $1.5$ | 1.500000 | 1.500000 |

The logarithmic convergence is slow. At $\log n=450$ the full
density calculations for $\xi=-2,0,2$ differ from the transition
limits by 1.9 to 2.6 percent. A separate simulation of 8,192 uniform
samples of size 768 gives 0.4995 for the nonpositive shape score
fraction. This checks the input score law alone. The exact selection
argument concerns the mathematical optimum.

The [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/qgauss/README.md)
retains its inference restrictions. None of these checks validates
a finite-budget optimization, confidence interval, or derivative
implementation. The results assume truth lies in the specified fit
domain, excluding misspecification under a different bound. The
generic uniqueness statement does not classify every exceptional
tie. Independent review and extension to moving truths through
uniformity remain separate questions under
[#151](https://github.com/JonasMoss/univariateML/issues/151).

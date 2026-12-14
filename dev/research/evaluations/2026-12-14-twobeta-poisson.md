# Two beta endpoints with a Poisson component

Written proof, 14 December 2026. This extends the
[fixed-shape local laws](2026-12-13-beta-edges.md#joint-limit-and-stationary-point-rule)
to drifting shapes and compact local experiments. It uses the
[Gaussian block](2026-12-14-twobeta-gaussian.md#gaussian-block).
No formalization is claimed.

**Result.** Each moving endpoint whose limiting shape is strictly
between one and two contributes its own translated Poisson point
process. A second endpoint approaching two, from either side at
any speed, contributes a Gaussian coordinate instead. These experiments
include alternatives that put positive limiting probability outside
the support of the reference law. The result gives convergence in
Le Cam distance on every fixed compact local parameter set.

## Coordinates and limit experiment

Write $p=(p_1,p_2)$ for the true row shapes with $p_j\to a_j>1$,
$D=p_1+p_2-1$, $C_n=1/B(p_1,p_2)$ and $C_*=1/B(a_1,a_2)$.
Take $n$ independent observations on the true interval $[0,1]$,
$Y_{i1}=X_i$, $Y_{i2}=1-X_i$. A trial law has the beta density
with shapes $q_j=p_j+v_j/\sqrt n$ on $[-h_1,1+h_2]$, where
$h_j=u_j/r_j$ is an **outward** displacement. Set unused local
coordinates to zero. Write $F$ for the free endpoints with $1<a_j<2$
and $G$ for the free endpoints with $a_j\ge2$. Assume $F\ne\varnothing$.
For $j\in F$ put $r_j=n^{1/p_j}$, using the row shape even when
$(p_j-a_j)\log n$ does not vanish. For $j\in G$ put
$$
 r_j=\sqrt{nJ_j},\qquad
 J_j=D p_{3-j}\frac{1-n^{-(p_j-2)/p_j}}{p_j-2},
$$
using the continuous value $D p_{3-j}(\log n)/2$ at two.
Write $w$ for the Gaussian coordinates, namely $u_G$ and the free
$v_j$ in the ordering of the Gaussian block. Denote that block's
normalized central score by $\Delta_n$ and its limiting information
by $I$. Thus $(w,\Delta_n,I)$ here correspond to $(z,Z_n,M)$
in the Gaussian lemma. For any given limits choose its fitting box
with $1<L<\min_j a_j\le\max_j a_j<U$, which contains the compact
local shape trials eventually. Omit empty blocks.

In the limit the observations are independent between blocks.

* The Gaussian observation has law $N(Iw,I)$.
* For each $j\in F$ observe a Poisson process on the **whole real
  line**, with intensity
  $C_*(y+u_j)_+^{a_j-1}\,dy$ in the coordinate $y=r_jY_j$.

Independence here allows dependence within the Gaussian block. In
particular a regular endpoint with limiting shape above two can
remain correlated with the shape scores. The Poisson scale factors
are evaluated at the limiting shapes, irrespective of $v$.

## Likelihood field

Under central truth let $N_j$ be the limiting Poisson process on
$(0,\infty)$, $\lambda_j(dy)=C_*y^{a_j-1}dy$, $A_j=\min N_j$ and
$\beta_j=a_j-1$. Define
$$
 T_j=\int_0^\infty y^{-1}(N_j-\lambda_j)(dy),\qquad
 F_j(z)=\beta_j\left[
 zT_j+\sum_{y\in N_j}\{\log(1+z/y)-z/y\}\right]
 \quad (z>-A_j).                                                \tag{1}
$$
Use $F_j(z)=-\infty$ on $z\le-A_j$. The integral uses absolute
integrability near zero and mean-square compensation at infinity.
For $\Delta\sim N(0,I)$ independent of the processes, the limiting
total log likelihood contrast on central data is
$$
 \mathcal L(u,v)=w^\top\Delta-\tfrac12 w^\top Iw+
                         \sum_{j\in F} F_j(u_j).               \tag{2}
$$
The exponential of the sample log contrast, extended by zero at
infeasibility or contact, converges in distribution to
$\exp\mathcal L$ in $C(K)$ for each compact set of local coordinates.
This holds jointly with $\Delta_n$, the fractional point processes
$N_{nj}=\sum_i\delta_{r_jY_{ij}}$ and their minima $A_{nj}$.
On a joint representation with converging processes, the log fields
and their first two derivatives converge locally uniformly on the
random open region $u_j>-A_j$ for every $j\in F$.
Equivalently, in coordinates $u_j=d_j-A_{nj}$ the log fields converge
on compact sets with $d_j>0$ to (2) at $u_j=d_j-A_j$.

The exponential in (2) describes the experiment **on central data**.
For $z>0$ the new region $(-z,0)$ can contain points under the
alternative and never under the central law. We account for the
missing mass below.

### Joint point process and score convergence

On the fractional scale the exact mean measure is
$$
 \lambda_{nj}(dy)
 = C_n y^{p_j-1}(1-y/r_j)^{p_{3-j}-1}
              \mathbf1_{(0,r_j)}(y)\,dy.                        \tag{3}
$$
It converges on bounded intervals by domination. Opposite bounded
windows come from disjoint intervals for large $n$. The point
processes converge to independent Poisson processes by the iid
Laplace functional, since for nonnegative continuous tests $f_j$
supported on those windows the one-observation transform equals
$1-n^{-1}\sum_j\int (1-e^{-f_j})\,d\lambda_{nj}$.

To include $\Delta_n$, multiply by the characteristic function
factor for one observation's contribution. Its difference from one
is $o(1)$ uniformly where $\epsilon\le r_jY_j\le R$ for fixed
$0<\epsilon<R$. On that window the log scores grow at most like
$\log n$ before division by $\sqrt n$ and any Gaussian endpoint
pole is at the opposite end. Thus the one-observation mixed term
is $o(1/n)$ there. The omitted region near zero costs at most
$2\sum_j\lambda_{nj}(0,\epsilon)/n$. Let $\epsilon\downarrow0$.
Raising to the $n$th power and using the Gaussian CLT proves
independence in the limit. The minima converge jointly by first
restricting to a large finite window, since the probability of
no mark below $R$ tends to $\exp(-C_*R^{a_j}/a_j)$.

Define $T_{nj}$ as in (1) with $N_{nj},\lambda_{nj}$. By (3) the
expected absolute centered integral below $\epsilon$ is bounded by
$2\int_0^\epsilon y^{-1}d\lambda_{nj}$, vanishing uniformly for
large $n$. The variance above $R$ is bounded by
$\int_R^\infty y^{-2}d\lambda_{nj}$. This vanishes uniformly because
all fractional row shapes stay a fixed distance below two. The same
bounds hold in the limit. Truncation proves joint convergence of all
$T_{nj}$. In particular
$$
 \int y^{-1}\,d\lambda_{nj}
       =\frac{nD}{r_j(p_j-1)}
$$
by the beta integral. This centering is exact.

### Exact separation and uniform convergence

Start with the likelihood at $u_F=0$ and varying $w$. With
probability tending to one every bounded Gaussian endpoint trial
is strictly feasible by the Gaussian block. Turning on $u_F$ adds
$$
 \sum_{j\in F}(q_j-1)\sum_{y\in N_{nj}}\log(1+u_j/y)
 -n(q_1+q_2-1)\log\left(1+
 \frac{\sum_{j\in F}u_j/r_j}{1+\sum_{k\in G}u_k/r_k}\right).
$$
On bounded sets the last term equals $-nD\sum_{j\in F}u_j/r_j$
with an error tending uniformly to zero through two derivatives.
Indeed $\sqrt n/r_j\to0$ for each fractional endpoint and the
Gaussian displacements are $O(n^{-1/2})$. Compensating the linear
terms in the sums using the exact centering above leaves another
error $O(\sum_{j\in F}\sqrt n/r_j)$ with its derivatives. Thus
the added contrast on its feasible domain equals
$$
 \sum_{j\in F}(q_j-1)\left[
 u_jT_{nj}+\sum_{y\in N_{nj}}\{\log(1+u_j/y)-u_j/y\}\right]+o(1). \tag{4}
$$
Keeping $q_j-1$ in front is important close to contact.

For $|u_j|\le M$ and $y>R>2M+1$, each summand in braces and its
first two derivatives are bounded by $C_M y^{-2}$. The sum over
this tail tends to zero in probability uniformly as $R\to\infty$
by (3), also in the limit. On bounded windows the point processes
are simple and have no points at deterministic boundaries almost
surely in the limit. The finite sums converge through two derivatives
away from contact, using the shifted $d_j$ coordinates and tightness
of the minima. For the exponentials the finite product factors are
$$
      (1+u_j/y)_+^{q_j-1}\exp(-(q_j-1)u_j/y),
$$
jointly continuous even at contact since $q_j-1$ is bounded below
by a positive constant. Their products are bounded by one since
$\log(1+x)\le x$. The remaining linear exponents are tight on
compact sets. This gives the claimed uniform likelihood convergence
up to and beyond contact by truncation. Combining with the Gaussian
expansion proves (2). The assertions about joint representations
follow by taking countable compact exhaustions in the original and
shifted coordinates and applying the Skorokhod representation theorem.
For shifted log fields, one can work on each compact separately,
setting the field to zero there on the vanishing event where
Gaussian feasibility or shape positivity fails, and take the joint
limit in the product of these spaces.

## Poisson score roots

Suppress the endpoint index. On $z>-A$ the derivative divided by
$\beta$ is
$$
 S(z)=T+\sum_{y\in N}\{(y+z)^{-1}-y^{-1}\},\qquad
 S'(z)=-\sum_{y\in N}(y+z)^{-2}<0 .
$$
The same summability gives these identities almost surely on all
compact subintervals. The first point sends $S$ to $+\infty$ at
the left boundary. Since $\sum_{y\in N}1/y=\infty$ almost surely
(the compensator diverges while the centered tail converges almost
surely by the square-integrable martingale convergence theorem),
monotone convergence gives $S(z)\to-\infty$ as $z\to\infty$.
Hence $F_j$ has a unique maximizer $Z_j$ at the score zero, strictly
inside the feasible region. In (2) the joint maximizing vector is
$(Z_F,I^{-1}\Delta)$ in fractional and Gaussian order.

For fixed $z$, condition on all points outside $(\max(0,-z),R)$
and the count inside it. Given a positive count, expose all but
one of the randomly labelled interior points. The last point has
a continuous conditional law, and its contribution to $S(z)$
on feasibility is strictly decreasing in its position. Thus
$P(Z_j=z)$ is bounded by the probability of an empty window, which
vanishes as $R\to\infty$.

For full support take any $x<y$ and choose $v>\max(0,-x)$.
Put $B_R=C_*R^\beta/\beta$. Require exactly
$\lfloor B_R(v+(x+y)/2)\rfloor$ points in a small fixed neighborhood
of $v$ and no others below $R$. This event has positive probability
for each sufficiently large $R$. At $z=x,y$ the truncated score is
$\sum_{s\in N,\,s\le R}(s+z)^{-1}-B_R$. Taking the neighborhood
sufficiently small, this exceeds $cB_R$ at $x$ and is below
$-cB_R$ at $y$ for some $c>0$ and all large $R$. The independent
tail terms tend to zero in probability by the integral bounds above.
Both signs therefore hold with positive probability, placing the
unique root in $(x,y)$. In particular the root law has continuous
strictly increasing CDF on the line.

The root law varies weakly continuously with $(a,C_*)$ inside
$(1,2)\times(0,\infty)$. For a converging sequence, the intensities
converge on bounded intervals in $L^1$ and the same near-zero and
far-tail bounds above hold uniformly on a compact parameter
neighborhood. Thus for each fixed $z$ the probability of feasibility
and $S(z)>0$ converges by truncation, since exact contact and a score
zero there both have probability zero. The root exceeds $z$ also on infeasibility.
Adding this converging probability yields convergence of its tail. Consequently all interior quantiles are
continuous, using the strictly increasing continuous limiting CDF.

## Compact convergence of experiments

For one fractional endpoint, compare displacement $z$ with zero in
the Poisson experiment on the real line. On positive locations up
to $R>|z|$ the log density ratio is the sum of
$\beta\log(1+z/y)$ over observed points, with zero likelihood at
infeasibility, minus the integrated intensity change. For $z>0$
also include the probability of no points on $(-z,0)$ under the
alternative. The combined integrated change is
$$
 \frac{C_*}{a}\big((R+z)^a-R^a\big)
 =C_*zR^\beta+O_z(R^{a-2}).
$$
This is exactly the compensator of the linear term up to a
vanishing error. Passing to infinity gives (1). For rigor, for any
fixed $z$ the intensity ratio $g_z(y)=(1+z/y)_+^\beta$ on $y>0$
satisfies $\int(g_z-1)^2\,d\lambda<\infty$. Near zero the worst
power is $y^{-\beta}$ and at infinity it is $y^{\beta-2}$.
Thus the positive-half-line likelihood martingale has bounded
second moments $\exp(\int_0^R(g_z-1)^2d\lambda)$ and converges
in $L^1$ to the full positive-half-line likelihood. Consequently
$$
 E\exp F_j(z)=\exp(-C_*(z_+)^a/a).
$$
The deficit for $z>0$ is exactly the probability of at least one
alternative point outside the reference support.

To prove convergence in Le Cam distance, enlarge the compact set
$K$ by a single dominating parameter with displacements
$b_j=\max(0,\sup_K u_j)$ at **all** free endpoints and zero
shape increments. Use $b_j=0$ at held endpoints. For finite $n$
this sample law dominates all others. Standardize its interval to
$[0,1]$ with width $W_b=1+\sum_j b_j/r_j$. In this chart the
tested local coordinates are $(u_j-b_j)/W_b$ and $v_j$, converging
uniformly to $u_j-b_j$ and $v_j$. The row shapes are unchanged.
Therefore the likelihood process relative to this reference
converges in $C(K)$ by the preceding result. In the limit translate
each point coordinate by $+b_j$ and subtract $I(b_G,0)$ from
the Gaussian observation in the corresponding order. Formula (2)
with the shifted coordinates now gives the actual likelihoods of
the limiting experiment. Every fractional displacement relative
to the new reference is nonpositive, so all likelihoods have mean
one on both sides.

Finally couple the two random likelihood functions $R_n,R$ under
their dominating laws by Skorokhod representation, with almost sure
supremum norm convergence. Then
$$
 \sup_{\theta\in K}E|R_n(\theta)-R(\theta)|\longrightarrow0 .
$$
Indeed from any purported countersequence take a subsequence with
$\theta_n\to\theta\in K$. Both evaluations converge almost surely
to $R(\theta)$ by continuity. They converge in $L^1$ by nonnegativity
and equality of all means to one. Lift the coupling to observations
using the conditional laws of the data given their likelihood
functions. These spaces are standard Borel, including locally finite
point configurations. Conditioning the lifted coupling in either
direction gives a Markov kernel with total variation error at most
half the displayed supremum, by weighting the same coupling by the
two respective likelihoods. This proves the claim on $K$.

## Affinity of the limit

For two local parameters let $\delta w$ and $\delta u_j$ denote
their differences. The limiting Hellinger affinity is
$$
 \exp\left\{-\tfrac18\delta w^\top I\delta w
       -\tfrac{C_*}{2}\sum_{j\in F} K_0(a_j)|\delta u_j|^{a_j}\right\},
$$
where $K_0$ is the [metric coefficient](2026-12-14-twobeta-metric.md#sharp-leading-form).
Indeed for intensity densities $f,g$ the Poisson affinity on a
bounded window is $\exp(-\int(\sqrt f-\sqrt g)^2/2)$ by summing
the count probabilities with the conditional point densities.
Pass to the whole line by the preceding dominated likelihood
construction and $L^1$ convergence of densities, which gives $L^2$
convergence of square roots. Translation and scaling by
$|\delta u_j|$ give $K_0$, including the interval where only one
intensity is positive. Multiply by the Gaussian affinity from
completing squares. The same coupling of likelihoods gives convergence
of finite-sample affinities to this formula uniformly on $K\times K$.

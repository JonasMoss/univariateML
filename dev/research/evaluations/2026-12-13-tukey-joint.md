# Joint Tukey lambda fits with vanishing endpoint densities

Written proof, 13 December 2026. We give seven global estimator laws
for the [Tukey lambda family](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md)
at $1/2\le\lambda_0<1$. The [critical global theorem](../../lean/Asymptotics/Families/TukeyCriticalLaw.lean)
covers all three critical rows and the additional shape-only corollary.
The four fractional estimator rows remain written. Lean proves
[joint convergence of the physical likelihood ratios](../asymptotics-coverage/two-endpoints.md#fractional-tukey-likelihood-limits)
for finite lists in the inverse affine chart, including held scale and the
[fixed-shape remainder](../asymptotics-coverage/two-endpoints.md#fixed-shape-remainder).
The maximizer transfer remains open.
[Lean now covers](../asymptotics-coverage/two-endpoints.md#shape-with-both-tukey-endpoints-moving)
the critical likelihood expansion, the shape increment with clearance
and uniform negativity of the shape curvature. The
[Lean selection argument](../asymptotics-coverage/two-endpoints.md#joint-concavity-and-global-uniqueness)
proves joint local concavity in inverse affine coordinates and uniqueness
of the global fit with probability tending to one. The two endpoints move
faster than the shape direction that preserves the support. **Holding the reported scale removes that
regular direction.** It leaves two fast coordinates even though
the shape is then estimated.

| Held at truth | $\lambda_0=1/2$ | $1/2<\lambda_0<1$ | Endpoint constraint | Additional free shape coordinate |
|---|---|---|---|---|
| none | Lean | written | none | yes |
| $\mu$ | Lean | written | equal displacements | yes |
| $\sigma$ | Lean | written | none | no |
| $\lambda$ | [earlier Lean result](../../lean/Asymptotics/Families/TukeyCriticalPair.lean) | written | none | no |

These are pointwise assertions for fixed true parameters. Other hold
patterns, including [location only](2026-12-13-tukey-fractional.md),
are separate. Use iid sampling and the family's fitting domain. A free shape
ranges over $[-1,1]$ if location is free and $(-\infty,1]$ if
location is held. We use
[global existence and consistency](2026-12-13-tukey-branch.md#global-consistency)
for these models, including comparison against remote and boundary
candidates. The proof below supplies localization at the stated rates
and the global selection step after consistency.

## Coordinates

Let $b_0=\sigma_0/\lambda_0$ be the true support radius. Normalize
once to $X_i=1+(X_i^{\rm orig}-\mu_0)/b_0$. The quantile and density
on $(0,2)$ at shape $l$ with these fixed endpoints are
$$
 Q_l(u)=1+u^l-(1-u)^l,\qquad f_l(Q_l(u))=1/Q_l'(u).
$$
Use outward displacements $h=(h_L,h_R)$ for the fitted support
$(-h_L,2+h_R)$ and put $b=1+(h_L+h_R)/2$. In this chart
$$
 \mu=\mu_0+b_0(h_R-h_L)/2,\qquad \sigma=b_0 b l,\qquad \lambda=l.
                                                               \tag{1}
$$
Thus $h_L=h_R$ if $\mu$ is held. Take $l$ independent of $h$ when
both shape and scale are free. When $\sigma$ is held impose exactly
$l=\lambda_0/b$, and when $\lambda$ is held take $l=\lambda_0$.
These charts are smooth and one-to-one near truth. The only
constraint left to impose is the linear one when location is held.

Write $Y_{iL}=X_i$, $Y_{iR}=2-X_i$. For one observation $x$ set
$y_L=x$, $y_R=2-x$. Its log density in normalized units is
$$
 \ell(x;h,l)=-\log b+\log f_l((x+h_L)/b),\qquad y_j+h_j>0.
                                                               \tag{2}
$$
The likelihood is zero outside the strict inequalities here, since
the whole local shape interval is inside $(0,1)$. Write
$\alpha=1/\lambda_0$, $\beta=\alpha-1$, and
$$
 r_n=\begin{cases}
 \sqrt{n\log n},&\lambda_0=1/2,\\
 n^{\lambda_0},&1/2<\lambda_0<1 .
 \end{cases}
$$

## Limit experiment and theorem

Use the following two independent edge processes $F_j$.

* At $\lambda_0=1/2$ take $F_j(z)=G_j z-z^2/2$ on $\mathbb R$,
  with $G_j$ independent standard normals.
* For $1/2<\lambda_0<1$ take independent Poisson point processes
  $\Pi_j$ on $(0,\infty)$ with intensity
  $\rho(dy)=\alpha y^{\alpha-1}dy$. Put $A_j=\min\Pi_j$ and
  $D_j=\int y^{-1}(\Pi_j-\rho)(dy)$, with compensation at infinity
  in mean square and at zero in $L^1$. For $z>-A_j$ put
  $$
    F_j(z)=\beta\left\{zD_j+
    \sum_{y\in\Pi_j}[\log(1+z/y)-z/y]\right\}.                \tag{3}
  $$
  Set $F_j=-\infty$ elsewhere.

Let $(Z_L,Z_R)$ maximize $F_L(z_L)+F_R(z_R)$ with the endpoint
constraint in the table. Unless $\mu$ is held, take each separate
score zero. With $\mu$ held take $Z_L=Z_R$ equal to the zero of the
sum of the two scores. Thus at the critical shape the pair is either
$(G_L,G_R)$ or the common value $(G_L+G_R)/2$. In the fractional
case the score is
$$
 F_j'(z)=\beta\left\{D_j+
 \sum_{y\in\Pi_j}[(y+z)^{-1}-y^{-1}]\right\}.                 \tag{4}
$$

For the additional free shape coordinate let
$$
 g(x)=\left.\partial_l\log f_l(x)\right|_{l=\lambda_0},
 \qquad J=\int_0^2 g(x)^2 f_{\lambda_0}(x)\,dx .
$$
Use $W\sim N(0,J)$ independent of both edge processes. This is the
score at fixed endpoints, so the inverse quantile moves in computing
the derivative. For example at $x=Q_l(u)$, evaluated at truth,
$$
 g(x)=-\frac{\partial_l Q_l'(u)}{Q_l'(u)}
       +\frac{Q_l''(u)\,\partial_l Q_l(u)}{Q_l'(u)^2}.
$$

**Theorem.** With probability tending to one the global maximizer
is unique and strictly clear of sample contact. The following limits
are joint. Write $C=(Z_R-Z_L)/2$ and $D=(Z_L+Z_R)/2$. Then
$$
 r_n(\hat h_L,\hat h_R)\Rightarrow(Z_L,Z_R),\qquad
 r_n\left(\frac{\hat\mu-\mu_0}{b_0},
           \frac{\hat\sigma}{b_0\hat\lambda}-1\right)
     \Rightarrow(C,D).                                       \tag{5}
$$
Use any measurable maximizing choice, with arbitrary fallback when
there is no maximizer or the positive-shape chart does not apply.
These exceptional events have vanishing probability.
For the remaining reported parameters use the corresponding line.

| Fit | Additional limits |
|---|---|
| Shape and scale free | $\sqrt n(\hat\lambda-\lambda_0, (\hat\sigma-\sigma_0)/b_0)\Rightarrow(W/J,W/J)$ |
| Scale held | $r_n(\hat\lambda-\lambda_0)\Rightarrow-\lambda_0D$ |
| Shape held | $r_n(\hat\sigma-\sigma_0)/b_0\Rightarrow\lambda_0D$ |

In the first line the faster contrast
$r_n(\hat\sigma/b_0-\hat\lambda)$ tends to $\lambda_0 D$.
For fractional shapes include $r_n\min_i Y_{ij}\Rightarrow A_j$
in the same convergence. Twice the maximized log likelihood gain
over truth tends to
$$
 2F_L(Z_L)+2F_R(Z_R)+W^2/J,                                   \tag{6}
$$
omitting the last term if there is no additional coordinate.
At the critical shape this is chi-squared with degrees of freedom
equal to the number of free coefficients.

### Additional corollary for shape only

With both $\mu$ and $\sigma$ held at truth and only $\lambda$ fitted,
the same theorem holds at both the critical and fractional shapes.
These two additional cases are outside the seven-row coverage count.
Use the diagonal constraint $h_L=h_R=h$ and the exact relation
$l=\lambda_0/(1+h)$ simultaneously. This is a single free coordinate
near truth. The [global consistency argument](2026-12-13-tukey-branch.md#global-consistency)
includes the held-location shape range $(-\infty,1]$. In the proof
below restrict the fixed-scale likelihood to the diagonal. Strict
concavity is preserved and its score is the sum of the two fixed-scale
endpoint scores. Thus $r_n\hat h\Rightarrow Z_*$, the unique zero of
$F_L'+F_R'$, and
$$
 r_n(\hat\lambda-\lambda_0)\Rightarrow-\lambda_0 Z_*,
 \qquad 2(L_{\max}-L_{\rm truth})
 \Rightarrow 2F_L(Z_*)+2F_R(Z_*).
$$
At $\lambda_0=1/2$ the shape limit has variance $1/8$ and the
likelihood ratio statistic has limit $\chi^2_1$.

## Proof

### 1. A uniform endpoint expansion with derivatives

For $l$ in a compact interval about $\lambda_0$ inside $(0,1)$ let
$\alpha_l=1/l$, $\beta_l=\alpha_l-1$. There is a fixed $\kappa>0$
such that near either edge $j$, with $d=y_j+h_j$ small and positive,
$$
 \ell=\beta_l\log d+\log\alpha_l-\alpha_l\log b+R_l(d/b),
 \qquad |(s\partial_s)^a\partial_l^c R_l(s)|\le C s^\kappa
 \quad(a+c\le2).                                              \tag{7}
$$
Here $b$ stays in a fixed small interval about one. We give details
because the nuisance derivatives are needed even arbitrarily close
to the first sample point.

By reflection consider the left edge. Set $p=u^l$ and $s=Q_l(u)$.
Then
$$
 s=p+1-(1-p^{\alpha_l})^l,\qquad
 \frac{ds}{dp}=1+p^{\beta_l}(1-p^{\alpha_l})^{l-1}.
$$
In particular $f_l(s)=\alpha_l p^{\beta_l}/(ds/dp)$.
For $v=p/s$ the exact equation is
$$
 v+s^{\beta_l} v^{\alpha_l} H(l,s^{\alpha_l}v^{\alpha_l})=1,
 \qquad H(l,z)=[1-(1-z)^l]/z,\quad H(l,0)=l .
$$
The function $H$ is smooth at zero and $v\to1$ uniformly, since
$0<p\le s$ and $s-p=O(p^{\alpha_l})$. In $1/2\le v\le1$ the added
term and its derivatives of total order at most two under
$s\partial_s,\partial_l,\partial_v$ are $O(s^\kappa)$ for any
$0<\kappa<\min_l\beta_l$. Each shape derivative costs at most
one extra factor $1+|\log s|$. The derivative of the left side in
$v$ is bounded away from zero, so implicit differentiation gives
the same bounds for $v-1$ and its first two weighted derivatives.
Taking the log of the density formula gives (7), with
$R_l(s)=\beta_l\log v-\log(ds/dp)$. On closed subintervals away
from both edges the density is positive and smooth by ordinary
quantile inversion.

At truth the endpoint density is asymptotic to
$\alpha y^{\alpha-1}$ at either edge. Write $S_j$ for the one-point
score in $h_j$ at truth with $l$ held fixed, before imposing any
constraints. By (7) it is $\beta/y_j+O(1+y_j^{\kappa-1})$ near its
own edge and bounded at the other. It has mean zero. Indeed multiply
the derivative of (2) by $f=f_{\lambda_0}$ to get
$-f/2+f'(x)(\mathbf1_{\{j=L\}}-x/2)$ and integrate by parts.
The density vanishes at the ends and $f'$ is integrable by (7).
With $\sigma$ held the actual score adds $-\lambda_0 g/2$ to
each $S_j$.

At fixed endpoints $g(x)=\beta'_{\lambda_0}\log y_j+O(1)$ near
each end. Thus $0<J<\infty$, and differentiation twice under the
integral of $f_l$ gives $E g=0$ and $E\ell_{ll}=-J$ at truth.
The required domination follows from (7) with the minimum positive
edge exponent and at most two logarithms. Compare the earlier
[fixed-endpoint shape score and CLT](../../lean/Asymptotics/Families/TukeyFixedEndpointShape.lean).

### 2. Strict concavity on a fixed feasible neighborhood

Write $L_n$ for the sum of (2) in the retained coordinates, imposing
the exact shape relation if the scale is held. With probability tending
to one, on a sufficiently small fixed open ball about truth intersected
with $h_j>-\min_iY_{ij}$,
$$
 -\nabla^2 L_n\succeq c_0 n\,\mathrm{Id} \quad(c_0>0).        \tag{8}
$$
Use the ambient pair of displacements before any equal-displacement
restriction. Write $v=(v_L,v_R)$ for a displacement direction and
$a$ for the independent shape variation, zero when absent. Along
these coordinates $|\dot l|\le C(|a|+\|v\|)$ and
$|\ddot l|\le C\|v\|^2$.

First, a single observation near edge $j$ satisfies the uniform
upper bound
$$
 \ddot\ell\le -c_1 v_j^2/d^2+C(\|v\|^2+a^2).                \tag{9}
$$
Indeed the first term of (7) contributes
$$
 -\beta_l v_j^2/d^2+2\dot\beta_l v_j/d+\ddot\beta_l\log d .
$$
The last term is nonpositive for $d<1$. With independent shape
$\ddot\beta_l=2a^2/l^3$, with fixed shape it is zero, and with
fixed scale $\beta_l=b/\lambda_0-1$ is exactly affine.
Absorb the mixed term by a small fraction of the negative square
plus $C(\|v\|^2+a^2)$. The smooth terms have bounded second
derivatives. By (7) the remainder contributes in absolute value
at most $C d^\kappa(v_j^2/d^2+\|v\|^2+a^2)$, which gives (9)
for sufficiently small $d$. All constants can be fixed before
choosing a smaller cutoff.

Split the observations using the **true** distances at a small
fixed $\epsilon>0$. On $\min_j y_j\ge\epsilon$ the Hessian at
truth obeys the ordinary LLN. As $\epsilon\downarrow0$, both
diagonal entries of the corresponding expected negative endpoint
Hessian diverge to plus infinity by (7). The leading term is
$\beta/y_j^2$, the error is of smaller order there, and the
opposite edge gives at most an integrable logarithm. All cross
entries have finite limits, since their endpoint bounds are
$C(1+y_j^{-1}+|\log y_j|)$ and $\alpha>1$. The independent
shape diagonal, when present, tends to $J>0$. Hence the smallest
eigenvalue is bounded below by a fixed positive constant for all
small $\epsilon$, by the Schur complement. The omitted observations
can lower this bound only by $C$ times their sample fraction by
(9), once the neighborhood is small relative to $\epsilon$. That
fraction tends to a probability going to zero with $\epsilon$.
Choose $\epsilon$ first and then shrink the ball so the Hessian
change for every retained observation is uniformly small by
compact continuity. This proves (8), also after linear restriction.
The feasible part of the ball is convex. Consistency puts all global
maximizers there with high probability. It now suffices to find an
interior stationary point in a bounded box of the proposed scaled
coordinates, with arbitrarily high probability.

### 3. Scores at truth and extreme points

The endpoint scores divided by $r_n$ and the independent-coordinate
shape score divided by $\sqrt n$ converge jointly to
$(F_L'(0),F_R'(0),W)$, with the last entry omitted when absent.
The extra term for fixed scale in step 1 is negligible on division
by $r_n$, since $\sqrt n/r_n\to0$. We prove the claim in the ambient
pair of endpoint coordinates. For equal displacements sum the scores.

**Critical case.** Here $\alpha=2$, $\beta=1$. Put $Q_j=1/y_j$ in this paragraph.
By (7), $S_j-Q_j$ has finite second moment, so after centering it
contributes $o_p(1)$ to the scaled sum. We have
$\Pr(Q_j>x)\sim x^{-2}$ and
$E[Q_j^2;Q_j\le x]\sim2\log x$.
Truncation at $r_n$ changes no observations with probability tending
to one, and changes the scaled centering by $O(n/r_n^2)$.
The centered truncated array satisfies Lindeberg's condition since
$[\epsilon r_n,r_n]$ contributes only $O_\epsilon(1)$ to the
second moment. Its variance after summing and dividing by $r_n$
tends to one. The products $Q_LQ_R$ and $Q_j|g|$ have finite means,
so the normalized cross covariances go to zero. This proves the
joint independent Gaussian limit by the multivariate triangular
array CLT, also obtained for the principal scores in
[`subuniform_critical_shape_joint`](../../lean/Asymptotics/Families/TukeyCriticalShapeJoint.lean).
We will use
$$
 \max_{i,j} Y_{ij}^{-1}/r_n=o_p(1),\qquad
 r_n^{-2}\sum_iY_{ij}^{-2}\to_p1 .                            \tag{10}
$$
The first follows by a union bound, the second by the same truncation
and $E[Q_j^4;Q_j\le r_n]=O(r_n^2)$.

**Fractional case.** Here $1<\alpha<2$. The two point lists
$\{r_nY_{ij}:1\le i\le n\}$ converge jointly to $\Pi_L,\Pi_R$,
including the first points. Indeed $n=r_n^\alpha$, so (7) gives
the limiting intensity on bounded intervals down to zero. Disjoint
bounded cells from either edge have disjoint observation preimages
eventually. Their multinomial counts give independent Poisson limits.
On bounded windows the ordered locations converge as well by interval
subdivision and simplicity of the processes. The first points are
tight since $\Pr(r_n\min_iY_{ij}>x)\to e^{-x^\alpha}$.

These limits are independent of the shape CLT. For fixed finitely
many cells, in the joint characteristic function replace
$e^{it g(X_i)/\sqrt n}$ by one in the terms multiplied by a cell
indicator and its count factor minus one. Each replacement costs
$o(1/n)$ in the single-observation expectation, by Cauchy–Schwarz
using cell probability $O(1/n)$ and
$E[g^2;\text{cell}]\to0$. Taking the $n$th power gives the product
of the CLT and Poisson characteristic functions. Approximation by
cells preserves this joint convergence.

Center the endpoint score sum by its exact zero mean. On
$\epsilon\le r_nY_{ij}\le M$ the summand $S_j/r_n$ is uniformly
$\beta/(r_nY_{ij})+o(1)$ by (7), and subtracting its expectation
in the sum gives exactly the limiting compensation on that window.
For $r_nY_{ij}<\epsilon$ the expected sum of absolute scaled terms
is $O(\epsilon^{\alpha-1})$. For $r_nY_{ij}>M$ the variance of the
centered scaled sum is $O(M^{\alpha-2})$ for large $n$. These bounds
follow by integrating $C/y_j$ and $C/y_j^2$ respectively against
the endpoint density bound $C y_j^{\alpha-1}$, using boundedness
of $S_j$ at the opposite endpoint. The same bounds hold in the
Poisson limit. Thus truncation gives the stated joint law including
$\beta D_j$. In particular no unknown centering term from the
middle of the sample remains.

### 4. Uniform local likelihood approximation

Use $z_j=r_n h_j$ and, when independent, $u=\sqrt n(l-\lambda_0)$.
Write $\mathcal L_n$ for the total log likelihood in these coordinates
minus its value at truth. For the critical case take any fixed bounded
box. For the fractional case restrict such a box to
$$
 z_j+r_n\min_iY_{ij}\ge\delta>0\quad (j=L,R).
$$
In either case we have, uniformly there, in the ambient independent
coordinates before imposing equal displacements,
$$
 \nabla^2\mathcal L_n=
 -\operatorname{diag}\left(
 \frac{\beta}{r_n^2}\sum_i(Y_{iL}+z_L/r_n)^{-2},
 \frac{\beta}{r_n^2}\sum_i(Y_{iR}+z_R/r_n)^{-2}, J\right)
 +o_p(1),                                                      \tag{11}
$$
deleting $J$ when appropriate. In the critical case the whole box
is feasible with probability tending to one by (10).

Here are details of uniformity. Throughout such boxes
$Y_{ij}+z_j/r_n$ is bounded below by a constant times $Y_{ij}$.
For fractional edges use $r_nY_{ij}\le2K$ or $>2K$ separately,
where $K\ge1$ bounds $|z_j|$. For critical edges use (10).
The normalized reciprocal-square sums at truth are tight. In the
fractional case the probability of any depth below $\epsilon/r_n$
is $O(\epsilon^\alpha)$, and for depths above $M/r_n$ the expected
normalized sum is $O(M^{\alpha-2})$. The finite central window is
tight by the point list convergence. For critical edges use (10)
again. Thus the displayed sums in (11) stay tight even at the
allowed shifts.

The second derivative of $\beta_l\log d$ in (7) supplies the
leading diagonal term with $\beta_l$ replaceable by $\beta$ at
$o_p(1)$ cost. In the neighborhood of edge $j$ the remainder with
two derivatives in $h_j$ is bounded by $C d^{\kappa-2}$ plus terms
of order at most $C(1+d^{-1}+|\log d|)$. On $d\le\epsilon$ its
first part costs at most $C\epsilon^\kappa$ times the tight scaled
inverse-square sum. On $d>\epsilon$ fixed bounds cost
$O_\epsilon(n/r_n^2)$. Derivatives with respect to the opposite
endpoint only change $b$ and possibly $l$ in this representation.
Thus the remaining endpoint terms, endpoint cross derivatives and
mixed shape derivatives have envelope
$C\sum_j(1+Y_{ij}^{-1}+|\log Y_{ij}|)$ uniformly, by the distance
comparison and (7). Its mean is finite. Their costs are
$O_p(n/r_n^2)$ or $O_p(\sqrt n/r_n)$, both vanishing. This also
handles all terms from differentiating $l=\lambda_0/b$.
For the independent shape diagonal, (7) gives an integrable
logarithmic envelope on the same boxes. Cut away small true
distances, apply uniform continuity on the remainder and the LLN,
then let the cutoff decrease. This yields the last entry of (11).

At the critical shape the scaled sums in (11) converge uniformly to
one by (10) and the uniformly negligible relative shift. In the
fractional case they converge jointly with step 3, away from their
first poles, to $\sum_{y\in\Pi_j}(y+z_j)^{-2}$ before multiplication
by $\beta$. For fixed bounded marks this follows from ordered point
convergence. Beyond $M>2K$ the expected supremum of the tail is
$O(M^{\alpha-2})$ for both sample and limit. This proves the
joint assertion by truncation.

More explicitly, the endpoint minimum and the one-variable curvature
paths may be handled on deterministic compact intervals by replacing
each denominator $r_nY_{ij}+z_j$ by
$\max(r_nY_{ij}+z_j,\delta)$, and likewise in the limit. The same
truncation proof gives joint weak convergence in the continuous
function spaces on $[-K,K]$ for these paths, the score at zero
and the minima. Take all integer $K$ and $\delta=1/m$, $m\ge1$,
in a countable product. Finite collections converge by the same proof,
and coordinate tightness gives product tightness. The uniform errors
in (11) on the corresponding admissible boxes converge to zero in
probability and may be included. The critical case only needs the
score and errors for deterministic boxes, recording infeasibility
as a failure with probability tending to zero.

Consequently one can use a Skorokhod representation of these
quantities, retaining each sample's associated objective by sampling
conditionally on its represented statistics. Almost surely on this
coupling, on every compact box strictly inside the limiting domain
and containing zero, (11) and the score at zero give uniform convergence
of the Hessians, gradients and contrasts to those of
$$
 \mathcal L(z,u)= F_L(z_L)+F_R(z_R)+Wu-Ju^2/2,                \tag{12}
$$
with the last two terms absent when there is no independent shape.
Indeed choose $K$ large and $\delta$ below the positive distance
to either pole on the box. Then the clipped paths equal the actual
ones there eventually. Integrate on segments from zero twice.
This argument also allows restriction to $z_L=z_R$, with the
diagonal coordinate's score the sum of the two scores.

### 5. The global maximizer

For fractional edges the compensations defining $D_j$ exist since
$\int_0^1 y^{-1}\rho(dy)$ and $\int_1^\infty y^{-2}\rho(dy)$
are finite. The series in (3), (4) and the derivative of (4)
converge uniformly on compact subintervals above the first pole
by local finiteness and the summable inverse-square tail. Each
score is strictly decreasing, tends to plus infinity at its first
pole, and tends to minus infinity as $z\to\infty$. For the last
claim, $\sum_{y>1}1/y$ diverges almost surely, since its compensated
partial sums converge by the square-integrable martingale theorem
and its compensator diverges. Now apply monotone convergence to
the subtractions in (4). The sum of the scores on the common
domain has the same properties. Thus the separate zeros, or the
common zero, are finite, strictly feasible and unique. For the
critical case the assertion follows directly from the quadratics.
The independent optimum is $u=W/J$.

On the coupling choose a bounded closed box in the retained
coordinates with zero and the limiting optimizer in its interior,
lying strictly within the limiting domain. Such a box can be
chosen with rational endpoints since the constraints are coordinate
lower bounds after any restriction. By strict uniqueness the boundary
of the box has a strictly smaller maximum value than its interior
optimum. Uniform convergence in step 4 puts a sample maximum on
that box in its interior eventually, and every such maximizer tends
to the optimizer of (12). For large $n$ the box maps inside the
fixed neighborhood of step 2. On the event of (8) and global
consistency in that neighborhood this stationary point must be
the unique global fit. These events still have probability tending
to one on the coupling. This proves the asserted joint limit,
including (6), with no assumption of rate tightness for the
global optimizer. Finally (1) and $\sqrt n/r_n\to0$ give exactly
the reported-coordinate limits.

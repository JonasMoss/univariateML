# Moving through the FKML critical and contact lines

A triangular-array extension of the [pointwise results](asymptotics.md)
and [contact analysis](contact.md) for [#114](https://github.com/JonasMoss/univariateML/issues/114).
This is a written argument for the **all-free global MLE**. Each row is
iid. Location and scale are arbitrary by equivariance. Take the true scale
as unit and measure each endpoint error positive outwards. Use the
[one-sided endpoint convention](theory.md) throughout.

## Two choices per side

For each true shape $t=t_n$ (left $a_n$, right $b_n$), independently
choose one of these windows. All drift constants are finite.

| Window | Assumption | Multiplier for physical endpoint error | Limit |
|---|---|---|---|
| Critical | $(t-1/2)\log n\to c$ | $t\sqrt{n\log n}$ | $N(0,1/K(c))$ |
| Contact | $(1-t)\log n\to d\ge0$ | $n$ | $-(1+e^d)E$ |

Here $K(c)=\int_0^1 e^{2cv}dv=\operatorname{expm1}(2c)/(2c)$ with
$K(0)=1$, and $E$ has mean-one exponential law. Divide physical
errors by the true scale before using the table. In either coordinate
the shape in the multiplier is the **true** one. The two endpoint
limits are independent. In the critical window the asymptotic standard deviation
relative to the critical center changes by $1/\sqrt{K(c)}$.
At $c=-1,0,1$ the factors are about $1.521,1,0.560$.

There is a second, narrower transition for **shape constraints**.
On each contact side suppose also $\sqrt n(1-t)\to q\in[0,\infty]$
(or pass to a subsequence). A positive $d$ forces $q=\infty$.
At $d=0$ any $q$ is possible. For example $1-t=1/\log^2 n$,
$1/\sqrt n$ and zero give the same endpoint law and three different
shape constraints.

Write $I$ for the two-shape Fisher information at the limiting truth
with both physical endpoints fixed. Let $Z\sim N(0,I)$ and
$V=\arg\max_v (Z^Tv-v^TIv/2)$ subject to $v_j\le q_j$ for each
finite upper bound. Then $\sqrt n(\hat\theta-\theta_n)\Rightarrow V$
for the shape pair $\theta=(a,b)$. This block is independent of the
endpoint limits. With $G_j$ independent standard normals giving the
critical endpoint limits $G_j/\sqrt{K(c_j)}$, the joint limit of
twice the total log likelihood gain over truth is

$$
 2 Z^T V - V^T I V + \sum_{\rm critical} G_j^2 +
 2\sum_{\rm contact} E_j .
$$

In particular a finite **nonzero** $q$ needs the translated constraint
in the gain formula. At two critical sides the gain still has a
$\chi^2_4$ limit. A mixed critical/contact pair with $d>0$ has a
$\chi^2_5$ limit. These are pointwise statements along the specified
sequences. They do not supply a uniform finite-sample calibration.

## Sample extremes

For either side let $p$ be its uniform tail probability. In scale units
the inward distance is
$x=p^t/t-T_r(1-p)$ with $r$ the opposite shape. Uniformly over the
square, $p\le -T_r(1-p)\le p/(1-p)$ by integrating
$u^{r-1}$ from $1-p$ to one. The joint survival of the two scaled
uniform spacings at $s,v\ge0$ is $[1-(s+v)/n]_+^n\to e^{-s-v}$.
Thus at a contact-window side the minimum distance $m$ satisfies

$$
 nm = n^{1-t}(np_{\min})^t/t+np_{\min}+o_p(1)
 \Rightarrow (1+e^d)E.
$$

At a critical side $t\sqrt{n\log n}\,m\to\infty$ in probability.
The contact formula actually permits any opposite shape in the square
for **sample** gaps. The fitted-endpoint proof below uses the two
window assumptions.

## Coordinates and preliminary localization

Translate the true span to $[0,W]$, $W=1/a_n+1/b_n$. For trial shapes
$\theta'$ let $f$ be their density on that same span, with scale
$k=W/(1/a'+1/b')$. Write $g=\log f$. For trial outward shifts $h_L,h_R$
set $\gamma=W/(W+h_L+h_R)$ and $u_j=\gamma h_j$. The exact log density is

$$
 \log\gamma+g\big(x+u_L(1-x/W)-u_R x/W\big),\quad
 \gamma=1-(u_L+u_R)/W.
$$

For fixed positive trial shapes it is concave in $u$ on the convex
feasible set by the [spatial second derivative](peaks.md). This
includes supported contact values by continuity. The use of $u$
allows a global tangent bound for every nearby shape pair.

First, all fits matching truth are within $O_p(\sqrt{\log n/n})$
of the row truth in the full parameter vector. Here are details to
make the uniformity in the row explicit.

* The compact confinement in [theory.md](theory.md) holds in probability
  with common constants. True supports and densities are uniformly
  bounded, the empirical CDF error tends to zero by the uniform
  representation, and true log densities have a common integrable
  squared log envelope in probability coordinates. Their means converge
  by dominated convergence. For separation outside a fixed neighborhood,
  use the finite cover there at the limiting truth. The truncated
  log suprema on each ball are bounded upper semicontinuous. Weak
  convergence gives the required upper bound on their row means,
  and bounded variances give the row LLN.
* Locally the squared Hellinger distance $\int(\sqrt f-\sqrt f_0)^2$
  dominates squared parameter distance. Indeed four fixed interior
  CDF evaluations have nonsingular Jacobian at the limit for a
  suitable choice of points. Otherwise a nonzero quantile velocity
  vanishes identically. Differentiation gives the linear combination
  of the two powers and their log multiples in
  [the rank argument](asymptotics.md). At zero, division by $p^{a-1}$
  first eliminates the left log coefficient, also when $a=1$.
  Reflection eliminates the other. The scale and location velocities
  then vanish. Interior CDF derivatives are continuous, so the inverse
  bound is uniform locally. Each CDF difference is bounded by twice
  the Hellinger distance.
* Cover this neighborhood by a polynomial number of balls of radius
  $\epsilon=n^{-10}$. The density supremum on each adds at most
  $O(\sqrt\epsilon)$ mass to its center. Use the bounded density on
  strips of width $C\sqrt\epsilon$ about both endpoints. Elsewhere
  the first derivative is $O(1/\sqrt\epsilon)$ on the common support
  by the bounds below, and all densities vanish outside the strips
  and support. By Cauchy–Schwarz the affinity with the square root
  envelope increases by $O(\epsilon^{1/4})=o(1/n)$. The probability
  any member beats or ties truth is bounded by this envelope affinity
  to power $n$, by Markov on the square root likelihood ratio.
  Outside $M\sqrt{\log n/n}$ the polynomial union bound tends to
  zero for large fixed $M$. The chart changes are uniformly smooth.

## Derivative bounds

Use reflected notation at a right endpoint. Throughout the local
neighborhood $t',r'\in[.4,1]$. At fixed span,
$x=k[p^{t'}/t'-T_{r'}(1-p)]\asymp p^{t'}$ near zero. In $s=\log p$,
$\partial_s\log x$ is bounded above and bounded away from zero.
All partial derivatives of $\log x$ and $g=-\log(kD)$ through order
three in $s$ and shapes grow at most polynomially in $1+|s|$.
This follows by factoring $p^{t'}$ from $x$ and $p^{t'-1}$ from $D$,
leaving smooth bounded coefficients and $p^{1-t'}$ with denominators
bounded away from zero. Pure $s$ derivatives are bounded. Implicit
differentiation gives a log-polynomial envelope for shape derivatives
of $g$ at fixed $x$ and for mixed derivatives with $x\partial_x$.
In particular $|g'|\le C/x$, $|g''|\le C/x^2$. Near contact the
exact formula with $w=p^{t'-1}/D$ gives the sharper bounds

$$
 g'=k^{-1}[(1-t')w^2p^{-t'}-(1-r')(1-w)^2(1-p)^{-r'}],
 \qquad |g'|\le C(1+(1-t')/x),\quad
 |g''|\le C(1+(1-t')/x^2).
$$

The second follows by differentiating and using $dp/dx=1/(kD)$.
At critical sides the uniform [power expansion](asymptotics.md)
applies with $g'=\beta/x+O(x^{-1+\eta})$ and
$g''=-\beta/x^2+O(x^{-2+\eta})$, $\beta=1/t'-1$, for a common
$\eta>0$. Only that side's shape has to stay away from one.

## The two local experiments

At fixed endpoints, shape scores have mean zero and covariance tending
to $I$, with expected Hessian equal to negative information. Differentiate
the unit integral on the fixed span using the preceding bounds, one-sided
at one. The shape score has full rank since a zero score implies zero
CDF velocity and the preceding rank argument applies. The shape Hessian
LLN is uniform on the preliminary neighborhood by its log envelope
and the third derivative bound. Thus with $v=\sqrt n(\theta'-\theta_n)$
the total gain there at $u=0$ is

$$
 v^T Z_n- v^T(I+o_p(1))v/2,\qquad Z_n\Rightarrow N(0,I).
$$

### Critical sides

Write $R=\sqrt{n\log n}$ and $z=tRu$ on this side. At truth the
single $u$ score in inward coordinates is
$J=(1-x/W)g'(x)-1/W$. It has mean zero by the vanishing boundary
density. The score is bounded at the other end due to the factor
$1-x/W$. Replace $J/t$ by its centered local pole
$(1/t-1)/(tx)$ cut off at $x\ge1/R$ and a fixed small upper limit.
After summing and dividing by $R$ the difference vanishes in probability.
Indeed the remainder has uniformly bounded second moment by the positive
$\eta$, and for $\alpha=1/t$ the omitted bottom strip has hit
probability and normalized expected absolute pole sum $O(nR^{-\alpha})
=O(1/\log n)$.

The limiting variance comes from integrating in probability coordinates.
At truth $x=p^t/t+O(p)$ and the lower cutoff has
$-\log p_{\rm cut}/\log n\to1$. The relative error in replacing
$x$ by $p^t/t$ is $O(p^{1-t})$, integrable against the squared pole
uniformly after restricting to a sufficiently small neighborhood of
$1/2$. Hence for fixed small $p_0$,

$$
 \frac{(1/t-1)^2}{\log n}
 \int_{p_{\rm cut}}^{p_0}p^{-2t}dp
 \longrightarrow \int_0^1 e^{2cv}dv
$$

by $p=n^{-v}$. The portion $[1/R,C/R]$ in distance contributes
$o(1)$ for each fixed $C$, giving Lindeberg. Let $B_n$ denote the
normalized score. Then $B_n\Rightarrow N(0,K(c))$.

The negative second derivative in $z$ tends to the same $K(c)$,
uniformly on bounded critical shifts with contact shifts zero, and
throughout the preliminary shape neighborhood. The leading pole now
has coefficient $\beta$ in place of $\beta^2$, both tending to one.
The variance of the truncated normalized sum of inverse squares is
$O(nR^{-\alpha})$ by the fourth moment integral. The smallest $Rx$
diverges in probability so bounded critical shifts change distances
by a vanishing relative amount. A shift from the opposite side acts
proportionally to $x$. The remainder is negligible by the integrable
power improvement. Cross endpoint Hessian terms cost at most $C/x$
at a critical edge and hence vanish after division by $R^2$ when
both sides are critical. The critical score at zero shifts changes
by $O_p(n\|\theta'-\theta_n\|/R)$ in normalized units because the
mixed shape derivative is bounded by a log polynomial times $1/x$
there and by a log polynomial at the other end. This change is $O_p(\|v\|/\sqrt{\log n})$, hence
$O_p(1)$ on the preliminary neighborhood and $o_p(1)$ for bounded $v$.

### Contact sides

Set $z=nu$, $A_n=nm$ and $\kappa=1/(1+e^d)$. The normalized
$u$ score at truth converges in probability to **$-\kappa$**.
Truncate to $x\ge1/n$. Its expectation is exactly
$-(1-1/(nW))f(1/n)$ by integrating $[(1-x/W)f(x)]'$.
At $x=1/n$ we have $p\asymp1/n$ since $(1-t)\log n$ is bounded,
so $D\to 1+e^d$. The truncated average has variance
$O(1/n+(1-t)^2)$ by the sharper derivative bound. The discarded
observations number $O_p(1)$ and $1/(nm)=O_p(1)$, so their average
contribution is $o_p(1)$. For $t<1$ the **untruncated expectation**
is zero. Replacing the average by that expectation would give the
wrong drift.

This score convergence holds uniformly in the preliminary shapes,
bounded critical shifts and bounded contact shifts with every
$A_n+z\ge\delta>0$. At zero shifts the shape perturbation costs at
most $O_p(\sqrt{\log n/n}\log^k n)=o_p(1)$ for some fixed $k$.
Indeed the empirical average of $1/x$ is $O_p(\log n)$ by truncation
at $1/(n\log n)$ and the maximum absolute log distance is
$O_p(\log n)$. Along the segment from zero to the shifts, contact
distances are comparable to their original values with tight factors
since the change on their own side is $O(1/n)$ and opposite shifts
act proportionally. In particular the true minimum transforms to
$\gamma m+u$. For critical distances the relative change vanishes.
The own-edge Hessian bound and $\sum x_i^{-2}=O_p(n^2)$ (truncate
at $\epsilon/n$ then let $\epsilon\downarrow0$) give an average
score change $O_p(1/n+1-t')$. Other shifts cost at most their size
times a log-polynomial empirical average of $1+1/x$ by the vanishing
opposite velocity. At the opposite end the own velocity vanishes
linearly, so the own second derivative there is bounded. This also
proves convergence of the contact gradient at zero contact shifts
with bounded critical shifts, by first restricting $A_n$ away from zero.

### Joint limit and global optimization

The critical poles on distinct sides have disjoint supports and bounded
first moments. Covariances with fixed-span scores before normalization
are bounded by the log envelopes. The joint CLT gives independent
critical and shape blocks. Contact gap survival events exclude two
(or one) tail strips of probability $O(1/n)$. Conditioning on avoidance
leaves iid observations with the same CLT, since deleting the strips
costs $O(\log^k n/\sqrt n)$ in normalized first moments and vanishing
second moments, and the critical poles are absent there. This proves
joint independence of the limiting exponential variables and Gaussian
blocks.

For clarity, the following tangent argument localizes the actual
global optimizer. Write $z_D$ for all critical coordinates and $z_C$
for all contact coordinates. Hold the trial shapes fixed. At points
$(w,0)$ with $\|w\|\le M$ the endpoint gain over zero shifts and its
gradient are uniformly
$$
 B_n'{}^T w-w^T K w/2+o_p(1),\qquad
 (B_n'-Kw,-\kappa)+o_p(1),
$$
where $K$ is diagonal and $B_n'$ is the normalized critical score at
the trial shapes, uniformly tight. All these points are feasible with
probability tending to one. Every feasible fit in the preliminary
neighborhood has $z_{C,j}\ge-\gamma A_{n,j}$ with $\gamma=1+o_p(1)$.
Apply the concave tangent at $w=z_D$ clipped **radially** to radius $M$.
Outside the ball its radial slope is at most
$\|B_n'\|-M\lambda_{\min}(K)+o_p(1)$, strictly negative with arbitrarily
high probability by choosing $M$ large. The contact tangent costs at
least a positive constant times the sum of positive contact shifts,
up to a tight additive term. Omit empty blocks. Thus the endpoint
gain is uniformly bounded above in probability. The shape quadratic
first forces $v=O_p(1)$ for competitive fits. Its maximum is tight,
so the same tangent forces all scaled shifts tight.

On bounded sets $B_n'=B_n+o_p(1)$. The tangent at $(z_D,0)$ now gives
the upper bound on total gain
$$
 v^TZ_n-v^TIv/2 + B_n^T z_D-z_D^TK z_D/2-\kappa^T z_C+o_p(1).
$$
Integration of the contact gradient gives equality up to $o_p(1)$
at fixed positive scaled clearance. Use the maximizing shape vector
of the row quadratic with bounds $v_j\le\sqrt n(1-t_j)$, the critical
optimum $K^{-1}B_n$, and $z_{C,j}=-A_{n,j}+\delta$. These tight trials
are feasible with high probability since $\gamma A_n+z_C=\delta+o_p(1)$ on contact sides. Let $\delta\downarrow0$. The
positive definite quadratic loss and strictly negative contact slopes
force every global maximizer to have the asserted limits. The row
quadratic optimizers converge by strict concavity, tightness and
coordinatewise convergence of the upper bounds. Finally $u=\gamma h$
with $\gamma\to1$ transfers the result to physical endpoints.

## Scope

The proof uses a positive shape neighborhood on both sides and free
location and scale. One critical and one contact window are allowed,
including exact lines. It does not cover arbitrary holds, drift with
unbounded log-scaled offsets, a fixed fractional opposite side, or exact
selection probabilities inferred solely from a projected limit.

## Checks and proof status

Run `python3 -B dev/research/fkml/transition_check.py` from the root.
It integrates the exact score from the quantile derivative, using
$-\log p$ on the singular side. It independently compares the contact
integral to its boundary flux. The table shows the critical truncated
second moment divided by $t^2\log n$ and the contact truncated first
moment with opposite shape $1/2$. The script also checks opposite
shape one. Sample sizes here index quadrature cutoffs.

| Window | Drift | log n = 16 | log n = 64 | log n = 256 | log n = 512 | Limit |
|---|---:|---:|---:|---:|---:|---:|
| Critical | −1 | .4450 | .4323 | .4326 | .4326 | .4323 |
| Critical | 0 | .9698 | 1.0141 | 1.0089 | 1.0058 | 1 |
| Critical | 1 | 2.1657 | 3.1105 | 3.2173 | 3.2163 | 3.1945 |
| Contact | 0 | −.5000 | −.5000 | −.5000 | −.5000 | −.5000 |
| Contact | 1 | −.2518 | −.2648 | −.2679 | −.2684 | −.2689 |
| Contact | 2 | −.0898 | −.1121 | −.1175 | −.1183 | −.1192 |

At log n = 256 the drift-two contact value is still about 1.47%
from its limit. Even at log n = 512 the numerical comparison only
tests two specific moments, with no finite-sample MLE guarantee.

The [Mathlib module](../../lean/Asymptotics/Families/FKMLWindows.lean)
proves the joint uniform survival limit from independence, the opposite
tail inequality including shape zero, and the fixed and moving gap
limits conditional on a converging scaled uniform spacing. The
[Gaussian module](../../lean/UnivariateML/Family/FKMLGaussian.lean)
verifies the positive-weight quadratic optimization. The transfer
to coupled random spacings, localization, likelihood process limits
and global MLE convergence above remain written arguments.

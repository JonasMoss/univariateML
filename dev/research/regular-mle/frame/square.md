# One square-root inequality for local likelihood

For a finite-dimensional ordinary fit, write $q_h$ for the density at
increment $h$, $p=q_0$ and $c_h=2(\sqrt{q_h}-\sqrt p)$. A useful check
on a small ball is
$$
 \boxed{|c_h(x)-c_k(x)|^2
 \le B(x)^2(\|h\|+\|k\|)\|h-k\|,\qquad B\in L^2(\mu).} \tag{SM}
$$
Use one $\mu$-full set for **all** pairs. Setting $k=0$ gives the
radial bound. On a ball of radius $r$, a mesh of size $r\epsilon^2$
controls the roots to order $r\epsilon$. This gives the empirical
process bound in any fixed finite dimension. There is no VC,
definability or likelihood Hessian assumption.

## Open chart in Lean

[SquareModulus](../../../lean/Asymptotics/Intrinsic/SquareModulus.lean)
has two entry points. Use a finite-dimensional real normed parameter
space, IID data of law $p\,d\mu$, a family of specified measurable
nonnegative densities of integral one, and the Borel structure on
separable $L^2(\mu)$. Assume the chart lies in the family on a ball
about zero, (SM) holds, and for almost every $x$ the section $c_h(x)$
is differentiable **at zero** with derivative $A_x$. Require
$A_x v=0$ almost everywhere to imply $v=0$. Keep the ordinary
[fit comparison](README.md) with vanishing **total** log gap.

* **SquareModulus.parameterLimit** takes a measurable chart increment
  consistent for zero in probability. It gives
  $\sqrt n\,\hat h\Rightarrow B_0^{-1}Z$.
* **SquareModulus.gaussian** takes Hellinger consistency of the fitted
  law, measurable scaled chords, and coverage of a Hellinger neighborhood
  by each small chart ball, using the specified density versions. It gives
  $\sqrt n\,c(\hat q)\Rightarrow JZ$.

Both construct the derivative into $L^2(\mu)$ as $A=JB_0$, with $B_0$
a linear isomorphism to Euclidean space, $J$ an isometry into $L^2$
and $Z$ standard normal. In coordinates $I=A^*A=B_0^*B_0$.
The existing VC theorems use the same proof after the sample covering
step. For (SM) the residuals on a Hellinger ball are indexed by the
local parameter and the projection coefficients. Both are of order
the ball radius. Covering the product by a mesh of relative size
$16^{-j}$ gives relative sample error of order $4^{-j}$ and log
cardinality $O(j+1)$. The coefficients need no modulus of their own.

For an explicit information matrix use
[SquareModulus.efficient](../../../lean/Asymptotics/Intrinsic/Efficiency.lean)
with the Gram identity. See the [axiom check](CheckSquare.lean),
[output](square-axioms.txt), [GED density check](Power.lean) and
[full location pilot](GedEfficiency.lean).
The cone, likelihood gain and observation-dependent sets below are paper
results. The Lean conclusions above do not include those extensions.

## A version with an observation-dependent radius

Here is a common argument for (SM) and the [quantile theorem](quantiles.md).
Use a local domain $C\cap\{\|h\|\le b\}$ where $C$ is a closed convex
cone spanning the free Euclidean coordinates. Write $Q_h=q_h\,d\mu$,
$P=Q_0$, $S=\{p>0\}$, and on $S$ put
$$
 a_h=2(\sqrt{q_h/p}-1),\qquad \ell_h=\log(q_h/p),\qquad
 L_n(h)=\sum_{i=1}^n\ell_h(X_i).
$$
Use $\log 0=-\infty$, $\log^+0=0$, jointly Borel finite density versions
on standard Borel data and completed probabilities or outer bounds.
Suppose the fit is measurable, consistent for zero in probability,
feasible with probability tending to one and compares to all local
trials up to $o_P(1)$ total loss. A consistent ordinary near-maximizer
has this comparison.

Choose measurable $G_r\subseteq S$ increasing as $r\downarrow0$,
with $P(G_r^c)=o(r^2)$. A radius $R(x)$ gives $G_r=\{R\ge r\}$ on
$S$. For all sufficiently small $r$ assume the following.

1. **At truth.** Almost surely $a_h=h^\top s+o_x(\|h\|)$ on the
   cone, with measurable $s$ and finite $I=Pss^\top\succ0$.
2. **On $G_r$.** For $\|h\|,\|k\|\le r$ in the cone,
   $|a_h-a_k|^2\le r W^2\|h-k\|$ with $PW^2<\infty$.
3. **On $S\setminus G_r$.** For the same trials,
   $\ell_h^+\le r^2 D$ with $PD<\infty$.
   Use nonnegative $W,D$ and common full sets in both bounds.
   Downward jumps to zero density are allowed here.
4. **Comparison paths.** For each nonzero $v$ in a countable dense
   subset of $C$ there are deterministic feasible $h_t=tv+o(t)$
   with $Q_{h_t}(G_{Mt}^c)=o(t^2)$ as $t\downarrow0$ for some
   $M>\|v\|$. This includes mass outside $S$. The other nearby
   competitors need no upper bound on their omitted mass.

Write $Z_n=n^{-1/2}\sum_i s(X_i)$ and let $V(z)$ maximize
$v^\top z-v^\top I v/2$ on $C$. Put $H(P,Q)=\|\sqrt p-\sqrt q\|_2$.
Then $Ps=0$, $Z_n\Rightarrow N(0,I)$ and
$$
\begin{aligned}
 \sqrt n\,\hat h &= V(Z_n)+o_P(1),\\
 \sqrt n\, c_{\hat h} &= \sqrt p\,s^\top V(Z_n)+o_P(1)
       \quad\text{in }L^2(\mu),\\
 2 L_n(\hat h) &= 4nH^2(P,Q_{\hat h})+o_P(1)
              =V(Z_n)^\top I V(Z_n)+o_P(1).
\end{aligned}
$$
Extend the displayed score times root by zero off $S$.
For an open chart $V(z)=I^{-1}z$.

**Two direct checks.** Under (SM) take $G_r=S$,
$W=\sqrt2 B/\sqrt p$ and $D=0$. At a two-sided differentiability
point off support the nonnegative root has a minimum at zero, so its
derivative vanishes. Domination by $B^2$ then gives $Q_h(S^c)=o(\|h\|^2)$.
On a cone check this separately, for instance by a nonnegative ambient
extension, or use the comparison paths directly. In the
[log-radius lemma](quantiles.md), the gradient bound $1/R$ gives
$|\ell_h|\le1$ on $G_r$. Hence one can use $W=\sqrt{2e}/R$ by the
mean value theorem and $D=K/R^2$ on the omitted set. The old uniform
trial mass bound gives the comparison paths. The present version only
needs a derivative at truth and allows a separate $W$ unrelated to $R$.

## Proof

**Truncation and drift.** Put $b_h=\mathbf1_{G_r}a_h$ at radius $r$
and $e_h=b_h-h^\top s$. Uniformly over the cone ball,
$$
 P\sup_h |e_h|^2=o(r^2),\qquad P b_h^2=h^\top I h+o(r^2).
$$
Indeed $G_r$ eventually contains almost every observation, the first
supremum divided by $r^2$ tends to zero pointwise and is dominated by
$(W+\|s\|)^2$. Continuity on the safe set gives countable suprema.
The second estimate follows by Cauchy–Schwarz. Normalization gives the
exact identity
$$
 P b_h=-\tfrac14 P b_h^2+P(G_r^c)-Q_h(G_r^c).                 \tag{1}
$$
Use $r=Mt$ on each comparison path and divide by $t$. This gives
$v^\top Ps=0$, hence $Ps=0$ by density and span. A path works for
every larger fixed $M'$ too. On $G_{Mt}\setminus G_{M't}$,
$q_{h_t}/p\le 2+C_M t^2 W^2$, whose integral there is $o(t^2)$.
Smaller radii only decrease omitted mass. In particular one may
check $G_{t\|v\|}$ for exact rays $h_t=tv$.

**Centered sums.** With $P_n$ the empirical law, uniformly in $n$,
$$
 E\sup_h |\sqrt n(P_n-P)e_h|=o(r).                          \tag{2}
$$
Symmetrize and condition on the observations. For signed sums divided
by $\sqrt n$, an increment has sub-Gaussian scale bounded by
$\sqrt{r\|h-k\|}\big\|W+\sqrt2\,\|s\|\big\|_{P_n,2}$, by the cosh bound.
Use nets of mesh $r4^{-j}$ in the cone ball. Links between nearest
centers at levels $j-1$ and $j$ have length at most $5r4^{-j}$ and
log count $O(1+j)$. The expected maxima on levels above $J$ sum to
at most $C r\sum_{j>J}2^{-j}\sqrt{1+j}$ after Jensen. For fixed $J$
the finite net maximum is $o(r)$ by the first estimate in the proof.
Let $J$ increase. Sample path continuity justifies the limiting nets.
This is the only empirical complexity argument.

**Rate.** On $r/2<\|h\|\le r$,
$$
 L_n(h)\le nP_n b_h + nr^2 P_n(D;G_r^c)
$$
by $\log z\le2(\sqrt z-1)$. For all $r\le b$ the last average is at
most $P_n(D;G_b^c)$, arbitrarily small with high probability for
small fixed $b$. By (1) the drift $nP b_h$ is at most $-c n r^2$
for a fixed $c>0$, even after discarding the nonpositive trial mass
term. The expected supremum of the centered sum is $O(\sqrt n\,r)$
by (2) and the score variance. On dyadic shells from $b$ down to
$M/\sqrt n$, Markov's inequality gives summed probability $O(1/M)$
of losing half the drift. Consistency and comparison to zero now give
$\sqrt n\,\hat h=O_P(1)$.

**Local comparison.** Take $r=M/\sqrt n$ with $M$ fixed. With
probability tending to one every observation is in $G_r$ and
$r\max_i W(X_i)=o_P(1)$ by square integrability. Thus the log
expansion $2\log(1+b_h/2)=b_h-b_h^2/4+O(|b_h|^3)$ applies uniformly.
By the first estimate, Markov and the LLN for $ss^\top$,
$nP_n b_h^2=nh^\top I h+o_P(1)$ uniformly. The summed cubic error
is $o_P(1)$. Combining (1) and (2), for $u=\sqrt n\,h$,
$$
 L_n(h)=u^\top Z_n-\tfrac12 u^\top Iu-nQ_h(G_r^c)+o_P(1).   \tag{3}
$$
The missing mass is a penalty. On any fixed finite net of comparison
directions in a smaller ball it tends to zero along the prescribed
paths with $t=n^{-1/2}$. The CLT gives tight $Z_n$, hence tight $V(Z_n)$.
Restrict to the event that the optimizer lies in the smaller ball
and the fit in the radius $M$ ball. Its probability can be made
arbitrarily high. On bounded score sets the quadratic is uniformly
Lipschitz there. Refine the finite net after taking the probability
limit. Comparison in (3) forces both the quadratic loss and
$nQ_{\hat h}(G_r^c)$ to be negligible on these events. The former
bounds $\lambda_{\min}(I)\|\sqrt n\,\hat h-V(Z_n)\|^2/2$ from below.
Scaling along the optimizer ray gives $V^\top Z_n=V^\top IV$.

On $G_r$ the first estimate gives the scaled chord expansion, uniformly.
On the complement the squared scaled chord norm is bounded by
$4n(P(G_r^c)+Q_{\hat h}(G_r^c))$, and the omitted score energy tends
to zero. Let $M$ grow to conclude. This proves the expansion at the
**fit** even if the whole chart fails quadratic mean differentiability.

### Two optional relaxations on paper

* In condition 2 any fixed $0<\alpha\le1$ works with
  $|a_h-a_k|\le W r^{1-\alpha}\|h-k\|^\alpha$. Use mesh
  $r2^{-j/\alpha}$ in (2). The score increments obey the same
  bound with $2^{1-\alpha}\|s\|$ in place of $W$. The log count
  is still linear in $j$ with a constant depending on $\alpha$.
  The half power is convenient at moving features.
* Instead of condition 3, an upper envelope $A_r\ge0$ for all
  $\mathbf1_{S\setminus G_r}\ell_h^+$, supported on $S\setminus G_r$
  with $P A_r^2=O(r^2)$, suffices. Then $P A_r=o(r^2)$ by
  Cauchy–Schwarz. In the rate proof the chance that $P_n A_r$
  exceeds any fixed small multiple of $r^2$ is $O(1/(nr^2))$ on
  all sufficiently small shells by Chebyshev. These probabilities
  sum to $O(1/M^2)$. On the root-$n$ window there are no omitted
  observations with high probability, exactly as before.

## Stress tests

**Infinite VC dimension with (SM).** Let $Y$ have positive mass at
zero and equal positive masses at $\pm1$, independently of $U$ uniform
on $[-1,1]$. Use the base probability as reference and, for
$0<|h|\le1/4$, put
$$
 q_h=(1+hY)(1+h^2\sin(U/h)),\qquad q_0=1.
$$
These are normalized and bounded away from zero. The score is $Y$.
All nonzero parameter derivatives are bounded by a constant, so the
roots are Lipschitz through zero and satisfy (SM). The derivatives
usually oscillate as $h\to0$. At $Y=0$, $U_i=2^{-i}$ for $1\le i\le d$,
threshold the root at one. Taking $1/h=2\pi(m+1/4)$ makes the sign of
the sine at $U_i$ positive exactly when bit $i-1$ of the nonnegative
integer $m$ is zero. Choose the low bits freely and add any large
multiple of $2^d$. This shatters every finite size in every neighborhood.

**Even exact rays can all fail.** With a fair sign $Y=\pm1$ and
one additional atom, put probability $m(h)$ on that atom and
$(1-m(h))(1+hY)/2$ on each sign, near zero. Let $m$ consist of
triangular peaks centered at $\pm t_j$, $t_j=2^{-j}$, $j\ge3$,
of height $t_j^2$ and half-width $t_j^2/4$, zero elsewhere.
The slopes are bounded by four, so on $S$ the positive roots
are Lipschitz. Take $G_r=S$, score $Y$ and $I=1$. Each nonzero ray
hits infinitely many peaks with omitted mass of quadratic order.
Moving $tv$ to the nearest point outside the open peaks costs
$O_v(t^2)$ and gives zero omitted mass. The theorem applies, while
the root on the extra atom has no derivative at zero. On a small
compact interval consistency follows from the uniform LLN on the
two signs and strict expected loss off zero.

If instead $m(h)=c h^2$ with $c>0$, the same on-support checks pass
and there are no such comparison paths. The exact interior solution
obeys $\sqrt n\,\hat h=Z_n/(1+2c)+o_P(1)$ by differentiating the
two-sign log likelihood plus $n\log(1-ch^2)$. The regular limit with
$I=1$ would be wrong. The [shifted Gamma contact example](quantiles.md)
separately shows why upward gains on the omitted set need control.

**An envelope through truth alone can lose the rate.** Take a fair
sign $Y$ and independent uniform $U$ on $[0,1]$, again using their
joint law as reference. On $[-1/4,1/4]$ set
$$
 q_h=(1+hY)(1+|h|^{3/2}g_h(U)).
$$
On each disjoint interval $[t_j,3t_j/2]$ let $n_j=t_j^{-3}$ and
partition the unit interval into $2n_j$ equal bins. In parameter
order visit all assignments of $n_j$ plus signs and $n_j$ minus signs
to the bins at distinct equally spaced interior nodes. Interpolate
linearly between nodes, using zero at the endpoints and outside the
intervals. Thus $|g_h|\le1$ and $\int g_h=0$. The densities are
normalized, positive and continuous in the parameter, with uniform
first-order expansion at zero, score $Y$ and bounded radial envelope.
An exact measurable maximizer exists by compactness and continuity.
It is consistent by strict identification at truth and a uniform LLN
(use bounded log densities and a finite cover by small expected
oscillations).

At $n=n_j$ the observations occupy at most $n_j$ bins. Some visited
assignment gives every observation a plus sign. That trial gains at
least $c n_j t_j^{3/2}$ from the second factor, at a cost at most
$O_P(\sqrt{n_j}t_j+n_jt_j^2)$ from the first, by the log expansion.
On $|h|\le M/\sqrt{n_j}$ the total gain is at most
$O_P(1)+O_M(n_j^{1/4})$. The best gain is at least a constant times
$n_j^{1/2}$ with high probability. Every exact maximizer
therefore escapes each fixed root-$n$ ball on this subsequence.
Pointwise smoothness at truth and a radial envelope alone allow
too many distinct fits.

## Application screen

The [row index](square-screen.csv) keeps the original masks, truth
strata and guards in [settings.csv](settings.csv). The counts index
written checks of **local (SM)**. Each row has one primary argument,
even when the proof also uses normalization or a smooth restriction.
FKML has a [separate inventory](quantile-masks.csv).

| Local argument | Open branches | Other rows | Total |
|---|---:|---:|---:|
| Piecewise Lipschitz roots | 282 | 4 | 286 |
| Norm on each latent fiber | 35 | 0 | 35 |
| Moving power edge | 17 | 31 | 48 |
| GED or SGED knot | 31 | 9 | 40 |
| Quantile tails | 13 | 0 | 13 |
| **Guarded pool** | **378** | **44** | **422** |

Of the 378 open branches across 84 families, 12 have a separate
boundary branch. The old dominated C1 screen was partial or blocked
on 72 of the 378. The other 44 rows comprise 32 globally unbounded
likelihoods, nine pure cone rows and three requiring discrete cell
recovery. The other 627 inventory rows remain unassessed here. In
particular (SM) does not subsume every [one-sided mass argument](upper-roots.md).
Use the existing [rank](../rank.md), [recovery](../recovery.md) and
[consistency](../windows.md) arguments under their own assumptions.
No new attainment, measurable selection, label recovery or exact
boundary selection follows. The row index is generated by
[square_audit.py](square_audit.py), which checks bookkeeping only.

### Passing the inequality through the chart

Write $\Delta=\|h-k\|$ and $R=\|h\|+\|k\|$. A common root slope
$B(x)$ in $L^2$ suffices since $\Delta^2\le R\Delta$. A locally
Lipschitz reparameterization fixing truth multiplies the right side
by at most the squared Lipschitz constant. A fixed invertible change of
observation variable multiplies the root and its envelope by the
square root Jacobian.

For raw roots $w_h$ with $0<\|w_0\|_2<\infty$, suppose
$|w_h-w_k|\le B\sqrt{R\Delta}$. Their norms stay bounded below
locally by the case $k=0$, and
$|\|w_h\|_2-\|w_k\|_2|\le\|B\|_2\sqrt{R\Delta}$.
Subtraction of the two normalized roots gives the same estimate
with envelope $C(B+|w_0|)$ since $|w_k|\le |w_0|+\|k\|B$.
For a marginal root $\|w_h(x,\cdot)\|_2$ the reverse triangle
inequality instead gives envelope $\|B(x,\cdot)\|_2$, square
integrable by Tonelli. This covers all M rows using the **joint**
majorants in the [application calculations](../applications.md).
Use common section versions for the fiber integrals. Positivity on
the fixed support and the joint derivative bounds justify
differentiation of these norms. Rank is checked after marginalization.

### Smooth pieces

Use the fixed-observation majorants of E, T, D, W and L in the
[earlier screen](screen.md), this time integrating between $h$ and
$k$. For instance, on fixed power edges every free shape derivative
adds at most logarithms to a strictly integrable power. This includes
ordinary beta at arbitrary positive shapes. At moving thin edges the
decaying exponential absorbs each inverse power. Laplace and the
bounded-slope J joins have matching heights, so the same bound holds
across the join. One can split a segment at a crossing or use the
fact that a continuous selection of finitely many uniformly Lipschitz
pieces on an interval has the same Lipschitz bound. Use the fixed-edge
calculations of P and B when the edge does not move.

### Moving powers

The [beta endpoint pilot](beta-power.md) checks the normalized
two-point bound for moving NSBeta and genbeta edges in Lean.

Near a feature at $m(h)$ with Lipschitz constant at most $K\ge1$,
put $d_h=|x-m(h)|$ and $d=d_0$. After subtracting a smooth common
height, suppose the remainder satisfies $|g_h|\le C d_h^a$ and its
parameter derivatives on the smooth pieces are bounded by
$C d_h^{a-1}$, $1/2<a<1$. Take a slightly smaller exponent to absorb
logarithms. Work locally and omit the single point $d=0$.

* If $d>2KR$, integrate the slope to get $C d^{a-1}\Delta$.
* Always $|g_h-g_k|\le C'\Delta^a$. If $d_h\le2K\Delta$, both
  distances are $O(\Delta)$. Otherwise the segment stays at least
  $K\Delta$ from the feature, and integration gives the claim.
  For $d\le2KR$ use
  $\Delta^{2a}\le \Delta R^{2a-1}\le C\Delta R d^{2a-2}$.

The squared envelope $C(1+d^{2a-2})$ is integrable near the feature.
For P and B the moving density power $b-1$ gives root exponent
$(b-1)/2$, requiring $b>2$ only at the moving edge. For GED and SGED
the exponent is the shape itself, with threshold $1/2$ for moving
knots. A fixed reported mean can still move the physical knot. For
a genuinely fixed knot the nuisance slopes suffice. Away from these
features use the tail bounds in [P, B and J](../applications.md).
For a translated pure power, [power_pair](../../../lean/Asymptotics/Intrinsic/PowerFeature.lean)
gives the explicit squared envelope $3|x|^{2a-2}$ for $1/2\le a\le1$.
The envelope loses integrability at equality. Necessity for that
power follows already from the [radial threshold](power.md).

### Quantiles

The [Q estimates](screen.md) also work between two arbitrary trials.
Near a finite moving power endpoint put $b=\lambda$ for Tukey,
$b=-\xi$ for GEV or GPD, or use the corresponding FKML side shape.
For $0<b<1/2$ the distance is comparable to $e^{-bt}$, where
$t$ is minus log of the small latent probability or exponential
variable. The root is $O(e^{-(1-b)t/2})$ and the score
$O((1+t^2)e^{bt})$. This gives the moving-power estimates above with
$1/2<a<\min(1,\inf (1-b)/(2b))$. Use the continuous zero version.

At $b_0\le0$ choose a sufficiently small interval $[l,L]$ about it.
On this tail,
$$
 1+|x|\le C(1+t)e^{\max(0,-l)t},\qquad
 |\nabla\sqrt{q_h}|^2\le
 C(1+t^4)e^{-(1-L-2\max(0,L))t}.
$$
For FKML these follow by integrating the side power and using
[the score estimates](quantiles.md) with the opposite side smooth
at this end. The decay exponent strictly exceeds $\max(0,-l)$ after
shrinking the interval, yielding a squared bound
$C(1+|x|)^{-1-\epsilon}$ at fixed observation. Any finite edges
appearing here have exponent above one, so the zero extension
preserves the segment bound. Reflect for the other FKML or Tukey
side. For the other GEV tail use the exponential in the latent
variable against polynomial growth. The GPD threshold is fixed.

**Fixed fast FKML sides.** For a fixed left endpoint $L_0$, put
$d=x-L_0$. Uniformly for the nearby left shape $a\in[l,1]$, $l>0$,
the expression $d=\sigma[u^a/a-T_b(1-u)]$ gives $d\asymp u^a$.
The fixed-endpoint estimate $\|W_h(u)\|\le Cu(1+|\log u|)$ in
[the quantile proof](quantiles.md), together with
$|Q''/Q'|\le C/u$ and $\|\nabla\log Q'\|\le C(1+|\log u|)$, bounds
the score by $C(1+|\log d|)$. The root is bounded, so this gives
a square-integrable common slope in physical coordinates. The
fixed contact itself can be omitted for all trials. Reflect at a
fixed right endpoint.

Thus (SM) works directly for the 13 Q rows and for **every FKML
slice in the quantile theorem**, including its fixed-endpoint
immersions. With neither, only left, only right or both sides fast,
the counts of qualifying ordinary masks are respectively 15, 1, 1
and 0 out of 15 per stratum. These are separate from the 422 rows.
The [rank, domain and fit restrictions](quantiles.md) still apply.
If the free coordinates meet a bound, use the cone argument on paper.

## Compression measurement

Against 22bbed24d, count nonblank, noncomment Lean lines with the
[repository counter](../lean_compression.py). Run
`python3 -B square_audit.py --check --counts` from this directory. The comparison also checks the text of the
[GED theorem statement](GedEfficiency.lean).

| Source | Change |
|---|---:|
| GED location pilot, 166 to 138 | −28 |
| GED power specialization including checks, 36 to 63 | +27 |
| Shared library including power estimates and umbrella import | +464 |
| Standalone axiom checks | +7 |
| **Overall** | **+470** |

The pilot proves consistency and the original inverse-information
limit for a fixed width and fixed exponent in $(1/2,1]$. It removes
the VC crossing proof and the separate continuity argument. The
production [two-piece proof](ged.md) stays in place. This is a saving
of one line across the two pilot files and a net cost overall. A
production migration needs a saving across a cluster, with all
required endpoints retained. Counting local applicability alone would
overstate the savings.

The [older audit](../lean_compression.py) separately compares several
files byte for byte to ea2a97166. Its StudentNuisance check already
fails in an untouched export of 22bbed24d, where the event version
of nuisance exclusion has been added. The comparison here uses
22bbed24d for all changed modules.

## Verification

Lean 4.36.0 with one thread. The following targets passed together
using the repository cloud helper from the project root.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Intrinsic.SquareModulus Asymptotics.Intrinsic.ParameterChart \
  Asymptotics.Intrinsic.Pointwise Asymptotics.Intrinsic.ChartGaussian \
  Asymptotics.Intrinsic.RegularChart Asymptotics.Intrinsic.Oscillation \
  Asymptotics.Intrinsic.PowerFeature Asymptotics.Intrinsic.Efficiency \
  Asymptotics.Families.Ged Asymptotics.Families.GedCuspCoordinates \
  Asymptotics.Intrinsic.ScoreChart
```

The full Asymptotics umbrella was not rebuilt. The separate research
checks were [Power.lean](Power.lean), [CheckSquare.lean](CheckSquare.lean),
[CheckEfficiency.lean](CheckEfficiency.lean) and
[GedEfficiency.lean](GedEfficiency.lean), using the
[pilot procedure](efficiency.md) with the pinned Mathlib cache for
Mathlib.MeasureTheory.Measure.SeparableMeasure. All 20 audited
declarations use only propext, Classical.choice and Quot.sound.
See the [power](power-axioms.txt), [Gaussian](square-axioms.txt),
[efficiency](efficiency-axioms.txt) and [GED](ged-efficiency-axioms.txt)
outputs.

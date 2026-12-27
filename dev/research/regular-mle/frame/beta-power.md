# Moving beta endpoints from two root kernels

[Lean proof](BetaPower.lean) · [axioms](beta-power-axioms.txt) ·
[all 20 masks](beta-power-masks.csv) · [source counts](beta_power_audit.py)

The regularity rule for these ordinary fits is simple. **Each moving
endpoint needs its own shape above two. A fixed endpoint needs only
positive shape.** The observations can be put in a fixed interval
once at the truth. In those coordinates the only nonsmooth terms
are positive powers of signed distances.

Lean proves [the two-point condition](square.md) for the normalized
kernels below, with all listed physical parameters allowed to vary
through continuously differentiable functions of the free coordinates
at zero. The observation changes, rank argument and application of
the statistical theorem to the physical models are given here on paper.
The existing production limit theorems have been left intact.

## Two moving endpoints

Use a fixed increasing affine transformation putting the true endpoints
strictly inside $[0,1]$. For NSBeta let $l,u$ be the transformed endpoints
and $a,b$ the two density shapes. A raw square root is
$$
 w(x)=(x-l)_+^{(a-1)/2}(u-x)_+^{(b-1)/2}.
$$
Take $0<l_0<u_0<1$, $a_0,b_0>2$. The endpoints stay inside the interval
and remain ordered near truth. Translation and rescaling of the
ordinary beta density give this formula up to a positive constant
independent of $x$. Lean's **nsbeta_regular** proves the bound for
$q=w^2/\int_0^1 w^2$ with moving endpoints and moving shapes.

## One moving endpoint

Write $S,p,a,b$ for genbeta scale, shape3, shape1 and shape2. Only
$S_0,p_0,a_0>0$ and $b_0>2$ are needed. Fix $L>S_0$ and change
observations by
$$
 X=L x^d,\qquad d>\max\{1/p_0,\ 3/(p_0a_0)\}.
$$
Both $L$ and $d$ are **constant across trials**. The original density
is proportional to $X^{pa-1}(1-(X/S)^p)^{b-1}$ for $0<X<S$.
Multiplying by the Jacobian $Ld x^{d-1}$ and taking square roots
gives, up to a trial-dependent constant,
$$
 w(x)=x^q(c-x^P)_+^B,\quad
 P=dp,\quad q=(dpa-1)/2,\quad c=(S/L)^p,\quad B=(b-1)/2.
$$
Near truth $P,q>1$, $0<c<1$ and $B>1/2$. The power change removes
any singular slope at the fixed end, even when $a_0$ is very small.
The observation is in $[0,1]$ under every local trial. Lean's
**genbeta_regular** constructs such a $d$ and proves the bound for
the normalized density. In this expression $z_0=c_0^{1/P_0}$
is the true edge in observation coordinates.

A single moving NSBeta edge gives exactly this experiment with $p=1$.

* For fixed lower endpoint $l$, put $X=Y-l$ and $S=u-l$.
  The shapes remain in their original order.
* For fixed upper endpoint $u$, put $X=u-Y$ and $S=u-l$.
  Interchange the shapes. The original lower shape is now $b$.

These are maps from data using only **held** endpoints. Standardizing
each observation by a moving endpoint would change the likelihood
comparison. With the fixed maps the Jacobian cancels from log gains.
For an unrestricted fit only the local chart needs the change of
variables. Consistency brings the fit into that chart with probability
tending to one. Retain the original global comparison.

## The common bound

Write $R=\|h\|+\|k\|$, $\Delta=\|h-k\|$ for chart increments. Suppose
a signed feature $g_h(x)\le1$ is uniformly Lipschitz in $h$ and
$|g_0(x)|\ge m|x-z|$ for a fixed $m>0$. For a locally Lipschitz root
exponent $B_h$ with $B_0>1/2$, choose
$1/2<\alpha<\min(1,B_0)$. Shrink the ball so $B_h/\alpha\ge1$.

1. Apply the [translated power estimate](power.md) with observation
   $g_0(x)$ and shifts $g_0(x)-g_h(x)$ and $g_0(x)-g_k(x)$. If $K$
   bounds the parameter Lipschitz constant, then
   $$
     |(g_h)_+^\alpha-(g_k)_+^\alpha|^2
       \le 3 K^2 m^{2\alpha-2}|x-z|^{2\alpha-2}R\Delta .
   $$
   The squared envelope is integrable. Omit only the true feature
   point, simultaneously for every trial. This is **Bound.edge**.
2. For $x,y\in[0,1]$ and $s,t\ge1$,
   $|x^s-y^t|\le s|x-y|+|s-t|$. Use the slope in $x$ and
   $x^s|\log x|\le1$ with the continuous value at zero. Apply this
   to the inner power raised again to $B_h/\alpha$. Products of
   bounded factors obey the same type of estimate by subtraction
   and $(u+v)^2\le2u^2+2v^2$.
3. The two affine features have $m=1$. For the generalized beta edge,
   $|z^P-x^P|\ge z^{P-1}|z-x|$ for $P\ge1$, $z>0$ and $x\ge0$.
   Indeed $x^P$ is at most $xz^{P-1}$ below $z$ and at least that
   above $z$. Apply this at truth. The exponent bound in step 2
   gives the needed Lipschitz control of $c-x^P$ and of $x^q$.
4. Write $N_h=\|w_h\|_2$. The squared bound
   $|w_h-w_k|^2\le W R\Delta$ gives
   $|N_h-N_k|^2\le \|W\|_1 R\Delta$. Since $N_0>0$, a smaller ball
   has $N_h\ge m'>0$. The reciprocal obeys the same bound with
   factor $(m')^{-4}$. Apply the product rule to $w_h/N_h$.
   This is **Bound.normalize**. The proof does not compute any beta
   constants or their derivatives.

## Rank and the ordinary limit

At fixed observations away from the true endpoints the raw roots are
differentiable at truth, vanishing locally outside the support. The
case $k=0$ of the bound dominates their difference quotients in
$L^2$, hence gives the derivative into $L^2$ by dominated convergence
along any sequence. The norm is differentiable at a nonzero vector,
so this also supplies pointwise differentiability of the normalized
roots. A null direction of the normalized derivative is exactly a
direction in which the raw log-root derivative is constant in $x$
on the open support. Almost-everywhere equality there implies equality
by continuity.

For two moving edges, the poles at $l,u$ force both endpoint velocities
to vanish. The logarithms at each end then force both shape velocities
to vanish.

For one moving edge let the velocities of $(q,c,P,B)$ be $(Q,C,H,D)$.
The expression required to be constant is
$$
  Q\log x+D\log(c-x^P)+B\frac{C-Hx^P\log x}{c-x^P},
  \qquad 0<x<z=c^{1/P}.
$$
At zero $Q=0$. Multiplication by $c-x^P$ and passage to $z$ force
$C=H z^P\log z$. Thus the quotient is bounded there and $D=0$.
The constant is $BC/c$ by the limit at zero. Subtraction gives
$H\log x=C/c$ throughout the interior, so $H=C=0$. The coordinate
map is nonsingular since one recovers $p=P/d$, $a=(2q+1)/P$,
$S=Lc^{1/p}$ and $b=2B+1$. The same rank check applies after any
selection of free physical coordinates, or any smooth immersion.

Thus the [open-chart theorem](square.md) gives the inverse-information
limit for an IID, measurable, consistent feasible fit with vanishing
total likelihood gap under the stated guards. For normalized
$q_h$, the information in the chosen free coordinates is the Gram
matrix of $2D\sqrt q$. A fixed observation change preserves this
matrix by change of variables. These arguments verify local hypotheses
only. For the production theorems retain the sample transformation,
the extended log objective, measurability, consistency, attainment and
reporting arguments. In particular [GenBetaJointRegularGlobal](../../../lean/Asymptotics/Families/GenBetaJointRegularGlobal.lean)
and [NSBetaBothGlobal](../../../lean/Asymptotics/Families/NSBetaBothGlobal.lean)
give more than a conditional local limit.

**Sharpness.** Keep other physical parameters fixed and move one
endpoint inward by $t$. For its shape $b<2$ the removed probability
is asymptotic to a positive constant times $t^b$, which rules out
even the radial bound. At $b=2$ the pointwise doubled-root derivative
has squared magnitude asymptotic to a positive constant divided by
distance to the edge. It cannot have an integrable squared envelope.
Conversely no threshold at two is needed for a held endpoint.

## Ordinary fits in the table

These are the [moving beta rows](beta-power-masks.csv) of the
[original screen](square-screen.csv). All counts are local at the
indicated truths. No row is counted twice.

| Setting | Open | Globally unbounded | Shape guard |
|---|---:|---:|---|
| Genbeta, moving scale | 4 | 4 | shape2 above two |
| NSBeta, moving maximum only | 2 | 2 | shape2 above two |
| NSBeta, moving minimum only | 2 | 2 | shape1 above two |
| NSBeta, both endpoints moving | 1 | 3 | both above two |
| **Total** | **9** | **11** | |

In these masks a free shape at a moving edge can be chosen below one
somewhere in the unrestricted model. The density then diverges as that
endpoint approaches the corresponding sample extreme from outside.
The other observations stay in the interior for a distinct sample.
For example, the all-free NSBeta maximum likelihood is unbounded even
if the two true shapes exceed two. The local theorem does not repair
this. The nine ordinary open rows hold the moving-edge shapes fixed.

## What would a migration save?

The [audit](beta_power_audit.py) counts nonblank, noncomment Lean
lines and checks the source markers of downstream uses. It measures
the blocks whose role a replacement would have to examine, not dead
code. The starting library is 3976568bc. The statistical entry point
already exists there. The pilot is a research file, with no edits
to production family modules.

| Existing proof block examined | Lines |
|---|---:|
| NSBetaJointScore, score derivative and cross means | 183 |
| NSBetaJointLocal, clipping through mean Hessian | 534 |
| NSBetaJointLimit, clearance, upper bound and local limit step | 139 |
| GenBetaMovingLimit, local agreement and limit step | 44 |
| **Screened lines** | **900** |

The asymmetry matters. The [single-edge NSBeta theorem](../../../lean/Asymptotics/Families/NSBetaJointRegular.lean)
already uses the genbeta machinery. Counting separate savings for
reflection would double count that code. Moreover,

* [GenBetaJointSign.regular_negative](../../../lean/Asymptotics/Families/GenBetaJointSign.lean)
  evaluates expected curvature with the existing Hessian identity.
* [NSBetaRegularOpposite](../../../lean/Asymptotics/Families/NSBetaRegularOpposite.lean)
  uses the uniform quadratic approximation, and
  [its physical transfer](../../../lean/Asymptotics/Families/NSBetaRegularOppositePhysical.lean)
  uses clearance. A limiting marginal Gaussian law does not supply these facts.
* [GenBetaEndpointGlobal](../../../lean/Asymptotics/Families/GenBetaEndpointGlobal.lean)
  uses the kernel derivative. Both endpoint analyses also use the
  existing radius and chart facts. These have been kept out of the count.

The pilot has **293 shared lines, 129 specific to one edge and 68
specific to two edges**, including imports and six axiom checks.
The standalone subsets were separately compiled with Lean.

| Scope | Screened | Pilot | Difference before integration |
|---|---:|---:|---:|
| One edge alone | 44 | 422 | −378 |
| Two edges alone | 856 | 361 | +495 |
| Both together | 900 | 490 | +410 |

**Decision.** Keep the current production proofs. Even granting all
900 lines, charging the [464 library lines](square.md#compression-measurement)
from the earlier step leaves a 54-line deficit for the combined pilot
before connecting any estimators. If that library is already paid for,
only the two-edge case has a sizable standalone margin. Its 495 lines
are an optimistic budget. To save code, the replacement plus retained
parts of the screened blocks must fit strictly inside that margin.
The comparison requires the same held-coordinate compact near-maximizer
theorem, explicit information submatrices, interior event, reported
limits and global attainment and uniqueness results. No production
lines have been removed.

## Checks

Lean 4.36.0 checked the full pilot and the two generated subsets.
The six printed declarations use only propext, Classical.choice and
Quot.sound. The cloud helper built Asymptotics.Intrinsic.SquareModulus,
Asymptotics.Intrinsic.Efficiency and
Asymptotics.Families.GenBetaMovingConsistency with their imports.
The full Asymptotics umbrella was not rebuilt. To reproduce the local
checks from this directory with project dependencies on the Lean path,
use the commands below.

```sh
out=$(mktemp -d)
python3 -B square_audit.py --check --counts
python3 -B beta_power_audit.py --check --emit "$out"
export LEAN_NUM_THREADS=1
nice -n 10 lean -j1 -DElab.async=false BetaPower.lean > "$out/axioms"
diff beta-power-axioms.txt "$out/axioms"
nice -n 10 lean -j1 -DElab.async=false "$out/BetaPower_one.lean"
nice -n 10 lean -j1 -DElab.async=false "$out/BetaPower_two.lean"
```

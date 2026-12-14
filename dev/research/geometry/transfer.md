# Uniform inference from local experiments

[Programme](README.md) · [Proof audit and counterexample](transfer-audit.md) ·
[Sources](sources.md) · 14 December 2026

**Can one procedure meet different risk guarantees near every
law, without knowing which law to center on?** In the setting
below it can exactly when every fixed sampling neighborhood
admits those guarantees asymptotically. For the problems in the
[application table](#which-problems-does-this-cover), we can
then read the answer from limiting experiments under the stated
additional assumptions.

Here is the most useful version for confidence sets. Choose a target
and how to measure its size. Require uniform coverage $1-\alpha$.
For expected diameter in truth units, the answer at $P$ is
$$
 \boxed{\quad
 \min_{C\ {\rm honest}} L_P^{\rm size}(C)
   =\sup_{V\ {\rm accessible\ at}\ P}
       \min_{K\ {\rm honest\ in}\ V}\sup_x
          E_{F_x,K}[\text{diameter in units at }x].
 \quad}                                                          \tag{1}
$$
One sequence on the left works at **every** $P$. On the right
a different rule is allowed in each $V$, but it must work for all
its labels $x$. See [the precise size assumptions](#honest-expected-diameter).
This is an existence theorem for randomized procedures. The left
side measures a local worst-case limit superior over approaching
truths. Individual truth sequences may allow smaller risk.

Two steps have different hypotheses.

1. **Localization.** Remove the unknown center. This step works
   directly on the samples, including for some unbounded losses.
2. **Identification.** Replace the local sample problems by limit
   problems. This step must respect the actions, loss thresholds,
   target and units. Failure at an [exact cutoff](transfer-audit.md#why-a-hard-cutoff-needs-care)
   is possible even when localization is exact.

## What this means for a 95 percent confidence set

Assume iid sampling on a standard Borel space, a Hellinger-compact
and uniformly locally doubling model, and a continuous real
target $\tau$. Suppose its local oscillation
$$
 w_P(r)=\max_{H(P,Q)\le r}|\tau(P)-\tau(Q)|
$$
is positive for every law and positive radius. Ask for one
confidence procedure covering at least 95 percent uniformly
and keeping diameter of order $w_Q(1/\sqrt n)$ at the true
law $Q$. The following are equivalent.

1. For some finite $K$ and all sufficiently small $r$,
   $w_P(2r)\le K w_P(r)$ uniformly in $P$.
2. There are uniformly asymptotically honest 95 percent sets
   with diameter divided by $w_Q(1/\sqrt n)$ tight uniformly
   in $Q$ as $n$ grows.
3. There are sets with at least 95 percent coverage at **every**
   sample size and law, with uniformly bounded expected diameter
   in those units for large $n$, attaining the sharp local
   expected-size bound (1) at every law.

Indeed 1 gives polynomial growth and local covering with
$a_n(Q)=1/w_Q(1/\sqrt n)$ by the [raw modulus argument](expected-diameter.md#when-the-raw-modulus-works).
Apply (1) for 3. Markov's inequality gives 2. The
[modulus converse](modulus.md#an-exact-criterion-for-honest-diameter-rates)
using the [iid overlap bound](overlap.md) gives 1. Thus one can
ask the rate question before specifying any differentiable
coordinates. Computing the sharp value still requires solving
the limit problems. This equivalence does not require estimating
the modulus at the unknown truth.

## One theorem for simultaneous risk bounds

Take a nonempty Hellinger-compact space $X$ of probability laws on
a standard Borel space, with iid sampling. Use
$H^2=1-\int\sqrt{dP\,dQ}$, $d_n=\sqrt n H$, and closed balls
$B_n(S,R)$ in $d_n$. Assume uniform local doubling, meaning one
covering number for halving radii below a common positive threshold
at every center. By compactness this extends to all radii.

Use **one** action at sample size $n$ and finitely or countably
many nonnegative losses $\ell_{ni}(Q,a)$ measurable in that action.
They may include a miss indicator, size on all outcomes or costs
at several tolerances. Sample rules are Markov kernels on the
data. Write $R_{ni}(Q,K)$ for expected loss, including rule
randomization, and define
$$
 L_{P,i}(\delta)=\lim_{\eta\downarrow0}\limsup_n
    \sup_{H(Q,P)\le\eta} R_{ni}(Q,\delta_n).                       \tag{2}
$$
This equals $\sup_{Q_n\to P}\limsup_n R_{ni}(Q_n,\delta_n)$
by [diagonal selection](decisions.md#the-decision-theorem).
Coordinates are fixed before taking the limits. A rule for a
finite list of coordinates must be extendible to a valid action
for the whole problem.

**Local restriction of actions.** For every finite coordinate
list $I$ assume constants $K_0,p<\infty$, nonnegative and
independent of $n,S,R$. For each large $n$, center $S$ and
$R\ge4$, we can modify any rule without increasing its risks
on $B_n(S,3R)$ in $I$, so that at **every data value** its
conditional expected losses, averaging only over the rule's
randomness, are bounded at every $Q\in X$ by
$$
 K_0(1+R+d_n(Q,S))^p.                                             \tag{3}
$$
For uniformly bounded losses the identity works. For expected
diameter we will intersect reports with the patch's target image.
An unconditional expectation bound alone would not justify the
selection step below.

For each $i$ prescribe a bounded nonnegative upper semicontinuous
function $b_i(P)$. For any fixed finite $I$ define the positive
excess on a nonempty set $A$ by
$$
 e_n(A,I,z)=\inf_K\sup_{Q\in A,\ i\in I}
              [R_{ni}(Q,K)-z_i]_+ .
$$
All the coordinates in this infimum use the same rule.

**Theorem 1.** Under these assumptions the following are equivalent.

* One sequence $\delta$ satisfies $L_{P,i}(\delta)\le b_i(P)$
  for all $P$ and all $i$.
* For every $P$, every $S_n\to P$, every fixed finite $R>0$
  and every finite nonempty $I$,
  $$
   e_n(B_n(S_n,R),I,b(P))\longrightarrow0.                       \tag{4}
  $$

The procedure obtained here needs neither the unknown center
nor a measurable choice of a limiting experiment. The bounds are imposed separately
at every fixed coordinate. An uncountable family of constraints
needs a further extension argument.

### Proof of localization

Necessity follows because the balls in (4) shrink to $P$. For
sufficiency use the [finite-valued testing pilot](../evaluations/2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound)
$\widehat Q$ on the entire sample. Its error $U=d_n(Q,\widehat Q)$
has every fixed positive moment bounded uniformly in $n,Q$ by
the polynomial packing bound and exponential testing tails.

Fix the first $j$ coordinates (all if fewer). Replace their
ceilings by the continuous functions
$$
 b_{ij}(Q)=\sup_{P\in X}\{b_i(P)-j H(P,Q)\}.
$$
For fixed $i$ these decrease to $b_i$ by upper semicontinuity.
Fix $R\ge4$. On each $B_n(S,3R)$ we may find one rule with risks
at every $Q$ in the ball at most $b_{ij}(Q)+o(1)$, uniformly
in $S$. Otherwise extract offending centers converging to $P$
by compactness and apply (4) on that subsequence. Continuity
gives $b_{ij}(Q)=b_{ij}(P)+o(1)\ge b_i(P)+o(1)$ throughout the
ball. Use (3) on the chosen rules.

Choose a maximal finite $R$-separated net of centers $S_k$ in
$d_n$. At most $J$ centers lie within $3R$ of any point, with
$J$ independent of $n,R$ by doubling. Set
$$
 t_k(x)=(2R-d_n(x,S_k))_+,\qquad
 p_k(x)=t_k(x)/\sum_l t_l(x).
$$
The denominator is at least $R$ and at most $2J$ terms occur in
the union of two supports. Consequently
$|p_k(x)-p_k(y)|\le(1+2J)d_n(x,y)/R$.
Choose rule $k$ with probability $p_k(\widehat Q)$ and apply it
to the **same sample**.

On $U\le\sqrt R$ only centers within $3R$ of $Q$ can be selected.
Their selection probabilities are bounded above by the deterministic
numbers $p_k(Q)+(1+2J)/\sqrt R$. Multiply these bounds by the
nonnegative conditional losses, drop the event and take expectations.
For coordinate $i$ this part costs at most
$$
 (1+J(1+2J)/\sqrt R)(b_{ij}(Q)+o(1)).
$$
No risk bound conditional on selection is used. On the complement
a selected center satisfies $d_n(Q,S_k)\le U+2R$. By (3) this
part costs at most
$$
 K_0 E_Q[(1+3R+U)^p{\bf1}\{U>\sqrt R\}]=O_j(R^{-1/2})
$$
since $R<U^2$ there and the moment of order $2p+1$ is bounded.

Take the sample limit first, then $R\to\infty$ at fixed $j$.
Thus the infimum of the global positive excess over the continuous
bounds tends to zero. Choose rules with excess at most $1/j$ for
all sufficiently large $n$ and increase $j=j(n)$ slowly. For any
fixed $i,k$ eventually $b_{ij}\le b_{ik}$. Take (2) using
continuity of $b_{ik}$, then send $k\to\infty$. This proves the
claim. Only finitely many patch rules are chosen at each $n$.

**Arbitrary bounded nonnegative ceilings.** An exact version
requires upper semicontinuous minorants $h_i\le b_i$ for which
(4) holds with $h$ in place of $b$. Sufficiency follows from
Theorem 1. For necessity take $h_i(P)=L_{P,i}(\delta)$, upper
semicontinuous by neighborhood inclusion. The [audit example](transfer-audit.md#why-the-ceilings-matter)
shows why dropping this qualification can fail.

## Optimizing a single cost subject to coverage

For a scalar cost, optionally add one constraint on a $[0,1]$-valued
miss loss with mean at most $\alpha\in(0,1)$. Assume (3) for these
coordinates and a reference rule with miss at most $\alpha-\gamma$
and cost at most $M$ uniformly for all large $n$, with $\gamma>0$.
Without a constraint just assume a uniformly bounded reference
cost. Write $v_n(A)$ for the infimum of the worst cost on $A$ over
rules satisfying coverage there if required. Define
$$
 B_{\rm loc}(P)=\sup_{R<\infty,\ R>0}
 \lim_{\eta\downarrow0}\limsup_n
 \sup_{H(S,P)\le\eta}v_n(B_n(S,R)).                               \tag{5}
$$
The radius is fixed before the sample limit.

**Corollary.** Every uniformly asymptotically feasible sequence
has $L_P^{\rm cost}\ge B_{\rm loc}(P)$ everywhere. One sequence
achieves equality everywhere, with exact feasibility at every
large $n$. If the initial rows admit feasible rules, it can be
feasible at every $n$. Also
$$
 \limsup_n v_n(X)=\max_P B_{\rm loc}(P)
    =\limsup_n\sup_{Q\in X}R_n^{\rm cost}(Q,\delta_n^*).
$$

**Proof.** A miss excess of at most $e$ can be removed by mixing
in the reference rule with probability $e/(\gamma+e)$, increasing
cost by at most $Me/\gamma$. Repair any asymptotically feasible
sequence and restrict to the balls in (5) for the lower bound.

To use Theorem 1 first establish upper semicontinuity of (5).
For any nonempty $A_n$ shrinking to $P$, including along a
subsequence, $\limsup_n v_n(A_n)\le B_{\rm loc}(P)$. Indeed use
the preceding fixed-$R$ net argument with near-minimizers on the
full $3R$ balls. At truths in $A_n$ all relevant good-event
centers approach $P$, so the largest such ball value has limit
superior at most (5). The same good and bad event estimates give
an excess $O(R^{-1/2})$ for cost and miss. Repair on $A_n$ and
send $R$ to infinity.

Now if $P_j\to P$, choose finite radii approaching the suprema
in (5) within $1/j$ at $P_j$. For each choose an arbitrarily late
row $n_j$ and center within $1/j$ of $P_j$ whose ball value is
at least $B_{\rm loc}(P_j)-2/j$. Ensure $n_j$ increases and the
ball radius in $H$ is below $1/j$. These balls shrink to $P$,
proving upper semicontinuity. This step cannot be justified
just by taking a supremum of upper semicontinuous functions.

Apply Theorem 1 with cost ceiling (5) and optional miss ceiling
$\alpha$. Condition (4) follows from (5). Compactness turns
the local miss bounds into uniform asymptotic feasibility by
extracting nearly worst truths. Repair globally. The same
compactness argument for cost and the lower bound for near-minimizers
on $X$ prove the global equalities.

## Identifying the bounds from experiments

A local limit $V$ records observation laws $F_x$ at all labels
$x$ in a proper pointed space, and the extra information needed
to compute losses. It is accessible at $P$ if obtained along
$n_j\to\infty$ with centers $S_j\to P$. The [compactness theorem](tangents.md#compactness-theorem)
supplies joint comparison kernels both ways on bounded balls,
with vanishing uniform total variation error. Use the **same
chosen correspondences** to pass target values and units to the
limit. Pure metric convergence is insufficient.

Here is a criterion that separates the work specific to a new
decision problem. Suppose every moving row sequence has a further
such limit including its required extra information. In each
limit use losses with risks $R_i^V(x,K)$ on a common action.
For the equivalence at prescribed ceilings check the following
properties at the vector $b(P)$ for each $P$. For identification
of a scalar optimum check them for **every** finite nonnegative
constant cost ceiling and the given miss ceiling if present.

* **Compactness of limit rules.** For a fixed vector of ceilings,
  if every finite list of label-coordinate constraints can be
  satisfied, one kernel satisfies them all. It suffices to have
  a compact space of randomized rules with lower semicontinuous
  risks, allowing a compactification if extra actions can be
  replaced without increasing loss.
* **Reverse comparison.** Given any finite list of labels and
  coordinates, sample rules meeting the ceilings up to $o(1)$
  at their matched partners give a limit rule meeting them on
  that list. This requires control of the actions and losses in
  addition to the simulation kernel.
* **Forward comparison.** Fix $I,R$. Along converging rows, any
  one limit rule meeting the ceilings yields sample rules meeting
  them up to $o(1)$ uniformly on the radius $R$ ball. It suffices
  to have this comparison with arbitrarily small fixed excess.
  Alternatively use the sample enlargement argument below for
  sufficiency across accessible limits. It does not require the
  enlarged rows to have the original limit.

**Theorem 2.** Under the hypotheses of Theorem 1 and these
three checks, the two conditions of Theorem 1 are equivalent to
$$
 \forall P\quad\forall V\text{ accessible at }P\quad
 \exists K_V\quad\forall x,i\qquad
 R_i^V(x,K_V)\le b_i(P).                                          \tag{6}
$$
Indeed every finite list lies in a fixed ball, so (4), reverse
comparison and compactness imply (6). If (4) fails, extract
an offending subsequence with excess bounded away from zero,
pass to a limit and use forward comparison to contradict it.

For the scalar corollary this identifies (5) with the supremum
of the constrained minimax values in accessible experiments.
The lower bound uses reverse comparison on ball near-minimizers
and compactness. For the upper bound fix $P$ and use the
supremum plus an arbitrary $\epsilon>0$ as a constant cost
ceiling there, with the miss ceiling if needed. This avoids
assuming attainment from finite-list feasibility alone.
Forward comparison bounds every fixed-radius term in (5)
after any needed repair. Send $\epsilon$ to zero. We did not
assume continuity of the proposed tangent value.

### Checking the three properties

**Compactness.** Use a probability mixture over a dense countable
label set. Total variation continuity implies domination. Joint
laws of observation and compactified action with this fixed first
marginal are weakly compact in a Polish realization, and disintegrate
into kernels. For bounded losses lower semicontinuous in the
action at fixed truth, approximate the density of $F_x$ in
$L^1$ of the mixture by bounded nonnegative continuous functions
and apply Portmanteau. For nonnegative lower semicontinuous losses
take all bounded truncations. See [details](decisions.md#finite-restrictions-suffice-for-the-lower-bound).
No compact action or dominated experiment on the entire series of
samples is required by Theorem 1.

**Reverse comparison.** Simulate the sample using the reverse kernel.
For finite truth lists the action can often be reduced to a finite
subset of labels, keeping marks for which constraints succeed.
Strict violations at the limit persist on matched rows. For point
estimates, keep the full action space, clip faraway actions to the
origin on bounded lists and use lower semicontinuity after matching.
See the [functional lower bound](functionals.md#proof-of-the-lower-bound).
For size costs first restrict to the list and then take limits.

**Forward comparison with a margin.** For bounded losses it suffices
to pass to limits at $N=\lceil\lambda n\rceil$ for fixed $\lambda>1$
arbitrarily close to one while measuring loss in $n$ units. A fixed
$n$-ball lies in an $N$-ball of fixed larger radius. Apply (6) at
the extracted $N$-limit, which is still accessible at $P$. A strict
increase of the scale supplies uniform slack for small errors in
distances and targets. Append $N-n$ simulated draws from the pilot
based on $n$ observations. The [sample extension bound](decisions.md#two-uses-of-a-preliminary-estimate)
costs at most $C_X\sqrt{2(N-n)/n}$ in total variation, hence
arbitrarily little in each bounded risk. In the contradiction
proof choose $\lambda$ before extraction to keep this cost below
the offending gap. No comparison of unbounded expectations by
total variation alone is valid here.

## Which problems does this cover?

For functional problems take a continuous target on $X$. Put
$D_{n,S}(Q,Q')=a_n(S)\rho_Y(\tau(Q),\tau(Q'))$ and
$g_{n,S}(Q)=\log(a_n(Q)/a_n(S))$. For Euclidean estimates retain
the centered scaled target vectors $f_{n,S}$ as well. The table
lists the checks beyond the compact iid assumptions.

| Goal | One action and risk coordinates | Extra conditions for the limit formula |
|---|---|---|
| [Estimate the law](decisions.md#the-decision-theorem) | Point of $X$, radial loss in $d_n$ | Bounded nondecreasing lower semicontinuous loss continuous at zero |
| [Cover the law](decisions.md#the-decision-theorem) | Closed set of $d_n$ diameter at most $c$, miss probability | Fixed $c>0$ |
| [Functional inference](functionals.md#a-simultaneous-decision-theorem) | Euclidean estimate with radial loss, or one set with joint coverage and size failure | [Scale conditions 1–3](functionals.md#conditions-on-the-scale) for positive continuous scales, same loss conditions or positive cap |
| [Expected diameter](expected-diameter.md#the-theorem) | One set, miss and expected scaled size on all outcomes | Polynomial growth for localization, local covering for identification |
| [Excessive diameter](expected-diameter.md#how-often-must-a-report-exceed-a-given-size) | One set, miss and probability of excessive size separately | Same identification conditions plus strict scale growth across sample sizes or left continuity of the limit value at the cutoff |
| [All precisions](precision.md) | One estimate, error tails at rational radii | Euclidean functional conditions above, monotonicity for real radii |
| [Nested confidence sets](nested.md) | One nested family, joint failure at each rational width | Functional conditions above, cross-width constraints and interpolation for real widths |

### Bounded point and coverage losses

Conditions 1–2 give local boundedness and uniform equicontinuity
of target and log scale on bounded balls. Condition 3 requires
$\liminf_n\inf_Q a_{\lceil\lambda n\rceil}(Q)/a_n(Q)>1$ for each
$\lambda>1$. For the law the scale is $\sqrt n$. In a limit the
point error is $d(x,a)$ or $e^{g(x)}\|a-f(x)\|$. The
[bounded ball constructions](functionals.md#proof-of-attainment)
clip and return the point action so that error in $n$ units
is at most $u$ times limit error plus $o(1)$ for some $u<1$.
This handles jumps at positive distances. Continuity at zero
handles arbitrarily small errors.

For coverage at $Q$ the joint failure event is
$$
 \{\tau(Q)\notin C\}\ \cup\ \{a_n(Q)\operatorname{diam}C>c\}.
$$
In a limit mark the labels promised success. Their target
diameter must be at most $c$ in the units of **each marked truth**.
Reverse comparison keeps successful labels on a finite list.
Forward comparison marks a finite row net near the successful set,
enlarges by the mesh and returns its target image. The diameter
is at most $u(c+o(1))$ at each marked truth. At common scale
the cap holds everywhere. At varying scale this does not bound
size on a miss.

### Honest expected diameter

For (1) use $0<\alpha<1$, closed reports in $\tau(X)$, miss at
most $\alpha$ and cost $a_n(Q)E_Q\operatorname{diam}C$ even on
misses. Assume positive finite $a_n$ and polynomial growth
$$
 a_n(Q)\rho_Y(\tau(Q),\tau(S))\le K(1+d_n(Q,S))^p
$$
uniformly for large $n$. Intersect each local report with the
compact image of the $3R$ patch. This cannot increase either loss
on the patch, and by the triangle inequality implies (3) at every
truth. The target image of a sufficiently large fixed ball about
the testing pilot has uniform miss at most $\alpha/2$ and bounded
expected cost by the pilot moments. Thus the scalar corollary
gives exact honesty at every law and sample size, using $\tau(X)$
for the initial rows. Its lower bound applies even under uniform
asymptotic honesty.

For identification assume also [local covering](expected-diameter.md#question-and-assumptions).
On every fixed ball the log ratios are uniformly bounded, and
the metric $d_n+D_{n,S}+|g_{n,S}(Q)-g_{n,S}(Q')|$ has uniform
finite nets at each positive mesh. This allows discontinuous
scales. In (1) the limit action is a closed label set $J$,
the miss is $\mathbf1\{x\notin J\}$, and the cost is
$e^{g(x)}\operatorname{diam}_D J$ irrespective of membership.
Different labels with identical observation laws must be kept.

The [finite-list proof](expected-diameter.md#the-limit-decision-problem)
gives both comparisons. Restrict a report to a finite list of
covered labels. For the forward direction fix a net mesh, take
a limiting list along a subsequence and enlarge its reported
targets by the mesh in center units. This costs $O_R(\text{mesh})$
in risk on the fixed ball. The size of every such action is
bounded there, justifying total variation comparison. Let the
mesh vanish at fixed radius. The [completion argument](expected-diameter.md#relation-to-whole-limiting-experiments)
extends finite-list feasibility to the whole limit. Every fixed
$d_n$ ball lies in a bounded ball for the enlarged metric by
growth and the log bound. This is the unbounded case of Theorem 2.
It needs neither consistency of a scale estimator nor strict
growth across sample sizes.

For **exceedance probability** replace the cost by the indicator
of excessive size. Both losses are bounded. Growth and covering
as above give a lower bound at $c$ and an upper bound from
strictly smaller limit cutoffs tending up to $c$. Equality follows
at left continuity or by sample extension with strict growth.
The coverage constraint always remains separate.

### One estimator or one nested family

For positive rational tolerances $c_i$ prescribe
$b_i(P)=B(P,c_i)+z$, where $B$ is the separate scalar optimum
for the relevant loss and $z\ge0$. Upper semicontinuity follows
from the scalar corollary. The least feasible $z$ is
$$
 \sup_P\sup_{V\ {\rm accessible\ at}\ P}
 \min_K\sup_{x,i}\big(R_i^V(x,K)-B(P,c_i)\big).                   \tag{7}
$$
Indeed Theorem 2 tests precisely those inequalities. The right
side is nonnegative by fixing one coordinate before optimizing,
since each individual action can be extended to a full report.
Attainment follows by compactness in each limit and Theorem 1.
A conflict is witnessed by finitely many constraints. The
[point estimate test](precision.md#a-finite-test-without-symmetry)
and [nested test](nested.md#a-finite-obstruction-test) give their
weighted forms.

For a single estimate, use the same clipped action throughout
and extend from rational radii by monotonicity and continuity of
the separate bounds. For nested sets, the [cross-width condition](nested.md#encoding-a-nested-report)
charges every earlier marked target to the diameter at each later
successful truth. The same net is used at every listed width in
the forward construction. Only the reports have to be nested.
For real widths use the quantitative diagonal bound in the proof
of Theorem 1, taking the largest listed width no greater than the
requested one and repeating that report. [Uniform continuity in
width](nested.md#the-theorem) controls the benchmark. The risk of
an arbitrary nested family need not be monotone if units vary.

### Adaptive honest diameter

In the bounded functional coverage setting assume also
[learnability](modulus.md#can-the-data-learn-the-scale), so the
log scale variation vanishes on every fixed ball. Let
$$
 c_-(P)=\inf\{c>0:B(P,c)\le\alpha\},\qquad
 c_+(P)=\inf\{c>0:B(P,c)<\alpha\}.
$$
These are finite by the pilot bound. Use one report with miss
ceiling $\alpha$ and, for each rational $c>0$, the loss
$\mathbf1\{a_n(Q)\operatorname{diam} C>c\}$ with ceiling
$\mathbf1\{c\le c_+(P)\}$. These ceilings are upper semicontinuous
because $\{P:c_+(P)<t\}$ is the union over rational $s<t$ of
the open sets $\{P:B(P,s)<\alpha\}$.

On a moving fixed ball, take the smallest listed $c$ strictly
above $c_+(P)$. Choose an intermediate joint-success cap with
worst failure strictly below $\alpha$ eventually on the ball
by the scalar result. Intersect its successful labels with the
ball and return their target image. The scale ratios there
tend uniformly to one, so every nonempty report fits the listed
cap throughout the ball, even at a truth it misses. If there is
no active cap, return the full target image. This proves (4).
Repair globally with a vanishing mixture of full reports.
The resulting one sequence is honest at every sample size and
has local exceedance probability tending to zero above $c_+(P)$,
including real cutoffs by monotonicity. Below $c_-(P)$ the union
bound forces at least $(B(P,c)-\alpha)_+$ for any asymptotically
honest sequence. At a plateau or at the threshold itself these
arguments need not settle attainment.

## What the theorem does not require

The proof uses uniform localization, comparison of experiments,
and the structure of the chosen actions and losses. It does not
need uniqueness of a tangent, a Gaussian or Poisson decomposition,
a likelihood expansion, an efficient estimator, or a group action.
Those can help solve particular limit problems. The [modulus
criteria](modulus.md) help choose a scale and decide whether it
is learnable. The [audit](transfer-audit.md) separates these tasks
from the validity of the transfer and lists open issues.

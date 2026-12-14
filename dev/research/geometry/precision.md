# One estimator at every precision and every center

[Programme](README.md) · [Functional theorem](functionals.md) ·
[Translation experiments](symmetry.md) · 14 December 2026

Suppose we know, for every tolerance, the smallest attainable
worst probability of missing the target by more than that much.
**Can we use one estimate before the tolerance is announced?**

The answer can differ for two models with exactly the same optimal
curve. There is a general test. In each limiting experiment ask
whether **one** rule meets all the error bounds at once. Rules in
different limits may differ. Under the assumptions below there is
no further cost for not knowing the center. If the bounds conflict,
a finite list of truths and tolerances witnesses a positive gap.

## The price of using one estimate

Use the [functional theorem](functionals.md#what-to-retain) for
point estimation. In particular the model is Hellinger-compact
and uniformly locally doubling, observations are iid on a standard
Borel space, the target $\tau$ is continuous and Euclidean, and
the positive continuous scales $a_n$ satisfy
[conditions 1–3](functionals.md#conditions-on-the-scale). Randomized
estimates are allowed. For a sequence $\delta$ of estimators write
$$
 L_P(\delta,r)=\lim_{\epsilon\downarrow0}\limsup_n
 \sup_{H(P,Q)\le\epsilon}
 \Pr_Q\{a_n(Q)\|\delta_n-\tau(Q)\|>r\},\qquad r>0.
$$
Here the center $P$ indexes the performance criterion. The estimator
takes only the data as input. In a limit $V\in\mathcal A_{\tau,a}(P)$
with observations $F_x$, target $f(x)$ and log scale change $g(x)$,
let
$$
 R_V(K,x,r)=\Pr_{F_x,K}\{e^{g(x)}\|b-f(x)\|>r\}
$$
for one rule $K$ reporting $b$. The best bound at a given radius is
$$
 B(P,r)=\sup_{V\in\mathcal A_{\tau,a}(P)}\inf_K\sup_x R_V(K,x,r).
$$
The [single-loss theorem](functionals.md#a-simultaneous-decision-theorem)
gives $\min_\delta L_P(\delta,r)=B(P,r)$ with one sequence for all
$P$ at each fixed $r$.

**Theorem.** The smallest uniform additive shortfall in success
probability is
$$
 \boxed{\displaystyle
 \min_\delta\sup_{P\in X,\ r>0}\{L_P(\delta,r)-B(P,r)\}
 =\sup_P\sup_{V\in\mathcal A_{\tau,a}(P)}
   \min_K\sup_{x\in T,\ r>0}\{R_V(K,x,r)-B(P,r)\}.}                     \tag{1}
$$
Here $T$ is the label set of $V$. Call the right side
$\Delta$. In particular one sequence is sharp everywhere, at every
fixed positive radius, exactly when each limit admits a rule with
$R_V(K,x,r)\le B(P,r)$ for every label and radius.

The comparison on the right uses the **envelope at the law**.
An easier limit can have slack at some radii. Requiring a rule
optimal for that limit separately at every radius may be too strong.
The supremum over $r$ in the sample criterion is outside the
limits. This does not cover radii tending to zero with sample size.

## Proof

**Compactness and lower bound.** In a fixed limit compactify the
action space by one point assigned failure at every finite radius.
The [compact rule argument](decisions.md#finite-restrictions-suffice-for-the-lower-bound)
makes every failure risk lower semicontinuous on a single compact
convex space of rules. Replacing infinity by zero can only help.
This proves attainment in the inner problem and reduction to
arbitrary finite lists of pairs $(x,r)$ by the finite intersection
property. The overall right side is nonnegative by fixing one
radius before taking the supremum over limits.

For such a finite list use a realizing sequence of experiments
and the common reverse kernel to simulate the sample rule. Apply
the [functional lower bound](functionals.md#proof-of-the-lower-bound)
with this list, clipping to a common ball and extracting once for
the whole list. Each strict failure in the limit persists under
small perturbations of the normalized error. Thus the resulting
limit rule has risks at most $L_P(\delta,r)$ at the listed pairs.
This gives the lower bound in (1).

**Two properties of the benchmark.** For fixed $r$, $B(P,r)$
is upper semicontinuous in $P$ by simultaneous single-loss
attainment and neighborhood inclusion. For fixed $P$ it is
continuous in $r>0$. Indeed, given $\lambda>1$ and
$N=\lceil\lambda n\rceil$, condition 3 gives $a_N/a_n\ge v>1$
eventually uniformly. Run a rule for radius $r'$ at size $N$
using the [sample extension](decisions.md#two-uses-of-a-preliminary-estimate)
from $n$ observations. For $r\le r'\le vr$ this gives
$$
 0\le B(P,r)-B(P,r')\le C_X\sqrt{2(\lambda-1)}.
$$
Take $\lambda$ arbitrarily close to one. The bound works on
either side by exchanging which radius is held fixed.

**Finitely many continuous bounds.** Enumerate the positive
rationals as $r_i$. For positive integers $j$ set
$$
 b_{ij}(P)=\sup_{Q\in X}\{B(Q,r_i)-j H(P,Q)\}.
$$
These are continuous majorants decreasing to $B(P,r_i)$ by upper
semicontinuity. For a fixed $j$ keep $i\le j$. We show that a
single sequence of rules has, uniformly over truths $Q$ and these
indices, failure probability at most $b_{ij}(Q)+\Delta+o(1)$.

On a bounded ball with centers approaching $P$, use $N$ observations
and assess risk in $n$ units as above. Minimize the largest difference
between risk and $b_{ij}(Q)$ over the ball and these indices. Its
limit superior is at most $\Delta$. Otherwise extract a limit $V$
on an offending subsequence and use its **one** minimizing kernel
from (1). The [bounded ball transfer](functionals.md#proof-of-attainment)
clips and maps the same estimate for every radius. Its error in
$n$ units is at most $v^{-1}$ times the limit error plus $o(1)$
uniformly on the ball, apart from vanishing simulation error.
Since the list has a positive minimum radius, success at any listed
radius implies success there after transfer. Finally $b_{ij}(Q)$
converges uniformly on this ball to $b_{ij}(P)\ge B(P,r_i)$.

Use the [inner pilot](decisions.md#why-growing-neighborhoods-are-allowed)
with $\lfloor\gamma n\rfloor$ observations and $\lambda=1+\gamma$.
Select the bounded-ball rules above, using fresh observations
extended to $N$. There are only finitely many pilot outputs at
each sample size. For each fixed $\gamma$ and miss probability
$\beta$ take a fixed ball large enough to cover the truth with
probability at least $1-\beta$. The largest excess over the bounds
on such balls is at most $\Delta+o(1)$ uniformly in the center,
since any offending sequence of centers has a converging subsequence
by compactness. At each truth the subtracted $b_{ij}(Q)$ is unchanged
by the pilot choice. Averaging therefore costs at most $\beta$ plus
$C_X\sqrt{4\gamma/(1-\gamma)}+o(1)$ in failure probability.
Let $\beta,\gamma$ decrease to zero. This proves the claim, for
example by using near-minimizers of the global finite-list excess
at each $n$. Continuity of the majorants lets one pilot suffice.

**Diagonal choice.** Increase $j=j(n)$ sufficiently slowly that
the last finite-list bound holds with remainder at most $1/j$.
For fixed $i,k$ and eventually $j\ge\max(i,k)$, replace $b_{ij}$
by the larger $b_{ik}$. Taking the local upper limit at $P$ gives
$L_P(\delta,r_i)\le b_{ik}(P)+\Delta$ by continuity. Send $k$
to infinity. Approximate any $r>0$ by rationals from below and
use monotonicity of failure and continuity of $B$. This proves
(1) with attainment. The argument never selects a kernel measurably
as a function of the limiting experiment.

## A finite test without symmetry

Fix $P,V$. Choose finitely many pairs $(x_i,r_i)$ and nonnegative
weights $w_i$ summing to one. Let $p_i$ denote the densities of
$F_{x_i}$ relative to a common probability mixture $M$ with
positive mass on each listed law. Write
$$
 C_i=\{b:\|b-f(x_i)\|\le r_i e^{-g(x_i)}\}.
$$
The inner minimum in (1) is the supremum over these lists and
weights of
$$
 \sum_i w_i(1-B(P,r_i))-
 \int\max_b\sum_i w_i p_i(y)\mathbf1\{b\in C_i\}\,M(dy).         \tag{2}
$$
The first term is the required average success probability.
The second is the best achievable average if the pair is drawn
with those weights and only the observation is revealed.

Indeed for each finite list the attainable risk vectors enlarged
coordinatewise upwards form a closed convex set by compactness,
lower semicontinuity and randomization. Separate a proposed vector
of upper bounds outside this set by a linear functional. Its
coefficients can be chosen nonnegative by upward closure and
normalized to sum to one. This gives exactly the weighted tests
in (2), since one can optimize the weighted reward pointwise.
Choose a representative of each nonempty intersection of a
subcollection of the $C_i$ and break ties among the resulting
finite list measurably. In one dimension it suffices to try
the left endpoints. Taking the supremum over finite problems
proves (2). This criterion uses no group or convolution hypothesis.

## Identical optimal curves with different answers

Take $t\in[0,1]$, target $t$, scale $n$, and unit exponential
noises independent across observations and coordinates.

* Observe $[t-E_1,t+E_2]$. The [intersection reduction](decisions.md#a-solvable-nonregular-model)
  gives the same interval experiment in local units. Its midpoint
  misses by more than $r$ with probability $e^{-2r}$.
* Observe only $t+E_2$. The sample minimum in local units has
  unit exponential noise. It is sufficient since the joint
  likelihood depends on $t$ only through the support constraint
  and the factor $e^{nt}$. Subtracting $r/n$ from the minimum
  gives failure $e^{-2r}$.

In both cases $H^2=1-e^{-c|t-u|}$ with $c=1$ and $1/2$ respectively.
Hence compactness, doubling and the scale conditions hold. At
every $t$ a full real shift is accessible, using centers many
$1/n$ units inside the model even at the endpoints. On that shift
the [sharp success formula](symmetry.md#one-estimate-for-all-precisions)
gives $1-e^{-2r}$ in both cases. For the interval, integrate
$\min(1,2r/s)$ against $se^{-s}ds$. For the exponential, use
$[0,2r]$. The displayed sample rules and these lower bounds give
**the same $B(t,r)=e^{-2r}$ everywhere**.

The midpoint gives $\Delta=0$. For the one-sided model, take
radii $1/4$ and $1$ with equal weights. Subtracting $a$ from the
observation covers exponential mass
$e^{-(a-r)_+}-e^{-(a+r)_+}$. The best average occurs at $a=1/4$,
since between successive contacts the average is constant plus
a multiple of $e^{-a}$ and direct comparison favors $1/4$ over
$1$. By the [weighted translation argument](symmetry.md#one-estimate-for-all-precisions)
this bounds even arbitrary randomized rules on the full orbit.
Consequently
$$
 \Delta\ge (e^{-5/4}-e^{-2})/2\approx0.07558.
$$
At each center any common estimator loses at least **7.55 percentage
points** of local worst-case success at one of these two tolerances.
The offending tolerance can depend on the center.
The [numerical replay](check_symmetry.py) checks the calculation.

This is a comparison of point estimators. A family of confidence
intervals can move its center as its width changes. In the second
example the optimal intervals ending at the sample minimum are
even nested. A positive gap for a common point estimate does not
preclude such inference. The [nesting theorem](nested.md)
and [translation criterion](nested-location.md) address this
separate question.

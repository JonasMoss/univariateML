# One procedure for all approaching truths

[Programme](README.md) · [Limits near a law](accessible.md) ·
[Sources and proof status](sources.md) · 14 December 2026

Suppose we want a confidence set for the unknown law with Hellinger
diameter at most $c/\sqrt n$. How small can the worst probability
of missing the truth be near a given law $P$? Can the same procedure
attain the answer near **every** $P$ without knowing the center?

For a compact locally doubling model, the answer is the supremum
of the minimax noncoverage probabilities over $\mathcal A(P)$, the
[collection of all local limits](accessible.md#the-collection-and-its-topology).
One sequence of randomized procedures attains these bounds
simultaneously for all $P$. This includes the exact diameter cutoff.
The criterion takes a worst case over approaching truths and a
limit superior over sample sizes. Individual sample sizes and
individual truth sequences can be easier.

The [proof of the upper bound](#why-growing-neighborhoods-are-allowed)
explains why the uncertainty in a pilot estimate need not fit
inside any fixed local ball. For a calculation with explicit
constants see the [random interval](#a-solvable-nonregular-model).
For tests on a known list of hypotheses see the
[range of possible risks](#the-range-of-risks-for-prescribed-configurations).

## The decision theorem

Let $X$ be a nonempty Hellinger-compact model on a standard Borel
observation space. Assume **uniform local doubling**. Some finite
$N$ and $r_0>0$ suffice to cover each ball of radius $r\le r_0$
by $N$ balls of half that radius, with centers in $X$. Use iid
observations, $H^2=1-\rho$ and $d_n=\sqrt n H$. No coordinates,
common density for the model or uniqueness of the local limit
are assumed.

Use one of the following decision problems on a metric experiment
with label space $(T,d)$ and observation laws $F_x$.

* **Estimation.** Report $a\in T$ with loss $\ell(d(x,a))$.
  Assume $\ell:[0,\infty)\to[0,1]$ is nondecreasing, lower
  semicontinuous and continuous at zero. This includes clipped
  powers of distance and $\ell(t)=\mathbf1\{t>c\}$ for $c>0$.
  The latter gives confidence balls with a center in the model.
* **Coverage at fixed diameter.** Report a closed set $C\subset T$
  of diameter at most $c>0$, allowing the empty set. Loss is
  $\mathbf1\{x\notin C\}$. There is no restriction to balls.

Use the same problem in the sample with $(T,d)=(X,d_n)$ and
$F_Q=Q^{\otimes n}$. Rules are Markov kernels. Write $r(V)$ for
the minimax risk of the chosen problem on a limit experiment $V$,
over its **whole** label space. Set
$$
 B(P)=\sup_{V\in\mathcal A(P)} r(V).
$$
For a sequence of rules $\delta=(\delta_n)$ let $R_n(Q,\delta_n)$
be its expected loss at $Q$ in the sample problem. Define
$$
 L_P(\delta)=\lim_{\eta\downarrow0}\limsup_{n\to\infty}
       \sup_{H(Q,P)\le\eta}R_n(Q,\delta_n).
$$
Equivalently this is $\sup_{Q_n\to P}\limsup_n R_n(Q_n,\delta_n)$.
For the reverse inequality choose near-maximizers along successively
smaller neighborhoods at increasing sample sizes and fill missing
rows with $P$.

**Theorem.** For each specified decision problem,

1. every procedure satisfies $L_P(\delta)\ge B(P)$ at every $P$,
2. there exists **one** procedure $\delta^*$ with
   $L_P(\delta^*)=B(P)$ for all $P\in X$.

Consequently $B$ is upper semicontinuous and
$$
 \limsup_n\ \inf_{\delta_n}\sup_{Q\in X}R_n(Q,\delta_n)
 =\limsup_n\ \sup_{Q\in X} R_n(Q,\delta_n^*)
 =\max_{P\in X} B(P).                                               \tag{1}
$$
Indeed $P\mapsto L_P(\delta)$ is upper semicontinuous by inclusion
of neighborhoods. Compactness gives a converging subsequence of
nearly worst truths. Apply the two conclusions to $\delta^*$ and
to a sequence of sample minimax rules within $1/n$ of the infima.

The rule may depend on the model and the loss, including $c$.
A different radius or loss may require a different rule. The
theorem concerns estimating the law and covering it in the intrinsic
metric. Losses for individual parameters need additional structure.

## Finite restrictions suffice for the lower bound

For a finite nonempty set $S\subset T$ let $r_S(V)$ restrict the
possible truths to $S$ and retain the full set of actions. Then
$$
 r(V)=\sup_{S\text{ finite}}r_S(V).                                \tag{2}
$$
For coverage one may intersect the report with $S$, giving a finite
action space. For point estimation a point outside $S$ can be the
best report. Equation (2) also shows that equivalence on bounded
restrictions suffices to define $r(V)$.

**Compactness of the rules.** A proper pointed limit is separable.
By the [total variation bound](tangents.md#compactness-theorem)
a positive mixture $M$ over a countable dense list dominates all
$F_x$. For estimation add a point at infinity to the action space
if it is noncompact, with loss $\ell(\infty)=\sup_t\ell(t)$.
Replacing this point by a fixed label can only improve the risk.

For coverage use the compact space of closed sets of diameter at
most $c$, with the empty set included. To see compactness, adjoin
an infinity point to $T$ (isolated for compact $T$) and represent
$C$ by $C\cup\{\infty\}$ in the compact hyperspace of nonempty
compact subsets of the resulting compact metrizable space. Use
the Hausdorff topology of any compatible metric there. The diameter
constraint in the **original** metric is closed since any two finite
points of a limiting set can be approximated by finite points in
the same preceding sets. Containing a given point is closed. Thus
both decision problems have compact metrizable action spaces after
this convention, with loss lower semicontinuous in the action for
each fixed truth.

Give the standard Borel observation space a compatible Polish
realization. Joint laws of observation and action with observation
marginal $M$ form a weakly compact set by tightness and closedness.
They correspond to randomized rules by disintegration. At each $x$
the risk is lower semicontinuous on this set. Approximate
$dF_x/dM$ in $L^1(M)$ by bounded nonnegative continuous functions.
For each approximation apply the Portmanteau inequality to the
product with the loss. The error is uniform over joint laws because
their first marginal is fixed. The closed risk constraints at the
right side of (2) have the finite intersection property, proving
(2) and attainment. This proof also applies to the compact sample
model with any nonempty subset of possible truths. At fixed $n$,
the product laws are continuous in total variation as functions of
the truth in Hellinger distance, so the same domination works.

**Lower bound in the theorem.** Fix $V\in\mathcal A(P)$, a realizing
sequence $\mathcal E_{n_j}(Q_j)\to V$ and a finite list $S$ of
limit truths. Match each $x\in S$ to a row law $Q_{j,x}$ in the
expanding comparisons. All these laws approach $P$. Simulate the
sample from $V$ with the common reverse kernel and use $\delta_{n_j}$.
The risk change at each matched truth is $o(1)$ by total variation.

For coverage report those labels in $S$ whose row partners belong
to the reported set. Their diameter is at most $c+o(1)$. Eventually
it is at most $c$, because the fixed finite list of distances
strictly greater than $c$ has a positive gap from $c$ if nonempty.
Coverage at the matched truths is preserved.

For estimation put $S$ inside a ball of radius $R>0$ about the
origin. Replace row actions farther than $2R+2$ from the row center
in magnified units by the center. This cannot increase loss on the
list for large $j$. Round remaining actions to a finite net with
mesh tending to zero and use a matched limit action for each net
point. Distances to the listed truths change by at most $o(1)$
after clipping, uniformly. Nearest-net choices with fixed tie
breaking are Borel. Extract a weakly converging subsequence of
the resulting joint laws under $M$. For any $\gamma>0$ the loss
$\ell((d(x,a)-\gamma)_+)$ is lower semicontinuous and eventually
bounded by the row loss after simulation. The same argument with
densities as above bounds its limiting risk by $L_P(\delta)$
for every $x\in S$. Let $\gamma\downarrow0$ using lower
semicontinuity and monotonicity. The limiting rule therefore has
risk at most $L_P(\delta)$ on $S$. By (2) this proves the lower
bound for each $V$ and hence for their supremum.

## Two uses of a preliminary estimate

The geometric assumption has two consequences. First, every
sequence of magnified problems admits a further joint limit by
[compactness](tangents.md#compactness-theorem). Second, there
are finite-valued estimates $\widehat Q_m$ with
$$
 \sup_{m\ge1}\sup_{Q\in X} E_Q[\sqrt m\,H(Q,\widehat Q_m)]\le C_X
 <\infty.                                                         \tag{3}
$$
Indeed compactness supplies a fixed finite cover for large radii,
so doubling extends to all radii after increasing the constant.
Iteration gives a polynomial local packing bound. Integrate the
[finite net testing bound](../evaluations/2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound),
whose tail is summable. For the pairwise contrasts choose
densities relative to a positive probability mixture over a
countable Hellinger-dense list in the compact model. Total
variation continuity gives domination of every truth. Choose
finite nonnegative versions and put the contrast equal to zero
where both densities vanish. This gives the same bounded statistic
for all testing comparisons, including off the pair's supports.

We use (3) both to locate the truth and to compare experiments
of slightly different sizes. Given $m$ observations, append $b$
conditionally iid draws from $\widehat Q_m$. The total variation
distance from $m+b$ real observations is bounded uniformly by
$$
 E_Q\operatorname{TV}(\widehat Q_m^{\otimes b},Q^{\otimes b})
 \le \sqrt{2b}\, E_Q H(Q,\widehat Q_m)
 \le C_X\sqrt{2b/m}.                                               \tag{4}
$$
The first step conditions on the actual observations, whose law is
unchanged. The next uses affinity tensorization. Finite range makes
the simulation measurable. This bound permits a small sample size
increase in the proof. In particular we can pay for a **strict**
amount of slack in an exact diameter constraint.

## Transferring decisions on a bounded ball

Let $\mathcal E_{N_j}(S_j)\to V=(T,d,o,F)$, and suppose
$N_j/n_j\to\lambda>1$. Use $N_j$ observations but assess loss in
the **smaller** metric $d_{n_j}$. For any fixed $R$ the minimax
risk on the $d_{N_j}$ ball of radius $R$ about $S_j$ then satisfies
$$
 \limsup_j\ \inf_{\delta}\sup_{d_{N_j}(Q,S_j)\le R}
 E_{Q^{\otimes N_j}}[\text{loss in }d_{n_j}]\le r(V).              \tag{5}
$$
The same upper bound holds for any sequence $S_j\to P$ with
$r(V)$ replaced by $B(P)$, by extracting a limit on any offending
subsequence.

To see (5), simulate $V$ with the common forward kernel and apply
its minimax rule. The simulation error is uniform on the ball.
Write $s_j=\sqrt{n_j/N_j}\to s<1$.

* For an estimate in $T$, clip to the origin beyond $2R+2$ and
  round the remaining action to a vanishing finite mesh before
  matching back to the row. At a label $x$ matched to $Q$, the
  resulting error distance in $d_{n_j}$ is at most
  $s_j(d(x,a)+o(1))$ for the original estimate $a$. For distances
  bounded away from zero this is eventually at most $d(x,a)$.
  For distances near zero use continuity of $\ell$ at zero. The
  possible increase in loss tends uniformly to zero, including
  when $\ell$ has jumps at positive distances.
* For coverage, take a finite $\epsilon_j$ net in the closed row
  ball of radius $R$, with $\epsilon_j\downarrow0$. Match each net
  point $q_i$ to $x_i$. For a reported limit set $C$, keep indices
  with $d(x_i,C)\le\epsilon_j+\zeta_j$, where $\zeta_j\to0$ bounds
  distortion. Use infinite distance to the empty set. Return the
  union of the closed $d_{N_j}$ balls of radius $\epsilon_j$ about
  the kept $q_i$. These selections are measurable since hitting a
  compact ball is a closed condition. If $x\in C$, a net point
  within $\epsilon_j$ of $Q$ is kept, so the returned set contains
  $Q$. Its $d_{n_j}$ diameter is at most
  $s_j(c+4\epsilon_j+3\zeta_j)$ by the triangle inequality.
  Eventually this is at most $c$ for **every** report.

Both transfers use only finite choices of action matches fixed
before sampling. The match used to check risk at a particular truth
is never an input to the procedure.

## Why growing neighborhoods are allowed

The next step removes any restriction on the speed at which a patch
shrinks. Let $Y_n\subset X$ be nonempty with
$\sup_{Q\in Y_n}H(Q,P)\to0$. Use $k_n$ observations where
$k_n/n\to1$, keeping the loss in $d_n$.
Then
$$
 \limsup_n\inf_{\delta}\sup_{Q\in Y_n}
 E_{Q^{\otimes k_n}}[\text{loss in }d_n]\le B(P).                  \tag{6}
$$
In particular the magnified diameter of $Y_n$ may diverge.

**Proof.** Fix $0<\tau<1/4$ and $\beta>0$. For this bound alone,
use $\lfloor\tau n\rfloor$ observations to get a pilot center $S$
from (3). With probability at least $1-\beta$ the true law is in
the $d_N$ ball of some fixed radius $R=R(\tau,\beta)$ about $S$,
where $N=\lceil(1+\tau)n\rceil$. This follows by Markov's inequality.
Use the remaining $m=k_n-\lfloor\tau n\rfloor$ observations to
simulate $N$ by (4), independently of the pilot. For every possible
pilot center preselect a nearly minimax $N$-sample rule for this
ball, assessed in $d_n$. Finitely many choices suffice.

On good pilot outcomes only centers within $R/\sqrt N$ of $Y_n$
can be selected. All such centers approach $P$. Thus the worst
of their ideal ball risks has limit superior at most $B(P)$ by
(5). Conditional on each pilot choice the fresh data retain their
original law. The resulting limit superior of the patch risk is at
most
$$
 B(P)+\beta+C_X\sqrt{4\tau/(1-\tau)}.
$$
First let $\beta$ and then $\tau$ decrease to zero. The radius
was fixed during every limit over sample size. This proves (6).
The proof uses an inner pilot to bound the value of a decision
problem. The procedure below can simply use that problem's own
minimax rule.

## One rule, independent of the center

Use $m=\lfloor\sqrt n\rfloor$ observations for a pilot from (3).
For each possible pilot value $S$ put
$$
 Y_n(S)=\{Q:H(Q,S)\le m^{-1/4}\}.
$$
On the remaining $k_n=n-m$ observations use a minimax rule on
$Y_n(S)$ with loss still measured in $d_n$. For finitely many
initial sample sizes any admissible rule will do. The probability
of missing the patch is at most $C_Xm^{-1/4}$, uniformly.

For any sequence $Q_n\to P$, all patches containing $Q_n$ lie
within $2m^{-1/4}$ of $Q_n$. Choose a worst such patch among the
finite pilot possibilities. Equation (6) bounds its limiting upper
risk by $B(P)$. Conditional on the pilot there is no change in the
distribution of the remaining observations. Charging one on a miss
gives $\limsup_n R_n(Q_n,\delta_n^*)\le B(P)$. Neither the pilot
nor the patch rules use $P$, a rate of approach, or the limit
experiment. This proves simultaneous attainment.

The construction uses exact statistical decision problems on the
patches. It is an existence result. Computing the kernels, solving
those problems efficiently and establishing any corresponding
claim for maximum likelihood are separate tasks.

## The price of a hard diameter cap

Write $B(P,c)$ for the coverage problem. The curve is nonincreasing
and **continuous in positive diameter, uniformly in the center**.
More precisely, for $0<c<c'$,
$$
 0\le B(P,c)-B(P,c')
 \le \sqrt2 C_X\sqrt{(c'/c)^2-1}.                                  \tag{7}
$$
Run the optimal sequence for $c'$ at sample size
$N=\lceil n(c'/c)^2\rceil$ by simulating the missing observations
from $n$ using (4). Every output has diameter at most
$c'/\sqrt N\le c/\sqrt n$. Along any truths approaching $P$, the
ideal $N$-sample risk has limit superior at most $B(P,c')$.
Apply the lower bound for $c$ to this simulated procedure.
Also $B(P,c)\to0$ as $c\to\infty$ uniformly, by a ball of radius
$c/(2\sqrt n)$ about (3). Neither conclusion requires continuity
of the minimax risk of each individual limit as a function of $c$.

For a fixed $c$, one can use **finite** decision problems to
approximate the patch rule. In each compact patch take a finite
$\epsilon_n$ net in $d_n$ with $\epsilon_n\downarrow0$ and
$2\epsilon_n<c$. Solve the decision problem on the net, reporting
subsets of net diameter at most $c-2\epsilon_n$. Enlarge each
reported point by its closed $d_n$ ball of radius $\epsilon_n$.
This costs at most $\sqrt2\epsilon_n$ extra noncoverage relative
to the net risk by comparison to a nearest truth, and preserves
the cap. The net risk is no greater than the patch minimax risk
at any fixed $c'<c$ eventually, by intersecting reports with the
net. Use (6), then (7) as $c'\uparrow c$. Thus these rules also
attain $B(P,c)$ simultaneously. Only the truth and action lists
have been made finite. Integrating likelihoods or sampling from
the decision kernel may still be expensive.

## Choosing the diameter without knowing the center

Fix $0<\alpha<1$. Define two local thresholds
$$
 c_-(P)=\inf\{c>0:B(P,c)\le\alpha\},\qquad
 c_+(P)=\inf\{c>0:B(P,c)<\alpha\}.
$$
Both are finite. They agree unless the curve has a nontrivial
plateau at $\alpha$.

**Honest adaptive sets.** There exists one sequence of sets $C_n$
with finite-sample coverage
$$
 \inf_{Q\in X} \Pr_{Q^{\otimes n}}\{Q\in C_n\}\ge1-\alpha
 \qquad\text{for every }n,
$$
such that for every $P$ and every $c>c_+(P)$,
$$
 \lim_{\eta\downarrow0}\limsup_n\sup_{H(Q,P)\le\eta}
 \Pr_{Q^{\otimes n}}\{\sqrt n\,\operatorname{diam}_H C_n>c\}=0.      \tag{8}
$$
Conversely any sequence with uniform asymptotic coverage at least
$1-\alpha$ has the left side of (8) at least
$(B(P,c)-\alpha)_+$ for every $c>0$. In particular a smaller
threshold than $c_-(P)$ is impossible. At a common threshold this
is a sharp result for diameter in probability, with no assertion
of attainment at the exact cutoff or of optimal expected diameter.

**Construction.** Use the same outer pilot and patches as before.
Take a deterministic upper bound $\beta_n\to0$ on the miss probability
from (3). When $\beta_n\ge\alpha$ or there are no remaining
observations, report $X$. Otherwise, for each possible pilot center
choose the smallest $c$ on the grid $j/n$, $1\le j\le\lceil n\sqrt n\rceil$,
whose remaining-sample patch minimax noncoverage with cap $c$ in
$d_n$ is at most $\alpha-\beta_n$. Use a minimax rule at that cap.
The largest choice permits $X$ since $H\le1$, and attainment follows
from the compactness proof. Conditional coverage on good patches
and the miss bound give the finite-sample assertion.

For $c>c_+(P)$ choose $0<c'<c$ with $B(P,c')<\alpha$.
Along any truths approaching $P$, every good pilot patch eventually
admits the first grid point above $c'$. Otherwise select bad patches
along a subsequence and apply (6) at $c'$, contradicting the strict
margin. This proves (8). The construction uses the model and a
valid pilot error bound, without evaluating either threshold.

**Converse.** Replace any report exceeding the cap by the empty
set. The increase in noncoverage is bounded by the probability
of replacement. Apply the lower bound at $c$ and the assumed
coverage. This also explains why uniform coverage alone cannot
certify a small reported set.

## A solvable nonregular model

Let one observation be the random interval $[t-E_1,t+E_2]$ with
independent unit exponentials and $0\le t\le1$. For the laws $P_t$,
$H^2(P_t,P_u)=1-e^{-|t-u|}$. This is a compact doubling model since
$H$ is comparable to $\sqrt{|t-u|}$ here. The [intersection reduction](stability.md#exact-reduction-of-the-observations)
gives an exact observation of the same kind on labels $h=n(t-t_n)$
by subtracting $t_n$ and multiplying by $n$. The limiting distance
is $\sqrt{|h-k|}$. At interior laws the full line occurs. At an
endpoint it still occurs by taking centers approaching the endpoint
more slowly than $1/n$, for example $t_n=1/\sqrt n$ at zero.

On the line, a diameter cap $c$ allows an ordinary interval of
length $c^2$. Centering it at the observed midpoint gives error
$e^{-c^2}$ since $E_1-E_2$ is standard
Laplace. For a uniform prior on $[-M,M]$ the posterior is uniform
on the intersection with the observed interval. The probability
of clipping tends to zero as $M\to\infty$. Without clipping, no
report covers posterior mass greater than
$\min(1,c^2/(E_1+E_2))$. Its expectation is $1-e^{-c^2}$ by
integrating the gamma density $s e^{-s}$. This is the
[random interval minimax calculation](../evaluations/2026-12-14-geometry-tukey.md#4-optimal-risk-and-fixed-length-inference)
in intrinsic units. It supplies the lower bound at every law.

In the original sample, intersect the observations and take its
midpoint. Report a closed interval of length $c^2/n$ about that
midpoint, clipped to $[0,1]$ and mapped to laws. Its Hellinger
diameter is at most $c/\sqrt n$ by $1-e^{-x}\le x$, and the error
is exactly $e^{-c^2}$ at every truth and every sample size. Thus
$$
 B(P_t,c)=e^{-c^2},\qquad c_-(P_t)=c_+(P_t)=\sqrt{\log(1/\alpha)}.
$$
At 95 percent coverage the sharp asymptotic Hellinger diameter
constant is about $1.731$. The explicit rule has exact coverage
for every $n$. The minimax assertion concerns the asymptotic
criterion, since clipping and finite-sample metric curvature can
affect the optimal finite-sample diameter.

**A check by finite configurations.** Give $m$ equally spaced labels
on the limit line equal prior probabilities, with spacing $s>0$.
An ordinary length cap $L$ allows $K=\lfloor L/s\rfloor+1$
consecutive labels. The exact optimal Bayes error is
$$
 \frac{(m-K)_+}{m}e^{-Ks}.
$$
Indeed all compatible labels have the same interval density.
If there are $b$ compatible labels they are consecutive and a
best report misses $(b-K)_+$ of them. This equals the number of
compatible pairs $i,i+K$. Integrate this count against the common
density divided by $m$. Each pair contributes $e^{-Ks}/m$ because
the interval under one label covers the other with that probability.
This proves the formula, including ties at the diameter cutoff.

The same check bounds the actual sample minimax error $M_n(c)$.
In the labels $h=nt\in[0,n]$ the full Hellinger cap allows ordinary
length $L_n=-n\log(1-c^2/n)$ when $c^2<n$. For $L_n<n$,
$$
 (1-L_n/n)e^{-L_n}\ \le\ M_n(c)\ \le\ e^{-L_n}.
$$
The lower bound uses the grid formula with $s=n/(m-1)$ and
$m\to\infty$. The upper bound uses the full allowed length about
the observed midpoint, intersected with the model. When the cap
covers the whole model the minimax error is zero. At $c^2=\log 20$
and $n=100$ the bounds are approximately $0.04631$ and $0.04776$.
They both tend to $0.05$.

Run `python3 dev/research/geometry/check_decisions.py` from the
repository root. The [check](check_decisions.py) enumerates the
left and right counts of compatible neighbors independently using
truncated geometric probabilities. It verifies the Bayes formula
in rational arithmetic for 195 combinations of grid size, spacing
and cap, and evaluates the finite-sample bounds in floating point.

## The range of risks for prescribed configurations

There is a simpler question when the statistician is told a list
of hypotheses in advance. Here one can recover the **whole range**
of limiting optimal risks. Each finite decision problem can use
its own rule, unlike (1).

Fix $m$ ordered labels, a finite action set and a loss matrix in
$[0,1]$. Let $v$ be either optimal Bayes risk with a fixed prior
or minimax risk over the labels, allowing randomization. Prescribe
a distance matrix $D$ on these labels. In the sample, take all
sequences of lists with first law approaching $P$, sample sizes
diverging and matrices of $\sqrt n H$ distances converging to $D$.
Then the possible subsequential limits of $v$ are exactly
$$
 \left\{v(F_{x_1},\ldots,F_{x_m}):
 (T,d,o,F)\in\mathcal A(P),\quad x_1=o,\quad d(x_i,x_j)=D_{ij}\right\}.
$$
This set is compact and, if nonempty, has a best and a worst
element. The statement allows vanishing slack in the distance
constraints. Requiring exact distances in each sample can leave
no admissible list.

**Proof.** Extract a joint limit at the first law and match all
list members in one bounded ball. Properness gives a subsequence
on which every partner converges. Their limiting distances are
the prescribed ones. The two simulations and the total variation
modulus of the limit laws show that the value changes by $o(1)$,
by applying any rule after simulation. Conversely, match each
member of a prescribed limit list along a realizing sequence.
Closedness of the displayed set follows by choosing a realizing
sample list within $1/j$ in value, distances and first-law
proximity, at size at least $j$, for each member of a converging
sequence of values. This proves compactness.

For example, at zero in the [interval and Gaussian construction](accessible.md#complete-list-at-zero)
one may restrict the original labels to $[-1,1]$ without changing
local limits there. For equal-prior testing at intrinsic distance
one the [binary formula](accessible.md#a-difference-in-optimal-testing-error)
is increasing in the interval displacement, which ranges over all
of $[0,1]$ already among the linear splits. Thus the possible optimal
error probabilities are exactly
$$
 [\,\Phi(-\sqrt2),\, e^{-1}/2\,]\simeq[0.07865,0.18394].
$$
The metric of the pair is the same throughout.

**When connectedness gives an interval.** Exact configurations can
disappear under small changes of metric. For a continuous weight
$w$ in $[0,1]$ on distance matrices, vanishing when any distance
exceeds a fixed $R$, consider instead the supremum of $w(D)v$
over all lists rooted at the center, allowing repetitions. This
quantity is continuous in the pointed comparison. For lists of
nonzero weight, match the entire list on radius $R+1$. The change
in $v$ is bounded by the simulation error and the change in $w$
by uniform continuity on bounded matrices. Reverse the comparison
for the other inequality. Its possible limiting values therefore
form a closed interval by [compactness and connectedness](accessible.md#why-the-collection-is-connected).
The same argument applies to an infimum of $1-w(D)(1-v)$.
Connectedness alone does not justify that argument for a hard
equality constraint on the distances.

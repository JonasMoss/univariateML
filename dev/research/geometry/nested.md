# The price of nesting confidence sets

[Programme](README.md) · [Functional theorem](functionals.md) ·
[One point estimate](precision.md) · [Location experiments](nested-location.md) · 14 December 2026

An analyst may want to publish the whole confidence curve. If a
wider report is requested, can every value already included stay
in the report, with no loss in the best guaranteed coverage?

**Yes exactly when each accessible experiment admits one joint
rule meeting the coverage bounds at its limiting law.** Under the
hypotheses below there is no additional asymptotic penalty for
an unknown center. If the answer is no, some finite list of truths
and widths witnesses a positive loss. The [iid example](nested-location.md#the-same-hellinger-geometry-with-opposite-answers)
shows that this really happens and that all pairwise Hellinger
distances together cannot decide the question.

## Criterion and scope

Use the [coverage setting](functionals.md#what-to-retain) of the
functional theorem. Observations are iid on a standard Borel space.
The space of laws $X$ is Hellinger-compact and uniformly locally
doubling. The target $\tau$ is continuous into a metric space and
we may work in the compact image $Y=\tau(X)$. For the positive
continuous normalizers $a_n$ assume [conditions 1–3](functionals.md#conditions-on-the-scale),
including strict growth under any fixed increase in sample size
by a factor greater than one. Estimating the law itself is included
by taking $\tau(Q)=Q$ and $a_n=\sqrt n$.

One randomized procedure returns a nested family of closed sets,
possibly empty, with $C_n(c)\subseteq C_n(d)$ for $0<c<d$ on
each realization. The index $c$ is a **diameter budget**, in
normalized target units. At truth $Q$ success means
$$
 \tau(Q)\in C_n(c),\qquad a_n(Q)\operatorname{diam}C_n(c)\le c.
$$
When the scale is known and common we can impose the cap on every
outcome, as shown below. For a truth-dependent scale this is a
joint coverage and size guarantee. A miss can include excessive
diameter. In particular the procedure need not know $a_n(Q)$.

Write $L_P(C,c)$ for the local worst failure probability
$$
 \lim_{\epsilon\downarrow0}\limsup_n
 \sup_{H(P,Q)\le\epsilon}\Pr_Q\{\text{failure at }c\}.
$$
Let $B(P,c)$ be the [best separate bound](functionals.md#a-simultaneous-decision-theorem)
for this problem at budget $c$. It is the supremum of the separate
minimax failure probabilities over accessible limits
$V=(T,d,o,F,D,g)\in\mathcal A_{\tau,a}(P)$. Here $F_x$ is the
observation law, $D$ measures target distance in center units,
and $e^{g(x)}$ converts center units to truth units.

### Encoding a nested report

For each positive rational $c$ mark a closed set $S_c$ of labels
where success is claimed. Require
$$
 e^{g(x)}D(y,z)\le c
 \quad(x\in S_c,\ y\in S_b,\ z\in S_d,\ b,d\le c).                 \tag{1}
$$
All budgets in (1) are positive rationals. Take $K$ to be one
kernel into this space of lists. Put
$R_V(K,x,c)=\Pr_{F_x,K}\{x\notin S_c\}$.

**Why the earlier sets matter.** At the sample level use (1)
with left side $a_n(x)\rho_Y(\tau(y),\tau(z))$. On any finite list
of budgets take $S_c$ to be the truths where the actual report
succeeds. All earlier successful target values must still be in
the report at $c$, proving (1). Conversely report
$$
 C(c)=\bigcup_{b\le c}\tau(S_b).
$$
These reports are nested and succeed at least on $S_c$. Compactness
gives closed images for finite lists. The success sets are closed
and the maps are measurable by the [single-report argument](functionals.md#a-simultaneous-decision-theorem).
For scalar targets one can take interval hulls at no diameter
cost. With a common scale the union always meets the cap even if
$S_c$ is empty, by considering the last nonempty set. With
truth-dependent scales the *reports* must be nested, while the
*success sets* need not be. Requiring nested success sets could
impose extra constraints.

In the limit the same interpretation works in the completion of
the metric quotient by $D=0$. Use the closure of the union of the
images of all $S_b$ for $b\le c$. Hitting an open set is measurable
by a countable union, since an open preimage in the proper label
space is a countable union of compact sets. Condition (1) still
bounds the diameter at each claimed truth. Conversely, for closed
nested reports in that space the sets of successful labels are
closed and measurable. Indeed diameter is measurable by testing
pairs of open balls, and hitting a compact label set with the
success set reduces to hitting its compact target image after
restricting the labels by the scale cutoff. For a random cutoff
one may first relax it by $1/k$, approximate from above by rational
cutoffs, and intersect using compactness. Empty sets have diameter
zero.

## The theorem

Let $\mathbb Q_+$ be the strictly positive rationals. Then
$$
 \begin{aligned}
 \Delta_{\rm nest}
 &:=\min_C\sup_{P\in X,\ c>0}\{L_P(C,c)-B(P,c)\}\\
 &=\sup_{P\in X}\sup_{V\in\mathcal A_{\tau,a}(P)}
 \min_K\sup_{x\in T,\ c\in\mathbb Q_+}\{R_V(K,x,c)-B(P,c)\}.
 \end{aligned}                                                     \tag{2}
$$
Thus the best procedure for the largest additive coverage
shortfall exists. Zero shortfall means simultaneous attainment
of every separate bound. Each limit may use its own rule and the
benchmark remains the envelope at $P$. An easier limit can have
slack. The sample statement covers each fixed positive budget.
It does not optimize over arbitrary shrinking budgets inside the
sample size limit.

**Compactness.** Compactify each closed-set coordinate by always
adjoining infinity in the one-point compactification of $T$,
using an isolated extra point if $T$ is compact. Use the product
of the compact hyperspaces for the countably many coordinates.
Any strict violation of (1) persists under approximation of the
three finite labels in the specified coordinates. Thus the allowed
space is compact metrizable. Containing a fixed label in a fixed
coordinate is closed. The [compact rule argument](decisions.md#finite-restrictions-suffice-for-the-lower-bound)
now gives the inner minimum and reduction to finite lists of
$(x,c)$ by the finite intersection property. A finite list of
coordinates satisfying (1) extends by empty marks elsewhere.
The right side is nonnegative by considering one budget at a time.

**Lower bound.** Fix one limit and a finite list of pairs. On a
realizing sequence choose one row partner per distinct label.
Simulate the sample rule with the common reverse kernel. Mark the
labels at exactly those listed pairs where their row partners
succeed. If a triple of marks violates (1), the strict gap
persists eventually at its row partners by joint convergence of
the scale and target distances. There are only finitely many
triples. Thus these marks are eventually admissible on every
outcome. Take a limit of the randomized rules with these finite
actions as in the [functional lower bound](functionals.md#proof-of-the-lower-bound).
Their failure probabilities on the list are bounded in the limit
by the respective $L_P(C,c)$. This proves the lower bound.

**Upper bound for finitely many budgets.** Write $D_*$ for the
right side of (2). Enumerate the positive rationals as $c_i$.
For $i\le j$ use the continuous majorants
$$
 b_{ij}(P)=\sup_{Q\in X}\{B(Q,c_i)-jH(P,Q)\}.
$$
They decrease to $B(P,c_i)$ for fixed $i$ by upper semicontinuity
in the center from single-budget attainment. We claim one nested
finite list has failure at most $b_{ij}(Q)+D_*+o(1)$ uniformly
over all truths and $i\le j$, for fixed $j$.

Use the [bounded ball transfer](functionals.md#proof-of-attainment)
with $N=\lceil\lambda n\rceil$ observations, $\lambda>1$, in $n$
units. Along centers converging to $P$ extract the joint limit
and simulate its one kernel in (2). For all budgets use the
same vanishing mesh net on the row ball and the same matches.
Mark a net point in coordinate $c_i$ if its matched label lies
within mesh plus distortion of $S_{c_i}$. Enlarge marked points
by the mesh in the row ball, just as for a single report. A
successful matched truth is covered by its coordinate. For any
triple of enlarged marks in (1), the corresponding limit labels
are uniformly close to a triple in the three specified sets.
Thus the row version in $N$ units is bounded by $c_i+o(1)$
uniformly, by bounded-ball convergence. In $n$ units this is at
most $u(c_i+o(1))\le c_i$ eventually for some $u<1$ by condition 3.
Here the finite list has strictly positive minimum. Return the
cumulative images. Simulation costs $o(1)$, and $b_{ij}(Q)$
converges uniformly on the ball to $b_{ij}(P)\ge B(P,c_i)$.

Compactness of centers makes this bound uniform on fixed-radius
balls by subsequence contradiction. Use the [pilot and sample extension](precision.md#proof)
with pilot fraction $\gamma$, $\lambda=1+\gamma$ and ball miss
probability $\beta$. Only one pilot, simulation and list are
drawn. Each subtracted $b_{ij}(Q)$ stays fixed under averaging
over the pilot. The additional cost is at most
$\beta+C_X\sqrt{4\gamma/(1-\gamma)}+o(1)$ uniformly. Send
$\beta,\gamma$ to zero and use near-minimizers of the finite-list
maximum excess. This proves the claim.

**All real budgets.** Increase $j=j(n)$ slowly enough for the
last remainder to be at most $1/j$. Return at $c$ the report at
the largest listed budget $d_j\le c$, or the empty set if none.
This defines a measurable nested step function. Success at $d_j$
implies success of that same report at $c$. Although $d_j$ changes
with $j$, the [uniform continuity of the separate bounds](functionals.md#honesty-when-the-scale-can-be-learned)
gives $\sup_Q |B(Q,d_j)-B(Q,c)|\to0$ for each $c>0$.
This continuity uses conditions 1–3 alone via sample extension.
The same comparison holds after taking the continuous majorants
with slope $j$. Bound the majorant for $c$ by one with fixed
smaller slope $k$, take the local upper limit at $P$, and then
send $k$ to infinity. This gives $L_P(C,c)\le B(P,c)+D_*$
as desired. This step avoids assuming that success for a given
truth is monotone in the budget when the scale varies.

**Real widths in a limit.** The rational constraint in (2)
also controls a single family at all real budgets. At irrational
$c$ use the closure of the union of earlier rational reports.
For rational $c_j\uparrow c$, infinitely many successes at $x$
imply success at $c$. Indeed a cofinal successful subsequence
contains the true target and its diameters in truth units are
at most $c$. Every pair in the union is contained in one such
report. Closure preserves the bound. The probability of this
limsup event is at least the limit superior of the individual
success probabilities. Continuity of $B(P,\cdot)$ proves the
claim without monotonicity of the success indicators.

## A finite obstruction test

For one limit take pairs $(x_i,c_i)$ and weights $w_i\ge0$
summing to one. Let $p_i=dF_{x_i}/dM$ for a positive probability
mixture of these laws. Call a subset $A$ of indices feasible if
$$
 e^{g(x_i)}D(x_j,x_k)\le c_i
 \quad\text{whenever }i,j,k\in A,\quad c_j,c_k\le c_i.
$$
Repetitions are allowed. The inner value of (2) is the supremum
over finite lists and weights of
$$
 \sum_i w_i(1-B(P,c_i))-
 \int\max_{A\text{ feasible}}\sum_{i\in A}w_i p_i(y)\,M(dy).       \tag{3}
$$
Indeed any report marks a feasible sublist. Each feasible sublist
can be marked by finite sets, which may also cover duplicate pairs.
The largest weighted success is therefore the pointwise maximum
shown, with measurable tie breaking. Apply [convex separation](precision.md#a-finite-test-without-symmetry)
to the upward closed risk region on the finite list, then use
compactness. Positive shortfall always has a finite witness.

## From widths to confidence levels

For a known common scale and $\Delta_{\rm nest}=0$, put
$B_*(c)=\max_P B(P,c)$. The nested procedure has limiting upper
worst failure $B_*(c)$ for each fixed $c$ by compactness and the
lower bound. This curve is continuous for $c>0$ and tends to zero
at infinity by the [functional theorem](functionals.md#honesty-when-the-scale-can-be-learned).
For any $0<\alpha<1$, use the generalized inverse
$\inf\{c>0:B_*(c)\le\alpha\}$ when positive. It gives asymptotic
coverage at least $1-\alpha$ and the smallest such fixed budget.
At inverse zero one can approach zero through positive budgets.
Using a common monotone inverse preserves nesting. Each level
has its own marginal guarantee. There is no claim of joint
coverage of the truth at all levels with a single probability,
or finite-sample exactness in general.

For unknown scales a bound on joint success does not supply a
data-based conversion to a prescribed physical diameter. This
is distinct from [learning the scale](functionals.md#honesty-when-the-scale-can-be-learned).

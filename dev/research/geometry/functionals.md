# Inference for a functional of a law

[Programme](README.md) · [Decision theorem for laws](decisions.md) ·
[Open threads](../../roadmap/2026-12-14-intrinsic-geometry.md#open-threads) · 14 December 2026

The same sample can tell us a lot about one target and very little
about another. A limiting experiment describes the observations.
To price a confidence set we must also know **which hypotheses
have different target values, and by how much**.

For example, normal observations with unit variance give exactly
the same local experiment whether we ask about the mean or its
square. Near a zero mean the first target changes on the
$n^{-1/2}$ scale and the second can change on the $n^{-1}$ scale.
One normalization can even vary appreciably across a single local
neighborhood. We keep that variation in the limit.

The [normal example](#squaring-a-normal-mean) explains why a
truth-dependent size guarantee needs care. The [endpoint example](#power-beta-with-a-moving-endpoint-and-unknown-shape)
shows how to use the theorem when estimating a nuisance parameter
changes the sharp diameter.

## What to retain

Use the same assumptions as the [law theorem](decisions.md#the-decision-theorem).
The model $X$ is compact in Hellinger distance and uniformly locally
doubling, observations are iid on a standard Borel space, and
$d_n=\sqrt n H$ with $H^2=1-\rho$. The target $\tau:X\to Y$ is
continuous into a metric space $(Y,\rho_Y)$. It must be single
valued on laws, including at aliases. For coverage take $Y=\tau(X)$, which is
compact. Intersecting reports with that image preserves coverage
and can only reduce diameter. For point estimation below we use
Euclidean targets with unrestricted Euclidean reports.

Choose positive continuous normalizers $a_n(Q)$ in inverse target
units. At a row center $P$ attach the following functions to the
[local experiment](tangents.md#start-with-the-laws).
$$
 \begin{aligned}
 D_{n,P}(Q,S)&=a_n(P)\rho_Y(\tau(Q),\tau(S)),\\
 g_{n,P}(Q)&=\log(a_n(Q)/a_n(P)).
 \end{aligned}                                                     \tag{1}
$$
For point estimation in $\mathbb R^k$ retain the vectors
$f_{n,P}(Q)=a_n(P)(\tau(Q)-\tau(P))$ in place of $D_{n,P}$.
Their distances give (1). The center sets the units in the proof.
The procedure will have no access to the true center.

A limit near $P$ uses $P_j\to P$ and $n_j\to\infty$. Along the
[same matches](tangents.md#comparing-neighborhoods-with-different-points)
that give metric and statistical convergence, require uniform
convergence on every bounded ball of both extra functions, using
all matched pairs for $D$. Denote the resulting collection by
$\mathcal A_{\tau,a}(P)$. A member has the form
$(T,d,o,F,D,g)$ or $(T,d,o,F,f,g)$, with $g(o)=0$. The limit
$D$ is a continuous pseudometric. Two laws can have zero target
distance yet give different observations. Keep both hypotheses.
The statistician may use the data to learn about nuisance parameters.

Even for Euclidean estimation, $D$ determines the centered vectors
up to an orthogonal change of coordinates. Since $f(o)=0$,
$$
 \langle f(x),f(y)\rangle
 =\tfrac12\{D(x,o)^2+D(y,o)^2-D(x,y)^2\}.
$$
Equality of these Gram matrices defines an isometry of the spans,
which extends to an orthogonal map of $\mathbb R^k$. Rotating the
reports with it preserves the losses below. The vector convention
just makes it easy to return answers in the original target units.

### Conditions on the scale

For each fixed $R$, uniformly over centers and all large $n$, assume

1. On $B_{d_n}(P,R)$ the functions $D_{n,P}$ and $|g_{n,P}|$ are
   bounded by a constant depending on $R$.
2. On the same ball,
   $D_{n,P}(Q,S)+|g_{n,P}(Q)-g_{n,P}(S)|\le\omega_R(d_n(Q,S))$
   for some nondecreasing $\omega_R(t)\to0$ as $t\downarrow0$.
3. For each fixed $\lambda>1$,
   $$
   \liminf_{n\to\infty}\inf_{Q\in X}
     \frac{a_{\lceil\lambda n\rceil}(Q)}{a_n(Q)}>1.                 \tag{2}
   $$

Only the first two conditions are needed for subsequential
compactness. For example if $\rho_Y(\tau(Q),\tau(S))\le C H(Q,S)^p$
for $p>0$, then $a_n=n^{p/2}$ satisfies all three. This check
alone gives no assurance that the limit target is nonconstant.

**Extraction.** Apply the [compactness theorem](tangents.md#compactness-theorem),
take row matches of a countable dense set including the origin and
extract converging values on these labels and pairs by a diagonal
argument. Euclidean vectors are bounded by comparison with the
origin. The common modulus extends the values continuously to each
closed ball, using a slightly larger ball for approximants. For $D$
use the triangle inequality in each coordinate. A finite net from
the dense list and the vanishing distortion then give uniform
convergence over *all* bounded matches. In particular the first
two conditions let us attach target information along a further
subsequence of every converging sequence of experiments.

## A simultaneous decision theorem

Choose one problem for the entire model. In both cases the scale
of the loss is evaluated at the **truth** $Q$.

* **Point estimation.** Report $b\in\mathbb R^k$ with loss
  $\ell(a_n(Q)\|b-\tau(Q)\|)$, for the same bounded nondecreasing
  lower semicontinuous $\ell$ continuous at zero as in the law
  theorem, with values in $[0,1]$. On a limit the loss at $x$ is
  $\ell(e^{g(x)}\|b-f(x)\|)$ in local units.
* **Coverage and size.** For $c>0$ a closed report $C$ succeeds
  when both $\tau(Q)\in C$ and $a_n(Q)\operatorname{diam} C\le c$.
  Pay one on failure and zero on success. With a known common
  scale this is equivalent to imposing the cap on every report,
  since oversized reports can be replaced by the empty set. With
  a truth-dependent scale it controls the joint event of covering
  and being small. It does not force small size on a miss.

For the second problem here is an equivalent formulation that
also defines the limit decision problem. Report a closed subset
$S$ of the **label space** and succeed at the labels it contains.
Admissibility means
$$
 e^{g(x)}D(y,z)\le c\qquad\text{for all }x,y,z\in S.                 \tag{3}
$$
Include the empty report. In the sample (3) means
$a_n(Q)\operatorname{diam}\tau(S)\le c$ for every $Q\in S$,
independently of which law sets the units in (1). From an admissible
sample report return $\tau(S)$, which succeeds at least on $S$.
Conversely take the set of all truths at which a target report
succeeds. This is closed and satisfies (3). These maps are measurable
on compact spaces of closed sets. Indeed the image map is continuous,
and the success-set map has a closed membership graph by continuity
of diameter on nonempty compact sets. Hitting a compact set is
therefore closed by projection, and open sets are countable unions
of compact sets. Give the empty report its own isolated point in
these compact sample spaces.

Write $r(V)$ for the minimax risk on the entire limit, with randomized
rules, and put
$$
 B_{\tau,a}(P)=\sup_{V\in\mathcal A_{\tau,a}(P)}r(V).
$$
Use $B_{\tau,a}(P,c)$ when displaying the cap. With $R_n$ the
chosen expected sample loss, set
$$
 L_P(\delta)=\lim_{\eta\downarrow0}\limsup_n
      \sup_{H(Q,P)\le\eta} R_n(Q,\delta_n).
$$

**Theorem.** Under conditions 1–3 every rule sequence has
$L_P(\delta)\ge B_{\tau,a}(P)$ at every $P$. For each problem
there is a single randomized sequence with equality simultaneously
at every $P$. The global minimax limit superior is consequently
$\max_P B_{\tau,a}(P)$ as in the [law theorem](decisions.md#the-decision-theorem).
No pointwise uniqueness of the limit is required.
For point estimation the [all-precisions theorem](precision.md)
determines when one sequence can attain these bounds for every
absolute-error threshold simultaneously. For coverage the
[nesting theorem](nested.md) gives the cost of requiring reports
to grow by inclusion across all diameter budgets.

### Proof of the lower bound

The [compact rule argument](decisions.md#finite-restrictions-suffice-for-the-lower-bound)
applies with the following changes. For coverage the space of
closed label sets is compact by adjoining infinity to the proper
space $T$ and always including that point in the compactified
report. Require (3) only of finite points. Any violating triple in
a limiting report can be approximated simultaneously by triples in
the preceding reports. Thus admissibility is closed, even if some
admissible sets are unbounded in $d$. The loss at a fixed label is
lower semicontinuous. For point estimation compactify $\mathbb R^k$
by one point, assigning it loss $\sup\ell$. It can be replaced
by zero. The same disintegration and finite intersection argument
gives minimax attainment and equality with the supremum over finite
truth lists, retaining the full action space.

Fix one such list in a realizing limit. Simulate the sample by the
reverse kernel. For coverage, keep the labels whose matched laws
belong to the sample success set. Every retained triple satisfies
(3) up to $o(1)$. Since the list is fixed and finite, every strict
violation has a positive gap and is eventually impossible. This
gives the lower bound for that list, including at exact equality.

For estimation transform any sample estimate to
$a_{n_j}(P_j)(b-\tau(P_j))$. On the finite list all normalized
target vectors are uniformly bounded. Clip actions outside a
sufficiently large ball to zero without increasing loss there.
The scaled errors on this ball converge uniformly to the errors
in the limit problem for corresponding actions and labels.
Extract a weak limit of rules as in the law proof, first testing
with $\ell((e^{g(x)}\|b-f(x)\|-\epsilon)_+)$ and then sending
$\epsilon\downarrow0$. This proves the lower bound on the list.
Take the supremum over lists and then limits.

### Proof of attainment

It suffices to prove the [bounded ball transfer](decisions.md#transferring-decisions-on-a-bounded-ball).
Use $N=\lceil\lambda n\rceil$ observations for fixed $\lambda>1$
and assess risk in the units for $n$. Take a converging sequence
of these $N$-row problems including their functions (1), centered
at laws $P_j\to P$. Write $u<1$ for an eventual uniform upper bound
on $a_n(Q)/a_N(Q)$ from (2). On a fixed radius $R$ in $d_N$,
simulate the limiting observation by the common forward kernel and
apply its minimax rule. This costs $o(1)$ in risk.

For estimation clip the limit action to zero outside twice a bound
for the local target vectors plus one. Return
$\tau(P_j)+b/a_N(P_j)$ for the clipped action $b$. The error in
$n$ units at $Q$ matched to $x$ is bounded by
$$
 u\{e^{g(x)}\|b-f(x)\|+o(1)\}
$$
uniformly. Away from zero the slack prevents an increase for any
nondecreasing loss. Near zero use continuity at zero.

For coverage take an $\epsilon_j$ net of the closed row ball,
$\epsilon_j\to0$. Match the net points $Q_i$ to labels $x_i$.
Keep $i$ when the reported set meets the closed $d$ ball about
$x_i$ of radius $\epsilon_j+\zeta_j$, where $\zeta_j\to0$ bounds
the distortion. Return the union of the closed $d_N$ balls of
radius $\epsilon_j$ about retained $Q_i$, intersected with the
original row ball, as a label report. Hitting a compact ball is
a measurable condition. If the limit report contains $x$ matched
to $Q$, this union contains $Q$.

Every included row point has a matched label within
$2\epsilon_j+2\zeta_j$ of some point in the limit report. All
these points lie in a fixed larger ball. By convergence of (1)
and uniform continuity of the limiting functions there, for every
included triple $Q,Q',Q''$,
$$
 a_N(Q)\rho_Y(\tau(Q'),\tau(Q''))\le c+o(1).
$$
The error is uniform over reports and triples. Replacing $N$ by
$n$ in the normalizer gives at most $u(c+o(1))\le c$ eventually.
Thus the union satisfies the sample constraint, and its target
image gives a valid report. The match of the true law is only
used to verify the risk.

For any sequence of centers tending to $P$, extraction now bounds
the limit superior of these bounded-ball minimax risks by
$B_{\tau,a}(P)$. The rest of the proof uses two facts independent
of the target.

1. On any patch shrinking to $P$ in Hellinger distance and with
   $k_n/n\to1$ observations, the minimax risk in $n$ units has
   limit superior at most $B_{\tau,a}(P)$. Use the
   [growing neighborhood proof](decisions.md#why-growing-neighborhoods-are-allowed)
   with an inner pilot of size $\lfloor\gamma n\rfloor$ and
   $\lambda=1+\gamma$. Simulating the missing observations costs
   $O(\sqrt\gamma)$ uniformly by the [sample size bound](decisions.md#two-uses-of-a-preliminary-estimate).
   First take the sample size limit with a fixed ball covering
   the pilot error except with probability $\beta$. Then let
   $\beta,\gamma$ tend to zero.
2. Use the [outer pilot procedure](decisions.md#one-rule-independent-of-the-center)
   with these target-specific patch minimax rules. Every good patch
   for truths approaching $P$ shrinks to $P$, and the pilot miss
   probability tends to zero uniformly. This gives a single sequence
   attaining the bound. No unknown normalizer is needed as an input.

### Honesty when the scale can be learned

For any positive $c$ the curve $B_{\tau,a}(P,c)$ is continuous
in $c$, uniformly in $P$. Indeed fix $\lambda>1$ close to one.
By (2), for all large $n$ a rule at sample size
$N=\lceil\lambda n\rceil$ with cap $c'$ succeeds also in $n$
units at cap $c$ whenever $1<c'/c$ is sufficiently close to one.
Simulate the missing observations as above. The change in optimal
risk is at most $\sqrt2 C_X\sqrt{\lambda-1}$ in the limit, with
$C_X$ from the pilot bound. Let $\lambda$ decrease to one.
The curves tend uniformly to zero as $c\to\infty$. A fixed large
$d_n$ ball around the preliminary estimate covers with high
probability. On coverage the whole ball is within twice its radius
of the truth, so condition 1 bounds its scaled target diameter.

Suppose additionally that for each fixed $R$,
$$
 \sup_{d_n(P,Q)\le R}|\log(a_n(Q)/a_n(P))|\longrightarrow0.          \tag{4}
$$
This means $g=0$ on every limit. The [adaptive diameter theorem](decisions.md#choosing-the-diameter-without-knowing-the-center)
then holds with $a_n(Q)\operatorname{diam} C_n$ replacing
$\sqrt n\operatorname{diam}_H C_n$ and the two thresholds defined
from $B_{\tau,a}(P,c)$. In particular one procedure has coverage
at least $1-\alpha$ for every sample size and law. At each $P$,
for any $c>\inf\{s>0:B_{\tau,a}(P,s)<\alpha\}$ the probability of
exceeding $c$ in truth units tends to zero along every $Q_n\to P$.
For any uniformly asymptotically honest procedure the local worst
limit superior of that probability is at least
$(B_{\tau,a}(P,c)-\alpha)_+$ by the union bound and the lower theorem.

**Why the extra hypothesis matters.** Choose $R_n\to\infty$ so
slowly that (4) holds up to $2R_n$, with $R_n\le n^{1/4}$.
Take $\lceil n/R_n\rceil$ pilot observations and a patch of
$d_n$ radius $R_n$ around the estimate. The pilot miss probability
is at most $C_X/\sqrt{R_n}$ by (3) of the law theorem. The remaining
sample fraction tends to one. As in the adaptive proof choose the
smallest grid cap with patch minimax failure at most $\alpha$ minus
the miss bound, using the full target image for early samples.
The grid can have mesh $1/n$ and extend past
$\max_X a_n\,\operatorname{diam}\tau(X)$. Intersect every label
report with the selected patch before taking its target image.
This preserves success for truths in the patch. On a good pilot
outcome the normalizers throughout the patch differ from the
truth's by a factor $1+o(1)$. Thus (3) bounds the returned size
in truth units by the chosen cap times $1+o(1)$ even if the report
misses the target, as long as the pilot patch contains the truth.
The empty set has zero diameter.
The shrinking-patch bound gives the assertion by testing a strictly
smaller cap with a strict coverage margin. Without (4) the joint
success theorem still holds, but this last size argument need not.

## Squaring a normal mean

Let $X$ consist of $N(\mu,1)$ for $|\mu|\le1$, with target $\mu^2$.
Use $a_n(\mu)=n/(1+\sqrt n|\mu|)$. This is the reciprocal of the
order of the target oscillation at sampling distance, since a move
of size $n^{-1/2}$ changes the square by at most
$2|\mu|/\sqrt n+1/n$ and a suitable move attains this order.

Set $s=\sqrt n\mu$, $h=\sqrt n(\mu'-\mu)$. On this local scale
the sufficient observation is $N(h,1)$ and the distance tends to
$|h-k|/\sqrt8$, since $H^2=1-e^{-(\mu'-\mu)^2/8}$. The exact
extra functions are
$$
 f_s(h)=\frac{2sh+h^2}{1+|s|},\qquad
 e^{g_s(h)}=\frac{1+|s|}{1+|s+h|}.
$$
Both $f_s$ and $g_s$ are uniformly bounded and Lipschitz on bounded
$h$ sets, using $\big||s+h|-|s+k|\big|\le|h-k|$ for the log ratio.
Bounded magnified distances force bounded $h$ and control $|h-k|$
there. Also $a_N/a_n\ge\sqrt{N/n}$ for $N\ge n$. The theorem applies.
At zero the limits correspond to all $s\in\mathbb R$ and the two
limits as $s\to\pm\infty$, with $f_s(h)\to\pm2h$ and $g_s(h)\to0$
in the latter cases. The observation always stays the same.
At $s=0$ the target is quadratic and condition (4) fails.

**A real obstruction.** For any $0<\alpha<1$, no uniformly
asymptotically honest sets for $\mu^2$ can have
$\Pr_0\{n\operatorname{diam} C_n\le c\}\to1$ for a finite $c$.
The scaled diameters can still be tight. For example, squaring all
values in an ordinary Gaussian interval gives that order at zero.

To prove the obstruction, the event of exceeding $c$ must also
have vanishing probability at each fixed $\mu=h/\sqrt n$.
Indeed its probability there is bounded by $e^{h^2/2}$ times the
square root of its probability at zero, by Cauchy–Schwarz with
the Gaussian likelihood ratio. Choose $m$ with $m(1-\alpha)>1$.
Take $m$ distinct positive $h_i$ in a short interval $[H,H+\delta]$,
equally spaced. Choose $\delta$ so small that the total variation
distance between $N(h_i,1)$ and $N(H,1)$ is below
$1-\alpha-1/m$, with a strict uniform margin. Now take $H$ so
large that the squares are pairwise separated by more than $c$.
Under the common truth $H/\sqrt n$, uniform honesty and the total
variation bound imply that the expected number of $h_i^2/n$
covered eventually exceeds one by a fixed positive margin.
Yet with probability tending to one at most one is covered and
the count is bounded by $m$. This is a contradiction.

Thus the distinction between joint success and size on all outcomes
cannot simply be dropped. At zero the natural scale is $n$ even
though no fixed finite multiple of $1/n$ gives the latter guarantee.

The [expected diameter calculation](expected-diameter.md#squaring-the-usual-interval)
solves a different size criterion, charging on all outcomes. It
uses the exact reciprocal modulus, whose constants differ from
the illustrative normalization above.

## Power beta with a moving endpoint and unknown shape

Consider the [power-beta model](../evaluations/2026-12-14-geometry-edge.md#power-beta)
on a nondegenerate compact rectangle of log endpoints $\xi=\log b$
and shapes $q\in[L,U]$ with $1<L<2<U$. We want **log endpoint**
diameter. Use the [transition normalization](../evaluations/2026-12-14-geometry-transition.md#the-model-and-the-interval)
for $n\ge2$,
$$
 a_n=r_n(q)=\sqrt{nJ_n(q)},\qquad
 J_n(q)=q\int_{n^{-1/q}}^1 x^{q-3}\,dx .
$$
Take any positive constant at $n=1$. At fixed shape the three
orders for diameter are $n^{-1/q}$ below two,
$1/\sqrt{n\log n}$ at two and $1/\sqrt n$ above two. The integral
also specifies the scale between those regimes.

**Checking the conditions across the rectangle.** Compactness and
doubling follow from the [joint metric and packing bounds](../evaluations/2026-12-14-geometry-testing.md#endpoint-packing-bound).
For $t=|\xi'-\xi|$ small put $K_q(t)=1+\int_t^1 x^{q-3}\,dx$.
Those bounds give $H^2\asymp(q'-q)^2+t^2K_q(t)$ uniformly. Also
$K_q(1/r_n)\asymp J_n$ and
$n t^2 K_q(t)\gtrsim(r_n t)^\kappa$ for $r_n t\ge1$ and small $t$,
for some $\kappa>0$, by the
[uniform diameter proof](../evaluations/2026-12-14-geometry-power-calibration.md#uniform-diameter-proof).
Hence $r_n t$ is bounded on magnified balls. For $r_n t\le1$,
monotonicity gives $n t^2 K_q(t)\gtrsim(r_n t)^2$. Together these
give the required modulus for pairs at small magnified distance
using the scale of the first member of the pair.

To translate to the center's scale, write
$J_n(q)=\log n\int_0^1 \exp(-(1-2/q)u\log n)\,du$.
The log derivative of $r_n$ in $q$ has absolute value at most
$(\log n)/L^2$. On a fixed magnified ball the shape changes by
$O_R(1/\sqrt n)$, giving (4) and the common modulus for $g$.
Compact identifiability ensures these small-distance bounds apply
eventually throughout each such ball. Lastly $J_n$ increases in
$n$, proving (2) by $r_N/r_n\ge\sqrt{N/n}$.

**Sharp diameter at and above shape two.** At every law in the
rectangle with shape $q_*\ge2$, including its edges,
$$
 B_{\tau,a}(P,c)=2\Phi\!\left(-\frac{c}{2(q_*-1)}\right),\qquad
 c_\alpha(P)=2(q_*-1)\Phi^{-1}(1-\alpha/2).                        \tag{5}
$$
Here $\Phi$ is the standard normal distribution function. The
diameter is measured in $r_n(q)$ units at the moving truth.
With shape known at a fixed $q_*\ge2$, the factor $q_*-1$ in
(5) is replaced by one.

To verify this, take any approaching centers with shapes $q_n\to q_*$
and use coordinates $h=r_n(q_n)(\xi'-\xi_n)$ and
$v=\sqrt n(q'-q_n)$. All bounded metric balls have bounded
coordinates as just proved. On compact coordinate sets the
[experiment and metric theorem](../evaluations/2026-12-14-geometry-transition.md#local-experiment-and-metric)
gives a Gaussian observation with mean $(h,v)$ and covariance
$I_{q_*}^{-1}$ after an invertible linear transformation. Use a
slightly larger shape box in that theorem to allow our outer edges.
Approaches from below to two are covered by taking a shrinking
band containing the sequence. The limiting target is $h$ and
the weight is one. After extraction the rescaled sides of the
rectangle converge in the extended reals. The resulting closed
box, possibly unbounded, restricts the Gaussian experiment.
Indeed clipping coordinates to the nearby boxes gives uniformly
close matches on compact sets. The metric approximation and
Gaussian total variation continuity give the claimed pointed
convergence with slack at the outer radius. The full plane
occurs even at a corner by approaching from the interior with
clearances at least $n^{-1/4}$ on any active sides, since
$r_n\gtrsim\sqrt n$.

Inverting the information matrix gives marginal variance
$(q_*-1)^2$ for the first coordinate. The ordinary interval of
length $c$ centered there gives the asserted error on every
restriction. On the full plane take a uniform prior on
$[-M,M]^2$. The posterior is the Gaussian centered at the observation
truncated to that square. In expected total variation the truncation
cost goes to zero. The prior mass within $\sqrt M$ of its boundary
vanishes, and the Gaussian tails beyond $\sqrt M/2$ vanish for both
the observational noise and an independent posterior displacement.
For the unrestricted Gaussian marginal, the largest probability
of a set of diameter $c$ is that of the centered interval. This
gives the matching lower bound. The same argument in one dimension
handles known shape. Below two the general decision theorem still
applies but (5) does not supply the non-Gaussian minimax curve.

### What can projection cost?

In the full two-dimensional Gaussian limit just obtained, whiten
the mean coordinates. Then the noise has identity covariance,
Hellinger tangent distance is Euclidean distance divided by
$\sqrt8$, and the log endpoint in local units is a linear
functional of norm $q_*-1$.

An optimal 95 percent joint region for the whole law under a
deterministic diameter cap is the disk around the observation
with Euclidean radius $\sqrt{-2\log 0.05}$. Its coverage follows
from the radial Gaussian distribution. For optimality use the same
diffuse prior argument in the whitened plane. A planar set of
diameter $2r$ has area at most $\pi r^2$ by the isodiametric
inequality. Indeed its difference set is contained in the disk
of radius $2r$ and has at least four times the original area by
Brunn–Minkowski. A centered disk maximizes Gaussian mass at fixed
area by radial monotonicity. Thus the disk also supplies the
posterior bound in the limit of diffuse priors.

Project that joint disk onto the functional and compare to (5).

| 95 percent procedure in the full plane | Length in $r_n$ units |
|---|---:|
| Direct interval for the log endpoint | $3.919928(q_*-1)$ |
| Projection of the optimal joint disk | $4.895494(q_*-1)$ |

Projection preserves at least the requested coverage. Its interval
is about **24.9 percent longer** in this comparison. This concerns
one specified joint procedure and the full Gaussian plane. It is
not a universal penalty or a claim about finite-sample fits.

### Checks and limitations

Run `python3 dev/research/geometry/check_functionals.py` from the
repository root. The [replay](check_functionals.py) checks the two
squared-mean functions with rational arithmetic on 684 pairs.
It checks the power-beta normalization against the cutoff integral,
the local scale inequality, the inverse information calculation
and both 95 percent constants in floating point.

The proofs use the [earlier statistical and metric results](sources.md)
and have not been independently reviewed or formalized in Lean.
The theorem takes a normalization as input. The [modulus criteria](modulus.md)
explain when the model and target supply one and when its scale
can be learned. Computing an optimal rule in a general non-Gaussian
limit remains a separate problem.

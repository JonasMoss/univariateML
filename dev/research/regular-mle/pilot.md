# Can the pilot fail? An attained version of the CDF fit

[Original CDF theorem](cdf-fit.md) · [Pilot density cap](spacings.md#4-a-general-repair-using-the-pilot-twice) · [Recovery audit](recovery.md) · [Checks](check_pilot.py)

Written results for fixed truths. The first two failures concern the choice of pilot. The third concerns the second optimization. Section 2 gives one exact rule for all 32 local-only rows, including fully free generalized beta. This changes the estimator. It makes no claim of exact unrestricted fitting, numerical certification or uniqueness.

## 1. Three stress tests

**Every good KS pilot can discard an observation.** In the [nsbeta power slice](cdf-stress.md#1-a-diagnostic-in-an-actual-regular-slice), fit $l<1,a>0$ with $F(x)=((x-l)/(1-l))^a$ on $(l,1)$. Take $n=1000$, $x_1=-11$, $x_i=(i/n)^{1/3}$ for $2\le i<n$, and $x_n=(1-1/(2n))^{1/3}$. The trial $(0,3)$ has empirical KS distance $1/n$ by the jump inequalities. Thus every pilot within $1/n$ of the model infimum has $K_n\le .002$.

For $l\le-10$ put $d=1-l\ge11$. The two observations $x_{125}=.5$ and $x_{512}=.8$ require $F(.5)\le .126$ and $F(.8)\ge .510$. Yet
$$
 \frac{\log F(.5)}{\log F(.8)}
 =\frac{-\log(1-.5/d)}{-\log(1-.2/d)}
 \le\frac{.5}{.2(1-.5/11)}<2.62,
$$
using $u\le-\log(1-u)\le u/(1-u)$. This forces $F(.5)\ge .510^{2.62}>.17$. Every such pilot therefore has $l>-10$ and gives the minimum density zero. Any finite multiplicative cap then forces **every feasible product to zero**. The strict contradiction persists under small perturbations, by the same ratio bound with the two perturbed distances and a slightly enlarged KS tolerance. This event has positive probability at the ordinary regular truth $(-12,3)$. No claim about its frequency is needed.

**Even positive near-optimal pilots can have arbitrarily high likelihood on one sample.** In the [genbeta escape](spacings.md#3-almost-perfect-spacings-and-infinite-supremum), $K_n\to1/(n+1)<1/n$ and the product tends to infinity. Hence the entire tail qualifies for the original $1/n$ tolerance. Each pilot passes its own cap. There is no finite bound uniform over these pilot choices. Even an arbitrarily small positive tolerance can fail on a fixed design. Use $x_i=(2i-1)/(2n-1)$ and replace $n/p$ in shape2 by $(2n-1)/p$. The same integral estimate gives $F(x_i)\to(i-1/2)/n$, attaining in the limit the universal KS lower bound $1/(2n)$ for continuous laws. The density at the maximum still diverges. This concerns approximate minimization and does not assert that exact pilots diverge.

**A positive bounded likelihood need not attain its supremum.** In Bernoulli$(p)$ with $0<p<1$, observe all successes, an event of positive probability at every interior truth. Take $\tilde p=1-1/(2n)$ for $n\ge2$. This is a positive $1/n$-approximate KS pilot since $K_n(p)=1-p$. Every $p\ge\tilde p$ in the model passes the adaptive KS band and factor-two cap. The supremum of $p^n$ is one and is missing. Even the KS infimum is missing. Adding the boundary would change the fitted model.

**Minimal repair for the first failure.** On a fixed countable Hellinger-dense list restrict the pilot search to entries of positive sample product, then take the first within $1/n$ of this restricted infimum. Under common density versions, almost surely at each fixed truth there are such entries arbitrarily close to truth. Indeed choose a deterministic subsequence with summable squared Hellinger errors. Its roots converge pointwise almost everywhere by integration of the sum, hence at all finitely many observations almost surely. Thus $K_n(\widetilde Q)\le K_n(P)+1/n$ almost surely. The finite-cut bound still gives a root-$n$ pilot. This alone leaves both other failures open.

## 2. One exact construction

Work in a continuous interval-support family. Let $C_1\subset C_2\subset\cdots$ be predetermined compact metric patches of fitted laws covering the model, with continuous CDF evaluation in the patch variable and continuous positive finite density evaluation whenever $0<F_Q(x)<1$. Use jointly Borel versions and compatible patch topologies, for example the KS metric or compact parameter boxes with continuous evaluations. Require that a whole model Hellinger neighborhood of the fixed truth has representatives in one patch. This last condition is needed only for local preservation.

For data $x$ write
$$
 m_x(Q)=\min\{F_Q(x_{(1)}),1-F_Q(x_{(n)})\},\qquad
 A_j(x)=\{Q\in C_j:m_x(Q)\ge 1/(4j^2)\}.
$$

1. Choose the first $J\ge n$ with $A_J(x)$ nonempty.
2. On $A_J$ minimize $K_n$. Denote the minimum by $k$ and a minimizing pilot by $\widetilde Q$.
3. On $A_J$ maximize the ordinary product subject to
   $$
   K_n(Q)\le\max\{\tau_n,k\},\qquad \tau_n=\sqrt{\log(n+1)/n}.
   $$
   Optionally include $q(x_i)\le 2\widetilde q(x_i)$ for every observation.

**Attainment theorem.** For every sample simultaneously interior to the support of some trial, $J$ is finite, both extrema are attained, and the final maximum is positive and finite. The pilot and a maximizer admit measurable selections. Without the optional cap the final feasible set is independent of pilot tie breaking. If no trial covers the data strictly, report this failure separately. For iid samples from a continuous interval model with the stated interior property at truth this exception is null.

**Proof.** A covering trial belongs to some patch and has $m_x>0$, hence ultimately qualifies. Each $A_j$ is closed in its compact patch. For continuous trial CDFs the KS objective is the maximum of $i/n-F_Q(x_{(i)})$ and $F_Q(x_{(i)})-(i-1)/n$ over $i$, also with ties. Thus it is continuous. On $A_J$ every sample evaluation is positive, finite and continuous. All extra inequalities are closed there and the pilot is feasible. Compactness proves both claims. For measurability each fixed-patch feasibility graph is Borel with compact sections. The compact-section projection and selection theorem (Arsenin–Kunugui) gives measurable nonemptiness and selections. Intersecting first with closed rational objective sublevels or superlevels gives Borel optimal values on nonempty sections, then apply selection to the equality graphs. Split by the countably many possible $J$. For the cap use the already selected Borel pilot.

**Local preservation theorem.** Assume the [finite-cut bound](diagnostics.md#1-an-exact-intrinsic-criterion), the [two-end preservation lemma](cdf-stress.md#5-two-end-spacings-as-additional-constraints), and the expansion and peeling hypotheses of the [CDF theorem](cdf-fit.md). For the optional cap also assume (U-S). At each such truth, with probability tending to one,

* $J=n$ and the KS threshold is exactly $\tau_n$,
* the feasible set contains the entire $B_{M/\sqrt n}(P)$ for any preassigned fixed $M$,
* the final fit and the original KS band have identical sets of trials with total log gain at least $-1$, hence identical nonempty argmax sets and equal suprema.

Every measurable exact selection inherits the intrinsic limit under the original reachability assumptions. The conclusion includes attainment with high probability for the **original band** under these conditions.

**Proof.** Truth belongs to $C_n$ eventually and fails the two floors with probability at most $2n/(4n^2)$. On success $J=n$ and $k\le K_n(P)$. By DKW this is $O_P(n^{-1/2})$ and the finite-cut bound gives $H(P,\widetilde Q)\le 2C K_n(P)$ on success. Patch coverage, the two-end lemma and $K_n(Q)\le K_n(P)+H(P,Q)$ give the whole-ball assertion. For the optional cap apply the [sample ratio proof](spacings.md#4-a-general-repair-using-the-pilot-twice) to this pilot. The original KS band has all its high-gain trials in a tight root-$n$ ball by localization and peeling. Choose $M$ large then let $n$ grow. The final set is contained in that band with high probability and retains all those trials. Truth has gain zero, so the attained maximum is in the common set.

**Compression.** To omit the cap one can skip choosing a pilot entirely. Only $k$ occurs, and it needs computing only if $A_J$ misses the nominal band. If the nominal band misses, step 3 maximizes likelihood among the KS minimizers. This fallback is directly observable. Without the cap even the root-$n$ pilot rate is unnecessary for the likelihood conclusion. Qualitative weak-to-Hellinger recovery suffices for the outer inclusion, alongside the stated patch, end and local likelihood conditions.

## 3. Catalogue specialization

Use [the same row partition](spacings.md#2-a-finite-sample-bound-for-31-of-the-32-local-only-settings). At index $j$ intersect the ordinary fitted domain and holds with $[-j,j]$ on locations and endpoints and $[1/j,j]$ on positive shapes and scales. For nsbeta additionally require upper minus lower endpoint at least $1/j$. Bounds on held coordinates may simply delay the first nonempty patch. The boxes use the reported units. Their finite-sample answers can depend on units and parameterization.

| Fitted family | Rows | Sample interior for a trial |
|---|---:|---|
| fpareto, pareto3, pareto4 | 20 | Minimum above location |
| nsbeta | 7 | Both extremes strictly between endpoints |
| genbeta | 4 | Positive minimum and maximum below scale |
| fatigue | 1 | Minimum above location |

These boxes are compact, since all positive parameters and the nsbeta width are separated from zero. The logit beta and normal representations in the [spacing proof](spacings.md) give continuous positive interior densities and continuous CDFs. For clarity, one can couple the draws using a common uniform variate. Beta quantiles vary continuously at interior probabilities by strict increase and continuity of the beta CDF in its positive shapes. Transforming those draws, or a common standard normal in fatigue, gives almost sure convergence as coordinates converge. The resulting laws have continuous CDFs, hence uniform CDF convergence even at moving endpoints. The [ordinary recovery audit](recovery.md) places representatives of an entire Hellinger neighborhood in a bounded local patch away from parameter degeneracies at each guarded truth. Choose a box containing that patch. For an iid sample from such a truth the truth itself covers all observations strictly almost surely.

Thus all **32/32** have an attained positive restricted fit almost surely at each sample size, with the local comparison under Section 2's assumptions. The checks count masks and test numerical examples. The compactness and recovery arguments are mathematical, with no new Lean verification. In particular this count does not promote any unrestricted row. At genbeta shape2 equal to one the power ridge can give multiple representatives. Neither the theorem nor the box rule selects unique coordinates there.

**Scope.** A model admitting suitable compact patches in law space can use those directly. For example in a locally compact second-countable metric law space take a countable cover by relatively compact open sets and successive finite unions of their closures. Under weak-to-Hellinger recovery one may use KS topology when density evaluation is continuous on the interior there. The union construction contains a neighborhood of every point. If the model is missing such compact neighborhoods, the positivity-only repair and the measurable approximate construction remain available under their respective assumptions. A proof of mathematical attainment supplies no finite search budget or numerical stopping certificate.

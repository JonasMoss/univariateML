# Lattice atoms, rare leakage and integer design cells

TASK-652 · 2026-12-02 · written research, no implementation or Lean changes

## 1. Scope and taxonomy

Read against the [coverage map](../asymptotics-coverage/README.md),
[existence atlas](../existence-atlas/README.md), the family dossiers and the
[pointwise programme](../../roadmap/2026-11-30-pointwise-asymptotics.md).
As in the [Smith report](2026-12-02-smith-write-report.md), the object here
is a mathematical restricted likelihood, not a floating-point solver.
Write $n$ for observations and $m$ for binomial size. A closure MLE is a
maximizing **law**, not necessarily a finite public coefficient vector.
Use only closure laws accessible in the particular held slice. A diagnostic
of an excluded supremum is not an attained estimate. All results below
labelled proved are written proofs, not Lean certifications.

There are four overlapping questions: A = atomic truth, B = triangular
rare-leakage alternatives to A or D, C = integer design recovery,
D = non-atomic support face or another geometry. B is not a separate
fixed-truth row. The following accounts for the discrete support-change rows
of the supplied CSV (counts include duplicate held masks and named limits).
The C cases are additional obligations, mostly indexed as interior rows
rather than support-change rows.

| Family | Rows | Classification/held-slice qualification |
|---|---:|---|
| binom | 4 | A+B, both endpoints, size held or free. At zero size unidentified; at positive upper atom size equals the atom. C at interior probability. |
| bbinom | 9 | 7 endpoint-atom rows A+B, 2 endpoint-mixture rows D+B. Size one is Bernoulli, shapes not separately identifiable. C at positive finite shapes. |
| cmb | 19 | 8 probability-endpoint and 3 point-mass rows A+B; 4 adjacent and 4 endpoint pairs D+B. Fixed probability may constrain mixture odds; size selection C. |
| cmp | 5 | 3 atom rows A+B; 2 adjacent D+B, fixed lambda fixes odds for the zero/one face. |
| dnorm | 3 | All-free atom A+B, all-free adjacent pair D+B, held mean zero-scale either A or fixed half/half D at integer seam. |
| dgamma | 4 | 3 atoms A+B, 1 adjacent D+B. Held shape or rate allows zero atom, not arbitrary positive atom. |
| dweibull | 5 | 2 atoms A+B, 3 adjacent/Bernoulli D+B; held q fixes the zero/one weights. |
| dunif | 3 | A+C singleton; all finite intervals C (sample extremes). No continuously tunable leakage in fixed interval model. |
| hyper | 1 | A escape with two design counts held, population diverging; also C at finite designs, quotient by swapping counts. |
| geom | 1 | A+B at probability one. |
| lgser | 1 | A+B at theta zero, shifted to one. |
| nbinom | 4 | A+B at probability one or size zero. Size is real, not C. Held zero size or unit probability makes law constant. |
| pois | 1 | A+B at rate zero. |
| skellam | 4 | D+B one zero rate and other positive, A+B at joint zero. |
| dlaplace | 2 | A+B scale zero, held location compatible; C for integer location at positive scale. |
| zeta, yulesimon | 2 | A+B at infinite exponent/shape, atom one. |

nhyper has no support-change row, but is C with finite designs and has
degenerate strata; pig has an attained zero atom (shape zero, mean
unidentified) not indexed under support-change; bnbinom has zero/Poisson
and other closure routes not covered by these rows. These omissions are
not evidence for DQM. A support-change label is not a theorem of a global
MLE or even a complete list of accessible probability limits.

## 2. Atomic truth and local experiments (proved)

Let the sample space be countable, and let the accessible closure contain
$P_0=\delta_a$. Set $e(P)=1-P(a)$, the leakage probability.

**Exact experiment at truth.** Almost surely all observations equal $a$,
for every $n\ge1$. Likelihood is $(1-e)^n$, maximized exactly by $e=0$.
There is just one maximizing probability law; the inverse image in
coefficient space can be a continuum or empty in the finite domain.
Thus every deterministic rescaling of the law error gives zero. It is
incorrect to ascribe a nondegenerate n-rate distribution at the atom.
In the excluded case no finite maximum exists if all finite members have
$e>0$; the closure maximum instead describes the exact escape. This is
a pointwise result valid even at sample size one.

With squared Hellinger distance defined without a factor one half,
$H^2(P,\delta_a)=2(1-\sqrt{1-e})\sim e$. The square-root density on
the complement has norm $\sqrt e$, whereas every DQM derivative
$\tfrac12 s\sqrt{p_0}$ vanishes there. Along a coordinate t with
$e\asymp |t|$ or $e\asymp t^2$, the DQM remainder cannot be $o(|t|)$.
A flatter chart with $e=o(t^2)$ can have DQM with zero information;
this does not yield a regular identified LAN model. Under $e=h/n$
the probability of ever seeing an off-atom value tends to $1-e^{-h}$.
Alternatives are not contiguous to the deterministic truth. This is
not a Gaussian cone experiment.

**Marked rare counts.** If $P_{n,h}(a)=1-h/n+o(1/n)$ and conditional
off-atom marks converge in total variation to a probability $Q_h$,
uniformly on the desired parameter compact, the experiment reduces
exactly to the count $K$ of non-a's and their marks in observation
order (positions uniform conditional on K). It converges in Le Cam
distance to $K\sim\mathrm{Pois}(h)$ with iid marks $Q_h$. Indeed
Le Cam's bound for binomial-to-Poisson TV is $ne^2$, the Poisson
mean error is bounded in TV by $|ne-h|$ by coupling, and a telescoping
product bound for marks costs at most $E K\,d_{TV}(Q_{n,h},Q_h)$.
The reduction and reconstruction kernels are parameter independent.
Finite sets of marks with $nP_{n,h}(j)\to h_j$ give independent
Poisson counts of means $h_j$ (Poisson splitting). Escaping marks
need a different observation space or a tightness argument.
If marks depend on nuisance, the Poisson *total* is not the full
experiment. In unrestricted independent leakage coordinates the
limit likelihood is proportional to
$\prod_j e^{-h_j}h_j^{K_j}$, maximized at $h_j=K_j$; constraints can
change the argmax. Experiment convergence alone does not prove
convergence of arbitrary finite-n global MLEs: need localization and
argmax control, or an exact formula.

The probability of an all-a sample is $(1-e)^n$. For fixed positive
e this is exponentially small; in a row with $ne\to h$ it has a
positive limit. No estimator can reliably separate the atom from
all contiguous-scale alternatives: on identical all-a data its
output distribution is identical in both experiments. For any
test of size zero at the atom, power against h is at most $1-e^{-h}$
in the limit; randomized size $\alpha$ increases the bound to
$1-(1-\alpha)e^{-h}$. Thus exact pointwise recovery does not mean
uniform recovery.

## 3. Explicit scalar and two-cell MLEs

### 3.1 Binomial (proved, fixed size)

Take $X_i\sim\mathrm{Bin}(m,p)$, known integer $m\ge1$, $0\le p\le1$.
$S=\sum X_i$ is sufficient, $S\sim\mathrm{Bin}(N,p)$ for $N=nm$.
Ignoring the combinatorial factor the likelihood is
$p^S(1-p)^{N-S}$. Monotonicity at S=0,N and the interior score
$S/p-(N-S)/(1-p)$ give the unique global estimate $\hat p=S/N$.
At $p=0$ (respectively 1) recovery is exact; the zero-size design,
if admitted, supplies no information even on p.

For $p_n=\lambda/n$, fixed $m$, the TV bound is
$m\lambda^2/n$ and $S\Rightarrow Z\sim\mathrm{Pois}(m\lambda)$.
Consequently
$$n\hat p\Rightarrow Z/m,\qquad n(\hat p-p_n)\Rightarrow Z/m-\lambda.$$
Equivalently use $p_n=h/N$ and $N\hat p\Rightarrow\mathrm{Pois}(h)$.
The full sample is equivalent to S by the parameter-free conditional
allocation of successes among N trials. The local likelihood ratio
for candidate $u/N$ relative to $h/N$ on fixed S=k tends to
$e^{h-u}(u/h)^k$ for $h>0$; at h=0 use the common counting dominating
measure instead of a ratio to a zero denominator. Uniformity of
the TV approximation holds for bounded h. The root-n error at h
fixed tends to zero; for $Np_n\to\infty$, $p_n\to0$, the standardized
sum with variance $Np_n(1-p_n)$ is normal by bounded-variable
Lindeberg. If $Np_n\to0$, S is zero with probability tending to one.
Reflection handles p near one. These three regimes should not be
merged into a single pointwise normal statement.

Free size changes the experiment: at p=0 every size gives the same
law; for bounded fixed sizes along p=h/n the leading intensity is mh.
The count array has no within-observation multiple successes with
probability tending to one (union bound $n{m\choose2}p^2$).
Thus size and p cannot be separately recovered uniformly in this
experiment; the known-size MLE proof cannot be transferred.
At p=1, m>0, constant m data identify the law and the pair (m,1)
among nonsingleton positive-size binomials.

### 3.2 Discretized normal and Weibull (proved)

The dnorm dossier uses integer cells $[k,k+1)$ of a latent
$N(\mu,\sigma^2)$. For integer a take $\mu=a+1/2$,
$\sigma\downarrow0$. Then $P(X=a)=1-2\Phi(-1/(2\sigma))\to1$.
No positive scale assigns unit mass to one cell, so constant
data from $\delta_a$ have likelihood supremum one but no attained
finite estimate. Both-free closure MLE is exactly $\delta_a$.
With mean held in the cell interior the same conclusion holds
at its compatible atom; at an integer seam the limit is instead
equal mass on the two touching cells.

At a two-cell truth on $a,a+1$ with upper weight $v\in(0,1)$,
choose $\mu=a+1+\sigma\Phi^{-1}(v)$ and send scale to zero.
For empirical upper fraction $\hat v$, the limiting law with
that fraction attains the multinomial saturated likelihood.
To prove global maximality, put $r=P(a)+P(a+1)$; the likelihood
is $r^n(1-w)^{n-S}w^S$, where $w=P(a+1)/r$.
Each factor is separately bounded by its empirical maximum;
equality requires $r=1,w=\hat v$. Single-cell samples reduce
to the previous proof. Thus every sample has a unique maximizing
law in this closure; the exact two-cell experiment is Bernoulli,
and $\sqrt n(\hat v-v)\Rightarrow N(0,v(1-v))$. The scale
escape is exact, not a random cone projection. Both cells appear
with probability $1-v^n-(1-v)^n$. This proof applies also to
both-free dgamma/dweibull and compatible CMB/CMP/BB two-point
faces by their dossier paths. It does not imply freely adjustable
weights under holds.

For a drifting, mean-held dnorm centered at $a+1/2$, choose scale
so $2\Phi(-1/(2\sigma_n))=h/n$ ($h>0$).
Normal tail ratios give $\Phi(-3/(2\sigma_n))/\Phi(-1/(2\sigma_n))\to0$
by the normal Mills bounds. Left and right nearest neighbors
therefore have independent Poisson limits of mean h/2; all other
counts vanish w.h.p. This is the experiment in leakage, not an
assertion of a root-n MLE in scale (scale is of order
$(8\log n)^{-1/2}$). Unrestricted mean and scale drift can
have different mark probabilities. A global drifting dnorm
argmax proof remains open.

For discrete Weibull, $P(X\ge j)=q^{j^\beta}$ for $j\ge1$.
Zero truth is accessible with beta held and $q\downarrow0$;
finite positive q cannot maximize the all-zero likelihood.
At $q=h/n$, fixed beta>0, $nP(X\ge2)=n(h/n)^{2^\beta}\to0$.
The experiment is Poisson h with only mark 1. On binary data
with K ones the log likelihood equals
$K\log q+(n-K)\log(1-q)+K\log(1-q^{2^\beta-1})$.
For K>0 fixed, its first two terms after adding $K\log n$ tend
uniformly on compact positive u=nq to $K\log u-u$; the last
term tends uniformly to zero there. Localization is elementary:
the criterion is bounded above by the first two terms (the
binomial criterion), which is unimodal in u with maximum K;
its values on sufficiently small and large fixed rays lie
strictly below the value at u=K for all large n. Thus the
unique finite maximizing q (dossier concavity) has $n\hat q-K\to0$
for each fixed positive K. For K=0 use closure q=0 exactly.
Tightness of K and the vanishing nonbinary probability give
$n\hat q\Rightarrow\mathrm{Pois}(h)$, also uniformly in TV for K
on bounded h and weakly for the estimator (bounded Lipschitz
metric). This does not hold uniformly as beta tends to zero.
At beta=1 the exact likelihood is $(1-q)^n q^S$, giving
$\hat q=S/(n+S)$, the simulation submodel below.
For held q at the beta-infinity face, the zero/one weights
are fixed, and any observed one forces the excluded supremum
on binary data; all zeros leave beta unidentifiable. No Gaussian
weight estimator exists in that slice.

### 3.3 Remaining laws and mixed experiments

Poisson has $\hat r=\bar X$ globally and $n\hat r\sim\mathrm{Pois}(h)$
exactly for $r_n=h/n$. Geometric with success p has
leakage $e=1-p$, $\hat e=S/(n+S)$ as above.
Logseries at theta zero has $P(1)=1-\theta/2+O(\theta^2)$
and conditional mark 2 asymptotically; zeta has
$e\sim2^{-s}$ and mark 2 (compare the tail sum from 3 with
$2^{-s}$ using an integral bound); Yule–Simon has
$e=1/(\rho+1)$ and mark 2 since
$P(X\ge3)=2/[(\rho+1)(\rho+2)]$. For these scalar
families the atom law maximizes exactly; the predicted
$n\hat e\Rightarrow\mathrm{Pois}(h)$ needs the same
localized likelihood comparison as Weibull. Rates in
public coefficients are not interchangeable with leakage.

For NB with fixed positive size r and p approaching one,
$e=1-p^r\sim r(1-p)$; $S$ determines the MLE
$\hat p=nr/(nr+S)$ and $S\Rightarrow\mathrm{Pois}(h)$
when $ne\to h$, hence $n(1-\hat p^r)\Rightarrow\mathrm{Pois}(h)$.
With fixed interior p and r tending to zero, the pgf
$[p/(1-(1-p)z)]^r$ gives
$P(X=k)=r(1-p)^k/k+O(r^2)$ for fixed k>0.
Leakage is $-r\log p+O(r^2)$ and the marks are logseries,
not unit counts. Both-free paths can yield distinct marks;
at the truth only the zero law is identified. Analogous
mark and localization checks are needed for PIG, CMB/CMP
and BB, particularly varying sizes. At BB fixed m>=2 with
both shapes small in fixed ratio, off-endpoint probabilities
are first order in total concentration; their normalized mark
law follows by expanding the finite beta-binomial pmf.
For CMB/CMP constrained weights use the actual canonical odds,
not a freely adjustable Bernoulli estimate.

For any two-cell face with freely varying weights, let off-face
mass be h/n and conditional upper weight $v+t/\sqrt n$ with
$0<v<1$. Given off-face counts and marks, the remaining
$n-K$ Bernoulli draws are iid. Their centered root-n sum
has Gaussian limit of variance $v(1-v)$ independent of
the Poisson component: condition on each fixed K and use
the binomial row CLT, then truncate the tight distribution of K.
That is the product experiment on independently variable local
coordinates (likelihood ratio factors). A restricted tangent
set may couple those coordinates. MLE limits need joint
localization unless the saturated proof applies.

Skellam with rates $r>0,s=0$ is not an atom. For small s
the new negative mass is $e^{-r}s+O(s^2)$ (one negative
Poisson event and zero positive events). Along $s=h/n$,
the negative count converges to Poisson($e^{-r}h$), all
negative marks equal -1 w.h.p.; the existing positive
Poisson rate can vary on root-n scale. On nonnegative x the
s derivative of log pmf at zero is $r/(x+1)-1$, bounded
and with expectation $-e^{-r}$. The corresponding sum
times $h/n$ converges to $-he^{-r}$, supplying the Poisson
compensation rather than Gaussian score. Its bounded
derivative follows directly by expanding the Poisson
convolution (uniform remainder on x>=0 via factorial
ratios). The ordinary r score has finite variance; conditioning
on negative count gives the independent bulk normal limit
as above, with the conditional bulk perturbation O(1/n)
in moments. Thus local experiment is Gaussian times Poisson;
proving the all-free MLE reaches it needs global mixed-rate
localization. At both rates zero, local rates $(h_+,h_-)/n$
yield independent +/-1 rare counts; coefficients both zero
at truth. Neither single-rate face is chi-bar-square.

## 4. Integer cells: a different asymptotic problem (proved where specified)

A finite-support truth $P_0$ on A, with positive mass at every point
of A, permits a particularly clean separation lemma. Suppose the true
integer cell is identifiable as a law (modulo aliases) and
$$\inf_{Q:\,m(Q)\ne m_0}\max_{x\in A}|Q(x)-P_0(x)|>0.$$
This condition includes unbounded cells and possible closure
competitors. Then every global likelihood maximizer selects the true
cell with probability at least $1-Ce^{-cn}$. To see this, restrict the
candidate mass vectors to A; their closure in $[0,1]^A$ is compact
and has sum at most one. Gibbs' inequality gives
$\sum P_0\log(Q/P_0)<0$ outside the true vector (strict even for
subprobabilities). The expected criterion is upper semicontinuous
including zeros and has a strictly negative maximum on the separated
compact. The same gap holds for empirical frequencies sufficiently
close to the truth: otherwise a sequence of candidate vectors and
convergent frequencies contradicts upper semicontinuity (if a
coordinate goes to zero, its empirical frequency stays bounded
below). Hoeffding's inequality and the union bound over A give
the exponential probability. No likelihood discretization or union
bound over infinitely many designs is required. On the selected cell
use the ordinary MLE theorem for the continuous free coordinates if
its hypotheses hold. The integer error tends to zero under **any**
deterministic rescaling in probability, not necessarily in moments.
The pointwise experiment at fixed distinct integer cells separates
perfectly, and within a fixed cell only its continuous tangent
experiment remains. Uniformity needs uniform mass clearance and
separation constants.

### 4.1 Binomial unknown size, interior p

Let true $m_0\ge1$, $0<p_0<1$. Smaller sizes cannot approximate
the mass at $m_0$. If a sequence of different sizes approximates
all true cell masses, pass to a subsequence with fixed larger m
or $m\to\infty$. For fixed larger m compactness of p in [0,1]
gives a limit; since $P_0(0),P_0(1)>0$, p is interior and mass
above $m_0$ is positive, contradiction. For unbounded m,
$P(0)=(1-p)^m\to P_0(0)\in(0,1)$ implies $p\to0$ and
$mp\to -\log P_0(0)>0$. The masses on A then converge to
Poisson masses, whose sum over A is less than one, contradiction.
The same argument excludes a Poisson closure candidate. Thus the
lemma applies even without a hard size cap, with p free or held.
If p is free, on the recovered cell the fixed-size MLE yields
$\sqrt n(\hat p-p_0)\Rightarrow N(0,p_0(1-p_0)/m_0)$.
If p is held no continuous coefficient remains. On the
high-probability event the finite MLE exists, even if not
guaranteed for every sample. This proves ideal global cell recovery,
not a certificate for the numerical search tail.

### 4.2 Beta-binomial (both shapes held; extension)

Let true size $m_0\ge1$ and positive held alpha,beta. For a beta
mixing variable $U\sim\mathrm{Beta}(\alpha,\beta)$, candidate
$Q_m(0)=E(1-U)^m\to0$ by dominated convergence.
True zero mass is positive, so large m are uniformly separated.
Each other finite m is separated by its differing support.
The lemma proves exponential exact recovery. It also applies
uniformly if both candidate shapes range over a compact subset
of positive finite shapes: beta densities there are bounded by
an integrable envelope $C u^{a_{min}-1}(1-u)^{b_{min}-1}$,
so the zero bound is uniform. For bounded m, compactness and
positive endpoint masses give separation. With varying shapes,
within-cell MLE asymptotics require identifiable shape coordinates
(size one has only the mean proportion) and the usual regularity
and global consistency.

For the unrestricted nuisance domain a related finite-cell exclusion
can be proved. If a bounded larger size m has both shapes varying,
write $u=\alpha/(\alpha+\beta)$ and $t=\alpha+\beta$.
A subsequence with u in [0,1], t in [0,infinity] limits to an
endpoint atom if u is an endpoint (use the mean), an endpoint
mixture if t=0, a binomial if t=infinity, or an ordinary BB
otherwise. The t=0 assertion follows from
$E[U(1-U)]=u(1-u)t/(1+t)\to0$; t=infinity from
$\operatorname{Var}(U)=u(1-u)/(1+t)\to0$.
None equals the finite-shape BB truth with positive mass
at 0 and 1 (larger m>=2). Smaller sizes are impossible by
support. There is also a uniform exclusion of the unbounded-size block,
using the adjacent-mass ratio rather than a classification of shape
escapes. For positive shapes and $m>m_0$,
$$R_m(k)=\frac{Q_m(k+1)}{Q_m(k)}
=\frac{m-k}{k+1}\frac{\alpha+k}{\beta+m-k-1}.$$
Consequently
$$\frac{R_m(m_0)}{R_m(0)}
=\frac{m-m_0}{m(m_0+1)}
\frac{\alpha+m_0}{\alpha}
\frac{\beta+m-1}{\beta+m-m_0-1}
\ge\frac{1}{(m_0+1)^2}.$$
The bound holds for every integer $m\ge m_0+1$ and
all positive shapes. If candidate masses on A converge
to truth, $R_m(0)\to P_0(1)/P_0(0)>0$ and
$Q_m(m_0)\to P_0(m_0)>0$. The inequality forces
uniformly positive mass at $m_0+1$, contradicting
the sum of the masses on A tending to one. This actually
excludes all larger sizes at once, even with both shapes
free and arbitrarily escaping; it also passes to accessible
closure competitors by continuity of the mass inequality.
Together with the smaller-size exclusion it proves global
exponential cell recovery for every finite positive BB
truth. The result is about size, not about finite attainment
of the two-shape optimization on the recovered cell.
For m0>=2, finite positive shape truth is separated from
its fixed-size closure faces by the first two factorial
moments; compact consistency and eventual interior
attainment follow by the same empirical-frequency argument.
The Jacobian in (u,t) of the first two normalized factorial
moments $(u,u^2+u(1-u)/(1+t))$ has nonzero determinant,
so finite-support score information has rank two.
Ordinary smooth finite-support MLE theory then gives
root-n normality of the free shapes at interior truth.
Size one admits only the mean proportion, with its
ordinary Bernoulli limit when free.
For finite positive m0>=2
shape rank within cell can be checked by the first two
factorial moments (mean proportion and dispersion identify
the pair); size one needs the quotient. All-held m=0
is an atom, not a regular theorem.

### 4.3 Other integer families

For discrete uniform on [a,b] inclusive, MLE endpoints are
the empirical extrema or the corresponding compatible held
values. A free endpoint is missed with probability
$(1-1/(b-a+1))^n$; union bound gives exact recovery of both.
A singleton is exact for every n. If width grows with n,
the bound need not vanish, and different extreme-count
experiments can appear; this is not a continuous uniform
n-rate endpoint theorem.

Hyper and nhyper require quotienting design aliases and
examining feasible support bounds; even full observation
of the support does not identify the design if multiple
designs have the same law. In hyper with held positive
K and draws d, as population M grows, $P(X>0)\sim Kd/M$
by factorial moments, and higher positive counts have
probability O(M^-2). Choosing M of order n gives Poisson
leakage with unit mark but an integer mesh in M. The zero
atom is an excluded population-infinity limit in this hold;
constant zero data select that limit. A drifting MLE needs
an inverse-population chart and mesh/localization proof.
For CMB free size, the concentration faces can recreate small
supports at larger sizes, so even finite-cell separation needs
checking case by case. For dlaplace at fixed positive scale,
integer locations differ; tail translation gives separation
for distant locations and finite cells are identifiable.
With free scale, use a compact containment argument excluding
scale zero and infinity at non-atomic truth before applying
cell separation; infinite-support truths need an integrable
likelihood envelope or independent uniform concentration.
These are proposed routes, not proved general rates.
A support recovery claim is weaker than a parameter recovery
claim in all these examples.

## 5. Inference at and near the boundary

At exact atomic truth the null LR statistic is identically
zero (closure likelihood), not chi-square nor a half-mixture.
A Wald interval with zero plug-in variance degenerates,
and a standardized score can divide by zero. A procedure
covering the boundary exactly with deterministic data has
coverage either zero or one there unless randomized. Exact
recovery of the fitted law does not imply that leakage is
known with confidence uniformly near that law.

For binomial N trials at $p=h/N$, use local parameter h
and count K. The limiting nominal-normal Wald inclusion rule
is $(K-h)^2\le z^2 K$; score inclusion is
$(K-h)^2\le z^2 h$; LR inclusion is
$2[K\log(K/h)-K+h]\le z^2$ (zero times log zero taken as zero,
and positive K versus h=0 has infinite deviance).
For h>0 coverage tends to the corresponding Poisson probability
provided no equality occurs at an integer count. At equality
the sign of the finite-n correction matters, so do not claim
uniform convergence of these discontinuous coverage curves
to the naive closed-rule limit. Uniform **experiment** TV
does not remove this issue when the rule itself varies
with n. Wald coverage is at most $1-e^{-h}$ in the limit
for h>0 because K=0 excludes h. Its infimum near zero is zero.
Score and LR improve this behavior but are not exactly nominal:
their Poisson probabilities jump and may under-cover.
For K=0 the scaled upper endpoints are $0,z^2,z^2/2$
for Wald, Wilson score and LR respectively. These follow
from the finite-n endpoints $0,z^2/(N+z^2)$ and
$1-\exp[-z^2/(2N)]$. At fixed interior p their usual
normal/chi-square calibrations hold; this is pointwise,
not uniform through the boundary. The Poisson limiting
experiment gives the same rules for the mean of a rare
count and for the Weibull beta-held leakage above (derivation
of MLE convergence does not alone prove score/LR convergence
for arbitrary beta).

Exact binomial inversion (Clopper–Pearson) has at least
nominal coverage for each p and N, including endpoints.
For K=0 its one-sided $1-\alpha$ upper limit is
$1-\alpha^{1/N}$, approaching $-\log\alpha$ after
multiplication by N; equal-tailed two-sided uses $\alpha/2$.
Poisson exact inversion has the analogous count-tail
construction. For a genuine atom in any family, the
off-atom indicator is exactly Bernoulli with parameter e,
so the same finite sample intervals apply to e if the atom
a is specified in advance. If a is selected from data,
additional simultaneous or selection-aware calibration
is needed. Transform through a known monotone leakage chart,
but for unidentified nuisance return a confidence set in law
or inverse-image coordinates, not an invented standard error.
For the two-cell truth the conditional weight has ordinary
binomial intervals; separate exact leakage bounds can be
combined using Bonferroni. In mixed experiments calibrate
joint tests with the Poisson and Gaussian pieces and the
actual constraints, not a generic chi-bar-square law.
For integer cells use exact tests of discrete candidates
or confidence sets; an eventual singleton has pointwise
coverage tending to one and does not guarantee uniform
coverage near competing cells. Conditional continuous
Wald/LR/score after exponentially reliable selection inherits
the fixed-cell asymptotic coverage pointwise, if established
there; no Wald variance for an integer index.

## 6. Simulation

[Script](2026-12-02-lattice-write-data/sim.py) ·
[Summary data](2026-12-02-lattice-write-data/summary.csv).

Seed 652, 100,000 replications per combination, n=30,300,3000,
h=0,0.1,1,3,10. Binomial m=3, p=h/(3n); discrete Weibull
held beta=1, q=h/n. This is a discretized continuous
exponential (geometric), selected so the global profile is
exact for *every* sample, including nonbinary outcomes.
Sample sufficient statistics directly: Bin(3n,p) and
negative binomial (sum of n geometric failure counts).
Use the closure MLEs from Section 3, not actual fitters.
The latter model reports an excluded all-zero supremum
in the finite parameter domain. The table uses total-trial
scaling N for binomial and n for Weibull; h is the common
asymptotic count intensity. Wald uses plug-in model
variance, LR uses the chi-square 0.95 cutoff.
Run via the requested CPU wrapper with one BLAS/OpenMP thread;
wall time under two seconds. No builds.

Selected results at n=3000:

| h | model | mean scaled MLE | atom frequency | Poisson atom | Wald coverage | LR coverage |
|---:|---|---:|---:|---:|---:|---:|
| 0 | both | 0 | 1 | 1 | 1 | 1 |
| .1 | binom | .1020 | .9030 | .9048 | .0970 | .9952 |
| .1 | Weibull | .1017 | .9034 | .9048 | .0966 | .9951 |
| 1 | binom | 1.0006 | .3657 | .3679 | .6337 | .9806 |
| 1 | Weibull | .9980 | .3677 | .3679 | .6317 | .9807 |
| 3 | binom | 2.9964 | .0508 | .0498 | .7960 | .9152 |
| 3 | Weibull | 2.9968 | .0500 | .0498 | .7967 | .9165 |
| 10 | binom | 10.0100 | .00002 | .000045 | .9266 | .9432 |
| 10 | Weibull | 10.0055 | .00007 | .000045 | .9271 | .9438 |

Monte Carlo standard errors for proportions are at most .00159.
At h=3 the Poisson mass at zero is almost exactly .05,
so simulated lower quantiles can differ by a full count;
the atom probability, not a smooth quantile convergence
claim, is the meaningful comparison. Full CSV includes
exact finite-n zero probability, simulated variances and
quantiles. These are simulation checks of the written
limits, not evidence for other holds or implementation
correctness.

## 7. Formalization outline (proposed job order)

Existing code is under [Asymptotics](../../lean/Asymptotics/README.md).
Use mass likelihood or extended-real log likelihood, never Real.log
at zero as a substitute for minus infinity.

| Order | Job | Reuse and missing interface |
|---:|---|---|
| 1 | Atom and two-cell exact maxima | Existing existence results for dnorm/dgamma/dweibull and discrete Poisson. Generic mass upper bound and equality cases, probability-law quotient, accessible held-slice limits; exact Bernoulli conditional maximizer. |
| 2 | Rare-count scalar experiment | Uniform/Poisson.lean has estimate_isMaxOn and mle_limit (root-n error with Gaussian variance r0, degenerate at zero). Add exact Poisson sum at row rate h/n; then binomial pmf/TV convergence uniformly on bounded h, sufficient-statistic reconstruction. Threshold/Extreme.lean gives all_mem_prob and power-edge limits, useful for zero-count probability, not the entire count law. |
| 3 | Marked boxes | Endpoint/RareWindowMixed.lean has windowProduct_norm, removed_window_indep and rare_window_mixed_bound. Adapt rare-window characteristic function factorization to finite discrete boxes, prove joint multinomial-to-independent-Poisson convergence, then approximate countable marks by truncation with TV control. This needs count law, not just an extreme survival formula. |
| 4 | Rare and bulk joint laws | Uniform/CLT.lean row_iid_clt and Threshold/Joint.lean joint_of_independent; latter assumes exact independence, so condition on rare count and prove asymptotic independence by truncation or use the mixed-window bound. Instantiate two-cell and Skellam local experiment; separate experiment from argmax. |
| 5 | Drift MLE transfer | Exact fixed-size binomial and geometric MLE formula, then held-beta Weibull binomial upper envelope and two-ray localization, dnorm leakage charts. Add measurable closure-law selectors where necessary; prove tightness and compact argmax before a mixed constrained limit. |
| 6 | Coverage | Uniform/PoissonWald.lean and PoissonLR.lean already give wald_coverage_tendsto/uniform and lr_coverage_tendsto/uniform; both require positive row and limiting rates; do not apply at r0=0. Add K=0 exact coverage, zero-truth test, local discrete inclusion limits with non-tie assumption, finite-n exact inversion and uniform coverage lower bound. |
| 7 | Integer cells | Finite empirical frequencies + Hoeffding, compact subprobability separation lemma and upper semicontinuity with zero masses. First dunif and held BB, then unrestricted binom with Poisson tail; then BB adjacent-mass-ratio uniform tail. Combine selection with fixed-cell regular MLE results, not DQM in size. |
| 8 | Remaining mask-specific lemmas | CMB/CMP constrained weights, NB compound marks, hyper inverse-population mesh, Skellam mixed localization; audit aliases and law closure. Only then update coverage grades. |

Minimum useful milestone: exact atom plus fixed-size binomial Poisson
experiment and finite-N interval inversion. It establishes an inference
dispatch distinct from the root-n Poisson machinery. Integer separation
can be developed independently of the rare-window work.

## 8. Literature checked

Six web searches used, all references below are primary papers.
No claim is made about an uninspected theorem's full hypotheses.

* [Le Cam (1960), An approximation theorem for the Poisson binomial distribution](https://msp.org/pjm/1960/10-4/pjm-v10-n4-p11-s.pdf):
  checked Theorem 1, Section 3 and Theorem 2(i), including its norm
  convention (sup over functions bounded by one, twice our TV).
  Gives TV at most the sum of squared Bernoulli probabilities.
  Our experiment equivalence additionally uses the conditional
  reconstruction kernel, not just a weak count limit.
* [Ghosh (1979), A comparison of some approximate confidence intervals for the binomial parameter](https://doi.org/10.1080/01621459.1979.10481051):
  publisher abstract checked via search; compares approximate
  intervals by confidence coefficient, length and Neyman shortness.
  Full proof not accessed.
* [Blyth and Still (1983), Binomial confidence intervals](https://doi.org/10.1080/01621459.1983.10477938):
  publisher abstract checked, explicitly notes nonuniform convergence
  to normal as p approaches zero and resulting failure of asymptotic
  confidence coefficients. Full article not accessible here.
* [Agresti and Coull (1998)](https://doi.org/10.1080/00031305.1998.10480550),
  publisher abstract and [author paper, pp. 119–126](https://users.stat.ufl.edu/~aa/articles/agresti_coull_1998.pdf):
  checked Wald/score definitions, zero-success upper limits and
  adjusted Wald construction in retrieved page excerpts. Their
  coverage/length comparison is not a uniform exact-coverage theorem.
* [Brown, Cai and DasGupta (2001), Interval estimation for a binomial proportion](https://doi.org/10.1214/ss/1009213286):
  checked abstract and introductory excerpt in retrieved original
  PDF, including pervasive Wald coverage failures and recommended
  alternatives. The explicit Poisson inclusion and tie qualifications
  in Section 5 here are independently derived, not attributed
  to an unchecked theorem of this paper.

## 9. Disposition

The law-valued pointwise atomic limit and saturated two-point law
are exact where compatible with the held slice. The drifting
fixed-size binomial and fixed-shape Weibull MLEs and the
interior binomial and beta-binomial integer selection results
are proved above. The more general marked and mixed experiments
are conditional on their explicit probability expansions; remaining
global drifting argmax and constrained-mixture
proofs are open. No coverage CSV, existence dossier, Lean module,
board or fitter was modified.

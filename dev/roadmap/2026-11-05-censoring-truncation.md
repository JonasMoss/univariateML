# Censoring and truncation (2026-11-05)

Tracked in [#135](https://github.com/JonasMoss/univariateML/issues/135).

Status: idea, not scheduled. Natural next step once the current
migration (TASK-101) and certification work are done. Jonas's interest
is mainly the curiosities: how limit models and existence change, not
the plumbing.

## Likelihood pieces

Observation types: exact $x$ (log f), right-censored $u$ (log S),
left-censored (log F), interval $(a, b]$ (log(S(a) - S(b))), and
truncation to a fixed set $A$ (subtract $n \log P(A)$). All pieces
already exist in the tail-accurate `dpqr.hpp` functions; a generic
fitter over them is plumbing.

## Burr XII as the worked example

With $z = c \log(x/s)$ and $\mathrm{sp} = $ softplus,
$\log S = -k\,\mathrm{sp}(z)$ is linear in $k$, which is what lets
`mle.hpp` profile $k$ exactly.

- Right censoring: profile survives, $\hat k = d / \sum_{\text{all}} \mathrm{sp}(z)$
  ($d$ = number of exact observations).
- Left truncation at fixed $t$: profile survives,
  $\hat k = n / \sum_i [\mathrm{sp}(z_i) - \mathrm{sp}(z_t)]$; compute the
  differences as $\log((1+y_i)/(1+y_t))$.
- Left/interval censoring, right truncation: $\log F = \mathrm{log1mexp}(k\,\mathrm{sp}(z))$
  is not linear in $k$; the profile and the 2-D certificate structure are lost.

## Closure under an observation map

Let $T$ map the law of $X$ to the law of what is observed. Censoring is
a Markov kernel, so $H(TP, TQ) \le H(P, Q)$ and
$T(\overline{M}) \subseteq \overline{T(M)}$. The extra boundary

$$\partial_T M = \overline{T(M)} \setminus T(\overline{M})$$

comes only from sequences in $M$ with no Hellinger-convergent
subsequence (mass escaping to $0$, $\infty$ or onto a point) whose
images converge. Truncation $T_A P = P(\cdot \cap A)/P(A)$ is not a
kernel but is continuous where $P(A) > 0$; the same argument applies.

Findings to check properly (from chat on 2026-11-05, not proved):

1. Burr, fixed left truncation: the limit set looks unchanged. The
   $s \to 0$ route gives Pareto with minimum $t$, which is
   $T_t(\text{Pareto}(\alpha, m))$ for $m \le t$, already in
   $T(\overline{M})$, and it is not the face optimum ($m = x_{(1)}$ beats it).
   What changes is the routes: truncation breaks scale invariance, so
   the Pareto face is reachable at finite $c$. Detection and certificate
   seams change even though the closure does not.
2. Burr, fixed right censoring at $u$: adds the all-censored law (atom
   at $u$, mass 1), reached as $s \to \infty$. Hellinger sees atoms, so
   this point is new; it is the $d = 0$ case.
3. Burr, interval censoring on fixed bins: the image lives in a simplex.
   With $c \to \infty$ and $c \log(b/s) \to \rho$, Burr puts mass
   $1 - (1+e^\rho)^{-k}$ just below a bin edge $b$ and the rest just
   above. So every law on two adjacent bins is in $\partial_T M$. Data in
   at most two adjacent bins drive the MLE to this face, with a
   *bounded* likelihood (the empirical multinomial), where uncensored
   all-equal data gave an unbounded one.
4. Burr, right censoring, all exact observations equal to $x_0$ and
   $m \ge 1$ censored at times $u_j > x_0$: the likelihood is bounded
   (it is unbounded without censoring). Since $h(x) = (k c/x)\,\sigma(z)$
   and softplus is convex, with $A = k c\,\sigma(z_0)$,
   $\log f(x_0) \le \log(A/x_0)$ and $\log S(u_j) \le -A \log(u_j/x_0)$.
   The bound is attained only on the Pareto face with minimum $x_0$,
   $\alpha^* = d / \sum_j \log(u_j/x_0)$. Censoring beyond the cluster turns a
   point-mass escape into a Pareto escape.
   Caveat: in uncensored Burr any distinct exact observation already
   bounds the likelihood (the unbounded case is all-equal only), so the
   censored point acts like one. The asymmetry is the new part: a
   censoring time below $x_0$ does not help, an exact point below does.
   Closure view: censored factors are probabilities of closed sets, so
   they are weakly upper semicontinuous functions of the law; at
   $\delta_{x_0}$ they vanish, exact factors diverge, and the race needs
   rates as in the collapse exponent of `dev/research/ml-behaviour.tex`.
   For data censored into fixed bins the likelihood is a continuous
   function of the observed law on a compact simplex, so the envelope
   $L_x^*$ of the likelihood-closure lemma is the likelihood of the
   limit law and the supremum is always attained in $\overline{T(M)}$.
5. Weak closure: the censoring map $x \mapsto (\min(x,u), 1\{x \le u\})$
   is discontinuous at $u$, so concentration at $u$ gives the weak-only
   limits $(1-p)\,\delta_{(u,\text{exact})} + p\,\delta_{(u,\text{cens})}$,
   $p \in [0,1]$. In contrast, the all-censored law (finding 2) and the
   two-bin edge (finding 3) are Hellinger limits in the observed space.

General question: characterise $\partial_T M$ for each family and each
censoring/truncation scheme, and which faces of $\partial_T M$ attract
the MLE on which samples.

## Interval conventions (2026-11-11)

Censoring and binning cells are half-open, $(b_{j-1}, b_j]$, so adjacent
cells partition the line without counting an edge twice. Truncation windows
are closed, $[a, b] \cap \operatorname{supp}(f)$, so that a free bound's MLE
(the sample extreme) is attained; see
[the modifiers entry](2026-11-11-zero-and-truncation-modifiers.md). The two
are different objects; do not unify them.

## Grouped data (income brackets), added 2026-11-07

Fixed bins $b_0 < \dots < b_J$ with counts $n_j$: the likelihood is
multinomial, $\sum_j n_j \log p_j(\theta)$ with
$p_j = F(b_j) - F(b_{j-1})$, which equals $-n\,\mathrm{KL}(\hat p \,\|\, p(\theta))$
up to a constant. The MLE is a KL projection of $\hat p$ onto
$\overline{T(M)}$ in the simplex.

- Always attained in the closure (finding 3); the log likelihood is at
  most $0$, so unbounded likelihoods disappear. Escapes go to faces of
  the simplex (mass in one bin, or split across adjacent bins).
- Identifiability needs $J - 1 \ge p$. With $J - 1 = p$ the fit is exact
  when $\hat p$ lies in the image of the bin map and on its boundary
  otherwise: existence becomes a question about the shape of that image.
- Threshold coefficients (Pareto minimum, uniform endpoints) enter
  through $F(b_j)$ smoothly, except where the threshold crosses a bin edge.
  Binning should make these fits regular ($\sqrt n$) when the true
  threshold lies inside a bin. Unchecked.
- An open top bracket $[b_{J-1}, \infty)$ carries the tail through a single
  probability. Fixed bins also break scale invariance, as truncation does.
- Computation: cost $O(J)$ per evaluation, independent of $n$; $\log p_j$
  from the tail-accurate log CDF or log survival, whichever is smaller,
  with `log1mexp`; multinomial bootstrap; $G^2$ goodness of fit on
  $J - 1 - p$ degrees of freedom. Burr's exact $k$-profile is lost.

Bracket means (tax tables: count and total per bracket).

- The Burr partial moment is $s k\,B_t(1 + 1/c,\ k - 1/c)$ with
  $t = y/(1+y)$, $y = (b/s)^c$ (unregularized incomplete beta, from
  $Y/(1+Y) \sim \mathrm{Beta}(1, k)$). The top-bracket mean is finite only if
  $kc > 1$, so reporting it imposes a tail restriction. For a Pareto top
  bracket the mean $m$ alone gives $\alpha = m/(m - b_{J-1})$ (classical Pareto
  interpolation).
- The mean is only weakly lower semicontinuous ($\mathbb E_Q X \le \liminf \mathbb E_{P_n} X$),
  so in (share, mean) coordinates the closure can contain points whose
  top mean exceeds that of the limit law: vanishing mass at infinity
  carrying mean.
- Likelihood options: sample bracket means with a normal approximation
  give a composite likelihood; within-bin concentration at $\bar x_j$ sends
  its variance to $0$, so unbounded likelihood returns, at least for
  single-bin data. Population bracket means are constraints, not data;
  then it is GMM or minimum distance, outside ML. Hajargasht, Griffiths,
  Brice, Rao and Chotikapanich (2012, Journal of Business & Economic
  Statistics) use GMM on population
  shares and class means with unknown group bounds; then the data are
  Lorenz-curve points and scale drops out. (Venue checked 2026-11-07;
  volume and pages not checked.)

Scope (Jonas, 2026-11-07): population bracket means are out of scope.
As exact constraints, $J$ mean equations in $p < J$ coefficients have
generically no solution, so the constrained MLE does not exist for any
misspecified model, and under an exact model the feasible set is just
the truth. Fitting then means minimizing a distance (GMM), not ML.
Sample (survey) means are out of scope too: the exact likelihood needs
the density of the mean of $n_j$ draws from the model truncated to the
bracket, an $n_j$-fold convolution with no closed form for nearly every
family. Practice uses a normal (CLT) or saddlepoint approximation,
which is not the verified ML this library promises.
Open (Jonas, 2026-11-07): the normal version is exact ML for a stated
working model: counts multinomial; given the counts, bracket means
independent (exact under i.i.d. sampling) and
$\bar x_j \sim N(\mu_j(\theta), \sigma_j^2(\theta)/n_j)$ (the only approximation).
Its own curiosities: $\sigma_j \to 0$ brings back collapse; for the open
top bracket $\sigma_J^2$ needs $kc > 2$, and for $1 < kc \le 2$ the true limit of
the bracket mean is stable, not normal; top-income tail indices are
often reported near this range (not checked here). Using means only for bounded brackets avoids that.
Counts only come first either way. A single
constraint (for example an overall mean from national accounts) leaves a
$(p-1)$-dimensional feasible set and remains well posed; not planned.

Quantile shares (World Bank style): groups are fixed population
fractions $q_k$ with unknown edges, and the data are income shares,
that is points on the Lorenz curve $L(q) = \mu^{-1}\int_0^q F^{-1}(u)\,du$.
- Exact likelihood: the joint law of block sums of order statistics,
  divided by the total. Intractable; no ML in our sense.
- Working model: empirical Lorenz ordinates are asymptotically normal
  (Beach and Davidson 1983, Review of Economic Studies 50, 723-735). A
  Gaussian working likelihood needs the survey size $n$ (often not
  published) and finite variance overall (Burr: $kc > 2$); the open top
  group cannot be dropped, because every share is divided by the total.
- Practice: PovcalNet fits the general quadratic (Villasenor and Arnold
  1989) or beta (Kakwani 1980) Lorenz curve, keeping the better fit; a
  curve fit, not a likelihood. (Checked by web search 2026-11-07.)
- Burr: $L(q) = I_t(1 + 1/c,\ k - 1/c)$ with $t = 1 - (1-q)^{1/k}$
  (regularized incomplete beta; checked against quadrature 2026-11-07).
  Scale drops out. Curiosity: share vectors live in a compact polytope
  (shares sum to 1, group means nondecreasing). Collapse ($c \to \infty$)
  becomes the perfect-equality point, and $kc \to 1^+$ (mean blowing up)
  sends every $L(q_k)$, $q_k < 1$, to $0$: all income in the top group.
  Both are ordinary boundary points there.
Scope: out for fitting; the Lorenz geometry is a possible note.

The classical income families are already here: burr (Singh-Maddala),
invburr (Dagum), llogis (Fisk), gb2, lnorm, gamma, pareto.

## Other observation schemes used in practice (2026-11-07)

- Type I, type II, progressive and hybrid censoring: the designs differ,
  but the likelihood is $\prod f(x_i)\,S(x_i)^{R_i}$ up to a constant, the
  same shape as right censoring. Free once right censoring exists.
- Observation-specific points: insurance losses with a per-policy
  deductible (left truncation) and limit (right censoring); detection
  limits that differ by lab; delayed entry; top-coding in surveys. The
  closure analysis above assumed one fixed $t$ or $u$; per-observation
  points are the realistic case. The actuar-style loss families here
  (burr, invburr, paralogis, trgamma, pareto2-4, ...) are the families
  this is used with.
- Doubly truncated data, each observation with its own window
  $[u_i, v_i]$ (astronomy, incubation times).
- Rounding: interval censoring on the rounding cells.
- Frequency weights: an exact likelihood, cheap, worth adding. Survey
  weights give a pseudo-likelihood: out of scope.
- Length- or size-biased sampling, observed density $x f(x)/\mu$. Burr
  becomes GB2 with $p = 1 + 1/c$, $q = k - 1/c$ (exists only if $kc > 1$);
  the general question is which families are closed under $w(x) f(x)$.
- Out of scope: measurement error (deconvolution), heaping, ranked-set
  sampling.

## Data shape and scope question (2026-11-07, open)

An observation becomes an interval $[l_i, u_i]$ ($l_i = u_i$: exact; $u_i = \infty$:
right-censored; $l_i = 0$: left-censored), plus an optional truncation
window $W_i$. Contribution: $P_\theta([l_i,u_i]) / P_\theta(W_i)$, with the density for
a point. The model stays one univariate law with the same $\theta$; what
changes is i.i.d. to independent, non-identical observations, valid
under non-informative censoring (coarsening at random, Heitjan and
Rubin 1991; reference not checked here).

- Right censoring at varying times keeps the data as (value, flag):
  the censoring time is the recorded value.
- The envelope and likelihood-closure lemma in `ml-behaviour.tex` are
  per sample and do not need i.i.d., so they cover varying windows. The
  single observed law $T(P)$ and $\partial_T M$ need a common $T$.
- actuar::coverage builds a modified distribution of the payment for
  one fixed deductible and limit. With ground-up losses and windows as
  data, no per-observation distribution is needed.

Candidate scope: interval-valued observations (any censoring, varying
points) and one common truncation window; per-observation windows
later or never. Decision: Jonas.

## Families that become redundant

Recounted 2026-11-11 from the `relations` front matter (101 families).

- Truncation with a fixed window (8): `tnorm`, `tpois`, `tbinom`, `zipf`
  (zeta on $\{1,\dots,N\}$), `ztpois`, `ztbinom`, `ztgeom`, `ztnbinom`. A free
  bound is generic: its MLE is the sample extreme for every parent, because
  $P(A)$ shrinks with the window. Truncating an exponential family to a fixed
  window keeps it an exponential family in the same natural parameter, so the
  concavity certificate carries over for pois, binom, geom, zeta, norm and
  nbinom with size held (not with size free). `ztgeom` is already `geom`
  shifted by one.
- Zero-modified (5), once a hurdle at zero exists next to truncation:
  `zmpois`, `zmbinom`, `zmgeom`, `zmnbinom`, `zmlogarithmic`. The likelihood
  factorises into Bernoulli($p_0$) times the zero-truncated part, and the
  fitters already work this way (`zero_detail::modified_mle`).
  `zmlogarithmic` needs no truncation since `lgser` starts at 1.
- Arguable (3): `hnorm`, `hcauchy`, `ht`, the parent truncated at its own
  location (a tied bound, not a fixed window).
- Not affected: `zip`, `zib`, `zinb` (mixtures that do not factorise),
  `foldnorm` (an `abs` transform).

Escape targets among them: `tpois` (from tbinom), `ztpois` (ztbinom,
ztnbinom), `zmpois` (zmbinom, zmnbinom), `hnorm` (ht, sn, snorm, sstd, st),
`ht` (sstd, st). Under a generic mechanism these become "base family X,
truncated", which works if $T(\overline M) \subseteq \overline{T(M)}$ is used to
carry the base family's limits over. Keep the families until the general
mechanism has its own goldens and limits.

## Censoring support tiers (2026-11-11)

Censoring is a property of the data, not of the model: coefficients,
d/p/q/r, `rml` and the fitted law are unchanged. Only fitting, `logLik`, and
methods that resample data change. Every family can evaluate a censored log
likelihood (tail-accurate log CDF and log survival everywhere); what varies is
whether a fit can be verified.

Per family and scheme (`right`, `left`, `interval`), a `modifiers.censor`
block declares one of

- `certified`: structure gives a verified MLE. Candidates:
  - closed forms under right censoring: exp ($\hat\lambda = d/\sum x_i$, all
    times), pareto with known minimum, weibull and lomax with shape held;
  - profiles: weibull right-censored (scalar shape profile; uniqueness result
    to check), burr/lomax/pareto2 $k$-profile under right censoring and left
    truncation (worked example above);
  - log-concave location-scale and log-location-scale families under any
    censoring (right, left, interval, binned): norm, logis, gumbel, laplace
    and, through $\log x$, lnorm, llogis, weibull, invweibull. Pratt (1981,
    JASA, "Concavity of the log likelihood") gives concavity for censored and
    grouped data when the error density is log-concave; the exact
    parametrisation (we expect $(\mu/\sigma, 1/\sigma)$) is not checked.
- `local`: generic optimiser with the R6 score gate; reported under whatever
  TASK-150.2.5 settles for uncertified fits, never as a plain `Ok`.
- `not-implemented` (the default): refuse.

Generic existence rule: with right censoring and $d = 0$ exact observations,
report `AllCensored` before any search (finding 2: the all-censored atom).

### API and refusals

- Data: a two-column interval matrix `cbind(lower, upper)` (exact when
  equal, `upper = Inf` right-censored, `lower` at or below the support's
  lower bound left-censored), cells half-open per the interval conventions
  above. Accept `survival::Surv` objects by their structure (class and
  `type` attribute) without depending on survival.
- Never fall back silently: censored input to a family or scheme marked
  `not-implemented` stops with a specific error. Dropping the censoring and
  fitting the recorded values is the worst bug (principle 1).
- `model_select` on censored data skips such families and lists them in
  `skipped`, the mechanism that already exists for missing required
  coefficients. Log likelihoods on the same censored data stay comparable.
- Nonparametric bootstrap resamples (interval) rows; parametric bootstrap
  needs a censoring mechanism and is refused.
- Holds and truncation compose as for exact data; censoring plus the `zero`
  knob is `not-implemented` at first.

### Medium-term scope

Right censoring only, `certified` for the families listed above, and
`not-implemented` everywhere else. Then the log-concave location-scale group
with interval censoring (the same concavity proof, so cheap), then `local`
for the rest once TASK-150.2.5 defines uncertified fits.

## Suggested order

1. Right censoring and fixed left truncation (survival-analysis case).
2. Generic local fits with the R6 score gate for every family.
3. Certify only families whose structure survives (Burr, Weibull, Lomax,
   Pareto: the $k$-profile carries over).
4. Interval censoring and right truncation later; most of the new
   boundary curiosities live here.

## Trigger to revisit

TASK-101 is done and the certification tasks (TASK-116, TASK-140) are
settled, or a user needs censored/truncated fits.

## Verification

- Findings 1-3 above: numerical oracle sweeps (as in
  `dev/research/ml-behaviour-sweep.R`) on censored/binned Burr samples,
  then written proofs in `dev/research/`.
- Censored fits reduce to the current goldens when nothing is censored
  or truncated.
- Truncated base family reproduces `tnorm`/`ztpois` goldens before
  those families are retired.

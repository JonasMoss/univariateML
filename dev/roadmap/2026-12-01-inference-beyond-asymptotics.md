# Inference beyond first-order asymptotics: brainstorm

**Status:** brainstorm (Jonas, 2026-12-01), not scheduled. Builds on the
[pointwise asymptotics goal](2026-11-30-pointwise-asymptotics.md). Showcase material:
what a library that knows its closure geometry can say that no other ML library can.

Ranked by how much each idea reuses what we already have (atlas, escape theorems,
limit models, Lean).

## Direct reuse of the atlas

1. **Bounded likelihood-ratio regions.** The LR region
   $\{\theta: 2(\hat\ell-\ell(\theta))\le q\}$ is unbounded exactly when some escape has
   limiting log likelihood $\ge \hat\ell-q/2$, with a caveat at equality: a face strictly above the cutoff is
   reached, one strictly below is not, and at equal height the approach decides (an extra test; counterexamples and
   the full criterion in the [LR-regions report](../research/evaluations/2026-12-01-lr-regions-report.md), TASK-627).
   Faces with infinite likelihood supremum make the LR drop unavailable rather than every region unbounded. The atlas already computes those
   suprema (the reduced face sup in the NIG criterion). Finite-sample and exact: report
   "this interval contains the limit model (normal, Cauchy, ...)" instead of an
   interval that silently runs to the end of a grid.
2. **Population atlas and misspecification.** Replace the sample by a distribution $F$:
   when does the KL projection $\theta^*(F)$ exist and is it unique, and when is it a
   limit model (t with free df fitted to normal $F$ gives $\nu=\infty$; NIG to normal $F$
   lands on the normal apex)? Sandwich validity: $A(\theta^*)$ nonsingular and
   $B=E[ss^\top]$ finite, i.e. moment conditions on $F$ per family (gamma: $E X^2$,
   $E\log^2X$). Misspecified truth at a face gives boundary asymptotics under
   misspecification.
3. **Large deviations of escape.** For interior $\theta_0$,
   $P(\text{no MLE})\approx\exp(-n\inf\{\mathrm{KL}(Q\Vert P_{\theta_0}): Q\in N\})$ with $N$
   the nonexistence set from the atlas (Sanov). Negative binomial: underdispersion,
   a Cramér rate in closed form.
4. **Escape breakdown point.** The smallest fraction of replaced points that forces
   nonexistence or an escape. The collapse theorems give it directly (NIG: a common
   extreme value at mass $1/3$). Compare with the ordinary breakdown (estimate
   $\to\infty$ inside the model).
5. **Family intersections and Vuong.** Gamma $\cap$ Weibull = exponential, etc. At an
   intersection the Vuong statistic is degenerate (zero variance), so the usual test is
   wrong there. The intersection graph of ~100 families is computable from the
   parametrizations and the limit models.

## Variance estimation

5a. **Consistency of the variance estimate.** Plug-in $I(\hat\theta)^{-1}$: in probability
    from consistency and continuity of $I$ (continuous mapping), almost surely when the MLE is
    strongly consistent (Wald gives a.s.). Observed information $-n^{-1}\ddot\ell_n(\hat\theta)$:
    needs a uniform LLN for $\ddot\ell$ near $\theta_0$ (a local envelope). Sandwich under
    misspecification: the same plus moments of $F$. Fails at singular and boundary points
    ($I(\theta_0)$ singular, the estimate blows up) and is undefined for nonregular support.
    Distinguish the asymptotic variance from $\lim n\,\mathrm{Var}(\hat\theta_n)$: the MLE may
    have no finite moments, or fail to exist with positive probability. Observed versus
    expected (Efron and Hinkley 1978). Lean: the plug-in statement is cheap and a natural
    next theorem for the Asymptotics library.

## Bootstrap

6. **Bootstrap validity card per local type.** Regular: consistent (parametric
   bootstrap needs the MLE to be regular, i.e. locally uniform, at $\theta_0$). Boundary:
   inconsistent (Andrews 2000), fixes by $m$-out-of-$n$ or subsampling. Nonregular support:
   the bootstrap of the maximum fails (Bickel and Freedman 1981). Singular (skew-normal):
   open; check.
7. **Bootstrap nonexistence.** Resamples have ties, and ties trigger the collapse
   conditions (NIG mass thresholds, constant resamples with probability $n^{1-n}$). The
   exact probability that a resample has no MLE is computable from the atlas; it
   matters for small $n$. Parametric bootstrap from a fit near a face reproduces escapes
   with probability near $1/2$.

## Second-order accuracy

8. **Interval accuracy per family.** Under the smooth-function-of-means model and
   Cramér's condition (Hall 1988, 1992): percentile and basic intervals are first-order
   (one-sided coverage error $O(n^{-1/2})$); BCa and the studentized bootstrap are
   second-order ($O(n^{-1})$); symmetric two-sided bootstrap-$t$ reaches $O(n^{-2})$. The
   MLE of a general family needs the M-estimator Edgeworth theory (Bhattacharya and Ghosh
   1978). Lattice families (Poisson, negative binomial, binomial) violate Cramér's
   condition: the statements change, a per-family flag.
9. **Analytic corrections.** Closed-form BCa acceleration from the score skewness,
   Cox and Snell $O(n^{-1})$ bias, Bartlett-corrected LR (coverage error $O(n^{-2})$),
   Barndorff-Nielsen $r^*$ (relative error $O(n^{-3/2})$), $p^*$ (exact for
   location-scale and other transformation models: exact conditional inference given
   the configuration ancillary), ABC intervals, prepivoting / double bootstrap. Each is a
   symbolic computation per family; the C++ core could ship them.
9a. **Choice of scale for Wald and bootstrap-$t$.** Wald and bootstrap-$t$ depend on the
    parametrization; LR, $r^*$, percentile and BCa do not. The $n^{-1/2}$ Edgeworth term of a
    studentized scalar pivot $(g(\hat\psi)-g(\psi))/\widehat{\mathrm{se}}$ has two coefficients, a bias
    term and a skewness term, and $g$ gives one function ($g''/g'$). So a transform can remove the
    skewness term (an ODE), and the bias term needs an explicit shift (Efron's $z_0$). One-sided
    second-order accuracy needs both; equal-tailed two-sided intervals are $O(n^{-1})$ anyway. Candidates:
    variance stabilizing $g'\propto I^{1/2}$; Amari's $\alpha$-parametrizations (natural $\alpha=1$,
    variance stabilizing $\alpha=0$, normal likelihood $\alpha=1/3$; Sprott 1973, Hougaard 1982,
    Kass and Slate 1994; Wilson-Hilferty's cube root is the gamma case). BCa is Efron's answer: it
    behaves as if the normalizing transform were known.
    - *Scalar interest parameter $\psi$ with nuisance $\lambda$ (intervals, not regions):* the
      required $g''/g'$ generally depends on $\lambda$, so a fixed transform of $\psi$ does not exist.
      A plug-in transform $g(\cdot;\hat\lambda)$ should stay second order (the plug-in error enters
      at $O(n^{-1})$); to be checked.
    - *Joint regions (ellipsoids):* one reparametrization that symmetrizes every direction at once
      need not exist (the $\alpha=1/3$ connection is not flat). Use Bartlett-corrected LR regions
      (coverage error $O(n^{-2})$).
    Box-Cox is a different question (estimating a data transformation): it is one more family to
    fit, and its normal version is not a proper density except at $\lambda=0$.
10. **Non-uniformity near faces.** All second-order expansions degrade as $\theta_0$
    approaches a face or a singular point (Leeb and Pötscher; Andrews and Cheng 2012 on
    identification strength). Measure coverage along paths into each face.

## Uniform inference

Pointwise limits say nothing about $\sup_\theta\lvert P_\theta(\theta\in C_n)-(1-\alpha)\rvert$. The closure
geometry is exactly what decides uniformity.

11. **Drifting-parameter limits per face.** Andrews, Cheng and Guggenberger (2020, "generic results for establishing
    asymptotic size"): asymptotic size is the worst limit over sequences $\theta_n$, and near a face these are
    indexed by a local parameter $h$ (distance to the face times $\sqrt n$, in $[0,\infty]^k$). Each atlas face
    gives one family of limit experiments; asymptotic size is $\sup_h$ of the limiting coverage. Size-corrected or
    hybrid critical values (Andrews and Cheng 2012, identification strength) repair Wald and LR near faces and near
    singular points (skew-normal $\alpha\to0$, where the rate changes).
12. **Interior compacts.** On compact $K$ inside the interior, Wald and LR are uniform when the pointwise theorems
    hold along every convergent sequence $\theta_n\to\theta\in K$ (equivalently, locally uniform LAN plus a uniform
    CLT). Lean target: restate the regular theorems along sequences; needs a triangular-array (Lindeberg) CLT or
    Berry-Esseen, neither in pinned Mathlib (checked 2026-12-01). Lindeberg is a small module on top of Mathlib's
    characteristic-function CLT (row-i.i.d. suffices here: local moment bounds give the Lindeberg condition).
    Le Cam's third lemma covers only $\theta_n=\theta+h/\sqrt n$, not arbitrary $\theta_n\to\theta$.
13. **Free uniformity from equivariance.** For location-scale families Wald and LR coverage does not depend on
    $(\mu,\sigma)$ at all (pivots), so uniformity reduces to the shape parameters only; for log-location-scale
    families likewise. A per-family statement of which coordinates coverage can depend on.
14. **Lattice families.** Binomial Wald coverage is poor near $p\in\{0,1\}$ and oscillates in $p$ and $n$: known
    since at least Ghosh (1979) and Blyth and Still (1983), Vollset (1993), Agresti and Coull (1998); Brown, Cai and
    DasGupta (2001) is the systematic account (poor coverage even for large $n$ and central $p$, "lucky" and
    "unlucky" $n$). Wilson (1927) and LR are much better, Clopper-Pearson (1934) is uniformly conservative. The same
    Two separate effects: the oscillation is intrinsic to the lattice (only $n+1$ possible intervals; every
    nonrandomized interval has it, amplitude $O(n^{-1/2})$ one-sided, so no transform or correction gives second-order
    accuracy; only randomized intervals remove it), while the smooth part of the coverage error depends on the
    method and the scale (Wald is not invariant; score/Wilson and LR are). Wald on the logit or arcsine scale changes the
    smooth part only, and logit Wald breaks at $x\in\{0,n\}$. The same
    question for Poisson, negative binomial, zeta, CMP: which intervals are uniformly valid on the whole parameter
    space, and the worst coverage as a function of $n$.
15. **Bootstrap and subsampling uniformity** (Romano and Shaikh 2012): subsampling is uniformly valid under conditions
    that pointwise validity misses; check them per local type.
16. **Impossibility results.** Post-selection (Leeb and Pötscher): selecting between a family and its limit model
    (t versus normal, NIG versus its faces) and then reporting the selected model's interval cannot be uniformly
    valid. Relevant because the package's model selection and escape reporting are exactly such a selection.
17. **Closed models (Jonas, 2026-12-04).** Should a family's model class include its limit models (Lomax plus the
    exponential, Student t plus the normal)? Dropping them is like $X\sim N(\theta,0)$ with $\theta\in(1,2)$:
    why drop 1 and 2? Pointwise, the closure is already in use: the face rows of the coverage map (truth at a limit
    model, e.g. the t face with $P(\hat\tau=0)\to1/2$) only make sense in the closed model, since the open-model
    MLE escapes with positive probability; at interior truths the closure changes nothing pointwise. It matters for
    uniform inference: near a face the local parameter $h=\sqrt n\cdot$distance indexes the limit experiments (item
    11), and a uniformly valid confidence set must be allowed to contain the limit model. In the boundary chart
    ($\tau=1/\kappa$, $\tau=1/\nu$) the closed model is a manifold with boundary and an LR set like $[0,\tau_u)$
    is natural; in the public chart it is $[\kappa_l,\infty]$. The domain need not change for estimation (the
    escape outcome already returns the named limit model), but inference outputs should be able to include it.
    Decide when uniform inference is scheduled.

## Other

17. **Jeffreys / Firth penalty as an existence fix.** Does the Jeffreys-penalized
    likelihood close every escape (known for t df)? An atlas column.
18. **Efron curvature** per family: zero for exponential families, $5/2$ for Cauchy
    location; a scalar summary of how far from exponential each family is.
19. **Goodness of fit with estimated parameters.** Pivotal null for location-scale
    families; parametric bootstrap otherwise (Babu and Rao 2004).

Bayesian (Bernstein-von Mises) stays out of scope.

## Trigger to revisit

After the regular-case Lean families land and the first boundary type (NIG faces) has
its written asymptotics. Item 1 can go earlier: it needs only the atlas.

## Verification

Per item: simulation of coverage or escape frequencies against the prediction, a
written derivation, Lean where cheap (items 1, 4, 12 and the regular half of 6 are
candidates).

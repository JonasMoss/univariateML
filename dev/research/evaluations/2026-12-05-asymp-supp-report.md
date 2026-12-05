# TASK-675 — support-change truths and held endpoint fits

2026-12-05 · `codex/asymp-supp` · working-copy report (no commit).

## Scope and grading

The inventory is the 129 rows with `local_type=support-change` and
`status=none`, excluding fpareto, genbeta, nsbeta, pareto3, pareto4,
fatigue, ged, sged. A regime denotes the **held** coefficients, not the
free ones. I distinguish an actual global MLE (including a likelihood
maximum in a specified closure of laws), a proved nonexistence, a local
experiment, and a candidate rate. In particular, a convergence theorem
for a fixed finite nuisance is not a theorem for an estimated nuisance,
a convergence theorem for an oracle is not an MLE theorem, and
whole-domain confinement at an interior truth does not automatically
confine estimates at a support-changing truth.

## Results and mathematical corrections

### Discrete uniform

`DiscreteUniformCells.singleton_exact` strengthens the existing
occupancy theorem: at singleton truth every positive sample size has
the unique maximizing singleton interval, simultaneously for both free
endpoints and either single-endpoint hold. There are no continuous
parameters, no nontrivial information matrix and no nondegenerate
scaled error. No escape can improve the saturated likelihood one; the
finite compatible-interval argument rules out every competitor. This
closes all three singleton rows.

### GPD

`GPDThresholdObstruction.freeThreshold_unbounded` is the positive
shape escape with threshold equal to an observed minimum, shape
(2n), scale (e^{-t}). For every finite target log likelihood there
is a competitor above it. This is independent of the true shape
and closes the three all-free rows **as nonexistence**, not as endpoint
limits. This proof reuses the actual GPD finite-data domain; it does
not incorrectly invoke the held-threshold joint theorem.

For shape held, (1<\alpha=-1/\xi), the likelihood is monotone in
threshold at fixed width. In normalized excess coordinates, write
(m) for threshold, (A) for width, (e=m+A) for the upper endpoint,
and (b) for the held-threshold oracle. There is an exact global
comparison (Chebyshev's sum inequality for the two inverse-distance
vectors):
\[
m=X_{(1)},\qquad 0\le b-e\le(\alpha-1)m,
\qquad 0\le b-A\le\alpha m.
\]
The derivative proof is only on the feasible interior, after excluding
zero likelihood. No Hessian is evaluated through support contact.
The width/oracle discrepancy tends to zero on every sublinear scale.
In normalized coordinates the lower threshold has the (n)-scale
Exponential((\alpha)) limit; the width has the same fractional
Poisson-root or critical Gaussian (N(0,1)) law as the oracle. In
physical coordinates multiply the width error by the true width and
divide it by (\alpha) for the scale error; the critical physical
scale variance is (\sigma_0^2). This establishes marginal limits
for the two nonregular held-shape rows, but not their joint
independence. The interior row also includes zero and positive shape,
which require a different likelihood argument.

Held scale does **not** suffer the all-free unboundedness:
`GPDHeldThreshold.heldScale_likelihood_bound` bounds the likelihood
by (\sigma^{-n}). Threshold is an observed minimum in the
nonuniform model. At a negative shape it still moves the lower edge
at (n^{-1}), in addition to the upper edge at its Smith rate.
For the shape-only fit with threshold and scale held, endpoint
motion and the regular shape direction are coupled by
(b=-\sigma/\xi); the existing fixed-shape and free-shape theorems
cannot be substituted without a restricted-score localization proof.

### GEV

The existing whole-domain confinement and compact separation for
(\alpha>1) restrict to every true-containing hold, as proved in
`Endpoint.GEVHeld.held_consistency`. Its relations give the
three restricted charts: location hold (a-a_0=e-e_0), scale hold
(a-a_0=(a_0/\alpha_0)(\alpha-\alpha_0)), shape hold
(\alpha=\alpha_0). These leave one bulk direction and one
endpoint direction, except at the uniform/jump limit. The all-free
oracle transfer uses unconstrained nuisance stationarity and is not
a theorem for any of these restrictions. In particular projecting
the all-free estimator post hoc is not a proof of a constrained
MLE. The restricted local quadratic/Poisson comparison and its
localization remain missing. Shapes below the fitted lower bound
must not be included; at (\alpha=1) the jump experiment differs
from the (1<\alpha<2) Poisson root.

### Tukey lambda

In physical order (location, scale, shape), the endpoints are
(\mu\pm\sigma/\lambda). `TukeyLambdaEdges` proves the
exact endpoint values, reflection and the one-sided quantile limits
for (0<\lambda<1) and (\lambda>1):
\[
Q_{\mu,\sigma,\lambda}(u)-e_L
\sim (\sigma/\lambda)u^\lambda\quad (0<\lambda<1),\qquad
Q(u)-e_L\sim\sigma u\quad(\lambda>1).
\]
Thus the lower/upper CDF's edge exponent is (1/\lambda)
when subuniform, not (\lambda); it is one above one. The
classification's critical scale at (1/2) and fractional scale at
(1/2<\lambda<1) pass this edge check. The nonzero edge-density rate
above one is (n). These are observation-edge/quantile calculations,
not MLE limits. The existing regular whole-domain envelope was proved
for a full-line truth, and its truth-positivity hypothesis fails here.
For the bounded model one must work with extended log likelihood or
square-root ratios, not real log zero. Full fitted free-shape domain
restricts `lambda <= 1`; the rows with free lambda and
`lambda>=1 (away from uniform aliases)` have no such non-alias truth
on that domain. For held lambda above one the existing density wrapper
is restricted to `wideDomain` with shape at most one; the quantile
definition remains valid but one must extend the density/likelihood
implementation before a transfer. At exactly one the law is uniform,
also at two after changing scale; neither is an ordinary non-alias
shape row. For the six hold masks the directions of one or both
endpoints are obtained from (e_L,e_R) above; when shape and
scale both vary the endpoint-preserving tangent is a further
root-n candidate. The joint edge likelihood process, uniform
localization (including the held location escape to negative
unbounded shape), its argmax uniqueness and the constrained tangent
comparisons are not established.

### Two-piece standardized normal and Student

`TwoPieceSupportMass` proves the exact mass split in the actual
families, using the already normalized density and the affine
physical chart. At the natural join (m) with widths (l,r>0),
the left leakage is (l/(l+r)=1/(1+\xi^2)), the right is its
complement. The integral is translated to the centered half Gaussian
or the symmetric Student half integral. The width-chart theorem
constructs actual interior parameters for every split in (0,1) at
fixed join and total width (and fixed inverse df for Student).
For local alt of leakage (h/n), the generic exact leakage TV
bound is (h^2/n) against Poisson((h)); this verifies the width
coordinate and alternative experiment at a fixed join. It does not
prove the likelihood argmax or independence of the estimated join,
bulk width and narrow width. At the reflected truth the roles of
the two widths exchange. At the half-normal face one additionally
needs to couple the (1/\nu) direction and the narrow width.
A held reported mean or sd induces a nonlinear restriction on join
and total width (the existing report/chart equations explicitly show
this), so the fixed-join experiment cannot be passed off as those
held-moment fits.

Three sstd rows at the two-df limit are not support changes:
the ordinary-scale two-piece Student law has full support at
(\nu=2). The standardized sd diverges while ordinary width
and skew remain finite. A one-sided full-support chart in inverse
df is appropriate; the two-piece regular truth law in the current
module requires (\nu>2). A law, score moments and an expected-gap
argument at the closed ordinary-scale t2 truth need to be supplied
before applying the face Hessian theorem. The held skew or mean
restrictions must then be expressed in those coordinates.

### Standardized Student all free

The corresponding `std` t2 row is a full-support face rather than
a moving support experiment. `StdAllFreeT2Support` proves the
actual all-free closure chart limit using the StudentHeavy
whole-line confinement (location collapse, scale collapse/escape,
shape faces; the existing compact separation covers the larger
domain). In the coordinates location, ordinary log scale,
(t=1/\nu\in[0,1/2]), the tangent is exactly (h_t\le0).
The ambient Hessian is integrably dominated at the t2 point;
the score covariance/negative expected Hessian and positive
definiteness are the StudentHeavy theorems. Thus the root-n
limit is the information-metric projection onto that halfspace,
not an endpoint Poisson law. The reported inverse sd squared
equals (\exp(-2\ell)(1-2t)); its root-n limit is the same
projection's (t)-coordinate times (-2\exp(-2\ell_0)).
Unlike a divergent sd, this coordinate is defined on the closure.
The coefficient law is in chart coordinates; an unscaled infinite
sd is not a real-valued root-n estimator.

### Inverse Burr and Burr, scale held

On the inverse-Burr fixed-scale power face every observation lies
strictly below the held scale almost surely. The existence library's
`ShapeFacesInverseBurr.held_scale_face` is a strict comparison
against **all** finite competitors, not just the particular escape
path. On the Burr Pareto face the reciprocal statement follows from
`BurrHeld.scale_pareto_supremum`. In logs, the escape product of
the two shapes is the effective exponential rate, the held threshold
does not move, and the chosen face has exact zero transverse error.
The fitted surviving rate is the reciprocal empirical mean log
distance; via the exact exponential data transform and delta method
its root-n variance is (a^2), information (1/a^2).
The power profile is linked to the unique actual power likelihood fit.
There is no nondegenerate (n)-scale endpoint error in the held-scale
rows. This differs fundamentally from the all-free inverse-Burr
row, where endpoint motion competes with width and the supremum
must be compared with the other faces.

### Discrete pair laws: bbinom, cmb, cmp, dgamma, dnorm, dweibull

`PairSupportLimits` gives a common exact-law result and the
Bernoulli proportion CLT. Reusing `PairClosureInstances`,
the actual interior two-cell laws lie in the weak closure,
not just in an invented relaxation. Entire true support is eventually
occupied a.s.; saturation gives equality to the empirical two-cell law
as the unique maximizing *law*, even against competitors of arbitrary
support and larger size. This is a uniform exclusion of all competing
laws by the factor (total pair mass)^n and the conditional Bernoulli
likelihood. No fitted finite coefficient vector which assigns positive
leakage is a maximum. In particular, the (n)-scaled fitted leakage is
exact zero, and the mixture probability has variance (p(1-p)/n)
(information (1/(p(1-p)))). There is no identifiability assertion
for an arbitrarily diverging coefficient, or for an integer size
sharing the same pair law. The shape of the likelihood in the
mixture coordinate follows from the exact binomial experiment.

The paths reused are: beta-binomial endpoint mixing at total
concentration zero; CMB exposed adjacent and end pair rays;
discrete gamma shape to infinity with latent boundary centering;
rounded normal variance to zero at a cell boundary; discrete
Weibull power to infinity with survival probability at the
boundary fixed. CMP has an **actual** fixed conditional proportion
leakage chart from `CMPAtoms.adjacent_pair_chart` and
`cmp_pair_poisson` proves a Poisson limit under nearby model laws
with intensity (h/n), not just an expression for a count at
the boundary. The CMB fixed-size exposed-ray chart realizes exact conditional
mixture and total leakage (including the free-size model through its
fixed-size submodel). Beta-binomial has a positive first-order
leakage slope along the positive concentration ray. Rounded normal
and discrete Weibull realize exact total leakage through their
centered CDF and survival charts, respectively, with mixture drift
bounded by leakage. The generic marginal Poisson theorem then
applies to actual family laws. For discrete gamma the closure-law
MLE and mixture CLT are proved, but the attempted actual local
chart is not completed: the existing gamma quantile and its
specification are private, and a public replacement with joint
shape continuity and a cell-mass identity is needed. Generic
rare-count convergence cannot replace that existence proof.
The CMB probability-held rows have an additional issue:
the fixed-size exposed equal-height pair has a fixed conditional
probability, but free size can introduce other conditional ratios.
Existing `CMBHeldPairs2` is fixed size; an unrestricted held-prob
maximum needs comparison with all sizes and their escape closures.
It is not justified to apply the free-mixture saturation theorem
to that smaller model.

### Triangle

For interior mode with both the mode and one endpoint held,
`TriangHeldEndpointSupport` proves the actual unrestricted
one-dimensional likelihood maximizer limit, using monotone
reciprocal-distance score crossing, the critical edge-score CLT,
and reflection for the opposite endpoint. The variance of
the scaled right endpoint is (b-a)(b-c), and of the left
endpoint is (b-a)(c-a), at scale sqrt(n log n).
The derivative is strictly decreasing in the appropriate
positive score coordinate; the score crossing controls the
global maximum rather than assuming local maximization or
localization. These two rows require no bulk nuisance
information. For other hold masks, the mode and/or other
endpoint moves; a restricted joint score comparison and
localization remain missing. At the mode/endpoint collision
one must also handle the moving seam and a one-sided tangent;
an interior-mode Hessian cannot establish that collision limit.

### PIG shape held

The row's displayed path is zero mean with positive held shape,
not an ordinary positive-mean Poisson law. The exact gap
(d=\sqrt{2\lambda+(\lambda/\mu)^2}-\lambda/\mu)
is a bijection onto (0<d<\sqrt{2\lambda}).
`PIGMeanZeroSupport` uses this to realize any small leakage
(q=1-e^{-d}) in the actual held-shape law. The zero sample has
probability one; the unique closure maximizing law is the atom,
the deviance is exactly zero, and the interior mean-positive
likelihood supremum is strictly unattained. Actual leakage (h/n)
alternatives have uniform TV bound (h^2/n) relative to Poisson((h)).
The closure mean error is exact zero; the finite parameter does not
have an MLE at this truth.

### Skellam

The existing `SkellamLeakage` gives the physical inward rate
(\mu_{\rm other}=h/n) with escape count intensity
(e^{-\mu_{\rm surviving}}h) and a uniform compact-local TV
bound (and reflection). That does not establish the global MLE
on a Poisson-sided truth: the conditional distribution on the
observed half-line may change at the same order as the escaped
mass. Need a uniform negative score margin at the boundary
against all finite competing rates, root-n surviving rate transfer
and its joint law. The interior Skellam confinement assumes
positive mass on both signs, and hence does not apply to the
boundary truth.

### Other limit-family paths and obstructions

For uniform Bhattacharjee (four masks), normal convolution scale
goes to zero while the half-width stays positive. The interior
confinement proof uses a positive normal scale and separation
against the uniform trace. At the uniform truth the trace is
the target rather than an excluded competitor. Both edge layers
have jump density; the local likelihood needs the Gaussian
convolution transition at (n^{-1}) and a simultaneous constrained
argmax in the width, location and blur parameters. The contact
penalty at held width rules out reusing a moving-width trace.
EMG's translated exponential has the analogous single normal
convolution layer, with a positive jump density at the left edge.
Interior EMG confinement likewise doesn't provide face
localization or the nuisance/edge product limit.

Double Pareto (four rows) has an exact logarithmic two-sided
exponential representation. The rate going to infinity destroys
one side's mass, while the surviving log-rate remains regular.
A plausible transverse scale is reciprocal rate (n^{-1});
free log threshold is also (n^{-1}). The joint likelihood
requires the one-sided exponential transition process and the
actual optimizer's localization. In particular a fixed-data
likelihood contact value is not an asymptotic edge law. Held
right/left rate removes one regular bulk direction; a surviving
rate held is not to be treated as estimated.

GB2 Pareto/power faces arise as the power goes to infinity,
one beta shape goes to zero at reciprocal-power speed, and the
scale approaches an endpoint. The physical log-coordinate
layer has positive one-sided limiting density; the double Pareto
face instead retains both tails and has a kink at the join (full
positive support). Thus the GB2 double Pareto row is not a literal
support change. The other beta shape may vary with the layer
width and needs a simultaneous profile. The interior beta-prime
and GB2 confinement cannot supply the required face-truth
uniform comparison; no claimed rate for the unresolved
coefficient chart.

Generalized gamma (four rows) in log observation coordinates:
(k=Q^{-2}), (A=1/(\sigma|Q|)), and the finite limiting
endpoint is (mu). The signed path gives one-sided
exponential tails in logs; for endpoint contact the dossier
requires (k\exp(A\varepsilon(\mu_0-\mu)/k)\to0).
This is a finite-sample trace condition, not a localization
theorem for samples with extremes at (n^{-1}). Need uniform
boundary-layer expansion of the likelihood, contact shift
comparison, and nuisance rate/argmax; holding (mu) removes
the shift but not the layer. Existing GenGamma interior envelopes
exclude the limit truth and so do not suffice.

Transformed / inverse transformed gamma (four rows): the
shape (k\to0), power (p\to\infty), product (kp\to d)
generate the power / Pareto truth. At held scale the existence
theorems `Shape2TrGamma.held_scale_power_trace_beaten`,
`Shape2InvTrGamma.held_scale_pareto_trace_beaten` show that
the fixed-endpoint trace is **strictly beaten** at a finite
parameter, even when every observation is strictly in the
face support. Therefore a deterministic exact-face selection,
as in held inverse Burr, would be wrong. The local layer
(1/p) and gamma normalization need to be balanced jointly;
the all-free endpoint is a further unknown parameter.
Expweibull power faces similarly need the power/shape-product
chart and a boundary-layer likelihood process; the free-scale
path has a contact clearance requirement, so a held-scale
analysis does not transfer directly.

PGW's power-transformed Gompertz face
(c\to\infty, a=s c^{1/b}) retains full positive support;
it is a shape face, not a moving endpoint. The limiting
cumulative hazard is (exp((x/s)^b)-1). A candidate regular
one-sided chart uses (1/c), but score independence and
dominated information at that truth still need proof.
The lower-threshold conditional Weibull face is instead a
genuine jump-support change, (b\to\infty, c=k/b), with positive
density at (s). Need the threshold/width Poisson experiment
and uniform exclusion of the competing Gompertz and Weibull
escapes; existing PGW interior consistency is not a
face-truth proof.

Half Student (three rows): threshold moves with positive
density and a finite-shape bulk, so the candidate threshold
rate is (n); in the half-normal limit inverse df is a
one-sided regular candidate. The existing held-location
half-Student CLT uses reflection at a *fixed* location and
does not allow the fitted location to depend on the sample
minimum. Need the finite-sample maximizer relation, global
scale/shape confinement including scale collapse, then
replacement of the true threshold by the minimum at the
root-n nuisance scale with a joint extreme/Gaussian limit.

Skew-normal and skew-t half laws: unlike the two-piece width
chart, the finite density is a smoothed selection probability
(CDF kernel) times a symmetric normal/Student density.
The actual width (1/|\alpha|) sets the edge layer, not a
literal mass fraction. At a finite t shape the layer's marks
depend on the Student selection kernel. At the half-normal seam
both shape and layer are varying. The interior SkewNormal /
SkewStudent confinement excludes the half face rather than
confining a fit toward it under half truth. Need a uniform
edge-process comparison in its location and reciprocal skew,
with nuisance-information identity and the slow tails.
Both reflected paths also require the same comparison.
No Poisson argmax theorem transferred from the hard endpoint
alone is justified.

NIG: the Cauchy top edge and skew-Cauchy sides retain full
real support; it is the heavy tail and exponential tempering
that become nonregular, rather than finite endpoints.
The oriented Lévy corner additionally changes the support.
At the Cauchy top, tail order one leads to a candidate
(n\alpha\delta) scale; on a skew-Cauchy side the long
tail has index one half and the candidate tempering scale is
(n^2\), with a square-root normalization. A joint limit
needs an actual uniform expansion of the Bessel normalization
and tail likelihood along compatible physical holds,
joint stable-sum and bulk Gaussian limits, and maximum
localization against all other NIG closure edges.
The existing finite-truth NIG Bessel envelopes and compact
separation do not establish these expansions at zero
tempering. For held beta the skew-Cauchy side requires
the corresponding nonzero beta; at the Cauchy top it must
be zero. These are not unrestricted two-dimensional directions.
The Lévy corner has an additional vanishing-side / jump
or inverse-Gaussian boundary coordinate. No established
coefficient law for these eight rows.


## Row-by-row disposition

Snapshot of the exact coverage selection. **This is a partial
completion of TASK-675, not a claim that every remaining row is
closed.** The remaining obligations above are mathematical proof
obligations, not established impossibility results. In particular
the family escape relations alone do not constitute a boundary-truth
uniform localization theorem. The coverage CSV has not been edited.

Legend: closed = theorem in the stated closure-law or reported
finite-coordinate chart; nonexistence = prediction replaced by a
global likelihood obstruction; incompatible = no nonalias truth in
the current free-coordinate domain; partial = a relevant theorem
but not the full predicted MLE experiment; open = no new complete
theorem for the row.

| # | Family | Held | Point | Disposition |
|---:|---|---|---|---|
| 1 | bbinom | all free | two-point endpoint mixture at finite size>=2 | closed |
| 2 | bbinom | size | two-point law on 0 and n [atlas limit 2] | closed |
| 3 | bhatt | all free | unif [atlas limit 1] | open |
| 4 | bhatt | a | unif [atlas limit 1] | open |
| 5 | bhatt | a+mu | unif [atlas limit 1] | open |
| 6 | bhatt | mu | unif [atlas limit 1] | open |
| 7 | burr | scale | pareto [atlas limit 5] | closed |
| 8 | cmb | all free | adjacent two-point law [atlas limit 3] | closed |
| 9 | cmb | all free | endpoint two-point law [atlas limit 4] | closed |
| 10 | cmb | prob | adjacent two-point law [atlas limit 3] | closed (merged lattice follow-up) |
| 11 | cmb | prob | endpoint two-point law [atlas limit 4] | closed (merged lattice follow-up) |
| 12 | cmb | size | adjacent two-point law [atlas limit 3] | closed |
| 13 | cmb | size | endpoint two-point law [atlas limit 4] | closed |
| 14 | cmp | all free | adjacent two-point law [atlas limit 1] | closed |
| 15 | dblpareto | all free | pareto [atlas limit 1] | open |
| 16 | dblpareto | all free | power [atlas limit 2] | open |
| 17 | dblpareto | left_rate | power [atlas limit 2] | open |
| 18 | dblpareto | right_rate | pareto [atlas limit 1] | open |
| 19 | dgamma | all free | adjacent two-point law (binomial size 1, translated) [atlas limit 2] | closed (merged lattice follow-up) |
| 20 | dnorm | all free | adjacent two-point law (translated Bernoulli) [atlas limit 2] | closed |
| 21 | dunif | all free | singleton interval | closed |
| 22 | dunif | max | singleton interval | closed |
| 23 | dunif | min | singleton interval | closed |
| 24 | dweibull | all free | adjacent two-point law [atlas limit 3] | closed |
| 25 | dweibull | all free | adjacent two-point [atlas limit 4] | closed |
| 26 | emg | all free | translated exponential [atlas limit 2] | open |
| 27 | expweibull | all free | power [atlas limit 5] | open |
| 28 | expweibull | scale | power [atlas limit 2] | open |
| 29 | gb2 | all free | pareto [atlas limit 7] | open |
| 30 | gb2 | all free | power [atlas limit 8] | open |
| 31 | gb2 | all free | dblpareto [atlas limit 9] | open |
| 32 | gengamma | all free | power [atlas limit 1] | open |
| 33 | gengamma | all free | pareto [atlas limit 2] | open |
| 34 | gengamma | mu | power [atlas limit 1] | open |
| 35 | gengamma | mu | pareto [atlas limit 2] | open |
| 36 | gev | mu | xi=-1/2 | partial |
| 37 | gev | mu | xi<-1/2 | partial |
| 38 | gev | sigma | xi=-1/2 | partial |
| 39 | gev | sigma | xi<-1/2 | partial |
| 40 | gev | xi | xi=-1/2 | partial |
| 41 | gev | xi | xi<-1/2 | partial |
| 42 | gpd | all free | interior (regular stratum) | nonexistence |
| 43 | gpd | all free | xi=-1/2 | nonexistence |
| 44 | gpd | all free | xi<-1/2 | nonexistence |
| 45 | gpd | mu+sigma | xi=-1/2 | closed |
| 46 | gpd | mu+sigma | xi<-1/2 | closed |
| 47 | gpd | sigma | interior (regular stratum) | open |
| 48 | gpd | sigma | xi=-1/2 | open |
| 49 | gpd | sigma | xi<-1/2 | open |
| 50 | gpd | xi | interior (regular stratum) | partial |
| 51 | gpd | xi | xi=-1/2 | closed |
| 52 | gpd | xi | xi<-1/2 | closed |
| 53 | ht | all free | interior | open |
| 54 | ht | all free | hnorm [atlas limit 1] | open |
| 55 | ht | sigma | interior | open |
| 56 | invburr | all free | power [atlas limit 4] | open |
| 57 | invburr | scale | power [atlas limit 5] | closed |
| 58 | invtrgamma | all free | pareto [atlas limit 4] | open |
| 59 | invtrgamma | scale | fixed-endpoint Pareto face [atlas limit 1] | open |
| 60 | nig | all free | Cauchy top edge | open |
| 61 | nig | all free | skew-Cauchy sides | open |
| 62 | nig | all free | oriented Levy rate-zero corner | open |
| 63 | nig | beta+mu | Cauchy top edge | open |
| 64 | nig | beta+mu | skew-Cauchy sides | open |
| 65 | nig | mu | Cauchy top edge | open |
| 66 | nig | mu | skew-Cauchy sides | open |
| 67 | nig | mu | oriented Levy rate-zero corner | open |
| 68 | pgw | all free | power-transformed Gompertz [atlas limit 1] | open |
| 69 | pgw | all free | lower-threshold conditional Weibull [atlas limit 2] | open |
| 70 | pig | shape | pois [atlas limit 2] | closed |
| 71 | skellam | all free | mu1=0 (boundary member) | closed (merged lattice follow-up) |
| 72 | skellam | all free | mu2=0 (boundary member) | closed (merged lattice follow-up) |
| 73 | sn | all free | hnorm [atlas limit 1] | open |
| 74 | sn | all free | reflected translated half-normal [atlas limit 2] | open |
| 75 | snorm | all free | hnorm [atlas limit 2] | partial |
| 76 | snorm | all free | reflected translated half-normal [atlas limit 3] | partial |
| 77 | sstd | all free | hnorm [atlas limit 56] | partial |
| 78 | sstd | all free | reflected translated half-normal [atlas limit 57] | partial |
| 79 | sstd | all free | translated half-t [atlas limit 58] | partial |
| 80 | sstd | all free | reflected translated half-t [atlas limit 59] | partial |
| 81 | sstd | mean | hnorm [atlas limit 1] | partial |
| 82 | sstd | mean | two-piece t with 2 degrees of freedom [atlas limit 10] | open |
| 83 | sstd | mean | ht [atlas limit 11] | partial |
| 84 | sstd | mean+nu | ht [atlas limit 33] | partial |
| 85 | sstd | mean+nu+sd | ht [atlas limit 46] | partial |
| 86 | sstd | mean+sd | hnorm [atlas limit 5] | partial |
| 87 | sstd | mean+sd | ht [atlas limit 29] | partial |
| 88 | sstd | mean+xi | two-piece t with 2 degrees of freedom [atlas limit 38] | open |
| 89 | sstd | nu | ht [atlas limit 20] | partial |
| 90 | sstd | nu+sd | ht [atlas limit 39] | partial |
| 91 | sstd | sd | hnorm [atlas limit 3] | partial |
| 92 | sstd | sd | ht [atlas limit 16] | partial |
| 93 | sstd | xi | two-piece t with 2 degrees of freedom [atlas limit 25] | open |
| 94 | st | all free | ht [atlas limit 2] | partial |
| 95 | st | all free | reflected half-t [atlas limit 3] | partial |
| 96 | st | all free | hnorm [atlas limit 4] | partial |
| 97 | st | all free | reflected half-normal [atlas limit 5] | partial |
| 98 | std | all free | lst [atlas limit 6] | closed |
| 99 | tlambda | all free | lambda=1/2 | partial |
| 100 | tlambda | all free | 1/2<lambda<1 | partial |
| 101 | tlambda | all free | lambda>=1 (away from uniform aliases) | incompatible |
| 102 | tlambda | lambda | lambda=1/2 | partial |
| 103 | tlambda | lambda | 1/2<lambda<1 | partial |
| 104 | tlambda | lambda | lambda>=1 (away from uniform aliases) | partial |
| 105 | tlambda | lambda+mu | lambda=1/2 | partial |
| 106 | tlambda | lambda+mu | 1/2<lambda<1 | partial |
| 107 | tlambda | lambda+mu | lambda>=1 (away from uniform aliases) | closed |
| 108 | tlambda | lambda+sigma | lambda=1/2 | partial |
| 109 | tlambda | lambda+sigma | 1/2<lambda<1 | partial |
| 110 | tlambda | lambda+sigma | lambda>=1 (away from uniform aliases) | partial |
| 111 | tlambda | mu | lambda=1/2 | partial |
| 112 | tlambda | mu | 1/2<lambda<1 | partial |
| 113 | tlambda | mu | lambda>=1 (away from uniform aliases) | incompatible |
| 114 | tlambda | sigma | lambda=1/2 | partial |
| 115 | tlambda | sigma | 1/2<lambda<1 | partial |
| 116 | tlambda | sigma | lambda>=1 (away from uniform aliases) | incompatible |
| 117 | trgamma | all free | power [atlas limit 4] | open |
| 118 | trgamma | scale | fixed-endpoint power face [atlas limit 1] | open |
| 119 | triang | a | interior | open |
| 120 | triang | a | c=a | open |
| 121 | triang | a | c=b | open |
| 122 | triang | a+b | c=a | open |
| 123 | triang | a+b | c=b | open |
| 124 | triang | a+c | interior | closed |
| 125 | triang | b | interior | open |
| 126 | triang | b | c=a | open |
| 127 | triang | b | c=b | open |
| 128 | triang | b+c | interior | closed |
| 129 | triang | c | interior | closed |

Counts are updated in the continuation record below; earlier family sections describe the checkpoint and are superseded where the continuation closes an obligation.


## Copied theorem signatures

The following are the public main statements (proof bodies omitted).
They retain their actual assumptions, including the measurable
global argmax assumptions where applicable. Names and notation are
in their source namespaces. No unproved localization hypothesis is
counted as a completed proof.

### `DiscreteUniformSingleton.lean`

```lean
theorem singleton_exact (a : ℤ)
    (s : IIDSample P (Measure.dirac a)) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, ∀ _hn : 0 < n,
      let x : Fin n → ℤ := fun i ↦ s.obs i ω
      (∀ p : ℤ × ℤ,
        IsMaxOn (fun q : ℤ × ℤ ↦ likelihood x q.1 q.2) univ p ↔ p = (a,a)) ∧
      (∀ v : ℤ, IsMaxOn (likelihood x a) univ v ↔ v = a) ∧
      (∀ u : ℤ, IsMaxOn (fun j ↦ likelihood x j a) univ u ↔ u = a)
```

### `GPDThresholdObstruction.lean`

```lean
theorem freeThreshold_unbounded {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    ∀ L : ℝ, ∃ m σ ξ,
      σ ∈ UnivariateML.GPD.scaleDomain (fun i ↦ x i-m) ξ ∧
      -1 ≤ ξ ∧ L < UnivariateML.GPD.logLik (fun i ↦ x i-m) σ ξ
```

### `GPDHeldShapeShift.lean`

```lean
theorem held_shape_bound_ae (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (M A : EstimatorSequence Ω ℝ) {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (0<A.estimate n ω ∧
    ∀ t b, 0<b →
      fitLikelihood (fun i : Fin n ↦ s.obs i ω-t) (unchart b α) ≤
        fitLikelihood (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) (unchart (A.estimate n ω) α)) →
      M.estimate n ω=Threshold.sampleMin s n ω ∧
      0≤(endpointOracle s).estimate n ω-(M.estimate n ω+A.estimate n ω) ∧
      (endpointOracle s).estimate n ω-(M.estimate n ω+A.estimate n ω)≤(α-1)*Threshold.sampleMin s n ω

theorem held_shape_threshold_limit (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*M.estimate n ω)
      atTop id (fun _ ↦ P) (expMeasure α)

theorem held_shape_fractional_width_limit (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n*(A.estimate n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α)

theorem held_shape_critical_width_limit
    (s : IIDSample P (powerBetaLaw 2)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*(A.estimate n ω-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1)
```

### `InverseBurrPowerSupport.lean`

```lean
theorem power_face_exact {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (powerLaw s a)) :
    ∀ᵐ ω ∂P, ∀ (n : ℕ), ∀ _hn : 0<n,
      let x : Fin n → ℝ := fun i ↦ sample.obs i ω
      let z := BurrHeld.logRatios (Transfer.reciprocal x) s⁻¹
      let value := BurrHeld.paretoValue z +
        (Transfer.reciprocalJac x / n - BurrHeld.avg (fun i ↦ Real.log (Transfer.reciprocal x i)))
      IsLUB ((fun q : ℝ × ℝ ↦ ShapeFacesInverseBurr.logLik x q.2 q.1 s / n) '' BurrHeld.shapeDomain) value ∧
      (∀ q ∈ BurrHeld.shapeDomain, ShapeFacesInverseBurr.logLik x q.2 q.1 s / n < value) ∧
      BurrHeld.avg z = empiricalMean (powerLogs hs sample) id n ω

theorem power_face_exponent_limit {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (powerLaw s a)) :
    TendstoInDistribution
      (rootNError (fun n ω ↦ (empiricalMean (powerLogs hs sample) id n ω)⁻¹) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)

theorem face_profile_fit {n : ℕ} (hn : 0<n) {s : ℝ} (hs : 0<s)
    (x : Fin n → ℝ) (hx : ∀ i,0<x i ∧ x i<s) :
    let z := BurrHeld.logRatios (Transfer.reciprocal x) s⁻¹
    let p := UnivariateML.Endpoint.ParetoPower.fit .power hn x (some s) none
    let value := BurrHeld.paretoValue z +
      (Transfer.reciprocalJac x / n - BurrHeld.avg (fun i ↦ Real.log (Transfer.reciprocal x i)))
    p.2=(BurrHeld.avg z)⁻¹ ∧
    (p ∈ UnivariateML.Endpoint.ParetoPower.domain (some s) none ∧
      IsMaxOn (UnivariateML.Endpoint.ParetoPower.likelihood .power x)
        (UnivariateML.Endpoint.ParetoPower.domain (some s) none) p) ∧
    (∀ q ∈ UnivariateML.Endpoint.ParetoPower.domain (some s) none,
      IsMaxOn (UnivariateML.Endpoint.ParetoPower.likelihood .power x)
        (UnivariateML.Endpoint.ParetoPower.domain (some s) none) q → q=p) ∧
    UnivariateML.Endpoint.ParetoPower.logLik .power x p / n = value

theorem pareto_face_exact {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (paretoLaw a s)) :
    ∀ᵐ ω ∂P, ∀ (n : ℕ), ∀ _hn : 0<n,
      let x : Fin n → ℝ := fun i ↦ sample.obs i ω
      let z := BurrHeld.logRatios x s
      let value := BurrHeld.paretoValue z - BurrHeld.avg (fun i ↦ Real.log (x i))
      IsLUB ((fun q : ℝ × ℝ ↦ BurrHeld.logLik x q.2 q.1 s) '' BurrHeld.shapeDomain) value ∧
      (∀ q∈BurrHeld.shapeDomain,BurrHeld.logLik x q.2 q.1 s<value) ∧
      BurrHeld.avg z=empiricalMean (paretoLogs hs sample) id n ω

theorem pareto_face_exponent_limit {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (paretoLaw a s)) :
    TendstoInDistribution
      (rootNError (fun n ω ↦ (empiricalMean (paretoLogs hs sample) id n ω)⁻¹) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

### `PairSupportLimits.lean`

```lean
theorem pair_mle_limit [TopologicalSpace A] [BorelSpace A]
    (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a ≠ b)
    (hC : ∀ t : I, (t:ℝ)∈Ioo 0 1 → pairLaw a b t∈closure C)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw a b p : Measure A)) :
    PairMLELimit C a b p s

theorem betaBinomial_heldSize_pair_limit (m : ℕ) (hm : 0 < m) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw 0 m p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ a b, ∃ ha : 0 < a, ∃ hb : 0 < b, q = BetaBinomialAtoms.law m a b ha hb}
      0 m p s

theorem betaBinomial_allFree_pair_limit (m : ℕ) (hm : 0 < m) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw 0 m p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ N a b, ∃ ha : 0 < a, ∃ hb : 0 < b, q = BetaBinomialAtoms.law N a b ha hb}
      0 m p s

theorem discreteGamma_pair_limit (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw j (j+1) p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ a r, ∃ ha : 0 < a, ∃ hr : 0 < r,
        q = ⟨DiscreteGamma.law a r,DiscreteGamma.law_probability ha hr⟩}
      j (j+1) p s

theorem discreteWeibull_pair_limit (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw j (j+1) p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ θ, ∃ hθ : θ ∈ UnivariateML.DiscreteWeibull.domain,
        q = DiscreteWeibullAtoms.law θ hθ}
      j (j+1) p s

theorem discreteNormal_pair_limit (j : ℤ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw j (j+1) p : Measure ℤ)) :
    PairMLELimit {q : ProbabilityMeasure ℤ |
      ∃ θ, ∃ hθ : θ ∈ UnivariateML.Discrete3DNorm.workingDomain,
        q = ⟨DiscreteNormal.law θ,DiscreteNormal.law_probability hθ⟩}
      j (j+1) p s

theorem cmb_heldSize_adjacent_limit (N : ℕ) (l u : Fin (N+1)) (hlu : u.val=l.val+1)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw l.val u.val p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ η ν, q = ⟨CMBAtoms.lawNat N η ν,inferInstance⟩} l.val u.val p s

theorem cmb_heldSize_endpoint_limit (N : ℕ) (hN : 0<N)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw 0 N p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ η ν, q = ⟨CMBAtoms.lawNat N η ν,inferInstance⟩} 0 N p s

theorem cmb_allFree_adjacent_limit (N : ℕ) (l u : Fin (N+1)) (hlu : u.val=l.val+1)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw l.val u.val p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ M η ν, q = ⟨CMBAtoms.lawNat M η ν,inferInstance⟩} l.val u.val p s

theorem cmb_allFree_endpoint_limit (N : ℕ) (hN : 0<N)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw 0 N p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ M η ν, q = ⟨CMBAtoms.lawNat M η ν,inferInstance⟩} 0 N p s

theorem cmp_pair_limit (c : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw c (c+1) p : Measure ℕ)) :
    PairMLELimit cmpLaws c (c+1) p s

theorem cmp_pair_poisson (c : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈cmpLaws) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          escapeMark ({c,c+1}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h))
```

### `CMBPairSupportChart.lean`

```lean
theorem adjacent_pair_leakage {N : ℕ} (hN : 2≤N)
    (l u : Fin (N+1)) (hlu : u.val=l.val+1)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ q∈Ioo 0 ε, ∃ η ν,
      (lawNat N η ν).real {l.val}=(1-q)*(1-(p:ℝ)) ∧
      (lawNat N η ν).real {u.val}=(1-q)*(p:ℝ)

theorem endpoint_pair_leakage {N : ℕ} (hN : 2≤N) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ q∈Ioo 0 ε, ∃ η ν,
      (lawNat N η ν).real {0}=(1-q)*(1-(p:ℝ)) ∧
      (lawNat N η ν).real {N}=(1-q)*(p:ℝ)

theorem adjacent_pair_poisson {N : ℕ} (hN : 2≤N)
    (l u : Fin (N+1)) (hlu : u.val=l.val+1)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈fixedSizeLaws N) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({l.val,u.val}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h))

theorem endpoint_pair_poisson {N : ℕ} (hN : 2≤N)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈fixedSizeLaws N) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({0,N}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h))
```

### `BetaBinomialPairSupportChart.lean`

```lean
theorem total_leakage_slope {m : ℕ} (hm : 2≤m) {p : ℝ} (hp : p∈Ioo 0 1) :
    Tendsto (fun t : ℝ ↦ (1-mass m 0 (p*t) ((1-p)*t)-mass m m (p*t) ((1-p)*t))/t)
      (𝓝[>] 0) (𝓝 (leakageSlope m p))

theorem pair_local_poisson {m : ℕ} (hm : 2≤m) {p : ℝ} (hp : p∈Ioo 0 1)
    (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ,
      (∀ n, ∃ t, ∃ ht : 0<t, μ n=law m (p*t) ((1-p)*t) (mul_pos hp.1 ht) (mul_pos (sub_pos.mpr hp.2) ht)) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({0,m}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h))
```

### `AdjacentPairLeakage.lean`

```lean
theorem adjacent_pair_total_chart (j : ℤ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈normalLaws,
      (q:Measure ℤ).real {j}+(q:Measure ℤ).real {j+1}=1-l ∧
      |(q:Measure ℤ).real {j+1}-(p:ℝ)|≤l

theorem adjacent_pair_total_chart (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈weibullLaws,
      (q:Measure ℕ).real {j}+(q:Measure ℕ).real {j+1}=1-l ∧
      |(q:Measure ℕ).real {j+1}-(p:ℝ)|≤l

theorem adjacent_pair_poisson (j : ℤ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℤ, (∀ n, μ n∈normalLaws) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℤ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({j,j+1}:Set ℤ) ((s n).obs i ω))
          atTop id P (poissonMeasure h))

theorem adjacent_pair_poisson (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈weibullLaws) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({j,j+1}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h))
```

### `PIGMeanZeroSupport.lean`

```lean
theorem leakage_chart {lam : ℝ} (hl : 0<lam) :
    ∀ q∈Ioo 0 (radius lam), ∃ μ∈laws lam, (μ : Measure ℕ).real {0}=1-q

theorem mean_zero_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {lam : ℝ} (hl : 0<lam) (s : IIDSample P (Measure.dirac (0:ℕ)))
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (∀ i : ℕ, s.obs i ω=0) ∧
      (∀ μ∈closure (laws lam),
        IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure (laws lam)) μ ↔ μ=zeroLaw) ∧
      2 * log (sSup (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) '' closure (laws lam)) /
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) zeroLaw) = 0

theorem mean_zero_not_attained {lam : ℝ} (hl : 0<lam) {n : ℕ} (hn : 0<n) :
    IsLUB ((fun μ ↦ UnivariateML.HeldSweepPIG.zeroLikelihood n μ lam) '' Ioi (0:ℝ)) 1 ∧
    ∀ μ>0, UnivariateML.HeldSweepPIG.zeroLikelihood n μ lam < 1

theorem mean_zero_local_tv {lam : ℝ} (hl : 0<lam) (n : ℕ) (hn : 0<n)
    (h : ℝ≥0) (hh : 0<h) (hsmall : (h:ℝ)/n<radius lam) :
    ∃ μ∈laws lam, ∀ {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
      (s : IIDSample P (μ:Measure ℕ)),
      Lattice.TVBound (P.map (fun ω ↦ ∑ i∈Finset.range n, Lattice.escapeMark {0} (s.obs i ω)))
        (poissonMeasure h) ((h:ℝ)^2/n)
```

### `StdAllFreeT2Support.lean`

```lean
theorem consistent {p : V} (hp : p 2=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity fitDomain m) :
    Consistent P m.estimate p

theorem mle_limit {p : V} (hp : p 2=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity fitDomain m) :
    let S := StudentHeavy.scoreMoments (heavy_truth hp)
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent fitDomain p) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp)) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹)

theorem invVariance_limit {p : V} (hp : p 2=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity fitDomain m) :
    let S := StudentHeavy.scoreMoments (heavy_truth hp)
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent fitDomain p) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp)) I
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ)*invVariance (m.estimate n ω))
      atTop (fun z ↦ -2*Real.exp (-2*p 1)*(b (op (information p) z) 2)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹)
```

### `TriangHeldEndpointSupport.lean`

```lean
theorem held_right_mle_limit (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : HeldRightFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*(m.estimate n ω-b))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((b-a)*(b-c)).toNNReal)

theorem held_left_mle_limit (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : HeldLeftFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*(m.estimate n ω-a))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((b-a)*(c-a)).toNNReal)
```

### `TukeyLambdaEdges.lean`

```lean
theorem subuniform_edge {p : V} (hl : 0 < p 2) (hl1 : p 2 < 1) :
    Tendsto (fun u : ℝ ↦ (physical p u - lowerEndpoint p) / u^(p 2))
      (𝓝[>] 0) (𝓝 (p 1 / p 2))

theorem subuniform_upper_edge {p : V} (hl : 0 < p 2) (hl1 : p 2 < 1) :
    Tendsto (fun u : ℝ ↦ (upperEndpoint p - physical p (1-u)) / u^(p 2))
      (𝓝[>] 0) (𝓝 (p 1 / p 2))

theorem superuniform_edge {p : V} (hl : 1 < p 2) :
    Tendsto (fun u : ℝ ↦ (physical p u - lowerEndpoint p) / u)
      (𝓝[>] 0) (𝓝 (p 1))
```

### `TwoPieceSupportMass.lean`

```lean
theorem local_escape_tv {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {S : Set ℝ} (hS : MeasurableSet S) (n : ℕ) (hn : 0<n)
    (h : ℝ≥0) (hl : ν.real Sᶜ=(h:ℝ)/n) :
    Lattice.TVBound (P.map (fun ω ↦ ∑ i∈Finset.range n,Lattice.escapeMark S (s.obs i ω)))
      (poissonMeasure h) ((h:ℝ)^2/n)

theorem left_side_mass {p : V} (hp : p∈domain) :
    (law p).real (Iio (chart p 0))=w (p 2)

theorem left_side_mass {p : V} (hp : p∈domain) :
    (law p).real (Iio (chart p 0))=w (p 2)

theorem right_side_mass {p : V} (hp : p∈domain) :
    (law p).real (Ici (chart p 0))=1-w (p 2)

theorem right_side_mass {p : V} (hp : p∈domain) :
    (law p).real (Ici (chart p 0))=1-w (p 2)

theorem width_chart (m b r : ℝ) (hb : 0<b) (hr : r∈Ioo 0 1) :
    ∃ p∈domain, chart p 0=m ∧ chart p 1=r*b ∧ chart p 2=(1-r)*b ∧
      (law p).real (Iio m)=r ∧ (law p).real (Ici m)=1-r

theorem width_chart (m b r t : ℝ) (hb : 0<b) (hr : r∈Ioo 0 1) (ht : t∈Ioo 0 (1/2)) :
    ∃ p∈domain, chart p 0=m ∧ chart p 1=r*b ∧ chart p 2=(1-r)*b ∧ chart p 3=t ∧
      (law p).real (Iio m)=r ∧ (law p).real (Ici m)=1-r
```


## Verification and resource use

Individual checks used the prescribed single-thread slot wrapper,
with `timeout 1200` and GNU time. These are last successful
individual run wall times and peak RSS (Linux KiB); the integrated
build checks the final module versions.

| Module | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| DiscreteUniformSingleton | 3.56 | 1794484 |
| GPDThresholdObstruction | 2.37 | 1799168 |
| TukeyLambdaEdges | 2.86 | 1837196 |
| PairSupportLimits | 2.69 | 1853884 |
| PIGMeanZeroSupport | 2.54 | 1817364 |
| TwoPieceSupportMass | 2.70 | 1846208 |
| InverseBurrPowerSupport | 4.21 | 2090772 |
| GPDHeldShapeShift | 6.73 | 2155408 |
| StdAllFreeT2Support | 4.67 | 1873596 |
| TriangHeldEndpointSupport | 4.75 | 2190820 |
| CMBPairSupportChart | 16.93 | 2124020 |
| BetaBinomialPairSupportChart | 9.15 | 2111552 |
| AdjacentPairLeakage | 5.40 | 2132764 |

Integrated build: **passed**, 10036 jobs, exit status 0,
wall time 120.21 s, peak RSS 1,844,968 KiB (GNU time).
The umbrella imports were temporary and the original umbrella
was restored; `git diff --exit-code dev/lean/Asymptotics.lean`
returned zero. No existing tracked source was changed and the
new modules contain none of the four prohibited proof escapes.
The build emitted style/linter warnings, not errors.

The outstanding proofs listed above remain outstanding; in
particular this report is not a recommendation to mark all 129
rows Lean-verified or to close TASK-675 as fully complete.


## Continuation since checkpoint

The continuation adds a joint finite-sample independence argument, a
held-scale fractional/critical GPD fit, and a bounded-quantile scale
fit. These are actual likelihood results, not assumptions of an
asymptotic score expansion. Earlier sections describe the initial
checkpoint; the following statements supersede its corresponding
open obligations.

### GPD: held shape and free threshold

The minimum of an iid exponential sample is independent of the
translation-invariant residual sample statistic, proved by product
measure decomposition over the index attaining the minimum.
Transforming the power-Beta observations by the negative logarithm
of their remaining distance gives this exponential sample. The
deterministic width comparison bounds the difference between the
oracle width and the residual fit by a constant times the sample
minimum, which is negligible at all three sublinear rates. Product
weak convergence and a vanishing error give the independent joint
law. The threshold and width are normalized by the true width; in
physical coordinates threshold is multiplied by that width and scale
by that width divided by alpha. Negative shape is covered, including
finite-information negative shape, but zero and positive shape are
still missing in the regular held-shape row. No new escape hypothesis
is needed: the exact global held-shape comparison applies throughout
the feasible slice.

### GPD: held threshold and scale

The whole shape slice is used, including zero and positive shape
competitors. The consistency route is the existing whole-domain
confinement. In width coordinates the shape is minus the fixed scale
divided by the endpoint; the score equation is compared with the
fixed-exponent oracle by bounding its extra log-distance and inverse
distance terms. For the critical exponent, truncation at n^(-1/4)
retains a positive fraction of the logarithmic curvature; this yields
the needed preliminary localization, after which exact secants give
the oracle error. The fractional curvature is controlled from the
sample edge. The normalized model has true endpoint 1 and scale
1/alpha; changing physical origin and scale preserves the shape
coordinate. The limiting shape variance at alpha=2 is 1/4, and the
fractional limit is the canonical Poisson root divided by alpha.
This is not the all-free threshold model, for which the escape in the
checkpoint still rules out an MLE.

### Tukey lambda: held lambda and location

For lambda>1 the quantile density weight times the centered quantile
is strictly increasing on the upper half of the unit interval.
The decisive algebraic identity is D²-AB=u^(lambda-2)(1-u)^(lambda-2).
It implies strict scale likelihood decrease above the smallest feasible
scale. The exact maximum therefore occurs at lambda times the largest
absolute deviation from the held center. The actual quantile law
yields a two-edge linear tail, so the error in the reported scale
has n-rate exponential law with rate 2/(lambda sigma). This uses
the closed contact density in the quantile graph, not a convention
that sets the positive contact density to zero. The uniform aliases
are excluded in the row; no scale escape can improve this exact
maximizer. The fractional and critical varying-support score
lemmas for other held-coordinate combinations remain separate.

### Independently merged lattice coverage

The merged TASK-672 continuation report
`2026-12-05-asymp-latt2-report.md` records additional closures:
CMB held prob adjacent/endpoint (`CMBHeldPairs3`,
`heldCenter_sizeFree_fit/experiment`,
`heldEndpoint_sizeFree_fit/experiment`), discrete gamma adjacent
(`DiscreteGammaCells3.adjacent_leakage_chart`,
`Lattice.discreteGamma_adjacent_experiment`), and both Skellam faces
(`SkellamCells3`, `SkellamFaceMLE3`, `SkellamJoint3`).
They are not duplicated as new files in this continuation.
The CMB held-center result requires compatible odd size and c>0;
the endpoint requires N>=2. The merged pair experiments also
strengthen the earlier marginal pair results to joint Gaussian/Poisson
counts. See that report for exact statements and resource checks.

### Continuation theorem statements

`GPDHeldScaleEdge.lean`

```lean
theorem heldScale_consistency (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : HeldScaleFitsNormalized s m) :
    Consistent P (endpointEstimate m) 1 ∧ Consistent P (shapeEstimate m) α

theorem heldScale_fractional_reportedShape_limit (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldScaleFitsNormalized s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n*((m.estimate n ω).2+1/α))
      atTop (fun z ↦ poissonRoot α z/α) (fun _ ↦ P) (poissonLaw α)

theorem heldScale_critical_reportedShape_limit (s : IIDSample P (powerBetaLaw 2))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : HeldScaleFitsNormalized s m) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*((m.estimate n ω).2+1/2))
      atTop (fun z : ℝ ↦ z/2) (fun _ ↦ P) (gaussianReal 0 1)

```

`GPDHeldShapeJointSupport.lean`

```lean
theorem held_shape_fractional_joint_limit (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    let := poissonLaw_probability α
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,
      endpointScale α n*(A.estimate n ω-1))) atTop id (fun _ ↦ P)
      ((expMeasure α).prod ((poissonLaw α).map (poissonRoot α)))

theorem held_shape_critical_joint_limit
    (s : IIDSample P (powerBetaLaw 2)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<2)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,
      criticalRate n*(A.estimate n ω-1))) atTop id (fun _ ↦ P)
      ((expMeasure 2).prod (gaussianReal 0 1))

theorem held_shape_regular_negative_joint_limit (hα : 2<α)
    (s : IIDSample P (powerBetaLaw α)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,
      regularRate n*(A.estimate n ω-1))) atTop id (fun _ ↦ P)
      ((expMeasure α).prod (gaussianReal 0 ((α-2)/α).toNNReal))

```

`TukeyHeldLocationJump.lean`

```lean
theorem held_location_fit_ae {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, ∀ hn : 0<n,
      let t := heldLocationScaleFit hs (show 0<l by linarith) sample n ω
      0<t ∧ ∃ p : Fin n→ℝ, (m,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l t ∧
        ∀ v>0, ∀ q : Fin n→ℝ,
          (m,q)∈heldScaleGraph (fun i ↦ sample.obs i ω) l v →
          graphLikelihood l v (m,q)≤graphLikelihood l t (m,p) ∧
            (graphLikelihood l v (m,q)=graphLikelihood l t (m,p) ↔ v=t ∧ q=p)

theorem held_location_jump_limit {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    let := isProbabilityMeasure_expMeasure (div_pos (by norm_num : (0:ℝ)<2)
      (mul_pos (show 0<l by linarith) hs))
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*(s-heldLocationScaleFit hs
      (show 0<l by linarith) sample n ω)) atTop id (fun _ ↦ P) (expMeasure (2/(l*s)))

```

### Triangle: held interior mode

The compact-containment proof only needs truth-competitive likelihood,
not optimization over the larger unconstrained domain. It therefore
provides consistency for the actual held-mode slice. Both free endpoint
score equations follow from finite-sample local maximality; mode error
is identically zero. The existing endpoint truncation and inverse-score
curvature argument gives critical localization and a vanishing
two-dimensional score oracle discrepancy. Projecting the existing
three-dimensional score CLT gives independent Gaussian errors in
the reported endpoints, at the critical rate sqrt(n log n), with
variances (b-a)(c-a) and (b-a)(b-c), respectively. The mode is fixed,
so there is no estimated mode coordinate or joint finite Fisher matrix.
Width divergence or collapse is ruled out by truth competition and
sample spread. Collision truths and the single-endpoint holds with
mode estimated require different local equations and remain open.

`TriangHeldModeEndpoints.lean`

```lean
theorem heldMode_endpoints_limit (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : HeldModeGlobalFits s m) :
    Consistent P m.estimate p ∧
    TendstoInDistribution (heldModeError m p) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (2/leftSlope p).toNNReal).prod
        (gaussianReal 0 (2/rightSlope p).toNNReal))
```

### Updated disposition and resource use

The original 129-row snapshot now has **30 closed** (including five
independently merged lattice results), **3 nonexistence**, **3
incompatible**, **41 partial**, **52 open**. Thus 93 rows lack a full
estimator theorem; the row-by-row table and the family obstacle
sections identify the missing mathematics. In particular the half-family
truth consistency and moving-support profiles still require proofs,
not a new hypothesis that simply asserts the needed localization.

Individual checks of the four new modules were serial through
`/tmp/umvl-cpu/run4`, with `LEAN_NUM_THREADS=1`, `nice -n 10`,
and GNU time. Last successful wall times (including slot wait):

| Module | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| GPDHeldShapeJointSupport | 12.14 | 2169804 |
| GPDHeldScaleEdge | 16.75 | 2371624 |
| TukeyHeldLocationJump | 5.73 | 2177832 |
| TriangHeldModeEndpoints | 535.61 | 2352456 |

Final continuation integrated run: **passed** (10192 jobs, exit
status 0). The exact command was
`timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics`,
with wall time 95.56 s and peak RSS 2,004,892 KiB. Only linter
warnings were emitted. The temporary new umbrella imports were
removed and the tracked umbrella diff was empty. All four new
modules were checked for the prohibited proof escapes; none occur.

The code and verification checkpoint is green; the mathematical
coverage is not complete. In particular, this does not establish
93 remaining full estimator experiments, and they must not be
marked verified on the strength of this build alone.

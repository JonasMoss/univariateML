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


## Third continuation — held-coordinate joint limits (2026-12-05)

Starting checkpoint: 30 closed, 3 nonexistence, 3 incompatible,
41 partial, 52 open. This continuation takes four partial rows through
the actual global-maximum transfer. It also establishes a stronger
localization result for the remaining held-scale Tukey jump row.
The three new pieces of mathematics are (i) the positive/zero GPD
joint law, (ii) the scalar restricted GEV oracle and localization,
and (iii) the exact/eventually exact two-contact Tukey fit.
All are in new modules; no pre-existing Lean module remains modified.

### GPD: unrestricted threshold, fixed nonnegative shape (row 50)

`GPDHeldNonnegativeJoint` covers the missing positive and zero
parts of the regular held-shape stratum. `HeldPhysicalFits` is a
vanishing failure-probability hypothesis on **actual** global
maximization of `UnivariateML.GPD.logLik` over its scale domain
with unrestricted physical threshold and shape held. This is the
usual exact-MLE hypothesis, not a localization hypothesis.
For every nonuniform fit the existence library's strict threshold
comparison forces the minimum, without imposing a bound on the
threshold or scale. For positive shape the scale escapes are
controlled by the existing held-shape Pareto-II theorem in
width \(\beta=\sigma/\xi\). It establishes consistency and
a joint limit from the actual likelihood; the positive-shape
collapse exponent is eventually positive for an atomless sample
with a unique minimum and fixed finite shape, by the held nonuniform
shape existence criterion. The width-to-scale substitution is
exact, with the actual normalized GPD law identified by
`positiveLaw_eq_pareto2`. For zero shape the scale is exactly
the sample average minus the minimum; there is no escaping
positive-scale competitor. Exponential memorylessness establishes
independence of the minimum and the residual statistic. The
shifted law and physical threshold transfer are exact.

Thus the physical errors, at scales \(n,\sqrt n\), have
independent limits Exp(rate \(1/\sigma\)) and
N(0, \(\sigma^2(1+2\xi)\)) for positive shape, with
the same expression at zero. The scalar information in scale is
\(1/[\sigma^2(1+2\xi)]\). For \(-1/2<\xi<0\)
the prior theorem `held_shape_regular_negative_joint_limit`
has the same physical variance: its normalized width variance
is \((\alpha-2)/\alpha\), and scale is width divided by
\(\alpha=-1/\xi\). This completes row 50 across the
entire regular shape stratum, rather than the CSV's generic
all-free unboundedness warning (which does not apply with a
fixed shape and sufficiently large sample size).

```lean
theorem heldPositive_physical_limit {μ β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law μ β (1/ξ))) (M A : EstimatorSequence Ω ℝ)
    (hf : HeldPhysicalFits s ξ M A) :
    let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(M.estimate n ω-μ),
        rootNError A.estimate (ξ*β) n ω)) atTop id (fun _ ↦ P)
      ((expMeasure ((1/ξ)/β)).prod (gaussianReal 0 ((ξ*β)^2*(1+2*ξ)).toNNReal))

theorem heldZero_shifted_limit {μ σ : ℝ} (hs : 0<σ)
    (s : IIDSample P (shiftedExponentialLaw μ σ)) (M A : EstimatorSequence Ω ℝ)
    (hf : HeldPhysicalFits s 0 M A) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(M.estimate n ω-μ),
        rootNError A.estimate σ n ω)) atTop id (fun _ ↦ P)
      ((expMeasure (1/σ)).prod (gaussianReal 0 (σ^2).toNNReal))
```

### GEV: physical shape held (rows 40 and 41)

`GEVHeldShapeOracle` uses the physical GEV fit domain intersected
with the true shape. The existing whole-domain `held_consistency`
handles every escape of this slice: the compact separating
envelope is inherited from the full fit domain, not just the
negative-shape chart. The upper endpoint is normalized to zero
and distances have Weibull scale \(a=\alpha\sigma\), with
\(\xi=-1/\alpha\). For fixed endpoint and shape the exact
log-scale oracle is
\[
  \widehat\ell=\alpha^{-1}\log\left(n^{-1}
                   \sum_i d_i^\alpha\right).
\]
The transformed power has exponential law with mean
\(a^\alpha\); this proves root-n tightness and the exact
oracle first-order representation. The directional likelihood
remainder in `heldShape_residual_bound` has zero shape component;
the scalar nuisance score vanishes at this oracle, unlike the
two-dimensional unconstrained score at an all-free oracle.
The fractional and critical remainder/localization theorems use
the existing exact secants, moving support feasibility and
endpoint curvature to prove that the actual constrained fit has
the same normalized endpoint and log-scale errors as these
oracles. In particular no rate or oracle-equivalence assumption
is hidden in `HeldShapeFits`.

The fractional joint endpoint law is the canonical Poisson root
with scale \((n/a^\alpha)^{1/\alpha}\); at the critical point
the endpoint has variance \(a^2\) at \(\sqrt{n\log n}\).
The independent log-scale Gaussian has variance
\(1/\alpha^2\); the log-scale information is
\(\alpha^2\). In reported physical coordinates
\(e=\mu-\sigma/\xi\), \(\sigma=a/\alpha\), so
the ordinary root-n scale variance is \(\sigma^2/\alpha^2\)
and the location's ordinary-scale fluctuation is minus alpha
times that scale fluctuation; the faster endpoint coordinate
supplies the complementary direction. Row 41 refers to the
admissible negative fractional regime
\(-1<\xi<-1/2\); the exact lower-domain boundary
\(\xi=-1\) is a different jump experiment and not the
fractional Smith Poisson root. Shapes outside the fitted domain
are not covered. The other GEV holds remain partial, because
their nuisance directional stationarity is different.

```lean
theorem heldShape_fractional_joint_limit {a α : ℝ} (ha : 0<a) (h1 : 1<α) (h2 : α<2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : HeldShapeFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (heldShapeError a (Edge.scale (coefficient a α) α) m)
      atTop id (fun _ ↦ P)
      (((poissonLaw α).map (poissonRoot α)).prod (gaussianReal 0 (1/α^2).toNNReal))

theorem heldShape_critical_joint_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : HeldShapeFits s m) :
    TendstoInDistribution (heldShapeError a criticalRate m) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (gaussianReal 0 (1/2^2:ℝ).toNNReal))
```

### Tukey lambda: shape held, non-alias bounded jump (row 104)

`TukeyHeldJumpEndpoints` proves the exact global maximizer with
both support endpoints at the sample extremes for
\(1<\lambda<2\). In this U-shaped range the pointwise density
strictly decreases when one extends one end of a feasible
interval with the other end anchored. This compares every
candidate directly, including infinite-width and shifting
escapes. The proof uses the existence-library quantile graph,
including its contact weights, rather than an implementation
which defines the endpoint density to be zero.

The same pointwise monotonicity is **not** used for
\(\lambda>2\). `TukeyHeldJumpConfinement` first constructs
the continuous clamped CDF and proves the exact law has
Lebesgue density on the open support. For fixed shape the
continuous density weight on the compact unit quantile interval
has positive lower and finite upper bounds \(L,U\). On any
nonconstant sample, scale collapse is excluded by the sample
span; comparing the likelihood with truth bounds the scale
above by \((U/L)\sigma\). Feasibility and this scale bound
confine location. On the resulting compact rectangle the
clamped log density is bounded and continuous and admits a
uniform strong law. A strictly larger compatible support
has positive probability outside the true interval, and
\(\log t\le t-1\) gives strict expected-log separation
from the truth. In conjunction with convergence of the
two sample extremes this proves global almost sure consistency
for the held-shape graph fit.

For \(\lambda>2\) the anchored-width log derivative times
width is a continuous function of quantile level, including
at both contacts. Its exact expectation under truth is
\(-2/\lambda\), by integrating a derivative of
\((Q(u)+1/\lambda)w(u)\). Uniform continuity on a compact
neighborhood of true parameters plus the strong law shows
that the empirical anchored score is strictly negative uniformly
there. Both the fit and its candidate with right endpoint
moved to the observed maximum lie in that neighborhood eventually;
the entire intervening segment is feasible and in the neighborhood.
Integrating the negative derivative excludes any slack on the
right. Reflection of the actual quantile law and graph fit gives
the left-contact result. Thus both contacts are exact eventually
almost surely for every global graph maximizer. This proof does
not assume that the score selects a contact.

For all non-alias held shapes above one the actual jump slope
on both sides is \(1/\sigma\), and the elementary bounded-law
joint extreme calculation gives independent exponentials
\(E_L,E_R\) with that rate. Reported physical errors
\((n(\hat\mu-\mu), n(\sigma-\hat\sigma))\)
converge to
\(((E_L-E_R)/2,\lambda(E_L+E_R)/2)\).
There is no regular Gaussian direction or ordinary Fisher
information matrix in this two-parameter jump experiment.
The separate aliases \(\lambda=1,2\) are not included.
The proof establishes this for the closed quantile graph,
including contact densities as in the existing held-shape
implementation.

```lean
theorem heldJump_consistent_ae {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) (fit : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldJumpFits sample fit) :
    ∀ᵐ ω ∂P,Tendsto (fun n ↦ fit.estimate n ω) atTop (𝓝 (m,s))

theorem heldJump_exact_eventually {m s l : ℝ} (hs : 0<s) (hl : 2<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) (fit : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldJumpFits sample fit) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,fit.estimate n ω=ushapedFit sample n ω

theorem heldJump_actual_limit {m s l : ℝ} (hs : 0<s) (hl : 1<l) (hne : l≠2)
    (sample : IIDSample P (boundedQuantileLaw m s l)) (fit : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldJumpFits sample fit) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((fit.estimate n ω).1-m),(n:ℝ)*(s-(fit.estimate n ω).2)))
      atTop id (fun _ ↦ P)
      (((expMeasure (1/s)).prod (expMeasure (1/s))).map
        (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,l*(z.1+z.2)/2)))
```

### Tukey lambda: shape and scale held (row 110, still partial)

`TukeyHeldScaleJumpBounds` proves the entire feasible location
interval exactly, for every nonempty sample. Its two scaled
endpoints converge jointly to \((-E_R,E_L)\). This supplies
n-scale localization of every feasible fit, not just the
sample-extreme oracle. No escape exists in this bounded
interval. It does not identify the maximizing location within
the random interval: for a fixed width, the two endpoint
motions have opposite signs rather than the simultaneous
inward motions used in row 104. The bulk location score can
determine which feasible endpoint wins, and in the U-shaped
case its singular edge behavior must be handled rather than
assuming a finite-information CLT. A uniform local profile
and joint score/extreme comparison remain necessary. The row
is therefore still partial.

```lean
theorem held_scale_location_feasible_iff {m s l : ℝ} (hs : 0<s) (hl : 0<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (v : ℝ) :
    (∃ p : Fin n→ℝ, (v,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l s) ↔
      v∈Icc (sampleMax sample n ω-s/l) (sampleMin sample n ω+s/l)

theorem held_scale_location_interval_limit {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*(sampleMax sample n ω-s/l-m),
       (n:ℝ)*(sampleMin sample n ω+s/l-m))) atTop id (fun _ ↦ P)
      (((expMeasure (1/s)).prod (expMeasure (1/s))).map (fun z : ℝ×ℝ ↦ (-z.2,z.1)))
```

### Continuation ledger

The following table is a delta ledger for the original 129-row
snapshot, preserving the exact row identifiers and held masks.
Only 40, 41, 50 and 104 are promoted in this continuation.
The SSTD half-family rows are left to TASK-678, per the
coordinator's instruction; its future results are not counted here.
The three full-support SSTD t2 rows are distinguished from the
half-family rows. Other open and partial obligations are
not reported as impossibility theorems.

| Row(s) | Family / held masks and points in original ledger | Disposition and remaining obligation |
|---|---|---|
| 40 | gev / xi / xi=-1/2 | **Closed**, actual restricted critical joint limit |
| 41 | gev / xi / xi<-1/2 | **Closed** on the admissible fractional stratum, actual restricted joint limit |
| 50 | gpd / xi / interior (regular stratum) | **Closed**, positive and zero complement the prior negative case |
| 104 | tlambda / lambda / lambda>=1 away from uniform aliases | **Closed**, actual joint physical n-rate limit |
| 110 | tlambda / lambda+sigma / lambda>=1 away from uniform aliases | Partial; exact feasible interval and its joint asymptotics proved, argmax selection remains |
| 36–39 | gev / mu, sigma / critical and fractional | Partial; constrained nuisance oracle and tangent residual/localization for the location and scale holds remain |
| 75–76 | snorm / all free / two half-normal faces | Partial; mass chart exists, joint moving-join optimizer, bulk fit and narrow-width process remain |
| 77–81, 83–87, 89–92 | sstd / all free and held mean, nu, sd / half laws | Partial, delegated half-family work (TASK-678) |
| 94–97 | st / all free / half-t and half-normal faces | Partial; finite skew CDF smoothed selection layer, shape seam, bulk/edge restricted likelihood localization remain |
| 99–100, 102–103, 105–106, 108–109, 111–112, 114–115 | tlambda / all free and various holds / critical and fractional | Partial; bounded-truth confinement for varying shape or vanishing density, joint endpoint score process and localization remain; jump proof does not apply when edge density vanishes |
| 3–6 | bhatt / all free, a, a+mu, mu / uniform | Open; face-truth confinement and constrained two-edge Gaussian-convolution layer process |
| 15–18 | dblpareto / all free, left_rate, right_rate / power and Pareto | Open; log-scale one-sided exponential layer, localization and bulk/threshold joint argmax |
| 26 | emg / all free / translated exponential | Open; normal-convolution jump layer and bulk transfer |
| 27–28 | expweibull / all free, scale / power | Open; power/shape-product boundary layer and contact clearance comparison |
| 29–31 | gb2 / all free / Pareto, power, double Pareto | Open; joint beta-shape and power layer; double Pareto retains support and needs separate shape-face analysis |
| 32–35 | gengamma / all free, mu / power and Pareto | Open; log-observation escape contact clearance, nuisance profile, boundary-layer global comparison |
| 47–49 | gpd / sigma / regular, critical, fractional | Open; fixed-scale nonuniform span case has exact minimum profile in existence library; need random centering transfer and shape-only estimator limit through all three regimes |
| 53–55 | ht / all free, sigma / interior and half normal | Open; global scale/shape confinement with fitted threshold and joint extreme/score replacement |
| 56 | invburr / all free / power | Open; moving endpoint and profile competition; strict held-scale trace comparison is insufficient |
| 58–59 | invtrgamma / all free, scale / Pareto | Open; finite competitors beat fixed-endpoint trace, need rate of layer fit and joint nuisance profile |
| 60–67 | nig / all free, beta+mu, mu / Cauchy, skew-Cauchy, Lévy | Open; face-specific Bessel normalization and tail/tempering or vanishing-side likelihood process; held restrictions and competing edges |
| 68–69 | pgw / all free / transformed Gompertz, conditional Weibull | Open; full-support shape-face information or threshold-layer process and competing-escape exclusion |
| 73–74 | sn / all free / half normal and reflected half normal | Open; Gaussian selection smoothing and moving-location profile |
| 82,88,93 | sstd / mean, mean+xi, xi / two-piece t2 | Open; full-support inverse-df chart law at t2, information/expected gap and moment holds; not a half-family jump |
| 117–118 | trgamma / all free, scale / power | Open; fixed trace beaten by finite parameters, need boundary nuisance/endpoint profile |
| 119–123,125–127 | triang / a, b, a+b / interior, c=a, c=b | Open; moving seam, joint restricted endpoints/mode and one-sided collision localization |

All other ledger rows retain the prior disposition, not a new claim
of verification. Updated accounting: **34 closed, 3 nonexistence,
3 incompatible, 37 partial, 52 open**, total 129. The 14 partial
SSTD half-family rows delegated to TASK-678 are included in the
37; no result from that job is anticipated. The actual remaining
mathematical coverage is 89 rows without a complete estimator
theorem, of which 14 are assigned to the parallel half-family
job. The obstacles listed above are exact missing mathematical
steps; they should not be construed as impossibility results or
as proof that further work on those rows cannot make progress.

### Checks and integration

Five new modules, all within the requested module size bound.
Serial checks through `/tmp/umvl-cpu/run4`, invoking
`nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean`
with a 1200-second timeout, as requested. GNU time observations:

| Checked source | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| GPDHeldNonnegativeJoint.lean | 7.30 | 2153520 |
| GEVHeldShapeOracle.lean | 14.82 | 2068316 |
| TukeyHeldJumpEndpoints + TukeyHeldJumpConfinement (before split) | 11.91 | 2427288 |
| TukeyHeldScaleJumpBounds.lean | 3.32 | 2107788 |
| Integrated build, first four modules after split | 40.33 | 1961040 |
| Final integrated build, all five | 10.60 | 1743216 |

Final command (temporary public umbrella imports of the five new
modules only):

```sh
timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Passed**, 10274 jobs, exit status 0, linter warnings only.
The first integrated run built the two split Tukey modules as
separate modules and completed 10272 jobs. The last integrated run
also builds the fixed-scale feasible interval module. Temporary
imports were removed again and `git diff --exit-code
dev/lean/Asymptotics.lean` passed. No Mathlib rebuild, cache update,
board edit, or commit was performed. No prohibited proof escapes
occur in the five new modules.

The verification checkpoint is green; **TASK-675 remains
mathematically incomplete**. The ledger distinguishes completed
global maximum experiments from partial localization results
and remaining proof obligations.

## Fourth continuation (2026-12-05)

The third checkpoint is in master. This continuation works exclusively on
new family modules; no coverage or board edits. The main advances are
held-coordinate triangle limits, mixed-rate constrained GEV localization,
the fixed-scale GPD minimum profile and shape oracle comparison, and the
fixed-width Tukey endpoint selection problem.

### GEV: held location and held scale (36–39)

`GEVHeldChord.lean` uses the existing negative-GEV positive-density
confinement and whole-domain competitive compact containment, restricting
the domain rather than assuming an estimator is already localized.
The extreme endpoint score and the nuisance curvature are the existing
fractional and critical mixed-rate ingredients. The constrained chord
estimate uses ambient convex interpolation even though that interpolation
need not remain in the held-coordinate surface. Both candidate maps are
feasible, and logarithmic secant remainders control their departures from
the tangent. The scalar nuisance information is
(J_v=(v,1)^T I(v,1)>0), with (v=0) for the location hold and
(v=a/α) for the scale hold in the endpoint chart. Its projected
score has variance (1/J_v); the joint limit of the projected **score**
and endpoint oracle is not yet the joint limit of the actual restricted
maximizer.

```lean
theorem heldLocation_consistency {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : HeldChordFits (heldLocationDomain a) s m) :
    TendstoInMeasure P (fun n ω ↦ logChart (m.estimate n ω)) atTop
      (fun _ ↦ (0,Real.log a,α))
```

```lean
theorem heldScale_consistencyGEV {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : HeldChordFits (heldScaleDomain a α) s m) :
    TendstoInMeasure P (fun n ω ↦ logChart (m.estimate n ω)) atTop
      (fun _ ↦ (0,Real.log a,α))
```

```lean
theorem heldChordInfluence_law {a α : ℝ} (ha : 0<a) (hα : 1<α) (v : ℝ) :
    (multivariateGaussian 0 (information a α)⁻¹).map (heldChordInfluence a α v) =
      gaussianReal 0 (1/heldChordInformation a α v).toNNReal
```

Remaining: a uniform directional residual bound at the actual fitted
curved chord and a stochastic nuisance stationarity/linearization
argument, with the corresponding endpoint comparison. No GEV row
is promoted.

### Triangle: held endpoints (119–127)

`TriangHeldInterior.lean` restricts the existing whole-domain
triangle confinement to true-containing held slices. The finite-sample
equations retain only the free endpoint score and the exact seam-count
bracket; held displacements vanish in the mixed critical secant
localization and linearization. Projecting the all-free independent
score law then gives independent Gaussian endpoint and mode limits
with the actual reported variances:

```lean
theorem heldLeft_freeMode_limit {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω Param)
    (hm : HeldInteriorFits s m true false) :
    TendstoInDistribution (fun n ω ↦
      (rate n*((m.estimate n ω).2.1-b),
       Real.sqrt (n:ℝ)*((m.estimate n ω).2.2-c)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)*(b-c)).toNNReal).prod
        (gaussianReal 0 ((c-a)*(b-c)).toNNReal))
```

```lean
theorem heldRight_freeMode_limit {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω Param)
    (hm : HeldInteriorFits s m false true) :
    TendstoInDistribution (fun n ω ↦
      (rate n*((m.estimate n ω).1-a),
       Real.sqrt (n:ℝ)*((m.estimate n ω).2.2-c)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)*(c-a)).toNNReal).prod
        (gaussianReal 0 ((c-a)*(b-c)).toNNReal))
```

Rows 119 and 125 are closed. On the collision faces, the restricted
compact-containment argument in `TriangHeldFaceConfinement.lean`
excludes width tending to infinity by the likelihood height cap and
width tending to zero by separated data. Compact Hellinger separation
gives consistency. `TriangHeldFaceLeftRates.lean` then treats the
noncolliding endpoint hold: the opposite endpoint and mode are
both n-tight; the Poisson-window matching is performed within the
held slice, without the irrelevant critical score of the held endpoint.
The reflected construction handles the other noncolliding endpoint hold.

```lean
theorem faceLeftHeld_joint_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceLeftHeldFits s m) :
    letI := facePoissonArgmaxLaw_probability (b-a)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b)))
      atTop id (fun _ ↦ P) (facePoissonArgmaxLaw (b-a))
```

```lean
theorem faceLeftHeld_atom_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceLeftHeldFits s m) :
    Tendsto (fun n ↦ P.real {ω | (m.estimate n ω).2.2=(m.estimate n ω).2.1})
      atTop (𝓝 facePoissonAtomProbability)
```

```lean
theorem faceRightHeld_joint_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceRightHeldFits s m) :
    letI := facePoissonReflectLaw_probability (b-a)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((m.estimate n ω).1-a),(n:ℝ)*((m.estimate n ω).2.2-a)))
      atTop id (fun _ ↦ P) (facePoissonReflectLaw (b-a))
```

```lean
theorem faceRightHeld_atom_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceRightHeldFits s m) :
    Tendsto (fun n ↦ P.real {ω | (m.estimate n ω).2.2=(m.estimate n ω).1})
      atTop (𝓝 facePoissonAtomProbability)
```

Rows 121 and 126 are closed, including the collision atom. For the
both-held case at c=b the exact mode-count bracket and rare-count
control give n-tightness of the mode:

```lean
theorem heldEndpoints_face_mode_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsFaceFits s m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*((m.estimate n ω).2.2-b))
```

The discrete argmax identification and its reflected analogue remain,
as do the colliding-only endpoint holds at c=a and c=b.

### Tukey lambda: shape and scale held (110)

There is no remaining unbounded parameter escape in the fixed-width
location interval: positive likelihood requires the exact feasible
interval established in the previous checkpoint. For 1<λ<2,
`TukeyHeldScaleSelection.lean` proves strict convexity of the log
density inside the support, extending the comparison to closed
support endpoints, and proves that an actual optimizer is at one of
the two contact locations.

```lean
theorem heldScale_ushaped_endpoint_selection {m s l : ℝ} (hs : 0<s) (hl : 1<l) (h2 : l<2)
    (sample : IIDSample P (boundedQuantileLaw m s l)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (v : ℝ) (p : Fin n→ℝ)
    (hp : (v,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l s)
    (hm : ∀ t (q : Fin n→ℝ), (t,q)∈heldScaleGraph (fun i ↦ sample.obs i ω) l s →
      graphLikelihood l s (t,q)≤graphLikelihood l s (v,p)) :
    v=sampleMax sample n ω-s/l ∨ v=sampleMin sample n ω+s/l
```

The random likelihood comparison of the two endpoint values is still
required; in particular, the limit law of the interval itself is not
a selection theorem. The λ>2 concave case requires a separate
comparison (the finite sample may have an interior maximum).

### GPD: scale held (47–49)

The normalized truth is (X\sim\mathrm{Beta}(1,α)) with upper
endpoint one, scale (1/α), shape (-1/α), (α>1).
`GPDHeldScaleProfile.lean` imports the existence-library exact
minimum profile: the sample span eventually exceeds the held scale,
excluding the uniform member and forcing every actual maximizer to
place the lower threshold at the sample minimum. The centered shape
optimization is globally ordered by the strictly ordered divided
differences of the existence-library kernel. This avoids assuming
local consistency of the shape fit. Comparison of the derivative
at two test widths brackets the actual maximum; the shifted
log and inverse-ratio identities control the random-centering
perturbation at those widths. The lower threshold has the actual
n-rate exponential law (rate (α) in these coordinates), in every
negative nonuniform shape regime.


```lean
theorem heldScale_min_profile {n : ℕ} (hn : 0<n) {σ : ℝ} (hs : 0<σ)
    (s : IIDSample P Q) (ω : Ω)
    (hspan : σ<sampleMax s n ω-sampleMin s n ω)
    {m ξ : ℝ}
    (hf : ξ∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-m) σ)
    (hm : ∀ t η, η∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-t) σ →
      UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-t) σ η ≤
      UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-m) σ ξ) :
    m=sampleMin s n ω ∧ -1<ξ ∧
      ξ∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ ∧
      ∀ η, η∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ →
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ η ≤
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ ξ
```

```lean
theorem heldScale_negative_threshold_limit {α : ℝ} (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hf : HeldScaleThresholdFits s (1/α) M X) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*M.estimate n ω)
      atTop id (fun _ ↦ P) (expMeasure α)
```

The fractional specialization controls the oracle score separation
using one extreme observation and the tight Weibull distance.
The critical specialization instead uses the existing coarse-cut
logarithmic curvature LLN. The two test-point signs survive centering,
since the reciprocal-gap LLN controls the centering error and
the regular log-score contribution is negligible relative to the
nonregular rate. Inverting the centered width gives the following
actual reported-shape marginals, with no supplied fit-localization
hypothesis.

```lean
theorem heldScale_fractional_centered_error {α : ℝ} (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    TendstoInMeasure P (fun n ω ↦ endpointScale α n*(-(1/α)/X.estimate n ω-
      (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0)
```

```lean
theorem heldScale_critical_centered_error
    (s : IIDSample P (powerBetaLaw 2)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/2) M X) :
    TendstoInMeasure P (fun n ω ↦ criticalRate n*(-(1/2)/X.estimate n ω-
      (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0)
```

```lean
theorem heldScale_fractional_centered_shape_limit {α : ℝ} (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n*(X.estimate n ω+1/α))
      atTop (fun z ↦ poissonRoot α z/α) (fun _ ↦ P) (poissonLaw α)
```

```lean
theorem heldScale_critical_centered_shape_limit
    (s : IIDSample P (powerBetaLaw 2)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/2) M X) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*(X.estimate n ω+1/2))
      atTop (fun z : ℝ ↦ z/2) (fun _ ↦ P) (gaussianReal 0 1)
```

`GPDHeldScaleResidual.lean` constructs the independent oracle
from the exponential residual sample using memorylessness. The
finite-sample comparison with the uncentered oracle uses the exact
fixed-shape score shift bound in either direction, since the
normalized residual perturbation may be positive or negative.
The difference is bounded by
(α/(n+1)+2(α+b)m), where (b) is the uncentered oracle width and
(m) the minimum. Hence it is negligible on either sublinear
nonregular rate. This establishes independence in the limit,
not finite-sample independence of the actual fitted threshold and shape.
`GPDHeldScaleCenteredJoint.lean` transfers the independent
oracle experiment to both actual reported coefficients:

```lean
theorem heldScale_residualFit_compare {n : ℕ} (hn : 0<n) {α b m : ℝ} (hα : 1<α)
    (x : Fin n→ℝ) (hx : ∀ i,0<x i ∧ x i<1) (hm : 0≤m) (hmh : m≤1/2)
    (hmin : ∀ i,m≤x i) (hex : ∃ i,m=x i)
    (hb : ∀ i,x i<b) (hs : endpointScore α x b=0) :
    |residualFit α hn (fun i ↦ -Real.log (1-x i))-b| ≤
      α*((n:ℝ)+1)⁻¹+2*(α+b)*m
```

```lean
theorem heldScale_oracle_joint {α : ℝ} (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (r : ℕ→ℝ) (hr : Tendsto r atTop atTop)
    (hr0 : Tendsto (fun n : ℕ ↦ r n/(n:ℝ)) atTop (𝓝 0))
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hl : TendstoInDistribution (fun n ω ↦ r n*((endpointOracle s).estimate n ω-1))
      atTop id (fun _ ↦ P) Q) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*sampleMin s n ω,
      r n*((endpointOracle s).estimate n ω-1))) atTop id (fun _ ↦ P)
      ((expMeasure α).prod Q)
```

```lean
theorem heldScale_fractional_centered_joint {α : ℝ} (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    let := poissonLaw_probability α
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,endpointScale α n*(X.estimate n ω+1/α)))
      atTop (fun z : ℝ×ℝ ↦ (z.1,z.2/α)) (fun _ ↦ P)
      ((expMeasure α).prod ((poissonLaw α).map (poissonRoot α)))
```

```lean
theorem heldScale_critical_centered_joint
    (s : IIDSample P (powerBetaLaw 2)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/2) M X) :
    let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<2)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,criticalRate n*(X.estimate n ω+1/2)))
      atTop (fun z : ℝ×ℝ ↦ (z.1,z.2/2)) (fun _ ↦ P)
      ((expMeasure 2).prod (gaussianReal 0 1))
```


The normalized lower threshold has independent Exp(α) law while
the critical reported-shape variance is (1/4); the fractional
reported-shape law is the Poisson root divided by α. In physical
coordinates multiply the normalized threshold displacement by the
true width (-σ/ξ); the shape coordinate is unchanged.
Rows 48 and 49 are closed in the normalized experiment.
Row 47 still requires a genuinely different regular argument:
the regular log-score term no longer vanishes at rate √n, so
the endpoint-oracle reduction used above does not apply. In
the nonnegative strata the full-support held-scale shape score,
confinement, and its joint limit with the minimum remain.

### Fourth-continuation ledger (delta from third continuation)

| Rows | Family, held coordinates, truth | Disposition and remaining obligation |
|---|---|---|
| 36–39 | gev / mu or sigma / critical and fractional | Partial; actual constrained consistency, deterministic localization, projected influence law and candidate secants proved; stochastic directional residual at constrained fit remains |
| 47 | gpd / sigma / interior | Partial; exact minimum profile and negative-truth lower endpoint limit proved; joint regular shape score CLT, shape linearization and nonnegative-truth extension remain |
| 48–49 | gpd / sigma / critical and fractional | **Closed**, actual minimum and reported shape joint product limits via random centering and independent residual oracle |
| 110 | tlambda / lambda+sigma / lambda>=1 away from uniform aliases | Partial; strict convexity implies actual endpoint-contact selection for 1<lambda<2; contact-value comparison and lambda>2 optimizer limit remain |
| 119 | triang / a / interior | **Closed**, held-left actual critical Gaussian endpoint and regular Gaussian mode |
| 120 | triang / a / c=a | Open, joint mode and opposite free critical endpoint with collision location held |
| 121 | triang / a / c=b | **Closed**, held-left actual Poisson joint limit and collision atom |
| 122 | triang / a+b / c=a | Open, reflect the right-face n-localization and identify the discrete optimizer |
| 123 | triang / a+b / c=b | Partial, actual n-tightness of mode; limiting discrete argmax remains |
| 125 | triang / b / interior | **Closed**, held-right actual critical Gaussian endpoint and regular Gaussian mode |
| 126 | triang / b / c=a | **Closed**, reflected Poisson joint limit and collision atom |
| 127 | triang / b / c=b | Open, joint mode and opposite free critical endpoint with collision location held |

Other rows retain the third-continuation dispositions. In particular
the two-piece half-family work (sstd, st, sn, snorm) is reserved for
TASK-678; no advancement by that job is presumed. The bhatt, emg
and nig support-change rows remain open (the normal-member work is
not included here). Accounting of the 129 original rows after this
delta: **40 closed, 3 nonexistence, 3 incompatible, 39 partial,
44 open**. The remaining rows are unresolved mathematical
obligations, not impossibility theorems.

### Verification

Serial resource-wrapper checks, each with the 1200-second timeout
and `nice -n 10 env LEAN_NUM_THREADS=1`.

| Checked module | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| GEVHeldChord | 8.69 | 1938560 |
| TukeyHeldScaleSelection | 5.87 | 2156088 |
| TriangHeldFaceConfinement | 4.66 | 2186488 |
| TriangHeldInterior | 47.48 | 2403640 |
| TriangHeldFaceLeftRates | 9.56 | 2311496 |
| First integrated build (first five modules, earlier GPD draft) | 70.89 | 2042268 |
| GPDHeldScaleProfile (final direct check) | 26.47 | 2471756 |
| GPDHeldScaleResidual (final direct check) | 7.55 | 2160724 |
| GPDHeldScaleCenteredJoint (final direct check) | 4.01 | 2160036 |

The earlier integrated build completed 10450 jobs successfully.
The final integrated check is recorded below.


Final integrated check (eight new modules temporarily imported; the
previous three-continuation imports were already present):

```sh
timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Passed**, 10456 jobs, exit status 0; 10.88 s wall time and
1,791,528 KiB peak RSS. Warnings only. The preceding integrated
attempt found a definitional simplification of the identity map
in the new GPD joint law; the corrected joint module passed its
direct check before this final green integrated run. Temporary
umbrella imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed.
The eight new source modules are all below 1500 lines.
No proof escapes occur in them. The word “admit” in a prose
comment about matched embeddings is not a proof command.
No Mathlib rebuild, cache update, board edit, coverage edit,
or commit was performed.

This is a verified incremental checkpoint, not a claim that all
TASK-675 support-change experiments have been completed. Six
additional actual-estimator experiments are closed; the remaining
obligations and their exact known components are distinguished
in the amended ledger.

## Fifth continuation (2026-12-05)

The fourth checkpoint is the starting baseline. This round adds actual
restricted-estimator limits for the four held-coordinate GEV rows and
the two fixed-endpoint triangular collision rows. For the triangular
collision with its colliding endpoint held, the free opposite endpoint
has now been localized and linearized; the profile-selection transfer
is not closed. TASK-681's rows 27–35, 56, 58–59, 68–69 and 117–118,
and TASK-678's two-piece half-family rows, are expressly excluded.

### GEV: held location or held scale (36–39)

New modules: `GEVHeldChordLAN`, `GEVHeldChordTransfer`. In the
endpoint/shape chart write beta = -1/xi, endpoint e = mu - sigma/xi,
true endpoint zero, and true beta = alpha in (1,2]. The other regular
source coordinate is width a. The held-location tangent is (0,1);
the held-scale tangent is (a/alpha,1). The information for beta
along this tangent is J = vVectᵀ I vVect, where I is the existing
source Gumbel-chart information and vVect=(v,1). It is strictly
positive. In reported xi, the root-n error is the beta error divided
by alpha²; for the free sigma with mu held its tangent coefficient
is -a/alpha², and for the free mu with sigma held it is -a/alpha.
The fast endpoint and slower tangent are independent in the limit.

Escape exclusion uses the existing GEVHeldChord restricted
consistency/whole-domain confinement (a competitive exact restricted
fit). No replacement of that envelope by a local compactness
assumption. The lower support clearance and positive inverse
curvature come from the actual edge law and the critical inverse-square
LLN or fractional endpoint Poisson machinery. The cross-term
envelope is an integrable source logarithm/inverse-distance
majorant; the finite-variance tangent score uses the Gumbel source
regularity. The new convex secant lemma derives a uniform gradient
linearization from the source LAN, avoiding a hypothetical smooth
Hessian bound at the moving endpoint. The oracle is feasible:
the endpoint component is the actual known-nuisance oracle and
the beta component is the projected regular score. A directional
gradient bound with the curved held-coordinate constraint, followed
by two-scale strong curvature, transfers actual global maximizers
to that oracle. This is not an oracle-conditioned limit.

The fractional edge normalization is n^(1/alpha)/a; the critical
normalization is sqrt(n log n) with endpoint variance a². Both
limits use the source-derived information, not a free nuisance
variance. Rows 36–39 are closed (on the admissible alpha>1
stratum, as for the earlier GEV endpoint results).

Statements:

```lean
theorem heldChord_fractional_joint_limit {a α : ℝ} (ha : 0<a) (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param) (hold : Bool)
    (hm : HeldChordFits (heldChordDomain a α hold) s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (heldChordError α (Edge.scale (coefficient a α) α) m)
      atTop id (fun _ ↦ P)
      (((poissonLaw α).map (poissonRoot α)).prod
        (gaussianReal 0 (1/heldChordInformation a α (heldChordV a α hold)).toNNReal))
```

```lean
theorem heldChord_critical_joint_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param) (hold : Bool)
    (hm : HeldChordFits (heldChordDomain a 2 hold) s m) :
    TendstoInDistribution (heldChordError 2 criticalRate m) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod
        (gaussianReal 0 (1/heldChordInformation a 2 (heldChordV a 2 hold)).toNNReal))
```

### Triangle: held endpoints and collision (122–123)

New module: `TriangFixedFacePoisson`. The existing J6Triangular
finite-sample maximizer theorem makes every positive-likelihood
mode fit with both endpoints fixed an observed knot. The whole-domain
competitive confinement envelope from HeldFaceConfinement applies
on this true-containing slice (reciprocal-density empirical
envelope, width bounded below and above). The earlier count grid
gives n-tightness. At the right collision, normalize upper
distances by 2n/(b-a). The fixed-upper-endpoint limiting profile
at a Poisson point z is z/2 + sum_{y<z} log(y/z). It tends to
minus infinity along the points by domination by the existing
coercive optimized face profile. Distinct heights almost surely
follow from the strictly convex one-variable dependence on the
last point and the continuous Poisson conditional distribution.
Finite-window matched samples and strict winner gaps yield
convergence for every exact fit, not just a chosen optimizer.
The physical n-scaled mode displacement is -(b-a)/2 times the
winning unit-intensity Poisson point. The left collision is the
reflected experiment. There is no atom at the collision itself:
both finite-sample fixed-endpoint fits must have the mode at an
observation, and neither endpoint can be observed.

Statements:

```lean
theorem fixedFace_right_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldEndpointsFaceFits s m) :
    letI := poissonLaw_probability 1
    TendstoInDistribution (fun n ω ↦ fixedFaceFitOutput b n (m.estimate n ω))
      atTop (fixedFacePoissonOutput (b-a)) (fun _ ↦ P) (poissonLaw 1)
```

```lean
theorem fixedFace_left_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsLeftCollisionFits s m) :
    let := poissonLaw_probability 1
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*((m.estimate n ω).2.2-a))
      atTop (fun η ↦ -fixedFacePoissonOutput (b-a) η) (fun _ ↦ P) (poissonLaw 1)
```

```lean
theorem fixedFace_right_no_atom {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsFaceFits s m) :
    ∀ᶠ n in atTop,P {ω | (m.estimate n ω).2.2=b}=0
```

```lean
theorem fixedFace_left_no_atom {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsLeftCollisionFits s m) :
    ∀ᶠ n in atTop,P {ω | (m.estimate n ω).2.2=a}=0
```

### Triangle: colliding endpoint held, opposite endpoint free (120,127)

New module: `TriangHeldCollisionRates`. At the right collision
with b held, exact fits are competitive with truth, hence the same
whole-domain confinement and consistency apply. The fitted-width
count-bracket proof works uniformly when the lower endpoint moves:
the count upper bound is n(b-C)/(b-A)+1 and the growing-tail grid
lower bound is 1.95 n(b-C)/(b-a); consistency bounds the width
ratio. Thus the mode is n-tight without fixing the nuisance
endpoint. The free lower endpoint score equation holds on either
the interior slice or the collision face, since varying A does
not violate the held b constraint. Fixed cutoff inverse curvature
absorbs the smooth remainder and the critical support clearance
allows the inverse-score linearization. The free endpoint has
variance (b-a)² at rate sqrt(n log n) in physical coordinates.
The corresponding left-collision result is the reflected
mathematical experiment; no separate Lean reflection transfer
is asserted in this module. The missing piece is a joint count/
critical-score transfer of the argmax with the randomly moving
opposite endpoint, plus the reflected joint theorem. Neither
row is claimed closed.

Statements:

```lean
theorem heldCollision_mode_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldCollisionFits s m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*((m.estimate n ω).2.2-b))
```

```lean
theorem heldCollision_left_linearization {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m) :
    TendstoInMeasure P (fun n ω ↦ rate n*((m.estimate n ω).1-a) +
      (b-a)^2 * Edge.score (law (0,b-a,b-a)) 2 (rate n) n
        (fun i ↦ s.obs i ω-a) 0) atTop (fun _ ↦ 0)
```

```lean
theorem heldCollision_left_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*((m.estimate n ω).1-a)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((b-a)^2).toNNReal)
```

### Fifth-continuation ledger

Delta from the fourth-continuation ledger (all indices refer to its
original 129-row universe).

| Rows | Family / regime / point | Disposition |
|---|---|---|
| 36–39 | gev / mu or sigma / critical and fractional | **Closed**; actual constrained oracle transfer and independent mixed joint laws |
| 47 | gpd / sigma / regular stratum | Partial, inherited exact minimum profile; regular centered score transfer and joint minimum/score CLT still missing |
| 110 | tlambda / lambda+sigma / lambda>=1, excluding aliases | Partial, inherited feasible interval/contact selection; comparison of contact heights and lambda>2 selection still missing |
| 120 | triang / a / c=a | Open, reflected held-collision theory needs a Lean reflection and joint limit |
| 122–123 | triang / a+b / c=a, c=b | **Closed**, fixed endpoint Poisson mode law and no collision atom |
| 127 | triang / b / c=b | Partial, now actual mode n-tightness and critical Gaussian marginal for opposite endpoint; joint Poisson selection missing |

The remaining Tukey rows 99–100, 102–103, 105–106, 108–109,
111–112, 114–115 retain the earlier partial edge/feasibility
components; the local comparison and localization obligations are
not discharged. For row 110 the contact log-score has edge
behavior of order distance^(lambda-2) when 1<lambda<2. Therefore
one cannot apply a single finite-variance-score comparison on the
whole interval: the score variance changes at lambda=3/2. No
contact-choice law is asserted here. GPD47 needs a new regular
score argument rather than dropping the regular log term, as was
valid for the fractional/critical residual experiment.

The following inherited open groups remain: bhatt 3–6 uniform
profile with endpoint and shape escape competition; dblpareto
15–18 one-sided power/Pareto mass leakage and threshold profile;
emg 26 translated exponential jump layer; ht 53–55 nuisance
threshold and half-normal boundary; nig 60–67 Cauchy/skew-Cauchy
and oriented Levy boundary profile. No new family-specific
envelope or estimator theorem for those rows was obtained in this
round. These are unresolved obligations, not nonexistence or
impossibility results. CMB 8–13 and dunif 21–23 were already
closed. All other dispositions carry forward from the third
and fourth ledgers, with no accounting credit for other jobs.

Full original-universe accounting: **46 closed, 3 nonexistence,
3 incompatible, 35 partial, 42 open**. The 16 TASK-681 rows remain
in their inherited accounting categories only, with no work or
claims about that job's progress. Likewise for TASK-678.

### Verification

Final direct checks, serial resource wrapper, 1200-second timeout,
nice -n 10 and LEAN_NUM_THREADS=1:

| Module | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| GEVHeldChordLAN | 26.27 | 2376168 |
| GEVHeldChordTransfer | 25.50 | 2267524 |
| TriangFixedFacePoisson | 3.75 | 2228684 |
| TriangHeldCollisionRates | 9.93 | 2282252 |

Each direct check exited 0. Final integrated check follows.

```sh
timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Passed:** 10556 jobs, status 0, 45.51 s wall and 1,906,372 KiB
peak RSS. All four new modules were temporarily imported; the
umbrella was restored and its git diff is empty. All new modules
are under 1500 lines. No proof escapes, Mathlib rebuild, cache
update, board edit, coverage edit or commit. This checkpoint
does not certify the remaining unresolved rows as impossible.


## Sixth continuation (2026-12-05)

### Triangle: held collision selection (rows 120 and 127)

The remaining two held-endpoint collision experiments now have actual
joint estimator limits. Reuse the whole-domain reciprocal-density
confinement and the critical endpoint linearization from the earlier
triangle modules. The mode is tight at rate n by the held-collision
profile, and the opposite fitted endpoint converges at rate
sqrt(n log n). The finite Poisson profile comparison is made with
the fitted width, not with the true width substituted into the
likelihood: on bounded point-count and mode windows the local
profile is uniformly continuous in that width. A strict unique
limiting winner and count matching on a refining mesh transfer the
actual selection. Mixed count/critical-score convergence gives
independence. Reflection of the actual restricted fit proves the
left collision as well.

The physical endpoint variance is (b-a)^2 at the critical rate.
The physical mode output is the negative fixed-face Poisson winner
when b is held and its reflection when a is held. No regular
information matrix is claimed for the mode; its limit is not
Gaussian. The inherited nuisance escape envelope excludes vanishing
and diverging widths; the local comparison handles the collision
itself rather than assuming a smooth likelihood there.

Statements (TriangHeldCollisionSelection):

```lean
theorem heldCollision_joint_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m) :
    letI := poissonLaw_probability 1
    let F := (poissonLaw 1).map (fixedFacePoissonOutput (b-a))
    letI := (Measure.isProbabilityMeasure_map_iff (fixedFacePoissonOutput_measurable (b-a)).aemeasurable).mpr
      (poissonLaw_probability 1)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).1-a),
      fixedFaceFitOutput b n (m.estimate n ω))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod F)
```

```lean
theorem heldLeftCollision_joint_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : HeldLeftCollisionFits s m) :
    let := poissonLaw_probability 1
    let F := (poissonLaw 1).map (fun η ↦ -fixedFacePoissonOutput (b-a) η)
    let := (Measure.isProbabilityMeasure_map_iff
      ((fixedFacePoissonOutput_measurable (b-a)).neg.aemeasurable)).mpr (poissonLaw_probability 1)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).2.1-b),
      (n:ℝ)*((m.estimate n ω).2.2-a))) atTop id (fun _ ↦ P)
        ((gaussianReal 0 ((b-a)^2).toNNReal).prod F)
```

### GPD: held scale, regular stratum (row 47)

The actual finite-sample threshold is the sample minimum by the
existence-library profile. The centered shape optimization is
therefore on excesses above a random minimum, including the excess
zero. The existence-library single-crossing bracket excludes
competing shape maxima without an additional assumed consistency
or local oracle hypothesis. Three arguments are needed:

* Positive shape: the mixed data/shape derivative is
  (y-sigma)/(sigma+xi*y)^2, uniformly bounded on a positive
  shape neighborhood. The score shift is O(n minimum), negligible
  at the root-n scale. Uniform observed curvature convergence
  uses an integrable logarithmic envelope; the signed bracket
  with the resulting random score forces the actual maximizer.
* At zero: the exponential seam polynomial likelihood expansion
  is controlled by an empirical fifth-moment envelope, the
  fourth moment gives support clearance, and shifts of the
  minimum have negligible effect on the score and curvature.
* Negative regular shape: in the unit-width power-beta experiment
  alpha=-1/xi>2, the absolute endpoint is compared on the
  chart (b,alpha*b). The upper log majorant equals the likelihood
  on the regular clearance event. The centered contrast subtracts
  the singular edge-distance terms explicitly, with shift
  O(n*minimum*|b-1|) controlled by the inverse-distance moment.
  The finite profile bracket again localizes the actual root.
  The difference between absolute endpoint width and relative
  fitted width is negligible at root-n rate.

All three use the mixed jump/influence limit. The reported
shape information is J=2/((1+xi)(1+2xi)), including J=2 at zero.
The threshold rate is n, with Exp(1/sigma) limit independent of
the Gaussian shape limit of variance J^{-1}. At negative shape
the normalized variance is (alpha-1)(alpha-2)/(2 alpha^2).
As for the earlier held-scale critical/fractional rows, the
seam and negative statements are in normalized experiments:
translation restores the true threshold, multiplication by sigma
at zero or by -sigma/xi on the negative branch restores the physical
threshold units; shape is unchanged. The negative theorem expresses
the shape scaling in the limit map. No separate arbitrary-scale
equivariance wrapper is asserted in these modules.

```lean
theorem heldScalePositive_centered_joint {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law 0 β (1/ξ))) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (ξ*β) M X) :
    let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,rootNError X.estimate ξ n ω))
      atTop id (fun _ ↦ P)
      ((expMeasure ((1/ξ)/β)).prod (gaussianReal 0 ((centeredRegularInfo ξ)⁻¹).toNNReal))
```

```lean
theorem seamUnit_centered_joint (s : IIDSample P (expMeasure 1)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s 1 M X) :
    let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<1)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,rootNError X.estimate 0 n ω))
      atTop id (fun _ ↦ P) ((expMeasure 1).prod (gaussianReal 0 ((1/2:ℝ).toNNReal)))
```

```lean
theorem heldScaleNegative_centered_joint {α : ℝ} (hα : 2<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,Real.sqrt n*(X.estimate n ω+1/α)))
      atTop (fun z : ℝ×ℝ ↦ (z.1,z.2/α)) (fun _ ↦ P) ((expMeasure α).prod (gaussianReal 0 ((heldScaleWidthInfo α)⁻¹).toNNReal))
```

### Tukey lambda: bounded truth and varying fitted shape

TukeyBoundedCap proves genuine whole-fit-domain confinement for
0<lambda_truth<1 and the existence-library cap -1<=lambda_fit<=1.
This addresses a missing global component of the critical and
fractional rows; it does not establish their local estimator laws.
The all-free fit in the jump branch beyond this cap is not covered.

The proof uses the nuisance radial bound uniform over the fitted
shape cap, then a compact nuisance box. It excludes scale collapse,
scale divergence and location escape in one uniform envelope.
Identification on the compact box is via quantile equality and
midpoint derivative invariants. Strict separation follows by the
Hellinger ratio bound (integral of sqrt(f_truth*f_candidate)<1
away from truth); its neighborhood suprema are controlled by an
integrable majorant on the bounded true support. At lambda_fit=1
the density is discontinuous at the endpoints: an enlarged-support
envelope is used instead of asserting joint density continuity there.
The truth entropy is controlled by continuity of f log f at zero.
Thus a truth-competitive fitted sequence is consistent even when
it is fitted over the full varying-shape cap. The competition
hypothesis is a finite-sample fitting condition, not an assumed
localization or asymptotic claim.

```lean
theorem boundedTruth_nuisance_excludes {p : V} (hp : p∈fitDomain) (hl : 0<p 2) (hl1 : p 2<1)
    (sample : IIDSample P (law p)) :
    ∃ M H : ℝ,0≤M ∧ 0≤H ∧
      Excludes P (extendedMeanGap sample (boundedTruthLog p) logE)
        (fitDomain \ {q | |q 0|≤M ∧ |Real.log (q 1)|≤H}) (1/2)
```

```lean
theorem boundedTruth_excludes_outside_ball {p : V} (hp : p∈fitDomain) (hl : 0<p 2) (hl1 : p 2<1) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (extendedMeanGap sample (boundedTruthLog p) logE)
      (fitDomain \ Metric.ball p r) δ
```

```lean
theorem boundedTruth_consistency {p : V} (hp : p∈fitDomain) (hl : 0<p 2) (hl1 : p 2<1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : BoundedTruthCompetitive sample m) : Consistent P m.estimate p
```

### Tukey lambda: held-scale location contact selection (row 110)

TukeyHeldScaleSmoothContact proves closed-support slope continuity
for lambda>2 and a finite Lipschitz bound for lambda>=3, by bounding
the derivative in quantile coordinates on the compact unit interval.
The deterministic sign theorem below shows that an actual global
fit must equal the right (left) contact when the true bulk location
score exceeds the positive (negative) maximum shift correction over
the exact feasible interval. It requires no likelihood convexity.
The Lipschitz constant hypothesis is supplied by the preceding
proved bound. This is a selection component, not a joint limiting
selection theorem: a nondegenerate centered score CLT jointly with
both jump extrema, and transfer of its sign, are still required.
The range 2<lambda<3 needs a weaker modulus or integrated bound;
1<lambda<2 has a singular contact score with the variance transition
at 3/2 and cannot be covered by this Lipschitz argument. The exact
uniform aliases remain as in the earlier ledger.

```lean
theorem jumpClampedSlope_lipschitz {l : ℝ} (hl : 3≤l) :
    ∃ C≥0,∀ x∈Icc (-1/l) (1/l),∀ y∈Icc (-1/l) (1/l),
      |jumpClampedSlope (by linarith : 0<l) x-jumpClampedSlope (by linarith : 0<l) y|≤C*|x-y|
```

```lean
theorem heldScale_smooth_contact_of_sign {l C : ℝ} (hl : 3≤l) (hC : 0≤C)
    (hLip : ∀ x∈Icc (-1/l) (1/l),∀ y∈Icc (-1/l) (1/l),
      |jumpClampedSlope (by linarith : 0<l) x-jumpClampedSlope (by linarith : 0<l) y|≤C*|x-y|)
    (sample : IIDSample P (boundedQuantileLaw 0 1 l)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hx : ∀ i : Fin n,sample.obs i ω∈Icc (-1/l) (1/l))
    (v : ℝ) (p : Fin n→ℝ)
    (hp : (v,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l 1)
    (hm : ∀ (t : ℝ) (q : Fin n→ℝ), (t,q)∈heldScaleGraph (fun i ↦ sample.obs i ω) l 1 →
      graphLikelihood l 1 (t,q)≤graphLikelihood l 1 (v,p)) :
    let A := sampleMax sample n ω-1/l
    let B := sampleMin sample n ω+1/l
    let S := ∑ i : Fin n,jumpLocationScore (by linarith : 0<l) (sample.obs i ω)
    (C*(n:ℝ)*max |A| |B|<S → v=B) ∧
      (S< -(C*(n:ℝ)*max |A| |B|) → v=A)
```

### Sixth-continuation ledger

Indices refer to the original 129-row ledger. All unchanged rows
retain their prior classification; no credit is taken for parallel
jobs.

| Rows | Family / regime / point | Disposition |
|---|---|---|
| 47 | gpd / sigma / regular | **Closed** in normalized experiments, actual random-minimum centered estimator joint laws in positive, zero and negative regular strata |
| 120 | triang / a / c=a | **Closed**, reflected actual held-collision joint law |
| 127 | triang / b / c=b | **Closed**, actual joint Poisson selection and critical endpoint Gaussian |
| 110 | tlambda / lambda+sigma / jump branch | Partial, explicit smooth large-shape contact sign criterion; stochastic comparison and other shape ranges still open |
| 99–100, 102–103, 105–106, 108–109, 111–112, 114–115 | tlambda / critical and fractional points | Partial, now varying-shape bounded-truth confinement and consistency; joint endpoint score process, local contrast and actual rate localization still missing |

All other triangle rows retain their closed classifications.
CMB 8–13 and dunif 21–23 were already closed. The inherited open
groups bhatt 3–6 (uniform: simultaneous endpoint/shape escape
competition), dblpareto 15–18 (one-sided Pareto leakage and
threshold optimization), emg 26 (translated exponential jump
layer), ht 53–55 (nuisance threshold and half-normal boundary),
and nig 60–67 (Cauchy/skew-Cauchy and oriented Levy boundary)
remain unresolved. No new family-specific escape envelopes or
actual estimator limits were obtained for those groups in this
continuation. These are outstanding mathematical obligations,
not proofs of impossibility. TASK-681 rows 27–35, 56, 58–59,
68–69 and 117–118 and TASK-678 two-piece half-family rows were
left untouched.

Original-universe accounting: **49 closed, 3 nonexistence,
3 incompatible, 33 partial, 41 open** (129 total).
The remaining local-limit and boundary-profile obligations are not
certified by this checkpoint.

### Verification

Serial direct checks with 1200-second timeout, /tmp/umvl-cpu/run,
nice -n 10, LEAN_NUM_THREADS=1:

| Module | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| TriangHeldCollisionSelection | 7.14 | 2284276 |
| GPDHeldScaleRegularShift | 10.42 | 2297128 |
| GPDHeldScaleSeamShift | 10.79 | 2298176 |
| GPDHeldScaleNegativeShift | 10.13 | 2365244 |
| TukeyBoundedCap | 8.89 | 2307848 |
| TukeyHeldScaleSmoothContact | 7.67 | 2161560 |

All six direct checks exited 0.

Final integrated check:

```sh
timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Passed:** 10594 jobs, status 0, 18.67 s wall, 1,915,348 KiB
peak RSS. The first five-continuation-import restoration attempt
appended imports after the module section and failed at the umbrella
parser; the successful run inserted all six new imports before the
public section. The original umbrella was restored, and
`git diff --exit-code dev/lean/Asymptotics.lean` passed. Each new
module is under 1500 lines, with no proof escapes. No Mathlib rebuild,
cache update, board edit, coverage edit or commit was performed.


## Seventh continuation (2026-12-05)

Five new modules. Three critical Tukey rows are closed, and the
held-width Bhatt uniform rows are resolved by nonattainment rather
than a hypothetical finite MLE. The smooth large-shape Tukey
contact selection now has an actual distribution limit. No changes
to the existence library, vendored libraries, coverage or board.

### Tukey lambda: jump shape with location free (row 110)

For normalized scale 1 and location 0, shape lambda>=3, the actual
closed-support held-shape/scale global fit selects a contact with
probability tending to one. The prior contact Lipschitz criterion
bounds the total score correction by C*n times the feasible interval
radius, which is tight at rate n. The centered bulk score has a
nonzero finite variance and a root-n Gaussian limit for lambda>2.
Joint limits with each extreme separately give independence of its
sign from the relevant contact. Reflection gives the opposite side.
The resulting marginal limit is the symmetric mixture of a unit
exponential and its negative (Laplace); in physical location units
its scale is sigma. This is not a claim of a triple joint law.
The range 2<lambda<3 still requires an integrated modulus bound;
1<lambda<2 needs a contact-height comparison (score variance
transition at 3/2); below that transition a compensated Poisson
comparison is needed. Row 110 as a whole therefore remains partial.

### Tukey lambda: subuniform edges and critical experiments

In normalized support [0,2] with centre 1, sigma=lambda, and
0<lambda<1, inversion of the quantile proves density asymptotics
f(d) ~ alpha*d^(alpha-1), alpha=1/lambda, at each endpoint.
The nearest-edge distance has coefficient 2 rather than 1.
The EdgeLaw and EdgeDensity instances use SupportEdgeCommon,
including the actual reflected law. The physical observation score
has leading term (alpha-1)/d. This identifies the canonical
fractional folded singular-score Poisson crossing, but not an
actual fractional estimator limit.

The inherited bounded-truth cap confinement excludes collapse,
divergence and location escape, followed by strict separation away
from truth. At lambda=1/2 the density has an exact rational-radical
form, so the radius and location likelihood equations are actual
stationary equations on the strict sample-cover interval. The score
splits into inverse-distance and bounded smooth terms; the smooth
terms have calibrated means and compact-box Lipschitz bounds.
Critical Gaussian edge-score and clearance machinery from the
existing Smith route applies. Monotone score crossings transfer
directly, without a conditional argmax assumption.

For both endpoints free at held lambda=1/2, the two equations
use outward endpoint displacements (u,v). Exact inverse chord
identities, consistency and divergent curvature localize the actual
root at sqrt(n log n); a deterministic bound plus clearance and
sample curvature proves the linearization. The two inverse-distance
scores converge jointly to independent unit Gaussians, using
cross integrability and characteristic factorization.
In normalized radius units the held-location radius variance
is 1/2, corresponding to reported sigma variance 1/8; held-scale
location variance is 1/2. The joint endpoint covariance is identity;
reported (mu,sigma) covariance is diagonal (1/2,1/8).
For physical true half-width h=2*sigma these variances multiply
by h^2 (mu variance 2*sigma^2 and scale variance sigma^2/2).
No separate arbitrary-scale equivariance wrapper is claimed.
The varying-shape critical and fractional rows do not yet have
the required nuisance tangent and estimator transfer.

### Bhatt: uniform truth, held width

Reuse the existence-library strict-cover uniform limit. At positive
fixed half-width a, each positive smoothing scale gives density
strictly below 1/(2*a), hence finite likelihood strictly below
(1/(2*a))^n. Almost surely every nonempty finite sample is strictly
covered by the true centre. Sending the smoothing scale to zero
attains this value in the limit and proves the exact supremum and
nonattainment, for both held and free centre. This is a whole-domain
envelope, with no residual escape potentially beating it. The
centres strictly covering the observations form the open interval
(sampleMax-a, sampleMin+a), whose closure has endpoint errors at
rate n converging to (-E_right,E_left) with independent exponential
rates 1/(2*a). The interval limit is not an assertion of a
point-valued MLE, nor of fixed-centre equality at a contact.
Free-width cases still need a competing width and smoothing-layer
analysis.

### Principal theorem statements (copied from sources)

#### TukeyHeldScaleScore

```lean
theorem jumpLocationScore_moments {l : ℝ} (hl : 2<l) :
    let hL : 0<l
```

```lean
theorem jumpLocationScore_left_joint {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) :
    let g := jumpLocationScore (by linarith : 0<l)
    let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin s n ω+1/l),normalizedScore s g n ω))
      atTop id (fun _ ↦ P) ((expMeasure 1).prod (gaussianReal 0 Var[g;boundedQuantileLaw 0 1 l].toNNReal))
```

```lean
theorem jumpLocationScore_right_joint {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) :
    let g := jumpLocationScore (by linarith : 0<l)
    let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(1/l-sampleMax s n ω),-normalizedScore s g n ω))
      atTop id (fun _ ↦ P) ((expMeasure 1).prod (gaussianReal 0 Var[g;boundedQuantileLaw 0 1 l].toNNReal))
```

```lean
theorem heldScale_smooth_contact_probability {l : ℝ} (hl : 3≤l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) :
    let g := jumpLocationScore (by linarith : 0<l)
    Tendsto (fun n ↦ P {ω | m.estimate n ω ≠
      if 0<normalizedScore s g n ω then sampleMin s n ω+1/l
      else sampleMax s n ω-1/l}) atTop (𝓝 0)
```

```lean
theorem heldScale_smooth_contact_limit {l : ℝ} (hl : 3≤l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P)
      symmetricContactLaw
```

#### TukeySubuniformEdge

```lean
theorem subuniform_edge_law {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Edge.EdgeLaw (law (subuniformParam l)) 1 (1/l) ∧
      Edge.EdgeDensity (law (subuniformParam l)) 1 (1/l) (fun d ↦ density d (subuniformParam l))
```

```lean
theorem foldedEdge_law {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Edge.EdgeLaw ((law (subuniformParam l)).map nearestEdge) 2 (1/l) ∧
      Edge.EdgeDensity ((law (subuniformParam l)).map nearestEdge) 2 (1/l) (foldedEdgeDensity l)
```

```lean
theorem criticalRadius_fit_limit (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) (hm : CriticalRadiusFits s m) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*(m.estimate n ω-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/2))
```

#### TukeyCriticalLocation

```lean
theorem criticalLocation_fit_limit (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) (hm : CriticalLocationFits s m) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*m.estimate n ω)
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/2))
```

```lean
theorem subuniform_critical_two_edge_score
    (s : IIDSample P (law (subuniformParam (1/2)))) :
    TendstoInDistribution (fun n ω ↦
      (Edge.score (law (subuniformParam (1/2))) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0,
       Edge.score (law (subuniformParam (1/2))) 2 (criticalRate n) n (fun i ↦ 2-s.obs i ω) 0))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (gaussianReal 0 1))
```

```lean
theorem subuniformObsScore_edge_ratio {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Tendsto (fun u : ℝ ↦ physical (subuniformParam l) u * subuniformObsScore l u)
      (𝓝[>] 0) (𝓝 (1/l-1))
```

```lean
theorem subuniform_fractional_folded_crossing {l : ℝ} (hl : 1/2<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) (v t : ℝ) :
    Tendsto (fun n ↦ P.real {ω |
      ¬Edge.feasible (Edge.scale 2 (1/l) n) n (fun i ↦ nearestEdge (s.obs i ω)) v ∨
      t<Edge.score ((law (subuniformParam l)).map nearestEdge) (1/l) (Edge.scale 2 (1/l) n)
        n (fun i ↦ nearestEdge (s.obs i ω)) v})
      atTop (𝓝 ((poissonLaw (1/l)).real (poissonThresholdCrossing (1/l) v t)))
```

#### TukeyCriticalPair

```lean
theorem criticalPair_linearization (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : CriticalPairFits s m) :
    TendstoInMeasure P (fun n ω ↦ criticalRate n • m.estimate n ω-pairTruthScore s n ω)
      atTop (fun _ ↦ (0,0))
```

```lean
theorem criticalPair_fit_limit (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : CriticalPairFits s m) :
    TendstoInDistribution (fun n ω ↦ criticalRate n • m.estimate n ω)
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (gaussianReal 0 1))
```

```lean
theorem criticalPair_reported_limit (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : CriticalPairFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n*(pairCenter (m.estimate n ω)-1),
       criticalRate n*(pairRadius (m.estimate n ω)/2-1/2)))
      atTop (fun z : ℝ×ℝ ↦ ((z.2-z.1)/2,(z.1+z.2)/4)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 1))
```

#### BhattHeldUniform

```lean
theorem held_width_centre_uniform_nonattainment {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    ∀ᵐ ω ∂P,∀ n>0,
      let x : Fin n→ℝ := fun i ↦ s.obs i ω
      IsLUB (likelihood x a m '' Ioi 0) ((1/(2*a))^n) ∧
      (∀ σ>0,likelihood x a m σ<(1/(2*a))^n) ∧
      ¬ ∃ σ∈Ioi (0:ℝ),IsMaxOn (likelihood x a m) (Ioi 0) σ
```

```lean
theorem held_width_uniform_nonattainment {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    ∀ᵐ ω ∂P,∀ n>0,
      let x : Fin n→ℝ := fun i ↦ s.obs i ω
      let L := fun p : ℝ×ℝ ↦ likelihood x a p.1 p.2
      let S : Set (ℝ×ℝ) := univ ×ˢ Ioi 0
      IsLUB (L '' S) ((1/(2*a))^n) ∧
        (∀ p∈S,L p<(1/(2*a))^n) ∧ ¬ ∃ p∈S,IsMaxOn L S p
```

```lean
theorem strict_cover_centres_iff {m a : ℝ}
    (s : IIDSample P (uniformLaw (m-a) (m+a))) {n : ℕ} (hn : 0<n)
    (ω : Ω) (c : ℝ) :
    (∀ i : Fin n,|s.obs i ω-c|<a) ↔
      c∈Ioo (sampleMax s n ω-a) (sampleMin s n ω+a)
```

```lean
theorem held_width_uniform_centre_interval_limit {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*a by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*(sampleMax s n ω-a-m),(n:ℝ)*(sampleMin s n ω+a-m)))
      atTop (fun z : ℝ×ℝ ↦ (-z.2,z.1)) (fun _ ↦ P)
      ((expMeasure (1/(2*a))).prod (expMeasure (1/(2*a))))
```

### Seventh-continuation ledger

Indices refer to the original 129-row ledger. All unchanged rows
retain their prior classification. No credit is taken for parallel jobs.

| Rows | Family / regime / point | Disposition |
|---|---|---|
| 102 | tlambda / lambda held / critical | **Closed**, actual joint outward endpoint and reported-coordinate Gaussian limit |
| 105 | tlambda / lambda+mu held / critical | **Closed**, actual critical radius fit |
| 108 | tlambda / lambda+sigma held / critical | **Closed**, actual critical location fit |
| 110 | tlambda / lambda+sigma held / jump | Partial: actual stochastic contact selection and Laplace limit for lambda>=3; remaining shape strata not covered |
| 99,111,114 | tlambda / varying shape / critical | Partial: confinement, joint edge score and held-shape transfer available; nuisance score, tangent localization and mixed-rate equations missing |
| 100,103,106,109,112,115 | tlambda / fractional | Partial: actual edge law, density and leading score, folded raw Poisson crossing; quantitative shifted residual and joint marked Poisson process, shape nuisance where free, rate localization and actual argmax transfer still missing |
| 4,5 | bhatt / held width / uniform | **Nonexistence**, exact likelihood supremum, no finite maximizer; free-centre interval law |
| 3,6 | bhatt / free width / uniform | Open: width/noise competition, uniform PPP layer and localization |
| 15–18 | dblpareto / one-sided Pareto faces | Open: finite-knot versus escape supremum competition and joint Poisson threshold/surviving exponent Gaussian transfer |
| 26 | emg / translated exponential | Open: global profile separation, Gaussian smearing layer and joint rate |
| 53–55 | ht / half-t, half-normal boundary | Open: sample-min threshold by monotonicity, remaining shape profile and half-normal projection; shape nu=1 is a constrained tangent, not ordinary unconstrained Gaussian; nu<1 is outside fitting domain |
| 60–67 | nig / Cauchy, skew-Cauchy, Levy | Open: boundary is not an attainable finite parameter, but strict improvement does not prove nonexistence; local limiting chart and profile competition required |
| 8–13,21–23 | cmb, dunif | Previously closed; unchanged |

The inherited TASK-681 rows 27–35,56,58–59,68–69,117–118 and
TASK-678 two-piece half-family rows were not touched. All other
rows retain their earlier dispositions. The missing fractional
residual bound is specifically stronger than the leading asymptotic
proved here: a uniform shifted score error estimate at the
n^(-1/alpha) scale and control of the centered sum are needed;
a pointwise ratio does not suffice. These are unresolved
mathematical obligations, not established impossibilities or
tool failures. No generic argmax theorem can by itself supply the
missing family-specific stochastic convergence/localization.

Original-universe accounting: **52 closed, 5 nonexistence,
3 incompatible, 30 partial, 39 open** (129 total).

### Verification

Serial direct checks, all status 0:

| Module | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| TukeyHeldScaleScore | 4.30 | 2204848 |
| TukeySubuniformEdge | 11.12 | 2446696 |
| TukeyCriticalLocation | 5.94 | 2406796 |
| TukeyCriticalPair | 10.61 | 2401388 |
| BhattHeldUniform | 2.74 | 2095692 |

Final integrated command:

```sh
timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Passed:** 10724 jobs, status 0, 9.70 s wall, 1740264 KiB peak RSS
(incremental final build including all five new imports).
The preceding integrated build with the four Tukey modules also
passed, 10718 jobs, 21.38 s wall, 2031828 KiB peak RSS.
The umbrella was restored; git diff --exit-code on it passed.
All five modules are below 1500 lines and contain no proof escapes.
No Mathlib rebuild, cache update, board edit, coverage edit or
commit was performed.

## Eighth continuation (2026-12-05)

### Tukey lambda: fractional radius, location, shape and contact selection

Thirteen new modules in this continuation (including the three other
families below). The fixed-endpoint convention is support (0,2), centre
1 and reported scale sigma=lambda. Put alpha=1/lambda. The seventh
continuation's exact bounded-truth confinement, density and edge laws
remain the global starting point. No replacement escape hypothesis
has been introduced.

For 1/2<lambda<1 the physical observation log-score is
S(x)=(alpha-1)/x+R(x). The two quantitative residual limits proved in
`TukeyFractionalResidual` are
x^(2-alpha)R(x) -> (alpha-1)(lambda-2), and
x^(3-alpha)R'(x) -> (alpha-1)(lambda-2)(alpha-2).
The proof uses the quantile expansions and implicit inversion; it also
proves global strict antitonicity of the physical score. These are
stronger than leading pole equivalence. `TukeyFractionalCenter` proves
negligibility of centered weaker poles by truncating the first moment
near the edge and the second moment away from it; square integrability
of the untruncated remainder is not required.
`TukeyFractionalShift` controls the moving feasible radius remainder
using the derivative bound, near-contact probability and truncated
power sums.

For held lambda and centre (row 106), fold the two edges to the nearest
endpoint. The folded law has coefficient 2 and exponent alpha. The
radius score is strictly decreasing in the radius after the positive
score rescaling. Its actual root has the exact feasible crossing
property, so global optimization reduces to this scalar crossing without
a compact/window argmax hypothesis. The weak residual error and the
proved one-edge Poisson crossing theorem transfer directly. The radius
rate is (2n)^lambda in normalized coordinates; for reported sigma the
radius error is multiplied by lambda (and by the original halfwidth
under affine unnormalization). This is a genuine global-fit limit,
not a limit of a proposed local surrogate. The limiting law is the
fractional Poisson root, not a Gaussian information inverse.

For held scale and shape (row 109), the actual location fit is a root
of a strictly antitone score on the exact feasible interval. Its
n^lambda error is tight by the reflected minimum Weibull bounds.
`TukeyFractionalMarked` proves the joint finite-cell Poisson
probabilities of the marked left and right edge populations, with
coefficient 1 per side. The joint compensated *score* convergence,
as opposed to finite-cell counts, requires truncation at infinity and
near contact together with the actual shifted location residual.
This is not yet a root law for row 109 or joint endpoints row 103.

For a varying shape, `TukeyFixedEndpointShape` proves the actual
implicit fixed-endpoint derivative, with quantile level u, D =
u^(lambda-1)+(1-u)^(lambda-1), B=dD/du, V =
u^lambda log u-(1-u)^lambda log(1-u). The score is
-1/lambda-(partial_lambda D)/D+B V/(lambda D^2).
The log envelope is square-integrable under the exact uniform quantile
law; a flux calculation proves zero mean and finite strictly positive
information I_shape. There is a genuine root-n score CLT.
`TukeyCriticalShapeJoint` proves the joint three-coordinate critical
score CLT: the two sqrt(n log n) edge sums and the root-n shape sum
are independent in the Gaussian limit. Cross moments are integrable.
This does not assert estimator rates for varying shape: a uniform
mixed-rate likelihood expansion and localization are still missing.
In particular sigma held imposes sigma=lambda * halfwidth, so a
root-n independent shape nuisance cannot simply be appended to the
faster endpoint limit; the tangent constraint must be enforced.
With mu held the two endpoint shifts must coincide.

For row 110 the previously proved Laplace selection for lambda>=3
now holds for **every lambda>2**. `TukeyJumpVariation` avoids a
bounded derivative assumption at the edge: the physical location
score increments are dominated by a bounded monotone variation
function, whose expected increments are O(delta) by the density cap.
At a window R/n the score difference divided by sqrt(n) therefore
vanishes in measure uniformly. The actual finite fit selects the
contact by the score sign, which is asymptotically independent of
endpoint extremes. The reported location has n-rate Laplace limit
with physical scale sigma. The remaining branch 1<lambda<2 has
actual endpoint-contact selection by convexity but not the contact
height comparison; the score variance transition at lambda=3/2
prevents using the same CLT without further work. Uniform aliases
remain excluded.

The Rateup compact/window argmax theorems and global MLE routes were
examined. The scalar radius crossing theorem is a more direct route
and needs no assumed functional convergence. In the remaining
multi-coordinate cases the generic argmax machinery does not supply
the missing family-specific compensated marked score convergence,
uniform varying-shape expansion, or rate localization. The proved
rare-box multinomial/Poisson theorem was reused; the vendored
high-intensity Poisson process CLT is not itself the required
low-intensity marked edge crossing theorem.

### Bhattacharjee uniform face

`BhattFreeUniformFace` uses the existence-library uniform escape
as smoothing tends to zero through strictly covering intervals.
Every positive smoothing width has strict density cap 1/(2a).
The supremum of the moving-width uniform face competes with every
finite trial, hence every attained finite global fit has width
strictly smaller than the minimum empirical covering radius. This
also holds with centre held. The face benchmark has n-rate centre
and radius errors ((E_L-E_R)/2,-(E_L+E_R)/2), with independent
exponentials of rate 1/(2a); with centre fixed the face radius error
is -min(E_L,E_R). Those are face statistics, not the finite-fit law.
The missing step is the Gaussian-smoothing boundary layer and the
finite/face competition and localization, including a lower width
bound. Rows 3 and 6 advance to partial; held-width nonexistence
rows 4 and 5 remain settled.

### Double Pareto

`DoubleParetoBoundaryContrast` reuses the exact existence profile
in log data, translated to truth threshold zero. For local threshold
v/n and leaking left rate nA, held surviving right rate b, the left
mean deviation is T_n/n^2 where T_n=sum_i(v-n y_i)_+; the right
deviation is mean-v/n+T_n/n^2. The actual normalized log likelihood
contrast (multiplied by n) tends to b v-A T-b/A for T_n -> T.
For T>0 the best A is sqrt(b/T), giving b v-2 sqrt(bT).
For both rates free the exact profile contrast tends to
v/M-2 sqrt(T/M), where M is limiting mean log excess, and the
leaking rate/n tends to 1/sqrt(TM), surviving rate to 1/M.
The exact T=0 face is an unattained escape in the rate coordinate.
Reflection exchanges the two tails exactly, both likelihood and
profile, covering the power member as well. These deterministic
sequential transfers do not establish stochastic process convergence,
global threshold localization or selection against the face; the
surviving-exponent root-n joint law is missing. Rows 15–18 advance
to partial. On original positive observations the local log-threshold
coordinate must be exponentiated (derivative equal to true threshold).

### Half-t

`HalfTMovingEndpoint` transfers the existence-library strict
endpoint improvement to any actual attained global fit with an
arbitrary positive nuisance domain D, including both all-free and
held-scale domains. The threshold is exactly the sample minimum,
not an assumed oracle. Its n-rate exponential limit holds both
under finite half-t truth (density at endpoint
2 Gamma((nu+1)/2)/(Gamma(nu/2) sqrt(nu*pi) sigma)) and half-normal
truth (density at endpoint sqrt(2/pi)/sigma). No nuisance estimator
consistency or existence is asserted. Rows 53–55 advance to partial:
the shape/scale profile separation, shape constrained tangent at
nu=1 (nu<1 outside the all-free fitting domain), and half-normal
boundary projection and joint nuisance limit remain. A threshold
marginal cannot close a joint estimator row.

### Other targets

Dunif and CMB groups already closed in earlier continuations.
Translated exponential EMG (26) still lacks uniform shrinking
Gaussian convolution contrast and global profile separation,
including threshold and smoothing scale selection. NIG rows 60–67
still lack a localized boundary chart and actual finite/face profile
competition; strict improvement along an escape is not a proof
of global nonattainment. Neither group is claimed closed.

### Principal checked declarations (verbatim statements)

**TukeyFractionalResidual**

```lean
theorem fractionalLeftResidual_limit {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Tendsto (fun x : ℝ ↦ x^(2-1/l)*fractionalLeftResidual l x)
      (𝓝[>] 0) (𝓝 ((1/l-1)*(l-2)))
```

```lean
theorem fractionalLeftResidualD_limit {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Tendsto (fun x : ℝ ↦ x^(3-1/l)*fractionalLeftResidualD l hl x)
      (𝓝[>] 0) (𝓝 ((1/l-1)*(l-2)*(1/l-2)))
```

**TukeyFractionalCenter**

```lean
theorem centered_weaker_pole (he : EdgeLaw ν c α) {p : ℝ→ℝ} (hd : EdgeDensity ν c α p)
    (ha : 1<α) (ha2 : α<2) {κ C : ℝ} (hk : 0<κ) (hk1 : κ≤1) (hC : 0≤C)
    (hsupp : ∀ᵐ d ∂ν,d∈Ioc (0:ℝ) 1)
    {f : ℝ→ℝ} (hf : Measurable f)
    (hb : ∀ᵐ d ∂ν,|f d|≤C*d^(κ-1)) (s : IIDSample P ν) :
    TendstoInMeasure P (fun n ω ↦ (∑ i∈Finset.range n,(f (s.obs i ω)-∫ d,f d ∂ν))/scale c α n)
      atTop (fun _ ↦ 0)
```

**TukeyFractionalShift**

```lean
theorem weaker_pole_radius_shift (he : EdgeLaw ν c α) {p : ℝ→ℝ} (hp : EdgeDensity ν c α p)
    (ha : 1<α) (ha2 : α<2) {κ C : ℝ} (hk : 0<κ) (hk1 : κ≤1) (hC : 0≤C)
    (hsupp : ∀ᵐ d ∂ν,d∈Ioc (0:ℝ) 1)
    {f : ℝ→ℝ} (hf : ∀ d∈Ioc (0:ℝ) 1,DifferentiableAt ℝ f d)
    (hb : ∀ d∈Ioc (0:ℝ) 1, |deriv f d|≤C*d^(κ-2)) (s : IIDSample P ν)
    (v ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P.real {ω | Edge.feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∧
      ε≤ |(∑ i∈Finset.range n,(f ((s.obs i ω+v/scale c α n)/(1+v/scale c α n))-f (s.obs i ω)))/scale c α n|})
      atTop (𝓝 0)
```

**TukeyFractionalRadiusTransfer**

```lean
theorem fractionalRadius_fit_limit {l : ℝ} (hl : 1/2<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) (hm : FractionalRadiusFits s m) :
    let := poissonLaw_probability (1/l)
    TendstoInDistribution (fun n ω ↦ fractionalRadiusRate l n*(m.estimate n ω-1))
      atTop (poissonRoot (1/l)) (fun _ ↦ P) (poissonLaw (1/l))
```

**TukeyFractionalMarked**

```lean
theorem subuniform_marked_box_counts {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) {J : Type*} [Fintype J]
    (a b : J→ℝ) (ha : ∀ j,0≤a j) (hab : ∀ j,a j≤b j)
    (hdis : Pairwise (fun j k ↦ Disjoint (Ioc (a j) (b j)) (Ioc (a k) (b k))))
    (k : Bool×J→ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j : Bool×J,
      ((Finset.range n).filter (fun i ↦ s.obs i ω∈tukeyMarkedBox l a b n j)).card=k j})
      atTop (𝓝 (∏ j : Bool×J,(poissonMeasure (b j.2^(1/l)-a j.2^(1/l)).toNNReal).real {k j}))
```

**TukeyFractionalLocation**

```lean
theorem fractionalLocation_root_crossing {l : ℝ} (hl : 0<l) (h1 : l<1) (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) (hm : FractionalLocationFits s m) {n : ℕ} (hn : 0<n) (t : ℝ) :
    ∀ᵐ ω ∂P, t<m.estimate n ω ↔
      (∃ i : Fin n,2+t≤s.obs i ω) ∨
      ((∀ i : Fin n,s.obs i ω∈Ioo t (2+t)) ∧ 0<∑ i : Fin n,fractionalLocScore l hl (s.obs i ω-t))
```

```lean
theorem fractionalLocation_tight {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) (m : EstimatorSequence Ω ℝ)
    (hm : FractionalLocationFits s m) :
    BoundedInProbability P (fun n ω ↦ Edge.scale 1 (1/l) n*m.estimate n ω)
```

**TukeyFixedEndpointShape**

```lean
theorem subuniformFixedEndpoint_score {l u : ℝ} (hl : 0<l) (h1 : l<1) (hu : u∈Ioo 0 1) :
    HasDerivAt (fun t ↦ log (density (physical (subuniformParam l) u) (subuniformParam t)))
      (fixedEndpointShapeScore l u) l
```

```lean
theorem physicalFixedEndpointShapeScore_clt {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) :
    let g := physicalFixedEndpointShapeScore l hl
    TendstoInDistribution (normalizedScore s g) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[g;law (subuniformParam l)].toNNReal)
```

**TukeyCriticalShapeJoint**

```lean
theorem subuniform_critical_shape_joint
    (s : IIDSample P ν) :
    TendstoInDistribution (fun n ω ↦
      (Edge.score ν 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0,
       Edge.score ν 2 (criticalRate n) n (fun i ↦ 2-s.obs i ω) 0,
       normalizedScore s g n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod
        ((gaussianReal 0 1).prod (gaussianReal 0 Var[g;ν].toNNReal)))
```

**TukeyJumpVariation**

```lean
theorem heldScale_bv_contact_limit {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P)
      symmetricContactLaw
```

**BhattFreeUniformFace**

```lean
theorem uniform_free_face_limit {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*a by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(uniformFaceCentre s n ω-m),
      (n:ℝ)*(uniformFaceWidth s n ω-a))) atTop (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,-(z.1+z.2)/2))
      (fun _ ↦ P) ((expMeasure (1/(2*a))).prod (expMeasure (1/(2*a))))
```

```lean
theorem uniform_held_centre_face_limit {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*a by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*(uniformHeldCentreFaceWidth s n ω-a))
      atTop (fun z : ℝ×ℝ ↦ -min z.1 z.2) (fun _ ↦ P)
      ((expMeasure (1/(2*a))).prod (expMeasure (1/(2*a))))
```

```lean
theorem uniform_free_finite_width_bound {m a : ℝ} (s : IIDSample P (uniformLaw (m-a) (m+a)))
    {n : ℕ} (hn : 2≤n) :
    ∀ᵐ ω ∂P,∀ (q : Param), q∈fitDomain →
      IsMaxOn (fun p : Param ↦ likelihood (fun i : Fin n ↦ s.obs i ω) p.1 p.2.1 p.2.2)
        fitDomain q → q.1<uniformFaceWidth s n ω
```

```lean
theorem uniform_held_centre_finite_width_bound {m a : ℝ} (s : IIDSample P (uniformLaw (m-a) (m+a)))
    {n : ℕ} (hn : 2≤n) :
    ∀ᵐ ω ∂P,∀ (q : ℝ×ℝ), 0≤q.1 → 0<q.2 →
      IsMaxOn (fun p : ℝ×ℝ ↦ likelihood (fun i : Fin n ↦ s.obs i ω) p.1 m p.2)
        (Ici 0×ˢIoi 0) q → q.1<uniformHeldCentreFaceWidth s n ω
```

**DoubleParetoBoundaryContrast**

```lean
theorem heldRight_local_contrast_exact {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    {A b : ℝ} (hA : 0<A) (hb : 0<b) (v : ℝ) :
    (n:ℝ)*(logLik x (v/n) ((n:ℝ)*A) b-(log b-b*mean x)) =
      b*v-A*edgeSum x v-b*edgeSum x v/n-(n:ℝ)*log (1+b/((n:ℝ)*A))
```

```lean
theorem heldRight_local_contrast_limit {X : (n:ℕ)→Fin n→ℝ} {v A b T : ℝ}
    (hA : 0<A) (hb : 0<b)
    (hT : Tendsto (fun n ↦ edgeSum (X n) v) atTop (𝓝 T)) :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(logLik (X n) (v/n) ((n:ℝ)*A) b-(log b-b*mean (X n))))
      atTop (𝓝 (b*v-A*T-b/A))
```

```lean
theorem allFree_local_profile_limit {X : (n:ℕ)→Fin n→ℝ} {v T M : ℝ}
    (hM : 0<M) (hT : Tendsto (fun n ↦ edgeSum (X n) v) atTop (𝓝 T))
    (hMean : Tendsto (fun n ↦ mean (X n)) atTop (𝓝 M)) :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(profile (X n) (v/n)-height 0 (mean (X n))))
      atTop (𝓝 (v/M-2*sqrt T/sqrt M))
```

```lean
theorem allFree_local_rates_limit {X : (n:ℕ)→Fin n→ℝ} {v T M : ℝ}
    (hM : 0<M) (hT0 : 0<T) (hT : Tendsto (fun n ↦ edgeSum (X n) v) atTop (𝓝 T))
    (hMean : Tendsto (fun n ↦ mean (X n)) atTop (𝓝 M)) :
    Tendsto (fun (n : ℕ) ↦ leftRate (left (X n) (v/n)) (right (X n) (v/n))/n) atTop
      (𝓝 ((sqrt T*sqrt M)⁻¹)) ∧
    Tendsto (fun (n : ℕ) ↦ rightRate (left (X n) (v/n)) (right (X n) (v/n))) atTop (𝓝 M⁻¹)
```

```lean
theorem reflected_logLik {n : ℕ} (x : Fin n→ℝ) (c a b : ℝ) :
    logLik (fun i ↦ -x i) (-c) b a = logLik x c a b
```

```lean
theorem reflected_profile {n : ℕ} (x : Fin n→ℝ) (c : ℝ) :
    profile (fun i ↦ -x i) (-c)=profile x c
```

**HalfTMovingEndpoint**

```lean
theorem finite_fit_endpoint {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {D : Set (ℝ×ℝ)} (hD : ∀ q ∈ D, 0<q.1 ∧ 0<q.2)
    {p : ℝ×ℝ×ℝ} (hp : p.2∈D) (hf : ∀ i,p.1≤x i)
    (hm : IsMaxOn (fun q : ℝ×ℝ×ℝ ↦ UnivariateML.SkewLSHalfT.logLik x q.1 q.2.1 q.2.2)
      {q | q.2∈D ∧ ∀ i,q.1≤x i} p) :
    p.1=UnivariateML.Endpoint.sampleMin hn x
```

```lean
theorem ht_fit_endpoint_limit {μ σ ν : ℝ} (hσ : 0<σ) (hν : 0<ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (m : EstimatorSequence Ω (ℝ×ℝ×ℝ)) {D : Set (ℝ×ℝ)}
    (hD : ∀ q∈D,0<q.1 ∧ 0<q.2) (hm : GlobalFits s m D) :
    let f := 2 * Real.Gamma ((ν+1)/2) / (Real.Gamma (ν/2) * Real.sqrt (ν*Real.pi) * σ)
    let := isProbabilityMeasure_expMeasure (show 0<f by dsimp [f]; positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*((m.estimate n ω).1-μ))
      atTop id (fun _ ↦ P) (expMeasure f)
```

```lean
theorem hnorm_fit_endpoint_limit {μ σ : ℝ} (hσ : 0<σ)
    (s : IIDSample P (jumpLaw μ (hnormDensity μ σ)))
    (m : EstimatorSequence Ω (ℝ×ℝ×ℝ)) {D : Set (ℝ×ℝ)}
    (hD : ∀ q∈D,0<q.1 ∧ 0<q.2) (hm : GlobalFits s m D) :
    let := isProbabilityMeasure_expMeasure (show 0<Real.sqrt (2 / Real.pi) / σ by positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*((m.estimate n ω).1-μ))
      atTop id (fun _ ↦ P) (expMeasure (Real.sqrt (2 / Real.pi) / σ))
```

### Eighth-continuation ledger

Indices refer to the original 129-row ledger; classifications not
listed here remain unchanged. No credit for parallel jobs.

| Rows | Family / regime / point | Disposition |
|---|---|---|
| 106 | tlambda / lambda+mu held / fractional | **Closed**: actual global folded radius Poisson root limit |
| 109 | tlambda / lambda+sigma held / fractional | Partial: exact actual location root and tightness, joint marked score crossing missing |
| 103 | tlambda / lambda held / fractional | Partial: actual quantitative physical residual and marked finite-cell limit; joint compensated crossing and endpoint estimator selection missing |
| 100,112,115 | tlambda / varying shape / fractional | Partial: actual shape score and edge residual, missing constrained mixed-rate process and estimator transfer |
| 99,111,114 | tlambda / varying shape / critical | Partial: joint actual three-coordinate truth score CLT, missing uniform mixed-rate expansion and tangent-constrained localization and selection |
| 110 | tlambda / lambda+sigma held / jump | Partial: actual Laplace contact limit extended to all lambda>2; 1<lambda<2 not finished |
| 3,6 | bhatt / free width / uniform | Open -> partial: face benchmark law and strict actual finite-fit upper width bound, finite smoothing/face competition open |
| 4,5 | bhatt / held width / uniform | Corrected nonexistence, unchanged |
| 15–18 | dblpareto / Pareto and power faces | Open -> partial: actual local contrast, profile, leaking/surviving conditional rate transfer, exact reflection; stochastic process and global selection still open |
| 53–55 | ht / all free and sigma held / half-t, half-normal | Open -> partial: actual finite global fit threshold identification and marginal endpoint limit, nuisance joint limit and existence open |
| 26 | emg / translated exponential | Open |
| 60–67 | nig / Cauchy, skew-Cauchy, Levy | Open |
| 8–13,21–23 | cmb, dunif | Previously closed |

TASK-681 rows 27–35,56,58–59,68–69,117–118 and TASK-678
two-piece half-family targets were left untouched. Original-universe
accounting: **53 closed, 5 nonexistence, 3 incompatible, 38 partial,
30 open** (129 total). This is a checkpoint, not completion of the
remaining mathematical obligations. No tool or environment failure
establishes impossibility of these open proofs.

### Verification

Serial direct Lean checks, all status zero:

| Module | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| TukeyFractionalResidual | 5.83 | 2390604 |
| TukeyFractionalCenter | 4.55 | 2224544 |
| TukeyFractionalShift | 5.54 | 2227908 |
| TukeyFractionalRadius | 5.41 | 2249192 |
| TukeyFractionalRadiusTransfer | 8.39 | 2336208 |
| TukeyFractionalMarked | 3.10 | 2197904 |
| TukeyFractionalLocation | 3.57 | 2234220 |
| TukeyFixedEndpointShape | 5.57 | 2304000 |
| TukeyCriticalShapeJoint | 7.06 | 2269352 |
| TukeyJumpVariation | 5.67 | 2302036 |
| BhattFreeUniformFace | 5.13 | 2114584 |
| DoubleParetoBoundaryContrast | 5.85 | 2084004 |
| HalfTMovingEndpoint | 2.62 | 2076320 |

Final integrated check (only the thirteen new imports temporarily appended):

```sh
timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Passed**: 11262 jobs, status 0, 233.02 s wall,
1997740 KiB peak RSS. The umbrella was restored and
`git diff --exit-code dev/lean/Asymptotics.lean` passed.
All thirteen modules are under 1500 lines and contain no proof escapes.
No Mathlib rebuild, cache update, coverage edit, board edit or commit
was performed. The remaining obligations named in the ledger are
unproved, not assumed as auxiliary hypotheses of the closed row.

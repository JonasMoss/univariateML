# TASK-681 — power/Pareto boundary layers of the GB2 clan

2026-12-05 · `codex/asymp-layer` · working-copy report (no commit)

## Scope and interpretation

**Current accounting: three closure-limit rows proved in Lean, two held physical rates with Gaussian bulk limit, four conditional all-free rates with Gaussian bulk limit and formal chart transfers, seven rows still open.** No full smooth-width argmax theorem is claimed for the rate-only rows.

The target is the sixteen rows from TASK-675's continuation ledger:
27–35, 56, 58–59, 68–69, 117–118. All are evaluated against the
actual closure truth, not against a finite interior parameter approaching it
after the sample-size limit. A finite-data escape trace is not by itself an
estimator limit. In particular, an estimator of the *sharp* face alone
is not an estimator of the *full smooth family* unless its global
supremacy has been established.

The log observation is the natural coordinate for the power and Pareto
faces: under the power truth with physical endpoint $s$ and exponent
$a>0$, $d=\log(s/x)\sim\mathrm{Exp}(a)$; under the Pareto truth use
$d=\log(x/s)$. The physical jump density is $a/s$. Thus the relevant
rare window is $d=O(1/n)$ for **every** positive exponent, not
$n^{-1/a}$. The latter scaling applies to a *vanishing/diverging
edge density* whose CDF is proportional to distance to the power $a$;
it does not describe these jump edges.

All one-sided power/Pareto charts use effective rate $A$, positive
width $w=1/b$ (where $b$ is the diverging power), and a log endpoint.
For an upper endpoint, write $y=\log x$, truth endpoint $m$,
candidate $v=m-t/n$, $w=\lambda/n$. Then the layer argument is
$z=(t-nd)/\lambda$. The lower endpoint uses reflection. Relative to
the truth, the common bulk part of the log likelihood is
$$
n\log(A/a)-(A-a)\sum_i d_i+A t .
$$
The effective rate information is $a^{-2}$, and in the exact sharp
submodel its estimator has asymptotic variance $a^2$.
There is no ordinary nonsingular Fisher information in the width or
in the moving endpoint at these jump truths. The predicted joint
experiment adds the layer criterion to the ordinary Gaussian nuisance
experiment. The statements about a full-family maximizing width in the
sections below are **predictions**, not certified estimator limits.

## Shared machinery

The sources are new modules under `dev/lean/Asymptotics/Families/`.
The work uses the existing normalized log-observation laws and the
existence-library formulas, in particular
`ShapeFacesExpWeibull`, `GBTGB2`, `ShapeFacesInverseBurr`,
`GenGammaTwoPoint`, `AllFreeGenGamma`, `TransformedGamma`,
`GBTTrGamma`, `GBTInvTrGamma`, `ShapeFacesPGW`, and `AllFreePGW`.

The existing `Threshold.ParetoPower` exact sharp jump limits and
`BurrParetoEdge` are the base for the log-distance experiment.
`Edge.General.box_counts` gives the joint finite disjoint-window
count probabilities from an `EdgeLaw`; `Edge.General.window_mixed`
can mix a window statistic with an ordinary square-integrable score
once its marginal limit is established. The new `PowerLayerExperiment`
works directly with exponentially distributed log distances, and extends the intensity calculation to a bounded density continuous at the jump:

* the edge exponent is one;
* the softplus or exponential-kernel far tail has an exponentially
  decreasing mean envelope, uniform over bounded widths and endpoint
  positions;
* the rescaled single-observation integral has the limiting intensity
  $a\,dz$;
* the Laplace functional of nonnegative integrable layer tests is
  $\exp\{-a\int_0^\infty(1-e^{-g(z)})\,dz\}$. A positive linear
  combination of tests gives a mixed finite-dimensional transform;
* the conditional-Weibull distance law is normalized with its actual density, and the same Laplace functional is proved with intensity equal to its endpoint density.

For the held physical gamma scale, PowerLayerWidthBounds proves an explicit geometric-grid bound. With $d_i$ exponential, the soft count $\sum_i e^{-d_i/w}$ has mean $naw/(1+aw)$ and variance at most $naw$. For $M/n\le w$ and $aw\le1/20$, the probability that any such count is smaller than $(5/6)naw$ is at most $8400/(aM)$. This is a uniform probability bound and is used below to prove a rate for global fits.

The Laplace functional is a finite-dimensional experiment result, not by itself a theorem about
stochastic equicontinuity, compact localization or maximizers. Tail
truncation of a particular kernel on a compact set does not give a
uniform escape bound for arbitrarily large widths or unbounded
opposite beta shapes.

The existing confinement and local-comparison results were
examined: `Confine/Basic`, `Confine/Blocks`, `Wald/Consistency`,
`Wald/BlocksEnvelope`, `Local/MovingSupport`,
`FrechetMajorantComparison`, `MovingSupportSlack`,
`LocalRootExtended`, `Chaining/Local`, and
`ExpFamily/DataTransform`. Their positive-margin, relative-quadratic
or compact-local hypotheses cannot be assumed at the new truth. The compact root-ratio route was discharged for held generalized gamma and for held transformed/inverse transformed gamma rather than assumed.
In particular the existing regular-family confinement theorems take
a finite truth, and the contact window has order-one probability on
the $n$-scale. Dropping all contact observations as in a clearance
argument would change the likelihood by order one. The existing
extended-real route is suitable for the hard limit at width zero
but does not identify the optimum of the positive-width experiment. The actual held-width comparison uses an explicit stochastic geometric-grid bound rather than an unproved stochastic compactness hypothesis.

## 27–28: exponentiated Weibull

Put $b=\mathrm{shape}$, $c=\mathrm{exponent}$, $A=bc$.
For $u=e^{b\log(x/s)}$, set
$E(u)=\log(1-e^{-u})-\log u$.
The new theorem `ExpWeibullLayer.error_bounds` proves
$-u\le E(u)<0$. The exact density is the exponential bulk plus
the contact residual
$$
-u+(c-1)E(u).
$$
It is strictly negative even for observations that lie above the
proposed endpoint. The sign follows *without* assuming $c<1$;
this matters when excluding the other shape-product paths.

**Row 28 (scale held): closed in the sharp closure sense.**
Every observation is strictly below the endpoint a.s. The full
finite-family supremum is exactly the power-family maximum,
never attained by a finite shape pair. For
$D=\sum_i\log(s/x_i)$, the unique maximizing face exponent is
$\widehat A=n/D$. The path $b\to\infty,c=\widehat A/b$
approaches that supremum at the fixed scale. The finite-sample
gap also bounds the effective exponent discrepancy through
$n(\widehat A^{-1}bc-1-\log(\widehat A^{-1}bc))$.
The reported face estimate has
$\sqrt n(\widehat A-a)\Rightarrow N(0,a^2)$.
The original two separate shape parameters do not have finite MLEs
at this held-scale truth; it would be incorrect to assign them a
nontrivial layer argmax distribution.

**Row 27 (all free): open.** The strict bulk comparison controls
the region with endpoint no lower than the sample maximum. It
does not exclude a candidate endpoint beneath the contact
observation, because the bulk comparison is then not a feasible
sharp power likelihood. On the $n$-chart the leading contact
loss for $c\to0$ is $u+E(u)$, not just a hard rejection.
The contact residual is bounded by a multiple of $e^z$ on
bounded $c$-ranges; the existing power-face path from
`ShapeFacesExpWeibull.power_face_path` supplies the sharp comparison.
The remaining steps are uniform exclusion of the inverse-Weibull,
small-shape, concentration, and competing scale paths at a power
truth, control of *inward* endpoint excursions and large $nw$,
uniform convergence including $w=0$, and selection of a global
layer maximizer. The finite-interior `ExpWeibullConsistency`
and `ExpWeibullStripConfine` cannot be applied with the power member
as their truth.

## 29–31: GB2

For $b=1/w$, beta shapes $p,q$, and log scale $v$, the log
density is
$$
\log b-\log B(p,q)+p b(y-v)-(p+q)\log(1+e^{b(y-v)}).
$$
The new `GB2LayerCommon` identities use this actual density
(`GB2LogLaw.logDensity`) and the existing
`GB2DoubleParetoEnvelope.normalizer_identity`.

Rows 29 (Pareto) and 30 (power) are reflected versions. In the
power chart $p=Aw$; the extra normalization is
$$
C(p,q)=\log\Gamma(p+q)-\log\Gamma(1+p)-\log\Gamma(q).
$$
For a fixed $q>0$, its first derivative in $p$ at zero is
$\psi(q)+\gamma$; GB2LayerCommon.oneSided_correction_deriv proves the equivalent Gamma-derivative formula. The predicted edge objective at fixed $q$
is therefore
$$
A t+A\lambda(\psi(q)+\gamma)
    -q\sum_j\log(1+e^{(t-Z_j)/\lambda})
$$
where $Z_j$ are intensity-$a$ Poisson distances, and the sharp
endpoint is included as a closure value. This is not a fixed
$q$ estimation problem: $q$ is not identified by the power
truth and cannot be assigned a regular Gaussian nuisance
limit. The shape-$q=1$ slice is the inverse-Burr kernel.
For the Pareto chart exchange $p,q$ and reflect $y-v$.
An opposing shape going to infinity can produce a gamma-like
layer after a log-location displacement; an opposing shape
going to zero approaches the double-small-beta-shape collar.
Neither is excluded by a compact-positive-opposing-shape
limit. In addition to the common argmax problem, the all-free
rows need uniform control of these two collars and the other
full-support escapes (gamma/inverse-gamma, lognormal,
concentration). `GB2PowerConfine` and
`GB2DoubleParetoEnvelope` supply comparisons at interior
truths, not these positive-margin exclusions at a boundary truth.
Both rows remain open.

**Row 31 (double Pareto): correction to the endpoint prediction.**
There is *no support change*. Log data have an asymmetric Laplace
density, with rates $P=bp,Q=bq$ and kink $v$, positive on both
sides. The exact smoothing correction is
$$
\log\Gamma(1+Pw+Qw)-\log\Gamma(1+Pw)-\log\Gamma(1+Qw)
 -(P+Q)w\log(1+e^{-|y-v|/w}).
$$
The first-order normalization derivative vanishes. Away from the
kink the pointwise width score is zero; no ordinary Fisher
information in width is available. The natural candidate scale is
$w\asymp n^{-1/3}$, not $n^{-1}$: the correction has leading
term $(\pi^2/6)PQw^2$, matched by the expected smoothing loss
since the kink density is (PQ/(P+Q)) and
$\int_\mathbb R\log(1+e^{-|z|})dz=\pi^2/6$.
The centered stochastic loss has variance of order $nw^3$
and the expected log-density loss is of order $nw^3$.
This order calculation is a mathematical prediction for
the local experiment, not a proved estimator rate. The
finite-dimensional Gaussian process with cubic drift,
uniform localization, and argmax remain to be established.
The nuisance rates and log kink are regular in the sharp
asymmetric-Laplace submodel. Its information in $(P,Q,v)$ is
$$
\begin{pmatrix}
P^{-2}-(P+Q)^{-2}&-(P+Q)^{-2}&Q/(P+Q)\\
-(P+Q)^{-2}&Q^{-2}-(P+Q)^{-2}&-P/(P+Q)\\
Q/(P+Q)&-P/(P+Q)&PQ
\end{pmatrix}.
$$
The existing `DoubleParetoJointLimit` treats the *sharp* fits.
Transfer of its nuisance limit to the smoothed full GB2 fit
requires a separate argument. Row 31 remains open.

## 32–35: generalized gamma

Use $k=Q^{-2}$, $A=(\sigma|Q|)^{-1}$,
$\varepsilon=\mathrm{sign}(Q)$.
For the logged observation the actual density in
`GenGammaTwoPoint.logDensity` has the exact split
$$
\log A + A\varepsilon(y-\mu)
 +k\log k-\log\Gamma(1+k)
 -k\exp\{A\varepsilon(y-\mu)/k\}.
$$
The physical soft endpoint on the signed log axis is
$v=\varepsilon\mu-(k/A)\log k$. After this shift the kernel is
exactly that of transformed gamma with width $k/A$.
This correction is important: if $w=k/A=\lambda/n$, the
reported `mu` does **not** simply have an $n$-rate centered at
the sharp log endpoint for a nonzero limiting width; the shift
$w\log k$ has a $\log n/n$ term. The surviving rate is $A$;
in reported parameters $Q=\varepsilon k^{-1/2}$ and
$\sigma=\sqrt{k}/A$; continuous mapping from the extended chart
must handle any atom at width zero.

Rows 32–33 (all free): the signed endpoint can be profiled
exactly, including in the layer. For any reference $M$, with
$b=A/k$ and $R=\sum_i\exp[b(\varepsilon y_i-M)]$,
the maximizer over the log endpoint on the signed axis is
$$
v_*=M+b^{-1}\log(R/(nk)).
$$
Its log-likelihood increment over the corresponding sharp bulk
at $M$ is
$ -n\log\Gamma(1+k)-nk\log(R/(nk))-nk$.
The proof is the elementary inequality $1+u\le e^u$, not a
heuristic profile comparison. This leaves a random layer
sum in the remaining one-dimensional width optimization;
replacing that sum by just the sample extreme is not justified.
The competing finite parameters, normal limit, opposite sign,
and large-shape/scale escapes must be excluded at the face
truth. `GenGammaBlockWald` and `GenGammaEnvelope` work at
finite truth; the held/free endpoint comparison above is new.
The local route and candidate nuisance variance are the same
as transformed gamma after an exact change of coordinates;
the joint limit remains open; see the additional all-free gamma rates below.

Rows 34–35 (mu held): **closed in the sharp closure sense**, and
not the same as holding the transformed gamma physical endpoint.
The term $k\log k$ cannot be removed.
GammaPowerLayer.held_normalizer_negative proves
$k\log k-\log\Gamma(1+k)<0$ in a deterministic deleted
neighborhood of zero. Consequently every strictly positive width
in this collar loses to its own sharp bulk, uniformly in $A$,
the observed value, and both signs. The limit paths in
AllFreeGenGamma.held_location_face_path approach the sharp bulk.

The global comparison was completed in
GenGammaHeldLayerSeparation and GenGammaHeldLayerLimit.
In normalized distance data, the effective scale
$D=\sigma(1+|Q|)$ is confined between two deterministic positive
bounds on every competitive fit when the empirical distance mean
is bounded below. This uses the existing coercive
GenGamma.scaled_density_upper rather than an interior-truth
consistency theorem. Its lower-scale envelope is
$C+c-\log D-c\,\overline d/D$, and the upper-scale envelope is
$C-\log D$. The wrong-sign wall is then uniformly excluded using
wall_log_upper and the positive-distance mean.
All remaining finite competitors are in a compact box bounded
away from zero scale. Their squared Hellinger ratio has expectation
strictly less than one under the one-sided truth: every finite
generalized-gamma law assigns positive mass to the wrong half-axis.
The compact upper envelope of the root ratio is a constant times
$e^{ad/2}$, integrable under the exponential truth. Compact Wald
with that envelope excludes the entire box with probability tending
to one. This argument includes the normal seam and does not assume
integrability of the original finite-parameter log density.

The correct-sign infinite-shape collar is handled by the strict
normalizer comparison, while its exact sharp path supplies the
supremum. The resulting held_signed_exact theorem, for arbitrary
held location $\mu$ and either sign, says that on events with
probability tending to one the entire finite family has the exact
sharp power/Pareto supremum and every finite parameter loses strictly.
The maximizing closure rate is $\widehat A=1/\overline d$;
held_exponent_limit proves its root-n limit $N(0,a^2)$.
There is no finite maximizing pair on these events and no nondegenerate
Poisson-width argmax to estimate. The sign/translation identity
signedPar_logDensity transfers the whole comparison to both rows,
not only the pointwise limit.

## 56: inverse Burr

The new `GB2LayerCommon.invburr_split` identifies the precise
$q=1$ GB2 power chart after accounting for the physical
Jacobian. Its contact loss is
$(1+Aw)\log(1+e^{(t-nd)/\lambda})$; the beta normalization
correction vanishes identically. Thus the candidate edge
objective is $A t-\sum_j\log(1+e^{(t-Z_j)/\lambda})$, with
$A$ root-n and the log endpoint and width on the $n$-scale.
This uses the exact reciprocal transfer in
`ShapeFacesInverseBurr.logLik_reciprocal` and the existing
Burr edge/tail lemmas. In particular the strict
held-scale comparison in `InverseBurrPowerSupport` cannot
decide the free-scale fit. The remaining local endpoint excursion,
large-width, competing Weibull and other scale/shape escape
exclusion at a Pareto truth (or its reflected power truth) and
uniform global argmax are not supplied by
`InvBurrSeamConsistency`. Row 56 remains open.

## 58–59 and 117–118: transformed and inverse transformed gamma

In log data with gamma shape $k$, power $b$, physical scale
$s$, put $A=kb$. The exact log density is
$$
\log A+A(y-\log s)-\log\Gamma(1+k)-e^{b(y-\log s)} ,
$$
with the reflected log density for inverse transformed gamma.
The location profile in the generalized-gamma section applies
directly. There is no extra $k\log k$ term at a fixed physical
endpoint. The new proof `GammaPowerLayer.normalizer_deriv`
identifies the derivative of $-\log\Gamma(1+k)$ at zero as
Euler's constant $\gamma$, and `held_physical_gain` proves
that for **each strictly interior observation** its finite-width
gain is positive for sufficiently small positive $k$ at fixed $A$.
For a finite sample the finitely many deleted neighborhoods can
be intersected. Thus at the held physical scale the sharp
truth's optimized face value is strictly beatable, in agreement
with the existence dossiers. The proof is different from the
endpoint-contact loss of one unit at an observation exactly equal
to the endpoint; that contact event has probability zero at the
held scale.

The predicted smooth edge criterion at fixed width $\lambda>0$
is $A t+\gamma A\lambda-\sum_j e^{(t-Z_j)/\lambda}$.
For held scale use $t=0$; unlike held nominal mu, there
is a genuine layer profile.

Rows 59 and 118 (physical scale held): **rate**, with a Gaussian
limit for the bulk shape product proved as well. The proof uses
TrGammaHeldLayerRate and TrGammaHeldLayerTight. On the
actual one-sided truth, the finite criterion in rate and gamma-shape
coordinates is
$$
\log A-A d-\log\Gamma(1+k)-e^{-A d/k}.
$$
The inequality $-\log\Gamma(1+k)\le k-k\log k\le1$ gives
deterministic bounds on competitive $A$ and $k$.
With $A$ confined and $k\ge r>0$, the exact Prentice
chart is compact. The leaking-mass comparison from
GenGammaHeldLayerSeparation excludes this compact region.
The strict bulk rate contrast $A/a-1-\log(A/a)$ then proves
consistency of all competitors at least as high as the true sharp
trace, in $(A,k)\to(a,0)$.

Actual global maxima must dominate the sharp trace at their own
bulk rate, so $n(-\log\Gamma(1+k))\ge\sum_i e^{-d_i/w}$.
In a small deterministic collar the normalization is at most
$(3/4)k$; consistency gives $A\le 11a/10$. The uniform
geometric-grid lower bound described in the common machinery
is $(5/6)naw$, strictly larger than $(3/4)nAw$, and therefore
excludes $nw\ge M$ except on events with failure bounded by
$8400/(aM)$ plus a vanishing probability. It proves $nw=O_p(1)$,
not just convergence of a deterministic edge path.

The derivative in $A$ at a finite global maximum gives
$$
n/A-\sum_i d_i+\sum_i(d_i/k)e^{-A d_i/k}=0 .
$$
The exact score comparison bounds the difference from
$\widehat A_0=n/\sum_i d_i$ by
$n(A-\widehat A_0)\le2A\sum_i e^{-d_i/(2w)}$, with
$A\ge\widehat A_0$. The bounded-width soft count has bounded
expectation. Its root-n-scaled contribution vanishes by Markov,
so the fitted $A$ has the sharp Gaussian limit, not merely a
rate inferred from a face estimator.

physical_rate_and_bulk_limit transfers both results to the
reported coefficients for either transformed or inverse transformed gamma,
with $A=kb$ and $w=b^{-1}$. Thus the surviving shape product is
root-n Gaussian with variance $a^2$, and the diverging power's
reciprocal has the proved upper rate $1/n$; also $k=O_p(1/n)$
by the consistency of the product (a direct consequence of the two conclusions). The width law and its joint
argmax/independence are not established; the Laplace functional of
the fixed-width edge tests is not sufficient for that claim.
The rate theorem quantifies every measurable sequence actually
maximizing with probability tending to one. Finite attainment is proved separately by TrGammaHeldLayerTight.finite_attains: a strictly positive small-shape gain beats the optimized sharp trace on every strictly interior finite sample, after which the actual superlevel set lies in a compact positive-rate/positive-shape box. A measurable global selector is not constructed here.

Rows 58 and 117 (all free): conditional rates obtained by the all-free chart below; joint law open. The exact location profile and
normalizer apply to these rows too, but the proof for fixed physical
scale cannot be used for a moving contact. The log endpoint is a
second nonregular coordinate; the all-free shape and lognormal
collar exclusion and rate localization are addressed by the new all-free result below; the global joint argmax law remains. The existing
interior TrGamma, TrGammaLocal and inverse transfer do not
already establish these conditions.

## 68–69: PGW

Row 68 (transformed Gompertz): **classification correction**.
The closed chart in `PGWClosedChartLaw` has coordinates
$(b,r,h)=(b,c s^{-b},1/c)$, with $b,r>0,h\ge0$.
At $h=0$, the cumulative hazard $e^{r x^b}-1$ is a
full-support law on $x>0$; there is no moving endpoint.
Writing $y=\log x,t=r e^{by}$, the normalized closed log
density is
$$
\log(br)+by-\log(1+ht)+U+1-e^U,\qquad
U=t\,\mathrm{logSlope}(ht),\quad U|_{h=0}=t .
$$
The transverse score at zero is
$-t+(e^t-1)t^2/2$, from `PGWLayer.gompertz_shape_deriv`.
The other two scores are $1/b+yB(t)$ and $B(t)/r$ with
$B(t)=1+t(1-e^t)$. The natural information is
the covariance of these three scores in the stated coordinates.
PGWLayer.gompertz_score_rank additionally proves linear independence of the three cores modulo constants (first let the log hazard go to minus infinity, then divide the remaining relation by the hazard).
Candidate inference is root-n in this chart with an
information-metric Gaussian projection on $h\ge0$.
The reported exponent and physical scale diverge and must be
mapped back from this chart. The original interior-bound theorem was insufficient; the continuation below proves closed-face global confinement, square-integrable standardized scores and positive directional covariance information. The local feasible Hessian envelope, information identity and one-sided cone limit remain. The row is
not a support-change experiment; it remains open for the
corrected full-support face route.

Row 69 (conditional Weibull): let $z=b\log(x/s)$,
$k=bc$, $U=(k/b)\log(1+e^z)$.
`PGWLayer.threshold_split` gives the actual log density as
$$
\log k-\log x-\log(1+e^{-z})+U+1-e^U.
$$
Above the endpoint the sharp log-distance law has
survival $\exp[1-e^{kd}]$, jump coefficient $k$, and the
score for $k$ is $1/k+d(1-e^{kd})$.
The candidate inverse information is the reciprocal
of the second moment of that score. The layer has a
logistic contact penalty, with a drift from the displaced
conditional-Weibull bulk. A direct transfer from an exponential
distance law is not exact: only the *hazard* transformation
gives an exponential law, and it must be accounted for in the
width/contact parameters. The old threshold paths in
`AllFreePGW` and the block upper envelopes in
`WeibullClanLargeShape` are available, but the latter exclude the
threshold at a finite full-support truth. At this truth the
conditional Weibull is the competing model and cannot be
excluded. The actual log-distance density is $k\exp(kd+1-e^{kd})$ on $d\ge0$. PowerLayerExperiment.conditionalDensity_integral, conditionalLaw_probability, conditional_intensity, and conditional_laplace_functional prove normalization and the correct fixed-test rare-window intensity, without asserting an exponential distance law. PGWLayer.threshold_bulk_bound proves a strict upper comparison on the retained side. A uniform tail bound for the hazard term as well as the logistic contact term, competing Gompertz/other escapes, inward contact clearance, and global contact maximization remain. Row 69 remains open.


## Checked theorem statements

The statements below are copied from the new Lean files, omitting proof bodies. They are grouped by the module namespace (all under Asymptotics). Hypotheses of the generic lemmas are explicit; the family-level closure and rate theorems discharge their relevant confinement or localization conditions.

### PowerLayerExperiment

```lean
theorem exponential_edge {a : ℝ} (ha : 0<a) :
    Edge.EdgeLaw (expMeasure a) a 1
```

```lean
theorem uniform_tail {a B V R : ℝ} (ha : 0<a) (hV : 0<V)
    (hR : 0≤R) (hBR : B≤R) {n : ℕ} (hn : 0<n)
    (g : ℝ → ℝ) (hg : Measurable g)
    (h0 : ∀ y ∈ Ioi (R/(n:ℝ)), 0≤g y)
    (hbound : ∀ y ∈ Ioi (R/(n:ℝ)), g y≤exp ((B-(n:ℝ)*y)/V)) :
    (n:ℝ)*(∫ y in Ioi (R/(n:ℝ)), g y ∂expMeasure a) ≤
      a*V*exp ((B-R)/V)
```

```lean
theorem bounded_density_intensity (f g : ℝ → ℝ) {C : ℝ}
    (hf : Measurable f) (hg : Measurable g)
    (hf0 : ∀ x≥0, 0≤f x) (hfC : ∀ x≥0, f x≤C)
    (hcont : ContinuousAt f 0) (hgi : Integrable ((Ici (0:ℝ)).indicator g)) :
    let ν := volume.withDensity (fun x ↦ ENNReal.ofReal ((Ici (0:ℝ)).indicator f x))
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ y,g ((n:ℝ)*y) ∂ν)) atTop
      (𝓝 (f 0*∫ z,(Ici (0:ℝ)).indicator g z))
```

```lean
theorem laplace_functional {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ} (ha : 0<a)
    (s : IIDSample P (expMeasure a)) (g : ℝ → ℝ)
    (hg : Measurable g) (hg0 : ∀ x, 0≤g x)
    (hgi : Integrable ((Ici (0:ℝ)).indicator g)) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,g ((n:ℝ)*s.obs i ω))) ∂P)
      atTop (𝓝 (exp (-a*(∫ z,(Ici (0:ℝ)).indicator (fun z ↦ 1-exp (-g z)) z))))
```

```lean
theorem conditionalLaw_probability {k : ℝ} (hk : 0<k) :
    IsProbabilityMeasure (conditionalLaw k)
```

```lean
theorem conditional_laplace_functional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {k : ℝ} (hk : 0<k) (s : IIDSample P (conditionalLaw k))
    (g : ℝ → ℝ) (hg : Measurable g) (hg0 : ∀ x, 0≤g x)
    (hgi : Integrable ((Ici (0:ℝ)).indicator g)) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,g ((n:ℝ)*s.obs i ω))) ∂P)
      atTop (𝓝 (exp (-k*(∫ z,(Ici (0:ℝ)).indicator (fun z ↦ 1-exp (-g z)) z))))
```


### PowerLayerWidthBounds

```lean
theorem sum_moments {a w : ℝ} (ha : 0<a) (hw : 0<w)
    (s : IIDSample P (expMeasure a)) (n : ℕ) :
    MemLp (layerSum s n w) 2 P ∧
    (∫ ω,layerSum s n w ω ∂P)=(n:ℝ)*(a*w/(1+a*w)) ∧
    Var[layerSum s n w;P]≤(n:ℝ)*a*w
```

```lean
theorem uniform_lower_failure {a M : ℝ} (ha : 0<a) (hM : 0<M)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ w : ℝ, M/(n:ℝ)≤w ∧ a*w≤1/20 ∧
      layerSum s n w ω < (5/6)*(n:ℝ)*a*w} ≤ ENNReal.ofReal (8400/(a*M))
```


### ExpWeibullLayer

```lean
theorem strict_bulk {b s c x : ℝ} (hb : 0 < b) (hs : 0 < s) (hc : 0 < c) (hx : 0 < x) :
    ExpWeibull.logDensity x (b,s,c) <
      log (b*c) - log x + (b*c)*log (x/s)
```

```lean
theorem held_exponent_gap {n : ℕ} (hn : 0<n) {s b c : ℝ}
    (hs : 0<s) (hb : 0<b) (hc : 0<c)
    (x : Fin n → ℝ) (hx : ∀ i, 0<x i ∧ x i<s) :
    let D := ∑ i, -log (x i/s)
    let k := (n:ℝ)/D
    let V := ∑ i, (log k-log (x i)+k*log (x i/s))
    (n:ℝ)*(b*c/k-1-log (b*c/k)) <
      V-UnivariateML.ShapeFacesExpWeibull.logLik x b s c
```

```lean
theorem held_power_exact {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (powerLaw s a)) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0<n →
      let x : Fin n → ℝ := fun i ↦ sample.obs i ω
      let k := (empiricalMean (powerLogs hs sample) id n ω)⁻¹
      let V := ∑ i, (log k-log (x i)+k*log (x i/s))
      IsLUB ((fun p : ℝ×ℝ ↦ UnivariateML.ShapeFacesExpWeibull.logLik x p.1 s p.2) ''
        (Ioi 0 ×ˢ Ioi 0)) V ∧
      (∀ b c : ℝ, 0<b → 0<c →
        UnivariateML.ShapeFacesExpWeibull.logLik x b s c < V)
```

```lean
theorem held_power_limit {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (powerLaw s a)) :
    TendstoInDistribution
      (rootNError (fun n ω ↦ (empiricalMean (powerLogs hs sample) id n ω)⁻¹) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```


### GB2LayerCommon

```lean
theorem doublePareto_split {a p q : ℝ} (ha : 0 < a) (hp : 0 < p) (hq : 0 < q)
    (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y =
      GB2DoubleParetoEnvelope.limitLog (a*p) (a*q) v y +
      GB2DoubleParetoEnvelope.correction p q -
      (p+q)*log (1+exp (-|a*(y-v)|))
```

```lean
theorem doublePareto_width_score_zero {P Q v y : ℝ} (hP : 0<P) (hQ : 0<Q) (hy : y≠v) :
    Tendsto (fun w : ℝ ↦
      (GB2LogLaw.logDensity v w⁻¹ (P*w) (Q*w) y -
        GB2DoubleParetoEnvelope.limitLog P Q v y)/w) (𝓝[>] 0) (𝓝 0)
```

```lean
theorem oneSided_correction_deriv {q : ℝ} (hq : 0<q) :
    HasDerivAt (fun p : ℝ ↦ oneSidedCorrection p q)
      (deriv Gamma q/Gamma q-deriv Gamma 1) 0
```

```lean
theorem gb2_power_chart {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y =
      log (a*p)+(a*p)*(y-v)+oneSidedCorrection p q-(p+q)*softplus (a*(y-v))
```

```lean
theorem gb2_pareto_chart {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y =
      log (a*q)-(a*q)*(y-v)+oneSidedCorrection q p-(p+q)*softplus (a*(v-y))
```

```lean
theorem invburr_split {k b s x : ℝ} (hk : 0 < k) (hb : 0 < b) (hs : 0 < s) (hx : 0 < x) :
    UnivariateML.ShapeFacesInverseBurr.logDensity k b s x =
      log (k*b)-log x+(k*b)*log (x/s) -
        (1+k)*softplus (b*log (x/s))
```


### GammaPowerLayer

```lean
theorem gengamma_physical_shift {k A ε : ℝ} (hk : 0<k) (hA : 0<A) (hε : |ε|=1)
    (μ y : ℝ) :
    UnivariateML.GenGammaTwoPoint.logDensity μ (sqrt k/A) (ε/sqrt k) y =
      kernel k (A/k) (ε*μ-k/A*log k) (ε*y)
```

```lean
theorem kernel_profile {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) (M : ℝ)
    {b k : ℝ} (hb : 0<b) (hk : 0<k) (v : ℝ) :
    let v₀ := profileEndpoint y M b k
    (∑ i,kernel k b v (y i)) ≤ ∑ i,kernel k b v₀ (y i)
```

```lean
theorem profile_value {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) (M : ℝ)
    {b k : ℝ} (hb : 0<b) (hk : 0<k) :
    let v₀ := profileEndpoint y M b k
    (∑ i,kernel k b v₀ (y i)) -
      (∑ i, (log (k*b)+k*b*(y i-M))) =
    (n:ℝ)*normalizer k -
      (n:ℝ)*k*log (layerSum y M b / ((n:ℝ)*k))-(n:ℝ)*k
```

```lean
theorem held_gengamma_bulk :
    ∀ᶠ k : ℝ in 𝓝[>] 0, ∀ A ε μ y : ℝ, 0<A → |ε|=1 →
      UnivariateML.GenGammaTwoPoint.logDensity μ (sqrt k/A) (ε/sqrt k) y <
        log A+A*ε*(y-μ)
```

```lean
theorem trgamma_split {k b s : ℝ} (hk : 0 < k) (hb : 0 < b) (hs : 0 < s)
    (y : ℝ) :
    TrGamma.logDensity y (WithLp.toLp 2 ![k,b,s]) =
      log (k*b) + k*b*(y-log s) + normalizer k - exp (b*(y-log s))
```

```lean
theorem invtrgamma_split {k b s : ℝ} (hk : 0 < k) (hb : 0 < b) (hs : 0 < s)
    (y : ℝ) :
    InvTrGamma.logDensity y (WithLp.toLp 2 ![k,b,s]) =
      log (k*b) - k*b*(y-log s) + normalizer k - exp (-b*(y-log s))
```

```lean
theorem held_physical_gain {d A : ℝ} (hd : 0<d) (hA : 0<A) :
    ∀ᶠ k : ℝ in 𝓝[>] 0, 0<normalizer k-exp (-A*d/k)
```


### GenGammaHeldLayerSeparation

```lean
theorem ratio_square {a : ℝ} (ha : 0<a) {p : GenGamma.Parameter} (hp : p∈GenGamma.domain) :
    Integrable (fun d ↦ (rootRatio a d p)^2) (expMeasure a) ∧
    (∫ d,(rootRatio a d p)^2 ∂expMeasure a)<1
```

```lean
theorem scale_bounds (m L : ℝ) (hm : 0<m) :
    ∃ δ D : ℝ, 0<δ ∧ 0<D ∧
      ∀ {n : ℕ} (hn : 0<n) (x : Fin n → ℝ), (∀ i,0≤x i) →
        (n:ℝ)*m≤∑ i,x i →
        ∀ p : GenGamma.Parameter, p∈GenGamma.domain → p 0=0 →
          (n:ℝ)*L≤∑ i,GenGamma.logDensity (-x i) p →
          δ≤p 1*(1+|p 2|) ∧ p 1*(1+|p 2|)≤D
```

```lean
theorem wrong_wall_bound (m L δ D : ℝ) (hm : 0<m) (hδ : 0<δ) (hD : 0<D) :
    ∃ M>0, ∀ {n : ℕ} (hn : 0<n) (x : Fin n → ℝ), (∀ i,0≤x i) →
      (n:ℝ)*m≤∑ i,x i →
      ∀ p : GenGamma.Parameter, p∈GenGamma.domain → p 0=0 →
        δ≤p 1*(1+|p 2|) → p 1*(1+|p 2|)≤D →
        p 2 < -M → (∑ i,GenGamma.logDensity (-x i) p)<(n:ℝ)*L
```

```lean
theorem compact_log_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set GenGamma.Parameter} (hK : IsCompact K) (hKD : K⊆GenGamma.domain)
    {δ : ℝ} (hδ : 0<δ) (hscale : ∀ p∈K, δ≤p 1) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n → ∀ p∈K,
        (∑ i : Fin n,GenGamma.logDensity (-s.obs i ω) p) <
          ∑ i : Fin n, (log a-a*s.obs i ω)
```


### GenGammaHeldLayerLimit

```lean
theorem held_signed_exact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (μ ε : ℝ) (hε : ε=1 ∨ ε= -1) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n →
        let d : Fin n → ℝ := fun i ↦ s.obs i ω
        let A := (empiricalMean s id n ω)⁻¹
        let V := ∑ i, (log A-A*d i)
        IsLUB ((fun p : GenGamma.Parameter ↦ ∑ i,GenGamma.logDensity (μ-ε*d i) p) ''
          {p∈GenGamma.domain | p 0=μ}) V ∧
        ∀ p∈GenGamma.domain, p 0=μ → (∑ i,GenGamma.logDensity (μ-ε*d i) p)<V
```

```lean
theorem held_exponent_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    TendstoInDistribution (rootNError (fun n ω ↦ (empiricalMean s id n ω)⁻¹) a) atTop id
      (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```


### TrGammaHeldLayerRate

```lean
theorem held_competitors_near {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (ε : ℝ) (hε : 0<ε) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n → ∀ A k : ℝ, 0<A → 0<k →
        (∑ i : Fin n,(log a-a*s.obs i ω))≤∑ i : Fin n,logDensity (s.obs i ω) A k →
        |A-a|<ε ∧ k<ε
```


### TrGammaHeldLayerTight

```lean
theorem width_rate {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s criterion domain m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*((m.estimate n ω).2/(m.estimate n ω).1))
```

```lean
theorem bulk_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : MaximizesInProbability s criterion domain m) :
    TendstoInDistribution (rootNError (fun n ω ↦ (m.estimate n ω).1) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

```lean
theorem physical_rate_and_bulk_limit {a s₀ : ℝ} (ha : 0<a) (hs : 0<s₀)
    (inverse : Bool) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω TrGamma.Parameter)
    (hm : MaximizesInProbability s (physicalLog inverse s₀) (physicalDomain s₀) m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω 1)⁻¹) ∧
    TendstoInDistribution (rootNError (fun n ω ↦ m.estimate n ω 0*m.estimate n ω 1) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

```lean
theorem finite_attains {n : ℕ} (hn : 0<n) (d : Fin n → ℝ) (hd : ∀ i,0<d i) :
    ∃ p∈domain, IsMaxOn (fun p ↦ ∑ i,criterion (d i) p) domain p
```


### PGWLayer

```lean
theorem threshold_split {b s k x : ℝ} (hb : 0 < b) (hs : 0 < s) (hk : 0 < k) (hx : 0 < x) :
    let z := b*log (x/s)
    let H := (k/b)*log (1+exp z)
    PGW.logDensity x (b,s,k/b) =
      log k-log x-log (1+exp (-z))+H+1-exp H
```

```lean
theorem threshold_bulk_bound {b s k x : ℝ} (hb : 0<b) (hs : 0<s) (hk : 0<k)
    (hx : s≤x) :
    PGW.logDensity x (b,s,k/b) <
      log k-log x+k*log (x/s)+1-exp (k*log (x/s))
```

```lean
theorem gompertz_shape_deriv (b r y : ℝ) (hb : 0 < b) (hr : 0 < r) :
    let t := r*exp (b*y)
    HasDerivAt (fun h : ℝ ↦ PGW.closedLog y (b,r,h))
      (-t+(exp t-1)*t^2/2) 0
```

```lean
theorem gompertz_score_rank {u v w C : ℝ}
    (h : ∀ z : ℝ, u*z*bulkScore z+v*bulkScore z+w*shapeScore z=C) :
    u=0 ∧ v=0 ∧ w=0
```


## Additional all-free gamma confinement and rates (32, 33, 58, 117)

GenGammaFreePowerConfine.free_competitors_near proves actual global localization at the normalized face truth. For signed log observations y=-d, all finite competitors beating the true sharp trace satisfy Q→+∞, nominal μ→0 and A=1/(σQ)→a uniformly on events of probability tending to one. Two separated windows bound σ(1+|Q|) above and away from zero and bound location. Compact Hellinger separation excludes bounded Q including the normal seam. A distant-tail block excludes the opposite sign; an inward contact block excludes incorrect wall locations. A retained-side bulk bound and strict exponential rate comparison force location and rate to truth.

GenGammaFreePowerRate then proves actual joint tight rates conditional on a finite global maximizing sequence. Write M=max y, R=Σ exp((y-M)/w), k=Aw, C(k)=-log Γ(1+k). Every finite global maximum beats the sharp trace at its sample contact. Its location-profile gain is nC(k)+nk log(nk/R)-nk. For small k, C(k)≤3k/4; nonnegative gain implies R≤4nk/5. Since M≤0, R dominates the unshifted exponential count. Its uniform geometric-grid lower bound and confinement A/a→1 imply tight nw. The location score gives v=M+w log(R/(nk)); since R≥1, on nk≤K, v lies in [M-w log K,M]. Thus nv is tight by the sharp exponential minimum limit. The profile gap relative to A₀=n/Σ(M-y) satisfies n(A/A₀−1−log(A/A₀))≤K log K. The quadratic gap bound and the sharp exponential shape CLT yield tight √n(A−a). This does not establish a Gaussian limit for the smooth rate or its independence from width.

The common theorem joint_rates_on permits any subdomain containing every positive-Q parameter and contained in the full GG domain. The positive-Q chart is exactly TrGamma.chart: for positive k,b,s, Q=1/√k, σ=1/(b√k), μ=log s+log k/b. Conversely k=Q⁻², b=Q/σ, s=exp(μ−(σ/Q)log k). Density equality is TrGamma.logDensity_eq_chart. Physical rate coordinates are n/b, n(log s−log s₀), √n(kb−a). InvTrGamma.logDensity_eq_flip gives the inverse transfer, replacing s by 1/s. Reflection of signed log observations and negation of Q and μ gives the GG Pareto wall; translations shift the log endpoint. These were initially algebraic corollaries; the continuation below now supplies separate verified estimator transfer declarations. The nominal μ differs from the physical endpoint by w log k, so its rate is not simply the physical n-rate. Effective bulk information is a⁻².

The theorem assumes a measurable sequence of finite global maxima with probability tending to one; existence of that sequence is not proved for the moving-contact model, whose sharp closure may win. Uniform stochastic convergence of the profiled objective including width zero, argmax selection and ties, and the joint limiting law remain unsolved. The rate classification below refers to this conditional finite-maximizer result, and not a theorem about a closure selector.

### Additional checked theorem statements

**GenGammaFreePowerConfine**

```lean
theorem free_competitors_near {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (ε R₀ : ℝ) (hε : 0<ε) (hR₀ : 0<R₀) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n → ∀ p∈GenGamma.domain,
        (∑ i : Fin n,(log a-a*s.obs i ω))≤∑ i : Fin n,GenGamma.logDensity (-s.obs i ω) p →
        R₀<p 2 ∧ |p 0|<ε ∧ |1/(p 1*p 2)-a|<ε
```

**GenGammaFreePowerRate**

```lean
theorem width_rate_on {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {D : Set GenGamma.Parameter} (hD : D⊆GenGamma.domain)
    (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s criterion D m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω 1/m.estimate n ω 2))
```

```lean
theorem profile_location_bounds {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p)
    (M : ℝ) (hM : ∀ i,y i≤M) (hcontact : ∃ i,y i=M)
    {K : ℝ} (hK : 1≤K)
    (hNorm : GammaPowerLayer.normalizer (1/(p 2)^2)≤(3/4)*(1/(p 2)^2))
    (hsize : (n:ℝ)*(1/(p 2)^2)≤K) :
    let k := 1/(p 2)^2
    let A := 1/(p 1*p 2)
    let w := k/A
    let v := p 0-w*log k
    M-w*log K≤v ∧ v≤M
```

```lean
theorem profile_bulk_gap {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p)
    (M : ℝ) (hM : ∀ i,y i≤M) (hcontact : ∃ i,y i=M)
    (hgap : 0<∑ i,(M-y i)) {K : ℝ} (hK : 1≤K)
    (hNorm : GammaPowerLayer.normalizer (1/(p 2)^2)≤(3/4)*(1/(p 2)^2))
    (hsize : (n:ℝ)*(1/(p 2)^2)≤K) :
    let A := 1/(p 1*p 2)
    let A₀ := (n:ℝ)/(∑ i,(M-y i))
    (n:ℝ)*(A/A₀-1-log (A/A₀))≤K*log K
```

```lean
theorem quadratic_gap_bound {n : ℕ} {A A₀ a K : ℝ} (ha : 0<a) (hA : 0<A)
    (hAhi : A≤2*a) (hA₀lo : a/2≤A₀) (hA₀hi : A₀≤2*a) (hK : 1≤K)
    (hgap : (n:ℝ)*(A/A₀-1-log (A/A₀))≤K*log K) :
    sqrt (n:ℝ)*|A-A₀|≤6*a*sqrt (K*log K)
```

```lean
theorem joint_rates_on {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {D : Set GenGamma.Parameter} (hD : D⊆GenGamma.domain)
    (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s criterion D m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω 1/m.estimate n ω 2)) ∧
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*physicalEndpoint (m.estimate n ω)) ∧
    BoundedInProbability P (rootNError (fun n ω ↦ bulkRate (m.estimate n ω)) a)
```

## Continuation — second working pass

The second pass began from the coordinator's merged checkpoint (the previous twelve modules were already tracked and the umbrella imported them). Five new modules were added without changing any of those sources. The coverage status categories remain conservative: three exact closure results, six rate rows, seven open. In particular the four all-free gamma rate rows are now mapped estimator theorems in Lean, rather than three informal chart transfers; they have a Gaussian marginal bulk limit as well as coordinate tightness. These are still conditional on existence of a finite maximizing sequence with probability tending to one.

### Free gamma bulk limit and physical transfers (32, 33, 58, 117)

At fixed physical width w and log endpoint v the gamma kernel has log rate score
$1/A+y-v-w\psi(1+Aw)$. Unlike differentiation at fixed gamma shape, there is no layer-score term here: the exponential penalty is independent of A. The new rate_score theorem gives the exact equation
$$
A^{-1}=v-\bar y+w\psi(1+Aw).
$$
The boundedness of the digamma term for 0≤Aw≤1 is proved from convexity of log Gamma, bounding its derivative between its finite derivatives at 1 and 2. Together with actual confinement and the previous joint rates this gives $n(\widehat A-A_{\rm fixed})=O_P(1)$, where $A_{\rm fixed}=1/\bar d$ is the exponential sharp estimator at the truth endpoint. Slutsky then proves the fitted bulk root-n Gaussian law with variance $a^2$.

The signedNormalize image theorem and signedNormalize_logDensity give the exact arbitrary-endpoint, signed Prentice parameter transformation and signed_rates_and_bulk transfers the optimizing-sequence result. The TrGamma.chart image is proved to be exactly the positive-Q subdomain, and physicalNormalize_image and physicalNormalize_logDensity verify both physical gamma families including reciprocal scale. physical_coordinates explicitly identifies width $1/b$, bulk $kb$, and signed log-scale error. The actual family-level estimator theorem physical_rates_and_bulk applies to both inverse flags; hence the four rows now have formal rather than merely algebraic transfer statements. Root-n convergence of the bulk is a **marginal** assertion. It does not establish the joint law of the fitted width and endpoint.

The contact gap is also now proved: gamma_width_lower shows that every finite maximizer in the small-shape collar satisfies $nk\ge5/4$. This follows from the random-center exponential sum being at least one and the optimized profile gain being nonnegative. A finite optimizer cannot simply drift continuously to width zero at fixed sample size. The sharp closure value must be represented as a separate candidate in a rigorous limiting argmax theorem.

For held physical endpoint (59,118), the previous finite attainment, width tightness, Gaussian marginal bulk theorems remain. No new claim about the distribution of the maximizing width is made.

### Joint rare-window/Gaussian experiment

PowerLayerMixedTransform.exponential_mixed upgrades the previous marginal Laplace functional to a **joint** Laplace–Fourier transform for any nonnegative integrable layer test and the actual centered exponential sufficient statistic. Its limit factors into the layer Laplace functional and the Gaussian characteristic function. The proof rescales the one-observation covariance by n, uses dominated convergence with the centered score continuous at the contact, and bounds the difference of nth powers on the complex unit disk by n times the one-observation difference. The actual exponential mean CLT discharges the CLT hypothesis in the generic theorem. This applies to positive linear combinations of fixed contact kernels as well. It does not construct a random argmax on a compactified multi-parameter layer space, nor prove its uniqueness.

### Exponentiated Weibull and inverse Burr (27,56)

PowerLayerContactClearance proves the stronger uniform exponentiated-Weibull contact inequality $-\mathrm{error}(u)<u/2$ from the hyperbolic-sine inequality. Consequently the positive loss exceeds both $e^z/2$ and $\max(z,0)$ for every positive exponent. The generic contact_loss lemma gives a strict finite-sample comparison even for endpoint candidates beneath the sample contact: all sufficiently thin positive-width fits with $nAw\le1$ lose to their own-rate sharp trace at the sample maximum. ew_thin_loses and invburr_thin_loses instantiate this using the actual existence-library log likelihood, including the physical Jacobian.

For exponentiated Weibull there is also a quantitative upper-width result in the correct collar. For a candidate beating the sample-contact sharp trace at its own bulk rate, ew_count_bound proves $R\le(3/4)nc$ where $R=\sum_i\exp(b(\log x_i-M))$, $M$ is the sample-contact log location and $c=A/b$. Combined with the geometric-grid exponential soft-count theorem, ew_collar_width_tail gives an explicit upper bound $8400/(aL)$ for **any** such candidate with $n/b\ge L$, $a/b\le1/20$, and $A\le1.1a$. This rules out large scaled widths within the collar without conditioning on a random fit. It does not prove entry into the collar; bounded/intermediate exponentiated-Weibull shapes and the inverse-Weibull escape at the power truth still need actual global separation. In the inverse-Burr slice the analogous upper-width bound needs the two-sided softplus count rather than the exponential loss inequality; global power-truth confinement also remains. These two rows stay open.

### GB2 double Pareto and one-sided GB2 (29–31)

GB2DoubleParetoLayerDegenerate.n_width_L1 proves that for every atomless law at the kink (in particular the actual double-Pareto law), at fixed positive opposing rates and kink, the absolute summed log-likelihood increment at width $L/(n+1)$ tends to zero in L1. This strengthens the earlier zero pointwise width score into a degenerate finite-dimensional n-scale experiment. The proof splits the exact two-sided correction, uses the zero normalizer derivative and dominated convergence for the bounded smoothing residual, and controls the expectation by a vanishing deterministic upper bound. It confirms that this is not a Poisson moving-support experiment. The candidate cubic-information width rate instead needs the second- and third-order normalization cancellation and a triangular-array Gaussian process, then a localized argmax. The two one-sided GB2 cases have the joint fixed-test transform and exact chart/normalizer, but the unknown opposite beta shape can move into zero and infinity collars. Bounds uniform in that shape and the competing escaping models are not supplied by either proof. These three rows stay open rather than being counted as incompatible models.

### PGW transformed Gompertz and conditional Weibull (68–69)

The earlier statement that global face-truth confinement was missing for the full-support Gompertz face is superseded. PGWGompertzFaceConfine.full_domain_excludes proves a positive-margin global exclusion for **every** closed chart truth, including h=0. In the closed $(b,r,h)$ domain, the old large-shape block trace transfers by continuity from positive h; the density log-concavity extends by the same limiting argument. The truth entropy is integrable. Large b is excluded by the block envelope (the positive full-support law has mass arbitrarily far to the left). Bounded b with unbounded nuisance or b near zero is excluded by the extended point-chart bound and an integrable neighborhood envelope with a strict population margin. The remaining compact is separated by identifiability and KL floors. mle_consistent is the resulting global estimator theorem in the closed chart. No interior-truth consistency hypothesis is left in these declarations.

The same module proves a square-integrable envelope for the actual standard-face score cores $B(z)$, $zB(z)$ and the transverse shape score, then strictly positive directional covariance information using the already checked linear independence modulo constants and equivalence to Lebesgue measure. In the standardized chart the log density is $z+e^z+1-\exp(e^z)$; the envelope $4(1+|z|)^2\exp(6e^z)$ is integrable by bounding its product with the truth density by one-sided exponential tails. The actual information matrix in $(b,r,h)$ is the invertible linear-coordinate transform of these standard-score covariance cores (additive constants do not affect covariance). The local uniform feasible Hessian envelope, differentiated normalization identity, and one-sided quadratic cone limit have yet to be formalized, so this is a consistency and information result, not a projected Gaussian estimator theorem.

For the conditional-Weibull face the new pgw_thin_loses theorem uses the actual nonexponential hazard: if $M=\min\log x_i$ and $b\ge k\sum_i(\exp(k(\log x_i-M))-1)$, every finite candidate at every scale loses strictly to its own-rate sharp conditional-Weibull trace at M. The proof bounds the moving bulk hazard increment by its finite-sample tangent score and dominates it with the logistic penalty at the attained contact. This supplies inward-contact clearance without equating the distance law to an exponential law. Global face-truth confinement, widths beyond the deleted collar, and the smooth argmax limit remain.

### Precise outstanding mathematics

The shared limit transform and collar comparisons do not discharge global argmax conditions. To close the remaining rows or upgrade rate statuses, the missing claims are:

- Row 27: uniform global entry into the EW power collar; joint endpoint/width process and its maximizing set.
- Rows 29–30: upper/lower opposing-shape collars with additional moving-contact displacements, including their competing gamma and two-small-shape profiles; global selection in this compactified space.
- Row 31: cubic-order Hellinger/likelihood scaling and the nondegenerate Gaussian-process argmax at width n^-1/3; nuisance transfer.
- Rows 32–33, 58,117: prove the positive-width versus sharp-closure selection law using the exact profile, uniform convergence on the positive-width range and control of the sharp branch; establish the relevant a.s. uniqueness or give the full set-valued law when ties genuinely persist. The finite-maximizer hypotheses cannot be mistaken for an attainment or closure selection theorem.
- Rows 59,118: convergence of the positive maximizing width to the maximizing set of the held-endpoint shot-noise objective, and joint convergence with the nuisance estimate. Tightness and marginal CLT are already proved.
- Row 56: global inverse-Burr confinement at power truth and upper-width count bound; smooth argmax.
- Row 68: local feasible Hessian/information identity and projected Gaussian theorem in the closed chart, with the divergence of native reported shape and scale obtained by the coordinate map.
- Row 69: the PGW conditional-Weibull global confinement and upper-width bound, uniform process convergence and optimizer law in the actual nonexponential distance model.

These are mathematical proof obligations, not synthetic assumptions inserted into the Lean files or build blockers.

### Additional checked theorem statements

**GenGammaFreePowerBulk**

```lean
theorem rate_score {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p) :
    let k := 1/(p 2)^2
    let A := 1/(p 1*p 2)
    let w := k/A
    let v := p 0-w*log k
    A⁻¹ = v-(∑ i,y i)/(n:ℝ)+w*deriv (log ∘ Gamma) (1+k)
```

```lean
theorem bulk_difference_rate {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {D : Set GenGamma.Parameter} (hD : D⊆GenGamma.domain)
    (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s GenGammaFreePowerRate.criterion D m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*
      (GenGammaFreePowerRate.bulkRate (m.estimate n ω)-(empiricalMean s id n ω)⁻¹))
```

```lean
theorem bulk_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {D : Set GenGamma.Parameter} (hD : D⊆GenGamma.domain)
    (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s GenGammaFreePowerRate.criterion D m) :
    TendstoInDistribution (rootNError (fun n ω ↦ GenGammaFreePowerRate.bulkRate (m.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

```lean
theorem signed_rates_and_bulk {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (μ ε : ℝ) (hε : ε=1 ∨ ε= -1) (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s (fun d p ↦ GenGamma.logDensity (μ-ε*d) p) GenGamma.domain m) :
    let q := mappedEstimator (signedNormalize μ ε) (signedNormalize_measurable μ ε) m
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(q.estimate n ω 1/q.estimate n ω 2)) ∧
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*GenGammaFreePowerRate.physicalEndpoint (q.estimate n ω)) ∧
    TendstoInDistribution (rootNError (fun n ω ↦ GenGammaFreePowerRate.bulkRate (q.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

```lean
theorem physical_coordinates (inverse : Bool) (s₀ : ℝ) {p : TrGamma.Parameter}
    (hp : p∈TrGamma.domain) :
    let q := physicalNormalize inverse s₀ p
    q 1/q 2=(p 1)⁻¹ ∧
    GenGammaFreePowerRate.bulkRate q=p 0*p 1 ∧
    GenGammaFreePowerRate.physicalEndpoint q=(if inverse then -(log (p 2)-log s₀) else log (p 2)-log s₀)
```

```lean
theorem physical_rates_and_bulk {a s₀ : ℝ} (ha : 0<a) (inverse : Bool)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω TrGamma.Parameter)
    (hm : MaximizesInProbability s (physicalLog inverse s₀) TrGamma.domain m) :
    let q := mappedEstimator (physicalNormalize inverse s₀) (physicalNormalize_measurable inverse s₀) m
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(q.estimate n ω 1/q.estimate n ω 2)) ∧
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*GenGammaFreePowerRate.physicalEndpoint (q.estimate n ω)) ∧
    TendstoInDistribution (rootNError (fun n ω ↦ GenGammaFreePowerRate.bulkRate (q.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

**PGWGompertzFaceConfine**

```lean
theorem full_domain_excludes {p : PGW.Param} (hp : p∈D) (s : IIDSample P (law p))
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s PGW.closedLog p) (D∩{q | ε≤dist q p}) δ
```

```lean
theorem mle_consistent {p : PGW.Param} (hp : p∈D) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω PGW.Param) (hm : MaximizesInProbability s PGW.closedLog D m) :
    Consistent P m.estimate p
```

```lean
theorem standard_scores_memLp :
    MemLp PGWLayer.bulkScore 2 (law (1,1,0)) ∧
    MemLp (fun y ↦ y*PGWLayer.bulkScore y) 2 (law (1,1,0)) ∧
    MemLp PGWLayer.shapeScore 2 (law (1,1,0))
```

```lean
theorem standard_information_pos (u v w : ℝ) (hne : u≠0 ∨ v≠0 ∨ w≠0) :
    0 < Var[(fun z ↦ u*z*PGWLayer.bulkScore z+v*PGWLayer.bulkScore z+
       w*PGWLayer.shapeScore z);law (1,1,0)]
```

**GB2DoubleParetoLayerDegenerate**

```lean
theorem n_width_L1 (s : IIDSample P ν) {v A B L : ℝ} (hv : ν {v}=0)
    (hA : 0<A) (hB : 0<B) (hL : 0<L) :
    let w (n : ℕ) := L/((n:ℝ)+1)
    Tendsto (fun n ↦ ∫ ω, |∑ i ∈ Finset.range n,
      (GB2LogLaw.logDensity v (w n)⁻¹ (A*w n) (B*w n) (s.obs i ω)-
        GB2DoubleParetoEnvelope.limitLog A B v (s.obs i ω))| ∂P) atTop (𝓝 0)
```

**PowerLayerMixedTransform**

```lean
theorem exponential_mixed {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (g : ℝ→ℝ) (hg : Measurable g) (hg0 : ∀ x,0≤g x)
    (hgi : Integrable ((Ici (0:ℝ)).indicator g)) (u : ℝ) :
    Tendsto (fun n ↦ ∫ ω,
      (↑(exp (-(∑ i : Fin n,g ((n:ℝ)*s.obs i ω)))):ℂ) *
      Complex.exp ((↑⟪normalizedScore s (fun d ↦ d-a⁻¹) n ω,u⟫_ℝ:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-a*(∫ z,(Ici (0:ℝ)).indicator (fun z ↦ 1-exp (-g z)) z))):ℂ) *
        charFun (gaussianReal 0 ((a^2)⁻¹:ℝ).toNNReal) u))
```

**PowerLayerContactClearance**

```lean
theorem ew_thin_loses {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    (hx : ∀ i,0<x i) {M b s c : ℝ}
    (hM : ∃ j,log (x j)=M) (hb : 0<b) (hs : 0<s) (hc : 0<c)
    (hThin : (n:ℝ)*c≤1) :
    UnivariateML.ShapeFacesExpWeibull.logLik x b s c <
      ∑ i,(log (b*c)-log (x i)+(b*c)*(log (x i)-M))
```

```lean
theorem invburr_thin_loses {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    (hx : ∀ i,0<x i) {M k b s : ℝ} (hM : ∃ j,log (x j)=M)
    (hk : 0<k) (hb : 0<b) (hs : 0<s) (hThin : (n:ℝ)*k≤1) :
    UnivariateML.ShapeFacesInverseBurr.logLik x k b s <
      ∑ i,(log (k*b)-log (x i)+(k*b)*(log (x i)-M))
```

```lean
theorem gamma_width_lower {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p)
    (M : ℝ) (hM : ∀ i,y i≤M) (hcontact : ∃ j,y j=M)
    (hNorm : GammaPowerLayer.normalizer (1/(p 2)^2)≤(3/4)*(1/(p 2)^2)) :
    (5/4:ℝ)≤(n:ℝ)*(1/(p 2)^2)
```

```lean
theorem pgw_thin_loses {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    (hx : ∀ i,0<x i) {M b s k : ℝ} (hM : ∀ i,M≤log (x i))
    (hcontact : ∃ j,log (x j)=M) (hb : 0<b) (hs : 0<s) (hk : 0<k)
    (hThin : k*(∑ i,(exp (k*(log (x i)-M))-1))≤b) :
    (∑ i,PGW.logDensity (x i) (b,s,k/b)) <
      ∑ i,(log k-log (x i)+hazardLoss (k*(log (x i)-M)))
```

```lean
theorem ew_count_bound {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    (hx : ∀ i,0<x i) {M b s c : ℝ} (hb : 0<b) (hs : 0<s) (hc : 0<c)
    (hwin : (∑ i,(log (b*c)-log (x i)+(b*c)*(log (x i)-M)))≤
      UnivariateML.ShapeFacesExpWeibull.logLik x b s c) :
    (∑ i,exp (b*(log (x i)-M)))≤(3/4)*(n:ℝ)*c
```

```lean
theorem ew_collar_width_tail {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a L : ℝ} (ha : 0<a) (hL : 0<L)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ b c σ M : ℝ, 0<b ∧ 0<c ∧ 0<σ ∧ M≤0 ∧
      L/(n:ℝ)≤b⁻¹ ∧ a*b⁻¹≤1/20 ∧ b*c≤11*a/10 ∧
      (∑ i : Fin n, (log (b*c)+s.obs i ω+(b*c)*(-s.obs i ω-M)))≤
      UnivariateML.ShapeFacesExpWeibull.logLik (fun i : Fin n ↦ exp (-s.obs i ω)) b σ c} ≤
      ENNReal.ofReal (8400/(a*L))
```

## Verification

All checks were serial Lean checks, using the requested CPU wrapper,
`nice -n 10`, `LEAN_NUM_THREADS=1`, and a 1200-second timeout. No non-Lean
builds, Mathlib rebuild, cache update, commit or board edit were performed.

| Source | Last direct check, seconds | Peak RSS, KiB |
|---|---:|---:|
| ExpWeibullLayer | 3.41 | 2102780 |
| GB2LayerCommon | 2.64 | 1881956 |
| GammaPowerLayer | 3.46 | 1863732 |
| PGWLayer | 4.48 | 1848288 |
| PowerLayerExperiment | 6.83 | 1857352 |
| PowerLayerWidthBounds | 3.54 | 1854688 |
| GenGammaHeldLayerSeparation | 3.66 | 1893376 |
| GenGammaHeldLayerLimit | 4.83 | 1894020 |
| TrGammaHeldLayerRate | 5.48 | 1891476 |
| TrGammaHeldLayerTight | 9.06 | 1942532 |
| GenGammaFreePowerConfine | 22.13 | 1977120 |
| GenGammaFreePowerRate | 19.88 | 2270280 |
| GenGammaFreePowerBulk (continuation) | 4.61 | 1966752 |
| PGWGompertzFaceConfine (continuation) | 4.27 | 1898684 |
| GB2DoubleParetoLayerDegenerate (continuation) | 2.80 | 1885512 |
| PowerLayerMixedTransform (continuation) | 3.68 | 2150072 |
| PowerLayerContactClearance (continuation) | 3.20 | 1956392 |

An initial integrated attempt spent 576.61 s bringing the existing
worktree's missing project object files up to date, and then failed
because temporary imports had been placed after the public section.
That integration mistake was corrected (imports belong at the start);
subsequent integrated checks passed. This was not a Mathlib rebuild.
The intermediate six-module build passed in 25.50 s (1756420 KiB);
the nine-module build passed in 16.91 s (1608444 KiB).

First-pass final command, with temporary imports in the header of the umbrella:

```sh
timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Passed: 10552 jobs, exit status 0, linter warnings only.**
Wall 35.44 s, peak RSS 1891228 KiB.
The umbrella was restored, and `git diff --exit-code dev/lean/Asymptotics.lean`
passed. All twelve first-pass modules were below 1500 lines. No prohibited proof escapes occurred in those sources.

Continuation final command (blocking, one command, requested run4 wrapper):

```sh
timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Passed: 10616 jobs, exit status 0, linter warnings only.** Wall 21.19 s, peak RSS 1780212 KiB. The five continuation modules were temporarily imported at the header and the umbrella restored. Each of the five last direct checks was also run separately, blocking, through run4, with exit status 0 (times above). All new modules are under 1500 lines; none use prohibited proof escapes.

## Coverage ledger

The status is for the original requested coverage row, not just for the
existence of a supporting lemma. The three Lean rows refer to the exact
closure/face estimate; the corresponding strictly finite family has no
maximizing parameters on the stated events. Two rate rows address actual global estimators in the held physical chart; four give conditional finite-maximizer rates and Gaussian marginal bulk laws with actual Lean chart transfers. The width argmax distribution remains open. Open is not a claim of
mathematical impossibility.

| Family | Regime | Point | Status | Theorem / missing step |
|---|---|---|---|---|
| expweibull | all free | power (27) | open | PowerLayerContactClearance.ew_thin_loses; ew_collar_width_tail; global collar entry and argmax open |
| expweibull | scale | power (28) | lean | ExpWeibullLayer.held_power_exact; held_power_limit |
| gb2 | all free | Pareto (29) | open | GB2LayerCommon.gb2_pareto_chart; transverse shape collars and joint layer argmax |
| gb2 | all free | power (30) | open | GB2LayerCommon.gb2_power_chart; same collars and joint layer argmax |
| gb2 | all free | dblpareto (31) | open | GB2DoubleParetoLayerDegenerate.n_width_L1; cubic-information-scale process open, not a support edge |
| gengamma | all free | power (32) | rate | GenGammaFreePowerBulk.signed_rates_and_bulk (sign +1); closure law open |
| gengamma | all free | pareto (33) | rate | GenGammaFreePowerBulk.signed_rates_and_bulk (sign −1); closure law open |
| gengamma | mu | power (34) | lean | GenGammaHeldLayerLimit.held_signed_exact; held_exponent_limit (sign +1) |
| gengamma | mu | pareto (35) | lean | GenGammaHeldLayerLimit.held_signed_exact; held_exponent_limit (sign −1) |
| invburr | all free | power (56) | open | PowerLayerContactClearance.invburr_thin_loses; global upper width and argmax open |
| invtrgamma | all free | pareto (58) | rate | GenGammaFreePowerBulk.physical_rates_and_bulk (inverse=true); closure law open |
| invtrgamma | scale | fixed-endpoint Pareto (59) | rate | TrGammaHeldLayerTight.physical_rate_and_bulk_limit (inverse=true); width law open |
| pgw | all free | power-transformed Gompertz (68) | open | PGWGompertzFaceConfine.mle_consistent; standard_information_pos; regular local cone limit open |
| pgw | all free | lower-threshold conditional Weibull (69) | open | PowerLayerContactClearance.pgw_thin_loses; nonexponential layer law; global localization/argmax open |
| trgamma | all free | power (117) | rate | GenGammaFreePowerBulk.physical_rates_and_bulk (inverse=false); closure law open |
| trgamma | scale | fixed-endpoint power (118) | rate | TrGammaHeldLayerTight.physical_rate_and_bulk_limit (inverse=false); width law open |

**Totals: 3 lean, 6 rate, 0 incompatible, 7 open, total 16.**
The worktree is build-green; the entire card is mathematically incomplete.
The seven open rows retain the detailed proof obligations given above;
no coverage CSV entries were edited.

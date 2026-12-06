# TASK-674 — singular-information rows

2026-12-05 · branch `codex/asymp-sing` · uncommitted working-copy report

## Result and qualification

Twelve new modules (five in the initial tranche and seven in the continuation) address the discrete small-design quotients, exact aliases
and folded-normal information at symmetry, the beta-negative-binomial
squared-contrast chart, generalized-beta quotient fits, and the Tukey uniform
maximizer interval. The continuation additionally proves the held-scale folded-normal location limit at any positive scale, and the all-free folded-normal eighth-root tightness bound.
In particular the all-free skew-normal pilot cannot be cited as a held-scale
theorem. The discrete theorem is an actual limit law for the probability
quotient, not an assumed LAN or consistency result.

The classification below distinguishes a closed experiment (including exact
identification failures and nonexistence), a proved quotient limit, and
unfinished local or global arguments. The coverage CSV was not edited.
For the zero-size cases the result is exact for every positive sample size;
there is no nondegenerate rate or limiting distribution of the unidentifiable
reported coefficients. For binary designs the quotient has Gaussian
root-n error with variance p(1-p); unidentified shape coordinates have no
universal limiting law. These statements concern exact maximizing sequences
with failure probability tending to zero, not merely per-observation
approximate maximizers.

## Discrete families

**Binomial.** At size zero the model law is exactly the atom at zero for
every probability, including the closed endpoints. The score in a continuous
probability coordinate is identically zero. The complete parameter argmax
is the preimage of the atom, almost surely at all positive sample sizes.
In the interior-probability domain positive sizes have positive mass at one
and cannot tie; if the probability-zero face is allowed, every size at that
face ties. No escape envelope is required: every probability law has
likelihood at most one on the atomic sample, with equality precisely for the
atom. This applies equally when probability or size is held.

**Beta-binomial.** The existing rising-factorial mass
(`UnivariateML.Discrete4BBinom.mass`) at size zero is one at zero.
All six zero rows therefore have the same exact experiment. At size one
the law is exactly Bernoulli with p=a/(a+b). The rank of the continuous
two-shape information is one: the score is the scalar Bernoulli score
times gradient (b,-a)/(a+b)^2. The information is the outer product
of that gradient divided by p(1-p). A common positive multiplicative
rescaling of the shapes is an exact alias, not a slow coordinate.
The theorem `betaBinomial_binary_covers` proves the quotient is onto.
For size above one, the mass at two is positive; size zero cannot explain
a sample containing one. The new exact binary exclusion compares against
the normalized restriction to the two observed cells, so it works also
for arbitrarily large size or shapes escaping to the ends. No uniform
positive KL gap away from the labelled ridge is claimed. For a probability
law in the closure that is itself Bernoulli, the law can tie; its labels
may not be recovered. The exact size result is for finite parameters.

**Conway–Maxwell binomial.** At size zero the one-cell partition function
cancels exactly for any log-odds and dispersion. At size one all binomial
heights vanish and the law is Bernoulli independent of dispersion
(`CMBBinary.binary_law_eq`). In probability coordinates the information
is 1/[p(1-p)] in the probability direction and zero in the dispersion
direction; when probability is held the rank is zero, not one.
The exact exclusion and root-n quotient results apply with both probability
and dispersion free, and on the size-held binary stratum. Positive mass
at cell two excludes all larger finite sizes when probability is free.
The existing `CMBBinary.size_exact` also supplies exact eventual size
recovery with fixed dispersion, including a further restriction holding
probability fixed. With both size and probability held the likelihood is
constant in the free dispersion. When probability is held but dispersion
and size are free, the new normalized-restriction comparison cannot be used
because the comparison Bernoulli probability need not equal the held value.
For positive fitted dispersion a separation proof should exploit
weight(2)/weight(0) = odds² choose(N,2)^ν ≥ odds² at N≥2; the continuation supplies a uniform finite-parameter gap; see below.

**Shared route.** `atom_parameter_argmax` lifts the existing
`Lattice.atom_unique_max` and `atom_sample` to arbitrary parameter
families and held slices. `binary_quotient_limit` uses simultaneous almost
sure support and eventual occupancy of both cells, the exact normalization
comparison, and the established `ExpFamily.Binom.mle_limit`. Its hypothesis
that the family contains all interior Bernoulli laws is discharged by
the size-one representations above, for the four free-probability rows.
The only statistical hypotheses on the estimate are measurability of
its probability projection and maximum-likelihood failure tending to
zero. The theorem also permits arbitrary additional probability laws,
so closure candidates require no separate escape envelopes. Size recovery
is an eventual exact statement for finite parameter argmaxes and is stronger
than a convergence rate. Information is stated in the identifiable
probability coordinate; no Fisher inverse is asserted in redundant labels.

## Continuous and other singular families

The following rate checks are analytic diagnostics except where a Lean
theorem is explicitly named. They are **not** discharged local likelihood
expansions or proofs of convergence rates.

- **sn, omega held.** The new exact constraint
  `skewNormal_held_scale_relation` is sigma_c²(1+t²)=omega².
  The centred scale thus changes at order t² rather than being a freely
  optimized nuisance. With location free the first-order shape score is
  collinear with location; after centring, the quadratic direction is
  negative scale, and cubic skewness distinguishes signs at a higher order.
  Candidate magnitude rate n^(1/4), with projected one-sided scale
  Gaussian in the squared coordinate; a signed limit needs the higher-order
  tie comparison (the two signs have the same leading objective).
  Existing nuisance/shape confinement in `Singular/SkewNormalConsistency`
  excludes location/scale escape with quadratic bounds and half-normal
  escapes using left/right tail mass. That is available at normal truth.
  Missing: local expansion uniformly on the curved held-scale domain,
  projection at the scale face and sign selection. The full free-scale
  n^(1/6) theorem is not the appropriate limit.

- **foldnorm, both rows.** Existing `Foldnorm.consistent` covers the
  half-normal truth: the Gaussian residual upper bound confines scale
  and location using positive empirical variance, with compact separation
  including zero location. The new theorems prove the location score
  identically zero, the information row zero and the scale information
  strictly positive (rank one, or zero in the scale-held slice).
  The second location derivative equals the scale score divided by scale.
  With scale held, chart u=mu² has score
  (x²-sigma²)/(2 sigma⁴), information 1/(2 sigma⁴) analytically.
  With scale free, holding total second moment fixed cancels that derivative;
  fourth cumulant of the symmetric underlying normal mixture is -2 mu⁴,
  yielding a fourth-order shape coordinate and candidate n^(1/8) rate
  (not n^(1/4)). The continuation supplies a deterministic Taylor remainder, complete held-scale limit and all-free rate proof; see below. The all-free full limit law remains open.

- **emg.** Dossier and `EMGRegular` formalize the normal and shifted
  exponential escapes, peak and pair-collapse bounds, and Wald exclusion
  for strictly interior truths. At normal truth the former exclusion
  cannot be used against the normal escape: it is the truth. Centering by
  mean mu+1/lambda and variance sigma²+1/lambda² removes first and second
  orders; third cumulant 2/lambda³ gives a one-sided cubic coordinate.
  Predicted rates as in CSV, including the direct nuisance corrections.
  Missing: compactification at normal truth excluding other traces, uniform
  expansion in cube of inverse rate, one-sided local limit and transfer.

- **bnbinom, equal labels (two rows).** `BNBinomOrdered.consistent`
  is stated on the ordered domain including equality, using recovery from
  adjacent-cell ratios and a log-ratio harmonic envelope. In the new
  `BNBinomSingularChart`, with m=(r+beta)/2, d=(beta-r)/2 and t=d²,
  every adjacent ratio is ((m+j)²-t)/(alpha+2m+j). The feasible domain
  is exactly alpha>0, m>0, 0≤t<m². This verifies that the label contrast
  enters at second order and explains the n^(1/4) prediction if the
  face information is nonsingular. The first-order labelled contrast
  vanishes by exchange symmetry; a signed contrast has no universal
  limit without a labelling convention. Missing: normalized mass
  smoothness including t=0, derivative/moment identity and invertible
  quotient information, face likelihood expansion, then square-root
  transfer. Existing negative-binomial-face theorems concern a different
  face, not equal finite labels.
  **Poisson limit:** joint inverse sizes can vanish at different speeds;
  identifying combined dispersion is not identifying each inverse size.
  Existing mass separation for finite truths cannot exclude the true
  Poisson trace. Missing: accessible local cone, uniform tail envelope
  at that trace, score and drift on the cone. Rank/rates not established.

- **bhatt (four rows).** At zero smoothing width the underlying convolution
  is normal. The first width score vanishes. Variance is sigma²+a²/3,
  fourth cumulant -2 a⁴/15, so the free-scale fourth-order direction
  predicts n^(1/8) width, while held-scale variance gives n^(1/4).
  Location remains first-order if free. `BhattConfine`, `BhattEnvelopes`
  and `BhattSeparation` address finite location/width/scale, uniform and
  collapse traces; existing local rank theorem assumes positive width.
  Missing: adapt confinement to boundary truth and prove a chart
  expansion dominated at a=0 (the existing difference-of-CDF score divides
  by a disappearing interval mass). No limit or rate proved.

- **genbeta (six rows).** The new ridge equality is exact whenever q=1.
  Holding q at one gives a product quotient, not a slow identifiable
  direction. With b held, the log-distance Y=log(b/X) is exponential
  of rate pa; the existing atlas `held_scale_ridge` gives the exact
  quotient estimator n/sum Y. With scale free and q held one, the
  `free_endpoint_ridge` theorem gives scale = sample maximum and the
  analogous rate estimator; `Threshold/ParetoPower.power_joint_limit`
  is the applicable product endpoint/shape limit mechanism. The scale
  is a moving endpoint, not a regular score coordinate; the n-rate scale
  has exponential rather than Gaussian error. The new `GenBetaSingularRidge.free_endpoint_argmax` proves the exact
  maximizing ridge is the inverse image of the canonical power fit;
  `free_endpoint_limit` gives its independent exponential and Gaussian
  joint limit. With q held at one and b fixed arbitrary,
  `held_rate_argmax` gives the complete ridge and `held_rate_limit` the
  root-n Gaussian product limit of variance (pa)², using the exponential
  sample mean and inverse delta method. Information in the product
  direction is 1/(pa)²; in the two free reported shapes at fixed b it is
  the outer product of (a,p) divided by (pa)². No rates for labelled
  factors individually are possible. The canonical quotient statements
  are for exact argmaxes; an explicit transfer to sequences which
  maximize only with probability tending to one is not packaged here.
  **Correction for all-free:** there is no finite MLE at all when the
  upper shape can take values below one and the endpoint is free.
  The existing `Endpoint2GeneralizedBeta.free_second_shape_unbounded`
  proves unboundedness on positive nonempty samples, using q=1/2
  and b decreasing to sample maximum. This is not a singular MLE rate row.
  When only scale is held and q is free, exact aliases at q=1 still
  obstruct separation in labels; fitting off the ridge can distinguish q
  locally only after choosing a ridge coordinate. Missing: local set
  of quotient tangent laws allowing q to vary and other escape traces.
  For the two log-gamma face rows, with Y=log(b/X), the density factor
  (1-exp(-aY))^(q-1) has a first-order rate shift and second-order
  correction, vanishing when q=1; the fixed-q=1 model is the exact
  exponential ridge. The normalizer expansion and uniform domination
  at the gamma face, and the projection/inversion (if q≠1), remain open.

- **gb2 and fpareto.** Log observation (subtract the held minimum
  first for fpareto) yields a scaled logit-beta law. Normal trace is
  approached with both beta shapes large; skewness can cancel on
  equal-shape paths while fourth cumulant persists. The existing
  `GB2LogLaw` and `GB2PowerConfine` handle density transformation
  and some held escape bounds, but do not establish confinement at
  normal truth against every other limit (gamma, inverse gamma,
  power/Pareto and double Pareto traces). Missing: chart of the
  full accessible limiting skewness/kurtosis cone and uniform
  expansion at normal truth with bounds in both shape paths.
  Separate rates and limit laws not proved.

- **huber.** The Laplace trace holds b=sigma/epsilon fixed. In effective
  scale coordinates `HuberClosure` contains continuous compactification
  and explicit loss limits. The perturbed central window has width
  proportional to epsilon² and log contrast of order epsilon²; after
  normalizing, square Hellinger order epsilon⁶ is the candidate.
  No fixed ordinary score captures the shrinking window. The true
  Laplace trace cannot be excluded by an interior-truth gap. Missing:
  shrinking-window triangular empirical-process limit (including joint
  location/Laplace-scale errors), localization and argmax uniqueness.
  No rate proved.

- **nig (three rows).** Existing trace compactification, Bessel estimates
  and pair-block bounds (`NIGTraceCompactification`, `NIGBlockBound`,
  `NIGFaceSeparation`, `NIGRegular`) address interior truth and
  various escaping trace types (including inverse-Gaussian and
  normal). At normal truth the relevant trace is not separated.
  The proposed triangle chart uses skewness and kurtosis constraints;
  held beta and/or mu are not simply coordinate projections of that
  triangle, and their effective tangent cone must be derived first.
  Missing: uniform Bessel expansion with remainder through the
  normal trace, nonsingular quotient information, feasible joint
  nuisance/shape cone and projection, inverse chart. The proposed
  all-free rates/LR mixture and held rates are not proved here.

- **tlambda (six rows).** The new theorem proves Q_1(u)=2 Q_2(u);
  thus same location and *double* scale at lambda=2 represent exactly
  the same uniform law as lambda=1. Dossier fitting branch for free
  lambda is capped at one, so lambda=2 is not a second fitted free
  representation on that domain (it is allowed when shape is held).
  When lambda is held at either value this is a uniform moving-endpoint
  problem, not a singular Fisher-information problem; the relevant
  location/width errors are n-rate extreme spacings. For free lambda
  at lambda=1 the fixed-support shape score must be studied along
  endpoint-preserving directions, simultaneously with extreme spacings;
  the endpoint changes are not ordinary quadratic directions.
  Existing `TukeyLambdaConfine` and `TukeyLambdaRank` deal with the
  regular whole-line chart, not the mixed uniform seam at lambda=1.
  Collapse and heavy-tail alternatives and the branch restriction must
  be handled at uniform truth. The held-scale branch is an exception: `AE10TukeyLambda.held_scale_uniform`
  strictly beats every subuniform candidate whenever the true uniform
  support is feasible. The new `TukeyUniformSingular.held_scale_argmax`
  proves shape=1 exactly and reports the full maximizing location
  interval [max X - s, min X + s]. Its two inward location endpoints
  have independent rate-1/(2s) exponential n-scaled errors by
  `held_scale_interval_limit`. There is no unique law for an unspecified
  selection of location from the interval. The analogous held-shape
  and held-scale interval is established by `held_shape_scale_argmax`
  with effective radius s/lambda, for lambda=1 or 2; the same set limit
  applies by substitution. No mixed endpoint/shape localization for
  free scale and shape was completed, but the continuation supplies the held-shape free-scale transfer from uniform endpoints to reported physical coordinates; see below.

## Coverage disposition

“Exact” denotes the entire stated atomic or unidentified experiment (not
a Gaussian coefficient limit); “quotient limit” denotes the full
Gaussian limit on the identified quotient with exact finite-size
identification where applicable. “Nonexistence” is supported by an
existing formal theorem, not a new proof in this task. “Open” means
unfinished; the obstacles above are mathematical proof obligations,
not evidence that the propositions are impossible.

| Family | Regime | Point | Disposition |
|---|---|---|---|
| bbinom | all free | size=0 (design stratum) | Exact: atom; unidentified labels |
| bbinom | all free | size=1 (design stratum) | Quotient limit: root-n Bernoulli; shape aliases |
| bbinom | alpha | size=0 (design stratum) | Exact: atom; unidentified labels |
| bbinom | alpha+size | size=0 (design stratum) | Exact: atom; unidentified labels |
| bbinom | beta | size=0 (design stratum) | Exact: atom; unidentified labels |
| bbinom | beta+size | size=0 (design stratum) | Exact: atom; unidentified labels |
| bbinom | size | size=0 (design stratum) | Exact: atom; unidentified labels |
| bbinom | size | size=1 (design stratum) | Quotient limit: root-n Bernoulli; shape aliases |
| bhatt | all free | a=0 normal member | Open; see family obstacles above |
| bhatt | mu | a=0 normal member | Open; see family obstacles above |
| bhatt | mu+sigma | a=0 normal member | Open; see family obstacles above |
| bhatt | sigma | a=0 normal member | Open; see family obstacles above |
| binom | all free | size=0 (design stratum) | Exact: atom; unidentified labels |
| binom | prob | size=0 (design stratum) | Exact: atom; unidentified labels |
| binom | size | size=0 (design stratum) | Exact: atom; unidentified labels |
| bnbinom | all free | size=beta | Open; see family obstacles above |
| bnbinom | all free | pois [atlas limit 2] | Open; see family obstacles above |
| bnbinom | alpha | size=beta | Open; see family obstacles above |
| cmb | all free | size=0 (design stratum) | Exact: atom; unidentified labels |
| cmb | all free | size=1 (design stratum) | Quotient limit: root-n Bernoulli; shape aliases |
| cmb | nu | size=0 (design stratum) | Exact: atom; unidentified labels |
| cmb | nu+prob | size=0 (design stratum) | Exact: atom; unidentified labels |
| cmb | nu+prob | size=1 (design stratum) | Exact: size recovery (existing fixed-dispersion theorem) |
| cmb | nu+size | size=0 (design stratum) | Exact: atom; unidentified labels |
| cmb | prob | size=0 (design stratum) | Exact: atom; unidentified labels |
| cmb | prob | size=1 (design stratum) | Exact eventual size recovery; dispersion unidentified |
| cmb | prob+size | size=0 (design stratum) | Exact: atom; unidentified labels |
| cmb | prob+size | size=1 (design stratum) | Exact: dispersion unidentified |
| cmb | size | size=0 (design stratum) | Exact: atom; unidentified labels |
| cmb | size | size=1 (design stratum) | Quotient limit: root-n Bernoulli; shape aliases |
| emg | all free | norm [atlas limit 1] | Open; see family obstacles above |
| foldnorm | all free | mu=0 half-normal member | Rate only: n^(1/8) location tightness at any scale; moment nuisance CLT at unit scale |
| foldnorm | sigma | mu=0 half-normal member | Full limit: n^(1/4) location, positive-part Gaussian square root |
| fpareto | min | shifted lnorm; subtract min before fitting [atlas limit 6] | Open; see family obstacles above |
| gb2 | all free | lnorm [atlas limit 6] | Open; see family obstacles above |
| genbeta | all free | shape2=1 | Nonexistence: existing unboundedness theorem |
| genbeta | scale | shape2=1 | Open; see family obstacles above |
| genbeta | scale | lgamma [atlas limit 2] | Open; see family obstacles above |
| genbeta | scale+shape2 | shape2=1 | Quotient limit: canonical exact argmax product Gaussian |
| genbeta | scale+shape2 | lgamma [atlas limit 2] | Open; see family obstacles above |
| genbeta | shape2 | shape2=1 | Quotient limit: canonical endpoint/product joint |
| huber | all free | laplace [atlas limit 3] | Open; see family obstacles above |
| nig | all free | norm [atlas limit 2] | Open; see family obstacles above |
| nig | beta+mu | normal with held tilt and location [atlas limit 5] | Open; see family obstacles above |
| nig | mu | norm [atlas limit 4] | Open; see family obstacles above |
| sn | omega | alpha=0 | Quarter-root shape rate proved; signed limit open |
| tlambda | all free | lambda=1 or 2 (uniform representations) | Open; see family obstacles above |
| tlambda | lambda | lambda=1 or 2 (uniform representations) | Full endpoint law, transformed to physical location/scale |
| tlambda | lambda+mu | lambda=1 or 2 (uniform representations) | Full n-rate scale law, transformed minimum of exponential gaps |
| tlambda | lambda+sigma | lambda=1 or 2 (uniform representations) | Exact location interval; n-rate joint set limit |
| tlambda | mu | lambda=1 or 2 (uniform representations) | Open; see family obstacles above |
| tlambda | sigma | lambda=1 or 2 (uniform representations) | Exact shape=1; joint n-rate argmax interval limit on fitted branch |

**Counts after continuation:** 33 rows have an exact/quotient experiment, set
limit, rate proof, or established nonexistence result (with the earlier
qualifications on canonical argmaxes and branches). Of these, the all-free
folded-normal and held-scale skew-normal rows have rate alone for the singular direction, not the full
limit. Nineteen rows remain open. This is not completion of the card.

## New theorem statements (verbatim)

### SingularDiscreteDesign.lean

```lean
theorem binomial_size_zero (p : I) : binomial 0 p = Measure.dirac 0
```

```lean
theorem betaBinomial_size_zero (a b : ℝ) (ha : 0 < a) (hb : 0 < b) :
    (BetaBinomialAtoms.law 0 a b ha hb : Measure ℕ) = Measure.dirac 0
```

```lean
theorem cmb_size_zero (η ν : ℝ) : CMBAtoms.lawNat 0 η ν = Measure.dirac 0
```

```lean
theorem atom_parameter_argmax {E Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} (s : IIDSample P (Measure.dirac (0 : ℕ)))
    (law : E → ProbabilityMeasure ℕ) (D : Set E) {p : E}
    (hp : p ∈ D) (htruth : (law p : Measure ℕ) = Measure.dirac 0) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n → ∀ q ∈ D,
      IsMaxOn (fun z ↦ Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law z))
        D q ↔ (law q : Measure ℕ) = Measure.dirac 0
```

```lean
theorem betaBinomial_binary (a b : ℝ) (ha : 0 < a) (hb : 0 < b) :
    (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ) =
      binomial 1 ⟨a/(a+b), ⟨by positivity, (div_le_one (add_pos ha hb)).2 (by linarith)⟩⟩
```

```lean
theorem binary_no_leakage {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) (h0 : ∃ i, x i = 0) (h1 : ∃ i, x i = 1)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (μ : ProbabilityMeasure ℕ) (hm : IsMaxOn (Lattice.massLikelihood x) C μ) :
    (μ : Measure ℕ).real {0} + (μ : Measure ℕ).real {1} = 1
```

```lean
theorem binary_excludes_third_cell {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) (h0 : ∃ i, x i = 0) (h1 : ∃ i, x i = 1)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (μ : ProbabilityMeasure ℕ) (hm : IsMaxOn (Lattice.massLikelihood x) C μ) :
    (μ : Measure ℕ).real {2} = 0
```

```lean
theorem cmb_binary_size_exact {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) (h0 : ∃ i, x i = 0) (h1 : ∃ i, x i = 1)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (N : ℕ) (η ν : ℝ)
    (hm : IsMaxOn (Lattice.massLikelihood x) C
      (⟨CMBAtoms.lawNat N η ν,inferInstance⟩ : ProbabilityMeasure ℕ)) :
    N = 1
```

```lean
theorem binary_mass_log {n : ℕ} (x : Fin n → ℕ) (hx : ∀ i, x i ≤ 1)
    (p : EuclideanSpace ℝ (Fin 1)) (hp : p ∈ ExpFamily.Binom.domain) :
    Lattice.massLikelihood x
      (⟨ExpFamily.Binom.law 1 p hp,by unfold ExpFamily.Binom.law; infer_instance⟩ :
        ProbabilityMeasure ℕ) =
      Real.exp (finLogLikelihood (ExpFamily.Binom.logDensity 1) x p)
```

```lean
theorem binary_quotient_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {r : EuclideanSpace ℝ (Fin 1)} (hr : r ∈ ExpFamily.Binom.domain)
    (sample : IIDSample P (ExpFamily.Binom.law 1 r hr))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (fit : ℕ → Ω → ProbabilityMeasure ℕ)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hprob : ∀ n ω, m.estimate n ω 0 = (fit n ω : Measure ℕ).real {1})
    (hfit : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)) C (fit n ω)})
      atTop (𝓝 0)) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 1 / (r 0 * (1-r 0))))
```

```lean
theorem betaBinomial_binary_size_exact {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) (h0 : ∃ i, x i = 0) (h1 : ∃ i, x i = 1)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (N : ℕ) (a b : ℝ) (ha : 0 < a) (hb : 0 < b)
    (hm : IsMaxOn (Lattice.massLikelihood x) C (BetaBinomialAtoms.law N a b ha hb)) :
    N = 1
```

```lean
theorem betaBinomial_binary_covers (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ a b : ℝ, ∃ ha : 0 < a, ∃ hb : 0 < b,
      (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ) = binomial 1 p
```

```lean
theorem cmb_binary_covers (ν : ℝ) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ η : ℝ, CMBAtoms.lawNat 1 η ν = binomial 1 p
```

### SingularAliases.lean

```lean
theorem genBeta_ridge {n : ℕ} (x : Fin n → ℝ) (hx : ∀ i, 0 < x i)
    {b p c p' c' : ℝ} (hb : 0 < b) (hp : 0 < p) (hc : 0 < c)
    (hp' : 0 < p') (hc' : 0 < c') (hprod : p*c = p'*c') :
    UnivariateML.Endpoint2GeneralizedBeta.logLik x b p 1 c =
      UnivariateML.Endpoint2GeneralizedBeta.logLik x b p' 1 c'
```

```lean
theorem tukey_uniform_alias (u : ℝ) (_hu : u ∈ Icc 0 1) :
    UnivariateML.TLHeldScale.Q 1 u = 2 * UnivariateML.TLHeldScale.Q 2 u
```

```lean
theorem foldnorm_score_zero (x : ℝ) (p : Foldnorm.Parameter) (h : p 0 = 0) :
    Foldnorm.score x p 0 = 0
```

```lean
theorem foldnorm_information_zero_row (p : Foldnorm.Parameter) (h : p 0 = 0)
    (j : Fin 2) : Foldnorm.information p 0 j = 0
```

```lean
theorem foldnorm_scale_score (x : ℝ) (p : Foldnorm.Parameter) (h : p 0 = 0) :
    Foldnorm.score x p 1 = -(p 1)⁻¹ + x^2/(p 1)^3
```

```lean
theorem foldnorm_location_curvature (x : ℝ) (p : Foldnorm.Parameter)
    (h : p 0 = 0) (hs : 0 < p 1) :
    Foldnorm.hessianMatrix x p 0 0 = Foldnorm.score x p 1 / p 1
```

```lean
theorem foldnorm_information_scale_pos (p : Foldnorm.Parameter)
    (h : p 0 = 0) (hs : 0 < p 1) : 0 < Foldnorm.information p 1 1
```

```lean
theorem skewNormal_held_scale_relation (p : EuclideanSpace ℝ (Fin 3)) :
    (Singular.SkewNormal.toCentered p 1)^2 *
      (1+(Singular.SkewNormal.tOfAlpha (p 2))^2) = (p 1)^2
```

### BNBinomSingularChart.lean

```lean
theorem step_chart (m a d : ℝ) (j : ℕ) :
    BNBinomOrdered.step (m-d,a,m+d) j =
      ((m+j)^2-d^2)/(a+2*m+j)
```

```lean
theorem chart_domain (m a t : ℝ) (ht : 0 ≤ t) :
    (m-sqrt t,a,m+sqrt t) ∈ BNBinomOrdered.domain ↔
      0 < a ∧ 0 < m ∧ t < m^2
```

```lean
theorem step_squared_chart (m a t : ℝ) (ht : 0 ≤ t) (j : ℕ) :
    BNBinomOrdered.step (m-sqrt t,a,m+sqrt t) j =
      ((m+j)^2-t)/(a+2*m+j)
```

### TukeyUniformSingular.lean

```lean
theorem held_scale_argmax {m s : ℝ} (hs : 0 < s)
    (sample : IIDSample P (uniformLaw (m-s) (m+s))) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n → ∀ l a : ℝ,
      (∃ p : Fin n → ℝ, (l,a,p) ∈ UnivariateML.TLHeldScale.fittedGraph
          (fun i : Fin n ↦ sample.obs i ω) s ∧
        IsMaxOn (UnivariateML.TLHeldScale.fittedLikelihood s)
          (UnivariateML.TLHeldScale.fittedGraph (fun i : Fin n ↦ sample.obs i ω) s)
          (l,a,p)) ↔
      l = 1 ∧ a ∈ Icc (sampleMax sample n ω-s) (sampleMin sample n ω+s)
```

```lean
theorem held_scale_interval_limit {m s : ℝ} (hs : 0 < s)
    (sample : IIDSample P (uniformLaw (m-s) (m+s))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*s by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*(sampleMin sample n ω+s-m), (n:ℝ)*(m-(sampleMax sample n ω-s))))
      atTop id (fun _ ↦ P) ((expMeasure (1/(2*s))).prod (expMeasure (1/(2*s))))
```

```lean
theorem held_shape_scale_argmax {m s l : ℝ} (hs : 0 < s)
    (hl : l = 1 ∨ l = 2)
    (sample : IIDSample P (uniformLaw (m-s/l) (m+s/l))) :
    ∀ n : ℕ, 0 < n → ∀ ω a,
      (∃ p : Fin n → ℝ, (a,p) ∈ UnivariateML.LocScaleTukeyLambda.heldScaleGraph
          (fun i : Fin n ↦ sample.obs i ω) l s ∧
        IsMaxOn (UnivariateML.LocScaleTukeyLambda.graphLikelihood l s)
          (UnivariateML.LocScaleTukeyLambda.heldScaleGraph
            (fun i : Fin n ↦ sample.obs i ω) l s) (a,p)) ↔
      a ∈ Icc (sampleMax sample n ω-s/l) (sampleMin sample n ω+s/l)
```

### GenBetaSingularRidge.lean

```lean
theorem free_endpoint_argmax {b r : ℝ} (hb : 0 < b)
    (s : IIDSample P (powerLaw b r)) {n : ℕ} (hn : 2 ≤ n)
    (hr : 0 < r) :
    ∀ᵐ ω ∂P, ∀ u : ℝ × ℝ × ℝ,
      u ∈ Ici (sampleMax s n ω) ×ˢ UnivariateML.Beta.domain →
      (IsMaxOn (fun v : ℝ × ℝ × ℝ ↦ logLik (fun i : Fin n ↦ s.obs i ω)
          v.1 v.2.1 1 v.2.2)
          (Ici (sampleMax s n ω) ×ˢ UnivariateML.Beta.domain) u ↔
        (u.1,u.2.1*u.2.2) = powerFit s n ω)
```

```lean
theorem held_rate_argmax {b r : ℝ} (hb : 0 < b) (hr : 0 < r)
    (s : IIDSample P (powerLaw b r)) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n → ∀ u : ℝ × ℝ, u ∈ UnivariateML.Beta.domain →
      (IsMaxOn (fun v : ℝ × ℝ ↦ logLik (fun i : Fin n ↦ s.obs i ω)
          b v.1 1 v.2) UnivariateML.Beta.domain u ↔
        u.1*u.2 = heldRate hb s n ω)
```

```lean
theorem held_rate_limit {b r : ℝ} (hb : 0 < b) (hr : 0 < r)
    (s : IIDSample P (powerLaw b r)) :
    TendstoInDistribution (rootNError (heldRate hb s) r)
      atTop id (fun _ ↦ P) (gaussianReal 0 (r^2).toNNReal)
```

```lean
theorem free_endpoint_limit {b r : ℝ} (hb : 0 < b) (hr : 0 < r)
    (s : IIDSample P (powerLaw b r)) :
    let := isProbabilityMeasure_expMeasure (div_pos hr hb)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(b-(powerFit s n ω).1),
      sqrt n*((powerFit s n ω).2-r))) atTop id (fun _ ↦ P)
      ((expMeasure (r/b)).prod (gaussianReal 0 (r^2).toNNReal))
```

## Validation

Each new module passed the specified single-thread `lake env lean` check.
The first successful discrete check was 3.60 s wall / 2,090,024 KiB
peak RSS (subsequent checks included more theorems). Timings of the
successful module builds, as logged by Lake:

| New module | Lake build wall time |
|---|---:|
| SingularDiscreteDesign | 2.9 s |
| SingularAliases | 1.7 s |
| BNBinomSingularChart | 1.6 s |
| TukeyUniformSingular | 1.7 s |
| GenBetaSingularRidge | 2.5 s |

The initial aggregate build failed because the temporary imports were
appended after the root module's final `end`; the imports were corrected
to the import prefix. The subsequent aggregate builds succeeded.
The final aggregate command with all five temporary imports was

```text
/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
Build completed successfully (10020 jobs).
Elapsed wall time: 9.63 s
Maximum resident set size: 1744144 KiB
Exit status: 0
```

No Mathlib rebuild, C++/R/JS build, board edit, or commit.
The temporary imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` succeeded.
All five new source files contain no `sorry`, `admit`, `axiom` or
`native_decide`.


## Continuation — checked mathematical results

All new work is in seven additional family modules. The aggregate root already
included the five modules from the original tranche; the continuation imports
were temporary. No modifications were made to existence modules, shared
asymptotic machinery, the coverage CSV, or the board.

### CMB: held probability, binary design

`CMBHeldProbabilityBinary.third_cell_bound` proves
(Q(2)\ge \exp(2\eta)Q(0)) for every size at least two, all nonnegative
dispersion (including the zero-dispersion closure), at fixed log odds.
If the first two cell probabilities approach the true Bernoulli probabilities,
then the third probability is bounded below by a positive constant, contradicting
the probability sum. `larger_size_separation` gives the explicit uniform
gap min(P(0)/2, exp(2 eta)P(0)/8), and `size_exact` invokes the existing
uniform finite-support recovery theorem. Atom size zero is excluded by its
zero mass at the occupied one cell. This closes the final CMB target:
eventually exactly size one, and dispersion completely unidentified. No
numerical rate for dispersion exists. This theorem does not assume a bound
on the candidate integer size or dispersion.

### Tukey lambda: held uniform shapes

The new `TukeyHeldUniformLimits` module proves the exact relationship of the
actual quantile graph likelihood to the uniform endpoint likelihood. For
lambda=1 or 2, endpoints are (mu-sigma/lambda, mu+sigma/lambda) and the
inverse is ((lower+upper)/2, lambda*(upper-lower)/2). The finite-data
argmax is the tight sample interval when both nuisance parameters are free.
When location is held, the radius is the maximum absolute residual, and
the candidate likelihood is strictly decreasing in positive scale.
This excludes all scale-to-infinity and location escapes directly on
the uniform stratum; positivity of sample span excludes collapse.
No ordinary Fisher information is appropriate in moving endpoint directions.

`free_location_scale_limit` gives the exact joint n-rate law of
(location error, inward scale error), the linear image of independent
exponentials with rate lambda/(2 sigma):
((E_1-E_2)/2, \lambda(E_1+E_2)/2).
`held_location_scale_limit` gives the inward scale error limit
lambda min(E1,E2), equivalently an exponential of rate 1/sigma.
The statements are for the canonical finite-data maximizing estimates,
with the exact argmax identification separately proved. This closes
the held-lambda and held-lambda+mu rows. The two mixed free-shape/free-scale
rows still require moving-endpoint and shape localization.

### Folded normal: symmetry, both target rows

`FoldnormSymmetryExpansion` establishes a uniform real Taylor bound
for T(z)=1-2/(1+exp(2z)):
```text
|T(z)-z+z^3/3| <= 256 |z|^5
|T(z)-z+z^3/3-2z^5/15+17z^7/315| <= 4063232 |z|^9.
```
The bounds follow by differentiating the polynomial recurrence
T'=1-T² through orders five and nine; all derivative bounds are global,
using |T|<=1. This is an actual sample-score calculation, not a postulated
LAN remainder.

With scale held at one, dividing the positive location score equation
by location gives
```text
| (sum (x_i^2-1)) - m^2/3 sum x_i^4 |
    <= 256 m^4 sum |x_i|^6.
```
At a zero-location maximizer, the second-moment score must be nonpositive
(`zero_max_score_nonpos`), by showing positive derivative on a small
interval otherwise. The unified positive-part residual is established
by `held_positive_part_bound`. Existing global folded-normal confinement
and compact separation restrict to the fixed-scale slice through an
isometric chart; no assumed consistency. Fourth and sixth moments
converge almost surely to 3 and 15. The actual centered second-moment
score has a variance-two CLT proved in `score_clt`; these facts and
the deterministic inequality give quarter-root tightness, then a
vanishing residual on the squared-location scale.

The full conclusion at any positive held scale is
`held_location_limit_scaled`: n^(1/4) mu_hat converges to
sigma sqrt(max(0,Z)), Z~N(0,2). The original location information is zero;
the squared-location score is (x²-sigma²)/(2 sigma⁴), with information
1/(2 sigma⁴). Exact data scaling transfers both the law and the sample
likelihood. The zero-location face and nonzero location alternatives
are both in the maximizing domain; the theorem needs only measurable
estimators maximizing with probability tending to one.

With scale free, `allFree_variance_profile` proves the exact score
identity n(sigma_hat²+mu_hat²)=sum X_i² at every successful fit with
positive scale, including mu_hat=0. Substituting this identity into the
seventh-order odd score expansion yields `allFree_shape_equation`.
In the notation t=mu², v=sigma² and sample means M_j,
```text
|v^6 - M4*v^4/3 + 2*t*M6*v^2/15 - 17*t^2*M8/315|
  <= 4063232*t^3*M10/v^2.
```
At the exact unit normal moments, after setting v=1-t, the polynomial
equals -2*t²/3 -14*t³+14*t⁴-6*t⁵+t⁶, bounded above by -2*t²/3
for 0<=t<=1. The deterministic inequality `allFree_deterministic_rate`
bounds mu⁴ by 2000 times the largest of the second, fourth, sixth and
eighth sample moment discrepancies in a sufficiently small neighborhood
of truth, with finite tenth-moment bound. All these discrepancies have
root-n tightness from their actual finite Gaussian moments; the tenth
moment converges almost surely to 945. Consistency handles entry into
the neighborhood. `allFree_eighth_rate_scaled` proves n^(1/8) location
tightness for every positive half-normal scale. The second moment
coordinate has an exact sample-moment representation and the unit-scale
root-n N(0,2) limit (`allFree_second_moment_limit`). In original
coordinates the scale is not generally root-n, because it absorbs mu².
The fourth-power limit distribution, including the sign condition for
the profiled fourth-moment score when location is zero, is not proved.
Thus this row is closed at rate level only.

### BNB equal finite labels: quotient rank

`BNBinomSingularRank.step_direction_deriv` and
`quotient_direction_injective` establish the actual Jacobian rank of
the first three adjacent mass ratios in the squared-contrast chart.
For directions (u,v,w) in (label mean, alpha, contrast²), the numerator
of the directional derivative at equality is
(-v z²+(2u(alpha+m)-w)z-w(alpha+m)), z=m+j.
Its vanishing at three successive integers forces all three directions
to vanish, including on the slice with alpha held. This removes one
rank obstruction from the two equal-label rows but does not establish
the full Fisher identity or face LAN: the normalizing mass in the
squared-contrast chart still needs a twice-differentiable extension and
an integrable common envelope. The ordered-domain confinement already
holds at the seam. No asymptotic rate or law is asserted for these rows.

### Huber Laplace window

`HuberLaplaceWindow.loss_window_identity` identifies the exact compact
window perturbation after scaling to effective Laplace scale. With
a=epsilon², bump(a,z)=(a-|z|)²/(2a) on |z|<=a, zero outside. It has
height a/2 and width 2a, and the squared positive-half Lebesgue mass is
exactly a³/20 (`bump_square_integral`). The positive-half unit-Laplace
weighted squared mass is between exp(-a)*a³/40 and a³/40
(`weighted_window_bounds`). This verifies the cubic-window order
behind the epsilon^6 squared metric prediction; it is not a normalized
Hellinger expansion or an MLE limiting process theorem. The remaining
normalizer correction, joint nuisance empirical process at shrinking
width and global localization at Laplace truth are still open.

### Generalized beta log-gamma face

`GenBetaGammaFaceChart.log_kernel_identity` proves the exact identity
log(1-exp(-a*y)) = log a + log y - a*y/2 +
log(sinh(a*y/2)/(a*y/2)) and correction_even proves its even symmetry.
Thus the linear term in a is absorbed into the effective rate
r+(q-1)a/2; the remaining correction is even and cancels identically at
q=1 (`unit_shape_exact`). The normalized family at q=1 is the exact
exponential product ridge already analyzed by the previous tranche,
rather than a nonzero higher-order score. For q!=1, a joint mean
expansion including the normalizer, the uniform gamma-tail remainder,
and localization at the appropriate trace are still not formalized.

### NIG normal apex, held-coordinate geometry

`NIGNormalConeChart` formalizes the mean c, variance v, and shape A,B
relations at finite parameters with gamma²=alpha²-beta².
In the moment chart, B>0, A²+B=1/(delta*gamma), and the exact constraints are
```text
A = beta sqrt(v) B
(c-mu)(A²+B) = sqrt(v) A
(c-mu)(1 + beta² v B) = beta v.
```
The first and third relations are especially important for held beta
and mu: the effective shape direction is one-dimensional and the
normal nuisance law satisfies c-mu=beta*v. For held mu alone, at a
finite normal trace the second relation couples A and B to first order;
it is not the unrestricted half-plane. This verifies the curved
held-coordinate equations needed before local tangent/cone projection.
The joint local log-density expansion at B=0 (including the Bessel
remainder and alternate trace domination), Fisher information and
constrained argmax law remain unproved.

## Continuation theorem statements (verbatim)

### CMBHeldProbabilityBinary.lean

```lean
theorem third_cell_bound (η ν : ℝ) (hv : 0 ≤ ν) (N : ℕ) (hN : 2 ≤ N) :
    exp (2*η)*(lawNat N η ν).real {0} ≤ (lawNat N η ν).real {2}
```

```lean
theorem larger_size_separation (η : ℝ) :
    ∃ δ > 0, ∀ N ≥ 2, ∀ ν ≥ 0, ∃ k ∈ Finset.Iic (1:ℕ),
      δ ≤ |(lawNat N η ν).real {k}-(lawNat 1 η 0).real {k}|
```

```lean
theorem size_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (η ν : ℝ) (sample : IIDSample P (lawNat 1 η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ N : ℕ, N ≠ 1 → ∀ v ≥ 0,
      Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)
        (⟨lawNat N η v,inferInstance⟩ : ProbabilityMeasure ℕ) <
      Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)
        (⟨lawNat 1 η ν,inferInstance⟩ : ProbabilityMeasure ℕ)
```

### TukeyHeldUniformLimits.lean

```lean
theorem endpoints_physical {l : ℝ} (hl : l ≠ 0) (e : ℝ × ℝ) :
    endpoints l (physical l e) = e
```

```lean
theorem physical_endpoints {l : ℝ} (hl : l ≠ 0) (p : ℝ × ℝ) :
    physical l (endpoints l p) = p
```

```lean
theorem uniform_graph_likelihood {n : ℕ} (x : Fin n → ℝ) {l : ℝ}
    (hl : l=1 ∨ l=2) (p : ℝ × ℝ) (hs : 0 < p.2) (u : Fin n → ℝ)
    (hu : (p.1,u) ∈ heldScaleGraph x l p.2) :
    graphLikelihood l p.2 (p.1,u) = Uniform.likelihood x (endpoints l p)
```

```lean
theorem free_location_scale_argmax {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l : ℝ} (hl : l=1 ∨ l=2) (hspan : sampleMin hn x < sampleMax hn x)
    (p : ℝ × ℝ) (hp : 0 < p.2) (u : Fin n → ℝ)
    (hu : (p.1,u) ∈ heldScaleGraph x l p.2) :
    (∀ q : ℝ × ℝ, 0 < q.2 → ∀ v : Fin n → ℝ,
        (q.1,v) ∈ heldScaleGraph x l q.2 →
        graphLikelihood l q.2 (q.1,v) ≤ graphLikelihood l p.2 (p.1,u)) ↔
      p = physical l (sampleMin hn x,sampleMax hn x)
```

```lean
theorem held_location_argmax {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l : ℝ} (hl : l=1 ∨ l=2) (m s : ℝ) (hs : 0 < s)
    (hres : 0 < max (m-sampleMin hn x) (sampleMax hn x-m))
    (u : Fin n → ℝ) (hu : (m,u) ∈ heldScaleGraph x l s) :
    (∀ t > 0, ∀ v : Fin n → ℝ, (m,v) ∈ heldScaleGraph x l t →
      graphLikelihood l t (m,v) ≤ graphLikelihood l s (m,u)) ↔
    s = l*max (m-sampleMin hn x) (sampleMax hn x-m)
```

```lean
theorem free_location_scale_limit {l m s : ℝ} (hl : 0 < l) (hs : 0 < s)
    (sample : IIDSample P (uniformLaw (m-s/l) (m+s/l))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*(s/l) by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((physical l (sampleMin sample n ω,sampleMax sample n ω)).1-m),
       (n:ℝ)*(s-(physical l (sampleMin sample n ω,sampleMax sample n ω)).2)))
      atTop id (fun _ ↦ P)
      (((expMeasure (1/(2*(s/l)))).prod (expMeasure (1/(2*(s/l))))).map
        (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,l*(z.1+z.2)/2)))
```

```lean
theorem held_location_scale_limit {l m s : ℝ} (hl : 0 < l) (hs : 0 < s)
    (sample : IIDSample P (uniformLaw (m-s/l) (m+s/l))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*(s/l) by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      (n:ℝ)*(s-l*max (m-sampleMin sample n ω) (sampleMax sample n ω-m)))
      atTop id (fun _ ↦ P)
      (((expMeasure (1/(2*(s/l)))).prod (expMeasure (1/(2*(s/l))))).map
        (fun z : ℝ×ℝ ↦ l*min z.1 z.2))
```

### FoldnormSymmetryExpansion.lean

```lean
theorem T_zero : T 0 = 0
```

```lean
theorem T_smooth : ContDiff ℝ 5 T
```

```lean
theorem D2_deriv (z : ℝ) : HasDerivAt (fun y ↦ 1-(T y)^2) (D2 z) z
```

```lean
theorem D3_deriv (z : ℝ) : HasDerivAt D2 (D3 z) z
```

```lean
theorem D4_deriv (z : ℝ) : HasDerivAt D3 (D4 z) z
```

```lean
theorem D5_deriv (z : ℝ) : HasDerivAt D4 (D5 z) z
```

```lean
theorem iterated_T : iteratedDeriv 1 T = (fun z ↦ 1-(T z)^2) ∧
    iteratedDeriv 2 T = D2 ∧ iteratedDeriv 3 T = D3 ∧
    iteratedDeriv 4 T = D4 ∧ iteratedDeriv 5 T = D5
```

```lean
theorem D5_bound (z : ℝ) : |D5 z| ≤ 256
```

```lean
theorem T_remainder_nonneg (z : ℝ) (hz : 0 ≤ z) :
    |T z-z+z^3/3| ≤ 256*z^5
```

```lean
theorem T_remainder (z : ℝ) : |T z-z+z^3/3| ≤ 256*|z|^5
```

```lean
theorem scaled_score_expansion {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hm : 0 < m) :
    |(∑ i, (x i*T (m*x i)/m-1)) -
      ((∑ i, ((x i)^2-1)) - m^2/3*(∑ i, (x i)^4))| ≤
      256*m^4*(∑ i, |x i|^6)
```

```lean
theorem positive_root_bound {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hm : 0 < m)
    (hroot : ∑ i, (x i*T (m*x i)/m-1) = 0) :
    |(∑ i, ((x i)^2-1)) - m^2/3*(∑ i, (x i)^4)| ≤
      256*m^4*(∑ i, |x i|^6)
```

```lean
theorem held_log_deriv (x m : ℝ) :
    HasDerivAt (fun t ↦ logDensity x (point t)) (x*T (m*x)-m) m
```

```lean
theorem held_score_root {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hm : 0 < m)
    (hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) m) :
    ∑ i, (x i*T (m*x i)/m-1) = 0
```

```lean
theorem held_deterministic_rate {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (m : ℝ) (hm : 0 ≤ m)
    (hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) m)
    (h4 : (n:ℝ) ≤ ∑ i, (x i)^4)
    (h6 : ∑ i, |x i|^6 ≤ 32*(n:ℝ))
    (hsmall : m^2 ≤ 1/49152) :
    (n:ℝ)*m^2 ≤ 6*|∑ i, ((x i)^2-1)|
```

```lean
theorem point_isometry : Isometry point
```

```lean
theorem even_moment (k : ℕ) :
    (∫ x, x^(2*k) ∂law (point 0)) = ∫ x, x^(2*k) ∂gaussianReal 0 1
```

```lean
theorem moment2 : (∫ x, x^2 ∂law (point 0))=1
```

```lean
theorem moment4 : (∫ x, x^4 ∂law (point 0))=3
```

```lean
theorem moment6 : (∫ x, |x|^6 ∂law (point 0))=15
```

```lean
theorem held_consistent (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (point t)) (Ici 0) m) :
    Consistent P m.estimate 0
```

```lean
theorem score_clt (sample : IIDSample P (law (point 0))) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (sqrt (n:ℝ))⁻¹ *
      ∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1)) atTop id (fun _ ↦ P) (gaussianReal 0 2)
```

```lean
theorem score_tight (sample : IIDSample P (law (point 0))) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ (sqrt (n:ℝ))⁻¹ *
      ∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1))
```

```lean
theorem held_quarter_rate (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (point t)) (Ici 0) m) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ sqrt (sqrt (n:ℝ))*m.estimate n ω)
```

```lean
theorem normalized_law {σ : ℝ} (hs : 0 < σ) :
    (law (pointAt σ 0)).map (fun x : ℝ ↦ σ⁻¹*x) = law (point 0)
```

```lean
theorem normalized_logDensity {σ : ℝ} (hs : 0 < σ) (x m : ℝ) :
    logDensity (σ⁻¹*x) (point (σ⁻¹*m)) =
      logDensity x (pointAt σ m)+log σ
```

```lean
theorem held_quarter_rate_scaled {σ : ℝ} (hs : 0 < σ)
    (sample : IIDSample P (law (pointAt σ 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (pointAt σ t)) (Ici 0) m) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ sqrt (sqrt (n:ℝ))*m.estimate n ω)
```

```lean
theorem zero_max_score_nonpos {n : ℕ} (x : Fin n → ℝ)
    (hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) 0) :
    ∑ i, ((x i)^2-1) ≤ 0
```

```lean
theorem held_positive_part_bound {n : ℕ} (x : Fin n → ℝ) (m : ℝ)
    (hm : 0 ≤ m) (hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) m) :
    |m^2/3*(∑ i, (x i)^4)-max 0 (∑ i, ((x i)^2-1))| ≤
      256*m^4*(∑ i, |x i|^6)
```

```lean
theorem held_squared_limit (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (point t)) (Ici 0) m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt (n:ℝ)*(m.estimate n ω)^2)
      atTop (fun z ↦ max 0 z) (fun _ ↦ P) (gaussianReal 0 2)
```

```lean
theorem held_location_limit (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (point t)) (Ici 0) m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt (sqrt (n:ℝ))*m.estimate n ω)
      atTop (fun z ↦ sqrt (max 0 z)) (fun _ ↦ P) (gaussianReal 0 2)
```

```lean
theorem held_location_limit_scaled {σ : ℝ} (hs : 0 < σ)
    (sample : IIDSample P (law (pointAt σ 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (pointAt σ t)) (Ici 0) m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt (sqrt (n:ℝ))*m.estimate n ω)
      atTop (fun z ↦ σ*sqrt (max 0 z)) (fun _ ↦ P) (gaussianReal 0 2)
```

```lean
theorem D6_deriv (z : ℝ) : HasDerivAt D5 (D6 z) z
```

```lean
theorem D7_deriv (z : ℝ) : HasDerivAt D6 (D7 z) z
```

```lean
theorem D8_deriv (z : ℝ) : HasDerivAt D7 (D8 z) z
```

```lean
theorem D9_deriv (z : ℝ) : HasDerivAt D8 (D9 z) z
```

```lean
theorem iterated_T_high : iteratedDeriv 6 T = D6 ∧ iteratedDeriv 7 T = D7 ∧
    iteratedDeriv 8 T = D8 ∧ iteratedDeriv 9 T = D9
```

```lean
theorem D9_bound (z : ℝ) : |D9 z| ≤ 4063232
```

```lean
theorem T_high_remainder_nonneg (z : ℝ) (hz : 0 ≤ z) :
    |T z-z+z^3/3-2*z^5/15+17*z^7/315| ≤ 4063232*z^9
```

```lean
theorem T_high_remainder (z : ℝ) :
    |T z-z+z^3/3-2*z^5/15+17*z^7/315| ≤ 4063232*|z|^9
```

```lean
theorem score_location_deriv (x m s : ℝ) (hs : 0 < s) :
    HasDerivAt (fun t ↦ logDensity x (pointAt s t)) ((x*T (m*x/s^2)-m)/s^2) m
```

```lean
theorem score_scale_deriv (x m s : ℝ) (hs : 0 < s) :
    HasDerivAt (fun t ↦ logDensity x (pointAt t m))
      (-s⁻¹+(x^2+m^2-2*m*x*T (m*x/s^2))/s^3) s
```

```lean
theorem allFree_variance_profile {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m s : ℝ)
    (hm : 0 ≤ m) (hs : 0 < s)
    (hmax : IsMaxOn (fun p ↦ ∑ i, logDensity (x i) p) domain (pointAt s m)) :
    (n:ℝ)*(s^2+m^2) = ∑ i, (x i)^2
```

```lean
theorem allFree_shape_equation {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (m s : ℝ) (hm : 0 < m) (hs : 0 < s)
    (hmax : IsMaxOn (fun p ↦ ∑ i, logDensity (x i) p) domain (pointAt s m)) :
    |(n:ℝ)*s^12-s^8/3*(∑ i, (x i)^4)+2*m^2*s^4/15*(∑ i, (x i)^6)-
      17*m^4/315*(∑ i, (x i)^8)| ≤ 4063232*m^6/s^4*(∑ i, |x i|^10)
```

```lean
theorem normal_profile_polynomial (t : ℝ) (ht : t ∈ Icc 0 1) :
    (1-t)^6-(1-t)^4+2*t*(1-t)^2-17/3*t^2 ≤ -(2/3)*t^2
```

```lean
theorem power_lipschitz_two (k : ℕ) (a b : ℝ) (ha : a ∈ Icc 0 2) (hb : b ∈ Icc 0 2) :
    |a^k-b^k| ≤ (k:ℝ)*2^k*|a-b|
```

```lean
theorem allFree_deterministic_rate {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (m s d : ℝ) (hm : 0 ≤ m) (hs : 0 < s)
    (hmax : IsMaxOn (fun p ↦ ∑ i, logDensity (x i) p) domain (pointAt s m))
    (hs2 : s^2 ∈ Icc (1/4:ℝ) 2) (hd : 0 ≤ d)
    (h2 : |(n:ℝ)⁻¹*(∑ i, (x i)^2)-1| ≤ d)
    (h4 : |(n:ℝ)⁻¹*(∑ i, (x i)^4)-3| ≤ d)
    (h6 : |(n:ℝ)⁻¹*(∑ i, (x i)^6)-15| ≤ d)
    (h8 : |(n:ℝ)⁻¹*(∑ i, (x i)^8)-105| ≤ d)
    (h10 : (n:ℝ)⁻¹*(∑ i, |x i|^10) ≤ 2000)
    (hsmall : m^2 ≤ 1/1000000000000) :
    m^4 ≤ 2000*d
```

```lean
theorem even_integrable (k : ℕ) : Integrable (fun x : ℝ ↦ x^(2*k)) (law (point 0))
```

```lean
theorem moment6_plain : (∫ x, x^6 ∂law (point 0))=15
```

```lean
theorem moment8 : (∫ x, x^8 ∂law (point 0))=105
```

```lean
theorem moment10 : (∫ x, |x|^10 ∂law (point 0))=945
```

```lean
theorem moment_tight (sample : IIDSample P (law (point 0))) (k : ℕ) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ (sqrt (n:ℝ))⁻¹ *
      ((∑ i ∈ Finset.range n, (sample.obs i ω)^(2*k)) -
        (n:ℝ)*(∫ x, x^(2*k) ∂law (point 0))))
```

```lean
theorem allFree_eighth_rate (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ sqrt (sqrt (sqrt (n:ℝ)))*(m.estimate n ω 0))
```

```lean
theorem allFree_normalized_log {σ : ℝ} (hs : 0 < σ) (x : ℝ) (p : Parameter)
    (hp : p ∈ domain) :
    logDensity (σ⁻¹*x) (σ⁻¹ • p) = logDensity x p+log σ
```

```lean
theorem scaled_mem {σ : ℝ} (hs : 0 < σ) {p : Parameter} (hp : p ∈ domain) :
    σ • p ∈ domain
```

```lean
theorem allFree_eighth_rate_scaled {σ : ℝ} (hs : 0 < σ)
    (sample : IIDSample P (law (pointAt σ 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ sqrt (sqrt (sqrt (n:ℝ)))*(m.estimate n ω 0))
```

```lean
theorem allFree_second_moment_limit (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt (n:ℝ)*
      ((m.estimate n ω 0)^2+(m.estimate n ω 1)^2-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 2)
```

### BNBinomSingularRank.lean

```lean
theorem step_direction_deriv (m a u v w : ℝ) (hm : 0 < m) (ha : 0 < a) (j : ℕ) :
    HasDerivAt (fun h : ℝ ↦ ((m+h*u+j)^2-h*w)/(a+h*v+2*(m+h*u)+j))
      (stepDirection m a u v w j) 0
```

```lean
theorem quotient_direction_injective {m a u v w : ℝ} (hm : 0 < m) (ha : 0 < a)
    (h0 : stepDirection m a u v w 0 = 0)
    (h1 : stepDirection m a u v w 1 = 0)
    (h2 : stepDirection m a u v w 2 = 0) :
    u = 0 ∧ v = 0 ∧ w = 0
```

### HuberLaplaceWindow.lean

```lean
theorem loss_window_identity {ε : ℝ} (hε : 0 < ε) (z : ℝ) :
    rho ε (z/ε) = |z|-ε^2/2+bump (ε^2) z
```

```lean
theorem bump_nonneg {a : ℝ} (ha : 0 < a) (z : ℝ) : 0 ≤ bump a z
```

```lean
theorem bump_le_half {a : ℝ} (ha : 0 < a) (z : ℝ) : bump a z ≤ a/2
```

```lean
theorem bump_scaled {a : ℝ} (ha : 0 < a) (u : ℝ) :
    bump a (a*u) = a*bump 1 u
```

```lean
theorem bump_square_integral {a : ℝ} (ha : 0 < a) :
    (∫ z in (0:ℝ)..a, (bump a z)^2) = a^3/20
```

```lean
theorem weighted_window_bounds {a : ℝ} (ha : 0 < a) :
    exp (-a)*a^3/40 ≤ (∫ z in (0:ℝ)..a, (bump a z)^2*exp (-z)/2) ∧
      (∫ z in (0:ℝ)..a, (bump a z)^2*exp (-z)/2) ≤ a^3/40
```

### GenBetaGammaFaceChart.lean

```lean
theorem correction_even (t : ℝ) : correction (-t) = correction t
```

```lean
theorem log_kernel_identity {a y : ℝ} (ha : 0 < a) (hy : 0 < y) :
    log (1-exp (-a*y)) =
      log a+log y-a*y/2+correction (a*y)
```

```lean
theorem log_shape_factor {a y q r : ℝ} (ha : 0 < a) (hy : 0 < y) :
    -r*y+(q-1)*log (1-exp (-a*y)) =
      -(r+(q-1)*a/2)*y+(q-1)*(log a+log y)+(q-1)*correction (a*y)
```

```lean
theorem unit_shape_exact (a y r : ℝ) :
    -r*y+((1:ℝ)-1)*log (1-exp (-a*y)) = -r*y
```

### NIGNormalConeChart.lean

```lean
theorem B_pos {α δ γ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ) :
    0 < B α δ γ
```

```lean
theorem variance_sqrt {α δ γ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ) :
    sqrt (variance α δ γ) = α*sqrt (δ*γ)/γ^2
```

```lean
theorem held_tilt_relation {α β δ γ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ) :
    A α β δ γ = β*sqrt (variance α δ γ)*B α δ γ
```

```lean
theorem shape_sum {α β δ γ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ)
    (h : α^2=β^2+γ^2) :
    (A α β δ γ)^2+B α δ γ = 1/(δ*γ)
```

```lean
theorem held_location_relation {α β δ γ μ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ)
    (h : α^2=β^2+γ^2) :
    (center β δ γ μ-μ)*((A α β δ γ)^2+B α δ γ) =
      sqrt (variance α δ γ)*A α β δ γ
```

```lean
theorem doubly_held_relation {α β δ γ μ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hγ : 0 < γ)
    (h : α^2=β^2+γ^2) :
    (center β δ γ μ-μ)*(1+β^2*variance α δ γ*B α δ γ) =
      β*variance α δ γ
```

### SkewNormalHeldScaleRate.lean

The held-scale restriction is not the all-free skew-normal experiment. In
centered coordinates the competitive likelihood is globally confined by the
existing skew-normal confinement argument: every point beating truth lies in
the same compact direct-coordinate rectangle with probability tending to one.
The existing expected likelihood gap, local strong quadratic drift and shell
peeling apply without requiring that the competitor maximize over the full
model. We prove centered consistency and root-n boundedness for such competitors.
At a normal truth with direct scale fixed, the exact centered variance constraint
is (s^2(1+\alpha^2)=1+c\alpha^2) in standardized units. Consequently
(\alpha^2\le 4|s-1|/b^2) locally. This gives tightness of
(n^{1/4}\alpha), rather than the all-free (n^{1/6}) rate. Affine
equivariance and the exact inverse chart transfer the result to reported
coordinates at any normal location and positive held scale. The information
in the centered location/scale coordinates is the existing normal information;
the shape score in reported coordinates is collinear with the location score
(rank one). A signed limit needs a higher-order comparison of the two branches
and is not asserted.


```lean
theorem competitive_consistent (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ centeredDomain ∧
      sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w))}) atTop (𝓝 0)) :
    Consistent P m.estimate truth
```


```lean
theorem competitive_rootN (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ centeredDomain ∧
      sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w))}) atTop (𝓝 0)) :
    BoundedInProbability P (rootNError m.estimate truth)
```


```lean
theorem held_truth_mem : truth ∈ heldDomain 1
```


```lean
theorem centered_scale_identity (q : V) (hq : q 1=1) :
    (toCentered q 1)^2*(1+(q 2)^2)=1+c*(q 2)^2
```


```lean
theorem shape_bound (p : V) (hp : p ∈ heldDomain 1)
    (hn : |p 1-1| ≤ b^2/4) :
    (toDirect p 2)^2 ≤ (4/b^2)*|p 1-1|
```


```lean
theorem held_quarter_rate (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    BoundedInProbability P (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 2))
```


```lean
theorem affine_held_mem (ξ : ℝ) {ω : ℝ} (hω : 0 < ω) (p : V) :
    affineParam ξ ω p ∈ heldDomain ω ↔ p ∈ heldDomain 1
```


```lean
theorem held_quarter_rate_affine {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain ω) m) :
    BoundedInProbability P (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 2))
```


```lean
theorem held_quarter_rate_reported {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample directLogDensity {q : V | q 1=ω} m) :
    BoundedInProbability P (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*m.estimate n w 2)
```

## Continuation validation

All eight continuation modules passed individual Lean checks through
`/tmp/umvl-cpu/run4`, with `LEAN_NUM_THREADS=1`. The seven-module aggregate
passed (10,076 jobs, 53.56 s wall, 1,845,500 KiB peak RSS).
The final aggregate including the eighth module passed (10,078 jobs, exit 0,
15.47 s wall, 1,594,572 KiB peak RSS). Incremental module build times:

| Module | Time |
|---|---:|
| CMBHeldProbabilityBinary | 3.6 s |
| TukeyHeldUniformLimits | 3.4 s |
| FoldnormSymmetryExpansion | 29 s |
| BNBinomSingularRank | 3.4 s |
| HuberLaplaceWindow | 2.9 s |
| GenBetaGammaFaceChart | 2.2 s |
| NIGNormalConeChart | 1.0 s |
| SkewNormalHeldScaleRate | 8.4 s |

Per-module peak RSS was not separately captured. Final temporary imports were
removed and `git diff --exit-code dev/lean/Asymptotics.lean` returned zero.
No forbidden proof placeholders were found in the continuation modules.
No commit or board edit was made.

The green builds certify the stated theorems only, not the remaining open
coverage rows. TASK-674 remains incomplete.

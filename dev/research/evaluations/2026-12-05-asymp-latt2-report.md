# TASK-672 — lattice follow-up (2026-12-05)

Worktree: `codex/asymp-latt2`, new Lean modules only. This follows TASK-668’s 44 partial/open rows, not its 56 previously closed rows. Closed means the stated law-level, cell-level or coefficient-level result was verified; do not promote a partial result to a coefficient theorem.

**Adjudication: 25 closed, 15 partial, 4 open.** The unclosed rows remain mathematical work; the results below do not discharge their missing obligations.

## Coverage-row adjudication

Indices are from the TASK-668 report; match using family, regime, point rather than current file position.

| Original row | Family | Regime | Point | Status | Evidence / remaining obligation |
|---:|---|---|---|---|---|
| 0 | bbinom | all free | interior | Closed | Coefficient/cell (regular size >=2): finite wrong-size and closure gap, fixed-size escape closure, and joint_to_fixed composed with BetaBinomialHeld.mle_limit. Binary all-free shape alias is not claimed identifiable. |
| 6 | bbinom | all free | two-point endpoint mixture at finite size>=2 | Partial | Endpoint pair closure and saturated likelihood from TASK-668; no two-shape off-pair leakage/mixture joint limit. Size separation at regular truth does not handle a boundary pair. |
| 7 | bbinom | alpha | interior | Closed | Coefficient/cell (regular size >=2): same gaps and joint_to_fixed on the held-alpha slice, composed with BetaBinomialHeld.held_mle_limit; beta information is the beta principal submatrix. |
| 16 | bbinom | beta | interior | Closed | Coefficient/cell (regular size >=2): held-beta slice, alpha principal submatrix, same joint_to_fixed and held_mle_limit. |
| 26 | bbinom | size | two-point law on 0 and n [atlas limit 2] | Partial | Same endpoint pair; size held, need simultaneous mixture and off-pair chart rather than singleton leakage. |
| 64 | binom | all free | interior | Closed | Coefficient/cell: BinomialCells.poisson_separation, poisson_recovery and allFree_mle_limit; prior finite size exact and argmax theorems. Information m/[p(1-p)]. |
| 112 | cmb | all free | interior | Closed | Coefficient/cell (regular size >=2): CMBAtoms.freeNu_size_recovery, freeNu_larger_closure_recovery, fixed_size_escape_closure_recovery and joint_to_fixed composed with ExpFamily.Cmb.mle_limit. Reported (prob,nu) covariance information. |
| 113 | cmb | all free | adjacent two-point law [atlas limit 3] | Partial | Existing arbitrary adjacent pair closure and saturation; free eta/nu ray chart at noncentral adjacent cells and joint marked limit not proved. Central held-eta chart now proved. |
| 114 | cmb | all free | endpoint two-point law [atlas limit 4] | Partial | Held fixed-size endpoint chart now proved for every eta, so arbitrary interior endpoint ratios can be obtained by choosing eta. Joint marked-count/mixture limit and unconstrained size selection not discharged. |
| 119 | cmb | nu | interior | Closed | Coefficient/cell: freeNu (or heldNu) size and closure gaps, fixed-size escape closure, joint_to_fixed and ExpFamily.Held.cmb_heldNuSize_mle_limit (size>=2). Binary held-nu case separately CMBBinary.held_nu_closed_mle_limit. |
| 125 | cmb | nu+prob | interior | Closed | Cell: CMBAtoms.heldNu_size_recovery and heldNu_larger_closure_recovery; both probability and dispersion held, no continuous nuisance. |
| 134 | cmb | prob | interior | Closed | Coefficient/cell (regular size >=2): freeNu size and closure gaps, fixed-size escape closure and joint_to_fixed on the held probability slice, composed with ExpFamily.Held.cmb_heldProbSize_mle_limit. |
| 136 | cmb | prob | adjacent two-point law [atlas limit 3] | Partial | heldCenter_chart at fixed odd size; compatible fixed eta mixture. Need uniform size selection and joint marks outside central pair. |
| 137 | cmb | prob | endpoint two-point law [atlas limit 4] | Partial | heldEndpoint_chart at fixed size; compatible ratio exp(N eta). Need uniform size selection and joint marked limit. |
| 142 | cmb | prob+size | adjacent two-point law [atlas limit 3] | Closed | Law: heldCenter_chart plus CMBAtoms.heldCenter_closure_fit and Lattice.fixed_pair_chart_experiment. Odd fixed size, fixed eta mixture; exact closure law argmax and positive-intensity escape-count Poisson limit. No free mixture nuisance. |
| 143 | cmb | prob+size | endpoint two-point law [atlas limit 4] | Closed | Law: heldEndpoint_chart plus heldEndpoint_closure_fit and fixed_pair_chart_experiment. Fixed size and probability, compatible endpoint odds; exact closure fit and Poisson escape count, no free mixture nuisance. |
| 148 | cmb | size | adjacent two-point law [atlas limit 3] | Partial | Central held-eta chart new; arbitrary noncentral adjacent ray chart and joint mixture/local-mark limit remain. |
| 149 | cmb | size | endpoint two-point law [atlas limit 4] | Partial | New heldEndpoint_chart yields fixed conditional weight for any chosen eta; arbitrary pair mixture can vary eta with fixed size. Joint marked-count/mixture limit remains. |
| 155 | cmp | all free | adjacent two-point law [atlas limit 1] | Partial | CMPAtoms.adjacent_pair_chart gives actual leakage chart at every adjacent pair, arbitrary interior odds with eta=log odds+nu log(c+1). Need explicit full pair-closure argmax and joint marked/mixture limit. |
| 160 | cmp | lambda | adjacent two-point law [atlas limit 1] | Closed | Law: CMPAtoms.heldPair_chart_set, heldPair_ratio, heldPair_closure_fit, fixed_pair_chart_experiment. Held lambda admits the 0/1 pair with its fixed odds, not arbitrary shifted pairs. |
| 179 | dgamma | all free | adjacent two-point law (binomial size 1, translated) [atlas limit 2] | Partial | Existing adjacent-pair law closure and saturation; latent gamma quantile path must simultaneously control conditional mixture and both tails, no chart/joint limit proved. |
| 185 | dlaplace | all free | interior | Closed | Coefficient/cell: DiscreteLaplaceAtoms.absDev_moments, absDev_clt, scale_derivative_information, allFree_argmax_exact and allFree_scale_limit. Eventual exact location, Gaussian reported b. |
| 193 | dnorm | all free | adjacent two-point law (translated Bernoulli) [atlas limit 2] | Partial | Existing adjacent-pair law closure; need uniform two normal-tail leakage chart and joint marked/mixture limit. |
| 195 | dnorm | mean | zero-scale limit [atlas limit 3] | Closed | Law: off-integer-mean atom branch already proved; integer held mean has DiscreteNormal.heldBoundary_pair_mass, heldBoundary_pair_chart, heldBoundary_pair_closure and heldBoundary_pair_argmax. Equal half/half, Poisson leakage by generic count limit. |
| 207 | dweibull | all free | adjacent two-point law [atlas limit 3] | Partial | Existing Weibull adjacent pair closure; new held q chart at zero/one does not supply joint arbitrary adjacent mixture and leak control. |
| 208 | dweibull | all free | adjacent two-point [atlas limit 4] | Partial | Same as 207; general two-point ray joint leakage/mixture not discharged. |
| 210 | dweibull | shape1 | Bernoulli(shape1) [atlas limit 5] | Closed | Law: DiscreteWeibullAtoms.heldProbability_pair_chart, heldProbability_pair_closure, heldProbability_pair_argmax. Fixed q, not arbitrary pair saturation. Generic escapeCount_limit gives Poisson leakage along h/n; non-atomic pair count remains ordinary binomial. |
| 482 | hyper | all free | interior | Open | Growing K and draw count can produce Poisson, binomial, degenerate and shifted/aliased faces. Existing pointwise likelihood escape classifications do not give an unconditional uniform finite-cell gap. Binary rational-law aliases require separate treatment. |
| 488 | hyper | k | interior | Open | Fixed draws only: growing N with K/N→p has a binomial face. Need strict exclusion from a nonbinary finite truth and separate binary rational case; finite-grid proof insufficient. |
| 490 | hyper | k+m | interior | Closed | Cell: HypergeometricCells.heldMargins_recovery and heldMargins_identifies, positive fixed margins. Uniform atom-tail exclusion and finite-grid residual. |
| 491 | hyper | k+m | degenerate [atlas limit 1] | Closed | Law: HypergeometricCells.population_leakage_first_order, population_leakage_mesh, population_mesh_experiment, existing population_zero_escape/atom closure. Actual rounded positive-intensity population mesh. |
| 492 | hyper | m | interior | Open | Fixed marked count only: swap gives same binomial-face obstruction as held draws. Binary rational case cannot generally recover the exact law on dense rational probabilities. |
| 599 | nhyper | all free | interior | Closed | Coefficient/class: NegHypergeometricCells.allFree_recovery and law_identifies for positive r, nondegenerate offset support. Exact normalized total counts; all larger support, bounded support large white-population and finite residual excluded. |
| 601 | nhyper | N | interior | Closed | Coefficient/class: fixedPopulation_recovery, law_identifies, also allFree_recovery; fixed N, actual total counts. |
| 602 | nhyper | N+m | interior | Closed | Coefficient/class: restrict fixedPopulation_recovery / allFree_recovery to held N+m; law_identifies. |
| 603 | nhyper | N+r | interior | Closed | Coefficient/class: restrict fixedPopulation_recovery / allFree_recovery to held N+r; law_identifies. |
| 604 | nhyper | m | interior | Closed | Coefficient/class: heldWhite_recovery, law_identifies, also allFree_recovery; positive held m. |
| 605 | nhyper | m+r | interior | Closed | Coefficient/class: restrict heldWhite_recovery / allFree_recovery to held m+r; law_identifies. |
| 606 | nhyper | r | interior | Closed | Coefficient/class: restrict allFree_recovery to held r; law_identifies. |
| 755 | pig | shape | pois [atlas limit 2] | Open | PIG: normalization requires the Poisson–inverse-Gaussian mixing integral equality to actual PIG masses; no proof of that identity or zero-cell leakage was supplied. Existing held_shape_all_zero concerns likelihood boundary only. |
| 850 | skellam | all free | mu1=0 (boundary member) | Partial | Existing oriented Skellam local_escape_tv. Need uniform global rate-face selection and nuisance information/CLT jointly with rare wrong-sign counts. |
| 851 | skellam | all free | mu2=0 (boundary member) | Partial | Reflected oriented leakage limit; global face selection and nuisance limit unproved. |
| 853 | skellam | mu1 | mu2=0 (boundary member) | Closed | Cell/law: SkellamLeakage.held_rate_face_exact and held_rate_face_law or reflected counterparts as oriented. Global exact held-rate boundary selection via negative endpoint score; prior rare sign-count TV limit. |
| 856 | skellam | mu2 | mu1=0 (boundary member) | Closed | Cell/law: reflected_held_rate_face_exact and held_rate_face_law as oriented. Global exact selection of held-rate Poisson face and existing reflected rare sign-count TV limit. |

## Family findings and routes

### Beta-binomial

The adjacent mass ratio is (N-k)(alpha+k)/[(k+1)(beta+N-k-1)]. At the true top m of a larger-size candidate, the adjacent odds cannot drop by more than a factor four: Q(m)^2 ≤ 4 Q(m-1) Q(m+1). If the candidate matches the positive top truth cell, then Q(m+1) has a uniform positive lower bound. The sum of mass deficits on the true support must accommodate that spill, giving a finite-vector gap. Smaller sizes lose on occupancy. The gap persists on the entire weak closure of larger sizes because finite singleton masses are continuous on the discrete law space. Fixed-size shape escapes (including zero, infinity and combined paths) are excluded by the existing adjusted first-three-mass inverse and its continuity, giving the fixed-size escape closure gap. No heuristic truncation of size or shape is used.

The smooth route is the existing BetaBinomialHeld regular finite-cell Wald/local route. Its information is the actual score covariance matrix in (alpha,beta); held alpha or beta takes the corresponding principal submatrix. joint_to_fixed transports the actual finite count law and probability-level global maximization to the fixed-cell likelihood, and thus the existing mle_limit and held_mle_limit give the root-n limit. Size>=2 is necessary for the two-shape rank claim; a size-one beta-binomial depends only on alpha/(alpha+beta). This exception is not an identifiable two-coordinate Gaussian experiment. Endpoint pair joint leakage remains open.

### Binomial

The finite-size ratio relation and occupancy from TASK-668 are complemented by the Poisson relation Q(0)Q(2)=Q(1)^2/2, giving the same uniform gap argument, including m=1 (mass at two is then a deficit of the first two cells). The larger finite sizes and all rates of the named Poisson closure are strictly excluded. The global maximization event transfers in probability to ExpFamily.Binom.mle_limit, using the actual log of the fixed-size product likelihood on occupied support. Reported information is m/[p(1-p)].

### CMB

For held dispersion nu, candidate second adjacent odds satisfy Q(m-1)Q(m+1) ≥ min(1,(1/4)^nu) Q(m)^2, since the choose cross-ratio is [(N-m)/(N-m+1)] [m/(m+1)] ∈ [1/4,1]. This bounds spill uniformly over larger sizes and arbitrary finite log odds, and the mass-vector gap survives weak closure. Smaller cells are excluded by occupancy. When dispersion is free, the first cross-ratio is bounded above by (1/2)^nu for nu>=0. Matching the strictly positive 0 and 2 truth cells (size>=2) forces nu below a finite constant, since (1/2)^nu→0. This makes the top-cell spill bound uniformly positive even over free dispersion. The continuous first-three-log-mass inverse recovers eta and nu and separates every fixed-size escaping shape sequence, including its weak limits. The two natural coordinates map to reported (prob,nu) through the logistic probability map. The existing ExpFamily.Cmb.mle_limit and ExpFamily.Held.cmb_heldNuSize_mle_limit / cmb_heldProbSize_mle_limit supply the conditional smooth route after joint_to_fixed. Their reported information entries are Var(K)/[p(1-p)]², Cov(K,log choose)/[p(1-p)], and Var(log choose); held subcoordinates use their scalar information. The binary size-one free-dispersion alias is excluded from the two-coordinate rank theorem, while the binary held-nu fit already has a separate CMBBinary theorem.

At fixed held eta, two equal-height exposed cells have constant conditional odds exp(eta*(b-a)) and continuous pair mass tending to one along an exposed ray. heldPair_chart produces masses (1-l)(1-p) and (1-l)p. Endpoints use negative height, odd central cells positive height; these use the existing Discrete3CMB exposure lemmas rather than assuming an arbitrary mixture under holds. The held eta/size deterministic likelihood suprema are already proved in endpoint_supremum and odd_center_supremum. The fixed-pair closure fit is now explicit in CMBHeldPairs2; the fixed_pair_chart_experiment supplies the actual Poisson escape-count marginal for these held slices. This is law-level closure and one-dimensional leakage, not a joint Gaussian/Poisson assertion. Size-free aliases and the genuinely joint free-mixture marked limit remain.

### CMP

The existing adjacent exposed ray has slope log(c+1). adjacent_pair_chart chooses eta=log(p/(1-p))+nu log(c+1), so the pair odds are fixed exactly, not merely in the limit. It realizes every sufficiently small positive leakage l with the two singleton masses (1-l)(1-p),(1-l)p. For c=0 the chart holds eta fixed. For c>0 the ray necessarily varies eta; it must not be used in a lambda-held theorem. For held eta, CMPHeldPair2 proves the compatible 0/1 closure law and its unique sample argmax via the exact fixed conditional ratio; the generic fixed-pair escape-count theorem applies. For free eta, arbitrary adjacent chart and saturation route are available, but the joint count/mixture limit was not assembled.

### Discrete Laplace

The centered absolute-deviation moments follow from the geometric series sums of k b^k and k^2 b^k and the integer reflection. Actual first moment d=2b/(1-b^2), second moment 2b/(1-b)^2, variance V=2b(1+b^2)/(1-b^2)^2. The score in reported b is (|X-mu|-d)/b, so I=V/b^2; the derivative of scale(d)=d/(sqrt(1+d^2)+1) is D=(1-b^2)^2/[2(1+b^2)], with D^2 V=I^-1. The scalar iid CLT and delta method are proved, with the Gaussian represented as D times an identity Gaussian of variance V. The strict-crossing location result makes the global two-coordinate argmax exactly the truth integer and scale of empirical deviation eventually a.s.; probability-level stitching requires no rate on the rare incorrect-location event. The atom and scale-to-zero escape were already handled by TASK-668; positive scale interior uses exact deviation and scale likelihood ordering, rather than a smooth location Hessian.

### Discrete Weibull

The held probability q=exp(-exp a) fixes P0=1-q. Infinite shape yields the Bernoulli(q) face, and actual leakage l=P(X>=2)=exp(-exp(a+beta log 2)) is invertible for 0<l<q, with beta=[log(-log l)-a]/log 2. Then P1=q-l exactly. The held-weight closure law is explicitly established; closure maximization on binary data with at least one 1 selects that law uniquely by fixed P0 and strict P1 inequality for any other law. The existing deterministic held_probability_binary_supremum excludes every finite beta. The generic leakage Poisson theorem applies at l=h/n; interior pair observations are not rare. No free mixture Gaussian coordinate is asserted in this held regime. General adjacent-pair free shape/probability joint local charts remain unclosed.

### Hypergeometric

For fixed positive K,d, the upper support cell min(K,d) identifies N (positive fixed numerator divided by a strictly increasing choose denominator, using swap if needed). The existing population_mass_limit gives atom at zero as N grows, so a positive top truth cell supplies a uniform tail gap. A finite remaining population grid is excluded by likelihood comparison. No Gaussian coordinate. At the atom, the recurrence for ratios of falling factorials proves N(1-P0(N))→Kd. The actual mesh N_n=ceil(Kd n/h)+K+d for h>0 has n(1-P0(N_n))→h and yields a normalized Poisson escape-count experiment by escapeCount_limit. At h=0 the closure law is the atom itself; no finite population with positive margins gives exactly zero leakage. The existing population_zero_escape handles nonattainment.

Other hypergeometric rows require a uniform gap for growing one or both margins. The existing binomial and Poisson likelihood escape classifications are useful but not themselves uniform mass gaps. There is an actual caution at held draw size 1: Bernoulli parameters K/N are dense rational probabilities, the empirical Bernoulli fraction is itself attainable, and exact law recovery at a nondegenerate truth is not generally true. The swap gives the same issue at held marked size 1. Binary aliases require a separate result, not an application of finite-grid KL.

### Negative hypergeometric

The existence-library reducedMass is multiplied by choose(r+y-1,r-1) and observations are compared on the common total-count space t=r+y. Normalization follows from the stopped-subset identity sum_y choose(r-1+y,r-1) choose(m-r+n-y,m-r)=choose(m+n,m). The actual count law is the pushforward of the normalized offset law by y↦r+y. For positive r and nondegenerate black count n>0, support endpoints identify r,n and the first adjacent odds r*n/(m+n-r) identify m, hence N=m+n. No Gaussian coordinate. The r=0 atom is excluded by positive observed counts; constant/degenerate aliases are not asserted coefficient-identifiable.

Fixed N grids recover the law equivalence class, and all held subgrids inherit it. With m held, growing black count sends each finite mass to zero uniformly in finitely many feasible stopping counts. More generally on the unbounded all-free grid, candidate r above the true lower endpoint or upper support below the true upper endpoint misses an occupied cell. If candidate upper support is larger, the universal second adjacent odds bound Q(t)^2 ≤4Q(t-1)Q(t+1) holds at the true upper endpoint (positive offset because n>0 and r_candidate≤r_truth); hence uniform positive spill. When upper support is equal, the feasible stopping count and black count are finitely bounded; growing white population converges to the atom at the candidate lower endpoint by black_mass_pointwise_limit, giving a uniform top-cell gap. Remaining candidates form a finite grid. This proves uniform global law exclusion, and law_identifies yields coefficient recovery in all seven targeted regimes.

### Other unresolved families

Discrete gamma and free discrete normal: adjacent pair closure from TASK-668 is not a local chart. Need simultaneous quantitative control of both latent tails at the chosen quantile path. For discrete normal at a held integer mean m=j+1, the cells j and j+1 each have mass Φ(B)-1/2 by reflection; their sum is continuous in inverse scale B, strictly below one and tends to one. heldBoundary_pair_chart realizes each small l with masses (1-l)/2; heldBoundary_pair_closure and heldBoundary_pair_argmax prove the actual fixed half/half law and exact closure fit. The off-integer mean atom path was already closed. No freely estimated mixture weight is claimed for held mean.

PIG: the existing positive-shape boundary result is a likelihood result. The missing Poisson–inverse-Gaussian mixture normalization/equality to recurrence masses and the zero-cell chart prevent a count-experiment claim.

Skellam: for held positive rate r, the existing HeldSweepSkellam radial-series strict concavity yields the global supporting inequality log mass(x;r,t)-log mass(x;r,0) ≤ t[-1+r/(x+1)] on nonnegative counts and t>0. The endpoint score is integrable under Pois(r), with expectation -exp(-r) by shifting the Poisson series sum. The strong law makes the sample score strictly negative eventually, excluding every t>0, not just a neighborhood of zero. Reflection proves the opposite orientation. The normalized difference law at the face equals the appropriate signed Poisson pushforward. Together with the existing escape TV bound this closes the held-rate rows. For all-free rates, still need uniform exclusion over the positive-rate nuisance, followed by positive-rate Gaussian and joint rare-sign limit. The held-rate tangent bound alone does not give simultaneous global nuisance selection.

## Copied theorem statements

For the coefficient-limit rows relying on existing smooth fixed-cell routes, the new probability-level reduction is combined with the existing theorem statements below.

### `BetaBinomialCells2.lean`

```lean
theorem size_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (s : IIDSample P (law m a b ha hb : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ j : ℕ, j ≠ m → ∀ c > 0, ∀ d > 0,
      likelihood j (fun i : Fin n ↦ s.obs i ω) c d <
      likelihood m (fun i : Fin n ↦ s.obs i ω) a b
```

```lean
theorem joint_to_fixed {Ω E : Type*} [MeasurableSpace Ω] [MeasurableSpace E]
    {P : Measure Ω} [IsProbabilityMeasure P] {N : ℕ} (hN : 0 < N)
    {p : BetaBinomialHeld.Parameter} (hp : p ∈ BetaBinomialHeld.domain)
    (s : IIDSample P (BetaBinomialHeld.law N p))
    (g : E → BetaBinomialHeld.Parameter) (e0 : E) (he0 : g e0=p)
    (est : EstimatorSequence Ω E) (size : ℕ → Ω → ℕ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (g (est.estimate n ω) ∈ BetaBinomialHeld.domain ∧
        IsMaxOn (fun z : ℕ × E ↦ likelihood z.1 (fun i : Fin n ↦ (s.obs i ω).val)
          (g z.2 0) (g z.2 1))
          {z | g z.2 ∈ BetaBinomialHeld.domain} (size n ω,est.estimate n ω))}) atTop (𝓝 0)) :
    MaximizesInProbability s (fun x e ↦ BetaBinomialHeld.logDensity N x (g e))
      (g ⁻¹' BetaBinomialHeld.domain) est
```

```lean
theorem larger_size_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (s : IIDSample P (law m a b ha hb : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ N > m, ∃ c d : ℝ, ∃ hc : 0 < c, ∃ hd : 0 < d, q = law N c d hc hd},
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law m a b ha hb)
```

```lean
theorem fixed_size_escape_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 2 ≤ m) {p : BetaBinomialHeld.Parameter} (hp : p ∈ BetaBinomialHeld.domain)
    (s : IIDSample P (law m (p 0) (p 1) hp.1 hp.2 : Measure ℕ))
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ z : BetaBinomialHeld.Parameter, ∃ hz : z ∈ BetaBinomialHeld.domain,
        ε ≤ dist z p ∧ q = law m (z 0) (z 1) hz.1 hz.2},
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law m (p 0) (p 1) hp.1 hp.2)
```

### `BinomialCells2.lean`

```lean
theorem poisson_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1)
    (s : IIDSample P (binomial m p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ r : ℝ≥0,
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨poissonMeasure r,inferInstance⟩ <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨binomial m p,inferInstance⟩
```

```lean
theorem allFree_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m : ℕ} (hm : 0 < m)
    (r : EuclideanSpace ℝ (Fin 1)) (hr : r ∈ ExpFamily.Binom.domain)
    (s : IIDSample P (ExpFamily.Binom.law m r hr))
    (est : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (size : ℕ → Ω → ℕ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ ((est.estimate n ω) ∈ ExpFamily.Binom.domain ∧
       ∃ p : I, (p:ℝ) = est.estimate n ω 0 ∧
       IsMaxOn (fun z : ℕ × I ↦ UnivariateML.Discrete.Binomial.sampleLikelihood
          (fun i : Fin n ↦ s.obs i ω) z.1 z.2) univ (size n ω,p))}) atTop (𝓝 0)) :
    Consistent P est.estimate r ∧ Efficient P est.estimate r
      (Matrix.diagonal (fun _ ↦ m / (r 0 * (1 - r 0))))
```

### `CMBCells2.lean`

```lean
theorem heldNu_size_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ j : ℕ, j ≠ m → ∀ t : ℝ,
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat j t ν,inferInstance⟩ <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat m η ν,inferInstance⟩
```

```lean
theorem heldNu_larger_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ j > m, ∃ t : ℝ, q = ⟨lawNat j t ν,inferInstance⟩},
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat m η ν,inferInstance⟩
```

```lean
theorem heldPair_chart {N : ℕ} (hN : 2≤N) (η : ℝ)
    (a b : Fin (N+1)) (hab : a≠b) (hh : height N a = height N b)
    (sign : ℝ) (hneg : ∀ j, j≠a → j≠b → sign*(height N j-height N a)<0) :
    let p := Real.exp (η*b.val)/(Real.exp (η*a.val)+Real.exp (η*b.val))
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ ν,
      (lawNat N η ν).real {a.val} = (1-l)*(1-p) ∧
      (lawNat N η ν).real {b.val} = (1-l)*p
```

```lean
theorem heldEndpoint_chart {N : ℕ} (hN : 2≤N) (η : ℝ) :
    let p := Real.exp (η*N)/(1+Real.exp (η*N))
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ ν,
      (lawNat N η ν).real {0} = (1-l)*(1-p) ∧
      (lawNat N η ν).real {N} = (1-l)*p
```

```lean
theorem heldCenter_chart {N c : ℕ} (hN : N=2*c+1) (hc : 0<c) (η : ℝ) :
    let p := Real.exp (η*(c+1:ℕ))/(Real.exp (η*c)+Real.exp (η*(c+1:ℕ)))
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ ν,
      (lawNat N η ν).real {c} = (1-l)*(1-p) ∧
      (lawNat N η ν).real {c+1} = (1-l)*p
```

### `CMPCells2.lean`

```lean
theorem adjacent_pair_chart (c : ℕ) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ η ν, ∃ h : (η,ν) ∈ domain,
      (law η ν h : Measure ℕ).real {c} = (1-l)*(1-(p:ℝ)) ∧
      (law η ν h : Measure ℕ).real {c+1} = (1-l)*(p:ℝ) ∧
      η = Real.log ((p:ℝ)/(1-(p:ℝ)))+ν*Real.log ((c:ℝ)+1)
```

### `DiscreteLaplaceCells2.lean`

```lean
theorem absDev_moments (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1) :
    MemLp (absDev μ) 2 (law μ b hb : Measure ℤ) ∧
      (∫ x, absDev μ x ∂(law μ b hb : Measure ℤ)) = 2*b/(1-b^2) ∧
      (∫ x, (absDev μ x)^2 ∂(law μ b hb : Measure ℤ)) = 2*b/(1-b)^2
```

```lean
theorem absDev_variance (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1) :
    Var[absDev μ; (law μ b hb : Measure ℤ)] = 2*b*(1+b^2)/(1-b^2)^2
```

```lean
theorem absDev_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1)
    (s : IIDSample P (law μ b hb : Measure ℤ)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ *
      ((∑ i ∈ Finset.range n, absDev μ (s.obs i ω)) - (n:ℝ)*(2*b/(1-b^2))))
      atTop id (fun _ ↦ P) (gaussianReal 0 (2*b*(1+b^2)/(1-b^2)^2).toNNReal)
```

```lean
theorem scale_derivative_information {b : ℝ} (hb : b ∈ Ioo 0 1) :
    let d := 2*b/(1-b^2)
    let v := 2*b*(1+b^2)/(1-b^2)^2
    let D := (1-b^2)^2/(2*(1+b^2))
    UnivariateML.DiscreteLaplace.scale d = b ∧
      HasDerivAt UnivariateML.DiscreteLaplace.scale D d ∧
      D^2*v = (v/b^2)⁻¹
```

```lean
theorem allFree_argmax_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1)
    (s : IIDSample P (law μ b hb : Measure ℤ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (z : ℤ × ℝ) (hz : z.2 ∈ Ioo 0 1),
      IsMaxOn (fun t : ℤ × ℝ ↦ UnivariateML.DiscreteLaplace.logLik
        (UnivariateML.DiscreteLaplace.deviation (fun i : Fin n ↦ s.obs i ω) t.1) t.2)
        {t | t.2 ∈ Ioo 0 1} z ↔
      z.1 = μ ∧ z.2 = UnivariateML.DiscreteLaplace.scale
        ((∑ i ∈ Finset.range n, absDev μ (s.obs i ω))/(n:ℝ))
```

```lean
theorem allFree_scale_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1)
    (s : IIDSample P (law μ b hb : Measure ℤ))
    (est : EstimatorSequence Ω (ℤ × ℝ))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ ((est.estimate n ω).2 ∈ Ioo 0 1 ∧
       IsMaxOn (fun t : ℤ × ℝ ↦ UnivariateML.DiscreteLaplace.logLik
        (UnivariateML.DiscreteLaplace.deviation (fun i : Fin n ↦ s.obs i ω) t.1) t.2)
        {t | t.2 ∈ Ioo 0 1} (est.estimate n ω))}) atTop (𝓝 0)) :
    let v := 2*b*(1+b^2)/(1-b^2)^2
    let D := (1-b^2)^2/(2*(1+b^2))
    Tendsto (fun n ↦ P {ω | (est.estimate n ω).1 ≠ μ}) atTop (𝓝 0) ∧
    TendstoInDistribution (rootNError (fun n ω ↦ (est.estimate n ω).2) b)
      atTop (fun z : ℝ ↦ D*z) (fun _ ↦ P) (gaussianReal 0 v.toNNReal)
```

### `DiscreteWeibullCells2.lean`

```lean
theorem heldProbability_pair_chart (a : ℝ) :
    ∃ ε > 0, ∀ l ∈ Ioo 0 ε, ∃ β, ∃ hp : (a,β) ∈ domain,
      (law (a,β) hp : Measure ℕ).real {0} = 1-Real.exp (-Real.exp a) ∧
      (law (a,β) hp : Measure ℕ).real {1} = Real.exp (-Real.exp a)-l ∧
      (Lattice.leakage (law (a,β) hp : Measure ℕ) ({0,1}:Set ℕ) : ℝ) = l
```

```lean
theorem heldProbability_pair_closure (a : ℝ) :
    Lattice.pairLaw (0:ℕ) 1 ⟨Real.exp (-Real.exp a),
      ⟨(Real.exp_pos _).le,(Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.exp_pos _))).le⟩⟩ ∈
      closure {ν : ProbabilityMeasure ℕ | ∃ β, ∃ hp : (a,β) ∈ domain, ν = law (a,β) hp}
```

```lean
theorem heldProbability_pair_argmax (a : ℝ) {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i = 0 ∨ x i = 1) (h1 : ∃ i, x i = 1) :
    let q : I := ⟨Real.exp (-Real.exp a),
      ⟨(Real.exp_pos _).le,(Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.exp_pos _))).le⟩⟩
    let C := closure {ν : ProbabilityMeasure ℕ | ∃ β, ∃ hp : (a,β) ∈ domain, ν = law (a,β) hp}
    ∀ ν ∈ C, IsMaxOn (Lattice.massLikelihood x) C ν ↔ ν = Lattice.pairLaw 0 1 q
```

### `HypergeometricCells2.lean`

```lean
theorem heldMargins_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hK : 0 < K.val) (hd : 0 < d.val)
    (s : IIDSample P (law N K d : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (M : ℕ) (K' d' : Fin (M+1)),
      K'.val = K.val → d'.val = d.val →
      (∃ x, Compatible K.val N d.val x ∧
        mass K.val N d.val x ≠ mass K.val M d.val x) →
      likelihood K.val M d.val (fun i : Fin n ↦ s.obs i ω) <
        likelihood K.val N d.val (fun i : Fin n ↦ s.obs i ω)
```

```lean
theorem heldMargins_identifies {N M K d : ℕ} (hK : 0 < K) (hd : 0 < d)
    (hKN : K ≤ N) (hdN : d ≤ N) (hKM : K ≤ M) (hdM : d ≤ M)
    (hne : M ≠ N) :
    ∃ x, Compatible K N d x ∧ mass K N d x ≠ mass K M d x
```

```lean
theorem population_leakage_first_order (K d : ℕ) :
    Tendsto (fun N : ℕ ↦ (N:ℝ)*(1-mass K N d 0)) atTop (𝓝 ((K:ℝ)*d))
```

```lean
theorem population_leakage_mesh (K d : ℕ) (hK : 0 < K) (hd : 0 < d)
    (h : ℝ) (hh : 0 < h) :
    ∃ N : ℕ → ℕ, (∀ n, K+d ≤ N n) ∧ Tendsto N atTop atTop ∧
      Tendsto (fun n : ℕ ↦ (n:ℝ)*(1-mass K (N n) d 0)) atTop (𝓝 h)
```

```lean
theorem population_mesh_experiment (K d : ℕ) (hK : 0 < K) (hd : 0 < d)
    (h : ℝ≥0) (hh : 0 < h) :
    ∃ μ : ℕ → ProbabilityMeasure ℕ,
      (∀ n, ∃ (N : ℕ) (k l : Fin (N+1)), k.val=K ∧ l.val=d ∧ μ n = law N k l) ∧
      (∀ {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n : Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i ∈ Finset.range n,
          Lattice.escapeMark ({0}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h))
```

### `NegHypergeometricCells2.lean`

```lean
theorem stopped_choose_sum (a b n : ℕ) :
    ∑ y ∈ Finset.range (n+1), (a+y).choose a * (b+n-y).choose b =
      (a+b+n+1).choose (a+b+1)
```

```lean
theorem mass_sum {r m n : ℕ} (hr : 0 < r) (hm : r ≤ m) :
    ∑ y ∈ Finset.range (n+1), mass r m n y = 1
```

```lean
theorem law_mass (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m) (t : ℕ) :
    (law r m n hr hm : Measure ℕ).real {t} =
      if r ≤ t then mass r m n (t-r) else 0
```

```lean
theorem fixedPopulation_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m)
    (s : IIDSample P (law r m n hr hm : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ k in atTop, ∀ (r' m' n' : ℕ) (hr' : 0 < r') (hm' : r' ≤ m'),
      m'+n' = m+n → law r' m' n' hr' hm' ≠ law r m n hr hm →
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r' m' n' hr' hm') <
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r m n hr hm)
```

```lean
theorem heldWhite_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m)
    (s : IIDSample P (law r m n hr hm : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ k in atTop, ∀ (r' n' : ℕ) (hr' : 0 < r') (hm' : r' ≤ m),
      law r' m n' hr' hm' ≠ law r m n hr hm →
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r' m n' hr' hm') <
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r m n hr hm)
```

```lean
theorem law_identifies {r m n r' m' n' : ℕ} {hr : 0 < r} {hm : r ≤ m}
    {hr' : 0 < r'} {hm' : r' ≤ m'} (hn : 0 < n)
    (he : law r m n hr hm = law r' m' n' hr' hm') :
    r=r' ∧ m=m' ∧ n=n'
```

```lean
theorem allFree_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m) (hn : 0 < n)
    (s : IIDSample P (law r m n hr hm : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ k in atTop, ∀ (r' m' n' : ℕ) (hr' : 0 < r') (hm' : r' ≤ m'),
      law r' m' n' hr' hm' ≠ law r m n hr hm →
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r' m' n' hr' hm') <
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r m n hr hm)
```

### `Families/CMBFreeCells2.lean`

```lean
theorem first_ratio_upper {N : ℕ} (hN : 2≤N) (η ν : ℝ) (hν : 0≤ν) :
    (lawNat N η ν).real {0}*(lawNat N η ν).real {2} ≤
      (1/2:ℝ)^ν*((lawNat N η ν).real {1})^2
```

```lean
theorem freeNu_larger_size_separation {m : ℕ} (hm : 2≤m) (η ν : ℝ) :
    ∃ δ>0, ∀ N>m, ∀ t v : ℝ, ∃ k∈Finset.range (m+1),
      δ≤|(lawNat N t v).real {k}-(lawNat m η ν).real {k}|
```

```lean
theorem freeNu_size_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 2 ≤ m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ j : ℕ, j ≠ m → ∀ t v : ℝ,
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat j t v,inferInstance⟩ <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat m η ν,inferInstance⟩
```

```lean
theorem freeNu_larger_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 2 ≤ m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ j > m, ∃ t v : ℝ, q = ⟨lawNat j t v,inferInstance⟩},
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat m η ν,inferInstance⟩
```

```lean
theorem joint_to_fixed {Ω E : Type*} [MeasurableSpace Ω] [MeasurableSpace E]
    {P : Measure Ω} [IsProbabilityMeasure P] {m : ℕ} (hm : 2≤m)
    (p : Reported) (hp : p∈ExpFamily.Cmb.domain)
    (s : IIDSample P (ExpFamily.Cmb.law m p))
    (g : E→Reported) (e0 : E) (he0 : g e0=p)
    (est : EstimatorSequence Ω E) (size : ℕ→Ω→ℕ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (g (est.estimate n ω) ∈ ExpFamily.Cmb.domain ∧
        IsMaxOn (fun z : ℕ × E ↦ jointLikelihood (fun i : Fin n ↦ (s.obs i ω).val) (z.1,g z.2))
          {z | g z.2 ∈ ExpFamily.Cmb.domain} (size n ω,est.estimate n ω))}) atTop (𝓝 0)) :
    MaximizesInProbability s (fun x e ↦ ExpFamily.Cmb.logDensity x (g e))
      (g ⁻¹' ExpFamily.Cmb.domain) est
```

### `Families/CMBFixedShape2.lean`

```lean
theorem recoverNatural_identity {m : ℕ} (hm : 2≤m) (η ν : ℝ) :
    recoverNatural m (firstMasses m η ν)=(η,ν)
```

```lean
theorem fixed_size_escape_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 2≤m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν))
    {ε : ℝ} (hε : 0<ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure {q : ProbabilityMeasure ℕ |
      ∃ t v : ℝ, ε≤dist (t,v) (η,ν) ∧ q=⟨lawNat m t v,inferInstance⟩},
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat m η ν,inferInstance⟩
```

### `Lattice/FixedPair2.lean`

```lean
theorem fixed_pair_mem_closure_of_chart (C : Set (ProbabilityMeasure A))
    (a b : A) (hab : a≠b) (p : I)
    (hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q : Measure A).real {a}=(1-l)*(1-(p:ℝ)) ∧
      (q : Measure A).real {b}=(1-l)*(p:ℝ)) :
    pairLaw a b p∈closure C
```

```lean
theorem fixed_pair_closure_argmax (C : Set (ProbabilityMeasure A))
    (a b : A) (hab : a≠b) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (hpair : pairLaw a b p∈closure C)
    (hratio : ∀ q∈C, (q : Measure A).real {a}*(p:ℝ) =
      (q : Measure A).real {b}*(1-(p:ℝ)))
    {n : ℕ} (hn : 0<n) (x : Fin n→A) (hx : ∀ i, x i=a ∨ x i=b) :
    ∀ q∈closure C, IsMaxOn (massLikelihood x) (closure C) q ↔ q=pairLaw a b p
```

```lean
theorem fixed_pair_chart_experiment (C : Set (ProbabilityMeasure A))
    (a b : A) (hab : a≠b) (p : I) (h : ℝ≥0) (hh : 0<h)
    (hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q : Measure A).real {a}=(1-l)*(1-(p:ℝ)) ∧
      (q : Measure A).real {b}=(1-l)*(p:ℝ)) :
    ∃ μ : ℕ→ProbabilityMeasure A, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure A)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          escapeMark ({a,b}:Set A) ((s n).obs i ω))
          atTop id P (poissonMeasure h))
```

### `Families/CMBHeldPairs2.lean`

```lean
theorem heldPair_closure_fit {N : ℕ} (hN : 2≤N) (η : ℝ)
    (a b : Fin (N+1)) (hab : a≠b) (hh : height N a=height N b)
    (sign : ℝ) (hneg : ∀ j, j≠a → j≠b → sign*(height N j-height N a)<0) :
    let p : I := ⟨Real.exp (η*b.val)/(Real.exp (η*a.val)+Real.exp (η*b.val)),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith [Real.exp_pos (η*a.val)])⟩⟩
    let C : Set (ProbabilityMeasure ℕ) := range fun ν : ℝ ↦ ⟨lawNat N η ν,inferInstance⟩
    Lattice.pairLaw a.val b.val p∈closure C ∧
      (∀ {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) (hx : ∀ i, x i=a.val ∨ x i=b.val),
        ∀ q∈closure C, IsMaxOn (Lattice.massLikelihood x) (closure C) q ↔
          q=Lattice.pairLaw a.val b.val p)
```

```lean
theorem heldEndpoint_closure_fit {N : ℕ} (hN : 2≤N) (η : ℝ) :
    let p : I := ⟨Real.exp (η*N)/(1+Real.exp (η*N)),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith)⟩⟩
    let C : Set (ProbabilityMeasure ℕ) := range fun ν : ℝ ↦ ⟨lawNat N η ν,inferInstance⟩
    Lattice.pairLaw 0 N p∈closure C ∧
      (∀ {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) (hx : ∀ i, x i=0 ∨ x i=N),
        ∀ q∈closure C, IsMaxOn (Lattice.massLikelihood x) (closure C) q ↔
          q=Lattice.pairLaw 0 N p)
```

```lean
theorem heldCenter_closure_fit {N c : ℕ} (hN : N=2*c+1) (hc : 0<c) (η : ℝ) :
    let p : I := ⟨Real.exp (η*(c+1:ℕ))/(Real.exp (η*c)+Real.exp (η*(c+1:ℕ))),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith [Real.exp_pos (η*c)])⟩⟩
    let C : Set (ProbabilityMeasure ℕ) := range fun ν : ℝ ↦ ⟨lawNat N η ν,inferInstance⟩
    Lattice.pairLaw c (c+1) p∈closure C ∧
      (∀ {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) (hx : ∀ i, x i=c ∨ x i=c+1),
        ∀ q∈closure C, IsMaxOn (Lattice.massLikelihood x) (closure C) q ↔
          q=Lattice.pairLaw c (c+1) p)
```

### `Families/CMPHeldPair2.lean`

```lean
theorem heldPair_chart_set (η : ℝ) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈heldEtaLaws η,
      (q : Measure ℕ).real {0}=(1-l)*(1-(heldPairWeight η:ℝ)) ∧
      (q : Measure ℕ).real {1}=(1-l)*(heldPairWeight η:ℝ)
```

```lean
theorem heldPair_ratio (η : ℝ) :
    ∀ q∈heldEtaLaws η, (q:Measure ℕ).real {0}*(heldPairWeight η:ℝ) =
      (q:Measure ℕ).real {1}*(1-(heldPairWeight η:ℝ))
```

```lean
theorem heldPair_closure_fit (η : ℝ) :
    let p := heldPairWeight η
    let C := heldEtaLaws η
    Lattice.pairLaw 0 1 p∈closure C ∧
      (∀ {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) (hx : ∀ i, x i=0 ∨ x i=1),
        ∀ q∈closure C, IsMaxOn (Lattice.massLikelihood x) (closure C) q ↔
          q=Lattice.pairLaw 0 1 p)
```

### `Families/DiscreteNormalCells2.lean`

```lean
theorem heldBoundary_pair_mass (j : ℤ) {B : ℝ} (hB : 0<B) :
    let m := (j:ℝ)+1
    (law (m*B,B)).real {j} = Φ B - 1/2 ∧
      (law (m*B,B)).real {j+1} = Φ B - 1/2
```

```lean
theorem heldBoundary_pair_chart (j : ℤ) :
    let m := (j:ℝ)+1
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ B>0,
      (law (m*B,B)).real {j} = (1-l)/2 ∧
      (law (m*B,B)).real {j+1} = (1-l)/2
```

```lean
theorem heldBoundary_pair_closure (j : ℤ) :
    let m := (j:ℝ)+1
    Lattice.pairLaw j (j+1) (⟨1/2,by norm_num,by norm_num⟩:I) ∈
      closure {q : ProbabilityMeasure ℤ | ∃ B, ∃ hB : 0<B,
        q = ⟨law (m*B,B),law_probability ⟨mem_univ _,hB⟩⟩}
```

```lean
theorem heldBoundary_pair_argmax (j : ℤ) {n : ℕ} (hn : 0<n)
    (x : Fin n → ℤ) (hx : ∀ i, x i=j ∨ x i=j+1) :
    let m := (j:ℝ)+1
    let p : I := ⟨1/2,by norm_num,by norm_num⟩
    let C := closure {q : ProbabilityMeasure ℤ | ∃ B, ∃ hB : 0<B,
      q = ⟨law (m*B,B),law_probability ⟨mem_univ _,hB⟩⟩}
    ∀ q∈C, IsMaxOn (Lattice.massLikelihood x) C q ↔ q = Lattice.pairLaw j (j+1) p
```

### `Families/SkellamCells2.lean`

```lean
theorem held_rate_log_envelope (k : ℕ) {r t : ℝ} (hr : 0<r) (ht : 0<t) :
    log (mass (k:ℤ) (r,t))-log (mass (k:ℤ) (r,0)) ≤
      t*(-1+r/((k:ℝ)+1))
```

```lean
theorem held_rate_exact_of_score {n : ℕ} (x : Fin n→ℕ) {r : ℝ} (hr : 0<r)
    (hscore : (∑ i : Fin n, (-1+r/((x i:ℝ)+1)))<0) :
    ∀ t>0, likelihood (fun i ↦ (x i:ℤ)) (r,t) <
      likelihood (fun i ↦ (x i:ℤ)) (r,0)
```

```lean
theorem endpoint_score_mean (r : ℝ≥0) (hr : 0<r) :
    Integrable (fun k : ℕ ↦ -1+(r:ℝ)/(k+1)) (poissonMeasure r) ∧
      (∫ k : ℕ, -1+(r:ℝ)/(k+1) ∂poissonMeasure r) = -exp (-(r:ℝ))
```

```lean
theorem held_rate_face_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ t>0,
      likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) ((r:ℝ),t) <
      likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) ((r:ℝ),0)
```

```lean
theorem reflected_held_rate_face_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ t>0,
      likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) (t,(r:ℝ)) <
      likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) (0,(r:ℝ))
```

```lean
theorem held_rate_face_law (r : ℝ≥0) :
    law r 0 = (poissonMeasure r).map (fun k : ℕ ↦ (k:ℤ)) ∧
      law 0 r = (poissonMeasure r).map (fun k : ℕ ↦ -(k:ℤ))
```

### Existing `Families/BetaBinomialHeld.lean`

```lean
theorem mle_limit {N : ℕ} (hN : 2≤N) {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law N p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (logDensity N) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information N p)
```

```lean
theorem held_mle_limit {N : ℕ} (hN : 2≤N) {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law N p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity N x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information N p).submatrix e e)
```

### Existing `ExpFamily/Families/Cmb.lean`

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {size : ℕ} (hsize : 2 ≤ size) {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (law size r)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information size r)
```

### Existing `ExpFamily/Held/Basic.lean`

```lean
theorem cmb_heldProbSize_mle_limit (size : ℕ) (hs : 2 ≤ size) (prob : ℝ)
    (_hp : prob ∈ Ioo 0 1) {q : V₁} {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((secondSlice (Cmb.model size) (Real.log (prob / (1 - prob)))).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample (fun k u ↦ Cmb.logDensity k !₂[prob, u 0])
      (secondSlice (Cmb.model size) (Real.log (prob / (1 - prob)))).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((secondSlice (Cmb.model size) (Real.log (prob / (1 - prob)))).information q)
```

```lean
theorem cmb_heldNuSize_mle_limit (size : ℕ) (hs : 2 ≤ size) (nu : ℝ) {q : V₁}
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P ((firstSlice (Cmb.model size) nu).law q))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ Cmb.logDensity x !₂[u 0, nu]) {u | u 0 ∈ Ioo 0 1} m) :
    Consistent P m.estimate (scalarMap logistic q) ∧ Efficient P m.estimate (scalarMap logistic q)
      (Reparam.targetInformation
        (Matrix.diagonal (fun _ : Fin 1 ↦ Real.exp (q 0) / (1 + Real.exp (q 0))^2))
        ((firstSlice (Cmb.model size) nu).information q))
```

### Existing `ExpFamily/Families/Binom.lean`

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {size : ℕ} (hsize : 0 < size) {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (law size r hr)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity size) domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ size / (r 0 * (1 - r 0))))
```

## Verification and resource use

Checks used the required reservation wrapper, nice -n 10 and LEAN_NUM_THREADS=1. Direct iterations were bounded by timeout 1200. There were no C++/R/JS builds, lake update/cache fetches, git writes or board edits. No Mathlib module was rebuilt. The two early aggregate attempts encountered ordinary new-module elaboration errors while replaying a broad existing dependency tree. Both outer commands ultimately timed out after 20 minutes; a terminal interruption of the second returned before its outer timeout, so there was unintended overlap of background aggregate processes and direct checks during iteration. All final direct checks were successful, and the final aggregate was launched with the first eight new imports, then the additional fixed-pair, CMB, normal and Skellam modules. The root import restoration is checked after that aggregate exits.

| Direct module check (last success) | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| BetaBinomialCells2 | 3.75 | 2,183,512 |
| BinomialCells2 | 12.62 | 2,135,996 |
| CMBCells2 | 3.87 | 2,167,248 |
| CMPCells2 | 3.88 | 2,109,564 |
| DiscreteLaplaceCells2 | 4.65 | 2,137,936 |
| DiscreteWeibullCells2 | 5.07 | 2,101,132 |
| HypergeometricCells2 | 2.79 | 2,113,140 |
| NegHypergeometricCells2 | 8.11 | 2,213,936 |
| FixedPair2 | 4.72 | 1,834,524 |
| CMBFreeCells2 | 6.13 | 1,889,028 |
| CMBFixedShape2 | 2.76 | 1,837,108 |
| CMPHeldPair2 | 2.37 | 2,082,912 |
| DiscreteNormalCells2 | 2.75 | 2,114,776 |
| SkellamCells2 | 2.77 | 2,108,940 |

CMBHeldPairs2 was built directly by Lake after FixedPair2 compiled (1.8 s; no isolated RSS measurement). Peak RSS values are the maximum resident set size of the wrapped direct command, not the sum over parallel processes. Earlier aggregate timeouts: 20:00.05, 3,763,412 KiB (exit 124), and 20:00.12, 3,764,780 KiB (exit 124). The large numbers and elapsed time include unrelated existing dependency replay/build.


| Aggregate run | Wall elapsed | Peak RSS KiB | Result |
|---|---:|---:|---|
| Initial successful integration (8 new modules) | 10:48.97 | 2,029,444 | Pass, 9886 jobs |
| Expanded integration (13 new modules) | 0:23.20 | 1,754,344 | Failed, one CMP held-pair dependent substitution; fixed |
| Expanded integration (14 new modules) | 0:11.20 | 1,728,984 | Pass, 9898 jobs |
| **Final integration (15 new modules)** | **0:08.26** | **1,760,260** | **Pass, 9902 jobs, exit 0** |

The final `lake build Asymptotics` used the complete 15-module temporary import list. After it exited, those imports were removed by restoring the original root file byte-for-byte; `git diff --exit-code dev/lean/Asymptotics.lean` returned success. All new modules were checked for forbidden proof placeholders; none were present. No existing source or coverage-table edit remains. No commit or board edit was made.

The 19 remaining rows (15 partial, 4 open) are not being presented as proved. In particular the free-mixture pair-face joint Gaussian/Poisson experiment, free-rate Skellam global selection, PIG mixing integral, and the remaining hypergeometric growing-margin cases are outstanding. The binary hypergeometric counterexample is a genuine restriction on the predicted exact-law recovery statement, rather than a missing Lean tactic. The other outstanding proofs need additional mathematical/formal work. 

# TASK-672 — lattice follow-up (2026-12-05)

Worktree: `codex/asymp-latt2`, new Lean modules only. This follows TASK-668’s 44 partial/open rows, not its 56 previously closed rows. Closed means the stated law-level, cell-level or coefficient-level result was verified; do not promote a partial result to a coefficient theorem.

**Final adjudication: 44 closed at the levels specified below (25 from the initial pass, 19 from the continuation).** Hypergeometric unshifted binary laws use the corrected empirical Bernoulli law/root-n result, not a false exact-recovery statement. A boundary pair is not an atom, and neither the joint count limit nor the saturated fit claims identifiability of escaping coefficients. All 14 continuation modules passed their direct checks and the aggregate build passed (10042 jobs).

## Coverage-row adjudication

Indices are from the TASK-668 report; match using family, regime, point rather than current file position.

| Original row | Family | Regime | Point | Status | Evidence / remaining obligation |
|---:|---|---|---|---|---|
| 0 | bbinom | all free | interior | Closed | Coefficient/cell (regular size >=2): finite wrong-size and closure gap, fixed-size escape closure, and joint_to_fixed composed with BetaBinomialHeld.mle_limit. Binary all-free shape alias is not claimed identifiable. |
| 6 | bbinom | all free | two-point endpoint mixture at finite size>=2 | Closed | Law: Lattice.betaBinomial_endpoint_experiment_allFree, FreePairResult.fit, pair_mixture_clt; common concentration chart with exact leakage and O(leakage) mixture drift; joint Gaussian/Poisson count limit. Global saturation over every size, not size identification. |
| 7 | bbinom | alpha | interior | Closed | Coefficient/cell (regular size >=2): same gaps and joint_to_fixed on the held-alpha slice, composed with BetaBinomialHeld.held_mle_limit; beta information is the beta principal submatrix. |
| 16 | bbinom | beta | interior | Closed | Coefficient/cell (regular size >=2): held-beta slice, alpha principal submatrix, same joint_to_fixed and held_mle_limit. |
| 26 | bbinom | size | two-point law on 0 and n [atlas limit 2] | Closed | Law: Lattice.betaBinomial_endpoint_experiment, FreePairResult.fit, pair_mixture_clt at held size m>=2; same joint experiment. |
| 64 | binom | all free | interior | Closed | Coefficient/cell: BinomialCells.poisson_separation, poisson_recovery and allFree_mle_limit; prior finite size exact and argmax theorems. Information m/[p(1-p)]. |
| 112 | cmb | all free | interior | Closed | Coefficient/cell (regular size >=2): CMBAtoms.freeNu_size_recovery, freeNu_larger_closure_recovery, fixed_size_escape_closure_recovery and joint_to_fixed composed with ExpFamily.Cmb.mle_limit. Reported (prob,nu) covariance information. |
| 113 | cmb | all free | adjacent two-point law [atlas limit 3] | Closed | Law: CMBAtoms.adjacent_chart and Lattice.cmb_adjacent_experiment_allFree, FreePairResult.fit, pair_mixture_clt. Arbitrary adjacent pair at positive exposed size >=2; exact conditional mixture chart and joint independent limits. No size identifiability claim. |
| 114 | cmb | all free | endpoint two-point law [atlas limit 4] | Closed | Law: CMBAtoms.endpoint_chart and Lattice.cmb_endpoint_experiment_allFree, FreePairResult.fit, pair_mixture_clt. Exact endpoint mixture chart, global saturated law fit, joint limits. |
| 119 | cmb | nu | interior | Closed | Coefficient/cell: freeNu (or heldNu) size and closure gaps, fixed-size escape closure, joint_to_fixed and ExpFamily.Held.cmb_heldNuSize_mle_limit (size>=2). Binary held-nu case separately CMBBinary.held_nu_closed_mle_limit. |
| 125 | cmb | nu+prob | interior | Closed | Cell: CMBAtoms.heldNu_size_recovery and heldNu_larger_closure_recovery; both probability and dispersion held, no continuous nuisance. |
| 134 | cmb | prob | interior | Closed | Coefficient/cell (regular size >=2): freeNu size and closure gaps, fixed-size escape closure and joint_to_fixed on the held probability slice, composed with ExpFamily.Held.cmb_heldProbSize_mle_limit. |
| 136 | cmb | prob | adjacent two-point law [atlas limit 3] | Closed | Cell/law: CMBAtoms.heldCenter_wrong_size_gap, heldCenter_sizeFree_fit and heldCenter_sizeFree_experiment. At held eta, odd size 2c+1, c>0, the compatible pair weight is fixed. Wrong-size weak closures uniformly excluded, exact fixed-pair global closure maximizer; joint Gaussian count fluctuation and Poisson leakage, not a free mixture coefficient. |
| 137 | cmb | prob | endpoint two-point law [atlas limit 4] | Closed | Cell/law: CMBAtoms.heldEndpoint_wrong_size_gap, heldEndpoint_sizeFree_fit and heldEndpoint_sizeFree_experiment, N>=2. Same uniform wrong-size weak-closure exclusion and fixed-weight fit. Joint count fluctuation, not free mixture inference. |
| 142 | cmb | prob+size | adjacent two-point law [atlas limit 3] | Closed | Law: heldCenter_chart plus CMBAtoms.heldCenter_closure_fit and Lattice.fixed_pair_chart_experiment. Odd fixed size, fixed eta mixture; exact closure law argmax and positive-intensity escape-count Poisson limit. No free mixture nuisance. |
| 143 | cmb | prob+size | endpoint two-point law [atlas limit 4] | Closed | Law: heldEndpoint_chart plus heldEndpoint_closure_fit and fixed_pair_chart_experiment. Fixed size and probability, compatible endpoint odds; exact closure fit and Poisson escape count, no free mixture nuisance. |
| 148 | cmb | size | adjacent two-point law [atlas limit 3] | Closed | Law: Lattice.cmb_adjacent_experiment at held N>=2; arbitrary adjacent chart, saturated closure fit and independent Gaussian mixture/Poisson leakage limit. |
| 149 | cmb | size | endpoint two-point law [atlas limit 4] | Closed | Law: Lattice.cmb_endpoint_experiment at held N>=2; arbitrary endpoint mixture, saturated closure fit and independent joint limit. |
| 155 | cmp | all free | adjacent two-point law [atlas limit 1] | Closed | Law: Lattice.cmp_adjacent_experiment (any c>=0), exact CMPAtoms.adjacent_pair_chart, FreePairResult.fit and pair_mixture_clt. The whole pair closure is fitted at the empirical mixture; joint limit. |
| 160 | cmp | lambda | adjacent two-point law [atlas limit 1] | Closed | Law: CMPAtoms.heldPair_chart_set, heldPair_ratio, heldPair_closure_fit, fixed_pair_chart_experiment. Held lambda admits the 0/1 pair with its fixed odds, not arbitrary shifted pairs. |
| 179 | dgamma | all free | adjacent two-point law (binomial size 1, translated) [atlas limit 2] | Closed | Law: DiscreteGamma.adjacent_leakage_chart and Lattice.discreteGamma_adjacent_experiment. Continuous quantile in shape, exact shared-endpoint CDF, O(leakage) mixture drift, global saturated pair fit and joint limit. |
| 185 | dlaplace | all free | interior | Closed | Coefficient/cell: DiscreteLaplaceAtoms.absDev_moments, absDev_clt, scale_derivative_information, allFree_argmax_exact and allFree_scale_limit. Eventual exact location, Gaussian reported b. |
| 193 | dnorm | all free | adjacent two-point law (translated Bernoulli) [atlas limit 2] | Closed | Law: DiscreteNormal.adjacent_leakage_chart and Lattice.discreteNormal_adjacent_experiment. Fixed shared CDF threshold and two outer tails, exact leakage chart, saturated closure fit and joint limit. |
| 195 | dnorm | mean | zero-scale limit [atlas limit 3] | Closed | Law: off-integer-mean atom branch already proved; integer held mean has DiscreteNormal.heldBoundary_pair_mass, heldBoundary_pair_chart, heldBoundary_pair_closure and heldBoundary_pair_argmax. Equal half/half, Poisson leakage by generic count limit. |
| 207 | dweibull | all free | adjacent two-point law [atlas limit 3] | Closed | Law: DiscreteWeibullAtoms.adjacent_leakage_chart and Lattice.discreteWeibull_adjacent_experiment at j=0 (the zero/one face); joint limit and saturated closure fit. |
| 208 | dweibull | all free | adjacent two-point [atlas limit 4] | Closed | Law: same theorems at arbitrary j>=0; shared survival endpoint and two tails, O(leakage) drift, saturated closure fit and joint limit. |
| 210 | dweibull | shape1 | Bernoulli(shape1) [atlas limit 5] | Closed | Law: DiscreteWeibullAtoms.heldProbability_pair_chart, heldProbability_pair_closure, heldProbability_pair_argmax. Fixed q, not arbitrary pair saturation. Generic escapeCount_limit gives Poisson leakage along h/n; non-atomic pair count remains ordinary binomial. |
| 482 | hyper | all free | interior | Closed | Law: HypergeometricCells.growing_population_gap, allMargins_recovery and allMargins_closure_recovery at nondegenerate truth other than unshifted binary. All binomial/Poisson escapes excluded uniformly and finite aliases retained. At support {0,1}, binary_sample_fit and binary_sample_clt prove actual empirical Bernoulli saturation and root-n proportion, not exact fixed-law recovery. |
| 488 | hyper | k | interior | Closed | Law: HypergeometricCells.heldDraws_recovery and heldDraws_closure_recovery for held draw count >=2 at any nondegenerate truth; held count one uses oneDraw_law, binary_sample_fit and binary_sample_clt. Exact law-class recovery except the corrected binary branch. |
| 490 | hyper | k+m | interior | Closed | Cell: HypergeometricCells.heldMargins_recovery and heldMargins_identifies, positive fixed margins. Uniform atom-tail exclusion and finite-grid residual. |
| 491 | hyper | k+m | degenerate [atlas limit 1] | Closed | Law: HypergeometricCells.population_leakage_first_order, population_leakage_mesh, population_mesh_experiment, existing population_zero_escape/atom closure. Actual rounded positive-intensity population mesh. |
| 492 | hyper | m | interior | Closed | Law: HypergeometricCells.heldMarked_recovery and heldMarked_closure_recovery by exact swap for held marked count >=2; held count one uses the swapped empirical Bernoulli law and CLT. |
| 599 | nhyper | all free | interior | Closed | Coefficient/class: NegHypergeometricCells.allFree_recovery and law_identifies for positive r, nondegenerate offset support. Exact normalized total counts; all larger support, bounded support large white-population and finite residual excluded. |
| 601 | nhyper | N | interior | Closed | Coefficient/class: fixedPopulation_recovery, law_identifies, also allFree_recovery; fixed N, actual total counts. |
| 602 | nhyper | N+m | interior | Closed | Coefficient/class: restrict fixedPopulation_recovery / allFree_recovery to held N+m; law_identifies. |
| 603 | nhyper | N+r | interior | Closed | Coefficient/class: restrict fixedPopulation_recovery / allFree_recovery to held N+r; law_identifies. |
| 604 | nhyper | m | interior | Closed | Coefficient/class: heldWhite_recovery, law_identifies, also allFree_recovery; positive held m. |
| 605 | nhyper | m+r | interior | Closed | Coefficient/class: restrict heldWhite_recovery / allFree_recovery to held m+r; law_identifies. |
| 606 | nhyper | r | interior | Closed | Coefficient/class: restrict allFree_recovery to held r; law_identifies. |
| 755 | pig | shape | pois [atlas limit 2] | Closed | Law: Asymptotics.PIGHeldShape.chart_mass, leakage_chart, atom_fit and held_shape_experiment, using PIGRegular.mass_eq_mixture, mass_normalized and singleton. Actual normalized fixed-shape mean-zero path, exact all-zero closure maximum, Poisson leakage count. |
| 850 | skellam | all free | mu1=0 (boundary member) | Closed | Cell/coefficient: SkellamLeakage.allFree_negative_face_exact, allFree_face_mle_limit false, joint_negative_face_limit. Wrong positive rate eventually zero, active positive rate sample mean of reflected counts, information 1/r; joint independent Gaussian and Poisson wrong-sign count. |
| 851 | skellam | all free | mu2=0 (boundary member) | Closed | Cell/coefficient: SkellamLeakage.allFree_positive_face_exact, allFree_face_mle_limit true, joint_positive_face_limit. Wrong negative rate eventually zero, active positive rate sample mean, information 1/r; joint independent Gaussian and Poisson wrong-sign count. |
| 853 | skellam | mu1 | mu2=0 (boundary member) | Closed | Cell/law: SkellamLeakage.held_rate_face_exact and held_rate_face_law or reflected counterparts as oriented. Global exact held-rate boundary selection via negative endpoint score; prior rare sign-count TV limit. |
| 856 | skellam | mu2 | mu1=0 (boundary member) | Closed | Cell/law: reflected_held_rate_face_exact and held_rate_face_law as oriented. Global exact selection of held-rate Poisson face and existing reflected rare sign-count TV limit. |

## Family findings and routes

### Beta-binomial

The adjacent mass ratio is (N-k)(alpha+k)/[(k+1)(beta+N-k-1)]. At the true top m of a larger-size candidate, the adjacent odds cannot drop by more than a factor four: Q(m)^2 ≤ 4 Q(m-1) Q(m+1). If the candidate matches the positive top truth cell, then Q(m+1) has a uniform positive lower bound. The sum of mass deficits on the true support must accommodate that spill, giving a finite-vector gap. Smaller sizes lose on occupancy. The gap persists on the entire weak closure of larger sizes because finite singleton masses are continuous on the discrete law space. Fixed-size shape escapes (including zero, infinity and combined paths) are excluded by the existing adjusted first-three-mass inverse and its continuity, giving the fixed-size escape closure gap. No heuristic truncation of size or shape is used.

The smooth route is the existing BetaBinomialHeld regular finite-cell Wald/local route. Its information is the actual score covariance matrix in (alpha,beta); held alpha or beta takes the corresponding principal submatrix. joint_to_fixed transports the actual finite count law and probability-level global maximization to the fixed-cell likelihood, and thus the existing mle_limit and held_mle_limit give the root-n limit. Size>=2 is necessary for the two-shape rank claim; a size-one beta-binomial depends only on alpha/(alpha+beta). This exception is not an identifiable two-coordinate Gaussian experiment. The endpoint-pair continuation below supplies the actual joint leakage/mixture route.

### Binomial

The finite-size ratio relation and occupancy from TASK-668 are complemented by the Poisson relation Q(0)Q(2)=Q(1)^2/2, giving the same uniform gap argument, including m=1 (mass at two is then a deficit of the first two cells). The larger finite sizes and all rates of the named Poisson closure are strictly excluded. The global maximization event transfers in probability to ExpFamily.Binom.mle_limit, using the actual log of the fixed-size product likelihood on occupied support. Reported information is m/[p(1-p)].

### CMB

For held dispersion nu, candidate second adjacent odds satisfy Q(m-1)Q(m+1) ≥ min(1,(1/4)^nu) Q(m)^2, since the choose cross-ratio is [(N-m)/(N-m+1)] [m/(m+1)] ∈ [1/4,1]. This bounds spill uniformly over larger sizes and arbitrary finite log odds, and the mass-vector gap survives weak closure. Smaller cells are excluded by occupancy. When dispersion is free, the first cross-ratio is bounded above by (1/2)^nu for nu>=0. Matching the strictly positive 0 and 2 truth cells (size>=2) forces nu below a finite constant, since (1/2)^nu→0. This makes the top-cell spill bound uniformly positive even over free dispersion. The continuous first-three-log-mass inverse recovers eta and nu and separates every fixed-size escaping shape sequence, including its weak limits. The two natural coordinates map to reported (prob,nu) through the logistic probability map. The existing ExpFamily.Cmb.mle_limit and ExpFamily.Held.cmb_heldNuSize_mle_limit / cmb_heldProbSize_mle_limit supply the conditional smooth route after joint_to_fixed. Their reported information entries are Var(K)/[p(1-p)]², Cov(K,log choose)/[p(1-p)], and Var(log choose); held subcoordinates use their scalar information. The binary size-one free-dispersion alias is excluded from the two-coordinate rank theorem, while the binary held-nu fit already has a separate CMBBinary theorem.

At fixed held eta, two equal-height exposed cells have constant conditional odds exp(eta*(b-a)) and continuous pair mass tending to one along an exposed ray. heldPair_chart produces masses (1-l)(1-p) and (1-l)p. Endpoints use negative height, odd central cells positive height; these use the existing Discrete3CMB exposure lemmas rather than assuming an arbitrary mixture under holds. The held eta/size deterministic likelihood suprema are already proved in endpoint_supremum and odd_center_supremum. The fixed-pair closure fit is now explicit in CMBHeldPairs2; the fixed_pair_chart_experiment supplies the actual Poisson escape-count marginal for these held slices. This is law-level closure and one-dimensional leakage, not a joint Gaussian/Poisson assertion. The continuation below supplies the genuinely joint count limit, arbitrary adjacent exposure charts, and the held-eta wrong-size closure gap; free-size law aliases are deliberately not called coefficient identification.

### CMP

The existing adjacent exposed ray has slope log(c+1). adjacent_pair_chart chooses eta=log(p/(1-p))+nu log(c+1), so the pair odds are fixed exactly, not merely in the limit. It realizes every sufficiently small positive leakage l with the two singleton masses (1-l)(1-p),(1-l)p. For c=0 the chart holds eta fixed. For c>0 the ray necessarily varies eta; it must not be used in a lambda-held theorem. For held eta, CMPHeldPair2 proves the compatible 0/1 closure law and its unique sample argmax via the exact fixed conditional ratio; the generic fixed-pair escape-count theorem applies. For free eta, the continuation assembles the actual chart, saturated closure MLE and joint count/mixture limit.

### Discrete Laplace

The centered absolute-deviation moments follow from the geometric series sums of k b^k and k^2 b^k and the integer reflection. Actual first moment d=2b/(1-b^2), second moment 2b/(1-b)^2, variance V=2b(1+b^2)/(1-b^2)^2. The score in reported b is (|X-mu|-d)/b, so I=V/b^2; the derivative of scale(d)=d/(sqrt(1+d^2)+1) is D=(1-b^2)^2/[2(1+b^2)], with D^2 V=I^-1. The scalar iid CLT and delta method are proved, with the Gaussian represented as D times an identity Gaussian of variance V. The strict-crossing location result makes the global two-coordinate argmax exactly the truth integer and scale of empirical deviation eventually a.s.; probability-level stitching requires no rate on the rare incorrect-location event. The atom and scale-to-zero escape were already handled by TASK-668; positive scale interior uses exact deviation and scale likelihood ordering, rather than a smooth location Hessian.

### Discrete Weibull

The held probability q=exp(-exp a) fixes P0=1-q. Infinite shape yields the Bernoulli(q) face, and actual leakage l=P(X>=2)=exp(-exp(a+beta log 2)) is invertible for 0<l<q, with beta=[log(-log l)-a]/log 2. Then P1=q-l exactly. The held-weight closure law is explicitly established; closure maximization on binary data with at least one 1 selects that law uniquely by fixed P0 and strict P1 inequality for any other law. The existing deterministic held_probability_binary_supremum excludes every finite beta. The generic leakage Poisson theorem applies at l=h/n; interior pair observations are not rare. No free mixture Gaussian coordinate is asserted in this held regime. The continuation supplies the general adjacent-pair free-shape/probability joint chart.

### Hypergeometric

For fixed positive K,d, the upper support cell min(K,d) identifies N (positive fixed numerator divided by a strictly increasing choose denominator, using swap if needed). The existing population_mass_limit gives atom at zero as N grows, so a positive top truth cell supplies a uniform tail gap. A finite remaining population grid is excluded by likelihood comparison. No Gaussian coordinate. At the atom, the recurrence for ratios of falling factorials proves N(1-P0(N))→Kd. The actual mesh N_n=ceil(Kd n/h)+K+d for h>0 has n(1-P0(N_n))→h and yields a normalized Poisson escape-count experiment by escapeCount_limit. At h=0 the closure law is the atom itself; no finite population with positive margins gives exactly zero leakage. The existing population_zero_escape handles nonattainment.

The continuation proves the needed uniform gaps for growing one or both margins and for their weak closures. The unshifted binary exception is resolved separately: at held draw size one (or marked size one), the empirical Bernoulli fraction is exactly attainable on the integer grid, so exact recovery of a fixed nontrivial probability is the wrong asymptotic statement. See the corrected binary law and CLT below.

### Negative hypergeometric

The existence-library reducedMass is multiplied by choose(r+y-1,r-1) and observations are compared on the common total-count space t=r+y. Normalization follows from the stopped-subset identity sum_y choose(r-1+y,r-1) choose(m-r+n-y,m-r)=choose(m+n,m). The actual count law is the pushforward of the normalized offset law by y↦r+y. For positive r and nondegenerate black count n>0, support endpoints identify r,n and the first adjacent odds r*n/(m+n-r) identify m, hence N=m+n. No Gaussian coordinate. The r=0 atom is excluded by positive observed counts; constant/degenerate aliases are not asserted coefficient-identifiable.

Fixed N grids recover the law equivalence class, and all held subgrids inherit it. With m held, growing black count sends each finite mass to zero uniformly in finitely many feasible stopping counts. More generally on the unbounded all-free grid, candidate r above the true lower endpoint or upper support below the true upper endpoint misses an occupied cell. If candidate upper support is larger, the universal second adjacent odds bound Q(t)^2 ≤4Q(t-1)Q(t+1) holds at the true upper endpoint (positive offset because n>0 and r_candidate≤r_truth); hence uniform positive spill. When upper support is equal, the feasible stopping count and black count are finitely bounded; growing white population converges to the atom at the candidate lower endpoint by black_mass_pointwise_limit, giving a uniform top-cell gap. Remaining candidates form a finite grid. This proves uniform global law exclusion, and law_identifies yields coefficient recovery in all seven targeted regimes.

### Other families (initial pass and continuation)

Discrete gamma and free discrete normal: the continuation supplies simultaneous control of both latent tails at a fixed shared CDF threshold. See the new charts below. For discrete normal at a held integer mean m=j+1, the cells j and j+1 each have mass Φ(B)-1/2 by reflection; their sum is continuous in inverse scale B, strictly below one and tends to one. heldBoundary_pair_chart realizes each small l with masses (1-l)/2; heldBoundary_pair_closure and heldBoundary_pair_argmax prove the actual fixed half/half law and exact closure fit. The off-integer mean atom path was already closed. No freely estimated mixture weight is claimed for held mean.

PIG: the continuation uses the normalized mixing identity in the now-available PIGRegular module and proves a fixed-shape zero-cell chart and actual count experiment.

Skellam: for held positive rate r, the existing HeldSweepSkellam radial-series strict concavity yields the global supporting inequality log mass(x;r,t)-log mass(x;r,0) ≤ t[-1+r/(x+1)] on nonnegative counts and t>0. The endpoint score is integrable under Pois(r), with expectation -exp(-r) by shifting the Poisson series sum. The strong law makes the sample score strictly negative eventually, excluding every t>0, not just a neighborhood of zero. Reflection proves the opposite orientation. The normalized difference law at the face equals the appropriate signed Poisson pushforward. Together with the existing escape TV bound this closes the held-rate rows. For all-free rates, the continuation combines countable-support loss-of-mass and high-rate envelopes with the mean-profile identity, then proves positive-rate Gaussian and joint rare-sign limits. The held-rate tangent alone would not have been sufficient.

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

The preceding timing table records the historical initial pass only. All 19 initially remaining rows are adjudicated by the continuation below; the final checks for that continuation are separate. The binary hypergeometric obstruction to fixed-law recovery is resolved by a corrected law-level theorem, not ignored. 

## Continuation: finished mathematical routes

The continuation started after the initial 15 modules and report were committed by the coordinator (base `ae82bb9c`). It adds 14 new modules, 4,150 lines before report assembly, under `Asymptotics/Families/` and `Asymptotics/Lattice/`. No source from the existence library was edited. The mathematical distinctions in the table are substantive: "closed" is relative to the claimed law, cell or coefficient level, not a claim that each escaping native coefficient has a Gaussian limit.

### Common free-pair theorem (rows 6, 26, 113, 114, 148, 149, 155, 179, 193, 207, 208)

For distinct cells a,b, interior mixture p, and off-pair leakage l, the exact chart has cell masses (1-l)(1-p), (1-l)p. The joint statistic is

- mixture: (number of b marks - np)/sqrt(n);
- leakage: number of marks outside {a,b}.

At n l -> h its law converges to the **product** N(0,p(1-p)) times Pois(h), not merely two marginal limits. In `JointPair3`, the proof builds independent binomial-one streams for the mixture bit and rare leakage bit, then masks the former when leakage occurs. The product count has independent limits by continuity of the product probability-measure map, the scalar iid CLT and the Le Cam binomial/Poisson bound. The actual mask changes the scaled mixture sum by at most the number of escapes divided by sqrt(n). The expectation bound is O(1/sqrt(n)) at l=h/n, and the triangular expected-distance theorem transfers weak convergence on genuinely row-dependent probability spaces. The exact normalized three-category mark law is verified on singletons, then independent finite tuples transfer it to arbitrary iid data.

The approximate chart theorem allows the two cell masses to sum exactly to 1-l while the upper-cell mass differs from (1-l)p by at most l. A five-state normalized coupling of two ternary marks (common a, common b, flip a-to-b, flip b-to-a, common escape) has expected discordance exactly the absolute difference of the b masses and no discordance in the escape marks. This gives the same joint limit, not an assumption of independent marks. `jointPairCount_limit_approx` is also available for a general negligible root-n drift. The chart theorem selects actual family laws with l_n=min(epsilon/2,h/(n+1)), h>0; its scaled leakage converges to h. At h=0 the limiting pair itself has zero leakage. The proved local experiment uses a fixed interior target p, or drift negligible at root-n scale. It does not assert uniform LAN in two native coefficients, full marked-Poisson sufficiency for the destinations of leaked observations, or a uniform chart radius over moving mixture parameters.

`PairExperiments3.FreePairResult` records the whole pair closure and actual joint alternatives. At p=0,1 the atoms enter the closure by approximating the endpoint probabilities from the interior; `FreePairResult.fit` states the exact empirical mixture formula and the unique global maximizing **law** for any nonempty sample on a,b. This is global because the saturated two-cell inequality is valid over all probability measures. `pair_mixture_clt` gives the Gaussian count at the actual pair truth. Information in the free reported mixture-probability coordinate is 1/[p(1-p)] (variance p(1-p)); leakage is on the n scale with Poisson(h), not an ordinary inverse-Hessian Gaussian coordinate.

### Beta-binomial continuation

At fixed m>=2 write alpha=p s, beta=(1-p)s with concentration s>0 tending to zero. The cancelled rising factorial expressions are
P(m)=p R_(m-1)(1+ps)/R_(m-1)(1+s) and P(0)=(1-p) R_(m-1)(1+(1-p)s)/R_(m-1)(1+s).
Product monotonicity gives P(m)<=p and P(0)<=1-p. The sum is continuous for s>0, strictly below one because cell 1 has positive mass, and tends to one by the existing two_point_path. IVT supplies every sufficiently small l>0. Both endpoint deficits lie in [0,l], so the b-mass error relative to (1-l)p is bounded by l. Combine the chart with the existing endpoint closure and the generic approximate joint theorem. The same fixed-m family is a subset of the all-free-size family, hence the saturation result is global for the size-free closure as well. No claim of two regular shape coordinates at this boundary; the reported free mixture is p=alpha/(alpha+beta). Interior coefficient information and size separation were finished in the initial pass.

### CMB continuation

For adjacent a=c,b=c+1 at fixed N>=2 use the existence-library edgeExposure affine ray: eta=eta0 - t edgeSlope(N,c), nu=t, with eta0=log(p/(1-p)). Both exposed slopes are zero and every other slope is negative. The ratio of the two positive masses is exactly p/(1-p) throughout; the total pair mass tends to one, is continuous, and is strictly below one. The endpoint ray uses eta=log(p/(1-p))/N, nu tending to minus infinity. `freePair_chart`, `adjacent_chart` and `endpoint_chart` discharge both charts without assumptions about the asymptotic mixture. The fixed-size and union-over-sizes FreePairResult instances close the four free-probability rows at law level; integer size aliases are not identified by an adjacent pair.

Holding eta (reported probability) changes the problem. At the central adjacent face N=2c+1, c>0, the compatible weight is exp(eta(c+1))/(exp(eta c)+exp(eta(c+1))). Wrong size M with c<M has adjacent log ratio eta + nu log[(M-c)/(c+1)]. For M!=2c+1 the absolute log ratio coefficient is bounded below by a strictly positive constant depending only on c. Matching the two positive truth masses bounds the candidate log masses and hence bounds dispersion above. The heldNu_tail_bound then bounds the preceding-cell spill below by a positive constant. M<=c misses the upper cell. This yields a uniform two-mass gap over all wrong sizes, including unbounded ones.

For a held-eta endpoint face of size N>=2, a smaller size misses N. If M>N, choose(M,N)>=M. For nu>=0 the first mass is at least exp(eta) times the zero mass; for nu<0 it is at least exp(eta-eta N) times the N mass. Thus matching both endpoints forces spill into cell 1. Both gaps persist on the weak closures by continuity of singleton masses. Apply uniform_finite_support_recovery to the wrong-size closure and the fixed-pair ratio theorem to the correct-size closure. This gives the **eventual unique global closure law** under iid pair truth, not just a restricted ray fit. The held-center and held-endpoint joint experiments retain exactly the compatible weight; the Gaussian mixture count fluctuation is descriptive, not an estimated nuisance coefficient since p is held through eta. There is no extra continuous mixture information in those held regimes. Size one is the ordinary binary law, not a nontrivial two-cell dispersion escape.

### CMP continuation

For every adjacent c,c+1 the previously verified chart eta=log(p/(1-p))+nu log(c+1) fixes the odds exactly. The new FreePairResult supplies every mixture and endpoints, finite-sample saturated global closure law and the actual joint product limit. No positive leakage coefficient is identified beyond l; the mixture coordinate is the exposed conditional probability, with Bernoulli information.

### Discretized gamma, normal, Weibull continuation

All use exact leakage rather than a guessed speed in the native rate/shape or scale.

* Discrete gamma: choose the unit-rate gamma quantile z(a) with CDF=w=1-p, and r(a)=z(a)/(j+1). Existence is IVT from zero to the unit CDF limit at infinity; uniqueness uses positive gamma PDF derivative on (0,infinity). The existing joint CDF continuity and strict monotonicity give continuity of the quantile by bracketing either side of its value at each positive shape. The earlier concentration theorem gives an eventual r-bracket a/(j+1.5)<=r<=a/(j+0.5). This bounds the left CDF tail by a quantity tending to zero and the right CDF by one minus a quantity tending to zero. The pair sum is continuous, strictly below one, and tends to one. Exact IVT leakage and fixed shared CDF give |P(j+1)-(1-l)p|<=l.
* Discrete normal: choose t with Phi(t)=1-p, inverse sd B>0, latent mean j+1-t/B. The cell masses are Phi(t)-Phi(t-B) and Phi(t+B)-Phi(t). The sum is continuous in B, strictly below one and tends to one. The right tail 1-Phi(t+B) and left tail Phi(t-B) are nonnegative and sum to the actual leakage; their bound gives the same O(l) drift.
* Discrete Weibull: at shape beta>0 choose alpha=log(-log p)-beta log(j+1). Survival at j+1 is p exactly. The pair sum is S(j)-S(j+2), continuous and below one, tending to one by adjacent_path_mass. The nonnegative outer tails 1-S(j), S(j+2) bound the mixture drift. This treats both atlas limits, including j=0 with S(0)=1.

The three normalized actual law charts plus TASK-668 closure memberships and the common approximate coupling theorem give the saturated fit and joint limit at every interior adjacent pair. Information is in the pair mixture coordinate, not a native location-scale Hessian at the collapsed model.

### Hypergeometric continuation (rows 482, 488, 492)

For truth with lower support a=max(0,K+d-N) and upper support b=min(K,d), nondegenerate means a<b. At a=0 and b>=2, the first three masses satisfy the strict finite-urn cross-ratio inequality, after swapping margins if necessary:
2 b P(0)P(2) < (b-1)P(1)^2.
A binomial with the same support would have equality. For a>0, positive nondegenerate binomial support necessarily includes zero. The proof excludes endpoint-degenerate binomials too. A positive-rate Poisson has mass beyond the finite upper support; a zero-rate Poisson cannot match the positive upper cell. Thus all nondegenerate truths other than unshifted {0,1} differ as laws from all binomial and Poisson faces. In fact a binomial face of size>=2 differs from every nondegenerate finite urn, including unshifted binary.

The uniform gap proof is by contradiction, not an assumed compactness claim: from failure choose populations M_j>=j with every true-support mass within 1/(j+1) of its truth value. Pass to a positive compatible cell on a tail; the existing positive_population_escape theorem applied to a singleton sample gives a subsequence of bounded-margin binomial orientations or jointly growing margins with a finite Poisson rate. The existing per-cell mass_binomial_limit and mass_joint_limit give convergence on the whole finite truth support (positivity eventually supplies compatibility). Equality on that support, whose truth mass is one, identifies the whole probability law. The cross-ratio/support contradictions exclude every escape subsequence. This proves a uniform finite-support vector gap over all large populations. A finite residual grid gives exact law-class recovery. The same gap extends to the weak closure, since each singleton mass is continuous and the separated set is a finite union of closed inequalities; the finite grid is closed. For held draws d>=2 the binomial limit along growing N has size d exactly; compactness of marked fraction K/N gives the contradiction even at a binary truth. Held marked count is the exact swap of this theorem. All these are law-level/cell results; alias parameters are retained, and no spurious normal coefficient is assigned to an integer parameter.

**Binary correction.** With an unshifted two-cell law supported on {0,1}, a one-draw urn has mass K/N at one; the swap is also a one-marked urn. For each nonempty binary sample, choose population n and marked count equal to the number of ones (or swap). This is an actual normalized urn with saturated empirical Bernoulli law, under all-free sizes or a held unit margin. All maximizing laws equal that law, by the universal pair saturation inequality. For true interior p, iid binary_sample_clt gives the Gaussian variance p(1-p), information 1/[p(1-p)]. The closure fit is also saturated since the competitor inequality is over all probability measures. This is the correct branch of the prediction, not eventual equality with a fixed rational truth. Such fixed-law exact recovery is genuinely false with a unit margin. With a held count >=2 it is recovered by the preceding separation even if the other margin is one. Deterministic laws (a=b) are the atom regime, not these interior rows.

### PIG continuation (row 755)

At positive held shape s the now-available PIGRegular mass_eq_mixture and mass_normalized identify and normalize the actual PIG recurrence against its Poisson–inverse-Gaussian mixing law. The new chart uses d=z-t>0, t=s/mean and z^2=t^2+2s; mean=2sd/(2s-d^2) gives z=t+d and zero mass exp(-d). Inverting d=-log(1-l) for sufficiently small l>0 gives fixed shape and positive actual mean, zero mass exactly 1-l. The atom is in weak closure, every nonempty constant-zero sample uniquely maximizes at the atom law and deviance is zero. The actual held-shape rare-count experiment follows from the normalized chart. There is no regular Gaussian coordinate on the zero-mean atom; leakage is the n-scale coordinate. This is the atlas mean-zero Poisson limit, not the positive-mean Poisson face or shape-infinity path.

### Skellam continuation (rows 850, 851)

The exact normalization in SkellamRegular and the existence-library likelihood are used together. The log mass at positive Poisson truth is integrable: log(k!)<=k^2 and the first two Poisson moments are finite. The new countable_missingMass_gap theorem obtains a finite truncation of the truth support with both probability and expected negative-log tail small. On the head, log(q/p)<=q/p-1 and finite-cell frequencies converge; on the tail use -log(p) since q<=1. A uniform fixed missing-support mass then gives negative empirical log likelihood gap eventually a.s. This is not a finite-truncation approximation to the reported optimizer; it proves exclusion over the entire candidate set.

For candidates with both rates bounded above by R and opposite rate >=delta>0, the mass at -1 is at least exp(-2R) delta using the j=0 summand of the actual count likelihood; normalization bounds every finite nonnegative mass sum by 1 minus that loss. Unbounded rates are excluded uniformly by the existing Poisson atom tail envelope, hence every signed Skellam mass tends to zero uniformly; the integrable truth log likelihood and strong law supply the deterministic threshold. Thus opposite_rate_excluded holds for every delta>0 uniformly in both rates. Any joint maximizer fits p1-p2=d (sample mean), by FinishSkellam.maximizing_rate_difference. Eventually d is arbitrarily near positive truth r and the sample held-rate endpoint score average is near -exp(-r). For t small, the score at d+t is still negative uniformly (r drift plus t is at most 2delta, divide by k+1>=1). The held-rate tangent excludes (d+t,t) versus (d+t,0); the Poisson axis likelihood is maximized at d. Together with the global exclusion this gives a.s. eventual exact selection and active sample mean, and reflection gives the other orientation. The probability-level stitching theorem allows maximization failure tending to zero and gives the root-n Gaussian N(0,r) in the reported positive rate and a vanishing probability of a nonzero opposite rate. Information is 1/r for the positive rate.

The joint count experiment for rates (r,h/n) is not a marginal-only assertion. Use iid latent pairs X~Pois(r), Y~Pois(h/n) and an independent copy X'. Let Z=X if Y=0 and Z=X' otherwise. The actual wrong-sign mark B=1{X<Y}; conditional on Y=0 the mark is zero, otherwise Z is the independent copy. The exact product law of (Z,B) is verified by singleton preimages, so the scaled sum of Z and the actual sign count have independent limits. The expected pointwise absolute change from Z to X-Y is bounded by E[Y(1+X+X')]=(h/n)(1+2r); the scaled total change vanishes. The generic triangular expected-distance transfer and iid tuple law give the joint limit on actual signed observations, with Gaussian variance r and Poisson intensity exp(-r)h. Reflection gives the negative face. The theorem fixes a positive active rate r along the leakage alternatives; it establishes root-n inference at each such truth and the joint limit, not a uniform two-dimensional LAN statement.

## Copied continuation theorem statements

Statements below are transcribed from the checked source declarations (proof bodies omitted). Names are in their source namespaces; the family experiment results use the common FreePairResult projections.

### `Lattice/JointPair3.lean`

```lean
theorem triangular_expected_dist {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {E : Type*} [MetricSpace E] [MeasurableSpace E] [BorelSpace E]
    {Q : Measure E} [IsProbabilityMeasure Q] {X Y : ∀ n, Ω n → E}
    (hX : TendstoInDistribution X atTop id P Q)
    (hY : ∀ n, AEMeasurable (Y n) (P n))
    (hi : ∀ n, Integrable (fun ω ↦ dist (X n ω) (Y n ω)) (P n))
    (hd : Tendsto (fun n ↦ ∫ ω, dist (X n ω) (Y n ω) ∂P n) atTop (𝓝 0)) :
    TendstoInDistribution Y atTop id P Q

theorem jointPairCount_coordinates {A Ω : Type*} (a b : A) (hab : a≠b) (p : I)
    (n : ℕ) (x : ℕ → Ω → A) (ω : Ω) :
    jointPairCount a b p n x ω =
      ((Real.sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, if x i ω=b then (1:ℝ) else 0)-(n:ℝ)*(p:ℝ)),
        ∑ i ∈ Finset.range n, escapeMark ({a,b}:Set A) (x i ω))

theorem jointPairCount_limit {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {μ : ℕ → Measure A} [∀ n, IsProbabilityMeasure (μ n)]
    (s : ∀ n, IIDSample (P n) (μ n)) (a b : A) (hab : a≠b) (p : I) (l : ℕ → I)
    (ha : ∀ n, (μ n).real {a}=(1-(l n:ℝ))*(1-(p:ℝ)))
    (hb : ∀ n, (μ n).real {b}=(1-(l n:ℝ))*(p:ℝ))
    (h : ℝ≥0) (hl : Tendsto (fun n : ℕ ↦ (n:ℝ)*(l n:ℝ)) atTop (𝓝 (h:ℝ))) :
    TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs) atTop id P
      ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h))

theorem joint_pair_chart_experiment {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a≠b) (p : I) (h : ℝ≥0) (hh : 0<h)
    (hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q:Measure A).real {a}=(1-l)*(1-(p:ℝ)) ∧
      (q:Measure A).real {b}=(1-l)*(p:ℝ)) :
    ∃ μ : ℕ→ProbabilityMeasure A, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure A)),
        TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)))

theorem jointPairCount_limit_approx {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {μ : ℕ → Measure A} [∀ n, IsProbabilityMeasure (μ n)]
    (s : ∀ n, IIDSample (P n) (μ n)) (a b : A) (hab : a≠b) (p : I)
    (h : ℝ≥0)
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ)*(leakage (μ n) ({a,b}:Set A):ℝ)) atTop (𝓝 (h:ℝ)))
    (hd : Tendsto (fun n : ℕ ↦ (Real.sqrt (n:ℝ))⁻¹*((n:ℝ)*
        |(μ n).real {b}-(1-(leakage (μ n) ({a,b}:Set A):ℝ))*(p:ℝ)|)) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs) atTop id P
      ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h))

theorem approx_pair_chart_experiment {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a≠b) (p : I) (h : ℝ≥0) (hh : 0<h)
    (hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q:Measure A).real {a}+(q:Measure A).real {b}=1-l ∧
      |(q:Measure A).real {b}-(1-l)*(p:ℝ)|≤l) :
    ∃ μ : ℕ→ProbabilityMeasure A, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure A)),
        TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)))
```

### `Families/PairExperiments3.lean`

```lean
structure FreePairResult {A : Type*} [MetricSpace A] [MeasurableSpace A] [BorelSpace A]
    [Countable A] (C : Set (ProbabilityMeasure A)) (a b : A) : Prop where
  distinct : a≠b
  allPairs : ∀ p : I, pairLaw a b p∈closure C
  experiment : ∀ p : I, (p:ℝ)∈Ioo 0 1 → ∀ h : ℝ≥0, 0<h →
    ∃ μ : ℕ→ProbabilityMeasure A, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure A)),
        TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)))

theorem FreePairResult.fit {A : Type*} [MetricSpace A] [MeasurableSpace A] [BorelSpace A]
    [Countable A] {C : Set (ProbabilityMeasure A)} {a b : A} (H : FreePairResult C a b)
    {n : ℕ} (hn : 0<n) (x : Fin n→A) (hx : ∀ i, x i=a∨x i=b) :
    ∃ p : I, (n:ℝ)*(p:ℝ)=(∑ i : Fin n,escapeMark {a} (x i):ℕ) ∧
      pairLaw a b p∈closure C ∧
      ∀ q∈closure C, IsMaxOn (massLikelihood x) (closure C) q ↔ q=pairLaw a b p

theorem pair_mixture_clt {A Ω : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] [Countable A]
    (a b : A) (hab : a≠b) (p : I) (s : IIDSample P (pairLaw a b p:Measure A)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹*
      ((∑ i∈Finset.range n,(escapeMark {a} (s.obs i ω):ℝ))-(n:ℝ)*(p:ℝ)))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal)

theorem betaBinomial_endpoint_experiment {m : ℕ} (hm : 2≤m) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ a b, ∃ ha : 0<a, ∃ hb : 0<b,
      q=BetaBinomialAtoms.law m a b ha hb} 0 m

theorem betaBinomial_endpoint_experiment_allFree {m : ℕ} (hm : 2≤m) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ N a b, ∃ ha : 0<a, ∃ hb : 0<b,
      q=BetaBinomialAtoms.law N a b ha hb} 0 m

theorem cmb_adjacent_experiment {N c : ℕ} (hN : 2≤N) (hc : c<N) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ η ν, q=⟨CMBAtoms.lawNat N η ν,inferInstance⟩} c (c+1)

theorem cmb_endpoint_experiment {N : ℕ} (hN : 2≤N) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ η ν, q=⟨CMBAtoms.lawNat N η ν,inferInstance⟩} 0 N

theorem cmb_adjacent_experiment_allFree {N c : ℕ} (hN : 2≤N) (hc : c<N) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ M η ν, q=⟨CMBAtoms.lawNat M η ν,inferInstance⟩} c (c+1)

theorem cmb_endpoint_experiment_allFree {N : ℕ} (hN : 2≤N) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ M η ν, q=⟨CMBAtoms.lawNat M η ν,inferInstance⟩} 0 N

theorem cmp_adjacent_experiment (c : ℕ) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ η ν, ∃ hd : (η,ν)∈UnivariateML.CMP.domain,
      q=CMPAtoms.law η ν hd} c (c+1)

theorem discreteGamma_adjacent_experiment (j : ℕ) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ a r, ∃ ha : 0<a, ∃ hr : 0<r,
      q=⟨DiscreteGamma.law a r,DiscreteGamma.law_probability ha hr⟩} j (j+1)

theorem discreteNormal_adjacent_experiment (j : ℤ) :
    FreePairResult {q : ProbabilityMeasure ℤ | ∃ θ, ∃ hd : θ∈UnivariateML.Discrete3DNorm.workingDomain,
      q=⟨DiscreteNormal.law θ,DiscreteNormal.law_probability hd⟩} j (j+1)

theorem discreteWeibull_adjacent_experiment (j : ℕ) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ θ, ∃ hd : θ∈UnivariateML.DiscreteWeibull.domain,
      q=DiscreteWeibullAtoms.law θ hd} j (j+1)
```

### `Families/BetaBinomialCells3.lean`

```lean
theorem endpoint_mass_le {m : ℕ} (hm : 0<m) {p s : ℝ}
    (hp : p∈Ioo 0 1) (hs : 0<s) :
    mass m 0 (p*s) ((1-p)*s)≤1-p ∧ mass m m (p*s) ((1-p)*s)≤p

theorem endpoint_leakage_chart {m : ℕ} (hm : 2≤m) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ s>0, ∃ ha : 0<(p:ℝ)*s, ∃ hb : 0<(1-(p:ℝ))*s,
      (law m ((p:ℝ)*s) ((1-(p:ℝ))*s) ha hb : Measure ℕ).real {0}+
        (law m ((p:ℝ)*s) ((1-(p:ℝ))*s) ha hb : Measure ℕ).real {m}=1-l ∧
      |(law m ((p:ℝ)*s) ((1-(p:ℝ))*s) ha hb : Measure ℕ).real {m}-(1-l)*(p:ℝ)|≤l
```

### `Families/CMBCells3.lean`

```lean
theorem freePair_chart {N : ℕ} (hN : 2≤N) (η u v w : ℝ)
    (a b : Fin (N+1)) (hab : a≠b)
    (ha0 : u*a.val+v*height N a+w=0)
    (hb0 : u*b.val+v*height N b+w=0)
    (hneg : ∀ j : Fin (N+1), j≠a → j≠b → u*j.val+v*height N j+w<0) :
    let p := Real.exp (η*b.val)/(Real.exp (η*a.val)+Real.exp (η*b.val))
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ t : ℝ,
      (lawNat N (η+t*u) (t*v)).real {a.val} = (1-l)*(1-p) ∧
      (lawNat N (η+t*u) (t*v)).real {b.val} = (1-l)*p

theorem adjacent_chart {N c : ℕ} (hN : 2≤N) (hc : c<N) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ η ν : ℝ,
      (lawNat N η ν).real {c}=(1-l)*(1-(p:ℝ)) ∧
      (lawNat N η ν).real {c+1}=(1-l)*(p:ℝ)

theorem endpoint_chart {N : ℕ} (hN : 2≤N) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ η ν : ℝ,
      (lawNat N η ν).real {0}=(1-l)*(1-(p:ℝ)) ∧
      (lawNat N η ν).real {N}=(1-l)*(p:ℝ)
```

### `Families/CMBHeldPairs3.lean`

```lean
theorem heldCenter_wrong_size_gap (c : ℕ) (hc : 0<c) (η : ℝ) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ δ>0, ∀ M : ℕ, M≠2*c+1 → ∀ ν : ℝ,
      δ≤|(lawNat M η ν).real {c}-(1-(p:ℝ))| ∨
      δ≤|(lawNat M η ν).real {c+1}-(p:ℝ)|

theorem heldEndpoint_wrong_size_gap {N : ℕ} (hN : 2≤N) (η : ℝ) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ δ>0, ∀ M : ℕ, M≠N → ∀ ν : ℝ,
      δ≤|(lawNat M η ν).real {0}-(1-(p:ℝ))| ∨
      δ≤|(lawNat M η ν).real {N}-(p:ℝ)|

theorem heldCenter_sizeFree_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (c : ℕ) (hc : 0<c) (η : ℝ) :
    let p : I := ⟨exp (η*(c+1:ℕ))/(exp (η*c)+exp (η*(c+1:ℕ))),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith [exp_pos (η*c)])⟩⟩
    ∀ s : IIDSample P (Lattice.pairLaw c (c+1) p : Measure ℕ),
      let C := {q : ProbabilityMeasure ℕ | ∃ M ν, q=⟨lawNat M η ν,inferInstance⟩}
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure C,
        IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure C) q ↔
          q=Lattice.pairLaw c (c+1) p

theorem heldEndpoint_sizeFree_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {N : ℕ} (hN : 2≤N) (η : ℝ) :
    let p : I := ⟨exp (η*N)/(1+exp (η*N)),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith)⟩⟩
    ∀ s : IIDSample P (Lattice.pairLaw 0 N p : Measure ℕ),
      let C := {q : ProbabilityMeasure ℕ | ∃ M ν, q=⟨lawNat M η ν,inferInstance⟩}
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure C,
        IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure C) q ↔
          q=Lattice.pairLaw 0 N p

theorem heldCenter_sizeFree_experiment (c : ℕ) (hc : 0<c) (η : ℝ) (h : ℝ≥0) (hh : 0<h) :
    let p : I := ⟨exp (η*(c+1:ℕ))/(exp (η*c)+exp (η*(c+1:ℕ))),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith [exp_pos (η*c)])⟩⟩
    let C := {q : ProbabilityMeasure ℕ | ∃ M ν, q=⟨lawNat M η ν,inferInstance⟩}
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ↦ Lattice.jointPairCount c (c+1) p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)))

theorem heldEndpoint_sizeFree_experiment {N : ℕ} (hN : 2≤N) (η : ℝ) (h : ℝ≥0) (hh : 0<h) :
    let p : I := ⟨exp (η*N)/(1+exp (η*N)),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith)⟩⟩
    let C := {q : ProbabilityMeasure ℕ | ∃ M ν, q=⟨lawNat M η ν,inferInstance⟩}
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ↦ Lattice.jointPairCount 0 N p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)))
```

### `Families/CMPCells2.lean`

```lean
theorem adjacent_pair_chart (c : ℕ) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ η ν, ∃ h : (η,ν) ∈ domain,
      (law η ν h : Measure ℕ).real {c} = (1-l)*(1-(p:ℝ)) ∧
      (law η ν h : Measure ℕ).real {c+1} = (1-l)*(p:ℝ) ∧
      η = Real.log ((p:ℝ)/(1-(p:ℝ)))+ν*Real.log ((c:ℝ)+1)
```

### `Families/DiscreteGammaCells3.lean`

```lean
theorem adjacent_leakage_chart (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ a r, ∃ ha : 0<a, ∃ hr : 0<r,
      (law a r).real {j}+(law a r).real {j+1}=1-l ∧
      |(law a r).real {j+1}-(1-l)*(p:ℝ)|≤l
```

### `Families/DiscreteNormalCells3.lean`

```lean
theorem adjacent_leakage_chart (j : ℤ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ θ, ∃ hθ : θ∈workingDomain,
      (law θ).real {j}+(law θ).real {j+1}=1-l ∧
      |(law θ).real {j+1}-(1-l)*(p:ℝ)|≤l
```

### `Families/DiscreteWeibullCells3.lean`

```lean
theorem adjacent_leakage_chart (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ θ, ∃ hd : θ∈domain,
      (law θ hd : Measure ℕ).real {j}+(law θ hd : Measure ℕ).real {j+1}=1-l ∧
      |(law θ hd : Measure ℕ).real {j+1}-(1-l)*(p:ℝ)|≤l
```

### `Families/HypergeometricCells3.lean`

```lean
theorem cross_ratio_lt {K N d : ℕ} (hd : 2≤d) (hK : d≤K) (hN : K+d≤N) :
    2*(d:ℝ)*mass K N d 0*mass K N d 2 <
      ((d:ℝ)-1)*(mass K N d 1)^2

theorem not_binomial {N : ℕ} (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val)
    (m : ℕ) (hsize : 0<K.val+d.val-N ∨ 2≤min K.val d.val ∨ 2≤m) (p : I) :
    (law N K d : Measure ℕ) ≠ binomial m p

theorem not_poisson {N : ℕ} (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val ∧ (0<K.val+d.val-N ∨ 2≤min K.val d.val)) (r : ℝ≥0) :
    (law N K d : Measure ℕ) ≠ poissonMeasure r

theorem growing_population_gap {N : ℕ} (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val ∧ (0<K.val+d.val-N ∨ 2≤min K.val d.val))
    (F : Finset ℕ) (hF : (law N K d : Measure ℕ).real F = 1)
    (hp : ∀ x ∈ F, Compatible K.val N d.val x) :
    ∃ B : ℕ, ∃ δ > (0:ℝ), ∀ M ≥ B, ∀ k l : Fin (M+1),
      ∃ x ∈ F, δ ≤ |mass k.val M l.val x-mass K.val N d.val x|

theorem allMargins_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val ∧ (0<K.val+d.val-N ∨ 2≤min K.val d.val))
    (s : IIDSample P (law N K d : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (M : ℕ) (K' d' : Fin (M+1)),
      (∃ x, Compatible K.val N d.val x ∧
        mass K.val N d.val x ≠ mass K'.val M d'.val x) →
      likelihood K'.val M d'.val (fun i : Fin n ↦ s.obs i ω) <
        likelihood K.val N d.val (fun i : Fin n ↦ s.obs i ω)

theorem allMargins_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val ∧ (0<K.val+d.val-N ∨ 2≤min K.val d.val))
    (s : IIDSample P (law N K d:Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure {q : ProbabilityMeasure ℕ | ∃ M k l, q=law M k l},
      q≠law N K d → Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law N K d)

theorem held_draws_population_gap {N : ℕ} (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val) (hd : 2≤d.val)
    (F : Finset ℕ) (hF : (law N K d : Measure ℕ).real F = 1) :
    ∃ B : ℕ, ∃ δ > (0:ℝ), ∀ M ≥ B, ∀ k l : Fin (M+1), l.val=d.val →
      ∃ x ∈ F, δ≤|mass k.val M l.val x-mass K.val N d.val x|

theorem heldDraws_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val) (hd : 2≤d.val)
    (s : IIDSample P (law N K d : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (M : ℕ) (K' d' : Fin (M+1)),
      d'.val=d.val →
      (∃ x, Compatible K.val N d.val x ∧
        mass K.val N d.val x ≠ mass K'.val M d'.val x) →
      likelihood K'.val M d'.val (fun i : Fin n ↦ s.obs i ω) <
        likelihood K.val N d.val (fun i : Fin n ↦ s.obs i ω)

theorem heldDraws_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val) (hd : 2≤d.val)
    (s : IIDSample P (law N K d:Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure {q : ProbabilityMeasure ℕ |
      ∃ (M : ℕ) (k l : Fin (M+1)), l.val=d.val ∧ q=law M k l},
      q≠law N K d → Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law N K d)

theorem heldMarked_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val) (hK : 2≤K.val)
    (s : IIDSample P (law N K d : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (M : ℕ) (K' d' : Fin (M+1)),
      K'.val=K.val →
      (∃ x, Compatible K.val N d.val x ∧ mass K.val N d.val x≠mass K'.val M d'.val x) →
      likelihood K'.val M d'.val (fun i : Fin n ↦ s.obs i ω) <
        likelihood K.val N d.val (fun i : Fin n ↦ s.obs i ω)

theorem heldMarked_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val) (hK : 2≤K.val)
    (s : IIDSample P (law N K d:Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure {q : ProbabilityMeasure ℕ |
      ∃ (M : ℕ) (k l : Fin (M+1)), k.val=K.val ∧ q=law M k l},
      q≠law N K d → Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law N K d)

theorem oneDraw_law {N : ℕ} (hN : 0<N) (K : Fin (N+1)) :
    law N K ⟨1,by omega⟩=Lattice.pairLaw 0 1 (oneDrawProb N K)

theorem binary_sample_fit {n : ℕ} (hn : 0<n) (x : Fin n→ℕ)
    (hx : ∀ i, x i=0∨x i=1) :
    ∃ p : I, (n:ℝ)*(p:ℝ)=(∑ i : Fin n, x i : ℕ) ∧
      ∃ K : Fin (n+1), law n K ⟨1,by omega⟩=Lattice.pairLaw 0 1 p ∧
        law n ⟨1,by omega⟩ K=Lattice.pairLaw 0 1 p ∧
        ∀ M (a b : Fin (M+1)), likelihood a.val M b.val x≤likelihood K.val n 1 x ∧
          (likelihood a.val M b.val x=likelihood K.val n 1 x ↔ law M a b=Lattice.pairLaw 0 1 p)

theorem binary_sample_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (p : I) (s : IIDSample P (Lattice.pairLaw (0:ℕ) 1 p : Measure ℕ)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹*
      ((∑ i∈Finset.range n,(s.obs i ω:ℝ))-(n:ℝ)*(p:ℝ))) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal)
```

### `Families/PIGRegular.lean`

```lean
theorem mass_eq_mixture {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    mass p k = ∫ x, Real.exp (-x)*x^k/(k.factorial:ℝ) ∂mixLaw p

theorem mass_normalized {p : Parameter} (hp : p ∈ domain) : HasSum (mass p) 1

theorem singleton {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    (law p).real {k} = mass p k
```

### `Families/PIGCells3.lean`

```lean
theorem chart_mass {s d : ℝ} (hs : 0<s) (hd : 0<d) (hds : d^2<2*s) :
    chart s d ∈ domain ∧ (law (chart s d)).real {0}=Real.exp (-d)

theorem leakage_chart {s : ℝ} (hs : 0<s) :
    ∃ ε>0, ∀ q∈Ioo 0 ε, ∃ p : Parameter,
      p∈domain ∧ p 1=s ∧ (law p).real {0}=1-q

theorem atom_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (Measure.dirac (0:ℕ))) {n : ℕ} (hn : 0<n)
    {s : ℝ} (hs : 0<s) :
    ∀ᵐ ω ∂P, (∀ i : ℕ, sample.obs i ω = 0) ∧
      (∀ μ ∈ closure (laws s),
        IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω))
          (closure (laws s)) μ ↔ μ = ⟨Measure.dirac 0,inferInstance⟩) ∧
      2 * Real.log (sSup (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω) '' closure (laws s)) /
        Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω) ⟨Measure.dirac 0,inferInstance⟩) = 0

theorem held_shape_experiment {shape : ℝ} (hs : 0<shape) (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈laws shape) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({0}:Set ℕ) ((s n).obs i ω)) atTop id P (poissonMeasure h))
```

### `Lattice/CountableGap3.lean`

```lean
theorem countable_missingMass_gap {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (μ : Measure ℕ) [IsProbabilityMeasure μ] (s : IIDSample P μ)
    (hp : ∀ k, 0<μ.real {k})
    (hi : Integrable (fun k ↦ -log (μ.real {k})) μ)
    (δ : ℝ) (hδ : 0<δ) (hδ1 : δ≤1)
    (C : Set (ℕ→ℝ)) (hq : ∀ q∈C, ∀ k, q k∈Icc 0 1)
    (hs : ∀ q∈C, ∀ m : ℕ, ∑ k∈Finset.range m, q k≤1-δ) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈C,
      (∏ i : Fin n, q (s.obs i ω)) < ∏ i : Fin n, μ.real {s.obs i ω}
```

### `Families/SkellamCells3.lean`

```lean
theorem poisson_log_integrable (r : ℝ≥0) (hr : 0<r) :
    Integrable (fun k : ℕ ↦ -log ((poissonMeasure r).real {k})) (poissonMeasure r)

theorem opposite_rate_excluded {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) (δ : ℝ) (hδ : 0<δ) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ p∈domain, δ≤p.2 →
      likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) p <
        likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) ((r:ℝ),0)

theorem allFree_positive_face_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      let x : Fin n→ℕ := fun i ↦ s.obs i ω
      let d := UnivariateML.Discrete.avg x
      0<d ∧ (d,0)∈domain ∧
        (∀ p∈domain, IsMaxOn (likelihood (fun i ↦ (x i:ℤ))) domain p ↔ p=(d,0))

theorem allFree_negative_face_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      let x : Fin n→ℕ := fun i ↦ s.obs i ω
      let d := UnivariateML.Discrete.avg x
      0<d ∧ (0,d)∈domain ∧
        (∀ p∈domain, IsMaxOn (likelihood (fun i ↦ -(x i:ℤ))) domain p ↔ p=(0,d))
```

### `Families/SkellamJoint3.lean`

```lean
theorem poisson_mean_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (r : ℝ≥0) (s : IIDSample P (poissonMeasure r)) :
    TendstoInDistribution (fun n : ℕ => fun ω ↦ (sqrt (n:ℝ))⁻¹*
      ((∑ i∈Finset.range n, (s.obs i ω:ℝ))-(n:ℝ)*(r:ℝ))) atTop id (fun _ ↦ P)
      (gaussianReal 0 r)

theorem joint_positive_face_limit {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (r h : ℝ≥0) (s : ∀ n, IIDSample (P n) (law r (h/n))) :
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((sqrt (n:ℝ))⁻¹*((∑ i∈Finset.range n,((s n).obs i ω:ℝ))-(n:ℝ)*(r:ℝ)),
        ∑ i∈Finset.range n,Lattice.escapeMark (Ici (0:ℤ)) ((s n).obs i ω)))
      atTop id P ((gaussianReal 0 r).prod (poissonMeasure (intensity r h)))

theorem joint_negative_face_limit {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (r h : ℝ≥0) (s : ∀ n, IIDSample (P n) (law (h/n) r)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((sqrt (n:ℝ))⁻¹*((∑ i∈Finset.range n,-((s n).obs i ω:ℝ))-(n:ℝ)*(r:ℝ)),
        ∑ i∈Finset.range n,Lattice.escapeMark (Iic (0:ℤ)) ((s n).obs i ω)))
      atTop id P ((gaussianReal 0 r).prod (poissonMeasure (intensity r h)))
```

### `Families/SkellamFaceMLE3.lean`

```lean
theorem allFree_face_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (positive : Bool) (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r))
    (est : EstimatorSequence Ω (ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (est.estimate n ω∈domain ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ orientedCount positive (s.obs i ω))) domain (est.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | oppositeRate positive (est.estimate n ω)≠0}) atTop (𝓝 0) ∧
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ)*(activeRate positive (est.estimate n ω)-(r:ℝ)))
      atTop id (fun _ ↦ P) (gaussianReal 0 r)
```

## Continuation verification and resource use

The final direct commands were each run separately and serially, blocking before starting the next, from `dev/lean/`:

```sh
timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>
```

Wall time and peak RSS were recorded with GNU time around each wrapped command; elapsed times may include reservation waits. RSS is the maximum resident set size of the wrapped command, not a sum across jobs. All exit codes below are zero.

| Final direct module | Wall seconds | Peak RSS KiB | Exit |
|---|---:|---:|---:|
| `Families/BetaBinomialCells3.lean` | 2.93 | 2,122,108 | 0 |
| `Families/CMBCells3.lean` | 4.35 | 2,107,048 | 0 |
| `Families/CMBHeldPairs3.lean` | 5.00 | 2,163,264 | 0 |
| `Families/DiscreteGammaCells3.lean` | 9.43 | 2,116,596 | 0 |
| `Families/DiscreteNormalCells3.lean` | 2.62 | 2,100,484 | 0 |
| `Families/DiscreteWeibullCells3.lean` | 12.67 | 2,091,748 | 0 |
| `Families/HypergeometricCells3.lean` | 9.62 | 2,195,816 | 0 |
| `Families/PIGCells3.lean` | 16.18 | 1,831,752 | 0 |
| `Families/SkellamCells3.lean` | 8.94 | 2,142,384 | 0 |
| `Families/SkellamFaceMLE3.lean` | 19.36 | 2,097,604 | 0 |
| `Families/SkellamJoint3.lean` | 9.79 | 1,889,568 | 0 |
| `Lattice/CountableGap3.lean` | 3.81 | 1,829,180 | 0 |
| `Lattice/JointPair3.lean` | 17.50 | 1,970,536 | 0 |
| `Families/PairExperiments3.lean` | 5.46 | 1,852,552 | 0 |

Integration commands temporarily appended the continuation imports to the existing aggregate root and restored it after each run. These are the successful integration runs (the earlier initial-pass history is above):

| Aggregate integration | Wall seconds | Peak RSS KiB | Result |
|---|---:|---:|---|
| First continuation integration (8 modules) | 210.60 | 1,961,896 | Pass, 10026 jobs |
| Expanded integration (11 modules) | 19.38 | 1,812,804 | Pass, 10032 jobs |
| Expanded integration (13 modules) | 21.86 | 1,834,912 | Pass, 10040 jobs |
| **Final integration (14 modules)** | **20.05** | **1,736,384** | **Pass, 10042 jobs, exit 0** |

Final aggregate command (same reservation, one Lean thread, blocking):

```sh
timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

Result: `Build completed successfully (10042 jobs).` The temporary imports were removed by restoring the saved root byte-for-byte, and `git diff --exit-code dev/lean/Asymptotics.lean` exited 0. The final modules contain no forbidden proof placeholders, axioms or native-decision shortcuts. Ordinary style/deprecation linter warnings did not affect elaboration or the build. There were no C++/R/JS runs, Mathlib rebuild, lake update/cache fetch, edits to the existence library, git writes, or board changes.

**Final scope audit:** all 44 target rows are closed at the explicit law/cell/coefficient levels in the table. The three hypergeometric interior rows have the necessary corrected unshifted binary branch (and exact finite/closure law-class recovery in their nonaliased domains); no false fixed-law recovery is claimed there. Free pair faces are closed at the law and joint count level, not at the level of uniquely identified escaping native coefficients. Held weights are treated as held. Point-mass and zero-size degeneracies are different regimes, not extensions of positive interior information. No unproved family-specific separation or chart hypothesis remains in these claims. Broader uniform local Gaussian-shift experiments in moving native coefficients and sufficiency of detailed off-pair marks were not required for the stated coverage-row mechanisms and are not claimed.


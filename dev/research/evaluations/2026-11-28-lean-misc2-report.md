# Lean proofs for explicit cutoffs and uniqueness

TASK-562. The theorem statements below are copied from the checked MC2 modules. The atlas mapping leaves the coverage grade for independent review. [Lean map](../existence-atlas/lean-map.d/lean-misc2.csv)

**Source discrepancy – binomial profile shape.** The written atlas argument cites DeRiggi’s continuous-size unimodality proof. Example 5.3.1 in Yining Wang’s 1995 dissertation gives `(4, 4, 4, 1)`, with a positive score-series coefficient at order 20 followed by a negative one at order 21. Lean checks both signs and underdispersion exactly. The example refutes the coefficient implication used in the cited proof. It leaves unimodality itself undecided. The strict-middle result required by the atlas’s neighbor test therefore still needs a proof. [DeRiggi (1983)](https://doi.org/10.1080/01621459.1983.10477949) · [Wang (1995), §5.3](https://etd.ohiolink.edu/acprod/odb_etd/ws/send_file/send?accession=bgsu1668680593636083&disposition=inline)

## Verification

On the workstation, all eight MC2 modules passed the required single-threaded Lean checks. The final `lake build` with the eight temporary imports succeeded with 9,078 jobs. The imports were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` exited zero. The atlas check exited zero. The new modules contain no proof placeholders.

## Tukey lambda, all free

**Atlas criterion.** On the fitted shape interval strict majority ties diverge and strict sub-half data attain, while at exact half multiplicity attainment holds iff the explicit compact-box maximum reaches the critical collapse value.

The exterior proof uses the range and the smallest positive spacing. Its location bound uses the uniform `1/z²` tail, and the small-scale proof splits the fitted shape interval at `−1/2`. In the half-multiplicity branch the maximum of the atom heights is the comparison value, with the actual sample extrema used in the location limits. The proof gives strict exclusion on the box boundaries as well. It includes two observations. The finite side of the equivalence is formulated as existence of a box maximizer at or above the threshold, which also handles an empty box.

Estimated active effort 35–45 minutes, including seven direct checks. The effort estimates throughout exclude shared build and slot waits. [Compact comparison](2026-11-25-tl-math-report.md#compact-comparison-and-examples)

### `UnivariateML.MC2TukeyLambda.explicit_upper_scale_exclusion`

The likelihood is strictly below the comparison height above the explicit upper scale. [Lean source](../../lean/UnivariateML/Family/MC2TukeyLambda.lean#L224)

```lean
theorem explicit_upper_scale_exclusion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {B l s m : ℝ} {p : Fin n → ℝ} (hB : 0 < B)
    (hl : l ∈ Icc (-1 : ℝ) 1) (hs : B ^ (-(1 : ℝ) / n) ≤ s)
    (hp : (m,p) ∈ graph x l s) :
    graphLikelihood l s (m,p) ≤ B / 2^n ∧ graphLikelihood l s (m,p) < B
```

### `UnivariateML.MC2TukeyLambda.explicit_location_exclusion`

Beyond the explicit location bounds the likelihood is strictly below the comparison height. [Lean source](../../lean/UnivariateML/Family/MC2TukeyLambda.lean#L254)

```lean
theorem explicit_location_exclusion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {B l s m lo hi : ℝ} {p : Fin n → ℝ} (hB : 0 < B)
    (hx : ∀ j, x j ∈ Icc lo hi) (hl : l ∈ Icc (-1 : ℝ) 1)
    (hs : 0 < s) (hp : (m,p) ∈ graph x l s) :
    let b := B ^ ((1 : ℝ) / n)
    let S := B ^ (-(1 : ℝ) / n)
    let M := sqrt (2*S/b)
    s ≤ S → (m ≤ lo-M ∨ hi+M ≤ m) →
      graphLikelihood l s (m,p) ≤ B / 2^n ∧ graphLikelihood l s (m,p) < B
```

### `UnivariateML.MC2TukeyLambda.explicit_spacing_exclusion`

The exact-half spacing cutoff strictly excludes the specified small scales. [Lean source](../../lean/UnivariateML/Family/MC2TukeyLambda.lean#L302)

```lean
theorem explicit_spacing_exclusion {n k : ℕ} (hk : 0 < k) (hcard : n = 2*k) (x : Fin n → ℝ)
    {B δ l s m : ℝ} {p : Fin n → ℝ}
    (hB : 0 < B) (hδ : 0 < δ)
    (hspacing : ∀ i j, x i ≠ x j → 2*δ ≤ |x i-x j|)
    (hmult : ∀ t, TLCollapse.multiplicity x t ≤ k)
    (hl : l ∈ Icc (-(1/2) : ℝ) 1) (hs : 0 < s)
    (hscale : s ≤ δ^3 * B^((1 : ℝ)/k)/8)
    (hp : (m,p) ∈ graph x l s) :
    graphLikelihood l s (m,p) < B
```

### `UnivariateML.MC2TukeyLambda.explicit_range_exclusion`

The sample range cutoff strictly excludes small scales in the specified shape range. [Lean source](../../lean/UnivariateML/Family/MC2TukeyLambda.lean#L805)

```lean
theorem explicit_range_exclusion {n : ℕ} (x : Fin n → ℝ) (i j : Fin n)
    {t a m s : ℝ} {p : Fin n → ℝ}
    (ht : (n : ℝ) = 2*TLCollapse.multiplicity x t)
    (hs : 0 < s) (ha : a ∈ Icc (1/2 : ℝ) 1)
    (hscale : s ≤ (x j-x i)/(8*exp (8*(n : ℝ))))
    (hp : (m,p) ∈ graph x (-a) s) :
    graphLikelihood (-a) s (m,p) <
      ∏ k, if x k=t then weight (-1) (1/2) else 1/|x k-t|^2
```

### `UnivariateML.MC2TukeyLambda.all_free_explicit_criterion`

Strict majority diverges, strict sub-half attains, and exact half attains precisely when the explicit box has a maximum at or above the largest collapse height. [Lean source](../../lean/UnivariateML/Family/MC2TukeyLambda.lean#L835)

```lean
theorem all_free_explicit_criterion {n : ℕ} (x : Fin n → ℝ) (i : Fin n) :
    ((∃ t, n < 2*TLCollapse.multiplicity x t) →
      ∀ H : ℝ, ∃ l ∈ Icc (-1 : ℝ) 1, ∃ s > 0, ∃ m, ∃ p : Fin n → ℝ,
        (m,p) ∈ graph x l s ∧ H < graphLikelihood l s (m,p)) ∧
    ((∀ t, 2*TLCollapse.multiplicity x t < n) → TL3AllFree.FittedAttains x) ∧
    ((∀ t, 2*TLCollapse.multiplicity x t ≤ n) →
      (∃ t, 2*TLCollapse.multiplicity x t = n) →
      let B₀ (t : ℝ) := ∏ j, if x j=t then weight (-1) (1/2) else 1/|x j-t|^2
      ∃ iMin iMax j : Fin n, (∀ v, x iMin ≤ x v ∧ x v ≤ x iMax) ∧
        2*TLCollapse.multiplicity x (x j) = n ∧
        (∀ t, 2*TLCollapse.multiplicity x t = n → B₀ t ≤ B₀ (x j)) ∧
        ∃ δ > 0, (∀ u v, x u ≠ x v → 2*δ ≤ |x u-x v|) ∧
          (∃ u v, x u ≠ x v ∧ 2*δ = |x u-x v|) ∧
          let B := B₀ (x j)
          let k := TLCollapse.multiplicity x (x j)
          let τ := min ((x iMax-x iMin)/(8*exp (8*(n : ℝ)))) (δ^3*B^((1 : ℝ)/k)/8)
          let S := B^(-(1 : ℝ)/n)
          let M := sqrt (2*S/B^((1 : ℝ)/n))
          let X := Icc (x iMin-M) (x iMax+M)
          let Y := Icc τ S
          0 < τ ∧
          (∀ l ∈ Icc (-1 : ℝ) 1, ∀ s > 0, ∀ m (p : Fin n → ℝ),
            (m,p) ∈ graph x l s →
            (s ≤ τ ∨ S ≤ s ∨ m ≤ x iMin-M ∨ x iMax+M ≤ m) →
            graphLikelihood l s (m,p) < B) ∧
          (TL3AllFree.FittedAttains x ↔
            ∃ l ∈ Icc (-1 : ℝ) 1, ∃ s ∈ Y, ∃ m ∈ X, ∃ p : Fin n → ℝ,
              (m,p) ∈ graph x l s ∧ B ≤ graphLikelihood l s (m,p) ∧
              ∀ a ∈ Icc (-1 : ℝ) 1, ∀ t ∈ Y, ∀ u ∈ X, ∀ q : Fin n → ℝ,
                (u,q) ∈ graph x a t →
                graphLikelihood a t (u,q) ≤ graphLikelihood l s (m,p)))
```

## Generalized beta, scale and first shape held

**Atlas uniqueness.** Every nonconstant interior sample has a unique maximizing pair by strict power-profile concavity.

Euler’s gamma limit gives the upper-shape score as a difference of reciprocals. A rescaling of the trigamma integral makes the derivative of `t ψ₁(t)` strictly negative. The conditional score has a differentiable inverse, and Cauchy–Schwarz and Jensen give the strict Schur-complement bound on the profile. Compact superlevels supply attainment in the free pair. The theorem takes any positive held first shape and a nonconstant sample inside the held endpoint.

Estimated active effort 30–40 minutes including the generic trigamma module and four direct checks of each module. [Written proof](2026-11-27-genbeta-atlas-math-report.md#genbeta-held-scaleshape1)

### `UnivariateML.MC2GeneralizedBeta.neg_logBeta_second_shape_hasDerivAt`

The derivative of the negative log-beta normalizer with respect to the second shape is a convergent difference of reciprocal terms. [Lean source](../../lean/UnivariateML/Family/MC2GeneralizedBeta.lean#L65)

```lean
theorem neg_logBeta_second_shape_hasDerivAt {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    HasDerivAt (fun y ↦ -Beta.logBeta (p,y))
      (∑' j : ℕ, ((q+j)⁻¹ - (q+p+j)⁻¹)) q
```

### `UnivariateML.MC2GeneralizedBeta.held_scale_first_shape_unique`

Every positive power has a unique conditional optimum, the profile is strictly concave, and the fully optimized pair is unique. [Lean source](../../lean/UnivariateML/Family/MC2GeneralizedBeta.lean#L510)

```lean
theorem held_scale_first_shape_unique (hn : 0 < n) {x : Fin n → ℝ} {b p : ℝ}
    (hx : ∀ i, x i ∈ Ioo (0 : ℝ) b) (hp : 0 < p) (hne : ∃ i j, x i ≠ x j) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun v : ℝ × ℝ ↦ logLik x b p v.1 v.2
    (∃ v ∈ D, {w ∈ D | IsMaxOn L D w} = {v}) ∧
    ∃ Q : ℝ → ℝ,
      (∀ a > 0, Q a ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ L (q,a)) (Ioi 0) (Q a) ∧
        ∀ q > 0, IsMaxOn (fun q ↦ L (q,a)) (Ioi 0) q → q = Q a) ∧
      StrictConcaveOn ℝ (Ioi (0 : ℝ)) (fun a ↦ L (Q a,a))
```

## Triangular, all free

**Atlas uniqueness.** The full maximizing set consists of the observed knots of greatest fitted likelihood with their unique endpoint pairs. Constants have no finite winner. On two levels the heavier knot wins or both win when balanced, including (0,1). Ties are null on each fixed count stratum with at least three levels.

The pointwise clause uses the existing knot comparison, including the explicit `(0, 1)` tie. On each ordered stratum the smooth charts include a moving endpoint when a mode sits at an extreme. The a.e. envelope result gives equality of sample gradients at tied optimized charts. An intermediate level has opposite scores. For adjacent interior modes, two shared exterior levels force common endpoints and the two own-knot equalities contradict each other. For an extreme and its neighbor, the gradient equality implies a strict likelihood gap by weighted AM–GM. Reversing and negating the level vector treats the rightmost knot. The sample expansion identifies the weighted log likelihood with the actual joint objective and transfers chart inequality to uniqueness of the original maximizing triple. Each surjective assignment fixes all observation multiplicities.

Estimated active effort 45–55 minutes, including the chart, reflection and expanded-sample checks. [Written proof](2026-11-27-uniq-shape-math-report.md#triangular-knot-proof)

### `UnivariateML.MC2Triangular.interior_knot_scores_incompatible`

The adjacent interior knot score equations cannot simultaneously hold at common endpoints. [Lean source](../../lean/UnivariateML/Family/MC2Triangular.lean#L28)

```lean
theorem interior_knot_scores_incompatible {A B u v L R : ℝ}
    (hAu : A < u) (huv : u < v) (hvB : v < B)
    (hL : 0 < L) (hR : 0 < R)
    (hu : R/(B-u) = L/(u-A)) :
    R/(B-v) ≠ L/(v-A)
```

### `UnivariateML.MC2Triangular.extreme_knot_score_ratio_lt_one`

The adjacent extreme knot ratio is strictly below one under the proposed score equality. [Lean source](../../lean/UnivariateML/Family/MC2Triangular.lean#L43)

```lean
theorem extreme_knot_score_ratio_lt_one {a b d : ℝ} {I J : ℕ}
    (hI : 0 < I) (hJ : 0 < J) (hd : 0 < d) (hda : d < a) (hb : 0 < b)
    (hscore : (I : ℝ)/a = (J : ℝ)/b) :
    ((b+d)/(a+b))^(I+J) * (1-d/a)^I * (1+d/b)^J < 1
```

### `UnivariateML.MC2Triangular.knot_charts_ae_equal_gradients`

For almost every ordered level vector, any pair of fitted knot charts tied at that vector has equal gradients. [Lean source](../../lean/UnivariateML/Family/MC2Triangular.lean#L161)

```lean
theorem knot_charts_ae_equal_gradients (w : Fin r → ℕ) :
    ∀ᵐ x : Fin r → ℝ, ∀ k l, ∀ p q,
      UniqueAE.Winner (knotChart k) (knotLogLik k w) x p →
      UniqueAE.Winner (knotChart l) (knotLogLik l w) x q →
      knotLogLik k w p x = knotLogLik l w q x →
      fderiv ℝ (knotLogLik k w p) x = fderiv ℝ (knotLogLik l w q) x
```

### `UnivariateML.MC2Triangular.ae_no_separated_knot_ties`

Except on a Lebesgue-null set of ordered levels, distinct nonadjacent optimized knots cannot tie. [Lean source](../../lean/UnivariateML/Family/MC2Triangular.lean#L327)

```lean
theorem ae_no_separated_knot_ties (w : Fin r → ℕ) (hw : ∀ j, 0 < w j) :
    ∀ᵐ x : Fin r → ℝ, ∀ k l, ∀ p q,
      UniqueAE.Winner (knotChart k) (knotLogLik k w) x p →
      UniqueAE.Winner (knotChart l) (knotLogLik l w) x q →
      knotLogLik k w p x = knotLogLik l w q x →
      ¬ ∃ j, k < j ∧ j < l
```

### `UnivariateML.MC2Triangular.ae_no_interior_knot_ties`

Almost every strictly ordered level vector has no tie between two optimized interior knots. [Lean source](../../lean/UnivariateML/Family/MC2Triangular.lean#L348)

```lean
theorem ae_no_interior_knot_ties (w : Fin r → ℕ) (hw : ∀ j, 0 < w j) :
    ∀ᵐ x : Fin r → ℝ, StrictMono x → ∀ k l, k < l →
      (below k).Nonempty → (above l).Nonempty → ∀ p q,
      UniqueAE.Winner (knotChart k) (knotLogLik k w) x p →
      UniqueAE.Winner (knotChart l) (knotLogLik l w) x q →
      knotLogLik k w p x ≠ knotLogLik l w q x
```

### `UnivariateML.MC2Triangular.ae_no_knot_ties`

Almost every strictly ordered vector of at least three levels has no tie between any two optimized knots. [Lean source](../../lean/UnivariateML/Family/MC2Triangular.lean#L681)

```lean
theorem ae_no_knot_ties (w : Fin r → ℕ) (hw : ∀ j, 0 < w j) (hr : 3 ≤ r) :
    ∀ᵐ x : Fin r → ℝ, StrictMono x → ∀ k l, k < l → ∀ p q,
      UniqueAE.Winner (knotChart k) (knotLogLik k w) x p →
      UniqueAE.Winner (knotChart l) (knotLogLik l w) x q →
      knotLogLik k w p x ≠ knotLogLik l w q x
```

### `UnivariateML.MC2Triangular.ae_unique_expanded_sample`

For each fixed assignment of observations to at least three ordered levels, the joint maximizing parameter is unique almost everywhere. [Lean source](../../lean/UnivariateML/Family/MC2Triangular.lean#L911)

```lean
theorem ae_unique_expanded_sample {n : ℕ} (hn : 0 < n) (g : Fin n → Fin r)
    (hg : Function.Surjective g) (hr : 3 ≤ r) :
    ∀ᵐ x : Fin r → ℝ, StrictMono x →
      ∃! p, p ∈ jointDomain (x ∘ g) ∧
        IsMaxOn (jointLikelihood (x ∘ g)) (jointDomain (x ∘ g)) p
```

### `UnivariateML.MC2Triangular.all_free_knot_comparison`

Constants have no winner, greatest fitted observed knots give all winners, the heavier binary knot wins with both winning at balance, and the higher-level tie set is null. [Lean source](../../lean/UnivariateML/Family/MC2Triangular.lean#L976)

```lean
theorem all_free_knot_comparison {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    (let D := jointDomain x
    let L := jointLikelihood x
    let W := {p ∈ D | IsMaxOn L D p}
    ((∀ i j, x i = x j) → W = ∅) ∧
    ((∃ i j, x i ≠ x j) →
      ∃ w : Fin n → ℝ × ℝ,
        (∀ i, w i ∈ widthDomain x (x i) ∧
          IsMaxOn (widthLikelihood x (x i)) (widthDomain x (x i)) (w i) ∧
          ∀ v ∈ widthDomain x (x i),
            IsMaxOn (widthLikelihood x (x i)) (widthDomain x (x i)) v → v = w i) ∧
        W = {p | ∃ i, p = (x i - (w i).1, x i + (w i).2, x i) ∧
          ∀ j, widthLikelihood x (x j) (w j) ≤ widthLikelihood x (x i) (w i)} ∧
        ∀ a b : ℝ, a < b → (∀ i, x i = a ∨ x i = b) →
          (∃ i, x i = a) → (∃ i, x i = b) →
          ∀ i j, x i = a → x j = b →
            let A := (Finset.univ.filter fun k ↦ x k = a).card
            let B := (Finset.univ.filter fun k ↦ x k = b).card
            let U := widthLikelihood x (x i) (w i)
            let V := widthLikelihood x (x j) (w j)
            (U ≤ V ↔ A ≤ B) ∧ (V ≤ U ↔ B ≤ A)) ∧
    (let p : ℝ × (ℝ × ℝ) := (0,3/2,0)
     let q : ℝ × (ℝ × ℝ) := (-1/2,1,1)
     p ≠ q ∧ p ∈ jointDomain twoObservations ∧ q ∈ jointDomain twoObservations ∧
       jointLikelihood twoObservations p = 16/27 ∧ jointLikelihood twoObservations q = 16/27 ∧
       IsMaxOn (jointLikelihood twoObservations) (jointDomain twoObservations) p ∧
       IsMaxOn (jointLikelihood twoObservations) (jointDomain twoObservations) q)) ∧
    (∀ {m : ℕ}, 0 < m → ∀ g : Fin m → Fin r, Function.Surjective g → 3 ≤ r →
      ∀ᵐ y : Fin r → ℝ, StrictMono y →
        ∃! p, p ∈ jointDomain (y ∘ g) ∧
          IsMaxOn (jointLikelihood (y ∘ g)) (jointDomain (y ∘ g)) p)
```

## Binomial, all free

**Atlas uniqueness.** All zeros maximize on the size-zero and probability-zero axes. A positive constant M gives (M,1). Otherwise, with size unrestricted, the maximizing set is empty at variance at least the mean. Below that threshold it is exactly the pairs (N,mean/N) at feasible sizes with incoming ratio at least one and outgoing ratio at most one, omitting the incoming test at the minimum size. This is a singleton or an adjacent pair whose lower size is not a prime power.

The finite scan proves all zero and positive-constant branches, strict nonattainment at or above Poisson dispersion, and an unconditional description of every winner in the remaining branch. From an eventual strict Poisson witness at size A, the upper bound `ℓ(N) ≤ ℓ(Poisson) + nμ²/N` gives the stated cutoff. The finite comparison retains all co-winners. The general cardinality bound remains open in Lean. Existing Lean results give the exact adjacent integer comparison, exclude adjacent ties at positive integer mean, and derive the neighbor rule under strict middle. [Existing profile theorem](../../lean/UnivariateML/Family/D6Binomial.lean#L300)

**Open – neighbor rule and adjacent cardinality.** Strict middle for the feasible integer profile, or another sufficient one-crossing statement, remains unproved. The reciprocal-sum expansion reduces the continuous score to power-series coefficients, but their signs need not propagate. The Stieltjes-transform route likewise needs a further argument since the integrated signed difference may have multiple sign changes. The source discrepancy above applies to the cited justification, and the finite scan avoids both sign arguments.

**Open – prime-power exclusion.** The remaining Lean bridge is to pass from the exact adjacent integer identity to the valuations of the reduced-mean terms `b`, `bN − a` and `b(N + 1) − a`. The written proof then needs the prime-support and coprimality reduction, the lower bound on `b` including sizes 2 and 3, and the forced successor exponents. I traced the reduced-product and valuation conditions against the existing integer-mean proof. That proof handles the `b = 1` case. The existence of a tie at a composite size having at least two distinct prime factors is the atlas’s separate open frontier.

Estimated active effort 25–35 minutes including the cutoff proof, the score-sign attempts, and comparison with the cited proof. [Written atlas proof](2026-11-27-uniq-discrete-math-report.md#binom-held-all-free) · [Valuation details](2026-11-25-binom-ties-math-report.md#which-adjacent-sizes-can-tie)

### `UnivariateML.MC2Binomial.all_free_finite_comparison`

The theorem gives both constant winner sets, emptiness at or above Poisson dispersion, and an exact finite scan below it. [Lean source](../../lean/UnivariateML/Family/MC2Binomial.lean#L53)

```lean
theorem all_free_finite_comparison {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let L := fun p : ℕ × ℝ ↦ sampleLikelihood x p.1 p.2
    let W := {p ∈ parameterDomain | IsMaxOn L parameterDomain p}
    ((∀ i, x i = 0) → W = {p ∈ parameterDomain | p.1 = 0 ∨ p.2 = 0}) ∧
    (∀ c : ℕ, 0 < c → (∀ i, x i = c) → W = {(c, 1)}) ∧
    (0 < mean x →
      ((mean x ≤ variance x) → W = ∅) ∧
      (variance x < mean x →
        ∃ A ∈ feasible x, poissonLogLik x < profile x A ∧
          let C := max (A+1) (⌈max (mean x)
            ((n : ℝ) * (mean x)^2 / (profile x A-poissonLogLik x))⌉₊+1)
          let G := {N ∈ feasible x | N < C}
          G.Finite ∧ G.Nonempty ∧
          W = (fun N : ℕ ↦ (N,mean x/N)) '' {N ∈ G | IsMaxOn (profile x) G N}))
```

### `UnivariateML.MC2Binomial.score_coefficient_sign_reversal`

An explicit underdispersed sample has a positive score coefficient followed by a negative one at orders 20 and 21. [Lean source](../../lean/UnivariateML/Family/MC2Binomial.lean#L116)

```lean
theorem score_coefficient_sign_reversal :
    let x : Fin 4 → ℕ := ![4,4,4,1]
    let μ : ℚ := (∑ i, (x i : ℚ))/4
    let C (j : ℕ) : ℚ :=
      (∑ i, ∑ s ∈ Finset.range (x i), (s : ℚ)^(j-1))/4 - μ^j/j
    (∑ i, ((x i : ℚ)-μ)^2)/4 < μ ∧ 0 < C 20 ∧ C 21 < 0
```

## Hypergeometric, all free

**Atlas criterion.** Constants attain and on nonconstant data the exact dispersion-split grid and slice comparison attains iff its top height includes a finite co-winner, with finite Poisson equality excluded.

**Atlas uniqueness.** With population unrestricted the maximizing set is computable by a rational residue and finite grid procedure including face equality. Constants have the explicit saturated sets in the report. Not unique in general: (0,1) attains at every even population with one design count one and the other half the population, in either order.

In the Poisson branch the remainder is bounded by `(1/2 + μ) λ³ (1/k + 1/m)³` on the region where the sum of design fractions is at most one half. A normalized-width subsequence applies the fitted-rate negative quadratic at equidispersion. Every bounded-design escape loses strictly by the fixed-size binomial comparison. The two bounds therefore place all finite Poisson-branch winners in a finite grid, with strict comparison above the reachable Poisson face. A finite equality with the positive-mean Poisson face is independently excluded.

In the underdispersed branch, the highest reachable binomial height strictly exceeds Poisson. The joint corner falls below this height. The Lean proof excludes that corner uniformly in population, so the remaining comparison involves only finitely many fixed-design slices. A compatible slice has either the rational face height or the highest rational value of a finite prefix. The held-design theorems give its finite and affine-ray winners. The joined theorem keeps every compatible point at the top height, including any face equality, and includes the saturated constant sets and both designs of the binary example.

The cutoff witnesses are existential. The Lean statements characterize the exact finite comparisons and their maximizing sets. Executable extraction of the all-free grid cutoffs remains open in Lean. The underdispersed theorem uses a uniform slice cutoff, which excludes the entire large-design region.

Estimated active effort 35–45 minutes for the shared corner estimate and criterion, and 15–20 minutes for the slice heights and maximizing-set assembly. [Criterion proof](2026-11-27-crit-open-math-report.md#hyper-held-all-free) · [Uniqueness proof](2026-11-27-uniq-discrete-math-report.md#hyper-held-all-free)

### `UnivariateML.MC2HyperGrid.bounded_design_loses_to_poisson`

At or above Poisson dispersion all bounded designs eventually lose strictly to Poisson. [Lean source](../../lean/UnivariateML/Family/MC2HyperGrid.lean#L143)

```lean
theorem bounded_design_loses_to_poisson {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hμ : 0 < BinomialSize.mean x) (hv : BinomialSize.mean x ≤ BinomialSize.variance x)
    (S : ℕ) :
    let μ := BinomialSize.mean x
    let P := ∏ i, μ ^ x i / (x i).factorial * exp (-μ)
    ∃ C : ℕ, ∀ K N k : ℕ, C ≤ N → min K k < S →
      (∀ i, Compatible K N k (x i)) → likelihood K N k x < P
```

### `UnivariateML.MC2HyperGrid.poisson_grid`

Exact Poisson-branch winners are the top bounded-grid entries strictly above the Poisson height. [Lean source](../../lean/UnivariateML/Family/MC2HyperGrid.lean#L216)

```lean
theorem poisson_grid {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < ∑ i, x i) (hv : BinomialSize.mean x ≤ BinomialSize.variance x) :
    let μ := BinomialSize.mean x
    let P := ∏ i, μ ^ x i / (x i).factorial * exp (-μ)
    let D := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    ∃ C : ℕ,
      let G := {p ∈ D | p.2.1 < C}
      G.Finite ∧
      {p ∈ D | IsMaxOn L D p} =
        {p ∈ G | P < L p ∧ IsMaxOn L G p}
```

### `UnivariateML.MC2HyperGrid.fixed_design_slice_height`

Each compatible slice has its rational fitted-binomial height unless a strict witness gives a finite prefix maximum. [Lean source](../../lean/UnivariateML/Family/MC2HyperGrid.lean#L258)

```lean
theorem fixed_design_slice_height {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hnc : ∃ i j, x i ≠ x j) (k : ℕ) (hx : ∀ i, x i ≤ k) :
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) *
      (((∑ i, x i : ℕ) : ℚ) / ((h*k : ℕ) : ℚ)) ^ x i *
      (1-((∑ i, x i : ℕ) : ℚ) / ((h*k : ℕ) : ℚ)) ^ (k-x i)
    let D := {p : ℕ × ℕ × ℕ | (∀ i, Compatible p.1 p.2.1 p.2.2 (x i)) ∧
      (p.1 = k ∨ p.2.2 = k)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    let H := sSup (L '' D)
    ((∀ p ∈ D, L p ≤ (F : ℝ)) → H = (F : ℝ)) ∧
    ((∃ p ∈ D, (F : ℝ) < L p) → ∃ C : ℕ,
      let G := {p ∈ D | p.2.1 < C}
      G.Finite ∧ ∃ p ∈ G, IsMaxOn L G p ∧ H = L p)
```

### `UnivariateML.MC2HyperGrid.all_free_comparison`

Exact saturated sets and the dispersion split by slice maxima and strict Poisson grid comparison, including the binary tie family. [Lean source](../../lean/UnivariateML/Family/MC2HyperGrid.lean#L363)

```lean
theorem all_free_comparison {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    let μ := BinomialSize.mean x
    let P := ∏ i, μ ^ x i / (x i).factorial * exp (-μ)
    let D := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    let W := {p ∈ D | IsMaxOn L D p}
    (∀ c : ℕ, (∀ i, x i = c) →
      W.Nonempty ∧
      W = {p ∈ D | (c=0 ∧ (p.1=0 ∨ p.2.2=0)) ∨
        (p.1=p.2.1 ∧ p.2.2=c) ∨ (p.2.2=p.2.1 ∧ p.1=c)}) ∧
    ((∃ i j, x i ≠ x j) →
      ((BinomialSize.variance x < μ) →
        ∃ d ∈ BinomialSize.feasible x, ∃ S : ℕ,
          let F := ∏ i, Discrete4Hyper.binomialFace d (x i) (μ/d)
          let A := {p ∈ D | min p.1 p.2.2 < S}
          let Aₛ := fun j : ℕ ↦ {p ∈ D | p.1=j ∨ p.2.2=j}
          let H := {y : ℝ | ∃ j < S, (Aₛ j).Nonempty ∧ y = sSup (L '' Aₛ j)}
          IsMaxOn (BinomialSize.profile x) (BinomialSize.feasible x) d ∧
          P < F ∧ H.Finite ∧ sSup (L '' D) = max F (sSup H) ∧
          W = {p ∈ A | L p = max F (sSup H)} ∧
          (W.Nonempty ↔ ∃ p ∈ A, L p = max F (sSup H))) ∧
      ((μ ≤ BinomialSize.variance x) →
        (∀ p ∈ D, L p ≠ P) ∧
        (∃ C : ℕ,
          let G := {p ∈ D | p.2.1 < C}
          G.Finite ∧ W = {p ∈ G | P < L p ∧ IsMaxOn L G p} ∧
          (W.Nonempty ↔ ∃ p ∈ G, P < L p)))) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let E := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (y i)}
     let K := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 y
     (∀ p ∈ E, IsMaxOn K E p ↔
       (p.2.2=1 ∧ 2*p.1=p.2.1) ∨ (p.1=1 ∧ 2*p.2.2=p.2.1)) ∧
     ∀ d > 0, (d,2*d,1) ∈ E ∧ IsMaxOn K E (d,2*d,1) ∧
       (1,2*d,d) ∈ E ∧ IsMaxOn K E (1,2*d,d))
```

### `UnivariateML.MC2HyperExpansion.zero_mass_log_upper`

The zero-cell log mass has the stated one-sided cubic expansion. [Lean source](../../lean/UnivariateML/Family/MC2HyperExpansion.lean#L84)

```lean
theorem zero_mass_log_upper {K N k : ℕ} (hK : 0 < K) (hk : 0 < k) (hgap : K+k < N) :
    let u := (k : ℝ)⁻¹
    let v := (K : ℝ)⁻¹
    let r := (K : ℝ)*k/N
    log (mass K N k 0) ≤
      -r - r^2*(u+v)/2 + r^2*u*v/2 -
      r^3*((u^2+v^2)/3+u*v/2) + r^3*(u+v)^3/2
```

### `UnivariateML.MC2HyperExpansion.log_likelihood_upper`

The sample log likelihood satisfies the uniform cubic upper remainder bound in the jointly growing corner. [Lean source](../../lean/UnivariateML/Family/MC2HyperExpansion.lean#L366)

```lean
theorem log_likelihood_upper {h K N k : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hK : 0 < K) (hk : 0 < k) (hc : ∀ i, Compatible K N k (x i))
    (hsmall : ((K : ℝ)+k)/N ≤ 1/2) :
    let μ := BinomialSize.mean x
    let u := (k : ℝ)⁻¹
    let v := (K : ℝ)⁻¹
    let r := (K : ℝ)*k/N
    (log (likelihood K N k x) - poissonLogAt x r)/h ≤
      -(u+v)/2*((r-μ)^2+BinomialSize.variance x-μ) +
      quadraticCorrection x r u v + (1/2+μ)*r^3*(u+v)^3
```

### `UnivariateML.MC2HyperExpansion.poisson_corner_cutoff`

At or above Poisson dispersion every compatible urn with both design counts sufficiently large loses strictly to Poisson. [Lean source](../../lean/UnivariateML/Family/MC2HyperExpansion.lean#L509)

```lean
theorem poisson_corner_cutoff {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < ∑ i, x i) (hV : BinomialSize.mean x ≤ BinomialSize.variance x) :
    let μ := BinomialSize.mean x
    let P := ∏ i, μ^x i / (x i).factorial * exp (-μ)
    ∃ S : ℕ, ∀ K N k : ℕ, S ≤ K → S ≤ k →
      (∀ i, Compatible K N k (x i)) → likelihood K N k x < P
```

## Hypergeometric, draws held

**Atlas uniqueness.** For compatible constant data the winners are exactly the feasible deterministic urns. For nonconstant data, if an urn strictly exceeds the fitted binomial height, the entire maximizing set consists of the highest-likelihood urns in some finite population prefix. Otherwise, exactly the prefix equalities and all compatible urns on identically equal affine residue rays maximize. For (0,1) at k=1 the winners are exactly the even populations with m=N/2.

Compare the exact rational binomial face with the possible strict witnesses in a finite prefix and the strictly positive leading terms of compatible affine rays. An affine congruence identifies the eligible rays. If there is a strict improvement, all winners come from a finite prefix. At face height, retain the prefix equalities and every compatible identically equal ray. The affine offset band uses the prior finite band with denominator `hk`, which may contain more candidates than the two optimized offsets in the written proof. The theorem also returns exactly the feasible deterministic winners on constants and every even population in the stated binary example.

Estimated active effort 10–15 minutes for the strict test and joining the previous winner branches. [Written proof](2026-11-27-uniq-atlas-math-report.md#hyper-held-k)

### `UnivariateML.MC2HyperHeld.held_draw_comparison`

With the draw count held, compare the rational residue table, including strict witnesses, finite prefix equalities, and identically equal rays. [Lean source](../../lean/UnivariateML/Family/MC2HyperHeld.lean#L121)

```lean
theorem held_draw_comparison {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    (∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
      (c = 0 ∧ (v.1 = 0 ∨ k = 0)) ∨ (v.1 = v.2 ∧ k = c) ∨ (k = v.2 ∧ v.1 = c)) ∧
    ((∃ i j, x i ≠ x j) →
      ((∃ v ∈ D, (F : ℝ) < L v) → ∃ C : ℕ,
        let box := {v ∈ D | v.2 < C}
        ∀ v, (v ∈ D ∧ IsMaxOn L D v) ↔ v ∈ box ∧ IsMaxOn L box v) ∧
      ((∀ v ∈ D, L v ≤ (F : ℝ)) → ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ∀ v ∈ D, IsMaxOn L D v ↔
          (v.2 < B ∧ L v = (F : ℝ)) ∨
          (B ≤ v.2 ∧ ∃ e ∈ E, (d : ℤ) * v.1 = (a : ℤ) * v.2 + e ∧ P e = 0))) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let D₀ := {v : ℕ × ℕ | ∀ i, Compatible v.1 v.2 1 (y i)}
     let L₀ := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 1 y
     (∀ v ∈ D₀, IsMaxOn L₀ D₀ v ↔ 2 * v.1 = v.2) ∧
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d)) ∧
    ((∃ i j, x i ≠ x j) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ((∃ v ∈ D, (F : ℝ) < L v) ↔
          (∃ N < B, ∃ u, (u, N) ∈ D ∧ (F : ℝ) < L (u, N)) ∨
          (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
            0 < (P e).leadingCoeff)))
```

## Hypergeometric, marks held

**Atlas uniqueness.** For compatible constant data the winners are exactly the feasible deterministic urns. For nonconstant data, if an urn strictly exceeds the fitted binomial height, the entire maximizing set consists of the highest-likelihood urns in some finite population prefix. Otherwise, exactly the prefix equalities and all compatible urns on identically equal affine residue rays maximize after exchanging draw and marked counts. For (0,1) at m=1 the winners are exactly the even populations with k=N/2.

Swap the draws and marks in the compatible set and in every likelihood comparison. The same finite prefix, affine congruences and exact face equalities apply. Constants and the marked-count-one example are part of the statement.

Estimated active effort 5–10 minutes, with most residue work shared with the held-draws result. [Written proof](2026-11-27-uniq-atlas-math-report.md#hyper-held-m)

### `UnivariateML.MC2HyperHeld.held_mark_comparison`

With the marked count held, the same rational residue comparison applies after exchanging the design counts. [Lean source](../../lean/UnivariateML/Family/MC2HyperHeld.lean#L173)

```lean
theorem held_mark_comparison {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible k v.2 v.1 (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood k v.2 v.1 x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    (∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
      (c = 0 ∧ (v.1 = 0 ∨ k = 0)) ∨ (v.1 = v.2 ∧ k = c) ∨ (k = v.2 ∧ v.1 = c)) ∧
    ((∃ i j, x i ≠ x j) →
      ((∃ v ∈ D, (F : ℝ) < L v) → ∃ C : ℕ,
        let box := {v ∈ D | v.2 < C}
        ∀ v, (v ∈ D ∧ IsMaxOn L D v) ↔ v ∈ box ∧ IsMaxOn L box v) ∧
      ((∀ v ∈ D, L v ≤ (F : ℝ)) → ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ∀ v ∈ D, IsMaxOn L D v ↔
          (v.2 < B ∧ L v = (F : ℝ)) ∨
          (B ≤ v.2 ∧ ∃ e ∈ E, (d : ℤ) * v.1 = (a : ℤ) * v.2 + e ∧ P e = 0))) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let D₀ := {v : ℕ × ℕ | ∀ i, Compatible 1 v.2 v.1 (y i)}
     let L₀ := fun v : ℕ × ℕ ↦ likelihood 1 v.2 v.1 y
     (∀ v ∈ D₀, IsMaxOn L₀ D₀ v ↔ 2 * v.1 = v.2) ∧
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d)) ∧
    ((∃ i j, x i ≠ x j) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ((∃ v ∈ D, (F : ℝ) < L v) ↔
          (∃ N < B, ∃ u, (u, N) ∈ D ∧ (F : ℝ) < L (u, N)) ∨
          (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
            0 < (P e).leadingCoeff)))
```

## Generic trigamma results

### `UnivariateML.MC2TrigammaIntegral.scaled_integral_deriv_neg`

The derivative of the scale-normalized trigamma integral is strictly negative. [Lean source](../../lean/UnivariateML/Generic/MC2TrigammaIntegral.lean#L65)

```lean
theorem scaled_integral_deriv_neg {t : ℝ} (ht : 0 < t) :
    deriv (fun s : ℝ ↦ ∫ v in Ioi (0 : ℝ),
      exp (-v) * ((v/s) / (1-exp (-(v/s))))) t < 0
```

### `UnivariateML.MC2TrigammaIntegral.summable_shifted_inv_pow`

Shifted inverse powers of exponent above one are summable. [Lean source](../../lean/UnivariateML/Generic/MC2TrigammaIntegral.lean#L146)

```lean
theorem summable_shifted_inv_pow {q : ℝ} (hq : 0 < q) {k : ℕ} (hk : 1 < k) :
    Summable (fun j : ℕ ↦ 1 / (q+j)^k)
```

### `UnivariateML.MC2TrigammaIntegral.trigamma_deriv_lt`

The derivative of trigamma is strictly below minus trigamma divided by its argument. [Lean source](../../lean/UnivariateML/Generic/MC2TrigammaIntegral.lean#L211)

```lean
theorem trigamma_deriv_lt {t : ℝ} (ht : 0 < t) :
    DifferentiableAt ℝ trigamma t ∧ deriv trigamma t < -(trigamma t/t)
```

### `UnivariateML.MC2TrigammaIntegral.inv_lt_trigamma`

Trigamma strictly exceeds the reciprocal of its positive argument. [Lean source](../../lean/UnivariateML/Generic/MC2TrigammaIntegral.lean#L229)

```lean
theorem inv_lt_trigamma {t : ℝ} (ht : 0 < t) : 1/t < trigamma t
```

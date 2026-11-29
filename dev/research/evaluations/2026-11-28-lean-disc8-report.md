# Lean discrete likelihood pass 8

TASK-566 · Base revision `2c98bbf1`

The joined beta-binomial failure theorem classifies bounded-size escapes and proves that positive growing-size traces are normalized NB or Poisson laws. The joined beta-negative-binomial criterion and failure theorems cover all-zero data and positive-count data, with finite equality included in the criterion. The joined Poisson support theorem proves finite exclusion, the adjacent-count test, and the seam and off-seam label counts. General exact arithmetic at the algebraic critical rates remains open. The remaining scope gaps are listed by atlas target below. The atlas fragment leaves coverage empty for independent review. [Atlas fragment](../existence-atlas/lean-map.d/lean-disc8.csv)

## Results and effort by target

| Family | Held | Question | Checked result, proof effort, and open steps |
| --- | --- | --- | --- |
| bbinom | all free | criterion | **Open at exact equidispersion.** Joined the constant, binary, mixed-endpoint, underdispersed and overdispersed cases. Used simultaneous cell limits and compactness for the size cutoff, and used fixed-size boundary comparisons to attain the finite maximum once a witness meets the face. The equidispersed statement uses a weak Poisson threshold. The fitted Poisson likelihood is now proved transcendental. To replace the weak threshold with a strict one, prove that an attained fixed-size probability-product height is algebraic, including when the maximizers form a set of positive dimension. |
| bbinom | all free | failure | **Checked.** Used exact adjacent-cell ratios to constrain the shapes and rate when a positive cell stays bounded away from zero. An inverse-scale subsequence separates finite alpha from growing alpha. A telescoping product and an exponential squeeze identify the zero mass. An exact finite mean bounds mass outside a count prefix and gives normalization of the NB limit, while the Poisson law follows from the exponential series. A separate compactification treats bounded size, including size zero and both endpoint atoms. The joined theorem includes attainment and a growing-size escape at all-zero height. |
| bbinom | all free | uniqueness | **Open.** The prior dispersion prefix retains underdispersed ties. This pass proved a uniform exterior cutoff for strict witnesses and an exact finite-prefix comparison for a strictly losing Poisson tail given its cutoff, including equality at the face threshold. The prior separate peaks for `(7,8,13)` remain available. Missing are effective cutoffs from signed asymptotic data, finite algebraic lists of the conditional winners, and a terminating equality-aware prefix comparison. Proving a uniform differentiated remainder and confining the nuisance optimum are still needed to use the tail coefficients. |
| bbinom | alpha | uniqueness | **Open.** Proved that a strict witness above the held-alpha NB face bounds all winning integer sizes, with every beta and size tie kept. The earlier zero and mixed-binary results and integer-hold rational representation apply. Simplified the first- and second-order equidispersion algebra, including vanishing of the first-order nuisance slope there. Missing are a semialgebraic decomposition of the real-size profile with exact face comparisons and recovery of every integer on winning intervals and rays. The asymptotic sign still needs uniform gamma-ratio remainder control near the profiled beta, and a bound placing the optimizer there. |
| bbinom | size | uniqueness | **Open.** Solved the size-two case through the empirical three-cell law and explicit inverse map. Strict log comparison gives uniqueness and the prior attainment criterion handles the excluded branches. Sizes zero and one are covered by the earlier ridge theorems. Examined the conditional mean chart and the published Bernstein sign checks. Sizes three through eight and the general endpoint-rich criterion still require the conditional stationary reduction and curvature proofs. The quantified rational comparison still needs real QE or a finite algebraic stationary candidate proof. |
| bnbinom | all free | criterion | **Checked.** Bounded the joint rate by combining logarithmic product inequalities with an exponential envelope, then exhausted positive-count escapes in the canonical chart. Above the optimized face, compactness gives a finite global maximizer. At equality, a candidate either already wins or supplies a threshold below a strictly higher finite value. Interior stationarity in all three labeled coordinates and symmetry give the stated canonical criterion, including on the seam. Effective enumeration of all relevant stationary heights would additionally need signed collars and a root argument. |
| bnbinom | all free | failure | **Checked.** Constructed the positive countwise NB and Poisson subsequences, proved full count-mass normalization for the finite law via the Poisson mixture, and used it to control every positive cell on a winning zero-data sequence. For positive-count data, exact logarithmic inequalities show a strict NB improvement over Poisson at overdispersion. The existing no-improvement result under equidispersion or underdispersion and uniqueness of the fitted Poisson rate then identify winning escaping subsequences. The theorem transports the canonical limits to arbitrary labeling. |
| bnbinom | all free | uniqueness | **Checked for the mathematical supporting inequality and orbit claim. Open for exact arithmetic at general critical rates.** Derived the family-specific gamma–beta mixture from the integrals and proved strict deficit for any supporting sample using positive mixing mass below a suitable rate. Joined this with adjacent counts and swap restoration. A generic real theorem reduces a polynomial Poisson tilt to a finite critical set via its derivative. Exact effective comparison at a nonrational algebraic critical rate requires transcendence of the exponential of a nonzero algebraic argument or another certified equality test. |
| bnbinom | alpha | uniqueness | **Open for the 500-count histogram.** Used Cauchy's mean value theorem on each Euler-product summand in the log-ratio coordinate and passed a strictly positive secant gap to the full product limit. This supplies strict concavity of the diagonal log likelihood, along with endpoint decay and existence. Combined it with off-diagonal improvement and the earlier exact `(0,200)` tie. Verified the exact rational cell formula at the golden off-seam witness and examined the existing replay with its 373 rational intervals and two exterior regions. The unresolved Lean step is to build a sound gamma-ratio or Stirling enclosure for all diagonal sizes, with checked interval and exterior bounds. The rational witness formula alone cannot certify that every diagonal likelihood loses. |
| bnbinom | beta | uniqueness | **Open.** Used the earlier face-classification bounds and a strict witness to obtain a compact set containing every global maximizer. Simplified the proposed raw quadratic and nuisance-profile correction at relative equidispersion. To prove a compact *stationary-height list* still requires the strict-underdispersion collar, analytic nuisance profiling and isolated stationary heights. To turn the coefficient into a sign test requires uniform remainder control and root confinement. Integer held beta gives rational products with an exact quantified comparison in disc7. Actual QE and an effective treatment of face equality remain open. |
| bnbinom | size | uniqueness | **Open.** Transported the strict-witness compactness theorem to the symmetric size chart, preserving all ties. The strict-underdispersion collar, finite analytic stationary list, uniform second-order proof and effective QE for integer held size reduce to the same open steps as held beta. |
| dgamma | all free | uniqueness | **Open.** Used the reciprocal interval bounds, the mean value theorem and the range variance inequality to bound the conditional trace variance on every positive count cell. Proved a positive deviance gap uniform in the latent mean when observations occupy separated cells, including a positive latent value in the zero cell. Examined the analytic inverse route for the nuisance score. The actual joint Gamma-cell differentiation and analytic nuisance branch, zero-cell trace bounds, the statistical trace implication for two cells, and compact confinement and isolation of all candidate roots remain open. The earlier arithmetic two-cell results do not yet give the statistical certificate, including at the stated uniform threshold. |

## Source scope and arithmetic

I found no contradiction in the targeted written claims. The beta-binomial result at exact equidispersion has a weaker inequality than the atlas requires. The strict-witness results give mathematical cutoffs or compact sets. Computable comparisons and finite candidate lists require the additional steps in the table. In the held-alpha beta-binomial claim, an unbounded constant winning interval represents an entire integer ray. The scope of a finite description therefore includes some infinite maximizing sets. [Criterion proof](2026-11-27-crit-open-math-report.md) · [Uniqueness proof](2026-11-27-uniq-discrete-math-report.md) · [Prior Lean pass](2026-11-28-lean-disc7-report.md)

The pinned Mathlib contains the Hermite–Lindemann polynomial approximation. I used it at integer roots to obtain an integral remainder, and excluded a zero remainder by reducing modulo a prime. Together with the rational prefactor formula this proves transcendence of the fitted Poisson height because its exponent is minus the total count. I found no exported general Hermite–Lindemann theorem for arbitrary nonzero algebraic exponents, or a procedure for real quantifier elimination over the needed semialgebraic charts. The generic second-order theorems verify coefficient identities. They do not supply the analytic remainder estimates.

## Verification

- Ten D8 modules passed the prescribed individual Lean checks on the workstation with one Lean thread. The new modules contain no proof placeholders or native decision proofs.
- The workstation baseline build passed with 9,074 jobs. The final build with all ten temporary imports passed with **9,098 jobs** and nonfatal linter warnings. The temporary imports were removed and the aggregate file diff check passed.
- `python3 dev/tools/existence_atlas.py --check` passed. The atlas fragment has 29 rows for 28 public family theorems, with the held-shape theorem entered once for each labeling.

## Checked statements

### D8BBinomAlpha

**`UnivariateML.D8BBinomAlpha.strict_witness_prefix`**

**bbinom, alpha, uniqueness.** A strict finite witness above the held-alpha NB face confines every maximizer to a finite prefix of sizes and preserves ties. [D8BBinomAlpha.lean:161](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L161)

```lean
theorem strict_witness_prefix {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a)
    (hnc : ∀ c, ¬ ∀ i, x i = c) :
    let D : Set (ℕ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ 0 < q.2}
    let L := fun q : ℕ × ℝ ↦ logLik q.1 x a q.2
    ∀ w ∈ D, NegBinomial.profile x a < L w →
    ∃ K : ℕ, ∃ b : ℕ → ℝ,
      let S : Set ℕ := {m | m ≤ K ∧ ∀ i, x i ≤ m}
      S.Finite ∧ w.1 ∈ S ∧
      (∀ m ∈ S, ∀ q > 0, IsMaxOn (logLik m x a) (Ioi 0) q ↔ q = b m) ∧
      (∀ m ∈ S, 0 < b m) ∧
      (∀ q ∈ D, K < q.1 → L q < L w) ∧
      ∀ q ∈ D, IsMaxOn L D q ↔
        q.1 ∈ S ∧ q.2 = b q.1 ∧ IsMaxOn (fun m ↦ L (m,b m)) S q.1
```

**`UnivariateML.D8BBinomAlpha.moving_finite_alpha_trace`**

**bbinom, all free, failure.** Moving bounded positive alpha gives the NB cell limit at a positive inverse-size scale. [D8BBinomAlpha.lean:249](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L249)

```lean
theorem moving_finite_alpha_trace {ι : Type*} {F : Filter ι} {N : ι → ℕ}
    {a b : ι → ℝ} {A p : ℝ} (hA : 0 < A) (hp : p ∈ Icc 0 1)
    (ha : Tendsto a F (𝓝 A)) (hb : ∀ᶠ t in F, 0 < b t)
    (hN : Tendsto N F atTop)
    (hP : Tendsto (fun t ↦ b t / (b t + (N t : ℝ))) F (𝓝 p)) (k : ℕ) :
    Tendsto (fun t ↦
      ((N t).choose k : ℝ) * ((∏ j ∈ Finset.range k, (a t+(j : ℝ))) *
        (∏ j ∈ Finset.range (N t-k), (b t+(j : ℝ)))) /
          (∏ j ∈ Finset.range (N t), (a t+b t+(j : ℝ)))) F
      (𝓝 (p^A * ((∏ j ∈ Finset.range k, (A+(j : ℝ))) / k.factorial) * (1-p)^k))
```

**`UnivariateML.D8BBinomAlpha.growing_alpha_poisson_trace`**

**bbinom, all free, failure.** Diverging alpha with a positive limiting count rate gives the Poisson cell limit. [D8BBinomAlpha.lean:403](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L403)

```lean
theorem growing_alpha_poisson_trace {ι : Type*} {F : Filter ι} {N : ι → ℕ}
    {a b : ι → ℝ} {ell : ℝ} (hb : ∀ᶠ t in F, 0 < b t)
    (hA : Tendsto a F atTop) (hN : Tendsto N F atTop)
    (hR : Tendsto (fun t ↦ (N t : ℝ)*a t/(b t+(N t : ℝ))) F (𝓝 ell)) (k : ℕ) :
    Tendsto (fun t ↦
      ((N t).choose k : ℝ) * ((∏ j ∈ Finset.range k, (a t+(j : ℝ))) *
        (∏ j ∈ Finset.range (N t-k), (b t+(j : ℝ)))) /
          (∏ j ∈ Finset.range (N t), (a t+b t+(j : ℝ)))) F
      (𝓝 (exp (-ell) * ell^k / k.factorial))
```

**`UnivariateML.D8BBinomAlpha.positive_growing_subsequence`**

**bbinom, all free, failure.** A fixed positive-count mass bounded away from zero at growing size forces an NB or Poisson trace along a subsequence. [D8BBinomAlpha.lean:647](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L647)

```lean
theorem positive_growing_subsequence {N : ℕ → ℕ} {a b : ℕ → ℝ}
    (hN : Tendsto N atTop atTop) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    {m : ℕ} (hm : 0 < m) {e : ℝ} (he : 0 < e)
    (hmass : ∀ᶠ j in atTop,
      e ≤ ((N j).choose m : ℝ) * ((∏ i ∈ Finset.range m, (a j+(i : ℝ))) *
        (∏ i ∈ Finset.range (N j-m), (b j+(i : ℝ)))) /
          (∏ i ∈ Finset.range (N j), (a j+b j+(i : ℝ)))) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      let P := fun j k ↦ ((N (φ j)).choose k : ℝ) *
        ((∏ i ∈ Finset.range k, (a (φ j)+(i : ℝ))) *
         (∏ i ∈ Finset.range (N (φ j)-k), (b (φ j)+(i : ℝ)))) /
          (∏ i ∈ Finset.range (N (φ j)), (a (φ j)+b (φ j)+(i : ℝ)))
      ((∃ A > 0, ∃ p ∈ Ioo (0 : ℝ) 1, ∀ k,
        Tendsto (fun j ↦ P j k) atTop
          (𝓝 (p^A*((∏ i ∈ Finset.range k, (A+(i : ℝ)))/k.factorial)*(1-p)^k))) ∨
      (∃ ell > 0, ∀ k, Tendsto (fun j ↦ P j k) atTop
        (𝓝 (exp (-ell)*ell^k/k.factorial))))
```

**`UnivariateML.D8BBinomAlpha.growing_size_cutoff`**

**bbinom, all free, criterion and uniqueness.** Every height strictly above both optimized infinite-size faces is excluded uniformly over the shapes at large sizes. [D8BBinomAlpha.lean:754](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L754)

```lean
theorem growing_size_cutoff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {B v : ℝ}
    (hNB : ∀ a > 0, NegBinomial.profile x a ≤ B)
    (hPois : NegBinomial.poisson x ≤ B) (hv : B < v) :
    ∃ K : ℕ, ∀ N > K, (∀ i, x i ≤ N) → ∀ a > 0, ∀ b > 0,
      logLik N x a b < v
```

**`UnivariateML.D8BBinomAlpha.active_face_cutoff`**

**bbinom, all free, criterion and uniqueness.** At or above equidispersion the optimized NB supremum alone gives the large-size upper bound, since it includes the Poisson height. [D8BBinomAlpha.lean:816](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L816)

```lean
theorem active_face_cutoff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) :
    let G := (fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain
    let B := sSup G
    (NegBinomial.variance x ≤ NegBinomial.mean x → B = NegBinomial.poisson x) ∧
    (NegBinomial.mean x < NegBinomial.variance x →
      ∃ q ∈ NegBinomial.domain, IsMaxOn (fun q : ℝ × ℝ ↦
        NegBinomial.logLik x q.1 q.2) NegBinomial.domain q ∧ B = NegBinomial.logLik x q.1 q.2) ∧
    (∀ v > B, ∃ K : ℕ, ∀ N > K, (∀ i, x i ≤ N) → ∀ a > 0, ∀ b > 0,
      logLik N x a b < v)
```

**`UnivariateML.D8BBinomAlpha.active_face_attainment`**

**bbinom, all free, criterion and uniqueness.** For an interior-count sample at or above equidispersion, a finite value meeting the active face suffices for attainment. A strict winner confines every maximizer to a finite size prefix. [D8BBinomAlpha.lean:902](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L902)

```lean
theorem active_face_attainment {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M)
    (hv : mean x ≤ variance x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let B := sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)
    ((∃ q ∈ D, IsMaxOn L D q) ↔ ∃ q ∈ D, B ≤ L q) ∧
    (∀ w ∈ D, B < L w → ∃ K : ℕ,
      let P := {q ∈ D | q.1 ≤ K}
      w ∈ P ∧ ∃ q ∈ D, IsMaxOn L D q ∧
        ∀ q ∈ D, IsMaxOn L D q ↔ q ∈ P ∧ IsMaxOn L P q)
```

**`UnivariateML.D8BBinomAlpha.all_free_criterion`**

**bbinom, all free, criterion.** Joins constants, mixed binary data, mixed endpoints, the underdispersed cutoff, and the weak threshold at and above equidispersion. [D8BBinomAlpha.lean:983](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L983)

```lean
theorem all_free_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let Attains := ∃ q ∈ D, IsMaxOn L D q
    (∀ c : ℕ, (∀ i, x i = c) → (Attains ↔ c = 0) ∧
      ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
    ((∀ i, x i ≤ 1) → (∃ i, x i = 0) → (∃ i, x i = 1) →
      Attains ∧ ∀ q ∈ D, IsMaxOn L D q ↔
        q.1 = 1 ∧ q.2.1/(q.2.1+q.2.2) = proportion 1 x) ∧
    (∀ M : ℕ, 2 ≤ M → (∀ i, x i = 0 ∨ x i = M) →
      (∃ i, x i = 0) → (∃ i, x i = M) → ¬ Attains) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) →
      variance x < mean x →
      (Attains ↔ ∃ q ∈ D, (q.1 : ℝ) < mean x ^ 2 / (mean x - variance x) ∧
        sSup (BinomialSize.profile x '' BinomialSize.feasible x) ≤ L q)) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) →
      mean x ≤ variance x →
      let F := sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)
      (Attains ↔ ∃ q ∈ D, F ≤ L q))
```

**`UnivariateML.D8BBinomAlpha.losing_poisson_tail_prefix`**

**bbinom, all free, uniqueness.** Given a strictly losing tail, the complete maximizing set is determined by the finite size prefix and the Poisson threshold. [D8BBinomAlpha.lean:1010](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L1010)

```lean
theorem losing_poisson_tail_prefix {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) (K : ℕ) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let P := {q ∈ D | q.1 ≤ K}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    (∀ q ∈ D, K < q.1 → L q < NegBinomial.poisson x) →
    ∀ q ∈ D, IsMaxOn L D q ↔
      q ∈ P ∧ NegBinomial.poisson x ≤ L q ∧ IsMaxOn L P q
```

**`UnivariateML.D8BBinomAlpha.growing_nb_normalized`**

**bbinom, all free, failure.** The NB cell trace sums to one. [D8BBinomAlpha.lean:1091](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L1091)

```lean
theorem growing_nb_normalized {A p : ℝ} (hA : 0 < A) (hp : p ∈ Ioo 0 1) :
    HasSum (fun k : ℕ ↦ p^A*((∏ j ∈ Finset.range k, (A+(j : ℝ)))/k.factorial)*(1-p)^k) 1 := by
  let D := p/(1-p)
  have hD : 0 < D := div_pos hp.1 (sub_pos.mpr hp.2)
  let b (N : ℕ) := D*(N : ℝ)
  let P (k : ℕ) := alphaFaceCell k A p
  have hB : ∀ᶠ N in atTop, 0 < b N :=
    (eventually_gt_atTop (0 : ℕ)).mono fun N hN ↦ mul_pos hD (Nat.cast_pos.mpr hN)
  have hP : Tendsto (fun N ↦ b N/(b N+(N : ℝ))) atTop (𝓝 p)
```

**`UnivariateML.D8BBinomAlpha.bounded_size_escape`**

**bbinom, all free, failure.** A genuine shape escape at bounded size has a fixed-size subsequence with a binomial, endpoint mixture, or endpoint-atom trace. [D8BBinomAlpha.lean:1231](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L1231)

```lean
theorem bounded_size_escape {N : ℕ → ℕ} {a b : ℕ → ℝ} {K : ℕ}
    (hN : ∀ j, N j ≤ K) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (he : ∀ d M : ℝ, 0 < d → ∀ᶠ j in atTop,
      ¬ (a j ∈ Icc d M ∧ b j ∈ Icc d M)) :
    ∃ m ≤ K, ∃ φ : ℕ → ℕ, StrictMono φ ∧ (∀ᶠ j in atTop, N (φ j) = m) ∧
      ∃ p ∈ Icc (0 : ℝ) 1,
      let P := fun j k ↦ ((N (φ j)).choose k : ℝ) *
        ((∏ i ∈ Finset.range k, (a (φ j)+(i : ℝ))) *
         (∏ i ∈ Finset.range (N (φ j)-k), (b (φ j)+(i : ℝ)))) /
          (∏ i ∈ Finset.range (N (φ j)), (a (φ j)+b (φ j)+(i : ℝ)))
      ((∀ k ≤ m, Tendsto (fun j ↦ P j k) atTop
        (𝓝 ((m.choose k : ℝ)*p^k*(1-p)^(m-k)))) ∨
      (∀ k ≤ m, Tendsto (fun j ↦ P j k) atTop
        (𝓝 (if k = 0 then 1-p else if k = m then p else 0))))
```

**`UnivariateML.D8BBinomAlpha.all_free_failure`**

**bbinom, all free, failure.** Joins the bounded-size traces, the normalized positive growing-size traces, and zero-data attainment and escape. [D8BBinomAlpha.lean:1276](../../lean/UnivariateML/Family/D8BBinomAlpha.lean#L1276)

```lean
theorem all_free_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let P := fun (m : ℕ) (a b : ℝ) (k : ℕ) ↦
      (m.choose k : ℝ) * ((∏ j ∈ Finset.range k, (a+(j : ℝ))) *
        (∏ j ∈ Finset.range (m-k), (b+(j : ℝ)))) /
          (∏ j ∈ Finset.range m, (a+b+(j : ℝ)))
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    ((∀ i, x i = 0) → IsLUB (L '' D) 0 ∧
      (∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
      ∀ a > 0, ∀ k, Tendsto (fun N : ℕ ↦ P N a (((N : ℝ)+1)^2) k) atTop
        (𝓝 (if k = 0 then 1 else 0))) ∧
    (∀ (N : ℕ → ℕ) (a b : ℕ → ℝ) (K : ℕ),
      (∀ j, N j ≤ K) → (∀ j, 0 < a j) → (∀ j, 0 < b j) →
      (∀ d M : ℝ, 0 < d → ∀ᶠ j in atTop,
        ¬ (a j ∈ Icc d M ∧ b j ∈ Icc d M)) →
      ∃ m ≤ K, ∃ φ : ℕ → ℕ, StrictMono φ ∧ (∀ᶠ j in atTop, N (φ j) = m) ∧
        ∃ p ∈ Icc (0 : ℝ) 1,
        ((∀ k ≤ m, Tendsto (fun j ↦ P (N (φ j)) (a (φ j)) (b (φ j)) k) atTop
          (𝓝 ((m.choose k : ℝ)*p^k*(1-p)^(m-k)))) ∨
        (∀ k ≤ m, Tendsto (fun j ↦ P (N (φ j)) (a (φ j)) (b (φ j)) k) atTop
          (𝓝 (if k = 0 then 1-p else if k = m then p else 0))))) ∧
    (∀ (N : ℕ → ℕ) (a b : ℕ → ℝ),
      Tendsto N atTop atTop → (∀ j, 0 < a j) → (∀ j, 0 < b j) →
      ∀ m : ℕ, 0 < m → ∀ e : ℝ, 0 < e →
      (∀ᶠ j in atTop, e ≤ P (N j) (a j) (b j) m) →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ A > 0, ∃ p ∈ Ioo (0 : ℝ) 1,
          let Q := fun k : ℕ ↦ p^A*((∏ i ∈ Finset.range k, (A+(i : ℝ)))/k.factorial)*(1-p)^k
          HasSum Q 1 ∧ ∀ k,
            Tendsto (fun j ↦ P (N (φ j)) (a (φ j)) (b (φ j)) k) atTop (𝓝 (Q k))) ∨
        (∃ ell > 0,
          let Q := fun k : ℕ ↦ exp (-ell)*ell^k/k.factorial
          HasSum Q 1 ∧ ∀ k,
            Tendsto (fun j ↦ P (N (φ j)) (a (φ j)) (b (φ j)) k) atTop (𝓝 (Q k)))))
```

### D8BBinomSize

**`UnivariateML.D8BBinomSize.size_two_maximizers`**

**bbinom, size, uniqueness.** At size two the unique finite fit, when it exists, has the empirical three-cell law. The theorem includes the nonattaining compatible samples. [D8BBinomSize.lean:60](../../lean/UnivariateML/Family/D8BBinomSize.lean#L60)

```lean
theorem size_two_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i ≤ 2) :
    let p := proportion 2 x
    let w := ((Finset.univ.filter fun i ↦ x i = 1).card : ℝ)/n
    let t := w/(2*p*(1-p)-w)
    let L := fun q : ℝ × ℝ ↦ logLik 2 x q.1 q.2
    ((∃ q ∈ domain, IsMaxOn L domain q) ↔ 0 < w ∧ w < 2*p*(1-p)) ∧
    (∀ q ∈ domain, IsMaxOn L domain q ↔
      0 < w ∧ w < 2*p*(1-p) ∧ q = (p*t,(1-p)*t))
```

### D8BNBinomAlpha

**`UnivariateML.D8BNBinomAlpha.binary_maximizers`**

**bnbinom, alpha, uniqueness.** All-zero data have no finite maximizer. Every binary sample with a positive count has one maximizer on the size–beta seam. [D8BNBinomAlpha.lean:315](../../lean/UnivariateML/Family/D8BNBinomAlpha.lean#L315)

```lean
theorem binary_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) {a : ℝ} (ha : 0 < a) :
    let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 a q.2
    ((∀ i, x i = 0) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∃ i, 0 < x i) → ∃ t > 0, ∀ q ∈ D, IsMaxOn L D q ↔ q = (t,t))
```

**`UnivariateML.D8BNBinomAlpha.golden_witness_mass`**

**bnbinom, alpha, uniqueness.** At the specified off-seam witness, the mass of each count is given by a positive rational formula. [D8BNBinomAlpha.lean:419](../../lean/UnivariateML/Family/D8BNBinomAlpha.lean#L419)

```lean
theorem golden_witness_mass (k : ℕ) :
    gammaMass k 1 2 5 = 60 / ((5+(k : ℝ))*(6+k)*(7+k))
```

**`UnivariateML.D8BNBinomAlpha.binary_and_two_count_tie`**

**bnbinom, alpha, uniqueness.** Joins the binary classification with the distinct swapped global maximizers for the sample (0, 200) at alpha two. [D8BNBinomAlpha.lean:443](../../lean/UnivariateML/Family/D8BNBinomAlpha.lean#L443)

```lean
theorem binary_and_two_count_tie :
    (∀ {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i ≤ 1) {a : ℝ} (ha : 0 < a),
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 a q.2
      ((∀ i, x i = 0) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
      ((∃ i, 0 < x i) → ∃ t > 0, ∀ q ∈ D, IsMaxOn L D q ↔ q = (t,t))) ∧
    (let mass (r b : ℝ) (k : ℕ) :=
      (Gamma (2 + r) * Gamma (2 + b) * Gamma (r + k) * Gamma (b + k)) /
        (Gamma (2 + r + b + k) * Gamma r * Gamma b * k.factorial)
     let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
     let f := fun p : ℝ × ℝ ↦ mass p.1 p.2 0 * mass p.1 p.2 200
     ∃ p ∈ S, p.1 ≠ p.2 ∧ IsMaxOn f S p ∧ p.swap ∈ S ∧ IsMaxOn f S p.swap)
```

### D8BNBinomEscape

**`UnivariateML.D8BNBinomEscape.growing_poisson_trace`**

**bnbinom, all free, failure.** A finite positive rate on the diverging canonical-size branch gives the Poisson trace. [D8BNBinomEscape.lean:154](../../lean/UnivariateML/Family/D8BNBinomEscape.lean#L154)

```lean
theorem growing_poisson_trace {ι : Type*} {F : Filter ι} {r a b : ι → ℝ}
    {ell : ℝ} (hr : Tendsto r F atTop) (ha : Tendsto a F atTop) (hb : Tendsto b F atTop)
    (hR : Tendsto (fun t ↦ r t*b t/a t) F (𝓝 ell)) (k : ℕ) :
    Tendsto (fun t ↦ gammaMass k (r t) (a t) (b t)) F
      (𝓝 (exp (-ell)*ell^k/k.factorial))
```

**`UnivariateML.D8BNBinomEscape.moving_finite_size_trace`**

**bnbinom, all free, failure.** A positive finite canonical size with growing beta gives an NB trace at positive limiting scale. [D8BNBinomEscape.lean:257](../../lean/UnivariateML/Family/D8BNBinomEscape.lean#L257)

```lean
theorem moving_finite_size_trace {ι : Type*} {F : Filter ι} {r a b : ι → ℝ}
    {R p : ℝ} (hR : 0 < R) (hp : p ∈ Icc 0 1)
    (hr : Tendsto r F (𝓝 R)) (ha : ∀ᶠ t in F, 0 < a t) (hb : Tendsto b F atTop)
    (hP : Tendsto (fun t ↦ a t/(a t+b t)) F (𝓝 p)) (k : ℕ) :
    Tendsto (fun t ↦ gammaMass k (r t) (a t) (b t)) F (𝓝 (faceMass k R p)) := by
  let T (t : ι) := a t+b t
  have hb0 := hb.eventually_gt_atTop (0 : ℝ)
  have hT : Tendsto T F atTop
```

**`UnivariateML.D8BNBinomEscape.positive_escaping_subsequence`**

**bnbinom, all free, failure.** A positive count mass bounded away from zero forces a canonical NB or Poisson subsequence along an escape. [D8BNBinomEscape.lean:513](../../lean/UnivariateML/Family/D8BNBinomEscape.lean#L513)

```lean
theorem positive_escaping_subsequence {r a b : ℕ → ℝ}
    (hr : ∀ j, 0 < r j) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (hcanon : ∀ j, r j ≤ b j)
    (hEsc : ∀ δ M : ℝ, 0 < δ → ∀ᶠ j in atTop,
      ¬ (r j ∈ Icc δ M ∧ a j ∈ Icc δ M ∧ b j ∈ Icc δ M))
    {k : ℕ} (hk : 0 < k) {e : ℝ} (he : 0 < e)
    (hm : ∀ᶠ j in atTop, e ≤ gammaMass k (r j) (a j) (b j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ R > 0, ∃ p ∈ Ioo (0 : ℝ) 1, ∀ m,
        Tendsto (fun j ↦ gammaMass m (r (φ j)) (a (φ j)) (b (φ j))) atTop (𝓝 (faceMass m R p))) ∨
      (∃ Q > 0, ∀ m,
        Tendsto (fun j ↦ gammaMass m (r (φ j)) (a (φ j)) (b (φ j))) atTop
          (𝓝 (exp (-Q)*Q^m/m.factorial)))) := by
  let δ := min e 1
  have hδ : 0 < δ := lt_min he one_pos
  have hbase : ∀ᶠ j in atTop, δ ≤ r j ∧ δ ≤ b j
```

**`UnivariateML.D8BNBinomEscape.all_free_criterion`**

**bnbinom, all free, criterion.** There is no finite all-zero fit. With positive counts, a canonical stationary height meeting the active optimized face, including equality, is equivalent to attainment. [D8BNBinomEscape.lean:847](../../lean/UnivariateML/Family/D8BNBinomEscape.lean#L847)

```lean
theorem all_free_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let C := {q ∈ D | q.1 ≤ q.2.2}
    let L := fun q : ℝ × ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 q.2.1 q.2.2
    let B := exp (sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain))
    ((∀ i, x i = 0) → IsLUB (L '' D) 1 ∧ ∀ z ∈ D, L z < 1) ∧
    ((∃ i, 0 < x i) → ((∃ z ∈ D, IsMaxOn L D z) ↔
      ∃ q ∈ C, B ≤ L q ∧
        deriv (fun t ↦ L (t,q.2.1,q.2.2)) q.1 = 0 ∧
        deriv (fun t ↦ L (q.1,t,q.2.2)) q.2.1 = 0 ∧
        deriv (fun t ↦ L (q.1,q.2.1,t)) q.2.2 = 0))
```

**`UnivariateML.D8BNBinomEscape.all_free_failure`**

**bnbinom, all free, failure.** Winning escapes approach the zero atom on all-zero data. On positive data, winning escaping subsequences have the fitted NB or Poisson law selected by dispersion. [D8BNBinomEscape.lean:1115](../../lean/UnivariateML/Family/D8BNBinomEscape.lean#L1115)

```lean
theorem all_free_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 q.2.1 q.2.2
    let G := (fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain
    let μ := NegBinomial.mean x
    let V := NegBinomial.variance x
    ((∀ i, x i = 0) → IsLUB (L '' D) 1 ∧ (∀ z ∈ D, L z < 1) ∧
      ∀ r a b : ℕ → ℝ, (∀ j, (r j,a j,b j) ∈ D) →
        Tendsto (fun j ↦ L (r j,a j,b j)) atTop (𝓝 1) →
        ∀ k, Tendsto (fun j ↦ gammaMass k (r j) (a j) (b j)) atTop
          (𝓝 (if k = 0 then 1 else 0))) ∧
    ((∃ i, 0 < x i) → ∀ r a b : ℕ → ℝ, (∀ j, (r j,a j,b j) ∈ D) →
      (∀ δ M : ℝ, 0 < δ → ∀ᶠ j in atTop,
        ¬ (r j ∈ Icc δ M ∧ a j ∈ Icc δ M ∧ b j ∈ Icc δ M)) →
      ∀ H : ℝ, (∀ z ∈ D, L z ≤ H) →
      Tendsto (fun j ↦ L (r j,a j,b j)) atTop (𝓝 H) →
      H = exp (sSup G) ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((V ≤ μ ∧ ∀ k, Tendsto (fun j ↦ gammaMass k (r (φ j)) (a (φ j)) (b (φ j))) atTop
          (𝓝 (exp (-μ)*μ^k/k.factorial))) ∨
          (μ < V ∧ ∃ q ∈ NegBinomial.domain, IsMaxOn
            (fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) NegBinomial.domain q ∧
            ∀ k, Tendsto (fun j ↦ gammaMass k (r (φ j)) (a (φ j)) (b (φ j))) atTop
              (𝓝 (faceMass k q.1 q.2)))))
```

### D8BNBinomHeld

**`UnivariateML.D8BNBinomHeld.held_shape_strict_witness`**

**bnbinom, beta and size, uniqueness.** A strict witness above the held-shape NB face puts all global maximizers in a compact box in either symmetric labeling. [D8BNBinomHeld.lean:29](../../lean/UnivariateML/Family/D8BNBinomHeld.lean#L29)

```lean
theorem held_shape_strict_witness {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 q.2 b
    let R := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) b q.2 q.1
    let F := ∏ i, faceMass (x i) b (NegBinomial.prob x b)
    ∀ w ∈ D, F < L w →
      ∃ δ > 0, ∃ M : ℝ,
      let C := Icc δ M ×ˢ Icc δ M
      (∃ q ∈ C, IsMaxOn L D q ∧ IsMaxOn R D q) ∧
      ∀ q ∈ D, (IsMaxOn L D q ↔ q ∈ C ∧ IsMaxOn L C q) ∧
        (IsMaxOn R D q ↔ q ∈ C ∧ IsMaxOn R C q)
```

### D8BNBinomMixture

**`UnivariateML.D8BNBinomMixture.poisson_mixture_mass`**

**bnbinom, all free, uniqueness.** Each beta-negative-binomial cell is exactly a gamma–beta Poisson mixture. [D8BNBinomMixture.lean:214](../../lean/UnivariateML/Family/D8BNBinomMixture.lean#L214)

```lean
theorem poisson_mixture_mass {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) (k : ℕ) :
    (∫ z : ℝ × ℝ, exp (-(((1-z.1)/z.1)*z.2))*(((1-z.1)/z.1)*z.2)^k/k.factorial
      ∂(betaMeasure a b).prod (gammaMeasure r 1)) =
      Base8bBNBinom.gammaMass k r a b
```

**`UnivariateML.D8BNBinomMixture.poisson_support_excludes`**

**bnbinom, all free, uniqueness.** The supporting inequality implies strict loss of every finite parameter triple and identifies the supremum. [D8BNBinomMixture.lean:242](../../lean/UnivariateML/Family/D8BNBinomMixture.lean#L242)

```lean
theorem poisson_support_excludes {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) {μ : ℝ}
    (hμ : 0 < μ)
    (hs : ∀ t ≥ 0, (∑ i, exp (μ-t)*(t/μ)^(x i))/n ≤ 1) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0 ×ˢ Ioi 0
    let L := fun z : ℝ × ℝ × ℝ ↦ ∏ i, Base8bBNBinom.gammaMass (x i) z.1 z.2.1 z.2.2
    let Q := ∏ i, exp (-μ)*μ^(x i)/(x i).factorial
    IsLUB (L '' D) Q ∧ ∀ z ∈ D, L z < Q
```

**`UnivariateML.D8BNBinomMixture.all_free_poisson_support_and_orbits`**

**bnbinom, all free, uniqueness.** Joins exclusion by Poisson support, automatic support for adjacent counts, and the one- or two-label rule for winning orbits. [D8BNBinomMixture.lean:385](../../lean/UnivariateML/Family/D8BNBinomMixture.lean#L385)

```lean
theorem all_free_poisson_support_and_orbits {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let μ := NegBinomial.mean x
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let C : Set (ℝ × ℝ × ℝ) := {q ∈ D | q.1 ≤ q.2.2}
    let L := fun q : ℝ × ℝ × ℝ ↦ ∏ i, Base8bBNBinom.gammaMass (x i) q.1 q.2.1 q.2.2
    let Q := ∏ i, exp (-μ)*μ^(x i)/(x i).factorial
    let swap := fun q : ℝ × ℝ × ℝ ↦ (q.2.2,q.2.1,q.1)
    (0 < μ → ((∀ t ≥ 0, (∑ i, exp (μ-t)*(t/μ)^(x i))/n ≤ 1) ∨
        (∃ j : ℕ, ∀ i, x i = j ∨ x i = j+1)) →
      IsLUB (L '' D) Q ∧ ∀ z ∈ D, L z < Q) ∧
    (∀ q ∈ D, IsMaxOn L D q ↔
      ∃ c ∈ C, IsMaxOn L C c ∧ (q = c ∨ q = swap c)) ∧
    (∀ c ∈ C, swap c = c ↔ c.1 = c.2.2)
```

**`UnivariateML.D8BNBinomMixture.count_mass_normalized`**

**bnbinom, all free, failure.** The complete beta-negative-binomial mass sums to one using the Poisson mixture. [D8BNBinomMixture.lean:427](../../lean/UnivariateML/Family/D8BNBinomMixture.lean#L427)

```lean
theorem count_mass_normalized {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    HasSum (fun k ↦ Base8bBNBinom.gammaMass k r a b) 1 := by
  let M := (betaMeasure a b).prod (gammaMeasure r 1)
  letI := isProbabilityMeasureBeta ha hb
  letI := isProbabilityMeasure_gammaMeasure hr (zero_lt_one : (0 : ℝ) < 1)
  letI : IsProbabilityMeasure M := inferInstanceAs (IsProbabilityMeasure
    ((betaMeasure a b).prod (gammaMeasure r 1)))
  let F (n : ℕ) (z : ℝ × ℝ) := ∑ k ∈ Finset.range n, pois k (rate z)
  have hrate : ∀ᵐ z ∂M, 0 ≤ rate z :=
    (pair_ae (a := a) (b := b) hr).mono fun z hz ↦
      (mul_pos (div_pos (sub_pos.mpr hz.1.2) hz.1.1) hz.2).le
  have hmeas (k : ℕ) : Measurable (fun z ↦ pois k (rate z)) :=
    (pois_measurable k).comp rate_measurable
  have hI (k : ℕ) : Integrable (fun z ↦ pois k (rate z)) M
```

### D8DGamma

**`UnivariateML.D8DGamma.positive_cell_variance`**

**dgamma, all free, uniqueness.** For a positive count cell, the conditional variance of the trace observable is bounded by the squared range bound divided by four. [D8DGamma.lean:29](../../lean/UnivariateML/Family/D8DGamma.lean#L29)

```lean
theorem positive_cell_variance {Ω : Type*} [MeasurableSpace Ω] (P : Measure Ω)
    [IsProbabilityMeasure P] (Y : Ω → ℝ) (hY : AEMeasurable Y P)
    {k u m : ℝ} (hk : 0 < k) (hu : 0 < u) (hm : m ∈ Icc u (u+1))
    (hCell : ∀ᵐ z ∂P, Y z ∈ Icc k (k+1)) :
    let B := max |1/k-1/(u+1)| |1/(k+1)-1/u|
    variance (fun z ↦ log (Y z)-Y z/m) P ≤ (B/2)^2
```

**`UnivariateML.D8DGamma.separated_cells_deviance`**

**dgamma, all free, uniqueness.** Two separated positive latent values with positive weights force a positive deviance gap uniformly in the reference mean. [D8DGamma.lean:106](../../lean/UnivariateML/Family/D8DGamma.lean#L106)

```lean
theorem separated_cells_deviance {b h w v : ℝ} (hb : 0 < b) (hbh : b < h)
    (hw : 0 < w) (hv : 0 < v) :
    let M := (w*b+v*h)/(w+v)
    let D := fun t : ℝ ↦ t-1-log t
    let C := w*D (b/M)+v*D (h/M)
    0 < C ∧ ∀ m > 0, ∀ x ∈ Ioc (0 : ℝ) b, ∀ y ≥ h,
      C ≤ w*D (x/m)+v*D (y/m)
```

### D8ExpInteger

**`UnivariateML.D8ExpInteger.exp_int_transcendental`**

The real exponential of every nonzero integer is transcendental over the rationals. [D8ExpInteger.lean:121](../../lean/UnivariateML/Generic/D8ExpInteger.lean#L121)

```lean
theorem exp_int_transcendental (z : ℤ) (hz : z ≠ 0) :
    Transcendental ℚ (Real.exp (z : ℝ))
```

**`UnivariateML.D8ExpInteger.rat_mul_exp_int_transcendental`**

Multiplying an integer exponential by a nonzero rational preserves transcendence. [D8ExpInteger.lean:138](../../lean/UnivariateML/Generic/D8ExpInteger.lean#L138)

```lean
theorem rat_mul_exp_int_transcendental (q : ℚ) (hq : q ≠ 0) (z : ℤ) (hz : z ≠ 0) :
    Transcendental ℚ ((q : ℝ) * Real.exp (z : ℝ))
```

**`UnivariateML.D8ExpInteger.fitted_poisson_height_transcendental`**

For every positive-total sample the fitted Poisson likelihood is transcendental. [D8ExpInteger.lean:150](../../lean/UnivariateML/Generic/D8ExpInteger.lean#L150)

```lean
theorem fitted_poisson_height_transcendental {n : ℕ} (hn : 0 < n)
    (x : Fin n → ℕ) (hx : 0 < ∑ i, x i) :
    let r : ℝ := (∑ i, x i : ℕ) / (n : ℝ)
    Transcendental ℚ (∏ i, Real.exp (-r) * r^(x i)/(x i).factorial) := by
  let S : ℕ := ∑ i, x i
  let t : ℚ := (S : ℚ) / (n : ℚ)
  let q : ℚ := ∏ i, t^(x i) / (x i).factorial
  have ht : 0 < t := div_pos (Nat.cast_pos.mpr hx) (Nat.cast_pos.mpr hn)
  have hq : q ≠ 0 := (Finset.prod_pos fun i _ ↦ div_pos (pow_pos ht _)
    (Nat.cast_pos.mpr (Nat.factorial_pos _))).ne'
  have hS : (-(S : ℤ)) ≠ 0 := neg_ne_zero.mpr (by exact_mod_cast hx.ne')
  change Transcendental ℚ (∏ i, Real.exp (-((S : ℝ)/(n : ℝ))) *
    ((S : ℝ)/(n : ℝ))^(x i)/(x i).factorial)
  have hs : (∑ _i : Fin n, -(S : ℝ)/(n : ℝ)) = -(S : ℝ)
```

### D8PoissonSupport

**`UnivariateML.D8PoissonSupport.finite_critical_comparison`**

A Poisson support inequality for a polynomial tilt reduces to the endpoint and the finitely many nonnegative roots of the derivative polynomial. [D8PoissonSupport.lean:28](../../lean/UnivariateML/Generic/D8PoissonSupport.lean#L28)

```lean
theorem finite_critical_comparison (P : ℝ[X]) (hP : P ≠ 0) (μ : ℝ) :
    let F := fun t : ℝ ↦ exp (μ-t)*P.eval t
    let C := insert 0 {t ∈ Ioi (0 : ℝ) | (P.derivative-P).IsRoot t}
    C.Finite ∧ ((∀ t ≥ 0, F t ≤ 1) ↔ ∀ t ∈ C, F t ≤ 1)
```

### D8SecondOrder

**`UnivariateML.D8SecondOrder.beta_binomial_first_order`**

The beta-binomial first-order coefficient is a negative multiple of the squared deviation from the Poisson rate. [D8SecondOrder.lean:23](../../lean/UnivariateML/Generic/D8SecondOrder.lean#L23)

```lean
theorem beta_binomial_first_order {a m c : ℝ} (ha : 0 < a) (hc : 0 < c) :
    let f₂ := m^2*(1+1/a);
    -a*(a+1)/2*(1/c-1/(c+1))-f₂/2+((a+1)*m+f₂/2)/(c+1) =
      -(a+1)*(a-c*m)^2/(2*a*c*(c+1))
```

**`UnivariateML.D8SecondOrder.equidispersion_quadratic`**

Under the moment relations of equidispersion, simplifies the proposed raw quadratic coefficients and the beta-negative-binomial nuisance-profile correction. [D8SecondOrder.lean:33](../../lean/UnivariateML/Generic/D8SecondOrder.lean#L33)

```lean
theorem equidispersion_quadratic {a m : ℝ} (ha : 0 < a) (hm : 0 < m) (f₃ : ℝ) :
    let f₂ := m^2*(1+1/a)
    let c := a/m
    let p := m/(a+m)
    let B := -(2*a^3*f₃-2*a^3*m^3+3*a^3*m^2+4*a^2*m*f₃-4*a^2*m^4+
      3*a^2*m^2-9*a*m^4+2*a*m^3-5*m^4)/(12*a*(a+m)^2)
    let A₁' := a*(a+1)/2*(1/c^2-1/(c+1)^2)-((a+1)*m+f₂/2)/(c+1)^2
    let A₂ := -a*(a+1)*(2*a+1)/12*(1/c^2-1/(c+1)^2)-(2*f₃+3*f₂)/12+
      ((a+1)^2*m+(a+1)*f₂+(2*f₃+3*f₂)/6)/(2*(c+1)^2)
    let C₁ := a*(a-1)/2*(1/(1-p)-1)+f₂/(2*p)-(a*m+f₂/2)
    let C₁' := a*(a-1)/(2*(1-p)^2)-f₂/(2*p^2)
    let C₂ := -a*(a-1)*(2*a-1)/12*(1/(1-p)^2-1)-
      (2*f₃+3*f₂)/(12*p^2)+(a^2*m+a*f₂+(2*f₃+3*f₂)/6)/2
    let I := a/(1-p)^2 + m/p^2
    A₁' = 0 ∧ A₂ = B ∧ C₁ = 0 ∧ C₁' = -(a+m)^2/a ∧
      C₂+C₁'^2/(2*I) = (a+m)^2*B/m^2
```

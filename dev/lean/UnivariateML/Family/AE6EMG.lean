module

public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Family.AE4EMG
public import UnivariateML.Family.LocScaleEMG
public import UnivariateML.Family.JoinsEMG
public import UnivariateML.Family.RBEMG

set_option linter.style.header false

/-! Fixed-count finite maximum comparisons for the exponentially modified Gaussian.

## Deviations

These joins retain finite equality with an excluded face. They leave
off-null face separation and the complete finite stationary inventories open.
The held-location statements do not prove the pointwise positive constant
singleton or nonpositive-residual singleton, respectively.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology
open UnivariateML.AE5Lomax (expanded)
open UnivariateML.SkewLSEMG (density)
open UnivariateML.SkewLSGaussian (Φ cdf_pos)

namespace UnivariateML.AE6EMG

noncomputable section

variable {n k : ℕ}

private def sample (w : Fin n → ℕ) (v : Fin k → ℕ) (y : Fin k → ℝ) (x : Fin n → ℝ) :=
  expanded (Fin.append v w) (Fin.append y x)

private theorem sample_card_pos {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) : 0 < Fintype.card (Σ i, Fin (Fin.append v w i)) := by
  let i : Fin n := ⟨0, hn⟩
  exact Fintype.card_pos_iff.mpr
    ⟨⟨Fin.natAdd k i, ⟨0, by simpa using hw i⟩⟩⟩

private theorem density_pos {r : ℝ} (hr : 0 < r) (m s t : ℝ) : 0 < density r m s t :=
  mul_pos (mul_pos hr (exp_pos _)) (cdf_pos _)

private theorem log_eq (w : Fin n → ℕ) (v : Fin k → ℕ) (y : Fin k → ℝ) (x : Fin n → ℝ)
    {r : ℝ} (hr : 0 < r) (m s : ℝ) :
    AE4EMG.logLik w v y m s r x = ∑ i, log (density r m s (sample w v y x i)) := by
  rw [sample, AE6Counts.sum_expanded _ _ (fun t ↦ log (density r m s t)), Fin.sum_univ_add]
  have h (t : ℝ) : log (density r m s t) =
      log r + (r * s)^2 / 2 - r * (t - m) + log (Φ ((t - m) / s - r * s)) := by
    unfold density
    rw [log_mul (mul_ne_zero hr.ne' (exp_pos _).ne') (cdf_pos _).ne',
      log_mul hr.ne' (exp_pos _).ne', log_exp]
    ring
  simp [AE4EMG.logLik, AE1EMG.logLik, h]

private theorem product_eq_exp (w : Fin n → ℕ) (v : Fin k → ℕ) (y : Fin k → ℝ)
    (x : Fin n → ℝ) {r : ℝ} (hr : 0 < r) (m s : ℝ) :
    (∏ i, density r m s (sample w v y x i)) = exp (AE4EMG.logLik w v y m s r x) := by
  rw [log_eq w v y x hr, ← Real.log_prod (fun _ _ ↦ (density_pos hr _ _ _).ne')]
  exact (exp_log (Finset.prod_pos (fun _ _ ↦ density_pos hr _ _ _))).symm

private theorem unique_product {P Q : Type*} {D : Set P} {S : Set Q}
    {L : P → ℝ} {K : Q → ℝ} (e : P ≃ Q)
    (hD : ∀ p, p ∈ D ↔ e p ∈ S)
    (he : ∀ p ∈ D, K (e p) = exp (L p))
    (hu : ∀ p ∈ D, ∀ q ∈ D, IsMaxOn L D p → IsMaxOn L D q → p = q) :
    (∃! p, p ∈ S ∧ IsMaxOn K S p) ↔ ∃ p ∈ S, IsMaxOn K S p := by
  apply AE6Counts.existsUnique_iff_exists
  have transfer (p : Q) (hp : p ∈ S) (hm : IsMaxOn K S p) :
      IsMaxOn L D (e.symm p) := by
    have hp' := (hD (e.symm p)).mpr (by simpa only [Equiv.apply_symm_apply] using hp)
    intro q hq
    apply exp_le_exp.mp
    have h := isMaxOn_iff.mp hm (e q) ((hD q).mp hq)
    rw [he q hq, ← Equiv.apply_symm_apply e p, he (e.symm p) hp'] at h
    exact h
  rintro p q ⟨hp, hmp⟩ ⟨hq, hmq⟩
  apply e.symm.injective
  exact hu _ ((hD _).mpr (by simpa only [Equiv.apply_symm_apply] using hp))
    _ ((hD _).mpr (by simpa only [Equiv.apply_symm_apply] using hq))
    (transfer p hp hmp) (transfer q hq hmq)


private theorem conditional_location {n : ℕ} (hn : 0 < n) (z : Fin n → ℝ)
    {r s : ℝ} (hr : 0 < r) (hs : 0 < s) :
    ∃! m, IsMaxOn (fun m ↦ ∏ i, density r m s (z i)) univ m := by
  have h (m : ℝ) :
      (∏ i, density r m s (z i)) = exp (SkewLSEMG.locationLogLik z r s m) := by
    unfold SkewLSEMG.locationLogLik
    rw [← log_prod (fun _ _ ↦ (density_pos hr _ _ _).ne')]
    exact (exp_log (Finset.prod_pos (fun _ _ ↦ density_pos hr _ _ _))).symm
  apply (existsUnique_congr ?_).mp (SkewLSEMG.held_rate_scale hn z hr hs)
  intro m
  simp only [isMaxOn_iff, h, exp_le_exp]

/-- With Gaussian scale held, the optimized normal at the sample mean
is the escape benchmark. There is a singleton almost everywhere on the
five-free-level chart whenever the finite comparison succeeds. -/
theorem held_sigma (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) {s : ℝ} (hs : 0 < s) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ i, density p.2 p.1 s (z i)
      let B := SkewLSEMG.normalTrace z (Normal.mean z) s
      ((∃ p ∈ S, IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p) ∧
      ((¬∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
      (∀ r > 0, ∃! m, IsMaxOn (fun m ↦ L (m,r)) univ m)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ i, density p.2 p.1 s (z i)
      let B := SkewLSEMG.normalTrace z (Normal.mean z) s
      (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p) := by
  have hN := sample_card_pos hw hn v
  constructor
  · intro x z S L B
    exact ⟨LocScaleEMG.held_scale_mean_criterion hN z hs,
      LocScaleEMG.held_scale_nonattainment hN z hs, fun _ hr ↦ conditional_location hN z hr hs⟩
  intro hfive
  filter_upwards [AE4EMG.held_sigma_ae_unique w hw v y s hfive] with x hu z S L B
  refine (unique_product (finTwoArrowEquiv ℝ) ?_ ?_ hu).trans
    (LocScaleEMG.held_scale_mean_criterion hN z hs)
  · intro p
    change (0 < s ∧ 0 < p 1) ↔ (p 0 ∈ univ ∧ p 1 ∈ Ioi (0 : ℝ))
    simp [hs]
  · intro p hp
    exact product_eq_exp w v y x hp.2 (p 0) s

/-- With rate held, finite attainment is equivalent to reaching the
moving exponential height. The equivalent escape criterion holds
pointwise and singleton attainment holds almost everywhere at five levels. -/
theorem held_lambda (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (v : Fin k → ℕ) (y : Fin k → ℝ) {r : ℝ} (hr : 0 < r) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, density r p.1 p.2 (z j)
      ∀ i, (∀ j, z i ≤ z j) →
        let B := ∏ j, r * exp (-r * (z j - z i))
        ((∃ p ∈ S, IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p) ∧
        ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
        (∀ s > 0, ∃! m, IsMaxOn (fun m ↦ L (m,s)) univ m)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, density r p.1 p.2 (z j)
      ∀ i, (∀ j, z i ≤ z j) →
        ((∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ ∃ p ∈ S, (∏ j, r * exp (-r * (z j - z i))) ≤ L p)) := by
  have criterion (x : Fin n → ℝ) :=
    fun (i : Fin (Fintype.card (Σ i, Fin (Fin.append v w i))))
      (hi : ∀ j, sample w v y x i ≤ sample w v y x j) ↦
        SkewLSEMG.held_rate_criterion (sample w v y x) hi hr
  have hcrit (x : Fin n → ℝ) (i : Fin (Fintype.card (Σ i, Fin (Fin.append v w i))))
      (hi : ∀ j, sample w v y x i ≤ sample w v y x j) :
      let z := sample w v y x
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, density r p.1 p.2 (z j)
      (∃ p ∈ S, IsMaxOn L S p) ↔ ∃ p ∈ S, (∏ j, r * exp (-r * (z j - z i))) ≤ L p := by
    intro z S L
    refine (criterion x i hi).trans ⟨?_, ?_⟩
    · rintro ⟨m, s, hs, h⟩
      exact ⟨(m, s), ⟨mem_univ _, hs⟩, h⟩
    · rintro ⟨p, hp, h⟩
      exact ⟨p.1, p.2, hp.2, h⟩
  constructor
  · intro x z S L i hi B
    have hn := i.isLt.pos
    exact ⟨hcrit x i hi, LocScaleEMG.held_rate_nonattainment z hi hr,
      fun _ hs ↦ conditional_location hn z hr hs⟩
  intro hfive
  filter_upwards [AE4EMG.held_lambda_ae_unique w hw v y r hfive] with x hu z S L i hi
  refine (unique_product (finTwoArrowEquiv ℝ) ?_ ?_ hu).trans (hcrit x i hi)
  · intro p
    change (0 < p 1 ∧ 0 < r) ↔ (p 0 ∈ univ ∧ p 1 ∈ Ioi (0 : ℝ))
    simp [hr]
  · intro p _
    exact product_eq_exp w v y x hr (p 0) (p 1)

/-- At fixed location, the allowed normal and exponential heights are
evaluated on the expanded sample, so pinned endpoints get their full
multiplicity in the traces. -/
theorem held_mu (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) (m : ℝ) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 m p.2 (z j)
      let N := SkewLSEMG.normalTrace z m (Normal.sd z m)
      let E := if ∀ j, m ≤ z j then
        SkewLSEMG.exponentialTrace z (Exponential.rate (fun j ↦ z j - m)) m else 0
      ((∃ p ∈ S, IsMaxOn L S p) ↔ (∃ j, z j ≠ m) ∧ ∃ p ∈ S, max N E ≤ L p) ∧
      ((∀ j, z j = m) → ¬ BddAbove (L '' S)) ∧
      ((∃ j, z j ≠ m) →
        ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔
          (∀ p ∈ S, L p < max N E) ∧ IsLUB (L '' S) (max N E))) ∧
      ((∀ j, z j ≤ m) → ¬ ∃ p ∈ S, IsMaxOn L S p)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 m p.2 (z j)
      let N := SkewLSEMG.normalTrace z m (Normal.sd z m)
      let E := if ∀ j, m ≤ z j then
        SkewLSEMG.exponentialTrace z (Exponential.rate (fun j ↦ z j - m)) m else 0
      (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ (∃ j, z j ≠ m) ∧ ∃ p ∈ S, max N E ≤ L p) := by
  have hN := sample_card_pos hw hn v
  constructor
  · intro x z S L N E
    exact ⟨LocScaleEMG.held_location_rms_criterion hN z m,
      LocScaleEMG.held_location_zero_residual_collapse hN z (μ := m),
      LocScaleEMG.held_location_face_supremum hN z m,
      SkewLSEMG.held_location_above_no_fit hN z m⟩
  intro hfive
  filter_upwards [AE4EMG.held_mu_ae_unique w hw v y m hfive] with x hu z S L N E
  let e := (finTwoArrowEquiv ℝ).trans (Equiv.prodComm ℝ ℝ)
  refine (unique_product e ?_ ?_ hu).trans (LocScaleEMG.held_location_rms_criterion hN z m)
  · intro p
    exact and_comm
  · intro p hp
    exact product_eq_exp w v y x hp.2 m (p 0)

/-- At fixed rate and location the endpoint trace is exact, including the
half-density penalty for observations exactly at the held location. -/
theorem held_lambda_mu (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) {r : ℝ} (hr : 0 < r) (m : ℝ) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set ℝ := Ioi 0
      let L := fun s : ℝ ↦ ∏ j, density r m s (z j)
      let B := SkewLSEMG.exponentialTrace z r m
      ((∃ p ∈ S, IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p) ∧
      ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
      ((∃ j, z j < m) → ∃ p ∈ S, IsMaxOn L S p) ∧
      ((∀ j, m < z j) → ∃ p ∈ S, IsMaxOn L S p) ∧
      ((∀ j, z j = m) → ∀ p ∈ S, L p < (r/2) ^ Fintype.card (Σ i, Fin (Fin.append v w i)))) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set ℝ := Ioi 0
      let L := fun s : ℝ ↦ ∏ j, density r m s (z j)
      (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔
        ∃ p ∈ S, SkewLSEMG.exponentialTrace z r m ≤ L p) := by
  have hN := sample_card_pos hw hn v
  constructor
  · intro x z S L B
    refine ⟨SkewLSEMG.held_rate_location_criterion hN z hr,
      LocScaleEMG.held_rate_location_nonattainment hN z hr, ?_,
      SkewLSEMG.held_rate_location_below_attainment hN z hr, ?_⟩
    · rintro ⟨j,hj⟩
      exact SkewLSEMG.held_rate_location_above_observation z hr hj
    · intro he p hp
      let : Nonempty (Fin (Fintype.card (Σ i, Fin (Fin.append v w i)))) := ⟨⟨0,hN⟩⟩
      change (∏ j, density r m p (z j)) < _
      have hlt (j : Fin (Fintype.card (Σ i, Fin (Fin.append v w i)))) :
          density r m p (z j) < r/2 := by
        rw [he j]
        exact (SkewLSEMG.held_location_rate_at_sample hr m).2 p hp
      simpa only [Finset.prod_const, Finset.card_univ, Fintype.card_fin] using
        Finset.prod_lt_prod_of_nonempty₀ (fun j _ ↦ density_pos hr m p (z j))
          (fun j _ ↦ hlt j) Finset.univ_nonempty
  intro hthree
  filter_upwards [AE4EMG.held_lambda_mu_ae_unique w hw v y r m hthree] with x hu z S L
  let e : (Fin 1 → ℝ) ≃ ℝ :=
    ⟨fun p ↦ p 0, fun s _ ↦ s, by intro p; funext i; fin_cases i; rfl, fun _ ↦ rfl⟩
  refine (unique_product e ?_ ?_ hu).trans (SkewLSEMG.held_rate_location_criterion hN z hr)
  · intro p
    exact ⟨And.left, fun h ↦ ⟨h, hr⟩⟩
  · intro p _
    exact product_eq_exp w v y x hr m (p 0)

private def allDomain : Set (ℝ × ℝ × ℝ) := Ioo 0 1 ×ˢ LocationScale.domain

private def encode (p : ℝ × ℝ × ℝ) : Fin 3 → ℝ :=
  ![p.2.1, p.2.2, ((1 - p.1) / p.1) / p.2.2]

private def decode (p : Fin 3 → ℝ) : ℝ × ℝ × ℝ :=
  (1 / (1 + p 2 * p 1), p 0, p 1)

private theorem decode_mem {p : Fin 3 → ℝ}
    (hp : p ∈ AE4EMG.domain (fun q : Fin 3 → ℝ ↦ q 1) (fun q ↦ q 2)) :
    decode p ∈ allDomain := by
  have ht : 0 < p 2 * p 1 := mul_pos hp.2 hp.1
  exact ⟨⟨by dsimp [decode]; positivity, by
      change 1 / (1 + p 2 * p 1) < 1
      exact (div_lt_one (by positivity)).mpr (by linarith)⟩, mem_univ _, hp.1⟩

private theorem encode_mem {p : ℝ × ℝ × ℝ} (hp : p ∈ allDomain) :
    encode p ∈ AE4EMG.domain (fun q : Fin 3 → ℝ ↦ q 1) (fun q ↦ q 2) := by
  exact ⟨hp.2.2, div_pos (div_pos (sub_pos.mpr hp.1.2) hp.1.1) hp.2.2⟩

private theorem encode_decode (p : Fin 3 → ℝ) (hs : 0 < p 1) (hr : 0 < p 2) :
    encode (decode p) = p := by
  have ht : 0 < 1 + p 2 * p 1 := by positivity
  funext i
  fin_cases i
  · rfl
  · rfl
  · change (1 - 1 / (1 + p 2 * p 1)) / (1 / (1 + p 2 * p 1)) / p 1 = p 2
    field_simp
    ring

private theorem decode_encode (p : ℝ × ℝ × ℝ) (hp : p ∈ allDomain) :
    decode (encode p) = p := by
  refine Prod.ext ?_ rfl
  have ht : 0 < p.1 := hp.1.1
  have hs : 0 < p.2.2 := hp.2.2
  have hts : 0 < (1 - p.1) / p.1 := div_pos (sub_pos.mpr hp.1.2) ht
  change 1 / (1 + ((1 - p.1) / p.1) / p.2.2 * p.2.2) = p.1
  rw [div_mul_cancel₀ _ hs.ne']
  have hd : 0 < 1 + (1 - p.1) / p.1 := by positivity
  apply (div_eq_iff hd.ne').mpr
  field_simp
  ring

/-- The finite EMG fit is characterized by a stationary compactified
shape value reaching both escape heights, with equality included. -/
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (v : Fin k → ℕ) (y : Fin k → ℝ) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S := Ioo (0 : ℝ) 1 ×ˢ LocationScale.domain
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSEMG.shapeLogLik z ((1 - p.1) / p.1) p.2
      ∀ i, (∀ j, z i ≤ z j) →
        let F := FinishEMG.compactProfile z i
        let B := max (F 0) (F 1)
        ((∃ p ∈ S, IsMaxOn L S p) ↔ LocationScale.Nonconstant z ∧
          ∃ t ∈ Ioo 0 1, HasDerivAt F 0 t ∧ B ≤ F t) ∧
        (¬ LocationScale.Nonconstant z → ¬ BddAbove (L '' S)) ∧
        (LocationScale.Nonconstant z →
          ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔
            ∀ t ∈ Ioo 0 1, HasDerivAt F 0 t → F t < B) ∧
          ((¬ ∃ p ∈ S, IsMaxOn L S p) → IsLUB (L '' S) B))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S := Ioo (0 : ℝ) 1 ×ˢ LocationScale.domain
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSEMG.shapeLogLik z ((1 - p.1) / p.1) p.2
      ∀ i, (∀ j, z i ≤ z j) →
        let F := FinishEMG.compactProfile z i
        (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ LocationScale.Nonconstant z ∧
          ∃ t ∈ Ioo 0 1, HasDerivAt F 0 t ∧ max (F 0) (F 1) ≤ F t) := by
  constructor
  · intro x z S L i hi F B
    exact ⟨JoinsEMG.all_free_criterion z i hi, JoinsEMG.all_free_failure z i hi⟩
  intro hseven
  filter_upwards [AE4EMG.all_free_ae_unique w hw v y hseven] with x hu z S L i hi F
  have hlog (p : ℝ × ℝ × ℝ) (hp : p ∈ S) :
      AE4EMG.logLik w v y (encode p 0) (encode p 1) (encode p 2) x = L p := by
    exact log_eq w v y x (encode_mem hp).2 p.2.1 p.2.2
  have htransfer (p : ℝ × ℝ × ℝ) (hp : p ∈ S) (hm : IsMaxOn L S p) :
      IsMaxOn (fun q : Fin 3 → ℝ ↦ AE4EMG.logLik w v y (q 0) (q 1) (q 2) x)
        (AE4EMG.domain (fun q : Fin 3 → ℝ ↦ q 1) (fun q ↦ q 2)) (encode p) := by
    intro q hq
    have h := isMaxOn_iff.mp hm (decode q) (decode_mem hq)
    rw [← hlog p hp, ← hlog (decode q) (decode_mem hq), encode_decode q hq.1 hq.2] at h
    exact h
  refine (AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦ ?_)).trans
    (JoinsEMG.all_free_criterion z i hi)
  have he := hu _ (encode_mem hp.1) _ (encode_mem hq.1)
    (htransfer p hp.1 hp.2) (htransfer q hq.1 hq.2)
  exact (decode_encode p hp.1).symm.trans ((congrArg decode he).trans (decode_encode q hq.1))

end

end UnivariateML.AE6EMG

end

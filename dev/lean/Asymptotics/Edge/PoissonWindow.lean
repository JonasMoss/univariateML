module

public import Asymptotics.Edge.Poisson
import all Asymptotics.Edge.Poisson
import Mathlib.Data.Fintype.Perm
import Mathlib.MeasureTheory.Integral.Indicator
import Mathlib.MeasureTheory.Function.Floor

set_option linter.style.header false

/-! # Poisson side of fixed edge windows

Marked counts of the canonical Poisson process on refinements of the integer
boxes, bounded window sums, capped inverse marks, fixed-window and threshold
crossing events, and the discrete-to-event transfer used by every sample-side
window limit in `Edge.General`.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint

/-- The iid sequence on an infinite product of a fixed real law. -/
private noncomputable def productSample (ν : Measure ℝ) [IsProbabilityMeasure ν] :
    IIDSample (Measure.infinitePi (fun _ : ℕ ↦ ν)) ν where
  obs i ω := ω i
  independent := by
    rw [iIndepFun_iff_map_fun_eq_infinitePi_map (by fun_prop)]
    change (Measure.infinitePi (fun _ : ℕ ↦ ν)).map id = _
    rw [Measure.map_id]
    simp_rw [Measure.infinitePi_map_eval]
  law i := (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ ν) i).hasLaw

open Classical in
private theorem mark_count_measurable {J : Type*} [Fintype J] (C : J → Set ℝ)
    (hC : ∀ j, MeasurableSet (C j)) (j : J) :
    Measurable (fun p : ℕ × (ℕ → ℝ) ↦ Fintype.card {i : Fin p.1 // p.2 i ∈ C j}) := by
  apply measurable_from_prod_countable_right
  intro n
  have he : (fun p : ℕ → ℝ ↦ Fintype.card {i : Fin n // p i ∈ C j}) =
      fun p ↦ ∑ i : Fin n, if p i ∈ C j then 1 else 0 := by
    funext p
    rw [Fintype.card_subtype, Finset.card_filter]
  rw [he]
  apply Finset.measurable_sum
  intro i _
  exact measurable_const.piecewise ((measurable_pi_apply (i:ℕ)) (hC j)) measurable_const

open Classical in
/-- Poisson splitting for a random number of iid real marks in an
arbitrary finite measurable partition. This gives actual joint masses
of the mark counts, not just their generating function. -/
theorem poisson_mark_counts {J : Type*} [Fintype J] (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (r : ℝ≥0) (C : J → Set ℝ) (hC : ∀ j, MeasurableSet (C j))
    (hd : Pairwise (fun j k ↦ Disjoint (C j) (C k)))
    (hc : ∀ x, ∃ j, x ∈ C j) (k : J → ℕ) :
    ((poissonMeasure r).prod (Measure.infinitePi (fun _ : ℕ ↦ ν))).real
      {p : ℕ × (ℕ → ℝ) | ∀ j, Fintype.card {i : Fin p.1 // p.2 i ∈ C j} = k j} =
      ∏ j, (poissonMeasure (r * (ν.real (C j)).toNNReal)).real {k j} := by
  classical
  let K := ∑ j, k j
  let Q := Measure.infinitePi (fun _ : ℕ ↦ ν)
  let E : Set (ℕ × (ℕ → ℝ)) := {p | ∀ j, Fintype.card {i : Fin p.1 // p.2 i ∈ C j} = k j}
  have hE : MeasurableSet E := by
    have he : E = ⋂ j : J, (fun p : ℕ × (ℕ → ℝ) ↦
      Fintype.card {i : Fin p.1 // p.2 i ∈ C j}) ⁻¹' {k j} := by ext p; simp [E]
    rw [he]
    exact MeasurableSet.iInter fun j ↦ mark_count_measurable C hC j (measurableSet_singleton _)
  have htotal (n : ℕ) (p : ℕ → ℝ) :
      ∑ j, Fintype.card {i : Fin n // p i ∈ C j} = n := by
    let f (i : Fin n) := (hc (p i)).choose
    have hf (i : Fin n) : p i ∈ C (f i) := (hc _).choose_spec
    have hcard (j : J) : Fintype.card {i : Fin n // p i ∈ C j} =
        Fintype.card {i // f i = j} := by
      apply Fintype.card_congr
      refine Equiv.subtypeEquiv (Equiv.refl (Fin n)) ?_
      intro i
      change p i ∈ C j ↔ f i = j
      constructor
      · intro h
        by_contra hne
        exact disjoint_left.mp (hd hne) (hf i) h
      · rintro rfl
        exact hf i
    simp_rw [hcard]
    simpa only [Fintype.card_sigma, Fintype.card_fin] using
      Fintype.card_congr (Equiv.sigmaFiberEquiv f)
  have hsup (n : ℕ) (hn : n ≠ K) : Prod.mk n ⁻¹' E = ∅ := by
    apply eq_empty_iff_forall_notMem.mpr
    intro p hp
    have h := htotal n p
    change ∀ j, Fintype.card {i : Fin n // p i ∈ C j} = k j at hp
    simp_rw [hp] at h
    exact hn h.symm
  have hsec : (fun n : ℕ ↦ Q (Prod.mk n ⁻¹' E)) =
      ({K}:Set ℕ).indicator (fun _ ↦ Q (Prod.mk K ⁻¹' E)) := by
    funext n
    by_cases hn : n = K
    · subst n
      simp
    · simp [hsup n hn,hn]
  change ((poissonMeasure r).prod Q).real E = _
  rw [measureReal_def, Measure.prod_apply hE, hsec, lintegral_indicator_const
    (measurableSet_singleton K), ENNReal.toReal_mul, ← measureReal_def, ← measureReal_def]
  have hcat := categorical_mass (productSample ν) C hC hd hc K k rfl
  change Q.real (Prod.mk K ⁻¹' E) = _ at hcat
  rw [hcat, poissonMeasure_real_singleton]
  simp only [poissonMeasure_real_singleton, NNReal.coe_mul,
    Real.toNNReal_of_nonneg (measureReal_nonneg : 0 ≤ ν.real _)]
  simp only [mul_div_assoc]
  change (K.factorial:ℝ) * (∏ j, ν.real (C j) ^ k j / (k j).factorial) *
    (Real.exp (-(r:ℝ)) * ((r:ℝ)^K / K.factorial)) =
      ∏ j, Real.exp (-((r:ℝ)*ν.real (C j))) * (((r:ℝ)*ν.real (C j))^k j / (k j).factorial)
  have hmass : ∑ j, ν.real (C j) = 1 := by
    have he : (⋃ j, C j) = univ := by ext x; simp [hc]
    rw [← measureReal_iUnion_fintype hd hC, he, probReal_univ]
  have hsum : ∑ j, (r:ℝ)*ν.real (C j) = r := by rw [← Finset.mul_sum, hmass, mul_one]
  simp_rw [mul_pow, mul_div_assoc]
  rw [Finset.prod_mul_distrib, ← Real.exp_sum, Finset.sum_neg_distrib, hsum,
    ← Finset.prod_pow_eq_pow_sum, Finset.prod_mul_distrib]
  field_simp

/-- The mark-to-location map within a box. -/
@[expose] noncomputable def boxLocation (α : ℝ) (j : ℕ) (t : ℝ) : ℝ :=
  ((j:ℝ)^α + (boxMass α j : ℝ)*Real.exp (-t))^α⁻¹

@[expose] noncomputable def boxLocationLaw (α : ℝ) (j : ℕ) : Measure ℝ :=
  (expMeasure 1).map (boxLocation α j)

theorem measurable_boxLocation (α : ℝ) (j : ℕ) : Measurable (boxLocation α j) := by
  unfold boxLocation
  fun_prop

theorem boxLocationLaw_probability (α : ℝ) (j : ℕ) :
    IsProbabilityMeasure (boxLocationLaw α j) := by
  have := isProbabilityMeasure_expMeasure (show (0:ℝ) < 1 by norm_num)
  unfold boxLocationLaw
  infer_instance

theorem boxLocation_law (α : ℝ) (j i : ℕ) :
    HasLaw (fun ω ↦ location α ω j i) (boxLocationLaw α j) (poissonLaw α) := by
  have hl : HasLaw (boxLocation α j) (boxLocationLaw α j) (expMeasure 1) :=
    ⟨(measurable_boxLocation α j).aemeasurable, rfl⟩
  exact hl.comp (poisson_mark_law α j i)

theorem boxLocationLaw_support {α : ℝ} (hα : 0 < α) (j : ℕ) :
    ∀ᵐ y ∂boxLocationLaw α j, (j:ℝ) < y ∧ y < (j:ℝ)+1 := by
  rw [← (boxLocation_law α j 0).ae_iff (by fun_prop)]
  filter_upwards [poisson_location_support hα] with ω hω
  exact hω j 0

/-- The scaled real density gives exact mass for every positive window
including the left endpoint zero. -/
theorem scaledDistance_window_mass {α R a b : ℝ} (hα : 1 < α)
    (hR : 0 < R) (ha : 0 ≤ a) (hab : a ≤ b) (hb : b ≤ R) :
    (scaledDistanceLaw α R).real (Ioc a b) = (b^α-a^α)/R^α := by
  have hRp : 0 < R^α := Real.rpow_pos_of_pos hR α
  rw [scaledDistanceLaw_density hα hR, measureReal_def, withDensity_apply _ measurableSet_Ioc,
    Measure.restrict_restrict measurableSet_Ioc, inter_eq_left.mpr (Ioc_subset_Ioc_left ha |>.trans
      (Ioc_subset_Ioc_right hb))]
  have hi : IntegrableOn (fun y : ℝ ↦ α*y^(α-1)/R^α) (Ioc a b) := by
    have hcont : Continuous (fun y : ℝ ↦ α*y^(α-1)/R^α) :=
      (continuous_const.mul (continuous_id.rpow_const fun _ ↦ Or.inr (by linarith))).div_const _
    exact (hcont.intervalIntegrable a b).1
  have hnon : ∀ᵐ y ∂volume.restrict (Ioc a b), 0 ≤ α*y^(α-1)/R^α := by
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with y hy
    exact div_nonneg (mul_nonneg (by linarith) (Real.rpow_nonneg (ha.trans hy.1.le) _)) hRp.le
  rw [← ofReal_integral_eq_lintegral_ofReal hi hnon,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hnon), ← intervalIntegral.integral_of_le hab,
    intervalIntegral.integral_div, intervalIntegral.integral_const_mul,
    integral_rpow (Or.inl (by linarith)), sub_add_cancel]
  field_simp

private theorem boxLocation_injective {α : ℝ} (hα : 0 < α) (j : ℕ) :
    Function.Injective (boxLocation α j) := by
  intro t u he
  unfold boxLocation at he
  have ht : 0 ≤ (j:ℝ)^α + (boxMass α j : ℝ)*Real.exp (-t) := by positivity
  have hu : 0 ≤ (j:ℝ)^α + (boxMass α j : ℝ)*Real.exp (-u) := by positivity
  have h := congrArg (fun x : ℝ ↦ x^α) he
  rw [Real.rpow_inv_rpow ht hα.ne', Real.rpow_inv_rpow hu hα.ne'] at h
  have hm := NNReal.coe_pos.mpr (boxMass_pos hα j)
  exact neg_injective (Real.exp_injective (mul_left_cancel₀ hm.ne' (add_left_cancel h)))

theorem boxLocationLaw_atomless {α : ℝ} (hα : 0 < α) (j : ℕ) :
    NullSingletonClass (boxLocationLaw α j) := by
  have : NullSingletonClass (expMeasure 1) := by unfold expMeasure gammaMeasure; infer_instance
  constructor
  intro a
  unfold boxLocationLaw
  rw [Measure.map_apply (measurable_boxLocation α j) (measurableSet_singleton a)]
  let E := (boxLocation α j) ⁻¹' {a}
  have hE : E.Subsingleton := fun t ht u hu ↦ boxLocation_injective hα j (ht.trans hu.symm)
  rcases E.eq_empty_or_nonempty with he | ⟨t,ht⟩
  · change expMeasure 1 E = 0
    simp [he]
  · exact measure_mono_null (fun u hu ↦ by simpa using hE hu ht) (measure_singleton t)

theorem boxLocationLaw_cdf {α : ℝ} (hα : 0 < α) (j : ℕ) (a : ℝ) :
    (boxLocationLaw α j).real (Iic a) =
      if a ≤ (j:ℝ) then 0 else ((min a ((j:ℝ)+1))^α-(j:ℝ)^α)/(boxMass α j : ℝ) := by
  have := boxLocationLaw_probability α j
  have := boxLocationLaw_atomless hα j
  have hsup := boxLocationLaw_support hα j
  have he : Iic a =ᵐ[boxLocationLaw α j] Iio a := by
    filter_upwards [show ∀ᵐ x ∂boxLocationLaw α j, x ≠ a from ae_iff.mpr (by simp)] with x hx
    simp only [mem_Iic, mem_Iio]
    exact le_iff_lt_or_eq.trans (by simp [hx])
  rw [measureReal_def, measure_congr he, ← measureReal_def]
  split_ifs with ha
  · have hh : boxLocationLaw α j (Iio a) = 0 := by
      apply measure_mono_null_ae _ (ae_iff.mp (hsup.mono (fun y hy ↦ hy.1)))
      filter_upwards [hsup] with y hy
      intro h
      exfalso; exact (not_lt_of_ge (hy.1.le.trans' ha)) h
    simp [measureReal_def, hh]
  · by_cases hb : a ≤ (j:ℝ)+1
    · rw [min_eq_left hb, measureReal_def, ← (boxLocation_law α j 0).map_eq,
        Measure.map_apply_of_aemeasurable (boxLocation_law α j 0).aemeasurable measurableSet_Iio,
        ← measureReal_def]
      exact poisson_location_tail hα j 0 (lt_of_not_ge ha) hb
    · have hh : Iio a =ᵐ[boxLocationLaw α j] (univ : Set ℝ) := by
        filter_upwards [hsup] with y hy
        simp only [mem_Iio, mem_univ, iff_true]
        exact hy.2.trans (lt_of_not_ge hb)
      rw [measureReal_def, measure_congr hh, ← measureReal_def, probReal_univ,
        min_eq_right (le_of_not_ge hb)]
      unfold boxMass
      rw [Real.coe_toNNReal _ (sub_nonneg.mpr (Real.rpow_le_rpow (Nat.cast_nonneg _)
        (by linarith) hα.le))]
      exact (div_self (sub_pos.mpr (Real.rpow_lt_rpow (Nat.cast_nonneg _)
        (by linarith) hα)).ne').symm

/-- Exact law matching: scaled iid observations restricted to any whole
integer box have the same mark law as the canonical Poisson box, with
mass divided by the intensity scale R^α. -/
theorem scaledDistance_box_law {α R : ℝ} (hα : 1 < α) (j : ℕ)
    (hR : (j:ℝ)+1 ≤ R) :
    (scaledDistanceLaw α R).restrict (Ioc (j:ℝ) ((j:ℝ)+1)) =
      ENNReal.ofReal ((boxMass α j : ℝ)/R^α) • boxLocationLaw α j := by
  have hRp : 0 < R := by linarith [Nat.cast_nonneg (α := ℝ) j]
  have := distanceLaw_probability (show 0 < α by linarith)
  have : IsProbabilityMeasure (scaledDistanceLaw α R) := by unfold scaledDistanceLaw; infer_instance
  have := boxLocationLaw_probability α j
  apply Measure.ext_of_Iic
  intro a
  rw [Measure.restrict_apply measurableSet_Iic, smul_apply, smul_eq_mul]
  have hset : Iic a ∩ Ioc (j:ℝ) ((j:ℝ)+1) = Ioc (j:ℝ) (min a ((j:ℝ)+1)) := by
    ext y
    simp [and_left_comm]
  rw [hset]
  have hmass : (boxMass α j : ℝ) = ((j:ℝ)+1)^α-(j:ℝ)^α := by
    unfold boxMass
    exact Real.coe_toNNReal _ (sub_nonneg.mpr (Real.rpow_le_rpow (Nat.cast_nonneg _)
      (by linarith) (by linarith)))
  by_cases ha : a ≤ (j:ℝ)
  · rw [Ioc_eq_empty_of_le ((min_le_left _ _).trans ha), measure_empty]
    have he := boxLocationLaw_cdf (show 0 < α by linarith) j a
    rw [ite_eq_left ha, measureReal_def, ENNReal.toReal_eq_zero_iff] at he
    rw [he.resolve_right (measure_ne_top _ _), mul_zero]
  · have hb : (j:ℝ) ≤ min a ((j:ℝ)+1) := le_min (le_of_not_ge ha) (by linarith)
    have he := scaledDistance_window_mass hα hRp (Nat.cast_nonneg j) hb
      ((min_le_right _ _).trans hR)
    have hm := boxLocationLaw_cdf (show 0 < α by linarith) j a
    rw [ite_eq_right ha] at hm
    rw [← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def, he,
      ← ENNReal.ofReal_toReal (measure_ne_top (boxLocationLaw α j) _),
      ← measureReal_def, hm, ← ENNReal.ofReal_mul (by positivity)]
    congr 1
    field_simp [(NNReal.coe_pos.mpr (boxMass_pos (show 0 < α by linarith) j)).ne']

open Classical in
@[expose] noncomputable def poissonCellCounts (α : ℝ) {M : ℕ} {J : Type*}
    (C : J → Set ℝ) (ω : PoissonSpace) (jl : Fin M × J) : ℕ :=
  Fintype.card {i : Fin (ω jl.1.val).1 // location α ω jl.1.val i ∈ C jl.2}

theorem measurable_poissonCellCounts (α : ℝ) {M : ℕ} {J : Type*} [Fintype J]
    (C : J → Set ℝ) (hC : ∀ j, MeasurableSet (C j)) :
    Measurable (poissonCellCounts (M:=M) α C) := by
  apply measurable_pi_iff.mpr
  intro jl
  let D (l : J) := (boxLocation α jl.1.val) ⁻¹' C l
  have hD (l : J) : MeasurableSet (D l) := measurable_boxLocation _ _ (hC l)
  exact (mark_count_measurable D hD jl.2).comp (measurable_pi_apply jl.1.val)

/-- All finite refinements of the integer boxes have the independent
Poisson count masses on the canonical mark/count space. -/
theorem poissonCellCounts_mass (α : ℝ) {M : ℕ} {J : Type*} [Fintype J]
    (C : J → Set ℝ) (hC : ∀ j, MeasurableSet (C j))
    (hd : Pairwise (fun j k ↦ Disjoint (C j) (C k)))
    (hc : ∀ x, ∃ j, x ∈ C j) (k : Fin M × J → ℕ) :
    (poissonLaw α).real {ω | poissonCellCounts α C ω = k} =
      ∏ jl : Fin M × J, (poissonMeasure (boxMass α jl.1.val *
        ((boxLocationLaw α jl.1.val).real (C jl.2)).toNNReal)).real {k jl} := by
  classical
  have := isProbabilityMeasure_expMeasure (show (0:ℝ) < 1 by norm_num)
  let E (j : Fin M) : Set (ℕ × (ℕ → ℝ)) :=
    {p | ∀ l, Fintype.card {i : Fin p.1 // boxLocation α j.val (p.2 i) ∈ C l} = k (j,l)}
  have he (j : Fin M) : MeasurableSet (E j) := by
    let D (l : J) := (boxLocation α j.val) ⁻¹' C l
    have hD (l : J) : MeasurableSet (D l) := measurable_boxLocation _ _ (hC l)
    have hset : E j = ⋂ l : J, (fun p : ℕ × (ℕ → ℝ) ↦
        Fintype.card {i : Fin p.1 // p.2 i ∈ D l}) ⁻¹' {k (j,l)} := by
      ext p
      simp [E,D]
    rw [hset]
    exact MeasurableSet.iInter fun l ↦ mark_count_measurable D hD l (measurableSet_singleton _)
  have hset : {ω | poissonCellCounts α C ω = k} =
      ⋂ j : Fin M, (fun ω : PoissonSpace ↦ ω j.val) ⁻¹' E j := by
    ext ω
    simp only [mem_ofPred_eq, funext_iff, Prod.forall, mem_iInter, mem_preimage, E]
    rfl
  have hi := (independent_boxes α).1.precomp (g := fun j : Fin M ↦ j.val) Fin.val_injective
  rw [hset, measureReal_def, hi.meas_iInter (fun j ↦ ⟨E j, he j, rfl⟩),
    ENNReal.toReal_prod, Fintype.prod_prod_type]
  apply Finset.prod_congr rfl
  intro j _
  rw [← Measure.map_apply_of_aemeasurable ((independent_boxes α).2 j.val).aemeasurable (he j),
    ((independent_boxes α).2 j.val).map_eq]
  let D (l : J) := (boxLocation α j.val) ⁻¹' C l
  have hD (l : J) : MeasurableSet (D l) := measurable_boxLocation _ _ (hC l)
  have hdD : Pairwise (fun l k ↦ Disjoint (D l) (D k)) :=
    fun l k hne ↦ (hd hne).preimage _
  have hcD (t : ℝ) : ∃ l, t ∈ D l := hc _
  have hmark := poisson_mark_counts (expMeasure 1) (boxMass α j.val) D hD hdD hcD
    (fun l ↦ k (j,l))
  change (boxLaw α j.val).real (E j) = _ at hmark
  change (boxLaw α j.val).real (E j) = _
  rw [hmark]
  apply Finset.prod_congr rfl
  intro l _
  have hμ : (expMeasure 1).real (D l) = (boxLocationLaw α j.val).real (C l) := by
    rw [boxLocationLaw, measureReal_def, measureReal_def,
      Measure.map_apply (measurable_boxLocation _ _) (hC l)]
  rw [hμ]

/-- On a countable discrete space, convergence of singleton probabilities
implies convergence of the probability of every fixed set. -/
private theorem discrete_mass_to_events {Ω Ω' A : Type*}
    [MeasurableSpace Ω] [MeasurableSpace Ω'] [MeasurableSpace A]
    [TopologicalSpace A] [DiscreteTopology A] [SecondCountableTopology A]
    [OpensMeasurableSpace A] [HasOuterApproxClosed A]
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    (X : ℕ → Ω → A) (Y : Ω' → A) (hX : ∀ n, AEMeasurable (X n) P)
    (hY : AEMeasurable Y Q)
    (h : ∀ a, Tendsto (fun n ↦ P.real {ω | X n ω = a}) atTop
      (𝓝 (Q.real {ω | Y ω = a}))) (E : Set A) :
    Tendsto (fun n ↦ P.real {ω | X n ω ∈ E}) atTop (𝓝 (Q.real {ω | Y ω ∈ E})) := by
  let μ (n : ℕ) : ProbabilityMeasure A := ⟨P.map (X n),
    (Measure.isProbabilityMeasure_map_iff (hX n)).mpr inferInstance⟩
  let ν : ProbabilityMeasure A := ⟨Q.map Y,
    (Measure.isProbabilityMeasure_map_iff hY).mpr inferInstance⟩
  have hμ : Tendsto μ atTop (𝓝 ν) := by
    let S : Set (Set A) := Set.range (fun a : A ↦ ({a}:Set A))
    have hS : IsPiSystem S := by
      intro s hs t ht hst
      obtain ⟨a,rfl⟩ := hs
      obtain ⟨b,rfl⟩ := ht
      obtain ⟨x,hx⟩ := hst
      have hab : a=b := (mem_singleton_iff.mp hx.1).symm.trans (mem_singleton_iff.mp hx.2)
      subst b
      exact ⟨a,(inter_self _).symm⟩
    apply hS.tendsto_probabilityMeasure_of_tendsto_of_mem
    · intro s _
      exact (isOpen_discrete s).measurableSet
    · intro u _ x hx
      exact ⟨{x},⟨x,rfl⟩,(isOpen_discrete _).mem_nhds (by simp),singleton_subset_iff.mpr hx⟩
    · rintro _ ⟨a,rfl⟩
      have hm (n : ℕ) : (μ n : Measure A).real {a} = P.real {ω | X n ω = a} := by
        change (P.map (X n)).real {a} = _
        rw [measureReal_def, Measure.map_apply_of_aemeasurable (hX n)
          (isOpen_discrete _).measurableSet]
        rfl
      have hn : (ν : Measure A).real {a} = Q.real {ω | Y ω = a} := by
        change (Q.map Y).real {a} = _
        rw [measureReal_def, Measure.map_apply_of_aemeasurable hY
          (isOpen_discrete _).measurableSet]
        rfl
      have ht := (continuous_real_toNNReal.continuousAt.tendsto).comp (h a)
      change Tendsto (fun n ↦ (P.real {ω | X n ω = a}).toNNReal) atTop
        (𝓝 ((Q.real {ω | Y ω = a}).toNNReal)) at ht
      simpa only [← hm, ← hn, ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using ht
  have ht := ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto hμ
    (show IsClopen E from ⟨isClosed_discrete _,isOpen_discrete _⟩)
  have ht' := (continuous_subtype_val.continuousAt.tendsto : Tendsto ((↑) : ℝ≥0 → ℝ)
    (𝓝 (ν E)) (𝓝 ((ν E):ℝ))).comp ht
  have he (n : ℕ) : (μ n : Measure A).real E = P.real {ω | X n ω ∈ E} := by
    change (P.map (X n)).real E = _
    rw [measureReal_def, Measure.map_apply_of_aemeasurable (hX n) (isOpen_discrete _).measurableSet]
    rfl
  have hn : (ν : Measure A).real E = Q.real {ω | Y ω ∈ E} := by
    change (Q.map Y).real E = _
    rw [measureReal_def, Measure.map_apply_of_aemeasurable hY (isOpen_discrete _).measurableSet]
    rfl
  change Tendsto (fun n ↦ ((μ n E):ℝ)) atTop (𝓝 ((ν E):ℝ)) at ht'
  simpa only [← ProbabilityMeasure.measureReal_eq_coe_coeFn, he, hn] using ht'

/-- Sum of a real mark function over the first M canonical boxes. -/
@[expose] noncomputable def poissonWindowSum (α : ℝ) (M : ℕ)
    (f : ℝ → ℝ) (ω : PoissonSpace) : ℝ :=
  ∑ j ∈ Finset.range M, ∑ i ∈ Finset.range (ω j).1, f (location α ω j i)

private theorem indicator_integer_boxes (M : ℕ) (f : ℝ → ℝ) (y : ℝ) :
    (∑ j ∈ Finset.range M, (Ioc (j:ℝ) ((j:ℝ)+1)).indicator f y) =
      (Ioc (0:ℝ) (M:ℝ)).indicator f y := by
  classical
  induction M with
  | zero => simp
  | succ M ih =>
    rw [Finset.sum_range_succ, ih, Nat.cast_succ]
    by_cases hy : y ∈ Ioc (0:ℝ) (M:ℝ)
    · have hne : y ∉ Ioc (M:ℝ) ((M:ℝ)+1) := fun h ↦ (not_lt_of_ge hy.2) h.1
      have hy' : y ∈ Ioc (0:ℝ) ((M:ℝ)+1) := ⟨hy.1, by linarith [hy.2]⟩
      simp [indicator_of_mem hy,indicator_of_notMem hne,indicator_of_mem hy']
    · by_cases hy' : y ∈ Ioc (M:ℝ) ((M:ℝ)+1)
      · have hp : y ∈ Ioc (0:ℝ) ((M:ℝ)+1) :=
          ⟨(Nat.cast_nonneg M).trans_lt hy'.1,hy'.2⟩
        simp [indicator_of_notMem hy, indicator_of_mem hy',indicator_of_mem hp]
      · have hp : y ∉ Ioc (0:ℝ) ((M:ℝ)+1) := by
          intro h
          by_cases hM : y ≤ (M:ℝ)
          · exact hy ⟨h.1,hM⟩
          · exact hy' ⟨lt_of_not_ge hM,h.2⟩
        simp [indicator_of_notMem hy,indicator_of_notMem hy',indicator_of_notMem hp]

theorem poissonWindowSum_of_label (α : ℝ) (M : ℕ) {J : Type*} [Fintype J]
    (label : ℝ → J) (a : J → ℝ) (ω : PoissonSpace) :
    poissonWindowSum α M (a ∘ label) ω =
      ∑ jl : Fin M × J, a jl.2 * (poissonCellCounts α (fun l ↦ label ⁻¹' {l}) ω jl : ℝ) := by
  classical
  unfold poissonWindowSum poissonCellCounts
  rw [Fintype.sum_prod_type, ← Fin.sum_univ_eq_sum_range]
  apply Finset.sum_congr rfl
  intro j _
  simp_rw [Fintype.card_subtype, Finset.card_filter, Nat.cast_sum, Finset.mul_sum]
  simp only [Nat.cast_ite,Nat.cast_one,Nat.cast_zero]
  rw [Finset.sum_comm, ← Fin.sum_univ_eq_sum_range]
  apply Finset.sum_congr rfl
  intro i _
  let y := location α ω j.val i.val
  change a (label y) = ∑ l : J, a l * (if y ∈ label ⁻¹' {l} then 1 else 0)
  simp only [mem_preimage,mem_singleton_iff,mul_ite,mul_one,mul_zero]
  rw [Finset.sum_eq_single (label y)]
  · simp
  · intro l _ hne
    simp [Ne.symm hne]
  · simp

theorem measurable_poissonWindowSum (α : ℝ) (M : ℕ) {f : ℝ → ℝ} (hf : Measurable f) :
    Measurable (poissonWindowSum α M f) := by
  unfold poissonWindowSum
  apply Finset.measurable_sum
  intro j _
  let g (p : ℕ × (ℕ → ℝ)) := ∑ i ∈ Finset.range p.1, f (boxLocation α j (p.2 i))
  have hg : Measurable g := by
    apply measurable_from_prod_countable_right
    intro n
    dsimp [g]
    apply Finset.measurable_sum
    intro i _
    exact hf.comp ((measurable_boxLocation α j).comp (measurable_pi_apply i))
  exact hg.comp (measurable_pi_apply j)

/-- Strict tail probabilities converge under pointwise a.s. convergence,
provided the limiting random variable has no atom at the threshold. -/
private theorem tailProb_of_ae_tendsto {Ω : Type*} [MeasurableSpace Ω] {Q : Measure Ω}
    [IsFiniteMeasure Q] {X : ℕ → Ω → ℝ} {Y : Ω → ℝ}
    (hX : ∀ n, Measurable (X n)) (hY : Measurable Y)
    (hlim : ∀ᵐ ω ∂Q, Tendsto (fun n ↦ X n ω) atTop (𝓝 (Y ω)))
    {t : ℝ} (hnull : Q {ω | Y ω = t} = 0) :
    Tendsto (fun n ↦ Q.real {ω | t < X n ω}) atTop (𝓝 (Q.real {ω | t < Y ω})) := by
  have h := tendsto_measure_of_ae_tendsto_indicator_of_isFiniteMeasure atTop
    (measurableSet_lt measurable_const hY) (fun n ↦ measurableSet_lt measurable_const (hX n)) (by
      filter_upwards [hlim, show ∀ᵐ ω ∂Q, Y ω ≠ t from ae_iff.mpr (by simpa using hnull)]
        with ω hw hn
      rcases lt_or_gt_of_ne hn with hlt | hgt
      · filter_upwards [hw.eventually (Iio_mem_nhds hlt)] with n h
        exact iff_of_false (not_lt_of_ge h.le) (not_lt_of_ge hlt.le)
      · filter_upwards [hw.eventually (Ioi_mem_nhds hgt)] with n h
        exact iff_of_true h hgt)
  exact (ENNReal.tendsto_toReal (measure_ne_top _ _)).comp h

/-- Bounded mark contribution for a threshold crossing. At or beyond
contact the contribution is capped, rather than evaluating the total
real inverse at a nonpositive denominator. -/
@[expose] noncomputable def cappedInverse (C v y : ℝ) : ℝ :=
  if y+v ≤ 1/C then C else (y+v)⁻¹

theorem measurable_cappedInverse (C v : ℝ) : Measurable (cappedInverse C v) := by
  unfold cappedInverse
  have hm : MeasurableSet {y : ℝ | y+v ≤ 1/C} :=
    measurableSet_le (by fun_prop : Measurable (fun y : ℝ ↦ y+v)) measurable_const
  exact measurable_const.piecewise hm (by fun_prop : Measurable (fun y : ℝ ↦ (y+v)⁻¹))

theorem cappedInverse_bounds {C : ℝ} (hC : 0 < C) (v y : ℝ) :
    0 ≤ cappedInverse C v y ∧ cappedInverse C v y ≤ C := by
  unfold cappedInverse
  split_ifs with h
  · exact ⟨hC.le,le_rfl⟩
  · have hp : 0 < y+v := (one_div_pos.mpr hC).trans (lt_of_not_ge h)
    exact ⟨inv_nonneg.mpr hp.le, by
      rw [← inv_inv C]
      exact (inv_le_inv₀ hp (inv_pos.mpr hC)).mpr (by
        simpa only [one_div] using (lt_of_not_ge h).le)⟩

/-- A cap above the desired threshold does not change the crossing
event, including the infeasible branch. -/
theorem cappedInverse_crossing {I : Type*} (A : Finset I) (y : I → ℝ)
    {C H v : ℝ} (hH : 0 < H) (hC : H < C) :
    ((∃ i ∈ A, y i+v ≤ 0) ∨ H < ∑ i ∈ A, (y i+v)⁻¹) ↔
      H < ∑ i ∈ A, cappedInverse C v (y i) := by
  classical
  have hC' : 0 < C := hH.trans hC
  by_cases hclip : ∃ i ∈ A, y i+v ≤ 1/C
  · obtain ⟨i,hi,hic⟩ := hclip
    have hcap : H < ∑ i ∈ A, cappedInverse C v (y i) := by
      have hh := Finset.single_le_sum (f := fun i ↦ cappedInverse C v (y i))
        (fun i _ ↦ (cappedInverse_bounds hC' v (y i)).1) hi
      rw [cappedInverse, ite_eq_left hic] at hh
      exact hC.trans_le hh
    refine ⟨fun _ ↦ hcap, fun _ ↦ ?_⟩
    by_cases hbad : ∃ i ∈ A, y i+v ≤ 0
    · exact Or.inl hbad
    · right
      have hp (j : I) (hj : j ∈ A) : 0 < y j+v := by
        by_contra! h
        exact hbad ⟨j,hj,h⟩
      have hi' : C ≤ (y i+v)⁻¹ := by
        rw [← inv_inv C]
        exact (inv_le_inv₀ (inv_pos.mpr hC') (hp i hi)).mpr (by simpa only [one_div] using hic)
      exact hC.trans_le (hi'.trans (Finset.single_le_sum
        (fun j hj ↦ inv_nonneg.mpr (hp j hj).le) hi))
  · have hpos (i : I) (hi : i ∈ A) : 1/C < y i+v :=
      lt_of_not_ge (fun h ↦ hclip ⟨i,hi,h⟩)
    have hbad : ¬ ∃ i ∈ A, y i+v ≤ 0 := by
      rintro ⟨i,hi,h⟩
      exact (not_le_of_gt ((one_div_pos.mpr hC').trans (hpos i hi))) h
    have he : ∑ i ∈ A, cappedInverse C v (y i) = ∑ i ∈ A, (y i+v)⁻¹ := by
      apply Finset.sum_congr rfl
      intro i hi
      exact ite_eq_right (not_le_of_gt (hpos i hi))
    rw [he, iff_false_intro hbad, false_or]

/-- For a capped marked sum equal to a positive level strictly below the cap,
no mark is capped and at least one point is retained. -/
private theorem cappedInverse_eq_level {I : Type*} (A : Finset I) (y : I → ℝ)
    {C H v : ℝ} (hH : 0 < H) (hC : H < C)
    (he : ∑ i ∈ A, cappedInverse C v (y i) = H) :
    A.Nonempty ∧ (∀ i ∈ A, 1/C < y i+v) ∧
      ∑ i ∈ A, (y i+v)⁻¹ = H := by
  have hC' := hH.trans hC
  have hn : A.Nonempty := by
    by_contra h
    rw [Finset.not_nonempty_iff_eq_empty.mp h, Finset.sum_empty] at he
    linarith
  have hgood (i : I) (hi : i∈A) : 1/C < y i+v := by
    by_contra! h
    have hh := Finset.single_le_sum (f := fun i ↦ cappedInverse C v (y i))
      (fun i _ ↦ (cappedInverse_bounds hC' v (y i)).1) hi
    rw [cappedInverse, ite_eq_left h, he] at hh
    linarith
  refine ⟨hn,hgood,?_⟩
  rw [← he]
  apply Finset.sum_congr rfl
  intro i hi
  exact (ite_eq_right (not_le_of_gt (hgood i hi))).symm

/-- Finite-window capped mark sums have no atom at any positive
threshold below the cap. This follows by exactly the one-mark
conditioning used for the infinite score. -/
theorem poissonWindow_capped_no_atom {α C H : ℝ} (hα : 1 < α)
    (hH : 0 < H) (hC : H < C) (M : ℕ) (v : ℝ) :
    (poissonLaw α) {ω | poissonWindowSum α M (cappedInverse C v) ω = H} = 0 := by
  have := poissonLaw_probability α
  have := isProbabilityMeasure_expMeasure (show (0:ℝ) < 1 by norm_num)
  have (j : ℕ) : IsProbabilityMeasure (boxLaw α j) := by unfold boxLaw; infer_instance
  have hnull : NullSingletonClass (expMeasure 1) := by
    unfold expMeasure gammaMeasure
    infer_instance
  let E (j : Fin M) : Set PoissonSpace := {ω | 0 < (ω j.val).1 ∧
    poissonWindowSum α M (cappedInverse C v) ω = H}
  have hE (j : Fin M) : MeasurableSet (E j) := by
    change MeasurableSet ({ω : PoissonSpace | 0 < (ω j.val).1} ∩
      {ω | poissonWindowSum α M (cappedInverse C v) ω = H})
    exact (measurableSet_lt measurable_const (measurable_pi_apply j.val).fst).inter
      (measurableSet_eq_fun (measurable_poissonWindowSum α M (measurable_cappedInverse C v))
        measurable_const)
  have hlevel (ω : PoissonSpace)
      (hw : poissonWindowSum α M (cappedInverse C v) ω = H) :
      (∃ j : Fin M, 0 < (ω j.val).1) ∧
      poissonScore α ω M v = (α-1)*H-α*(M:ℝ)^(α-1) := by
    let A := (Finset.range M).sigma (fun j ↦ Finset.range (ω j).1)
    let y (ji : Σ _ : ℕ, ℕ) := location α ω ji.1 ji.2
    have he : ∑ ji ∈ A, cappedInverse C v (y ji) = H := by
      rw [show A = _ from rfl, Finset.sum_sigma]
      exact hw
    obtain ⟨hn,_,hs⟩ := cappedInverse_eq_level A y hH hC he
    obtain ⟨⟨j,i⟩,hji⟩ := hn
    rw [Finset.mem_sigma] at hji
    have hj := Finset.mem_range.mp hji.1
    refine ⟨⟨⟨j,hj⟩,lt_of_le_of_lt (Nat.zero_le _) (Finset.mem_range.mp hji.2)⟩,?_⟩
    rw [show A = _ from rfl, Finset.sum_sigma] at hs
    unfold poissonScore
    exact congrArg (fun x ↦ (α-1)*x-α*(M:ℝ)^(α-1)) hs
  have hz (j : Fin M) : poissonLaw α (E j) = 0 := by
    apply infinitePi_null_of_sections (boxLaw α) j.val (E j) (hE j)
    intro ω
    let F : Set (ℕ × (ℕ → ℝ)) := {b | Function.update ω j.val b ∈ E j}
    have hF : MeasurableSet F := measurable_update ω (hE j)
    unfold boxLaw
    apply Measure.measure_prod_null_of_ae_null hF
    apply ae_of_all
    intro n
    let G : Set (ℕ → ℝ) := {p | Function.update ω j.val (n,p) ∈ E j}
    have hG : MeasurableSet G := hF.preimage (by fun_prop)
    apply infinitePi_null_of_sections (fun _ : ℕ ↦ expMeasure 1) 0 G hG
    intro p
    let A : Set ℝ := {t | Function.update p 0 t ∈ G}
    have hsub : A.Subsingleton := by
      intro t ht u hu
      let w := Function.update ω j.val (n,Function.update p 0 t)
      let w' := Function.update ω j.val (n,Function.update p 0 u)
      have ht' : w ∈ E j := ht
      have hu' : w' ∈ E j := hu
      have hn : 0 < n := by simpa [w] using ht'.1
      have hd := poissonScore_replace_mark (α:=α) ω j.val n hn p t u v j.isLt
      change poissonScore α w M v - poissonScore α w' M v =
        (α-1)*((location α w j.val 0+v)⁻¹-(location α w' j.val 0+v)⁻¹) at hd
      rw [(hlevel w ht'.2).2,(hlevel w' hu'.2).2,sub_self] at hd
      have hinv := sub_eq_zero.mp ((mul_eq_zero.mp hd.symm).resolve_left (sub_ne_zero.mpr hα.ne'))
      have he := add_right_cancel (inv_injective hinv)
      have he' : boxLocation α j.val t = boxLocation α j.val u := by
        simpa [location,boxLocation,w,w'] using he
      exact boxLocation_injective (show 0 < α by linarith) j.val he'
    rcases A.eq_empty_or_nonempty with he | ⟨t,ht⟩
    · change expMeasure 1 A = 0
      simp [he]
    · exact measure_mono_null (fun u hu ↦ by simpa using hsub hu ht) (measure_singleton t)
  apply measure_mono_null (t := ⋃ j, E j) _ (measure_iUnion_null hz)
  intro ω hw
  obtain ⟨j,hj⟩ := (hlevel ω hw).1
  exact mem_iUnion.mpr ⟨j,hj,hw⟩

@[expose] def poissonCutCrossing (α : ℝ) (M : ℕ) (v t : ℝ) : Set PoissonSpace :=
  {ω | (∃ j < M, ∃ i < (ω j).1, location α ω j i+v ≤ 0) ∨
      t < poissonScore α ω M v}

@[expose] def poissonThresholdCrossing (α v t : ℝ) : Set PoissonSpace :=
  {ω | ¬ poissonFeasible α ω v ∨ t < poissonScoreLimit α ω v}

theorem measurableSet_poissonThresholdCrossing (α v t : ℝ) :
    MeasurableSet (poissonThresholdCrossing α v t) := by
  change MeasurableSet ({ω | poissonFeasible α ω v}ᶜ ∪
    {ω | t < poissonScoreLimit α ω v})
  exact (measurableSet_poissonFeasible α v).compl.union
    (measurableSet_lt measurable_const (measurable_poissonScoreLimit α v))

theorem measurableSet_poissonCutCrossing (α : ℝ) (M : ℕ) (v t : ℝ) :
    MeasurableSet (poissonCutCrossing α M v t) := by
  let A (j i : ℕ) : Set PoissonSpace :=
    {ω | j < M ∧ i < (ω j).1 ∧ location α ω j i+v ≤ 0}
  have he : poissonCutCrossing α M v t =
      (⋃ j, ⋃ i, A j i) ∪ {ω | t < poissonScore α ω M v} := by
    ext ω
    simp [poissonCutCrossing, A]
  rw [he]
  apply MeasurableSet.union _ (measurableSet_lt measurable_const (measurable_poissonScore α M v))
  apply MeasurableSet.iUnion
  intro j
  apply MeasurableSet.iUnion
  intro i
  change MeasurableSet ({ω : PoissonSpace | j < M} ∩
    ({ω | i < (ω j).1} ∩ {ω | location α ω j i+v ≤ 0}))
  exact (MeasurableSet.const (j < M)).inter
    ((measurableSet_lt measurable_const (measurable_pi_apply j).fst).inter
      (measurableSet_le (by unfold location; fun_prop) measurable_const))

/-- Dyadic Poisson cutoffs converge in the crossing probabilities, at
every threshold, including the separate infeasibility event. -/
theorem poissonCutCrossing_limit {α : ℝ} (hα : 1 < α) (hα2 : α < 2) (v t : ℝ) :
    Tendsto (fun q : ℕ ↦ (poissonLaw α).real (poissonCutCrossing α (2^q) v t))
      atTop (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v t))) := by
  have := poissonLaw_probability α
  have hne : ∀ᵐ ω ∂poissonLaw α, ¬ (poissonFeasible α ω v ∧ poissonScoreLimit α ω v = t) :=
    ae_iff.mpr (by simpa using poisson_score_level_no_atom hα hα2 v t)
  have ht := tendsto_measure_of_ae_tendsto_indicator_of_isFiniteMeasure atTop
    (measurableSet_poissonThresholdCrossing α v t)
    (fun q ↦ measurableSet_poissonCutCrossing α (2^q) v t) (by
      filter_upwards [poisson_path_limit hα hα2, hne] with ω hw hn
      by_cases hf : poissonFeasible α ω v
      · have hnb (M : ℕ) : ¬ ∃ j < M, ∃ i < (ω j).1, location α ω j i+v ≤ 0 := by
          rintro ⟨j,_,i,hi,h⟩
          exact (not_le_of_gt (hf j i hi)) h
        have hs := hw.2.2.2 v
        have hneq : poissonScoreLimit α ω v ≠ t := fun h ↦ hn ⟨hf,h⟩
        rcases lt_or_gt_of_ne hneq with hlt | hgt
        · filter_upwards [hs.eventually (Iio_mem_nhds hlt)] with q hq
          change ( _ ∨ t < poissonScore α ω (2^q) v) ↔ (_ ∨ t < poissonScoreLimit α ω v)
          simp [hnb, hf, not_lt_of_ge hq.le, not_lt_of_ge hlt.le]
        · filter_upwards [hs.eventually (Ioi_mem_nhds hgt)] with q hq
          change ( _ ∨ t < poissonScore α ω (2^q) v) ↔ (_ ∨ t < poissonScoreLimit α ω v)
          simp [hgt,hq]
      · have hb : ∃ j i, i < (ω j).1 ∧ location α ω j i+v ≤ 0 := by
          unfold poissonFeasible at hf
          push Not at hf
          exact hf
        obtain ⟨j,i,hi,hb⟩ := hb
        have hp : Tendsto (fun q : ℕ ↦ (2^q:ℕ)) atTop atTop :=
          tendsto_pow_atTop_atTop_of_one_lt (by norm_num)
        filter_upwards [hp.eventually (eventually_gt_atTop j)] with q hq
        change (_ ∨ t < poissonScore α ω (2^q) v) ↔ (_ ∨ t < poissonScoreLimit α ω v)
        have h : ∃ k < 2^q, ∃ l < (ω k).1, location α ω k l+v ≤ 0 := ⟨j,hq,i,hi,hb⟩
        simp [h,hf])
  exact (ENNReal.tendsto_toReal (measure_ne_top _ _)).comp ht

/-- The full Poisson crossing probability is continuous in the threshold
at zero (indeed at every finite threshold). -/
theorem poissonThresholdCrossing_zero_continuous {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (v : ℝ) {t : ℕ → ℝ} (ht : Tendsto t atTop (𝓝 0)) :
    Tendsto (fun q ↦ (poissonLaw α).real (poissonThresholdCrossing α v (t q))) atTop
      (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v 0))) := by
  have := poissonLaw_probability α
  have hne : ∀ᵐ ω ∂poissonLaw α, ¬ (poissonFeasible α ω v ∧ poissonScoreLimit α ω v = 0) :=
    ae_iff.mpr (by simpa using poisson_score_no_atom hα hα2 v)
  have h := tendsto_measure_of_ae_tendsto_indicator_of_isFiniteMeasure atTop
    (measurableSet_poissonThresholdCrossing α v 0)
    (fun q ↦ measurableSet_poissonThresholdCrossing α v (t q)) (by
      filter_upwards [hne] with ω hω
      by_cases hf : poissonFeasible α ω v
      · have hs : poissonScoreLimit α ω v ≠ 0 := fun h ↦ hω ⟨hf,h⟩
        rcases lt_or_gt_of_ne hs with hlt | hgt
        · filter_upwards [ht.eventually (Ioi_mem_nhds hlt)] with q hq
          change (_ ∨ t q < poissonScoreLimit α ω v) ↔ (_ ∨ 0 < poissonScoreLimit α ω v)
          simp [hf, not_lt_of_ge hq.le, not_lt_of_ge hlt.le]
        · filter_upwards [ht.eventually (Iio_mem_nhds hgt)] with q hq
          change (_ ∨ t q < poissonScoreLimit α ω v) ↔ (_ ∨ 0 < poissonScoreLimit α ω v)
          simp [hgt,hq]
      · exact Eventually.of_forall fun q ↦ by
          change (_ ∨ t q < poissonScoreLimit α ω v) ↔ (_ ∨ 0 < poissonScoreLimit α ω v)
          simp [hf])
  exact (ENNReal.tendsto_toReal (measure_ne_top _ _)).comp h

private theorem measureReal_mono_ae' {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsFiniteMeasure P] {A B : Set Ω} (h : A ≤ᵐ[P] B) : P.real A ≤ P.real B :=
  ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae h)

end Asymptotics.Endpoint

end

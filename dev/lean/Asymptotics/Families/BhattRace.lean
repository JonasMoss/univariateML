module
public import Asymptotics.Families.Twopiece4MarkedRace
import Mathlib.Probability.Independence.InfinitePi
import Mathlib.MeasureTheory.Measure.Prod
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # A marked exponential race at the uniform Bhattacharjee face

Under the uniform law on an interval of centre `m` and half-width `a`, the
side of the centre is a fair coin independent of the radial distance.
The exponential race generates the radii in decreasing order, and the
independent signs label the resulting points.

## Deviations

The coupling preserves the law of every measurable permutation-invariant
statistic for each positive sample size. The order on the coupled path
is by radius and the coupling need not preserve laws across sample sizes.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.BhattRace
open Twopiece4ExponentialRace Twopiece4SgedMarkedUniform Twopiece4MarkedRace Threshold

abbrev Path := (ℕ → Bool) × (ℕ → ℝ)

instance fair : IsProbabilityMeasure (signLaw (1 / 2)) :=
  signLaw_probability (by constructor <;> norm_num)

noncomputable def signs : Measure (ℕ → Bool) :=
  Measure.infinitePi fun _ : ℕ ↦ signLaw (1 / 2)

instance : IsProbabilityMeasure signs := by unfold signs; infer_instance

noncomputable def law : Measure Path := signs.prod stdExpSpace

instance : IsProbabilityMeasure law := by unfold law; infer_instance

noncomputable def clock (n i : ℕ) (x : ℕ → ℝ) :=
  ∑ j ∈ Finset.range (i + 1), (n : ℝ) * x j / (n - (j : ℝ))

noncomputable def radius (n i : ℕ) (x : ℕ → ℝ) := exp (-clock n i x / n)

noncomputable def obs (m a : ℝ) (n : ℕ) (p : Path) (i : Fin n) :=
  if p.1 i.val then m - a * radius n i.val p.2 else m + a * radius n i.val p.2

variable {m a : ℝ} {n : ℕ}
variable {E : Type*} [MeasurableSpace E]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem obs_measurable (m a : ℝ) (n : ℕ) : Measurable (obs m a n) := by
  apply Measurable.of_eval
  intro i
  unfold obs radius clock
  apply Measurable.ite (measurableSet_eq_fun
    ((measurable_pi_apply i.val).comp measurable_fst) measurable_const) <;> fun_prop

theorem clock_eq (n : ℕ) (i : Fin n) (x : ℕ → ℝ) :
    clock n i.val x = arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val) i := by
  rw [arrivals_sum, Finset.sum_fin_eq_sum_range, clock]
  symm
  rw [← Finset.sum_subset (Finset.range_subset_range.mpr i.isLt)]
  · apply Finset.sum_congr rfl
    intro j hj
    have hji := Nat.le_of_lt_succ (Finset.mem_range.mp hj)
    have hjn := hji.trans_lt i.isLt
    rw [dite_eq_left hjn, ite_eq_left (show (⟨j, hjn⟩ : Fin n) ≤ i from hji), Nat.cast_sub hjn.le]
    dsimp
    rw [div_mul_eq_div_div, one_div, div_inv_eq_mul, div_mul_eq_mul_div, mul_comm]
  · intro j hj hnot
    have hji := not_lt.mp (Finset.mem_range.not.mp hnot)
    have hjn := Finset.mem_range.mp hj
    rw [dite_eq_left hjn, ite_eq_right (show ¬(⟨j, hjn⟩ : Fin n) ≤ i from not_le.mpr hji)]

private abbrev Marks (n : ℕ) := (Fin n → Bool) × (Fin n → ℝ)

private noncomputable def decode (m a : ℝ) (n : ℕ) (z : Marks n) (i : Fin n) :=
  if z.1 i then m - a * exp (-z.2 i / n) else m + a * exp (-z.2 i / n)

private theorem decode_measurable (m a : ℝ) (n : ℕ) : Measurable (decode m a n) := by
  apply Measurable.of_eval
  intro i
  unfold decode
  apply Measurable.ite (measurableSet_eq_fun
    ((measurable_pi_apply i).comp measurable_fst) measurable_const) <;> fun_prop

omit [IsProbabilityMeasure P] in
private theorem recover (ha : 0 < a) (s : IIDSample P (uniformLaw (m - a) (m + a)))
    (hn : 0 < n) :
    (fun ω ↦ fun i : Fin n ↦ s.obs i.val ω) =ᵐ[P] decode m a n ∘ sampleMarked m s n := by
  have hne : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ≠ m := by
    apply ae_all_iff.mpr
    intro i
    apply ae_of_ae_map (p := fun x ↦ x ≠ m) (s.law i).aemeasurable
    rw [(s.law i).map_eq, ae_iff]
    simp only [ne_eq, not_not]
    change uniformLaw _ _ {m} = 0
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton m),
      measure_mono_null inter_subset_left (measure_singleton m), smul_zero]
  filter_upwards [hne] with ω hω
  funext i
  have hN : (n : ℝ) ≠ 0 := (Nat.cast_pos.mpr hn).ne'
  rcases (hω i.val).lt_or_gt with h | h
  · simp only [Function.comp_apply, decode, sampleMarked, signedMark, ite_eq_left h,
      ite_true, sub_sub_cancel, neg_mul, neg_neg, mul_div_cancel_left₀ _ hN,
      exp_log (div_pos (sub_pos.mpr h) ha), mul_div_cancel₀ _ ha.ne']
  · simp only [Function.comp_apply, decode, sampleMarked, signedMark, ite_eq_right h.not_gt,
      Bool.false_eq_true, ite_false, add_sub_cancel_left, neg_mul, neg_neg,
      mul_div_cancel_left₀ _ hN, exp_log (div_pos (sub_pos.mpr h) ha),
      mul_div_cancel₀ _ ha.ne']
    ring

private def truncatePath (n : ℕ) : Path → Marks n :=
  Prod.map (fun z i ↦ z i.val) (fun x i ↦ x i.val)

private theorem prefix_measurable (n : ℕ) : Measurable (truncatePath n) :=
  (Measurable.of_eval fun i ↦ measurable_pi_apply i.val).prodMap
    (Measurable.of_eval fun i ↦ measurable_pi_apply i.val)

private theorem prefix_law (n : ℕ) :
    law.map (truncatePath n) = (signProduct n (1 / 2)).prod (product n 1) := by
  have hs : Measurable (fun z : ℕ → Bool ↦ fun i : Fin n ↦ z i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  have hx : Measurable (fun x : ℕ → ℝ ↦ fun i : Fin n ↦ x i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  rw [law, truncatePath, ← Measure.map_prod_map _ _ hs hx, Twopiece4GedPathLaw.prefix_law,
    signs, Measure.map_infinitePi_infinitePi_of_inj Fin.val_injective, Measure.infinitePi_eq_pi]
  rfl

private theorem marked_law (hn : 0 < n) {g : Marks n → E} (hg : Measurable g)
    (hs : ∀ (σ : Equiv.Perm (Fin n)) z, g (z.1 ∘ σ, z.2 ∘ σ) = g z) :
    ((signProduct n (1 / 2)).prod (product n (1 / (n : ℝ)))).map g =
      ((signProduct n (1 / 2)).prod (product n 1)).map
        (g ∘ Prod.map id (arrivals n (1 / (n : ℝ)))) := by
  let _ : IsProbabilityMeasure (signProduct n (1 / 2)) := by unfold signProduct; infer_instance
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (Nat.cast_pos.mpr hn))
  let _ : IsProbabilityMeasure (product n 1) := by unfold product; infer_instance
  let _ : IsProbabilityMeasure (product n (1 / (n : ℝ))) := by unfold product; infer_instance
  have hm := hg.comp (measurable_id.prodMap (arrivals_measurable n (1 / (n : ℝ))))
  ext A hA
  rw [Measure.map_apply hg hA, Measure.map_apply hm hA,
    ← lintegral_indicator_one (hg hA), ← lintegral_indicator_one (hm hA),
    lintegral_prod_symm' _ (by exact measurable_const.indicator (hg hA)),
    lintegral_prod_symm' _ (by exact measurable_const.indicator (hm hA))]
  symm
  apply marked_arrivals_lintegral n (by positivity) (by constructor <;> norm_num)
    ((g ⁻¹' A).indicator (1 : Marks n → ℝ≥0∞)) (measurable_const.indicator (hg hA))
  intro σ z
  have he : (z.1 ∘ σ, z.2 ∘ σ) ∈ g ⁻¹' A ↔ z ∈ g ⁻¹' A :=
    show g (z.1 ∘ σ, z.2 ∘ σ) ∈ A ↔ g z ∈ A by rw [hs]
  by_cases hz : z ∈ g ⁻¹' A
  · rw [indicator_of_mem hz, indicator_of_mem (he.mpr hz)]
    rfl
  · rw [indicator_of_notMem hz, indicator_of_notMem (he.not.mpr hz)]

/-- Symmetric statistics have exactly the same law on the marked race
as on the physical iid sample. -/
theorem iid_law (ha : 0 < a) (s : IIDSample P (uniformLaw (m - a) (m + a))) (hn : 0 < n)
    {f : (Fin n → ℝ) → E} (hf : Measurable f)
    (hs : ∀ (σ : Equiv.Perm (Fin n)) y, f (y ∘ σ) = f y) :
    P.map (fun w ↦ f (fun i ↦ s.obs i.val w)) = law.map (f ∘ obs m a n) := by
  have hw : (m - (m - a)) / (m + a - (m - a)) = 1 / 2 := by
    rw [div_eq_div_iff (by linarith : m + a - (m - a) ≠ 0) (by norm_num : (2 : ℝ) ≠ 0)]
    ring
  have hsample := sampleMarked_law (c := m) (by linarith) (by linarith) s hn
  rw [hw] at hsample
  have hg := hf.comp (decode_measurable m a n)
  have hobs : f ∘ obs m a n =
      ((f ∘ decode m a n) ∘ Prod.map id (arrivals n (1 / (n : ℝ)))) ∘ truncatePath n := by
    funext p
    apply congrArg f
    funext i
    unfold obs radius
    rw [clock_eq]
    rfl
  calc
    _ = P.map ((f ∘ decode m a n) ∘ sampleMarked m s n) :=
      Measure.map_congr ((recover ha s hn).mono fun ω h ↦ congrArg f h)
    _ = _ := by
      rw [← AEMeasurable.map_map_of_aemeasurable hg.aemeasurable
        (sampleMarked_measurable m s n), hsample,
        marked_law hn hg (fun σ z ↦ hs σ (decode m a n z)), hobs,
        ← Measure.map_map (hg.comp (measurable_id.prodMap (arrivals_measurable _ _)))
          (prefix_measurable n), prefix_law]

end Asymptotics.BhattRace

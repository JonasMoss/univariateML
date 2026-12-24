module

public import Asymptotics.Families.FKMLFractionalLocalization
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Interior equations for a competitive global FKML fit

An interior global maximum dominates the truth and is stationary in both
endpoint directions. The proof uses extended log likelihoods.

## Deviations
The density envelopes, local affinity deficit and uniform score path
estimates are hypotheses. The estimator must be a competitive interior
fit in this neighborhood with both endpoint directions free.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.AffinityWindow Asymptotics.Endpoint

namespace Asymptotics.FKMLFractional

variable {t r p x : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem gap_inside (ht : 0 < t) (hr : 0 < r) (hp : p ∈ Ioo (0 : ℝ) 1) :
    gap t r p ∈ Ioo 0 (1 + t / r) := by
  have h : 0 < 1 - p := sub_pos.mpr hp.2
  have h1 := Real.rpow_lt_one hp.1.le hp.2 ht
  have h2 := Real.rpow_lt_one h.le (show 1 - p < 1 by linarith [hp.1]) hr
  unfold gap FKMLWindows.opposite
  rw [ite_eq_right hr.ne']
  refine ⟨add_pos (Real.rpow_pos_of_pos hp.1 t) (mul_pos ht (div_pos (by linarith) hr)), ?_⟩
  apply add_lt_add h1
  rw [← mul_div_assoc]
  exact div_lt_div_of_pos_right (by nlinarith [Real.rpow_pos_of_pos h r]) hr

theorem solve_gap (ht : 0 < t) (hr : 0 < r) (hx : x ∈ Ioo 0 (1 + t / r)) :
    ∃ u ∈ Ioo (0 : ℝ) 1, gap t r u = x := by
  have hc : Continuous (gap t r) := by
    unfold gap FKMLWindows.opposite
    simp only [ite_eq_right hr.ne']
    fun_prop (disch := positivity)
  have h0 : gap t r 0 = 0 := by simp [gap, FKMLWindows.opposite, ht.ne', hr.ne']
  have h1 : gap t r 1 = 1 + t / r := by
    simp [gap, FKMLWindows.opposite, hr.ne', div_eq_mul_inv]
  obtain ⟨u, hu, he⟩ := intermediate_value_Icc zero_le_one hc.continuousOn
    (show x ∈ Icc (gap t r 0) (gap t r 1) by rw [h0, h1]; exact Ioo_subset_Icc_self hx)
  refine ⟨u, ⟨hu.1.lt_of_ne ?_, hu.2.lt_of_ne ?_⟩, he⟩
  · rintro rfl
    exact hx.1.ne (h0.symm.trans he)
  · rintro rfl
    exact hx.2.ne (he.symm.trans h1)

theorem truth_pos (ht : 0 < t) (hr : 0 < r) (x : ℝ) :
    0 < densityAt t r x (truth t r) := by
  have h := gap_inside ht hr (inside_mem x)
  simp [densityAt, truth, spanUnits, h.1, h.2, Real.exp_pos]

theorem density_nonneg (t r x : ℝ) (q : Chart) : 0 ≤ densityAt t r x q := by
  unfold densityAt
  dsimp only
  split <;> positivity

def likelihood (s : IIDSample P unitLaw) (t r : ℝ) (n : ℕ) (w : Ω) :=
  extendedTotal s (logL (densityAt t r)) n w

def distance (t r x : ℝ) (q : Chart) := gap t r (inside x) + q.1.1

variable {n : ℕ} {w : Ω} {q : Chart}

theorem supported (ht : 0 < t) (hr : 0 < r) (s : IIDSample P unitLaw)
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q) :
    ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q) := by
  have he : likelihood s t r n w (truth t r) =
      ↑(∑ i ∈ Finset.range n, Real.log (densityAt t r (s.obs i w) (truth t r))) := by
    unfold likelihood extendedTotal
    refine Eq.trans ?_ (map_sum Real.toERealAddHom _ _).symm
    exact Finset.sum_congr rfl fun i _ ↦ ite_eq_right (truth_pos ht hr (s.obs i w)).ne'
  rw [he] at hc
  intro i hi
  by_contra h
  have hz : logL (densityAt t r) (s.obs i w) q = ⊥ := by
    unfold logL densityAt
    exact ite_eq_left (ite_eq_right h)
  unfold likelihood extendedTotal at hc
  rw [← Finset.add_sum_erase _ (fun j ↦ logL (densityAt t r) (s.obs j w) q)
    (Finset.mem_range.mpr hi), hz, EReal.bot_add] at hc
  exact (EReal.bot_lt_coe _).not_ge hc

theorem local_log (s : IIDSample P unitLaw) (a : ℝ → Chart) (ha : ContinuousAt a 0)
    (hf : ∀ i < n, distance t r (s.obs i w) (a 0) ∈ Ioo 0 (spanUnits t r (a 0))) :
    ∀ᶠ z in 𝓝 0, likelihood s t r n w (a z) =
      ↑(∑ i ∈ Finset.range n, endpointLog (a z).2.1 (a z).2.2 (spanUnits t r (a z))
        (distance t r (s.obs i w) (a z)) 0) := by
  have hs : ∀ᶠ z in 𝓝 0, ∀ i ∈ Finset.range n,
      distance t r (s.obs i w) (a z) ∈ Ioo 0 (spanUnits t r (a z)) := by
    apply (Finset.eventually_all _).mpr
    intro i hi
    have hd : ContinuousAt (fun z ↦ distance t r (s.obs i w) (a z)) 0 := by
      unfold distance
      fun_prop
    have hl : ContinuousAt (fun z ↦ spanUnits t r (a z)) 0 := by
      unfold spanUnits
      fun_prop
    have h := hf i (Finset.mem_range.mp hi)
    exact (hd.eventually (lt_mem_nhds h.1)).and (hd.eventually_lt hl h.2)
  filter_upwards [hs] with z hz
  unfold likelihood extendedTotal
  refine Eq.trans ?_ (map_sum Real.toERealAddHom _ _).symm
  apply Finset.sum_congr rfl
  intro i hi
  simp [logL, densityAt, distance, show 0 < gap t r (inside (s.obs i w)) + (a z).1.1
    from (hz i hi).1, show gap t r (inside (s.obs i w)) + (a z).1.1 < spanUnits t r (a z)
    from (hz i hi).2, Real.exp_ne_zero]

theorem peak_along (s : IIDSample P unitLaw) (a : ℝ → Chart) (ha : ContinuousAt a 0)
    (h0 : a 0 = q)
    (hf : ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q))
    (hm : IsLocalMax (likelihood s t r n w) q)
    (l : ℕ → ℝ → ℝ)
    (hl : ∀ i z, endpointLog (a z).2.1 (a z).2.2 (spanUnits t r (a z))
      (distance t r (s.obs i w) (a z)) 0 = l i z) :
    IsLocalMax (fun z ↦ ∑ i ∈ Finset.range n, l i z) 0 := by
  subst q
  have he := local_log s a ha hf
  filter_upwards [he, ha.eventually hm] with z hz h
  change likelihood s t r n w (a z) ≤ likelihood s t r n w (a 0) at h
  rw [hz, he.self_of_nhds, EReal.coe_le_coe_iff] at h
  simpa only [hl] using h

theorem both_scores (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) (hL : 0 < spanUnits t r q)
    (hf : ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q))
    (hm : IsLocalMax (likelihood s t r n w) q)
    {u : ℕ → ℝ} (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1)
    (he : ∀ i < n, gap q.2.1 q.2.2 (u i) =
      (1 + q.2.1 / q.2.2) * distance t r (s.obs i w) q / spanUnits t r q) :
    (∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (u i)) = 0 ∧
    (∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1 (1 - u i)) = 0 := by
  let d := fun i ↦ distance t r (s.obs i w) q
  let L := spanUnits t r q
  constructor
  · apply endpointScore_sum_zero ha hb hL hu he
    apply peak_along s (fun z ↦ ((q.1.1 + z, q.1.2), q.2)) (by fun_prop) (by simp) hf hm
    intro i z
    simp only [endpointLog, distance, spanUnits, add_zero]
    ring_nf
  · have hpeak : IsLocalMax (fun z ↦ ∑ i ∈ Finset.range n,
        rightEndpointLog q.2.1 q.2.2 L (d i) z) 0 := by
      apply peak_along s (fun z ↦ ((q.1.1, q.1.2 + r / t * z), q.2))
        (by fun_prop) (by simp) hf hm
      intro i z
      have h : spanUnits t r ((q.1.1, q.1.2 + r / t * z), q.2) = L + z := by
        unfold L spanUnits
        dsimp
        field_simp
        ring
      rw [h]
      simp [endpointLog, rightEndpointLog, d, distance]
    have hd : HasDerivAt (fun z ↦ ∑ i ∈ Finset.range n,
        rightEndpointLog q.2.1 q.2.2 L (d i) z)
        ((∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1 (1 - u i)) / L) 0 := by
      rw [Finset.sum_div]
      exact HasDerivAt.fun_sum fun i hi ↦ rightEndpointLog_deriv ha hb hL
        (hu i (Finset.mem_range.mp hi)) (he i (Finset.mem_range.mp hi))
    exact (div_eq_zero_iff.mp (hpeak.hasDerivAt_eq_zero hd)).resolve_right hL.ne'

theorem both_slices (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hn : 0 < n) (ha : 0 < q.2.1) (hb : 0 < q.2.2)
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsLocalMax (likelihood s t r n w) q) :
    Slice t r (fun i ↦ (orientedLeft s).obs i w) n q ∧
    Slice r t (fun i ↦ (orientedRight s).obs i w) n (flipSide q) := by
  have hf := supported ht hr s hc
  have hL := (hf 0 hn).1.trans (hf 0 hn).2
  let d := fun i ↦ distance t r (s.obs i w) q
  let L := spanUnits t r q
  have hsol (i) (hi : i < n) : ∃ p ∈ Ioo (0 : ℝ) 1, gap q.2.1 q.2.2 p =
      (1 + q.2.1 / q.2.2) * d i / L := by
    apply solve_gap ha hb
    have hp : 0 < 1 + q.2.1 / q.2.2 := by positivity
    exact ⟨div_pos (mul_pos hp (hf i hi).1) hL, (div_lt_iff₀ hL).mpr
      (mul_lt_mul_of_pos_left (hf i hi).2 hp)⟩
  choose! u hu he using hsol
  obtain ⟨hl, hright⟩ := both_scores s ht hr ha hb hL hf hm hu he
  have hs : spanUnits r t (flipSide q) = r / t * L := by
    simp only [spanUnits, flipSide, L, Prod.fst_swap, Prod.snd_swap]
    field_simp
    ring
  have hd (i) : gap r t ((orientedRight s).obs i w) + (flipSide q).1.1 =
      r / t * (L - d i) := by
    change gap r t (1 - inside (s.obs i w)) + q.1.2 = _
    have h := gap_reflect (p := inside (s.obs i w))
      (d := gap t r (inside (s.obs i w))) ht hr
      (show 0 < 1 + t / r by positivity) (by field_simp)
    rw [h]
    unfold L d spanUnits distance
    field_simp
    ring
  constructor
  · exact ⟨⟨q.2.1, q.2.2, L, u, ha, hb, hL, hu, fun i hi ↦
      ⟨(gap_inside ht hr (inside_mem _)).1, (hf i hi).1⟩, he, hl⟩, rfl, rfl, rfl⟩
  · have hL' : 0 < spanUnits r t (flipSide q) := hs.symm ▸ mul_pos (div_pos hr ht) hL
    refine ⟨⟨q.2.2, q.2.1, _, fun i ↦ 1 - u i, hb, ha, hL', ?_, ?_, ?_, hright⟩,
      rfl, rfl, rfl⟩
    · intro i hi
      exact ⟨sub_pos.mpr (hu i hi).2, sub_lt_self _ (hu i hi).1⟩
    · intro i hi
      have hp := inside_mem (s.obs i w)
      refine ⟨(gap_inside hr ht (p := 1 - inside (s.obs i w))
        ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩).1, ?_⟩
      rw [hd]
      exact mul_pos (div_pos hr ht) (sub_pos.mpr (hf i hi).2)
    · intro i hi
      rw [hd, hs, gap_reflect ha hb hL (he i hi)]
      unfold L
      field_simp

/-- Analytic assumptions on a fixed open neighborhood. -/
structure RegularChart (t r : ℝ) (S : Set Chart) : Prop where
  opened : IsOpen S
  mem : truth t r ∈ S
  shapes : ∀ z ∈ S, 0 < z.2.1 ∧ 0 < z.2.2
  bounded : ∃ R > 0, S ⊆ Metric.ball (truth t r) R
  measurable : ∀ z ∈ S, Measurable (rootRatio (densityAt t r) (truth t r) z)
  integrable : ∀ z ∈ S, Integrable (rootRatio (densityAt t r) (truth t r) z) unitLaw
  affinity : ∃ c > 0, ∀ z ∈ S,
    (∫ x, rootRatio (densityAt t r) (truth t r) z x ∂unitLaw) ≤
      1 - c * ‖z - truth t r‖ ^ 2
  holder : ∃ γ : ℝ, 0 < γ ∧ ∃ g : ℝ → ℝ, (∀ x, 0 ≤ g x) ∧ Measurable g ∧
    Integrable g unitLaw ∧
    ∀ x, ∀ a ∈ S, ∀ b ∈ S, rootRatio (densityAt t r) (truth t r) a x -
      rootRatio (densityAt t r) (truth t r) b x ≤ ‖a - b‖ ^ γ * g x
  left : PathEstimate t r S
  right : PathEstimate r t (flipSide '' S)

def scaledReport (t r : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  ((n : ℝ) ^ t * (Q n w).1.1, (n : ℝ) ^ r * (Q n w).1.2)

/-- Both sides of a maximizing fit satisfy the residual theorem hypotheses. -/
theorem mle_localFits [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {S : Set Chart} (hS : RegularChart t r S)
    (Q : ℕ → Ω → Chart)
    (hmax : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∧
      IsMaxOn (likelihood s t r i.1 i.2) S (Q i.1 i.2)) :
    LocalFits t r (orientedLeft s) (fun n w ↦ (scaledReport t r Q n w).1) ∧
    LocalFits r t (orientedRight s) (fun n w ↦ (scaledReport t r Q n w).2) := by
  have ht' : 0 < t := by linarith [ht.1]
  have hr' : 0 < r := by linarith [hr.1]
  obtain ⟨R, hR, hb⟩ := hS.bounded
  obtain ⟨c, hc, ha⟩ := hS.affinity
  obtain ⟨γ, hγ, g, hg, hgm, hgi, hh⟩ := hS.holder
  obtain ⟨K, hK, hloc⟩ := cover_localize s hR hb hc hγ
    (ae_of_all _ (truth_pos ht' hr')) (fun z _ x ↦ density_nonneg t r x z)
    hS.measurable hS.integrable ha hg hgm hgi (fun x _ ↦ hh x)
  have hout : ∀ᶠ i in highProbability P,
      i.2 ∉ Outside s (densityAt t r) (truth t r) S (K * logWindow i.1) i.1 := by
    simpa only [highProbability_iff, not_not, ofPred_mem_eq] using hloc
  have hfit : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∧
      ‖Q i.1 i.2 - truth t r‖ ≤ K * logWindow i.1 ∧
      Slice t r (fun j ↦ (orientedLeft s).obs j i.2) i.1 (Q i.1 i.2) ∧
      Slice r t (fun j ↦ (orientedRight s).obs j i.2) i.1 (flipSide (Q i.1 i.2)) := by
    filter_upwards [hmax, hout, highProbability_atTop P
      (eventually_gt_atTop 0)] with i hi ho hn
    obtain ⟨hq, hpeak⟩ := hi
    have hm' : IsLocalMax (likelihood s t r i.1 i.2) (Q i.1 i.2) := by
      filter_upwards [hS.opened.mem_nhds hq] with z hz
      exact hpeak hz
    have hc' := hpeak hS.mem
    obtain ⟨h₁, h₂⟩ := hS.shapes _ hq
    refine ⟨hq, ?_, both_slices s ht' hr' hn h₁ h₂ hc' hm'⟩
    exact le_of_not_gt fun h ↦ ho ⟨_, hq, h.le,
      hc'.trans (le_add_of_nonneg_right zero_le_one)⟩
  constructor
  · exact local_transfer ht (orientedLeft s) (fun _ _ ↦ inside_mem _) hS.left Q hK
      (hfit.mono fun _ h ↦ ⟨h.1, h.2.1, h.2.2.1⟩)
  · refine local_transfer hr (orientedRight s) ?_ hS.right
      (fun n w ↦ flipSide (Q n w)) hK ?_
    · intro j w
      have hx := inside_mem (s.obs j w)
      exact ⟨sub_pos.mpr hx.2, sub_lt_self _ hx.1⟩
    filter_upwards [hfit] with i hi
    refine ⟨⟨_, hi.1, rfl⟩, ?_, hi.2.2.2⟩
    simpa only [flipSide, truth, Prod.norm_def, Prod.fst_swap, Prod.snd_swap, Prod.fst_sub,
      Prod.snd_sub, max_comm, max_left_comm, max_assoc] using hi.2.1

theorem mle_endpoints [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {S : Set Chart} (hS : RegularChart t r S)
    (Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)
    (hmax : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∧
      IsMaxOn (likelihood s t r i.1 i.2) S (Q i.1 i.2)) :
    let := poissonLaw_probability (1 / t)
    let := poissonLaw_probability (1 / r)
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / t)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / r)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
    TendstoInDistribution (scaledReport t r Q) atTop id (fun _ ↦ P)
      (((poissonLaw (1 / t)).map (poissonRoot (1 / t))).prod
        ((poissonLaw (1 / r)).map (poissonRoot (1 / r)))) := by
  obtain ⟨hl,hr'⟩ := mle_localFits s ht hr hS Q hmax
  apply fitted_pair s ht hr (scaledReport t r Q) _ hl hr'
  intro n
  unfold scaledReport
  fun_prop

end Asymptotics.FKMLFractional

module

public import Asymptotics.Families.FKMLJointGainOracle
import all Asymptotics.Families.FKMLJointGainOracle
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Endpoint fits under a restriction on the two shapes

Competitiveness against the truth still localizes the full parameter.
Holding the fitted shapes fixed leaves both endpoint perturbations free,
so the two score equations and the canonical gain comparison remain valid.

## Deviations
The restriction must contain the true shapes. The gain evaluates the
estimated endpoints at the true shapes. It excludes movement in the shapes.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.AffinityWindow Asymptotics.Endpoint Asymptotics.Edge Asymptotics.FKMLFractional

namespace Asymptotics.FKMLProfile

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {w : Ω} {q : Chart}

private theorem peak_along (s : IIDSample P unitLaw) (a : ℝ → Chart) (ha : ContinuousAt a 0)
    (h0 : a 0 = q)
    (hf : ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q))
    (hm : IsLocalMax (fun z ↦ likelihood s t r n w (z, q.2)) q.1)
    (hs : ∀ z, (a z).2 = q.2)
    (l : ℕ → ℝ → ℝ)
    (hl : ∀ i z, endpointLog (a z).2.1 (a z).2.2 (spanUnits t r (a z))
      (distance t r (s.obs i w) (a z)) 0 = l i z) :
    IsLocalMax (fun z ↦ ∑ i ∈ Finset.range n, l i z) 0 := by
  subst q
  have he := local_log s a ha hf
  filter_upwards [he, ha.fst.eventually hm] with z hz h
  change likelihood s t r n w ((a z).1,(a 0).2) ≤ likelihood s t r n w (a 0) at h
  rw [← hs z, Prod.mk.eta] at h
  change likelihood s t r n w (a z) ≤ likelihood s t r n w (a 0) at h
  rw [hz, he.self_of_nhds, EReal.coe_le_coe_iff] at h
  simpa only [hl] using h

private theorem both_scores (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) (hL : 0 < spanUnits t r q)
    (hf : ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q))
    (hm : IsLocalMax (fun z ↦ likelihood s t r n w (z, q.2)) q.1)
    {u : ℕ → ℝ} (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1)
    (he : ∀ i < n, gap q.2.1 q.2.2 (u i) =
      (1 + q.2.1 / q.2.2) * distance t r (s.obs i w) q / spanUnits t r q) :
    (∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (u i)) = 0 ∧
    (∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1 (1 - u i)) = 0 := by
  let d := fun i ↦ distance t r (s.obs i w) q
  let L := spanUnits t r q
  constructor
  · apply endpointScore_sum_zero ha hb hL hu he
    apply peak_along s (fun z ↦ ((q.1.1 + z, q.1.2), q.2))
      (by fun_prop) (by simp) hf hm (fun _ ↦ rfl)
    intro i z
    simp only [endpointLog, distance, spanUnits, add_zero]
    ring_nf
  · have hpeak : IsLocalMax (fun z ↦ ∑ i ∈ Finset.range n,
        rightEndpointLog q.2.1 q.2.2 L (d i) z) 0 := by
      apply peak_along s (fun z ↦ ((q.1.1, q.1.2 + r / t * z), q.2))
        (by fun_prop) (by simp) hf hm (fun _ ↦ rfl)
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

private theorem both_slices (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hn : 0 < n) (ha : 0 < q.2.1) (hb : 0 < q.2.2)
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsLocalMax (fun z ↦ likelihood s t r n w (z, q.2)) q.1) :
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

/-- Both sides of a maximizing fit satisfy the residual theorem hypotheses. -/
theorem mle_localFits [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {S : Set Chart} (hS : RegularChart t r S) (C : Set (ℝ × ℝ)) (hc : (t, r) ∈ C)
    (Q : ℕ → Ω → Chart)
    (hmax : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∩ {q | q.2 ∈ C} ∧
      IsMaxOn (likelihood s t r i.1 i.2) (S ∩ {q | q.2 ∈ C}) (Q i.1 i.2)) :
    LocalFits t r (orientedLeft s) (fun n w ↦ (scaledReport t r Q n w).1) ∧
    LocalFits r t (orientedRight s) (fun n w ↦ (scaledReport t r Q n w).2) := by
  have ht' : 0 < t := by linarith [ht.1]
  have hr' : 0 < r := by linarith [hr.1]
  obtain ⟨R, hR, hb⟩ := hS.bounded
  obtain ⟨c, hpos, ha⟩ := hS.affinity
  obtain ⟨γ, hγ, g, hg, hgm, hgi, hh⟩ := hS.holder
  obtain ⟨K, hK, hloc⟩ := cover_localize s hR hb hpos hγ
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
    obtain ⟨⟨hq,hC⟩, hpeak⟩ := hi
    have hm' : IsLocalMax (fun z ↦ likelihood s t r i.1 i.2 (z,(Q i.1 i.2).2))
        (Q i.1 i.2).1 := by
      have hcont : Continuous (fun z : ℝ × ℝ ↦ (z,(Q i.1 i.2).2)) := by fun_prop
      filter_upwards [hcont.continuousAt.eventually (hS.opened.mem_nhds hq)] with z hz
      exact hpeak ⟨hz,hC⟩
    have hc' := hpeak (show truth t r ∈ S ∩ {q : Chart | q.2 ∈ C} from ⟨hS.mem,hc⟩)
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
    {S : Set Chart} (hS : RegularChart t r S) (C : Set (ℝ × ℝ)) (hc : (t, r) ∈ C)
    (Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)
    (hmax : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∩ {q | q.2 ∈ C} ∧
      IsMaxOn (likelihood s t r i.1 i.2) (S ∩ {q | q.2 ∈ C}) (Q i.1 i.2)) :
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
  obtain ⟨hl,hr'⟩ := mle_localFits s ht hr hS C hc Q hmax
  apply fitted_pair s ht hr (scaledReport t r Q) _ hl hr'
  intro n
  unfold scaledReport
  fun_prop

variable [IsProbabilityMeasure P]

theorem mle_gain_oracle (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {S : Set Chart} (hS : RegularChart t r S) (C : Set (ℝ × ℝ)) (hc : (t, r) ∈ C)
    (Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)
    (hmax : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∩ {q | q.2 ∈ C} ∧
      IsMaxOn (likelihood s t r i.1 i.2) (S ∩ {q | q.2 ∈ C}) (Q i.1 i.2)) :
    Tendsto (fun i ↦ fittedGain s t r Q i.1 i.2 - oracleGain s ht hr i.1 i.2)
      (highProbability P) (𝓝 0) := by
  let := poissonLaw_probability (1 / t)
  let := poissonLaw_probability (1 / r)
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / t)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / r)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
  have hbound := boundedInProbability_of_limit (mle_endpoints s ht hr hS C hc Q hm hmax)
  obtain ⟨hL,hR⟩ := split_bound hbound
  obtain ⟨hz,hv⟩ := split_bound (roots_bound s ht hr)
  obtain ⟨hf,hg⟩ := mle_localFits s ht hr hS C hc Q hmax
  have hp (j : ℕ) (w : Ω) : (orientedLeft s).obs j w ∈ Ioo (0:ℝ) 1 := inside_mem _
  have hp' (j : ℕ) (w : Ω) : (orientedRight s).obs j w ∈ Ioo (0:ℝ) 1 :=
    ⟨sub_pos.mpr (hp j w).2,sub_lt_self _ (hp j w).1⟩
  have hl := canonical_loss ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl)
    hp hf hL hz (fun _ hn w ↦ poleFit_spec ⟨by linarith [ht.1],ht.2⟩
      ⟨by linarith [hr.1],hr.2.le⟩ (leftGaps s t r) hn w)
  have hr' := canonical_loss hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl)
    hp' hg hR hv (fun _ hn w ↦ poleFit_spec ⟨by linarith [hr.1],hr.2⟩
      ⟨by linarith [ht.1],ht.2.le⟩ (rightGaps s t r) hn w)
  have herr : Tendsto (fun i ↦ gainError s t r i.1 i.2 (Q i.1 i.2).1.1 (Q i.1 i.2).1.2)
      (highProbability P) (𝓝 0) := by
    have ha := residual ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hf one_pos
    have hb := residual hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hg one_pos
    rw [Metric.tendsto_nhds]
    intro e he
    apply highProbability_of_bounded hbound
    intro R hR
    filter_upwards [ha,hb,gainError_small s ht hr hR he] with i h1 h2 h3
    intro h4
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,max_le_iff] at h4
    rw [Real.dist_eq,sub_zero]
    exact h3 _ _ h4.1 h4.2 h1 h2
  have hh := herr.add (hl.add hr')
  simp only [zero_add] at hh
  refine hh.congr' (Eventually.of_forall fun i ↦ ?_)
  simp only [fittedGain,oracleGain,gainError,scaledReport]
  ring

end Asymptotics.FKMLProfile

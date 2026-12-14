module

public import Asymptotics.Families.ParetoThresholdGlobal
public import Asymptotics.Families.ParetoThresholdRule
public import Asymptotics.Families.ParetoThresholdCurvature
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Physical Pareto fits and local outward shifts

The global rule works on raw observations, irrespective of the true
threshold. Centering at truth is used only for the distributional proof.
On the event of local feasibility a global maximum beats the local trial
and hence is itself strictly feasible. The two fits then agree with
probability tending to one by consistency and strict concavity.

## Deviations

Only the threshold is free. The identification step for the singular
rates uses exact global optima. The local fit and its rate limit are
inputs here and are instantiated separately.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.ParetoThresholdGlobal

open ParetoClanMoving

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : GB2.Parameter}

/-- The selector in this assertion depends only on the held coordinates. -/
theorem global_rule (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    ∀ n, ∃ a : (Fin n → ℝ) → ℝ, Measurable a ∧ ∀ data, a data ∈ univ ∧
      IsMaxOn (fun q ↦ ∑ i, criterion p (data i) q) univ (a data) :=
  exists_rule hp (joint_continuous hp ha)

/-- Attainment holds for every sample size, including tied data. -/
theorem exists_global_fit (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {ν : Measure ℝ} (s : IIDSample P ν) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion p)) univ m := by
  obtain ⟨m, hm⟩ := s.exists_extended_compact_fit (K := univ) (L := criterion p)
    (global_rule hp ha)
  exact ⟨m, tendsto_const_nhds.congr' (Eventually.of_forall fun n ↦ (ae_iff.mp (hm n)).symm)⟩

/-- Shift to distances from the true lower endpoint. -/
@[expose] noncomputable def excesses (t : ℝ) (p : GB2.Parameter)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2)) := by
  have hf : Measurable (fun x : ℝ ↦ x - t) := by fun_prop
  let r := s.mapObservations hf
  have he : (law t (p 3) (p 0) (p 1) (p 2)).map (fun x ↦ x - t) =
      law 0 (p 3) (p 0) (p 1) (p 2) := by
    rw [law_eq_map, law_eq_map, Measure.map_map hf (by fun_prop)]
    simp [Function.comp_def]
  exact ⟨r.obs, r.independent, fun i ↦ he ▸ r.law i⟩

@[expose] noncomputable def outward {n : ℕ} (p : GB2.Parameter) (d : Fin n → ℝ) (v : ℝ) :=
  ∑ i, log (density (-v) (p 3) (p 0) (p 1) (p 2) (d i))

theorem criterion_shift (p : GB2.Parameter) (t d v : ℝ) :
    criterion p (t + d) (t - v) =
      if 0 < d + v then (log (density (-v) (p 3) (p 0) (p 1) (p 2) d) : EReal) else ⊥ := by
  have he : D (t + d) (t - v, p) = density (-v) (p 3) (p 0) (p 1) (p 2) d := by
    simp only [D, density, show t - v < t + d ↔ -v < d by constructor <;> intro <;> linarith,
      show t + d - (t - v) = d - -v by ring]
  rw [criterion, LocalRootExtended.densityLog, he]
  by_cases h : 0 < d + v
  · rw [ite_eq_left h, ite_eq_left (density_pos (by linarith : -v < d))]
  · simp [density, not_lt.mpr (by linarith : d ≤ -v), h]

theorem sum_shift (p : GB2.Parameter) (t : ℝ) {n : ℕ} (d : Fin n → ℝ) (v : ℝ) :
    (∑ i, criterion p (t + d i) (t - v)) =
      if ∀ i, 0 < d i + v then (outward p d v : EReal) else ⊥ := by
  by_cases h : ∀ i, 0 < d i + v
  · rw [ite_eq_left h, outward, Frechet.coe_sum_ereal]
    exact Finset.sum_congr rfl fun i _ ↦ by rw [criterion_shift, ite_eq_left (h i)]
  · rw [ite_eq_right h]
    obtain ⟨i, hi⟩ := not_forall.mp h
    rw [← Finset.add_sum_erase _ _ (Finset.mem_univ i), criterion_shift, ite_eq_right hi,
      EReal.bot_add]

/-- Compare a physical maximizer with any feasible outward shift. -/
theorem dominates (p : GB2.Parameter) (t : ℝ) {n : ℕ} (d : Fin n → ℝ) {x m : ℝ}
    (hx : ∀ i, 0 < d i + x)
    (hm : IsMaxOn (fun q ↦ ∑ i, criterion p (t + d i) q) univ m) :
    (∀ i, 0 < d i + (t - m)) ∧ outward p d x ≤ outward p d (t - m) := by
  have h : (∑ i, criterion p (t + d i) (t - x)) ≤
      ∑ i, criterion p (t + d i) (t - (t - m)) := by
    rw [sub_sub_cancel]
    exact hm (mem_univ _)
  rw [sum_shift, sum_shift, ite_eq_left hx] at h
  split at h
  · exact ⟨by assumption, EReal.coe_le_coe_iff.mp h⟩
  · exact False.elim ((EReal.bot_lt_coe _).not_ge h)

variable [IsProbabilityMeasure P]

/-- Tightness after any diverging deterministic rescaling forces localization. -/
theorem consistent_of_rescaled {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'}
    [IsProbabilityMeasure Q] {X : ℕ → Ω → ℝ} {Z : Ω' → ℝ} {r : ℕ → ℝ}
    (hr : Tendsto r atTop atTop)
    (h : TendstoInDistribution (fun n ω ↦ r n * X n ω) atTop Z (fun _ ↦ P) Q) :
    Consistent P X 0 := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨b, _, hb⟩ := boundedInProbability_of_limit h η hη
  filter_upwards [hb, hr.eventually (eventually_gt_atTop (b / ε)),
    hr.eventually (eventually_ge_atTop 0)] with n hn hne hn0
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change ε ≤ ‖X n ω - 0‖ at hw
  rw [sub_zero] at hw
  change b < ‖r n * X n ω‖
  rw [norm_mul, Real.norm_of_nonneg hn0]
  exact ((div_lt_iff₀ hε).mp hne).trans_le (mul_le_mul_of_nonneg_left hw hn0)

/-- A physical global optimum and a local outward maximum agree, with
the change of sign fixed before applying any normalization. -/
theorem physical_agreement (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω ℝ) (hm : ExactMaximum P (extendedTotal s (criterion p)) univ m)
    {x : ℕ → Ω → ℝ} (hx : Consistent P x 0)
    (hl : Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < (excesses t p s).obs i ω + x n ω) ∧
      IsLocalMax (outward p (fun i : Fin n ↦ (excesses t p s).obs i ω)) (x n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | x n ω ≠ t - m.estimate n ω}) atTop (𝓝 0) := by
  have hy : Consistent P (fun n ω ↦ t - m.estimate n ω) 0 := by
    have h := global_consistent hp ha t s m hm
    rw [Consistent, tendstoInMeasure_iff_dist] at h ⊢
    intro ε hε
    simpa only [Real.dist_eq, sub_zero, abs_sub_comm t] using h ε hε
  apply outward_agreement hp ha (excesses t p s) hx hy hl
  have hb := hl.add (show Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ univ ∧
    IsMaxOn (extendedTotal s (criterion p) n ω) univ (m.estimate n ω))}) atTop (𝓝 0) from hm)
  rw [zero_add] at hb
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hb
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hw
  by_contra h
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at h
  let d (i : Fin n) := (excesses t p s).obs i ω
  have he (i : Fin n) : t + d i = s.obs i ω := by
    change t + (s.obs i ω - t) = _
    ring
  have heq : (fun q ↦ ∑ i, criterion p (t + d i) q) = extendedTotal s (criterion p) n ω := by
    funext q
    simp only [he, extendedTotal]
    exact Fin.sum_univ_eq_sum_range (fun j ↦ criterion p (s.obs j ω) q) n
  exact hw (dominates p t d (x := x n ω) (m := m.estimate n ω) h.1.1 (heq.symm ▸ h.2.2))

/-- A local outward-shift limit implies the reflected law for every
measurable physical global fit. -/
theorem reflected_limit (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω ℝ) (hm : ExactMaximum P (extendedTotal s (criterion p)) univ m)
    {x : ℕ → Ω → ℝ} {r : ℕ → ℝ} (hr : Tendsto r atTop atTop)
    (hl : Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < (excesses t p s).obs i ω + x n ω) ∧
      IsLocalMax (outward p (fun i : Fin n ↦ (excesses t p s).obs i ω)) (x n ω))})
      atTop (𝓝 0))
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → ℝ}
    (hx : TendstoInDistribution (fun n ω ↦ r n * x n ω) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n ω ↦ r n * (m.estimate n ω - t)) atTop
      (fun z ↦ -Z z) (fun _ ↦ P) Q := by
  have he := physical_agreement hp ha t s m hm (consistent_of_rescaled hr hx) hl
  have ht := OneSidedCurvature.transfer he (fun n _ u ↦ r n * u) hx
    (fun n ↦ (measurable_const.mul (measurable_const.sub (m.measurable_estimate n))).aemeasurable)
  simpa only [Function.comp_def, ← mul_neg, neg_sub] using
    ht.continuous_comp (g := fun u : ℝ ↦ -u) continuous_neg

end Asymptotics.ParetoThresholdGlobal
end

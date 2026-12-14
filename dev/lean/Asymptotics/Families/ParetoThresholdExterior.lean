module

public import Asymptotics.Families.ParetoClanMovingLaw
public import Asymptotics.Families.LocalRootDensityRatio
public import Asymptotics.Confine.Restriction
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Global comparison for a free Pareto threshold

An integrable true log density and uniform decay at large excess are
enough to confine a shift fit. A very negative shift sends every excess
into the tail. A very positive feasible shift would put every observation
in the tail at truth, contradicting the same empirical lower bound.

## Deviations

Only the threshold varies. The Pareto criterion has value minus infinity
at contact. This is the physical convention for lower exponent above one.
The comparison concerns an exterior interval and leaves identification
on the compact interval to a separate theorem.
-/

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform exclusion of distant shifts by the true log density. -/
theorem exteriorGap_of_shift_tail {ν : Measure ℝ} (s : IIDSample P ν)
    {t : ℝ} {L : ℝ → ℝ → EReal} {f : ℝ → ℝ}
    (hm : Measurable f) (hi : Integrable f ν)
    (ht : ∀ᵐ x ∂ν, t < x ∧ L x t = (f x : EReal))
    (hs : ∀ x m, x ≤ m → L x m = ⊥)
    (hb : ∀ b : ℝ, ∃ R : ℝ, 0 < R ∧ ∀ x m, R < x - m → L x m ≤ (b : EReal)) :
    ∃ R : ℝ, 0 < R ∧ ExteriorGap P (extendedTotal s L) univ (Icc (t-R) (t+R)) 1 := by
  let b := (∫ x, f x ∂ν) - 2
  obtain ⟨R,hR,hbound⟩ := hb b
  let T := {ω | ∀ i, t < s.obs i ω ∧ L (s.obs i ω) t = (f (s.obs i ω) : EReal)}
  have hT : P Tᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := ht
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  let G (n : ℕ) := {ω | b + 1 < empiricalMean s f n ω}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have h : AEMeasurable (empiricalMean s f n) P :=
        (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
          (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
      exact nullMeasurableSet_lt aemeasurable_const h
    filter_upwards [s.empiricalMean_tendsto_ae hm hi] with ω hω
    exact hω.eventually (lt_mem_nhds (by unfold b; linarith : b + 1 < ∫ x, f x ∂ν))
  refine ⟨R,hR,fun n ↦ if 0 < n then G n ∩ T else ∅,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    rw [ite_eq_left hn, compl_inter]
    exact (measure_union_le _ _).trans_eq (by rw [hT,add_zero])
  intro n ω hω m hm'
  change ω ∈ (if 0 < n then G n ∩ T else ∅) at hω
  split_ifs at hω with hn
  swap
  · exact False.elim hω
  refine ⟨t,⟨by linarith,by linarith⟩,?_⟩
  have hn' : 0 < (n : ℝ) := by positivity
  have he : ∀ i, L (s.obs i ω) t = (f (s.obs i ω) : EReal) := fun i ↦ (hω.2 i).2
  have htruth : extendedTotal s L n ω t =
      ((∑ i ∈ Finset.range n, f (s.obs i ω) : ℝ) : EReal) := by
    unfold extendedTotal
    simp_rw [he]
    exact (map_sum Real.toERealAddHom (fun i ↦ f (s.obs i ω)) (Finset.range n)).symm
  have hlow : b + 1 < empiricalMean s f n ω := hω.1
  rw [empiricalMean, smul_eq_mul, lt_inv_mul_iff₀ hn'] at hlow
  have hsmall : ∀ q : ℝ, (∀ i ∈ Finset.range n, R < s.obs i ω - q) →
      extendedTotal s L n ω q + (((n : ℝ)*1 : ℝ) : EReal) < extendedTotal s L n ω t := by
    intro q hq
    have hle : extendedTotal s L n ω q ≤ (((n : ℝ)*b : ℝ) : EReal) := by
      calc
        _ ≤ ∑ _i ∈ Finset.range n, (b : EReal) :=
          Finset.sum_le_sum fun i hi ↦ hbound _ _ (hq i hi)
        _ = Real.toERealAddHom ((n : ℝ)*b) := by
          change ∑ _i ∈ Finset.range n, Real.toERealAddHom b = _
          rw [← map_sum Real.toERealAddHom (fun _ : ℕ ↦ b)]
          simp
    apply lt_of_le_of_lt (add_le_add hle le_rfl)
    rw [htruth, ← EReal.coe_add, ← mul_add]
    exact EReal.coe_lt_coe_iff.mpr hlow
  by_cases hleft : m < t-R
  · exact hsmall m fun i _ ↦ by linarith [(hω.2 i).1]
  have hright : t+R < m := lt_of_not_ge fun h ↦ hm'.2 ⟨not_lt.mp hleft,h⟩
  by_cases hfeas : ∀ i ∈ Finset.range n, m < s.obs i ω
  · have h := hsmall t fun i hi ↦ by linarith [hfeas i hi]
    rw [htruth, ← EReal.coe_add, EReal.coe_lt_coe_iff] at h
    linarith
  push Not at hfeas
  obtain ⟨i,hi,hx⟩ := hfeas
  rw [htruth, extendedTotal, ← Finset.add_sum_erase _ _ hi, hs _ _ hx,
    EReal.bot_add, EReal.bot_add]
  exact EReal.bot_lt_coe _

namespace ParetoThresholdGlobal

open ParetoClanMoving

theorem truth_log_integrable {p : GB2.Parameter} (hp : p ∈ GB2.domain) (t : ℝ) :
    Integrable (fun x ↦ log (D x (t,p))) (law t (p 3) (p 0) (p 1) (p 2)) := by
  rw [law_eq_map]
  have hm : Measurable (fun x ↦ log (D x (t,p))) :=
    Real.measurable_log.comp (density_measurable t (p 3) (p 0) (p 1) (p 2))
  have hmap : Measurable (fun y : ℝ ↦ t+exp y) := measurable_const.add Real.measurable_exp
  rw [integrable_map_measure hm.aestronglyMeasurable hmap.aemeasurable]
  have hy : Integrable (fun y : ℝ ↦ y) (GB2.law p) :=
    integrable_of_mem_interior_integrableExpSet
      (GB2LogLaw.expSet_interior _ hp.1 hp.2.1 hp.2.2.1)
  apply ((GB2.integrable_logDensity hp hp).sub hy).congr
  filter_upwards [] with y
  change GB2.logDensity y p-y = log (D (t+exp y) (t,p))
  rw [D,density,ite_eq_left (lt_add_of_pos_right _ (exp_pos _)),
    add_sub_cancel_left,log_exp,log_exp]
  rfl

/-- Pareto upper-tail decay in the threshold direction. -/
theorem tail {p : GB2.Parameter} (hp : p ∈ GB2.domain) (b : ℝ) :
    ∃ R : ℝ, 0 < R ∧ ∀ x m, R < x - m →
      LocalRootExtended.densityLog (D x (m,p)) ≤ (b : EReal) := by
  let C := log (p 0) - UnivariateML.Beta.logBeta (p 1,p 2) + p 2 * p 0 * log (p 3)
  refine ⟨exp (max 0 (C-b)),exp_pos _,?_⟩
  intro x m h
  have hxm : 0 < x-m := (exp_pos _).trans h
  have hmx := sub_pos.mp hxm
  have hv := (lt_log_iff_exp_lt hxm).mpr h
  have hv0 := (le_max_left _ _).trans hv.le
  have hd : 0 < D x (m,p) := density_pos hmx
  have he : D x (m,p) ≤ exp C * (x-m)^(-(p 2)*p 0-1) :=
    density_tail_bound hmx hp.2.1 hp.2.2.1
  rw [Real.rpow_def_of_pos hxm, ← exp_add] at he
  rw [LocalRootExtended.densityLog, ite_eq_left hd, EReal.coe_le_coe_iff]
  apply (log_le_log hd he).trans
  rw [log_exp]
  have hnn := mul_nonneg (mul_pos hp.2.2.1 hp.1).le hv0
  linarith [(le_max_right _ _).trans hv.le]

/-- At every positive choice of the four fixed parameters, one deterministic
interval suffices for global comparison of all candidate thresholds. -/
theorem exterior {p : GB2.Parameter} (hp : p ∈ GB2.domain) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    ∃ R : ℝ, 0 < R ∧ ExteriorGap P (extendedTotal s
      (fun x m ↦ LocalRootExtended.densityLog (D x (m,p)))) univ (Icc (t-R) (t+R)) 1 := by
  have hm : Measurable (fun x ↦ log (D x (t,p))) :=
    Real.measurable_log.comp (density_measurable t (p 3) (p 0) (p 1) (p 2))
  refine exteriorGap_of_shift_tail s hm (truth_log_integrable hp t) ?_ ?_ (tail hp)
  · have h : ∀ᵐ x ∂law t (p 3) (p 0) (p 1) (p 2), t < x := by
      rw [law_eq_map]
      apply (ae_map_iff (show Measurable (fun y : ℝ ↦ t + exp y) by fun_prop).aemeasurable
        (p := fun x ↦ t < x) measurableSet_Ioi).mpr
      exact ae_of_all _ fun _ ↦ lt_add_of_pos_right _ (exp_pos _)
    filter_upwards [h] with x hx
    exact ⟨hx,ite_eq_left (show 0 < D x (t,p) from density_pos hx)⟩
  · intro x m h
    simp [LocalRootExtended.densityLog,D,density,not_lt.mpr h]

end ParetoThresholdGlobal
end Asymptotics
end

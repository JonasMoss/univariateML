module

public import Asymptotics.Families.GEVFullLimit
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.GEVGlobalLimit
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldChordLAN
import all Asymptotics.Endpoint.UnitLimit

set_option linter.style.header false

/-!
# Unrestricted GEV at the lower bound in reported coordinates

The two endpoint shortfalls agree on the n scale. The remaining
coordinates follow from the projected exponent and distance scale,
including their dependence on each other and on exact contact.

## Deviations

The scale a is positive and all three coefficients are free. The endpoint e
is arbitrary. The endpoint formula outside the negative shape chart
is immaterial since the selected shape converges to minus one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

open Face UnitProfile RealInnerProductSpace Matrix
open UnitScale (depth offset exponent clearance)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {a e : ℝ}

noncomputable def physicalReport (e : ℝ) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (n : ℕ) (w : Ω) : ℝ × ℝ × ℝ × ℝ × ℝ × ℝ × ℝ :=
  let p := M.estimate n w
  let c := offset e s M n w
  (n * Threshold.sampleMin s n w, n * (e - (chart p).1),
    sqrt n * (p.1 - (e - a)), sqrt n * (p.2.1 - a), sqrt n * (p.2.2 + 1),
    c, if c = 0 then 1 else 0)

private noncomputable def recover (a : ℝ) (q : ((ℝ × ℝ × ℝ × ℝ × ℝ) × ℝ) × Param) :=
  let r := q.1.1
  let v := q.1.2
  let g := r.1 - a * v * r.2.2.2.1
  let y := r.2.2.1
  (r.1, g, -v * g - y, y - q.2.2.1 * r.2.1, -q.2.2.2 * r.2.1, r.2.2.2.1, r.2.2.2.2)

omit [IsProbabilityMeasure P] in
private theorem physical_eq (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hn : 0 < n) (w : Ω)
    (hξ : (M.estimate n w).2.2 ≠ 0) :
    physicalReport e s M n w =
      recover a ((report (n * Threshold.sampleMin s n w) (depth M n w)
        (widthError a M n w) (offset e s M n w),
        (sqrt n)⁻¹), (shiftedEstimator e M).estimate n w) := by
  have ht : 0 < sqrt (n : ℝ) := by positivity
  have hg : n * Threshold.sampleMin s n w - a * (sqrt n)⁻¹ * offset e s M n w =
      n * (e - (chart (M.estimate n w)).1) := by
    unfold offset clearance
    field_simp
    ring
  simp only [physicalReport, recover, report, shiftedEstimator, shiftLocation, hg]
  refine Prod.ext rfl (Prod.ext rfl (Prod.ext ?_ (Prod.ext ?_ (Prod.ext ?_ rfl))))
  · simp only [widthError, chart]
    field_simp
    rw [sq_sqrt (by positivity : 0 ≤ (n : ℝ))]
    ring
  · dsimp only [widthError, depth, exponent, chart]
    field_simp
    ring
  dsimp only [depth, exponent, chart]
  field_simp
  ring

theorem physical_limit (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : GlobalFitsAt e s M) :
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    TendstoInDistribution (physicalReport e s M) atTop
      (fun q : ℝ × Nuisance ↦
        let t := max (q.2 1) 0
        let y := q.2 0 + a * cross a * (t - q.2 1)
        (q.1, q.1, -y, y - a * t, t, t, if q.2 1 ≤ 0 then (1 : ℝ) else 0))
      (fun _ ↦ P) ((expMeasure a⁻¹).prod (multivariateGaussian 0 (information a 1)⁻¹)) := by
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  have h := (global_limit ha s M hf).1
  have hv : TendstoInMeasure P (fun (n : ℕ) _ ↦ (sqrt (n : ℝ))⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ (Real.tendsto_sqrt_atTop.comp
        tendsto_natCast_atTop_atTop).inv_tendsto_atTop)
  have hu := h.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g := id) continuous_id hv (fun _ ↦ aemeasurable_const)
  have hfit := UnitScale.consistent ha s (shiftedEstimator e M) Subset.rfl
    (UnitScale.truth_domain ha) (shifted_globalFits e s M hf)
  have hl := hu.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g := recover a) (by unfold recover; fun_prop) hfit
    (fun n ↦ ((shiftedEstimator e M).measurable_estimate n).aemeasurable)
  have hm (n : ℕ) : AEMeasurable (physicalReport e s M n) P := by
    have hr := h.forall_aemeasurable n
    have hμ := ((M.measurable_estimate n).fst.sub_const (e - a)).const_mul (sqrt n)
    have hσ := ((M.measurable_estimate n).snd.fst.sub_const a).const_mul (sqrt n)
    have hξ := ((M.measurable_estimate n).snd.snd.add_const 1).const_mul (sqrt n)
    have hp : Measurable (fun w ↦ n * (e - (chart (M.estimate n w)).1)) := by
      have hM := M.measurable_estimate n
      unfold chart
      fun_prop
    exact hr.fst.prodMk (hp.aemeasurable.prodMk
      (hμ.aemeasurable.prodMk (hσ.aemeasurable.prodMk (hξ.aemeasurable.prodMk hr.snd.snd.snd))))
  refine (limit_of_sub_tendstoInMeasure hl hm ?_).congr
    (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun q ↦ by
      simp [recover, limit, PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply]
      constructor <;> ring)
  have hh : ∀ᶠ nw in highProbability P, (M.estimate nw.1 nw.2).2.2 ≠ 0 := by
    filter_upwards [(highProbability_tendsto hfit).snd_nhds.snd_nhds.eventually
      (Iio_mem_nhds (show (UnitScale.truth a).2.2 < 0 by norm_num))] with nw hx
    exact (show (M.estimate nw.1 nw.2).2.2 < 0 from hx).ne
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (highProbability_iff.mp hh) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono
  intro w hw hgood
  simp only [mem_ofPred_eq, id_eq, physical_eq (e := e) ha s M hn w hgood,
    sub_self, norm_zero] at hw
  exact hε.not_ge hw

end Asymptotics.Endpoint.GEV.UnitFull

end

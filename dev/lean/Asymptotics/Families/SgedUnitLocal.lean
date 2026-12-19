module
public import Asymptotics.Families.SgedUnitEnvelope
import all Asymptotics.Families.SgedReportedChart
public import Asymptotics.Chaining.HalfspaceClamp
public import Asymptotics.Chaining.NormalizedFaceMean
import Mathlib.Analysis.Calculus.ContDiff.WithLp
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix ContDiff
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter law width logDensity density)
open Asymptotics.Chaining
local notation "V" => EuclideanSpace ℝ (Fin 4)

theorem unitCriterion_contDiffAt {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈unitOpen)
    {x : ℝ} (hx : x≠u 0) : ContDiffAt ℝ 1 (unitCriterion p x) u := by
  have hc (i : Fin 4) : ContDiffAt ℝ 1 (fun q : V ↦ q i) u := contDiffAt_piLp_apply 2
  have hn : ContDiffAt ℝ 1 (unitNormalizer p) u := (unitNormalizer_contDiffAt hp hu).of_le (by norm_num)
  rcases lt_or_gt_of_ne hx with hx|hx
  · have h := hn.sub ((hc 1).mul (((hc 0).sub contDiffAt_const).div_const p.2.2.1 |>.rpow (hc 3)
      (div_ne_zero (sub_ne_zero.mpr hx.ne') hp.2.1.ne')))
    apply h.congr_of_eventuallyEq
    filter_upwards [(PiLp.continuous_apply 2 _ 0).continuousAt.eventually (Ioi_mem_nhds hx),
      unitOpen_open.mem_nhds hu] with q hq hD
    simp [unitCriterion,max_eq_left (sub_nonneg.mpr hq.le),max_eq_right (sub_nonpos.mpr hq.le),zero_rpow hD.2.2.ne']
  · have h := hn.sub ((hc 2).mul (((contDiffAt_const.sub (hc 0)).div_const p.2.2.2).rpow (hc 3)
      (div_ne_zero (sub_ne_zero.mpr hx.ne') hp.2.2.ne')))
    apply h.congr_of_eventuallyEq
    filter_upwards [(PiLp.continuous_apply 2 _ 0).continuousAt.eventually (Iio_mem_nhds hx),
      unitOpen_open.mem_nhds hu] with q hq hD
    simp [unitCriterion,max_eq_right (sub_nonpos.mpr hq.le),max_eq_left (sub_nonneg.mpr hq.le),zero_rpow hD.2.2.ne']

theorem unitCriterion_measurable (p : Parameter) (u : V) : Measurable (fun x ↦ unitCriterion p x u) := by
  unfold unitCriterion
  fun_prop

theorem unitCriterion_joint_measurable (p : Parameter) : Measurable (Function.uncurry (unitCriterion p)) := by
  have hG : Measurable (fun u : V ↦ Gamma (1+1/u 3)) := SgedRegular.gamma_measurable.comp (by fun_prop)
  have hW : Measurable (fun u : V ↦ width (unitChart p u)) := by unfold width unitChart;fun_prop
  have hN : Measurable (unitNormalizer p) := hW.log.neg.sub hG.log
  unfold Function.uncurry unitCriterion
  have h₁ : Measurable (fun a : ℝ×V ↦ a.2 1*(max (a.2 0-a.1) 0/p.2.2.1)^(a.2 3)) := by fun_prop
  have h₂ : Measurable (fun a : ℝ×V ↦ a.2 2*(max (a.1-a.2 0) 0/p.2.2.2)^(a.2 3)) := by fun_prop
  exact ((hN.comp measurable_snd).sub h₁).sub h₂

theorem unitCriterion_lip {p : Parameter} (hp : p∈domain) :
    ∃ r>0, r≤1/2 ∧ Metric.closedBall (unitTruth p) r⊆unitOpen ∧
      ∃ M≥1, ∀ x u v, u∈Metric.closedBall (unitTruth p) r → v∈Metric.closedBall (unitTruth p) r →
        u∈unitDomain → v∈unitDomain →
          |unitCriterion p x u-unitCriterion p x v|≤M*(1+|x|)^3*‖u-v‖ := by
  obtain ⟨r,hr,hr2,hball,M,hM,hN⟩ := unitNormalizer_local_lip hp
  let C (w : ℝ) := 1+(2+|p.2.1|)/w
  let A (w : ℝ) := 4*(1+C w)/w+2*(1+(C w)^3)+(C w)^2
  have hA (w : ℝ) (hw : 0<w) : 0≤A w := by dsimp [A,C]; positivity
  refine ⟨r,hr,hr2,hball,M+A p.2.2.1+A p.2.2.2,by linarith [hA _ hp.2.1,hA _ hp.2.2],?_⟩
  intro x u v hu hv huD hvD
  have hL := side_loss_lip hp hr2 true x hu hv huD hvD
  have hR := side_loss_lip hp hr2 false x hu hv huD hvD
  dsimp only at hL hR
  simp only [ite_true,Bool.false_eq_true,ite_false] at hL hR
  change |u 1*(max (u 0-x) 0/p.2.2.1)^(u 3)-v 1*(max (v 0-x) 0/p.2.2.1)^(v 3)|≤
    A p.2.2.1*(1+|x|)^3*‖u-v‖ at hL
  change |u 2*(max (x-u 0) 0/p.2.2.2)^(u 3)-v 2*(max (x-v 0) 0/p.2.2.2)^(v 3)|≤
    A p.2.2.2*(1+|x|)^3*‖u-v‖ at hR
  unfold unitCriterion
  let a := unitNormalizer p u-unitNormalizer p v
  let b := u 1*(max (u 0-x) 0/p.2.2.1)^(u 3)-v 1*(max (v 0-x) 0/p.2.2.1)^(v 3)
  let c := u 2*(max (x-u 0) 0/p.2.2.2)^(u 3)-v 2*(max (x-v 0) 0/p.2.2.2)^(v 3)
  have he : unitNormalizer p u-u 1*(max (u 0-x) 0/p.2.2.1)^(u 3)-u 2*(max (x-u 0) 0/p.2.2.2)^(u 3)-
    (unitNormalizer p v-v 1*(max (v 0-x) 0/p.2.2.1)^(v 3)-v 2*(max (x-v 0) 0/p.2.2.2)^(v 3))=a-b-c := by dsimp [a,b,c]; ring
  rw [he]
  have hX : 1≤(1+|x|)^3 := one_le_pow₀ (by linarith [abs_nonneg x])
  calc
    _ ≤ |a-b|+|c| := abs_sub _ _
    _ ≤ |a|+|b|+|c| := add_le_add_left (abs_sub _ _) _
    _ ≤ M*‖u-v‖+A p.2.2.1*(1+|x|)^3*‖u-v‖+A p.2.2.2*(1+|x|)^3*‖u-v‖ := by
      exact add_le_add (add_le_add (hN u v hu hv) hL) hR
    _ ≤ _ := by
      calc
        _ ≤ M*(1+|x|)^3*‖u-v‖+A p.2.2.1*(1+|x|)^3*‖u-v‖+A p.2.2.2*(1+|x|)^3*‖u-v‖ := by
          gcongr
          simpa using mul_le_mul_of_nonneg_left hX (show 0≤M by linarith)
        _ = _ := by ring
end Asymptotics.SgedSubunit
end

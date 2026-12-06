module

public import Asymptotics.Endpoint.GEVGlobalLimit
import Asymptotics.Reparam.Delta
import Mathlib.Analysis.Calculus.FDeriv.Prod
import Mathlib.Analysis.Calculus.Deriv.Inv
import Mathlib.Analysis.Calculus.FDeriv.Mul

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The ordinary-scale endpoint-chart limit has zero endpoint component. -/
theorem rootN_chart_limit_at {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (rootNError (fun n ω ↦ chart (m.estimate n ω)) (e0,a,α))
      atTop (fun z : PoissonSpace × Nuisance ↦ (0,z.2 0,z.2 1))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹)) := by
  let := poissonLaw_probability α
  let X := mixedErrorAt (a:=a) (α:=α) e0 m
  let r := Edge.scale (coefficient a α) α
  let Φ (z : ℝ × Nuisance) : Param := (0,z.2 0,z.2 1)
  have hX := global_joint_limit_at ha h1 h2 s m hm
  have hΦ : Continuous Φ := by unfold Φ; fun_prop
  have hlim := hX.continuous_comp hΦ
  apply limit_of_sub_tendstoInMeasure hlim
  · intro n
    have hm' := m.measurable_estimate n
    unfold rootNError chart
    exact (by fun_prop : Measurable _).aemeasurable
  · have hT := boundedInProbability_of_limit hX
    have hratio := sqrt_div_edge_scale ha h1 h2
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp only [sub_zero]
    refine tendsto_order.2 ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
    intro η hη
    obtain ⟨R,hR,hRt⟩ := hT η hη
    have hsmall : Tendsto (fun n : ℕ ↦ (Real.sqrt (n:ℝ)/r n)*R) atTop (𝓝 0) := by
      simpa only [mul_zero,zero_mul] using hratio.mul_const R
    filter_upwards [hRt,hsmall.eventually (Iio_mem_nhds hε),eventually_gt_atTop (0:ℕ)] with n hn hs hn0
    refine (measure_mono ?_).trans_lt hn
    intro ω hw
    by_contra! hb
    have hr : 0 < r n := by
      dsimp [r]
      rw [scale_eq ha (by linarith : 0 < α)]
      exact div_pos (Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn0) _) ha
    have hx : r n*|(chart (m.estimate n ω)).1-e0| ≤ R := by
      have hh : ‖(X n ω).1‖ ≤ ‖X n ω‖ := by rw [Prod.norm_def]; exact le_max_left _ _
      have hb' : ‖X n ω‖ ≤ R := le_of_not_gt hb
      have h := hh.trans hb'
      simpa [X,mixedErrorAt,r,Real.norm_eq_abs,abs_mul,abs_of_pos hr] using h
    have he : rootNError (fun n ω ↦ chart (m.estimate n ω)) (e0,a,α) n ω - Φ (X n ω) =
        (Real.sqrt (n:ℝ)*((chart (m.estimate n ω)).1-e0),0,0) := by
      unfold rootNError Φ X mixedErrorAt nuisance
      ext <;> simp
    change ε ≤ ‖rootNError (fun n ω ↦ chart (m.estimate n ω)) (e0,a,α) n ω - Φ (X n ω)‖ at hw
    rw [he,Prod.norm_def,Prod.norm_def] at hw
    simp only [norm_zero,max_self, max_eq_left (norm_nonneg _),Real.norm_eq_abs,abs_mul,
      abs_of_nonneg (Real.sqrt_nonneg _)] at hw
    rw [max_eq_left (by positivity)] at hw
    have hh := mul_le_mul_of_nonneg_left hx (div_nonneg (Real.sqrt_nonneg (n:ℝ)) hr.le)
    have he' : Real.sqrt (n:ℝ)/r n*(r n*|(chart (m.estimate n ω)).1-e0|) =
        Real.sqrt (n:ℝ)*|(chart (m.estimate n ω)).1-e0| := by
      field_simp [hr.ne']
    rw [he'] at hh
    exact (not_lt_of_ge (hw.trans hh)) hs

/-- The differential of the inverse endpoint chart. -/
@[expose] noncomputable def reportedDerivative (a α : ℝ) : Param →L[ℝ] Param :=
  let E := ContinuousLinearMap.fst ℝ ℝ (ℝ × ℝ)
  let A := (ContinuousLinearMap.fst ℝ ℝ ℝ).comp (ContinuousLinearMap.snd ℝ ℝ (ℝ × ℝ))
  let B := (ContinuousLinearMap.snd ℝ ℝ ℝ).comp (ContinuousLinearMap.snd ℝ ℝ (ℝ × ℝ))
  (E-A).prod ((α⁻¹ • A - (a/α^2) • B).prod ((α^2)⁻¹ • B))

theorem reportedDerivative_apply (a α : ℝ) (p : Param) :
    reportedDerivative a α p = (p.1-p.2.1,α⁻¹*p.2.1-(a/α^2)*p.2.2,(α^2)⁻¹*p.2.2) := by
  simp [reportedDerivative]

theorem unchart_derivative {e a α : ℝ} (hα : α ≠ 0) :
    HasFDerivAt unchart (reportedDerivative a α) (e,a,α) := by
  let q : Param := (e,a,α)
  let E := ContinuousLinearMap.fst ℝ ℝ (ℝ × ℝ)
  let A := (ContinuousLinearMap.fst ℝ ℝ ℝ).comp (ContinuousLinearMap.snd ℝ ℝ (ℝ × ℝ))
  let B := (ContinuousLinearMap.snd ℝ ℝ ℝ).comp (ContinuousLinearMap.snd ℝ ℝ (ℝ × ℝ))
  have hE : HasFDerivAt (fun p : Param ↦ p.1) E q := E.hasFDerivAt
  have hA : HasFDerivAt (fun p : Param ↦ p.2.1) A q := A.hasFDerivAt
  have hB : HasFDerivAt (fun p : Param ↦ p.2.2) B q := B.hasFDerivAt
  have hi := (hasDerivAt_inv hα).comp_hasFDerivAt q hB
  have hD := (hE.sub hA).prodMk ((hA.mul hi).prodMk hi.neg)
  convert hD using 1
  · funext p
    simp [unchart,div_eq_mul_inv,Function.comp_def]
  · apply ContinuousLinearMap.ext
    intro p
    rw [reportedDerivative_apply]
    simp [E,A,B,q]
    field_simp [hα] <;> ring

/-- Root-n limit in original location, scale, shape coordinates; the
Gaussian image has rank two because the endpoint converges faster. -/
theorem reported_joint_limit_at {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (rootNError m.estimate (unchart (e0,a,α)))
      atTop (fun z : PoissonSpace × Nuisance ↦
        (-z.2 0,α⁻¹*z.2 0-(a/α^2)*z.2 1,(α^2)⁻¹*z.2 1))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹)) := by
  let := poissonLaw_probability α
  let M : EstimatorSequence Ω Param :=
    ⟨fun n ω ↦ chart (m.estimate n ω),fun n ↦ by
      have h := m.measurable_estimate n
      unfold chart
      fun_prop⟩
  have h := rootN_chart_limit_at ha h1 h2 s m hm
  have hδ := Reparam.delta_method (m:=M) (unchart_derivative (by linarith : α ≠ 0))
    (by unfold unchart; fun_prop) h
  have hδ' : TendstoInDistribution (rootNError (fun n ω ↦ unchart (M.estimate n ω)) (unchart (e0,a,α)))
      atTop (fun z : PoissonSpace × Nuisance ↦
        (-z.2 0,α⁻¹*z.2 0-(a/α^2)*z.2 1,(α^2)⁻¹*z.2 1))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹)) := by
    simpa only [Function.comp_def,reportedDerivative_apply,zero_sub] using hδ
  apply limit_of_sub_tendstoInMeasure hδ'
  · intro n
    exact ((measurable_const (a:=Real.sqrt (n:ℝ))).smul ((m.measurable_estimate n).sub measurable_const)).aemeasurable
  · have hc := consistent_of_rootN_limit (m:=M) h
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp only [sub_zero]
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp hc) α (by linarith))
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hw
    by_contra! hb
    have hs : (m.estimate n ω).2.2 ≠ 0 := by
      intro he
      have he' : (M.estimate n ω).2.2 = 0 := by simp [M,chart,he]
      have hh : α ≤ ‖M.estimate n ω-(e0,a,α)‖ := by
        rw [Prod.norm_def,Prod.norm_def]
        apply (le_max_right _ _).trans' ?_
        apply (le_max_right _ _).trans' ?_
        change α ≤ |(M.estimate n ω).2.2-α|
        rw [he',zero_sub,abs_neg,abs_of_nonneg (by linarith)]
      exact hb hh
    have he := unchart_chart hs
    have he' : unchart (M.estimate n ω) = m.estimate n ω := he
    change ε ≤ ‖rootNError m.estimate (unchart (e0,a,α)) n ω -
      rootNError (fun n ω ↦ unchart (M.estimate n ω)) (unchart (e0,a,α)) n ω‖ at hw
    simp only [rootNError,he',sub_self,norm_zero] at hw
    exact (not_le_of_gt hε) hw


end Asymptotics.Endpoint.GEV

end

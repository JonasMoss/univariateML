module

public import Asymptotics.Families.GB2LayerCommon
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.GB2DoubleParetoLayerDegenerate

noncomputable def residual (v w y : ℝ) := log (1+exp (-|(y-v)/w|))

theorem residual_range (v w y : ℝ) :
    0≤residual v w y ∧ residual v w y≤1 := by
  unfold residual
  have h := GB2LayerCommon.residual_bounds ((y-v)/w)
  exact ⟨h.1,h.2.trans (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _)))⟩

theorem residual_measurable (v w : ℝ) : Measurable (residual v w) := by
  unfold residual
  fun_prop

theorem residual_mean_zero {ν : Measure ℝ} [IsProbabilityMeasure ν] {v : ℝ} (hv : ν {v}=0) :
    Tendsto (fun w : ℝ ↦ ∫ y,residual v w y ∂ν) (𝓝[>] 0) (𝓝 0) := by
  have h := tendsto_integral_filter_of_dominated_convergence (μ:=ν)
    (fun _ : ℝ ↦ (1:ℝ))
    (Eventually.of_forall fun w ↦ (residual_measurable v w).aestronglyMeasurable)
    (Eventually.of_forall fun w ↦ ae_of_all _ fun y ↦ by
      rw [Real.norm_eq_abs,abs_of_nonneg (residual_range v w y).1]
      exact (residual_range v w y).2)
    (integrable_const (1:ℝ)) (f:=fun _ : ℝ ↦ (0:ℝ)) (by
      have hv' : ∀ᵐ y ∂ν,y≠v := by rw [ae_iff]; simpa using hv
      filter_upwards [hv'] with y hy
      exact GB2LayerCommon.doublePareto_residual_ratio hy)
  simpa using h

theorem residual_integrable {ν : Measure ℝ} [IsProbabilityMeasure ν] (v w : ℝ) :
    Integrable (residual v w) ν :=
  (integrable_const (1:ℝ)).mono' (residual_measurable v w).aestronglyMeasurable
    (ae_of_all _ fun y ↦ by
      rw [Real.norm_eq_abs,abs_of_nonneg (residual_range v w y).1]
      exact (residual_range v w y).2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- At the n-width scale the two-sided GB2 smoothing experiment is
degenerate. This is L1 convergence of the actual likelihood increment
at fixed nuisance coordinates, not merely a zero pointwise score. -/
theorem n_width_L1 (s : IIDSample P ν) {v A B L : ℝ} (hv : ν {v}=0)
    (hA : 0<A) (hB : 0<B) (hL : 0<L) :
    let w (n : ℕ) := L/((n:ℝ)+1)
    Tendsto (fun n ↦ ∫ ω, |∑ i ∈ Finset.range n,
      (GB2LogLaw.logDensity v (w n)⁻¹ (A*w n) (B*w n) (s.obs i ω)-
        GB2DoubleParetoEnvelope.limitLog A B v (s.obs i ω))| ∂P) atTop (𝓝 0) := by
  intro w
  have hw (n : ℕ) : 0<w n := by dsimp [w]; positivity
  have hwlim : Tendsto w atTop (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]
    refine ⟨?_,Eventually.of_forall hw⟩
    have h := tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_right atTop (1:ℝ) (tendsto_natCast_atTop_atTop (R:=ℝ)))
    simpa [w,div_eq_mul_inv] using h.const_mul L
  let c (n : ℕ) := GB2DoubleParetoEnvelope.correction (A*w n) (B*w n)
  have hC := (GB2LayerCommon.doublePareto_normalizer_ratio A B).comp hwlim
  have hR := (residual_mean_zero hv).comp hwlim
  let U (n : ℕ) := L*|c n/w n|+(A+B)*L*(∫ y,residual v (w n) y ∂ν)
  have hU : Tendsto U atTop (𝓝 0) := by
    have H := (hC.abs.const_mul L).add (hR.const_mul ((A+B)*L))
    simpa [U,c,Function.comp_def] using H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hU
    (Eventually.of_forall fun n ↦ integral_nonneg fun _ ↦ abs_nonneg _)
  apply Eventually.of_forall
  intro n
  have hNW : (n:ℝ)*w n≤L := by
    dsimp [w]
    have hn : 0<(n:ℝ)+1 := by positivity
    rw [← mul_div_assoc]
    apply (div_le_iff₀ hn).mpr
    nlinarith
  have hEq (y : ℝ) :
      GB2LogLaw.logDensity v (w n)⁻¹ (A*w n) (B*w n) y-
        GB2DoubleParetoEnvelope.limitLog A B v y =
      c n-(A+B)*w n*residual v (w n) y := by
    rw [GB2LayerCommon.doublePareto_split (inv_pos.mpr (hw n)) (mul_pos hA (hw n))
      (mul_pos hB (hw n)),show (w n)⁻¹*(A*w n)=A by field_simp [(hw n).ne'],
      show (w n)⁻¹*(B*w n)=B by field_simp [(hw n).ne'],
      show (w n)⁻¹*(y-v)=(y-v)/w n by ring]
    unfold residual c
    ring
  simp_rw [hEq]
  let F (ω : Ω) := ∑ i ∈ Finset.range n,residual v (w n) (s.obs i ω)
  have hFi : Integrable F P := integrable_finsetSum _ fun i _ ↦
    (s.law i).integrable_comp (residual_integrable (ν:=ν) v (w n))
  have hFnon (ω : Ω) : 0≤F ω := Finset.sum_nonneg fun i _ ↦ (residual_range _ _ _).1
  have hFiEq : (∫ ω,F ω ∂P)=(n:ℝ)*(∫ y,residual v (w n) y ∂ν) := by
    unfold F
    rw [integral_finsetSum _ (fun i _ ↦ (show Integrable (fun ω ↦ residual v (w n) (s.obs i ω)) P from
      (s.law i).integrable_comp (residual_integrable (ν:=ν) v (w n))))]
    calc
      _ = ∑ i ∈ Finset.range n, (∫ y,residual v (w n) y ∂ν) := by
        apply Finset.sum_congr rfl
        intro i _
        exact (s.law i).integral_comp (residual_integrable (ν:=ν) v (w n)).aestronglyMeasurable
      _ = _ := by simp
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  change (∫ ω,|(n:ℝ)*c n-(A+B)*w n*F ω| ∂P)≤U n
  have hdom (ω : Ω) : |(n:ℝ)*c n-(A+B)*w n*F ω|≤
      (n:ℝ)*|c n|+(A+B)*w n*F ω := by
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_of_nonneg (Nat.cast_nonneg _),abs_of_nonneg (show 0≤(A+B)*w n*F ω by exact mul_nonneg (by positivity) (hFnon ω))]
  have hci : Integrable (fun ω ↦ (n:ℝ)*|c n|+(A+B)*w n*F ω) P :=
    (integrable_const _).add (hFi.const_mul _)
  have hi : Integrable (fun ω ↦ |(n:ℝ)*c n-(A+B)*w n*F ω|) P :=
    ((integrable_const _).sub (hFi.const_mul _)).abs
  apply (integral_mono hi hci hdom).trans
  rw [integral_add (integrable_const _) (hFi.const_mul _),integral_const,integral_const_mul,hFiEq]
  simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul]
  unfold U
  have h₁ : (n:ℝ)*|c n|≤L*|c n/w n| := by
    rw [abs_div,abs_of_pos (hw n),← mul_div_assoc]
    apply (le_div_iff₀ (hw n)).mpr
    nlinarith only [mul_le_mul_of_nonneg_right hNW (abs_nonneg (c n))]
  have h₂ : (A+B)*w n*((n:ℝ)*(∫ y,residual v (w n) y ∂ν))≤
      (A+B)*L*(∫ y,residual v (w n) y ∂ν) := by
    have hp : 0≤∫ y,residual v (w n) y ∂ν := integral_nonneg fun y ↦ (residual_range _ _ _).1
    nlinarith only [mul_le_mul_of_nonneg_left hNW (show 0≤(A+B)*(∫ y,residual v (w n) y ∂ν) by positivity)]
  linarith

end Asymptotics.GB2DoubleParetoLayerDegenerate

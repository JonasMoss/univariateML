module

public import Asymptotics.Families.L2PathContinuity
public import Asymptotics.Singular.SkewNormalExpectation
import Mathlib.Analysis.MeanInequalitiesPow

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.Singular.SkewNormal (expQuotient expQuotient_continuousAt expQuotient_identity)
open scoped ENNReal

namespace Asymptotics.Chaining

variable {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]

omit [IsProbabilityMeasure ν] in
private theorem square_integral_tendsto {F : ℝ → X → ℝ} {f : X → ℝ}
    (hf : MemLp f 2 ν) (hF : ∀ᶠ h in 𝓝[≠] (0:ℝ), MemLp (F h) 2 ν)
    (hDiff : Tendsto (fun h ↦ ∫ x,(F h x-f x)^2 ∂ν) (𝓝[≠] 0) (𝓝 0)) :
    Tendsto (fun h ↦ ∫ x,F h x^2 ∂ν) (𝓝[≠] 0) (𝓝 (∫ x,f x^2 ∂ν)) := by
  let E h := fun x ↦ F h x-f x
  let I := ∫ x,f x^2 ∂ν
  have hI : 0≤I := integral_nonneg fun x ↦ sq_nonneg _
  have hL : Tendsto (fun h ↦ ∫ x, E h x*f x ∂ν) (𝓝[≠] 0) (𝓝 0) := by
    have hbound : ∀ᶠ h in 𝓝[≠] (0:ℝ),
        |∫ x,E h x*f x ∂ν|≤sqrt (∫ x,E h x^2 ∂ν)*sqrt I := by
      filter_upwards [hF] with h hh
      have he : MemLp (E h) 2 ν := hh.sub hf
      have h := integral_mul_le_Lp_mul_Lq_of_nonneg (μ := ν)
        (p := 2) (q := 2) (f := fun x ↦ |E h x|) (g := fun x ↦ |f x|)
        (by norm_num [Real.holderConjugate_iff])
        (ae_of_all _ fun _ ↦ abs_nonneg _) (ae_of_all _ fun _ ↦ abs_nonneg _)
        (by simpa [← Real.norm_eq_abs] using he.norm)
        (by simpa [← Real.norm_eq_abs] using hf.norm)
      refine (abs_integral_le_integral_abs).trans ?_
      simp_rw [abs_mul]
      simpa [Real.sqrt_eq_rpow,Real.rpow_natCast,sq_abs,I] using h
    have hlim := (continuous_sqrt.continuousAt.tendsto.comp hDiff).mul_const (sqrt I)
    have hlim' : Tendsto (fun h ↦ sqrt (∫ x,E h x^2 ∂ν)*sqrt I) (𝓝[≠] 0) (𝓝 0) := by
      simpa [E,Function.comp_def] using hlim
    have hA := tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim'
      (Eventually.of_forall fun _ ↦ abs_nonneg _) hbound
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [hA.eventually (Iio_mem_nhds hε)] with h hh
    simpa [Real.dist_eq] using hh
  have h := (hDiff.add (hL.const_mul 2)).const_add I
  have h' : Tendsto (fun h ↦ I+2*(∫ x,E h x*f x ∂ν)+(∫ x,E h x^2 ∂ν))
      (𝓝[≠] 0) (𝓝 I) := by
    simp only [mul_zero,add_zero] at h
    exact h.congr (fun h ↦ by ring)
  apply h'.congr'
  filter_upwards [hF] with h hh
  have he : MemLp (E h) 2 ν := hh.sub hf
  have hprod := he.integrable_mul hf
  have hpoint (x : X) : F h x^2 = f x^2+2*(E h x*f x)+(E h x)^2 := by dsimp [E]; ring
  simp_rw [hpoint]
  have h1 := integral_add (hf.integrable_sq.add (hprod.const_mul (2:ℝ))) he.integrable_sq
  simp only [Pi.add_apply,Pi.mul_apply] at h1
  have h2 := integral_add hf.integrable_sq (hprod.const_mul (2:ℝ))
  simp only [Pi.mul_apply] at h2
  rw [h1,h2,integral_const_mul]

/-- Normalization fixes the population second-order coefficient when the
log contrast is uniformly small and its normalized increment converges
in L2. The score itself need not have a bounded pointwise envelope. -/
theorem normalized_scalar_mean
    (Δ : ℝ → X → ℝ) (f : X → ℝ) (hf : MemLp f 2 ν)
    (hF : ∀ᶠ h in 𝓝[≠] (0:ℝ), MemLp (fun x ↦ Δ h x/h) 2 ν)
    (hDiff : Tendsto (fun h ↦ ∫ x,(Δ h x/h-f x)^2 ∂ν) (𝓝[≠] 0) (𝓝 0))
    (hsmall : ∀ ε>0, ∀ᶠ h in 𝓝[≠] (0:ℝ), ∀ x, |Δ h x|<ε)
    (hnormal : ∀ᶠ h in 𝓝[≠] (0:ℝ), (∫ x,exp (Δ h x) ∂ν)=1) :
    Tendsto (fun h ↦ (∫ x,Δ h x ∂ν)/h^2) (𝓝[≠] 0)
      (𝓝 (-(∫ x,f x^2 ∂ν)/2)) := by
  let F (h : ℝ) (x : X) := Δ h x/h
  let I := ∫ x,f x^2 ∂ν
  have hI : 0≤I := integral_nonneg fun x ↦ sq_nonneg _
  have hnorm := square_integral_tendsto (F := F) hf hF hDiff
  let Q (h : ℝ) := ∫ x, (expQuotient (Δ h x)-1/2)*F h x^2 ∂ν
  have hQ : Tendsto Q (𝓝[≠] 0) (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    have hη : 0<ε/(2*(I+1)) := by positivity
    obtain ⟨δ,hδ,hδq⟩ := Metric.continuousAt_iff.mp expQuotient_continuousAt _ hη
    have hn := hnorm.eventually (Iio_mem_nhds (show I<I+1 by linarith))
    have hnz : ∀ᶠ h : ℝ in 𝓝[≠] 0, h≠0 := self_mem_nhdsWithin
    filter_upwards [hF,hn,hsmall δ hδ,hnz] with h hh hN hsmall' hn0
    have hm (x : X) : |expQuotient (Δ h x)-1/2| < ε/(2*(I+1)) := by
      have h := hδq (show dist (Δ h x) 0 < δ by simpa [Real.dist_eq] using hsmall' x)
      simpa [expQuotient,Real.dist_eq] using h
    have hmeas : AEStronglyMeasurable (fun x ↦ Δ h x) ν := by
      exact ((hh.aestronglyMeasurable.const_mul h).congr (ae_of_all _ fun x ↦ by
        change h*(Δ h x/h)=Δ h x
        field_simp [hn0]))
    have hqm : AEStronglyMeasurable (fun x ↦ expQuotient (Δ h x)-1/2) ν := by
      have he : Measurable expQuotient := by
        unfold expQuotient
        exact Measurable.ite (measurableSet_singleton 0) measurable_const
          (((continuous_exp.measurable.sub_const 1).sub measurable_id).div (measurable_id.pow_const 2))
      exact (he.comp_aemeasurable hmeas.aemeasurable).sub_const _ |>.aestronglyMeasurable
    have hi : Integrable (fun x ↦ (expQuotient (Δ h x)-1/2)*F h x^2) ν :=
      (hh.integrable_sq.const_mul (ε/(2*(I+1)))).mono'
        (hqm.mul (hh.aestronglyMeasurable.pow 2)) (ae_of_all _ fun x ↦ by
          rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (sq_nonneg (F h x))]
          exact mul_le_mul_of_nonneg_right (hm x).le (sq_nonneg _))
    rw [Real.dist_eq,sub_zero]
    calc
      |Q h| ≤ ∫ x, |(expQuotient (Δ h x)-1/2)*F h x^2| ∂ν := abs_integral_le_integral_abs
      _ ≤ ∫ x, (ε/(2*(I+1)))*F h x^2 ∂ν := by
        apply integral_mono hi.abs (hh.integrable_sq.const_mul _)
        intro x
        change |(expQuotient (Δ h x)-1/2)*F h x^2|≤ε/(2*(I+1))*F h x^2
        rw [abs_mul,abs_of_nonneg (sq_nonneg (F h x))]
        exact mul_le_mul_of_nonneg_right (hm x).le (sq_nonneg _)
      _ < ε := by
        rw [integral_const_mul]
        have h := mul_lt_mul_of_pos_left hN hη
        have he : ε/(2*(I+1))*(I+1)=ε/2 := by field_simp
        rw [he] at h
        linarith
  have h := (hQ.add (hnorm.div_const 2)).neg
  have h' : Tendsto (fun h ↦ -(Q h+(∫ x,F h x^2 ∂ν)/2)) (𝓝[≠] 0) (𝓝 (-I/2)) := by
    simpa only [zero_add,neg_div] using h
  apply h'.congr'
  have hnz : ∀ᶠ h : ℝ in 𝓝[≠] 0, h≠0 := self_mem_nhdsWithin
  filter_upwards [hF,hnormal,hnz] with h hh hn hn0
  have hΔ : Integrable (Δ h) ν := by
    apply ((hh.integrable (by norm_num)).const_mul h).congr
    exact ae_of_all _ fun x ↦ by change h*(Δ h x/h)=Δ h x; field_simp
  have hE : Integrable (fun x ↦ exp (Δ h x)) ν := Integrable.of_integral_ne_zero (hn.trans_ne one_ne_zero)
  have heq (x : X) : expQuotient (Δ h x)*F h x^2=(exp (Δ h x)-1-Δ h x)/h^2 := by
    dsimp [F]
    rw [div_pow,← mul_div_assoc,expQuotient_identity]
  have hAi : Integrable (fun x ↦ expQuotient (Δ h x)*F h x^2) ν := by
    simp_rw [heq]
    exact ((hE.sub (integrable_const _)).sub hΔ).div_const _
  have hqeq : Q h = (∫ x,expQuotient (Δ h x)*F h x^2 ∂ν)-(∫ x,F h x^2 ∂ν)/2 := by
    unfold Q
    simp_rw [sub_mul]
    rw [integral_sub hAi (hh.integrable_sq.const_mul _),integral_const_mul]
    ring
  rw [hqeq]
  simp_rw [heq]
  have hi := integral_sub (hE.sub (integrable_const (1:ℝ))) hΔ
  simp only [Pi.sub_apply] at hi
  rw [integral_div,hi,integral_sub hE (integrable_const _),hn,integral_const]
  simp [probReal_univ]
  ring

end Asymptotics.Chaining
end

module

public import Asymptotics.Families.CuspCriticalMean

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.Singular.SkewNormal (expQuotient expQuotient_continuousAt expQuotient_identity)
open scoped ENNReal

namespace Asymptotics.Cusp

variable {X T : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]

/-- The normalization argument does not require a score in L²: any
normalizing rate with a convergent second moment suffices. -/
theorem normalized_contrast_mean {l : Filter T} [l.IsCountablyGenerated]
    (Δ : T → X → ℝ) (r : T → ℝ) (I : ℝ) (hI : 0≤I)
    (hr : ∀ᶠ h in l, r h≠0)
    (hF : ∀ᶠ h in l, MemLp (fun x ↦ Δ h x/r h) 2 ν)
    (hnorm : Tendsto (fun h ↦ ∫ x,(Δ h x/r h)^2 ∂ν) l (𝓝 I))
    (hsmall : ∀ ε>0, ∀ᶠ h in l, ∀ x, |Δ h x|<ε)
    (hnormal : ∀ᶠ h in l, (∫ x,exp (Δ h x) ∂ν)=1) :
    Tendsto (fun h ↦ (∫ x,Δ h x ∂ν)/(r h)^2) l (𝓝 (-I/2)) := by
  let F (h : T) (x : X) := Δ h x/r h
  let Q (h : T) := ∫ x, (expQuotient (Δ h x)-1/2)*F h x^2 ∂ν
  have hQ : Tendsto Q (l) (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    have hη : 0<ε/(2*(I+1)) := by positivity
    obtain ⟨δ,hδ,hδq⟩ := Metric.continuousAt_iff.mp expQuotient_continuousAt _ hη
    have hn := hnorm.eventually (Iio_mem_nhds (show I<I+1 by linarith))
    have hnz : ∀ᶠ h in l, r h ≠ 0 := hr
    filter_upwards [hF,hn,hsmall δ hδ,hnz] with h hh hN hsmall' hn0
    have hm (x : X) : |expQuotient (Δ h x)-1/2| < ε/(2*(I+1)) := by
      have h := hδq (show dist (Δ h x) 0 < δ by simpa [Real.dist_eq] using hsmall' x)
      simpa [expQuotient,Real.dist_eq] using h
    have hmeas : AEStronglyMeasurable (fun x ↦ Δ h x) ν := by
      exact ((hh.aestronglyMeasurable.const_mul (r h)).congr (ae_of_all _ fun x ↦ by
        change r h*(Δ h x/r h)=Δ h x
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
  have h' : Tendsto (fun h ↦ -(Q h+(∫ x,F h x^2 ∂ν)/2)) (l) (𝓝 (-I/2)) := by
    simpa only [zero_add,neg_div] using h
  apply h'.congr'
  have hnz : ∀ᶠ h in l, r h ≠ 0 := hr
  filter_upwards [hF,hnormal,hnz] with h hh hn hn0
  have hΔ : Integrable (Δ h) ν := by
    apply ((hh.integrable (by norm_num)).const_mul (r h)).congr
    exact ae_of_all _ fun x ↦ by change r h*(Δ h x/r h)=Δ h x; field_simp
  have hE : Integrable (fun x ↦ exp (Δ h x)) ν := Integrable.of_integral_ne_zero (hn.trans_ne one_ne_zero)
  have heq (x : X) : expQuotient (Δ h x)*F h x^2=(exp (Δ h x)-1-Δ h x)/(r h)^2 := by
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

end Asymptotics.Cusp
end

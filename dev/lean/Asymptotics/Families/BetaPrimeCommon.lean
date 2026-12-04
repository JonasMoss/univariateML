module

public import Asymptotics.Confine.Basic
import Mathlib.MeasureTheory.Integral.Bochner.Basic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # Compact separation through square-root likelihood ratios

Unlike cross log-likelihood integrability, the square-root density ratio
remains integrable when a beta-prime or GB2 truth is compared to a gamma
face with a thinner tail.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.BetaPrimeCommon

noncomputable section

variable {Ω X Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
  [TopologicalSpace Θ] [SecondCountableTopology Θ] [FirstCountableTopology Θ]

def rootRatio (L : X → Θ → ℝ) (p q : Θ) (x : X) : ℝ :=
  Real.exp ((L x q-L x p)/2)

def surrogate (L : X → Θ → ℝ) (p : Θ) (x : X) (q : Θ) : ℝ :=
  L x p + 2*(rootRatio L p q x-1)

theorem surrogate_truth (L : X → Θ → ℝ) (p : Θ) (x : X) :
    surrogate L p x p = L x p := by simp [surrogate,rootRatio]

theorem log_le_surrogate (L : X → Θ → ℝ) (p q : Θ) (x : X) :
    L x q ≤ surrogate L p x q := by
  have h := Real.add_one_le_exp ((L x q-L x p)/2)
  unfold surrogate rootRatio
  linarith

/-- Strict separation from the square-root ratio, without requiring
the competing log density to be integrable under the truth. -/
theorem rootRatio_integral_lt_one {L : X → Θ → ℝ} {p q : Θ}
    (hi : Integrable (rootRatio L p q) ν)
    (hi₂ : Integrable (fun x ↦ (rootRatio L p q x)^2) ν)
    (hn : (∫ x, (rootRatio L p q x)^2 ∂ν) = 1)
    (hne : ¬ (fun x ↦ L x q) =ᵐ[ν] fun x ↦ L x p) :
    (∫ x, rootRatio L p q x ∂ν) < 1 := by
  let r := rootRatio L p q
  have hsq : Integrable (fun x ↦ (r x-1)^2) ν := by
    have h := (hi₂.sub (hi.const_mul 2)).add (integrable_const (1:ℝ))
    refine h.congr (ae_of_all _ fun x ↦ ?_)
    change r x^2-2*r x+1=(r x-1)^2
    ring
  have hs : (∫ x, (r x-1)^2 ∂ν) = 2-2*(∫ x, r x ∂ν) := by
    have he (x : X) : (r x-1)^2=r x^2-2*r x+1 := by ring
    simp_rw [he]
    have h := integral_add (hi₂.sub (hi.const_mul 2)) (integrable_const (1:ℝ))
    change (∫ x, r x^2-2*r x+1 ∂ν) = _ at h
    rw [h]
    change (∫ x, r x^2-2*r x ∂ν)+(∫ _ : X, (1:ℝ) ∂ν) = _
    have h' := integral_sub hi₂ (hi.const_mul 2)
    change (∫ x, r x^2-2*r x ∂ν) = _ at h'
    rw [h']
    simp only [integral_const,probReal_univ,one_smul]
    rw [show (∫ x, 2*r x ∂ν) = 2*∫ x, r x ∂ν from integral_const_mul _ _]
    change (∫ x, (rootRatio L p q x)^2 ∂ν)-_+1 = _
    rw [hn]
    ring
  have hpos : 0 < ∫ x, (r x-1)^2 ∂ν := by
    apply lt_of_le_of_ne' (integral_nonneg fun x ↦ sq_nonneg _)
    intro hz
    have hae := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun x ↦ sq_nonneg (r x-1)) hsq).mp hz
    apply hne
    filter_upwards [hae] with x hx
    change (r x-1)^2 = 0 at hx
    have hh : r x = 1 := by nlinarith
    change Real.exp ((L x q-L x p)/2) = 1 at hh
    have he := Real.exp_injective (hh.trans Real.exp_zero.symm)
    linarith
  rw [hs] at hpos
  linarith

/-- Compact exclusion using a constant upper log-density bound and an
integrable inverse square root of the truth density. The latter is exactly
integrability of the square root of the truth density against the base
measure. Norm-one likelihood ratios and distinguishability are the only
population comparisons needed, including at density limit faces. -/
theorem compact_excludes_of_rootRatio (sample : IIDSample P ν) {L : X → Θ → ℝ}
    {p : Θ} {K A : Set Θ} (hA : IsCompact A) (hAK : A ⊆ K) (hpK : p ∈ K)
    (hpA : p ∉ A)
    (hm : ∀ q ∈ K, Measurable (fun x ↦ L x q))
    (hti : Integrable (fun x ↦ L x p) ν)
    (hc : ∀ x, ContinuousOn (L x) K)
    {M : ℝ} (hupper : ∀ x q, q ∈ K → L x q ≤ M)
    (hsqrt : Integrable (fun x ↦ Real.exp (-L x p/2)) ν)
    (hNorm : ∀ q ∈ K, Integrable (fun x ↦ Real.exp (L x q-L x p)) ν ∧
      (∫ x, Real.exp (L x q-L x p) ∂ν) = 1)
    (hne : ∀ q ∈ K, q ≠ p → ¬ (fun x ↦ L x q) =ᵐ[ν] fun x ↦ L x p) :
    ∃ δ > 0, Excludes P (meanGap sample L p) A δ := by
  let R := surrogate L p
  let g := fun x ↦ Real.exp (M/2)*Real.exp (-L x p/2)
  have gi : Integrable g ν := hsqrt.const_mul _
  have hgb (x : X) (q : Θ) (hq : q ∈ K) : rootRatio L p q x ≤ g x := by
    unfold rootRatio g
    rw [← Real.exp_add]
    apply Real.exp_le_exp.mpr
    linarith [hupper x q hq]
  have hrmeas (q : Θ) (hq : q ∈ K) : Measurable (rootRatio L p q) := by
    unfold rootRatio
    fun_prop (disch := assumption)
  have hri (q : Θ) (hq : q ∈ K) : Integrable (rootRatio L p q) ν := by
    exact gi.mono' (hrmeas q hq).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by
        rw [Real.norm_eq_abs,abs_of_pos (show 0 < rootRatio L p q x from Real.exp_pos _)]
        exact hgb x q hq)
  have hRm (q : Θ) (hq : q ∈ K) : Measurable (fun x ↦ R x q) := by
    unfold R surrogate
    exact (hm p hpK).add (((hrmeas q hq).sub_const 1).const_mul 2)
  have hRi (q : Θ) (hq : q ∈ K) : Integrable (fun x ↦ R x q) ν :=
    hti.add (((hri q hq).sub (integrable_const 1)).const_mul 2)
  have hRc (x : X) : ContinuousOn (R x) K := by
    unfold R surrogate rootRatio
    exact continuousOn_const.add (((Real.continuous_exp.comp_continuousOn
      (((hc x).sub continuousOn_const).div_const 2)).sub continuousOn_const).const_mul 2)
  have ht : (fun x ↦ R x p) = fun x ↦ L x p := funext (surrogate_truth L p)
  have hgap (q : Θ) (hq : q ∈ K) (hq' : q ≠ p) :
      (∫ x, R x q ∂ν) < ∫ x, R x p ∂ν := by
    have he (x : X) : (rootRatio L p q x)^2 = Real.exp (L x q-L x p) := by
      unfold rootRatio
      rw [← Real.exp_nat_mul]
      congr 1
      push_cast
      ring
    have hi₂ : Integrable (fun x ↦ (rootRatio L p q x)^2) ν := by
      simp_rw [he]; exact (hNorm q hq).1
    have hn : (∫ x, (rootRatio L p q x)^2 ∂ν) = 1 := by
      simp_rw [he]; exact (hNorm q hq).2
    have hh := rootRatio_integral_lt_one (hri q hq) hi₂ hn (hne q hq hq')
    rw [ht]
    change (∫ x, L x p+2*(rootRatio L p q x-1) ∂ν) < _
    have hi := integral_add hti (((hri q hq).sub (integrable_const 1)).const_mul 2)
    change (∫ x, L x p+2*(rootRatio L p q x-1) ∂ν) = _ at hi
    rw [hi]
    change (∫ x, L x p ∂ν)+(∫ x, 2*(rootRatio L p q x-1) ∂ν) < _
    rw [integral_const_mul]
    have hi' := integral_sub (hri q hq) (integrable_const (1:ℝ))
    change (∫ x, rootRatio L p q x-1 ∂ν) = _ at hi'
    rw [hi']
    simp only [integral_const,probReal_univ,one_smul]
    linarith
  obtain ⟨δ,hδ,G,hG,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (hRm p hpK) (hRi p hpK) hRm hRi hRc
    (fun z _ ↦ ⟨univ,fun x ↦ L x p+2*(g x-1),isOpen_univ,mem_univ z,
      hti.add ((gi.sub (integrable_const 1)).const_mul 2),
      ae_of_all _ fun x q hq ↦ by
        change L x p+2*(rootRatio L p q x-1) ≤ _
        linarith [hgb x q hq.1]⟩) hgap
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n ω hw q hq
  have h := hE n ω hw q hq
  have hb : empiricalMean sample (fun x ↦ L x q) n ω ≤
      empiricalMean sample (fun x ↦ R x q) n ω := by
    unfold empiricalMean
    exact mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ log_le_surrogate L p q _) (by positivity)
  unfold meanGap at h ⊢
  rw [ht] at h
  linarith

end
end Asymptotics.BetaPrimeCommon

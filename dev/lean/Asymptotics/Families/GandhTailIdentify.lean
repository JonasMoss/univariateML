module

public import Asymptotics.Families.GandhTailDensity

/-!
# Identifiability with a free Tukey g-and-h exponent

The strictly increasing normal distribution function recovers the quantile
map from the density. Its value and derivative at zero identify median
and scale. Its value at one then identifies the exponent.

## Deviations

Both parameter points have the same skew.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GandhTail

noncomputable section


variable {p q : Param} {g z : ℝ}

def Φ (z : ℝ) := (gaussianReal 0 1).real (Iic z)

theorem Φ_strict : StrictMono Φ := by
  intro a b hab
  have hpos : 0 < (gaussianReal 0 1).real (Ioc a b) := by
    rw [measureReal_def]
    apply ENNReal.toReal_pos _ (measure_ne_top _ _)
    intro hz
    have h := gaussianReal_absolutelyContinuous' 0 one_ne_zero hz
    rw [Real.volume_Ioc, ENNReal.ofReal_eq_zero] at h
    linarith
  have he : Iic b = Iic a ∪ Ioc a b := by
    ext x
    simp only [mem_Iic, mem_union, mem_Ioc]
    grind
  have hd : Disjoint (Iic a) (Ioc a b) := disjoint_left.mpr fun _ h1 h2 ↦ h2.1.not_ge h1
  unfold Φ
  rw [he, measureReal_union hd measurableSet_Ioc]
  exact lt_add_of_pos_right _ hpos

theorem cdf_eq (hp : p ∈ D) (g z : ℝ) :
    (∫ x in Iic (Q g p z), density g p x) = Φ z := by
  have h := change g hp ((Iic (Q g p z)).indicator (1 : ℝ → ℝ))
    (measurable_const.indicator measurableSet_Iic)
  have he : (fun x ↦ density g p x * (Iic (Q g p z)).indicator (1 : ℝ → ℝ) x) =
      (Iic (Q g p z)).indicator (density g p) := by
    ext x
    by_cases hx : x ≤ Q g p z <;> simp [hx]
  rw [he,integral_indicator_one measurableSet_Iic,integral_indicator measurableSet_Iic] at h
  rw [← h,Φ,measureReal_def,measureReal_def]
  change ((gaussianReal 0 1).map (Q g p) (Iic (Q g p z))).toReal = _
  rw [Measure.map_apply (Q_cont p g).measurable measurableSet_Iic,
    show Q g p ⁻¹' Iic (Q g p z) = Iic z by ext y; exact (mono hp g).le_iff_le]

theorem Q_identifies (hp : p ∈ D) (_hq : q ∈ D) (he : Q g q = Q g p) : q = p := by
  have hm : q.1.1 = p.1.1 := by simpa [Q, forward, (Gandh.regular g).center] using congrFun he 0
  have h1 : HasDerivAt (Q g q) (jac (Gandh.shape g) q.1.2 q.2 0) 0 :=
    derivQ g q 0
  have h2 : HasDerivAt (Q g p) (jac (Gandh.shape g) p.1.2 p.2 0) 0 :=
    derivQ g p 0
  rw [he] at h1
  have hs : q.1.2 = p.1.2 := by simpa only [(Gandh.regular g).at_zero] using h1.unique h2
  have h := congrFun he 1
  rw [Q, Q, forward, forward, hm, hs, add_right_inj] at h
  have hb : 0 < (Gandh.shape g).B 1 := (Gandh.regular g).right
  have hl : 0 < (Gandh.shape g).L 1 := by norm_num [Gandh.shape]
  have h' := mul_left_cancel₀ hp.1.ne' (mul_right_cancel₀ hb.ne' h)
  have hk := mul_right_cancel₀ hl.ne' (exp_injective h')
  exact Prod.ext (Prod.ext hm hs) hk

theorem identifiable (hp : p ∈ D) (hq : q ∈ D)
    (he : ∀ᵐ x ∂μ g p, pdf g x q = pdf g x p) : q = p := by
  have h : ∀ᵐ z ∂gaussianReal 0 1, pdf g (Q g p z) q = pdf g (Q g p z) p :=
    ae_of_ae_map (Q_cont p g).measurable.aemeasurable he
  have hv : (fun z ↦ pdf g (Q g p z) q) =ᵐ[volume] (fun z ↦ pdf g (Q g p z) p) :=
    (gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq h
  have hf := Measure.eq_of_ae_eq hv ((cont_x hq g).comp (Q_cont p g))
    ((cont_x hp g).comp (Q_cont p g))
  have hd (x : ℝ) : density g p x ≤ density g q x := by
    by_cases hx : x ∈ range (Q g p)
    · obtain ⟨z, rfl⟩ := hx
      unfold density
      rw [show pdf g (Q g p z) q = pdf g (Q g p z) p from congrFun hf z]
    · have hz : density g p x = 0 := by simp [density,pdf,hx]
      exact hz.trans_le (density_nn _ _ _)
  have hi := integrable_density g hp
  have hj := integrable_density g hq
  have hae : density g q =ᵐ[volume] density g p := by
    have hz : ∫ x, density g q x - density g p x = 0 := by
      rw [integral_sub hj hi,normal g hp,normal g hq,sub_self]
    have hh := (integral_eq_zero_iff_of_nonneg (fun x ↦ sub_nonneg.mpr (hd x)) (hj.sub hi)).mp hz
    exact hh.mono fun _ h' ↦ sub_eq_zero.mp h'
  apply Q_identifies (g := g) hp hq
  funext z
  have hr : Q g p z ∈ range (Q g q) := by
    rw [← pos_iff, show pdf g (Q g p z) q = pdf g (Q g p z) p from congrFun hf z,pdf_eq hp]
    exact exp_pos _
  obtain ⟨y, hy⟩ := hr
  have h' := cdf_eq hq g y
  rw [hy,integral_congr_ae (ae_restrict_of_ae hae),cdf_eq hp] at h'
  exact (Φ_strict.injective h' ▸ hy)

end
end Asymptotics.GandhTail
end

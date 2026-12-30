module

public import Asymptotics.Families.GKTailModel

set_option linter.style.header false

/-!
# Identifiability with a free g-and-k exponent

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

namespace Asymptotics.GKTail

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
    (∫ x in Iic (Q g p z), dens g p x) = Φ z := by
  rw [← integral_indicator measurableSet_Iic, change hp g, Φ,
    ← integral_indicator_one measurableSet_Iic, integral_gaussianReal_eq_integral_smul
      (by norm_num)]
  apply integral_congr_ae
  refine ae_of_all _ fun y ↦ ?_
  dsimp only
  by_cases h : y ≤ z
  · have hh := (mono hp g).monotone h
    rw [indicator_of_mem (mem_Iic.mpr hh), indicator_of_mem (mem_Iic.mpr h),
      pdf hp, smul_eq_mul, Pi.one_apply, mul_one]
  · have hh : ¬ Q g p y ≤ Q g p z := fun hh ↦ h ((mono hp g).le_iff_le.mp hh)
    rw [indicator_of_notMem (show Q g p y ∉ Iic (Q g p z) from hh),
      indicator_of_notMem (show y ∉ Iic z from h), mul_zero, smul_zero]

theorem Q_identifies (hp : p ∈ D) (hq : q ∈ D) (he : Q g q = Q g p) : q = p := by
  have hm : q.1.1 = p.1.1 := by simpa [Q, forward, GK.shape] using congrFun he 0
  have h1 : HasDerivAt (Q g q) (jac (GK.shape g) q.1.2 q.2 0) 0 :=
    (GKConsistency.transport g hq.2).deriv (loc q) 0
  have h2 : HasDerivAt (Q g p) (jac (GK.shape g) p.1.2 p.2 0) 0 :=
    (GKConsistency.transport g hp.2).deriv (loc p) 0
  rw [he] at h1
  have hs : q.1.2 = p.1.2 := by simpa only [(GK.regular g).at_zero] using h1.unique h2
  have h := congrFun he 1
  rw [Q, Q, forward, forward, hm, hs, add_right_inj] at h
  have hb : 0 < (GK.shape g).B 1 := by dsimp [GK.shape]; positivity
  have hl : 0 < (GK.shape g).L 1 := log_pos (by norm_num)
  have h' := mul_left_cancel₀ hp.1.ne' (mul_right_cancel₀ hb.ne' h)
  have hk := mul_right_cancel₀ hl.ne' (exp_injective h')
  exact Prod.ext (Prod.ext hm hs) hk

theorem identifiable (hp : p ∈ D) (hq : q ∈ D)
    (he : ∀ᵐ x ∂μ g p, L g x q = L g x p) : q = p := by
  have h : ∀ᵐ z ∂gaussianReal 0 1, L g (Q g p z) q = L g (Q g p z) p :=
    ae_of_ae_map (Q_cont hp g).measurable.aemeasurable he
  have hv : (fun z ↦ L g (Q g p z) q) =ᵐ[volume] (fun z ↦ L g (Q g p z) p) :=
    (gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq h
  have hd : dens g q = dens g p := by
    have hf := Measure.eq_of_ae_eq hv ((L_cont hq g).comp (Q_cont hp g))
      ((L_cont hp g).comp (Q_cont hp g))
    funext x
    obtain ⟨z, rfl⟩ := surj hp g x
    unfold dens
    rw [show L g (Q g p z) q = L g (Q g p z) p from congrFun hf z]
  apply Q_identifies (g := g) hp hq
  funext z
  obtain ⟨y, hy⟩ := surj hq g (Q g p z)
  have h' := cdf_eq hq g y
  rw [hd, hy, cdf_eq hp] at h'
  exact (Φ_strict.injective h' ▸ hy)

end
end Asymptotics.GKTail
end

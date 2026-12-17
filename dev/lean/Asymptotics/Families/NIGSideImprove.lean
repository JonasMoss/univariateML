module

public import Asymptotics.Families.NIGSideContrast
public import Asymptotics.Families.NIGSideScore
import Mathlib.Analysis.Calculus.LocalExtr.Basic
import Mathlib.Tactic

/-!
# Strict improvement of a side fit

Opening a gap of size `u²` gives an exact linear lower bound in the
signed variable `u` plus a smooth remainder with zero derivative at zero.
Thus a side point cannot maximize even when the tilt is held.

## Deviations

The tilt must be strictly positive in the oriented chart. This excludes
the Cauchy seam.
-/

set_option linter.style.header false
@[expose] public section

open Set Filter Topology Real MeasureTheory
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGSide

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}

theorem improve (s : IIDSample P (law p)) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {v : V} (hv : v ∈ domain) :
    ∃ t > 0, sampleLogLikelihood s NIGDistinctEscape.nigLog n ω (point v 0) <
      sampleLogLikelihood s NIGDistinctEscape.nigLog n ω (point v t) := by
  let c := (n:ℝ)*v 1*sqrt (2*v 0)
  let r := (∑ i ∈ Finset.range n, s.obs i ω) - n*v 2
  let B := fun u : ℝ ↦ sampleLogLikelihood s logDensity n ω (shift v (u^2))
  let F := fun u : ℝ ↦ B u + c*u - u^2*r
  have ha := alpha_pos hv
  have hd := delta_pos hv
  have hc : 0 < c := by unfold c; positivity
  have hs : HasDerivAt (fun u : ℝ ↦ u^2) 0 0 := by
    simpa using! (hasDerivAt_id' (0:ℝ)).pow 2
  have hshift : HasDerivAt (fun u : ℝ ↦ shift v (u^2)) (0:V) 0 := by
    simpa [shift] using (hs.smul_const (EuclideanSpace.single 0 (1:ℝ) : V)).const_add v
  have hB : HasDerivAt B 0 0 := by
    have hx (i : ℕ) : HasDerivAt
        (fun u : ℝ ↦ logDensity (s.obs i ω) (shift v (u^2))) 0 0 := by
      have h := logDensity_deriv (p:=shift v ((0:ℝ)^2)) (shift_mem hv (sq_nonneg _))
        (s.obs i ω)
      simpa only [Function.comp_def,map_zero] using h.comp_hasDerivAt (0:ℝ) hshift
    simpa [B,sampleLogLikelihood] using HasDerivAt.fun_sum (u:=Finset.range n) (fun i _ ↦ hx i)
  have hF : HasDerivAt F c 0 := by
    simpa [F] using! (hB.add ((hasDerivAt_id' (0:ℝ)).const_mul c)).sub (hs.mul_const r)
  by_contra! h
  have hm : IsLocalMax F 0 := by
    apply Eventually.of_forall
    intro u
    by_cases hu : u = 0
    · subst u; exact le_rfl
    have H := h (u^2) (sq_pos_of_ne_zero hu)
    rw [contrast s n ω hv le_rfl, contrast s n ω hv (sq_nonneg u)] at H
    have hl : c*u ≤ (n:ℝ)*v 1*sqrt (u^2*(2*v 0+u^2)) := by
      unfold c
      rw [mul_assoc]
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      rw [Real.sqrt_mul (sq_nonneg _),Real.sqrt_sq_eq_abs,mul_comm]
      exact mul_le_mul_of_nonneg_right (le_abs_self u) (sqrt_nonneg _) |>.trans
        (mul_le_mul_of_nonneg_left (sqrt_le_sqrt (le_add_of_nonneg_right (sq_nonneg u)))
          (abs_nonneg u))
    simp only [F,B,r,ne_eq,zero_pow,OfNat.ofNat_ne_zero,not_false_eq_true,
      mul_zero,zero_mul,add_zero,sub_zero,sqrt_zero] at H ⊢
    exact (sub_le_sub (add_le_add le_rfl hl) le_rfl).trans H
  exact hc.ne' (hF.deriv.symm.trans hm.deriv_eq_zero)

theorem interior {s : IIDSample P (law p)} {U : Submodule ℝ V} {q : Param}
    {n : ℕ} {ω : Ω} (hn : 0 < n) (hq : Wins s U false n ω q) (ha : 0 < q.2.1) :
    |q.2.1| < q.1 := by
  refine lt_of_le_of_ne hq.1.2.1 ?_
  intro he
  have hv : base q ∈ domain := ⟨ha,hq.1.1⟩
  obtain ⟨t,ht,H⟩ := improve s hn ω hv
  have hq0 : gap q = 0 := by rw [gap, ← he,abs_of_pos ha,sub_self]
  have hp0 : point (base q) 0 = q := by rw [← hq0,point_base]
  rw [hp0] at H
  have hf : point (base q) t ∈ feasibleSet p U false := by
    refine ⟨hq.1.1,?_,by rw [base_point]; exact hq.1.2.2.1,by simp⟩
    change |q.2.1| ≤ q.2.1 + t
    rw [abs_of_pos ha]
    exact le_add_of_nonneg_right ht.le
  exact H.not_ge (hq.2 hf)

end Asymptotics.NIGSide

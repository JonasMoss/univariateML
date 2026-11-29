module

public import Mathlib.Analysis.Calculus.Deriv.Polynomial
public import Mathlib.Analysis.SpecialFunctions.PolynomialExp
import Mathlib.Analysis.SpecialFunctions.ExpDeriv
import Mathlib.Analysis.Calculus.LocalExtr.Basic
import Mathlib.Algebra.Polynomial.Roots
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
The supporting comparison is a finite collection of real inequalities.
The theorem leaves the equality decision for transcendental ordinates
outside that reduction.
-/

@[expose] public section

open Set Real Filter Polynomial
open scoped Topology Polynomial

namespace UnivariateML.D8PoissonSupport

/-- The supporting polynomial times an exponential exceeds one somewhere
on the nonnegative ray exactly when it exceeds one at the endpoint or
at a positive root of its critical polynomial. -/
theorem finite_critical_comparison (P : ℝ[X]) (hP : P ≠ 0) (μ : ℝ) :
    let F := fun t : ℝ ↦ exp (μ-t)*P.eval t
    let C := insert 0 {t ∈ Ioi (0 : ℝ) | (P.derivative-P).IsRoot t}
    C.Finite ∧ ((∀ t ≥ 0, F t ≤ 1) ↔ ∀ t ∈ C, F t ≤ 1) := by
  intro F C
  classical
  have hQ : P.derivative-P ≠ 0 := by
    intro h
    have hv := degree_derivative_lt hP
    rw [sub_eq_zero.mp h] at hv
    exact (lt_irrefl _) hv
  have hC : C.Finite := by
    apply Set.Finite.insert
    apply ((P.derivative-P).rootSet_finite ℝ).subset
    intro t ht
    exact (mem_rootSet.mpr ⟨hQ,by simpa [IsRoot.def] using ht.2⟩)
  have hD (t : ℝ) :
      HasDerivAt F (exp (μ-t)*((P.derivative-P).eval t)) t := by
    have H : HasDerivAt (fun t : ℝ ↦ μ-t) (-1) t := by
      exact HasDerivAt.const_sub μ (hasDerivAt_id t)
    convert (H.exp.mul (P.hasDerivAt t)) using 1
    rw [eval_sub]
    ring
  have hLim : Tendsto F atTop (𝓝 0) := by
    have H := (P.tendsto_div_exp_atTop).const_mul (exp μ)
    rw [mul_zero] at H
    apply H.congr
    intro t
    unfold F
    rw [exp_sub]
    ring
  refine ⟨hC,⟨?_,?_⟩⟩
  · intro h t ht
    rcases ht with ht | ht
    · exact h t (ht.symm ▸ le_rfl)
    · exact h t (show 0 < t from ht.1).le
  · intro h t ht
    by_contra! hbad
    obtain ⟨T,hT⟩ := eventually_atTop.mp (hLim.eventually (gt_mem_nhds (zero_lt_one : (0 : ℝ) < 1)))
    let U := max T (t+1)
    have htU : t < U := (lt_add_of_pos_right _ one_pos).trans_le (le_max_right _ _)
    obtain ⟨s,hs,hm⟩ := (isCompact_Icc (a := (0 : ℝ)) (b := U)).exists_isMaxOn
      ⟨t,ht,htU.le⟩ (fun z _ ↦ (hD z).continuousAt.continuousWithinAt)
    have hF : 1 < F s := hbad.trans_le (hm ⟨ht,htU.le⟩)
    have hsU : s < U := by
      refine lt_of_le_of_ne hs.2 (fun he ↦ ?_)
      exact hF.not_ge (he.symm ▸ (show F U < 1 from hT U (le_max_left _ _)).le)
    have hsC : s ∈ C := by
      by_cases hs0 : s = 0
      · exact Or.inl hs0
      · right
        have hpos : 0 < s := lt_of_le_of_ne hs.1 (Ne.symm hs0)
        refine ⟨hpos,?_⟩
        have hzero := (hm.isLocalMax (Icc_mem_nhds hpos hsU)).deriv_eq_zero
        rw [(hD s).deriv] at hzero
        exact (mul_eq_zero.mp hzero).resolve_left (exp_pos _).ne'
    exact hF.not_ge (h s hsC)

end UnivariateML.D8PoissonSupport
end

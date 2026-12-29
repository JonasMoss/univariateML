module

public import Asymptotics.Families.FKMLContactFit
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Tactic

set_option linter.style.header false

/-! # Compact bounds for the normalized opposite shape score

Issue #142. Treat d log d as an independent bounded coordinate to
differentiate uniformly in the two shape-dependent arguments.
-/

@[expose] public section
noncomputable section
open Real Set
namespace Asymptotics.FKMLContact

def normScore (c z d : ℝ) :=
  let h := d/(c+z)
  let l := (d*Real.log d-d*Real.log (c+z))/(c+z)
  (c+z)*(l/(1+z)+(c-1)*(1-h+l)/(1+z)^2)

private def lifted (x : (ℝ × ℝ) × ℝ × ℝ) :=
  let c := x.1.1
  let z := x.1.2
  let d := x.2.1
  let h := d/(c+z)
  let l := (x.2.2-d*Real.log (c+z))/(c+z)
  (c+z)*(l/(1+z)+(c-1)*(1-h+l)/(1+z)^2)

private theorem compact_lift :
    ∃ K : Set ((ℝ × ℝ) × ℝ × ℝ), Convex ℝ K ∧ IsCompact K ∧ ContDiffOn ℝ 1 lifted K ∧
      ∀ c ∈ Icc (1:ℝ) 4, ∀ z ∈ Icc (0:ℝ) 1, ∀ d ∈ Ioc (0:ℝ) 5,
        ((c,z),d,d*log d) ∈ K := by
  obtain ⟨M,hM⟩ := (isCompact_Icc (a:=(0:ℝ)) (b:=5)).exists_bound_of_continuousOn
    Real.continuous_mul_log.continuousOn
  let K := (Icc (1:ℝ) 4 ×ˢ Icc (0:ℝ) 1) ×ˢ Icc (0:ℝ) 5 ×ˢ Icc (-M) M
  refine ⟨K,(convex_Icc _ _ |>.prod (convex_Icc _ _)).prod
    ((convex_Icc _ _).prod (convex_Icc _ _)),
    (isCompact_Icc.prod isCompact_Icc).prod (isCompact_Icc.prod isCompact_Icc),?_,?_⟩
  · intro x hx
    have hc := zero_lt_one.trans_le hx.1.1.1
    have hz := hx.1.2.1
    apply ContDiffAt.contDiffWithinAt
    unfold lifted
    fun_prop (disch := positivity)
  intro c hc z hz d hd
  have hd' : d ∈ Icc (0:ℝ) 5 := ⟨hd.1.le,hd.2⟩
  exact ⟨⟨hc,hz⟩,hd',abs_le.mp (by simpa only [norm_eq_abs] using hM d hd')⟩

theorem normScore_lipschitz :
    ∃ C > (0:ℝ), ∀ c ∈ Icc (1:ℝ) 4, ∀ z ∈ Icc (0:ℝ) 1, ∀ c' ∈ Icc (1:ℝ) 4,
      ∀ z' ∈ Icc (0:ℝ) 1, ∀ d ∈ Ioc (0:ℝ) 5,
        |normScore c z d - normScore c' z' d| ≤ C * (|c-c'| + |z-z'|) := by
  obtain ⟨K,hc,hk,h,hmem⟩ := compact_lift
  obtain ⟨C,hC⟩ := h.exists_lipschitzOnWith one_ne_zero hc hk
  refine ⟨C+1,by positivity,?_⟩
  intro c hc z hz c' hc' z' hz' d hd
  have hh := hC.dist_le_mul _ (hmem c hc z hz d hd) _ (hmem c' hc' z' hz' d hd)
  rw [Real.dist_eq,Prod.dist_eq,dist_self,max_eq_left dist_nonneg,Prod.dist_eq,
    Real.dist_eq,Real.dist_eq] at hh
  exact hh.trans (mul_le_mul (lt_add_one _).le
    (max_le (le_add_of_nonneg_right (abs_nonneg _)) (le_add_of_nonneg_left (abs_nonneg _)))
    (le_max_of_le_left (abs_nonneg _)) (by positivity))

theorem normScore_bound :
    ∃ C > (0:ℝ), ∀ c ∈ Icc (1:ℝ) 4, ∀ z ∈ Icc (0:ℝ) 1, ∀ d ∈ Ioc (0:ℝ) 5,
      |normScore c z d| ≤ C := by
  obtain ⟨K,_,hk,h,hmem⟩ := compact_lift
  obtain ⟨C,hC⟩ := hk.exists_bound_of_continuousOn h.continuousOn
  refine ⟨|C|+1,by positivity,?_⟩
  intro c hc z hz d hd
  have hh := hC _ (hmem c hc z hz d hd)
  rw [norm_eq_abs] at hh
  exact hh.trans ((le_abs_self _).trans (lt_add_one _).le)

end Asymptotics.FKMLContact

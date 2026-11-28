module

public import Mathlib.Topology.Instances.Real.Lemmas

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

namespace UnivariateML.D7SecondOrder

open Set

/-- A uniform error bound for a quadratic approximation in the rescaled
nuisance displacement gives the same error bound on the optimized height.
The maximization adds the square of the linear term divided by twice
the positive information. -/
theorem profiled_error {D : Set ℝ} {f : ℝ → ℝ}
    {F A B c I ε R : ℝ} (hI : 0 < I) (hc : c/I ∈ D)
    (uniform : ∀ t ∈ D, |f t-(F+A*ε+ε^2*(B+c*t-I*t^2/2))| ≤ R) :
    |sSup (f '' D)-(F+A*ε+ε^2*(B+c^2/(2*I)))| ≤ R := by
  let H := F+A*ε+ε^2*(B+c^2/(2*I))
  let Q (t : ℝ) := F+A*ε+ε^2*(B+c*t-I*t^2/2)
  have he (t : ℝ) : Q t = H-(ε^2*I/2)*(t-c/I)^2 := by
    dsimp [Q,H]
    field_simp [hI.ne']
    ring
  have hQ (t : ℝ) : Q t ≤ H := by
    rw [he]
    exact sub_le_self _ (mul_nonneg (by positivity) (sq_nonneg _))
  have hQmax : Q (c/I) = H := by rw [he]; simp
  have hUpper : H+R ∈ upperBounds (f '' D) := by
    rintro _ ⟨t,ht,rfl⟩
    have ht' := (abs_le.mp (uniform t ht)).2
    change f t-Q t ≤ R at ht'
    linarith [hQ t]
  have hB : BddAbove (f '' D) := ⟨H+R,hUpper⟩
  have hlo : -R ≤ sSup (f '' D)-H := by
    have hw := (abs_le.mp (uniform _ hc)).1
    change -R ≤ f (c/I)-Q (c/I) at hw
    rw [hQmax] at hw
    exact hw.trans (sub_le_sub_right (le_csSup hB ⟨_,hc,rfl⟩) H)
  have hhi : sSup (f '' D)-H ≤ R := by
    apply sub_le_iff_le_add.mpr
    rw [add_comm R H]
    exact csSup_le ⟨_,⟨_,hc,rfl⟩⟩ hUpper
  exact abs_le.mpr ⟨hlo,hhi⟩

end UnivariateML.D7SecondOrder
end

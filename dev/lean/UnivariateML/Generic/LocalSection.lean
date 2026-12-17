module

public import Mathlib.Analysis.Calculus.ImplicitContDiff

set_option linter.style.header false

/-! # Solving a perturbation of the identity with parameters -/

public section

open Set Filter Topology

namespace UnivariateML.LocalSection

/-- If the map at parameter zero agrees locally with the identity, a nearby
output can be prescribed by varying its input smoothly with the parameter
and target output. -/
theorem solve {P E : Type} [NormedAddCommGroup P] [NormedSpace ℝ P] [CompleteSpace P]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E]
    (f : P × E → E) (hf : ContDiffAt ℝ 1 f (0, 0))
    (hi : ∀ᶠ y in 𝓝 (0 : E), f (0, y) = y) :
    ∃ g : P × E → E, g (0, 0) = 0 ∧ ContDiffAt ℝ 1 g (0, 0) ∧
      ∀ᶠ z in 𝓝 (0 : P × E), f (z.1, g z) = z.2 := by
  let H : (P × E) × E → E := fun v ↦ f (v.1.1, v.2) - v.1.2
  have hH : ContDiffAt ℝ 1 H 0 :=
    (hf.comp (f := fun v : (P × E) × E ↦ (v.1.1, v.2)) 0
      (contDiffAt_fst.fst.prodMk contDiffAt_snd)).sub contDiffAt_fst.snd
  let i := ContinuousLinearMap.inr ℝ (P × E) E
  have hd : HasFDerivAt id (fderiv ℝ H 0 ∘L i) 0 := by
    have dH := (hH.differentiableAt one_ne_zero).hasFDerivAt
    apply (dH.comp_continuousLinearMap i 0).congr_of_eventuallyEq
    filter_upwards [hi] with y hy
    change y = f (0, y) - 0
    rw [hy, sub_zero]
  have hI : (fderiv ℝ H 0 ∘L i).IsInvertible :=
    ⟨ContinuousLinearEquiv.refl ℝ E, (hasFDerivAt_id _).unique hd⟩
  refine ⟨hH.implicitFunction one_ne_zero hI, hH.implicitFunction_apply_self one_ne_zero hI,
    hH.contDiffAt_implicitFunction one_ne_zero hI, ?_⟩
  filter_upwards [hH.eventually_apply_implicitFunction one_ne_zero hI] with z hz
  change f (z.1, _) - z.2 = f (0, 0) - 0 at hz
  rw [hi.self_of_nhds, sub_zero] at hz
  exact sub_eq_zero.mp hz

end UnivariateML.LocalSection

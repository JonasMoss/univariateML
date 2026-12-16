module

public import Asymptotics.Families.BroadInformation

set_option linter.style.header false

/-! # Differentiating a broad log likelihood in its parameter

Use the Riesz isometry to convert the parameter derivative to a score
and the second derivative to its Jacobian. Joint smoothness away from
the origin gives measurability of both derivatives after clipping.

## Deviations

Only the parameter derivatives are taken at zero observations. There
is no smoothness hypothesis across the clipping point in the data.
-/

@[expose] public section

open Filter MeasureTheory Set Topology RealInnerProductSpace
namespace Asymptotics.ThinEdge.JointCalculus

local notation "E" => JointParam
local notation "D" => fderiv ℝ

noncomputable def riesz : (E →L[ℝ] ℝ) →L[ℝ] E :=
  (InnerProductSpace.toDual ℝ E).symm.toContinuousLinearEquiv.toContinuousLinearMap

noncomputable def score (f : E → ℝ) (q : E) := riesz (D f q)

noncomputable def hess (f : E → ℝ) (q : E) := riesz.comp (D (D f) q)

noncomputable def size (f : E → ℝ) (q : E) := ‖D f q‖ + ‖D (D f) q‖

variable {f g : E → ℝ} {q : E}

theorem size_sub (hf : ContDiffAt ℝ 2 f q) (hg : ContDiffAt ℝ 2 g q) :
    size (f - g) q ≤ size f q + size g q := by
  have he : D (f - g) =ᶠ[𝓝 q] D f - D g := by
    filter_upwards [hf.eventually (by simp), hg.eventually (by simp)] with w hw hw'
    exact fderiv_sub (hw.differentiableAt (by simp)) (hw'.differentiableAt (by simp))
  have df := hf.fderiv_right (m := 1) (by norm_num)
  have dg := hg.fderiv_right (m := 1) (by norm_num)
  unfold size
  rw [he.fderiv_eq, he.eq_of_nhds, Pi.sub_apply,
    fderiv_sub (df.differentiableAt one_ne_zero) (dg.differentiableAt one_ne_zero)]
  exact (add_le_add (norm_sub_le ..) (norm_sub_le ..)).trans_eq (by ring)

theorem size_cont (hf : ContDiffAt ℝ 2 f q) : ContinuousAt (size f) q := by
  have df := hf.fderiv_right (m := 1) (by norm_num)
  exact df.continuousAt.norm.add ((df.fderiv_right (m := 0) (by simp)).continuousAt.norm)

theorem score_norm (f : E → ℝ) (q : E) : ‖score f q‖ = ‖D f q‖ :=
  (InnerProductSpace.toDual ℝ E).symm.norm_map _

theorem hess_le (f : E → ℝ) (q : E) : ‖hess f q‖ ≤ ‖D (D f) q‖ := by
  apply ContinuousLinearMap.opNorm_le_bound _ (norm_nonneg _)
  intro z
  change ‖(InnerProductSpace.toDual ℝ E).symm _‖ ≤ _
  rw [LinearIsometryEquiv.norm_map]
  exact ContinuousLinearMap.le_opNorm _ _

theorem deriv_log (hf : ContDiffAt ℝ 2 f q) :
    HasFDerivAt f (innerSL ℝ (score f q)) q := by
  have he : innerSL ℝ (score f q) = D f q := by
    ext z
    exact InnerProductSpace.toDual_symm_apply (𝕜 := ℝ) (x := z) (y := D f q)
  rw [he]
  exact (hf.differentiableAt (by simp)).hasFDerivAt

theorem deriv_score (hf : ContDiffAt ℝ 2 f q) :
    HasFDerivAt (score f) (hess f q) q :=
  riesz.hasFDerivAt.comp q
    ((hf.fderiv_right (m := 1) (by norm_num)).differentiableAt one_ne_zero).hasFDerivAt

theorem hess_cont (hf : ContDiffAt ℝ 2 f q) : ContinuousAt (hess f) q := by
  have df := hf.fderiv_right (m := 1) (by norm_num)
  exact (ContinuousLinearMap.compL ℝ E (E →L[ℝ] ℝ) E riesz).continuous.continuousAt.comp
    (df.fderiv_right (m := 0) (by simp)).continuousAt

variable {F : ℝ → E → ℝ} {x : ℝ}

private theorem partial_smooth (hf : ContDiffAt ℝ 2 (Function.uncurry F) (x, q)) :
    ContDiffAt ℝ 1 (fun z : ℝ × E ↦ D (F z.1) z.2) (x, q) := by
  apply ContDiffAt.fderiv (f := fun z : ℝ × E ↦ F z.1) (g := Prod.snd) (n := 2)
  · exact hf.comp (f := fun z : (ℝ × E) × E ↦ (z.1.1, z.2)) ((x, q), q) (by fun_prop)
  · fun_prop
  norm_num

theorem score_cont_data (hf : ContDiffAt ℝ 2 (Function.uncurry F) (x, q)) :
    ContinuousAt (fun y ↦ score (F y) q) x := by
  exact riesz.continuous.continuousAt.comp ((partial_smooth hf).continuousAt.comp
    (f := fun y ↦ (y, q)) (by fun_prop))

theorem hess_cont_data (hf : ContDiffAt ℝ 2 (Function.uncurry F) (x, q)) :
    ContinuousAt (fun y ↦ hess (F y) q) x := by
  have hd : ContDiffAt ℝ 0 (fun y ↦ D (D (F y)) q) x :=
    ContDiffAt.fderiv (f := fun y ↦ D (F y)) (g := fun _ ↦ q)
      (partial_smooth hf) contDiffAt_const (by simp)
  exact (ContinuousLinearMap.compL ℝ E (E →L[ℝ] ℝ) E riesz).continuous.continuousAt.comp
    hd.continuousAt

theorem measurable_clipped {Y : Type*} [TopologicalSpace Y] [MeasurableSpace Y] [BorelSpace Y]
    {G : (E → ℝ) → Y} (hc : ∀ x, 0 < x → ContinuousAt (fun y ↦ G (F y)) x) :
    Measurable (fun x ↦ G (F (max x 0))) := by
  have hp : ContinuousOn (fun y ↦ G (F y)) (Ioi 0) :=
    fun y hy ↦ (hc y hy).continuousWithinAt
  convert hp.measurable_piecewise (g := fun _ ↦ G (F 0)) continuousOn_const
    measurableSet_Ioi using 1
  ext x
  by_cases hx : 0 < x
  · simp [hx, max_eq_left hx.le]
  simp [hx, max_eq_right (le_of_not_gt hx)]

end Asymptotics.ThinEdge.JointCalculus

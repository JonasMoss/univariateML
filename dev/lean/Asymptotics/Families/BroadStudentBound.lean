module

public import Asymptotics.Families.BroadInformation

set_option linter.style.header false

/-! # Uniform Student bounds for the gradient and Hessian

Divide the loss by one plus the logarithm of one plus the squared
observation. The resulting function extends smoothly to a compact
square of auxiliary variables, including the limiting point at infinity.
Partial differentiation in the parameter then gives uniform bounds.

## Deviations

The neighborhood depends on the true positive shape. The estimate
concerns only the unnormalized loss in log scale and shape.
-/

public section

open Real Set Filter Topology
namespace Asymptotics.ThinEdge

local notation "E" => JointParam
private abbrev Aux := ℝ × ℝ

private noncomputable def scaledStudent (z : Aux) (p : E) : ℝ :=
  (p 1 + 1) / 2 * (1 - z.1 + z.1 * log (1 - z.2 + z.2 / (exp (p 0) ^ 2 * p 1)))

private theorem partial_smooth {F : Type*} [NormedAddCommGroup F] [NormedSpace ℝ F]
    {f : Aux → E → F} {z : Aux × E} {n : ℕ}
    (h : ContDiffAt ℝ (n + 1 : ℕ) (Function.uncurry f) z) :
    ContDiffAt ℝ n (Function.uncurry (fun u ↦ fderiv ℝ (f u))) z := by
  apply ContDiffAt.fderiv_succ (f := fun u : Aux × E ↦ f u.1) (g := Prod.snd)
    (x₀ := z) _ contDiffAt_snd
  exact h.comp (z, z.2) (contDiffAt_fst.fst.prodMk contDiffAt_snd)

private theorem scaled_smooth {z : Aux × E} (ht : z.1.2 ∈ Icc (0 : ℝ) 1)
    (hp : 0 < z.2 1) : ContDiffAt ℝ 2 (Function.uncurry scaledStudent) z := by
  have hlog : 0 < 1 - z.1.2 + z.1.2 / (exp (z.2 0) ^ 2 * z.2 1) := by
    rcases ht.1.eq_or_lt with he | he
    · rw [← he]
      norm_num
    · exact add_pos_of_nonneg_of_pos (sub_nonneg.mpr ht.2) (by positivity)
  have proj (i : Fin 2) : ContDiffAt ℝ 2 (fun q : Aux × E ↦ q.2 i) z :=
    ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i).contDiff.comp contDiff_snd).contDiffAt
  unfold Function.uncurry scaledStudent
  fun_prop (disch := first | exact hlog.ne' | positivity)

private theorem scaled_bound {v : ℝ} (hv : 0 < v) :
    ∃ C > 0, ∀ᶠ q in 𝓝 (jointPoint v).truth, 0 < q 1 ∧
      ∀ z : Aux, z ∈ Icc (0 : ℝ) 1 ×ˢ Icc (0 : ℝ) 1 →
        ‖fderiv ℝ (scaledStudent z) q‖ + ‖fderiv ℝ (fderiv ℝ (scaledStudent z)) q‖ ≤ C := by
  have hp : ∀ᶠ q in 𝓝 (jointPoint v).truth, 0 < q 1 :=
    (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt.eventually (lt_mem_nhds hv)
  obtain ⟨r, hr, hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp hp
  let K := (Icc (0 : ℝ) 1 ×ˢ Icc (0 : ℝ) 1) ×ˢ Metric.closedBall (jointPoint v).truth r
  have hK : IsCompact K :=
    (isCompact_Icc.prod isCompact_Icc).prod (isCompact_closedBall _ _)
  let F (z : Aux × E) := ‖fderiv ℝ (scaledStudent z.1) z.2‖ +
    ‖fderiv ℝ (fderiv ℝ (scaledStudent z.1)) z.2‖
  have hc : ContinuousOn F K := by
    intro z hz
    have h₁ := partial_smooth (n := 1) (scaled_smooth (z := z) hz.1.2 (hsub hz.2))
    have h₂ := partial_smooth (n := 0) h₁
    exact (h₁.continuousAt.norm.add h₂.continuousAt.norm).continuousWithinAt
  obtain ⟨C, hC⟩ := hK.exists_bound_of_continuousOn hc
  refine ⟨max 1 C, lt_of_lt_of_le one_pos (le_max_left _ _), ?_⟩
  filter_upwards [Metric.closedBall_mem_nhds (jointPoint v).truth hr] with q hq
  refine ⟨hsub hq, fun z hz ↦ ?_⟩
  exact (le_abs_self (F (z, q))).trans ((hC (z, q) ⟨hz, hq⟩).trans (le_max_right _ _))

private theorem scaled_eq (x : ℝ) {p : E} (hp : 0 < p 1) :
    stuPhi (p 1) (x / exp (p 0)) = (1 + log (1 + x ^ 2)) *
      scaledStudent ((1 + log (1 + x ^ 2))⁻¹, x ^ 2 / (1 + x ^ 2)) p := by
  have hl : 0 ≤ log (1 + x ^ 2) := log_nonneg (le_add_of_nonneg_right (sq_nonneg x))
  have he : 1 - x ^ 2 / (1 + x ^ 2) + x ^ 2 / (1 + x ^ 2) / (exp (p 0) ^ 2 * p 1) =
      (1 + (x / exp (p 0)) ^ 2 / p 1) / (1 + x ^ 2) := by
    field_simp
    ring
  simp only [stuPhi, scaledStudent, he, log_div (by positivity :
    1 + (x / exp (p 0)) ^ 2 / p 1 ≠ 0) (by positivity : 1 + x ^ 2 ≠ 0)]
  field_simp
  ring

theorem student_kernel_bound {v : ℝ} (hv : 0 < v) :
    ∃ C > 0, ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x : ℝ, 0 ≤ x →
      ‖fderiv ℝ (fun p : E ↦ stuPhi (p 1) (x / exp (p 0))) q‖ +
      ‖fderiv ℝ (fderiv ℝ (fun p : E ↦ stuPhi (p 1) (x / exp (p 0)))) q‖ ≤
        C * (1 + log (1 + x ^ 2)) := by
  obtain ⟨C, hC, hbound⟩ := scaled_bound hv
  refine ⟨C, hC, ?_⟩
  filter_upwards [hbound] with q hq x _
  let w := 1 + log (1 + x ^ 2)
  let z : Aux := (w⁻¹, x ^ 2 / (1 + x ^ 2))
  have hw : 1 ≤ w := le_add_of_nonneg_right
    (log_nonneg (le_add_of_nonneg_right (sq_nonneg x)))
  have hw' := zero_lt_one.trans_le hw
  have hz : z ∈ Icc (0 : ℝ) 1 ×ˢ Icc (0 : ℝ) 1 :=
    ⟨⟨(inv_pos.mpr hw').le, inv_le_one_of_one_le₀ hw⟩,
      ⟨by change 0 ≤ x ^ 2 / (1 + x ^ 2); positivity,
        (div_le_one (by positivity : 0 < 1 + x ^ 2)).mpr (le_add_of_nonneg_left one_pos.le)⟩⟩
  have he : (fun p : E ↦ stuPhi (p 1) (x / exp (p 0))) =ᶠ[𝓝 q] w • scaledStudent z := by
    filter_upwards [(PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt.eventually
      (lt_mem_nhds hq.1)] with p hp
    exact scaled_eq x hp
  rw [he.fderiv_eq, (he.fderiv (𝕜 := ℝ)).fderiv_eq,
    fderiv_const_smul_field, fderiv_const_smul_field, Pi.smul_apply, Pi.smul_apply,
    norm_smul, norm_smul, Real.norm_eq_abs, abs_of_pos hw', ← mul_add]
  exact (mul_le_mul_of_nonneg_left (hq.2 z hz) hw'.le).trans_eq (mul_comm w C)

end Asymptotics.ThinEdge

end

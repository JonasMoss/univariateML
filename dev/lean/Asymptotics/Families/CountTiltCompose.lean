module

public import Asymptotics.Families.CountTiltRegular

set_option linter.style.header false

/-! # Smooth changes of parameter in count likelihoods

The two derivatives of a smooth chart are locally bounded. The second
derivative of the chart contributes an additional gradient term, absorbed
by the same latent envelope.

## Deviations

This change of coordinates uses a twice continuously differentiable
map between spaces of the same dimension. Coordinate holds are handled
separately.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory InnerProductSpace RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.CountTilt

noncomputable section

variable {d : ℕ} {θ : V d → V d} {p q : V d}

def D (θ : V d → V d) (q : V d) := (fderiv ℝ θ q).adjoint

def D₂ (θ : V d → V d) := fderiv ℝ (D θ)

def cost (θ : V d → V d) (p : V d) := ‖D θ p‖ ^ 2 + ‖D₂ θ p‖ + 2

def pull (θ : V d → V d) (C : ℝ) (j : Jet (V d)) : Jet (V d) :=
  ⟨j.val ∘ θ,fun q ↦ D θ q (j.grad (θ q)),
    fun q ↦ (D θ q).comp ((j.hess (θ q)).comp (fderiv ℝ θ q)) +
      (D₂ θ q).flip (j.grad (θ q)),
    fun q ↦ C * (j.moment (θ q) + ‖j.grad (θ q)‖),4*C^2*j.bound⟩

theorem D_contDiff (h : ContDiffAt ℝ 2 θ q) : ContDiffAt ℝ 1 (D θ) q := by
  let L : ((V d) →L[ℝ] (V d)) →L[ℝ] (V d) →L[ℝ] (V d) :=
    ContinuousLinearMap.adjoint.toContinuousLinearEquiv.toContinuousLinearMap
  exact L.contDiff.contDiffAt.comp q (h.fderiv_right (by norm_num))

theorem D_norm (θ : V d → V d) (q : V d) : ‖D θ q‖ = ‖fderiv ℝ θ q‖ :=
  ContinuousLinearMap.adjoint.norm_map _

theorem cost_continuousAt (h : ContDiffAt ℝ 2 θ q) : ContinuousAt (cost θ) q :=
  (((D_contDiff h).continuousAt.norm.pow 2).add
    ((D_contDiff h).fderiv_right (m := 0) (by norm_num)).continuousAt.norm).add
    continuousAt_const

variable {a f m B C : ℝ} {g : V d} {H : V d →L[ℝ] V d}

theorem Bounds.change (h : Bounds a f m B g H)
    (hc : ‖D θ q‖ ^ 2 + ‖D₂ θ q‖ + 1 ≤ C) :
    Bounds a f (C * (m + ‖g‖)) (4*C^2*B) (D θ q g)
      ((D θ q).comp (H.comp (fderiv ℝ θ q)) + (D₂ θ q).flip g) := by
  have hC : 1 ≤ C := by linarith [sq_nonneg ‖D θ q‖,norm_nonneg (D₂ θ q)]
  have hC' := zero_le_one.trans hC
  have hD : ‖D θ q‖ ^ 2 ≤ C := by linarith [norm_nonneg (D₂ θ q)]
  have hD' : ‖D₂ θ q‖ ≤ C := by linarith [sq_nonneg ‖D θ q‖]
  have hB := h.nn.trans h.value
  have hB' : B ≤ 4*C^2*B := le_mul_of_one_le_left hB (by nlinarith)
  have hgg := h.first.trans (mul_le_mul_of_nonneg_left h.mle h.nn)
  refine ⟨h.nn,h.value.trans hB',h.ratio.trans (mul_le_mul_of_nonneg_left hB' h.nn),
    mul_nonneg hC' (add_nonneg h.mnn (norm_nonneg _)),?_,?_,?_⟩
  · have h₂ : (m+‖g‖)^2 ≤ 4*f*B := by
      nlinarith only [h.second,hgg,sq_nonneg (m-‖g‖)]
    nlinarith only [mul_le_mul_of_nonneg_left h₂ (sq_nonneg C)]
  · have h₁ := pow_le_pow_left₀ (norm_nonneg _) ((D θ q).le_opNorm g) 2
    rw [mul_pow] at h₁
    have h₂ := mul_le_mul hD h.first (sq_nonneg _) hC'
    nlinarith only [h₁,h₂,mul_nonneg (mul_nonneg h.nn hC') (norm_nonneg g)]
  · refine (norm_add_le ..).trans ?_
    rw [mul_add]
    apply add_le_add
    · apply ((D θ q).opNorm_comp_le _).trans
      apply (mul_le_mul_of_nonneg_left (H.opNorm_comp_le _) (norm_nonneg _)).trans
      rw [← D_norm,show ‖D θ q‖ * (‖H‖ * ‖D θ q‖) = ‖D θ q‖ ^ 2 * ‖H‖ by ring]
      exact mul_le_mul hD h.hess (norm_nonneg _) hC'
    · apply ((D₂ θ q).flip.le_opNorm g).trans
      rw [ContinuousLinearMap.opNorm_flip]
      exact mul_le_mul_of_nonneg_right hD' (norm_nonneg _)

theorem Valid.pull {j : Jet (V d)} {U W : Set (V d)}
    (h : Valid (θ p) U j)
    (hθ : ∀ q ∈ W, θ q ∈ U ∧ ContDiffAt ℝ 2 θ q ∧ ‖D θ q‖ ^ 2 + ‖D₂ θ q‖ + 1 ≤ C) :
    Valid p W (CountTilt.pull θ C j) where
  bd q hq := (h.bd _ (hθ q hq).1).change (hθ q hq).2.2
  dv q hq := by
    obtain ⟨h₁,h₂,_⟩ := hθ q hq
    have he : innerSL ℝ (D θ q (j.grad (θ q))) =
        (innerSL ℝ (j.grad (θ q))).comp (fderiv ℝ θ q) := by
      ext v
      exact ContinuousLinearMap.adjoint_inner_left (fderiv ℝ θ q) v (j.grad (θ q))
    rw [CountTilt.pull,he]
    exact (h.dv _ h₁).comp q (h₂.differentiableAt (by norm_num)).hasFDerivAt
  dg q hq := by
    obtain ⟨h₁,h₂,_⟩ := hθ q hq
    have hd := ((D_contDiff h₂).differentiableAt (by norm_num)).hasFDerivAt
    have hg := (h.dg _ h₁).comp q (h₂.differentiableAt (by norm_num)).hasFDerivAt
    exact hd.clm_apply hg
  ch q hq := by
    obtain ⟨h₁,h₂,_⟩ := hθ q hq
    have hc := (D_contDiff h₂).continuousAt
    have hc₂ : ContinuousAt (D₂ θ) q :=
      ((D_contDiff h₂).fderiv_right (m := 0) (by norm_num)).continuousAt
    have hf := (h₂.fderiv_right (m := 1) (by norm_num)).continuousAt
    have hh := (h.ch _ h₁).comp h₂.continuousAt
    have hg := (h.dg _ h₁).continuousAt.comp h₂.continuousAt
    exact (hc.clm_comp (hh.clm_comp hf)).add
      (((ContinuousLinearMap.flipₗᵢ ℝ (V d) (V d) (V d)).continuous.continuousAt.comp hc₂).clm_apply
        hg)

theorem Regular.change {μ : Measure ℕ} {J : ℕ → Jet (V d)} {U : Set (V d)}
    {ℓ : ℕ → V d → ℝ} (h : Regular μ (θ p) U J ℓ)
    (hθ : ∀ᶠ q in 𝓝 p, ContDiffAt ℝ 2 θ q)
    {W : Set (V d)} (hw : W ∈ 𝓝 p) :
    ∃ S ⊆ W, Regular μ p S (fun n ↦ pull θ (cost θ p) (J n))
      (fun k q ↦ ℓ k (θ q)) := by
  have hc := hθ.self_of_nhds
  have hb : ∀ᶠ q in 𝓝 p, cost θ q < cost θ p + 1 :=
    (cost_continuousAt hc).eventually (gt_mem_nhds (by linarith))
  have hu : ∀ᶠ q in 𝓝 p, θ q ∈ U := hc.continuousAt.eventually (h.openSet.mem_nhds h.mem)
  have hw' : ∀ᶠ q in 𝓝 p, q ∈ W := hw
  obtain ⟨r,hr,hs⟩ := Metric.mem_nhds_iff.mp (hw'.and (hu.and (hθ.and hb)))
  have hS {q : V d} (hq : q ∈ Metric.ball p r) :
      q ∈ W ∧ θ q ∈ U ∧ ContDiffAt ℝ 2 θ q ∧ cost θ q < cost θ p + 1 := hs hq
  refine ⟨Metric.ball p r,fun _ hx ↦ (hS hx).1,Metric.isOpen_ball,Metric.mem_ball_self hr,
    fun n ↦ (h.valid n).pull ?_,fun n q hq ↦ h.pos n _ (hS hq).2.1,
    h.one,h.integrable.const_mul _,fun n q hq ↦ h.equal n _ (hS hq).2.1⟩
  intro q hq
  obtain ⟨_,hu',hc',hb'⟩ := hS hq
  unfold cost at *
  exact ⟨hu',hc',by linarith⟩

end
end Asymptotics.CountTilt
end

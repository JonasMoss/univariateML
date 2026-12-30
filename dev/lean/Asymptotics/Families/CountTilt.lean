module
public import Asymptotics.Local.Gaussian
public import Asymptotics.Held.CoordinateGeneral
public import Asymptotics.Basic.ScoreCovariance
public import Asymptotics.Families.DiscreteCommon
public import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Tactic.FinCases

set_option linter.style.header false
/-! # Uniform local bounds for integrating a latent likelihood

Control the value, gradient and Hessian of a kernel and the ratio to its
central value by weighted squares. These inequalities survive marginalizing
the latent variable and give an integrable envelope for the log Hessian.

## Deviations

The marginalization theorem assumes an open parameter neighborhood,
an integrable latent bound and strictly positive marginal weights there.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory InnerProductSpace RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.CountTilt

noncomputable section

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]

/-- Auxiliary second moment `m` controls both first and second derivatives. -/
structure Bounds (a f m B : ℝ) (g : E) (H : E →L[ℝ] E) : Prop where
  nn : 0 ≤ f
  value : f ≤ B
  ratio : a^2 ≤ f*B
  mnn : 0 ≤ m
  second : m^2 ≤ f*B
  first : ‖g‖^2 ≤ f*m
  hess : ‖H‖ ≤ m

variable {a f m B : ℝ} {g : E} {H : E →L[ℝ] E}

theorem Bounds.mle (h : Bounds a f m B g H) : m ≤ B := by
  have hB := h.nn.trans h.value
  nlinarith [h.second,mul_le_mul_of_nonneg_right h.value hB]

theorem Bounds.gle (h : Bounds a f m B g H) : ‖g‖ ≤ B := by
  have hB := h.nn.trans h.value
  nlinarith [h.first,mul_le_mul h.value h.mle h.mnn hB]

theorem Bounds.scale (h : Bounds a f m B g H) {b : ℝ} (hb : 0 ≤ b) :
    Bounds (b*a) (b*f) (b*m) (b*B) (b • g) (b • H) where
  nn := mul_nonneg hb h.nn
  value := mul_le_mul_of_nonneg_left h.value hb
  ratio := by nlinarith only [mul_le_mul_of_nonneg_left h.ratio (sq_nonneg b)]
  mnn := mul_nonneg hb h.mnn
  second := by nlinarith only [mul_le_mul_of_nonneg_left h.second (sq_nonneg b)]
  first := by
    rw [norm_smul, Real.norm_of_nonneg hb]
    nlinarith only [mul_le_mul_of_nonneg_left h.first (sq_nonneg b)]
  hess := by
    rw [norm_smul, Real.norm_of_nonneg hb]
    exact mul_le_mul_of_nonneg_left h.hess hb

def outer (v : E) : E →L[ℝ] E := (innerSL ℝ v).smulRight v

theorem norm_outer (v : E) : ‖outer v‖ ≤ ‖v‖^2 := by
  apply ContinuousLinearMap.opNorm_le_bound _ (sq_nonneg _)
  intro w
  rw [outer,ContinuousLinearMap.smulRight_apply,norm_smul,innerSL_apply_apply]
  exact (mul_le_mul_of_nonneg_right (norm_inner_le_norm _ _) (norm_nonneg _)).trans_eq (by ring)

theorem Bounds.log_bound (h : Bounds a f m B g H) (ha : 0 < a) (hf : 0 < f) :
    ‖f⁻¹ • g‖^2 ≤ B/a ∧ ‖f⁻¹ • H - outer (f⁻¹ • g)‖ ≤ 2*B/a := by
  have hm : m/f ≤ B/a := by
    rw [div_le_div_iff₀ hf ha]
    nlinarith only [h.ratio,h.second,sq_nonneg (a-m)]
  have hs : ‖f⁻¹ • g‖^2 ≤ B/a := by
    rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hf.le),inv_mul_eq_div]
    apply le_trans _ hm
    rw [div_pow,div_le_div_iff₀ (sq_pos_of_pos hf) hf]
    nlinarith only [mul_le_mul_of_nonneg_right h.first hf.le]
  refine ⟨hs,(norm_sub_le ..).trans ?_⟩
  rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hf.le),inv_mul_eq_div]
  have hH := (div_le_div_of_nonneg_right h.hess hf.le).trans hm
  rw [mul_div_assoc]
  linarith [(norm_outer _).trans hs]

variable {X : Type*} [MeasurableSpace X] {μ : Measure X}

private theorem integral_square_bound {u v w : X → ℝ}
    (hu : Integrable u μ) (hv : Integrable v μ) (hw : Integrable w μ)
    (h : ∀ᵐ x ∂μ, 0 ≤ u x ∧ v x ^ 2 ≤ u x * w x ∧ 0 ≤ w x)
    (hpos : 0 < ∫ x, u x ∂μ) :
    (∫ x, v x ∂μ)^2 ≤ (∫ x, u x ∂μ)*(∫ x, w x ∂μ) := by
  let b := (∫ x, v x ∂μ)/(∫ x, u x ∂μ)
  have hle : (fun x ↦ (2*b)*v x) ≤ᵐ[μ] fun x ↦ b^2*u x + w x := by
    filter_upwards [h] with x hx
    rcases hx.1.eq_or_lt with hu0|hu0
    · have hv0 : v x = 0 := by nlinarith [hx.2.1]
      simp [← hu0,hv0,hx.2.2]
    · apply le_of_mul_le_mul_left _ hu0
      nlinarith only [sq_nonneg (b*u x - v x),hx.2.1]
  have hi := integral_mono_ae (hv.const_mul (2*b)) ((hu.const_mul (b^2)).add hw) hle
  simp only [Pi.add_apply] at hi
  rw [integral_add (hu.const_mul _) hw,integral_const_mul,integral_const_mul] at hi
  dsimp [b] at hi
  field_simp at hi
  linarith

theorem Bounds.integrate
    {a f m B : X → ℝ} {g : X → E} {H : X → E →L[ℝ] E}
    (h : ∀ᵐ x ∂μ, Bounds (a x) (f x) (m x) (B x) (g x) (H x))
    (hfpos : 0 < ∫ x, f x ∂μ)
    (ha : Integrable a μ) (hf : Integrable f μ) (hm : Integrable m μ)
    (hB : Integrable B μ) (hg : Integrable g μ) :
    Bounds (∫ x, a x ∂μ) (∫ x, f x ∂μ) (∫ x, m x ∂μ) (∫ x, B x ∂μ)
      (∫ x, g x ∂μ) (∫ x, H x ∂μ) where
  nn := hfpos.le
  value := integral_mono_ae hf hB (h.mono fun _ hx ↦ hx.value)
  ratio := integral_square_bound hf ha hB
    (h.mono fun _ hx ↦ ⟨hx.nn,hx.ratio,hx.nn.trans hx.value⟩) hfpos
  mnn := integral_nonneg_of_ae (h.mono fun _ hx ↦ hx.mnn)
  second := integral_square_bound hf hm hB
    (h.mono fun _ hx ↦ ⟨hx.nn,hx.second,hx.nn.trans hx.value⟩) hfpos
  first := (pow_le_pow_left₀ (norm_nonneg _) (norm_integral_le_integral_norm g) 2).trans
    (integral_square_bound hf hg.norm hm (h.mono fun _ hx ↦ ⟨hx.nn,hx.first,hx.mnn⟩) hfpos)
  hess := norm_integral_le_of_norm_le hm (h.mono fun _ hx ↦ hx.hess)

/-- Value and derivatives of a latent or observed likelihood contribution.
`moment` need not be differentiable. -/
structure Jet (E : Type*) [NormedAddCommGroup E] [InnerProductSpace ℝ E] where
  val : E → ℝ
  grad : E → E
  hess : E → E →L[ℝ] E
  moment : E → ℝ
  bound : ℝ

def Jet.scale (j : Jet E) (b : ℝ) : Jet E :=
  ⟨fun q ↦ b*j.val q, fun q ↦ b • j.grad q, fun q ↦ b • j.hess q,
    fun q ↦ b*j.moment q, b*j.bound⟩

def marginal (μ : Measure X) (j : X → Jet E) : Jet E :=
  ⟨fun q ↦ ∫ x, (j x).val q ∂μ, fun q ↦ ∫ x, (j x).grad q ∂μ,
    fun q ↦ ∫ x, (j x).hess q ∂μ, fun q ↦ ∫ x, (j x).moment q ∂μ,
    ∫ x, (j x).bound ∂μ⟩

def Jet.score (j : Jet E) (q : E) := (j.val q)⁻¹ • j.grad q

def Jet.curvature (j : Jet E) (q : E) :=
  (j.val q)⁻¹ • j.hess q - outer (j.score q)

structure Valid (p : E) (U : Set E) (j : Jet E) : Prop where
  bd : ∀ q ∈ U, Bounds (j.val p) (j.val q) (j.moment q) j.bound (j.grad q) (j.hess q)
  dv : ∀ q ∈ U, HasFDerivAt j.val (innerSL ℝ (j.grad q)) q
  dg : ∀ q ∈ U, HasFDerivAt j.grad (j.hess q) q
  ch : ∀ q ∈ U, ContinuousAt j.hess q

variable {p q : E} {U : Set E} {j : Jet E}

theorem Valid.scale (h : Valid p U j) (hb : 0 ≤ B) : Valid p U (j.scale B) where
  bd q hq := (h.bd q hq).scale hb
  dv q hq := by
    simpa [Jet.scale] using (h.dv q hq).const_mul B
  dg q hq := (h.dg q hq).const_smul B
  ch q hq := (continuousAt_const (y := B)).smul (h.ch q hq)

theorem Valid.log (h : Valid p U j) (hq : q ∈ U) (hf : 0 < j.val q) :
    HasFDerivAt (fun r ↦ Real.log (j.val r)) (innerSL ℝ (j.score q)) q := by
  simpa [Jet.score] using (h.dv q hq).log hf.ne'

theorem Valid.dscore (h : Valid p U j) (hq : q ∈ U) (hf : 0 < j.val q) :
    HasFDerivAt j.score (j.curvature q) q := by
  have hi := (hasDerivAt_inv hf.ne').comp_hasFDerivAt q (h.dv q hq)
  convert hi.smul (h.dg q hq) using 1
  · rfl
  ext v
  simp [Jet.curvature,Jet.score,outer,sub_eq_add_neg,smul_smul]
  ring_nf

theorem Valid.cc (h : Valid p U j) (hq : q ∈ U) (hf : 0 < j.val q) :
    ContinuousAt j.curvature q := by
  have hs := (h.dscore hq hf).continuousAt
  have hc := ((h.dv q hq).continuousAt.inv₀ hf.ne').smul (h.ch q hq)
  apply hc.sub
  change ContinuousAt (fun r ↦ ContinuousLinearMap.smulRightL ℝ E E
    (innerSL ℝ (j.score r)) (j.score r)) q
  fun_prop


structure Family (μ : Measure X) (p : E) (U : Set E) (J : X → Jet E) : Prop where
  valid : ∀ᵐ x ∂μ, Valid p U (J x)
  integrable : Integrable (fun x ↦ (J x).bound) μ
  val_m : ∀ q ∈ U, AEStronglyMeasurable (fun x ↦ (J x).val q) μ
  grad_m : ∀ q ∈ U, AEStronglyMeasurable (fun x ↦ (J x).grad q) μ
  hess_m : ∀ q ∈ U, AEStronglyMeasurable (fun x ↦ (J x).hess q) μ
  mom_m : ∀ q ∈ U, AEStronglyMeasurable (fun x ↦ (J x).moment q) μ

variable {J : X → Jet E}

theorem Family.val_i (h : Family μ p U J) (hq : q ∈ U) :
    Integrable (fun x ↦ (J x).val q) μ := by
  apply h.integrable.mono' (h.val_m _ hq)
  filter_upwards [h.valid] with x hx
  rw [Real.norm_of_nonneg (hx.bd q hq).nn]
  exact (hx.bd q hq).value

theorem Family.grad_i (h : Family μ p U J) (hq : q ∈ U) :
    Integrable (fun x ↦ (J x).grad q) μ :=
  h.integrable.mono' (h.grad_m _ hq) (h.valid.mono fun _ hx ↦ (hx.bd q hq).gle)

theorem Family.mom_i (h : Family μ p U J) (hq : q ∈ U) :
    Integrable (fun x ↦ (J x).moment q) μ := by
  apply h.integrable.mono' (h.mom_m _ hq)
  filter_upwards [h.valid] with x hx
  rw [Real.norm_of_nonneg (hx.bd q hq).mnn]
  exact (hx.bd q hq).mle

theorem Family.hess_i (h : Family μ p U J) (hq : q ∈ U) :
    Integrable (fun x ↦ (J x).hess q) μ :=
  h.integrable.mono' (h.hess_m _ hq)
    (h.valid.mono fun _ hx ↦ (hx.bd q hq).hess.trans (hx.bd q hq).mle)

variable [FiniteDimensional ℝ E]

theorem Family.marginal_valid (h : Family μ p U J) (ho : IsOpen U) (hp : p ∈ U)
    (hpos : ∀ q ∈ U, 0 < (marginal μ J).val q) : Valid p U (marginal μ J) where
  bd q hq := Bounds.integrate (h.valid.mono fun _ hx ↦ hx.bd q hq) (hpos q hq)
    (h.val_i hp) (h.val_i hq) (h.mom_i hq) h.integrable (h.grad_i hq)
  dv q hq := by
    let L : E →L[ℝ] E →L[ℝ] ℝ := innerSL ℝ
    have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
      (F := fun r x ↦ (J x).val r) (F' := fun r x ↦ L ((J x).grad r)) (ho.mem_nhds hq)
      (Filter.eventually_of_mem (ho.mem_nhds hq) h.val_m) (h.val_i hq)
      (L.continuous.comp_aestronglyMeasurable (h.grad_m _ hq))
      (h.valid.mono fun x hx r hr ↦ by
        rw [show L = innerSL ℝ from rfl,innerSL_apply_norm]
        exact (hx.bd r hr).gle)
      h.integrable (h.valid.mono fun _ hx ↦ hx.dv)
    rw [L.integral_comp_comm (h.grad_i hq)] at hd
    exact hd
  dg q hq := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun r x ↦ (J x).grad r) (F' := fun r x ↦ (J x).hess r) (ho.mem_nhds hq)
    (Filter.eventually_of_mem (ho.mem_nhds hq) h.grad_m) (h.grad_i hq) (h.hess_m _ hq)
    (h.valid.mono fun _ hx r hr ↦ (hx.bd r hr).hess.trans (hx.bd r hr).mle)
    h.integrable (h.valid.mono fun _ hx ↦ hx.dg)
  ch q hq := continuousAt_of_dominated (F := fun r x ↦ (J x).hess r)
    (Filter.eventually_of_mem (ho.mem_nhds hq) h.hess_m)
    (Filter.eventually_of_mem (ho.mem_nhds hq) fun r hr ↦
      h.valid.mono fun _ hx ↦ (hx.bd r hr).hess.trans (hx.bd r hr).mle)
    h.integrable (h.valid.mono fun _ hx ↦ hx.ch q hq)

end
end Asymptotics.CountTilt
end

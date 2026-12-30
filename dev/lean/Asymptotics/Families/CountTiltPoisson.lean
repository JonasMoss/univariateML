module

public import Asymptotics.Families.CountTiltRegular
public import UnivariateML.Generic.MixedPoisson
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure

set_option linter.style.header false

/-! # Count data from an unnormalized latent law

A kernel may be multiplied by the Poisson observation probabilities and
integrated, then normalized under the true observed law. A single latent
bound suffices for all count cells together.

## Deviations

The Poisson rate is a fixed measurable function of the latent variable
and is strictly positive almost everywhere. The mixing weights carry
the parameter dependence.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory InnerProductSpace RealInnerProductSpace
open scoped NNReal ENNReal InnerProductSpace

namespace Asymptotics.CountTilt
open UnivariateML.MixedPoisson

noncomputable section

variable {d : ℕ} {p : V d} {U : Set (V d)} {μ : Measure ℕ}

def relative (p : V d) (A : ℕ → Jet (V d)) (k : ℕ) := (A k).scale ((A k).val p)⁻¹

theorem regular_of_cells [IsProbabilityMeasure μ]
    {A : ℕ → Jet (V d)} {f : V d → ℕ → ℝ} {Z : V d → ℝ}
    (ho : IsOpen U) (hp : p ∈ U) (hv : ∀ k, Valid p U (A k))
    (hs : Summable (fun k ↦ (A k).bound))
    (hZ : ∀ q ∈ U, 0 < Z q) (hf : ∀ q ∈ U, ∀ k, 0 < f q k)
    (hn : ∀ q ∈ U, HasSum (f q) 1) (hl : ∀ k, μ.real {k} = f p k)
    (he : ∀ q ∈ U, ∀ k, (A k).val q = f q k * Z q) :
    Regular μ p U (relative p A) (fun k q ↦ Real.log (f q k)) := by
  have hA (q : V d) (hq : q ∈ U) (k : ℕ) : 0 < (A k).val q := by
    rw [he q hq k]
    exact mul_pos (hf q hq k) (hZ q hq)
  have hb (k : ℕ) := (hA p hp k).le.trans ((hv k).bd p hp).value
  have hi : Integrable (fun k ↦ (relative p A k).bound) μ := by
    rw [← Measure.sum_smul_dirac μ]
    apply integrable_sum_dirac (fun _ ↦ measure_ne_top _ _)
    apply (hs.div_const (Z p)).congr
    intro k
    rw [← measureReal_def,hl,relative,Jet.scale,Real.norm_of_nonneg
      (mul_nonneg (inv_nonneg.mpr (hA p hp k).le) (hb k)),he p hp]
    field_simp [(hf p hp k).ne',(hZ p hp).ne']
  have he' (q : V d) (hq : q ∈ U) (k : ℕ) :
      (relative p A k).val q = (f q k * Z q)/(f p k * Z p) := by
    simp only [relative,Jet.scale,he p hp k,he q hq k,inv_mul_eq_div]
  have hv' (k : ℕ) : Valid p U (relative p A k) := (hv k).scale (inv_pos.mpr (hA p hp k)).le
  have hFam : Family μ p U (relative p A) :=
    ⟨ae_of_all _ hv',hi,fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable,
      fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable,
      fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable,
      fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable⟩
  have htot (q : V d) (hq : q ∈ U) :
      (marginal μ (relative p A)).val q = Z q / Z p := by
    apply (DiscreteCommon.hasSum_integral_mass _ hl (hFam.val_i hq)).unique
    have h := (hn q hq).mul_right (Z q / Z p)
    rw [one_mul] at h
    refine h.congr_fun fun k ↦ ?_
    rw [he' q hq k]
    field_simp [(hf p hp k).ne',(hZ p hp).ne']
  refine ⟨ho,hp,hv',fun k q hq ↦ mul_pos (inv_pos.mpr (hA p hp k)) (hA q hq k),
    fun k ↦ inv_mul_cancel₀ (hA p hp k).ne',hi,?_⟩
  intro k q hq
  have h1 := hf q hq k
  have h2 := hf p hp k
  have h3 := hZ q hq
  have h4 := hZ p hp
  rw [he' q hq,htot q hq,Real.log_div (by positivity) (by positivity),
    Real.log_div h3.ne' h4.ne',Real.log_mul h1.ne' h3.ne',Real.log_mul h2.ne' h4.ne']
  ring

variable {X : Type*} [MeasurableSpace X] {ν : Measure X} {r : X → ℝ}
  {L : X → Jet (V d)}

def cells (ν : Measure X) (r : X → ℝ) (L : X → Jet (V d)) (k : ℕ) :=
  marginal ν fun w ↦ (L w).scale (pmf (r w) k)

theorem Family.poisson (h : Family ν p U L) (hp : p ∈ U)
    (hr : Measurable r) (hrp : ∀ᵐ w ∂ν, 0 < r w) (k : ℕ) :
    Family ν p U (fun w ↦ (L w).scale (pmf (r w) k)) := by
  have hm : AEStronglyMeasurable (fun w ↦ pmf (r w) k) ν :=
    ((continuous_pmf k).measurable.comp hr).aestronglyMeasurable
  refine ⟨?_,?_,fun q hq ↦ hm.mul (h.val_m q hq),fun q hq ↦ hm.smul (h.grad_m q hq),
    fun q hq ↦ hm.smul (h.hess_m q hq),fun q hq ↦ hm.mul (h.mom_m q hq)⟩
  · filter_upwards [h.valid,hrp] with w hw hw'
    exact hw.scale (pmf_pos hw' k).le
  · apply h.integrable.mono' (hm.mul h.integrable.aestronglyMeasurable)
    filter_upwards [h.valid,hrp] with w hw hw'
    have hb := (hw.bd p hp).nn.trans (hw.bd p hp).value
    rw [Pi.mul_apply, Real.norm_of_nonneg (mul_nonneg (pmf_pos hw' k).le hb)]
    exact mul_le_of_le_one_left hb (pmf_le_one hw'.le k)

theorem Family.summable (h : Family ν p U L) (hp : p ∈ U)
    (hr : Measurable r) (hrp : ∀ᵐ w ∂ν, 0 < r w) :
    Summable (fun k ↦ (cells ν r L k).bound) := by
  let g (k : ℕ) (w : X) := pmf (r w) k * (L w).bound
  have hs : ∀ᵐ w ∂ν, HasSum (fun k ↦ g k w) (L w).bound := by
    filter_upwards [hrp] with w hw
    have h1 : HasSum (fun k ↦ pmf (r w) k) 1 := hasSum_one_poissonMeasure ⟨r w,hw.le⟩
    simpa only [one_mul] using h1.mul_right (L w).bound
  have hnorm (k : ℕ) : ∀ᵐ w ∂ν, ‖g k w‖ ≤ g k w := by
    filter_upwards [hrp,h.valid] with w hw hV
    exact (Real.norm_of_nonneg (mul_nonneg (pmf_pos hw k).le
      ((hV.bd p hp).nn.trans (hV.bd p hp).value))).le
  exact (hasSum_integral_of_dominated_convergence (μ := ν) (F := g) (f := fun w ↦ (L w).bound)
    g (fun k ↦ (h.poisson hp hr hrp k).integrable.aestronglyMeasurable) hnorm
    (hs.mono fun _ hx ↦ hx.summable)
    (h.integrable.congr (hs.mono fun _ hx ↦ hx.tsum_eq.symm)) hs).summable

theorem regular_of_poisson [IsProbabilityMeasure μ] {f : V d → ℕ → ℝ} {Z : V d → ℝ}
    (ho : IsOpen U) (hp : p ∈ U) (h : Family ν p U L)
    (hr : Measurable r) (hrp : ∀ᵐ w ∂ν, 0 < r w)
    (hZ : ∀ q ∈ U, 0 < Z q) (hf : ∀ q ∈ U, ∀ k, 0 < f q k)
    (hn : ∀ q ∈ U, HasSum (f q) 1) (hl : ∀ k, μ.real {k} = f p k)
    (he : ∀ q ∈ U, ∀ k, (∫ w, pmf (r w) k * (L w).val q ∂ν) = f q k * Z q) :
    Regular μ p U (relative p (cells ν r L)) (fun k q ↦ Real.log (f q k)) := by
  refine regular_of_cells ho hp (fun k ↦ ?_) (h.summable hp hr hrp) hZ hf hn hl he
  apply (h.poisson hp hr hrp k).marginal_valid ho hp
  intro q hq
  change 0 < ∫ w, pmf (r w) k * (L w).val q ∂ν
  rw [he q hq k]
  exact mul_pos (hf q hq k) (hZ q hq)

end
end Asymptotics.CountTilt
end

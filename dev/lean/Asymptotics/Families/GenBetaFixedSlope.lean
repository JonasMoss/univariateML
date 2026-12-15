module

public import Asymptotics.Families.GenBetaMovingLimit
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Recovering derivatives from almost everywhere convergence

Each candidate has a monotone derivative on the positive half-line.
The direction may change with the candidate. Two secants bracket the
derivative at each interior point. Their endpoints can be chosen among
the points where the function values converge.

## Deviations

The limiting function must be differentiable on the positive half-line.
Convergence of derivatives is asserted almost everywhere there. The
generalized beta application allows arbitrary positive shape parameters.
-/

public section

open Filter Set MeasureTheory Topology Real

namespace Asymptotics.GenBetaFixed

open GenBetaMoving GenBetaPowerLocal

private theorem secant {f d : ℝ → ℝ} (hf : ∀ x > 0, HasDerivAt f (d x) x)
    {a b : ℝ} (ha : 0 < a) (hab : a < b) :
    ∃ c ∈ Ioo a b, d c = slope f a b := by
  simp only [slope_def_field]
  exact exists_hasDerivAt_eq_slope f d hab
    (fun x hx ↦ (hf x (ha.trans_le hx.1)).continuousAt.continuousWithinAt)
    (fun x hx ↦ hf x (ha.trans hx.1))

/-- Convergence of functions with monotone derivatives implies convergence
of the derivatives at almost every interior point of the positive half-line. -/
theorem monotone_derivative_ae {f d : ℕ → ℝ → ℝ} {g r : ℝ → ℝ}
    (hf : ∀ n, ∀ x > 0, HasDerivAt (f n) (d n x) x)
    (hg : ∀ x > 0, HasDerivAt g (r x) x)
    (hm : ∀ n, MonotoneOn (d n) (Ioi 0) ∨ AntitoneOn (d n) (Ioi 0))
    (h : ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ f n x) atTop (𝓝 (g x))) :
    ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ d n x) atTop (𝓝 (r x)) := by
  have good {a b : ℝ} (hab : a < b) :=
    Measure.exists_mem_of_measure_ne_zero_of_ae
      (isOpen_Ioo.measure_pos volume (nonempty_Ioo.mpr hab)).ne' (ae_restrict_of_ae h)
  filter_upwards [h] with x hx
  intro hx0
  have hdx := hasDerivAt_iff_tendsto_slope_left_right.mp (hg x hx0)
  have hs {y : ℝ} (hfy : Tendsto (fun n ↦ f n y) atTop (𝓝 (g y))) :
      Tendsto (fun n ↦ slope (f n) x y) atTop (𝓝 (slope g x y)) := by
    simp only [slope_def_field]
    exact (hfy.sub (hx hx0)).div_const _
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  let J := Ioo (r x - ε) (r x + ε)
  have hJ : J ∈ 𝓝 (r x) := Ioo_mem_nhds (sub_lt_self _ hε) (lt_add_of_pos_right _ hε)
  obtain ⟨a,ha,haJ⟩ := mem_nhdsLT_iff_exists_Ioo_subset.mp (hdx.1 hJ)
  obtain ⟨b,hb,hbJ⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hdx.2 hJ)
  obtain ⟨y,hy,hy'⟩ := good (max_lt ha hx0)
  obtain ⟨z,hz,hz'⟩ := good (show x < b from hb)
  have hy0 := (le_max_right _ _).trans_lt hy.1
  have hz0 := hx0.trans hz.1
  have hyJ : slope g x y ∈ J := haJ ⟨(le_max_left _ _).trans_lt hy.1,hy.2⟩
  have hzJ : slope g x z ∈ J := hbJ hz
  filter_upwards [(hs (hy' hy0)).eventually (isOpen_Ioo.mem_nhds hyJ),
    (hs (hz' hz0)).eventually (isOpen_Ioo.mem_nhds hzJ)] with n hn hn'
  change slope (f n) x y ∈ J at hn
  change slope (f n) x z ∈ J at hn'
  obtain ⟨u,hu,hdu⟩ := secant (hf n) hy0 hy.2
  obtain ⟨v,hv,hdv⟩ := secant (hf n) hx0 hz.1
  rw [slope_comm, ← hdu] at hn
  rw [← hdv] at hn'
  have hu0 := hy0.trans hu.1
  have hv0 := hx0.trans hv.1
  have hmJ : d n x ∈ J := by
    rcases hm n with hmon | hant
    · exact ⟨hn.1.trans_le (hmon hu0 hx0 hu.2.le), (hmon hx0 hv0 hv.1.le).trans_lt hn'.2⟩
    · exact ⟨hn'.1.trans_le (hant hx0 hv0 hv.1.le), (hant hu0 hx0 hu.2.le).trans_lt hn.2⟩
  rw [Real.dist_eq, abs_lt]
  constructor <;> linarith [hmJ.1,hmJ.2]

@[expose] noncomputable def slopeValue (p : V) (x : ℝ) :=
  -(p 0 * p 1) + (p 2 - 1) * p 0 / (exp (p 0 * x) - 1)

private theorem monotone_slope {p : V} (hp : p ∈ positiveDomain) :
    MonotoneOn (slopeValue p) (Ioi 0) ∨ AntitoneOn (slopeValue p) (Ioi 0) := by
  have hpos {x : ℝ} (hx : x ∈ Ioi 0) : 0 < exp (p 0 * x) - 1 :=
    sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hp.1 hx))
  have hmono {x y : ℝ} (hxy : x ≤ y) : exp (p 0 * x) - 1 ≤ exp (p 0 * y) - 1 :=
    sub_le_sub (exp_le_exp.mpr (mul_le_mul_of_nonneg_left hxy hp.1.le)) le_rfl
  rcases le_total 0 ((p 2 - 1) * p 0) with h | h
  · exact Or.inr fun _ hx _ _ hxy ↦ add_le_add_right
      (div_le_div_of_nonneg_left h (hpos hx) (hmono hxy)) _
  · left
    intro x hx y _ hxy
    unfold slopeValue
    apply add_le_add_right
    rw [← neg_le_neg_iff, ← neg_div, ← neg_div]
    exact div_le_div_of_nonneg_left (neg_nonneg.mpr h) (hpos hx) (hmono hxy)

theorem slope_ae {p : V} {v : ℕ → V} (hp : p ∈ positiveDomain)
    (hv : ∀ n, v n ∈ positiveDomain)
    (h : ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ logKernel (v n) x) atTop
      (𝓝 (logKernel p x))) :
    ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ slopeValue (v n) x) atTop
      (𝓝 (slopeValue p x)) :=
  monotone_derivative_ae (fun n _ hx ↦ kernel_deriv (hv n) hx)
    (fun _ hx ↦ kernel_deriv hp hx) (fun n ↦ monotone_slope (hv n)) h

end Asymptotics.GenBetaFixed
end

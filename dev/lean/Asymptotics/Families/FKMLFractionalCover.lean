module

public import Asymptotics.Confine.AffinityWindow
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Preliminary localization by Hölder envelopes

Cover the outer annulus by a polynomial net and integrate an upper
envelope for each square-root likelihood ratio before taking products.

## Deviations

The affinity deficit and integrable Hölder envelope are hypotheses.
The bound is pointwise in the true parameter and local to the fitting set.
-/

public section

open Set Filter Topology Real MeasureTheory
open scoped ENNReal

namespace Asymptotics.FKMLFractional

open AffinityWindow

/-- A density envelope implies a root-ratio envelope with half the exponent. -/
theorem root_holder {a b t D x γ : ℝ} (ht : 0 < t) (hb : 0 ≤ b)
    (hD : 0 ≤ D) (hx : 0 ≤ x) (ha : a - b ≤ x ^ γ * D) :
    √(a / t) - √(b / t) ≤ x ^ (γ / 2) * √(D / t) := by
  rw [sub_le_iff_le_add]
  refine sqrt_le_iff.mpr ⟨by positivity, ?_⟩
  have hd := div_le_div_of_nonneg_right ha ht.le
  rw [sub_div, mul_div_assoc] at hd
  rw [add_sq, mul_pow (x ^ (γ / 2)), sq_sqrt (div_nonneg hb ht.le),
    sq_sqrt (div_nonneg hD ht.le), ← Real.rpow_mul_natCast hx,
    show γ / 2 * ((2 : ℕ) : ℝ) = γ by norm_num]
  have hcross : 0 ≤ 2 * (x ^ (γ / 2) * √(D / t)) * √(b / t) := by positivity
  linarith

private theorem mesh_bound {k n : ℕ} {γ x : ℝ} (hγ : 0 < γ) (hk : 3 ≤ k * γ)
    (hn : 1 ≤ (n : ℝ)) (hx0 : 0 ≤ x) (hx : x ≤ ((n : ℝ) ^ k)⁻¹) :
    x ^ γ ≤ ((n : ℝ)^3)⁻¹ := by
  refine (Real.rpow_le_rpow hx0 hx hγ.le).trans ?_
  rw [Real.inv_rpow (by positivity), ← Real.rpow_natCast_mul (Nat.cast_nonneg n)]
  exact inv_anti₀ (by positivity) (by simpa using Real.rpow_le_rpow_of_exponent_le hn hk)

variable {E X Ω : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace X] [MeasurableSpace Ω]
  {ν : Measure X} {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform exclusion outside a log window, allowing one unit of log likelihood slack. -/
theorem cover_rate (s : IIDSample P ν) {f : X → E → ℝ} {p : E} {S : Set E}
    {R c γ : ℝ} {g : X → ℝ} (hR : 0 < R) (hS : S ⊆ Metric.ball p R)
    (hc : 0 < c) (hγ : 0 < γ) (ht : ∀ᵐ x ∂ν, 0 < f x p)
    (hn : ∀ q ∈ S, ∀ x, 0 ≤ f x q)
    (hm : ∀ z ∈ S, Measurable (rootRatio f p z))
    (hi : ∀ z ∈ S, Integrable (rootRatio f p z) ν)
    (ha : ∀ z ∈ S, (∫ x, rootRatio f p z x ∂ν) ≤ 1 - c * ‖z - p‖ ^ 2)
    (hg : ∀ x, 0 ≤ g x) (hgm : Measurable g) (hgi : Integrable g ν)
    (hh : ∀ x, 0 < f x p → ∀ q ∈ S, ∀ z ∈ S,
      rootRatio f p q x - rootRatio f p z x ≤ ‖q - z‖ ^ γ * g x) :
    ∃ K > 0, ∀ᶠ n in atTop, P (Outside s f p S (K * logWindow n) n) ≤
      ENNReal.ofReal (exp (1 / 2) / (n : ℝ)) := by
  obtain ⟨k,hk⟩ := exists_nat_gt (3 / γ)
  have hk' := ((div_lt_iff₀ hγ).mp hk).le
  obtain ⟨d,hnet⟩ := polynomial_net (p := p) hR k
  obtain ⟨K,hK,hb⟩ := logWindow_exp_bound hc d
  have hpos : ∀ᵐ w ∂P, ∀ i, 0 < f (s.obs i w) p := by
    refine ae_all_iff.mpr fun i ↦ ?_
    have h : ∀ᵐ x ∂P.map (s.obs i), 0 < f x p := by rw [(s.law i).map_eq]; exact ht
    exact ae_of_ae_map (s.law i).aemeasurable h
  refine ⟨K,hK,?_⟩
  filter_upwards [hnet,hb,eventually_gt_atTop (0 : ℕ),
    tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (∫ x, g x ∂ν))]
    with n hnet hb hn' hmean
  let A := {q ∈ S | K * logWindow n ≤ ‖q - p‖}
  obtain ⟨T,hT,hcard,hcov⟩ := hnet A (fun _ h ↦ hS h.1)
  let G (z : E) (x : X) := rootRatio f p z x + ((n : ℝ)^3)⁻¹ * g x
  let B (z : E) := {w | exp (-(1 : ℝ) / 2) ≤ ∏ i ∈ Finset.range n, G z (s.obs i w)}
  have hu : P (⋃ z ∈ T, B z) ≤ ENNReal.ofReal (exp (1 / 2) / (n : ℝ)) := by
    refine AffinityWindow.net_union hn' hcard ?_
    intro z hz
    have h := hT hz
    have h0 (x : X) : 0 ≤ G z x :=
      add_nonneg (sqrt_nonneg _) (mul_nonneg (by positivity) (hg _))
    apply (affinity_test s ((hm z h.1).add (hgm.const_mul _))
      ((hi z h.1).add (hgi.const_mul _)) h0 n).trans
    apply ENNReal.ofReal_le_ofReal
    apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
    apply hb _ (integral_nonneg h0)
    unfold G
    rw [integral_add (hi z h.1) (hgi.const_mul _), integral_const_mul]
    refine add_le_add ((ha z h.1).trans ?_) ?_
    · have hK0 : 0 ≤ K * logWindow n := mul_nonneg hK.le (sqrt_nonneg _)
      exact sub_le_sub_left (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hK0 h.2 2) hc.le) _
    · calc
        _ ≤ ((n : ℝ)^3)⁻¹ * n := mul_le_mul_of_nonneg_left hmean (by positivity)
        _ = ((n : ℝ)^2)⁻¹ := by field_simp
  refine (measure_mono_ae ?_).trans hu
  filter_upwards [hpos] with w hw
  rintro ⟨q,hq,hd,hfit⟩
  obtain ⟨z,hz,hnear⟩ := hcov q ⟨hq,hd⟩
  refine mem_iUnion₂.mpr ⟨z,hz,?_⟩
  have he : extendedTotal s (logL f) n w p =
      ∑ i ∈ Finset.range n, (log (f (s.obs i w) p) : EReal) :=
    Finset.sum_congr rfl fun i _ ↦ ite_eq_right (hw i).ne'
  rw [he] at hfit
  refine (affinity_product_ge_one (Finset.range n) (f := fun i ↦ f (s.obs i w) q)
    (fun i _ ↦ hw i) (fun _ _ ↦ hn q hq _) hfit).trans ?_
  apply Finset.prod_le_prod₀ (fun _ _ ↦ sqrt_nonneg _)
  intro i _
  change rootRatio f p q (s.obs i w) ≤ rootRatio f p z (s.obs i w) + ((n : ℝ)^3)⁻¹ * _
  rw [add_comm]
  have hn1 : 1 ≤ (n : ℝ) := by exact_mod_cast hn'
  exact sub_le_iff_le_add.mp ((hh _ (hw i) q hq z (hT hz).1).trans
    (mul_le_mul_of_nonneg_right (mesh_bound hγ hk' hn1 (norm_nonneg _) hnear) (hg _)))

/-- All near-maximizers lie inside the log window with probability tending to one. -/
theorem cover_localize (s : IIDSample P ν) {f : X → E → ℝ} {p : E} {S : Set E}
    {R c γ : ℝ} {g : X → ℝ} (hR : 0 < R) (hS : S ⊆ Metric.ball p R)
    (hc : 0 < c) (hγ : 0 < γ) (ht : ∀ᵐ x ∂ν, 0 < f x p)
    (hn : ∀ q ∈ S, ∀ x, 0 ≤ f x q)
    (hm : ∀ z ∈ S, Measurable (rootRatio f p z))
    (hi : ∀ z ∈ S, Integrable (rootRatio f p z) ν)
    (ha : ∀ z ∈ S, (∫ x, rootRatio f p z x ∂ν) ≤ 1 - c * ‖z - p‖ ^ 2)
    (hg : ∀ x, 0 ≤ g x) (hgm : Measurable g) (hgi : Integrable g ν)
    (hh : ∀ x, 0 < f x p → ∀ q ∈ S, ∀ z ∈ S,
      rootRatio f p q x - rootRatio f p z x ≤ ‖q - z‖ ^ γ * g x) :
    ∃ K > 0, Tendsto (fun n ↦ P (Outside s f p S (K * logWindow n) n)) atTop (𝓝 0) := by
  obtain ⟨K,hK,hb⟩ := cover_rate s hR hS hc hγ ht hn hm hi ha hg hgm hgi hh
  have hr : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (exp (1 / 2) / (n : ℝ))) atTop (𝓝 0) := by
    simpa only [Function.comp_apply,div_eq_mul_inv,mul_zero,ENNReal.ofReal_zero] using
      ENNReal.tendsto_ofReal ((tendsto_const_nhds (x := exp (1 / 2))).mul
        (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R := ℝ))))
  refine ⟨K,hK,tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hr
    (Eventually.of_forall fun _ ↦ bot_le) hb⟩

end Asymptotics.FKMLFractional

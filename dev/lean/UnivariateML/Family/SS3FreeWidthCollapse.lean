module

public import UnivariateML.Family.SS3Collapse
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog

set_option linter.style.header false

/-! # Finite-shape collapse with shape and width both free -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3FreeWidthCollapse

open SS3HeldShapeSkew SS3Collapse

noncomputable section

variable {n : ℕ}

private theorem exponent_limit {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y : ℝ)
    {q : ι → ℝ} {b : ℝ} (hq : Tendsto q l (𝓝 b)) :
    Tendsto (fun t ↦ TDist.exponent x y (q t)) l (𝓝 (TDist.exponent x y b)) :=
  (hq.mul_const _).sub_const _

private theorem strict_power_zero {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y : ℝ)
    {q u : ι → ℝ} {b : ℝ} (hq : Tendsto q l (𝓝 b)) (hu : Tendsto u l atTop)
    (h : 0 < TDist.exponent x y b) :
    Tendsto (fun t ↦ exp (-TDist.exponent x y (q t)*log (u t))) l (𝓝 0) := by
  have ht := (exponent_limit x y hq).pos_mul_atTop h (tendsto_log_atTop.comp hu)
  simp only [neg_mul]
  change Tendsto (exp ∘ Neg.neg ∘ fun t ↦ TDist.exponent x y (q t)*log (u t)) l (𝓝 0)
  exact tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp ht)

private theorem crit_power_le {x : Fin n → ℝ} {y q u : ℝ}
    (he : TDist.exponent x y 2 = 0) (hq : 2 ≤ q) (hu : 1 ≤ u) :
    exp (-TDist.exponent x y q*log u) ≤ 1 := by
  have hk : (TDist.multiplicity x y : ℝ) ≤ n := by
    exact_mod_cast (Finset.card_filter_le (s := Finset.univ) (fun i ↦ x i = y)).trans_eq
      (by simp : (Finset.univ : Finset (Fin n)).card = n)
  have h := mul_nonneg (sub_nonneg.mpr hq) (sub_nonneg.mpr hk)
  have h' : 0 ≤ TDist.exponent x y q := by
    unfold TDist.exponent at *
    nlinarith only [h,he]
  exact exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr h') (log_nonneg hu))

private theorem crit_power_limit {ι : Type*} {l : Filter ι} {x : Fin n → ℝ} {y : ℝ}
    {q u : ι → ℝ} (he : TDist.exponent x y 2 = 0)
    (h : Tendsto (fun t ↦ (q t-2)*log (u t)) l (𝓝 0)) :
    Tendsto (fun t ↦ exp (-TDist.exponent x y (q t)*log (u t))) l (𝓝 1) := by
  have hh := (h.const_mul (-((n : ℝ)-TDist.multiplicity x y)))
  rw [mul_zero] at hh
  have ht := continuous_exp.continuousAt.tendsto.comp hh
  rw [exp_zero] at ht
  apply ht.congr
  intro t
  simp only [Function.comp_apply]
  have H : TDist.exponent x y (q t) = (q t-2)*((n : ℝ)-TDist.multiplicity x y) := by
    unfold TDist.exponent at *
    linarith only [he]
  rw [H]
  congr 1
  ring

/-- With join free, finite limiting shape and a shrinking width give
zero at positive exponent. At the critical shape-two atom the sharp
upper bound is attained along an exact join and a shape gap whose product with log inverse width tends to zero. -/
theorem freeMean_collapse {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y : ℝ)
    {q c u w : ι → ℝ} {b a : ℝ} (hb : 2 ≤ b)
    (hq : Tendsto q l (𝓝 b)) (hc : Tendsto c l (𝓝 y))
    (hu : Tendsto u l atTop) (hw : Tendsto w l (𝓝 a))
    (hq' : ∀ᶠ t in l, 2 < q t) (hw' : ∀ᶠ t in l, w t ∈ Ioo 0 1) :
    (0 < TDist.exponent x y b → Tendsto (fun t ↦ value x (q t) (w t) (c t,u t)) l (𝓝 0)) ∧
    (b = 2 → TDist.exponent x y 2 = 0 →
      (∀ B > freeMeanHeight x y 2 a, ∀ᶠ t in l, value x (q t) (w t) (c t,u t) < B) ∧
      (Tendsto (fun t ↦ (q t-2)*log (u t)) l (𝓝 0) →
        Tendsto (fun t ↦ value x (q t) (w t) (y,u t)) l (𝓝 (freeMeanHeight x y 2 a)))) := by
  obtain ⟨g,hg,hg'⟩ := freeMean_remnant_upper x y (by linarith) hc hu hw hq
  let P (t : ι) := exp (-TDist.exponent x y (q t)*log (u t))
  have hfac : ∀ᶠ t in l, value x (q t) (w t) (c t,u t) ≤ P t*g t := by
    filter_upwards [hu.eventually_gt_atTop 0, hw', hg'] with t ht hw hg
    rw [factorization x y _ _ _ _ ht hw]
    exact mul_le_mul_of_nonneg_left hg.1 (exp_nonneg _)
  constructor
  · intro he
    have hh := (strict_power_zero x y hq hu he).mul hg
    rw [zero_mul] at hh
    exact squeeze_zero' (.of_forall fun _ ↦ exp_nonneg _) hfac hh
  · rintro rfl he
    constructor
    · intro B hB
      have hgt := hg.eventually (gt_mem_nhds hB)
      filter_upwards [hfac,hgt,hq',hu.eventually_ge_atTop 1] with t ht hgt hq hu
      by_cases hg₀ : 0 ≤ g t
      · exact (ht.trans (mul_le_of_le_one_left hg₀ (crit_power_le he hq.le hu))).trans_lt hgt
      · have hf : 0 < value x (q t) (w t) (c t,u t) := exp_pos _
        exact ((hf.trans_le ht).not_ge (mul_nonpos_of_nonneg_of_nonpos (exp_nonneg _) (le_of_not_ge hg₀))).elim
    · intro hr
      obtain ⟨G,hG,hG'⟩ := freeMean_remnant_upper x y (by norm_num : 0 < (2 : ℝ))
        (c := fun _ ↦ y) tendsto_const_nhds hu hw hq
      have ht := (crit_power_limit he hr).mul hG
      rw [one_mul] at ht
      apply ht.congr'
      filter_upwards [hu.eventually_gt_atTop 0,hw',hG'] with t hu hw hg
      rw [factorization x y _ _ _ _ hu hw,hg.2 rfl]

/-- With mean held, every finite-shape collapse follows the same
exponent, with the full moving-join tie factor at the critical floor. -/
theorem heldMean_collapse {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {q u w : ι → ℝ} {b a : ℝ} (hb : 2 ≤ b)
    (hq : Tendsto q l (𝓝 b)) (hu : Tendsto u l atTop) (hw : Tendsto w l (𝓝 a))
    (hq' : ∀ᶠ t in l, 2 < q t) (hw' : ∀ᶠ t in l, w t ∈ Ioo 0 1) :
    let f (t : ι) := value x (q t) (w t) (heldMeanJoin μ (q t) (u t) (w t),u t)
    (0 < TDist.exponent x μ b → Tendsto f l (𝓝 0)) ∧
    (b = 2 → TDist.exponent x μ 2 = 0 →
      (∀ B > heldMeanHeight x μ 2 a, ∀ᶠ t in l, f t < B) ∧
      (Tendsto (fun t ↦ (q t-2)*log (u t)) l (𝓝 0) →
        Tendsto f l (𝓝 (heldMeanHeight x μ 2 a)))) := by
  intro f
  let c (t : ι) := heldMeanJoin μ (q t) (u t) (w t)
  let g (t : ι) := remnant x μ (q t) (w t) (c t) (u t)
  have hg : Tendsto g l (𝓝 (heldMeanHeight x μ b a)) :=
    heldMean_remnant_limit_moving x μ (by linarith) hu hw hq
  have hfac : (fun t ↦ exp (-TDist.exponent x μ (q t)*log (u t))*g t) =ᶠ[l] f := by
    filter_upwards [hu.eventually_gt_atTop 0,hw'] with t hu hw
    exact (factorization x μ _ _ _ _ hu hw).symm
  constructor
  · intro he
    have hh := (strict_power_zero x μ hq hu he).mul hg
    rw [zero_mul] at hh
    exact hh.congr' hfac
  · rintro rfl he
    constructor
    · intro B hB
      filter_upwards [hfac,hg.eventually (gt_mem_nhds hB),hq',hu.eventually_ge_atTop 1]
        with t ht hgt hq hu
      by_cases hg₀ : 0 ≤ g t
      · exact (ht ▸ mul_le_of_le_one_left hg₀ (crit_power_le he hq.le hu)).trans_lt hgt
      · have hf : 0 < f t := exp_pos _
        rw [← ht] at hf
        exact (hf.not_ge (mul_nonpos_of_nonneg_of_nonpos (exp_nonneg _) (le_of_not_ge hg₀))).elim
    · intro hr
      have hh := (crit_power_limit he hr).mul hg
      rw [one_mul] at hh
      exact hh.congr' hfac


/-- Once the shape-two exponent is nonnegative, it is strictly positive
at every larger shape for a nonempty sample. -/
theorem exponent_pos_above (x : Fin n → ℝ) (hn : 0 < n) (y : ℝ) {b : ℝ} (hb : 2 < b)
    (he : 0 ≤ TDist.exponent x y 2) : 0 < TDist.exponent x y b := by
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  have hk : (TDist.multiplicity x y : ℝ) ≤ n := by
    exact_mod_cast (Finset.card_filter_le (s := Finset.univ) (fun i ↦ x i = y)).trans_eq
      (by simp : (Finset.univ : Finset (Fin n)).card = n)
  have hk' : (TDist.multiplicity x y : ℝ) < n := by
    rcases hk.lt_or_eq with h | h
    · exact h
    · unfold TDist.exponent at he
      rw [h,sub_self,mul_zero,zero_sub] at he
      linarith
  have h := mul_pos (sub_pos.mpr hb) (sub_pos.mpr hk')
  unfold TDist.exponent at *
  nlinarith only [h,he]

/-- The path `q=2+1/u` approaches the floor while removing the extra
shape-rate penalty from the critical collapse height. -/
theorem critical_shape_path :
    Tendsto (fun u : ℝ ↦ 2+1/u) atTop (𝓝[>] 2) ∧
      Tendsto (fun u : ℝ ↦ (2+1/u-2)*log u) atTop (𝓝 0) := by
  constructor
  · have ht := tendsto_inv_atTop_zero.const_add (2 : ℝ)
    rw [add_zero] at ht
    exact tendsto_nhdsWithin_iff.mpr ⟨by simpa only [one_div] using ht,
      (eventually_gt_atTop 0).mono fun _ h ↦ lt_add_of_pos_right _ (one_div_pos.mpr h)⟩
  · have ht := continuous_mul_log.continuousAt.tendsto.comp tendsto_inv_atTop_zero
    rw [zero_mul] at ht
    have ht' := ht.neg
    rw [neg_zero] at ht'
    apply ht'.congr
    intro u
    simp only [Function.comp_apply,log_inv, mul_neg, neg_neg,one_div,add_sub_cancel_left]

end
end UnivariateML.SS3FreeWidthCollapse

end

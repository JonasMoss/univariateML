module

public import Asymptotics.Families.FKMLUniformMean
public import Asymptotics.Families.FKMLUniformWidth
import all Asymptotics.Families.FKMLUniformSlice
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform quadratic expansion for both FKML shapes

## Deviations
Location and scale track the shape to keep the two true endpoints fixed.
No rate is assumed on the shape sequence.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Threshold Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Uniform.Cone
open TukeyLambdaRegular

variable {m S x : ℝ}

theorem scale_log (hs : 0 < S) (hx : coord false m S x ∈ Ioo (0 : ℝ) 1) (k : Box) :
    log (density x (chart (m - S) (m + S) (delta k))) + log (m + S - (m - S)) =
    log (rel k (coord false m S x)) := by
  obtain ⟨p, hp, he⟩ := witness k hx
  have hd := (chart_mem (show m - S < m + S by linarith) (valid k)).1
  have h : FKMLGlobal.physical (chart (m - S) (m + S) (delta k)) p = x := by
    simp only [FKMLGlobal.physical, model, chart, coord, orient,
       Bool.false_eq_true, ite_false] at he ⊢
    have hl := (valid k false).1
    have hr := (valid k true).1
    field_simp at he ⊢
    linarith
  rw [← log_mul (by
    rw [← h, density_on hd hp];exact (weight_pos hd hp).ne') (by linarith),
    rel, ← he, density_on (dom k) hp]
  congr 1
  rw [← h, density_on hd hp]
  simp only [weight, model, chart]
  have hl := (valid k false).1
  have hr := (valid k true).1
  have ha := hp.1
  have hb := sub_pos.mpr hp.2
  rw [show m + S - (m - S) = 2 * S by ring]
  field_simp
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (y : IIDSample P (Strong.law (param m S)))

def scaled (n : ℕ) (C : Pair) := √(n : ℝ) • C

private theorem total_eq (hs : 0 < S) {n : ℕ} (hn : 0 < n) {w : Ω}
    (hx : ∀ i, coord false m S (y.obs i w) ∈ Ioo (0 : ℝ) 1) (k : Box) :
    shapeGain y n w (m - S) (m + S) (delta k) -
      objective (pair (inputs y n w).2) (scaled n (delta k)) =
    (empiricalMean (unitSample y hs) (coeff k) n w + energy (dir k) / 2) *
      (√(n : ℝ) * radius k) ^ 2 := by
  have h : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let X := unitSample y hs
  have he : shapeGain y n w (m - S) (m + S) (delta k) =
      ∑ i ∈ Finset.range n, (radius k * lin k (X.obs i w) +
        radius k ^ 2 * coeff k (X.obs i w)) := by
    rw [shapeGain, ← Fin.sum_univ_eq_sum_range]
    exact Finset.sum_congr rfl fun i _ ↦
      (scale_log hs (hx i) k).trans (exact_gain k (hx i))
  rw [he]
  simp only [lin, Finset.sum_add_distrib, ← Finset.mul_sum, objective, energy, pair,
    scaled, delta, Pi.smul_apply, smul_eq_mul, inputs, normalizedScore, empiricalMean,
    PiLp.smul_apply, WithLp.ofLp_sum, Finset.sum_apply, dir, Bool.false_eq_true,
    ite_false, ite_true]
  simp only [physical, Function.comp_apply, score, X, unitSample, Matrix.cons_val_zero,
    Matrix.cons_val_one, WithLp.ofLp_toLp, mul_pow, Real.sq_sqrt h.le]
  field_simp
  ring_nf
  simp [Real.sq_sqrt h.le]

theorem represent {C : Pair} {f : Bool → Bool} (hc : C ∈ feasible f)
    (ht : C false + C true ≤ 1) : ∃ k, delta k = C ∧ radius k = C false + C true := by
  have hl := (hc false).1
  have hr := (hc true).1
  let t := C false + C true
  let k : Box := (⟨t, add_nonneg hl hr, ht⟩, ⟨C false / t, div_nonneg hl (add_nonneg hl hr),
    by
      rcases (add_nonneg hl hr).eq_or_lt with h|h
      · simp [t, ← h]
      exact (div_le_one h).mpr (by linarith)⟩)
  refine ⟨k, ?_, rfl⟩
  have hh : t * (C false / t) = C false := by
    by_cases h : t = 0
    · rw [h, zero_mul];unfold t at h;linarith
    exact mul_div_cancel₀ _ h
  funext i
  cases i
  · exact hh
  · change t * (1 - C false / t) = _
    rw [mul_sub, hh];unfold t;ring

theorem expansion (hs : 0 < S) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ (f : Bool → Bool) (C : Pair),
      C ∈ feasible f → C false + C true < δ →
      |shapeGain y n w (m - S) (m + S) C - objective (pair (inputs y n w).2) (scaled n C)| ≤
        ε * (√(n : ℝ) * (C false + C true)) ^ 2 := by
  let X := unitSample y hs
  obtain ⟨δ, hd, h⟩ := bias_small (half_pos he)
  refine ⟨min 1 δ, by positivity, ?_⟩
  filter_upwards [uniform_law X, Alias.unit_observations X] with w hw hx
  filter_upwards [hw _ (half_pos he), eventually_gt_atTop 0] with n hn hn' f C hc ht
  obtain ⟨k, rfl, hr⟩ := represent hc (lt_min_iff.mp ht).1.le
  rw [total_eq y hs hn' hx, abs_mul, abs_of_nonneg (sq_nonneg (√(n : ℝ) * radius k)), ← hr]
  apply mul_le_mul_of_nonneg_right _ (sq_nonneg _)
  have ha := h k (hr.trans_lt (lt_min_iff.mp ht).2)
  unfold bias at ha
  have hb := hn k
  change |empiricalMean X (coeff k) n w + energy (dir k) / 2| ≤ ε
  rw [abs_le]
  constructor <;> linarith [(abs_lt.mp ha).1, (abs_lt.mp ha).2, (abs_lt.mp hb).1, (abs_lt.mp hb).2]

theorem path_error (hs : 0 < S) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ (f : Bool → Bool) (C : ℕ → Pair),
      (∀ᶠ j in atTop, C j ∈ feasible f) → Tendsto (fun j ↦ C j false + C j true) atTop (𝓝 0) →
      ∃ A : ℕ → ℝ, Tendsto A atTop (𝓝 0) ∧ ∀ᶠ j in atTop,
        |shapeGain y (N j) w (m - S) (m + S) (C j) -
          objective (pair (inputs y (N j) w).2) (scaled (N j) (C j))| ≤
          A j * (√(N j : ℝ) * (C j false + C j true)) ^ 2 := by
  filter_upwards [ae_all_iff.mpr fun k : ℕ ↦
    (expansion y hs (one_div_pos.mpr (show 0 < (k : ℝ) + 1 by positivity))).choose_spec.2]
    with w hw N hn f C hc ht
  let V := fun j ↦ √(N j : ℝ) * (C j false + C j true)
  let D := fun j ↦ shapeGain y (N j) w (m - S) (m + S) (C j) -
    objective (pair (inputs y (N j) w).2) (scaled (N j) (C j))
  have hb (k : ℕ) : ∀ᶠ j in atTop, |D j| ≤ 1 / ((k : ℝ) + 1) * (V j) ^ 2 := by
    let a := expansion y hs (one_div_pos.mpr (show 0 < (k : ℝ) + 1 by positivity))
    filter_upwards [hn.eventually (hw k), hc, ht.eventually (gt_mem_nhds a.choose_spec.1)]
      with j hj h1 h2
    exact hj f _ h1 h2
  refine ⟨fun j ↦ |D j| / (V j) ^ 2, Metric.tendsto_nhds.mpr ?_, ?_⟩
  · intro ε hε
    obtain ⟨k, hk⟩ := exists_nat_one_div_lt hε
    filter_upwards [hb k] with j hj
    rw [Real.dist_eq, sub_zero, abs_of_nonneg (by positivity : 0 ≤ |D j| / (V j) ^ 2)]
    by_cases h : V j = 0
    · simpa [h] using hε
    exact lt_of_le_of_lt ((div_le_iff₀ (by positivity)).mpr hj) hk
  filter_upwards [hb 0] with j hj
  change |D j| ≤ |D j| / (V j) ^ 2 * (V j) ^ 2
  by_cases h : V j = 0
  · simpa [h] using hj
  rw [div_mul_cancel₀ _ (by positivity)]

theorem pair_limit {Z : ℕ → Plane} {z : Plane} (h : Tendsto Z atTop (𝓝 z)) :
    Tendsto (fun j ↦ pair (Z j)) atTop (𝓝 (pair z)) := by
  have hc : Continuous pair := by
    apply continuous_pi
    intro b
    cases b <;> simp only [pair, Bool.false_eq_true, ite_false, ite_true] <;> fun_prop
  exact (hc.tendsto _).comp h

theorem fixed_trial (hs : 0 < S) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ z,
      Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) → ∀ (f : Bool → Bool) (v : Pair),
      v ∈ feasible f → ∃ C : ℕ → Pair, (∀ᶠ j in atTop, C j ∈ feasible f) ∧
        Tendsto (fun j ↦ √(N j : ℝ) * (C j false + C j true)) atTop (𝓝 (v false + v true)) ∧
        Tendsto (fun j ↦ shapeGain y (N j) w (m - S) (m + S) (C j)) atTop
          (𝓝 (objective (pair z.2) v)) := by
  filter_upwards [path_error y hs] with w hw N hn z hz f v hv
  let C := fun j (b : Bool) ↦ v b / √(N j : ℝ)
  have hc : ∀ᶠ j in atTop, C j ∈ feasible f := by
    filter_upwards with j b
    exact ⟨div_nonneg (hv b).1 (by positivity), fun h ↦ by simp [C, (hv b).2 h]⟩
  have h0 := hn.eventually (eventually_gt_atTop 0)
  have he : ∀ᶠ j in atTop, scaled (N j) (C j) = v := by
    filter_upwards [h0] with j hj
    funext b
    exact mul_div_cancel₀ _ (by positivity : √(N j : ℝ) ≠ 0)
  have ht : Tendsto (fun j ↦ √(N j : ℝ) * (C j false + C j true)) atTop (𝓝 (v false + v true)) := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [he] with j hj
    rw [mul_add, ← hj]
    rfl
  have hu : Tendsto (fun j ↦ C j false + C j true) atTop (𝓝 0) := by
    refine (ht.div_atTop (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop.comp hn))).congr' ?_
    filter_upwards [h0] with j hj
    exact mul_div_cancel_left₀ _ (by positivity)
  obtain ⟨A, ha, hb⟩ := hw N hn f C hc hu
  have hlim := ha.mul (ht.pow 2)
  rw [zero_mul] at hlim
  have hobj : Continuous (fun p ↦ objective p v) := by unfold objective;fun_prop
  have hq := (hobj.tendsto _).comp (pair_limit hz.snd_nhds)
  refine ⟨C, hc, ht, ?_⟩
  have hl := hq.sub hlim
  have hr := hq.add hlim
  rw [sub_zero] at hl
  rw [add_zero] at hr
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hr ?_ ?_ <;>
    filter_upwards [he, hb] with j hj hbj <;> rw [hj, abs_le] at hbj <;>
    simp only [Function.comp_apply] <;> linarith

end Asymptotics.FKMLGlobal.Uniform.Cone

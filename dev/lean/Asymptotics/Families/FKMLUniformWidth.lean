module

public import Asymptotics.Families.FKMLUniformCone
import all Asymptotics.Families.FKMLUniform
import all Asymptotics.Families.FKMLUniformRates
import all UnivariateML.Family.Endpoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Width cost for the uniform FKML fit with free location and scale

Compare against the uniform on the sample span. Separate the gain due to
the two shape changes at fixed fitted endpoints from the cost of increasing
the width beyond that span.

## Deviations
The width comparisons require positive span. The pathwise expansion uses
converging scaled spacings and leaves the shape gain unevaluated.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone

/-- Total gain for a uniform of width d against the true uniform. -/
def widthGain (S : ℝ) (n : ℕ) (d : ℝ) := (n : ℝ) * (log (2 * S) - log d)

variable {S d t : ℝ} {n : ℕ}

/-- Tangents at both widths bound the exact cost of excess width. -/
theorem width_bounds (S : ℝ) (n : ℕ) (ht : 0 < t) (hd : 0 < d) :
    (n : ℝ) * (t - d) / t ≤ widthGain S n d - widthGain S n t ∧
    widthGain S n d - widthGain S n t ≤ (n : ℝ) * (t - d) / d := by
  have h := log_le_sub_one_of_pos (div_pos hd ht)
  have h' := log_le_sub_one_of_pos (div_pos ht hd)
  rw [log_div hd.ne' ht.ne', div_sub_one ht.ne'] at h
  rw [log_div ht.ne' hd.ne', div_sub_one hd.ne'] at h'
  have hn := Nat.cast_nonneg (α := ℝ) n
  unfold widthGain
  constructor
  · rw [show t - d = -(d - t) by ring, mul_div_assoc, neg_div]
    linarith [mul_le_mul_of_nonneg_left h hn]
  · rw [mul_div_assoc]
    exact le_trans (by linarith : _ ≤ (n : ℝ) * (log t - log d))
      (mul_le_mul_of_nonneg_left h' hn)

variable {N : ℕ → ℕ} {D : ℕ → ℝ} {e : ℝ}

theorem width_limit (hs : 0 < S) (hn : Tendsto N atTop atTop)
    (he : Tendsto (fun j ↦ (N j : ℝ) * (2 * S - D j)) atTop (𝓝 e)) :
    Tendsto (fun j ↦ widthGain S (N j) (D j)) atTop (𝓝 (e / (2 * S))) := by
  have hn' := tendsto_natCast_atTop_atTop (R := ℝ) |>.comp hn
  have hd : Tendsto D atTop (𝓝 (2 * S)) := unscale hn' he
  have ht : 0 < 2 * S := by positivity
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' (he.div_const (2 * S))
    (he.div hd ht.ne') ?_ ?_ <;>
    filter_upwards [hd.eventually (lt_mem_nhds ht)] with j hj <;>
    obtain ⟨h1, h2⟩ := width_bounds S (N j) ht hj <;>
    simp only [widthGain, sub_self, mul_zero, sub_zero] at h1 h2 ⊢ <;> assumption

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {m : ℝ}
  (y : IIDSample P (Strong.law (param m S))) {w : Ω}

def spanWidth (n : ℕ) (w : Ω) := sampleMax y n w - sampleMin y n w

def spanFit (n : ℕ) (w : Ω) :=
  param ((sampleMin y n w + sampleMax y n w) / 2) (spanWidth y n w / 2)

theorem span_limit (hs : 0 < S) (hn : Tendsto N atTop atTop) {a : ℝ × ℝ}
    (ha : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 a)) :
    Tendsto (fun j ↦ widthGain S (N j) (spanWidth y (N j) w)) atTop
      (𝓝 ((a.1 + a.2) / (2 * S))) := by
  refine width_limit hs hn ((ha.fst_nhds.add ha.snd_nhds).congr fun j ↦ ?_)
  simp only [spacing, spanWidth]
  ring

theorem span_fit (hn : 0 < n) (ht : 0 < spanWidth y n w) (f : Bool → Bool) :
    spanFit y n w ∈ freeDomain f ∧ Positive y n w (spanFit y n w) ∧
    Uniform.gain y S n w (spanFit y n w) = widthGain S n (spanWidth y n w) := by
  have hp := half_pos ht
  have hc : 0 < prodL y n w (spanFit y n w) := by
    apply (cover y hn hp).mpr
    unfold spanWidth
    constructor <;> linarith
  have hd : spanFit y n w ∈ domain := Uniform.mem _ hp
  refine ⟨⟨hd, ⟨trivial, trivial⟩, ?_, ?_⟩, ?_, ?_⟩
  · unfold mask
    split <;> simp [spanFit, param, allowed]
  · unfold mask
    split <;> simp [spanFit, param, allowed]
  · exact fun i ↦ (density_pos_iff hd).mpr
      ((product_pos_iff (fun j : Fin n ↦ y.obs j w) hd).mp hc i)
  change log (prodL y n w (spanFit y n w)) + _ = _
  unfold spanFit at hc ⊢
  rw [prod_eq y hp hc, log_pow, log_inv, mul_div_cancel₀ _ (by norm_num : (2 : ℝ) ≠ 0)]
  unfold widthGain
  ring

/-- Gain over the sample uniform. -/
def relative (n : ℕ) (w : Ω) (q : Chart) :=
  Uniform.gain y S n w q - widthGain S n (spanWidth y n w)

theorem beats_span {f : Bool → Bool} {q : Chart} (hn : 0 < n) (ht : 0 < spanWidth y n w)
    (hq : q ∈ freeDomain f) (hm : IsMaxOn (extendedTotal y logE n w) (freeDomain f) q) :
    Positive y n w q ∧ 0 ≤ relative y n w q := by
  obtain ⟨hp, hpos, hgain⟩ := span_fit y hn ht f
  have he : extendedTotal y logE n w = fun z ↦ ∑ i : Fin n, logE (y.obs i w) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (y.obs i w) z) n).symm
  rw [he, max_log_iff (show freeDomain f ⊆ domain from inter_subset_left) hq] at hm
  have hle := isMaxOn_iff.mp hm _ hp
  have ht' := Finset.prod_pos (s := Finset.univ) fun i _ ↦ hpos i
  rw [relative, ← hgain]
  refine ⟨?_, sub_nonneg.mpr (add_le_add_left (log_le_log ht' hle) _)⟩
  intro i
  exact (density_pos_iff hq.1).mpr ((product_pos_iff (fun j : Fin n ↦ y.obs j w)
    hq.1).mp (ht'.trans_le hle) i)

theorem coverage {f : Bool → Bool} {c : Pair} {l u : ℝ}
    (hn : 0 < n) (hl : l < u) (hc : c ∈ feasible f) (hp : Positive y n w (chart l u c)) :
    l ≤ sampleMin y n w ∧ sampleMax y n w ≤ u := by
  let z := fun i : Fin n ↦ y.obs i w
  rw [sampleMin_eq_fin y hn, sampleMax_eq_fin y hn]
  obtain ⟨_, i, hi⟩ := UnivariateML.Endpoint.min_spec hn z
  obtain ⟨_, j, hj⟩ := UnivariateML.Endpoint.max_spec hn z
  have h1 := ((chart_density hl hc (z i)).mp (hp i)).1
  have h2 := ((chart_density hl hc (z j)).mp (hp j)).2
  rw [← hi, ← hj]
  exact ⟨h1.elim le_of_lt (fun h ↦ h.1.le), h2.elim le_of_lt (fun h ↦ h.1.le)⟩

/-- Shape gain against a uniform on the fitted support. -/
def shapeGain (n : ℕ) (w : Ω) (l u : ℝ) (c : Pair) :=
  ∑ i : Fin n, (log (density (y.obs i w) (chart l u c)) + log (u - l))

theorem split_gain {l u : ℝ} {c : Pair} (hp : Positive y n w (chart l u c)) :
    relative y n w (chart l u c) = shapeGain y n w l u c +
      (widthGain S n (u - l) - widthGain S n (spanWidth y n w)) := by
  rw [relative, Uniform.gain, log_prod (fun i _ ↦ (hp i).ne'), shapeGain,
    Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  unfold widthGain
  ring

def inward (m S : ℝ) (n : ℕ) (l u : ℝ) :=
  ((n : ℝ) * (l - (m - S)) / S, (n : ℝ) * (m + S - u) / S)

/-- A uniform quarter of the normalized slack suffices for localization.
This avoids assuming that the endpoints already move at rate 1/n. -/
theorem slack_upper {f : Bool → Bool} {l u : ℝ} {c : Pair}
    (hs : 0 < S) (hn : 0 < n) (ht : 0 < spanWidth y n w) (hl : l < u) (hu : u - l ≤ 4 * S)
    (hc : c ∈ feasible f) (hp : Positive y n w (chart l u c)) :
    let x := inward m S n l u
    let a := spacing y n w
    x.1 ≤ a.1 / S ∧ x.2 ≤ a.2 / S ∧
    relative y n w (chart l u c) ≤ shapeGain y n w l u c -
      ((a.1 / S - x.1) + (a.2 / S - x.2)) / 4 := by
  obtain ⟨h1, h2⟩ := coverage y hn hl hc hp
  have ht' : spanWidth y n w ≤ u - l := sub_le_sub h2 h1
  have h := (width_bounds S n ht (sub_pos.mpr hl)).2
  have h' : (n : ℝ) * (spanWidth y n w - (u - l)) / (u - l) ≤
      (n : ℝ) * (spanWidth y n w - (u - l)) / (4 * S) := by
    rw [div_le_div_iff₀ (sub_pos.mpr hl) (by positivity)]
    exact mul_le_mul_of_nonpos_left hu
      (mul_nonpos_of_nonneg_of_nonpos (Nat.cast_nonneg _) (sub_nonpos.mpr ht'))
  simp only [spacing, inward, split_gain y hp]
  refine ⟨div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left
    (sub_le_sub_right h1 _) (Nat.cast_nonneg _)) hs.le, ?_, ?_⟩
  · exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left
      (sub_le_sub_left h2 _) (Nat.cast_nonneg _)) hs.le
  · refine (add_le_add_right (h.trans h') _).trans_eq ?_
    unfold spanWidth
    field_simp
    ring

/-- Recover the half-slack penalty from the quarter-slack bound at an
estimate beating a trial of gain B. When B tends to the optimum the
extra error tends to zero, without a preliminary rate for the slack. -/
theorem half_slack {f : Bool → Bool} {v z : Pair} {A B G D : ℝ}
    (hv : v ∈ feasible f) (hb : B ≤ G)
    (hu : G ≤ objective z v - D / 4 + A) :
    G ≤ objective z v - D / 2 + (2 * A + (objective z (solution f z) - B)) := by
  have hm := (unique f z (mem f z)).mpr rfl
  linarith [isMaxOn_iff.mp hm _ hv]

theorem half_error (f : Bool → Bool) {z : Pair} {Z : ℕ → Pair} {A B : ℕ → ℝ}
    (hz : Tendsto Z atTop (𝓝 z)) (ha : Tendsto A atTop (𝓝 0))
    (hb : Tendsto B atTop (𝓝 (objective z (solution f z)))) :
    Tendsto (fun j ↦ 2 * A j + (objective (Z j) (solution f (Z j)) - B j)) atTop (𝓝 0) := by
  have hc : Continuous (fun t ↦ objective t (solution f t)) := by
    have := continuous_solution f
    unfold objective energy
    fun_prop
  simpa only [mul_zero, sub_self, add_zero] using!
    (ha.const_mul 2).add (((hc.tendsto _).comp hz).sub hb)

/-- Moving a trial beyond the extremes by a total o(1/n) does not
alter its limiting gain over the sample uniform. -/
theorem trial_limit (hs : 0 < S) (hn : Tendsto N atTop atTop) {a : ℝ × ℝ}
    {l u : ℕ → ℝ} {c : ℕ → Pair} {g : ℝ}
    (ha : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 a))
    (hp : ∀ᶠ j in atTop, Positive y (N j) w (chart (l j) (u j) (c j)))
    (hd : Tendsto (fun j ↦ (N j : ℝ) * (u j - l j - spanWidth y (N j) w)) atTop (𝓝 0))
    (hg : Tendsto (fun j ↦ shapeGain y (N j) w (l j) (u j) (c j)) atTop (𝓝 g)) :
    Tendsto (fun j ↦ relative y (N j) w (chart (l j) (u j) (c j))) atTop (𝓝 g) := by
  have h := (ha.fst_nhds.add ha.snd_nhds).sub hd
  rw [sub_zero] at h
  have he := width_limit (D := fun j ↦ u j - l j) hs hn (h.congr fun j ↦ by
    simp only [spacing, spanWidth]
    ring)
  have ht := hg.add (he.sub (span_limit y hs hn ha))
  rw [sub_self, add_zero] at ht
  exact ht.congr' (hp.mono fun _ h ↦ (split_gain y h).symm)

end Asymptotics.FKMLGlobal.Uniform.Cone

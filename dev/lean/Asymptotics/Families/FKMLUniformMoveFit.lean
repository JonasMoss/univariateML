module

public import Asymptotics.Families.FKMLUniformMoveTrial
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Upper likelihood bound at the free FKML fit

Absorb endpoint motion into quadratic curvature and width slack. At a
consistent fit beating the moving trial, the resulting errors vanish.

## Deviations
The fixed-endpoint quadratic upper bound and matching lower trial bound
are hypotheses. Neither the shape rate nor the endpoint rate is assumed.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Move

variable {f : Bool → Bool} {z v : Pair}

private def k : ℝ := (1 - r) / 32

private theorem k_bounds : 0 < k ∧ k ≤ 1 / 4 := by
  unfold k
  constructor <;> linarith [bounds.1, bounds.2]

private theorem coercive (z : Pair) (hv : v ∈ feasible f) :
    objective z v + k * (v false + v true) ^ 2 ≤ 2 * objective z (solution f z) := by
  let w := fun b ↦ v b / 2
  have hw : w ∈ feasible f := by
    intro b
    exact ⟨div_nonneg (hv b).1 (by norm_num), fun h ↦ by simp [w, (hv b).2 h]⟩
  have h := isMaxOn_iff.mp ((unique f z (mem f z)).mpr rfl) w hw
  have he := mul_nonneg (add_nonneg zero_le_one bounds.1.le) (sq_nonneg (v false - v true))
  unfold objective energy k
  unfold objective energy w at h
  linarith

private theorem absorb {G B δ D H : ℝ} (hv : v ∈ feasible f)
    (hD : 0 ≤ D) (hd : 0 ≤ δ) (hk : δ ≤ k / 2) (hb : B ≤ G)
    (hu : G ≤ objective z v - D / 4 + δ * ((v false + v true) ^ 2 + D + H)) :
    G ≤ objective z v - D / 2 +
      (2 * (δ * ((2 * objective z (solution f z) - B + δ * H) / (k / 2) + H)) +
        (objective z (solution f z) - B)) := by
  apply half_slack hv hb
  have hh : (v false + v true) ^ 2 + D ≤
      (2 * objective z (solution f z) - B + δ * H) / (k / 2) := by
    rw [le_div_iff₀ (half_pos k_bounds.1)]
    linarith [coercive z hv, mul_le_mul_of_nonneg_right hk
      (add_nonneg (sq_nonneg (v false + v true)) hD), mul_le_mul_of_nonneg_right k_bounds.2 hD]
  exact hu.trans (add_le_add_right (mul_le_mul_of_nonneg_left (add_le_add_left hh H) hd) _)

variable {m S l u : ℝ}

def coeff (S D M : ℝ) := 4 * (4 / S) ^ exponent * D ^ ((1 : ℝ) / 4) * |M|

private theorem coeff_nonneg (hs : 0 < S) {D M : ℝ} (hd : 0 ≤ D) : 0 ≤ coeff S D M := by
  unfold coeff
  positivity

private theorem young {n a M : ℝ} (hn : 0 ≤ n) (ha : 0 ≤ a) (hs : 0 < S) :
    n * a * riseFactor m S l u * M ≤
      coeff S (motion m S l u) M * ((√n * a) ^ 2 + n * motion m S l u) := by
  let D := motion m S l u
  have hd : 0 ≤ D := motion_nonneg _ _ _ _
  have he : riseFactor m S l u = 4 * (4 / S) ^ exponent * D ^ ((1 : ℝ) / 4) * √D := by
    rw [riseFactor, show 4 * motion m S l u / S = 4 / S * D by unfold D; ring,
      mul_rpow (by positivity) hd, sqrt_eq_rpow,
      show exponent = 1 / 4 + (1 : ℝ) / 2 by norm_num [exponent],
      rpow_add_of_nonneg hd (by norm_num) (by norm_num)]
    ring
  have he' : n * a * riseFactor m S l u * |M| =
      coeff S D M * (n * (a * √D)) := by
    rw [he, coeff]
    ring
  refine (mul_le_mul_of_nonneg_left (le_abs_self M) (by rw [he]; positivity :
    0 ≤ n * a * riseFactor m S l u)).trans ?_
  rw [he', mul_pow, sq_sqrt hn]
  apply mul_le_mul_of_nonneg_left _ (coeff_nonneg hs hd)
  rw [← mul_add]
  apply mul_le_mul_of_nonneg_left _ hn
  change a * √D ≤ a ^ 2 + D
  nlinarith [sq_sqrt hd, sq_nonneg (a - √D)]

def error (S D M a : ℝ) := |a| + (1 + S) * coeff S D M

private theorem regroup {G Q A a E e D H T : ℝ}
    (hs : 0 < S) (hD : 0 ≤ D) (hH : 0 ≤ H) (hT : 0 ≤ T)
    (hE : 0 ≤ E) (he : e ≤ H + S * D)
    (hg : G ≤ A - D / 4) (ha : A ≤ Q + a * T + E * (T + e)) :
    G ≤ Q - D / 4 + (|a| + (1 + S) * E) * (T + D + H) := by
  linarith [mul_le_mul_of_nonneg_left he hE, mul_le_mul_of_nonneg_right (le_abs_self a) hT,
    mul_nonneg (abs_nonneg a) (add_nonneg hD hH),
    mul_nonneg hE (add_nonneg hD (mul_nonneg hs.le (add_nonneg hT hH)))]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (y : IIDSample P (Strong.law (param m S))) {w : Ω} {n : ℕ}

def slack (n : ℕ) (w : Ω) (l u : ℝ) :=
  ((spacing y n w).1 - (n : ℝ) * (l - (m - S))) / S +
  ((spacing y n w).2 - (n : ℝ) * (m + S - u)) / S

def size (p : ℝ × ℝ) := |p.1| + |p.2|

private theorem move_le (hs : 0 < S) (hl : l ≤ sampleMin y n w) (hu : sampleMax y n w ≤ u) :
    0 ≤ slack y n w l u ∧
    (n : ℝ) * motion m S l u ≤ size (spacing y n w) + S * slack y n w l u := by
  let a := sampleMin y n w
  let b := sampleMax y n w
  have he : slack y n w l u = ((n : ℝ) * (a - l + (u - b))) / S := by
    unfold a b slack spacing
    ring
  have h1 : 0 ≤ a - l := sub_nonneg.mpr hl
  have h2 : 0 ≤ u - b := sub_nonneg.mpr hu
  rw [he, mul_div_cancel₀ _ hs.ne']
  refine ⟨by positivity, ?_⟩
  have hL := abs_sub_le l a (m - S)
  have hU := abs_sub_le u b (m + S)
  rw [abs_sub_comm l a, abs_of_nonneg h1] at hL
  rw [abs_of_nonneg h2, abs_sub_comm b (m + S)] at hU
  simp only [motion, size, spacing, abs_mul, Nat.abs_cast]
  unfold a b at *
  linarith [mul_le_mul_of_nonneg_left hL (Nat.cast_nonneg (α := ℝ) n),
    mul_le_mul_of_nonneg_left hU (Nat.cast_nonneg (α := ℝ) n)]

def scaled (n : ℕ) (C : Pair) : Pair := fun b ↦ √(n : ℝ) * C b

private theorem main_bound {C : Pair} {a B : ℝ}
    (hs : 0 < S) (hn : 0 < n) (ht : 0 < spanWidth y n w)
    (hl : l < u) (hu : u - l ≤ 4 * S) (hc : C ∈ feasible f)
    (hc1 : C false ≤ 1) (hc2 : C true ≤ 1)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S))
    (hp : Positive y n w (chart l u C)) (hb : B ≤ relative y n w (chart l u C))
    (ha : |shapeGain y n w (m - S) (m + S) C - objective z (scaled n C)| ≤
      a * (√(n : ℝ) * (C false + C true)) ^ 2)
    (he : error S (motion m S l u) (empiricalMean y (moment m S) n w) a ≤ k / 2) :
    let δ := error S (motion m S l u) (empiricalMean y (moment m S) n w) a
    let U := objective z (solution f z)
    let H := size (spacing y n w)
    scaled n C ∈ feasible f ∧
    (n : ℝ) * (l - (m - S)) ≤ (spacing y n w).1 ∧
    (n : ℝ) * (m + S - u) ≤ (spacing y n w).2 ∧
    relative y n w (chart l u C) ≤ objective z (scaled n C) - slack y n w l u / 2 +
      (2 * (δ * ((2 * U - B + δ * H) / (k / 2) + H)) + (U - B)) := by
  intro δ U H
  have hv : scaled n C ∈ feasible f := fun b ↦
    ⟨mul_nonneg (sqrt_nonneg _) (hc b).1, fun h ↦ by simp [scaled, (hc b).2 h]⟩
  obtain ⟨h1, h2⟩ := coverage y hn hl hc hp
  obtain ⟨hD, hm⟩ := move_le y hs h1 h2
  have hE := coeff_nonneg (M := empiricalMean y (moment m S) n w) hs (motion_nonneg m S l u)
  refine ⟨hv, mul_le_mul_of_nonneg_left (sub_le_sub_right h1 _) (Nat.cast_nonneg _),
    mul_le_mul_of_nonneg_left (sub_le_sub_left h2 _) (Nat.cast_nonneg _),
    absorb hv hD (by unfold δ error; positivity) he hb ?_⟩
  have hg := (slack_upper y hs hn ht hl hu hc hp).2.2
  refine regroup hs hD (by unfold H size; positivity) (sq_nonneg _) hE hm
    (by simpa only [slack, inward, sub_div] using! hg) ?_
  have hL := sample_upper y ⟨(hc false).1, hc1⟩ ⟨(hc true).1, hc2⟩ hs hl hn hx hp
  have hh := hL.trans (young (Nat.cast_nonneg _)
    (add_nonneg (hc false).1 (hc true).1) hs)
  rw [show scaled n C false + scaled n C true = √(n : ℝ) * (C false + C true) by
    unfold scaled; ring]
  linarith [le_of_abs_le ha]

def lo (q : Chart) := q.1.1 - reach false q
def hi (q : Chart) := q.1.1 + reach true q

private theorem continuous_error {D M a : ℕ → ℝ} {m : ℝ}
    (hd : Tendsto D atTop (𝓝 0)) (hm : Tendsto M atTop (𝓝 m))
    (ha : Tendsto a atTop (𝓝 0)) (S : ℝ) :
    Tendsto (fun j ↦ error S (D j) (M j) (a j)) atTop (𝓝 0) := by
  have ht := hd.rpow_const (p := (1 : ℝ) / 4) (Or.inr (by norm_num))
  have hc := ha.abs.add (((ht.const_mul (4 * (4 / S) ^ exponent)).mul hm.abs).const_mul (1 + S))
  simpa only [error, coeff, abs_zero, zero_rpow (by norm_num : (1 : ℝ) / 4 ≠ 0), mul_zero, zero_mul,
    add_zero] using! hc

variable {Q : ℕ → Chart}

private theorem ends (hq : Tendsto Q atTop (𝓝 (param m S))) :
    Tendsto (fun j ↦ lo (Q j)) atTop (𝓝 (m - S)) ∧
    Tendsto (fun j ↦ hi (Q j)) atTop (𝓝 (m + S)) := by
  have hl := hq.fst_nhds.fst_nhds.sub (hq.fst_nhds.snd_nhds.div hq.snd_nhds.fst_nhds
    (by simp [param]))
  have hr := hq.fst_nhds.fst_nhds.add (hq.fst_nhds.snd_nhds.div hq.snd_nhds.snd_nhds
    (by simp [param]))
  simp only [param, div_one] at hl hr
  exact ⟨hl, hr⟩

/-- A relative quadratic upper bound at the true endpoints suffices.
The output bounds are additive and use half the scaled total slack. -/
theorem upper_path {N : ℕ → ℕ} {e : ℝ × ℝ} {Z : ℕ → Pair} {a B : ℕ → ℝ} {M : ℝ}
    (hs : 0 < S) (hn : Tendsto N atTop atTop)
    (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e))
    (hz : Tendsto Z atTop (𝓝 z))
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S))
    (hm : Tendsto (fun j ↦ empiricalMean y (moment m S) (N j) w) atTop (𝓝 M))
    (hq : Tendsto Q atTop (𝓝 (param m S)))
    (hf : ∀ᶠ j in atTop, Q j ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE (N j) w) (freeDomain f) (Q j))
    (hb : Tendsto B atTop (𝓝 (objective z (solution f z))))
    (hb' : ∀ᶠ j in atTop, B j ≤ relative y (N j) w (Q j))
    (ha : Tendsto a atTop (𝓝 0))
    (hg : ∀ᶠ j in atTop, let c := deficit (Q j)
      |shapeGain y (N j) w (m - S) (m + S) c - objective (Z j) (scaled (N j) c)| ≤
        a j * (√(N j : ℝ) * (c false + c true)) ^ 2) :
    ∃ A : ℕ → ℝ, Tendsto A atTop (𝓝 0) ∧ ∀ᶠ j in atTop,
      let n := N j
      let q := Q j
      let v := scaled n (deficit q)
      v ∈ feasible f ∧
      (n : ℝ) * (lo q - (m - S)) ≤ (spacing y n w).1 ∧
      (n : ℝ) * (m + S - hi q) ≤ (spacing y n w).2 ∧
      relative y n w q ≤ objective (Z j) v - slack y n w (lo q) (hi q) / 2 + A j := by
  obtain ⟨hl, hu⟩ := ends hq
  have hd := (hl.sub_const (m - S)).abs.add (hu.sub_const (m + S)).abs
  rw [sub_self, sub_self, abs_zero, add_zero] at hd
  have hδ := continuous_error hd hm ha S
  have hH := he.fst_nhds.abs.add he.snd_nhds.abs
  have hc : Continuous (fun t ↦ objective t (solution f t)) := by
    have := continuous_solution f
    unfold objective energy
    fun_prop
  have hU := (hc.tendsto _).comp hz
  have hE := hδ.mul (((((hU.const_mul 2).sub hb).add (hδ.mul hH)).div_const (k / 2)).add hH)
  rw [zero_mul] at hE
  have hA := half_error f hz hE hb
  refine ⟨_, hA, ?_⟩
  have hw := hu.sub hl
  rw [show m + S - (m - S) = 2 * S by ring] at hw
  have h1 : Tendsto (fun j ↦ (Q j).2.1) atTop (𝓝 1) := hq.snd_nhds.fst_nhds
  have h2 : Tendsto (fun j ↦ (Q j).2.2) atTop (𝓝 1) := hq.snd_nhds.snd_nhds
  have h0 : (1 : ℝ) / 2 < 1 := by norm_num
  have hs' : 0 < 2 * S := by positivity
  filter_upwards [hf, hb', hg, hδ.eventually (gt_mem_nhds (half_pos k_bounds.1)),
    h1.eventually (lt_mem_nhds h0), h2.eventually (lt_mem_nhds h0),
    hw.eventually (lt_mem_nhds hs'), hw.eventually (gt_mem_nhds (show 2 * S < 4 * S by linarith)),
    hn.eventually (eventually_gt_atTop 0),
    (span_width_limit y hn he).eventually (lt_mem_nhds hs')] with
    j hj hB hG hδ' hL hR hW hU' hn' ht
  have hpos : ∀ x : ℝ, 1 / 2 < x → 0 < x := fun _ h ↦ by linarith
  have hinv : ∀ x : ℝ, 1 / 2 < x → x⁻¹ - 1 ≤ 1 := by
    intro x h
    rw [sub_le_iff_le_add, inv_le_iff_one_le_mul₀ (hpos _ h)]
    linarith
  obtain ⟨hc, hr⟩ := recover hj.1 (hpos _ hL) (hpos _ hR)
  have hr' : chart (lo (Q j)) (hi (Q j)) (deficit (Q j)) = Q j := hr
  have hp := (beats_span y hn' ht hj.1 hj.2).1
  have h := main_bound y (z := Z j) (l := lo (Q j)) (u := hi (Q j)) hs hn' ht
    (sub_pos.mp hW) hU'.le hc (hinv _ hL) (hinv _ hR)
    hx (by rw [hr']; exact hp) (B := B j) (by rw [hr']; exact hB)
    hG hδ'.le
  rw [show chart (lo (Q j)) (hi (Q j)) (deficit (Q j)) = Q j from hr] at h
  exact h

end Asymptotics.FKMLGlobal.Uniform.Cone.Move

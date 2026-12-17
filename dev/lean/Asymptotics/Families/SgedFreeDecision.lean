module

public import Asymptotics.Families.SgedFreeGap
public import Asymptotics.Families.SgedFreeChart
public import Asymptotics.Families.SgedFreeStationary

set_option linter.style.header false

/-! # Exact half-GED selection at a single vanishing SGED temperature

On the positive side the half-power sum converges by evaluating the
moving penalty at twice the temperature. The stationary gap then rules
out interior optima tending to a half-GED.

## Deviations

The statement is pathwise on the marked uniform race for converging
endpoint coordinates and strictly positive limiting total temperature.
Interior fits maximize at their own shape. No comparison between
different shapes is needed here.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment Rate2EndpointCriterion
open GedMoving (mark)
open UnivariateML.TwoPiece2SGED (freeShapeLogLik)

variable {w : Path} {n : ℕ} {r dL dR t : ℝ}

private theorem separate (hw : Good w) (b : Bool) {u : ℕ → ℕ}
    {a d s p q : ℕ → ℝ} {A D T Q : ℝ} (hu : Tendsto u atTop atTop)
    (ha : Tendsto a atTop (𝓝 A)) (hd : Tendsto d atTop (𝓝 D))
    (hs : Tendsto s atTop (𝓝 T)) (hp : Tendsto p atTop (𝓝 0))
    (hq : Tendsto q atTop (𝓝 Q)) (hA : 0 < A) (hT : 0 < T) (hQ : 0 < Q) :
    ∀ᶠ j in atTop, (GedMoving.sample w b (u j) (a j) (d j) (s j * 2)) ^ 2 *
      p j < (q j) ^ 2 := by
  have h := GedMoving.moving hw b hu ha hd (hs.mul_const 2) hA (by positivity)
  have hg := (h.pow 2).mul hp
  rw [mul_zero] at hg
  exact hg.eventually_lt (hq.pow 2) (sq_pos_of_pos hQ)

def optimal (w : Path) (n : ℕ) (r dL dR t : ℝ) : Prop :=
  ∀ r' ∈ Ioo (0 : ℝ) 1, ∀ c' W', 0 < W' →
    freeShapeLogLik (obs (1/2) (1/2) n w) r' (n / t) c' W' ≤
    freeShapeLogLik (obs (1/2) (1/2) n w) r (n / t) (join n dL dR r) (totalWidth n dL dR)

private theorem halves (w : Path) (hn : 0 < n) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hW : 0 < totalWidth n dL dR) (t : ℝ) :
    let x := obs (1/2) (1/2) n w
    let c := join n dL dR r
    let W := totalWidth n dL dR
    (∑ i, (max (c - x i) 0 / (r * W)) ^ ((n : ℝ) / t / 2)) =
      GedMoving.sample w true n (r * W) dL (t * 2) ∧
    (∑ i, (max (x i - c) 0 / ((1 - r) * W)) ^ ((n : ℝ) / t / 2)) =
      GedMoving.sample w false n ((1 - r) * W) dR (t * 2) := by
  have hL (i : Fin n) : n * obs (1/2) (1/2) n w i = mark w true n i.val := by
    unfold obs mark BhattDepth.depth
    cases w.1 i.val <;> simp <;> ring
  have hR (i : Fin n) : n * (1 - obs (1/2) (1/2) n w i) = mark w false n i.val := by
    unfold obs mark BhattDepth.depth
    cases w.1 i.val <;> simp <;> ring
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have h₁ := hr.1
  have h₂ := sub_pos.mpr hr.2
  dsimp only
  rw [GedMovingGain.sample_eq, GedMovingGain.sample_eq, show (n : ℝ) / t / 2 = n / (t * 2) by ring]
  constructor
  · refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [edgePower, ← hL, ← max_div_div_right (mul_pos h₁ hW).le, zero_div]
    congr 2
    unfold Rate2EndpointCriterion.join
    field_simp
    ring
  · refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [edgePower, ← hR, ← max_div_div_right (mul_pos h₂ hW).le, zero_div]
    congr 2
    unfold Rate2EndpointCriterion.join
    have hWW : (n:ℝ)*totalWidth n dL dR = n+dL+dR := by
      unfold totalWidth
      field_simp
      ring
    field_simp
    nlinarith only [hWW]

theorem half_gap (hn : 0 < n) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hW : 0 < totalWidth n dL dR) (ht : 0 < t) (hν : 2 < n / t)
    (hm : optimal w n r dL dR t) :
    ((1 - r) * t) ^ 2 ≤
      (GedMoving.sample w false n ((1-r) * totalWidth n dL dR) dR (t*2)) ^ 2 * (r * t) ∧
    (r * t) ^ 2 ≤
      (GedMoving.sample w true n (r * totalWidth n dL dR) dL (t*2)) ^ 2 * ((1-r) * t) := by
  have h := SgedFreeStationary.stationary (obs (1/2) (1/2) n w)
    (show 1 < (n : ℝ) / t by linarith) hr hW hm
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  dsimp only at h
  rw [show (n : ℝ) / (n / t) = t by field_simp] at h
  have hl := mul_pos hr.1 hW
  have hq := sub_pos.mpr hr.2
  have hb := mul_pos hq hW
  have hh := halves w hn hr hW t
  rw [← hh.1, ← hh.2]
  exact ⟨SgedFreeGap.gap_mul hν (fun i ↦ div_nonneg (le_max_right _ _) hl.le)
    (fun i ↦ div_nonneg (le_max_right _ _) hb.le) (mul_pos hr.1 ht) (mul_pos hq ht)
      h.1 h.2.1 h.2.2,
    SgedFreeGap.gap_mul hν (fun i ↦ div_nonneg (le_max_right _ _) hb.le)
      (fun i ↦ div_nonneg (le_max_right _ _) hl.le) (mul_pos hq ht) (mul_pos hr.1 ht)
        h.2.1 h.1 h.2.2.symm⟩

/-- At positive limiting total temperature, convergence to a half-GED
implies exact membership on that face eventually. -/
theorem decision {u : ℕ → ℕ} {z : ℕ → Trial} {x : Trial} (hw : Good w)
    (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x)) (hT : 0 < x.2.2)
    (hdom : ∀ᶠ j in atTop, z j ∈ domain w (u j))
    (hm : ∀ᶠ j in atTop, (z j).2.1 ∈ Ioo (0 : ℝ) 1 → 0 < (z j).2.2 →
      optimal w (u j) (z j).2.1 (z j).1.1 (z j).1.2 (z j).2.2) :
    ∀ᶠ j in atTop, ((z j).2.1 = 0 ↔ x.2.1 = 0) ∧ ((z j).2.1 = 1 ↔ x.2.1 = 1) := by
  have hW := width_limit hu hz
  have hr := hz.snd_nhds.fst_nhds
  have hr' := hr.const_sub 1
  have ht := hz.snd_nhds.snd_nhds
  have hν : ∀ᶠ j in atTop, 2 < (u j : ℝ) / (z j).2.2 := by
    have hn : Tendsto (fun j ↦ (u j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hu
    filter_upwards [hn.eventually (eventually_gt_atTop (2 * x.2.2 + 1)),
      (ht.const_mul 2).eventually (gt_mem_nhds (lt_add_one _)),
      ht.eventually (lt_mem_nhds hT)] with j h₁ h₂ h₃
    exact (lt_div_iff₀ h₃).mpr (lt_trans h₂ h₁)
  apply Eventually.and
  · by_cases hx : x.2.1 = 0
    · have hp := hr.mul ht
      rw [hx, zero_mul] at hp
      have h := separate hw false hu (hr'.mul hW) hz.fst_nhds.snd_nhds ht hp (hr'.mul ht)
        (by rw [hx]; norm_num) hT (by simpa [hx] using hT)
      filter_upwards [h, hν, hdom, hm, ht.eventually (lt_mem_nhds hT),
        hr.eventually (gt_mem_nhds (show x.2.1 < 1 by rw [hx]; norm_num)),
        hu.eventually (eventually_gt_atTop 0)] with j hj hν' hd hm' ht' hr₁ hn
      refine iff_of_true ?_ hx
      by_contra hne
      have hi : (z j).2.1 ∈ Ioo (0 : ℝ) 1 := ⟨lt_of_le_of_ne hd.1.1 (Ne.symm hne), hr₁⟩
      exact (not_lt_of_ge (half_gap hn hi hd.2.2.1 ht' hν' (hm' hi ht')).1) hj
    · filter_upwards [hr.eventually_ne hx] with j hj using iff_of_false hj hx
  · by_cases hx : x.2.1 = 1
    · have hq := hr'.mul ht
      rw [hx, sub_self, zero_mul] at hq
      have h := separate hw true hu (hr.mul hW) hz.fst_nhds.fst_nhds ht hq (hr.mul ht)
        (by rw [hx]; norm_num) hT (by simpa [hx] using hT)
      filter_upwards [h, hν, hdom, hm, ht.eventually (lt_mem_nhds hT),
        hr.eventually (lt_mem_nhds (show 0 < x.2.1 by rw [hx]; norm_num)),
        hu.eventually (eventually_gt_atTop 0)] with j hj hν' hd hm' ht' hr₀ hn
      refine iff_of_true ?_ hx
      by_contra hne
      have hi : (z j).2.1 ∈ Ioo (0 : ℝ) 1 := ⟨hr₀, lt_of_le_of_ne hd.1.2 hne⟩
      exact (not_lt_of_ge (half_gap hn hi hd.2.2.1 ht' hν' (hm' hi ht')).2) hj
    · filter_upwards [hr.eventually_ne hx] with j hj using iff_of_false hj hx

end Asymptotics.SgedFree

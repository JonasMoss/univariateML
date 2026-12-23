module

public import Asymptotics.Families.FKMLJointGainBound
import all Asymptotics.Edge.General
import all Asymptotics.Edge.FractionalLogTail
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Sample gain and comparison with the canonical fractional likelihoods

The two compensators agree exactly with the finite-sample canonical
criteria. The common sign of the reciprocal increments replaces a
sum of absolute values by the absolute difference of two score sums.

## Deviations
The estimates require strict support and use fixed shapes.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Asymptotics.Edge
namespace Asymptotics.FKMLFractional

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r h k δ ρ K : ℝ} {n : ℕ} {w : Ω}

theorem centeredGain_sum (y : IIDSample P (gapLaw t r)) (hn : 0 < n)
    {p : ℕ → ℝ} (hy : ∀ j, y.obs j w = gap t r (p j)) (h : ℝ) :
    ∑ j ∈ Finset.range n, centeredGain t r (p j) h =
      Window.sampleLog 1 (1/t) y ((n:ℝ)^t * h) n w := by
  have hn' : (0:ℝ) < n := by exact_mod_cast hn
  have hs := Real.rpow_pos_of_pos hn' t
  unfold centeredGain Window.sampleLog Window.logMark Window.sampleDistance
  simp_rw [rate,hy,mul_div_mul_left _ _ hs.ne']
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul]
  field_simp

namespace Gain

def sideError (s : IIDSample P unitLaw) (t r : ℝ) (n : ℕ) (w : Ω) (h k : ℝ) :=
  ∑ j ∈ Finset.range n, (slice t r (s.obs j w) k h -
    slice t r (s.obs j w) k 0 - centeredGain t r (s.obs j w) h)

private theorem pole_abs_sum (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    {p : ℕ → ℝ} (hi : Interior t r p n h) :
    ∑ j ∈ Finset.range n, |poleTerm t r (p j) h - basePole t r (p j)| =
      |(∑ j ∈ Finset.range n, poleTerm t r (p j) h) -
        ∑ j ∈ Finset.range n, basePole t r (p j)| := by
  rw [← Finset.sum_sub_distrib]
  rcases pole_sign ht hi with hs | hs
  · have hp (j) (hj : j ∈ Finset.range n) := sub_nonneg.mpr (hs j (Finset.mem_range.mp hj))
    rw [abs_of_nonneg (Finset.sum_nonneg hp)]
    exact Finset.sum_congr rfl fun j hj ↦ abs_of_nonneg (hp j hj)
  · have hp (j) (hj : j ∈ Finset.range n) := sub_nonpos.mpr (hs j (Finset.mem_range.mp hj))
    rw [abs_of_nonpos (Finset.sum_nonpos hp), ← Finset.sum_neg_distrib]
    exact Finset.sum_congr rfl fun j hj ↦ abs_of_nonpos (hp j hj)

theorem side_bound (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hy : ∀ j, y.obs j w = gap t r (s.obs j w))
    (A : Control t r) (hn : 0 < n)
    (hp : ∀ j < n, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (hk : ∀ j < n, 0 < gap r t (1 - s.obs j w) + k)
    (ha : Accurate y n w ((n : ℝ) ^ t * h) 1)
    (hbox : max |h| |k| < A.ε) (hD : max |h| |k| ≤ K * logWindow n)
    (hρ : ρ ∈ Ioc (0 : ℝ) 1)
    (h1 : A.C * ρ ^ A.η ≤ ((n : ℝ) ^ δ)⁻¹)
    (h2 : A.C * ρ ^ (A.η - 1) * (K * logWindow n) ≤ ((n : ℝ) ^ (1 - t + δ))⁻¹) :
    |sideError s t r n w h k| ≤ |(n:ℝ)^t * h| *
      (|scaledSum s (smoothTerm t r) t n w| + |scaledSum s (basePole t r) (t+δ) n w| +
        ((n:ℝ)^δ)⁻¹ * (1 + empiricalMean s A.G n w)) := by
  have hn' : (0:ℝ) < n := by exact_mod_cast hn
  have hn0 := Real.rpow_pos_of_pos hn' t
  let p := fun j ↦ s.obs j w
  have hi : Interior t r p n h := by
    intro j hj
    have hf := ha.1 j hj
    simp only [rate,hy,← mul_add,mul_pos_iff_of_pos_left hn0] at hf
    exact ⟨Path.gap_pos' ht hr (hp j hj),hf⟩
  have hs := ha.2
  rw [score_identity y hn w _ hy,mul_div_cancel_left₀ _ hn0.ne',
    abs_div,abs_of_pos hn0,div_lt_iff₀ hn0,one_mul] at hs
  have hρ0 := hρ.1
  have hC := A.C_pos
  have h2' := (mul_le_mul_of_nonneg_left hD
    (show 0 ≤ A.C * ρ ^ (A.η-1) by positivity)).trans h2
  have hc (j : ℕ) (hj : j ∈ Finset.range n) :
      |correction t r (p j) k h| ≤ (((n:ℝ)^δ)⁻¹ *
        |poleTerm t r (p j) h - basePole t r (p j)| +
        ((n:ℝ)^(1-t+δ))⁻¹ * A.G (p j)) * |h| := by
    have hj' := Finset.mem_range.mp hj
    refine (A.bound (hp j hj') (hi j hj').2 (hk j hj') hbox hρ).trans ?_
    exact mul_le_mul_of_nonneg_right (add_le_add
      (mul_le_mul_of_nonneg_right h1 (abs_nonneg _))
      (mul_le_mul_of_nonneg_right h2' (A.nonneg _))) (abs_nonneg _)
  have hsum := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hc)
  rw [← Finset.sum_mul, Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum,
    pole_abs_sum ht hi] at hsum
  have hsum' := hsum.trans (mul_le_mul_of_nonneg_right
    (add_le_add (mul_le_mul_of_nonneg_left ((abs_sub _ _).trans (add_le_add hs.le le_rfl))
      (by positivity)) le_rfl) (abs_nonneg _))
  have he : sideError s t r n w h k = (∑ j ∈ Finset.range n, correction t r (p j) k h) +
      h * ∑ j ∈ Finset.range n, smoothTerm t r (p j) := by
    unfold sideError correction p
    rw [Finset.mul_sum,← Finset.sum_add_distrib]
    simp only [sub_add_cancel]
  rw [he]
  refine (abs_add_le _ _).trans ((add_le_add hsum' le_rfl).trans_eq ?_)
  unfold scaledSum empiricalMean p
  rw [abs_mul,abs_mul,abs_div,abs_div,abs_of_pos hn0,
    abs_of_pos (Real.rpow_pos_of_pos hn' (t+δ)),smul_eq_mul,
    Real.rpow_add hn',Real.rpow_add hn',Real.rpow_sub hn',Real.rpow_one]
  field_simp
  ring

end Gain

/-- Actual fixed-shape log likelihood gain minus both canonical gains. -/
def gainError (s : IIDSample P unitLaw) (t r : ℝ) (n : ℕ) (w : Ω) (h k : ℝ) :=
  (∑ j ∈ Finset.range n, fixedGain t r (inside (s.obs j w)) h k) -
    (Window.sampleLog 1 (1/t) (leftGaps s t r) ((n:ℝ)^t * h) n w +
     Window.sampleLog 1 (1/r) (rightGaps s t r) ((n:ℝ)^r * k) n w)

theorem gainError_eq (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r) (hn : 0 < n)
    (hh : ∀ j < n, 0 < gap t r (inside (s.obs j w)) + h)
    (hk : ∀ j < n, 0 < gap r t (1 - inside (s.obs j w)) + k) :
    gainError s t r n w h k =
      Gain.sideError (orientedLeft s) t r n w h 0 +
      Gain.sideError (orientedRight s) r t n w k h := by
  unfold gainError Gain.sideError
  rw [← centeredGain_sum (leftGaps s t r) hn (w:=w)
    (p:=fun j ↦ inside (s.obs j w)) (fun _ ↦ rfl),
    ← centeredGain_sum (rightGaps s t r) hn (w:=w)
    (p:=fun j ↦ 1-inside (s.obs j w)) (fun _ ↦ rfl),
    ← Finset.sum_add_distrib,← Finset.sum_sub_distrib,← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun j hj ↦ ?_
  have hj' := Finset.mem_range.mp hj
  simp only [orientedLeft,orientedRight,gain_decomposition ht hr (inside_mem _) (hh j hj')
    (hk j hj'),Gain.correction]
  ring

end Asymptotics.FKMLFractional

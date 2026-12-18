module

public import Asymptotics.Families.TukeyAliasCost
import all Asymptotics.Families.TukeyAliasGlobal
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyWideWald
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The Tukey log likelihood relative to the shortest uniform interval

## Deviations

Center and radius are in true halfwidth units. The extended likelihood
is evaluated on the closed interval at shape one and strictly inside
the support at smaller shapes.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {μ b m r s h c D δ : ℝ} {X w : ℕ → ℝ} {n k : ℕ} {e : Fin k ↪ Fin 3}

def candidate (μ b m r s : ℝ) := fixed (μ+b*m) (b*r) s

def domainAt (e : Fin k ↪ Fin 3) (μ b : ℝ) := trialDomain e ∩ range (slice e (principal μ b))

theorem candidate_mem (hb : 0 < b) (hr : 0 < r) (hs : s ∈ strip)
    (he : 1 ∈ range e) (he' : 2 ∈ range e) (hm : 0 ∉ range e → m = 0) :
    candidate μ b m r s ∈ domainAt e μ b := by
  have hp : candidate μ b m r s ∈ fitDomain :=
    ⟨mul_pos (mul_pos hb hr) (strip_pos hs), show (-1:ℝ) ≤ s by linarith [hs.1], hs.2⟩
  constructor
  · unfold trialDomain
    split
    · exact hp
    exact fit_wide hp
  · rw [slice, Held.chart_range]
    intro i hi
    fin_cases i
    · change μ + b*m = μ
      rw [hm hi, mul_zero, add_zero]
    · exact (hi he).elim
    · exact (hi he').elim

def base (n : ℕ) (b h : ℝ) := -(n:ℝ) * log (2*(b*h))

def value (X : ℕ → ℝ) (n : ℕ) (q : V) := ∑ i ∈ Finset.range n, logE (X i) q

def part (w : ℕ → ℝ) (n : ℕ) (m r s : ℝ) :=
  ∑ i ∈ Finset.range n, gain (moved m r (w i)/2) s

def raw (w : ℕ → ℝ) (n : ℕ) (s : ℝ) :=
  ∑ i ∈ Finset.range n, gain ((1 + w i)/2) s

def mass (w : ℕ → ℝ) (n : ℕ) :=
  ∑ i ∈ Finset.range n, edge (1 + w i)^(-power)

theorem candidate_value (hb : 0 < b) (hh : 0 < h) (hr : 0 < r) (hs : s ∈ strip)
    (hw : ∀ i, w i = (X i - μ) / b) (hi : ∀ i < n, |w i - m| < r) :
    value X n (candidate μ b m r s) =
      ((base n b h + (part w n m r s - cost n h r) : ℝ) : EReal) := by
  have hf (i : ℕ) (hin : i < n) :
      logE (X i) (candidate μ b m r s) =
        ((gain (moved m r (w i)/2) s - log (2*(b*r)) : ℝ) : EReal) := by
    have hj : moved m r (w i) = 1 + (X i - (μ+b*m))/(b*r) := by
      rw [moved, hw]; field_simp; ring
    have hh' := moved_mem (hi i hin)
    rw [hj] at hh' ⊢
    exact fixed_log (mul_pos hb hr) ⟨by linarith [hh'.1], by linarith [hh'.2]⟩ hs
  unfold value
  rw [Finset.sum_congr rfl (fun i hi ↦ hf i (Finset.mem_range.mp hi)),
    ← Frechet.coe_sum_ereal, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_range, nsmul_eq_mul]
  congr 1
  unfold base part cost
  rw [log_div hr.ne' hh.ne', log_mul two_ne_zero (mul_pos hb hh).ne',
    log_mul two_ne_zero (mul_pos hb hr).ne', log_mul hb.ne' hr.ne', log_mul hb.ne' hh.ne']
  ring

theorem hull_value (hb : 0 < b) (hh : 0 < h)
    (hw : ∀ i, w i = (X i - μ) / b) (he : encloses w n c h) :
    value X n (candidate μ b c h 1) = (base n b h : EReal) := by
  have hi (i) (hin : i < n) : |X i - (μ+b*c)| ≤ b*h := by
    rw [show X i - (μ+b*c) = b*(w i-c) by rw [hw]; field_simp; ring, abs_mul, abs_of_pos hb]
    exact mul_le_mul_of_nonneg_left (he i hin) hb.le
  rw [value, candidate, fixed_one, uniform_total (q := principal _ _) (mul_pos hb hh) rfl hi]
  rw [one_div, log_inv, mul_neg, base, neg_mul]
  rfl

private theorem change_one {x y : ℝ} (hs : s ∈ strip)
    (hx : x ∈ Ioo (0 : ℝ) 2) (hy : y ∈ Ioo (0 : ℝ) 2) :
    gain (y/2) s - gain (x/2) s =
      log (density y (subuniformParam s)) - log (density x (subuniformParam s)) := by
  rw [gain_eq (u := y/2) ⟨by linarith [hy.1], by linarith [hy.2]⟩ hs,
    gain_eq (u := x/2) ⟨by linarith [hx.1], by linarith [hx.2]⟩ hs,
    mul_div_cancel₀ _ two_ne_zero, mul_div_cancel₀ _ two_ne_zero]
  ring

theorem upper_error (hs : s ∈ strip) (hs' : s < 1) (hw : ∀ i, |w i| < 1)
    (hi : ∀ i < n, |w i - m| < r) (hd : ∀ i < n, |moved m r (w i) - (1 + w i)| ≤ D) :
    part w n m r s - raw w n s ≤ (2*(1-s)/s/power * D^power) * mass w n := by
  rw [part, raw, mass, ← Finset.sum_sub_distrib, Finset.mul_sum]
  apply Finset.sum_le_sum
  intro i hin
  have hx : 1+w i ∈ Ioo (0 : ℝ) 2 := by
    constructor <;> linarith [(abs_lt.mp (hw i)).1, (abs_lt.mp (hw i)).2]
  have hy := moved_mem (hi i (Finset.mem_range.mp hin))
  rw [change_one hs hx hy]
  exact spatial_upper (strip_pos hs) hs' hx hy (by norm_num [power])
    (hd i (Finset.mem_range.mp hin))

theorem lower_error (hs : s ∈ strip) (hw : ∀ i, |w i| < 1)
    (hi : ∀ i < n, |w i - m| < r) (hd : ∀ i < n, |moved m r (w i) - (1 + w i)| ≤ D)
    (hp : 0 < δ) (hm : ∀ i < n, δ ≤ edge (moved m r (w i))) :
    raw w n s - part w n m r s ≤ (2*(1-s)/s/power * (D*(1+D/δ))^power) * mass w n := by
  rcases hs.2.eq_or_lt with h|h
  · subst s
    simp [part, raw, gain_zero]
  rw [part, raw, mass, ← Finset.sum_sub_distrib, Finset.mul_sum]
  apply Finset.sum_le_sum
  intro i hin
  have hx : 1+w i ∈ Ioo (0 : ℝ) 2 := by
    constructor <;> linarith [(abs_lt.mp (hw i)).1, (abs_lt.mp (hw i)).2]
  have hi' := Finset.mem_range.mp hin
  have hy := moved_mem (hi i hi')
  rw [change_one hs hy hx]
  exact spatial_lower (strip_pos hs) h hx hy (by norm_num [power]) (hd i hi') hp (hm i hi')

end Asymptotics.TukeyLambdaRegular.Alias
end
end

module

public import Asymptotics.Families.PowbendLogMoment

set_option linter.style.header false

/-!
# Uniform cutoff drift of the exponent score

The change in the expectation of log rank has order at most the cutoff
raised to any positive power β at most one for which the β moment exists
locally. A power above half the tail index is available for every exponent
in (1, 3). At the critical exponent three the bound is Lipschitz.

## Deviations

Only cutoffs between zero and one enter the local bound.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

theorem damping {u : ℝ} (hu : 0 ≤ u) (hb : 0 < β) (hu' : β ≤ 1) :
    1 - exp (-u) ≤ u ^ β := by
  rcases hu.eq_or_lt with h|h
  · simp [← h, zero_rpow hb.ne']
  rcases le_total u 1 with h1|h1
  · have hh := rpow_le_rpow_of_exponent_ge h h1 hu'
    rw [rpow_one] at hh
    linarith [add_one_le_exp (-u)]
  · linarith [one_le_rpow h1 hb.le, exp_pos (-u)]

theorem atom_drift {a : ℝ} (ha : a ≤ q) (ht : 0 ≤ t) (hb : 0 < β) (hb' : β ≤ 1) (k : ℕ) :
    weight (q, 0) k - weight (q, t) k ≤ t ^ β * weight (a - β, 0) k := by
  have hw : weight (q, t) k = weight (q, 0) k * exp (-(t * rank k)) := by
    rw [weight, weight, ← exp_add]
    unfold potential
    congr 1
    ring
  have h := damping (mul_nonneg ht (rank_pos k).le) hb hb'
  rw [mul_rpow ht (rank_pos k).le] at h
  rw [hw, ← wt_rpow]
  calc
    _ = weight (q, 0) k * (1 - exp (-(t * rank k))) := by ring
    _ ≤ weight (a, 0) k * (t ^ β * rank k ^ β) := by
      have := rank_pos k
      exact (mul_le_mul_of_nonneg_left h (weight_pos _ _).le).trans
        (mul_le_mul_of_nonneg_right (wt_le ha le_rfl k) (by positivity))
    _ = _ := by ring

theorem B_nonneg (s t : ℝ) : 0 ≤ B s t :=
  tsum_nonneg fun k ↦ mul_nonneg (weight_pos _ _).le (L_nonneg k)

theorem B_le {a : ℝ} (ha : 1 < a) (hq : a ≤ q) (ht : 0 ≤ t) : B q t ≤ B a 0 :=
  (sum_B (ha.trans_le hq) ht).tsum_le_tsum (fun k ↦
    mul_le_mul_of_nonneg_right (wt_le hq ht k) (L_nonneg k)) (sum_B ha le_rfl)

theorem Z_ge (hq : 1 < q) (ht : 0 ≤ t) : exp (-t) ≤ Z (q, t) := by
  have h := (summable_weight (Boundary.valid hq ht)).le_tsum 0
    (fun k _ ↦ (weight_pos _ k).le)
  simpa [weight, potential, rank, Z] using h

theorem Z_drift {a : ℝ} (ha : 1 < a - β) (hq : a ≤ q) (ht : 0 ≤ t)
    (hb : 0 < β) (hb' : β ≤ 1) :
    |Z (q, 0) - Z (q, t)| ≤ t ^ β * Z (a - β, 0) := by
  have hq' : 1 < q := by linarith
  have h0 := summable_weight (Boundary.valid hq' le_rfl)
  have h1 := summable_weight (Boundary.valid hq' ht)
  have hle : Z (q, t) ≤ Z (q, 0) := h1.tsum_le_tsum (wt_le le_rfl ht) h0
  rw [abs_of_nonneg (sub_nonneg.mpr hle), Z, Z, Z, ← h0.tsum_sub h1, ← tsum_mul_left]
  exact (h0.sub h1).tsum_le_tsum (atom_drift hq ht hb hb')
    ((summable_weight (Boundary.valid ha le_rfl)).mul_left _)

theorem B_drift {a : ℝ} (ha : 1 < a - β) (hq : a ≤ q) (ht : 0 ≤ t)
    (hb : 0 < β) (hb' : β ≤ 1) :
    |B q t - B q 0| ≤ t ^ β * B (a - β) 0 := by
  have hq' : 1 < q := by linarith
  have h0 := sum_B hq' le_rfl
  have h1 := sum_B hq' ht
  rw [abs_sub_comm, abs_of_nonneg (sub_nonneg.mpr (B_le hq' le_rfl ht)), B, B, B,
    ← h0.tsum_sub h1, ← tsum_mul_left]
  refine (h0.sub h1).tsum_le_tsum (fun k ↦ ?_) ((sum_B ha le_rfl).mul_left _)
  rw [← sub_mul, ← mul_assoc]
  exact mul_le_mul_of_nonneg_right (atom_drift hq ht hb hb' k) (L_nonneg k)

def drift (a β : ℝ) := (B (a - β) 0 + B a 0 * Z (a - β, 0)) / exp (-1)

theorem drift_nonneg {a : ℝ} (ha : 1 < a - β) : 0 ≤ drift a β :=
  div_nonneg (add_nonneg (B_nonneg _ _) (mul_nonneg (B_nonneg _ _)
    (Z_pos (Boundary.valid ha le_rfl)).le)) (exp_pos _).le

theorem M_drift {a : ℝ} (ha : 1 < a - β) (hq : a ≤ q) (ht : 0 ≤ t) (ht' : t ≤ 1)
    (hb : 0 < β) (hb' : β ≤ 1) :
    |M q t - M q 0| ≤ drift a β * t ^ β := by
  have ha' : 1 < a := by linarith
  have hq' := ha'.trans_le hq
  have hz := Z_pos (Boundary.valid hq' ht)
  have hz' := Z_pos (Boundary.valid hq' le_rfl)
  have hz1 : 1 ≤ Z (q, 0) := by simpa using Z_ge hq' le_rfl
  have hm : |M q 0| ≤ B a 0 := by
    rw [abs_of_nonneg (show 0 ≤ M q 0 from div_nonneg (B_nonneg _ _) hz'.le)]
    exact (div_le_self (B_nonneg q 0) hz1).trans (B_le ha' hq le_rfl)
  have he : M q t - M q 0 =
      ((B q t - B q 0) + M q 0 * (Z (q, 0) - Z (q, t))) / Z (q, t) := by
    unfold M
    field_simp
    ring
  rw [he, abs_div, abs_of_pos hz]
  have hlow : exp (-1) ≤ Z (q, t) := (exp_le_exp.mpr (neg_le_neg ht')).trans (Z_ge hq' ht)
  refine (div_le_div_of_nonneg_left (abs_nonneg _) (exp_pos _) hlow).trans ?_
  rw [drift, div_mul_eq_mul_div]
  apply div_le_div_of_nonneg_right _ (exp_pos _).le
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul]
  have h := mul_le_mul hm (Z_drift ha hq ht hb hb') (abs_nonneg _) (B_nonneg a 0)
  linarith [B_drift ha hq ht hb hb']

/-- A local exponent interval, a Hölder power and an explicit finite
constant. The last clause distinguishes power and critical separation. -/
structure Control (s : ℝ) where
  a : ℝ
  β : ℝ
  lower : 1 < a - β
  upper : a < s
  pos : 0 < β
  le : β ≤ 1
  gap : s - 1 < 2 * β ∨ (β = 1 ∧ s ≤ 3)

theorem has_control (hs : 1 < s) (hu : s ≤ 3) : Nonempty (Control s) := by
  by_cases h : 2 < s
  · exact ⟨⟨(2+s)/2, 1, by linarith, by linarith, one_pos, le_rfl, Or.inr ⟨rfl, hu⟩⟩⟩
  · exact ⟨⟨(1+7*s)/8, 3*(s-1)/4, by linarith, by linarith, by linarith,
      by linarith, Or.inl (by linarith)⟩⟩

namespace Control

variable (c : Control s)

def K := drift c.a c.β

theorem K_nonneg : 0 ≤ c.K := drift_nonneg c.lower

theorem base : 1 < c.a := by linarith [c.pos, c.lower]

include c in
theorem shape : 1 < s := c.base.trans c.upper

theorem bound (hq : c.a ≤ q) (ht : 0 ≤ t) (ht' : t ≤ 1) :
    |M q t - M q 0| ≤ c.K * t ^ c.β :=
  M_drift c.lower hq ht ht' c.pos c.le

end Control

end
end Asymptotics.Powbend.Singular

end

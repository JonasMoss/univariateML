module

public import Asymptotics.Families.TukeyAliasBounds
import all Asymptotics.Families.TukeyAliasGlobal
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyLambdaBase
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform and inward branches of a global Tukey maximum

## Deviations

Shape and scale are free. Location may be fixed at its true value.
The comparison holds for every maximizer satisfying the stated
localization on the same sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {n : ℕ} {w X : ℕ → ℝ} {F : Prop} {μ b c h K a δ z m r s : ℝ}

variable {k : ℕ} {e : Fin k ↪ Fin 3} {q : V}

def wins (e : Fin k ↪ Fin 3) (μ b : ℝ) (X : ℕ → ℝ) (n : ℕ) (q : V) :=
  q ∈ domainAt e μ b ∧ IsMaxOn (value X n) (domainAt e μ b) q

theorem Comparison.enlarge {d v ε η : ℝ} (hc : Comparison z ε v d) (he : ε ≤ η) :
    Comparison z η v d := by
  refine ⟨hc.feasible, hc.uniform, by linarith [hc.trial], hc.upper.trans ?_⟩
  have hv := hc.feasible
  gcongr

theorem ProfileData.compare (H : ProfileData (0 ∈ range e) w n c h K a δ z)
    (hb : 0 < b) (hw : ∀ i, w i = (X i - μ) / b)
    (he : 1 ∈ range e) (he' : 2 ∈ range e)
    (hq : wins e μ b X n q) (hl : Localized μ b δ n X q) :
    ∃ L : ℝ, value X n q = (L : EReal) ∧
      Comparison z (allowance K a) (localShape n (q 2)) (2*(L-base n b h)) := by
  have hh : 0 < h := by linarith [H.radius.1]
  have h1 : (1:ℝ) ∈ strip := by norm_num [strip]
  have hu := hq.2 (candidate_mem (μ := μ) hb hh h1 he he' H.hull.center)
  change value X n (candidate μ b c h 1) ≤ value X n q at hu
  rw [hull_value hb hh hw H.hull.cover] at hu
  have hn := H.pos
  have ha := H.tol
  have ht : 0 < a/n := by positivity
  obtain ⟨u, hus, hlower⟩ := H.lower
  have hl' := hq.2 (candidate_mem (μ := μ) hb (add_pos hh ht) hus he he' H.hull.center)
  change value X n (candidate μ b c (h+a/n) u) ≤ value X n q at hl'
  rw [candidate_value hb hh (add_pos hh ht) hus hw
    (fun i hi ↦ (H.hull.cover i hi).trans_lt (lt_add_of_pos_right _ ht))] at hl'
  suffices ∃ L : ℝ, value X n q = (L : EReal) ∧
      2*(L-base n b h) ≤ 2*(z+allowance K a)*localShape n (q 2) -
        (information-allowance K a)*(localShape n (q 2))^2 by
    obtain ⟨L, hL, hU⟩ := this
    rw [hL, EReal.coe_le_coe_iff] at hu hl'
    exact ⟨L, hL, mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr hl.shape.2),
      by linarith, by linarith, hU⟩
  let m := (q 0-μ)/b
  let r := q 1 / q 2 / b
  have hm : 0 ∉ range e → m = 0 := by
    intro hd
    have hc := hq.1.2
    rw [slice, Held.chart_range] at hc
    have h0 : q 0 = μ := hc 0 hd
    simp [m, h0]
  have hr : r ≤ 1+δ := by
    have : |r-1| < δ := hl.radius
    linarith [(abs_lt.mp this).2]
  have hv (i) : |w i-m| = |X i-q 0|/b := by
    rw [hw, show (X i-μ)/b - m = (X i-q 0)/b by unfold m; ring,
      abs_div, abs_of_pos hb]
  have hc : encloses w n m r := by
    intro i hi
    rw [hv]
    exact div_le_div_of_nonneg_right (hl.supported i hi) hb.le
  have hrh : h ≤ r := by linarith [H.hull.least m r hm hc, abs_nonneg (m-c)]
  have hrp := hh.trans_le hrh
  rcases hl.shape.2.eq_or_lt with hq2|hq2
  · have hq1 : q 1 = b*r := by unfold r; rw [hq2, div_one, mul_div_cancel₀ _ hb.ne']
    have hq1' : 0 < q 1 := hq1.symm ▸ mul_pos hb hrp
    have hle : log (2*(b*h)) ≤ log (2*q 1) :=
      log_le_log (by positivity) (by rw [hq1]; gcongr)
    refine ⟨-(n:ℝ)*log (2*q 1), ?_, ?_⟩
    · rw [value, uniform_total hq1' hq2 (fun i hi ↦ by simpa [hq2] using hl.supported i hi),
        one_div, log_inv, mul_neg, neg_mul]
    · rw [hq2, localShape]
      unfold base
      linarith [mul_le_mul_of_nonneg_left hle hn.le]
  have hi (i) (hi' : i < n) : |w i-m| < r := by
    rw [hv]
    exact div_lt_div_of_pos_right (hl.interior hq2 i hi') hb
  have hs' : q 2 ∈ Ico (1-δ) 1 := ⟨by linarith [hl.inward], hq2⟩
  have hs'' : q 2 ∈ strip := ⟨by linarith [hs'.1, H.localCap], hq2.le⟩
  have hqeq : q = candidate μ b m r (q 2) := by
    have hp := hl.shape.1
    ext i
    fin_cases i
    · change q 0 = μ + b*m
      unfold m; field_simp; ring
    · change q 1 = b*r*q 2
      unfold r; field_simp
    · rfl
  refine ⟨base n b h + (part w n m r (q 2) - cost n h r), ?_, ?_⟩
  · exact (congrArg (value X n) hqeq).trans (candidate_value hb hh hrp hs'' hw hi)
  rw [add_sub_cancel_left]
  exact H.upper hs' hm hi hr

end Asymptotics.TukeyLambdaRegular.Alias
end
end

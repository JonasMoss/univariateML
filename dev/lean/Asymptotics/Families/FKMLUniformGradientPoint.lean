module

public import Asymptotics.Families.FKMLUniformGradientMean
public import Asymptotics.Families.FKMLUniformMove
import all Asymptotics.Families.FKMLUniformMove
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Dropping a single deficit in the free FKML support chart

## Deviations
Assumes positive likelihood and sufficiently small reciprocal shape deficits.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Secant
open Move TukeyLambdaRegular

variable {l u x c d p q w t : ℝ} {C : Pair} {b : Bool} {m S : ℝ}

def drop (b : Bool) (C : Pair) : Pair := fun a ↦ if a = b then 0 else C a

theorem drop_mem {f : Bool → Bool} (b : Bool) (h : C ∈ feasible f) :
    drop b C ∈ feasible f := by
  intro a
  unfold drop
  split
  · exact ⟨le_rfl, fun _ ↦ rfl⟩
  · exact h a

theorem drop_pos {f : Bool → Bool} (b : Bool) (h : C ∈ feasible f) (hl : l < u)
    (hx : 0 < density x (chart l u C)) :
    0 < density x (chart l u (drop b C)) := by
  rw [chart_density hl (drop_mem b h)]
  rw [chart_density hl h] at hx
  exact ⟨hx.1.imp_right fun ht ↦ ⟨ht.1, by simp [drop, ht.2]⟩,
    hx.2.imp_right fun ht ↦ ⟨ht.1, by simp [drop, ht.2]⟩⟩

private theorem rank (b : Bool) (hx : 0 < density x (chart l u C)) (hl : l < u)
    (h : ∀ a, C a ∈ Icc (0 : ℝ) 1) :
    ∃ p ∈ Icc (0 : ℝ) 1, (if b then u - x else x - l) = (u - l) * Move.pos (C b) (C (!b)) p ∧
      log (density x (chart l u C)) + log (u - l) = readout (C b) (C (!b)) p ∧
      (p = 0 → C b = 0) ∧ (1 - p = 0 → C (!b) = 0) := by
  obtain ⟨p, hp, he, hw, h0, h1⟩ := Move.rank (h false) (h true) hl hx
  cases b
  · exact ⟨p, hp, he, hw, h0, h1⟩
  refine ⟨1 - p, Move.complement hp, ?_, ?_, h1, by simpa using h0⟩
  · simp only [ite_true, Bool.not_true, Move.flip (h false) (h true)]
    linarith
  rw [hw, readout, readout, Bool.not_true, sub_sub_cancel, add_right_comm (2 : ℝ), add_comm (exp _)]

private theorem pow {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) (hc : 0 ≤ c) :
    p ^ (1 + c)⁻¹ ∈ Ioo (0 : ℝ) 1 ∧ (p ^ (1 + c)⁻¹) ^ (1 + c) = p ∧
    (p ^ (1 + c)⁻¹) ^ (-c) = exp (term c p) := by
  have hp0 := hp.1
  refine ⟨⟨by positivity, rpow_lt_one hp0.le hp.2 (by positivity)⟩, ?_, ?_⟩
  · rw [← rpow_mul hp0.le, inv_mul_cancel₀ (by positivity), rpow_one]
  rw [← rpow_mul hp0.le, rpow_def_of_pos hp0, term]
  congr 1
  field_simp
  ring

private theorem inside (hc : c ∈ Icc (0 : ℝ) 1) (hd : d ∈ Icc (0 : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) (he : Move.pos c d p = x) (hx : x ∈ Ioo (0 : ℝ) 1) :
    p ∈ Ioo (0 : ℝ) 1 := by
  have h1 := (fact hc).2.1
  have h2 := (fact hd).2.1
  have h3 : 0 < 2 + c + d := by linarith [hc.1, hd.1]
  constructor
  · exact hp.1.lt_of_ne fun h ↦ by
      have hh := (he.symm.trans_le (Move.floor hc hd hp))
      rw [← h, zero_rpow h1.ne'] at hh
      exact hx.1.not_ge hh
  exact hp.2.lt_of_ne fun h ↦ by
    have hh := Move.floor hd hc (Move.complement hp)
    rw [Move.flip hc hd, he, h, sub_self, zero_rpow h2.ne'] at hh
    exact hx.2.not_ge (by linarith)

private theorem one (hc : c ∈ Icc (0 : ℝ) 1) (hd : d ∈ Icc (0 : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) (he : Move.pos c d p = 1) : p = 1 := by
  have h1 := he.symm.trans_le (Move.floor hc hd hp)
  exact hp.2.eq_or_lt.resolve_right fun hp' ↦
    h1.not_gt (rpow_lt_one hp.1 hp' (fact hc).2.1)

private theorem inner {ε δ : ℝ} (hd : d ∈ Icc (0 : ℝ) 1)
    (hc : c ∈ Ioc (0 : ℝ) (1 / 4)) (hx : x ∈ Ioo (0 : ℝ) 1) (hw : w ∈ Ioo (0 : ℝ) 1)
    (hp : p ∈ Icc (0 : ℝ) 1) (hq : q ∈ Icc (0 : ℝ) 1)
    (he : Move.pos c d p = x) (hg : Move.pos 0 d q = x)
    (hk : ∀ {U V R q : ℝ}, Eqns c d U V R q x →
      kernel c d U V R q x ≤ limit w + ε * (1 - log w - log (1 - w)))
    (ht : 0 ≤ δ) (ht' : log x ≤ log w + δ) :
    readout c d p - readout 0 d q ≤ c * ((1 + log w) / 2 + δ + c * (-log w) +
      d * (limit w + ε * (1 - log w - log (1 - w)))) := by
  have hc0 := hc.1
  have hd0 := hd.1
  have hp' := inside ⟨hc0.le, by linarith [hc.2]⟩ hd hp he hx
  have hq' := inside ⟨le_rfl, zero_le_one⟩ hd hq hg hx
  obtain ⟨hU, hU', hU''⟩ := pow hp' hc0.le
  obtain ⟨hV, hV', hV''⟩ := pow (show 1 - p ∈ Ioo (0 : ℝ) 1 from
    ⟨sub_pos.mpr hp'.2, sub_lt_self _ hp'.1⟩) hd0
  obtain ⟨hR, hR', hR''⟩ := pow (show 1 - q ∈ Ioo (0 : ℝ) 1 from
    ⟨sub_pos.mpr hq'.2, sub_lt_self _ hq'.1⟩) hd0
  have h : Eqns c d (p ^ (1 + c)⁻¹) ((1 - p) ^ (1 + d)⁻¹) ((1 - q) ^ (1 + d)⁻¹) q x := by
    refine ⟨hc0.le, hc.2, hd0, hU, hV, hR, hq', hx, by rw [hU', hV'];ring, by rw [hR'];ring, ?_, ?_⟩
    · rw [← he, Move.pos, mul_div_cancel₀ _ (by positivity)]
    rw [← hg, Move.pos]
    simp only [add_zero, inv_one, rpow_one, one_mul, mul_div_cancel₀ _ (by positivity : 2 + d ≠ 0)]
  have H := secant h hw ht ht'
  simp only [value, hU'', hV'', hR'', neg_zero, rpow_zero] at H
  simp only [readout, term, add_zero, inv_one, sub_self, zero_mul, exp_zero]
  simp only [term, add_zero] at H
  exact H.trans (mul_le_mul_of_nonneg_left
    (add_le_add_right (mul_le_mul_of_nonneg_left (hk h) hd0) _) hc0.le)


theorem coord_flip (hs : 0 < S) (b : Bool) :
    coord (!b) m S x = 1 - coord b m S x := by
  cases b <;> simp [coord, orient] <;> field_simp <;> ring

private theorem position (hs : 0 < S) (hl : l < u) (hx : x ∈ Ioo (m - S) (m + S))
    (hw : x ∈ Icc l u) (hp : (if b then u - x else x - l) = (u - l) * p) :
    let t := Alias.edge (2 * coord false m S x)
    0 < t ∧ t ≤ 2 * coord b m S x ∧ |p - coord b m S x| ≤ motion m S l u / (2 * S) := by
  have he : x - (m - S) = (m + S - (m - S)) * coord false m S x := by
    simp [coord, orient]; field_simp; ring
  cases b
  · have hh := estimate hs hl hx hw hp he
    exact ⟨hh.1, hh.2.1, hh.2.2.2⟩
  have hh := estimate hs hl hx hw (P := 1 - p) (by simp only [ite_true] at hp;linarith) he
  have he' : coord true m S x = 1 - coord false m S x := coord_flip hs false
  rw [he', show p - (1 - coord false m S x) = -((1 - p) - coord false m S x) by ring, abs_neg]
  exact ⟨hh.1, hh.2.2.1, hh.2.2.2⟩

def errorFactor (m S l u : ℝ) := 4 * (2 * (motion m S l u / (2 * S))) ^ exponent

theorem point (hs : 0 < S) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ {b : Bool} {l u x : ℝ} {C : Pair}, l < u → x ∈ Ioo (m - S) (m + S) →
      (∀ a, C a ∈ Icc (0 : ℝ) δ) → 0 < C b → motion m S l u / (2 * S) ≤ δ →
      0 < density x (chart l u C) →
      log (density x (chart l u C)) - log (density x (chart l u (drop b C))) ≤
      C b * ((1 + log (coord b m S x)) / 2 + errorFactor m S l u * moment m S x +
        C b * depth b m S x + C (!b) * (limit (coord b m S x) +
          ε * (1 + depth b m S x + depth (!b) m S x))) := by
  obtain ⟨δ, hδ, hk⟩ := uniform hε
  refine ⟨min δ (1 / 4), by positivity, ?_⟩
  intro b l u x C hl hx hc hc0 hD hp
  have hd (a) : C a ≤ δ := le_trans (hc a).2 (min_le_left _ _)
  have hc' (a) : C a ≤ 1 / 4 := le_trans (hc a).2 (min_le_right _ _)
  have hb (a) : C a ∈ Icc (0 : ℝ) 1 := ⟨(hc a).1, by linarith [hc' a]⟩
  have hf : C ∈ feasible (fun _ ↦ true) := fun a ↦ ⟨(hc a).1, by simp⟩
  have hd' (a) : drop b C a ∈ Icc (0 : ℝ) 1 := by
    unfold drop; split
    · exact ⟨le_rfl, zero_le_one⟩
    · exact hb _
  obtain ⟨p, hp', ep, gp, h0, h1⟩ := rank b hp hl hb
  obtain ⟨q, hq, eq, gq, _, _⟩ := rank b (drop_pos b hf hl hp) hl hd'
  have hne : (!b) ≠ b := by cases b <;> decide
  simp only [drop, ite_true, ite_eq_right hne] at eq gq
  have he := mul_left_cancel₀ (sub_pos.mpr hl).ne' (eq.symm.trans ep)
  let P := Move.pos (C b) (C (!b)) p
  have hw := Move.closed (hb false) (hb true) hl hp
  have hp0 : 0 < p := hp'.1.lt_of_ne fun he ↦ hc0.ne' (h0 he.symm)
  have hP : P ∈ Ioc (0 : ℝ) 1 := by
    have ho := (chart_density hl hf x).mp hp
    have ht : 0 < (if b then u - x else x - l) := by
      cases b
      · exact sub_pos.mpr (ho.1.resolve_right (fun h ↦ hc0.ne' h.2))
      · exact sub_pos.mpr (ho.2.resolve_right (fun h ↦ hc0.ne' h.2))
    have ho' : (if b then u - x else x - l) ≤ u - l := by
      split <;> linarith [hw.1, hw.2]
    rw [ep] at ht ho'
    exact ⟨pos_of_mul_pos_right ht (sub_pos.mpr hl).le,
      le_of_mul_le_mul_left (by rw [mul_one]; exact ho') (sub_pos.mpr hl)⟩
  obtain ⟨ht, ht', hm⟩ := position hs hl hx hw ep
  have hmo := div_nonneg (motion_nonneg m S l u) (by positivity : 0 ≤ 2 * S)
  have hz := coord_mem b hs hx
  have hl' := log_rise_closed (s := 1) (by norm_num) hP.1 hz.1 ht (by simpa using ht') hmo
    (by simpa using le_of_abs_le hm)
  let E := errorFactor m S l u * moment m S x
  have hE : 0 ≤ E := by unfold E errorFactor moment;positivity
  have hlog : log P ≤ log (coord b m S x) + E := by
    unfold E errorFactor moment
    linarith
  rw [show log (density x (chart l u C)) - log (density x (chart l u (drop b C))) =
    readout (C b) (C (!b)) p - readout 0 (C (!b)) q by linarith]
  rcases hP.2.eq_or_lt with heq|hlt
  · have hp1 := one (hb b) (hb (!b)) hp' heq
    have hq1 := one ⟨le_rfl, zero_le_one⟩ (hb (!b)) hq (he.trans heq)
    have hd0 := h1 (sub_eq_zero.mpr hp1.symm)
    rw [heq, log_one] at hlog
    rw [hp1, hq1, hd0, zero_mul, add_zero]
    simp only [readout, term, log_one, mul_zero, add_zero, inv_one, sub_self, zero_mul]
    have hbound := log_le_sub_one_of_pos (show 0 < (2 + C b) / 2 by positivity)
    rw [log_div (by positivity) (by norm_num)] at hbound
    have hd1 : 0 ≤ C b * depth b m S x :=
      mul_nonneg hc0.le (neg_nonneg.mpr (log_nonpos hz.1.le hz.2.le))
    change _ ≤ C b * (_ + E + _)
    nlinarith
  have hdepth : 1 + depth b m S x + depth (!b) m S x =
      1 - log (coord b m S x) - log (1 - coord b m S x) := by
    rw [← coord_flip hs b];rfl
  rw [hdepth]
  exact inner (hb (!b)) ⟨hc0, hc' b⟩ ⟨hP.1, hlt⟩ hz hp' hq rfl he
    (fun h ↦ hk h hz (hd _) (hd _) (hm.trans (hD.trans (min_le_left _ _)))) hE hlog

end Asymptotics.FKMLGlobal.Uniform.Cone.Secant

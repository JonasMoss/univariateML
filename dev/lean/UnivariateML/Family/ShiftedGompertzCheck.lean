module

public import UnivariateML.Generic.ArbReplay
public import UnivariateML.Family.ShapeFacesShiftedGompertz
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shifted Gompertz shape certificates at held rate

## Deviations

The input rationals represent the original data and rate. Strict signs
are required at the positive cuts. Invalid inputs and deferrals are external.
-/

@[expose] public section
namespace UnivariateML.ShiftedGompertzCheck

open Set Real Generic.RationalExp Generic.ArbReplay ShapeFacesShiftedGompertz

variable {n : ℕ} {x : Fin n → ℚ} {b : ℚ} {e : Fin n → ExpBall} {out : Option ℕ}

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

def term (t v : ℚ) := (1-v) / (1+t*(1-v)) - v

def score (e : Fin n → ExpBall) (q : ℚ) : Box :=
  ⟨∑ i, term q (min 1 (e i).value.hi), ∑ i, term q (e i).value.lo⟩

def Accept (x : Fin n → ℚ) (b : ℚ) (e : Fin n → ExpBall) (out : Option ℕ) :=
  0 < n ∧ 0 < b ∧ (∀ i, 0 ≤ x i ∧ (e i).Valid (-b * x i)) ∧ Cuts (score e) out

instance (x : Fin n → ℚ) (b : ℚ) (e : Fin n → ExpBall) (out : Option ℕ) :
    Decidable (Accept x b e out) := by unfold Accept; infer_instance

private noncomputable def f (t v : ℝ) := (1-v) / (1+t*(1-v)) - v

private theorem mono {t v w : ℝ} (ht : 0 ≤ t) (le : v ≤ w) (hw : w ≤ 1) :
    f t w ≤ f t v := by
  have pos (u : ℝ) (hu : u ≤ 1) : 0 < 1+t*(1-u) :=
    add_pos_of_pos_of_nonneg zero_lt_one (mul_nonneg ht (sub_nonneg.mpr hu))
  exact sub_le_sub ((div_le_div_iff₀ (pos w hw) (pos v (le.trans hw))).mpr
    (by linarith)) le

private theorem enclosure (hx : ∀ i, 0 ≤ data x i) (hb : (0 : ℝ) < b)
    (he : ∀ i, (e i).Valid (-b * x i)) (q : ℚ) (hq : 0 < q) :
    (score e q).Has (shapeScore (data x) b q) := by
  have eq : shapeScore (data x) b q = ∑ i, f q (exp (-(b : ℝ) * data x i)) := by
    simp only [f,shapeScore,survivalSum,Finset.sum_sub_distrib]
  have bound (i) := ExpBall.sound (he i)
  simp only [Box.Has,mem_Icc,Rat.cast_mul,Rat.cast_neg] at bound
  have hq' := (Rat.cast_pos (K := ℝ)).mpr hq
  have one (i) : exp (-(b : ℝ) * data x i) ≤ 1 :=
    exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hb.le) (hx i))
  rw [eq]
  unfold Box.Has score
  simp only [mem_Icc, Rat.cast_sum]
  constructor <;> apply Finset.sum_le_sum <;> intro i _
  · have h := mono hq'.le (le_min (one i) (bound i).2) (min_le_left _ _)
    simpa [term,f,data] using h
  · simpa [term,f,data] using mono hq'.le (bound i).1 (one i)

theorem Accept.correct (ok : Accept x b e out) :
    ∃ t ∈ Ici (0 : ℝ), IsMaxOn (logLik (data x) b) (Ici 0) t ∧
      (∀ u ∈ Ici (0 : ℝ), IsMaxOn (logLik (data x) b) (Ici 0) u → u = t) ∧ Result out t := by
  obtain ⟨hn,hb,h,cut⟩ := ok
  have hp : (0 : ℝ) < b := Rat.cast_pos.mpr hb
  have hx (i) : 0 ≤ data x i := Rat.cast_nonneg.mpr (h i).1
  obtain ⟨t,ht,best,uniq,zero,root⟩ := held_rate_score hn hx hp
  have anti : AntitoneOn (shapeScore (data x) b) (Ici 0) := by
    intro r hr s _ le
    unfold shapeScore
    refine sub_le_sub ?_ le_rfl
    apply Finset.sum_le_sum
    intro i _
    have u : 0 ≤ 1 - exp (-(b : ℝ) * data x i) :=
      sub_nonneg.mpr (exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (by linarith) (hx i)))
    exact div_le_div_of_nonneg_left u
      (add_pos_of_pos_of_nonneg zero_lt_one (mul_nonneg hr u))
      (add_le_add_right (mul_le_mul_of_nonneg_right le u) _)
  have atMax : shapeScore (data x) b t ≤ 0 := by
    rcases (show 0 ≤ t from ht).eq_or_lt with eq|pos
    · have hz := zero.mp eq.symm
      rw [← eq]
      simp [shapeScore,Finset.sum_sub_distrib,survivalSum]
      simp only [survivalSum,neg_mul] at hz
      linarith
    exact (root pos).le
  refine ⟨t,ht,best,uniq,cut.sound ht (enclosure hx hp (fun i ↦ (h i).2)) ?_⟩
  intro z hz
  constructor
  · intro pos
    exact lt_of_not_ge fun le ↦ pos.not_ge ((anti ht hz.le le).trans atMax)
  · intro neg
    exact lt_of_not_ge fun le ↦ neg.not_ge
      ((root (hz.trans_le le)).ge.trans (anti hz.le ht le))

end UnivariateML.ShiftedGompertzCheck

module

public import UnivariateML.Generic.ArbReplay
public import UnivariateML.Family.Ged
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Correctly rounded location of a fixed-scale generalized error fit

## Deviations

This checker requires shape above one, nonzero residuals at both ends
of the proposed bracket and strict score signs. The bracket may be the
full signed binary64 cell or a subinterval for joint scale verification.
The test may reject a correctly rounded midpoint tie or an exact zero.
It checks the supplied rational inputs independently of their conversion.
-/

@[expose] public section
namespace UnivariateML.GEDLocationCheck

open Set Real Generic.Binary64 Generic.ArbReplay Generic.RationalExp Ged

variable {n : ℕ} {x : Fin n → ℚ} {p s q u : ℚ} {w : ℕ} {lo hi : Fin n → PowerBall}

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

def boundary (z : ℤ) : ℚ := z * (2^1075 : ℚ)⁻¹

def Probe (x : Fin n → ℚ) (p q u : ℚ) (e : Fin n → PowerBall) :=
  ∀ i, (e i).Valid (|x i - q| / u) (p - 1)

instance : Decidable (Probe x p q u lo) := by unfold Probe; infer_instance

def boundsAt (x : Fin n → ℚ) (q : ℚ) (e : Fin n → PowerBall) : Box :=
  ⟨∑ i, if x i < q then (e i).value.lo else -(e i).value.hi,
   ∑ i, if x i < q then (e i).value.hi else -(e i).value.lo⟩

/-- A narrower bracket retains location precision for a subsequent scale check. -/
def Bracket (x : Fin n → ℚ) (p : ℚ) (w : ℕ) (u : ℚ) (b : Box)
    (lo hi : Fin n → PowerBall) :=
  0 < n ∧ 1 < p ∧ 0 < u ∧ finite w ∧
  boundary (left w) ≤ b.lo ∧ b.hi ≤ boundary (right w) ∧
  Probe x p b.lo u lo ∧ Probe x p b.hi u hi ∧
  (boundsAt x b.lo lo).hi < 0 ∧ 0 < (boundsAt x b.hi hi).lo

instance {b : Box} : Decidable (Bracket x p w u b lo hi) := by
  unfold Bracket finite
  infer_instance

def Accept (x : Fin n → ℚ) (p s : ℚ) (w : ℕ) (u : ℚ) (lo hi : Fin n → PowerBall) :=
  0 < n ∧ 1 < p ∧ 0 < s ∧ 0 < u ∧ finite w ∧
  Probe x p (boundary (left w)) u lo ∧ Probe x p (boundary (right w)) u hi ∧
  (boundsAt x (boundary (left w)) lo).hi < 0 ∧ 0 < (boundsAt x (boundary (right w)) hi).lo

instance : Decidable (Accept x p s w u lo hi) := by unfold Accept finite; infer_instance

private noncomputable def term (x p q : ℝ) :=
  if x < q then |x-q| ^ (p-1) else -|x-q| ^ (p-1)

private theorem term_deriv {x p q : ℝ} (h : x ≠ q) :
    HasDerivAt (fun t ↦ |x-t| ^ p) (p * term x p q) q := by
  rcases h.lt_or_gt with lt|gt
  · have he := ((hasDerivAt_id' q).sub_const x).rpow_const (p := p)
      (Or.inl (sub_ne_zero.mpr lt.ne'))
    rw [one_mul] at he
    rw [term,ite_eq_left lt,abs_sub_comm,abs_of_pos (sub_pos.mpr lt)]
    apply he.congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds lt] with t ht
    simp only [abs_sub_comm x t,abs_of_pos (sub_pos.mpr ht)]
  · have he := ((hasDerivAt_id' q).const_sub x).rpow_const (p := p)
      (Or.inl (sub_ne_zero.mpr gt.ne'))
    rw [term,ite_eq_right gt.not_gt,abs_of_pos (sub_pos.mpr gt),mul_neg,← neg_mul,← neg_one_mul p]
    apply he.congr_of_eventuallyEq
    filter_upwards [gt_mem_nhds gt] with t ht
    simp only [abs_of_pos (sub_pos.mpr ht)]

private theorem probe_sound (h : Probe x p q u lo) (hu : (0 : ℝ) < u) :
    ∃ d : ℝ, (boundsAt x q lo).Has (d / (u : ℝ) ^ ((p : ℝ)-1)) ∧
    HasDerivAt (residualSum p (data x)) ((p : ℝ) * d) q := by
  refine ⟨∑ i, term (data x i) p q,?_,?_⟩
  · have bound (i) := PowerBall.sound (h i)
    simp only [Box.Has,mem_Icc,Rat.cast_div,Rat.cast_abs,Rat.cast_sub,Rat.cast_one,
      Real.div_rpow (abs_nonneg _) hu.le] at bound
    simp only [boundsAt,Box.Has,mem_Icc,Rat.cast_sum,Finset.sum_div]
    constructor <;> apply Finset.sum_le_sum <;> intro i _ <;> by_cases hx : x i < q
    · simpa [term,data,hx] using (bound i).1
    · simpa [term,data,hx,neg_div] using neg_le_neg (bound i).2
    · simpa [term,data,hx] using (bound i).2
    · simpa [term,data,hx,neg_div] using neg_le_neg (bound i).1
  · rw [Finset.mul_sum]
    exact HasDerivAt.fun_sum (A := fun i t ↦ |data x i-t| ^ (p : ℝ)) fun i _ ↦
      term_deriv (by
        have pos : 0 < |x i - q| / u := (h i).1.1
        have ne : x i ≠ q := by intro eq; simp [eq] at pos
        unfold data
        exact_mod_cast ne)

theorem Bracket.correct {b : Box} (ok : Bracket x p w u b lo hi) :
    ∃ t : ℝ, IsMinOn (residualSum p (data x)) univ t ∧
      (∀ v, IsMinOn (residualSum p (data x)) univ v → v = t) ∧ b.Has t ∧ rounds t w := by
  obtain ⟨hn,hp,hunit,hw,leftCut,rightCut,hl,hr,neg,pos⟩ := ok
  have hp' : (1 : ℝ) < p := by exact_mod_cast hp
  have hp0 := zero_lt_one.trans hp'
  have pu : (0 : ℝ) < u := Rat.cast_pos.mpr hunit
  have pdv := Real.rpow_pos_of_pos pu ((p : ℝ)-1)
  have unique := heldScale_existsUnique hp' hn (data x) zero_lt_one
  simp_rw [heldScale _ _ hp0 zero_lt_one] at unique
  obtain ⟨t,best,hu⟩ := unique
  have cv := (strictConvex_residualSum hp' hn (data x)).convexOn
  have eq (z : ℤ) : (boundary z : ℝ) = (z : ℝ) * unit := by simp [boundary,unit]
  have lowerBound : (b.lo : ℝ) < t := by
    obtain ⟨d,hd,der⟩ := probe_sound hl pu
    have dn : d < 0 := by
      simpa using (div_lt_iff₀ pdv).mp (hd.2.trans_lt (Rat.cast_lt_zero.mpr neg))
    have nd := mul_neg_of_pos_of_neg hp0 dn
    by_contra! le
    rcases le.eq_or_lt with he|lt
    · rw [he] at best
      exact nd.ne ((best.isLocalMin Filter.univ_mem).hasDerivAt_eq_zero der)
    have sl := cv.slope_le_deriv (mem_univ _) (mem_univ _) lt der.differentiableAt
    rw [slope_def_field,der.deriv] at sl
    exact nd.not_ge (le_trans (div_nonneg (sub_nonneg.mpr (best (mem_univ _)))
      (sub_nonneg.mpr lt.le)) sl)
  have upperBound : t < (b.hi : ℝ) := by
    obtain ⟨d,hd,der⟩ := probe_sound hr pu
    have pd := mul_pos hp0 ((div_pos_iff_of_pos_right pdv).mp
      ((Rat.cast_pos.mpr pos).trans_le hd.1))
    by_contra! le
    rcases le.eq_or_lt with he|lt
    · rw [← he] at best
      exact pd.ne' ((best.isLocalMin Filter.univ_mem).hasDerivAt_eq_zero der)
    have sl := cv.deriv_le_slope (mem_univ _) (mem_univ _) lt der.differentiableAt
    rw [slope_def_field,der.deriv] at sl
    exact pd.not_ge (sl.trans (div_nonpos_of_nonpos_of_nonneg
      (sub_nonpos.mpr (best (mem_univ _))) (sub_nonneg.mpr lt.le)))
  refine ⟨t,best,hu,⟨lowerBound.le,upperBound.le⟩,signed_cell hw ⟨Or.inl ?_,Or.inl ?_⟩⟩
  · rw [← eq]
    exact lt_of_le_of_lt (Rat.cast_le.mpr leftCut) lowerBound
  · rw [← eq]
    exact upperBound.trans_le (Rat.cast_le.mpr rightCut)

theorem Accept.correct (ok : Accept x p s w u lo hi) :
    ∃ t : ℝ, IsMaxOn (fun m ↦ logLik p (data x) (m,s)) univ t ∧
      (∀ v, IsMaxOn (fun m ↦ logLik p (data x) (m,s)) univ v → v = t) ∧ rounds t w := by
  obtain ⟨hn,hp,hs,hunit,hw,hl,hr,neg,pos⟩ := ok
  have hp' : (1 : ℝ) < p := by exact_mod_cast hp
  have hs' : (0 : ℝ) < s := Rat.cast_pos.mpr hs
  simp_rw [heldScale _ _ (zero_lt_one.trans hp') hs']
  obtain ⟨t,best,hu,_,round⟩ := Bracket.correct
    (x := x) (p := p) (w := w) (u := u) (lo := lo) (hi := hi)
    (b := ⟨boundary (left w),boundary (right w)⟩)
    ⟨hn,hp,hunit,hw,le_rfl,le_rfl,hl,hr,neg,pos⟩
  exact ⟨t,best,hu,round⟩

end UnivariateML.GEDLocationCheck

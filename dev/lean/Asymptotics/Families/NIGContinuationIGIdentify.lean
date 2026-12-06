module

public import Asymptotics.Families.NIGContinuationIGLaw
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real
open UnivariateML.NIGFaces
namespace Asymptotics.NIGContinuationIGIdentify

theorem side_pos_iff {h t y : ℝ} (hh : 0<h) :
    0 < igDensity h t y ↔ 0 < y := by
  unfold igDensity
  split_ifs with hy
  · exact iff_of_true (by positivity) hy
  · simp [hy]

/-- Identifiability of the oriented inverse-Gaussian traces, including
the rate-zero Levy endpoint. -/
theorem identify {h t m s h' t' m' s' : ℝ} (hh : 0<h) (hh' : 0<h')
    (hs : s=1 ∨ s= -1) (hs' : s'=1 ∨ s'= -1)
    (he : ∀ x,igDensity h t (s*(x-m))=igDensity h' t' (s'*(x-m'))) :
    h=h' ∧ t=t' ∧ m=m' ∧ s=s' := by
  have hp (x : ℝ) : (0<s*(x-m)) ↔ (0<s'*(x-m')) := by
    exact (side_pos_iff (h:=h) (t:=t) hh).symm.trans ((by rw [he x] : (0 < igDensity h t (s*(x-m))) ↔ (0 < igDensity h' t' (s'*(x-m')))).trans (side_pos_iff hh'))
  have he_s : s=s' := by
    rcases hs with rfl|rfl <;> rcases hs' with rfl|rfl
    · rfl
    · have H := (hp (max m m'+1)).mp (by
        simp; linarith [le_max_left m m'])
      simp at H
      linarith [le_max_right m m']
    · have H := (hp (max m m'+1)).mpr (by
        simp; linarith [le_max_right m m'])
      simp at H
      linarith [le_max_left m m']
    · rfl
  subst s'
  have he_m : m=m' := by
    have H := hp ((m+m')/2)
    rcases hs with rfl|rfl <;> simp at H <;> by_contra! hn
    all_goals rcases lt_or_gt_of_ne hn with hlt|hgt
    all_goals first
      | have h := H.mp (by linarith); linarith
      | have h := H.mpr (by linarith); linarith
  subst m'
  have he_y (y : ℝ) : igDensity h t y=igDensity h' t' y := by
    have H := he (m+s*y)
    have hs2 : s^2=1 := by rcases hs with rfl|rfl <;> norm_num
    rw [show s*(m+s*y-m)=y by linear_combination y*hs2] at H
    exact H
  let C := log (h/(2*π))/2-log (h'/(2*π))/2+sqrt (2*h*t)-sqrt (2*h'*t')
  have HC (y : ℝ) (hy : 0<y) : C-(h-h')/(2*y)-(t-t')*y=0 := by
    have H := congrArg log (he_y y)
    unfold igDensity at H
    rw [ite_eq_left hy,ite_eq_left hy,
      log_mul (by positivity) (exp_pos _).ne',log_mul (by positivity) (exp_pos _).ne',
      log_exp,log_exp,log_sqrt (by positivity),log_sqrt (by positivity)] at H
    rw [show h/(2*π*y^3)=(h/(2*π))/y^3 by ring,
      show h'/(2*π*y^3)=(h'/(2*π))/y^3 by ring,
      log_div (by positivity) (by positivity),log_div (by positivity) (by positivity)] at H
    simp only [log_div (show h ≠ 0 by positivity) (show 2*π ≠ 0 by positivity),
      log_div (show h' ≠ 0 by positivity) (show 2*π ≠ 0 by positivity),
      log_div (show h'/(2*π) ≠ 0 by positivity) (show y^3 ≠ 0 by positivity)] at H ⊢
    dsimp [C]
    rw [log_div (by positivity : h ≠ 0) (by positivity : 2*π ≠ 0),
      log_div (by positivity : h' ≠ 0) (by positivity : 2*π ≠ 0)]
    simp only [sub_div, sub_mul]
    linarith
  have h1 := HC 1 (by norm_num)
  have h2 := HC 2 (by norm_num)
  have h3 := HC 3 (by norm_num)
  norm_num at h1 h2 h3
  exact ⟨by linarith,by linarith,rfl,rfl⟩

#print axioms identify
end Asymptotics.NIGContinuationIGIdentify
end

module

public import Asymptotics.Families.FKMLContactShiftFit
import Asymptotics.Families.FKMLContactGapTrialSupport
import all Asymptotics.Families.FKMLContactLocOppositeRegularScore
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact FKML log gain from translating the contact

Cauchy's mean value theorem applied in the reflected probability
coordinate gives the log density increment as the translation times
a score at an intermediate probability. This works at the fitted
sample minimum because the density includes the endpoint.

## Deviations
Canonical left contact. The opposite shape is held below one.
Only translations from zero through the observation are compared.
-/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {p x m t : ℝ}

private def logHeight (t x : ℝ) := -log (1+x^(t-1))

private theorem height_deriv (t : ℝ) (hx : 0 < x) :
    HasDerivAt (logHeight t) ((1 + x^(t-1)) * locationScore 1 t (1-x)) x := by
  have hp : 0 < 1+x^(t-1) := by positivity
  have h := ((((hasDerivAt_id' x).rpow_const (p:=t-1) (.inl hx.ne')).const_add 1).log hp.ne').neg
  convert h using 1
  all_goals try rfl
  simp only [locationScore,contribution,sub_sub_cancel,sub_self,rpow_zero,zero_mul,
    zero_div,sub_zero,one_mul,show t-1-1 = t-2 by ring,add_comm (x^(t-1)) 1]
  field_simp
  ring

private theorem height_gap (ht : t ∈ Ico (-1 : ℝ) 1) (hp : p ∈ Ico (0 : ℝ) 1) :
    log (density (gap 1 t p) (trueParam 1 t)) = logHeight t (1-p) := by
  have hq := (truth_mem ⟨ht.1,ht.2.le⟩ locOpposite).1
  rcases hp.1.eq_or_lt with he | hl
  · rw [← he,contact_gap_zero,contact_eq hq (Or.inl ⟨rfl,by simp [trueParam]⟩)]
    norm_num [trueParam,logHeight,← log_inv]
  rw [← true_gap one_pos,density_on hq ⟨hl,hp.2⟩]
  simp [FKMLGlobal.weight,trueParam,logHeight]

theorem location_increment (ht : t ∈ Ico (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hm : 0 ≤ m) (hm' : m ≤ gap 1 t p) :
    ∃ u ∈ Ico (0 : ℝ) 1, u ≤ p ∧ p - u ≤ m ∧
      log (density (gap 1 t p) (shifted t m)) - log (density (gap 1 t p) (trueParam 1 t)) =
        m * locationScore 1 t u := by
  obtain ⟨v,hv,he,hvp,hd⟩ := shifted_prob_exists t hp hm hm'
  rw [Regular.translate_density ht,← he,height_gap ht hv,height_gap ht ⟨hp.1.le,hp.2⟩]
  rcases hvp.eq_or_lt with h|h
  · subst v
    have hzero : m = 0 := by linarith
    exact ⟨p,hv,le_rfl,hd,by rw [hzero,sub_self,zero_mul]⟩
  have hx := sub_pos.mpr hp.2
  obtain ⟨z,hz,hz'⟩ := exists_ratio_hasDerivAt_eq_ratio_slope
    (logHeight t) (fun y ↦ (1+y^(t-1)) * locationScore 1 t (1-y)) (sub_lt_sub_left h 1)
    (fun _ hy ↦ (height_deriv t (hx.trans_le hy.1)).continuousAt.continuousWithinAt)
    (fun _ hy ↦ height_deriv t (hx.trans hy.1))
    (coord t) (fun y ↦ -(1+y^(t-1)))
    (fun _ hy ↦ (coord_deriv t (hx.trans_le hy.1)).continuousAt.continuousWithinAt)
    (fun _ hy ↦ coord_deriv t (hx.trans hy.1))
  rw [coord_eq,coord_eq,he] at hz'
  have hz₀ := hx.trans hz.1
  refine ⟨1-z,⟨by linarith [hv.1,hz.2],by linarith⟩,by linarith [hz.1],by linarith [hz.2],?_⟩
  apply mul_right_cancel₀ (show 1+z^(t-1) ≠ 0 by positivity)
  linarith only [hz']

end Asymptotics.FKMLContact

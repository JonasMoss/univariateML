module

public import Asymptotics.Families.FKMLContactLocationSlope
public import Asymptotics.Families.FKMLContactGapScaleShiftFit
import all Asymptotics.Families.FKMLContactLocationSlope
import all Asymptotics.Families.FKMLContactLocOppositeRegularScore
import all Asymptotics.Families.FKMLContactGapScaleShiftFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact log-scale increments on an FKML contact

Use the log of the absolute distance from the center as the
coordinate in Cauchy's mean value theorem. This gives a scale score
at an intermediate probability even when the fitted probability is
zero. At the center only the normalizing factor changes.

## Deviations
Canonical contact at the left. The opposite shape stays fixed below
one. Both densities must be positive at the observation.
-/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {t a b x p v m : ℝ}

private theorem radial_coord (t x : ℝ) :
    quantile 1 t (1-x) = coord t x - 1 := by
  simp only [coord,quantile,sub_sub_cancel,show tail 1 = fun x : ℝ ↦ 1-x by ext; simp [tail]]
  ring

private theorem radial_deriv (hx : 0 < x) (hn : coord t x ≠ 1) :
    HasDerivAt (fun y ↦ log (coord t y - 1)) (-(1+x^(t-1))/(coord t x-1)) x :=
  ((coord_deriv t hx).sub_const 1).log (sub_ne_zero.mpr hn)

private theorem coord_anti (t : ℝ) : StrictAntiOn (coord t) (Ioi 0) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioi _)
    (fun x hx ↦ (coord_deriv t hx).continuousAt.continuousWithinAt)
  intro x hx
  have h : 0 < x := interior_subset hx
  rw [(coord_deriv t h).deriv]
  exact neg_neg_of_pos (by positivity)

private theorem radial_slope (ha : 0 < a) (hab : a < b)
    (hs : coord t a < 1 ∨ 1 < coord t b) :
    ∃ z ∈ Ioo a b, logHeight t b - logHeight t a =
      (log (coord t a - 1) - log (coord t b - 1)) * (scaleScore 1 t (1-z) + 1) := by
  have hb := ha.trans hab
  have hn (x : ℝ) (hx : x ∈ Icc a b) : coord t x ≠ 1 := by
    have hp := ha.trans_le hx.1
    rcases hs with h|h
    · exact ((coord_anti t).antitoneOn ha hp hx.1 |>.trans_lt h).ne
    exact (h.trans_le ((coord_anti t).antitoneOn hp hb hx.2)).ne'
  obtain ⟨z,hz,he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope
    (logHeight t) (fun y ↦ (1+y^(t-1)) * locationScore 1 t (1-y)) hab
    (fun _ hy ↦ (height_deriv t (ha.trans_le hy.1)).continuousAt.continuousWithinAt)
    (fun _ hy ↦ height_deriv t (ha.trans hy.1))
    (fun y ↦ log (coord t y - 1)) (fun y ↦ -(1+y^(t-1))/(coord t y-1))
    (fun _ hy ↦ (radial_deriv (ha.trans_le hy.1) (hn _ hy)).continuousAt.continuousWithinAt)
    (fun _ hy ↦ radial_deriv (ha.trans hy.1) (hn _ (Ioo_subset_Icc_self hy)))
  refine ⟨z,hz,?_⟩
  have hz₀ := ha.trans hz.1
  have hz₁ := sub_ne_zero.mpr (hn z (Ioo_subset_Icc_self hz))
  rw [scaleScore,sub_add_cancel,radial_coord]
  apply mul_right_cancel₀ (show 1+z^(t-1) ≠ 0 by positivity)
  rw [← mul_div_assoc,eq_div_iff hz₁] at he
  linarith only [he]

private theorem height_scale (hp : p ∈ Ioo (0 : ℝ) 1) (hv : v ∈ Ico (0 : ℝ) 1)
    (hm : 0 < 1 - m) (he : gap 1 t v = (gap 1 t p - m) / (1 - m)) :
    ∃ u ∈ Ioo (0 : ℝ) 1, u ∈ uIcc p v ∧
      logHeight t (1-v) - logHeight t (1-p) - log (1-m) =
        log (1-m) * scaleScore 1 t u := by
  have hq : coord t (1-v) - 1 = (coord t (1-p) - 1)/(1-m) := by
    rw [coord_eq,coord_eq,he]
    field_simp
    ring
  have h₁ := sub_pos.mpr hp.2
  have h₂ := sub_pos.mpr hv.2
  rcases lt_trichotomy p v with h|h|h
  · have hab := sub_lt_sub_left h 1
    have hgt := coord_anti t h₂ h₁ hab
    have hlt : coord t (1-v) < 1 ∨ 1 < coord t (1-p) := by
      by_contra! hh
      have hh' := div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hh.2) hm.le
      have hh'' := (sub_nonneg.mpr hh.1).trans_eq hq
      have hz := (div_eq_zero_iff.mp (hh''.antisymm hh').symm).resolve_right hm.ne'
      linarith
    obtain ⟨z,hz,hs⟩ := radial_slope h₂ hab hlt
    have hne : coord t (1-p) - 1 ≠ 0 := by
      intro hx
      rw [hx,zero_div] at hq
      linarith
    rw [hq,log_div hne hm.ne'] at hs
    rw [uIcc_of_le h.le]
    exact ⟨1-z,⟨by linarith [hz.2,hp.1],by linarith [hz.1]⟩,
      ⟨by linarith [hz.2],by linarith [hz.1]⟩,by linarith only [hs]⟩
  · subst v
    refine ⟨p,hp,by simp,?_⟩
    have hz : m * (coord t (1-p)-1) = 0 := by
      rw [eq_div_iff hm.ne'] at hq
      linarith
    rcases mul_eq_zero.mp hz with hm'|hc
    · simp [hm']
    have hc' := radial_coord t (1-p)
    rw [sub_sub_cancel,hc] at hc'
    simp [scaleScore,hc']
  have hab := sub_lt_sub_left h 1
  have hgt := coord_anti t h₁ h₂ hab
  have hlt : coord t (1-p) < 1 ∨ 1 < coord t (1-v) := by
    by_contra! hh
    have hh' := div_nonneg (sub_nonneg.mpr hh.1) hm.le
    have hh'' := hq.ge.trans (sub_nonpos.mpr hh.2)
    have hz := (div_eq_zero_iff.mp (hh'.antisymm hh'').symm).resolve_right hm.ne'
    linarith
  obtain ⟨z,hz,hs⟩ := radial_slope h₁ hab hlt
  have hne : coord t (1-p) - 1 ≠ 0 := by
    intro hx
    rw [hx,zero_div] at hq
    linarith
  rw [hq,log_div hne hm.ne'] at hs
  rw [uIcc_of_ge h.le]
  exact ⟨1-z,⟨by linarith [hz.2,hv.1],by linarith [hz.1]⟩,
    ⟨by linarith [hz.2],by linarith [hz.1]⟩,by linarith only [hs]⟩

private theorem contact_mono (t : ℝ) {u v : ℝ} (h : u ≤ v) (hv : v < 1) :
    gap 1 t u ≤ gap 1 t v := by
  rw [← coord_eq,← coord_eq]
  exact (coord_anti t).antitoneOn (sub_pos.mpr hv)
    (sub_pos.mpr (h.trans_lt hv)) (sub_le_sub_left h 1)

private theorem intermediate_scale {u : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) (hv : v ∈ Ico (0 : ℝ) 1)
    (hu : u ∈ uIcc p v) (hm : 0 < 1 - m) (hm' : 0 ≤ m)
    (he : physical ((1, 1 - m), 1, t) v = gap 1 t p) :
    ∃ σ ∈ Icc (1-m) 1, physical ((1,σ),1,t) u = gap 1 t p := by
  let f := fun σ : ℝ ↦ physical ((1,σ),1,t) u
  have hc : Continuous f := by simp only [f, physical]; fun_prop
  have h₁ : f 1 = gap 1 t u := true_gap one_pos t u
  have hs : 1-m ≤ 1 := sub_le_self _ hm'
  have hmono (x y : ℝ) (h : x ≤ y) (hy : y < 1) :
      physical ((1, 1 - m), 1, t) x ≤ physical ((1, 1 - m), 1, t) y := by
    have hh := contact_mono t h hy
    rw [← true_gap one_pos,← true_gap one_pos] at hh
    simp only [physical,trueParam,one_mul,add_le_add_iff_left] at hh ⊢
    exact mul_le_mul_of_nonneg_left hh hm.le
  rcases le_total p v with h|h
  · rw [uIcc_of_le h] at hu
    exact intermediate_value_Icc hs hc.continuousOn (show gap 1 t p ∈ Icc (f (1-m)) (f 1) from
      ⟨(hmono u v hu.2 hv.2).trans_eq he,
        (contact_mono t hu.1 (hu.2.trans_lt hv.2)).trans_eq h₁.symm⟩)
  rw [uIcc_of_ge h] at hu
  exact intermediate_value_Icc' hs hc.continuousOn (show gap 1 t p ∈ Icc (f 1) (f (1-m)) from
    ⟨h₁.trans_le (contact_mono t hu.2 hp.2),he.symm.trans_le (hmono v u hu.1 (hu.2.trans_lt hp.2))⟩)

theorem scale_increment (ht : t ∈ Ico (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hm : 0 < 1 - m) (hm' : 0 ≤ m)
    (hf : 0 < density (gap 1 t p) ((1, 1 - m), 1, t))
    (hs : ∀ v ∈ Ioo (0 : ℝ) 1, physical ((1, 1 - m), 1, t) v = gap 1 t p →
      1 / 2 * (1 - p) ≤ 1 - v) :
    ∃ u ∈ Ioo (0 : ℝ) 1, 1 / 2 * (1 - p) ≤ 1 - u ∧
      (∃ σ ∈ Icc (1 - m) 1, physical ((1,σ),1,t) u = gap 1 t p) ∧
      log (density (gap 1 t p) ((1, 1 - m), 1, t)) - log (density (gap 1 t p) (trueParam 1 t)) =
        log (1-m) * scaleScore 1 t u := by
  have hv : ∃ v ∈ Ico (0 : ℝ) 1, physical ((1, 1 - m), 1, t) v = gap 1 t p := by
    by_cases h : ∃ v ∈ Ioo (0 : ℝ) 1, physical ((1, 1 - m), 1, t) v = gap 1 t p
    · obtain ⟨v,hv,he⟩ := h
      exact ⟨v,⟨hv.1.le,hv.2⟩,he⟩
    rw [density,dite_eq_right h] at hf
    split at hf
    · next hc =>
        have hg : gap 1 t p = 1-(1-m) := hc.resolve_right (fun h ↦ ht.2.ne h.1) |>.2
        exact ⟨0,⟨le_rfl,zero_lt_one⟩,by rw [hg]; simp [physical,tail]⟩
    exact (lt_irrefl _ hf).elim
  obtain ⟨v,hv,he⟩ := hv
  have he' : gap 1 t v = (gap 1 t p - m)/(1-m) := by
    rw [eq_div_iff hm.ne',← he,← true_gap one_pos]
    simp only [physical,trueParam]
    ring
  obtain ⟨u,hu,hbetween,hslope⟩ := height_scale hp hv hm he'
  have hb : 1/2*(1-p) ≤ 1-v := by
    rcases hv.1.eq_or_lt with h|h
    · linarith [hp.1]
    exact hs v ⟨h,hv.2⟩ he
  refine ⟨u,hu,?_,intermediate_scale hp hv hbetween hm hm' he,?_⟩
  · rcases le_total p v with h|h
    · rw [uIcc_of_le h] at hbetween
      linarith [hbetween.2]
    rw [uIcc_of_ge h] at hbetween
    linarith [hp.2,hbetween.2]
  rw [Regular.contracted_density ht hm,← he'] at hf ⊢
  have hpos := (div_pos_iff_of_pos_right hm).mp hf
  rw [log_div hpos.ne' hm.ne',height_gap ht hv,height_gap ht ⟨hp.1.le,hp.2⟩]
  linarith only [hslope]

end Asymptotics.FKMLContact

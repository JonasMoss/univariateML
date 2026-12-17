module

public import Asymptotics.Families.NIGIGExpansionCrossing
public import Asymptotics.Families.NIGLevyProfile
import Mathlib.Tactic

set_option linter.style.header false

/-! # Removing a positive reference rate from the NIG expansion

Fix the auxiliary tempering rate at one. Subtracting its exact contrast
reduces the zero-rate Taylor remainder to the positive-rate remainder
and a smooth scalar square-root remainder. At a threshold crossing the
totalized logarithm on the IG face requires a separate one-sided bound.

## Deviations

Only the zero-rate base is expanded. The translation is oriented to
the right, and the true threshold is zero.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGIGExpansion NIGContinuationJet
open NIGContinuationIGInformation NIGContinuationIGQuadratic NIGLevyProfile

private noncomputable def exponent (h : ℝ) (z : ℝ × ℝ) (s : ℝ) :=
  sqrt ((h+z.1*s)*(2-z.2*s))

private noncomputable def tiltPoly (h a d s : ℝ) :=
  sqrt (2*h) + (2*a-h*d)/(2*sqrt (2*h))*s +
    (-2*a*d/(2*sqrt (2*h)) - (2*a-h*d)^2/(4*sqrt (2*h)^3))/2*s^2

private theorem exponent_cubic {h R : ℝ} (hh : 0 < h) :
    ∃ ε > 0, ∃ C > 0, ∀ a d s : ℝ, |a| ≤ R → d ∈ Icc 0 R → s ∈ Icc 0 ε →
      |exponent h (a,d) s - tiltPoly h a d s| ≤ C*s^3 := by
  have hc (z : ℝ × ℝ) : ContDiffAt ℝ 3 (Function.uncurry (exponent h)) (z,0) := by
    unfold Function.uncurry exponent
    fun_prop (disch := simp [hh.ne'])
  obtain ⟨ε,hε,C,hC,hu⟩ := compact_cubic
    ((isCompact_Icc (a := -R) (b := R)).prod (isCompact_Icc (a := (0:ℝ)) (b := R)))
    (F := exponent h) (fun z _ ↦ hc z)
  refine ⟨ε,hε,C,hC,?_⟩
  intro a d s ha hd hs
  have jH : Jet (fun u ↦ h+a*u) h a 0 := by
    convert add (const h) (mul (const a) identity) using 1 <;> norm_num
  have jD : Jet (fun u ↦ 2-d*u) 2 (-d) 0 := by
    convert sub (const 2) (mul (const d) identity) using 1 <;> norm_num
  have hj : Jet (fun u ↦ (h+a*u)*(2-d*u)) (2*h) (2*a-h*d) (-2*a*d) := by
    convert mul jH jD using 1 <;> ring
  have H := hu (a,d) ⟨abs_le.mp ha,hd⟩ s hs _ _ _ (NIGContinuationJet.sqrt hj (by positivity))
  simpa only [tiltPoly,sub_add_eq_sub_sub] using H

private theorem poly_eq {h x : ℝ} (hh : 0 < h) (hx : 0 < x) (a c d s : ℝ) :
    approxLog h 1 a 0 c d s x - approxLog h 0 a 0 c d s x =
      tiltPoly h a d s - (x-c*s) := by
  have he := NIGBoundaryProfiles.levy_log_ratio hh hx zero_le_one
  unfold approxLog linear second shapeScore rateScore locationScore noiseScore tiltPoly
  simp only [mul_zero,zero_mul,add_zero,sub_zero,mul_one,one_mul,one_pow,
    sqrt_zero,div_zero,zero_pow (by decide : 3 ≠ 0)] at *
  linear_combination he

private theorem log_eq {H r y : ℝ} (hH : 0 < H) (hr : r ∈ Icc 0 1) (hy : r = 0 → 0 < y) :
    logOne H r 1 y - logOne H r 0 y = sqrt (H*(2-r))-y := by
  simpa only [contrast,eta,mul_one,one_pow] using
    logOne_diff hH hr.1 (show 1 ∈ domain r from ⟨zero_le_one, by simpa using hr.2⟩) hy

private theorem difference {h a c d s x : ℝ} (hh : 0 < h) (hx : 0 < x)
    (hH : 0 < h + a * s) (hr : d * s ∈ Icc 0 1) (hy : d * s = 0 → 0 < x - c * s) :
    logModel (h+a*s) 0 (c*s) (d*s) x - approxLog h 0 a 0 c d s x =
    logModel (h+a*s) 1 (c*s) (d*s) x - approxLog h 1 a 0 c d s x -
      (exponent h (a,d) s - tiltPoly h a d s) := by
  have he : logModel (h+a*s) 1 (c*s) (d*s) x - logModel (h+a*s) 0 (c*s) (d*s) x =
      exponent h (a,d) s - (x-c*s) := log_eq hH hr hy
  linear_combination poly_eq hh hx a c d s - he

private theorem step {h R a c d s : ℝ} (hh : 0 < h) (hR : 0 < R) (ha : |a| ≤ R)
    (hc : |c| ≤ R) (hd : d ∈ Icc 0 R) (hs : s ∈ Icc 0 (min (h / 2) 1 / R)) :
    0 < h+a*s ∧ d*s ∈ Icc 0 1 ∧ h+a*s ≤ h+1 ∧ c*s ≤ 1 := by
  have hle := (le_div_iff₀ hR).mp hs.2
  obtain ⟨h1,h2⟩ := le_min_iff.mp hle
  have h3 := mul_le_mul_of_nonneg_right (abs_le.mp ha).1 hs.1
  have h4 := mul_le_mul_of_nonneg_right (abs_le.mp ha).2 hs.1
  have h5 := mul_le_mul_of_nonneg_right (abs_le.mp hc).2 hs.1
  have h6 := mul_le_mul_of_nonneg_right hd.2 hs.1
  exact ⟨by linarith,⟨mul_nonneg hd.1 hs.1,by linarith⟩,by linarith,by linarith⟩

private theorem crossing {h R a c d s x : ℝ} (hh : 0 < h) (hR : 0 < R)
    (ha : |a| ≤ R) (hc : |c| ≤ R) (hd : d ∈ Icc 0 R)
    (hs : s ∈ Icc 0 (min (h / 2) 1 / R)) (hx : 0 < x) :
    logModel (h+a*s) 0 (c*s) (d*s) x - approxLog h 0 a 0 c d s x ≤
    logModel (h+a*s) 1 (c*s) (d*s) x - approxLog h 1 a 0 c d s x -
      (exponent h (a,d) s - tiltPoly h a d s) +
      (sqrt ((h+1)*2)+1)*R^3 * weight x^7*s^3 := by
  obtain ⟨hH,hr,hb,hy⟩ := step hh hR ha hc hd hs
  have hs0 := hs.1
  have hw : 1 ≤ weight x := le_add_of_nonneg_right (inv_nonneg.mpr hx.le)
  have hw' := zero_lt_one.trans_le hw
  by_cases hi : d*s = 0 → 0 < x-c*s
  · rw [difference hh hx hH hr hi]
    exact le_add_of_nonneg_right (by positivity)
  push Not at hi
  have hcs : 1 ≤ R * weight x * s := by
    have hb' := mul_le_mul_of_nonneg_right (abs_le.mp hc).2 hs0
    have hg : 1 ≤ x⁻¹ * (R*s) := (le_inv_mul_iff₀ hx).mpr (by linarith [hi.2])
    calc
      1 ≤ x⁻¹ * (R*s) := hg
      _ ≤ weight x * (R*s) := by gcongr; exact le_add_of_nonneg_left one_pos.le
      _ = R * weight x * s := by ring
  have hwp : 1 ≤ R^3 * weight x^7 * s^3 := by
    refine (show 1 ≤ (R*weight x*s)^3 from one_le_pow₀ hcs).trans ?_
    simp only [mul_pow]
    gcongr
    decide
  have hsmall : exponent h (a,d) s ≤ sqrt ((h+1)*2) :=
    sqrt_le_sqrt (mul_le_mul hb (sub_le_self _ hr.1) (by linarith [hr.2]) (by positivity))
  have he : logModel (h+a*s) 0 (c*s) (d*s) x = logModel (h+a*s) 1 (c*s) (d*s) x := by
    simp [logModel,hi.1,UnivariateML.NIGFaces.igDensity,not_lt.mpr hi.2]
  linarith only [poly_eq hh hx a c d s, he, hx, hy, hsmall,
    mul_le_mul_of_nonneg_left hwp (by positivity : 0 ≤ sqrt ((h+1)*2)+1)]

theorem uniform_upper {h R : ℝ} (hh : 0 < h) (hR : 0 < R) :
    ∃ ε > 0, ∃ C > 0, ∀ a c d s x : ℝ, |a| ≤ R → |c| ≤ R →
      d ∈ Icc 0 R → s ∈ Icc 0 ε → 0 < x →
      logModel (h+a*s) 0 (c*s) (d*s) x - approxLog h 0 a 0 c d s x ≤
        C * weight x^7 * s^3 := by
  obtain ⟨δ,hδ,B,hB,hb⟩ := NIGIGExpansion.uniform_upper hh one_pos hR
  obtain ⟨ε,hε,C,hC,he⟩ := exponent_cubic (R := R) hh
  refine ⟨min δ (min ε (min (h / 2) 1 / R)),by positivity,
    B+C+(sqrt ((h+1)*2)+1)*R^3,by positivity,?_⟩
  intro a c d s x ha hc hd hs hx
  obtain ⟨hs0,h1,h2,h3⟩ := show 0 ≤ s ∧ s ≤ δ ∧ s ≤ ε ∧ s ≤ min (h/2) 1 / R by
    simpa [le_min_iff] using hs
  have h4 := hb a 0 c d s x ha (by simpa using hR.le) hc hd ⟨hs0,h1⟩ hx
  simp only [zero_mul,add_zero] at h4
  have h5 := (abs_le.mp (he a d s ha hd ⟨hs0,h2⟩)).1
  have hw : 1 ≤ weight x := le_add_of_nonneg_right (inv_nonneg.mpr hx.le)
  apply (crossing hh hR ha hc hd ⟨hs0,h3⟩ hx).trans
  linarith only [h4,h5,mul_le_mul_of_nonneg_left (show 1 ≤ weight x^7 from one_le_pow₀ hw)
    (by positivity : 0 ≤ C*s^3)]

theorem exact_cubic {h R : ℝ} (hh : 0 < h) (hR : 0 < R) :
    ∃ ε > 0, ∃ C > 0, ∀ a c d s x : ℝ, |a| ≤ R → |c| ≤ R → d ∈ Icc 0 R →
      0 ≤ s → 0 < x → 2*R*s ≤ x → weight x ^ 2*s ≤ ε →
      |logModel (h+a*s) 0 (c*s) (d*s) x - approxLog h 0 a 0 c d s x| ≤
        C*weight x^7*s^3 := by
  obtain ⟨δ,hδ,B,hB,hb⟩ := NIGIGExpansion.exact_cubic hh one_pos hR
  obtain ⟨ε,hε,C,hC,he⟩ := exponent_cubic (R := R) hh
  refine ⟨min δ (min ε (min (h / 2) 1 / R)),by positivity,B+C,by positivity,?_⟩
  intro a c d s x ha hc hd hs hx hsafe hs'
  have hw : 1 ≤ weight x := le_add_of_nonneg_right (inv_nonneg.mpr hx.le)
  have hs1 : s ≤ weight x ^ 2*s := le_mul_of_one_le_left hs (one_le_pow₀ hw)
  obtain ⟨h1,h23⟩ := le_min_iff.mp hs'
  obtain ⟨h2,h3⟩ := le_min_iff.mp (hs1.trans h23)
  obtain ⟨hH,hr,_,_⟩ := step hh hR ha hc hd ⟨hs,h3⟩
  have hy : 0 < x-c*s := by
    linarith only [hx,hsafe,mul_le_mul_of_nonneg_right (abs_le.mp hc).2 hs]
  rw [difference hh hx hH hr (fun _ ↦ hy)]
  have h4 := hb a 0 c d s x ha (by simpa using hR.le) hc hd hs hx hH
    (by simp) (by simpa using (show d*s < 2 by linarith [hr.2])) hsafe h1
  simp only [zero_mul,add_zero] at h4
  have h5 := he a d s ha hd ⟨hs,h2⟩
  apply (abs_sub _ _).trans
  linarith only [h4,h5,mul_le_mul_of_nonneg_left (show 1 ≤ weight x^7 from one_le_pow₀ hw)
    (by positivity : 0 ≤ C*s^3)]

end Asymptotics.NIGLevyExpansion

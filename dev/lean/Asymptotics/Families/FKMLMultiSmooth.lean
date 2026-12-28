module

public import Asymptotics.Families.FKMLMultiScoreInverse
import all Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Smooth part of the mixed FKML edge likelihood

## Deviations
Issue #114. The fast gap is positive and the inverse is normalized
by its leading power. The shape and scale can move together.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.FKMLFractionalDensity (logDensity)
namespace Asymptotics.FKMLMixed.MultiEdge

def prob (Z : E → ℝ) (e : E) := e.2.2.1 * e.2.2.2.1 * Z e
def power (Z : E → ℝ) (e : E) := e.2.2.2.1 * Z e ^ (1 - e.1)
def den (Z : E → ℝ) (e : E) := 1 + power Z e * (1 - prob Z e) ^ (e.2.1 - 1)

def smoothLog (t : ℝ) (Z : E → ℝ) (e : E) :=
  (1 - e.1) * log (Z e) - log (den Z e) - log (e.1 / (t * e.2.2.2.2))

def smoothPole (Z : E → ℝ) (e : E) :=
  e.2.2.2.2 / (e.1 * Z e ^ e.1) *
    ((e.1 - 1) - (e.2.1 - 1) * prob Z e * power Z e * (1 - prob Z e) ^ (e.2.1 - 2)) /
    den Z e ^ 2

variable {Z : E → ℝ} {t r a g H z c : ℝ}

theorem smooth (ht : 0 < t) (hZ : AnalyticAt ℝ Z (base t r)) (hz : Z (base t r) = 1) :
    AnalyticAt ℝ (smoothLog t Z) (base t r) ∧ AnalyticAt ℝ (smoothPole Z) (base t r) := by
  let e := base t r
  have ha : AnalyticAt ℝ (fun x : E ↦ x.1) e := analyticAt_fst
  have hr : AnalyticAt ℝ (fun x : E ↦ x.2.1) e := analyticAt_fst.comp analyticAt_snd
  have hg : AnalyticAt ℝ (fun x : E ↦ x.2.2.1) e :=
    analyticAt_fst.comp (analyticAt_snd.comp analyticAt_snd)
  have hh : AnalyticAt ℝ (fun x : E ↦ x.2.2.2.1) e :=
    analyticAt_fst.comp (analyticAt_snd.comp (analyticAt_snd.comp analyticAt_snd))
  have hc : AnalyticAt ℝ (fun x : E ↦ x.2.2.2.2) e :=
    analyticAt_snd.comp (analyticAt_snd.comp (analyticAt_snd.comp analyticAt_snd))
  have hp : AnalyticAt ℝ (prob Z) e := (hg.mul hh).mul hZ
  have h₁ : 0 < Z e := by rw [show Z e = 1 from hz]; norm_num
  have h₂ : 0 < 1 - prob Z e := by simp [prob, e, base]
  have hw : AnalyticAt ℝ (power Z) e := hh.mul (pow_analytic hZ (analyticAt_const.sub ha) h₁)
  have hd : AnalyticAt ℝ (den Z) e := analyticAt_const.add (hw.mul
    (pow_analytic (analyticAt_const.sub hp) (hr.sub analyticAt_const) h₂))
  have hd₀ : 0 < den Z e := by simp [den, power, e, base]
  have hx : 0 < e.1 / (t * e.2.2.2.2) := by simp [e, base, ht.ne']
  constructor
  · exact (((analyticAt_const.sub ha).mul ((analyticAt_log h₁).comp hZ)).sub
      ((analyticAt_log hd₀).comp hd)).sub ((analyticAt_log hx).comp (x := e) (f := fun x : E ↦ x.1 / (t * x.2.2.2.2))
        (ha.div ((analyticAt_const (v := t)).mul hc) (by simp [e, base, ht.ne'])))
  have hb : AnalyticAt ℝ (fun x : E ↦ x.2.2.2.2 / (x.1 * Z x ^ x.1)) e :=
    hc.div (ha.mul (pow_analytic hZ ha h₁)) (mul_pos ht (rpow_pos_of_pos h₁ _)).ne'
  exact (hb.mul ((ha.sub analyticAt_const).sub ((((hr.sub analyticAt_const).mul hp).mul hw).mul
    (pow_analytic (analyticAt_const.sub hp) (hr.sub analyticAt_const) h₂)))).div
    (hd.pow 2) (sq_pos_of_pos hd₀).ne'

theorem smooth_formula (t : ℝ) (ha : 0 < a) (hg : 0 < g) (hH : H = g ^ (1 / a - 1))
    (hz : 0 < Z (a,r,g,H,c)) (hu : prob Z (a,r,g,H,c) < 1) :
    let e : E := (a,r,g,H,c)
    let p := prob Z e
    logDensity a r p - log (a / (t*c)) =
        (1/a - 1) * log g + smoothLog t Z e ∧
      smoothPole Z e = c * g / a * locationScore a r p := by
  intro e p
  let z := Z e
  have h₀ : 0 < z := hz
  have h₁ : 0 < H := hH.symm ▸ rpow_pos_of_pos hg _
  have hp : p = g ^ (1/a) * z := by
    have heq : g * H = g ^ (1/a) := by
      rw [hH, rpow_sub hg, rpow_one]
      field_simp
    exact congrArg (· * z) heq
  have hx : 0 < p := by rw [hp]; positivity
  have hy : 0 < 1 - p := sub_pos.mpr hu
  have hp₁ : p ^ a = g * z ^ a := by
    rw [hp, mul_rpow (by positivity) h₀.le, ← rpow_mul hg.le, one_div,
      inv_mul_cancel₀ ha.ne', rpow_one]
  have hw : power Z e = p ^ (1-a) := by
    change H * z ^ (1-a) = _
    rw [hp, mul_rpow (by positivity) h₀.le, ← rpow_mul hg.le, hH]
    congr 2
    field_simp
  have hd : den Z e = 1 + p ^ (1-a) * (1-p) ^ (r-1) := by
    rw [den, hw]
  have hd₀ : 0 < den Z e := by rw [hd]; positivity
  constructor
  · have hsum : p ^ (a-1) + (1-p) ^ (r-1) = p ^ (a-1) * den Z e := by
      rw [hd, mul_add, mul_one, ← mul_assoc, ← rpow_add hx, show a-1+(1-a) = 0 by ring,
        rpow_zero, one_mul]
    change logDensity a r p - log (a / (t*c)) =
      (1/a - 1) * log g + ((1-a)*log z - log (den Z e) - log (a/(t*c)))
    rw [logDensity, hsum, log_mul (rpow_pos_of_pos hx _).ne' hd₀.ne', log_rpow hx, hp,
      log_mul (rpow_pos_of_pos hg _).ne' h₀.ne', log_rpow hg]
    field_simp
    ring
  have hn : p ^ a * locationScore a r p =
      ((a-1) - (r-1)*p*power Z e*(1-p)^(r-2)) / den Z e ^ 2 := by
    have h2 : p ^ (a-2) = p ^ a / p ^ 2 := by simpa using rpow_sub_natCast hx.ne' a 2
    rw [hd, hw, locationScore, contribution, contribution, sub_sub_cancel,
      rpow_sub_one hx.ne', rpow_sub hx 1 a, rpow_one, h2]
    field_simp
    ring
  change c / (a * z ^ a) * ((a-1) - (r-1)*p*power Z e*(1-p)^(r-2)) / den Z e ^ 2 = _
  rw [mul_div_assoc, ← hn, hp₁]
  field_simp

end Asymptotics.FKMLMixed.MultiEdge

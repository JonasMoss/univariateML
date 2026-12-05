module

public import Asymptotics.Families.FrechetInformationIdentity
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.GEVRegular

local notation "d" => LocScale.baseDensity Gumbel.loss

/-- The exact right-tail moment threshold for a polynomially weighted
Gumbel exponential tilt is r > -1. The earlier light-edge lemma
only needed r ≥ 0. -/
theorem integrable_weight {r : ℝ} (hr : -1<r) (k : ℕ) :
    Integrable (fun z : ℝ ↦ |z|^k*d z*exp (-(r*z))) := by
  let b := (r+1)/2
  have hb : 0<b := by dsimp [b]; linarith
  let F (z : ℝ) := |z|^k*exp (-b*|z|)
  have hp : IntegrableOn (fun z : ℝ ↦ z^k*exp (-b*z)) (Ioi 0) := by
    simpa only [rpow_natCast,rpow_one,neg_mul] using
      (integrableOn_rpow_mul_exp_neg_mul_rpow (p:=1) (s:=(k:ℝ)) (b:=b)
        (by linarith [Nat.cast_nonneg (α:=ℝ) k]) one_pos hb)
  have hplus : IntegrableOn F (Ioi 0) := hp.congr_fun
    (fun z hz ↦ by simp [F,abs_of_pos (show 0<z from hz)]) measurableSet_Ioi
  have hminus : IntegrableOn F (Iic 0) := by
    have h : IntegrableOn (fun z ↦ F (-z)) (Iic 0) :=
      IntegrableOn.comp_neg_Iic (by
        simp only [neg_zero]
        exact Iff.mpr integrableOn_Ici_iff_integrableOn_Ioi hplus)
    exact h.congr_fun (fun z _ ↦ by simp [F]) measurableSet_Iic
  have hF : Integrable F := by
    rw [← integrableOn_univ,← Iic_union_Ioi (a:=(0:ℝ))]
    exact hminus.union hplus
  let l := r+1+b
  have hl : 0<l := by dsimp [l]; linarith
  let C := l*(|log l|+1)
  have hC : 0≤C := by dsimp [C]; positivity
  have hcont : Continuous (fun z : ℝ ↦ |z|^k*d z*exp (-(r*z))) := by
    unfold LocScale.baseDensity Gumbel.loss
    fun_prop
  refine (hF.const_mul (exp C)).mono' hcont.aestronglyMeasurable (ae_of_all _ fun z ↦ ?_)
  have hd : 0<d z := exp_pos _
  rw [norm_of_nonneg (mul_nonneg (mul_nonneg (pow_nonneg (abs_nonneg _) _) hd.le)
    (exp_pos _).le)]
  have hbound : d z*exp (-(r*z))≤exp (C-b*|z|) := by
    unfold LocScale.baseDensity Gumbel.loss
    rw [← exp_add]
    apply exp_le_exp.mpr
    rcases le_or_gt 0 z with hz|hz
    · rw [abs_of_nonneg hz]
      have h := mul_nonneg (show 0≤r+1-b by dsimp [b]; linarith) hz
      linarith [exp_pos (-z)]
    · rw [abs_of_neg hz]
      have h := mul_le_mul_of_nonneg_left (add_one_le_exp (-z-log l)) hl.le
      have he : l*exp (-z-log l)=exp (-z) := by rw [exp_sub,exp_log hl]; field_simp
      rw [he] at h
      have hh := mul_le_mul_of_nonneg_left (le_abs_self (log l)) hl.le
      dsimp [C,l] at *
      nlinarith
  calc
    _ = |z|^k*(d z*exp (-(r*z))) := by ring
    _ ≤ |z|^k*exp (C-b*|z|) := mul_le_mul_of_nonneg_left hbound (by positivity)
    _ = _ := by dsimp [F]; rw [sub_eq_add_neg,exp_add]; ring

theorem standard_weight_integrable {r : ℝ} (hr : -1<r) (k : ℕ) :
    Integrable (fun z : ℝ ↦ |z|^k*exp (-(r*z))) Frechet.standardLaw := by
  have hm : Measurable (fun z ↦ ENNReal.ofReal (d z)) := by
    unfold LocScale.baseDensity Gumbel.loss
    fun_prop
  rw [Frechet.standardLaw,integrable_withDensity_iff_integrable_smul' hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  refine (integrable_weight hr k).congr (ae_of_all _ fun z ↦ ?_)
  change |z|^k*d z*exp (-(r*z))=(ENNReal.ofReal (d z)).toReal • (|z|^k*exp (-(r*z)))
  rw [ENNReal.toReal_ofReal (show 0≤d z from (exp_pos _).le),smul_eq_mul]
  ring

end Asymptotics.GEVRegular
end

module

public import Asymptotics.Families.SgedFixedShapeMean
public import Asymptotics.Families.CuspCriticalRateTools
import all Asymptotics.Families.CuspCriticalRateTools
public import Asymptotics.Families.CuspCriticalWindow
public import Asymptotics.Families.CuspPowerIncrements
import all Asymptotics.Families.CuspCriticalWindow
import all Asymptotics.Families.CuspPowerIncrements
import all Asymptotics.Families.SgedHalfPath

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.RateupSgedSideModulus
open SgedSubunit
open SgedKernel (Parameter width density law density_pos density_measurable)

noncomputable def leftCoeff (p : Parameter) (left : Bool) := if left then p.2.2.1^(-p.1) else 0
noncomputable def rightCoeff (p : Parameter) (left : Bool) := if left then 0 else p.2.2.2^(-p.1)

theorem halfCriterion_eq_power {p : Parameter} (hp : p∈domain) (left : Bool) (x t : ℝ) :
    halfCriterion p left x t= -Cusp.twoPiecePower p.1 (leftCoeff p left) (rightCoeff p left) (x-t) := by
  unfold halfCriterion
  rw [halfLoss_max (shift_mem hp t)]
  cases left
  · simp [shift,leftCoeff,rightCoeff,Cusp.twoPiecePower,Cusp.positivePower]
    rw [div_rpow (le_max_right _ _) hp.2.2.le,rpow_neg hp.2.2.le]
    ring
  · simp [shift,leftCoeff,rightCoeff,Cusp.twoPiecePower,Cusp.positivePower]
    rw [div_rpow (le_max_right _ _) hp.2.1.le,rpow_neg hp.2.1.le]
    ring

theorem halfCriterion_measurable {p : Parameter} (hp : p∈domain) (left : Bool) (t : ℝ) :
    Measurable (fun x ↦ halfCriterion p left x t) := by
  simp_rw [halfCriterion_eq_power hp]
  exact ((Cusp.twoPiecePower_continuous hp.1 _ _).comp (continuous_id.sub continuous_const)).neg.measurable

theorem subcritical_half_increment {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) (left : Bool) :
    ∃ L≥(0:ℝ), ∀ s t : ℝ,
      (∫ x,(halfCriterion p left x s-halfCriterion p left x t)^2 ∂law p) ≤
        L*|s-t|^(2*p.1+1) := by
  let a := leftCoeff p left
  let b := rightCoeff p left
  let C := (width p*Gamma (1+1/p.1))⁻¹
  let F := Cusp.twoPiecePower p.1 a b
  let L := C*(∫ x,(F (x+1)-F x)^2)
  have hC : 0≤C := (density_pos p p.2.1).le.trans (density_upper hp p.2.1)
  have hL : 0≤L := mul_nonneg hC (integral_nonneg fun _ ↦ sq_nonneg _)
  refine ⟨L,hL,?_⟩
  have haux (s t : ℝ) (hst:s<t) :
      (∫ x,(halfCriterion p left x s-halfCriterion p left x t)^2 ∂law p)≤L*|s-t|^(2*p.1+1) := by
    have hw := Cusp.twoPiecePower_weighted_increment hp.1 hv (h:=t-s)
      (sub_pos.mpr hst) a b t (density_measurable p)
      (fun x ↦ (density_pos p x).le) (density_upper hp)
    have he (x : ℝ) : (halfCriterion p left x s-halfCriterion p left x t)^2 =
        (F (x-t+(t-s))-F (x-t))^2 := by
      rw [halfCriterion_eq_power hp,halfCriterion_eq_power hp,show x-t+(t-s)=x-s by ring]
      dsimp [F,a,b]
      ring
    unfold law
    rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (density_pos p _).le,smul_eq_mul,he]
    rw [abs_of_neg (sub_neg.mpr hst),neg_sub]
    dsimp [L,F,C]
    simpa [mul_assoc,mul_comm,mul_left_comm] using hw.2
  intro s t
  rcases lt_trichotomy s t with h|rfl|h
  · exact haux s t h
  · simp [zero_rpow (by linarith [hp.1] : 2*p.1+1≠0)]
  · simp_rw [show ∀ x, (halfCriterion p left x s-halfCriterion p left x t)^2 =
      (halfCriterion p left x t-halfCriterion p left x s)^2 from fun x ↦ by ring,abs_sub_comm s t]
    exact haux t s h

theorem critical_half_increment {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) (left : Bool) :
    ∃ K≥(0:ℝ), ∀ s t : ℝ, |s-t|≤1 →
      (∫ x,(halfCriterion p left x s-halfCriterion p left x t)^2 ∂law p)≤
        K*Cusp.criticalGauge |s-t| := by
  let a := leftCoeff p left
  let b := rightCoeff p left
  let C := (width p*Gamma (1+1/p.1))⁻¹
  let F := Cusp.criticalKernel a b
  let K := 2*(a^2+b^2)*(2*C+C/4+1/4)
  have hC : 0<C := (density_pos p p.2.1).trans_le (density_upper hp p.2.1)
  have hK : 0≤K := by dsimp [K]; positivity
  refine ⟨K,hK,?_⟩
  have haux (s t : ℝ) (hst:s<t) (hd:t-s≤1) :
      (∫ x,(halfCriterion p left x s-halfCriterion p left x t)^2 ∂law p)≤
        K*Cusp.criticalGauge |s-t| := by
    have hw := Cusp.critical_translated_upper
      (Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero))
      (fun x ↦ (density_pos p x).le) (density_upper hp)
      (sub_pos.mpr hst) hd a b t
    have he (x : ℝ) : (halfCriterion p left x s-halfCriterion p left x t)^2 =
        (F (x-t+(t-s))-F (x-t))^2 := by
      rw [halfCriterion_eq_power hp,halfCriterion_eq_power hp,show x-t+(t-s)=x-s by ring]
      dsimp [F]
      rw [Cusp.criticalKernel_eq_twoPiece,Cusp.criticalKernel_eq_twoPiece,← hv]
      dsimp [a,b]
      ring
    unfold law
    rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (density_pos p _).le,smul_eq_mul,he]
    refine hw.2.trans ?_
    rw [integral_density hp,abs_of_neg (sub_neg.mpr hst),neg_sub]
    have hl : 0≤log (1/(t-s)) := log_nonneg ((one_le_div (sub_pos.mpr hst)).mpr hd)
    have hinner : 2*C*(t-s)^2+C*(t-s)^2/4*log (1/(t-s))+(t-s)^2/4*1 ≤
        (2*C+C/4+1/4)*(t-s)^2*(1+log (1/(t-s))) := by
      nlinarith only [mul_nonneg (sq_nonneg (t-s)) hl,
        mul_nonneg (mul_nonneg hC.le (sq_nonneg (t-s))) hl,
        mul_nonneg hC.le (sq_nonneg (t-s))]
    calc
      _ ≤ 2*(a^2+b^2)*((2*C+C/4+1/4)*(t-s)^2*(1+log (1/(t-s)))) :=
        mul_le_mul_of_nonneg_left hinner (by positivity)
      _ = _ := by
        unfold K Cusp.criticalGauge
        rw [log_div one_ne_zero (sub_ne_zero.mpr hst.ne'),log_one]
        ring
  intro s t hd
  rcases lt_trichotomy s t with h|rfl|h
  · apply haux s t h
    rwa [abs_of_neg (sub_neg.mpr h),neg_sub] at hd
  · simp [Cusp.criticalGauge_zero]
  · simp_rw [show ∀ x, (halfCriterion p left x s-halfCriterion p left x t)^2 =
      (halfCriterion p left x t-halfCriterion p left x s)^2 from fun x ↦ by ring,abs_sub_comm s t]
    apply haux t s h
    rwa [abs_of_pos (sub_pos.mpr h)] at hd

end Asymptotics.RateupSgedSideModulus
end

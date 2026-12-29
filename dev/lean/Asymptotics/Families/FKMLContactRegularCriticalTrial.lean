module

public import Asymptotics.Families.FKMLContactRegularCriticalSlope
public import Asymptotics.Families.FKMLContactLocScaleCriticalTrial
public import Asymptotics.Families.FKMLContactLocScaleBracket
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Critical scale trial expansion at an FKML contact

Issue #142. The opposite reciprocal gap squares sum to n log n to
first order. A bounded shift of the left endpoint in spacing units
leaves the critical score drift unchanged.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Endpoint Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw)

namespace CriticalScale

private theorem rate_ratio :
    Tendsto (fun n : ℕ ↦ criticalRate n/(n:ℝ)) atTop (𝓝 0) := by
  have h := ((isLittleO_log_rpow_atTop (show (0:ℝ)<1 by norm_num)).tendsto_div_nhds_zero.comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))).sqrt
  rw [sqrt_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  simp only [Function.comp_apply,criticalRate,rpow_one]
  have hn' : 0 < (n:ℝ) := by positivity
  rw [show log (n:ℝ)/n = ((n:ℝ)*log n)/(n:ℝ)^2 by field_simp,
    sqrt_div (by positivity),sqrt_sq hn'.le]

private theorem count_ratio :
    Tendsto (fun n : ℕ ↦ (n:ℝ)/(criticalRate n)^2) atTop (𝓝 0) := by
  apply (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop.congr'
  filter_upwards [eventually_gt_atTop 1] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have hlog := log_pos hn'
  simp only [Pi.inv_apply,Function.comp_apply,criticalRate,sq_sqrt (mul_nonneg (Nat.cast_nonneg n) hlog.le)]
  field_simp

def curvature (n : ℕ) (w : Ω) :=
  (∑ j ∈ Finset.range n, ((rightGaps s 1 (1/2)).obs j w)⁻¹^2)/(criticalRate n)^2

theorem curvature_limit :
    Tendsto (fun i ↦ curvature s i.1 i.2) (highProbability P) (𝓝 1) := by
  have ht : (1/2:ℝ) ∈ Ioo (0:ℝ) 1 := by constructor <;> norm_num
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num
  have he := gap_edge ht hr
  have hd := gap_density ht hr
  norm_num at he hd
  exact highProbability_tendsto (Edge.Gaussian.critical_square_lln he hd (rightGaps s 1 (1/2)))

private theorem admissible {t η a δ u v : ℝ} (hη : 0 < η) (ha : 0 < a)
    (hs : 1/2 ≤ 1+t/a) (hδ : 0 ≤ δ) (hδ' : a*δ ≤ η)
    (hu : u ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ico (0:ℝ) 1)
    (he : gap 1 (1/2) v = max 0 ((gap 1 (1/2) u - δ)/(1+t/a)))
    (hw : (2*|t|+η)/η < a*distance u) :
    ∃ b : ℝ, |b| ≤ η*distance u ∧ |a*b - 3/2*t| ≤ η ∧
      distance v * (1+t/a) = distance u + b := by
  let b := distance v*(1+t/a)-distance u
  have hp : 0 < 1+t/a := by linarith
  have h₁ : gap 1 (1/2) u - δ ≤ gap 1 (1/2) v * (1+t/a) :=
    (div_le_iff₀ hp).mp (he.symm ▸ le_max_right _ _)
  have h₂ : gap 1 (1/2) v * (1+t/a) ≤ gap 1 (1/2) u := by
    rw [he,max_mul_of_nonneg _ _ hp.le,zero_mul,div_mul_cancel₀ _ hp.ne']
    exact max_le ((rpow_pos_of_pos hu.1 (1:ℝ)).trans_le (power_le_gap one_pos
      (show (1/2:ℝ) ∈ Icc (-1:ℝ) 1 by constructor <;> norm_num) ⟨hu.1.le,hu.2⟩)).le
      (sub_le_self _ hδ)
  have hc : gap 1 (1/2) u + 2*distance u = 3 := critical_complement ⟨hu.1.le,hu.2⟩
  have hc' : gap 1 (1/2) v + 2*distance v = 3 := critical_complement hv
  have hb : |a*b - 3/2*t| ≤ η := by
    unfold b
    rw [abs_le]
    have heq : a*(1+t/a) = a+t := by field_simp
    have heq' := congrArg (fun x ↦ x*(1+t/a)) hc'
    have hlo := mul_le_mul_of_nonneg_left h₁ ha.le
    have hhi := mul_le_mul_of_nonneg_left h₂ ha.le
    constructor <;> linarith only [hlo,hhi,hδ',hη,heq,
      congrArg (fun x ↦ x*a) heq',congrArg (fun x ↦ x*a) hc]
  refine ⟨b,?_,hb,by unfold b;ring⟩
  rw [div_lt_iff₀ hη] at hw
  apply (mul_le_mul_iff_right₀ ha).mp
  rw [← abs_of_pos ha,← abs_mul,abs_of_pos ha,abs_le]
  constructor <;> linarith [(abs_le.mp hb).1,(abs_le.mp hb).2,le_abs_self t,neg_le_abs t]


private theorem sum_bound {a t ε C : ℝ} {n : ℕ} {x y d : ℕ → ℝ}
    (ha : 0 < a) (h : ∀ j ∈ Finset.range n,
      |a*(x j-y j)+t*(9/4)*(d j)⁻¹^2| ≤ ε*(d j)⁻¹^2+C) :
    |(∑ j ∈ Finset.range n,x j)/a - (∑ j ∈ Finset.range n,y j)/a +
      t*(9/4)*((∑ j ∈ Finset.range n,(d j)⁻¹^2)/a^2)| ≤
      ε*((∑ j ∈ Finset.range n,(d j)⁻¹^2)/a^2)+C*((n:ℝ)/a^2) := by
  have hs := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum h)
  rw [Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum,Finset.sum_sub_distrib,
    Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at hs
  rw [← sub_div,← mul_div_assoc _ _ (a^2),← mul_div_assoc ε _ (a^2),← mul_div_assoc C _ (a^2),← add_div,
    show ∀ z : ℝ, z/a=a*z/a^2 by intro z;field_simp,← add_div,abs_div,abs_of_pos (sq_pos_of_pos ha),
    mul_comm C]
  exact div_le_div_of_nonneg_right hs (sq_nonneg _)

private theorem expansion (t : ℝ) {R : ℝ} (hR : 0 ≤ R) {ε : ℝ} (hε : 0 < ε) :
    ∃ C : ℝ, ∀ᶠ i in highProbability P,
      |(∑ j ∈ Finset.range i.1,criticalTrial t R i.1 (s.obs j i.2))/criticalRate i.1 -
        (∑ j ∈ Finset.range i.1,anchoredScore (1/2) (s.obs j i.2))/criticalRate i.1 +
        t*(9/4)*curvature s i.1 i.2| ≤
        ε*curvature s i.1 i.2+C*((i.1:ℝ)/(criticalRate i.1)^2) := by
  obtain ⟨η,hη,C,_,h⟩ := change_bound t hε
  refine ⟨C,?_⟩
  let K := (2*|t|+η)/η
  have hK : 0 < K := by unfold K;positivity
  have hw := FKMLCritical.window (rightGaps s 1 (1/2))
    (show (1:ℝ) ∈ Icc (-1:ℝ) 1 by constructor <;> norm_num) hK one_pos
  have hδ : Tendsto (fun n : ℕ ↦ criticalRate n*(R/(n:ℝ))) atTop (𝓝 0) := by
    simpa only [div_mul_eq_mul_div,mul_div_assoc,zero_mul] using rate_ratio.mul_const R
  filter_upwards [critical_trial_support s t hR,hw,
    (show ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 from
      highProbability_of_ae (Eventually.of_forall (fun _ ↦ sample_interior s))),
    highProbability_atTop P (criticalRate_atTop.eventually (eventually_gt_atTop 0)),
    highProbability_atTop P ((critical_trial_scale t).eventually (le_mem_nhds
      (show (1/2:ℝ)<1 by norm_num))),
    highProbability_atTop P (hδ.eventually (ge_mem_nhds hη))]
    with i hv hwin hi ha hs hd
  apply sum_bound ha
  intro j hj
  have hj' := Finset.mem_range.mp hj
  obtain ⟨v,hv,he⟩ := hv j hj'
  have hg : (rightGaps s 1 (1/2)).obs j i.2 = distance (s.obs j i.2) := by
    simp only [distance,rightGaps,inside,ite_eq_left (hi j)]
  have hk := (hwin (-K) (by rw [abs_neg,abs_of_pos hK])).1 j hj'
  simp only [hg] at hk
  obtain ⟨b,hb,hz,he'⟩ := admissible hη ha hs (by positivity) hd (hi j) hv he (by
    change K < _
    linarith)
  rw [criticalTrial,← he,loc_scale_cdf ⟨by norm_num,by norm_num⟩ hv,hg]
  exact h _ ha hs _ ⟨(hi j).1.le,(hi j).2⟩ _ hv b hb hz he'

end CriticalScale

open CriticalScale

theorem critical_trial_change (t : ℝ) {R : ℝ} (hR : 0 ≤ R) :
    TendstoInMeasure P (fun n w ↦
      (∑ j ∈ Finset.range n, criticalTrial t R n (s.obs j w))/criticalRate n -
      (∑ j ∈ Finset.range n, anchoredScore (1/2) (s.obs j w))/criticalRate n)
      atTop (fun _ ↦ -t*(9/4)) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have hc := curvature_limit s
  obtain ⟨C,h⟩ := expansion s t hR (show 0 < ε/2 by positivity)
  have hn : Tendsto (fun i : ℕ × Ω ↦ (i.1:ℝ)/(criticalRate i.1)^2)
      (highProbability P) (𝓝 0) := fun _ hh ↦ highProbability_atTop P (count_ratio hh)
  have hl := ((hc.const_mul (ε/2)).add (hn.const_mul C)).add
    (((hc.const_mul (t*(9/4))).sub_const (t*(9/4))).abs)
  rw [mul_one,mul_zero,add_zero,mul_one,sub_self,abs_zero,add_zero] at hl
  have hh : ∀ᶠ i in highProbability P,
      dist ((∑ j ∈ Finset.range i.1, criticalTrial t R i.1 (s.obs j i.2))/criticalRate i.1 -
      (∑ j ∈ Finset.range i.1, anchoredScore (1/2) (s.obs j i.2))/criticalRate i.1)
       (-t*(9/4)) < ε := by
    filter_upwards [h,hl.eventually_lt_const (half_lt_self hε)] with i hi hj
    rw [Real.dist_eq,abs_lt]
    have hk := abs_le.mp hi
    constructor <;> linarith [le_abs_self (t*(9/4)*curvature s i.1 i.2-t*(9/4)),
      neg_le_abs (t*(9/4)*curvature s i.1 i.2-t*(9/4))]
  simpa only [not_lt] using highProbability_iff.mp hh

end Asymptotics.FKMLContact

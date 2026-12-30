module

public import Asymptotics.Families.FKMLContactRegularCriticalTrial
public import Asymptotics.Families.FKMLContactLocScaleCriticalScore
public import Asymptotics.Families.FKMLContactLocScaleCriticalTrial
public import Asymptotics.Families.FKMLContactLocScaleBracket
public import Asymptotics.Families.FKMLContactLocScaleTransfer
public import Asymptotics.Families.FKMLContactBracket
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint FKML coefficients with a critical endpoint opposite a contact

Issue #142. Profile location at the minimum, compare the scale against
two deterministic trials, and recover the location at the critical rate.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Threshold
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

local notation "c" => (1/2:ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart}

private theorem half_range : c ∈ Ico (-1:ℝ) 1 := by constructor <;> norm_num

private theorem critical_sublinear :
    Tendsto (fun n : ℕ ↦ criticalRate n / (n:ℝ)) atTop (𝓝 0) := by
  have h := ((isLittleO_log_rpow_atTop (show (0:ℝ) < 1 by norm_num)).tendsto_div_nhds_zero.comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))).sqrt
  rw [sqrt_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  have hn' : 0 < (n:ℝ) := by positivity
  simp only [Function.comp_apply,criticalRate,rpow_one,sqrt_div (log_nonneg (show 1 ≤ (n:ℝ) by exact_mod_cast Nat.succ_le_of_lt hn)),
    sqrt_mul hn'.le]
  have hs := sqrt_pos.mpr hn'
  field_simp
  rw [sq_sqrt hn'.le]

omit [IsProbabilityMeasure P] in
private theorem trial_form {t R : ℝ} {n : ℕ} {w : Ω}
    (hp : ∀ j < n, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hv : ∀ j < n, ∃ v ∈ Ico (0:ℝ) 1, gap 1 c v =
      max 0 ((gap 1 c (s.obs j w) - R/(n:ℝ))/(1+t/criticalRate n))) :
    ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ico (0:ℝ) 1 ∧ gap 1 c (v j) =
      max 0 (((leftGaps s 1 c).obs j w - R/(n:ℝ))/(1+t/criticalRate n))) ∧
      ∑ j ∈ Finset.range n, criticalTrial t R n (s.obs j w) =
        ∑ j ∈ Finset.range n, anchoredScore c (v j) := by
  choose! v h using hv
  refine ⟨v,fun j hj ↦ ⟨(h j hj).1,?_⟩,?_⟩
  · have he : (leftGaps s 1 c).obs j w = gap 1 c (s.obs j w) := by
      change gap 1 c (inside (s.obs j w)) = _
      rw [inside,ite_eq_left (hp j hj)]
    rw [he,(h j hj).2]
  refine Finset.sum_congr rfl fun j hj ↦ ?_
  have hj' := h j (Finset.mem_range.mp hj)
  rw [criticalTrial,← hj'.2,loc_scale_cdf half_range hj'.1]

def CriticalTrialLimit : Prop :=
  ∀ t : ℝ, ∀ {R : ℝ}, 0 ≤ R → TendstoInMeasure P (fun n w ↦
    (∑ j ∈ Finset.range n, criticalTrial t R n (s.obs j w))/criticalRate n -
    (∑ j ∈ Finset.range n, anchoredScore c (s.obs j w))/criticalRate n)
      atTop (fun _ ↦ -t*(9/4))

theorem critical_scale_bounds (ht : CriticalTrialLimit s) (h : GlobalFit s c locScale Q) :
    ∀ R > (0:ℝ), ∀ t : ℝ, ∀ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      spacing s c i.1 i.2 ≤ R →
      let S := (criticalRate i.1)⁻¹ * ∑ j ∈ Finset.range i.1, anchoredScore c (s.obs j i.2)
      let X := criticalRate i.1*((Q i.1 i.2).1.2-1)
      (t*(9/4) + δ < S → t < X) ∧ (S < t*(9/4) - δ → X < t) := by
  intro R hR t δ hδ
  have he (x : ℝ) (hx : 0 ≤ x) : ∀ᶠ i in highProbability P,
      |(∑ j ∈ Finset.range i.1, criticalTrial t x i.1 (s.obs j i.2))/criticalRate i.1 -
       (criticalRate i.1)⁻¹ * (∑ j ∈ Finset.range i.1, anchoredScore c (s.obs j i.2)) -
       -t*(9/4)| < δ := by
    simpa only [Real.dist_eq,div_eq_inv_mul] using Metric.tendsto_nhds.mp
      (highProbability_tendsto (ht t hx)) δ hδ
  have hf : ∀ᶠ i in highProbability P, 0 < i.1 ∧
      Q i.1 i.2 ∈ holds c locScale ∧
      IsMaxOn (logTotal s c i.1 i.2) (holds c locScale) (Q i.1 i.2) ∧
      ∀ j < i.1, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hu
    exact ⟨by omega,(hw n hn).1,(hw n hn).2,fun j _ ↦ hu j⟩
  filter_upwards [hf,he R hR.le,he 0 le_rfl,critical_trial_support s t hR.le,
    critical_trial_support s t (le_refl 0),
    highProbability_atTop P ((critical_trial_scale t).eventually (lt_mem_nhds one_pos)),
    highProbability_atTop P (criticalRate_atTop.eventually (eventually_gt_atTop 0))]
    with i hi hl hu hsl hsu hσ hs hE
  obtain ⟨hn,hq,hmax,hp⟩ := hi
  have hn' : (0:ℝ) < i.1 := by exact_mod_cast hn
  rw [abs_lt] at hl hu
  constructor
  · intro hS
    have hd := (le_div_iff₀ hn').mpr (by rwa [mul_comm] :
      sampleMin (leftGaps s 1 c) i.1 i.2 * i.1 ≤ R)
    obtain ⟨v,hv,he⟩ := trial_form s hp hsl
    have hv' : 0 < (∑ j ∈ Finset.range i.1, anchoredScore c (v j))/criticalRate i.1 := by
      rw [← he]
      linarith
    have ha := loc_scale_lower s half_range hn hq hmax hσ hd hv
      (by rwa [lt_div_iff₀ hs,zero_mul] at hv')
    rw [mul_comm,← div_lt_iff₀ hs]
    linarith
  · intro hS
    have hd : (0:ℝ)/i.1 ≤ sampleMin (leftGaps s 1 c) i.1 i.2 := by
      rw [zero_div]
      exact loc_scale_min_nonneg s half_range hn
    obtain ⟨v,hv,he⟩ := trial_form s hp hsu
    have hv' : (∑ j ∈ Finset.range i.1, anchoredScore c (v j))/criticalRate i.1 < 0 := by
      rw [← he]
      linarith
    have ha := loc_scale_upper s half_range hn hq hmax hσ hd hv
      (by rwa [div_lt_iff₀ hs,zero_mul] at hv')
    rw [mul_comm,← lt_div_iff₀ hs]
    linarith

theorem critical_loc_scale_of_trial (ht : CriticalTrialLimit s)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s c locScale Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      criticalRate n*((Q n w).1.1-1),criticalRate n*((Q n w).1.2-1))) atTop
      (fun z ↦ (z.1,(2/3)*z.2,(2/3)*z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 1)) := by
  refine loc_scale_transfer s half_range (a:=criticalRate)
    (Z:=fun z : ℝ × ℝ ↦ (z.1,(2/3)*z.2)) hm h critical_sublinear ?_
  have heq : (fun z : ℝ × ℝ ↦ (z.1,(2/3)*z.2)) =
      fun z : ℝ × ℝ ↦ (z.1,((3/2)*z.2)/(9/4)) := by
    funext z; congr 1; ring
  rw [heq]
  refine trial_joint (show 0 < (9/4:ℝ) by norm_num) (critical_anchored_limit s)
    (fun n ↦ aemeasurable_const.mul ((hm n).fst.snd.sub aemeasurable_const)) ?_
  exact critical_scale_bounds s ht h

theorem critical_loc_scale_right_of_trial (ht : CriticalTrialLimit (orientedRight s))
    (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s c locScale Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-((Q n w).1.1+(Q n w).1.2)),
      criticalRate n*((Q n w).1.1-1),criticalRate n*((Q n w).1.2-1))) atTop
      (fun z ↦ (z.1,-((2/3)*z.2),(2/3)*z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 1)) := by
  have hl := critical_loc_scale_of_trial (orientedRight s) ht (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h)
  refine (hl.continuous_comp
    (show Continuous (fun x : ℝ × ℝ × ℝ ↦ (x.1,-x.2.1,x.2.2)) by fun_prop)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply,FKMLTransition.reflected,FKMLTransition.reflectChart,sub_add_eq_sub_sub]
  congr 2
  ring

theorem critical_loc_scale_limit
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s c locScale Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      criticalRate n*((Q n w).1.1-1),criticalRate n*((Q n w).1.2-1))) atTop
      (fun z ↦ (z.1,(2/3)*z.2,(2/3)*z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 1)) :=
  critical_loc_scale_of_trial s (critical_trial_change s) hm h

theorem critical_loc_scale_right_limit
    (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s c locScale Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-((Q n w).1.1+(Q n w).1.2)),
      criticalRate n*((Q n w).1.1-1),criticalRate n*((Q n w).1.2-1))) atTop
      (fun z ↦ (z.1,-((2/3)*z.2),(2/3)*z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 1)) :=
  critical_loc_scale_right_of_trial s (critical_trial_change (orientedRight s)) hm h

end Asymptotics.FKMLContact

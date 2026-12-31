module

public import Asymptotics.Families.FKMLContactBothRate
import all Asymptotics.Families.FKMLContactSpanInput
public import Asymptotics.Families.FKMLContactGapSpanFloor
public import Asymptotics.Families.FKMLContactFreeSpanJoint
public import Asymptotics.Families.FKMLContactLeftSpanDeriv
public import Asymptotics.Families.FKMLContactLeftSpanSum
import all Asymptotics.Families.FKMLContactProfileClose
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Evaluating the contact shape score at the estimated span, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

theorem both_rate (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hslow : f.slow = true)
    (hfree : f.loc = true ∨ f.scale = true) :
    BoundedInProbability P (fun n w ↦ profileRate t n * bothShift t (Q n w)) ∧
    ∀ᶠ i in highProbability P, ∀ j < i.1,
      (i.1:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j i.2)+bothShift t (Q i.1 i.2) := by
  rcases ht.1.eq_or_lt with he|he
  · subst t
    have hh := both_critical_tight s hm h hfast hslow hfree
    exact ⟨by simpa [profileRate] using hh,
      critical_floor s (Y:=fun n w ↦ bothShift (1/2) (Q n w)) hh⟩
  have ht' : t ∈ Ioo (1/2:ℝ) 1 := ⟨he,ht.2⟩
  have hh := both_fractional_close s ht' hm h hfast hslow hfree
  refine ⟨?_,empirical_floor s ht' (Y:=fun n w ↦ bothShift t (Q n w)) hh⟩
  apply tight_comparison (X:=empiricalRoot s t)
    (boundedInProbability_of_limit ((empirical_joint s ht').continuous_comp continuous_snd))
  intro R hR
  refine ⟨R+1,by positivity,?_⟩
  filter_upwards [Metric.tendsto_nhds.mp hh 1 one_pos] with i hi hb
  rw [Real.dist_eq,sub_zero] at hi
  simp only [profileRate,ite_eq_right he.ne',norm_eq_abs] at hb ⊢
  linarith only [hi,hb,abs_sub_abs_le_abs_sub ((i.1:ℝ)^t*bothShift t (Q i.1 i.2))
    (empiricalRoot s t i.1 i.2)]

theorem fixed_root_small (ht : t ∈ Ico (1/2:ℝ) 1) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, √(i.1:ℝ)*|fixedEdge s t i.1 i.2| ≤ ε := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hg := gap_limit s (show t ∈ Icc (-1:ℝ) 1 from ⟨by linarith [ht.1],ht.2.le⟩)
  have hs : Tendsto (fun n : ℕ ↦ √(n:ℝ)/(n:ℝ)) atTop (𝓝 0) := by
    apply (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).inv_tendsto_atTop.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    rw [Pi.inv_apply,Function.comp_apply,inv_eq_one_div,div_eq_div_iff (by positivity) (by positivity),
      one_mul,mul_self_sqrt (by positivity)]
  refine root_bound he (boundedInProbability_of_limit hg)
    (eventually_gt_atTop (0:ℕ) |>.mono fun n hn ↦ Nat.cast_pos.mpr hn) hs ?_
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hn
  rw [mul_comm]
  exact (le_div_iff₀ (by positivity : 0 < (i.1:ℝ))).mp (edge_bound s hn le_rfl)

theorem both_root_small (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hslow : f.slow = true)
    (hfree : f.loc = true ∨ f.scale = true) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, √(i.1:ℝ)*|fixedEdge s t i.1 i.2| ≤ ε ∧
      √(i.1:ℝ)*|bothShift t (Q i.1 i.2)| ≤ ε := by
  refine (fixed_root_small s ht he).and ?_
  refine root_bound (X:=fun n w ↦ bothShift t (Q n w)) he (both_rate s ht hm h hfast hslow hfree).1 (profileRate_pos t) (sqrt_div_profileRate ht) ?_
  filter_upwards [highProbability_atTop P (profileRate_pos t)] with i hi
  rw [norm_eq_abs,abs_mul,abs_of_pos hi]
  linarith

end Asymptotics.FKMLContact

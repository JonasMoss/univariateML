module

public import Asymptotics.Families.FKMLContactSpanInput
public import Asymptotics.Families.FKMLContactLeftSpanCurvature
public import Asymptotics.Families.FKMLContactFreeSpanArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Projection of the free contact shape at the fitted span, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

private theorem third {n : ℕ} {x : ℝ} (hn : 0 < n) (hx : √(n:ℝ)*|x| ≤ 1) :
    |x| ≤ (n:ℝ)^(-(1:ℝ)/3) := by
  have hn0 : 0 < (n:ℝ) := by positivity
  have h := (le_div_iff₀' (sqrt_pos.mpr hn0)).mpr hx
  rw [one_div,sqrt_eq_rpow,← rpow_neg hn0.le] at h
  exact h.trans (Real.rpow_le_rpow_of_exponent_le (by exact_mod_cast hn) (by norm_num))

theorem span_shape_close (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q) :
    Tendsto (fun i ↦ √(i.1:ℝ)*(spanShape s t Q i.1 i.2-1)-
      min 0 (normalizedScore s (J t) i.1 i.2/spanInfo t)) (highProbability P) (𝓝 0) := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hI := spanInfo_pos ht
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (boundedInProbability_of_limit (span_clt s ht))
  intro R hR
  obtain ⟨η,hη,harg⟩ := span_argmax hI hR hε
  obtain ⟨d,hd,hcurv⟩ := span_curvature s ht hη
  obtain ⟨B,hB,hfit⟩ := span_fit s ht hm h
  have hlim := logWindow_tendsto.const_mul B
  rw [mul_zero] at hlim
  have htop := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hcurv,hfit,(span_rate s ht hm h).2,span_root_small s ht hm h one_pos,
    span_gradient_one s ht hm h hη,hp,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (htop.eventually (eventually_ge_atTop (R/spanInfo t/d))),
    highProbability_atTop P (hlim.eventually (ge_mem_nhds hd.1)),
    highProbability_atTop P (margin_cost_small.eventually (ge_mem_nhds hη)),
    fixed_small s ht (by norm_num : (0:ℝ)<1/4)]
    with i hcv hi hf hs hg hu hn hr hb hc he hz
  let n := i.1
  let w := i.2
  let H := shift t (Q n w)
  let a := spanShape s t Q n w
  obtain ⟨ha,ha',hH,ho,hmax⟩ := hi
  rw [Real.dist_eq,sub_zero]
  have hy {y : ℝ} (h : y ∈ Icc (1-d) 1) : 0 < y := by linarith [h.1,hd.2]
  refine harg (F:=fun b ↦ spanTotal s t n w b H) (G:=spanGradient s t n w H)
    (sqrt_pos.mpr (Nat.cast_pos.mpr hn)) hd.1 ((div_le_iff₀ hd.1).mp hr) hz hc
    ⟨by linarith,ha.2⟩ ?_ (fun y h ↦ span_total_deriv s ht' hn hu ho (hy h))
    (fun y h ↦ (span_gradient_cont s ht' hn hu ho (hy h)).continuousWithinAt) hg
    (hcv (third hn hs.1) _ (third hn hs.2) hf)
  intro y h
  refine hmax y ⟨hy h,h.2⟩ H ho ?_
  have h₁ : |H| ≤ 1/4 := (hH.trans hb).trans hd.2
  have h₂ := abs_le.mp he.1
  have h₃ : 0 < 1+H+t*(1-fixedEdge s t n w) := by
    have h₄ : 0 < 1-fixedEdge s t n w := by linarith
    linarith [(abs_le.mp h₁).1,mul_pos ht'.1 h₄]
  have ht0 := ht'.1
  have hy' := hy h
  unfold spanScale
  positivity

theorem span_shape_tight (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q) :
    BoundedInProbability P (fun n w ↦ √(n:ℝ)*(spanShape s t Q n w-1)) := by
  have htight := boundedInProbability_of_limit ((span_clt s ht).continuous_comp
    (show Continuous (fun z : ℝ ↦ min 0 (z/spanInfo t)) by fun_prop))
  apply tight_comparison (X:=fun n w ↦ min 0 (normalizedScore s (J t) n w/spanInfo t)) htight
  intro R hR
  refine ⟨R+1,by positivity,?_⟩
  filter_upwards [Metric.tendsto_nhds.mp (span_shape_close s ht hm h) 1 one_pos] with i hi hb
  rw [Real.dist_eq,sub_zero] at hi
  rw [norm_eq_abs] at hb ⊢
  linarith only [hi,hb,abs_sub_abs_le_abs_sub (√(i.1:ℝ)*(spanShape s t Q i.1 i.2-1))
    (min 0 (normalizedScore s (J t) i.1 i.2/spanInfo t))]

end Asymptotics.FKMLContact

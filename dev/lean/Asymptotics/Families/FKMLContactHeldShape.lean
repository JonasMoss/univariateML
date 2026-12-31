module

public import Asymptotics.Families.FKMLContactHeldScore
public import Asymptotics.Families.FKMLContactLeftGradientUniform
import all Asymptotics.Families.FKMLContactSpanShape
import Mathlib.Tactic

set_option linter.style.header false

/-! # Projected shape law with either location or scale held, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem held_gradient_one (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (heldMask L) Q) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      |bothGradient s L t i.1 i.2 (bothShift t (Q i.1 i.2)) 1 / √(i.1:ℝ) -
        heldScore L t (normalizedScore s (FKMLJoint.score 1 t) i.1 i.2)| ≤ ε := by
  apply highProbability_of_bounded (raw_score_tight s ht continuous_id)
  intro R hR
  obtain ⟨δ,hδ,herr⟩ := held_score_error L ht hR he
  obtain ⟨d,hd,hg⟩ := Both.gradient_uniform s ht hm h rfl rfl (held_free L) hδ
  obtain ⟨u,hu,hgeom⟩ := held_geometry L ht
  let r := min u (min d δ/128)
  have hr : 0 < r := lt_min hu.1 (by have := hd.1; positivity)
  filter_upwards [hg,both_root_small s ht hm h rfl rfl (held_free L) hr,
    highProbability_atTop P (eventually_ge_atTop 1)] with i hi hs hn hz
  let n := i.1
  let Y := bothShift t (Q n i.2)
  let e := fixedEdge s t n i.2
  let b := heldShape L t e Y 1
  have hn' : 1 ≤ √(n:ℝ) := one_le_sqrt.mpr (by exact_mod_cast (show 1 ≤ n from hn))
  have he' : |e| ≤ u := ((le_mul_of_one_le_left (abs_nonneg _) hn').trans hs.1).trans
    (min_le_left _ _)
  have hY : |Y| ≤ u := ((le_mul_of_one_le_left (abs_nonneg _) hn').trans hs.2).trans
    (min_le_left _ _)
  have hb : |b-t| ≤ 64*(|Y|+|e|+|1-1|) :=
    (hgeom he' hY ⟨by linarith [hu.1],le_rfl⟩).2.2.2
  have hsmall : √(n:ℝ)*|b-t| ≤ min d δ := by
    rw [sub_self,abs_zero,add_zero] at hb
    have hs₁ : √(n:ℝ)*|e| ≤ r := hs.1
    have hs₂ : √(n:ℝ)*|Y| ≤ r := hs.2
    linarith only [mul_le_mul_of_nonneg_left hb (sqrt_nonneg (n:ℝ)),hs₁,hs₂,
      show r ≤ min d δ/128 from min_le_right _ _]
  have hbt := (le_mul_of_one_le_left (abs_nonneg _) hn').trans hsmall
  have hnorm : ‖(√(n:ℝ)*(1-1),√(n:ℝ)*(b-t))‖ ≤ δ := by
    simp only [Prod.norm_def,max_le_iff,norm_eq_abs,sub_self,mul_zero,abs_zero,abs_mul,
      abs_of_nonneg (sqrt_nonneg _)]
    exact ⟨hδ.le,hsmall.trans (min_le_right _ _)⟩
  rw [held_score_eq]
  exact herr hz (hbt.trans (min_le_right _ _)) hnorm
    (hi 1 b (by simpa using hd.1.le) (hbt.trans (min_le_left _ _)) le_rfl)

theorem held_shape_close (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (heldMask L) Q) :
    Tendsto (fun i ↦ √(i.1:ℝ)*(spanShape s t Q i.1 i.2-1)-
      (heldProjection L t (normalizedScore s (FKMLJoint.score 1 t) i.1 i.2)).1)
      (highProbability P) (𝓝 0) := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hI := heldInfo_pos L ht
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (raw_score_tight s ht (show Continuous (heldScore L t) by
    unfold heldScore FKMLJoint.project; fun_prop))
  intro R hR
  obtain ⟨η,hη,harg⟩ := span_argmax hI hR hε
  obtain ⟨u,hu,hcurv⟩ := both_curvature s L ht hη
  obtain ⟨v,hv,hgeo⟩ := held_geometry L ht
  let d := min u v
  have hd : 0 < d := lt_min hu.1 hv.1
  obtain ⟨B,hB,hfit⟩ := held_fit s L ht hm h
  have hlim := logWindow_tendsto.const_mul B
  rw [mul_zero] at hlim
  have htop := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hcurv,hfit,(both_rate s ht hm h rfl rfl (held_free L)).2,
    both_root_small s ht hm h rfl rfl (held_free L) one_pos,
    held_gradient_one s L ht hm h hη,hp,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (htop.eventually (eventually_ge_atTop (R/heldInfo L t/d))),
    highProbability_atTop P (hlim.eventually (ge_mem_nhds hd)),
    highProbability_atTop P (margin_cost_small.eventually (ge_mem_nhds hη)),fixed_small s ht hv.1]
    with i hcv hi hf hs hg hobs hn hr hb hc he hz
  let n := i.1
  let w := i.2
  let e := fixedEdge s t n w
  let Y := bothShift t (Q n w)
  let a := spanShape s t Q n w
  obtain ⟨ha,ha',hY,ho,_,hmax⟩ := hi
  rw [Real.dist_eq,sub_zero]
  have h₁ : |Y| ≤ v := (hY.trans hb).trans (min_le_right _ _)
  have hy (y : ℝ) (h : y ∈ Icc (1-d) 1) :=
    hgeo he.1 h₁ (show y ∈ Icc (1-v) 1 from
      ⟨by linarith [h.1,show d ≤ v from min_le_right _ _],h.2⟩)
  have hpos (y : ℝ) (h : y ∈ Icc (1-d) 1) := (hy y h).2.2.1.1
  refine harg (F:=fun b ↦ bothTotal s t n w b (heldScale L e b) Y) (G:=bothGradient s L t n w Y)
    (sqrt_pos.mpr (Nat.cast_pos.mpr hn)) hd ((div_le_iff₀ hd).mp hr) hz hc
    ⟨by linarith,ha.2⟩ ?_ (fun y h ↦ both_total_deriv s L ht₀ hn hobs ho
      (hy y h).1 (hy y h).2.1 (hpos y h))
    (fun y h ↦ (both_gradient_cont s L ht₀ hn hobs ho (hy y h).1 (hpos y h)).continuousWithinAt)
    hg ?_
  · intro y h
    exact hmax y ⟨(hy y h).1,h.2⟩ (hy y h).2.1 (hy y h).2.2.1
  intro y h
  exact hcv (third hn hs.1) _ (third hn hs.2) hf y
    ⟨by linarith [h.1,show d ≤ u from min_le_left _ _],h.2⟩

end Asymptotics.FKMLContact

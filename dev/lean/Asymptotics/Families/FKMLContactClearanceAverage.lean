module

public import Asymptotics.Families.FKMLContactClearanceEnvelope
public import Asymptotics.Families.FKMLContactClearanceRetained
public import Asymptotics.Families.FKMLContactVectorWindow
import all Asymptotics.Families.FKMLContactGapSpanFloor
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Empirical spatial scores at the fitted FKML contact chart

The possible singularity at the opposite endpoint is controlled by
the minimum observed survival probability and by the fitted right
gaps. The conclusion holds simultaneously for all interior inverses.

## Deviations
The assertion is conditional on interior inverse probabilities.
The subsequent balance argument uses it off the contact face.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace Clearance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

private theorem zero_control (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s 0 f Q) :
    ∀ᶠ i in highProbability P, ∀ j < i.1,
      |(Q i.1 i.2).2.2| * (4+2*|log (1-s.obs j i.2)|) ≤ 1/2 := by
  apply away s
  intro a ha
  obtain ⟨B,hB,hw⟩ := fit_window s (by constructor <;> norm_num : (0:ℝ) ∈ Ico (-1:ℝ) 1) hm h
  have hh := (Vector.window_log.add (logWindow_tendsto.mul_const (3+2*|log a|))).const_mul B
  simp only [zero_mul,add_zero,mul_zero] at hh
  have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hi,hw,highProbability_atTop P (eventually_gt_atTop (0:ℕ)),
    highProbability_atTop P (hh.eventually (ge_mem_nhds (by norm_num : (0:ℝ) < 1/2)))]
    with i hp hq hn hsmall hx j hj
  simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,norm_eq_abs,max_le_iff,
    sub_zero] at hq
  have hp₀ := sub_pos.mpr (hp j).2
  have hn₀ : 0 < (i.1:ℝ) := Nat.cast_pos.mpr hn
  have hl := Real.log_le_log ha (hx j hj)
  rw [Real.log_mul hn₀.ne' hp₀.ne'] at hl
  have hu : |log (1-s.obs j i.2)| ≤ log (i.1:ℝ)+|log a| := by
    rw [abs_of_neg (Real.log_neg hp₀ (sub_lt_self _ (hp j).1))]
    linarith [neg_le_abs (log a)]
  refine le_trans (mul_le_mul hq.2.2 (add_le_add_right (mul_le_mul_of_nonneg_left hu
    (by norm_num : (0:ℝ) ≤ 2)) 4) (by positivity) ((abs_nonneg _).trans hq.2.2)) ?_
  exact le_trans (by ring_nf; exact le_rfl) hsmall

def Inverse (s : IIDSample P unitLaw) (t : ℝ) (i : ℕ × Ω) (q : Chart) (v : ℕ → ℝ) :=
  ∀ j < i.1, v j ∈ Ioo (0:ℝ) 1 ∧ physical q (v j) = (leftGaps s 1 t).obs j i.2

theorem average (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (l : Bool) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ v, Inverse s t i (Q i.1 i.2) v →
      |(∑ j ∈ Finset.range i.1, smooth l (Q i.1 i.2).2.1 (Q i.1 i.2).2.2 (v j)) /
        i.1 - 1/2| ≤ ε := by
  have hc := fit_limit s ht hm h
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
    hc.snd_nhds.snd_nhds
  have hfit : ∀ᶠ i in highProbability P,
      (∀ j, s.obs j i.2 ∈ Ioo 0 1) ∧ Q i.1 i.2 ∈ domain := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hp
    exact ⟨hp, (hw n hn).1.1⟩
  let D := fun i : ℕ × Ω ↦ ∀ v, Inverse s t i (Q i.1 i.2) v →
    |(∑ j ∈ Finset.range i.1, smooth l (Q i.1 i.2).2.1 (Q i.1 i.2).2.2 (v j)) /
      i.1 - 1/2| ≤ ε
  have aux (H : ℝ → ℝ) (hh : Integrable H unitLaw) :
      ∀ᶠ i in highProbability P, let q := Q i.1 i.2
        (∀ j < i.1, ∀ u ∈ Ioo (0:ℝ) 1, let p := s.obs j i.2
          p ∈ Ioo (0:ℝ) 1 → physical q u = gap 1 t p →
          q.2.1 ∈ Icc (1/2:ℝ) 1 → q.2.2 ∈ Ico (-1:ℝ) 1 → q.1.2 ∈ Icc (1/2:ℝ) 2 →
          |smooth l q.2.1 q.2.2 u| ≤ H p) → D i := by
    obtain ⟨r,hr,hw⟩ := smooth_window s ht l hh he
    filter_upwards [hw,hfit,hb.eventually_lt_const ht.2,
      hc.eventually (Metric.ball_mem_nhds _ hr),
      hc.eventually (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ) < 1/2))]
      with i hi hq hb' hnear hnear' _ hbound v hv
    obtain ⟨hs,hs',ha⟩ := near_scale hnear'
    apply hi _ hq.2 hnear v
    intro j hj
    obtain ⟨hp,hy⟩ := hv j hj
    simp only [leftGaps,inside,ite_eq_left (hq.1 j)] at hy
    exact ⟨hp,hy,hbound j hj _ hp (hq.1 j) hy ⟨ha,hq.2.2.1.2⟩
      ⟨hq.2.2.2.1,hb'⟩ ⟨hs,hs'⟩⟩
  rcases lt_trichotomy t 0 with hneg|rfl|hpos
  · filter_upwards [aux (fun _ ↦ 5+2*(2/(-t))) (integrable_const _),
      hb.eventually (ge_mem_nhds (show t < t/2 by linarith))] with i hi hx
    exact hi fun _ _ _ hv _ _ ha hb _ ↦ neg_bound l ha hb hv hneg hx
  · have hμ : Tendsto (fun i ↦ (Q i.1 i.2).1.1) (highProbability P) (𝓝 1) :=
      hc.fst_nhds.fst_nhds
    filter_upwards [aux (fun p ↦ 25+8*|log (1-p)|) ((integrable_const _).add
      (((FKMLJoint.log_memLp.comp_measurePreserving reflection).abs.integrable
        (by norm_num)).const_mul _)),hμ.eventually (le_mem_nhds zero_lt_one),
      zero_control s hm h] with i hi hx hz
    exact hi fun j hj _ hv hp hy ha hb hs ↦ zero_bound l ha hb hv hp hx hs.1 hy (hz j hj)
  · apply retains s ⟨hpos,ht.2⟩ hm h (D:=D)
    intro d hd
    have hi : Integrable (fun x : ℝ ↦ x ^ (-t)) unitLaw :=
      (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (neg_lt_neg ht.2)
    filter_upwards [aux (fun p ↦ 1+2*((2+2/t)*(12/d))*(1-p)^(-t))
      ((integrable_const _).add
        (((reflection.integrable_comp hi.aestronglyMeasurable).mpr hi).const_mul _)),
      hb.eventually (le_mem_nhds (show t/2 < t by linarith))] with i hi hx hr
    exact hi fun j hj _ hv hp hy ha hb hs ↦ pos_bound l ha hb hv hp hpos hx
      ⟨by linarith [hs.1],hs.2⟩ hy hd (hr j hj)

end Clearance
end Asymptotics.FKMLContact

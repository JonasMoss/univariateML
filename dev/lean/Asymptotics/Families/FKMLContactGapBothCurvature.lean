module

public import Asymptotics.Families.FKMLContactGapBothCurvEval
public import Asymptotics.Families.FKMLContactBothScoreSample
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML curvature with one held coordinate and free shapes, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Threshold Asymptotics.Face Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t ε : ℝ}

open Asymptotics.FKMLJoint

theorem both_curvature (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (hε : 0 < ε) :
    ∃ d ∈ Ioc (0:ℝ) (1/4), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      |fixedEdge s t n w| ≤ (n:ℝ)^(-(1:ℝ)/3) → ∀ H : ℝ, |H| ≤ (n:ℝ)^(-(1:ℝ)/3) →
      (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j w)+H) →
      ∀ a ∈ Ioo (1-d) 1, ∃ D, HasDerivAt (bothGradient s L t n w H) D a ∧
        |D/(√(n:ℝ))^2+(∫ p, project (1,heldSlope L 1 t) (score 1 t p)^2 ∂unitLaw)| ≤ ε := by
  let v := heldSlope L 1 t
  obtain ⟨η,hη,heval⟩ := held_eval L ht hε
  have hv := heldSlope_norm L ht
  have hw : ‖((0,1) : Pair)‖ ≤ 1 := by simp [Prod.norm_def]
  obtain ⟨d₁,hd₁,h₁⟩ := hessian_sample_fst s ht hη hv
  obtain ⟨d₂,hd₂,h₂⟩ := hessian_sample_snd s ht hη hv
  obtain ⟨d₃,hd₃,h₃⟩ := hessian_sample_fst s ht hη hw
  obtain ⟨d₄,hd₄,h₄⟩ := hessian_sample_snd s ht hη hw
  obtain ⟨d₅,hd₅,h₅⟩ := score_sample_snd s ht hη
  let δ := min η (min d₁ (min d₂ (min d₃ (min d₄ d₅))))
  have hδ : 0 < δ := by unfold δ; positivity
  have ht₀ : 0 < t := by linarith [ht.1]
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  have hlim : Tendsto (fun n : ℕ ↦ (n:ℝ)^(-(1:ℝ)/3)) atTop (𝓝 0) := by
    rw [neg_div]
    exact (tendsto_rpow_neg_atTop (by norm_num : (0:ℝ)<1/3)).comp tendsto_natCast_atTop_atTop
  obtain ⟨d,hd,hd',hnear⟩ := held_near L ht₀ hδ
  refine ⟨d,hd,?_⟩
  filter_upwards [h₁,h₂,h₃,h₄,h₅,hp,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hlim.eventually (ge_mem_nhds hd.1))] with
      i hx hy hr hs hf hu hn hsmall
  intro n w he h hh hg a ha
  let e := fixedEdge s t n w
  let b := farShape t e h a (heldScale L e a)
  let u := fun j ↦ trialProb (1+(1+h)/t-e) (gap 1 t (s.obs j w)-e) a b
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast (show 1 ≤ n from hn)
  have htiny : 0 < (n:ℝ)^(-2:ℝ) := rpow_pos_of_pos (zero_lt_one.trans_le hn') _
  have hopen : openAt s t n w h := fun j hj ↦ htiny.trans_le (hg j hj)
  have ha₀ : 0 < a := by linarith [ha.1,hd.2]
  have ha' : |a-1| ≤ d := by rw [abs_of_neg (sub_neg.mpr ha.2)]; linarith [ha.1]
  obtain ⟨hb,hb'⟩ := hnear a e h ha' (he.trans hsmall) (hh.trans hsmall)
  have hgap : ∀ j < n, (n:ℝ)^(-2:ℝ) ≤ gap 1 t (s.obs j w)-e ∧
      (n:ℝ)^(-2:ℝ) ≤ 1+(1+h)/t-e-(gap 1 t (s.obs j w)-e) := by
    intro j hj
    constructor
    · apply (rpow_le_rpow_of_exponent_le hn' (by norm_num : (-2:ℝ) ≤ -(9:ℝ)/8)).trans
      have hh : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
        change gap 1 t (inside (s.obs j w)) = _
        rw [inside,ite_eq_left (hu j)]
      have hl : sampleMin (leftGaps s 1 t) n w ≤ (leftGaps s 1 t).obs j w := by
        rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr (show 0 < n from hn).ne')]
        exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
      rw [hh] at hl
      unfold e fixedEdge margin
      linarith
    · have hc := contact_gap_complement ht₀ (1-s.obs j w)
      rw [sub_sub_cancel] at hc
      have hgt := (mul_le_of_le_one_left htiny.le ht.2.le).trans (hg j hj)
      apply le_of_mul_le_mul_left _ ht₀
      have hcancel := mul_div_cancel₀ (1+h) ht₀.ne'
      linarith only [hcancel,hc,hgt]
  have hbounds (D : ℝ) (hD : δ ≤ D) : |a-1| ≤ D ∧ |b-t| ≤ D ∧ |e| ≤ D ∧ |h| ≤ D :=
    ⟨ha'.trans (hd'.trans hD),hb'.trans hD,(he.trans hsmall).trans (hd'.trans hD),
      (hh.trans hsmall).trans (hd'.trans hD)⟩
  have hδ' : δ ≤ η ∧ δ ≤ d₁ ∧ δ ≤ d₂ ∧ δ ≤ d₃ ∧ δ ≤ d₄ ∧ δ ≤ d₅ := by
    simp only [← le_min_iff]
    exact le_rfl
  obtain ⟨hη',h₁',h₂',h₃',h₄',h₅'⟩ := hδ'
  refine ⟨_,both_gradient_deriv s L ht₀ hn hu hopen ha₀ hb,?_⟩
  rw [held_sum_eq L a b v u n]
  apply heval a b _ _ _ _ _ ((ha'.trans hd').trans hη') (hb'.trans hη')
  · obtain ⟨hA,hB,hE,hH⟩ := hbounds _ h₁'
    exact hx a b e h hA hB hE hH ha.2.le he hh hgap
  · obtain ⟨hA,hB,hE,hH⟩ := hbounds _ h₂'
    exact hy a b e h hA hB hE hH ha.2.le he hh hgap
  · obtain ⟨hA,hB,hE,hH⟩ := hbounds _ h₃'
    exact hr a b e h hA hB hE hH ha.2.le he hh hgap
  · obtain ⟨hA,hB,hE,hH⟩ := hbounds _ h₄'
    exact hs a b e h hA hB hE hH ha.2.le he hh hgap
  · obtain ⟨hA,hB,hE,hH⟩ := hbounds _ h₅'
    exact hf a b e h hA hB hE hH ha.2.le he hh hgap

end Asymptotics.FKMLContact

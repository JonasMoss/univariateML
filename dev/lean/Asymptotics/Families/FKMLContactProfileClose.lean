module

public import Asymptotics.Families.FKMLContactProfileSign
public import Asymptotics.Families.FKMLContactFreeTight
public import Asymptotics.Families.FKMLContactLeftProjection
public import Asymptotics.Families.FKMLContactGapProfileJoint
import Mathlib.Tactic

set_option linter.style.header false

/-! # A projected root approximation for either fast regime, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {L : Bool} {Q : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
private theorem edge_bound {n : ℕ} {w : Ω} {R : ℝ} (hn : 0 < n)
    (hm : ‖(n:ℝ)*sampleMin (leftGaps s 1 t) n w‖ ≤ R) :
    |fixedEdge s t n w| ≤ (R+1)/n := by
  have hn' : (1:ℝ) ≤ n := by exact_mod_cast hn
  have hn0 : 0 < (n:ℝ) := by positivity
  rw [fixedEdge,add_div]
  apply (abs_sub _ _).trans
  rw [abs_of_pos (margin_mem hn).1]
  rw [norm_eq_abs,abs_mul,abs_of_pos hn0] at hm
  refine add_le_add ((le_div_iff₀ hn0).mpr (by rwa [mul_comm])) ?_
  rw [one_div,← Real.rpow_neg_one]
  exact rpow_le_rpow_of_exponent_le hn' (by norm_num)

theorem profile_close (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) {Z : ℕ → Ω → ℝ} (hZ : BoundedInProbability P Z)
    {δ c : ℝ} (hδ : 0 < δ) (hc : 0 < c) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let r := profileRate t n
      let z := Z n w
      openAt s t n w (z/r) →
      (∀ H, openAt s t n w H → δ ≤ |r*H-z| →
        c*|r*H-z| ≤ (z-r*H)*(rawPole s t n w H/r)) →
      |r*shift t (Q n w) - projectShift L t (fixedEdge s t n w) r z| < 2*δ := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have ht'' : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  apply highProbability_of_bounded (boundedInProbability_of_limit (gap_limit s ht''))
  intro R hR
  apply highProbability_of_bounded (raw_tight s ht)
  intro B hB
  apply highProbability_of_bounded hZ
  intro M hM
  let k := min (1/2) (c/4/(1+B))
  have hk : k ∈ Ioc (0:ℝ) (1/2) := ⟨by unfold k; positivity,min_le_left _ _⟩
  have hsmall : k*(1+B) ≤ c/4 := (le_div_iff₀ (by positivity : 0 < 1+B)).mp (min_le_right _ _)
  obtain ⟨a,ha,huniform⟩ := profile_uniform s L ht
    (show k ∈ Ioc (0:ℝ) 1 from ⟨hk.1,by linarith [hk.2]⟩) (by positivity : 0 < R+1)
  have hm' : Tendsto (fun n ↦ M/profileRate t n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (profileRate_top ht)
  have hq := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ht'' h))
  have hshift : Tendsto (fun i ↦ shift t (Q i.1 i.2)) (highProbability P) (𝓝 0) := by
    have h' := (show Continuous (shift t) by unfold shift; fun_prop).continuousAt.tendsto.comp hq
    simpa [Function.comp_def,shift,trueParam] using h'
  have hu : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  have hc' : 0 < c/8 := by positivity
  filter_upwards [hu,huniform,profile_max s ht' hm h,highProbability_atTop P
    (eventually_gt_atTop 0),highProbability_atTop P (profileRate_pos t),
    highProbability_atTop P (hm'.eventually (gt_mem_nhds (lt_min ha zero_lt_one))),
    highProbability_atTop P (margin_cost_small.eventually (gt_mem_nhds (mul_pos hc' hδ))),
    (Metric.tendsto_nhds.mp hshift a ha)] with i hp hU hmax hn hr hM' hcost hY hZ' hB' hR'
  intro n w r z hop hroot
  have hz : |z/r| < min a 1 := by
    rw [abs_div,abs_of_pos hr]
    exact (div_le_div_of_nonneg_right hZ' hr.le).trans_lt hM'
  have hz' := lt_min_iff.mp hz
  have hlow : -1 < z/r := (abs_lt.mp hz'.2).1
  rw [Real.dist_eq,sub_zero] at hY
  obtain ⟨hf,hopt⟩ := hmax
  obtain ⟨h₁,h₂,h₃⟩ := (feasible_iff s ht'.1 hp).mp hf
  have hpath := projectShift_path hr h₂ h₁ hlow hop h₃
  refine left_argmax (F:=profileTotal s L t n w) hr hδ hc' hcost ?_ ?_
  · intro y hy
    obtain ⟨h₄,h₅,h₆,_⟩ := hpath y hy
    exact hopt y ((feasible_iff s ht'.1 hp).mpr ⟨h₅,h₄,h₆⟩)
  intro y hy hd
  obtain ⟨h₄,h₅,h₆,h₇,h₈,h₉⟩ := hpath y hy
  obtain ⟨σ,hσ,U,hder,herr⟩ := hU (edge_bound s hn hR') y
    ((feasible_iff s ht'.1 hp).mpr ⟨h₅,h₄,h₆⟩) (h₇.trans (max_le hY.le hz'.1.le))
  refine ⟨_,hder,h₉ _ _ ?_⟩
  have hx := hroot y h₆ (hd.trans h₈)
  rw [abs_sub_comm] at hx ⊢
  exact profile_sign hc hk hsmall hr hσ hB' herr hx

end Asymptotics.FKMLContact

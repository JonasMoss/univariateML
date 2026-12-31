module

public import Asymptotics.Families.FKMLContactSpanUniform
public import Asymptotics.Families.FKMLContactGapSpanFit
public import Asymptotics.Families.FKMLContactPairLimit
import all Asymptotics.Families.FKMLContactProfileClose
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing a free span to the empirical opposite optimum, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t k B : ℝ} {Q : ℕ → Ω → Chart}

theorem fixed_small (ht : t ∈ Ico (1/2:ℝ) 1) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, |fixedEdge s t i.1 i.2| ≤ ε ∧
      (i.1:ℝ)*|fixedEdge s t i.1 i.2| ≤ ε*profileRate t i.1 := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (gap_limit s (show t ∈ Icc (-1:ℝ) 1 from ⟨by linarith [ht.1],ht.2.le⟩)))
  intro R hR
  have h1 : Tendsto (fun n : ℕ ↦ (R+1)/(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (h1.eventually (ge_mem_nhds he)),
    highProbability_atTop P ((profileRate_top ht).eventually (eventually_ge_atTop ((R+1)/ε)))]
    with i hn hi hr hb
  have h := edge_bound s hn hb
  refine ⟨h.trans hi,?_⟩
  rw [mul_comm]
  exact ((le_div_iff₀ (by positivity : 0 < (i.1:ℝ))).mp h).trans ((div_le_iff₀' he).mp hr)

theorem span_compare (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q) {Z : ℕ → Ω → ℝ} (hZ : BoundedInProbability P Z)
    (hk : k ∈ Ioc (0:ℝ) (1/4)) :
    ∃ D > (0:ℝ), ∀ δ > (0:ℝ), ∀ c > (0:ℝ), ∀ B > (0:ℝ), ∀ M ≥ (0:ℝ), 2*k*(1+B)+M ≤ c/4 →
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let r := profileRate t n
      let z := Z n w
      |rawPole s t n w 0/r| ≤ B →
      D*n*(1-spanShape s t Q n w) ≤ M*r →
      openAt s t n w (z/r) →
      (∀ H, openAt s t n w H → δ ≤ |r*H-z| →
        c*|r*H-z| ≤ (z-r*H)*(rawPole s t n w H/r)) →
      |r*shift t (Q n w) - z| < 2*δ := by
  obtain ⟨D,hD,a,ha,huniform⟩ := span_uniform s ht
    (show k/2 ∈ Ioc (0:ℝ) 1 from ⟨half_pos hk.1,by linarith [hk.2]⟩)
  obtain ⟨C,hC,hfit⟩ := span_fit s ht hm h
  have hk0 := hk.1
  refine ⟨4*D,by positivity,?_⟩
  intro δ hδ c hc R hR K hK hsmall
  apply highProbability_of_bounded hZ
  intro M hM
  have hm' : Tendsto (fun n ↦ M/profileRate t n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (profileRate_top ht)
  have hw := logWindow_tendsto.const_mul C
  rw [mul_zero] at hw
  have hc' : 0 < c/8 := by positivity
  filter_upwards [huniform,hfit,highProbability_atTop P (profileRate_pos t),
    highProbability_atTop P (hm'.eventually (ge_mem_nhds (by positivity : 0 < a/4))),
    highProbability_atTop P (hw.eventually (ge_mem_nhds (by positivity : 0 < a/4))),
    highProbability_atTop P (margin_cost_small.eventually (gt_mem_nhds (mul_pos hc' hδ))),
    fixed_small s ht (by positivity : 0 < min (a/4) (k/2/D))] with i hU hi hr hM' hw' hcost he hZ'
  intro n w r z hB' hA hop hroot
  let Y := shift t (Q n w)
  let u := spanShape s t Q n w
  have hz : |z/r| ≤ a/4 := by
    rw [abs_div,abs_of_pos hr]
    exact (div_le_div_of_nonneg_right hZ' hr.le).trans hM'
  obtain ⟨hu,hinit,hY,hopen,hopt⟩ := hi
  have hpath (y : ℝ) (hy : y ∈ uIcc Y (z/r)) :
      openAt s t n w y ∧ spanDistance u (fixedEdge s t n w) y ≤ a := by
    have h₁ : |Y| ≤ a/4 := hY.trans hw'
    have hy' : |y| ≤ a/4 :=
      abs_le.mpr ⟨(le_min (abs_le.mp h₁).1 (abs_le.mp hz).1).trans hy.1,
        hy.2.trans (max_le (abs_le.mp h₁).2 (abs_le.mp hz).2)⟩
    constructor
    · intro j hj
      have h₂ : -gap t 1 (1-s.obs j w) < Y := neg_lt_iff_pos_add'.mpr (hopen j hj)
      exact neg_lt_iff_pos_add'.mp ((lt_min h₂ (neg_lt_iff_pos_add'.mpr (hop j hj))).trans_le hy.1)
    unfold spanDistance
    have h₂ : 1-u ≤ a/4 := hinit.trans hw'
    linarith [he.1.trans (min_le_left _ _)]
  refine left_argmax (F:=spanTotal s t n w u) hr hδ hc' hcost ?_ ?_
  · intro y hy
    obtain ⟨hf,hs⟩ := hpath y hy
    exact hopt u ⟨by linarith [hu.1],hu.2⟩ y hf (hU u hu y hf hs).1
  intro y hy hd
  obtain ⟨hf,hs⟩ := hpath y hy
  obtain ⟨_,σ,hσ,U,hder,herr⟩ := hU u hu y hf hs
  refine ⟨_,hder,?_⟩
  have hx := hroot y hf hd
  rw [abs_sub_comm] at hx ⊢
  refine profile_sign_extra hc (show 2*k ∈ Ioc (0:ℝ) (1/2) from
    ⟨by positivity,by linarith [hk.2]⟩) hsmall hr hσ hB' ?_ hx
  have h₁ := mul_le_mul_of_nonneg_left (he.2.trans
    (mul_le_mul_of_nonneg_right (min_le_right _ _) hr.le)) hD.le
  rw [← mul_assoc D (k/2/D),mul_div_cancel₀ _ hD.ne'] at h₁
  have h₂ := mul_nonneg hk0.le (abs_nonneg (rawPole s t n w y-rawPole s t n w 0))
  linarith only [herr,h₁,hA,h₂,mul_pos hk0 hr,mul_nonneg hK hr.le]

end Asymptotics.FKMLContact

module

public import Asymptotics.Families.FKMLContactBothUniform
public import Asymptotics.Families.FKMLContactGapBothFit
public import Asymptotics.Families.FKMLContactSpanCompare
import all Asymptotics.Families.FKMLContactProfileClose
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing two free shapes to the empirical opposite optimum, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t k B : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

theorem both_compare (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hslow : f.slow = true)
    (hfree : f.loc = true ∨ f.scale = true) {Z : ℕ → Ω → ℝ} (hZ : BoundedInProbability P Z)
    (hk : k ∈ Ioc (0:ℝ) (1/4)) :
    ∃ D > (0:ℝ), ∀ δ > (0:ℝ), ∀ c > (0:ℝ), ∀ B > (0:ℝ), ∀ M ≥ (0:ℝ), 2*k*(1+B)+M ≤ c/4 →
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let r := profileRate t n
      let z := Z n w
      |rawPole s t n w 0/r| ≤ B →
      D*n*(|(Q n w).1.2-1|+(1-spanShape s t Q n w)) ≤ M*r →
      openAt s t n w (z/r) →
      (∀ H, openAt s t n w H → δ ≤ |r*H-z| →
        c*|r*H-z| ≤ (z-r*H)*(rawPole s t n w H/r)) →
      |r*bothShift t (Q n w) - z| < 2*δ := by
  obtain ⟨D,hD,a,ha,huniform⟩ := both_uniform s ht
    (show k/2 ∈ Ioc (0:ℝ) 1 from ⟨half_pos hk.1,by linarith [hk.2]⟩)
  obtain ⟨C,hC,hfit⟩ := both_fit s ht hm h hfast hslow hfree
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
  let Y := bothShift t (Q n w)
  let u := spanShape s t Q n w
  have hz : |z/r| ≤ a/4 := by
    rw [abs_div,abs_of_pos hr]
    exact (div_le_div_of_nonneg_right hZ' hr.le).trans hM'
  let r₀ := (Q n w).1.2
  obtain ⟨hu,hinit,hscale,hY,hopen,hl,hsc,hopt⟩ := hi
  have hpath (y : ℝ) (hy : y ∈ uIcc Y (z/r)) :
      openAt s t n w y ∧ bothDistance u r₀ (fixedEdge s t n w) y ≤ a := by
    have h₁ : |Y| ≤ a/4 := hY.trans hw'
    have hy' : |y| ≤ a/4 :=
      abs_le.mpr ⟨(le_min (abs_le.mp h₁).1 (abs_le.mp hz).1).trans hy.1,
        hy.2.trans (max_le (abs_le.mp h₁).2 (abs_le.mp hz).2)⟩
    constructor
    · intro j hj
      have h₂ : -gap t 1 (1-s.obs j w) < Y := neg_lt_iff_pos_add'.mpr (hopen j hj)
      exact neg_lt_iff_pos_add'.mp ((lt_min h₂ (neg_lt_iff_pos_add'.mpr (hop j hj))).trans_le hy.1)
    unfold bothDistance
    rw [abs_of_nonpos (sub_nonpos.mpr hu.2)]
    have h₃ : |r₀-1| ≤ a/4 := hscale.trans hw'
    have h₂ : 1-u ≤ a/4 := hinit.trans hw'
    linarith [he.1.trans (min_le_left _ _)]
  refine left_argmax (F:=bothTotal s t n w u r₀) hr hδ hc' hcost ?_ ?_
  · intro y hy
    obtain ⟨hf,hs⟩ := hpath y hy
    obtain ⟨hr₀,hfar,_⟩ := hU u hu r₀ y hf hs
    exact hopt u ⟨by linarith [hu.1],hu.2⟩ r₀ hr₀ y hf hfar hl hsc
  intro y hy hd
  obtain ⟨hf,hs⟩ := hpath y hy
  obtain ⟨_,_,σ,hσ,U,hder,herr⟩ := hU u hu r₀ y hf hs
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

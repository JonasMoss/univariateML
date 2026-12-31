module

public import Asymptotics.Families.FKMLTransitionLinear
import all Asymptotics.Families.FKMLTransitionFit
import all Asymptotics.Families.FKMLTransitionCandidate
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Likelihood decomposition at a held transition fit, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) {f : Free} (hf : FKMLDouble.twoFree f)
    {Q : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
theorem chart_coords {n : ℕ} (hn : 1 < n) (q : Chart) :
    (toChart c t q).1 = (fixedChart t n (coords ht hf n q)).1 := by
  simp only [fixedChart,coords,physicalCoords,mul_div_cancel_left₀ _ (FKMLDouble.rate_pos hn).ne',
    mul_div_cancel_left₀ _ (by positivity : (n:ℝ)^t ≠ 0)]

omit [IsProbabilityMeasure P] in
theorem split_gain {n : ℕ} (hn : 1 < n) (w : Ω) (q : Chart) :
    let p := coords ht hf n q
    logGain s t n w q = actualFixed s t n w p.1.1 p.1.2 +
      shapeGain s c t n w (toChart c t q) := by
  let p := coords ht hf n q
  have he : shapePath c t (toChart c t q) 0 = fixedChart t n p := by
    rw [shapePath,chart_coords ht hf hn q,zero_smul,add_zero]
    rfl
  dsimp only
  rw [logGain,shapeGain,he,actualFixed_eq]
  unfold p
  ring

omit [IsProbabilityMeasure P] in
include ht in
private theorem truth_total (n : ℕ) (w : Ω) :
    logTotal s t n w (trueParam c t) = ↑(baseline s t n w) := by
  have ht0 : 0 < t := by linarith [ht.1]
  rw [total_eq s ht (q := trueParam c t) half_mem.1 half_mem ⟨ht0,ht.2⟩,toChart_true half_mem.1 ht0]
  apply finite_sum
  intro j _
  simpa [distance,spanUnits,truth] using (gap_inside half_mem.1 ht0 (inside_mem (s.obs j w)))

structure Competitive (t : ℝ) (f : Free) (n : ℕ) (w : Ω) (q : Chart) (p : Coordinates) : Prop where
  feasibleFit : p ∈ feasible s (shapes t f) t n w
  localFit : toChart c t q ∈ localSet c t
  support : OnSupport s t n w (toChart c t q)
  nonneg : 0 ≤ logGain s t n w q
  cost : 0 ≤ pairPenalty s t n w (toChart c t q)

theorem competitive_of_subset {g : Free} (hsu : holds t g ⊆ holds t f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t g Q)
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P,
      let q := Q i.1 i.2
      let z := toChart c t q
      Competitive s t f i.1 i.2 q (coords ht hf i.1 q) ∧
      dist z (truth c t) < δ ∧ distanceSum z ≤ δ ∧
      (√(i.1:ℝ))⁻¹ * ‖shapeShift c t i.1 z‖ ≤ δ := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hc := highProbability_tendsto (fit_consistent s ht hm h)
  have hu := (continuousAt_toChart half_mem.1 ht0).tendsto.comp hc
  rw [toChart_true half_mem.1 ht0] at hu
  have hl : IsOpen (localSet c t) := (isOpen_Ioo.preimage continuous_snd.fst).inter
    ((isOpen_Ioo.preimage continuous_snd.snd).inter
      (isOpen_lt continuous_const (show Continuous (spanUnits c t) by unfold spanUnits; fun_prop)))
  have hz : truth c t ∈ localSet c t := ⟨half_mem,⟨ht0,ht.2⟩,by simp [spanUnits,truth]; positivity⟩
  have hv : Continuous (fun q : Chart ↦ ‖vec (q.2-(c,t))‖) := by unfold vec; fun_prop
  have hx : ‖vec ((truth c t).2-(c,t))‖ < δ := by
    have he : vec 0 = 0 := by ext i; fin_cases i <;> rfl
    simpa [truth,he]
  have hy : Continuous distanceSum := by unfold distanceSum; fun_prop
  filter_upwards [fit_event_of_subset s ht hf hsu hm h,hu.eventually (hl.mem_nhds hz),
    Metric.tendsto_nhds.mp hu δ hd,((hv.tendsto _).comp hu).eventually (ge_mem_nhds hx),
    ((hy.tendsto _).comp hu).eventually (ge_mem_nhds
      (show distanceSum (truth c t) < δ by simpa [distanceSum,truth])),
    highProbability_atTop P (eventually_gt_atTop 1)] with i hi hq hδ hv' hy' hn
  let q := Q i.1 i.2
  let z := toChart c t q
  have he := chart_coords ht hf hn q
  have hg := trial_gaps_pos s hn hi.1 he
  have hmax : logTotal s t i.1 i.2 (trueParam c t) ≤ logTotal s t i.1 i.2 q :=
    hi.2.2.2 (truth_mem ht g)
  unfold q at hmax
  rw [truth_total s ht,hi.2.2.1,EReal.coe_le_coe_iff] at hmax
  refine ⟨⟨hi.1,hq,supported_trial s ht hn hi.1 he,sub_nonneg.mpr hmax,?_⟩,hδ,hy',?_⟩
  · have aux {x y : ℝ} (hx : 0 < x) (hy : 0 < x+y) : 0 ≤ FKMLDouble.loss x y :=
      nonneg_of_mul_nonneg_right ((sq_nonneg _).trans (FKMLDouble.loss_lower hx hy)) (by norm_num)
    exact add_nonneg (Finset.sum_nonneg fun j hj ↦ aux
      (gap_inside half_mem.1 ht0 (inside_mem _)).1 (hg.1 j (Finset.mem_range.mp hj)))
      (Finset.sum_nonneg fun j hj ↦ aux (gap_inside ht0 half_mem.1 (rev (inside_mem _))).1
        (hg.2 j (Finset.mem_range.mp hj)))
  rw [shapeShift,norm_smul,norm_eq_abs,abs_of_nonneg (sqrt_nonneg _),
    inv_mul_cancel_left₀ (by positivity)]
  exact hv'

theorem competitive (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P,
      let q := Q i.1 i.2
      let z := toChart c t q
      Competitive s t f i.1 i.2 q (coords ht hf i.1 q) ∧
      dist z (truth c t) < δ ∧ distanceSum z ≤ δ ∧
      (√(i.1:ℝ))⁻¹ * ‖shapeShift c t i.1 z‖ ≤ δ :=
  competitive_of_subset s ht hf (Subset.refl _) hm h hd

end Asymptotics.FKMLTransition

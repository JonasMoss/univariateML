module

public import Asymptotics.Families.FKMLContactGainLocalization
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Passing from fitted FKML coordinates to optimized likelihoods

After localization the contact retreat is negligible at both shape
rates. The relative error in the likelihood goes to zero along every
filter where the fitted pole gain has a finite limit.

## Deviations
Canonical units and one contact. This transfer takes the shape, spacing,
opposite shift, pole gain and common score limits as hypotheses.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector (active anchor witness witness_bound)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart} {L : Filter (ℕ × Ω)}

def scaledShapes (t : ℝ) (f : Free) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) : Pair :=
  (√(n:ℝ)*((witness s t f n w (Q n w)).2.1-1),√(n:ℝ)*((Q n w).2.2-t))

def scaledEnd (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  profileRate t n*bothShift t (Q n w)

omit [IsProbabilityMeasure P] in
theorem size_top (hl : L ≤ highProbability P) : Tendsto Prod.fst L (atTop : Filter ℕ) := by
  intro U hU
  exact hl (highProbability_atTop P (show ∀ᶠ n in atTop, n ∈ U from hU))

omit [IsProbabilityMeasure P] in
theorem sqrt_top (hl : L ≤ highProbability P) :
    Tendsto (fun i ↦ √(i.1:ℝ)) L atTop :=
  tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop.comp (size_top hl))

omit [IsProbabilityMeasure P] in
theorem slower {X : ℕ → Ω → ℝ} {x : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hl : L ≤ highProbability P)
    (hx : Tendsto (fun i ↦ profileRate t i.1 * X i.1 i.2) L (𝓝 x)) :
    Tendsto (fun i ↦ √(i.1:ℝ)*X i.1 i.2) L (𝓝 0) := by
  have h := ((sqrt_div_profileRate ht).comp (size_top hl)).mul hx
  rw [zero_mul] at h
  refine h.congr' ?_
  filter_upwards [(size_top hl).eventually (profileRate_pos t)] with i hi
  simp only [Function.comp_apply]
  rw [div_mul_eq_mul_div,← mul_assoc,mul_right_comm,mul_div_cancel_right₀ _ hi.ne']

theorem edge_slow (ht : t ∈ Ico (1 / 2 : ℝ) 1) (f : Free) (hl : L ≤ highProbability P) :
    Tendsto (fun i ↦ √(i.1:ℝ)*anchor s t f i.1 i.2) L (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε he
  filter_upwards [(fixed_root_small s ht (half_pos he)).filter_mono hl] with i hi
  rw [Real.dist_eq,sub_zero,abs_mul,abs_of_nonneg (sqrt_nonneg _)]
  unfold anchor
  split
  · exact hi.trans_lt (half_lt_self he)
  simpa using he

private theorem fitted_support (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    ∀ᶠ i in highProbability P,
      let q := Q i.1 i.2
      let y := witness s t f i.1 i.2 q
      y.1.2 = fullScale t (anchor s t f i.1 i.2) (bothShift t q) y.2.1 q.2.2 := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have ht₀ : 0 < t := by linarith [ht.1]
  have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨ht'.1,ht'.2.le⟩ h))
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
    hc.snd_nhds.snd_nhds
  filter_upwards [witness_bound s ht' hm h,hb.eventually (lt_mem_nhds ht₀)] with i hi hb
  intro q y
  obtain ⟨_,_,ha,he,hphys,hb',_,_⟩ := hi
  change y.1 = q.1 at hphys
  change y.2.2 = q.2.2 at hb'
  change 1/2 ≤ y.2.1 at ha
  have hs := fullScale_recovers ht₀ (show 0 < y.2.1 by linarith) (by rw [hb']; exact hb)
  have hh : bothShift t y = bothShift t q := by simp only [bothShift,hphys,hb']
  rw [he,hh,hb'] at hs
  exact hs.symm

def asymptoticValue (t : ℝ) (f : Free) (m p : ℝ) (Z x : Pair) :=
  (if active f then m/2 else 0) + p + Both.gain t Z x

set_option maxHeartbeats 1400000 in
-- Combining the four stochastic limits requires extra reduction of the fitted chart.
theorem limit_of_fit (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P) {m z p : ℝ} {x Z : Pair}
    (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hz : Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 z))
    (hp : Tendsto (fun i ↦ fittedPole s t Q i.1 i.2) L (𝓝 p))
    (hZ : Tendsto (fun i ↦ normalizedScore s (FKMLJoint.score 1 t) i.1 i.2) L (𝓝 Z))
    (hx : Tendsto (fun i ↦ scaledShapes s t f Q i.1 i.2) L (𝓝 x)) :
    Tendsto (fun i ↦ gapGain s t Q i.1 i.2) L (𝓝 (asymptoticValue t f m p Z x)) := by
  let y := fun i : ℕ × Ω ↦ witness s t f i.1 i.2 (Q i.1 i.2)
  let H := fun n w ↦ bothShift t (Q n w)
  have ht₀ : 0 < t := by linarith [ht.1]
  have hH := slower (X:=H) ht hl hz
  have he := edge_slow s ht f hl
  have ha : Tendsto (fun i ↦ √(i.1:ℝ)*((y i).2.1-1)) L (𝓝 x.1) := hx.fst_nhds
  have hb : Tendsto (fun i ↦ √(i.1:ℝ)*((Q i.1 i.2).2.2-t)) L (𝓝 x.2) := hx.snd_nhds
  have hs := (fitted_support s ht hm h).filter_mono hl
  have hσ := scale_limit_of_shapes ht₀ (sqrt_top hl) ha hb he hH hs
  have hr := reference_limit_of_shapes ht₀ (sqrt_top hl) ha hb he hH hs
  have hv : Tendsto (fun i ↦ fittedPair s t f Q i.1 i.2) L (𝓝 x) := ha.prodMk_nhds hr
  have hc : Continuous (fun u : Pair × Pair ↦ Both.gain t u.1 u.2) := by
    unfold Both.gain Both.fisher FKMLJoint.project
    fun_prop
  have hq : Tendsto (fun i ↦ fittedGaussian s t f Q i.1 i.2) L (𝓝 (Both.gain t Z x)) :=
    (hc.tendsto (Z,x)).comp (hZ.prodMk_nhds hv)
  have hE : Tendsto (fun i ↦ spacingGain s t f i.1 i.2) L
      (𝓝 (if active f then m/2 else 0)) := by
    unfold spacingGain
    split
    · exact hg.div_const 2
    exact tendsto_const_nhds
  have htotal := (hE.add hp).add hq
  obtain ⟨B,hB,hbound⟩ := eventually_bounded ((hσ.abs.add ha.abs).add hz.abs)
  obtain ⟨C,hC,hc'⟩ := eventually_bounded hp
  rw [Metric.tendsto_nhds]
  intro ε hε
  have hε' := half_pos hε
  filter_upwards [hbound,hc',(size_top hl).eventually (profileRate_pos t),
    (size_top hl).eventually (eventually_gt_atTop 0),
    (fast_comparison s ht hm h hB (show 0 < ε/2/(1+C) by positivity)).filter_mono hl,
    Metric.tendsto_nhds.mp htotal (ε/2) hε']
    with i hbound hc' hR hn hcmp hsum
  have hr₀ : 0 < √(i.1:ℝ) := by positivity
  change ‖|√(i.1:ℝ)*((y i).1.2-1)|+|√(i.1:ℝ)*((y i).2.1-1)|+
    |profileRate t i.1 * H i.1 i.2|‖ ≤ B at hbound
  rw [Real.norm_eq_abs,abs_of_nonneg (by positivity)] at hbound
  simp only [abs_mul,abs_of_pos hr₀,abs_of_pos hR] at hbound
  have hy : |(y i).1.2-1|+|(y i).2.1-1| ≤ B/√(i.1:ℝ) := by
    rw [le_div_iff₀' hr₀,mul_add]
    exact le_trans (le_add_of_nonneg_right (by positivity)) hbound
  have hH' : |H i.1 i.2| ≤ B/profileRate t i.1 := by
    rw [le_div_iff₀' hR]
    exact le_trans (le_add_of_nonneg_left (by positivity)) hbound
  have h₁ := (hcmp hy hH').trans ((mul_le_mul_of_nonneg_left
    (add_le_add_right (show |fittedPole s t Q i.1 i.2| ≤ C from hc') 1)
    (by positivity : 0 ≤ ε/2/(1+C))).trans (div_mul_cancel₀ _ (by positivity)).le)
  rw [Real.dist_eq] at hsum ⊢
  apply (abs_sub_le _ _ _).trans_lt
  exact (add_lt_add_of_le_of_lt h₁ hsum).trans_eq (add_halves ε)

end Asymptotics.FKMLContact

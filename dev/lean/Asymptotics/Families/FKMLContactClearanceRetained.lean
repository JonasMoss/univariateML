module

public import Asymptotics.Families.FKMLContactFractionalHeight
public import Asymptotics.Families.FKMLContactCriticalEnd
import all Asymptotics.Families.FKMLContactGapSpanFloor
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Right gap control at a fractional FKML endpoint

The empirical pole is either retained or replaced by zero. The
residual at zero bounds the smallest shifted gap away from zero.
A tight displacement then gives a simultaneous relative bound.

## Deviations
The assertion allows the retained fraction to depend on the
probability tolerance.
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

attribute [local instance] poissonLaw_probability

def Retains (d t : ℝ) (Q : ℕ → Ω → Chart) (i : ℕ × Ω) :=
  ∀ j < i.1, d*gap t 1 (1-s.obs j i.2) ≤ gap t 1 (1-s.obs j i.2) + bothShift t (Q i.1 i.2)

private theorem retain {x y d B : ℝ} (hd : 0 < d) (hB : 0 < B)
    (h : d ≤ x+y) (hy : -B ≤ y) : d/(d+B)*x ≤ x+y := by
  rw [div_mul_eq_mul_div,div_le_iff₀ (by positivity)]
  nlinarith

omit [IsProbabilityMeasure P] in
private theorem gaps (ht : t ∈ Ioo (1 / 2 : ℝ) 1) {n : ℕ} {w : Ω}
    (hn : 0 < n) (f : Free) {b B M : ℝ} (hb : 0 < b) (hB : 0 < B)
    (hM : 0 < M)
    (hx : ∀ j < n, b ≤ (n : ℝ) ^ t * (rightGaps s 1 t).obs j w)
    (hhi : |fractionalFit s ht n w| ≤ B)
    (hs : |FKMLMixed.residualAt (rightGaps s 1 t) n w 0| ≤ M) {v : ℝ}
    (hd : |v - gainEnd f (fractionalFit s ht n w)| ≤
      min b ((b⁻¹ + M / (1 / t - 1))⁻¹) / 2)
    (hv : |v - gainEnd f (fractionalFit s ht n w)| ≤ 1) :
    let d := min b ((b⁻¹+M/(1/t-1))⁻¹) / 2
    ∀ j < n, d/(d+(B+1))*((n : ℝ) ^ t * (rightGaps s 1 t).obs j w) ≤
      (n : ℝ) ^ t * (rightGaps s 1 t).obs j w + v := by
  let g := rightGaps s 1 t
  let x := fun j ↦ (n:ℝ)^t*g.obs j w
  let A := 1/t-1
  let C := A*(n:ℝ)/(n:ℝ)^t*(∫ u, u⁻¹ ∂gapLaw t 1)
  let d := min b ((b⁻¹+M/A)⁻¹) / 2
  have hA : 0 < A := sub_pos.mpr (exponent ht).1
  have hd' : 0 < d := by unfold d; positivity
  obtain ⟨hf,hz⟩ := poleFit_spec ⟨by linarith [ht.1],ht.2⟩
    (by constructor <;> norm_num) g hn w
  unfold FKMLMixed.residualAt at hs
  rw [rate] at hs hf hz
  change |PeakControl.slope n x A C 0| ≤ M at hs
  change PeakControl.slope n x A C (fractionalFit s ht n w) = 0 at hz
  have hx' (j) (hj : j < n) : 2*d ≤ x j := by
    rw [show 2*d = min b ((b⁻¹+M/A)⁻¹) by unfold d; ring]
    exact (min_le_left _ _).trans (hx j hj)
  have hz' (j) (hj : j < n) : 2*d ≤ x j + fractionalFit s ht n w := by
    have hs' := hs
    simp only [PeakControl.slope,add_zero] at hs'
    rw [show 2*d = min b ((b⁻¹+M/A)⁻¹) by unfold d; ring]
    exact (min_le_right _ _).trans
      (root_bound hb hA hM hx hf hz hs' j hj)

  intro _ j hj
  apply retain hd' (by positivity)
  · change d ≤ x j + v
    change |v - gainEnd f (fractionalFit s ht n w)| ≤ d at hd
    rcases gainEnd_cases f (fractionalFit s ht n w) with h|h <;> rw [h] at hd <;>
      linarith [(abs_le.mp hd).1,hx' j hj,hz' j hj]
  · rcases gainEnd_cases f (fractionalFit s ht n w) with h|h <;> rw [h] at hv <;>
      linarith [(abs_le.mp hv).1,(abs_le.mp hhi).1]

theorem fractional_retains (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) {D : ℕ × Ω → Prop}
    (hd : ∀ d > (0:ℝ), ∀ᶠ i in highProbability P, Retains s d t Q i → D i) :
    ∀ᶠ i in highProbability P, D i := by
  apply highProbability_of_bounded (FKMLMixed.truth_tight ht
    (by constructor <;> norm_num) (rightGaps s 1 t))
  intro M hM
  apply highProbability_of_bounded
    (boundedInProbability_of_limit ((empirical_joint s ht).continuous_comp continuous_snd))
  intro B hB
  apply away s
  intro p hp
  let b := p^t
  let d := min b ((b⁻¹+M/(1/t-1))⁻¹) / 2
  have hb : 0 < b := rpow_pos_of_pos hp _
  have hA := sub_pos.mpr (exponent ht).1
  have hd' : 0 < d := by unfold d; positivity
  have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hi,highProbability_atTop P (eventually_gt_atTop (0:ℕ)),
    Metric.tendsto_nhds.mp (end_error s ht hm h) (min d 1) (by positivity),
    hd (d/(d+(B+1))) (by positivity)]
    with i hu hn he hd'' hx hhi hs
  have ht₀ : 0 < t := by linarith [ht.1]
  have hx' (j) (hj : j < i.1) : b ≤ (i.1:ℝ)^t*(rightGaps s 1 t).obs j i.2 := by
    have hpos := sub_pos.mpr (hu j).2
    have hv := rpow_le_rpow hp.le (hx j hj) ht₀.le
    rw [mul_rpow (Nat.cast_nonneg _) hpos.le] at hv
    simp only [rightGaps,inside,ite_eq_left (hu j)]
    exact hv.trans (mul_le_mul_of_nonneg_left
      (power_le_gap ht₀ ⟨by norm_num,le_rfl⟩ ⟨hpos.le,sub_lt_self _ (hu j).1⟩) (by positivity))
  simp only [Real.dist_eq,sub_zero,scaledEnd,profileRate,ite_eq_right ht.1.ne',
    empiricalRoot_eq s ht,Function.comp_apply,norm_eq_abs,lt_min_iff] at he hhi hs
  apply hd''
  intro j hj
  have hy := gaps s ht hn f hb hB hM hx' hhi hs he.1.le he.2.le j hj
  simp only [rightGaps,inside,ite_eq_left (hu j)] at hy
  apply le_of_mul_le_mul_left _ (rpow_pos_of_pos (Nat.cast_pos.mpr hn : (0:ℝ) < i.1) t)
  rw [mul_add,mul_left_comm]
  exact hy

theorem window_power {a : ℝ} (ha : a < 1/2) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)^a * logWindow n) atTop (𝓝 0) := by
  apply ((isLittleO_log_rpow_rpow_atTop (1/2) (sub_pos.mpr ha)
    ).tendsto_div_nhds_zero.comp tendsto_natCast_atTop_atTop).congr'
  filter_upwards [eventually_gt_atTop 1] with n hn
  have hn' : 0 < (n:ℝ) := by positivity
  rw [Function.comp_apply,logWindow,Real.sqrt_div (Real.log_nonneg (by exact_mod_cast hn.le)),
    Real.sqrt_eq_rpow,Real.sqrt_eq_rpow,rpow_sub hn']
  field_simp

theorem scaled_fit (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) {a : ℝ} (ha : a < 1/2) :
    Tendsto (fun i ↦ (i.1:ℝ)^a • (Q i.1 i.2 - trueParam 1 t)) (highProbability P) (𝓝 0) := by
  obtain ⟨B,hB,hw⟩ := fit_window s ht hm h
  have hh := ((window_power ha).const_mul B).comp (size_top (P:=P) le_rfl)
  rw [mul_zero] at hh
  apply squeeze_zero_norm' _ hh
  filter_upwards [hw] with i hi
  simp only [norm_smul,Real.norm_eq_abs,abs_of_nonneg (rpow_nonneg (Nat.cast_nonneg _) a),
    Function.comp_apply]
  rw [mul_left_comm B]
  exact mul_le_mul_of_nonneg_left hi (by positivity)

theorem fit_limit (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    Tendsto (fun i ↦ Q i.1 i.2) (highProbability P) (𝓝 (trueParam 1 t)) := by
  rw [← tendsto_sub_nhds_zero_iff]
  simpa using scaled_fit s ht hm h (a:=0) (by norm_num)

private theorem small_shift (ht : t ∈ Ioc (0:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    Tendsto (fun i ↦ (i.1:ℝ)^t * bothShift t (Q i.1 i.2)) (highProbability P) (𝓝 0) := by
  rcases ht.2.eq_or_lt with he|ht'
  · subst t
    rw [Metric.tendsto_nhds]
    intro ε hε
    apply localize (boundedInProbability_of_limit (reference_joint s))
    intro F hl x hx
    have hu := critical_end_limit s hm h hl hx.fst_nhds hx.snd_nhds
    have hz := slower (X:=fun n w ↦ bothShift (1/2) (Q n w))
      (show (1/2:ℝ) ∈ Ico (1/2:ℝ) 1 by constructor <;> norm_num) hl hu
    simp only [sqrt_eq_rpow] at hz
    exact Metric.tendsto_nhds.mp hz _ hε
  have htr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],by linarith⟩
  have hr := scaled_fit s htr hm h ht'
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
    (fit_limit s htr hm h).snd_nhds.snd_nhds
  have hh := (hr.fst_nhds.fst_nhds.const_mul t).add
    (((hr.fst_nhds.snd_nhds.const_mul t).sub hr.snd_nhds.snd_nhds).div hb ht.1.ne')
  simp only [Prod.smul_fst,Prod.smul_snd,Prod.fst_sub,Prod.snd_sub,Prod.fst_zero,Prod.snd_zero,
    smul_eq_mul,Pi.div_apply,trueParam,mul_zero,sub_zero,zero_div,add_zero] at hh
  apply hh.congr'
  filter_upwards [hb.eventually_ne ht.1.ne'] with i hi
  unfold bothShift
  field_simp
  ring

theorem retains (ht : t ∈ Ioo (0:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) {D : ℕ × Ω → Prop}
    (hd : ∀ d > (0:ℝ), ∀ᶠ i in highProbability P, Retains s d t Q i → D i) :
    ∀ᶠ i in highProbability P, D i := by
  rcases le_or_gt t (1/2) with ht'|ht'
  · apply away s
    intro a ha
    have hh := small_shift s ⟨ht.1,ht'⟩ hm h
    have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
      highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
    filter_upwards [hd (1/2) (by norm_num),hi,highProbability_atTop P (eventually_gt_atTop (0:ℕ)),
      hh.eventually (le_mem_nhds (show -(a^t)/2 < 0 by linarith [rpow_pos_of_pos ha t]))] with i hu hp hn he hx
    apply hu
    intro j hj
    have hp₀ := sub_pos.mpr (hp j).2
    have hl := rpow_le_rpow ha.le (hx j hj) ht.1.le
    rw [mul_rpow (Nat.cast_nonneg _) hp₀.le] at hl
    have hy := hl.trans (mul_le_mul_of_nonneg_left
      (power_le_gap ht.1 ⟨by norm_num,le_rfl⟩ ⟨hp₀.le,sub_lt_self _ (hp j).1⟩) (by positivity))
    apply le_of_mul_le_mul_left _ (rpow_pos_of_pos (Nat.cast_pos.mpr hn : (0:ℝ) < i.1) t)
    linarith
  exact fractional_retains s ⟨ht',ht.2⟩ hm h hd

end Clearance
end Asymptotics.FKMLContact

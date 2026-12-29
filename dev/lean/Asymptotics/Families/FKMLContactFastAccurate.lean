module

public import Asymptotics.Families.FKMLContactTripleRelative
public import Asymptotics.Families.FKMLContactFastApprox
import all Asymptotics.Families.FKMLCriticalOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Accuracy of the fast endpoint with scale and location fitted

Issue #142. Conditioning on a bound for the smooth score leaves an
additive term of order √n / n^t. This vanishes for fractional shapes
and remains bounded at the critical shape.
-/

public section
noncomputable section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact.Fast

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

private theorem relative (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q) (ha : Approx s t Q)
    {k R : ℝ} (hk : 0 < k) (hR : 0 < R) :
    ∃ D > (0:ℝ), ∀ᶠ i in highProbability P, ‖normalizedScore s (S t) i.1 i.2‖ ≤ R →
      let z := (i.1:ℝ)^t*tripleShift s t Q i.1 i.2
      let g := rightGaps s 1 t
      let X := residualAt g i.1 i.2 z
      z ∈ FKMLJoint.region t 1 g i.1 i.2 ∧
      |X+shapeNoise s t i.1 i.2| ≤ k*|X-residualAt g i.1 i.2 0| + k + D*√(i.1:ℝ)/(i.1:ℝ)^t := by
  obtain ⟨K,hK,hcoarse⟩ := shape_coarse s ht ha
  obtain ⟨C,hC,hrel⟩ := triple_relative s ht hm h hK k hk
  refine ⟨C*(K*(1+R)),by positivity,?_⟩
  filter_upwards [hcoarse,hrel (K*(1+R)) (by positivity)] with i hi hr hb
  rw [norm_eq_abs] at hb
  exact hr (hi.trans (add_le_add (mul_le_mul_of_nonneg_left (by gcongr) hK.le) le_rfl))

theorem fractional_accurate (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q) (ha : Approx s t Q) (ε : ℝ) (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 ((i.1:ℝ)^t*tripleShift s t Q i.1 i.2) ε := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  apply fractional_of_relative s ht _ ε he
  intro k hk
  apply highProbability_of_bounded (boundedInProbability_of_limit (clt s ht'))
  intro R hR
  obtain ⟨D,_,hD⟩ := relative s ht' hm h ha (half_pos hk) hR
  have hsmall : Tendsto (fun n : ℕ ↦ D*√(n:ℝ)/(n:ℝ)^t) atTop (𝓝 0) := by
    have hd := ((tendsto_rpow_neg_atTop (sub_pos.mpr ht.1)).comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul D
    rw [mul_zero] at hd
    apply hd.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp only [Function.comp_apply,neg_sub,rpow_sub (by positivity : 0 < (n:ℝ)),
      sqrt_eq_rpow,mul_div_assoc]
  filter_upwards [hD,highProbability_atTop P (hsmall.eventually (ge_mem_nhds (half_pos hk)))]
    with i hi hs hb
  refine ⟨(hi hb).1,(hi hb).2.trans ?_⟩
  rw [add_assoc]
  exact add_le_add (mul_le_mul_of_nonneg_right (by linarith) (abs_nonneg _)) (by linarith)

local notation "c" => (1/2:ℝ)

private theorem residual_bound {x y u k R D : ℝ} (hk : 0 < k) (hk' : k ≤ 1/2)
    (hy : |y| ≤ R) (hx : |x+u| ≤ k*|x-y|+k+D) :
    |x| ≤ 2*(|u|+k*R+k+D) := by
  have h := abs_sub (x+u) u
  rw [add_sub_cancel_right] at h
  have h' := mul_le_mul_of_nonneg_left ((abs_sub x y).trans (add_le_add le_rfl hy)) hk.le
  linarith only [h,h',hx,mul_le_mul_of_nonneg_right hk' (abs_nonneg x)]

theorem critical_accurate (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c locScaleOpposite Q) (ha : Approx s c Q) :
    TendstoInMeasure P (fun n w ↦ criticalRate n * tripleShift s c Q n w -
      reference (rightGaps s 1 c) n w) atTop (fun _ ↦ 0) := by
  let H := tripleShift s c Q
  have ht : c ∈ Ico c 1 := ⟨le_rfl,by norm_num⟩
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  let g := rightGaps s 1 c
  suffices ∀ᶠ i in highProbability P,
      |criticalRate i.1 * H i.1 i.2 - reference g i.1 i.2| < δ by
    simpa only [norm_eq_abs,sub_zero,not_lt] using highProbability_iff.mp this
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  apply highProbability_of_bounded (boundedInProbability_of_limit (reference_limit g hr))
  intro R hR
  apply highProbability_of_bounded (noise_tight (fromSide s true) (t:=c) rfl)
  intro B hB
  let k := min (1/2) (δ/128/R)
  have hk : 0 < k := by unfold k; positivity
  have hkR := (le_div_iff₀ hR).mp (show k ≤ δ/128/R from min_le_right _ _)
  apply highProbability_of_bounded (boundedInProbability_of_limit (clt s ht))
  intro M hM
  obtain ⟨D,_,hD⟩ := relative s ht hm h ha hk hM
  filter_upwards [hD,global_loss g hr hδ one_pos,FKMLCritical.window g hr one_pos one_pos,
    highProbability_atTop P (eventually_gt_atTop 1),
    highProbability_atTop P (factor_limit.eventually (eventually_ge_atTop 1)),
    highProbability_atTop P (factor_limit.eventually (eventually_ge_atTop ((B+k+D)/(δ/128))))]
    with i hi hl hw hn hf hb hm' hu hg
  obtain ⟨hreg,hrel⟩ := hi hm'
  have hn' : 0 < (i.1:ℝ) := by exact_mod_cast (show 0 < i.1 by omega)
  rw [← sqrt_eq_rpow,mul_div_cancel_right₀ _ (sqrt_pos_of_pos hn').ne',sqrt_eq_rpow] at hrel
  rw [norm_eq_abs] at hg hu
  have hf0 : 0 < factor i.1 := by linarith
  let z := (i.1:ℝ)^c * H i.1 i.2
  have hy : |residualAt g i.1 i.2 0| ≤ factor i.1*R := by
    rw [score_units g hn,abs_mul,abs_of_pos hf0]
    exact mul_le_mul_of_nonneg_left hg hf0.le
  have hx := residual_bound hk (min_le_left _ _) hy hrel
  change |shapeNoise s c i.1 i.2| ≤ B at hu
  have hx' : |-residualAt g i.1 i.2 z| ≤ δ/32*factor i.1 := by
    rw [abs_neg]
    apply hx.trans
    linarith only [hu,(div_le_iff₀ (by positivity : 0 < δ/128)).mp hb,
      mul_le_mul_of_nonneg_right hkR hf0.le]
  have hz : factor i.1*z = criticalRate i.1*H i.1 i.2 := by
    unfold z
    rw [← mul_assoc,← rate, (units hn).2]
  rw [← hz]
  exact stationary_close g hn hR hδ hk (min_le_left _ _) (by linarith) hf hg hx'
    hreg (D:=0) (by ring) (fun _ _ _ ↦ by rw [mul_zero]; positivity)
    (hw 0 (by norm_num)).1 hl.1 hl.2.2

end Asymptotics.FKMLContact.Fast

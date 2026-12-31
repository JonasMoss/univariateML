module

public import Asymptotics.Families.FKMLContactRegularFaceWeight
public import Asymptotics.Families.FKMLContactRegularFaceSample
public import Asymptotics.Families.FKMLContactVectorGain
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Summable directional errors in the regular contact experiment

Use the original uniforms in both envelopes. The quadratic errors
are summable and the contribution of the replaced minimum to the
linear term vanishes uniformly for bounded root-n steps.

## Deviations
The result concerns the regular opposite endpoint at a fixed contact.
All observation shifts must be nonnegative and at most R/n.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {R ε : ℝ}

def logs (n : ℕ) := 1 + 2 * log (n : ℝ)

private theorem log_small : Tendsto (fun n : ℕ ↦ logs n ^ 2 / √(n : ℝ)) atTop (𝓝 0) := by
  have ht := (isLittleO_log_rpow_rpow_atTop (2 : ℝ) (by norm_num : (0 : ℝ) < 1/2)
    ).tendsto_div_nhds_zero.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  refine squeeze_zero' (Eventually.of_forall fun _ ↦ by positivity) ?_ (by
    simpa using ht.const_mul 9)
  filter_upwards [(tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))).eventually
    (eventually_ge_atTop 1)] with n hn
  change 1 ≤ log (n : ℝ) at hn
  simp only [logs, sqrt_eq_rpow, ← mul_div_assoc, one_div]
  apply div_le_div_of_nonneg_right _ (by positivity)
  nlinarith

def Controlled (t : ℝ) (n : ℕ) (u : ℕ → ℝ) (x d : V) (B ε : ℝ) :=
  (∀ i < n, HasDerivAt (fun c : ℝ ↦ entry t (u i) (x + c • d)) (rate t (u i) x d) 0) ∧
  (∀ i < n, u i ≤ margin n → |rate t (u i) x d| ≤ ε) ∧
  shiftedSum t n u x + (∑ i ∈ Finset.range n, rate t (u i) x d) ≤
    shiftedSum t n u (x + d) + B * (n : ℝ) * ‖d‖ ^ 2

private theorem log_window (hR : 0 < R) :
    Tendsto (fun n : ℕ ↦ R / √(n : ℝ) * logs n) atTop (𝓝 0) := by
  have ht := window_log.const_mul R
  rw [mul_zero] at ht
  apply squeeze_zero' _ _ ht
  · filter_upwards [eventually_ge_atTop (1 : ℕ)] with n hn
    have hh := log_nonneg (show 1 ≤ (n : ℝ) by exact_mod_cast hn)
    unfold logs
    positivity
  filter_upwards [trial_window hR, eventually_ge_atTop (1 : ℕ)] with n hr hn
  have hh := log_nonneg (show 1 ≤ (n : ℝ) by exact_mod_cast hn)
  rw [← mul_assoc]
  exact mul_le_mul_of_nonneg_right hr (by unfold logs; positivity)

set_option maxHeartbeats 1500000 in
omit [IsProbabilityMeasure P] in
theorem control (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) (hR : 0 < R) :
    ∃ B > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ (n : ℕ) in atTop,
    ∀ m ∈ Icc 0 (R / (n : ℝ)), ∀ u, Regular.Perturbed (fun i ↦ s.obs i w) u t m n →
      (∀ (i : ℕ), i < n → (n : ℝ) ^ (-2 : ℝ) ≤ u i) → ∀ x d : V, ‖x‖ ≤ R / √(n : ℝ) →
      ‖d‖ ≤ R / √(n : ℝ) → Vector.shifted t x ∈ domain → Vector.shifted t (x + d) ∈ domain →
      Controlled t n u x d B ε := by
  obtain ⟨L, hL, a, ha, hl⟩ := left_estimate t
  obtain ⟨K, hK, b, hb, hr⟩ := right_estimate t
  obtain ⟨W, hm, hi, c, hc, hw⟩ := weights
    ⟨lt_min ha one_pos, min_le_right a 1⟩ ht
  let M := 8 * K + 181 * K ^ 2
  let Y := fun p : ℝ ↦ 1 + 2 * |log p| + 2 * |log (1 + R)|
  let A := fun p ↦ L * (Y p) ^ 2 + M * W p ^ 2
  have hy : MemLp Y 2 unitLaw :=
    ((memLp_const _).add (FKMLJoint.log_memLp.abs.const_mul 2)).add (memLp_const _)
  have hA : Integrable A unitLaw :=
    (hy.integrable_sq.const_mul L).add (hi.integrable_sq.const_mul M)
  have hma : Measurable A := by unfold A Y; fun_prop
  let B := |∫ p, A p ∂unitLaw| + 1
  have hB : (∫ p, A p ∂unitLaw) < B := (le_abs_self _).trans_lt (lt_add_one _)
  let C := 4 + K
  have hC : 0 < C := by unfold C; positivity
  have hs := maximum_small s hm hi (by positivity : 0 < (1 / 100) / (C * R))
  have hn := (tendsto_const_nhds (x := R)).div_atTop
    (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ)))
  refine ⟨B, by unfold B; positivity, fun ε he ↦ ?_⟩
  have hlog := log_small.const_mul (L * R)
  rw [mul_zero] at hlog
  filter_upwards [s.empiricalMean_tendsto_ae hma hA, hs] with w hav hmax
  filter_upwards [hav.eventually_lt_const hB, hmax, hn.eventually_lt_const (lt_min hb hc),
    (log_window hR).eventually_lt_const (half_pos ha), hlog.eventually_lt_const he,
    margin_small.eventually_lt_const ha, eventually_gt_atTop 0] with n hsum hh hn' hln he' ha' hn₀
  intro m hm' u hu hmin x d hx hd hq hq'
  have hn0 : 0 < (n : ℝ) := by positivity
  have hN : 0 < √(n : ℝ) := by positivity
  have hM : 0 ≤ M := by unfold M; positivity
  have left (i : ℕ) (hi' : i < n) (ha₀ : u i < a) :
      Estimate t (u i) x d (L * (1 + |log (u i)|) ^ 2) := by
    obtain ⟨hp, hu', _, _, hd'⟩ := hu i hi'
    obtain ⟨hu₀, hb', _⟩ := shifted_log hR hn₀ hp hu' (hmin i hi') (hd'.trans hm'.2)
    apply hl _ ⟨hu₀, hu'.2⟩ ha₀
    · apply (mul_le_mul hx (add_le_add_right hb' 1) (by positivity) (by positivity)).trans_lt
      exact hln.trans (half_lt_self ha)
    have ht' := mul_le_mul ((norm_add_le _ _).trans (add_le_add hx hd))
      (add_le_add_right hb' 1) (by positivity) (by positivity)
    apply ht'.trans_lt
    unfold logs at hln
    linarith
  have point (i : ℕ) (hi' : i < n) : Estimate t (u i) x d (A (s.obs i w)) := by
    obtain ⟨hp, hu', _, hu₁, hd'⟩ := hu i hi'
    obtain ⟨hu₀, _, hb'⟩ := shifted_log hR hn₀ hp hu' (hmin i hi') (hd'.trans hm'.2)
    by_cases hz : u i < a
    · apply (left i hi' hz).mono
      apply le_trans _ (le_add_of_nonneg_right (mul_nonneg hM (sq_nonneg _)))
      exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity)
        (by unfold Y; linarith : 1 + |log (u i)| ≤ Y (s.obs i w)) 2) hL.le
    apply Estimate.mono _ (le_add_of_nonneg_left (by positivity : 0 ≤ L * Y (s.obs i w) ^ 2))
    obtain ⟨hw₁, hw₂⟩ := hw _ hp
    have hv : 0 ≤ W (s.obs i w) := zero_le_one.trans hw₁
    have hsmall : C * (R / √(n : ℝ)) * W (s.obs i w) ≤ 1 / 100 := by
      have h := (le_abs_self _).trans (hh i hi').le
      rw [div_mul_eq_mul_div, le_div_iff₀ (by positivity)] at h
      rw [← mul_div_assoc, div_mul_eq_mul_div, div_le_iff₀ hN]
      linarith
    have hm₀ : 4 * ‖x‖ * W (s.obs i w) ≤ 1 / 100 :=
      (mul_le_mul_of_nonneg_right (mul_le_mul (by unfold C; linarith : 4 ≤ C)
        hx (norm_nonneg _) hC.le) hv).trans hsmall
    have hm₁ : K * ‖d‖ * W (s.obs i w) ≤ 1 / 100 :=
      (mul_le_mul_of_nonneg_right (mul_le_mul (by unfold C; linarith : K ≤ C)
        hd (norm_nonneg _) hC.le) hv).trans hsmall
    obtain ⟨hs₀, hs₁⟩ := lt_min_iff.mp hn'
    exact hr _ _ hw₁ x d (hx.trans hs₀.le) (hd.trans hs₀.le) hq hq'.1
      (hw₂ _ ⟨hu₀, hu'.2⟩ hu₁ ((min_le_left _ _).trans (not_lt.mp hz))
        x (hx.trans hs₁.le) hq hm₀) hm₁
  refine ⟨fun i hi ↦ (point i hi).1, ?_, ?_⟩
  · intro i hi hmi
    obtain ⟨hp, hu', _, _, hd'⟩ := hu i hi
    have hb' := (shifted_log hR hn₀ hp hu' (hmin i hi) (hd'.trans hm'.2)).2.1
    apply (left i hi (hmi.trans_lt ha')).2.1.trans
    have hle : 1 + |log (u i)| ≤ logs n := add_le_add_right hb' _
    apply (mul_le_mul (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) hle 2)
      hL.le) hd (norm_nonneg _) (by positivity)).trans
    exact le_trans (le_of_eq (by ring)) he'.le
  have hs' (i : ℕ) (hi : i ∈ Finset.range n) :
      entry t (u i) x + rate t (u i) x d ≤ entry t (u i) (x + d) + A (s.obs i w) * ‖d‖ ^ 2 := by
    linarith only [(abs_le.mp (point i (Finset.mem_range.mp hi)).2.2).1]
  have hy' := Finset.sum_le_sum hs'
  rw [Finset.sum_add_distrib, Finset.sum_add_distrib, ← Finset.sum_mul] at hy'
  rw [empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ hn0] at hsum
  exact hy'.trans (add_le_add le_rfl (mul_le_mul_of_nonneg_right
    (hsum.le.trans_eq (mul_comm _ _)) (sq_nonneg _)))

end RegularFace
end Asymptotics.FKMLContact

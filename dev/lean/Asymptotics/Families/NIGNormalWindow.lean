module

public import Asymptotics.Families.NIGNormalClosed
public import Asymptotics.Families.NIGNormalStraightInverse
public import Asymptotics.Families.NIGNormalLLN
import Mathlib.Tactic

set_option linter.style.header false

/-! # Closed local likelihood windows at Gaussian truth

Use the reciprocal Bessel argument to extend the log correction
continuously to zero shape. The sample moment bound keeps each
observation strictly inside support on every fixed local window.

## Deviations

The continuity assertion concerns the closed half ball. Only points
with positive shape are asserted to have finite physical parameters.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIGBessel
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision NIGBoundaryNormalSeam

private theorem correction_cont {z : ℝ} (hz : 0 ≤ z) :
    ContinuousWithinAt (fun t : ℝ ↦ log (normalized t⁻¹)) (Ici 0) z := by
  rcases hz.eq_or_lt with rfl | hp
  · rw [← continuousWithinAt_Ioi_iff_Ici]
    have ht := (normalized_tendsto_one.comp (tendsto_inv_nhdsGT_zero (𝕜 := ℝ))).log
      (by norm_num)
    simpa [ContinuousWithinAt,Function.comp_def,normalized] using ht
  have hi := inv_pos.mpr hp
  have hn : ContinuousAt normalized z⁻¹ :=
    (scaled_hasDerivAt hi).continuousAt.div (by fun_prop) (by positivity)
  have hm : ContinuousAt (fun t : ℝ ↦ log (normalized t⁻¹)) z :=
    (hn.log (zero_lt_one.trans_le (normalized_bounds hi).1).ne').comp
      (continuousAt_id.inv₀ hp.ne')
  exact hm.continuousWithinAt

private noncomputable def std (x : ℝ) (u : V) := (x-u 0)/sqrt (1+u 1)

private theorem closedLog_eq {v : V} (x : ℝ) (hb : 0 ≤ v 3) :
    closedLog v x =
      -log (2*π)/2 - 3*log (D (v 2) (v 3) (std x v))/4 -
      (std x v)^2/(sqrt (D (v 2) (v 3) (std x v))+1+v 2*std x v) +
      log (normalized (v 3 / sqrt (D (v 2) (v 3) (std x v)))⁻¹) - log (1+v 1)/2 := by
  rcases hb.eq_or_lt with he | hp
  · simp [closedLog,he.symm,proxy,smoothSecond,smoothLog,std,normalized]
  rw [closedLog,ite_eq_right hp.ne',actual,log_density_chart hp,inv_div]
  rfl

theorem closedLog_continuous {u : V} {x : ℝ} (hv : 0 < 1 + u 1) (hb : 0 ≤ u 3)
    (hp : 0 < 1 + u 2 * ((x - u 0) / sqrt (1 + u 1))) :
    ContinuousWithinAt (fun v ↦ closedLog v x) {v : V | 0 ≤ v 3} u := by
  let d (v : V) := D (v 2) (v 3) (std x v)
  have hd : 0 < d u := add_pos_of_pos_of_nonneg (sq_pos_of_pos hp) (mul_nonneg hb (sq_nonneg _))
  have he : 0 < sqrt (d u) + 1 + u 2 * std x u := by
    rw [add_assoc]
    exact add_pos (sqrt_pos.mpr hd) hp
  have hs : ContinuousAt (std x) u := by unfold std; fun_prop (disch := positivity)
  have hc : ContinuousAt d u := by unfold d D; fun_prop
  have hmain : ContinuousAt (fun v : V ↦ -log (2*π)/2 - 3*log (d v)/4 -
      (std x v)^2/(sqrt (d v)+1+v 2*std x v)) u := by
    fun_prop (disch := first | exact he.ne' | positivity)
  have hz : ContinuousAt (fun v : V ↦ v 3 / sqrt (d v)) u := by fun_prop (disch := positivity)
  have ht := (correction_cont (div_nonneg hb (sqrt_nonneg (d u)))).comp
    (f := fun v : V ↦ v 3 / sqrt (d v))
    (hz.continuousWithinAt (s := {v : V | 0 ≤ v 3})) (fun v hv ↦ div_nonneg hv (sqrt_nonneg _))
  have hf : ContinuousAt (fun v : V ↦ log (1+v 1)/2) u := by fun_prop (disch := positivity)
  exact ((hmain.continuousWithinAt.add ht).sub hf.continuousWithinAt).congr
    (fun _ hi ↦ closedLog_eq x hi) (closedLog_eq x hb)

private theorem chart_window (m : Mask) :
    ∃ C > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ u : V, ‖u‖ < δ → 0 ≤ u 3 →
      ContinuousAt (chart m) u ∧ ‖chart m u‖ ≤ C * ‖u‖ ∧
      chart m u ∈ closure (coords '' trials m) ∧ 0 < 1 + chart m u 1 ∧
      (0 < u 3 → ∃ p ∈ trials m, coords p = chart m u) := by
  have hc := chart_smooth m
  obtain ⟨C,hC,hb⟩ := (hc.differentiableAt (by norm_num)).isBigO_sub.exists_pos
  have hv : ∀ᶠ u in 𝓝 (0 : V), 0 < 1 + chart m u 1 :=
    (continuousAt_const.add ((EuclideanSpace.proj (𝕜 := ℝ) 1).continuous.continuousAt.comp
      hc.continuousAt)).eventually (lt_mem_nhds (by simp [chart_zero]))
  obtain ⟨δ,hδ,hu⟩ := Metric.eventually_nhds_iff.mp
    (((hc.eventually (by simp)).and hb.bound).and (hv.and (accessible m).eventually_nhds))
  refine ⟨C,hC,δ,hδ,?_⟩
  intro u hd hp
  obtain ⟨⟨hs,hk⟩,hv,ha⟩ := hu (by simpa using hd : dist u 0 < δ)
  refine ⟨hs.continuousAt,by simpa only [chart_zero,sub_zero] using hk,?_,hv,ha.self_of_nhds⟩
  let e : V := WithLp.toLp 2 ![0,0,0,1]
  have ht : Tendsto (fun t : ℝ ↦ u + t • e) (𝓝[>] 0) (𝓝 u) := by
    simpa using (tendsto_const_nhds (x := u)).add
      ((show Tendsto id (𝓝[>] (0 : ℝ)) (𝓝 0) from
        tendsto_nhdsWithin_of_tendsto_nhds tendsto_id).smul
        (tendsto_const_nhds (x := e)))
  apply mem_closure_of_tendsto (hs.continuousAt.tendsto.comp ht)
  filter_upwards [ht.eventually ha,self_mem_nhdsWithin] with t ha ht
  exact ha (by simpa [e] using add_pos_of_nonneg_of_pos hp (show 0 < t from ht))

private theorem inside {u : V} {x : ℝ} (hk : ‖u‖ * (1 + |x|) ^ 2 ≤ 1 / 4) :
    0 < 1 + u 2 * ((x - u 0) / sqrt (1 + u 1)) := by
  have hn : ‖u‖ ≤ 1 / 4 :=
    (le_mul_of_one_le_right (norm_nonneg u) (one_le_pow₀ (by simp))).trans hk
  have hc (i : Fin 4) : |u i| ≤ ‖u‖ := PiLp.norm_apply_le u i
  have hv : 1 / 2 ≤ sqrt (1+u 1) := by
    apply Real.le_sqrt_of_sq_le
    linarith [(abs_le.mp (hc 1)).1]
  have hp : 0 < sqrt (1+u 1) := by linarith
  have hx : |x-u 0| ≤ (1+|x|)^2 := by
    refine (abs_sub _ _).trans ?_
    nlinarith [hc 0,abs_nonneg x]
  have hb : |u 2 * ((x-u 0)/sqrt (1+u 1))| ≤ 1 / 2 := by
    rw [← mul_div_assoc,abs_div,abs_mul,abs_of_pos hp]
    apply (div_le_iff₀ hp).mpr
    exact (mul_le_mul (hc 2) hx (abs_nonneg _) (norm_nonneg u)).trans
      (hk.trans (by linarith))
  linarith [(abs_le.mp hb).1]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem window (m : Mask) (s : IIDSample P (gaussianReal 0 1)) {R : ℝ} (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ContinuousOn (value m s n ω) {v : V | ‖v‖ ≤ R ∧ 0 ≤ v 3} ∧
      ∀ v : V, ‖v‖ ≤ R → 0 ≤ v 3 →
        let u := chart m ((√(n:ℝ))⁻¹ • v)
        u ∈ closure (coords '' trials m) ∧ 0 < 1 + u 1 ∧
        (∀ i < n, 0 < 1 + u 2 * ((s.obs i ω - u 0) / sqrt (1 + u 1))) ∧
        (0 < v 3 → ∃ p ∈ trials m, coords p = u) := by
  obtain ⟨C,hC,δ,hδ,hu⟩ := chart_window m
  have ht : Tendsto (fun n : ℕ ↦ R * (√(n : ℝ))⁻¹) atTop (𝓝 0) := by
    simpa using ((Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop.const_mul R)
  filter_upwards [sample_window s (mul_pos hC hR) (by norm_num : (0 : ℝ) < 1/4)] with ω hw
  filter_upwards [hw,ht.eventually_lt_const hδ,eventually_gt_atTop 0] with n hw ht hn
  let f (v : V) := chart m ((√(n:ℝ))⁻¹ • v)
  have hpos : 0 < (√(n:ℝ))⁻¹ := by positivity
  have hf (v : V) (hr : ‖v‖ ≤ R) (hb : 0 ≤ v 3) :
      ContinuousAt f v ∧ f v ∈ closure (coords '' trials m) ∧ 0 < 1 + f v 1 ∧
      (∀ i < n, 0 < 1 + f v 2 * ((s.obs i ω - f v 0) / sqrt (1 + f v 1))) ∧
      (0 < v 3 → ∃ p ∈ trials m, coords p = f v) := by
    have hb' : ‖(√(n:ℝ))⁻¹ • v‖ ≤ R * (√(n:ℝ))⁻¹ := by
      rw [norm_smul,norm_of_nonneg hpos.le,mul_comm R]
      gcongr
    obtain ⟨hc,hk,hm,hv,ha⟩ := hu _ (hb'.trans_lt ht) (mul_nonneg hpos.le hb)
    refine ⟨hc.comp (f := fun w : V ↦ (√(n:ℝ))⁻¹ • w) (by fun_prop),hm,hv,?_,
      fun he ↦ ha (mul_pos hpos he)⟩
    intro i hi
    apply inside
    apply le_trans _ (hw i hi).le
    have hd := hk.trans (mul_le_mul_of_nonneg_left hb' hC.le)
    rw [← mul_assoc] at hd
    exact mul_le_mul_of_nonneg_right hd (sq_nonneg _)
  refine ⟨?_,fun v hr hb ↦ (hf v hr hb).2⟩
  unfold value
  apply continuousOn_finsetSum
  intro i hi v hv
  obtain ⟨hc,_,hu,hp,_⟩ := hf v hv.1 hv.2
  have hm (w : V) (hw : 0 ≤ w 3) : 0 ≤ f w 3 := by
    rw [show f w = _ from rfl,chart_shape]
    exact mul_nonneg hpos.le hw
  exact ((closedLog_continuous hu (hm v hv.2) (hp i (Finset.mem_range.mp hi))).comp
    (f := f) (s := {v : V | ‖v‖ ≤ R ∧ 0 ≤ v 3}) hc.continuousWithinAt
      (fun w hw ↦ hm w hw.2)).sub continuousWithinAt_const

end Asymptotics.NIGNormalFit

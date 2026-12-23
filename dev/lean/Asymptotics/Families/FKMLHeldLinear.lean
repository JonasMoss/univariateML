module

public import Asymptotics.Families.FKMLHeldGeometry
public import Asymptotics.Families.FKMLProfileLinear
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape linearization with a moving tangent direction

The fitted shape score vanishes along the fitted tangent. Its projection
onto the limiting tangent is controlled by the distance between directions.
Tightness of the central score lets us absorb the remaining relative error.

## Deviations
The shape expansion, tangent stationarity and asymptotic geometry are inputs.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology RealInnerProductSpace Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLProfile
namespace Asymptotics.FKMLHeld

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Q : ℕ → Ω → Chart} {d : Pair}

private theorem moving_bound (A I : V →L[ℝ] V) {Y Z F : V} {R δ ε : ℝ}
    (hR : ‖Z‖ ≤ R) (hδ : 0 < δ) (hε : 0 < ε) (hε' : ε ≤ 1)
    (hg : ‖Y - A (I Y)‖ < ε) (he : ‖F - (Z - I Y)‖ ≤ ε * (1 + ‖Y‖))
    (hs : ‖A F‖ ≤ ε * ‖F‖)
    (hsmall : ε * (2 + ‖A‖ + R + ‖I‖) * (1 + ‖A‖ * R + δ) < δ) :
    ‖Y - A Z‖ < δ := by
  have hr := (norm_nonneg Z).trans hR
  have hf : ‖F‖ ≤ (1 + ‖Y‖) + (R + ‖I‖ * ‖Y‖) := by
    refine (norm_le_norm_sub_add F (Z-I Y)).trans (add_le_add ?_ ?_)
    · exact he.trans (mul_le_of_le_one_left (by positivity) hε')
    · exact (norm_sub_le _ _).trans (add_le_add hR (I.le_opNorm _))
  have hp := (A.le_opNorm _).trans (mul_le_mul_of_nonneg_left he (norm_nonneg A))
  have hm : ‖A Z - A (I Y)‖ ≤ ‖A F‖ + ‖A‖ * (ε * (1 + ‖Y‖)) := by
    rw [map_sub,map_sub] at hp
    have h := norm_le_norm_sub_add (A Z - A (I Y)) (A F)
    rw [norm_sub_rev (A Z - A (I Y))] at h
    exact h.trans ((add_le_add hp le_rfl).trans_eq (add_comm _ _))
  let c := ε * (2 + ‖A‖ + R + ‖I‖)
  have hc : 0 ≤ c := by unfold c; positivity
  have hc' : c < 1 := by
    by_contra! h
    exact hsmall.not_ge (le_trans (by linarith [mul_nonneg (norm_nonneg A) hr] :
      δ ≤ 1 + ‖A‖ * R + δ) (le_mul_of_one_le_left (by positivity) h))
  have hb : ‖Y - A Z‖ ≤ c * (1 + ‖Y‖) := by
    have h := norm_sub_le_norm_sub_add_norm_sub Y (A (I Y)) (A Z)
    rw [norm_sub_rev (A (I Y))] at h
    unfold c
    linarith only [h,hg,hm,hs,mul_le_mul_of_nonneg_left hf hε.le,
      mul_nonneg hε.le (norm_nonneg Y),mul_nonneg hε.le (norm_nonneg I),
      mul_nonneg (mul_nonneg hε.le hr) (norm_nonneg Y)]
  have hy := (norm_le_norm_sub_add Y (A Z)).trans
    (add_le_add le_rfl ((A.le_opNorm Z).trans (mul_le_mul_of_nonneg_left hR (norm_nonneg A))))
  change c * (1 + ‖A‖ * R + δ) < δ at hsmall
  by_contra! h
  nlinarith [mul_le_mul_of_nonneg_left hy hc,mul_nonneg
    (sub_nonneg.mpr hc'.le) (sub_nonneg.mpr h)]

theorem linearize_zero (s : IIDSample P unitLaw) (_ht : t ∈ Frac) (_hr : r ∈ Frac)
    (hg : Geometry P t r Q 0) :
    TendstoInMeasure P (fun n w ↦ fluctuation t r Q n w -
      projectScore t r 0 (op (info t r) (normalizedScore s (influence t r) n w))) atTop
      (fun _ ↦ 0) := by
  simpa only [Geometry,project_fixed] using hg

theorem linearize [IsProbabilityMeasure P] (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (hr : r ∈ Frac) (hg : Geometry P t r Q d) (he : ScoreExpansion s t r Q)
    {D : ℕ → Ω → Pair}
    (hd : Tendsto (fun i ↦ D i.1 i.2) (highProbability P) (𝓝 d))
    (hs : ∀ᶠ i in highProbability P, ⟪vec (∑ j ∈ Finset.range i.1,
      fittedScore t r (toChart t r (Q i.1 i.2)) (s.obs j i.2)), vec (D i.1 i.2)⟫ = 0) :
    TendstoInMeasure P (fun n w ↦ fluctuation t r Q n w -
      projectScore t r d (op (info t r) (normalizedScore s (influence t r) n w))) atTop
      (fun _ ↦ 0) := by
  by_cases hz : d = 0
  · subst d
    exact linearize_zero s ht hr hg
  let A := projectScore t r d
  let I := op (info t r)
  let b := (⟪I (vec d),vec d⟫)⁻¹ • vec d
  have hv : Continuous vec := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i <;> simp [continuous_fst,continuous_snd]
  have hm : Tendsto (fun i ↦ ‖vec d - vec (D i.1 i.2)‖ * ‖b‖)
      (highProbability P) (𝓝 0) := by
    simpa using
      ((tendsto_const_nhds (x := vec d)).sub (hv.continuousAt.tendsto.comp hd)).norm.mul_const ‖b‖
  have hgt := highProbability_tendsto (show Consistent P (fun n w ↦ fluctuation t r Q n w -
    A (I (fluctuation t r Q n w))) 0 from hg)
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices hh : ∀ᶠ i in highProbability P, ‖fluctuation t r Q i.1 i.2 -
      A (I (normalizedScore s (influence t r) i.1 i.2))‖ < δ by
    simpa only [sub_zero,not_lt] using highProbability_iff.mp hh
  apply highProbability_of_bounded (boundedInProbability_of_limit
    ((influence_clt s ht hr).continuous_comp I.continuous))
  intro R hR
  have hc : ContinuousAt (fun ε : ℝ ↦ ε * (2 + ‖A‖ + R + ‖I‖) *
      (1 + ‖A‖ * R + δ)) 0 := by fun_prop
  obtain ⟨ε,hε,h1,hsmall⟩ := ((show ∀ᶠ x in 𝓝[>] (0:ℝ), 0 < x from self_mem_nhdsWithin).and
    (mem_nhdsWithin_of_mem_nhds ((gt_mem_nhds zero_lt_one).and (hc (Iio_mem_nhds
      (show 0 * (2 + ‖A‖ + R + ‖I‖) * (1 + ‖A‖ * R + δ) < δ by simpa using hδ)))))).exists
  filter_upwards [he ε hε,hs,hm.eventually (gt_mem_nhds hε),Metric.tendsto_nhds.mp hgt ε hε]
    with i hi hsi hmi hgi
  intro hri
  change ‖I (normalizedScore s (influence t r) i.1 i.2)‖ ≤ R at hri
  unfold I at hri ⊢
  rw [influence_eq,info_inverse ht hr] at hri ⊢
  have hfit := hi 1 ⟨zero_le_one,le_rfl⟩
  rw [shapePath_one,one_smul] at hfit
  rw [dist_zero_right] at hgi
  refine moving_bound A I hri hδ hε (le_of_lt h1) hgi hfit ?_ hsmall
  let F := (Real.sqrt (i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1,
    fittedScore t r (toChart t r (Q i.1 i.2)) (s.obs j i.2))
  have h0 : ⟪F,vec (D i.1 i.2)⟫ = 0 := by unfold F; rw [real_inner_smul_left,hsi,mul_zero]
  have hf : A F = ⟪F,vec d - vec (D i.1 i.2)⟫ • b := by
    rw [inner_sub_right,h0,sub_zero]
    unfold A b
    rw [project_apply,div_eq_mul_inv,mul_smul]
  change ‖A F‖ ≤ ε * ‖F‖
  rw [hf,norm_smul,Real.norm_eq_abs]
  refine (mul_le_mul_of_nonneg_right (abs_real_inner_le_norm _ _) (norm_nonneg b)).trans ?_
  rw [mul_assoc,mul_comm ‖F‖]
  exact mul_le_mul_of_nonneg_right (le_of_lt hmi) (norm_nonneg F)

end Asymptotics.FKMLHeld

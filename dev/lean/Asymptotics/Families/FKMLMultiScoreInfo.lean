module

public import Asymptotics.Families.FKMLMultiScoreLeft
public import Asymptotics.Families.FKMLPivotInfo
import all Asymptotics.Families.FKMLPivotInfo
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fisher curvature on mixed FKML endpoint slices

## Deviations
Issue #114. We take limits of the Hessian integrated over compact
subintervals, restricted to the tangent of the fractional endpoint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {t : ℝ}

def multiInfo (t r : ℝ) (v : V) :=
  ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3) (info t r) v, v⟫

theorem multiInfo_eq_closed {r : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (v : V) :
    multiInfo t r v = ∫ p, ⟪score t r p, v⟫ ^ 2 ∂unitLaw := by
  have hm := moments_closed ht hr
  have h : Measurable (fun p ↦ ⟪score t r p, v⟫) := (show Continuous (fun w : V ↦ ⟪w, v⟫) from
    continuous_id.inner continuous_const).measurable.comp (measurable_score t r)
  rw [multiInfo, ← hm.variance v, ProbabilityTheory.variance_eq_integral h.aemeasurable]
  simp [hm.centered v]

theorem multiInfo_eq {r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (v : V) :
    multiInfo t r v = ∫ p, ⟪score t r p, v⟫ ^ 2 ∂unitLaw :=
  multiInfo_eq_closed ⟨ht.1.le, ht.2⟩ hr v

theorem multi_information_closed (v : V) (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun d ↦ ⟪centerMean q (core d) (multiAxis q.2.1 v), multiAxis q.2.1 v⟫)
      (𝓝[>] 0) (𝓝 (-multiInfo q.2.1 q.2.2 v)) := by
  let J := fun p ↦ ⟪score q.2.1 q.2.2 p, v⟫ ^ 2
  have hi : Integrable J unitLaw := ((moments_closed ht hr).square_integrable v).integrable_sq
  have hj : Tendsto (fun d ↦ ∫ p, (core d).indicator J p ∂unitLaw)
      (𝓝[>] 0) (𝓝 (∫ p, J p ∂unitLaw)) := by
    refine tendsto_integral_filter_of_dominated_convergence (fun p ↦ ‖J p‖)
      (.of_forall fun d ↦ (hi.indicator measurableSet_Icc).aestronglyMeasurable) ?_ hi.norm ?_
    · filter_upwards [] with d
      filter_upwards [] with p
      exact norm_indicator_le_norm_self _ _
    filter_upwards [show ∀ᵐ p ∂unitLaw, p ∈ Ioo (0 : ℝ) 1 from
      ae_restrict_mem measurableSet_Ioo] with p hp
    apply tendsto_const_nhds.congr'
    filter_upwards [Ioo_mem_nhdsGT hp.1, Ioo_mem_nhdsGT (sub_pos.mpr hp.2)] with d hd hd'
    exact (indicator_of_mem (show p ∈ core d from ⟨hd.2.le, by linarith [hd'.2]⟩) J).symm
  have hc : Tendsto (fun d : ℝ ↦ 1 - d) (𝓝[>] 0) (𝓝[<] 1) := by
    rw [tendsto_nhdsWithin_iff]
    constructor
    · simpa using ((show Continuous (fun d : ℝ ↦ 1 - d) by fun_prop).continuousAt
        (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
    filter_upwards [self_mem_nhdsWithin] with d hd using sub_lt_self _ hd
  have h := (((mixed_flux_right_closed hs ht hr (multiAxis q.2.1 v)).comp hc).sub
    (multi_flux_left_closed hs ht hr v)).sub hj
  rw [sub_zero, zero_sub] at h
  rw [multiInfo_eq_closed ht hr v]
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT (by norm_num : (0 : ℝ) < 1 / 2)] with d hd
  exact (eq_sub_iff_add_eq.mpr (compact_identity hs _ J hi
    (fun p ↦ by rw [multi_inner]) hd)).symm

theorem multi_information (v : V) (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun d ↦ ⟪centerMean q (core d) (multiAxis q.2.1 v), multiAxis q.2.1 v⟫)
      (𝓝[>] 0) (𝓝 (-multiInfo q.2.1 q.2.2 v)) :=
  multi_information_closed v hs ⟨ht.1.le, ht.2⟩ hr

private def pairError (q : Chart) (d : ℝ) (u v : V) :=
  ⟪centerMean q (core d) (axisMap q.2.1 u), axisMap q.2.1 v⟫ +
    ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (info q.2.1 q.2.2) u, v⟫

private theorem pairError_symm (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (u v : V) :
    Tendsto (fun d ↦ pairError q d u v + pairError q d v u) (𝓝[>] 0) (𝓝 0) := by
  have h (x : V) : Tendsto (fun d ↦ pairError q d x x) (𝓝[>] 0) (𝓝 0) := by
    have he := (multi_information_closed x hs ht hr).add_const (multiInfo q.2.1 q.2.2 x)
    rw [neg_add_cancel] at he
    exact he
  have he := ((h (u + v)).sub (h u)).sub (h v)
  rw [sub_zero, sub_zero] at he
  apply he.congr'
  filter_upwards with d
  simp only [pairError, map_add, inner_add_left, inner_add_right]
  ring

private def basisV (i : Fin 3) : V := EuclideanSpace.single i 1

private theorem pairError_sum (q : Chart) (d : ℝ) (v : V) :
    2 * pairError q d v v = ∑ i : Fin 3, ∑ j : Fin 3, v i * v j *
      (pairError q d (basisV i) (basisV j) + pairError q d (basisV j) (basisV i)) := by
  let B := fun x y ↦ pairError q d x y + pairError q d y x
  have he : (∑ i : Fin 3, v i • basisV i) = v := by
    ext i
    fin_cases i <;> simp [basisV, Fin.sum_univ_succ]
  have hL (w : V) : B v w = ∑ i : Fin 3, v i * B (basisV i) w := by
    conv_lhs => rw [← he]
    simp only [B, pairError, map_sum, map_smul, sum_inner, inner_sum, real_inner_smul_left,
      real_inner_smul_right, ← Finset.sum_add_distrib, mul_add]
  have hR (w : V) : B w v = ∑ j : Fin 3, v j * B w (basisV j) := by
    conv_lhs => rw [← he]
    simp only [B, pairError, map_sum, map_smul, sum_inner, inner_sum, real_inner_smul_left,
      real_inner_smul_right, ← Finset.sum_add_distrib, mul_add]
  rw [two_mul]
  change B v v = _
  rw [hL]
  apply Finset.sum_congr rfl
  intro i _
  rw [hR, Finset.mul_sum]
  exact Finset.sum_congr rfl fun j _ ↦ (mul_assoc _ _ _).symm

/-- The compact probability interval is common to all central directions,
including the constrained direction at the lower shape bound. -/
theorem multi_choose_core_closed (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ δ > (0 : ℝ), δ ≤ d ∧ ∀ v : V,
      |⟪centerMean q (core δ) (multiAxis q.2.1 v), multiAxis q.2.1 v⟫ +
        multiInfo q.2.1 q.2.2 v| ≤ ε * ‖v‖ ^ 2 := by
  have h : ∀ᶠ δ in 𝓝[>] (0 : ℝ), ∀ i j : Fin 3,
      |pairError q δ (basisV i) (basisV j) + pairError q δ (basisV j) (basisV i)| ≤ 2 * ε / 9 := by
    refine eventually_all.mpr fun i ↦ eventually_all.mpr fun j ↦ ?_
    have h' := (pairError_symm hs ht hr (basisV i) (basisV j)).abs
    rw [abs_zero] at h'
    exact (h'.eventually_lt_const (show 0 < 2 * ε / 9 by positivity)).mono fun _ hx ↦ hx.le
  obtain ⟨δ, hδ, h'⟩ := (h.and (Ioo_mem_nhdsGT hd)).exists
  refine ⟨δ, h'.1, h'.2.le, fun v ↦ ?_⟩
  change |pairError q δ v v| ≤ _
  have H : |2 * pairError q δ v v| ≤ ∑ _i : Fin 3, ∑ _j : Fin 3, ‖v‖ ^ 2 * (2 * ε / 9) := by
    rw [pairError_sum]
    refine (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun i _ ↦
      (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun j _ ↦ ?_))
    rw [abs_mul, abs_mul, sq]
    exact mul_le_mul (mul_le_mul (PiLp.norm_apply_le v i) (PiLp.norm_apply_le v j)
      (abs_nonneg _) (norm_nonneg _)) (hδ i j) (abs_nonneg _) (by positivity)
  norm_num [abs_mul] at H
  linarith

theorem multi_choose_core (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ δ > (0 : ℝ), δ ≤ d ∧ ∀ v : V,
      |⟪centerMean q (core δ) (multiAxis q.2.1 v), multiAxis q.2.1 v⟫ +
        multiInfo q.2.1 q.2.2 v| ≤ ε * ‖v‖ ^ 2 :=
  multi_choose_core_closed hs ⟨ht.1.le, ht.2⟩ hr hd he

end Asymptotics.FKMLMixed

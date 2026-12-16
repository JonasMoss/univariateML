module

public import Asymptotics.Basic.LogWindowPower
public import Asymptotics.Families.TukeyQuantileGap
public import Asymptotics.Families.TukeyQuantileShift
public import Asymptotics.Families.TukeyRankFloor

set_option linter.style.header false

/-! # A common support window below the Tukey half-shape threshold

A lower bound on the shorter true tail controls the quantile shift
simultaneously for all observations and all nearby parameters. The
additional powers needed for the shift and the local inverse together
can be taken strictly below one half, even for negative shapes.

## Deviations

The radius multiplier and the true parameter are fixed. No uniformity
as the true shape approaches one half is claimed.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.Seam

private theorem support_powers {l : ℝ} (hl : l < 1 / 2) :
    ∃ A B a : ℝ, 0 ≤ A ∧ -A < l ∧ l < B ∧ B < 1 ∧ 1 < a ∧
      0 < A + B ∧ a * (A + B) < 1 / 2 := by
  obtain ⟨b,hb,hb'⟩ := exists_between (max_lt hl (by norm_num : (0 : ℝ) < 1/2))
  obtain ⟨h1,h2⟩ := max_lt_iff.mp hb
  obtain ⟨A,hA,hA'⟩ := exists_between (max_lt (show -l < b-l by linarith)
    (show 0 < b-l by linarith))
  obtain ⟨h3,h4⟩ := max_lt_iff.mp hA
  obtain ⟨a,ha,ha'⟩ := exists_between ((one_lt_div h2).mpr hb')
  refine ⟨A,b-A,a,h4.le,by linarith,by linarith,by linarith,ha,by linarith,?_⟩
  rw [add_sub_cancel]
  exact (lt_div_iff₀ h2).mp ha'

private theorem support_margin {p q : V} {B u : ℝ} (hs : 0 < p 1)
    (hq : p 1 / 2 < q 1) (hb : q 2 < B) (hu : u ∈ Ioo (0 : ℝ) 1) :
    (p 1 / 4 * (2:ℝ)^(B-1)) * (min u (1-u))^B ≤
      q 1 * (2 * min u (1-u))^(q 2 - 1) * (min u (1-u) / 2) := by
  let m := min u (1-u)
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hm' : 2 * m ≤ 1 := by
    unfold m
    linarith [min_le_left u (1-u),min_le_right u (1-u)]
  calc
    _ = p 1 / 2 * (2*m)^(B-1) * (m/2) := by
      rw [mul_rpow (by norm_num : (0 : ℝ) ≤ 2) hm.le,rpow_sub_one hm.ne']
      dsimp [m] at *
      field_simp
      ring
    _ ≤ _ := by
      exact mul_le_mul_of_nonneg_right (mul_le_mul hq.le
        (rpow_le_rpow_of_exponent_ge (by positivity) hm' (by linarith))
        (by positivity) (by linarith)) (by positivity)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem support_window {p : V} (hs : 0 < p 1) (hl : p 2 < 1 / 2)
    (s : IIDSample P (law p)) (K : ℝ) (hK : 0 < K) :
    Tendsto (fun n : ℕ ↦ P {w | ¬ ∀ i ∈ Finset.range n,
      ∃ u ∈ Ioo (0 : ℝ) 1, physical p u = s.obs i w ∧
        ∀ q : V, ‖q-p‖ ≤ K * logWindow n →
          ∃ v ∈ Ioo (0 : ℝ) 1, physical q v = s.obs i w ∧ |v-u| < min u (1-u)/2})
      atTop (𝓝 0) := by
  obtain ⟨A,B,a,hA,hA',hB,hB',ha,hb,hab⟩ := support_powers hl
  obtain ⟨R,hR,C,hC,hshift⟩ := quantile_shift hA hA'
  let D := p 1 / 4 * (2:ℝ)^(B-1)
  have hD : 0 < D := by unfold D; positivity
  have he : ∀ᶠ q : V in 𝓝 p, q ∈ Metric.ball p R ∧ p 1 / 2 < q 1 ∧ q 2 < B :=
    (show ∀ᶠ q : V in 𝓝 p, q ∈ Metric.ball p R from Metric.ball_mem_nhds _ hR).and
      (((PiLp.continuous_apply 2 _ 1).continuousAt.eventually
        (lt_mem_nhds (half_lt_self hs))).and
        ((PiLp.continuous_apply 2 _ 2).continuousAt.eventually (gt_mem_nhds hB)))
  obtain ⟨δ,hδ,hball⟩ := Metric.eventually_nhds_iff.mp he
  have ht : Tendsto (fun n ↦ K * logWindow n) atTop (𝓝 0) := by
    simpa using logWindow_tendsto.const_mul K
  have hf := sample_rank_floor hs (show p 2 < 1 by linarith) s ha
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [logWindow_power ha hb hab (C*K/D),ht.eventually (gt_mem_nhds hδ)]
    with n hn hδ'
  apply measure_mono
  intro w hw hw'
  apply hw
  intro i hi
  obtain ⟨u,hu,hx,hfloor⟩ := hw' i hi
  refine ⟨u,hu,hx,?_⟩
  intro q hq
  obtain ⟨hqR,hqs,hql⟩ := hball (show dist q p < δ by rw [dist_eq_norm]; exact hq.trans_lt hδ')
  apply quantile_gap (show 0 < q 1 by linarith) (hql.trans hB') hu
  rw [←hx,abs_sub_comm]
  apply (hshift q hqR u hu).trans_lt
  let m := min u (1-u)
  let L := 1 + (|log u| + |log (1-u)|)^2
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hL : 0 < L := by unfold L; positivity
  calc
    _ ≤ C * (K * logWindow n) * m^(-A) * L := by
      exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
        (mul_le_mul_of_nonneg_left hq hC.le) (by positivity)) hL.le
    _ = D * (C*K/D * logWindow n * L) * m^(-A) := by field_simp
    _ < D * m^(A+B) * m^(-A) := by
      exact mul_lt_mul_of_pos_right (mul_lt_mul_of_pos_left (hn u hu hfloor) hD)
        (by positivity)
    _ = D * m^B := by rw [mul_assoc,←rpow_add hm,show A+B + -A = B by ring]
    _ ≤ _ := support_margin hs hqs hql hu

end Asymptotics.TukeyLambdaRegular.Seam

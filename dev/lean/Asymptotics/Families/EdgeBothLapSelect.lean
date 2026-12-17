module

public import Asymptotics.Families.EdgeBothLapChart
public import Asymptotics.Families.EdgeBothLapCompare
public import Asymptotics.Families.EdgeBothLapSelected
public import Asymptotics.Families.EdgeBothLapTrial
public import Asymptotics.Families.EdgeBothLapBound

set_option linter.style.header false

/-! # Exact selection with both moments held at the half-Laplace law

On each fixed mixed-rate window an exact fit must beat the feasible
trial at the first observation. Its upper bound forces the same join
and thin width. The local graph then forces the same shape and broad
width, giving equality of the likelihoods.

## Deviations

The sample comparison is conditional on a finite set of window,
empirical mean and local slope bounds.
-/

public section

open Real Filter Topology Set
namespace Asymptotics.ThinEdge

theorem lap_select :
    ∃ ε > (0 : ℝ), ∀ δ > (0 : ℝ), ∀ B > (0 : ℝ),
      ∀ᶠ n : ℕ in atTop, ∀ x : Fin n → ℝ, (∀ i, 0 < x i) →
      BothSlope (fun u ↦ log (powerScale u)) powPhi 1 ε δ x →
      lapMean x ∈ Icc (1 / 2 : ℝ) (3 / 2) → (n : ℝ) * (⨅ i, x i) ≤ B → ∀ D A r,
      LineExact (power 1) (fun u ↦ log (powerScale u)) powPhi 1 1 1
        (bothSet powerHalf 0 1) x D A r →
      |D| ≤ B → A ≤ B → ‖r‖ ≤ B → LapSelected x D A r := by
  obtain ⟨K, hK, hc⟩ := lap_chart
  obtain ⟨ε, he, k, hk, hb⟩ := lap_sample_bound hK
  obtain ⟨b, h₀, ht⟩ := lap_trial
  refine ⟨ε, he, ?_⟩
  intro δ hd B hB
  obtain ⟨η, hη, hbound⟩ := hb δ hd
  obtain ⟨ρ, hρ, hcomp⟩ := lapGain_compare (hB.trans_le (le_max_left B K)) hk
  obtain ⟨τ, hτ, hh⟩ := Metric.eventually_nhds_iff.mp
    (lapRoot_local.and (lapRoot_tendsto.eventually (gt_mem_nhds hρ)))
  have hl : Tendsto (fun n : ℕ ↦ B / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  filter_upwards [line_window one_pos B hc, hcomp, eventually_gt_atTop 0,
    hl.eventually (gt_mem_nhds hη), hl.eventually (gt_mem_nhds hρ),
    hl.eventually (gt_mem_nhds h₀), hl.eventually (gt_mem_nhds hτ),
    hl.eventually (gt_mem_nhds one_pos)] with
    n hwin hcmp hn hη' hρ' hb' hτ' h₁ x hx hs hM hmin D A r hf hD hA hr
  have hn' : 0 < (n : ℝ) := by positivity
  let y := ⨅ i, x i
  have hy : IsLeast (range x) y := by
    obtain ⟨Y, hY⟩ := (finite_range x).isCompact.exists_isLeast
      (range_nonempty_iff_nonempty.mpr ⟨⟨0, hn⟩⟩)
    rwa [show y = Y from hY.csInf_eq]
  have hy₀ : 0 < y := by obtain ⟨i, he⟩ := hy.1; exact he ▸ hx i
  have hy' : y ≤ B / n := (le_div_iff₀' hn').mpr hmin
  obtain ⟨⟨hj, hp⟩, hroot⟩ :=
    hh (show dist y 0 < τ by rw [dist_zero_right, norm_eq_abs, abs_of_pos hy₀]
                             exact hy'.trans_lt hτ')
  have ha : 0 ≤ A / n := div_nonneg hf.1.1 hn'.le
  have ha' := div_le_div_of_nonneg_right hA hn'.le
  have hd' : |D / n| ≤ η := by
    rw [abs_div, abs_of_pos hn']
    exact ((div_le_div_of_nonneg_right hD hn'.le).trans_lt hη').le
  obtain ⟨hdj, hz⟩ := hwin D A hD hf.1.1 hA r hr ha hf.2.1 hf.2.2.1
  simp only [mul_one] at hdj hz
  have hu : jointTrial 1 n r 1 - 1 ≤ max B K * (lapJoin (A / n) - D / n) := by
    have hg := PiLp.norm_apply_le (jointTrial 1 n r - lapParam (A / n)) 1
    change |jointTrial 1 n r 1 - 1| ≤ _ at hg
    apply (le_abs_self _).trans (hg.trans ?_)
    rw [← dist_eq_norm]
    exact hz.trans (mul_le_mul_of_nonneg_right (le_max_right ..) (sub_nonneg.mpr hdj))
  have hmax := (ht hn x hy hy₀ (hy'.trans_lt hb') hf).trans
    (hbound hn hx hs y hy hd' ha (ha'.trans_lt hη').le hf.2.1 hdj hz)
  have hB' : n * (A / n) ≤ max B K := by
    rw [mul_div_cancel₀ _ hn'.ne']
    exact hA.trans (le_max_left ..)
  obtain ⟨hA₀, hD₀⟩ := hcmp (lapMean x) hM (lapRoot y) (A / n) (D / n) (jointTrial 1 n r 1)
    (hp hy₀) (le_of_lt hroot) ha (ha'.trans_lt hρ').le hB' hdj hf.2.1 hu (by rw [hj]; exact hmax)
  rw [hj] at hD₀
  have hj' : y = lapJoin (A / n) := by rw [hA₀, hj]
  have hz' : jointTrial 1 n r = lapParam (A / n) := by
    rw [hD₀, ← hj', sub_self, mul_zero] at hz
    exact dist_le_zero.mp hz
  have hw : 0 < lapWidth (A / n) := sqrt_pos.mpr (by nlinarith [ha'.trans_lt h₁])
  have heq := lap_sample_eq hn hy ha hw hD₀ hj' hz'
  rw [hA₀] at heq
  have hA' := (div_eq_iff hn'.ne').mp hA₀
  refine ⟨((div_eq_iff hn'.ne').mp hD₀).trans (mul_comm ..), hA'.trans (mul_comm ..),
    heq, ?_, ?_⟩
  · rw [hA']
    exact mul_pos (hp hy₀) hn'
  · rw [hz']; rfl

end Asymptotics.ThinEdge

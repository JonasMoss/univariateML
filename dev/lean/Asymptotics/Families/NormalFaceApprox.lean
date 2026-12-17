module

public import Asymptotics.Families.NormalFaceBound
public import Asymptotics.Basic.Limit

set_option linter.style.header false

/-! # The joint approximation for a one-sided normal convolution

Fix bounds for the empirical moments and the scaled score before choosing
the localization radius. The radius makes the optimizer error small and
the sample size then puts the projected shape trial inside the box.

## Deviations

The estimate must satisfy the local comparisons and the exact decision
in every fixed box with probability tending to one. Neither uniqueness
of the fit nor independence of the score and moment errors is required.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.NormalFaceFit
open Face EMGNormalMoments

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {k : ℕ} {b C : ℝ}

private theorem tiny (A B : ℝ) (hB : 0 < B) : ∀ᶠ d : ℝ in 𝓝[>] 0, A * d < B := by
  have h : Tendsto (fun d : ℝ => A * d) (𝓝[>] 0) (𝓝 0) := by
    simpa using (tendsto_const_nhds (x := A)).mul
      (show Tendsto id (𝓝[>] (0:ℝ)) (𝓝 0) from nhdsWithin_le_nhds)
  exact h.eventually (gt_mem_nhds hB)

theorem approximation (s : IIDSample P (gaussianReal 0 1)) (center score : Rows ℝ)
    (gain : Rows (ℝ → ℝ → ℝ → ℝ)) (p : ℕ → Ω → Point)
    (hk : 0 < k) (_hC : 0 < C) (hb : 0 < b)
    (expand : ∀ {n : ℕ} (x : Fin n → ℝ) {r δ : ℝ}, 0 < n → Controls x 13 8 r →
      2 * r ≤ δ → δ ≤ 1 / 16 → Comparison x (center x) (gain x) k b C r (score x) δ)
    (tight : BoundedInProbability P (fun n ω => √(n : ℝ) * score (data s n ω)))
    (hopt : ∀ δ : ℝ, 0 < δ → δ ≤ 1 / 16 → ∀ᶠ w in highProbability P,
      let x := data s w.1 w.2
      Optimal x (center x) (score x) (gain x) δ (p w.1 w.2)) :
    TendstoInMeasure P (fun n ω => let x := data s n ω;
      report x (center x) (gain x) k (p n ω) - proxy x (center x) (score x) b) atTop 0 := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.mpr ⟨fun _ h => .of_forall fun _ => h.trans_le bot_le, ?_⟩
  intro η hη
  have hd := ENNReal.half_pos hη.ne'
  have hq := ENNReal.half_pos hd.ne'
  obtain ⟨R,_,hR⟩ := controls s 13 8 hq
  obtain ⟨B,_,hB⟩ := tight _ hq
  let c := min (1 / 16) b
  have hc : 0 < c := lt_min (by norm_num) hb
  let D := (4 * R)^2 + (B / (2 * b))^2
  have hp : ∀ᶠ δ : ℝ in 𝓝[>] 0, 0 < δ := self_mem_nhdsWithin
  obtain ⟨δ,hδ,h₁,h₂,h₃,h₄⟩ := (hp.and ((tiny 1 (1 / 16) (by norm_num)).and
    ((tiny (32 * C) c hc).and ((tiny (48 * C * D) (c * (ε / 2)^2) (by positivity)).and
      (tiny (40 * C * D) ε hε))))).exists
  rw [one_mul] at h₁
  have hG := highProbability_iff.mp (hopt δ hδ h₁.le)
  have hu : Tendsto (fun n : ℕ => √(n : ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have ht : Tendsto (fun n : ℕ => 2 * (R / √(n : ℝ))) atTop (𝓝 0) := by
    simpa using (tendsto_const_nhds (x := (2:ℝ))).mul
      ((tendsto_const_nhds (x := R)).div_atTop hu)
  filter_upwards [hR,hB,hG.eventually (gt_mem_nhds hd),ht.eventually (gt_mem_nhds hδ),
    hu.eventually (eventually_ge_atTop (B / (2 * b) / δ^k)),
    hu.eventually (eventually_gt_atTop (3 * R^2 / (ε / 2))),
    eventually_gt_atTop 0] with n hm hs hf hsmall hw hv hn
  have hu' := ENNReal.add_lt_add (ENNReal.add_lt_add hm hs) hf
  rw [ENNReal.add_halves, ENNReal.add_halves] at hu'
  refine (measure_mono ?_).trans_lt ((measure_union_le _ _).trans_lt
    ((add_le_add_left (measure_union_le _ _) _).trans_lt hu'))
  intro ω h
  by_contra he
  have hop := not_not.mp (not_or.mp he).2
  obtain ⟨hm',hs'⟩ := not_or.mp (not_or.mp he).1
  have H := expand (data s n ω) hn (not_not.mp hm') hsmall.le h₁.le
  have Hz : |√(n : ℝ) * score (data s n ω)| ≤ B := by
    rw [← Real.norm_eq_abs]
    exact le_of_not_gt hs'
  simp only [Pi.zero_apply, sub_zero, Set.mem_ofPred_eq] at h
  apply not_lt_of_ge h
  exact report_bound H hop hk hb hc (min_le_left _ _) (min_le_right _ _)
    (by linarith only [h₂]) hn hε (mul_div_cancel₀ R (by positivity)) Hz
    ((div_le_iff₀ (by positivity)).mp hw) ((div_lt_iff₀ (by positivity)).mp hv)
    (by unfold D at h₃; linarith only [h₃]) (by unfold D at h₄; linarith only [h₄])

end Asymptotics.NormalFaceFit

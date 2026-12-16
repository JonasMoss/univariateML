module

public import Asymptotics.Families.EdgeLineObjective
public import Asymptotics.Families.EdgeLineLift

set_option linter.style.header false

/-! # Local maxima along the moment constraint

On a bounded mixed-rate window the fitted shape is on a continuous graph.
A positive shape increment makes it an interior maximum on that graph.

## Deviations

Only the lower-bound case needs this local argument. The original fit still
maximizes against all feasible competitors.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge


variable {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c B : ℝ}
    {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}

private def GoodAt (S : ℝ → ℝ → JointParam → Prop) (G : LinePoint → ℝ)
    (p : (ℝ × ℝ) × JointParam) : Prop :=
  ContinuousAt G (p.1, p.2 1) ∧ ∀ᶠ z : (ℝ × ℝ) × JointParam in 𝓝 p,
    0 ≤ z.1.2 → (S z.1.1 z.1.2 z.2 ↔ z.2 0 = G (z.1, z.2 1))

private theorem good_at (h : LineChart v S G) (hc : 0 < c) (B : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ D A : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B → ∀ r : JointParam, ‖r‖ ≤ B →
      GoodAt S G ((D / (n * c), A / n), jointTrial v n r) := by
  have hp : ∀ᶠ p in 𝓝 ((0,0), (jointPoint v).truth), GoodAt S G p := by
    have ht : Continuous (fun z : (ℝ × ℝ) × JointParam ↦ (z.1, z.2 1)) := by fun_prop
    filter_upwards [eventually_eventually_nhds.mpr h.2.2,
      (ht.tendsto ((0,0), (jointPoint v).truth)).eventually
        (h.2.1.eventually (by norm_num))] with p h₁ h₂
    exact ⟨h₂.continuousAt, h₁⟩
  exact line_window hc B hp

private theorem local_shape (hv : 0 < v) (hc : 0 < c)
    (hL : ∀ u, 0 < u → ∀ y, L u (c * y) = φ u y)
    {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {D A : ℝ} {r : JointParam}
    (hf : LineExact L N φ v c v S x D A r) (hr : 0 < r 1)
    (hg : GoodAt S G ((D / (n * c), A / n), jointTrial v n r)) :
    IsLocalMax (lineObjective N φ G c x D A) (jointTrial v n r 1) := by
  let e := (D / (n * c), A / n)
  let z := jointTrial v n r
  have ha : 0 ≤ A / n := div_nonneg hf.1.1 (Nat.cast_nonneg _)
  have he : z 0 = G (e, z 1) := (hg.2.self_of_nhds ha).mp hf.2.2.1
  have ht : Tendsto (fun u ↦ (e, lineParam G (e,u))) (𝓝 (z 1)) (𝓝 (e,z)) := by
    have hp : Tendsto (fun u ↦ G (e,u)) (𝓝 (z 1)) (𝓝 (z 0)) := by
      rw [he]
      exact hg.1.tendsto.comp (tendsto_const_nhds.prodMk_nhds tendsto_id)
    apply tendsto_const_nhds.prodMk_nhds
    apply ((PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).tendsto z.ofLp).comp
      (f := fun u ↦ ![G (e,u), u])
    rw [tendsto_pi_nhds]
    intro i
    fin_cases i
    · exact hp
    · exact tendsto_id
  have hpos : v < z 1 := by
    unfold z
    rw [jointTrial_one]
    exact lt_add_of_pos_right _ (by positivity)
  filter_upwards [ht.eventually hg.2, Ioi_mem_nhds hpos] with u hu hu'
  let t := sqrt n • (lineParam G (e,u) - (jointPoint v).truth)
  have htr : jointTrial v n t = lineParam G (e,u) := by
    unfold t
    rw [jointTrial, inv_smul_smul₀ (by positivity : sqrt n ≠ 0),
      add_sub_cancel]
  have hs : S e.1 e.2 (jointTrial v n t) := by rw [htr]; exact (hu ha).mpr rfl
  have hu₁ : jointTrial v n t 1 = u := by rw [htr]; rfl
  have hu₂ : v ≤ jointTrial v n t 1 := hu₁.symm ▸ le_of_lt hu'
  have hut : jointTrial v n t 0 = G (e, jointTrial v n t 1) := by rw [htr]; rfl
  have hmax := hf.2.2.2 D A t hf.1 hu₂ hs
  rw [freeGain_line hc hL hut (hv.trans_le hu₂), hu₁,
    freeGain_line hc hL he (hv.trans_le hf.2.1)] at hmax
  exact (sub_le_sub_iff_right _).mp hmax

theorem LineChart.winner_curve {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {m : ℝ}
    (hg : LineChart v S G) (hv : 0 < v) (hc : 0 < c)
    (hL : ∀ u, 0 < u → ∀ y, L u (c * y) = φ u y)
    (s : IIDSample P (halfLaw (L v) c))
    (hb : ∀ B > (0 : ℝ), ∀ δ > (0 : ℝ), ∃ C > (0 : ℝ),
      Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A t : ℝ, |D| ≤ B → (A = 0 ∨ δ ≤ A) → A ≤ B →
        |t| ≤ B → let F := lineObjective N φ G c (fun i : Fin n ↦ s.obs i ω) D A
        IsLocalMax F (v + t / sqrt n) → ∀ u ∈ Icc (0 : ℝ) 1,
        F (v + t / sqrt n) - C * u^2 ≤ F (v + (t + u) / sqrt n)}) atTop (𝓝 0)) :
    LineCurve s L N φ v c m S := by
  rintro rfl B hB δ hd
  obtain ⟨C, hC, hbound⟩ := hb B hB δ hd
  refine ⟨C, hC, tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbound
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [good_at hg hc B, eventually_gt_atTop 0] with n hw hn
  apply measure_mono
  intro ω hbad hgood
  apply hbad
  intro D A r hf hD hA hAB hr hp u hu t ht he hs F
  have hwin := hw D A hD hf.1.1 hAB
  have hmax := local_shape hv hc hL hn hf hp (hwin r hr)
  rw [jointTrial_one] at hmax
  have hi := hgood D A (r 1) hD hA hAB ((PiLp.norm_apply_le r 1).trans hr) hmax u hu
  have ha := div_nonneg hf.1.1 (Nat.cast_nonneg n : (0 : ℝ) ≤ n)
  have hv' : 0 < jointTrial v n t 1 := by
    rw [jointTrial_one, he]
    exact add_pos_of_pos_of_nonneg hv (div_nonneg (add_nonneg hp.le hu.1) (sqrt_nonneg _))
  unfold F
  rw [freeGain_line hc hL (((hwin r hr).2.self_of_nhds ha).mp hf.2.2.1) (hv.trans_le hf.2.1),
    freeGain_line hc hL (((hwin t ht).2.self_of_nhds ha).mp hs) hv',
    jointTrial_one, jointTrial_one, he, sub_right_comm]
  exact (sub_le_sub_iff_right _).mpr hi

end Asymptotics.ThinEdge

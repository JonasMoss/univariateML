module

public import Asymptotics.Families.EdgeBothLapJoin
public import Asymptotics.Families.EdgeBothLapRoot
public import Asymptotics.Families.EdgeBothLapSample

set_option linter.style.header false

/-! # A feasible shape-one trial at first contact

When the first observation is near zero the positive thin width
solving the contact equation gives an admissible trial. Hence the
gain of every constrained global fit dominates its explicit gain.

## Deviations

The observation is in oriented units and must be strictly positive.
-/

public section

open Set Real Filter Topology
namespace Asymptotics.ThinEdge

theorem lap_trial :
    ∃ δ > (0 : ℝ), ∀ {n : ℕ}, 0 < n → ∀ (x : Fin n → ℝ) {D A : ℝ} {r : JointParam} {y : ℝ},
      IsLeast (range x) y → 0 < y → y < δ →
      LineExact (power 1) (fun u ↦ log (powerScale u)) powPhi 1 1 1
        (bothSet powerHalf 0 1) x D A r →
      (n : ℝ) * lapGain ((∑ i, x i) / n) (lapRoot y) ≤
        freeGain (power 1) (fun u ↦ log (powerScale u)) powPhi 1 1 x D A r := by
  have hw : ∀ᶠ a in 𝓝 (0 : ℝ), 0 < lapWidth a :=
    (show Continuous lapWidth by unfold lapWidth; fun_prop).continuousAt.eventually
      (lt_mem_nhds (by simp [lapWidth]))
  obtain ⟨δ, hδ, he⟩ := Metric.eventually_nhds_iff.mp
    (lapRoot_local.and (lapRoot_tendsto.eventually (hw.and lap_feasible)))
  refine ⟨δ, hδ, ?_⟩
  intro n hn x D A r y hy hp hsmall hf
  obtain ⟨⟨hj, ha⟩, hb, hs⟩ := he
    (show dist y 0 < δ by rwa [Real.dist_eq, sub_zero, abs_of_pos hp])
  let d := n * y
  let a := n * lapRoot y
  let t := sqrt n • (lapParam (lapRoot y) - (jointPoint 1).truth)
  have htr : jointTrial 1 n t = lapParam (lapRoot y) := by
    unfold t
    rw [jointTrial, inv_smul_smul₀ (by positivity : sqrt n ≠ 0), add_sub_cancel]
  have ha' : 0 < a := mul_pos (by positivity) (ha hp)
  have hd : d / (n : ℝ) = y := mul_div_cancel_left₀ _ (by positivity)
  have ha'' : a / (n : ℝ) = lapRoot y := mul_div_cancel_left₀ _ (by positivity)
  rw [hj] at hs
  have htest := hf.2.2.2 d a t ⟨ha'.le, fun hz ↦ (ha'.ne' hz).elim⟩
    (by rw [htr]; exact le_rfl) (by rwa [mul_one, hd, ha'', htr])
  rw [lap_sample_eq hn hy (by rw [ha'']; exact (ha hp).le) (by rwa [ha''])
      hd (by rw [ha'']; exact hj.symm) (by rwa [ha'']), ha''] at htest
  exact htest

end Asymptotics.ThinEdge

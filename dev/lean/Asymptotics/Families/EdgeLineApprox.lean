module

public import Asymptotics.Families.EdgeLineFit

set_option linter.style.header false

/-! # A local quadratic bound for a constrained log scale

On a chart with twice continuously differentiable log scale, the
first-order approximation in the shape coordinate alone has error
bounded by the size of the edge displacement plus a quadratic error
in the full argument.

## Deviations

The bound is local around the fixed truth. The coordinates need not
satisfy the shape constraint.
-/

@[expose] public section

open Set Real Filter Topology
namespace Asymptotics.ThinEdge

noncomputable def lineTangent (v : ℝ) (G : LinePoint → ℝ) : JointParam :=
  WithLp.toLp 2 ![fderiv ℝ G ((0,0),v) ((0,0),1), 1]

@[simp] theorem lineTangent_one (v : ℝ) (G : LinePoint → ℝ) : lineTangent v G 1 = 1 := rfl

variable {v : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}

theorem LineChart.truth (h : LineChart v S G) : S 0 0 (jointPoint v).truth :=
  (h.2.2.self_of_nhds le_rfl).mpr h.1.symm

private theorem quadratic {x : LinePoint} (h : ContDiffAt ℝ 2 G x) :
    ∃ K > 0, ∃ δ > 0, ∀ y, ‖y - x‖ < δ →
      |G y - G x - fderiv ℝ G x (y - x)| ≤ K * ‖y - x‖ ^ 2 := by
  have hd := (h.fderiv_right (m := 1) (by norm_num)).differentiableAt one_ne_zero
  obtain ⟨K, hK, hb⟩ := hd.isBigO_sub.exists_pos
  obtain ⟨δ, hδ, he⟩ := Metric.eventually_nhds_iff.mp
    (hb.bound.and (h.eventually (by norm_num)))
  refine ⟨K, hK, δ, hδ, ?_⟩
  intro y hy
  let U := Metric.closedBall x ‖y - x‖
  have hloc (z : LinePoint) (hz : z ∈ U) : dist z x < δ :=
    (Metric.mem_closedBall.mp hz).trans_lt hy
  have hs : Convex ℝ U := convex_closedBall _ _
  have ht := hs.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (f := fun z ↦ G z - fderiv ℝ G x z)
    (f' := fun z ↦ fderiv ℝ G z - fderiv ℝ G x)
    (C := K * ‖y - x‖)
    (fun z hz ↦ (((he (hloc z hz)).2.differentiableAt (by norm_num)).hasFDerivAt.sub
      (fderiv ℝ G x).hasFDerivAt).hasFDerivWithinAt)
    (fun z hz ↦ (he (hloc z hz)).1.trans
      (mul_le_mul_of_nonneg_left (by rw [← dist_eq_norm]; exact Metric.mem_closedBall.mp hz) hK.le))
    (Metric.mem_closedBall_self (norm_nonneg _))
    (show y ∈ U by rw [Metric.mem_closedBall, dist_eq_norm])
  rw [Real.norm_eq_abs] at ht
  rw [map_sub, show G y - G x - (fderiv ℝ G x y - fderiv ℝ G x x) =
    G y - fderiv ℝ G x y - (G x - fderiv ℝ G x x) by ring, sq, ← mul_assoc]
  exact ht

theorem LineChart.approx (h : LineChart v S G) :
    ∃ K > 0, ∃ δ > 0, ∀ (d a t R W : ℝ), |d| ≤ W → |a| ≤ W → W ≤ R →
      |t| ≤ R → R < δ →
      |G ((d,a),v + t) - t * lineTangent v G 0| ≤ K * (R ^ 2 + W) := by
  let x : LinePoint := ((0,0),v)
  let L := fderiv ℝ G x
  obtain ⟨K, hK, δ, hd, hq⟩ := quadratic h.2.1
  refine ⟨max K ‖L‖, hK.trans_le (le_max_left ..), δ, hd, ?_⟩
  intro d a t R W hD hA hW ht hR
  let y : LinePoint := ((d,a),v + t)
  let z : LinePoint := ((d,a),0)
  have he : y - x = z + t • (((0,0),1) : LinePoint) := by
    ext <;> simp [x,y,z]
  have hz : ‖z‖ ≤ W := by
    simp [z, Prod.norm_def, hD, hA]
  have hy : ‖y - x‖ ≤ R := by
    simp [x, y, Prod.norm_def, hD.trans hW, hA.trans hW, ht]
  have h₁ := hq y (hy.trans_lt hR)
  rw [h.1, sub_zero] at h₁
  have h₂ : G y - t * lineTangent v G 0 = G y - L (y - x) + L z := by
    rw [he, map_add, map_smul, smul_eq_mul]
    change G y - t * L ((0,0),1) = _
    ring
  rw [h₂, mul_add]
  refine (abs_add_le _ _).trans (add_le_add (h₁.trans ?_) ((L.le_opNorm z).trans ?_))
  · exact mul_le_mul (le_max_left ..) (pow_le_pow_left₀ (norm_nonneg _) hy 2)
      (by positivity) (by positivity)
  · exact mul_le_mul (le_max_right ..) hz (norm_nonneg _) (by positivity)

end Asymptotics.ThinEdge

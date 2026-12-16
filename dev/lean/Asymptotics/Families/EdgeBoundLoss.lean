module

public import Asymptotics.Families.EdgeBoundFit
public import Asymptotics.Families.EdgeBoundCurve
public import Asymptotics.Families.EdgeBoundResidual
public import Asymptotics.Families.EdgeBoundWeight
import all Asymptotics.Families.EdgeSampleWindow

set_option linter.style.header false

/-! # Exact interior winners lose at most quadratically in shape

With the join and both widths fixed the shape objective is a sum
of ordinary log kernels at displaced residuals. Its derivative vanishes
at every interior winner. A single empirical weight bound controls all
such comparisons on the window.

## Deviations

The comparison holds at zero thin width and at widths above a fixed
positive cutoff in scaled coordinates. The true shape is the lower bound.
-/

public section

open Filter Topology Set MeasureTheory Real
namespace Asymptotics.ThinEdge

variable {L φ : ℝ → ℝ → ℝ} {N W : ℝ → ℝ} {v c : ℝ}
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem shape_change (h : KernelRegular v N φ W) (hc : 0 < c)
    (hL : ∀ u, 0 < u → ∀ y, L u (c * y) = φ u y)
    {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {D A : ℝ} {r : JointParam}
    (hf : FreeExact L N φ v c v x D A r) {u : ℝ} (hu : 0 ≤ r 1 + u) :
    let F := freeGain L N φ v c x D A
    let g := shapeSum N φ v n (fun i ↦ shapeResidual c n D A r (x i))
    v ≤ jointTrial v n (r + u • shapeAxis) 1 ∧
      F (r + u • shapeAxis) - F r = g (r 1 + u) - g (r 1) := by
  have he : (r + u • shapeAxis) 1 = r 1 + u := by simp
  have he' : r 0 = (r + u • shapeAxis) 0 := by simp [shapeAxis]
  have hv : v ≤ jointTrial v n (r + u • shapeAxis) 1 := by
    rw [jointTrial_one, he]
    exact le_add_of_nonneg_right (div_nonneg hu (sqrt_nonneg _))
  refine ⟨hv, ?_⟩
  have hh := freeGain_diff_shape (D := D) N x hc hL (fun _ hu ↦ h.zero hu) hn hf.1.1 he'
    (h.pos.trans_le hf.2.1) (h.pos.trans_le hv)
  rw [he] at hh
  exact hh

theorem KernelRegular.winner_curve (h : KernelRegular v N φ W) (hc : 0 < c)
    (hL : ∀ u, 0 < u → ∀ y, L u (c * y) = φ u y)
    (s : IIDSample P (halfLaw (L v) c)) (hw : WeightTight s W) :
    BoundCurve s L N φ v c := by
  intro B hB δ hd
  obtain ⟨K, hK, hres⟩ := shapeResidual_bound hc hB hd
  obtain ⟨M, hM, hweight⟩ := hw K hK
  obtain ⟨C, hC, hbound⟩ := h.bound_curve hB
  refine ⟨C * M, mul_pos hC hM, tendsto_of_tendsto_of_tendsto_of_le_of_le'
    tendsto_const_nhds hweight (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [eventually_gt_atTop 0, hbound, scale_near (M := B) hd] with n hn hb hs
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx hbad hgood
  apply hbad
  intro D A r hf hD hA hr ht u hu F
  let x := fun i : Fin n ↦ s.obs i ω
  let y := fun i : Fin n ↦ shapeResidual c n D A r (x i)
  let g := shapeSum N φ v n y
  have hy (i : Fin n) : 0 ≤ y i ∧ y i ≤ K * (1 + x i) :=
    hres hn hD hA (hs _ ((PiLp.norm_apply_le r 0).trans hr)).1 (hx i)
  have hm : IsLocalMax g (r 1) := by
    filter_upwards [Ioi_mem_nhds ht] with t ht'
    obtain ⟨hv, he⟩ := shape_change h hc hL hn hf
      (u := t - r 1) (by rw [add_sub_cancel]; exact le_of_lt ht')
    rw [add_sub_cancel] at he
    exact sub_nonpos.mp (he ▸ sub_nonpos.mpr (hf.2.2 _ _ _ hf.1 hv))
  have hstep : g (r 1) - C * ((∑ i, W (y i)) / n) * u^2 ≤ g (r 1 + u) :=
    hb y (r 1) u (fun i ↦ (hy i).1) ((PiLp.norm_apply_le r 1).trans hr) ht hu hm
  have he : F (r + u • shapeAxis) - F r = g (r 1 + u) - g (r 1) :=
    (shape_change h hc hL hn hf (add_nonneg ht.le hu.1)).2
  have hw' := mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left (hgood y hy) hC.le) (sq_nonneg u)
  linarith only [hstep, he, hw']

end Asymptotics.ThinEdge

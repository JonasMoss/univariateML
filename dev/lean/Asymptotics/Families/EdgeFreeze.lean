module

public import Asymptotics.Families.EdgeJointApprox
public import Asymptotics.Families.EdgeSample

set_option linter.style.header false

/-! # Freezing the shape in compact crossing penalties

The largest possible scaled residual is bounded on a compact trial space
with strictly positive widths. Uniform continuity controls the change in
each penalty. The count of observations that can contribute to the change
is tight, because all joins lie below a common cutoff in depth units.

## Deviations

The comparison is for a fixed compact space of positive-width trials.
The bound need not hold uniformly as the minimum trial width tends to zero.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.ThinEdge

variable {T : Type*} [MetricSpace T] [CompactSpace T]
  {L : ℝ → ℝ → ℝ} {c v R : ℝ}

private theorem Family.freeze_one (h : Family L c v) (hR : 0 < R)
    (η : C(T, JointParam)) {D A : T → ℝ} (hA : Continuous A) (ha : ∀ t, 0 < A t)
    (hcap : ∀ t, D t ≤ c * R) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ t : T, 0 < jointTrial v n (η t) 1 ∧
      ∀ x : ℝ, 0 ≤ x →
        |L (jointTrial v n (η t) 1) (max ((D t - x) / A t) 0) -
          L v (max ((D t - x) / A t) 0)| ≤ ε := by
  let a : C(T, ℝ) := ⟨fun t ↦ (A t)⁻¹, hA.inv₀ (fun t ↦ (ha t).ne')⟩
  let B := c * R * ‖a‖
  let K := Icc (v / 2) (2 * v) ×ˢ Icc 0 B
  have hk : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have hv := h.shape
  have hj : ContinuousOn (Function.uncurry L) K :=
    h.joint.mono fun _ hq ↦ ⟨(half_pos hv).trans_le hq.1.1, hq.2.1⟩
  obtain ⟨δ, hd, hb⟩ := Metric.uniformContinuousOn_iff.mp
    (hk.uniformContinuousOn_of_continuous hj) ε he
  have ht : Tendsto (fun n : ℕ ↦ ‖η‖ / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [ht.eventually (gt_mem_nhds (lt_min hd (half_pos hv)))] with n hn t
  let u := jointTrial v n (η t) 1
  have hnear : |u - v| < min δ (v / 2) := by
    rw [show u = v + η t 1 / sqrt n from jointTrial_one _ _ _, add_sub_cancel_left,
      abs_div, abs_of_nonneg (sqrt_nonneg _)]
    exact lt_of_le_of_lt (div_le_div_of_nonneg_right
      ((PiLp.norm_apply_le (η t) 1).trans (η.norm_coe_le_norm t)) (sqrt_nonneg _)) hn
  have hu := abs_lt.mp (hnear.trans_le (min_le_right _ _))
  refine ⟨show 0 < u by linarith, ?_⟩
  intro x hx
  let z := max ((D t - x) / A t) 0
  have hc := h.peak
  have hz : z ∈ Icc 0 B := by
    refine ⟨le_max_right _ _, max_le ?_ (by unfold B; positivity)⟩
    rw [div_eq_mul_inv]
    exact mul_le_mul ((sub_le_self _ hx).trans (hcap t))
      ((le_abs_self (a t)).trans (a.norm_coe_le_norm t))
      (inv_nonneg.mpr (ha t).le) (by positivity)
  have hu' : (u, z) ∈ K := ⟨⟨by linarith, by linarith⟩, hz⟩
  have hv' : (v, z) ∈ K := ⟨⟨by linarith, by linarith⟩, hz⟩
  have hdist : dist (u, z) (v, z) < δ := by
    rw [Prod.dist_eq, dist_self, Real.dist_eq]
    exact max_lt (hnear.trans_le (min_le_left _ _)) hd
  exact (Real.dist_eq _ _ ▸ hb _ hu' _ hv' hdist : |L u z - L v z| < ε).le

theorem Family.freeze {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hR : 0 < R) (η : C(T, JointParam)) {D A : T → ℝ} (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (hcap : ∀ t, D t ≤ c * R) :
    ∀ ε > (0 : ℝ), Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ t,
      |empirical (L (jointTrial v n (η t) 1)) (depths s c n ω) (D t) (A t) -
        empirical (L v) (depths s c n ω) (D t) (A t)| ≤ ε}) atTop (𝓝 0) := by
  classical
  let _ := h.probability
  have hc := h.peak
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr h.edge.distance_pos
  intro ε he
  apply tendsto_order.mpr
  refine ⟨fun y hy ↦ Eventually.of_forall fun _ ↦ hy.trans_le bot_le, ?_⟩
  intro y hy
  obtain ⟨z, hz, hzy⟩ := exists_between hy
  obtain ⟨M, hM⟩ := Twopiece2PoissonWindows.edge_count_tight h.edge s
    (mul_pos hc hR).le z hz
  let e := ε / ((M : ℝ) + 1)
  have he' : 0 < e := by unfold e; positivity
  filter_upwards [eventually_gt_atTop (0 : ℕ), h.freeze_one hR η hA ha hcap he'] with n hn hu
  refine lt_of_le_of_lt ((measure_mono_ae ?_).trans (hM n)) hzy
  filter_upwards [hpos] with ω hw
  intro hbad
  by_contra hex
  apply hbad
  intro t
  let S := (Finset.range n).filter (fun i ↦ s.obs i ω ∈ Iic (c * R / Edge.scale c 1 n))
  have hcard : S.card ≤ M := le_of_not_gt hex
  let F := fun (w : ℝ) (i : ℕ) ↦ L w (max ((D t - c * n * s.obs i ω) / A t) 0)
  have hsum (w : ℝ) (hw' : 0 < w) :
      empirical (L w) (depths s c n ω) (D t) (A t) = D t - A t - ∑ i ∈ S, F w i := by
    change D t - A t - (∑ i : Fin n, F w i) = _
    rw [Fin.sum_univ_eq_sum_range (F w)]
    congr 1
    symm
    apply Finset.sum_subset (Finset.filter_subset _ _)
    intro i hi hni
    have hgt : c * R / Edge.scale c 1 n < s.obs i ω :=
      lt_of_not_ge (fun hle ↦ hni (Finset.mem_filter.mpr ⟨hi, hle⟩))
    have hle := (div_lt_iff₀' (Edge.scale_pos h.edge hn)).mp hgt
    rw [show Edge.scale c 1 n = c * n by simp [Edge.scale]] at hle
    unfold F
    rw [max_eq_right (div_nonpos_of_nonpos_of_nonneg
      (sub_nonpos.mpr ((hcap t).trans hle.le)) (ha t).le), h.zero _ hw']
  rw [hsum _ (hu t).1, hsum v h.shape, sub_sub_sub_cancel_left, abs_sub_comm,
    ← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  apply (Finset.sum_le_sum (fun i _ ↦ (hu t).2 (c * n * s.obs i ω)
    (mul_nonneg (by positivity) (hw i).le))).trans
  rw [Finset.sum_const, nsmul_eq_mul]
  have hle : (S.card : ℝ) ≤ M + 1 := (Nat.cast_le.mpr hcard).trans (le_add_of_nonneg_right
    zero_le_one)
  exact (mul_le_mul_of_nonneg_right hle he'.le).trans_eq (mul_div_cancel₀ _ (by positivity))

end Asymptotics.ThinEdge

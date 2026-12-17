module

public import Asymptotics.Families.EdgeBothFit

set_option linter.style.header false

/-! # First-order transfer at the edge scale

A differentiable chart for both constraints turns the scaled join and
width into a first-order approximation to the scaled regular parameter.
On bounded windows the error is uniformly small, so tightness and the
high-probability feasibility of the fit suffice to remove the window.

## Deviations

The conclusion concerns log broad width and shape in oriented units.
It describes fluctuations on scale n even when the linear term vanishes
in some directions.
-/

public section

open Real Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

variable {v c m : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {s : IIDSample P ν}
    {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}

theorem BothChart.delta (h : BothChart v S G) (hc : 0 < c)
    (fit : LineFit s L N φ v c m S D A r) (ht : FreeTight P D A r) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n : ℝ) • (jointTrial v n (r n ω) - (jointPoint v).truth) -
      fderiv ℝ G (0, 0) (D n ω / c, A n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.mpr ⟨fun _ h ↦ (not_lt_of_ge bot_le h).elim, ?_⟩
  intro b hb
  obtain ⟨δ, _, hδ, hδ'⟩ := ENNReal.lt_iff_exists_real_btwn.mp hb
  have hd := half_pos (ENNReal.ofReal_pos.mp hδ)
  obtain ⟨B, hB, hb⟩ := ht _ hd
  let M := B / c + B
  have hm : 0 < M := by unfold M; positivity
  let η := ε / 2 / M
  have he : 0 < η := div_pos (half_pos hε) hm
  have hdG := (h.2.1.differentiableAt one_ne_zero).hasFDerivAt.isLittleO.bound he
  have hp := (continuous_fst.tendsto ((0, 0), (jointPoint v).truth)).eventually hdG
  filter_upwards [hb, fit.exact.eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr hd)),
    line_window hc B (hp.and h.2.2), eventually_gt_atTop 0] with n ht' hf hw hn
  have hlo := (measure_union_le _ _).trans (add_le_add ht' hf.le)
  rw [← ENNReal.ofReal_add hd.le hd.le, add_halves] at hlo
  apply lt_of_le_of_lt _ hδ'
  refine le_trans (measure_mono ?_) hlo
  intro ω hbad
  by_contra hnot
  simp only [Set.mem_union, Set.mem_ofPred_eq, not_or, not_not] at hnot
  obtain ⟨⟨hD, hA, hr⟩, hex⟩ := hnot
  have ha := hex.1.1
  let x := (D n ω / (n * c), A n ω / n)
  let F := fderiv ℝ G (0, 0)
  have hn' : 0 < (n : ℝ) := by positivity
  obtain ⟨hg, hgraph⟩ := hw (D n ω) (A n ω) hD ha hA _ hr
  have hz : jointTrial v n (r n ω) = G x :=
    (hgraph (div_nonneg ha hn'.le)).mp hex.2.2.1
  have hy : (n : ℝ) • x = (D n ω / c, A n ω) := by
    ext <;> simp only [x, Prod.smul_fst, Prod.smul_snd, smul_eq_mul] <;> field_simp
  have hx : ‖(n : ℝ) • x‖ ≤ M := by
    rw [hy, Prod.norm_def, max_le_iff, Real.norm_eq_abs, Real.norm_eq_abs, abs_div,
      abs_of_pos hc, abs_of_nonneg ha]
    exact ⟨(div_le_div_of_nonneg_right hD hc.le).trans (le_add_of_nonneg_right hB.le),
      hA.trans (le_add_of_nonneg_left (by positivity))⟩
  have hrem : ‖G x - G (0, 0) - F x‖ ≤ η * ‖x‖ := by
    simpa only [x, F, show ((0, 0) : ℝ × ℝ) = 0 from rfl, sub_zero] using hg
  change ε ≤ ‖_ - (0 : JointParam)‖ at hbad
  rw [sub_zero, hz, ← h.1, ← hy, map_smul, ← smul_sub, norm_smul] at hbad
  rw [norm_smul] at hx
  have hlt : ε ≤ ε / 2 := calc
    _ ≤ ‖(n : ℝ)‖ * (η * ‖x‖) :=
      hbad.trans (mul_le_mul_of_nonneg_left hrem (norm_nonneg _))
    _ = η * (‖(n : ℝ)‖ * ‖x‖) := mul_left_comm _ _ _
    _ ≤ η * M := mul_le_mul_of_nonneg_left hx he.le
    _ = _ := div_mul_cancel₀ _ hm.ne'
  exact (half_lt_self hε).not_ge hlt

end Asymptotics.ThinEdge

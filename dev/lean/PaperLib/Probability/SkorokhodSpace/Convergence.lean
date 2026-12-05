module

public import PaperLib.Probability.SkorokhodSpace.Cylindrical

import Mathlib.Topology.MetricSpace.Algebra

/-!
# Locally Uniform Convergence and Extended Continuous Mapping on $D([0, \infty), E)$

This module develops pathwise convergence operations, arbitrary continuous post-composition,
supremum-norm and coordinate evaluation functionals, and the extended continuous mapping theorem
for sequences of Borel maps on the half-line Skorokhod space $D([0, \infty), E)$
(`ProbabilityTheory.SkorokhodSpace`).

## Main declarations

- **Locally uniform convergence at continuous limits**:
  `ProbabilityTheory.SkorokhodSpace.tendstoLocallyUniformly_iff_forall_Iic`,
  `ProbabilityTheory.SkorokhodSpace.tendsto_of_tendstoLocallyUniformly`,
  `ProbabilityTheory.SkorokhodSpace.tendsto_iff_tendstoLocallyUniformly_of_continuous`,
  `ProbabilityTheory.SkorokhodSpace.tendsto_iff_forall_Iic_of_continuous`,
  `ProbabilityTheory.SkorokhodSpace.exists_tendsto_and_not_tendstoLocallyUniformly`.
- **Pairing and algebraic operations on $D([0, \infty), E)$**:
  `ProbabilityTheory.SkorokhodSpace.pair`,
  `ProbabilityTheory.SkorokhodSpace.pointwiseSMul`,
  `ProbabilityTheory.SkorokhodSpace.instMul`,
  `ProbabilityTheory.SkorokhodSpace.tendstoLocallyUniformly_pair`,
  `ProbabilityTheory.SkorokhodSpace.tendstoLocallyUniformly_add`,
  `ProbabilityTheory.SkorokhodSpace.tendstoLocallyUniformly_pointwiseSMul`,
  `ProbabilityTheory.SkorokhodSpace.tendstoLocallyUniformly_mul`,
  `ProbabilityTheory.SkorokhodSpace.tendsto_pair_of_tendsto_of_continuous`,
  `ProbabilityTheory.SkorokhodSpace.tendsto_add_of_tendsto_of_continuous`,
  `ProbabilityTheory.SkorokhodSpace.tendsto_pointwiseSMul_of_tendsto_of_continuous`,
  `ProbabilityTheory.SkorokhodSpace.tendsto_mul_of_tendsto_of_continuous`.
- **Post-composition with an arbitrary continuous map**:
  `ProbabilityTheory.SkorokhodSpace.continuous_map`.
- **Coordinate evaluation and horizon-$T$ supremum norm**:
  `ProbabilityTheory.SkorokhodSpace.continuousAt_eval_of_continuousAt`,
  `ProbabilityTheory.SkorokhodSpace.supNormAt`,
  `ProbabilityTheory.SkorokhodSpace.supNormAt_nonneg`,
  `ProbabilityTheory.SkorokhodSpace.norm_le_supNormAt`,
  `ProbabilityTheory.SkorokhodSpace.supNormAt_le`,
  `ProbabilityTheory.SkorokhodSpace.supNormAt_zero_path`,
  `ProbabilityTheory.SkorokhodSpace.continuousAt_supNormAt_of_continuous`,
  `ProbabilityTheory.SkorokhodSpace.measurable_supNormAt`.
- **Extended continuous mapping theorem for sequences of maps**:
  `MeasureTheory.ProbabilityMeasure.tendsto_map_seq_of_ae_tendsto`,
  `MeasureTheory.TendstoInDistribution.comp_seq_of_ae_continuous`,
  `MeasureTheory.TendstoInDistribution.comp_seq_eval`,
  `ProbabilityTheory.SkorokhodSpace.tendstoInDistribution_comp_seq`.
-/

@[expose] public section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Topology Uniformity

namespace ProbabilityTheory.SkorokhodSpace

/-! ### 1. Equivalence of $J_1$-convergence and locally uniform convergence at continuous limits -/

section LocallyUniform

variable {α E : Type*} [PseudoMetricSpace E]

private lemma isCompact_Iic_nnreal (T : ℝ≥0) : IsCompact (Iic T) := by
  have hIic : Iic T = Icc 0 T := by ext s; simp
  rw [hIic]; exact isCompact_Icc

private lemma apply_le_add_one_and_dist_lt {x y : SkorokhodSpace E} {T t : ℝ≥0} {γ : TimeChange}
    {η δ : ℝ} (hγ : skorokhodCostAt x y T γ < η) (ht : t ≤ T) (hη1 : η ≤ 1) (hηδ : η ≤ δ) :
    γ t ≤ T + 1 ∧ dist (γ t) t < δ := by
  have htd : |(γ t : ℝ) - (t : ℝ)| < η :=
    ((abs_coe_sub_le_timeDistortion γ ht).trans
      (timeDistortion_le_skorokhodCostAt x y T γ)).trans_lt hγ
  refine ⟨?_, by rw [NNReal.dist_eq]; exact htd.trans_le hηδ⟩
  rw [← NNReal.coe_le_coe, NNReal.coe_add, NNReal.coe_one]
  have ht_coe : (t : ℝ) ≤ (T : ℝ) := NNReal.coe_le_coe.mpr ht
  linarith [(abs_lt.mp htd).2]

/-- On $\mathbb{R}_{\ge 0}$, locally uniform convergence of
$F : \alpha \to \mathbb{R}_{\ge 0} \to E$ to $f : \mathbb{R}_{\ge 0} \to E$ along $l$ is
equivalent to uniform convergence on $[0, T]$ for every horizon $T \in \mathbb{R}_{\ge 0}$. -/
theorem tendstoLocallyUniformly_iff_forall_Iic {l : Filter α} {F : α → ℝ≥0 → E} {f : ℝ≥0 → E} :
    TendstoLocallyUniformly F f l ↔
      ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε → ∀ᶠ a in l, ∀ t ≤ T, dist (F a t) (f t) < ε := by
  rw [tendstoLocallyUniformly_iff_forall_isCompact]
  refine ⟨fun h T ε hε ↦ ?_, fun h K hK ↦ Metric.tendstoUniformlyOn_iff.mpr fun ε hε ↦ ?_⟩
  · filter_upwards [Metric.tendstoUniformlyOn_iff.mp (h (Iic T) (isCompact_Iic_nnreal T)) ε hε]
      with a ha t ht
    rw [dist_comm]; exact ha t ht
  · rcases hK.isBounded.subset_ball (0 : ℝ≥0) with ⟨R, hKR⟩
    filter_upwards [h (Real.toNNReal (max R 0)) ε hε] with a ha t ht
    have hd : (t : ℝ) < R := by simpa [NNReal.dist_eq] using Metric.mem_ball.mp (hKR ht)
    rw [dist_comm]
    exact ha t
      ((Real.le_toNNReal_iff_coe_le (le_max_right R 0)).mpr (hd.le.trans (le_max_left R 0)))

/-- Locally uniform convergence of underlying paths on $\mathbb{R}_{\ge 0}$ implies convergence in
the Skorokhod $J_1$ topology on `SkorokhodSpace E`. -/
theorem tendsto_of_tendstoLocallyUniformly {l : Filter α} {u : α → SkorokhodSpace E}
    {x : SkorokhodSpace E} (h : TendstoLocallyUniformly (fun a t ↦ u a t) x l) :
    Tendsto u l (𝓝 x) :=
  tendsto_of_uniformOn_Iic (tendstoLocallyUniformly_iff_forall_Iic.mp h)

/-- If $x \in D([0, \infty), E)$ is continuous, then $J_1$-convergence $u_a \to x$ in
`SkorokhodSpace E` is equivalent to uniform convergence on $[0, T]$ for every
$T \in \mathbb{R}_{\ge 0}$. -/
theorem tendsto_iff_forall_Iic_of_continuous {l : Filter α} {u : α → SkorokhodSpace E}
    {x : SkorokhodSpace E} (hx : Continuous x) :
    Tendsto u l (𝓝 x) ↔
      ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε → ∀ᶠ a in l, ∀ t ≤ T, dist (u a t) (x t) < ε := by
  refine ⟨fun h T ε hε ↦ ?_, tendsto_of_uniformOn_Iic⟩
  have huc := (isCompact_Iic_nnreal (T + 1)).uniformContinuousOn_of_continuous hx.continuousOn
  rcases Metric.uniformContinuousOn_iff.mp huc (ε / 2) (half_pos hε) with ⟨δ, hδ, hxδ⟩
  let η : ℝ := min (min δ 1) (ε / 2)
  filter_upwards [(tendsto_iff_forall_skorokhodCostAt.mp h) T η
    (lt_min (lt_min hδ zero_lt_one) (half_pos hε))] with a ⟨γ, hγ⟩ t ht
  obtain ⟨hγ_le, hd_time⟩ := apply_le_add_one_and_dist_lt hγ ht
    ((min_le_left _ _).trans (min_le_right _ _)) ((min_le_left _ _).trans (min_le_left _ _))
  have h1 : dist (x (γ t)) (x t) < ε / 2 := hxδ (γ t) hγ_le t (ht.trans le_self_add) hd_time
  have h2 : dist (x (γ t)) (u a t) < ε / 2 :=
    ((dist_le_distSupAt x (u a) γ ht).trans
      (distSupAt_le_skorokhodCostAt x (u a) T γ)).trans_lt (hγ.trans_le (min_le_right _ _))
  linarith [dist_triangle (u a t) (x (γ t)) (x t), dist_comm (u a t) (x (γ t))]

/-- If $x \in D([0, \infty), E)$ is continuous, then convergence $u_a \to x$ in the Skorokhod $J_1$
topology is equivalent to locally uniform convergence on $\mathbb{R}_{\ge 0}$. -/
theorem tendsto_iff_tendstoLocallyUniformly_of_continuous {l : Filter α} {u : α → SkorokhodSpace E}
    {x : SkorokhodSpace E} (hx : Continuous x) :
    Tendsto u l (𝓝 x) ↔ TendstoLocallyUniformly (fun a t ↦ u a t) x l :=
  (tendsto_iff_forall_Iic_of_continuous hx).trans tendstoLocallyUniformly_iff_forall_Iic.symm

end LocallyUniform

section DiscontinuousJumpWitness

private noncomputable def jumpPivot (n : ℕ) : ℝ := 1 - 1 / ((n : ℝ) + 2)

private lemma jumpPivot_pos (n : ℕ) : 0 < jumpPivot n := by
  have : 1 / ((n : ℝ) + 2) < 1 := by
    rw [div_lt_one (by positivity)]; linarith [Nat.cast_nonneg (α := ℝ) n]
  dsimp only [jumpPivot]; linarith

private lemma jumpPivot_lt_one (n : ℕ) : jumpPivot n < 1 := by
  dsimp only [jumpPivot]; linarith [show (0 : ℝ) < 1 / ((n : ℝ) + 2) by positivity]

private noncomputable def jumpTimeChangeReal (n : ℕ) (x : ℝ) : ℝ :=
  if x ≤ jumpPivot n then x / jumpPivot n
  else if x ≤ 2 then 1 + (x - jumpPivot n) / (2 - jumpPivot n) else x

private lemma jumpTimeChangeReal_nonneg (n : ℕ) {x : ℝ} (hx : 0 ≤ x) :
    0 ≤ jumpTimeChangeReal n x := by
  have ha := jumpPivot_pos n; have ha1 := jumpPivot_lt_one n
  dsimp only [jumpTimeChangeReal]
  split_ifs with h1
  · exact div_nonneg hx ha.le
  · linarith [div_pos (sub_pos.mpr (lt_of_not_ge h1)) (by linarith : 0 < 2 - jumpPivot n)]
  · exact hx

private lemma strictMono_jumpTimeChangeReal (n : ℕ) : StrictMono (jumpTimeChangeReal n) := by
  intro x y hxy
  have ha := jumpPivot_pos n; have ha1 := jumpPivot_lt_one n
  have h2a : 0 < 2 - jumpPivot n := by linarith
  dsimp only [jumpTimeChangeReal]
  by_cases hx1 : x ≤ jumpPivot n
  · by_cases hy1 : y ≤ jumpPivot n
    · simp only [hx1, hy1, ↓reduceIte]; exact div_lt_div_of_pos_right hxy ha
    · have hx_le : x / jumpPivot n ≤ 1 := (div_le_one ha).mpr hx1
      by_cases hy2 : y ≤ 2 <;> simp only [hx1, hy1, hy2, ↓reduceIte]
      · linarith [div_pos (sub_pos.mpr (lt_of_not_ge hy1)) h2a]
      · linarith [lt_of_not_ge hy2]
  · have hy1 : ¬ y ≤ jumpPivot n := not_le.mpr ((lt_of_not_ge hx1).trans hxy)
    by_cases hx2 : x ≤ 2
    · have hx_le : (x - jumpPivot n) / (2 - jumpPivot n) ≤ 1 :=
        (div_le_one h2a).mpr (by linarith)
      by_cases hy2 : y ≤ 2 <;> simp only [hx1, hy1, hx2, hy2, ↓reduceIte]
      · linarith [div_lt_div_of_pos_right (sub_lt_sub_right hxy (jumpPivot n)) h2a]
      · linarith [lt_of_not_ge hy2]
    · have hy2 : ¬ y ≤ 2 := not_le.mpr ((lt_of_not_ge hx2).trans hxy)
      simp only [hx1, hy1, hx2, hy2, ↓reduceIte]; exact hxy

private noncomputable def jumpTimeChangeInvReal (n : ℕ) (y : ℝ) : ℝ :=
  if y ≤ 1 then jumpPivot n * y
  else if y ≤ 2 then jumpPivot n + (2 - jumpPivot n) * (y - 1) else y

private lemma jumpTimeChangeInvReal_nonneg (n : ℕ) {y : ℝ} (hy : 0 ≤ y) :
    0 ≤ jumpTimeChangeInvReal n y := by
  have ha := jumpPivot_pos n; have ha1 := jumpPivot_lt_one n
  dsimp only [jumpTimeChangeInvReal]
  split_ifs with h1
  · exact mul_nonneg ha.le hy
  · nlinarith [lt_of_not_ge h1]
  · exact hy

private lemma jumpTimeChangeReal_inv (n : ℕ) (y : ℝ) :
    jumpTimeChangeReal n (jumpTimeChangeInvReal n y) = y := by
  have ha := jumpPivot_pos n; have ha1 := jumpPivot_lt_one n
  have h2a : 0 < 2 - jumpPivot n := by linarith
  dsimp only [jumpTimeChangeReal, jumpTimeChangeInvReal]
  by_cases hy1 : y ≤ 1
  · simp only [hy1, mul_le_of_le_one_right ha.le hy1, ↓reduceIte, mul_div_cancel_left₀ y ha.ne']
  · by_cases hy2 : y ≤ 2
    · have hgt : ¬ jumpPivot n + (2 - jumpPivot n) * (y - 1) ≤ jumpPivot n :=
        not_le.mpr (lt_add_of_pos_right _ (mul_pos h2a (sub_pos.mpr (lt_of_not_ge hy1))))
      have hle2 : jumpPivot n + (2 - jumpPivot n) * (y - 1) ≤ 2 := by nlinarith
      simp only [hy1, hy2, hgt, hle2, ↓reduceIte]; field_simp [h2a.ne']; ring
    · simp only [hy1, hy2, not_le.mpr (ha1.trans (by linarith [lt_of_not_ge hy2])), ↓reduceIte]

private noncomputable def jumpTimeChange (n : ℕ) : TimeChange :=
  StrictMono.orderIsoOfRightInverse
    (fun t : ℝ≥0 ↦ Real.toNNReal (jumpTimeChangeReal n t))
    (fun s t hst ↦ by
      have hlt := strictMono_jumpTimeChangeReal n (NNReal.coe_lt_coe.mpr hst)
      exact (Real.toNNReal_lt_toNNReal_iff
        ((jumpTimeChangeReal_nonneg n (NNReal.coe_nonneg s)).trans_lt hlt)).mpr hlt)
    (fun s : ℝ≥0 ↦ Real.toNNReal (jumpTimeChangeInvReal n s))
    (fun s ↦ NNReal.coe_injective <| by
      rw [Real.coe_toNNReal _ (jumpTimeChangeReal_nonneg n (NNReal.coe_nonneg _)),
        Real.coe_toNNReal _ (jumpTimeChangeInvReal_nonneg n (NNReal.coe_nonneg s)),
        jumpTimeChangeReal_inv])

private lemma coe_jumpTimeChange (n : ℕ) (t : ℝ≥0) :
    (jumpTimeChange n t : ℝ) = jumpTimeChangeReal n t :=
  Real.coe_toNNReal _ (jumpTimeChangeReal_nonneg n (NNReal.coe_nonneg t))

private lemma abs_jumpTimeChange_sub_le (n : ℕ) (t : ℝ≥0) :
    |(jumpTimeChange n t : ℝ) - (t : ℝ)| ≤ 1 / ((n : ℝ) + 2) := by
  rw [coe_jumpTimeChange]
  let δ : ℝ := 1 / ((n : ℝ) + 2)
  have hδ_pos : 0 < δ := by positivity
  have ha := jumpPivot_pos n; have ha1 := jumpPivot_lt_one n
  have h2a : 0 < 2 - jumpPivot n := by linarith
  have ha_sum : jumpPivot n + δ = 1 := by dsimp only [jumpPivot, δ]; ring
  dsimp only [jumpTimeChangeReal]
  split_ifs with ht1 ht2
  · have hdiv_le : (t : ℝ) / jumpPivot n ≤ 1 := (div_le_one ha).mpr ht1
    have hcalc : (t : ℝ) / jumpPivot n - (t : ℝ) = ((t : ℝ) / jumpPivot n) * δ :=
      mul_right_cancel₀ ha.ne' <| by
        rw [sub_mul, div_mul_cancel₀ _ ha.ne', mul_right_comm, div_mul_cancel₀ _ ha.ne']
        nlinarith [ha_sum]
    rw [hcalc, abs_mul, abs_of_pos hδ_pos, abs_of_nonneg (div_nonneg (NNReal.coe_nonneg t) ha.le)]
    nlinarith
  · have hdiv_le : (2 - (t : ℝ)) / (2 - jumpPivot n) ≤ 1 :=
      (div_le_one h2a).mpr (by linarith [lt_of_not_ge ht1])
    have hcalc : 1 + ((t : ℝ) - jumpPivot n) / (2 - jumpPivot n) - (t : ℝ) =
        ((2 - (t : ℝ)) / (2 - jumpPivot n)) * δ :=
      mul_right_cancel₀ h2a.ne' <| by
        rw [sub_mul, add_mul, div_mul_cancel₀ _ h2a.ne', mul_right_comm, div_mul_cancel₀ _ h2a.ne']
        nlinarith [ha_sum]
    rw [hcalc, abs_mul, abs_of_pos hδ_pos, abs_of_nonneg (div_nonneg (sub_nonneg.mpr ht2) h2a.le)]
    nlinarith
  · rw [sub_self, abs_zero]; exact hδ_pos.le

/-- Hypothesis-sharpness counterexample for `tendsto_iff_tendstoLocallyUniformly_of_continuous`:
the shifted jump indicators $u_n = \mathbf{1}_{[1 - (n+2)^{-1}, \infty)}$ converge in the Skorokhod
$J_1$ topology on `SkorokhodSpace ℝ` to the discontinuous jump indicator
$x = \mathbf{1}_{[1, \infty)}$, yet fail to converge locally uniformly on $\mathbb{R}_{\ge 0}$. -/
theorem exists_tendsto_and_not_tendstoLocallyUniformly :
    ∃ (u : ℕ → SkorokhodSpace ℝ) (x : SkorokhodSpace ℝ),
      ¬ Continuous x ∧ Tendsto u atTop (𝓝 x) ∧
        ¬ TendstoLocallyUniformly (fun n t ↦ u n t) x atTop := by
  let x : SkorokhodSpace ℝ := ⟨fun t ↦ if (1 : ℝ≥0) ≤ t then 1 else 0, isCadlag_indicator_Ici_one⟩
  let a : ℕ → ℝ≥0 := fun n ↦ Real.toNNReal (jumpPivot n)
  have ha_coe : ∀ n, (a n : ℝ) = jumpPivot n := fun n ↦ Real.coe_toNNReal _ (jumpPivot_pos n).le
  have hlt : ∀ n, a n < 1 := fun n ↦ by
    rw [← NNReal.coe_lt_coe, NNReal.coe_one, ha_coe]; exact jumpPivot_lt_one n
  have ha_cadlag : ∀ n : ℕ, IsCadlag (fun t : ℝ≥0 ↦ if a n ≤ t then (1 : ℝ) else 0) := fun n ↦ by
    have hc : 0 < (a n : ℝ) := by rw [ha_coe]; exact jumpPivot_pos n
    have heq : (fun t : ℝ≥0 ↦ if a n ≤ t then (1 : ℝ) else 0) =
        fun t : ℝ≥0 ↦ (fun k : ℕ ↦ if 1 ≤ k then (1 : ℝ) else 0) ⌊(1 / (a n : ℝ)) * (t : ℝ)⌋₊ := by
      ext t; simp only [Nat.one_le_floor_iff, one_div]
      simp [show (a n ≤ t ↔ 1 ≤ (a n : ℝ)⁻¹ * (t : ℝ)) by
        rw [← NNReal.coe_le_coe, inv_mul_eq_div, one_le_div hc]]
    rw [heq]
    exact isCadlag_floor_mul (fun k : ℕ ↦ if 1 ≤ k then (1 : ℝ) else 0)
      (c := 1 / (a n : ℝ)) (by positivity)
  let u : ℕ → SkorokhodSpace ℝ := fun n ↦ ⟨fun t ↦ if a n ≤ t then 1 else 0, ha_cadlag n⟩
  refine ⟨u, x, ?_, ?_, ?_⟩
  · intro hx
    have h0 : Tendsto (fun n : ℕ ↦ 1 / ((n : ℝ) + 2)) atTop (𝓝 0) := by
      have heq : (fun n : ℕ ↦ 1 / ((n : ℝ) + 2)) =
          (fun m : ℕ ↦ 1 / ((m : ℝ) + 1)) ∘ (fun n : ℕ ↦ n + 1) := by ext n; simp; ring
      rw [heq]
      exact (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).comp (tendsto_add_atTop_nat 1)
    have hseq : Tendsto a atTop (𝓝 (1 : ℝ≥0)) := by
      simpa [a, jumpPivot, Function.comp_def] using
        continuous_real_toNNReal.continuousAt.tendsto.comp
          ((tendsto_const_nhds (x := (1 : ℝ))).sub h0)
    have hlim := (hx.continuousAt (x := 1)).tendsto.comp hseq
    have hval : (fun n ↦ x (a n)) = fun _ ↦ 0 := funext fun n ↦ by simp [x, not_le.mpr (hlt n)]
    rw [Function.comp_def, hval, show x 1 = 1 by simp [x]] at hlim
    exact one_ne_zero (tendsto_nhds_unique hlim tendsto_const_nhds)
  · rw [tendsto_iff_forall_skorokhodCostAt]; intro T ε hε
    obtain ⟨N, hN⟩ := exists_nat_one_div_lt hε
    filter_upwards [eventually_ge_atTop N] with n hn
    have hbound : 1 / ((n : ℝ) + 2) < ε :=
      (one_div_le_one_div_of_le (by positivity)
        (by linarith [show (N : ℝ) ≤ (n : ℝ) from Nat.cast_le.mpr hn])).trans_lt hN
    refine ⟨jumpTimeChange n, (skorokhodCostAt_le_iff.mpr
      ⟨timeDistortion_le fun t _ ↦ abs_jumpTimeChange_sub_le n t,
        distSupAt_le fun t _ ↦ ?_⟩).trans_lt hbound⟩
    have h1 : (1 : ℝ≥0) = jumpTimeChange n (a n) := NNReal.coe_injective <| by
      rw [coe_jumpTimeChange, NNReal.coe_one, jumpTimeChangeReal, ha_coe]
      simp [(jumpPivot_pos n).ne']
    have hiff : (1 : ℝ≥0) ≤ jumpTimeChange n t ↔ a n ≤ t := by rw [h1, (jumpTimeChange n).le_iff_le]
    have hxun : x (jumpTimeChange n t) = u n t := by
      dsimp only [x, u, coe_mk]
      by_cases h : a n ≤ t <;> simp [h, hiff]
    rw [hxun, dist_self]; positivity
  · intro hlu
    rcases ((tendstoLocallyUniformly_iff_forall_Iic.mp hlu) 1 (1 / 2) (by norm_num)).exists with
      ⟨n, hn⟩
    have hdist := hn (a n) (hlt n).le
    rw [show u n (a n) = 1 by simp [u], show x (a n) = 0 by simp [x, not_le.mpr (hlt n)],
      Real.dist_eq] at hdist
    norm_num at hdist

end DiscontinuousJumpWitness

/-! ### 2. Pairing and algebraic operations on $D([0, \infty), E)$ -/

section PairingAndAlgebra

/-- Coordinatewise pairing of two càdlàg paths into `SkorokhodSpace (E × F)`. -/
def pair {E F : Type*} [TopologicalSpace E] [TopologicalSpace F]
    (x : SkorokhodSpace E) (y : SkorokhodSpace F) : SkorokhodSpace (E × F) :=
  ⟨fun t ↦ (x t, y t), x.isCadlag.continuous_comp₂ y.isCadlag continuous_id⟩

lemma pair_def {E F : Type*} [TopologicalSpace E] [TopologicalSpace F]
    (x : SkorokhodSpace E) (y : SkorokhodSpace F) :
    x.pair y = ⟨fun t ↦ (x t, y t), x.isCadlag.continuous_comp₂ y.isCadlag continuous_id⟩ := rfl

@[simp, grind =]
lemma pair_apply {E F : Type*} [TopologicalSpace E] [TopologicalSpace F]
    (x : SkorokhodSpace E) (y : SkorokhodSpace F) (t : ℝ≥0) :
    x.pair y t = (x t, y t) := rfl

/-- Pointwise scalar multiplication of a càdlàg path $f \in D([0, \infty), E)$ by a scalar càdlàg
path $g \in D([0, \infty), R)$. -/
def pointwiseSMul {R E : Type*} [TopologicalSpace R] [TopologicalSpace E]
    [SMul R E] [ContinuousSMul R E]
    (g : SkorokhodSpace R) (f : SkorokhodSpace E) : SkorokhodSpace E :=
  ⟨fun t ↦ g t • f t, g.isCadlag.continuous_comp₂ f.isCadlag continuous_smul⟩

lemma pointwiseSMul_def {R E : Type*} [TopologicalSpace R] [TopologicalSpace E]
    [SMul R E] [ContinuousSMul R E]
    (g : SkorokhodSpace R) (f : SkorokhodSpace E) :
    pointwiseSMul g f =
      ⟨fun t ↦ g t • f t, g.isCadlag.continuous_comp₂ f.isCadlag continuous_smul⟩ := rfl

@[simp, grind =]
lemma pointwiseSMul_apply {R E : Type*} [TopologicalSpace R] [TopologicalSpace E]
    [SMul R E] [ContinuousSMul R E]
    (g : SkorokhodSpace R) (f : SkorokhodSpace E) (t : ℝ≥0) :
    pointwiseSMul g f t = g t • f t := rfl

/-- Pointwise multiplication on `SkorokhodSpace R` when multiplication on `R` is continuous. -/
instance instMul {R : Type*} [TopologicalSpace R] [Mul R] [ContinuousMul R] :
    Mul (SkorokhodSpace R) :=
  ⟨fun f g ↦ ⟨fun t ↦ f t * g t, f.isCadlag.mul g.isCadlag⟩⟩

@[simp, grind =]
lemma mul_apply {R : Type*} [TopologicalSpace R] [Mul R] [ContinuousMul R]
    (f g : SkorokhodSpace R) (t : ℝ≥0) : (f * g) t = f t * g t := rfl

/-- Locally uniform convergence on $\mathbb{R}_{\ge 0}$ is preserved under `SkorokhodSpace.pair`. -/
theorem tendstoLocallyUniformly_pair {α E F : Type*} [PseudoMetricSpace E] [PseudoMetricSpace F]
    {l : Filter α} {u : α → SkorokhodSpace E} {v : α → SkorokhodSpace F}
    {x : SkorokhodSpace E} {y : SkorokhodSpace F}
    (hu : TendstoLocallyUniformly (fun a t ↦ u a t) x l)
    (hv : TendstoLocallyUniformly (fun a t ↦ v a t) y l) :
    TendstoLocallyUniformly (fun a t ↦ (u a).pair (v a) t) (x.pair y) l :=
  hu.prodMk hv

/-- Locally uniform convergence on $\mathbb{R}_{\ge 0}$ is preserved under pointwise addition on
`SkorokhodSpace E`. -/
theorem tendstoLocallyUniformly_add {α E : Type*} [SeminormedAddCommGroup E]
    {l : Filter α} {u v : α → SkorokhodSpace E} {x y : SkorokhodSpace E}
    (hu : TendstoLocallyUniformly (fun a t ↦ u a t) x l)
    (hv : TendstoLocallyUniformly (fun a t ↦ v a t) y l) :
    TendstoLocallyUniformly (fun a t ↦ (u a + v a) t) (x + y) l :=
  hu.add hv

private lemma isBoundedUnder_dist_zero_of_skorokhod {E : Type*} [SeminormedAddCommGroup E]
    (f : SkorokhodSpace E) (t : ℝ≥0) :
    (𝓝 t).IsBoundedUnder (· ≤ ·) (fun s ↦ dist (f s) 0) := by
  obtain ⟨s, hs_nhds, hs_bdd⟩ := f.isCadlag.isLocallyBounded t
  rcases hs_bdd.subset_closedBall 0 with ⟨R, hR⟩
  exact ⟨R, eventually_map.mpr (Filter.mem_of_superset hs_nhds
    fun y hy ↦ Metric.mem_closedBall.mp (hR ⟨y, hy, rfl⟩))⟩

/-- Locally uniform convergence on $\mathbb{R}_{\ge 0}$ is preserved under `pointwiseSMul` for any
càdlàg limits $x \in D([0, \infty), E)$ and $g \in D([0, \infty), \mathbb{R})$. -/
theorem tendstoLocallyUniformly_pointwiseSMul {α E : Type*} [SeminormedAddCommGroup E]
    [NormedSpace ℝ E] {l : Filter α} {w : α → SkorokhodSpace ℝ} {u : α → SkorokhodSpace E}
    {g : SkorokhodSpace ℝ} {x : SkorokhodSpace E}
    (hw : TendstoLocallyUniformly (fun a t ↦ w a t) g l)
    (hu : TendstoLocallyUniformly (fun a t ↦ u a t) x l) :
    TendstoLocallyUniformly (fun a t ↦ pointwiseSMul (w a) (u a) t) (pointwiseSMul g x) l :=
  hw.smul₀_of_isBoundedUnder hu (isBoundedUnder_dist_zero_of_skorokhod g)
    (isBoundedUnder_dist_zero_of_skorokhod x)

/-- Locally uniform convergence on $\mathbb{R}_{\ge 0}$ is preserved under pointwise multiplication
on `SkorokhodSpace ℝ`. -/
theorem tendstoLocallyUniformly_mul {α : Type*} {l : Filter α}
    {w u : α → SkorokhodSpace ℝ} {g x : SkorokhodSpace ℝ}
    (hw : TendstoLocallyUniformly (fun a t ↦ w a t) g l)
    (hu : TendstoLocallyUniformly (fun a t ↦ u a t) x l) :
    TendstoLocallyUniformly (fun a t ↦ (w a * u a) t) (g * x) l :=
  tendstoLocallyUniformly_pointwiseSMul hw hu

/-- If $u_a \to x$ in `SkorokhodSpace E`, $v_a \to y$ in `SkorokhodSpace F`, and $y$ is continuous,
then `(u a).pair (v a)` converges to `x.pair y` in `SkorokhodSpace (E × F)`. -/
theorem tendsto_pair_of_tendsto_of_continuous {α E F : Type*}
    [PseudoMetricSpace E] [PseudoMetricSpace F] {l : Filter α}
    {u : α → SkorokhodSpace E} {v : α → SkorokhodSpace F}
    {x : SkorokhodSpace E} {y : SkorokhodSpace F}
    (hu : Tendsto u l (𝓝 x)) (hv : Tendsto v l (𝓝 y)) (hy : Continuous y) :
    Tendsto (fun a ↦ (u a).pair (v a)) l (𝓝 (x.pair y)) := by
  rw [tendsto_iff_forall_skorokhodCostAt]; intro T ε hε
  have huc := (isCompact_Iic_nnreal (T + 1)).uniformContinuousOn_of_continuous hy.continuousOn
  rcases Metric.uniformContinuousOn_iff.mp huc (ε / 3) (by positivity) with ⟨δ, hδ, hyδ⟩
  let η : ℝ := min (min δ 1) (ε / 3)
  have hv_unif := (tendsto_iff_forall_Iic_of_continuous hy).mp hv T (ε / 3) (by positivity)
  filter_upwards [(tendsto_iff_forall_skorokhodCostAt.mp hu) T η
    (lt_min (lt_min hδ zero_lt_one) (by positivity)), hv_unif] with a ⟨γ, hγ⟩ hva
  refine ⟨γ, max_lt ?_ ?_⟩
  · exact ((timeDistortion_le_skorokhodCostAt x (u a) T γ).trans_lt hγ).trans
      ((min_le_right _ _).trans_lt (by linarith))
  · refine (distSupAt_le (c := max η (2 * (ε / 3))) fun t ht ↦ ?_).trans_lt
      (max_lt ((min_le_right _ _).trans_lt (by linarith)) (by linarith))
    rw [pair_apply, pair_apply, Prod.dist_eq]
    refine max_le_max (((dist_le_distSupAt x (u a) γ ht).trans
      (distSupAt_le_skorokhodCostAt x (u a) T γ)).trans hγ.le) ?_
    obtain ⟨hγ_le, hd_time⟩ := apply_le_add_one_and_dist_lt hγ ht
      ((min_le_left _ _).trans (min_le_right _ _)) ((min_le_left _ _).trans (min_le_left _ _))
    have h1 : dist (y (γ t)) (y t) < ε / 3 := hyδ (γ t) hγ_le t (ht.trans le_self_add) hd_time
    have h2 : dist (y t) (v a t) < ε / 3 := by rw [dist_comm]; exact hva t ht
    linarith [dist_triangle (y (γ t)) (y t) (v a t)]

end PairingAndAlgebra

/-! ### 3. Post-composition with an arbitrary continuous map and continuous-limit algebra -/

section ContinuousPostComposition

/-- On any proper pseudometric space $E$ (in particular $\mathbb{R}$, $\mathbb{R}^d$, and all
finite-dimensional normed spaces), post-composition `SkorokhodSpace.map φ hφ` by an arbitrary
continuous map $\varphi : E \to F$ into a pseudometric space $F$ is continuous in the Skorokhod
$J_1$ topology. -/
theorem continuous_map {E F : Type*} [PseudoMetricSpace E] [ProperSpace E] [PseudoMetricSpace F]
    (φ : E → F) (hφ : Continuous φ) :
    Continuous (map φ hφ) := by
  rw [continuous_iff_continuousAt]; intro x
  rw [ContinuousAt, tendsto_iff_forall_skorokhodCostAt]; intro T ε hε
  rcases (isBounded_image_Iic x (T + 1)).subset_closedBall (x 0) with ⟨R, hR⟩
  have huc : UniformContinuousOn φ (Metric.closedBall (x 0) (R + 1)) :=
    (isCompact_closedBall (x 0) (R + 1)).uniformContinuousOn_of_continuous hφ.continuousOn
  rcases Metric.uniformContinuousOn_iff.mp huc (ε / 2) (half_pos hε) with ⟨δ, hδ, hφδ⟩
  let η : ℝ := min (min δ 1) (ε / 2)
  filter_upwards [(nhds_hasBasis x).mem_of_mem (i := (T, η))
    (lt_min (lt_min hδ zero_lt_one) (half_pos hε))] with y ⟨γ, hγ⟩
  refine ⟨γ, max_lt (((timeDistortion_le_skorokhodCostAt x y T γ).trans_lt hγ).trans
    ((min_le_right _ _).trans_lt (half_lt_self hε))) ?_⟩
  refine (distSupAt_le (c := ε / 2) fun t ht ↦ ?_).trans_lt (half_lt_self hε)
  have hη1 : η ≤ 1 := (min_le_left _ _).trans (min_le_right _ _)
  obtain ⟨hγ_le, _⟩ := apply_le_add_one_and_dist_lt hγ ht hη1
    ((min_le_left _ _).trans (min_le_left _ _))
  have hx_mem : x (γ t) ∈ Metric.closedBall (x 0) R := hR ⟨γ t, hγ_le, rfl⟩
  have hxy_lt : dist (x (γ t)) (y t) < η :=
    ((dist_le_distSupAt x y γ ht).trans (distSupAt_le_skorokhodCostAt x y T γ)).trans_lt hγ
  have hy_mem : y t ∈ Metric.closedBall (x 0) (R + 1) := by
    rw [Metric.mem_closedBall] at hx_mem ⊢
    have hd : dist (y t) (x (γ t)) ≤ 1 := by rw [dist_comm]; exact hxy_lt.le.trans hη1
    linarith [dist_triangle (y t) (x (γ t)) (x 0)]
  exact (hφδ (x (γ t)) (Metric.closedBall_subset_closedBall (by linarith) hx_mem) (y t) hy_mem
    (hxy_lt.trans_le ((min_le_left _ _).trans (min_le_left _ _)))).le

/-- Addition in `SkorokhodSpace E` is $J_1$-convergent whenever one of the two summand limits is
continuous. -/
theorem tendsto_add_of_tendsto_of_continuous {α E : Type*} [SeminormedAddCommGroup E]
    {l : Filter α} {u v : α → SkorokhodSpace E} {x y : SkorokhodSpace E}
    (hu : Tendsto u l (𝓝 x)) (hv : Tendsto v l (𝓝 y)) (hy : Continuous y) :
    Tendsto (fun a ↦ u a + v a) l (𝓝 (x + y)) :=
  (continuous_map_of_lipschitzWith
    (LipschitzWith.prod_fst.add LipschitzWith.prod_snd)).continuousAt.tendsto.comp
    (tendsto_pair_of_tendsto_of_continuous hu hv hy)

/-- Pointwise scalar multiplication `pointwiseSMul (w a) (u a)` in `SkorokhodSpace E` converges in
the $J_1$ topology whenever $u_a \to x$ in `SkorokhodSpace E`, $w_a \to g$ in `SkorokhodSpace ℝ`,
and $g$ is continuous. -/
theorem tendsto_pointwiseSMul_of_tendsto_of_continuous {α E : Type*}
    [SeminormedAddCommGroup E] [NormedSpace ℝ E] {l : Filter α}
    {w : α → SkorokhodSpace ℝ} {u : α → SkorokhodSpace E}
    {g : SkorokhodSpace ℝ} {x : SkorokhodSpace E}
    (hw : Tendsto w l (𝓝 g)) (hu : Tendsto u l (𝓝 x)) (hg : Continuous g) :
    Tendsto (fun a ↦ pointwiseSMul (w a) (u a)) l (𝓝 (pointwiseSMul g x)) := by
  rw [tendsto_iff_forall_skorokhodCostAt]; intro T ε hε
  rcases (isBounded_image_Iic x (T + 1)).exists_pos_norm_le with ⟨Mx, hMx_pos, hMx⟩
  rcases (isBounded_image_Iic g (T + 1)).exists_pos_norm_le with ⟨Mg, _, hMg⟩
  have huc := (isCompact_Iic_nnreal (T + 1)).uniformContinuousOn_of_continuous hg.continuousOn
  rcases Metric.uniformContinuousOn_iff.mp huc (ε / (4 * Mx)) (by positivity) with ⟨δ, hδ, hgδ⟩
  let η : ℝ := min (min δ 1) (min (ε / (4 * (Mg + 1))) (ε / 2))
  have hw_unif := (tendsto_iff_forall_Iic_of_continuous hg).mp hw T
    (min 1 (ε / (4 * (Mx + 1)))) (lt_min zero_lt_one (by positivity))
  filter_upwards [(tendsto_iff_forall_skorokhodCostAt.mp hu) T η
    (lt_min (lt_min hδ zero_lt_one) (lt_min (by positivity) (half_pos hε))), hw_unif]
    with a ⟨γ, hγ⟩ hwa
  refine ⟨γ, max_lt (((timeDistortion_le_skorokhodCostAt x (u a) T γ).trans_lt hγ).trans
    (((min_le_right _ _).trans (min_le_right _ _)).trans_lt (half_lt_self hε))) ?_⟩
  refine (distSupAt_le (c := (3 / 4 : ℝ) * ε) fun t ht ↦ ?_).trans_lt (by linarith)
  rw [pointwiseSMul_apply, pointwiseSMul_apply, dist_eq_norm]
  obtain ⟨hγ_le, hd_time⟩ := apply_le_add_one_and_dist_lt hγ ht
    ((min_le_left _ _).trans (min_le_right _ _)) ((min_le_left _ _).trans (min_le_left _ _))
  have hx_norm : ‖x (γ t)‖ ≤ Mx := hMx (x (γ t)) ⟨γ t, hγ_le, rfl⟩
  have hg_norm : ‖g t‖ ≤ Mg := hMg (g t) ⟨t, ht.trans le_self_add, rfl⟩
  have hwa_norm : ‖w a t‖ ≤ Mg + 1 := by
    have hd : ‖w a t - g t‖ < 1 := by
      simpa [dist_eq_norm] using (hwa t ht).trans_le (min_le_left _ _)
    linarith [norm_sub_norm_le (w a t) (g t)]
  have hg_diff : ‖g (γ t) - g t‖ ≤ ε / (4 * Mx) := by
    simpa [dist_eq_norm] using (hgδ (γ t) hγ_le t (ht.trans le_self_add) hd_time).le
  have hwa_diff : ‖g t - w a t‖ ≤ ε / (4 * (Mx + 1)) := by
    simpa [dist_eq_norm, norm_sub_rev] using (hwa t ht).le.trans (min_le_right _ _)
  have hux_diff : ‖x (γ t) - u a t‖ ≤ ε / (4 * (Mg + 1)) := by
    rw [← dist_eq_norm]
    exact (((dist_le_distSupAt x (u a) γ ht).trans
      (distSupAt_le_skorokhodCostAt x (u a) T γ)).trans_lt hγ).le.trans
      ((min_le_right _ _).trans (min_le_left _ _))
  have hdecomp : g (γ t) • x (γ t) - w a t • u a t =
      (g (γ t) - g t) • x (γ t) + (g t - w a t) • x (γ t) + w a t • (x (γ t) - u a t) := by
    rw [sub_smul, sub_smul, smul_sub]; abel
  rw [hdecomp]
  have hterm1 : ‖(g (γ t) - g t) • x (γ t)‖ ≤ ε / 4 := by
    rw [norm_smul]
    exact (mul_le_mul hg_diff hx_norm (norm_nonneg _) (by positivity)).trans_eq
      (by field_simp [hMx_pos.ne'])
  have hterm2 : ‖(g t - w a t) • x (γ t)‖ ≤ ε / 4 := by
    rw [norm_smul]
    exact (mul_le_mul hwa_diff (by linarith : ‖x (γ t)‖ ≤ Mx + 1) (norm_nonneg _)
      (by positivity)).trans_eq (by field_simp [show Mx + 1 ≠ 0 by positivity])
  have hterm3 : ‖w a t • (x (γ t) - u a t)‖ ≤ ε / 4 := by
    rw [norm_smul]
    exact (mul_le_mul hwa_norm hux_diff (norm_nonneg _) (by positivity)).trans_eq
      (by field_simp [show Mg + 1 ≠ 0 by positivity])
  have htri := (norm_add_le _ _).trans
    (add_le_add (norm_add_le ((g (γ t) - g t) • x (γ t)) ((g t - w a t) • x (γ t)))
      (le_refl ‖w a t • (x (γ t) - u a t)‖))
  linarith

/-- Pointwise multiplication `(u a) * (v a)` in `SkorokhodSpace ℝ` converges in the $J_1$ topology
to `x * y` whenever $u_a \to x$, $v_a \to y$, and $y$ is continuous. -/
theorem tendsto_mul_of_tendsto_of_continuous {α : Type*} {l : Filter α}
    {u v : α → SkorokhodSpace ℝ} {x y : SkorokhodSpace ℝ}
    (hu : Tendsto u l (𝓝 x)) (hv : Tendsto v l (𝓝 y)) (hy : Continuous y) :
    Tendsto (fun a ↦ u a * v a) l (𝓝 (x * y)) := by
  have heq : ∀ f g : SkorokhodSpace ℝ, g * f = pointwiseSMul f g := fun f g ↦ by
    ext t; exact mul_comm (g t) (f t)
  simpa only [heq] using tendsto_pointwiseSMul_of_tendsto_of_continuous hv hu hy

end ContinuousPostComposition

/-! ### 4. Coordinate evaluation and horizon-$T$ supremum norm -/

section EvalAndSupNorm

/-- Coordinate evaluation $y \mapsto y(t)$ on `SkorokhodSpace E` is continuous at every path
$x \in D([0, \infty), E)$ that is continuous at $t \in \mathbb{R}_{\ge 0}$. -/
theorem continuousAt_eval_of_continuousAt {E : Type*} [PseudoMetricSpace E]
    {x : SkorokhodSpace E} {t : ℝ≥0} (hx : ContinuousAt x t) :
    ContinuousAt (fun y : SkorokhodSpace E ↦ y t) x := by
  rw [ContinuousAt, Metric.tendsto_nhds]; intro ε hε
  rcases Metric.continuousAt_iff.mp hx (ε / 2) (half_pos hε) with ⟨δ, hδ, hxδ⟩
  filter_upwards [(nhds_hasBasis x).mem_of_mem (i := (t, min δ (ε / 2)))
    (lt_min hδ (half_pos hε))] with y ⟨γ, hγ⟩
  have hdt : dist (γ t) t < δ := by
    rw [NNReal.dist_eq]
    exact (((abs_coe_sub_le_timeDistortion γ le_rfl).trans
      (timeDistortion_le_skorokhodCostAt x y t γ)).trans_lt hγ).trans_le (min_le_left _ _)
  have h1 : dist (x (γ t)) (x t) < ε / 2 := hxδ hdt
  have h2 : dist (x (γ t)) (y t) < ε / 2 :=
    (((dist_le_distSupAt x y γ le_rfl).trans
      (distSupAt_le_skorokhodCostAt x y t γ)).trans_lt hγ).trans_le (min_le_right _ _)
  linarith [dist_triangle (y t) (x (γ t)) (x t), dist_comm (y t) (x (γ t))]

/-- The horizon-$T$ supremum norm $\sup_{t \in [0, T]} \|x(t)\|$ on `SkorokhodSpace E`. -/
noncomputable def supNormAt {E : Type*} [SeminormedAddCommGroup E]
    (T : ℝ≥0) (x : SkorokhodSpace E) : ℝ :=
  ⨆ t : Iic T, ‖x t.1‖

lemma supNormAt_def {E : Type*} [SeminormedAddCommGroup E] (T : ℝ≥0) (x : SkorokhodSpace E) :
    supNormAt T x = ⨆ t : Iic T, ‖x t.1‖ := rfl

private lemma bddAbove_range_norm_Iic {E : Type*} [SeminormedAddCommGroup E]
    (T : ℝ≥0) (x : SkorokhodSpace E) :
    BddAbove (range fun t : Iic T ↦ ‖x t.1‖) := by
  rcases (isBounded_image_Iic x T).exists_pos_norm_le with ⟨M, _, hM⟩
  exact ⟨M, by rintro _ ⟨t, rfl⟩; exact hM (x t.1) ⟨t.1, t.2, rfl⟩⟩

/-- For every $t \le T$, $\|x(t)\| \le \mathrm{supNormAt}(T, x)$. -/
theorem norm_le_supNormAt {E : Type*} [SeminormedAddCommGroup E]
    {T t : ℝ≥0} (ht : t ≤ T) (x : SkorokhodSpace E) :
    ‖x t‖ ≤ supNormAt T x :=
  le_ciSup (bddAbove_range_norm_Iic T x) ⟨t, ht⟩

/-- The horizon-$T$ supremum norm `supNormAt T x` is non-negative. -/
theorem supNormAt_nonneg {E : Type*} [SeminormedAddCommGroup E]
    (T : ℝ≥0) (x : SkorokhodSpace E) :
    0 ≤ supNormAt T x :=
  (norm_nonneg (x 0)).trans (norm_le_supNormAt (zero_le : (0 : ℝ≥0) ≤ T) x)

/-- Upper bound criterion for `supNormAt T x`: if $\|x(t)\| \le c$ for all $t \le T$, then
$\mathrm{supNormAt}(T, x) \le c$. -/
theorem supNormAt_le {E : Type*} [SeminormedAddCommGroup E]
    {T : ℝ≥0} {x : SkorokhodSpace E} {c : ℝ} (hc : ∀ t ≤ T, ‖x t‖ ≤ c) :
    supNormAt T x ≤ c := by
  have : Nonempty (Iic T) := ⟨⟨0, (zero_le : (0 : ℝ≥0) ≤ T)⟩⟩
  exact ciSup_le fun t ↦ hc t.1 t.2

/-- The horizon-$T$ supremum norm of the identically zero path is $0$. -/
@[simp]
theorem supNormAt_zero_path {E : Type*} [SeminormedAddCommGroup E] (T : ℝ≥0) :
    supNormAt T (0 : SkorokhodSpace E) = 0 :=
  le_antisymm (supNormAt_le fun _ _ ↦ by simp) (supNormAt_nonneg T 0)

/-- The horizon-$T$ supremum norm functional `supNormAt T` is continuous at every continuous path
$x \in D([0, \infty), E)$ in the Skorokhod $J_1$ topology. -/
theorem continuousAt_supNormAt_of_continuous {E : Type*} [SeminormedAddCommGroup E]
    (T : ℝ≥0) {x : SkorokhodSpace E} (hx : Continuous x) :
    ContinuousAt (supNormAt T) x := by
  rw [ContinuousAt, Metric.tendsto_nhds]; intro ε hε
  filter_upwards [(tendsto_iff_forall_Iic_of_continuous hx).mp tendsto_id T (ε / 2)
    (half_pos hε)] with y hy
  have h1 : supNormAt T y - supNormAt T x ≤ ε / 2 :=
    sub_le_iff_le_add'.mpr <| supNormAt_le fun t ht ↦ by
      have hd : ‖y t - x t‖ ≤ ε / 2 := by simpa [dist_eq_norm] using (hy t ht).le
      linarith [norm_sub_norm_le (y t) (x t), norm_le_supNormAt ht x]
  have h2 : supNormAt T x - supNormAt T y ≤ ε / 2 :=
    sub_le_iff_le_add'.mpr <| supNormAt_le fun t ht ↦ by
      have hd : ‖x t - y t‖ ≤ ε / 2 := by simpa [dist_eq_norm, norm_sub_rev] using (hy t ht).le
      linarith [norm_sub_norm_le (x t) (y t), norm_le_supNormAt ht y]
  rw [Real.dist_eq]
  exact (abs_sub_le_iff.mpr ⟨h1, h2⟩).trans_lt (half_lt_self hε)

private lemma supNormAt_eq_max_iSup_rat (T : ℝ≥0) (x : SkorokhodSpace ℝ) :
    supNormAt T x = max ‖x T‖ (⨆ q : {q : ℚ // 0 ≤ q ∧ (q : ℝ) ≤ (T : ℝ)},
      ‖x (Real.toNNReal (q.1 : ℝ))‖) := by
  let S := {q : ℚ // 0 ≤ q ∧ (q : ℝ) ≤ (T : ℝ)}
  have : Nonempty S := ⟨⟨0, le_rfl, by simp⟩⟩
  have hq_le : ∀ q : S, Real.toNNReal (q.1 : ℝ) ≤ T := fun q ↦
    Real.toNNReal_le_iff_le_coe.mpr q.2.2
  have hbdd : BddAbove (range fun q : S ↦ ‖x (Real.toNNReal (q.1 : ℝ))‖) :=
    ⟨supNormAt T x, by rintro _ ⟨q, rfl⟩; exact norm_le_supNormAt (hq_le q) x⟩
  refine le_antisymm (supNormAt_le fun t ht ↦ ?_)
    (max_le (norm_le_supNormAt le_rfl x) (ciSup_le fun q ↦ norm_le_supNormAt (hq_le q) x))
  rcases eq_or_lt_of_le ht with rfl | hlt
  · exact le_max_left _ _
  · refine le_of_forall_pos_le_add fun ε hε ↦ ?_
    rcases Metric.tendsto_nhdsWithin_nhds.mp (x.isRightContinuous t) ε hε with ⟨δ, hδ, hxδ⟩
    obtain ⟨q₀, hq_gt, hq_lt⟩ := exists_rat_btwn
      (lt_min (NNReal.coe_lt_coe.mpr hlt) (lt_add_of_pos_right (t : ℝ) hδ))
    have hq_nn_real : (0 : ℝ) ≤ (q₀ : ℝ) := ((NNReal.coe_nonneg t).trans_lt hq_gt).le
    let q : S := ⟨q₀, by exact_mod_cast hq_nn_real, (hq_lt.trans_le (min_le_left _ _)).le⟩
    let tq : ℝ≥0 := Real.toNNReal (q₀ : ℝ)
    have htq_coe : (tq : ℝ) = (q₀ : ℝ) := Real.coe_toNNReal _ hq_nn_real
    have hq_gt_t : t < tq := by rw [← NNReal.coe_lt_coe, htq_coe]; exact hq_gt
    have hq_dist : dist tq t < δ := by
      rw [NNReal.dist_eq, htq_coe, abs_of_pos (sub_pos.mpr hq_gt)]
      linarith [hq_lt.trans_le (min_le_right _ _)]
    have hclose : ‖x tq - x t‖ < ε := by simpa [dist_eq_norm] using hxδ hq_gt_t hq_dist
    have hle_max : ‖x tq‖ ≤ max ‖x T‖ (⨆ r : S, ‖x (Real.toNNReal (r.1 : ℝ))‖) :=
      (le_ciSup hbdd q).trans (le_max_right _ _)
    linarith [norm_sub_norm_le (x t) (x tq), norm_sub_rev (x t) (x tq)]

/-- For every horizon $T \in \mathbb{R}_{\ge 0}$, the supremum-norm functional
`supNormAt T : SkorokhodSpace ℝ → ℝ` is Borel measurable. -/
@[fun_prop]
theorem measurable_supNormAt (T : ℝ≥0) : Measurable (supNormAt T : SkorokhodSpace ℝ → ℝ) := by
  have heq : (supNormAt T : SkorokhodSpace ℝ → ℝ) =
      fun x ↦ max ‖x T‖ (⨆ q : {q : ℚ // 0 ≤ q ∧ (q : ℝ) ≤ (T : ℝ)},
        ‖x (Real.toNNReal (q.1 : ℝ))‖) :=
    funext (supNormAt_eq_max_iSup_rat T)
  rw [heq]
  exact (continuous_norm.measurable.comp (measurable_eval T)).max
    (.iSup fun q ↦ continuous_norm.measurable.comp (measurable_eval (Real.toNNReal (q.1 : ℝ))))

end EvalAndSupNorm

end ProbabilityTheory.SkorokhodSpace

/-! ### 5. Extended Continuous Mapping Theorem for Sequences of Maps -/

namespace MeasureTheory

namespace ProbabilityMeasure

section ExtendedContinuousMapping

private lemma exists_nhds_eventually_mem_preimage_of_seq_tendsto
    {X Y : Type*} [TopologicalSpace X] [FirstCountableTopology X] [TopologicalSpace Y]
    {Φ : X → Y} {Φn : ℕ → X → Y} {x : X}
    (hx : ∀ u : ℕ → X, Tendsto u atTop (𝓝 x) → Tendsto (fun n ↦ Φn n (u n)) atTop (𝓝 (Φ x)))
    {U : Set Y} (hU : IsOpen U) (hxU : Φ x ∈ U) :
    ∃ (V : Set X) (N : ℕ), V ∈ 𝓝 x ∧ ∀ n ≥ N, ∀ y ∈ V, Φn n y ∈ U := by
  classical
  obtain ⟨B, hB_basis, hB_anti⟩ := (𝓝 x).exists_antitone_basis
  have hB_mem : ∀ k, B k ∈ 𝓝 x := fun k ↦ hB_basis.mem_of_mem trivial
  by_contra! hnot
  choose m hm_ge w hw_mem hw_notMem using fun k ↦ hnot (B k) k (hB_mem k)
  let φ : ℕ → ℕ := Nat.rec (m 0) fun k prev ↦ m (max (prev + 1) (k + 1))
  have hφ_strict : StrictMono φ := strictMono_nat_of_lt_succ fun k ↦
    Nat.lt_of_succ_le ((le_max_left (φ k + 1) (k + 1)).trans (hm_ge _))
  let z : ℕ → X := fun k ↦ match k with
    | 0 => w 0
    | k' + 1 => w (max (φ k' + 1) (k' + 1))
  have hz_notMem : ∀ k, Φn (φ k) (z k) ∉ U := by
    rintro (_ | k')
    · exact hw_notMem 0
    · exact hw_notMem (max (φ k' + 1) (k' + 1))
  have hz_tendsto : Tendsto z atTop (𝓝 x) := by
    rw [hB_basis.tendsto_right_iff]; intro i _
    filter_upwards [eventually_ge_atTop (i + 1)] with k hk
    obtain ⟨k', rfl⟩ := Nat.exists_eq_succ_of_ne_zero
      (Nat.ne_of_gt (Nat.lt_of_lt_of_le (Nat.succ_pos i) hk))
    exact hB_anti ((Nat.le_succ i).trans (hk.trans (le_max_right _ _))) (hw_mem _)
  let u : ℕ → X := by
    classical
    exact fun n ↦ if h : ∃ k, φ k = n then z (Classical.choose h) else x
  have hu_pos : ∀ {n : ℕ} (h : ∃ k, φ k = n), u n = z (Classical.choose h) := by
    intro n h; dsimp only [u]; simp [h]
  have hu_neg : ∀ {n : ℕ}, ¬ (∃ k, φ k = n) → u n = x := by
    intro n h; dsimp only [u]; simp [h]
  have hu_apply : ∀ k, u (φ k) = z k := fun k ↦ by
    have hex_k : ∃ j, φ j = φ k := ⟨k, rfl⟩
    rw [hu_pos hex_k]
    exact congrArg z (hφ_strict.injective (Classical.choose_spec hex_k))
  have hu_tendsto : Tendsto u atTop (𝓝 x) := by
    rw [hB_basis.tendsto_right_iff]; intro i _
    rcases (hB_basis.tendsto_right_iff.mp hz_tendsto i trivial).exists_forall_of_atTop with ⟨K, hK⟩
    filter_upwards [eventually_ge_atTop (φ K)] with n hn
    rcases Classical.em (∃ k, φ k = n) with hex_n | hex_n
    · rw [hu_pos hex_n]
      refine hK _ (le_of_not_gt fun hlt ↦ not_le_of_gt ?_ hn)
      simpa [Classical.choose_spec hex_n] using hφ_strict hlt
    · rw [hu_neg hex_n]; exact mem_of_mem_nhds (hB_mem i)
  rcases (((hx u hu_tendsto).comp hφ_strict.tendsto_atTop).eventually (hU.mem_nhds hxU)).exists
    with ⟨k, hk⟩
  simp only [Function.comp_def, hu_apply] at hk
  exact hz_notMem k hk

/-- **Extended continuous mapping theorem** for `ProbabilityMeasure`s on a first-countable
outer-regular space: if $\mu_n \Rightarrow \mu$ and for $\mu$-almost every $x$, every sequence
$u_n \to x$ satisfies $\Phi_n(u_n) \to \Phi(x)$, then
$(\mu_n)_\# \Phi_n \Rightarrow \mu_\# \Phi$. -/
theorem tendsto_map_seq_of_ae_tendsto
    {X Y : Type*} [TopologicalSpace X] [FirstCountableTopology X]
    [MeasurableSpace X] [OpensMeasurableSpace X] [HasOuterApproxClosed X]
    [TopologicalSpace Y] [MeasurableSpace Y] [OpensMeasurableSpace Y]
    {μs : ℕ → ProbabilityMeasure X} {μ : ProbabilityMeasure X}
    {Φn : ℕ → X → Y} {Φ : X → Y}
    (hlim : Tendsto μs atTop (𝓝 μ))
    (hΦn : ∀ n, AEMeasurable (Φn n) (μs n)) (hΦ : AEMeasurable Φ μ)
    (hcont : ∀ᵐ x ∂(μ : Measure X),
      ∀ u : ℕ → X, Tendsto u atTop (𝓝 x) → Tendsto (fun n ↦ Φn n (u n)) atTop (𝓝 (Φ x))) :
    Tendsto (fun n ↦ (μs n).map (Φn n)) atTop (𝓝 (μ.map Φ)) := by
  refine tendsto_of_forall_isOpen_le_liminf_nat' fun U hU ↦ ?_
  let S : Set X := {x | ∀ u : ℕ → X, Tendsto u atTop (𝓝 x) →
    Tendsto (fun n ↦ Φn n (u n)) atTop (𝓝 (Φ x))}
  have hS_compl : (μ : Measure X) Sᶜ = 0 := ae_iff.mp hcont
  let G : ℕ → Set X := fun N ↦ interior (⋂ n ≥ N, Φn n ⁻¹' U)
  have hG_mono : Monotone G := fun N₁ N₂ hN ↦
    interior_mono fun x hx ↦ mem_iInter₂.mpr fun n hn ↦ mem_iInter₂.mp hx n (hN.trans hn)
  have hsub : Φ ⁻¹' U ⊆ (⋃ N, G N) ∪ Sᶜ := fun x hxU ↦ by
    by_cases hxS : x ∈ S
    · obtain ⟨V, N, hV, hVN⟩ := exists_nhds_eventually_mem_preimage_of_seq_tendsto hxS hU hxU
      exact Or.inl (mem_iUnion.mpr ⟨N, mem_interior_iff_mem_nhds.mpr
        (Filter.mem_of_superset hV fun y hy ↦ mem_iInter₂.mpr fun n hn ↦ hVN n hn y hy)⟩)
    · exact Or.inr hxS
  have hG_le : ∀ N, (μ : Measure X) (G N) ≤
      liminf (fun n ↦ ((μs n).map (Φn n) : Measure Y) U) atTop := fun N ↦
    (le_liminf_measure_open_of_tendsto hlim isOpen_interior).trans <| liminf_le_liminf <| by
      filter_upwards [eventually_ge_atTop N] with n hn
      rw [(μs n).map_apply' (hΦn n) hU.measurableSet]
      exact measure_mono (interior_subset.trans (iInter₂_subset n hn))
  calc ((μ.map Φ : ProbabilityMeasure Y) : Measure Y) U
    _ = (μ : Measure X) (Φ ⁻¹' U) := μ.map_apply' hΦ hU.measurableSet
    _ ≤ (μ : Measure X) ((⋃ N, G N) ∪ Sᶜ) := measure_mono hsub
    _ ≤ (μ : Measure X) (⋃ N, G N) + (μ : Measure X) Sᶜ := measure_union_le _ _
    _ = (μ : Measure X) (⋃ N, G N) := by rw [hS_compl, add_zero]
    _ ≤ liminf (fun n ↦ ((μs n).map (Φn n) : Measure Y) U) atTop :=
      le_of_tendsto (tendsto_measure_iUnion_atTop hG_mono) (Eventually.of_forall hG_le)

end ExtendedContinuousMapping

end ProbabilityMeasure

namespace TendstoInDistribution

section ExtendedContinuousMapping

/-- **Extended continuous mapping theorem** for `TendstoInDistribution` along a sequence of
measurable maps $\Phi_n : E \to F$: if $X_n \to Z$ in distribution and for
$(\mu'.\mathrm{map}\ Z)$-almost every $x$, every sequence $u_n \to x$ satisfies
$\Phi_n(u_n) \to \Phi(x)$, then $\Phi_n \circ X_n \to \Phi \circ Z$ in distribution. -/
theorem comp_seq_of_ae_continuous
    {Ω' : Type*} {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {μ : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (μ n)]
    [MeasurableSpace Ω'] {μ' : Measure Ω'} [IsProbabilityMeasure μ']
    {E F : Type*} [TopologicalSpace E] [FirstCountableTopology E]
    [MeasurableSpace E] [OpensMeasurableSpace E] [HasOuterApproxClosed E]
    [TopologicalSpace F] [MeasurableSpace F] [OpensMeasurableSpace F]
    {X : (n : ℕ) → Ω n → E} {Z : Ω' → E} {Φn : ℕ → E → F} {Φ : E → F}
    (h : TendstoInDistribution X atTop Z μ μ')
    (hΦn : ∀ n, Measurable (Φn n)) (hΦ : Measurable Φ)
    (hcont : ∀ᵐ x ∂(μ'.map Z),
      ∀ u : ℕ → E, Tendsto u atTop (𝓝 x) → Tendsto (fun n ↦ Φn n (u n)) atTop (𝓝 (Φ x))) :
    TendstoInDistribution (fun n ↦ Φn n ∘ X n) atTop (Φ ∘ Z) μ μ' where
  forall_aemeasurable n := (hΦn n).comp_aemeasurable (h.forall_aemeasurable n)
  aemeasurable_limit := hΦ.comp_aemeasurable h.aemeasurable_limit
  tendsto := by
    have htend : Tendsto (fun n ↦ ((μ n).map (X n)).toProbabilityMeasure) atTop
        (𝓝 (μ'.map Z).toProbabilityMeasure) := h.tendsto
    have hmap := ProbabilityMeasure.tendsto_map_seq_of_ae_tendsto htend
      (fun n ↦ (hΦn n).aemeasurable) hΦ.aemeasurable hcont
    have hlim_eq :
        (μ'.map Z).toProbabilityMeasure.map Φ = (μ'.map (Φ ∘ Z)).toProbabilityMeasure :=
      ProbabilityMeasure.toMeasure_injective <| by
        simpa using AEMeasurable.map_map_of_aemeasurable hΦ.aemeasurable h.aemeasurable_limit
    change Tendsto (fun n ↦ ((μ n).map (Φn n ∘ X n)).toProbabilityMeasure) atTop
      (𝓝 (μ'.map (Φ ∘ Z)).toProbabilityMeasure)
    rw [← hlim_eq]
    refine hmap.congr fun n ↦ ProbabilityMeasure.toMeasure_injective ?_
    simpa using AEMeasurable.map_map_of_aemeasurable (hΦn n).aemeasurable (h.forall_aemeasurable n)

/-- Sample-space set formulation of `TendstoInDistribution.comp_seq_of_ae_continuous`: given a
measurable subset $C \subseteq E$ with $\mu'(Z \in C) = 1$ on which $u_n \to x$ implies
$\Phi_n(u_n) \to \Phi(x)$, one has $\Phi_n \circ X_n \to \Phi \circ Z$ in distribution. -/
theorem comp_seq_eval
    {Ω' : Type*} {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {μ : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (μ n)]
    [MeasurableSpace Ω'] {μ' : Measure Ω'} [IsProbabilityMeasure μ']
    {E F : Type*} [TopologicalSpace E] [FirstCountableTopology E]
    [MeasurableSpace E] [OpensMeasurableSpace E] [HasOuterApproxClosed E]
    [TopologicalSpace F] [MeasurableSpace F] [OpensMeasurableSpace F]
    {X : (n : ℕ) → Ω n → E} {Z : Ω' → E} {Φn : ℕ → E → F} {Φ : E → F} {C : Set E}
    (h : TendstoInDistribution X atTop Z μ μ')
    (hΦn : ∀ n, Measurable (Φn n)) (hΦ : Measurable Φ)
    (hC_meas : MeasurableSet C) (hC_prob : ∀ᵐ ω ∂μ', Z ω ∈ C)
    (hC_cont : ∀ x ∈ C, ∀ u : ℕ → E,
      Tendsto u atTop (𝓝 x) → Tendsto (fun n ↦ Φn n (u n)) atTop (𝓝 (Φ x))) :
    TendstoInDistribution (fun n ↦ Φn n ∘ X n) atTop (Φ ∘ Z) μ μ' := by
  refine h.comp_seq_of_ae_continuous hΦn hΦ ?_
  filter_upwards [(ae_map_iff h.aemeasurable_limit hC_meas).mpr hC_prob]
    with x hx using hC_cont x hx

end ExtendedContinuousMapping

end TendstoInDistribution

end MeasureTheory

namespace ProbabilityTheory.SkorokhodSpace

/-- **Extended continuous mapping theorem on $D([0, \infty), E)$** via locally uniform convergence
at continuous paths: let $\Phi_n, \Phi : D([0, \infty), E) \to D([0, \infty), F)$ be Borel
measurable maps, let $U_n \to U$ in distribution in `SkorokhodSpace E`, and let $C$ be a Borel set
with $P'(U \in C) = 1$ such that every $f \in C$ is continuous and satisfies
$\Phi_n(f_n) \to \Phi(f)$ locally uniformly whenever $f_n \to f$ locally uniformly in
`SkorokhodSpace E`. Then $\Phi_n \circ U_n \to \Phi \circ U$ in distribution in
`SkorokhodSpace F`. -/
theorem tendstoInDistribution_comp_seq
    {Ω' : Type*} {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {E F : Type*} [PseudoMetricSpace E] [PseudoMetricSpace F]
    {Un : (n : ℕ) → Ω n → SkorokhodSpace E} {U : Ω' → SkorokhodSpace E}
    {Φn : ℕ → SkorokhodSpace E → SkorokhodSpace F} {Φ : SkorokhodSpace E → SkorokhodSpace F}
    {C : Set (SkorokhodSpace E)}
    (hU : TendstoInDistribution Un atTop U P P')
    (hΦn : ∀ n, Measurable (Φn n)) (hΦ : Measurable Φ)
    (hC_meas : MeasurableSet C) (hC_prob : ∀ᵐ ω ∂P', U ω ∈ C)
    (hC_cont : ∀ f ∈ C, Continuous f)
    (hC_lu : ∀ f ∈ C, ∀ fn : ℕ → SkorokhodSpace E,
      TendstoLocallyUniformly (fun n t ↦ fn n t) f atTop →
        TendstoLocallyUniformly (fun n t ↦ Φn n (fn n) t) (Φ f) atTop) :
    TendstoInDistribution (fun n ↦ Φn n ∘ Un n) atTop (Φ ∘ U) P P' :=
  hU.comp_seq_eval hΦn hΦ hC_meas hC_prob fun f hf fn hfn ↦
    tendsto_of_tendstoLocallyUniformly <|
      hC_lu f hf fn ((tendsto_iff_tendstoLocallyUniformly_of_continuous (hC_cont f hf)).mp hfn)

end ProbabilityTheory.SkorokhodSpace

module
public import Asymptotics.Families.FaceShellLimit
import Mathlib.Analysis.Calculus.ContDiff.Basic
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal ContDiff
namespace Asymptotics.Chaining
variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

noncomputable def clampAt (i : Fin d) (c : ℝ) (q : V) : V :=
  WithLp.toLp 2 (fun j ↦ if j=i then max (q j) c else q j)

theorem clampAt_apply (i : Fin d) (c : ℝ) (q : V) (j : Fin d) :
    clampAt i c q j = if j=i then max (q j) c else q j := rfl
theorem clampAt_eq (i : Fin d) (c : ℝ) (q : V) (hq : c≤q i) : clampAt i c q=q := by
  ext j; by_cases hj : j=i
  · subst j; simp [clampAt_apply,max_eq_left hq]
  · simp [clampAt_apply,hj]
theorem clampAt_mem (i : Fin d) (c : ℝ) (q : V) : c≤clampAt i c q i := by
  simp [clampAt_apply]
theorem clampAt_norm (i : Fin d) (c : ℝ) (q q' : V) :
    ‖clampAt i c q-clampAt i c q'‖≤‖q-q'‖ := by
  rw [← sq_le_sq₀ (norm_nonneg _) (norm_nonneg _),EuclideanSpace.real_norm_sq_eq,EuclideanSpace.real_norm_sq_eq]
  apply Finset.sum_le_sum
  intro j _
  simp only [PiLp.sub_apply,clampAt_apply]
  by_cases hj : j=i
  · simp only [hj,ite_true]
    exact sq_le_sq.mpr (abs_max_sub_max_le_abs _ _ _)
  · simp [hj]
theorem clampAt_lipschitz (i : Fin d) (c : ℝ) : LipschitzWith 1 (clampAt i c) := by
  rw [lipschitzWith_iff_dist_le_mul]
  intro q q'
  simpa [dist_eq_norm] using clampAt_norm i c q q'
theorem clampAt_ball (i : Fin d) (θ : V) {r : ℝ} {q : V} (hq : q∈Metric.closedBall θ r) :
    clampAt i (θ i) q∈Metric.closedBall θ r := by
  rw [Metric.mem_closedBall,dist_eq_norm]
  have h := clampAt_norm i (θ i) q θ
  rw [clampAt_eq i (θ i) θ le_rfl] at h
  exact h.trans (by simpa [Metric.mem_closedBall,dist_eq_norm] using hq)

variable {X : Type*} [MeasurableSpace X] {ν : Measure X}
noncomputable def clampedCriterion (θ : V) (i : Fin d) (ℓ : X → V → ℝ) (score : X → V) (x : X) (q : V) :=
  ℓ x (clampAt i (θ i) q)+⟪score x,q-clampAt i (θ i) q⟫

theorem clampedCriterion_eq (θ : V) (i : Fin d) (ℓ : X → V → ℝ) (score : X → V)
    (x : X) {q : V} (hq : θ i≤q i) : clampedCriterion θ i ℓ score x q=ℓ x q := by
  simp [clampedCriterion,clampAt_eq i _ q hq]

theorem clampedCriterion_residual (θ : V) (i : Fin d) (ℓ : X → V → ℝ) (score : X → V)
    (x : X) (q q' : V) :
    clampedCriterion θ i ℓ score x q-clampedCriterion θ i ℓ score x q'-⟪score x,q-q'⟫=
      ℓ x (clampAt i (θ i) q)-ℓ x (clampAt i (θ i) q')-
        ⟪score x,clampAt i (θ i) q-clampAt i (θ i) q'⟫ := by
  simp [clampedCriterion,inner_sub_right]
  ring

theorem strict_lip_of_contDiffAt {θ : V} {f : V → ℝ} {L : V →L[ℝ] ℝ}
    (h : ContDiffAt ℝ 1 f θ) (hd : HasFDerivAt f L θ) :
    ∀ ε>0, ∃ δ>0, ∀ q q', q∈Metric.closedBall θ δ → q'∈Metric.closedBall θ δ →
      |f q-f q'-L (q-q')|≤ε*‖q-q'‖ := by
  have hs := h.hasStrictFDerivAt hd (by norm_num)
  intro ε hε
  have hO := (Asymptotics.isLittleO_iff.mp hs.isLittleO) hε
  have hN := mem_nhds_prod_iff.mp hO
  obtain ⟨s,hs,t,ht,hst⟩ := hN
  obtain ⟨r,hr,hrb⟩ := Metric.mem_nhds_iff.mp hs
  obtain ⟨r',hr',hrb'⟩ := Metric.mem_nhds_iff.mp ht
  let δ := min (r/2) (r'/2)
  have hδ : 0<δ := lt_min (half_pos hr) (half_pos hr')
  refine ⟨δ,hδ,fun q q' hq hq' ↦ ?_⟩
  have hqs := hrb (Metric.closedBall_subset_ball ((min_le_left _ _).trans_lt (by linarith)) hq)
  have hqt := hrb' (Metric.closedBall_subset_ball ((min_le_right _ _).trans_lt (by linarith)) hq')
  have h := hst (show (q,q')∈s×ˢt from ⟨hqs,hqt⟩)
  simpa [Real.norm_eq_abs] using h
end Asymptotics.Chaining
end

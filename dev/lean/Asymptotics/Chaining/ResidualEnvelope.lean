module
public import Asymptotics.Chaining.NonsmoothShell
import Mathlib.Analysis.Calculus.ContDiff.Defs
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.Chaining
variable {d : ℕ} {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- A measurable shrinking modulus for a locally strictly differentiable
criterion, built from countable dense pairs rather than a pointwise derivative
at every possible join. -/
theorem residual_envelope_of_strict_lip (θ : V) {ρ : ℝ} (hρ : 0<ρ)
    (ℓ : X → V → ℝ) (score : X → V)
    (hm : ∀ q, Measurable (fun x ↦ ℓ x q)) (hs : Measurable score)
    (hcont : ∀ x, ContinuousOn (ℓ x) (Metric.closedBall θ ρ))
    (B : X → ℝ) (hB : ∀ x, 0≤B x)
    (hlip : ∀ x q q', q∈Metric.closedBall θ ρ → q'∈Metric.closedBall θ ρ →
      |ℓ x q-ℓ x q'-⟪score x,q-q'⟫|≤B x*‖q-q'‖)
    (hstrict : ∀ᵐ x ∂ν, ∀ ε>0, ∃ δ>0, ∀ q q',
      q∈Metric.closedBall θ δ → q'∈Metric.closedBall θ δ →
      |ℓ x q-ℓ x q'-⟪score x,q-q'⟫|≤ε*‖q-q'‖) :
    ∃ Br : ℝ → X → ℝ,
      (∀ r, 0<r → r≤ρ → Measurable (Br r)) ∧
      (∀ r x, 0≤Br r x) ∧
      (∀ r, 0<r → r≤ρ → ∀ x, Br r x≤B x) ∧
      (∀ᵐ x ∂ν, Tendsto (fun r ↦ Br r x) (𝓝[>] 0) (𝓝 0)) ∧
      (∀ r, 0<r → r≤ρ → ∀ x q q', q∈Metric.closedBall θ r → q'∈Metric.closedBall θ r →
        |ℓ x q-ℓ x q'-⟪score x,q-q'⟫|≤Br r x*‖q-q'‖) := by
  classical
  let K (r : ℝ) := Metric.closedBall θ r
  let D (r : ℝ) : Set (K r) := (TopologicalSpace.exists_countable_dense (K r)).choose
  have hDc (r : ℝ) : (D r).Countable := (TopologicalSpace.exists_countable_dense (K r)).choose_spec.1
  have hDd (r : ℝ) : Dense (D r) := (TopologicalSpace.exists_countable_dense (K r)).choose_spec.2
  let R (x : X) (q q' : V) := |ℓ x q-ℓ x q'-⟪score x,q-q'⟫|
  let S (r : ℝ) (x : X) : ℝ≥0∞ :=
    ⨆ a : D r, ⨆ b : D r, ENNReal.ofReal (R x a.val.val b.val.val /‖(a.val:V)-(b.val:V)‖)
  let Br (r : ℝ) (x : X) := (S r x).toReal
  have hS (r : ℝ) (hr : 0<r) (hrρ : r≤ρ) (x : X) : S r x≤ENNReal.ofReal (B x) := by
    apply iSup_le; intro a; apply iSup_le; intro b
    apply ENNReal.ofReal_le_ofReal
    by_cases he : (a.val:V)=(b.val:V)
    · simp [he,hB]
    · apply (div_le_iff₀ (norm_pos_iff.mpr (sub_ne_zero.mpr he))).mpr
      exact hlip x _ _ (Metric.closedBall_subset_closedBall hrρ a.val.property)
        (Metric.closedBall_subset_closedBall hrρ b.val.property)
  have hSfin (r : ℝ) (hr : 0<r) (hrρ : r≤ρ) (x : X) : S r x≠∞ :=
    (lt_of_le_of_lt (hS r hr hrρ x) ENNReal.ofReal_lt_top).ne
  refine ⟨Br,?_,fun _ _ ↦ ENNReal.toReal_nonneg,?_,?_,?_⟩
  · intro r hr hrρ
    let : Countable (D r) := hDc r
    apply Measurable.ennreal_toReal
    apply Measurable.iSup
    intro a
    apply Measurable.iSup
    intro b
    exact ((continuous_abs.measurable.comp (((hm _).sub (hm _)).sub (hs.inner_const (𝕜 := ℝ)))).div_const _).ennreal_ofReal
  · intro r hr hrρ x
    exact (ENNReal.toReal_mono ENNReal.ofReal_ne_top (hS r hr hrρ x)).trans_eq (ENNReal.toReal_ofReal (hB x))
  · filter_upwards [hstrict] with x hx
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    obtain ⟨δ,hδ,hL⟩ := hx (ε/2) (by positivity)
    have hsmall : ∀ᶠ r : ℝ in 𝓝[>] 0, 0<r ∧ r≤ρ ∧ r≤δ := by
      apply Metric.mem_nhdsWithin_iff.mpr
      refine ⟨min ρ δ,lt_min hρ hδ,?_⟩
      intro r hr
      have h : r<min ρ δ := by simpa [Metric.mem_ball,Real.dist_eq,abs_of_pos hr.2] using hr.1
      exact ⟨hr.2,h.le.trans (min_le_left _ _),h.le.trans (min_le_right _ _)⟩
    filter_upwards [hsmall] with r hr
    have hs : S r x≤ENNReal.ofReal (ε/2) := by
      apply iSup_le; intro a; apply iSup_le; intro b
      apply ENNReal.ofReal_le_ofReal
      by_cases he : (a.val:V)=(b.val:V)
      · simp [he]; positivity
      · apply (div_le_iff₀ (norm_pos_iff.mpr (sub_ne_zero.mpr he))).mpr
        exact hL _ _ (Metric.closedBall_subset_closedBall hr.2.2 a.val.property)
          (Metric.closedBall_subset_closedBall hr.2.2 b.val.property)
    have h := (ENNReal.toReal_mono ENNReal.ofReal_ne_top hs).trans_eq (ENNReal.toReal_ofReal (by positivity : 0≤ε/2))
    rw [Real.dist_eq,sub_zero,abs_of_nonneg ENNReal.toReal_nonneg]
    exact h.trans_lt (by linarith)
  · intro r hr hrρ x q q' hq hq'
    have hpair (a b : D r) : R x a.val.val b.val.val≤Br r x*‖(a.val:V)-(b.val:V)‖ := by
      by_cases he : (a.val:V)=(b.val:V)
      · simp [R,he]
      have h : ENNReal.ofReal (R x a.val.val b.val.val/‖(a.val:V)-(b.val:V)‖)≤S r x := le_iSup_of_le a (le_iSup (fun b : D r ↦ ENNReal.ofReal (R x a.val.val b.val.val / ‖(a.val:V)-(b.val:V)‖)) b)
      have hh := ENNReal.toReal_mono (hSfin r hr hrρ x) h
      rw [ENNReal.toReal_ofReal (div_nonneg (abs_nonneg _) (norm_nonneg _))] at hh
      exact (div_le_iff₀ (norm_pos_iff.mpr (sub_ne_zero.mpr he))).mp hh
    let A : Set (K r × K r) := {z | R x z.1.val z.2.val≤Br r x*‖(z.1:V)-(z.2:V)‖}
    have hc : Continuous (fun u : K r ↦ ℓ x u.val) :=
      (hcont x).comp_continuous continuous_subtype_val
        (fun u ↦ Metric.closedBall_subset_closedBall hrρ u.property)
    have hclosed : IsClosed A := by
      apply isClosed_le
      · exact (((hc.comp continuous_fst).sub (hc.comp continuous_snd)).sub
          (continuous_const.inner ((continuous_subtype_val.comp continuous_fst).sub
            (continuous_subtype_val.comp continuous_snd)))).abs
      · exact continuous_const.mul (((continuous_subtype_val.comp continuous_fst).sub
          (continuous_subtype_val.comp continuous_snd)).norm)
    have hsub : D r ×ˢ D r ⊆ A := fun z hz ↦ hpair ⟨z.1,hz.1⟩ ⟨z.2,hz.2⟩
    have hdense := (hDd r).prod (hDd r)
    have hcl := hclosed.closure_subset_iff.mpr hsub
    rw [hdense.closure_eq] at hcl
    exact hcl (mem_univ (⟨q,hq⟩,⟨q',hq'⟩))
end Asymptotics.Chaining
end

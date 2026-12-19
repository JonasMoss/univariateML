module

public import Asymptotics.Families.SkewTSymSplit
public import Asymptotics.Families.SkewTSymQuotientBound
public import Asymptotics.Families.HalfHolderModulus

set_option linter.style.header false

/-! # Stochastic quadratic approximation at the singular skew-t face

Use a local modulus in the physical chart only for the reciprocal
shape quotient. Its coefficient is a regular coordinate, so continuity
of the inverse skew chart suffices to transfer the modulus.

## Deviations

Standard normal truth in the efficient centered chart.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section

open ProbabilityTheory RealInnerProductSpace Chaining
open scoped ENNReal NNReal
open Twopiece3NormalDirect (V N)
open Supp3STSymmetric (efficientScore information scoreMoments)
open Singular.SkewNormal (truth score logDensity shellLikelihood)
local notation "G₀" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open Twopiece3NormalDirect (domain)
open Supp3STDirectLip (localRadius radius_pos local_feasible)

theorem slope_compact :
    ∃ K : Set V, IsCompact K ∧ phys 0 ∈ K ∧
    (∀ᶠ r in 𝓝 (0 : V), r ∈ space → phys r ∈ K) ∧
    (∀ q ∈ K, MemLp (slope q) 10 G₀) ∧
    ∃ B, MemLp B 10 G₀ ∧ ∀ q ∈ K, ∀ r ∈ K, ∀ x,
      |slope q x - slope r x| ≤ B x * √(dist q r) := by
  obtain ⟨ρ, hρ, B, _, _, hb, hm, hl⟩ := slope_holder
  let δ := min ρ (localRadius truth)
  have hp := Singular.SkewNormal.direct_truth_mem
  have hd : 0 < δ := lt_min hρ (radius_pos hp)
  let K := Metric.closedBall (phys 0) δ ∩ {q : V | 0 ≤ q 3}
  have hsub (q : V) (h : q ∈ K) :
      q ∈ Metric.closedBall (Twopiece3NormalDirect.truth truth) ρ ∩ domain := by
    have h₁ := h.1
    rw [phys_zero] at h₁
    exact ⟨Metric.closedBall_subset_closedBall (min_le_left _ _) h₁,
      local_feasible hp (Metric.closedBall_subset_closedBall (min_le_right _ _) h₁) h.2⟩
  refine ⟨K, (isCompact_closedBall _ _).inter_right (isClosed_le continuous_const
    (PiLp.continuous_apply 2 _ 3)), ⟨Metric.mem_closedBall_self hd.le, (phys_mem zero_mem).2.1⟩,
    ?_, fun q h ↦ hm q (hsub q h), B, hb, fun q h r g ↦ hl q (hsub q h) r (hsub r g)⟩
  filter_upwards [phys_continuousAt_zero.tendsto (Metric.closedBall_mem_nhds _ hd)] with r h
  exact fun hr ↦ ⟨h, (phys_mem hr).2.1⟩

theorem stochastic (s : IIDSample P G₀)
    (ε : ℝ) (he : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > 0, ∀ n : ℕ, 0 < n →
      P {ω | ¬ ∀ r : V, r ∈ space → ‖r‖ ≤ δ →
        √(n : ℝ) * |empiricalProcess s (shellResidual obj efficientScore 0) n r ω| ≤
          ε * (1 + ‖√(n : ℝ) • r‖ ^ 2)} < η := by
  have hh := ENNReal.half_pos hη.ne'
  obtain ⟨K, hk, hz, hnear, hm, B, hb, hl⟩ := slope_compact
  let f (t : K) := slope t.val
  obtain ⟨d, hd, hosc⟩ := half_holder_local (by decide) (by decide) hk s f ⟨phys 0, hz⟩
    (fun t ↦ slope_measurable _) (fun t ↦ hm _ t.property) hb
    (fun u t ↦ hl _ u.property _ t.property) (ε / 2) (by positivity) _ hh
  obtain ⟨ρ, hρ, hr, hsn⟩ := shellLikelihood.peeling (by decide) (by decide) s
    (ε / (2 * (1 + ‖adjust‖ ^ 2))) (by positivity) _ hh
  have hctr : ∀ᶠ r in 𝓝 (0 : V), ‖ctr r - truth‖ < ρ := by
    have h : Continuous (fun r ↦ ‖ctr r - truth‖) := (continuous_ctr.sub continuous_const).norm
    exact (h.continuousAt (x := 0)).tendsto.eventually
      (gt_mem_nhds (by simpa [ctr_zero] using hρ))
  obtain ⟨δ, hδ, hlocal⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (hnear.and (hctr.and (phys_continuousAt_zero.tendsto (Metric.ball_mem_nhds _ hd))))
  refine ⟨δ, hδ, fun n hn ↦ ?_⟩
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _))
    ((ENNReal.add_lt_add (hsn n hn) (hosc n)).trans_eq (ENNReal.add_halves η))
  intro ω hw
  by_contra h
  obtain ⟨h₁, h₂⟩ := not_or.mp h
  apply hw
  intro r hspace hn'
  obtain ⟨hK, hc, hs⟩ := hlocal (show r ∈ Metric.closedBall (0 : V) δ by
    rwa [Metric.mem_closedBall, dist_zero_right])
  have ht := hK hspace
  have ha := (not_not.mp h₁) (ctr r - truth) hc.le
  have hg := (not_not.mp h₂) ⟨phys r, ht⟩ hs
  rw [process_split s hspace (hc.le.trans hr) ((hm _ ht).integrable (by norm_num))
    ((hm _ hz).integrable (by norm_num))]
  exact scaled_error (sqrt_nonneg _) he ha hg

end
end Asymptotics.SkewTSym
end

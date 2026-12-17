module

public import Asymptotics.Families.NIGNormalWindow
public import Asymptotics.Families.NIGNormalScaled
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform quadratic approximation on the closed NIG cone

A displacement along the inward direction preserves both tangent
constraints and enters the positive shape region. Continuity on the
slightly larger sample window extends the same error bound to the face.

## Deviations

The score and local parameter windows have fixed radii.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem closed_lan (m : Mask) (s : IIDSample P (gaussianReal 0 1))
    {R : ℝ} (hR : 0 < R) (M : ℝ) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ‖normalizedScore s score n ω‖ ≤ M →
      ∀ v ∈ cone m, ‖v‖ ≤ R →
      |value m s n ω v - objective (normalizedScore s score n ω) v| ≤ ε := by
  have hr : 0 < R + 1 := by positivity
  filter_upwards [window m s hr,straight_lan m s hr M] with ω hw hl ε he
  filter_upwards [hw,hl ε he] with n hw hl hz v hv hb
  let p (t : ℝ) := v + t • direction m
  have ht : Tendsto p (𝓝[>] 0) (𝓝 v) := by
    have hi : Tendsto id (𝓝[>] (0 : ℝ)) (𝓝 0) := tendsto_nhdsWithin_of_tendsto_nhds tendsto_id
    simpa [p] using (tendsto_const_nhds (x := v)).add
      (hi.smul (tendsto_const_nhds (x := direction m)))
  have hp : ∀ᶠ t in 𝓝[>] (0 : ℝ), ‖p t‖ ≤ R + 1 ∧ 0 < p t 3 := by
    filter_upwards [ht.norm.eventually_lt_const (hb.trans_lt (lt_add_one _)),
      self_mem_nhdsWithin] with t hr ht
    refine ⟨hr.le,?_⟩
    simpa only [p,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul,direction_last,mul_one] using
      add_pos_of_nonneg_of_pos hv.2 (show 0 < t from ht)
  have hu := tendsto_nhdsWithin_iff.mpr
    ⟨ht,show ∀ᶠ t in 𝓝[>] (0 : ℝ), p t ∈ {u : V | ‖u‖ ≤ R + 1 ∧ 0 ≤ u 3} from
      hp.mono fun _ h ↦ ⟨h.1,h.2.le⟩⟩
  have hf := (hw.1 v ⟨hb.trans (lt_add_one _).le,hv.2⟩).tendsto.comp hu
  have hg := objective_cont.continuousAt.tendsto.comp
    ((tendsto_const_nhds (x := normalizedScore s score n ω)).prodMk_nhds ht)
  apply le_of_tendsto (hf.sub hg).abs
  exact hp.mono fun t h ↦ hl hz (p t) (along hv.1 t) h.2 h.1

end Asymptotics.NIGNormalFit

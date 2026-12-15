module

public import Asymptotics.Families.ParetoScaleGlobal
public import Asymptotics.Families.ParetoScaleCurvatureRegular
public import Asymptotics.Families.ParetoScaleTransfer
public import Asymptotics.Families.ParetoJointUnique

set_option linter.style.header false

/-!
# Simultaneous localization and uniqueness of a joint Pareto fit

The exterior comparison and the compact annulus bound exclude all
distant maximizers on one event. Strict local
concavity therefore excludes every tie on a set of probability tending
to one, including ties between parameters chosen after seeing the data.

## Deviations

The threshold and scale are free. Localization and uniqueness hold with
probability tending to one for every fixed exponent above one.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.ParetoScaleGlobal

open ParetoClanMoving
open ParetoThresholdGlobal (excesses)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

/-- A single event controls the entire set of maximizers. -/
theorem localizes_all (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) {r : ℝ} (hr : 0 < r) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → (∀ i, t < s.obs i ω) ∧
        ∀ q ∈ region, IsMaxOn (extendedTotal s (criterion p) n ω) region q →
          dist q (t, p 3) < r := by
  obtain ⟨K, hK, hKD, ht, hg⟩ := exterior hp ha t s
  obtain ⟨δ, hδ, hex⟩ := compact_exclusion hp ha t hK hKD ht s r hr
  exact ParetoJointTransfer.localizes_all params (p 3) (params_truth p) t s hKD ht hg hδ hex

/-- One event of asymptotically full probability gives both existence and
uniqueness over the entire open scale half-plane. -/
theorem global_unique (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region ∧
      IsMaxOn (extendedTotal s (criterion p) n ω) region q}) atTop (𝓝 0) := by
  obtain ⟨r, hr, A, hA, _, hc⟩ := strictConcave_event_all hp ha (excesses t p s)
  obtain ⟨B, hB, hl⟩ := localizes_all hp ha t s hr
  exact ParetoJointTransfer.global_unique params (p 3) hp.2.2.2 t s
    (exists_global_fit hp ha t s) (A := A) (B := B) hA hc hB hl

end Asymptotics.ParetoScaleGlobal
end

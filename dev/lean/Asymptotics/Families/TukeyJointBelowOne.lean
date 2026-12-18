module

public import Asymptotics.Families.TukeyJointUnique
public import Asymptotics.Families.TukeyUniqueRate
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyWindowFits

set_option linter.style.header false

/-!
# Global uniqueness for every compatible Tukey truth below shape one

The regular result below one half and the inverse affine argument at
and above one half give a single statement on the original reported
coordinates. All coordinate slices use the actual trial domain.

## Deviations

The conclusion is pointwise with probability tending to one. It excludes
uniform truth and asserts neither finite-sample uniqueness nor a common
rate of convergence across shapes.
-/

public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.TukeyLambdaRegular
open Seam (Maximizer)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

private theorem lift_unique {e : Fin k ↪ Fin 3} {X : ℕ → ℝ} {n : ℕ}
    (h : ∃! z, Joint.Global e p n X z) :
    ∃! q, Maximizer (trialDomain e ∩ range (slice e p)) (fun i : Fin n ↦ X i) q := by
  obtain ⟨z,hz,hu⟩ := h
  have he (v) : (∑ i : Fin n, logE (X i) v) = ∑ i ∈ Finset.range n, logE (X i) v :=
    Fin.sum_univ_eq_sum_range (fun i ↦ logE (X i) v) n
  refine ⟨slice e p z,⟨⟨hz.1,mem_range_self _⟩,?_⟩,?_⟩
  · rintro _ ⟨hv,v,rfl⟩
    change (∑ i : Fin n, logE (X i) (slice e p v)) ≤ ∑ i : Fin n, logE (X i) (slice e p z)
    rw [he,he]
    exact hz.2 (show v ∈ slice e p ⁻¹' trialDomain e from hv)
  rintro _ ⟨⟨hv,v,rfl⟩,hm⟩
  apply congrArg (slice e p)
  apply hu v
  refine ⟨hv,?_⟩
  intro u hU
  change (∑ i ∈ Finset.range n, logE (X i) (slice e p u)) ≤
    ∑ i ∈ Finset.range n, logE (X i) (slice e p v)
  rw [← he,← he]
  exact hm (show slice e p u ∈ trialDomain e ∩ range (slice e p) from ⟨hU,mem_range_self _⟩)

theorem slice_unique_below_one (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e) (h1 : p 2 < 1)
    (sample : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, Maximizer (trialDomain e ∩ range (slice e p))
      (fun i : Fin n ↦ sample.obs i ω) q}) atTop (𝓝 0) := by
  rcases lt_or_ge (p 2) (1/2) with hs|hs
  · exact (Seam.slice_unique_rate e hp hs sample).unique
  have h := Joint.global_unique e (trialDomain_wide e hp).1 hs h1 sample
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hbad hz
  exact hbad (lift_unique (X := fun i ↦ sample.obs i ω) (n := n) (p := p) (e := e) hz)

theorem full_unique_below_one (hp : p ∈ fitDomain) (h1 : p 2 < 1)
    (sample : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, Maximizer fitDomain (fun i : Fin n ↦ sample.obs i ω) q})
      atTop (𝓝 0) := by
  let e := Function.Embedding.refl (Fin 3)
  have he : trialDomain e = fitDomain := by
    unfold trialDomain
    exact ite_eq_left ⟨mem_range_self 0,mem_range_self 2⟩
  have hc : slice e p = id := by
    funext z
    ext i
    exact Held.chart_free e p z i
  simpa only [he,hc,range_id,inter_univ] using
    slice_unique_below_one e (he.symm ▸ hp) h1 sample

end Asymptotics.TukeyLambdaRegular

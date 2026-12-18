module

public import Asymptotics.Families.ParetoJointTransfer
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Compact exclusion for the threshold with free scale or upper shape

The general chart exclusion in `ParetoThresholdCompact` applies to the
threshold with one free coordinate, since that chart is injective.

## Deviations

The envelope and any exclusion of exterior trials are separate obligations.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics

namespace ParetoJointTransfer

open ParetoClanMoving

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (j : Free) {p : GB2.Parameter}

theorem joint_continuous (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, j.params p z.2.2))
      (univ ×ˢ region) :=
  ParetoJointCompact.joint_continuous.comp
    (f := fun z : ℝ × (ℝ × ℝ) ↦ (z.1, z.2.1, j.params p z.2.2))
    (continuous_fst.prodMk ((continuous_fst.comp continuous_snd).prodMk
      ((j.params_continuous p).comp (continuous_snd.comp continuous_snd)))).continuousOn
    (fun _ hz ↦ ⟨mem_univ _, j.params_mem hp hz.2, ha⟩)

/-- Joint identification on the superunit slice. -/
theorem identifiable (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {t : ℝ} {z : ℝ × ℝ} (hz : z ∈ region)
    (he : (fun x ↦ D x (t, p)) =ᵐ[volume] fun x ↦ D x (z.1, j.params p z.2)) :
    (t, p j.index) = z := by
  obtain ⟨h1, h2⟩ := Prod.mk.inj (ParetoJointCompact.identifiable (w := (t, p))
    (v := (z.1, j.params p z.2)) ⟨hp, ha⟩ ⟨j.params_mem hp hz, ha⟩ he)
  exact Prod.ext h1 ((congrArg (fun q : GB2.Parameter ↦ q j.index) h2).trans
    (j.params_index p z.2))

theorem compact_exclusion (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (ht : (t, p j.index) ∈ K)
    (henv : ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (z.1, j.params p z.2) ≤ G x)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (D x (t, p)))
      (criterion (Free.params j) p)) (K ∩ {z | ε ≤ dist z (t, p j.index)}) δ := by
  have hc : Continuous fun z : ℝ × ℝ ↦ (z.1, j.params p z.2) :=
    continuous_fst.prodMk ((j.params_continuous p).comp continuous_snd)
  have hinj : InjOn (fun z : ℝ × ℝ ↦ (z.1, j.params p z.2)) K := fun a _ b _ h ↦
    Prod.ext (Prod.ext_iff.mp h).1 (by
      simpa [Free.params_index] using congrArg (fun q : Param ↦ q.2 j.index) h)
  have hD : MapsTo (fun z : ℝ × ℝ ↦ (z.1, j.params p z.2)) K ParetoJointCompact.superunit :=
    fun _ hz ↦ ⟨j.params_mem hp (hKD hz), ha⟩
  cases j
  · exact ParetoJointCompact.compact_exclusion (fun z : ℝ × ℝ ↦ (z.1, Free.params .scale p z.2))
      hc hinj hK hD ht henv s ε hε
  · exact ParetoJointCompact.compact_exclusion (fun z : ℝ × ℝ ↦ (z.1, Free.params .shape p z.2))
      hc hinj hK hD ht henv s ε hε

/-- Joint consistency for all superunit exponents on a compact fitting set. -/
theorem compact_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (ht : (t, p j.index) ∈ K)
    (henv : ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (z.1, j.params p z.2) ≤ G x)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion (Free.params j) p)) K m slack) :
    Consistent P m.estimate (t, p j.index) := by
  have hex := compact_exclusion j hp ha t hK hKD ht henv s
  cases j
  · exact ParetoJointCompact.consistent_of_exclusion
      (fun z : ℝ × ℝ ↦ (z.1, Free.params .scale p z.2)) ht s hex m slack hs0 hs hm
  · exact ParetoJointCompact.consistent_of_exclusion
      (fun z : ℝ × ℝ ↦ (z.1, Free.params .shape p z.2)) ht s hex m slack hs0 hs hm

end ParetoJointTransfer
end Asymptotics
end

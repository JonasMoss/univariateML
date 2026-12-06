module
public import Asymptotics.Families.Twopiece4TwoEdgeProfile

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Rate2IndependentEdges
open Twopiece4GedPathLaw Twopiece4GedGlobalPoisson

noncomputable def freeRatioProfile (z : Z×Z) (p : ℝ×ℝ) :=
  globalProfile z.1 p.1+globalProfile z.2 p.2

/-- In effective edge temperatures, including a single zero
temperature, the unconstrained limiting profile has a unique global
optimizer. This does not assert identification of the skew ratio at
the double hard trace. -/
theorem freeRatioGlobal_unique :
    ∀ᵐ z ∂law.prod law,∃ p∈Ici (0:ℝ) ×ˢ Ici (0:ℝ),
      IsMaxOn (freeRatioProfile z) (Ici (0:ℝ) ×ˢ Ici (0:ℝ)) p ∧
      ∀ q∈Ici (0:ℝ) ×ˢ Ici (0:ℝ),
        IsMaxOn (freeRatioProfile z) (Ici (0:ℝ) ×ˢ Ici (0:ℝ)) q → q=p := by
  have hL : ∀ᵐ z ∂law.prod law, ∃ t≥0, IsMaxOn (globalProfile z.1) (Ici 0) t ∧
      ∀ u≥0,IsMaxOn (globalProfile z.1) (Ici 0) u→u=t := by
    have hm : MeasurePreserving (Prod.fst : Z×Z→Z) (law.prod law) law :=
      ⟨measurable_fst,by simp⟩
    exact hm.quasiMeasurePreserving.ae global_unique_ae
  have hR : ∀ᵐ z ∂law.prod law, ∃ t≥0, IsMaxOn (globalProfile z.2) (Ici 0) t ∧
      ∀ u≥0,IsMaxOn (globalProfile z.2) (Ici 0) u→u=t := by
    have hm : MeasurePreserving (Prod.snd : Z×Z→Z) (law.prod law) law :=
      ⟨measurable_snd,by simp⟩
    exact hm.quasiMeasurePreserving.ae global_unique_ae
  filter_upwards [hL,hR] with z ⟨a,ha,hma,hua⟩ ⟨b,hb,hmb,hub⟩
  refine ⟨(a,b),⟨ha,hb⟩,?_,?_⟩
  · intro q hq
    exact add_le_add (hma hq.1) (hmb hq.2)
  · intro q hq hm
    apply Prod.ext
    · apply hua q.1 hq.1
      intro t ht
      have h := hm (show (t,q.2)∈Ici (0:ℝ) ×ˢ Ici (0:ℝ) from ⟨ht,hq.2⟩)
      change globalProfile z.1 t+globalProfile z.2 q.2 ≤
        globalProfile z.1 q.1+globalProfile z.2 q.2 at h
      exact le_of_add_le_add_right h
    · apply hub q.2 hq.2
      intro t ht
      have h := hm (show (q.1,t)∈Ici (0:ℝ) ×ˢ Ici (0:ℝ) from ⟨hq.1,ht⟩)
      change globalProfile z.1 q.1+globalProfile z.2 t ≤
        globalProfile z.1 q.1+globalProfile z.2 q.2 at h
      exact le_of_add_le_add_left h

#print axioms freeRatioGlobal_unique
end Asymptotics.Rate2IndependentEdges

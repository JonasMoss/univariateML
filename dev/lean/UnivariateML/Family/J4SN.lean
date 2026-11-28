module

public import UnivariateML.Family.SkewLSSN

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Fixed-slant skew-normal attainment and concentration. -/

@[expose] public section

namespace UnivariateML.J4SN

open Set Filter Real
open scoped Topology

/-- Atlas sn / alpha / criterion. A finite fit exists exactly
for nonconstant data, and constant data have no finite upper bound. -/
theorem held_slant {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (α : ℝ) :
    ((∃ p ∈ LocationScale.domain, IsMaxOn (SkewLSSN.logLik α x) LocationScale.domain p) ↔
      LocationScale.Nonconstant x) ∧
    (¬ LocationScale.Nonconstant x →
      ¬ BddAbove (SkewLSSN.logLik α x '' LocationScale.domain)) := by
  have hc (h : ¬ LocationScale.Nonconstant x) :
      ¬ BddAbove (SkewLSSN.logLik α x '' LocationScale.domain) := by
    let i : Fin n := ⟨0, hn⟩
    have he : x = fun _ ↦ x i := funext fun j ↦ by
      by_contra hji
      exact h ⟨j, i, hji⟩
    rw [he]
    exact SkewLSSN.constant_collapse α hn _
  refine ⟨⟨?_, ?_⟩, hc⟩
  · rintro ⟨p, hp, hm⟩
    by_contra h
    exact hc h ⟨_, (hm.isLUB hp).1⟩
  · intro h
    obtain ⟨p, hp, _⟩ := SkewLSSN.held_slant h α
    exact ⟨p, hp.1, hp.2⟩

end UnivariateML.J4SN
end

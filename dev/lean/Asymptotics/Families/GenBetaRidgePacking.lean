module

public import Asymptotics.Families.GenBetaRidgeHit
public import Asymptotics.Families.GenBetaRidgeHitPair
public import Asymptotics.Basic.BlockPacking
import Asymptotics.Basic.Bonferroni

set_option linter.style.header false

/-! # Packing signed excursions inside one Gaussian block

Leave a gap between neighboring subgrids to control pairs of hits with
the same sign. The pair estimate for opposite signs also applies within
one subgrid. Bonferroni then transfers the local lower bound to a block.

## Deviations

A lower estimate on each covered short interval and a bound on
correlations beyond the gap are explicit inputs. A sign occurs at most
once in the index set.
-/

public section
open Real Set MeasureTheory
namespace Asymptotics.GenBetaRidge

open BlockPacking

theorem blocks_lower {J S : Type*} [Fintype J] [Fintype S] (t : J → ℝ) (σ : S → ℝ)
    {B d g h u ρ lower : ℝ} (hs : ∀ s, |σ s| = 1) (hi : Function.Injective σ)
    (hb : 0 ≤ B) (hg : 0 < g) (hd : g < d) (hh : 0 < h) (hh' : 4 * h < d - g)
    (ht : ∀ x ∈ Icc 0 B, ∃ j, |x - t j| ≤ h)
    (hu : 0 ≤ u) (hp : 0 ≤ ρ) (hc : ∀ x : ℝ, g ≤ |x| → |corr x| ≤ ρ)
    (hl : ∀ (f : Fin (size d h) → J) (c : ℝ),
      (∀ j, t (f j) - c ∈ Icc 0 (d - g)) →
      (∀ x ∈ Ioo 0 (d - g), ∃ j, |x - (t (f j) - c)| ≤ 4 * h) →
      ∀ s, lower ≤ (blockLaw t).real (hit f (σ s) u)) :
    (Fintype.card S : ℝ) * count B d * lower -
      ((Fintype.card S : ℝ) * count B d) ^ 2 *
        ((size d h : ℝ) * size d h * exp (-(u ^ 2) / (1 + ρ))) ≤ blockProb t σ u := by
  obtain ⟨f, hin, hcov, hsep⟩ := pack t hb hg hd hh hh' ht
  let I := S × Fin (count B d)
  let E (i : I) := hit (f i.2) (σ i.1) u
  let q := (size d h : ℝ) * size d h * exp (-(u ^ 2) / (1 + ρ))
  have hm (i : I) : MeasurableSet (E i) := hit_measurable _ _ _
  have he (i : I) : lower ≤ (blockLaw t).real (E i) :=
    hl (f i.2) _ (hin i.2) (hcov i.2) i.1
  have hj (i k : I) (hik : i ≠ k) : (blockLaw t).real (E i ∩ E k) ≤ q := by
    have h (ha : σ i.1 = σ k.1) := hsep i.2 k.2 (fun h ↦ hik (Prod.ext (hi ha) h))
    simpa only [q, Fintype.card_fin] using
      hit_pair t (f i.2) (f k.2) (hs i.1) (hs k.1) hu hp hc h
  have hlb := Bonferroni.union_lower E hm he (by unfold q; positivity) hj
  simp only [I, Fintype.card_prod, Fintype.card_fin, Nat.cast_mul] at hlb
  refine hlb.trans (measureReal_mono ?_)
  intro x hx
  obtain ⟨i, hi⟩ := mem_iUnion.mp hx
  obtain ⟨j, hj⟩ := hi
  exact ⟨i.1, f i.2 j, hj⟩

end Asymptotics.GenBetaRidge
end

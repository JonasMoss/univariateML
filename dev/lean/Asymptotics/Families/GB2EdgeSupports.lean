module

public import Asymptotics.Families.GB2EdgeFloor
public import Asymptotics.Families.GB2EdgeResample
public import Asymptotics.Families.GB2EdgeMove

set_option linter.style.header false

/-! # Agreement of spacing derivatives at GB2 winners

A support is a differentiable curve of attainable scores that wins at
the observed spacing. A countable family of lower semicontinuous
envelopes controls all such curves simultaneously.

## Deviations

Only changes to spacings after the first arrival are used. The argument
does not require a measurable choice of maximizing trial.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

variable {x : Path} {j : ℕ}

/-- A realized differentiable score curve, maximal at the observed spacing. -/
def Supports (x : Path) (j : ℕ) (s : ℝ) :=
  ∃ g : ℝ → ℝ, HasDerivAt g s (x j) ∧
    (∀ q, limit (marks x) q ≤ g (x j)) ∧
    ∀ᶠ t in 𝓝 (x j), ∃ q, g t = limit (marks (Function.update x j t)) q

def Agrees (x : Path) :=
  ∀ j : ℕ, 0 < j → ∀ ⦃s t⦄, Supports x j s → Supports x j t → s = t

private theorem floor_near (h : Arrival (marks x)) (hj : 0 < j) :
    ∃ L : ℕ, ∀ᶠ t in 𝓝 (x j), ∀ q,
      limit (floored L (Function.update x j t)) q =
        limit (marks (Function.update x j t)) q := by
  have ht : Tendsto (fun i ↦ (marks x i - marks x 0) / (i:ℝ)) atTop (𝓝 1) := by
    simp_rw [sub_div]
    simpa only [sub_zero] using
      h.growth.sub ((tendsto_const_nhds (x := marks x 0)).div_atTop tendsto_natCast_atTop_atTop)
  obtain ⟨N,hN⟩ := eventually_atTop.1
    ((ht.eventually_const_lt (half_lt_self one_pos)).and (eventually_gt_atTop 0))
  refine ⟨N+1, ?_⟩
  filter_upwards [lt_mem_nhds (show x j - 1 < x j by linarith)] with t ht'
  let y := Function.update x j t
  have he (i : ℕ) : floored (N+1) y i = marks y i - marks y 0 := by
    apply max_eq_left
    have hb : (i:ℝ)/2 - N ≤ marks x i - marks x 0 := by
      rcases le_total N i with hi|hi
      · obtain ⟨hh,hi'⟩ := hN i hi
        have := (lt_div_iff₀ (Nat.cast_pos.mpr hi')).mp hh
        linarith
      · have hi' : (i:ℝ) ≤ N := by exact_mod_cast hi
        linarith [h.strict.monotone (Nat.zero_le i)]
    unfold y
    rw [marks_update,marks_update,ite_eq_right (not_le.mpr hj), Nat.cast_add, Nat.cast_one]
    split <;> linarith
  intro q
  cases q with
  | none => rfl
  | some p =>
    change score (floored (N+1) y) p.w p.u p.k p.b = score (marks y) p.w p.u p.k p.b
    simp only [score, sub_zero, he, sub_self]

private theorem cap_touch {g : ℝ → ℝ} {s : ℝ} {L m : ℕ}
    (hg : HasDerivAt g s (x j)) (hw : ∀ q, limit (marks x) q ≤ g (x j))
    (ht : ∀ᶠ t in 𝓝 (x j), ∃ q, g t = limit (marks (Function.update x j t)) q)
    (hL : ∀ᶠ t in 𝓝 (x j), ∀ q, limit (floored L (Function.update x j t)) q =
        limit (marks (Function.update x j t)) q)
    (hm : g (x j) < m) :
    g (x j) = capped L m (Function.update x j (x j)) ∧
    g ≤ᶠ[𝓝 (x j)] fun t ↦ capped L m (Function.update x j t) := by
  have he : g ≤ᶠ[𝓝 (x j)] fun t ↦ capped L m (Function.update x j t) := by
    filter_upwards [ht,hL,hg.continuousAt.eventually (gt_mem_nhds hm)] with t ht' hl htm
    obtain ⟨q,hq⟩ := ht'
    refine le_trans ?_ (le_capped L m _ q)
    rw [hl, ← hq, min_eq_left (le_of_lt htm)]
  refine ⟨le_antisymm he.self_of_nhds (ciSup_le fun q ↦ ?_),he⟩
  apply (min_le_left _ _).trans
  rw [hL.self_of_nhds q, Function.update_eq_self]
  exact hw q

theorem ae_agrees : ∀ᵐ x ∂stdExpSpace, Agrees x := by
  have he : ∀ᵐ x ∂stdExpSpace, ∀ L m j : ℕ,
      Envelope.SameSlope (fun t ↦ capped L m (Function.update x j t)) (x j) :=
    ae_all_iff.mpr fun L ↦ ae_all_iff.mpr fun m ↦ ae_spacings (capped_lsc L m)
  filter_upwards [arrival_ae,he] with x hx h j hj s t hs ht
  obtain ⟨L,hL⟩ := floor_near hx hj
  obtain ⟨g,hg,hgw,hgt⟩ := hs
  obtain ⟨f,hf,hfw,hft⟩ := ht
  obtain ⟨m,hm⟩ := exists_nat_gt (max (g (x j)) (f (x j)))
  obtain ⟨eg,lg⟩ := cap_touch hg hgw hgt hL (max_lt_iff.mp hm).1
  obtain ⟨ef,lf⟩ := cap_touch hf hfw hft hL (max_lt_iff.mp hm).2
  exact h L m j hg hf eg ef lg lf

end
end Asymptotics.GB2Edge
end

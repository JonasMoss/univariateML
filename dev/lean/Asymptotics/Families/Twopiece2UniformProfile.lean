module
public import Asymptotics.Families.GedUniformExperiment
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false
@[expose] public section
open Real Set
namespace Asymptotics.Twopiece2UniformProfile

/-- One side of the soft-edge limiting likelihood, with a fixed positive
inverse-shape coordinate and a positive realization of the shot noise. -/
noncomputable def side (c w τ A d : ℝ) :=
  -c*d-A*exp (-d/(w*τ))

noncomputable def optimum (c w τ A : ℝ) :=
  w*τ*log (A/(c*w*τ))

theorem optimum_exp {c w τ A : ℝ} (hc : 0<c) (hw : 0<w)
    (hτ : 0<τ) (hA : 0<A) :
    A*exp (-optimum c w τ A/(w*τ))=c*w*τ := by
  have hwt : 0<w*τ := mul_pos hw hτ
  have hden : 0<c*w*τ := by positivity
  unfold optimum
  rw [show -(w*τ*log (A/(c*w*τ)))/(w*τ) = -log (A/(c*w*τ)) by
    field_simp [hwt.ne'] <;> ring,exp_neg,exp_log (div_pos hA hden)]
  field_simp [hA.ne',hden.ne']

/-- Strict profile maximum. The gap is exactly a positive multiple
of the strict exponential-convexity gap. -/
theorem strict_side_max {c w τ A : ℝ} (hc : 0<c) (hw : 0<w)
    (hτ : 0<τ) (hA : 0<A) {d : ℝ} (hd : d≠optimum c w τ A) :
    side c w τ A d < side c w τ A (optimum c w τ A) := by
  let m := optimum c w τ A
  let z := -(d-m)/(w*τ)
  have hz : z≠0 := div_ne_zero (neg_ne_zero.mpr (sub_ne_zero.mpr hd)) (mul_pos hw hτ).ne'
  have he : 1+z<exp z := by
    simpa [add_comm] using Real.add_one_lt_exp hz
  have hgap : side c w τ A m-side c w τ A d = c*w*τ*(exp z-1-z) := by
    have hwt : 0<w*τ := mul_pos hw hτ
    have h := optimum_exp hc hw hτ hA
    change A*exp (-m/(w*τ))=c*w*τ at h
    have hdexp : exp (-d/(w*τ)) = exp (-m/(w*τ))*exp z := by
      rw [← exp_add]
      congr 1
      dsimp [z]
      ring
    unfold side
    rw [hdexp,← mul_assoc,h]
    dsimp [z]
    field_simp [hwt.ne']
    ring
  have hp : 0<c*w*τ*(exp z-1-z) := mul_pos (by positivity) (by linarith)
  linarith

/-- With both endpoints free and the join and inverse shape fixed,
there is a unique joint maximizer of the limiting endpoint contrast. -/
theorem unique_endpoint_profile {c a b τ A B : ℝ} (hc : 0<c)
    (ha : 0<a) (hb : 0<b) (hτ : 0<τ) (hA : 0<A) (hB : 0<B) :
    ∃ q : ℝ×ℝ, IsMaxOn (fun p : ℝ×ℝ ↦
      side c a τ A p.1+side c b τ B p.2) univ q ∧
      ∀ p : ℝ×ℝ, IsMaxOn (fun r : ℝ×ℝ ↦
        side c a τ A r.1+side c b τ B r.2) univ p → p=q := by
  let q := (optimum c a τ A,optimum c b τ B)
  have hl (d : ℝ) : side c a τ A d≤side c a τ A q.1 := by
    by_cases h : d=q.1
    · rw [h]
    · exact (strict_side_max hc ha hτ hA h).le
  have hr (d : ℝ) : side c b τ B d≤side c b τ B q.2 := by
    by_cases h : d=q.2
    · rw [h]
    · exact (strict_side_max hc hb hτ hB h).le
  refine ⟨q,?_,?_⟩
  · intro p hp
    exact add_le_add (hl p.1) (hr p.2)
  · intro p hp
    have hh := hp (mem_univ q)
    by_contra hne
    have h : p.1≠q.1 ∨ p.2≠q.2 := by
      by_contra h
      push Not at h
      exact hne (Prod.ext h.1 h.2)
    rcases h with h|h
    · exact (not_le_of_gt (add_lt_add_of_lt_of_le (strict_side_max hc ha hτ hA h) (hr p.2))) hh
    · exact (not_le_of_gt (add_lt_add_of_le_of_lt (hl p.1) (strict_side_max hc hb hτ hB h))) hh

end Asymptotics.Twopiece2UniformProfile

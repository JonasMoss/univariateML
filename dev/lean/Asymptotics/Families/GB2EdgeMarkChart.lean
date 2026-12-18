module

public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
public import Mathlib.Analysis.SpecialFunctions.ExpDeriv
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

/-! # Recovering three ordered marks from their local moments

Exponentiating the negative centered marks at a common inverse width
reverses their order. A local inverse in these positive coordinates
then determines the original marks by taking logarithms.

## Deviations

This is a local chart. The moment inverse and smooth target function
are inputs. The inverse width must be strictly positive.
-/

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.GB2Edge
noncomputable section

abbrev Parameters := ℝ × ℝ
abbrev MarkVec := ℝ × ℝ × ℝ

def weights (p : Parameters) (y : MarkVec) : MarkVec :=
  (exp (p.1 - y.1 * p.2), exp (p.1 - y.2.1 * p.2), exp (p.1 - y.2.2 * p.2))

private def decode (p : Parameters) (v : MarkVec) : MarkVec :=
  ((p.1 - log v.1) / p.2, (p.1 - log v.2.1) / p.2, (p.1 - log v.2.2) / p.2)

private theorem decode_weights (p : Parameters) (ht : 0 < p.2) (y : MarkVec) :
    decode p (weights p y) = y := by
  simp [weights,decode,ht.ne']

def chartSet (M : MarkVec → MarkVec) (R : Parameters → MarkVec) :=
  {z : Parameters × MarkVec | 0 < z.1.2 ∧ z.2.1 < z.2.2.1 ∧ z.2.2.1 < z.2.2.2 ∧
    M (weights z.1 z.2) = R z.1}

theorem mark_chart {M : MarkVec → MarkVec} {R : Parameters → MarkVec}
    (hinv : ∀ {v : MarkVec}, 0 < v.2.2 → v.2.2 < v.2.1 → v.2.1 < v.1 →
      ∃ g : MarkVec → MarkVec, ContDiffAt ℝ 1 g (M v) ∧ ∀ᶠ w in 𝓝 v, g (M w) = w)
    (hs : ∀ p : Parameters, 0 < p.2 → ContDiffAt ℝ 1 R p)
    (z : Parameters × MarkVec) (hz : z ∈ chartSet M R) :
    ∃ f : Parameters → MarkVec, ContDiffAt ℝ 1 f z.1 ∧
      ∀ᶠ q in 𝓝 z, q ∈ chartSet M R → q.2 = f q.1 := by
  obtain ⟨ht,h1,h2,he⟩ := hz
  have hm {x y : ℝ} (h : x < y) : exp (z.1.1 - y*z.1.2) < exp (z.1.1 - x*z.1.2) :=
    exp_lt_exp.mpr (sub_lt_sub_left (mul_lt_mul_of_pos_right h ht) _)
  obtain ⟨g,hg,hg'⟩ := hinv (v := weights z.1 z.2) (exp_pos _) (hm h2) (hm h1)
  rw [he] at hg
  have hcomp : ContDiffAt ℝ 1 (fun p ↦ g (R p)) z.1 := hg.comp _ (hs z.1 ht)
  have hg0 : g (R z.1) = weights z.1 z.2 := by rw [← he]; exact hg'.self_of_nhds
  refine ⟨fun p ↦ decode p (g (R p)), ?_, ?_⟩
  · have ha : ContDiffAt ℝ 1 (fun p : Parameters ↦ p.1) z.1 := by fun_prop
    have hb : ContDiffAt ℝ 1 (fun p : Parameters ↦ p.2) z.1 := by fun_prop
    have he₁ : (g (R z.1)).1 ≠ 0 := by rw [hg0]; exact (exp_pos _).ne'
    have he₂ : (g (R z.1)).2.1 ≠ 0 := by rw [hg0]; exact (exp_pos _).ne'
    have he₃ : (g (R z.1)).2.2 ≠ 0 := by rw [hg0]; exact (exp_pos _).ne'
    exact ((ha.sub (hcomp.fst.log he₁)).div hb ht.ne').prodMk
      (((ha.sub (hcomp.snd.fst.log he₂)).div hb ht.ne').prodMk
        ((ha.sub (hcomp.snd.snd.log he₃)).div hb ht.ne'))
  · have hw : Continuous (fun q : Parameters × MarkVec ↦ weights q.1 q.2) := by
      unfold weights
      fun_prop
    filter_upwards [(hw.tendsto z).eventually hg'] with q hq hmem
    rw [← hmem.2.2.2,hq,decode_weights _ hmem.1]

end
end Asymptotics.GB2Edge
end

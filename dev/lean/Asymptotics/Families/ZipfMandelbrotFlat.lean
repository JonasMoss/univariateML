module

public import Asymptotics.Families.ZipfMandelbrotLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Identical Zipf–Mandelbrot laws and consistency obstructions

A common statistic of the observations cannot converge in probability to
different targets under identical sampling laws. This applies to the shift
at power zero, to the joint two-rank curve, and to any shape with one rank.

## Deviations

This rules out simultaneous consistency across indistinguishable truths.
It allows a rule to choose a particular representative. The rank result
below concerns the ordinary regular model and does not give a limit law
for a nonregular selection.
-/

@[expose] public section

open MeasureTheory Filter Topology UnivariateML.ZipfMandelbrot

namespace Asymptotics.ZipfMandelbrot.Exponent

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "W" => EuclideanSpace ℝ (Fin 2)

variable {r : ℕ} {s t : V} {v w : ℝ}

theorem law_eq_of_mass (h : ∀ x : Fin (r + 1),
    mass (s 0) v (r + 1) (x.val + 1) = mass (t 0) w (r + 1) (x.val + 1)) :
    (model r v).law s = (model r w).law t := by
  refine Measure.ext_of_singleton fun x ↦ ?_
  rw [singleton_mass,singleton_mass,h]

theorem law_uniform (r : ℕ) (v w : ℝ) :
    (model r v).law 0 = (model r w).law 0 :=
  law_eq_of_mass fun _ ↦ zero_power _ _ _ _

theorem law_pair (hv : -1 < v) (hw : -1 < w) (h : s 0 * spacing v = t 0 * spacing w) :
    (model 1 v).law s = (model 1 w).law t := by
  refine law_eq_of_mass fun x ↦ ?_
  fin_cases x
  · exact (two_equal hv hw h).1
  · exact (two_equal hv hw h).2

theorem law_single (s t : V) (v w : ℝ) :
    (model 0 v).law s = (model 0 w).law t := by
  have hm (a b : ℝ) : mass a b 1 1 = 1 := by
    simpa using normalized a b (m := 1) one_pos
  refine law_eq_of_mass fun x ↦ ?_
  fin_cases x
  exact (hm _ _).trans (hm _ _).symm

section Rules

variable {Ω E : Type*} [MeasurableSpace Ω] [NormedAddCommGroup E] {P : Measure Ω}
  [IsProbabilityMeasure P]

/-- The rule takes only the observed sequence as input. This formulation even
allows using observations beyond the current sample size. -/
def AtLaw (P : Measure Ω) (T : (ℕ → Ω → Fin (r + 1)) → ℕ → Ω → E)
    (ν : Measure (Fin (r + 1))) (a : E) : Prop :=
  ∀ data : IIDSample P ν, Consistent P (T data.obs) a

theorem same_target {a b : E} {T : (ℕ → Ω → Fin (r + 1)) → ℕ → Ω → E}
    {ν ρ : Measure (Fin (r + 1))} (data : IIDSample P ν) (he : ν = ρ)
    (ha : AtLaw P T ν a) (hb : AtLaw P T ρ b) : a = b := by
  subst ρ
  obtain ⟨_,h⟩ := (tendstoInMeasure_ae_unique (ha data) (hb data)).exists
  exact h

theorem no_common_shift {T : (ℕ → Ω → Fin (r + 1)) → ℕ → Ω → ℝ}
    (data : IIDSample P ((model r v).law 0)) (hne : v ≠ w)
    (ha : AtLaw P T ((model r v).law 0) v) :
    ¬ AtLaw P T ((model r w).law 0) w :=
  fun hb ↦ hne (same_target data (law_uniform r v w) ha hb)

theorem no_common_pair {T : (ℕ → Ω → Fin 2) → ℕ → Ω → ℝ × ℝ}
    (data : IIDSample P ((model 1 v).law s)) (hv : -1 < v) (hw : -1 < w)
    (h : s 0 * spacing v = t 0 * spacing w) (hne : v ≠ w)
    (ha : AtLaw P T ((model 1 v).law s) (s 0, v)) :
    ¬ AtLaw P T ((model 1 w).law t) (t 0, w) :=
  fun hb ↦ hne (congrArg Prod.snd (same_target data (law_pair hv hw h) ha hb))

end Rules

theorem uniform_not_regular (r : ℕ) (hv : -1 < v) :
    ¬ FiniteSmooth.Regular ((model r v).law 0) (pairPoint 0 v hv) jointLog := by
  intro h
  let e : W := !₂[0,1]
  have he : e ≠ 0 := by
    intro h₀
    have h₁ := congrArg (fun u : W ↦ u 1) h₀
    exact one_ne_zero (show (1 : ℝ) = 0 from h₁)
  apply he
  apply h.rank
  intro x
  have hc : HasDerivAt (fun u : ℝ ↦ u • e) e v := by
    simpa using (hasDerivAt_id' v).smul_const e
  have hv' : v • e = (pairPoint 0 v hv).truth := by
    ext i
    fin_cases i <;> simp [pairPoint,e]
  have hm : DifferentiableAt ℝ (jointLog x) (v • e) := by
    rw [hv']
    exact (h.smooth x _ (pairPoint 0 v hv).truth_mem).differentiableAt (by norm_num)
  have hh := hm.hasFDerivAt.comp_hasDerivAt v hc
  have hconst : jointLog x ∘ (fun u : ℝ ↦ u • e) = fun _ ↦ Real.log (prob r 0 v x) := by
    funext u
    simp only [Function.comp_apply,jointLog,logMass,prob]
    have hz : (u • e) 0 = 0 := by simp [e]
    rw [hz,zero_power _ v]
  rw [hconst,hv'] at hh
  exact hh.unique (hasDerivAt_const _ _)

end
end Asymptotics.ZipfMandelbrot.Exponent
end

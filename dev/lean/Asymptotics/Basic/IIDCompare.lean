module

public import Asymptotics.Basic.PairedSample
public import Asymptotics.Basic.NormalizedReplace
public import Asymptotics.Basic.SmoothOrthant

set_option linter.style.header false

/-! # Signed rectangular comparison for standardized iid sums

Compare a sample with a reference vector whose normalized iid sum
has the same law. Coordinates can be repeated with different signs.
Neither covariance matrix needs to be invertible.

## Deviations

The coordinate means must match. The third moment and entrywise
second moment bounds are for one observation before scaling.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace
noncomputable section


variable {X Ω J : Type*} [MeasurableSpace X] [MeasurableSpace Ω] [Fintype J]
  {ν : Measure X} [IsProbabilityMeasure ν] {μ : Measure (J → ℝ)} [IsProbabilityMeasure μ]
  {P : Measure Ω} [IsProbabilityMeasure P] {n : ℕ} {δ ρ : ℝ}

structure MomentMatch (ν : Measure X) (μ : Measure (J → ℝ))
    (f : X → J → ℝ) (δ ρ : ℝ) : Prop where
  measurable : Measurable f
  left : ∀ j, MemLp (fun x ↦ f x j) 3 ν
  right : ∀ j, MemLp (fun y ↦ y j) 3 μ
  mean : ∀ j, (∫ x, f x j ∂ν) = ∫ y, y j ∂μ
  second : ∀ j k, |(∫ x, f x j * f x k ∂ν) - ∫ y, y j * y k ∂μ| ≤ δ
  third : ∀ j, (∫ x, |f x j| ^ 3 ∂ν) + (∫ y, |y j| ^ 3 ∂μ) ≤ ρ

def budget (D h δ ρ : ℝ) (d n : ℕ) :=
  (D / h) ^ 2 * d ^ 2 * δ + (D / h) ^ 3 * d ^ 3 * (ρ / sqrt n)

def signedSum (n : ℕ) (σ : J → ℝ) (f : X → J → ℝ) (x : ℕ → X) (j : J) :=
  σ j * ((∑ i : Fin n, f (x i) j) / sqrt n)

omit [Fintype J] in
theorem signedSum_measurable (n : ℕ) (σ : J → ℝ) {f : X → J → ℝ} (hf : Measurable f) :
    Measurable (signedSum n σ f) := by
  unfold signedSum
  fun_prop

theorem MomentMatch.paired {f : X → J → ℝ} (h : MomentMatch ν μ f δ ρ)
    (hn : 0 < n) (σ : J → ℝ) (hσ : ∀ j, |σ j| = 1) {F : (J → ℝ) → ℝ} {D r : ℝ}
    (ht : SmoothTest F ((D / r) ^ 2) ((D / r) ^ 3)) :
    |(∫ w, F (signedSum n σ f (fun i ↦ (w i).1)) ∂pairs ν μ) -
      ∫ w, F (signedSum n σ id (fun i ↦ (w i).2)) ∂pairs ν μ| ≤
        budget D r δ ρ (Fintype.card J) n := by
  let A (i : Fin n) (w : ℕ → X × (J → ℝ)) := f (w i).1
  let B (i : Fin n) (w : ℕ → X × (J → ℝ)) := (w i).2
  have ha := (leftSample ν μ).law
  have hb := (rightSample ν μ).law
  have hf := h.measurable
  refine ht.normalized hn (A := A) (B := B) (P := pairs ν μ)
    (fun i ↦ hf.comp ((measurable_pi_apply i.val).fst))
    (fun i ↦ (measurable_pi_apply i.val).snd)
    (paired_independent n hf) (fun i j ↦ (ha i).memLp_comp (h.left j))
    (fun i j ↦ (hb i).memLp_comp (h.right j)) ?_ ?_ ?_ σ hσ
  · intro i j
    exact ((ha i).integral_comp (f := fun x ↦ f x j) (h.left j).aestronglyMeasurable).trans
      ((h.mean j).trans ((hb i).integral_comp (f := fun y ↦ y j)
        (h.right j).aestronglyMeasurable).symm)
  · intro i j k
    have h1 := (ha i).integral_comp (f := fun x ↦ f x j * f x k) (by fun_prop)
    have h2 := (hb i).integral_comp (f := fun y ↦ y j * y k) (by fun_prop)
    exact (congrArg abs (congrArg₂ (· - ·) h1 h2)).le.trans (h.second j k)
  · intro i j
    have h1 := (ha i).integral_comp (f := fun x ↦ |f x j| ^ 3)
      (by apply Measurable.aestronglyMeasurable; fun_prop)
    have h2 := (hb i).integral_comp (f := fun y ↦ |y j| ^ 3)
      (by apply Measurable.aestronglyMeasurable; fun_prop)
    exact (congrArg₂ (· + ·) h1 h2).le.trans (h.third j)

theorem iid_comparison :
    ∃ D > (0 : ℝ), ∀ {J : Type*} [Fintype J] {μ : Measure (J → ℝ)}
      [IsProbabilityMeasure μ] {f : X → J → ℝ} {δ ρ : ℝ},
      MomentMatch ν μ f δ ρ → ∀ (s : IIDSample P ν) {n : ℕ}, 0 < n →
      HasLaw (fun w j ↦ (∑ i : Fin n, (rightSample ν μ).obs i w j) / sqrt n) μ
        (pairs ν μ) →
      ∀ σ : J → ℝ, (∀ j, |σ j| = 1) → ∀ (b : J → ℝ) (r : ℝ), 0 < r →
      let ε := budget D r δ ρ (Fintype.card J) n
      let p := P.real {w | ∀ j, signedSum n σ f (fun i ↦ s.obs i w) j ≤ b j}
      μ.real {x | ∀ j, σ j * x j ≤ b j - r} - ε ≤ p ∧
        p ≤ μ.real {x | ∀ j, σ j * x j ≤ b j + r} + ε := by
  obtain ⟨D, hD, h⟩ := orthant_sandwich
  refine ⟨D, hD, ?_⟩
  intro J _ μ _ f δ ρ hm s n hn hμ σ hσ b r hr ε p
  let U := fun w : ℕ → X × (J → ℝ) ↦ signedSum n σ f (fun i ↦ (w i).1)
  let V := fun w : ℕ → X × (J → ℝ) ↦ signedSum n σ id (fun i ↦ (w i).2)
  have hu : Measurable U := (signedSum_measurable n σ hm.measurable).comp (by fun_prop)
  have hv : Measurable V := (signedSum_measurable n σ measurable_id).comp (by fun_prop)
  have hh := h (P := pairs ν μ) hu hv b r hr ε (fun _ ht ↦ hm.paired hn σ hσ ht)
  have hx : (pairs ν μ).real {w | ∀ j, U w j ≤ b j} = p := by
    refine event_transfer s (A := {x | ∀ j, signedSum n σ f x j ≤ b j}) ?_ μ
    simp only [ofPred_forall]
    exact MeasurableSet.iInter (fun j ↦ measurableSet_le
      ((measurable_pi_apply j).comp (signedSum_measurable n σ hm.measurable)) measurable_const)
  have hy (c : J → ℝ) : (pairs ν μ).real {w | ∀ j, V w j ≤ c j} =
      μ.real {x | ∀ j, σ j * x j ≤ c j} := by
    apply hμ.measureReal_eq (p := fun x ↦ ∀ j, σ j * x j ≤ c j)
    simp only [ofPred_forall]
    exact MeasurableSet.iInter (fun j ↦ measurableSet_le (by fun_prop) measurable_const)
  rw [hx, hy (fun j ↦ b j - r), hy (fun j ↦ b j + r)] at hh
  exact hh


end
end Asymptotics.LindebergReplace
end

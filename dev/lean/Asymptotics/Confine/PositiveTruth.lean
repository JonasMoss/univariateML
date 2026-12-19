module

public import Asymptotics.Confine.Joint
import Asymptotics.Families.LocalRootExtended

set_option linter.style.header false

/-! # Compact separation at a positive continuous density

A jointly upper semicontinuous competing density may vanish on whole
regions. One integrable envelope with respect to the reference measure
suffices for a uniform gap in empirical mean square-root ratios.

## Deviations

The true density must be everywhere positive. Competing densities
need only have mass at most one. The conclusion is in outer probability.
-/

@[expose] public section
open Set Filter Topology MeasureTheory Real
namespace Asymptotics.PositiveTruth
noncomputable section

variable {X Θ Ω : Type*} [TopologicalSpace X] [MeasurableSpace X] [OpensMeasurableSpace X]
  [MetricSpace Θ] [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν μ : Measure X} [IsProbabilityMeasure ν] {d : X → Θ → ℝ} {p : Θ} {A : Set Θ}

def root (d : X → Θ → ℝ) (p : Θ) (x : X) (q : Θ) := √(d x q / d x p)

omit [MeasurableSpace X] [OpensMeasurableSpace X] in
theorem root_usc (hp : ∀ x, 0 < d x p) (hc : Continuous (fun x ↦ d x p))
    (hu : UpperSemicontinuousOn (Function.uncurry d) (univ ×ˢ A)) :
    UpperSemicontinuousOn (Function.uncurry (root d p)) (univ ×ˢ A) := by
  intro z hz b hb
  have hb' := (sqrt_nonneg _).trans_lt hb
  have hl := (div_lt_iff₀ (hp z.1)).mp ((sqrt_lt' hb').mp hb)
  obtain ⟨a,ha,ha'⟩ := exists_between hl
  have ht : Continuous (fun y : X × Θ ↦ b ^ 2 * d y.1 p) :=
    continuous_const.mul (hc.comp continuous_fst)
  filter_upwards [hu z hz a ha, (ht.continuousWithinAt.tendsto).eventually
    (lt_mem_nhds ha')] with y hy hy'
  exact (sqrt_lt' hb').mpr ((div_lt_iff₀ (hp _)).mpr (hy.trans hy'))

/-- A compact family of distinct alternatives loses uniformly.
The measure identities allow using an existing named sampling law. -/
theorem separate (s : IIDSample P ν) (hA : IsCompact A) (hne : p ∉ A)
    (hp : ∀ x, 0 < d x p) (hc : Continuous (fun x ↦ d x p))
    (hw : ∀ f : X → ℝ, Integrable f ν ↔ Integrable (fun x ↦ d x p * f x) μ)
    (he : ∀ f : X → ℝ, (∫ x, f x ∂ν) = ∫ x, d x p * f x ∂μ)
    (hu : UpperSemicontinuousOn (Function.uncurry d) (univ ×ˢ A))
    (hn : ∀ q ∈ A, ∀ x, 0 ≤ d x q)
    (hi : ∀ q ∈ A, Integrable (fun x ↦ d x q) μ)
    (hm : ∀ q ∈ A, (∫ x, d x q ∂μ) ≤ 1)
    (hid : ∀ q ∈ A, ¬ (fun x ↦ d x q) =ᵐ[ν] fun x ↦ d x p)
    {g : X → ℝ} (hg : Integrable g μ) (hb : ∀ q ∈ A, ∀ x, d x q ≤ g x) :
    ∃ δ > 0, Excludes P (meanGap s (root d p) p) A δ := by
  have ht : (fun x ↦ root d p x p) = fun _ ↦ 1 := by
    funext x
    rw [root,div_self (hp x).ne',sqrt_one]
  have hs (q) (hq : q ∈ A) (x) : d x p * (root d p x q)^2 = d x q := by
    rw [root,sq_sqrt (div_nonneg (hn q hq x) (hp x).le),mul_div_cancel₀ _ (hp x).ne']
  have hsq (q) (hq : q ∈ A) : Integrable (fun x ↦ (root d p x q)^2) ν := by
    rw [hw]
    simp_rw [hs q hq]
    exact hi q hq
  have hu' := root_usc hp hc hu
  have hr (q) (hq : q ∈ A) : Integrable (fun x ↦ root d p x q) ν := by
    have hme := (upperSemicontinuousOn_univ_iff.mp
      (hu'.comp (g := fun x ↦ (x,q)) (by fun_prop) (fun _ _ ↦ ⟨mem_univ _,hq⟩))).measurable
    exact ((memLp_two_iff_integrable_sq hme.aestronglyMeasurable).mpr
      (hsq q hq)).integrable (by norm_num)
  have hgi : Integrable (fun x ↦ g x / d x p) ν := by
    rw [hw]
    simpa only [mul_div_cancel₀ _ (hp _).ne'] using hg
  refine compact_excludes_of_joint_usc s hA hne (by rw [ht]; exact measurable_const)
    (by rw [ht]; exact integrable_const 1) hu' hr ((integrable_const 1).add hgi) ?_ ?_
  · refine ae_of_all _ fun x q hq ↦ ?_
    have h : (root d p x q)^2 ≤ g x / d x p := (le_div_iff₀ (hp x)).mpr ((mul_comm _ _).trans_le
      ((hs q hq x).trans_le (hb q hq x)))
    change root d p x q ≤ 1 + g x / d x p
    nlinarith [sq_nonneg (root d p x q - 1)]
  intro q hq
  rw [ht,integral_const,probReal_univ,one_smul]
  apply LocalRootExtended.ratio_integral_lt_one (hr q hq) (hsq q hq)
  · rw [he]
    simp_rw [hs q hq]
    exact hm q hq
  intro heq
  apply hid q hq
  filter_upwards [heq] with x hx
  simpa only [hx,one_pow,mul_one] using (hs q hq x).symm

end
end Asymptotics.PositiveTruth
end

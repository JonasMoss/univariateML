module

public import Asymptotics.Face.ActiveScore
public import Asymptotics.Face.ExactSelection
public import Asymptotics.Face.BoundProbability
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact active sets from one-sided score bounds

The statistic testing a face is the sum of its inward coordinate and
its residual score at the Gaussian projection. A positive coordinate
forces slackness. A negative residual rules out a slack optimum.
Intersecting the two regions tests simultaneous selection without an independence
assumption.

## Deviations
A score limit, a bound on the projected coordinate when the sample
binds and a one-sided residual bound when it does not are hypotheses.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.Face.TestedFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {M : Matrix (Fin n) (Fin n) ℝ}
local notation "V" => EuclideanSpace ℝ (Fin n)
local notation "A" => Matrix.toEuclideanCLM (𝕜 := ℝ) M

variable {F G : TestedFace (EuclideanSpace ℝ (Fin n))}
  {X : EuclideanSpace ℝ (Fin n) → EuclideanSpace ℝ (Fin n)}
  {Z : ℕ → Ω → EuclideanSpace ℝ (Fin n)} {B D : ℕ → Set Ω}

/-- The two halves of the finite-sample comparison. -/
def Comparison (P : Measure Ω) (F : TestedFace V) (M : Matrix (Fin n) (Fin n) ℝ)
    (X : V → V) (Z : ℕ → Ω → V) (B : ℕ → Set Ω) :=
  ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P,
    let z := Z i.1 i.2
    (i.2 ∈ B i.1 → F.coord (X z) ≤ ε) ∧
    (i.2 ∉ B i.1 → -ε ≤ F.slope (Matrix.toEuclideanCLM (𝕜 := ℝ) M) z (X z))


theorem Comparison.agree (h : Comparison P F M X Z B) (hm : M.PosDef)
    (hc : Continuous X) (hx : ∀ z, F.Optimal A z (X z))
    (hz : TendstoInDistribution Z atTop id (fun _ ↦ P) (multivariateGaussian 0 M)) :
    ∀ᶠ i in highProbability P, i.2 ∈ B i.1 ↔ F.coord (X (Z i.1 i.2)) = 0 := by
  let T := fun z ↦ F.signed A z (X z)
  have ht : Continuous T := by unfold T signed slope; fun_prop
  let ν := multivariateGaussian 0 M
  have hl : TendstoInDistribution (fun k w ↦ T (Z k w)) atTop id (fun _ ↦ P) (ν.map T) := by
    have hh := hz.continuous_comp ht
    refine ⟨hh.forall_aemeasurable, aemeasurable_id, ?_⟩
    simpa [Function.comp_def, ν] using hh.tendsto
  have h₀ : ν.map T {0} = 0 := by
    rw [Measure.map_apply ht.measurable (measurableSet_singleton _)]
    suffices h : ∀ᵐ z ∂ν, T z ≠ 0 by
      change ν {z | T z = 0} = 0
      simpa using ae_iff.mp h
    filter_upwards [F.strict hm] with z hne
    exact hne _ (hx z)
  suffices hs : ∀ᶠ i in highProbability P, i.2 ∈ B i.1 ↔ T (Z i.1 i.2) ≤ 0 by
    filter_upwards [hs] with i hi
    exact hi.trans (hx _).binding.symm
  rw [highProbability_iff]
  apply ExactSelection.sign_bridge hl h₀ (B := B)
  intro ε hε
  let S := fun k ↦ {w | ε < |T (Z k w)| → (w ∈ B k ↔ T (Z k w) ≤ 0)}
  refine ⟨S, ?_, fun _ _ h ↦ h⟩
  apply (highProbability_iff (P := P) (Q := fun i ↦ i.2 ∈ S i.1)).mp
  filter_upwards [h ε hε] with i hi hsep
  let z := Z i.1 i.2
  have hle := (hx z).signs.1
  have hge := (hx z).1.2.1
  change ε < |F.coord (X z) + F.slope A z (X z)| at hsep
  change i.2 ∈ B i.1 ↔ F.coord (X z) + F.slope A z (X z) ≤ 0
  constructor
  · intro hb
    have hl : F.coord (X z) ≤ ε := hi.1 hb
    rcases lt_abs.mp hsep with ha | ha <;> linarith
  intro hb
  by_contra hn
  have hl : -ε ≤ F.slope A z (X z) := hi.2 hn
  rcases lt_abs.mp hsep with ha | ha <;> linarith

theorem binding_region (hm : M.PosDef) (hc : Continuous X)
    (hx : ∀ z, F.Optimal A z (X z)) :
    MeasurableSet {z | F.coord (X z) = 0} ∧
    multivariateGaussian 0 M (frontier {z | F.coord (X z) = 0}) = 0 := by
  let T := fun z ↦ F.signed A z (X z)
  have ht : Continuous T := by unfold T signed slope; fun_prop
  have he : {z | F.coord (X z) = 0} = {z | T z ≤ 0} := Set.ext fun z ↦ (hx z).binding
  rw [he]
  refine ⟨(isClosed_le ht continuous_const).measurableSet, ?_⟩
  suffices ha : ∀ᵐ z ∂multivariateGaussian 0 M, z ∉ frontier {z | T z ≤ 0} by
    simpa using ae_iff.mp ha
  filter_upwards [F.strict hm] with z hne hz
  have hle : T z ≤ 0 := by
    have hd := hz.1
    rw [(isClosed_le ht (continuous_const (y := (0 : ℝ)))).closure_eq] at hd
    exact hd
  exact hz.2 (mem_interior_iff_mem_nhds.mpr
    (ht.continuousAt.eventually (ge_mem_nhds (lt_of_le_of_ne hle (hne _ (hx z))))))


theorem Comparison.probability (h : Comparison P F M X Z B) (hm : M.PosDef)
    (hc : Continuous X) (hx : ∀ z, F.Optimal A z (X z))
    (hz : TendstoInDistribution Z atTop id (fun _ ↦ P) (multivariateGaussian 0 M)) :
    Tendsto (fun k ↦ P (B k)) atTop
      (𝓝 (multivariateGaussian 0 M {z | F.coord (X z) = 0})) := by
  obtain ⟨hm', h₀⟩ := binding_region hm hc hx
  exact ExactSelection.region_probability hz hm' h₀ (highProbability_iff.mp (h.agree hm hc hx hz))

theorem Comparison.both (h : Comparison P F M X Z B) (g : Comparison P G M X Z D)
    (hm : M.PosDef) (hc : Continuous X) (hx : ∀ z, F.Optimal A z (X z))
    (hy : ∀ z, G.Optimal A z (X z))
    (hz : TendstoInDistribution Z atTop id (fun _ ↦ P) (multivariateGaussian 0 M)) :
    Tendsto (fun k ↦ P (B k ∩ D k)) atTop
      (𝓝 (multivariateGaussian 0 M {z | F.coord (X z) = 0 ∧ G.coord (X z) = 0})) := by
  obtain ⟨ha, h₀⟩ := binding_region hm hc hx
  obtain ⟨hb, h₁⟩ := binding_region hm hc hy
  refine ExactSelection.region_probability hz (ha.inter hb)
    (measure_mono_null (frontier_inter_subset _ _) (measure_union_null
      (measure_mono_null inter_subset_left h₀) (measure_mono_null inter_subset_right h₁)))
    (B := fun k ↦ B k ∩ D k) ?_
  exact highProbability_iff.mp ((h.agree hm hc hx hz).and (g.agree hm hc hy hz) |>.mono
    fun _ hi ↦ and_congr hi.1 hi.2)

end Asymptotics.Face.TestedFace

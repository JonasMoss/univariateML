module

public import Asymptotics.Basic.Model
public import Asymptotics.Basic.ConditionalMap

set_option linter.style.header false

/-! # Physical parameters on the generalized beta gamma face

A chart displacement is (r − r₀, q − q₀, u), where u = a² and
r = pa + (q − 1)a/2. Undoing the chart yields the fourth-root rates
of the fitted power and the fitted product pa. We retain every other
statistic in the joint limit, including the likelihood gains.

## Deviations

The input is a joint root-n law in the adjusted chart. The product
is interpreted as the gamma rate at zero power. No finite value of
the lower shape p is assigned there. Its conditional law requires
a joint decision coordinate and a positive limiting mass for the
ordinary branch.
-/

@[expose] public section
open Real Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]
  {m : EstimatorSequence Ω V}

/-- The scaled power and the scaled error in the product pa. -/
def physical (q : ℝ) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) : ℝ × ℝ :=
  let h := m.estimate n ω
  let k := sqrt (sqrt (n : ℝ))
  (k * sqrt (h 2), k * (h 0 - (q + h 1 - 1) * sqrt (h 2) / 2))

def physicalLimit (q : ℝ) (v : V) : ℝ × ℝ :=
  (sqrt (v 2), -(q - 1) * sqrt (v 2) / 2)

private def transfer (q t : ℝ) (v : V) : ℝ × ℝ :=
  (sqrt (v 2), t * v 0 - (q + t ^ 2 * v 1 - 1) * sqrt (v 2) / 2)

private theorem transfer_agree (q : ℝ) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :
    transfer q (sqrt (sqrt (n : ℝ)))⁻¹ (rootNError m.estimate 0 n ω) = physical q m n ω := by
  by_cases hn : n = 0
  · simp [hn, rootNError, transfer, physical]
  let k := sqrt (sqrt (n : ℝ))
  have hk : 0 < k := by unfold k; positivity
  have hs : k ^ 2 = sqrt (n : ℝ) := sq_sqrt (sqrt_nonneg _)
  simp only [rootNError, sub_zero, transfer, physical, PiLp.smul_apply, smul_eq_mul,
    sqrt_mul (sqrt_nonneg _)]
  refine Prod.ext rfl ?_
  change k⁻¹ * (sqrt (n : ℝ) * m.estimate n ω 0) -
      (q + k⁻¹ ^ 2 * (sqrt (n : ℝ) * m.estimate n ω 1) - 1) *
        (k * sqrt (m.estimate n ω 2)) / 2 =
    k * (m.estimate n ω 0 - (q + m.estimate n ω 1 - 1) * sqrt (m.estimate n ω 2) / 2)
  rw [← hs]
  field_simp

/-- Add the physical report to a joint limit containing the estimated
chart displacement at root-n scale. -/
theorem joint_physical (q : ℝ) {E : Type*} [NormedAddCommGroup E] [MeasurableSpace E]
    [BorelSpace E] [SecondCountableTopology E] {Y : ℕ → Ω → E} {Z : Ω' → E}
    (h : TendstoInDistribution Y atTop Z (fun _ ↦ P) Q)
    {f : E → V} (hf : Continuous f)
    (he : ∀ n ω, f (Y n ω) = rootNError m.estimate 0 n ω) :
    TendstoInDistribution (fun n ω ↦ (Y n ω, physical q m n ω)) atTop
      (fun ω ↦ (Z ω, physicalLimit q (f (Z ω)))) (fun _ ↦ P) Q := by
  let g (x : E × ℝ) := (x.1, transfer q x.2 (f x.1))
  have hg : Continuous g := by unfold g transfer; fun_prop
  have ht : TendstoInMeasure P (fun n : ℕ ↦ fun _ ↦ (sqrt (sqrt (n : ℝ)))⁻¹)
      atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ (tendsto_sqrt_atTop.comp
        (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).inv_tendsto_atTop)
  have hl := h.continuous_comp_prodMk_of_tendstoInMeasure_const hg ht
    (fun _ ↦ aemeasurable_const)
  refine hl.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun ω ↦ ?_)
  · simp only [g, he, transfer_agree]
  simp [g, transfer, physicalLimit]
  ring

/-- The ordinary branch, characterized by strictly positive squared power. -/
def finiteSelection (m : EstimatorSequence Ω V) (n : ℕ) : Set Ω :=
  {ω | 0 < m.estimate n ω 2}

/-- The lower shape divided by the fourth root of n, used only on
the ordinary branch. The value at zero power is immaterial. -/
def scaledLower (q r : ℝ) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  let h := m.estimate n ω
  (r + (h 0 - (q + h 1 - 1) * sqrt (h 2) / 2)) / sqrt (h 2) / sqrt (sqrt (n : ℝ))

private theorem scaledLower_eq (q r : ℝ) (m : EstimatorSequence Ω V)
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    scaledLower q r m n ω =
      (r + (physical q m n ω).2 * (sqrt (sqrt (n : ℝ)))⁻¹) / (physical q m n ω).1 := by
  have hk : sqrt (sqrt (n : ℝ)) ≠ 0 := by positivity
  simp only [scaledLower, physical]
  rw [mul_comm (sqrt (sqrt (n : ℝ))) _, mul_inv_cancel_right₀ hk]
  rw [mul_comm (sqrt (sqrt (n : ℝ))) _, div_mul_eq_div_div]

/-- Conditional weak convergence of the rescaled lower shape. An
exact selection coordinate in the joint law is needed because the
limiting squared power can have an atom at zero. -/
theorem conditional_lower (q r : ℝ) {E : Type*} [NormedAddCommGroup E] [MeasurableSpace E]
    [BorelSpace E] [SecondCountableTopology E] {Y : ℕ → Ω → E} {Z : Ω' → E}
    (h : TendstoInDistribution Y atTop Z (fun _ ↦ P) Q)
    {f : E → V} (hf : Continuous f)
    (he : ∀ n ω, f (Y n ω) = rootNError m.estimate 0 n ω)
    {g : E → ℝ} (hg : Continuous g)
    (ha : ∀ n ω, g (Y n ω) = (finiteSelection m n).indicator (fun _ ↦ 1) ω)
    (hb : ∀ z, g (Z z) = {w | 0 < f (Z w) 2}.indicator (fun _ ↦ 1) z)
    (hp : 0 < Q {w | 0 < f (Z w) 2}) (test : BoundedContinuousFunction ℝ ℝ) :
    Tendsto (fun n ↦ (∫ ω in finiteSelection m n, test (scaledLower q r m n ω) ∂P) /
      P.real (finiteSelection m n)) atTop
      (𝓝 ((∫ z in {w | 0 < f (Z w) 2}, test (r / sqrt (f (Z z) 2)) ∂Q) /
        Q.real {w | 0 < f (Z w) 2})) := by
  have hl := joint_physical q h hf he
  refine BinaryDecision.conditional_map hl (finiteSelection m) {w | 0 < f (Z w) 2}
    (g ∘ Prod.fst) (hg.comp continuous_fst) ha hb hp (scaledLower q r m)
      (fun z ↦ r / sqrt (f (Z z) 2)) ?_ ?_ ?_ test
  · intro n
    have hm := m.measurable_estimate n
    apply Measurable.aemeasurable
    unfold scaledLower
    fun_prop
  · exact (show Measurable (fun y ↦ r / sqrt (f y 2)) by fun_prop).comp_aemeasurable
      h.aemeasurable_limit
  filter_upwards with z hz u ω hu _ hw
  have hk := ((tendsto_sqrt_atTop.comp (tendsto_sqrt_atTop.comp
    (tendsto_natCast_atTop_atTop.comp hu))).inv_tendsto_atTop)
  have hpos : 0 < f (Z z) 2 := hz
  have ht := (tendsto_const_nhds (x := r) |>.add (hw.snd_nhds.snd_nhds.mul hk)).div
    hw.snd_nhds.fst_nhds (sqrt_pos.mpr hpos).ne'
  rw [mul_zero, add_zero] at ht
  refine ht.congr' ?_
  filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
  exact (scaledLower_eq q r m hj (ω j)).symm

end
end Asymptotics.GenBetaGamma
end

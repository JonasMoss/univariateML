module

public import Asymptotics.Families.EdgeBothLapLaw
public import Asymptotics.Families.EdgeBothUniform

set_option linter.style.header false

/-! # Exact selection and uniqueness at the half-Laplace truth

In the two-moment model a shape-one maximizer at the first observation
has all its coordinates determined. With probability tending to one this
happens simultaneously for every global maximizer and one exists.

## Deviations

The statement is pointwise for the oriented half law, with exact
comparisons in the closure. It does not assert uniqueness on every sample.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "N" => (fun u ↦ log (powerScale u))
local notation "S" => bothSet powerHalf 0 1
local notation "L" => power 1

theorem laplace_both_fit_limit (s : IIDSample P (powerHalf 1)) : LapFitLaw s :=
  (lap_all_of_tight s (lap_uniform s)).fit_law

private theorem selected_equal {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {D A : ℝ}
    {r t : JointParam} (hr : LineExact L N powPhi 1 1 1 S x D A r)
    (ht : LineExact L N powPhi 1 1 1 S x D A t)
    (hr₁ : jointTrial 1 n r 1 = 1) (ht₁ : jointTrial 1 n t 1 = 1) : r = t := by
  have hr' := hr.2.2.1.1
  have ht' := ht.2.2.1.1
  unfold lineMean at hr' ht'
  rw [hr₁] at hr'
  rw [ht₁] at ht'
  have hp : 0 < halfMean powerHalf 1 := power_mean_pos one_pos
  have h₀ := exp_injective (sub_left_inj.mp
    (mul_left_cancel₀ hp.ne' (add_left_cancel (hr'.trans ht'.symm))))
  have he : jointTrial 1 n r = jointTrial 1 n t := by
    ext i
    fin_cases i
    · exact h₀
    · exact hr₁.trans ht₁.symm
  unfold jointTrial at he
  exact smul_right_injective _ (by positivity : (sqrt n)⁻¹ ≠ 0) (add_left_cancel he)

theorem laplace_both_unique (s : IIDSample P (powerHalf 1)) :
    Tendsto (fun n : ℕ ↦ P {ω | ¬ ∃! t : ℝ × ℝ × JointParam,
      LineExact L N powPhi 1 1 1 S (fun i : Fin n ↦ s.obs i ω) t.1 t.2.1 t.2.2})
      atTop (𝓝 0) := by
  obtain ⟨⟨D, A, r, fit⟩, hall, _⟩ := laplace_both_fit_limit s
  unfold LapAll at hall
  have hu := hall.add fit.exact
  rw [zero_add] at hu
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hbad
  simp only [mem_union, mem_ofPred_eq]
  by_contra! hg
  obtain ⟨hsel, he⟩ := hg
  have hs := hsel _ _ _ he
  apply hbad
  refine ⟨(D n ω, A n ω, r n ω), he, ?_⟩
  rintro ⟨d, a, t⟩ ht
  have ht' := hsel d a t ht
  have hd : d = D n ω := ht'.1.trans hs.1.symm
  have ha : a = A n ω := ht'.2.1.trans hs.2.1.symm
  subst d a
  exact Prod.ext rfl (Prod.ext rfl
    (selected_equal hn ht he ht'.2.2.2.2 hs.2.2.2.2))

end Asymptotics.ThinEdge

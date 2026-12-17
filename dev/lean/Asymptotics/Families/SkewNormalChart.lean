module

public import Asymptotics.Families.HalfNormalSelectionReported
public import Asymptotics.Families.LeftEMGEdgeWindow
public import Asymptotics.Families.Twopiece4GedProfilePath

set_option linter.style.header false

/-! # Skew-normal smoothing chart around the best hard fit

## Deviations

The variance floor makes the criterion continuous on each smooth chart,
including for constant input. It is inactive whenever the sample variance
is at least one eighth of the true squared scale.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewNormalChart
open HalfNormalSelectionRate LeftEMGEdgeWindow LeftEMGEdgeRace Twopiece4GedProfilePath

noncomputable def low (n : ℕ) (y : Fin n → ℝ) := if hn : 0 < n then first hn y else 0
noncomputable def avg (n : ℕ) (y : Fin n → ℝ) := (n : ℝ)⁻¹ * ∑ i, y i
noncomputable def sq (n : ℕ) (y : Fin n → ℝ) := (n : ℝ)⁻¹ * ∑ i, (y i)^2
noncomputable def rss (a u l : ℝ) := u - 2*l*a + l^2
noncomputable def gain (b : ℝ) (n : ℕ) (m a u d : ℝ) :=
  (n : ℝ)/2 * (log (max (b^2/8) (rss a u m)) -
    log (max (b^2/8) (rss a u (m+d/(n*c b)))))
noncomputable def objective (b : ℝ) (n : ℕ) (y : Fin n → ℝ) (p : Point) :=
  if 0 < p.2 then gain b n (low n y) (avg n y) (sq n y) p.1 -
    ∑ i, loss ((n*c b*(y i-low n y)-p.1)/p.2) else 0

theorem low_cont (n : ℕ) : Continuous (low n) := by
  unfold low
  by_cases h : 0 < n
  · simpa [h] using first_continuous h
  · simp only [dite_eq_right h]; exact continuous_const

theorem avg_cont (n : ℕ) : Continuous (avg n) := by unfold avg; fun_prop
theorem sq_cont (n : ℕ) : Continuous (sq n) := by unfold sq; fun_prop

variable {n : ℕ}

theorem low_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    low n (y ∘ σ) = low n y := by
  unfold low
  split <;> simp [first_perm]

theorem avg_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    avg n (y ∘ σ) = avg n y := by
  simp only [avg, Function.comp_apply]
  rw [Equiv.sum_comp σ y]

theorem sq_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    sq n (y ∘ σ) = sq n y := by
  simp only [sq, Function.comp_apply]
  rw [Equiv.sum_comp σ (fun i ↦ y i ^ 2)]

theorem objective_perm (b : ℝ) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    objective b n (y ∘ σ) = objective b n y := by
  funext p
  simp only [objective, avg_perm, sq_perm, low_perm, Function.comp_apply]
  rw [Equiv.sum_comp σ (fun i ↦ loss ((n*c b*(y i-low n y)-p.1)/p.2))]

theorem objective_measurable (b : ℝ) (n : ℕ) :
    Measurable (Function.uncurry (objective b n)) := by
  have h₁ := (low_cont n).measurable
  have h₂ := (avg_cont n).measurable
  have h₃ := (sq_cont n).measurable
  have h₄ := loss_continuous.measurable
  unfold Function.uncurry objective gain rss
  refine Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd) ?_ measurable_const
  fun_prop

theorem joint_cont {b : ℝ} (hb : 0 < b) (n : ℕ) :
    ContinuousOn (Function.uncurry (objective b n)) (univ ×ˢ smooth) := by
  intro z hz
  have ht : 0 < z.2.2 := hz.2
  have he : ∀ᶠ w : (Fin n → ℝ) × Point in 𝓝 z, 0 < w.2.2 :=
    (continuous_snd.snd.tendsto z).eventually (lt_mem_nhds ht)
  apply ContinuousAt.continuousWithinAt
  unfold Function.uncurry objective
  apply ContinuousAt.congr_of_eventuallyEq _ (he.mono fun w hw ↦ ite_eq_left hw)
  have h₁ := low_cont n
  have h₂ := avg_cont n
  have h₃ := sq_cont n
  have h₄ := loss_continuous
  have hpos (r : ℝ) : max (b^2/8) r ≠ 0 :=
    (lt_of_lt_of_le (by positivity : (0:ℝ)<b^2/8) (le_max_left _ r)).ne'
  unfold gain rss
  simp only [div_eq_mul_inv (b := (n : ℝ) * c b)]
  fun_prop (disch := first | exact ht.ne' | apply hpos | positivity)

theorem objective_cont {b : ℝ} (hb : 0 < b) (n : ℕ) (y : Fin n → ℝ) :
    ContinuousOn (objective b n y) smooth :=
  (joint_cont hb n).comp (continuous_const.prodMk continuous_id).continuousOn
    (fun _ hp ↦ ⟨mem_univ _, hp⟩)

end Asymptotics.SkewNormalChart

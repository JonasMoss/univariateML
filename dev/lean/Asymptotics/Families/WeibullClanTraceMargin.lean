module
public import Asymptotics.Families.WeibullClanBlockExpectation
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.WeibullClan
variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
local notation "μ" n => (Measure.pi fun _ : Fin n ↦ ν)
theorem expected_trace_floor_margin {f : ℝ × ℝ → ℝ} (hf : Measurable f)
    (hi : Integrable f (ν.prod ν)) (hnn : ∀ x,0≤f x)
    (trace : (n : ℕ) → (Fin n → ℝ) → ℝ)
    (hm : ∀ n, Measurable (trace n)) (T m : ℝ) (hm0 : 0<m)
    (hbad : Tendsto (fun n ↦ (μ n).real {y | T-m<trace n y}) atTop (𝓝 0)) :
    ∃ n≥2, ∃ floor : (Fin n → ℝ) → ℝ, Measurable floor ∧ Integrable floor (μ n) ∧
      (∀ y, min (trace n y) (pairAverage f y)≤floor y) ∧
      (∫ y,floor y ∂(μ n))<T := by
  let E (n : ℕ) : Set (Fin n → ℝ) := {y | T-m<trace n y}
  have hE (n : ℕ) : MeasurableSet (E n) := measurableSet_lt measurable_const (hm n)
  obtain ⟨δ,hδ,hsmall⟩ := pairAverage_small_event hf hi hnn (show 0<m/4 by positivity)
  let C := |T-m|+1
  have hC : 0<C := by dsimp [C]; positivity
  obtain ⟨n,hn,hN⟩ : ∃ n≥2, (μ n).real (E n)<min δ (m/(4*C)) := by
    have hpos : 0<min δ (m/(4*C)) := lt_min hδ (by positivity)
    exact ((eventually_ge_atTop 2).and (hbad.eventually_lt_const hpos)).exists
  let upper := pairAverage (n:=n) f
  let floor (y : Fin n → ℝ) := max (T-m) (min (trace n y) (upper y))
  have hu := pairAverage_integrable (n:=n) hf hi
  have hum := pairAverage_measurable (n:=n) hf
  have hfm : Measurable floor := measurable_const.max ((hm n).min hum)
  have hfi : Integrable floor (μ n) := by
    apply ((integrable_const |T-m|).add hu).mono' hfm.aestronglyMeasurable
    exact ae_of_all _ fun y ↦ by
      have hup := pairAverage_nonneg hn hnn y
      rw [Real.norm_eq_abs,abs_le]
      dsimp [floor]
      constructor
      · linarith [le_max_left (T-m) (min (trace n y) (upper y)),neg_abs_le (T-m)]
      · exact max_le (by linarith [le_abs_self (T-m)]) (by linarith [min_le_right (trace n y) (upper y),abs_nonneg (T-m)])
  refine ⟨n,hn,floor,hfm,hfi,fun y ↦ le_max_right _ _,?_⟩
  have hpoint (y : Fin n → ℝ) : floor y≤T-m+(E n).indicator (fun y ↦ C+upper y) y := by
    by_cases h : y∈E n
    · rw [indicator_of_mem h]
      have hu0 := pairAverage_nonneg hn hnn y
      dsimp [floor,C]
      exact max_le (by linarith [abs_nonneg (T-m)]) (by
        linarith [min_le_right (trace n y) (upper y),neg_abs_le (T-m)])
    · rw [indicator_of_notMem h,add_zero]
      have h' : trace n y≤T-m := le_of_not_gt h
      exact max_le le_rfl ((min_le_left _ _).trans h')
  have hI : Integrable ((E n).indicator (fun y ↦ C+upper y)) (μ n) :=
    ((integrable_const C).add hu).indicator (hE n)
  calc
    (∫ y,floor y ∂(μ n)) ≤ ∫ y,T-m+(E n).indicator (fun y ↦ C+upper y) y ∂(μ n) :=
      integral_mono hfi ((integrable_const _).add hI) hpoint
    _ = T-m+C*(μ n).real (E n)+(∫ y in E n,upper y ∂(μ n)) := by
      rw [integral_add (integrable_const _) hI,integral_const,show (μ n).real univ=1 by simp [Measure.real],one_smul,
        integral_indicator (hE n),integral_add (integrable_const _) hu.integrableOn,
        setIntegral_const,smul_eq_mul,mul_comm ((μ n).real (E n))]
      ring
    _ < T := by
      have h₁ := hsmall hn (E n) (hE n) (hN.trans_le (min_le_left _ _))
      have h₂ := (lt_div_iff₀ (show 0<4*C by positivity)).mp (hN.trans_le (min_le_right _ _))
      nlinarith

end Asymptotics.WeibullClan
end

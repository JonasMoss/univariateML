module

public import Asymptotics.Families.HuberCoreBalance
public import Asymptotics.Families.HuberCoreShellMean
public import Asymptotics.Families.HuberSharpBound

set_option linter.style.header false

/-! # One upper envelope for all near-Laplace Huber trials

The exact likelihood is a sharp location-scale likelihood plus a
deterministic correction and a translated core fluctuation. The two
random intercepts are tight. The negative drift controls the squared
nuisance errors and the cube of the squared cutoff simultaneously.

## Deviations

The upper envelope applies on a fixed neighborhood of standardized
Laplace truth. No rate restriction is placed on how trials approach it.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open scoped ENNReal
open LeftHuberLaplaceMoments HuberLaplaceWindow LeftHuberLaplaceExperiment HuberFaceScore
attribute [local instance] LeftHuberLaplaceMoments.probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem full_eq (s : IIDSample P law) (n : ℕ) (ω : Ω) {b : ℝ} (hb : 0 < b) (m h : ℝ) :
    full s n ω m b h = sharpGain NonSmooth.Laplace.loss s n ω m b +
      n*(correction h - (∫ x, bump (b*h) (x-m) ∂law)/b) - fluctuation s n ω m (b*h)/b := by
  simp only [full,contrast,bump_div hb,fluctuation,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,← Finset.sum_div]
  ring

private theorem drift_shift {b h : ℝ} (hb : 1 / 2 ≤ b) (hb' : b ≤ 2) (hh : 0 ≤ h)
    (hd : 0 < h → correction h - (∫ x, bump h x ∂law) ≤ -(1 / 80) * h ^ 3) (m : ℝ) :
    correction h - (∫ x, bump (b*h) (x-m) ∂law)/b ≤
      -(1/80)*h^3 + 4*(|m|+|b-1|)*h^2 := by
  rcases hh.eq_or_lt with rfl|hh
  · simp [correction,Z]
  linarith only [hd hh,(abs_le.mp (mean_scale hh hb hb' m)).1]

def energy (m b h : ℝ) := m^2 + (b-1)^2 + h^3

theorem upper (s : IIDSample P law) :
    ∃ δ k : ℝ, 0 < δ ∧ 0 < k ∧ ∀ η : ℝ≥0∞, 0 < η →
      ∃ B : ℝ, 0 ≤ B ∧ ∀ᶠ n : ℕ in atTop,
        P {ω | ∃ m b h : ℝ, |m| ≤ δ ∧ |b-1| ≤ δ ∧ h ∈ Icc 0 δ ∧
          B - k * (n * energy m b h) < full s n ω m b h} < η := by
  obtain ⟨a,c,ha,hc,sharp⟩ := sharp_upper s
  obtain ⟨d,hd,dr⟩ := small_drift
  let k := min (c/4) (1/320)
  have hk : 0 < k := by unfold k; positivity
  let δ := min (min a d) (min (1/4) (k^2/8))
  have hδ : 0 < δ := by unfold δ; positivity
  have ha' : δ ≤ a := (min_le_left _ _).trans (min_le_left _ _)
  have hd' : δ ≤ d := (min_le_left _ _).trans (min_le_right _ _)
  have hs : δ ≤ 1/4 := (min_le_right _ _).trans (min_le_left _ _)
  have hu : δ ≤ k^2/8 := (min_le_right _ _).trans (min_le_right _ _)
  refine ⟨δ,k,hδ,hk,?_⟩
  intro η hη
  obtain ⟨K,hK,h₁⟩ := sharp _ (ENNReal.half_pos hη.ne')
  obtain ⟨M,hM,h₂⟩ := layer_bound s (c := k/64) (by positivity) (ENNReal.half_pos hη.ne')
  refine ⟨K+k*M,by positivity,?_⟩
  filter_upwards [h₁,h₂] with n h₁ h₂
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _))
    ((ENNReal.add_lt_add h₁ h₂).trans_le (ENNReal.add_halves η).le)
  rintro ω ⟨m,b,h,hm,hb,⟨hh,hr⟩,bad⟩
  have hb₁ : 1/2 ≤ b := by linarith only [(abs_le.mp hb).1,hs]
  have hb₂ : b ≤ 2 := by linarith only [(abs_le.mp hb).2,hs]
  have hp : 0 < b := by linarith
  have he := (shell_energy hb₁ hb₂ hh (hr.trans hs) (hm.trans hs)).1
  by_cases hx : K - c*(n*(m^2+(b-1)^2)) ≤ sharpGain NonSmooth.Laplace.loss s n ω m b
  · exact Or.inl ⟨m,b,hm.trans ha',hb.trans ha',hx⟩
  right
  refine ⟨(m,⟨b*h,show 0 ≤ b*h by positivity⟩),he,?_⟩
  by_contra! hbad
  rw [full_eq s n ω hp] at bad
  exact bad.not_ge (balance hk (by linarith [show k ≤ c/4 from min_le_left _ _])
    (min_le_right _ _) hh (hr.trans hu) hb₁ hb₂ (Nat.cast_nonneg n) hM.le
    (le_of_not_ge hx) (drift_shift hb₁ hb₂ hh (fun hh' ↦ dr h hh' (hr.trans hd')) m) hbad.le)

end
end Asymptotics.HuberCore
end

module

public import Asymptotics.Families.HuberTailChoice
public import Asymptotics.Families.HuberTailEscape
public import Asymptotics.Families.HuberTailMixedBound
public import Asymptotics.Families.HuberSharpBound

set_option linter.style.header false

/-! # Localization of all competitive Huber cutoffs at normal truth

Consistency puts every competitive finite cutoff above a fixed threshold.
The quadratic loss in the normal likelihood absorbs the nuisance part
of the tail perturbation. The remaining quarter of the tail energy is
covered by the fixed-nuisance escape estimate.

## Deviations

Standard normal truth. This confines the cutoff shift from below and
allows the exact normal face.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HuberTail
open Face LeftHuberNormalMoments
open HuberFaceScore (sharpGain)
open HuberRegular (cut)

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b : ℕ → ℝ}

def Within (b : ℕ → ℝ) (n : ℕ) (A : ℝ) (q : V) :=
  q 2 = 1 ∨ (q 2 ∈ Ioo (0:ℝ) 1 ∧ 1 ≤ cut (q 2) ∧ A ≤ b n * (cut (q 2) - b n))

private theorem gain_change (s : IIDSample P N) (n : ℕ) (ω : Ω)
    {a : ℝ} (ha : 0 < a) (m σ : ℝ) :
    (∑ j ∈ Finset.range n, gain a ((s.obs j ω - m)/σ)) -
      (∑ j ∈ Finset.range n, gain a (s.obs j ω)) =
      ∑ j ∈ Finset.range n, (bump a ((s.obs j ω - m)/σ) - bump a (s.obs j ω)) := by
  rw [← Finset.sum_sub_distrib]
  simp only [gain_eq ha,sub_sub_sub_cancel_right]

theorem global_rates [IsProbabilityMeasure P] (hb : Base b) (s : IIDSample P N)
    (W : ℝ) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ A : ℝ, ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∀ q, Competes s W n ω q → Within b n A q} < η := by
  obtain ⟨δ,c,hd,hc,hsharp⟩ := sharp_upper s
  obtain ⟨a₀,ha₀,hes⟩ := cutoff_escape_penalty hb s
  obtain ⟨a₁,_,hmix⟩ := mixed_sum s hc
  obtain ⟨r,hr,hnear⟩ := near_chart (lt_min hd (by norm_num : (0:ℝ) < 1/32))
    (show 0 < max a₀ (max a₁ 1) from lt_max_of_lt_left ha₀)
  have h₂ := ENNReal.half_pos hη.ne'
  have h₄ := ENNReal.half_pos h₂.ne'
  obtain ⟨K,_,hK⟩ := hsharp _ h₄
  obtain ⟨A,hA⟩ := hes (W+K) _ h₄
  have hgood := (highProbability_iff.mp ((confine s W hr).and hmix)).eventually (gt_mem_nhds h₂)
  refine ⟨A,?_⟩
  filter_upwards [hgood,hK,hA] with n hn hk ha
  have h := ENNReal.add_lt_add hn (ENNReal.add_lt_add hk ha)
  rw [ENNReal.add_halves,ENNReal.add_halves] at h
  refine lt_of_le_of_lt ((measure_mono ?_).trans ((measure_union_le _ _).trans
    (add_le_add le_rfl (measure_union_le _ _)))) h
  intro ω hw
  by_contra hbad
  obtain ⟨hg,hb'⟩ := not_or.mp hbad
  obtain ⟨hconf,hmixed⟩ := not_not.mp hg
  obtain ⟨hs,he⟩ := not_or.mp hb'
  apply hw
  intro q hq
  obtain ⟨hm,hσ,hcut⟩ := hnear q hq.1 (hconf q hq)
  rcases hcut with hq'|⟨hq',hcut⟩
  · exact Or.inl hq'
  obtain ⟨h₀,h₁⟩ := max_le_iff.mp hcut
  obtain ⟨ha',h1⟩ := max_le_iff.mp h₁
  refine Or.inr ⟨hq',h1,le_of_not_gt ?_⟩
  intro hu
  apply he
  refine ⟨cut (q 2),h₀,hu.le,?_⟩
  obtain ⟨hm₁,hm₂⟩ := le_min_iff.mp hm
  obtain ⟨hσ₁,hσ₂⟩ := le_min_iff.mp hσ
  have hnrm : sharpGain LocScale.Normal.loss s n ω (q 0) (exp (q 1)) <
      K - c * (n * ((q 0)^2 + (exp (q 1)-1)^2)) :=
    lt_of_not_ge fun h ↦ hs ⟨_,_,hm₁,hσ₁,h⟩
  have hm' := hmixed _ ha' _ _ hm₂ hσ₂
  rw [← gain_change s n ω (ha₀.trans_le h₀)] at hm'
  have hw' : -W ≤ score s n ω q - score s n ω truth := by linarith only [hq.2]
  rw [chart_gain s n ω hq' h1] at hw'
  linarith only [hw',hnrm,hm']

end Asymptotics.HuberTail
end

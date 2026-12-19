module

public import Asymptotics.Families.GenBetaSoftLocal
public import Asymptotics.Families.GenBetaSoftBox

set_option linter.style.header false

/-! # A compact search suffices at shifted exponential truth

Any finite competitor matching or beating all sharp fits has a large
power, rate near truth and width above one. The first two parameters
are then in the search box. Its upper shape either loses to the explicit
trial or is within a factor two of it.

## Deviations

The comparison holds with probability tending to one for positive
shift and rate. The gamma branch is treated separately.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaSoft

open Face
open LeftGammaRace (profiled)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {r c : ℝ}

theorem search_cover (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1,
      let x := fun j : Fin i.1 ↦ s.obs j i.2
      ∀ a p q : ℝ, 0 < a → 0 < p → 0 < q →
        (∀ A > 0, profiled hn r x (A, 0) ≤ sample (fun j ↦ c + x j) a p q) →
        ∃ v ∈ box i.1 r, sample (fun j ↦ c + x j) a p q ≤ boxLog c x v := by
  obtain ⟨A, hA⟩ := eventually_atTop.mp ((width_condition hr hc).and
    ((shape_recovery hc (half_pos hr) (show 0 < (1 : ℝ) / 2 by norm_num)).and
      (eventually_ge_atTop (1 : ℝ))))
  filter_upwards [preliminary hr hc s A (r / 100) (by positivity), positive_data s]
    with i hi hx hn
  intro x a p q ha hp hq hz
  obtain ⟨hlarge, hrate⟩ := hi a p q ha hp hq
    ((sharp_truth hn hr hx).trans (hz r hr))
  obtain ⟨hw, hs, h₁⟩ := hA a hlarge
  obtain ⟨hlo, hhi⟩ := abs_lt.mp hrate
  have hl : r / 2 ≤ p * a := by linarith
  have hu : p * a ≤ 101 * r / 100 := by linarith
  have hcomp : Competitive hn r c x a p q :=
    ⟨hx, hp, hq, hl, hu, hz _ (mul_pos hp ha)⟩
  have hw' : a < i.1 * r := by
    simpa only [one_mul] using (lt_div_iff₀ ha).mp (hw.2.2 hn hcomp).1
  have hab : a ∈ Icc 1 (1 + i.1 * r) := ⟨h₁, by linarith⟩
  have hp' : p ≤ 1 := by
    have := (div_le_iff₀ ha).mp hw.2.1
    apply le_of_mul_le_mul_right _ ha
    linarith
  have hpb : p ∈ Icc (1 / (2 * (i.1 : ℝ))) 1 := by
    refine ⟨(div_le_iff₀ (by positivity)).mpr ?_, hp'⟩
    apply le_of_mul_le_mul_right _ hr
    linarith [mul_lt_mul_of_pos_left hw' hp]
  let y := fun j ↦ c + x j
  let t := trial y a p
  have ht : 0 < t := trial_pos hn y a hp
  rcases le_total (sample y a p q) (sample y a p t) with htrial | htrial
  · refine ⟨(a, p, 1), ⟨hab, hpb, by norm_num⟩, ?_⟩
    change sample y a p q ≤ sample y a p (1 * t)
    rwa [one_mul]
  have hshape : |q / t - 1| < 1 / 2 :=
    hs hn y (fun j ↦ le_add_of_nonneg_right (hx j)) p ⟨hp, hp'⟩ hl q hq htrial
  have hratio : q / t ∈ Icc (1 / 2 : ℝ) 2 := by
    obtain ⟨hu', hv'⟩ := abs_lt.mp hshape
    constructor <;> linarith
  refine ⟨(a, p, q / t), ⟨hab, hpb, hratio⟩, ?_⟩
  change sample y a p q ≤ sample y a p (q / t * t)
  rw [div_mul_cancel₀ _ ht.ne']

theorem compact_search (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1,
      let x := fun j : Fin i.1 ↦ s.obs j i.2
      ∀ z : ℝ, (∀ A > 0, profiled hn r x (A, 0) ≤ z) →
        (∀ v ∈ box i.1 r, boxLog c x v ≤ z) → Beats hn r c x z := by
  filter_upwards [search_cover hr hc s] with i hi hn
  intro x z hz hbox
  refine ⟨hz, fun a p q ha hp hq ↦ ?_⟩
  by_contra! hbetter
  obtain ⟨v, hv, h⟩ := hi hn a p q ha hp hq fun A hA ↦ (hz A hA).trans hbetter.le
  exact not_le_of_gt hbetter (h.trans (hbox v hv))

theorem compact_search_strict (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1,
      let x := fun j : Fin i.1 ↦ s.obs j i.2
      ∀ z : ℝ, (∀ A > 0, profiled hn r x (A, 0) ≤ z) →
        (∀ v ∈ box i.1 r, boxLog c x v < z) →
        ∀ a p q : ℝ, 0 < a → 0 < p → 0 < q → sample (fun j ↦ c + x j) a p q < z := by
  filter_upwards [search_cover hr hc s] with i hi hn
  intro x z hz hbox a p q ha hp hq
  by_contra! hbetter
  obtain ⟨v, hv, h⟩ := hi hn a p q ha hp hq fun A hA ↦ (hz A hA).trans hbetter
  exact not_le_of_gt (hbox v hv) (hbetter.trans h)

end Asymptotics.GenBetaSoft
end

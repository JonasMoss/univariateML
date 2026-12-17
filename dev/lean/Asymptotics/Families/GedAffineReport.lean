module

public import Asymptotics.Families.GedAffine
public import Asymptotics.Families.GedTransferReport
public import Asymptotics.Families.GedPhysicalAttainment
import Asymptotics.Threshold.Contact
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # GED likelihood gains and coefficients on a general interval

Normalizing both the data and the fitted parameters preserves each gain
and divides both moment errors by the interval length. A selector can
be chosen without knowing the true interval. It needs the mean only
when the fit holds that mean fixed.

## Deviations

The closed maximizer is guaranteed on nonconstant samples. The physical
interpretation of the gain over the shortest cover requires a positive
cover length.
-/

@[expose] public section
open Set Real MeasureTheory ProbabilityTheory Filter Topology
namespace Asymptotics.GedAffine
open GedPhysical Threshold Twopiece3SgedUniformChart

variable {n : ℕ} {L B r : ℝ} {held : Bool} {x : Fin n → ℝ} {q : Param}

theorem length_eq (held : Bool) (hB : 0 < B) (hn : 0 < n) (x : Fin n → ℝ) :
    BhattCover.length held (1 / 2) (standard L B ∘ x) =
      BhattCover.length held (L + B / 2) x / B := by
  obtain ⟨c,hc,h⟩ := BhattCover.length_attained held (L + B / 2) x
  obtain ⟨m,hm,h'⟩ := BhattCover.length_attained held (1 / 2) (standard L B ∘ x)
  have h₀ : held = true → standard L B c = 1 / 2 := by
    intro hh
    rw [hc hh,standard,div_eq_iff hB.ne']
    ring
  have h₁ : held = true → L + B * m = L + B / 2 := by
    intro hh
    rw [hm hh]
    ring
  apply le_antisymm
  · exact (BhattCover.length_le held _ hn _ h₀ (fun i =>
      (cover (L := L) hB _ _ _).mpr (h i))).trans_eq (by ring)
  · rw [div_le_iff₀ hB]
    let d := BhattCover.length held (1 / 2) (standard L B ∘ x)
    have hc' (i : Fin n) : |x i - (L + B * m)| ≤ d * B / 2 := by
      rw [← cover (L := L) hB, mul_div_cancel_right₀ _ hB.ne',
        show standard L B (L + B * m) = m by
          simp [standard, mul_div_cancel_left₀ _ hB.ne']]
      exact h' i
    exact (BhattCover.length_le held _ hn _ h₁ hc').trans_eq (by unfold d; ring)

noncomputable def report (L B r : ℝ) (held : Bool) (x : Fin n → ℝ) (q : Param) :=
  GedTransfer.report r held n (standard L B ∘ x) (unit L B q)

theorem report_eq (hB : 0 < B) (hr : r ∈ Ioo (0 : ℝ) 1) (hn : 0 < n)
    (hq : admissible held (L + B / 2) x q)
    (hl : 0 < BhattCover.length held (L + B / 2) x) :
    report L B r held x q =
      let sd := breadth q * sqrt (varianceExt q.2 r)
      let v := score r x q
      ((n * (q.1.1 - (L + B / 2)) / B, n * (sd - B / sqrt 12) / B, n * q.2),
       (v + n * log (BhattCover.length held (L + B / 2) x), v + n * log B),
       if q.2 = 0 then (1 : ℝ) else 0) := by
  unfold report GedTransfer.report
  rw [score_eq hB hr hq, length_eq held hB hn, log_div hl.ne' hB.ne']
  simp only [breadth, unit, standard, Prod.mk.injEq, and_true]
  constructor
  · constructor
    · field_simp; ring
    · field_simp
  · constructor
    · ring
    · by_cases h : q.2 = 0 <;> simp [h]

/-- The free-mean rule takes no truth-dependent input. -/
theorem selector (held : Bool) (m : ℝ) (hr : r ∈ Ioo (0 : ℝ) 1) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧
      ∀ x, (∃ i j, x i ≠ x j) → ∀ a, (held = true → a = m) → globalFit r held a x (f x) := by
  obtain ⟨g,hg,hw⟩ := GedPhysical.selector held hr n
  let L := (if held then m else 0) - 1 / 2
  refine ⟨fun x => restore L 1 (g (standard L 1 ∘ x)),?_,?_⟩
  · have h : Measurable (fun x : Fin n → ℝ => standard L 1 ∘ x) := by
      unfold standard; fun_prop
    exact (show Measurable (restore L 1) by unfold restore; fun_prop).comp (hg.comp h)
  rintro x ⟨i,j,hi⟩ a ha
  have hh : standard L 1 (x i) ≠ standard L 1 (x j) := by simpa [standard] using hi
  have H := hw (standard L 1 ∘ x) ⟨i,j,hh⟩
  have he : globalFit r held (L + 1 / 2) x (restore L 1 (g (standard L 1 ∘ x))) := by
    rw [← win_iff one_pos hr, unit_restore L one_pos]
    exact H
  cases held
  · simpa [globalFit,admissible] using he
  · rw [ha rfl]
    simpa [L] using he

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def data (s : IIDSample P (uniformLaw L (L + B))) (n : ℕ) (ω : Ω) :
    Fin n → ℝ := fun i => s.obs i ω

theorem exists_ae (s : IIDSample P (uniformLaw L (L + B))) (held : Bool)
    (hr : r ∈ Ioo (0 : ℝ) 1) :
    ∃ e : EstimatorSequence Ω Param, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      globalFit r held (L + B / 2) (data s n ω) (e.estimate n ω) := by
  let _ : NullSingletonClass (uniformLaw L (L + B)) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton _),
      measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  choose f hf hm using selector held (L + B / 2) hr
  have hd (n : ℕ) : AEMeasurable (data s n) P :=
    AEMeasurable.of_eval fun i : Fin n => (s.law i.val).aemeasurable
  refine ⟨⟨fun n => f n ∘ (hd n).mk _,fun n => (hf n).comp (hd n).measurable_mk⟩,?_⟩
  intro n hn
  filter_upwards [ae_injective_obs s,(hd n).ae_eq_mk] with ω hw he
  change globalFit _ _ _ _ (f n ((hd n).mk _ ω))
  rw [← he]
  apply hm n _ _ _ (fun _ => rfl)
  exact ⟨⟨0,by omega⟩,⟨1,by omega⟩,fun h => (by decide : (0:ℕ) ≠ 1) (hw h)⟩

end Asymptotics.GedAffine

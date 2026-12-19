module

public import Asymptotics.Basic.UniformMark
public import Asymptotics.Families.GenBetaRidgeMarkedSet
public import Asymptotics.Families.GenBetaRidgeMarkMeasure

set_option linter.style.header false

/-! # Extending the joint mark law to all spatial cuts

The two signs give disjoint marks. At a cut close to one, each sign
accounts for nearly half the limiting mass. This controls the upper
tail without assuming any support restriction on the fitted power.

## Deviations

The sign events exclude a fitted shape equal to one. They need not
exhaust the sample space at finite sample sizes.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def chosen (a q : ℕ → Ω → ℝ) (r : ℝ) (e : Bool) (n : ℕ) :=
  {w | marked r e n (a n w) (q n w)}

private theorem chosen_sum (s : IIDSample P (expMeasure 1)) {a q : ℕ → Ω → ℝ}
    (ha : ∀ n, AEMeasurable (a n) P) (hq : ∀ n, AEMeasurable (q n) P)
    (x z r t : ℝ) (e : Bool) (n : ℕ) :
    P.real (total s x z n ∩ chosen a q r e n) +
      P.real (total s x z n ∩ chosen a q t (!e) n) ≤ P.real (total s x z n) := by
  have hd : Disjoint (total s x z n ∩ chosen a q r e n)
      (total s x z n ∩ chosen a q t (!e) n) := by
    apply Set.disjoint_left.mpr
    intro w hw hw'
    have h := hw.2.2
    have h' := hw'.2.2
    cases e <;> simp only [signs, Bool.not_false, Bool.not_true, Bool.false_eq_true,
      ↓reduceIte] at h h' <;> linarith
  have hn : NullMeasurableSet (total s x z n ∩ chosen a q t (!e) n) P :=
    (total_null s x z n).inter (marked_null ha hq t (!e) n)
  rw [← measureReal_union₀ hn hd.aedisjoint]
  exact measureReal_mono (union_subset inter_subset_left inter_subset_left)

theorem extend_mark (s : IIDSample P (expMeasure 1)) {a q : ℕ → Ω → ℝ}
    (ha : ∀ n, AEMeasurable (a n) P) (hq : ∀ n, AEMeasurable (q n) P)
    (x z : ℝ) {d : ℝ} (ht : Tendsto (fun n ↦ P.real (total s x z n)) atTop (𝓝 d))
    (hi : ∀ r ∈ Ioo (0 : ℝ) 1, ∀ e : Bool,
      Tendsto (fun n ↦ P.real (total s x z n ∩ chosen a q r e n)) atTop (𝓝 (r / 2 * d)))
    (r : ℝ) (e : Bool) :
    Tendsto (fun n ↦ P.real (total s x z n ∩ chosen a q r e n)) atTop
      (𝓝 (max 0 (min 1 r) / 2 * d)) := by
  refine uniform_mark (f := fun t n ↦ P.real (total s x z n ∩ chosen a q t e n))
    (fun t hs ↦ hi t hs e) (fun _ _ ↦ measureReal_nonneg) ?_ ?_ r
  · intro n v t h
    exact measureReal_mono fun _ hw ↦ ⟨hw.1, hw.2.1.trans h, hw.2.2⟩
  intro b hb
  have hc : Continuous (fun t : ℝ ↦ d - t / 2 * d) := by fun_prop
  have h' : d - 1 / 2 * d < b := by linarith only [hb]
  have hs : ∀ᶠ t in 𝓝[<] (1 : ℝ), t ∈ Ioo (0 : ℝ) 1 := Ioo_mem_nhdsLT zero_lt_one
  obtain ⟨t, ht', htb⟩ := (hs.and
    (hc.continuousWithinAt.tendsto.eventually (gt_mem_nhds h'))).exists
  filter_upwards [(ht.sub (hi t ht' (!e))).eventually (gt_mem_nhds htb)] with n hn
  intro v
  exact (le_sub_iff_add_le.mpr (chosen_sum s ha hq x z v t e n)).trans hn.le

end Asymptotics.GenBetaRidge
end

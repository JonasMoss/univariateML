module

public import Asymptotics.Families.GenBetaRidgeContest
public import Asymptotics.Face.BoundProbability
import all Asymptotics.Families.GenBetaRidgeSandwich
import Asymptotics.Families.GenBetaRidgeScanMoment

set_option linter.style.header false

/-! # Lower bounds for marked probability increments

Outside an exceptional event of vanishing probability, outcomes in
the comparison event but outside the exclusion event must carry
the specified mark. They contribute to the marked increment.

## Deviations

Only the mark and the smaller event need to be null measurable. All
other event probabilities may be outer probabilities.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem total_null (s : IIDSample P (expMeasure 1)) (x z : ℝ) (n : ℕ) :
    NullMeasurableSet (total s x z n) P := by
  rw [total, ofPred_and, ofPred_forall]
  apply NullMeasurableSet.inter
  · exact NullMeasurableSet.iInter fun j ↦ nullMeasurableSet_le
      ((scan_memLp_four s n (a := retainedPower n j.2.1 j.2.2) (exp_pos _)).aemeasurable.const_mul
        (signs j.1)) aemeasurable_const
  · have h : AEMeasurable (fun w ↦ rateSum (fun k : Fin n ↦ s.obs k w)) P :=
      Finset.aemeasurable_fun_sum _ fun k _ ↦ aemeasurable_const.sub (s.law k).aemeasurable
    exact nullMeasurableSet_le (h.div_const (sqrt n)) aemeasurable_const

theorem event_increment {U V R W M : ℕ → Set Ω}
    (hU : ∀ n, NullMeasurableSet (U n) P) (hM : ∀ n, NullMeasurableSet (M n) P)
    (hUV : ∀ᶠ n in atTop, U n ⊆ V n) (hUW : ∀ᶠ n in atTop, U n ⊆ W n)
    (hRV : ∀ᶠ n in atTop, R n ⊆ V n)
    (hforce : ∀ᶠ i in highProbability P, i.2 ∈ R i.1 → i.2 ∉ W i.1 → i.2 ∈ M i.1)
    {r w : ℝ} (hr : Tendsto (fun n ↦ P.real (R n)) atTop (𝓝 r))
    (hw : Tendsto (fun n ↦ P.real (W n)) atTop (𝓝 w))
    {b : ℝ} (hb : b < r - w) :
    ∀ᶠ n in atTop, b ≤ P.real (V n ∩ M n) - P.real (U n ∩ M n) := by
  let D n := (R n ∩ M n) \ W n
  have h : ∀ᶠ i in highProbability P, i.2 ∈ R i.1 → i.2 ∈ W i.1 ∪ D i.1 := by
    filter_upwards [hforce] with i hi
    intro hiR
    exact or_iff_not_imp_left.mpr fun hiW ↦ ⟨⟨hiR, hi hiR hiW⟩, hiW⟩
  obtain ⟨err, he, hbound⟩ := hp_bound (U := R) (V := fun n ↦ W n ∪ D n) h
  have ht := (hr.sub hw).sub he
  rw [sub_zero] at ht
  filter_upwards [hUV, hUW, hRV, ht.eventually (lt_mem_nhds hb)] with n huv huw hrv hn
  have hle : P.real (D n) ≤ P.real ((V n ∩ M n) \ (U n ∩ M n)) :=
    measureReal_mono fun _ hx ↦ ⟨⟨hrv hx.1.1, hx.1.2⟩, fun hy ↦ hx.2 (huw hy.1)⟩
  have heq := measureReal_inter_add_sdiff₀ (s := V n ∩ M n) ((hU n).inter (hM n))
  have hsub : U n ∩ M n ⊆ V n ∩ M n := fun _ hx ↦ ⟨huv hx.1, hx.2⟩
  rw [inter_eq_self_of_subset_right hsub] at heq
  have htotal := (hbound n).trans (add_le_add_left (measureReal_union_le _ _) _)
  linarith only [hle, heq, htotal, hn]

end Asymptotics.GenBetaRidge
end

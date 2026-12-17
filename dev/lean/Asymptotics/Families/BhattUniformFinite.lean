module
public import Asymptotics.Families.BhattUniformLaw
public import Asymptotics.Families.BhattInterior
public import Asymptotics.Families.BhattPreference

set_option linter.style.header false

/-! # Ordinary maximizers and hard ties at a uniform truth

Two measurable rules give opposite priorities in a tie. They have the
same limiting hard probability. This controls existence of a hard
maximizer, existence of an ordinary maximizer, and their overlap.

## Deviations

An ordinary fit has strictly positive half-width and noise scale.
The tie result concerns simultaneous hard and ordinary maxima, without
a claim of uniqueness among ordinary maximizers.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.BhattUniformFinite
open BhattRace BhattCoupling BhattPreference BhattInterior
open BhattClosed (win)
open BhattSelector (winner)
open Threshold (uniformLaw)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {m a : ℝ}

def hardMLE (held : Bool) (m : ℝ) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∃ q, win held m x q ∧ q.2.2 = 0

omit [IsProbabilityMeasure P] in
private theorem global {held : Bool} {s : IIDSample P (uniformLaw (m - a) (m + a))}
    {e : EstimatorSequence Ω Bhatt.Param}
    (he : ∀ n, 2 ≤ n → ∀ᵐ ω ∂P, win held m (data s n ω) (e.estimate n ω)) :
    Tendsto (fun n ↦ P {ω | ¬ win held m (data s n ω) (e.estimate n ω)}) atTop (𝓝 0) := by
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

theorem hard (ha : 0 < a) (held : Bool)
    (s : IIDSample P (uniformLaw (m - a) (m + a))) :
    Tendsto (fun n ↦ P {ω | hardMLE held m (data s n ω)}) atTop
      (𝓝 (law {w | winner held w = 0})) := by
  obtain ⟨e,he⟩ := exists_prefer true held s
  have hf := global (s := s) (held := held) (e := e) fun n hn ↦
    (he n hn).mono fun _ h ↦ h.1
  apply (BhattUniformLaw.selection ha held s e hf).congr'
  filter_upwards [eventually_ge_atTop 2] with n hn
  apply measure_congr
  filter_upwards [he n hn] with ω h using h.2.symm

theorem finite (ha : 0 < a) (held : Bool)
    (s : IIDSample P (uniformLaw (m - a) (m + a))) :
    Tendsto (fun n ↦ P {ω | finiteMLE held m (data s n ω)}) atTop
      (𝓝 (1 - law {w | winner held w = 0})) := by
  obtain ⟨e,he⟩ := exists_prefer false held s
  have hf := global (s := s) (held := held) (e := e) fun n hn ↦
    (he n hn).mono fun _ h ↦ h.1
  let A (n : ℕ) := {ω | (e.estimate n ω).2.2 = 0}
  have hm (n : ℕ) : MeasurableSet (A n) :=
    measurableSet_eq_fun (e.measurable_estimate n).snd.snd measurable_const
  have hu : Tendsto (fun n ↦ P (A n)ᶜ) atTop (𝓝 (1 - law {w | winner held w = 0})) := by
    simp_rw [prob_compl_eq_one_sub (hm _)]
    exact ENNReal.Tendsto.sub tendsto_const_nhds (BhattUniformLaw.selection ha held s e hf)
      (Or.inl (by simp))
  have hl := ENNReal.Tendsto.sub hu (BhattEntry.entry ha held s e hf) (Or.inr (by simp))
  rw [tsub_zero] at hl
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hu ?_ ?_
  · filter_upwards [eventually_ge_atTop 2] with n hn
    apply tsub_le_iff_right.mpr
    refine (measure_mono_ae ?_).trans (measure_union_le _ _)
    filter_upwards [he n hn] with ω h hw
    apply or_iff_not_imp_right.mpr
    intro hi
    have hwid := (not_not.mp hi).2
    apply (finite_iff held m _).mpr
    apply h.2.mpr
    exact ⟨lt_trans (mul_pos ha (by norm_num)) hwid, lt_of_le_of_ne h.1.1.1.2.1 (Ne.symm hw)⟩
  · filter_upwards [eventually_ge_atTop 2] with n hn
    apply measure_mono_ae
    filter_upwards [he n hn] with ω h hw
    have hp : 0 < (e.estimate n ω).1 ∧ 0 < (e.estimate n ω).2.2 :=
      h.2.mp ((finite_iff held m _).mp hw)
    exact hp.2.ne'

theorem ties (ha : 0 < a) (held : Bool)
    (s : IIDSample P (uniformLaw (m - a) (m + a))) :
    Tendsto (fun n ↦ P {ω | hardMLE held m (data s n ω) ∧ finiteMLE held m (data s n ω)})
      atTop (𝓝 0) := by
  obtain ⟨e,he⟩ := exists_prefer false held s
  have hf := global (s := s) (held := held) (e := e) fun n hn ↦
    (he n hn).mono fun _ h ↦ h.1
  let A (n : ℕ) := {ω | (e.estimate n ω).2.2 = 0}
  let H (n : ℕ) := {ω | hardMLE held m (data s n ω)}
  have hm (n : ℕ) : MeasurableSet (A n) :=
    measurableSet_eq_fun (e.measurable_estimate n).snd.snd measurable_const
  have ht := ENNReal.Tendsto.sub (hard ha held s) (BhattUniformLaw.selection ha held s e hf)
    (Or.inl (measure_ne_top _ _))
  rw [tsub_self] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_ge_atTop 2] with n hn
  have heq : H n ∩ A n =ᵐ[P] A n := by
    filter_upwards [he n hn] with ω h
    exact ⟨fun h ↦ h.2, fun hw ↦ ⟨⟨_,h.1,hw⟩,hw⟩⟩
  have hnm : NullMeasurableSet (H n ∩ A n) P := (hm n).nullMeasurableSet.congr heq.symm
  have hd := measure_sdiff (inter_subset_left (s := H n) (t := A n)) hnm (measure_ne_top _ _)
  rw [measure_congr heq] at hd
  refine le_trans (measure_mono_ae ?_) hd.le
  filter_upwards [he n hn] with ω h hw
  have hp : 0 < (e.estimate n ω).1 ∧ 0 < (e.estimate n ω).2.2 :=
    h.2.mp ((finite_iff held m _).mp hw.2)
  exact ⟨hw.1,fun h ↦ hp.2.ne' h.2⟩

end Asymptotics.BhattUniformFinite

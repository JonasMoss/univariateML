module

public import Asymptotics.Families.GedPhysicalClosure
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # Preferred global GED selections

First optimize over the preferred branch. Accept this candidate exactly
when it passes the measurable test of global optimality. This handles
ties between the hard uniform and a finite shape without any assertion
about uniqueness within the latter branch.

## Deviations

The mean is either free or held at one half. The skew ratio is fixed.
The almost sure conclusion starts at sample size two.
-/

@[expose] public section

open Set MeasureTheory
namespace Asymptotics.GedPhysical
open Threshold (uniformLaw)

variable {r : ℝ}

def preferred (hard : Bool) (q : Param) : Prop :=
  if hard then q.2 = 0 else 0 < q.2

theorem preferred_candidate (hard held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧ ∀ x, preferred hard (f x) ∧
      ((∃ q, win r held x q ∧ preferred hard q) ↔ win r held x (f x)) := by
  let S := {q ∈ domain held | preferred hard q}
  have hP : IsLocallyClosed {q | preferred hard q} := by
    cases hard
    · exact (isOpen_lt continuous_const continuous_snd).isLocallyClosed
    · exact (isClosed_eq continuous_snd continuous_const).isLocallyClosed
  have hS : IsLocallyClosed S := (domain_lc held).inter hP
  have hne : S.Nonempty := by
    cases hard
    · exact ⟨((1/2,1),1),by norm_num [S,preferred,domain]⟩
    · exact ⟨((1/2,1),0),by norm_num [S,preferred,domain]⟩
  let := hS.locallyCompactSpace
  have hσ : IsSigmaCompact S := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  obtain ⟨f,hf,hm⟩ := exists_measurable_argmax_when_attained (F := value (n := n) r held)
    hσ hne (fun _ hs _ _ ↦ (usc held hr n).mono (fun _ hz ↦ ⟨hz.1,(hs hz.2).1⟩))
  refine ⟨f,hf,fun x ↦ ⟨(hm x).1.2,?_,fun h ↦ ⟨_,h,(hm x).1.2⟩⟩⟩
  rintro ⟨q,hq,hp⟩
  obtain ⟨he,hw⟩ := win_iff.mp hq
  have hs : q ∈ S := ⟨he.1,hp⟩
  have h := (hm x).2 ⟨q,hs,isMaxOn_iff.mpr fun _ hz ↦ hw hz.1⟩
  have hh := (isMaxOn_iff.mp h) q hs
  refine win_iff.mpr ⟨?_,isMaxOn_iff.mpr fun _ hz ↦ (hw hz).trans hh⟩
  by_contra hn
  rw [value_eq r he] at hh
  simp [value,hn] at hh

theorem preferred_measurable (hard held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (n : ℕ) :
    MeasurableSet {x : Fin n → ℝ | ∃ q, win r held x q ∧ preferred hard q} := by
  obtain ⟨f,hf,hw⟩ := preferred_candidate hard held hr n
  simp_rw [(hw _).2]
  exact (win_measurable held hr n).preimage (measurable_id.prodMk hf)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exists_prefer (hard held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    (s : IIDSample P (uniformLaw 0 1)) :
    ∃ e : EstimatorSequence Ω Param, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      win r held (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω) ∧
        ((∃ q, win r held (fun i : Fin n ↦ s.obs i.val ω) q ∧ preferred hard q) ↔
          preferred hard (e.estimate n ω)) := by
  classical
  let _ : NullSingletonClass (uniformLaw 0 1) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton x),
      measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  obtain ⟨e,he⟩ := exists_global_ae_of_diffuse s held hr
  choose f hf hw using preferred_candidate hard held hr
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  let x (n : ℕ) (ω : Ω) (i : Fin n) := obs i.val ω
  have hx (n) : Measurable (x n) :=
    Measurable.of_eval fun i : Fin n ↦ (s.law i.val).aemeasurable.measurable_mk
  let W (n : ℕ) := {ω | win r held (x n ω) (f n (x n ω))}
  have hW (n) : MeasurableSet (W n) :=
    (win_measurable held hr n).preimage ((hx n).prodMk ((hf n).comp (hx n)))
  refine ⟨⟨fun n ↦ (W n).piecewise (f n ∘ x n) (e.estimate n),
    fun n ↦ Measurable.piecewise (hW n) ((hf n).comp (hx n)) (e.measurable_estimate n)⟩,
    fun n hn ↦ ?_⟩
  have heq : ∀ᵐ ω ∂P, (fun i : Fin n ↦ s.obs i.val ω) = x n ω :=
    (ae_all_iff.mpr (fun i : Fin n ↦ (s.law i.val).aemeasurable.ae_eq_mk)).mono
      (fun _ h ↦ funext h)
  filter_upwards [he n hn,heq] with ω hω h
  rw [h] at hω ⊢
  by_cases hwin : ω ∈ W n
  · simp only [piecewise_eq_of_mem _ _ _ hwin, Function.comp_apply]
    exact ⟨hwin,iff_of_true ((hw n _).2.mpr hwin) (hw n _).1⟩
  · simp only [piecewise_eq_of_notMem _ _ _ hwin]
    exact ⟨hω,fun h' ↦ (hwin ((hw n _).2.mp h')).elim,fun h' ↦ ⟨_,hω,h'⟩⟩

end Asymptotics.GedPhysical

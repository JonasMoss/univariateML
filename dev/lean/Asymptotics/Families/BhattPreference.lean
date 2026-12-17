module

public import Asymptotics.Families.BhattRule

set_option linter.style.header false

/-! # Detecting attainment on a preferred Bhattacharjee subdomain

Select a candidate on the requested part of the parameter space and
test its global optimality. The test succeeds exactly when some global
maximizer belongs to that part, including in ties.

## Deviations

The hard convention prefers an inclusive uniform interval. The finite
convention requires both half-width and Gaussian scale strictly positive,
excluding the normal seam.
-/

@[expose] public section

open Set MeasureTheory
namespace Asymptotics.BhattPreference
open Bhatt (Param)
open BhattClosed
open Threshold (uniformLaw)

def preferred (hard : Bool) (q : Param) : Prop :=
  if hard then q.2.2 = 0 else 0 < q.1 ∧ 0 < q.2.2

/-- A measurable witness for global attainment on any nonempty locally
closed subset of the chart. -/
theorem candidate {held : Bool} {m : ℝ} {S : Set Param}
    (hS : IsLocallyClosed S) (hne : S.Nonempty) (hsub : S ⊆ chart held m) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧ ∀ x,
      f x ∈ S ∧ ((∃ q, win held m x q ∧ q ∈ S) ↔ win held m x (f x)) := by
  let := hS.locallyCompactSpace
  have hσ : IsSigmaCompact S := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  obtain ⟨f,hf,hm⟩ := exists_measurable_product_argmax_when_attained hσ hne
    (fun _ hp ↦ density_nonneg (hsub hp).1)
    (density_usc.mono (fun _ h ↦ ⟨h.1,(hsub h.2).1⟩)) n
  refine ⟨f,hf,fun x ↦ ⟨(hm x).1,?_,fun hw ↦ ⟨_,hw,(hm x).1⟩⟩⟩
  rintro ⟨q,hw,hq⟩
  have h := (hm x).2 ⟨q,hq,isMaxOn_iff.mpr fun p hp ↦ hw.2 p (hsub hp)⟩
  exact ⟨hsub (hm x).1,fun p hp ↦ (hw.2 p hp).trans (h hq)⟩

theorem preferred_candidate (hard held : Bool) (m : ℝ) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧ ∀ x, preferred hard (f x) ∧
      ((∃ q, win held m x q ∧ preferred hard q) ↔ win held m x (f x)) := by
  let S := {q ∈ chart held m | preferred hard q}
  have hP : IsLocallyClosed {q | preferred hard q} := by
    cases hard
    · exact ((isOpen_lt continuous_const continuous_fst).inter
        (isOpen_lt continuous_const continuous_snd.snd)).isLocallyClosed
    · exact (isClosed_eq continuous_snd.snd continuous_const).isLocallyClosed
  have hS : IsLocallyClosed S := (chart_locallyClosed held m).inter hP
  have hne : S.Nonempty := by
    cases hard
    · exact ⟨(1,m,1),by norm_num [S,preferred,chart,D]⟩
    · exact ⟨(1,m,0),by norm_num [S,preferred,chart,D]⟩
  obtain ⟨f,hf,hw⟩ := candidate hS hne (show S ⊆ chart held m from fun _ h ↦ h.1) n
  refine ⟨f,hf,fun x ↦ ⟨(hw x).1.2,?_,fun h ↦ ⟨_,h,(hw x).1.2⟩⟩⟩
  rintro ⟨q,hq,hp⟩
  exact (hw x).2.mp ⟨q,hq,hq.1,hp⟩

theorem preferred_measurable (hard held : Bool) (m : ℝ) (n : ℕ) :
    MeasurableSet {x : Fin n → ℝ | ∃ q, win held m x q ∧ preferred hard q} := by
  obtain ⟨f,hf,hw⟩ := preferred_candidate hard held m n
  simp_rw [(hw _).2]
  exact (win_measurable held m n).preimage (measurable_id.prodMk hf)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {m a : ℝ}

theorem exists_prefer (hard held : Bool) (s : IIDSample P (uniformLaw (m - a) (m + a))) :
    ∃ e : EstimatorSequence Ω Param, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      win held m (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω) ∧
        ((∃ q, win held m (fun i : Fin n ↦ s.obs i.val ω) q ∧ preferred hard q) ↔
          preferred hard (e.estimate n ω)) := by
  classical
  obtain ⟨e,he⟩ := exists_global_ae held s
  choose f hf hw using preferred_candidate hard held m
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  let x (n : ℕ) (ω : Ω) (i : Fin n) := obs i.val ω
  have hx (n) : Measurable (x n) :=
    Measurable.of_eval fun i : Fin n ↦ (s.law i.val).aemeasurable.measurable_mk
  let W (n : ℕ) := {ω | win held m (x n ω) (f n (x n ω))}
  have hW (n) : MeasurableSet (W n) :=
    (win_measurable held m n).preimage ((hx n).prodMk ((hf n).comp (hx n)))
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

#print axioms preferred_measurable
#print axioms exists_prefer

end Asymptotics.BhattPreference
end

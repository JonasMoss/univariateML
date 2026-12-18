module

public import Asymptotics.Families.GB2EdgeSelected
public import Asymptotics.Basic.SelectionPriority

set_option linter.style.header false

/-! # Model membership of every global one-sided GB2 chart winner

The two zero indicators eventually agree simultaneously for all chart
maximizers on almost every spacing path. Projecting the locally closed
graphs of the four branches gives measurable existence events on the
observations. Their probabilities thus have the same limits as those
of any measurable choice.

## Deviations

Agreement concerns the two indicator bits. It does not imply uniqueness
of finite sample parameters. The four faces are the profiled hard law,
the two open axes and the interior, in standardized orientation.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

def codeReport (a : Code) := report a.rate (fun _ ↦ 0) a.trial

def face (a : Code) := axisFlags (codeReport a)

private theorem face_record {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (a : Code) :
    axisFlags (record hn y a).2.1 = face a := by
  simp only [record,face,codeReport]
  cases a.trial <;> rfl

private theorem codeReport_continuous : Continuous codeReport := by
  rw [continuous_prod_of_discrete_left]
  intro j
  unfold codeReport Code.trial Code.rate
  by_cases h : j = 0
  · simp only [ite_eq_left h,report]
    exact continuous_const
  · simp only [ite_eq_right h,report,soft]
    fun_prop (disch := exact fun _ ↦ exp_ne_zero _)

private theorem bit_set {X : Type*} [TopologicalSpace X] {f : X → ℝ}
    (hf : Continuous f) (t : ℝ) :
    IsLocallyClosed {x | (if f x = 0 then (1:ℝ) else 0) = t} := by
  by_cases h : t = 1
  · simpa [h] using (isClosed_eq hf (continuous_const (y := (0:ℝ)))).isLocallyClosed
  by_cases h0 : t = 0
  · simpa [h0] using! (isClosed_eq hf (continuous_const (y := (0:ℝ)))).isOpen_compl.isLocallyClosed
  have he : {x | (if f x = 0 then (1:ℝ) else 0) = t} = ∅ := by
    ext x
    simp only [mem_ofPred_eq,notMem_empty,iff_false]
    split <;> exact Ne.symm (by assumption)
  rw [he]
  exact isClosed_empty.isLocallyClosed

/-- Existence of a global chart maximizer on a specified face, allowing ties. -/
def onFace (n : ℕ) (t : ℝ × ℝ) : Set (Fin n → ℝ) :=
  if hn : 0 < n then {y | ∃ a, Best hn (centered hn y) a ∧ face a = t} else ∅

theorem onFace_measurable (n : ℕ) (t : ℝ × ℝ) : MeasurableSet (onFace n t) := by
  by_cases hn : 0 < n
  · let S := {p : (Fin n → ℝ) × Code | Best hn p.1 p.2 ∧ face p.2 = t}
    have hs : IsLocallyClosed S := by
      have hc : Continuous (fun p : (Fin n → ℝ) × Code ↦ codeReport p.2) :=
        codeReport_continuous.comp continuous_snd
      unfold S face axisFlags
      simp only [Prod.ext_iff,ofPred_and]
      exact (best_closed hn).isLocallyClosed.inter
        ((bit_set hc.snd.fst t.1).inter (bit_set hc.snd.snd.fst t.2))
    let := hs.locallyCompactSpace
    have hσ : IsSigmaCompact S := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
    rw [onFace,dite_eq_left hn]
    exact (centered_continuous hn).measurable (SigmaCompactSelection.measurable_projection hσ)
  rw [onFace,dite_eq_right hn]
  exact MeasurableSet.empty

private theorem all_faces {x : Path} (h : Arrival (marks x)) (hi : Unique x)
    (hs : ¬ Stationary (marks x)) :
    ∀ᶠ n in atTop, ∀ hn : 0 < n, ∀ a, Best hn (centered hn (row n x)) a →
      face a = axisFlags (winner x) := by
  classical
  let bad (n : ℕ) (a : Code) := ∃ hn : 0 < n, Best hn (centered hn (row n x)) a ∧
    face a ≠ axisFlags (winner x)
  have hex (n : ℕ) : ∃ a : Code, ((∃ b, bad n b) → bad n a) ∧
      ∀ hn : 0 < n, row n x ∈ attainable n → Best hn (centered hn (row n x)) a := by
    by_cases hb : ∃ b, bad n b
    · obtain ⟨a,ha⟩ := hb
      exact ⟨a,fun _ ↦ ha,fun _ _ ↦ ha.choose_spec.1⟩
    by_cases hy : row n x ∈ attainable n
    · unfold attainable at hy
      split_ifs at hy with hn
      · obtain ⟨a,ha⟩ := hy
        exact ⟨a,fun h' ↦ False.elim (hb h'),fun _ _ ↦ ha⟩
      · exact False.elim hy
    exact ⟨0,fun h' ↦ False.elim (hb h'),fun _ h' ↦ False.elim (hy h')⟩
  choose a ha hw using hex
  let F (n : ℕ) (y : Path) :=
    if hn : 0 < n then record hn (row n y) (a n) else 0
  have hf : ExactFit F x := by
    apply global_exact h
    filter_upwards [attainable_eventually h] with n hn hn'
    exact Or.inl ⟨_,exp_pos _,_,(hw n hn' hn).chart,by unfold F; rw [dite_eq_left hn']; rfl⟩
  filter_upwards [hf.stable h hi hs] with n he hn b hb
  unfold F at he
  rw [dite_eq_left hn,face_record] at he
  by_contra hne
  exact (ha n ⟨b,hn,hb,hne⟩).choose_spec.2 he

theorem faces_ae :
    ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, ∀ t, row n x ∈ onFace n t ↔ axisFlags (winner x) = t := by
  filter_upwards [arrival_ae,ae_unique,ae_nonstationary] with x h hi hs
  filter_upwards [attainable_eventually h,all_faces h hi hs,eventually_gt_atTop 0]
    with n hv he hn t
  rw [attainable,dite_eq_left hn,mem_preimage] at hv
  rw [onFace,dite_eq_left hn,mem_ofPred_eq]
  constructor
  · rintro ⟨a,ha,ht⟩
    exact (he hn a ha).symm.trans ht
  · intro ht
    obtain ⟨a,ha⟩ := hv
    exact ⟨a,ha,(he hn a ha).trans ht⟩

/-- Some two globally maximizing chart members belong to different faces. -/
def disputed (n : ℕ) := {y | ∃ t u, t ≠ u ∧ y ∈ onFace n t ∧ y ∈ onFace n u}

private theorem disputed_measurable (n : ℕ) : MeasurableSet (disputed n) := by
  let S : Set (ℝ × ℝ) := {(0,0),(1,0),(0,1),(1,1)}
  have hs : S.Countable := by unfold S; simp
  have hin {y : Fin n → ℝ} {t : ℝ × ℝ} (ht : y ∈ onFace n t) : t ∈ S := by
    unfold onFace at ht
    split_ifs at ht with hn
    · obtain ⟨a,_,rfl⟩ := ht
      unfold face axisFlags
      split_ifs <;> simp [S]
    exact False.elim ht
  have he : disputed n = ⋃ t ∈ S, ⋃ u ∈ S,
      ({_y : Fin n → ℝ | t ≠ u} ∩ onFace n t ∩ onFace n u) := by
    ext y
    simp only [disputed,mem_ofPred_eq,mem_iUnion,mem_inter_iff,exists_prop]
    exact ⟨fun ⟨t,u,h,ht,hu⟩ ↦ ⟨t,hin ht,u,hin hu,⟨h,ht⟩,hu⟩,
      fun ⟨t,_,u,_,⟨h,ht⟩,hu⟩ ↦ ⟨t,u,h,ht,hu⟩⟩
  rw [he]
  refine MeasurableSet.biUnion hs fun t _ ↦ MeasurableSet.biUnion hs fun u _ ↦ ?_
  by_cases h : t = u
  · simp [h]
  · simpa [h] using (onFace_measurable n t).inter (onFace_measurable n u)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1))

theorem dispute_probability :
    Tendsto (fun n ↦ P {ω | OrderedArrivals.ordered s n ω ∈ disputed n}) atTop (𝓝 0) := by
  have ht := tendsto_measure_compl_of_ae_eventually (P := stdExpSpace)
    (G := fun n ↦ (row n ⁻¹' disputed n)ᶜ)
    (fun n ↦ (row_measurable n (disputed_measurable n)).compl) (by
      filter_upwards [faces_ae] with x hx
      filter_upwards [hx] with n hn
      rintro ⟨t,u,htu,ht,hu⟩
      exact htu (((hn t).mp ht).symm.trans ((hn u).mp hu)))
  simp only [compl_compl] at ht
  exact ht.congr fun n ↦ ((ordered_law s n).measure_mem_eq (disputed_measurable n)).symm

/-- Probability that at least one maximizer is on the specified face.
This conclusion makes no reference to any choice of estimator. -/
theorem face_probability (t : ℝ × ℝ) :
    Tendsto (fun n ↦ P {ω | OrderedArrivals.ordered s n ω ∈ onFace n t})
      atTop (𝓝 (stdExpSpace {x | axisFlags (winner x) = t})) := by
  let A := {x | axisFlags (winner x) = t}
  let B n := row n ⁻¹' onFace n t
  let G n := {x | x ∈ B n ↔ x ∈ A}
  have ha : MeasurableSet A :=
    measurableSet_eq_fun (axisFlags_measurable.comp winner_measurable) measurable_const
  have hb n : MeasurableSet (B n) := row_measurable n (onFace_measurable n t)
  have hg n : MeasurableSet (G n) := by
    have he : G n = (B n ∩ A) ∪ ((B n)ᶜ ∩ Aᶜ) := by
      ext x
      simp only [G,mem_ofPred_eq,mem_union,mem_inter_iff,mem_compl_iff]
      tauto
    rw [he]
    exact ((hb n).inter ha).union ((hb n).compl.inter ha.compl)
  have ht := tendsto_measure_compl_of_ae_eventually hg (P := stdExpSpace)
    (faces_ae.mono fun _ hx ↦ hx.mono fun _ hn ↦ hn t)
  have he := SelectionPriority.transfer (A := fun _ ↦ A) (H := B) ht
    (fun _ _ h ↦ h) tendsto_const_nhds
  exact he.congr fun n ↦ ((ordered_law s n).measure_mem_eq (onFace_measurable n t)).symm

end
end Asymptotics.GB2Edge
end

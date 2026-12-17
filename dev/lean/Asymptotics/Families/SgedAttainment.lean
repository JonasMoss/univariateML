module

public import Asymptotics.Families.SgedConditional
public import Asymptotics.Families.SgedUscClosure
public import Asymptotics.Families.SgedPrefer
public import Asymptotics.Basic.SelectionPriority
import TauCeti.Topology.Compactness.Compact

set_option linter.style.header false

/-! # Existence of winning SGED branches and ordinary attainment

Prefer any one component of the closure in case of ties, then prefer its
complement. The common selection limit identifies the probability that a
winner on the specified component exists and excludes cross-component ties
asymptotically.

## Deviations

Several maximizers on the same component are allowed. No assertion of
finite-sample uniqueness is needed.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.SgedAffine
open SgedFree SgedData Threshold

def component (l r : Bool) := {x : Trial | face l r (temps x)}

private theorem sigma {S : Set Trial} (h : IsLocallyClosed S) : IsSigmaCompact S := by
  let := h.locallyCompactSpace
  exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance

theorem component_lc (l r : Bool) : IsLocallyClosed (component l r) := by
  have h (f : Trial → ℝ) (hf : Continuous f) (b : Bool) :
      IsLocallyClosed {x | f x = 0 ↔ b = true} := by
    cases b
    · simp only [Bool.false_eq_true, iff_false]
      exact (isClosed_eq hf continuous_const).isOpen_compl.isLocallyClosed
    · simpa using (isClosed_eq hf (continuous_const (y := (0 : ℝ)))).isLocallyClosed
  have ht : Continuous temps := by unfold temps; fun_prop
  exact (h _ ht.fst l).inter (h _ ht.snd r)

theorem component_compl (l r : Bool) : IsSigmaCompact (component l r)ᶜ := by
  obtain ⟨U,Z,hU,hZ,he⟩ := component_lc l r
  rw [he,compl_inter]
  exact IsSigmaCompact.union (sigma hU.isClosed_compl.isLocallyClosed)
    (sigma hZ.isOpen_compl.isLocallyClosed)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {L B : ℝ}

def occurs (s : IIDSample P (uniformLaw L (L + B))) (S : Set Trial) (n : ℕ) :=
  {ω | ∃ x, win (fun i : Fin n ↦ s.obs i.val ω) x ∧ x ∈ S}

omit [IsProbabilityMeasure P] in
private theorem success (s : IIDSample P (uniformLaw L (L + B))) (e : EstimatorSequence Ω Trial)
    (he : ∀ n, 2 ≤ n → ∀ᵐ ω ∂P, win (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)) :
    Tendsto (fun n ↦ P {ω | ¬ win (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)})
      atTop (𝓝 0) := by
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

theorem attainment (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B))) (l r : Bool) :
    Tendsto (fun n ↦ P (occurs s (component l r) n)) atTop (𝓝 (chance l * chance r)) ∧
    Tendsto (fun n ↦ P (occurs s (component l r)ᶜ n)) atTop (𝓝 (1 - chance l * chance r)) ∧
    Tendsto (fun n ↦ P (occurs s (component l r) n ∩ occurs s (component l r)ᶜ n))
      atTop (𝓝 0) := by
  obtain ⟨a,ha⟩ := prefer s (component l r) (sigma (component_lc l r))
  obtain ⟨b,hb⟩ := prefer s (component l r)ᶜ (component_compl l r)
  let G (n : ℕ) := {ω | (ω ∈ occurs s (component l r) n ↔ ω ∈ selected a l r n) ∧
    (ω ∈ occurs s (component l r)ᶜ n ↔ ω ∉ selected b l r n) ∧
    win (fun i : Fin n ↦ s.obs i.val ω) (b.estimate n ω)}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop 2] with n hn
    suffices ∀ᵐ ω ∂P, ω ∈ G n from (ae_iff.mp this).symm
    filter_upwards [ha n hn,hb n hn] with ω hw fw
    exact ⟨hw.2,fw.2,fw.1⟩
  have hm (e : EstimatorSequence Ω Trial) (n : ℕ) : MeasurableSet (selected e l r n) :=
    face_meas l r ((show Measurable temps by unfold temps; fun_prop).comp
      (e.measurable_estimate n))
  apply SelectionPriority.limits (hm a) (hm b)
    (probabilities hB s a (success s a fun n hn ↦ (ha n hn).mono fun _ h ↦ h.1) l r)
    (probabilities hB s b (success s b fun n hn ↦ (hb n hn).mono fun _ h ↦ h.1) l r) hG
  exact fun _ _ h ↦ ⟨h.1,h.2.1,fun hx ↦ h.1.mp ⟨_,h.2.2,hx⟩⟩

private theorem interior_iff {n : ℕ} {y : Fin n → ℝ} {x : Trial} (hx : win y x) :
    x ∈ component false false ↔ x.2.1 ∈ Ioo (0 : ℝ) 1 ∧ 0 < x.2.2 := by
  obtain ⟨hr,ht,_⟩ := hx.1.1
  simp only [component,mem_ofPred_eq,face,temps, Bool.false_eq_true,iff_false,
    mul_eq_zero,not_or,sub_eq_zero]
  exact ⟨fun h ↦ ⟨⟨hr.1.lt_of_ne (Ne.symm h.1.1),hr.2.lt_of_ne (Ne.symm h.2.1)⟩,
    ht.1.lt_of_ne (Ne.symm h.1.2)⟩, fun h ↦ ⟨⟨h.1.1.ne',h.2.ne'⟩,h.1.2.ne',h.2.ne'⟩⟩

/-- The open-width likelihood has an actual maximizer precisely with
limiting probability equal to the square of the soft-edge probability. -/
theorem ordinary_probability (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B))) :
    Tendsto (fun n ↦ P {ω | ∃ a, IsGreatest
      (ordinary (fun i : Fin n ↦ s.obs i.val ω)) a}) atTop (𝓝 ((1 - hardProbability)^2)) := by
  rw [sq]
  apply (attainment hB s false false).1.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  congr 1
  ext ω
  simp only [occurs,mem_ofPred_eq,finite_iff hn]
  exact exists_congr fun x ↦ and_congr_right fun hx ↦ interior_iff hx

end Asymptotics.SgedAffine

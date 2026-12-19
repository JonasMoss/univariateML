module

public import Asymptotics.Families.GB2CubicCoercive

set_option linter.style.header false

/-! # Unique positive GB2 width and gain on the half-line

The continuous drifted criterion goes to minus infinity. Its compact
winners therefore stabilize exactly, and compact uniqueness gives
uniqueness over every nonnegative width. The limiting report keeps
both the width and the gain at that width.

## Deviations

The process is represented by its countably many nested restrictions.
The two limsups define a measurable report also on exceptional paths.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift
open RateupGlobalWindows hiding radius radius_pos
noncomputable section

def pick (j : ℕ) (g : Paths) := outcome (cap j) g (best g)
def localReport (j : ℕ) (f : Field) := pick j (sectionPath j f)
def report (f : Field) :=
  (limsup (fun j ↦ (localReport j f).1) atTop,limsup (fun j ↦ (localReport j f).2) atTop)

theorem pick_meas (j : ℕ) : Measurable (pick j) :=
  (outcome_continuous _).measurable.comp (measurable_id.prodMk best_measurable)

theorem localReport_meas (j : ℕ) : Measurable (localReport j) :=
  (pick_meas j).comp (section_continuous j).measurable

theorem report_meas : Measurable report :=
  (Measurable.limsup fun j ↦ (localReport_meas j).fst).prodMk
    (Measurable.limsup fun j ↦ (localReport_meas j).snd)

def UniqueBest (g : Paths) := ∀ x y : Window, IsMaxOn g univ x → IsMaxOn g univ y → x = y

private theorem unique_meas : MeasurableSet {g | UniqueBest g} := by
  have he : {g | UniqueBest g} = {g : Paths | ∃ x y : Window,
      x ≠ y ∧ IsMaxOn g univ x ∧ IsMaxOn g univ y}ᶜ := by
    ext g
    simp only [UniqueBest,mem_ofPred_eq,mem_compl_iff]
    constructor
    · rintro h ⟨x,y,hne,hx,hy⟩
      exact hne (h x y hx hy)
    · exact fun h x y hx hy ↦ by_contra fun hne ↦ h ⟨x,y,hne,hx,hy⟩
  rw [he]
  exact RateupArgmaxUnique.measurable_nonunique_max.compl

variable {A B : ℝ} {H : Measure Field}

theorem HalfLaw.winners (hh : HalfLaw A B H) (hA : 0 < A) (hB : 0 < B) :
    ∀ᵐ f ∂H, ∀ j, UniqueBest (sectionPath j f) ∧
      0 < (localReport j f).1 ∧ 0 < (localReport j f).2 := by
  apply ae_all_iff.mpr
  intro j
  obtain ⟨Q,hm,he⟩ := hh.sections j
  let S := {g : Paths | UniqueBest g ∧ 0 < (pick j g).1 ∧ 0 < (pick j g).2}
  have hS : MeasurableSet S := unique_meas.inter
    ((measurableSet_lt measurable_const (pick_meas j).fst).inter
      (measurableSet_lt measurable_const (pick_meas j).snd))
  change ∀ᵐ f ∂H, sectionPath j f ∈ S
  apply (ae_map_iff (p := fun g ↦ g ∈ S) (section_continuous j).measurable.aemeasurable hS).mp
  rw [he]
  apply (ae_map_iff (p := fun g ↦ g ∈ S) (measurable_id.add measurable_const).aemeasurable hS).mpr
  filter_upwards [hm.unique hA hB (cap_pos j) (driftPath A B (cap j)),
    hm.positive hA hB (cap_pos j)] with g hu hp
  exact ⟨hu,hp⟩

theorem local_max {f : Field} (hf : Coherent f) (j : ℕ) :
    (localReport j f).1 ∈ Icc 0 (cap j) ∧
    (localReport j f).2 = globalValue f (localReport j f).1 ∧
    IsMaxOn (globalValue f) (Icc 0 (cap j)) (localReport j f).1 := by
  refine ⟨width_bounds (cap_pos j) _,section_eq hf j _,?_⟩
  intro u hu
  obtain ⟨s,rfl⟩ := width_surj (cap_pos j) hu
  change globalValue f (width (cap j) s) ≤
    globalValue f (width (cap j) (best (sectionPath j f)))
  rw [← section_eq hf,← section_eq hf]
  exact best_max _ (mem_univ s)

theorem local_of_global {f : Field} (hf : Coherent f) {j : ℕ}
    (hun : UniqueBest (sectionPath j f)) {u : ℝ} (hu : u ∈ Icc 0 (cap j))
    (hm : IsMaxOn (globalValue f) (Ici 0) u) :
    localReport j f = (u,globalValue f u) := by
  obtain ⟨p,rfl⟩ := width_surj (cap_pos j) hu
  have hp : IsMaxOn (sectionPath j f) univ p := by
    intro s _
    change sectionPath j f s ≤ sectionPath j f p
    rw [section_eq hf,section_eq hf]
    exact hm (width_bounds (cap_pos j) s).1
  unfold localReport pick outcome
  rw [hun _ _ (best_max _) hp,section_eq hf]

structure Solved (f : Field) : Prop where
  continuous : Continuous (globalValue f)
  decay : Tendsto (globalValue f) atTop atBot
  width_pos : 0 < (report f).1
  gain_pos : 0 < (report f).2
  gain_eq : (report f).2 = globalValue f (report f).1
  maximum : IsMaxOn (globalValue f) (Ici 0) (report f).1
  unique : ∀ u ∈ Ici (0:ℝ), IsMaxOn (globalValue f) (Ici 0) u → u = (report f).1
  stable : ∀ᶠ j in atTop, localReport j f = report f

private theorem solve {f : Field} (hf : Coherent f)
    (hu : ∀ j, UniqueBest (sectionPath j f) ∧
      0 < (localReport j f).1 ∧ 0 < (localReport j f).2)
    (ht : Tendsto (globalValue f) atTop atBot) : Solved f := by
  obtain ⟨r,hr⟩ := eventually_atTop.1 (ht.eventually (eventually_le_atBot 0))
  obtain ⟨k,hk⟩ := (radius_tendsto.eventually (eventually_ge_atTop r)).exists
  let a := localReport k f
  obtain ⟨ha,he,hm⟩ := local_max hf k
  have hp : 0 < a.1 ∧ 0 < a.2 := (hu k).2
  have hg : IsMaxOn (globalValue f) (Ici 0) a.1 := by
    intro y hy
    rcases le_total y (cap k) with h|h
    · exact hm (show y ∈ Icc 0 (cap k) from ⟨hy,h⟩)
    · exact (hr y (hk.trans h)).trans (hp.2.le.trans he.le)
  have hs : ∀ᶠ j in atTop, localReport j f = a := by
    filter_upwards [eventually_ge_atTop k] with j hj
    exact (local_of_global hf (hu j).1 ⟨ha.1,ha.2.trans (radius_mono hj)⟩ hg).trans
      (Prod.ext rfl he.symm)
  have eq : report f = a := by
    apply Prod.ext
    · exact (tendsto_const_nhds.congr' (hs.mono fun _ h ↦ congrArg Prod.fst h.symm)).limsup_eq
    · exact (tendsto_const_nhds.congr' (hs.mono fun _ h ↦ congrArg Prod.snd h.symm)).limsup_eq
  refine ⟨globalValue_continuous hf,ht,eq.symm ▸ hp.1,eq.symm ▸ hp.2,
    by rw [eq]; exact he,by rw [eq]; exact hg,?_,by rw [eq]; exact hs⟩
  intro u hu' hm'
  obtain ⟨j,hj,hj'⟩ := (hs.and (radius_tendsto.eventually (eventually_ge_atTop u))).exists
  rw [eq,← hj,local_of_global hf (hu j).1 ⟨hu',hj'⟩ hm']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem half_line_argmax (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ H : ProbabilityMeasure Field, HalfLaw A B H ∧ Windows hA hB s H ∧
      ∀ᵐ f ∂(H : Measure Field), Solved f := by
  obtain ⟨H,hh,hw⟩ := half_law hA hB s
  refine ⟨H,hh,hw,?_⟩
  filter_upwards [hh.coherent,hh.winners hA hB,coercive hA hB s hh hw] with f hf hu ht
  exact solve hf hu ht

end
end Asymptotics.GB2Cubic
end

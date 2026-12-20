module

public import Asymptotics.Families.GB2CubicSelect
public import Asymptotics.Families.GB2CubicJointFit
public import Asymptotics.Families.RateupGlobalWindows
import all Asymptotics.Families.RateupGlobalWindows

set_option linter.style.header false

/-! # A common path for all compact GB2 width experiments

Extend each path to the symmetric window by using the zero-width
value at negative arguments. Restrictions of these extensions agree
exactly for the empirical likelihoods. Weak limits therefore satisfy
the consistency condition for the nested path construction.

## Deviations

Widths are nonnegative. The extension is only for the construction,
and maximization will always be over nonnegative arguments.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift
open RateupGlobalWindows hiding radius radius_pos
noncomputable section

abbrev Field := ℕ → Paths
abbrev cap := RateupGlobalWindows.radius

theorem cap_pos (j : ℕ) : 0 < cap j := RateupGlobalWindows.radius_pos j

theorem width_surj {T u : ℝ} (hT : 0 < T) (hu : u ∈ Icc 0 T) :
    ∃ s : Window, width T s = u := by
  have h₁ := div_nonneg hu.1 hT.le
  have h₂ := (div_le_one hT).mpr hu.2
  refine ⟨⟨2*(u/T)-1,by
    rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_le]
    constructor <;> linarith⟩,?_⟩
  change T*(1+(2*(u/T)-1))/2 = u
  field_simp
  ring

private def foldPoint : C(Window, Window) :=
  ⟨fun s ↦ ⟨2*max (s:ℝ) 0-1,by
    rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_le]
    have hu : max (s:ℝ) 0 ≤ 1 := max_le (abs_le.mp (abs_le_unit s)).2 zero_le_one
    constructor <;> linarith [le_max_right (s:ℝ) 0]⟩,
    (by fun_prop)⟩

def readPoint : C(Window, Window) :=
  ⟨fun s ↦ ⟨(1+(s:ℝ))/2,by
    rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_le]
    obtain ⟨h,h'⟩ := abs_le.mp (abs_le_unit s)
    constructor <;> linarith⟩,
    (by fun_prop)⟩

private def extend (f : Paths) := f.comp foldPoint
private theorem extend_continuous : Continuous extend := ContinuousMap.continuous_precomp _

def sectionPath (j : ℕ) (f : Field) : Paths := (f j).comp readPoint

theorem section_continuous (j : ℕ) : Continuous (sectionPath j) :=
  (show Continuous (fun g : Paths ↦ g.comp readPoint) from ContinuousMap.continuous_precomp _).comp
    (continuous_apply j)

private theorem read_extend (f : Paths) : (extend f).comp readPoint = f := by
  ext s
  apply congrArg f
  apply Subtype.ext
  change 2 * max ((1 + (s:ℝ))/2) 0 - 1 = (s:ℝ)
  rw [max_eq_left (by linarith [(abs_le.mp (abs_le_unit s)).1])]
  ring

theorem section_eq {f : Field} (hf : Coherent f) (j : ℕ) (s : Window) :
    sectionPath j f s = globalValue f (width (cap j) s) := by
  have hu := width_bounds (cap_pos j) s
  have h : |width (cap j) s| ≤ cap j := by rw [abs_of_nonneg hu.1]; exact hu.2
  rw [globalValue_window hf j _ h]
  apply congrArg (f j)
  apply Subtype.ext
  change (1+(s:ℝ))/2 = width (cap j) s / cap j
  unfold width
  field_simp [(cap_pos j).ne']

private theorem width_fold {T : ℝ} (hT : 0 < T) (s : Window) :
    width T (foldPoint s) = max (T*(s:ℝ)) 0 := by
  change T*(1+(2*max (s:ℝ) 0-1))/2 = _
  rw [← show T*max (s:ℝ) 0 = max (T*(s:ℝ)) 0 by
    rw [mul_max_of_nonneg _ _ hT.le,mul_zero]]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ}

/-- Window paths whose restrictions eventually agree have weak limits on one
coherent field, whose sections are the drifted window limits. -/
theorem nested_sections {L : ℕ → ℕ → Ω → Paths} {Q : ℕ → ProbabilityMeasure Paths}
    (d : ℕ → Paths)
    (hl : ∀ j, TendstoInDistribution (L j) atTop (fun g ↦ g + d j) (fun _ ↦ P)
      (Q j : Measure Paths))
    (hcoh : ∀ m n, m ≤ n → ∀ᶠ k in atTop, ∀ ω (u t : Window),
      width (cap n) u = width (cap m) t → L n k ω u = L m k ω t) :
    ∃ H : ProbabilityMeasure Field, (∀ᵐ f ∂(H : Measure Field), Coherent f) ∧
      (∀ j, (H : Measure Field).map (sectionPath j) =
        (Q j : Measure Paths).map (fun g ↦ g + d j)) ∧
      ∀ j, TendstoInDistribution (L j) atTop (sectionPath j) (fun _ ↦ P) (H : Measure Field) := by
  let e (j : ℕ) (g : Paths) := g + d j
  have hd (j) : Continuous (e j) := continuous_id.add continuous_const
  let W (j) : ProbabilityMeasure Paths := (Q j).map (extend ∘ e j)
  have he (m n : ℕ) (hmn : m ≤ n) : (W n : Measure Paths).map
      (shrink (cap m) (cap n) (cap_pos _) (radius_mono hmn)) = W m := by
    let R := shrink (cap m) (cap n) (cap_pos _) (radius_mono hmn)
    have hR : Continuous R := shrink_continuous _ _ _ _
    have h₁ := (hl n).continuous_comp (hR.comp extend_continuous)
    have h₂ := (hl m).continuous_comp extend_continuous
    have heq : ∀ᶠ k in atTop, ∀ ω : Ω, R (extend (L n k ω)) = extend (L m k ω) := by
      filter_upwards [hcoh m n hmn] with k hk ω
      ext t
      let u := rescale (cap m) (cap n) (cap_pos m) (radius_mono hmn) t
      have hu : cap n * (u:ℝ) = cap m * (t:ℝ) := by
        change cap n * (cap m/cap n*(t:ℝ)) = _
        field_simp [(cap_pos n).ne']
      change L n k ω (foldPoint u) = L m k ω (foldPoint t)
      exact hk ω _ _ (by rw [width_fold (cap_pos n),width_fold (cap_pos m),hu])
    have h := congrArg (fun p : ProbabilityMeasure Paths ↦ (p : Measure Paths))
      (tendsto_nhds_unique_of_eventuallyEq h₁.tendsto h₂.tendsto (by
        filter_upwards [heq] with k hk
        exact Subtype.ext (congrArg (fun f : Ω → Paths ↦ P.map f) (funext hk))))
    change ((Q n : Measure Paths).map (extend ∘ e n)).map R =
      (Q m : Measure Paths).map (extend ∘ e m)
    rw [Measure.map_map hR.measurable (extend_continuous.comp (hd n)).measurable]
    exact h
  let H := nestedLaw W he
  have hs (j) : H.map (sectionPath j) = (Q j : Measure Paths).map (e j) := by
    let read (g : Paths) := g.comp readPoint
    have hr : Continuous read := ContinuousMap.continuous_precomp _
    change H.map (read ∘ fun f : Field ↦ f j) = _
    rw [← Measure.map_map hr.measurable (measurable_pi_apply j),nestedLaw_eval W he]
    change ((Q j : Measure Paths).map (extend ∘ e j)).map read = _
    rw [Measure.map_map hr.measurable (extend_continuous.comp (hd j)).measurable]
    exact congrArg (fun a ↦ (Q j : Measure Paths).map a) (funext fun g ↦ read_extend (e j g))
  refine ⟨⟨H,inferInstance⟩,nestedLaw_coherent W he,hs,?_⟩
  change ∀ j, TendstoInDistribution (L j) atTop (sectionPath j) (fun _ ↦ P) H
  intro j
  refine ⟨(hl j).forall_aemeasurable,(section_continuous j).measurable.aemeasurable,?_⟩
  have heq : (⟨H.map (sectionPath j),by
      let _ := (section_continuous j).measurable.aemeasurable (μ := H)
      infer_instance⟩ : ProbabilityMeasure Paths) = (Q j).map (e j) := Subtype.ext (hs j)
  rw [heq]
  exact (hl j).tendsto

structure HalfLaw (A B : ℝ) (H : Measure Field) : Prop where
  coherent : ∀ᵐ f ∂H, Coherent f
  sections : ∀ j, ∃ Q : ProbabilityMeasure Paths, Marginals A B (cap j) Q ∧
    H.map (sectionPath j) = (Q : Measure Paths).map (fun g ↦ g + driftPath A B (cap j))

def Windows (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) (H : Measure Field)
    [IsProbabilityMeasure H] : Prop :=
  ∀ j, TendstoInDistribution (likelihood hA hB (cap_pos j) s) atTop
    (sectionPath j) (fun _ ↦ P) H

theorem half_law (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ H : ProbabilityMeasure Field, HalfLaw A B H ∧ Windows hA hB s H := by
  choose Q hm hl using fun j ↦ likelihood_limit hA hB (cap_pos j) s
  obtain ⟨H,hc,hs,hw⟩ := nested_sections (fun j ↦ driftPath A B (cap j)) hl
    fun m n _ ↦ .of_forall fun k ω u t h ↦ by rw [gain_path,gain_path,h]
  exact ⟨H,⟨hc,fun j ↦ ⟨Q j,hm j,hs j⟩⟩,hw⟩

end
end Asymptotics.GB2Cubic
end

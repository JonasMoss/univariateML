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
  let d (j : ℕ) (g : Paths) := g + driftPath A B (cap j)
  have hd (j) : Continuous (d j) := continuous_id.add continuous_const
  let W (j) : ProbabilityMeasure Paths := (Q j).map (extend ∘ d j)
  have he (m n : ℕ) (hmn : m ≤ n) : (W n : Measure Paths).map
      (shrink (cap m) (cap n) (cap_pos _) (radius_mono hmn)) = W m := by
    let R := shrink (cap m) (cap n) (cap_pos _) (radius_mono hmn)
    have hR : Continuous R := shrink_continuous _ _ _ _
    have h₁ := (hl n).continuous_comp (hR.comp extend_continuous)
    have h₂ := (hl m).continuous_comp extend_continuous
    have heq (k : ℕ) (ω : Ω) : R (extend (likelihood hA hB (cap_pos n) s k ω)) =
        extend (likelihood hA hB (cap_pos m) s k ω) := by
      ext t
      let u := rescale (cap m) (cap n) (cap_pos m) (radius_mono hmn) t
      have hu : cap n * (u:ℝ) = cap m * (t:ℝ) := by
        change cap n * (cap m/cap n*(t:ℝ)) = _
        field_simp [(cap_pos n).ne']
      change likelihood hA hB (cap_pos n) s k ω (foldPoint u) =
        likelihood hA hB (cap_pos m) s k ω (foldPoint t)
      rw [gain_path,gain_path,width_fold (cap_pos n),width_fold (cap_pos m),hu]
    have h₃ := h₁.congr (fun k ↦ ae_of_all _ fun ω ↦ heq k ω) (ae_of_all _ fun _ ↦ rfl)
    have h := congrArg (fun p : ProbabilityMeasure Paths ↦ (p : Measure Paths))
      (tendsto_nhds_unique h₃.tendsto h₂.tendsto)
    change ((Q n : Measure Paths).map (extend ∘ d n)).map R =
      (Q m : Measure Paths).map (extend ∘ d m)
    rw [Measure.map_map hR.measurable (extend_continuous.comp (hd n)).measurable]
    exact h
  let H := nestedLaw W he
  have hs (j) : H.map (sectionPath j) = (Q j : Measure Paths).map (d j) := by
    let read (g : Paths) := g.comp readPoint
    have hr : Continuous read := ContinuousMap.continuous_precomp _
    change H.map (read ∘ fun f : Field ↦ f j) = _
    rw [← Measure.map_map hr.measurable (measurable_pi_apply j),nestedLaw_eval W he]
    change ((Q j : Measure Paths).map (extend ∘ d j)).map read = _
    rw [Measure.map_map hr.measurable (extend_continuous.comp (hd j)).measurable]
    exact congrArg (fun a ↦ (Q j : Measure Paths).map a) (funext fun g ↦ read_extend (d j g))
  refine ⟨⟨H,inferInstance⟩,⟨nestedLaw_coherent W he,fun j ↦ ⟨Q j,hm j,hs j⟩⟩,?_⟩
  change Windows hA hB s H
  intro j
  refine ⟨(hl j).forall_aemeasurable,(section_continuous j).measurable.aemeasurable,?_⟩
  have heq : (⟨H.map (sectionPath j),by
      let _ := (section_continuous j).measurable.aemeasurable (μ := H)
      infer_instance⟩ : ProbabilityMeasure Paths) = (Q j).map (d j) := Subtype.ext (hs j)
  rw [heq]
  exact (hl j).tendsto

end
end Asymptotics.GB2Cubic
end

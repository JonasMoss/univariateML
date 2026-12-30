module

public import Asymptotics.Families.FKMLContactLinkedFaceSign
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Signed endpoint roots for the linked FKML selection law

The critical root is the Gaussian reference statistic. Above the
critical threshold the empirical root has the Poisson root law in
the limit. The sign is reversed under held location.

## Deviations
The fractional mass is expressed in terms of the Poisson law.
The evaluation by a stable characteristic function is separate.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLCritical (reference)
namespace LinkedFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

attribute [local instance] poissonLaw_probability
open scoped ENNReal

def root (t : ℝ) : ℕ → Ω → ℝ :=
  if t = 1/2 then reference (rightGaps s 1 (1/2)) else empiricalRoot s t

def rootLaw (t : ℝ) : Measure ℝ :=
  if t = 1/2 then gaussianReal 0 1 else poissonRootLaw (1/t)

instance (t : ℝ) : IsProbabilityMeasure (rootLaw t) := by
  unfold rootLaw
  split <;> infer_instance

def signed (L : Bool) (t : ℝ) : ℕ → Ω → ℝ := fun n w ↦ sign L * root s t n w

def signedLaw (L : Bool) (t : ℝ) := (rootLaw t).map (fun x ↦ sign L*x)

instance (L : Bool) (t : ℝ) : IsProbabilityMeasure (signedLaw L t) :=
  (Measure.isProbabilityMeasure_map_iff (by fun_prop : AEMeasurable
    (fun x ↦ sign L*x) (rootLaw t))).mpr inferInstance

def mass (L : Bool) (t : ℝ) : ℝ≥0∞ :=
  if t = 1/2 then 1/2 else (poissonRootLaw (1/t) : Measure ℝ) (if L then Iic 0 else Ici 0)

theorem root_limit (ht : t ∈ Ico (1/2:ℝ) 1) :
    TendstoInDistribution (root s t) atTop id (fun _ ↦ P) (rootLaw t) := by
  rcases ht.1.eq_or_lt with he|he
  · subst t
    have hh := (reference_joint s).continuous_comp continuous_snd
    simp only [root,rootLaw,↓reduceIte]
    refine ⟨hh.forall_aemeasurable,aemeasurable_id,?_⟩
    convert hh.tendsto using 2
    simp [Function.comp_def]
  have hh := (empirical_joint s ⟨he,ht.2⟩).continuous_comp continuous_snd
  simp only [root,rootLaw,he.ne',↓reduceIte]
  refine ⟨hh.forall_aemeasurable,aemeasurable_id,?_⟩
  have heq : ((poissonLaw (1/t)).prod contactLaw).map
      (fun z : PoissonSpace × ℝ ↦ poissonRoot (1/t) z.1) = (poissonRootLaw (1/t) : Measure ℝ) := by
    change ((poissonLaw (1/t)).prod contactLaw).map (poissonRoot (1/t) ∘ Prod.fst) = _
    rw [← Measure.map_map (measurable_poissonRoot _) measurable_fst]
    simp [Measure.map_fst_prod,poissonRootLaw]
  convert hh.tendsto using 2
  simp only [Function.comp_def,Measure.map_id,heq]

theorem signed_limit (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) :
    TendstoInDistribution (signed s L t) atTop id (fun _ ↦ P) (signedLaw L t) := by
  have hh := (root_limit s ht).continuous_comp (show Continuous (fun x : ℝ ↦ sign L*x) by fun_prop)
  refine ⟨hh.forall_aemeasurable,aemeasurable_id,?_⟩
  convert hh.tendsto using 2
  simp [Function.comp_def,signedLaw]
  rfl

theorem no_atom (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) : signedLaw L t {0} = 0 := by
  have hs : sign L ≠ 0 := by cases L <;> simp [sign]
  have he : (fun x : ℝ ↦ sign L*x) ⁻¹' {0} = {0} := by ext; simp [hs]
  rw [signedLaw,Measure.map_apply (by fun_prop) (measurableSet_singleton _),he,rootLaw]
  split
  · let := nullSingletonClass_gaussianReal (μ:=0) (v:=1) one_ne_zero
    exact measure_singleton _
  rename_i h
  have hα := exponent (show t ∈ Ioo (1/2:ℝ) 1 from ⟨lt_of_le_of_ne ht.1 (Ne.symm h),ht.2⟩)
  exact poissonRootLaw_atomless hα.1 hα.2 0

theorem mass_eq (L : Bool) (t : ℝ) : signedLaw L t (Iic 0) = mass L t := by
  rw [signedLaw,rootLaw,mass]
  split
  · have he : (gaussianReal 0 1).map (fun x ↦ sign L*x) = gaussianReal 0 1 := by
      cases L
      · simp [sign,gaussianReal_map_neg]
      simp [sign]
    rw [he]
    exact gaussian_half_nonpositive _ one_ne_zero
  rw [Measure.map_apply (by fun_prop) measurableSet_Iic]
  congr 1
  ext x
  cases L <;> simp [sign]

end LinkedFace
end Asymptotics.FKMLContact

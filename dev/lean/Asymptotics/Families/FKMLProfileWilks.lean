module

public import Asymptotics.Families.FKMLProfileLR
public import Asymptotics.Families.FKMLProfileContrast
public import Asymptotics.Inference.Wilks
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Wilks laws for fractional FKML shape hypotheses

The full and null fits both optimize the endpoints. A genuine line of
shapes leaves a one-dimensional Gaussian contrast, whereas fixing both
shapes retains the full Gaussian information quadratic in the statistic.

## Deviations
Location and scale remain free. Both true shapes belong to the open
fractional interval. The results are pointwise under the null.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLProfile

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {d : Pair} {C : Set Pair} {Q : ℕ → Ω → Chart}
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
variable {T : ℕ → Ω → Chart}

theorem loss_law (ht : t ∈ Frac) (hr : r ∈ Frac) (d : Pair) :
    (multivariateGaussian 0 (info t r)⁻¹).map (loss t r d) =
      chiSquareLaw (if d = 0 then 2 else 1) := by
  by_cases hd : d = 0
  · subst d
    rw [ite_eq_left rfl]
    have hv : vec 0 = 0 := by ext j; fin_cases j <;> rfl
    have he : loss t r 0 = fun z ↦ ⟪op (info t r) z, z⟫ := by
      funext z
      simp [loss,project,project_apply,hv,quadratic]
      ring
    rw [he]
    exact information_quadratic_law (moments ht hr).posDef
  rw [ite_eq_right hd]
  have hN := gaussian_standardized_coordinate
    (Matrix.posDef_inv_iff.mpr (moments ht hr).posDef).posSemidef (contrast_pos ht hr hd)
  have hmap := (HasLaw.comp (Y := fun x : ℝ ↦ x ^ 2)
    ⟨(show Measurable (fun x : ℝ ↦ x ^ 2) by fun_prop).aemeasurable, rfl⟩ hN).map_eq
  refine Eq.trans ?_ (hmap.trans chiSquareLaw_one.symm)
  exact congrArg (fun f ↦ (multivariateGaussian 0 (info t r)⁻¹).map f)
    (funext (contrast_sq ht hr hd))

theorem wilks (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Restricted s t r (shapeLine t r d) T) :
    TendstoInDistribution (statistic s t r Q T) atTop id (fun _ ↦ P)
      (chiSquareLaw (if d = 0 then 2 else 1)) := by
  have hl := profile_limit s ht hr hm h hn hf
  refine ⟨hl.forall_aemeasurable, aemeasurable_id, ?_⟩
  simpa only [Measure.map_id,loss_law ht hr d] using hl.tendsto

theorem exists_profile (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (d : Pair) :
    ∃ m f : EstimatorSequence Ω Chart,
      (∀ᵐ w ∂P, ∀ n ≥ 3, m.estimate n w ∈ domain ∧
        IsMaxOn (extendedTotal (leftGaps s t r) logE n w) domain (m.estimate n w) ∧
        f.estimate n w ∈ domain ∩ {q | q.2 ∈ shapeLine t r d} ∧
        IsMaxOn (extendedTotal (leftGaps s t r) logE n w)
          (domain ∩ {q | q.2 ∈ shapeLine t r d}) (f.estimate n w)) ∧
      TendstoInDistribution (statistic s t r m.estimate f.estimate) atTop id (fun _ ↦ P)
        (chiSquareLaw (if d = 0 then 2 else 1)) := by
  obtain ⟨m,ha,h,_⟩ := exists_global_mle s ht hr
  obtain ⟨f,hf⟩ := selection s ht hr (line_closed t r d) (line_mem t r d)
  refine ⟨m,f,?_,wilks s ht hr (fun n ↦ (m.measurable_estimate n).aemeasurable) h
    (fun n ↦ (f.measurable_estimate n).aemeasurable) ?_⟩
  · filter_upwards [ha,hf] with w hw hw' n hn
    exact ⟨(hw n hn).1,(hw n hn).2,hw' n hn⟩
  · apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [hf] with w hw using hw n hn

theorem held_left (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Restricted s t r {p | p.1 = t} T) :
    TendstoInDistribution (statistic s t r Q T) atTop id (fun _ ↦ P)
      (chiSquareLaw 1) := by
  have hh : Restricted s t r (shapeLine t r (0,1)) T := by rwa [line_snd]
  simpa using wilks s ht hr hm h hn hh

theorem held_right (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Restricted s t r {p | p.2 = r} T) :
    TendstoInDistribution (statistic s t r Q T) atTop id (fun _ ↦ P)
      (chiSquareLaw 1) := by
  have hh : Restricted s t r (shapeLine t r (1,0)) T := by rwa [line_fst]
  simpa using wilks s ht hr hm h hn hh

theorem held_both (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Restricted s t r {(t,r)} T) :
    TendstoInDistribution (statistic s t r Q T) atTop id (fun _ ↦ P)
      (chiSquareLaw 2) := by
  have hh : Restricted s t r (shapeLine t r 0) T := by rwa [line_zero]
  simpa using wilks s ht hr hm h hn hh

theorem line_equal (t : ℝ) : shapeLine t t (1,1) = {p | p.1 = p.2} := by
  ext p
  simp only [shapeLine,mem_ofPred_eq,Prod.ext_iff,Prod.fst_sub,Prod.snd_sub,
    Prod.smul_fst,Prod.smul_snd,smul_eq_mul,mul_one]
  constructor
  · rintro ⟨a,ha,hb⟩
    linarith
  · intro he
    exact ⟨p.1 - t,rfl,by rw [he]⟩

theorem equal_shapes (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t t) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Restricted s t t {p | p.1 = p.2} T) :
    TendstoInDistribution (statistic s t t Q T) atTop id (fun _ ↦ P)
      (chiSquareLaw 1) := by
  have hh : Restricted s t t (shapeLine t t (1,1)) T := by rwa [line_equal]
  simpa using wilks s ht ht hm h hn hh

end Asymptotics.FKMLProfile

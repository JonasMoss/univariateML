module

public import Asymptotics.Families.FKMLFastLimit
public import Asymptotics.Families.FKMLJointInformation
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A free fractional shape opposite a critical or fractional endpoint

Issue #142. With location and scale fixed the shape score moves only one
endpoint. Subtract its pole using the score with both endpoints fixed.
This avoids any second moment assumption on the opposite endpoint score.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem centered_identity (ht : 0 < t) (hr : 0 < r) {p : ℝ} (hp : p ∈ Ioo (0:ℝ) 1) :
    remainder t r p - t * score t r p 1 =
      smoothTerm t r p - t * FKMLJoint.component t r p := by
  change remainder t r p - t * (leftScore t r p - locationScore t r p / t ^ 2) = _
  unfold remainder smoothTerm endpointScore FKMLJoint.component FKMLJoint.numerator
    leftScore displacement gap FKMLWindows.opposite
  rw [fast_velocity ht hp, shift_eq, ite_eq_right hr.ne']
  have h : 0 < p ^ (t-1) + (1-p) ^ (r-1) := by have := hp.1; have := hp.2; positivity
  field_simp
  ring

theorem fast_centered_small (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1) :
    Tendsto (fun i ↦ scaledSum s (fun p ↦ remainder t r p - t * score t r p 1)
      t i.1 i.2) (highProbability P) (𝓝 0) := by
  have hs : Moment t (smoothTerm t r) := by
    apply smoothTerm_moment_wide ht hr
    simpa only [smoothTerm, basePole, poleTerm, add_zero] using
      remainder_moment_wide ht hr (∫ x, x⁻¹ ∂gapLaw t r)
  have hc : Tendsto (fun i ↦ scaledSum s (fun p ↦ FKMLJoint.central t r p 0)
      t i.1 i.2) (highProbability P) (𝓝 0) := by
    have hm := FKMLJoint.moments_closed ⟨ht.1.le,ht.2⟩ hr
    have hi : MemLp (fun p ↦ FKMLJoint.central t r p 0) 2 unitLaw := by
      simpa [EuclideanSpace.inner_single_right] using hm.square_integrable (EuclideanSpace.single 0 1)
    refine moment_small s (q := 2) (by constructor <;> norm_num) (by linarith [ht.1])
      ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).measurable.comp
        (FKMLJoint.measurable_central t r)) (hi.integrable (by norm_num)) ?_ ?_
    · simpa [EuclideanSpace.inner_single_right] using hm.centered (EuclideanSpace.single 0 1)
    simpa [sq_abs] using hi.integrable_sq
  have h := (hs.small s).sub (hc.const_mul t)
  rw [mul_zero, sub_zero] at h
  apply h.congr'
  have hev : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hev] with i hi
  simp only [scaledSum, ← mul_div_assoc, ← sub_div, Finset.mul_sum, ← Finset.sum_sub_distrib]
  congr 1
  exact Finset.sum_congr rfl fun j _ ↦
    (centered_identity (by linarith [ht.1] : 0 < t) (by linarith [hr.1] : 0 < r) (hi j)).symm

attribute [local instance] poissonLaw_probability

/-- Transfer from a vanishing pole residual, without a companion score. -/
theorem scalar_peak (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (g : IIDSample P (gapLaw t r)) {Y : ℕ → Ω → ℝ}
    (hm : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P, Accurate g i.1 i.2 (Y i.1 i.2) ε) :
    TendstoInDistribution Y atTop (poissonRoot (1/t)) (fun _ ↦ P) (poissonLaw (1/t)) := by
  let μ := poissonLaw (1/t)
  let ν := Measure.dirac (0:ℝ)
  have hf : MeasurePreserving Prod.fst (μ.prod ν) μ :=
    ⟨measurable_fst, by simp [Measure.map_fst_prod]⟩
  have h := transfer_joint (T := ν) ht hr g (fun _ _ ↦ (0:ℝ)) (by
    intro m v
    have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
    have hl := Window.fractional_record (gap_edge ht' hr) (gap_density ht' hr)
      (exponent ht).1 (exponent ht).2 g v
    have hc := hl.continuous_comp (show Continuous (fun x ↦ (x,(0:ℝ))) from
      continuous_id.prodMk continuous_const)
    have ha := (hl.aemeasurable_limit.comp_quasiMeasurePreserving hf.quasiMeasurePreserving).prodMk
      measurable_snd.aemeasurable
    refine ⟨hc.forall_aemeasurable, ha, ?_⟩
    refine Tendsto.mono_right hc.tendsto (le_of_eq (Eq.symm ?_))
    congr 1
    apply Subtype.ext
    change (μ.prod ν).map (fun z ↦ (Window.limitRecord (1/t) v z.1,z.2)) = _
    have he : MeasurePreserving (fun x ↦ (x,(0:ℝ))) μ (μ.prod ν) :=
      ⟨by fun_prop, (Measure.prod_dirac _).symm⟩
    exact ((HasLaw.mk ha rfl).comp (HasLaw.mk he.measurable.aemeasurable he.map_eq)).map_eq.symm) hm hY
  have hl := h.continuous_comp continuous_fst.fst
  refine ⟨hm, (measurable_poissonRoot _).aemeasurable, ?_⟩
  refine Tendsto.mono_right hl.tendsto (le_of_eq (Eq.symm ?_))
  congr 1
  apply Subtype.ext
  exact ((HasLaw.mk (measurable_poissonRoot (1/t)).aemeasurable rfl).comp
    (HasLaw.mk hf.measurable.aemeasurable hf.map_eq)).map_eq.symm

variable {q : Chart} {a b : Option ℝ} {Q : ℕ → Ω → Chart}

/-- Convert an outward endpoint displacement to a shape error at the same rate. -/
theorem shape_of_shift {Z : Type*} [MeasurableSpace Z] {μ : Measure Z} [IsProbabilityMeasure μ]
    (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain) (ht0 : 0 < (orient d q).2.1)
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) (R : ℕ → ℝ) {Y : Z → ℝ}
    (hp : TendstoInDistribution (fun n w ↦ R n * shift (orient d q) (orient d (Q n w)))
      atTop Y (fun _ ↦ P) μ) :
    TendstoInDistribution (fun n w ↦ R n * ((orient d (Q n w)).2.1 - (orient d q).2.1))
      atTop (fun z ↦ -Y z * (orient d q).2.1) (fun _ ↦ P) μ := by
  let T := fun n w ↦ (orient d (Q n w)).2.1
  have hT (n : ℕ) : AEMeasurable (T n) P := by
    cases d
    · exact (hm n).snd.fst
    exact (hm n).snd.snd
  have hc : ∀ᵐ w ∂P, Tendsto (fun n ↦ T n w) atTop (𝓝 (orient d q).2.1) := by
    filter_upwards [Strong.held_mle hq (observed s hq), hf] with w hw hfit
    have hl := (hw _ _ _ _ hk).2 (fun n ↦ Q n w) hfit
    cases d
    · exact hl.snd_nhds.fst_nhds
    exact hl.snd_nhds.snd_nhds
  have ht' := tendstoInMeasure_of_tendsto_ae (fun n ↦ (hT n).aestronglyMeasurable) hc
  have hl :=
    hp.continuous_comp_prodMk_of_tendstoInMeasure_const
      (show Continuous (fun x : ℝ × ℝ ↦ -x.1 * x.2) by fun_prop) ht' hT
  have ha (n : ℕ) : AEMeasurable (fun w ↦ R n *
      (T n w - (orient d q).2.1)) P := aemeasurable_const.mul ((hT n).sub aemeasurable_const)
  refine limit_of_sub_tendstoInMeasure hl ha ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((ha n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [hc, hf] with w hw hfit
  apply tendsto_const_nhds.congr'
  filter_upwards [hfit, hw.eventually_const_lt ht0] with n hn hn'
  have hz : (Q n w).1 = q.1 := Prod.ext hn.1.2.1.1 hn.1.2.1.2
  change 0 = R n * ((orient d (Q n w)).2.1 - (orient d q).2.1) -
    -(R n * shift (orient d q) (orient d (Q n w))) * (orient d (Q n w)).2.1
  rw [fast_shape_shift d hq ht0 hn' hz]
  ring

/-- Global shape-only MLE law in either orientation, including a critical opposite shape. -/
theorem fast_shape_limit_closed (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (1 / 2 : ℝ) 1)
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((orient d (Q n w)).2.1 - (orient d q).2.1)) atTop
      (fun z ↦ -poissonRoot (1 / (orient d q).2.1) z * (orient d q).2.1)
      (fun _ ↦ P) (poissonLaw (1 / (orient d q).2.1)) := by
  have hr' : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1 := ⟨by linarith [hr.1], hr.2⟩
  have he := fast_residual_of_centered s d hq ht hr' hk hd hs hm hf
    (fast_centered_small (fromSide s d) ht hr) (fast_envelope_wide (orient_domain d hq) ⟨ht.1.le, ht.2⟩ hr')
  have hp := scalar_peak ht (orient_domain d hq).2.2 (gaps s d q) (shift_measurable d q hm)
    (held_accurate_wide s d hq ht hr' hk hm hf he)
  exact shape_of_shift s d hq (by linarith [ht.1]) hk hm hf
    (fun n ↦ (n : ℝ) ^ (orient d q).2.1) hp

end Asymptotics.FKMLMixed

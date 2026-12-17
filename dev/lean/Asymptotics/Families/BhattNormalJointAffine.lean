module

public import Asymptotics.Families.BhattNormalJoint

set_option linter.style.header false

/-! # Normal truth at arbitrary location and scale in the Bhattacharjee family

The same affine transport preserves the product comparison on all
three branches, including the closed uniform interval at contact.
Consequently every measurable global fit with a vanishing failure
probability has the standardized joint law.

## Deviations

The held mean, when specified, is the true mean. The standardized
observations and fitted coefficients use the true normal scale.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.BhattNormalJoint
open NormalFaceFit
open Bhatt (Param fitDomain)
open BhattClosed (D density chart win density_hard density_soft fit_subset)
open BhattHeldNormalWidth (normal_law standardize_law)

variable {n : ℕ} {q : Param} {held : Bool} {m s : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def normalize (m s : ℝ) (p : Param) : Param :=
  (p.1 / s, (p.2.1 - m) / s, p.2.2 / s)

private theorem normalize_mem (m : ℝ) (hs : 0 < s) (hq : q ∈ D) :
    normalize m s q ∈ D := by
  refine ⟨div_nonneg hq.1 hs.le,div_nonneg hq.2.1 hs.le,?_⟩
  simpa only [normalize, add_div] using div_pos hq.2.2 hs

theorem normalize_density (m : ℝ) (hs : 0 < s) (hq : q ∈ D) (y : ℝ) :
    density ((y-m)/s) (normalize m s q) = s * density y q := by
  rcases hq.2.1.eq_or_lt with h | h
  · have hz : (normalize m s q).2.2 = 0 := by simp [normalize,← h]
    rw [density_hard hz,density_hard h.symm]
    simp only [normalize,← sub_div,sub_sub_sub_cancel_right,abs_div,abs_of_pos hs,
      div_le_div_iff_of_pos_right hs]
    split
    · have hq₁ := BhattClosed.width_pos hq h.symm
      field_simp
    · simp
  have h₁ : q ∈ fitDomain := ⟨hq.1,h⟩
  have h₂ : normalize m s q ∈ fitDomain := ⟨div_nonneg hq.1 hs.le,div_pos h hs⟩
  rw [density_soft h₂.2,density_soft h,Bhatt.fitDensity_average h₂,
    Bhatt.fitDensity_average h₁]
  have he (z : ℝ) :
      ((y-m)/s-(q.2.1-m)/s+q.1/s*z)/(q.2.2/s) = (y-q.2.1+q.1*z)/q.2.2 := by
    field_simp
    ring
  simp only [normalize,he]
  field_simp

theorem normalize_win (hs : 0 < s) (x : Fin n → ℝ) (hw : win held m x q) :
    win held 0 (fun i ↦ (x i-m)/s) (normalize m s q) := by
  refine ⟨⟨normalize_mem m hs hw.1.1,fun hh ↦ by simp [normalize,hw.1.2 hh]⟩,?_⟩
  intro p hp
  let u : Param := (s*p.1,m+s*p.2.1,s*p.2.2)
  have hu : u ∈ chart held m := by
    refine ⟨⟨mul_nonneg hs.le hp.1.1,mul_nonneg hs.le hp.1.2.1,?_⟩,?_⟩
    · simpa only [u,mul_add] using mul_pos hs hp.1.2.2
    · intro hh
      simp [u,hp.2 hh]
  have he : normalize m s u = p := by simp [u,normalize,hs.ne']
  have H (r : Param) (hr : r ∈ D) :
      (∏ i, density ((x i-m)/s) (normalize m s r)) = s^n * ∏ i, density (x i) r := by
    simp_rw [normalize_density m hs hr, Finset.prod_mul_distrib]
    simp
  rw [← he,H u hu.1,H q hw.1.1]
  exact mul_le_mul_of_nonneg_left (hw.2 _ hu) (by positivity)

local notation "N" => gaussianReal 0 1

noncomputable def sampleStd (hs : 0 < s) (sample : IIDSample P (Bhatt.law (0, m, s))) :
    IIDSample P N where
  obs i w := (sample.obs i w-m)/s
  independent := sample.independent.comp (fun _ x ↦ (x-m)/s) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x : ℝ ↦ (x-m)/s) N (Bhatt.law (0, m, s)) from
    ⟨by fun_prop,(standardize_law hs).trans BhattNormalContrast.standard_normal_law⟩).comp
      (sample.law i)

noncomputable def estimatorStd (m s : ℝ) (e : EstimatorSequence Ω Param) :
    EstimatorSequence Ω Param :=
  ⟨fun n w ↦ normalize m s (e.estimate n w),
    fun n ↦ (show Measurable (normalize m s) by unfold normalize; fun_prop).comp
      (e.measurable_estimate n)⟩

def WinsGlobally (sample : IIDSample P (Bhatt.law (0, m, s))) (held : Bool)
    (e : EstimatorSequence Ω Param) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ win held m (fun i : Fin n ↦ sample.obs i ω) (e.estimate n ω)})
    atTop (𝓝 0)

theorem standard_success (hs : 0 < s) (sample : IIDSample P (Bhatt.law (0, m, s)))
    (held : Bool) (e : EstimatorSequence Ω Param) (he : WinsGlobally sample held e) :
    Successful (sampleStd hs sample) held (estimatorStd m s e) := by
  unfold WinsGlobally at he
  unfold Successful
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun _ ↦ measure_mono fun _ h q ↦ h (normalize_win hs _ q)

variable [IsProbabilityMeasure P]

theorem affine (hs : 0 < s) (sample : IIDSample P (Bhatt.law (0, m, s)))
    (held : Bool) (e : EstimatorSequence Ω Param) (he : WinsGlobally sample held e) :
    TendstoInDistribution (output (sampleStd hs sample) held (estimatorStd m s e)) atTop
      (result held 3 (1 / 2700)) (fun _ ↦ P) EMGNormalMoments.law :=
  joint _ _ _ (standard_success hs sample held e he)

theorem exists_estimator (hs : 0 < s) (sample : IIDSample P (Bhatt.law (0, m, s)))
    (held : Bool) :
    ∃ e : EstimatorSequence Ω Param,
      (∀ n, 2 ≤ n → ∀ᵐ ω ∂P, win held m (fun i : Fin n ↦ sample.obs i ω) (e.estimate n ω)) ∧
      WinsGlobally sample held e := by
  let : NullSingletonClass (Bhatt.law (0, m, s)) := by
    rw [normal_law hs]
    exact nullSingletonClass_gaussianReal (by simp [hs.ne'])
  obtain ⟨e,he⟩ := BhattClosed.exists_global_ae_of_diffuse held m sample
  refine ⟨e,he,tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

end Asymptotics.BhattNormalJoint

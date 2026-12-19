module

public import Asymptotics.Families.HuberFaceScore
public import Asymptotics.Families.SupportConcaveQuadratic
public import Asymptotics.Basic.RelativeArgmax
public import Asymptotics.Basic.ScoreCovariance
public import Asymptotics.LocScale.Normal
import all Asymptotics.LocScale.Normal

set_option linter.style.header false

/-! # Local likelihood at the normal Huber face

The source chart uses inverse scale and location divided by scale.
On a bounded root-n box the corresponding score quadratic differs
uniformly from the location and scale quadratic by a term vanishing
in probability. This chart argument also applies at the Laplace face.

## Deviations

Standardized truth. The expansion is local and does not localize maximizers.
-/

@[expose] public section

open Real MeasureTheory ProbabilityTheory RealInnerProductSpace Filter Topology
namespace Asymptotics.HuberFaceScore
open Face LocScale
noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def sharpGain (g : ℝ → ℝ) (s : IIDSample P ν) (n : ℕ) (ω : Ω) (m σ : ℝ) :=
  ∑ i ∈ Finset.range n, (-log σ - g ((s.obs i ω - m)/σ) + g (s.obs i ω))

def localParam (n : ℕ) (m σ : ℝ) : V := WithLp.toLp 2 ![sqrt n * m, sqrt n * (σ-1)]

def quadratic (J : Mat) (z h : V) := ⟪z,h⟫ - ⟪op J h,h⟫ / 2

def center : V := WithLp.toLp 2 ![0,1]

theorem center_mem : center ∈ domain := by simp [center,domain]

def rotate (h : V) : V := WithLp.toLp 2 ![-h 1,h 0]

private theorem local_bound {R m σ : ℝ} {n : ℕ} (hn : 0 < n)
    (hR : 0 ≤ R) (hm : |m| ≤ R / sqrt n) (hσ : |σ - 1| ≤ R / sqrt n) :
    ‖localParam n m σ‖ ≤ 2*R := by
  have hr : 0 < sqrt n := by positivity
  have h (x : ℝ) (hx : |x| ≤ R / sqrt n) : |sqrt n * x| ^ 2 ≤ R ^ 2 := by
    rw [abs_mul, abs_of_pos hr, mul_comm]
    exact pow_le_pow_left₀ (by positivity) ((le_div_iff₀ hr).mp hx) _
  simp only [localParam, EuclideanSpace.norm_eq, norm_eq_abs, sq_abs, Fin.sum_univ_two,
    Fin.isValue, Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val_fin_one, ge_iff_le]
  apply Real.sqrt_le_iff.mpr
  constructor
  · positivity
  · have h₁ := h _ hm
    have h₂ := h _ hσ
    rw [sq_abs] at h₁ h₂
    nlinarith

private theorem uniform_scale (J : Mat) (R K : ℝ) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ σ in 𝓝 (1:ℝ), ∀ z h : V, ‖z‖ ≤ K → ‖h‖ ≤ 2*R →
      |quadratic J z (σ⁻¹ • h) - quadratic J z h| < ε := by
  have hc := (isCompact_closedBall (0 : V) K).prod (isCompact_closedBall (0 : V) (2*R))
  have hh : ∀ᶠ σ in 𝓝 (1:ℝ), ∀ p ∈ Metric.closedBall (0 : V) K ×ˢ
      Metric.closedBall (0 : V) (2*R),
      |quadratic J p.1 (σ⁻¹ • p.2) - quadratic J p.1 p.2| < ε := by
    apply hc.eventually_forall_of_forall_eventually
    intro p _
    have ht : ContinuousAt (fun w : ℝ × V × V ↦
        |quadratic J w.2.1 (w.1⁻¹ • w.2.2) - quadratic J w.2.1 w.2.2|) (1,p) := by
      unfold quadratic
      fun_prop (disch := simp)
    exact ht.eventually (gt_mem_nhds (by simpa using he))
  filter_upwards [hh] with σ hσ z h hz hh'
  exact hσ (z,h) (by simpa [Metric.mem_closedBall] using And.intro hz hh')

private theorem sharp_identity (g : ℝ → ℝ) (s : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    (ω : Ω) (m σ : ℝ) (hσ : 0 < σ) :
    sampleLogLikelihood s (sourceLogDensity g) n ω
        (toSource center + (sqrt n)⁻¹ • rotate (σ⁻¹ • localParam n m σ)) -
      sampleLogLikelihood s (sourceLogDensity g) n ω (toSource center) =
      sharpGain g s n ω m σ := by
  have hr : 0 < sqrt n := by positivity
  have h : toSource center + (sqrt n)⁻¹ • rotate (σ⁻¹ • localParam n m σ) =
      toSource (WithLp.toLp 2 ![m,σ]) := by
    ext i
    fin_cases i <;> simp [rotate,localParam,toSource,center] <;> field_simp
    ring
  rw [h,sampleLogLikelihood,sampleLogLikelihood,← Finset.sum_sub_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  simp [sourceLogDensity,toSource,center,log_inv,
    show σ⁻¹ * s.obs i ω - m / σ = (s.obs i ω - m) / σ by ring]

variable [IsProbabilityMeasure P]

theorem sharpLAN {g : ℝ → ℝ} (s : IIDSample P ν) {f : ℝ → V} {J : Mat}
    (hmom : ScoreMoments ν f J)
    (H : RegularConcaveLikelihood s (sourcePoint (toSource center) (toSource_mapsTo center_mem))
      (sourceLogDensity g) (sourceScore g (toSource center)) (sourceInformation g center))
    (hrot : ∀ z h, ⟪sourceScore g (toSource center) z, rotate h⟫ = ⟪f z, h⟫)
    {R ε : ℝ} (hR : 0 ≤ R) (he : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ m σ : ℝ, |m| ≤ R / sqrt n ∧ |σ-1| ≤ R / sqrt n ∧
      ε ≤ |sharpGain g s n ω m σ - quadratic J (normalizedScore s f n ω) (localParam n m σ)|})
      atTop (𝓝 0) := by
  let L := sampleLogLikelihood s (sourceLogDensity g)
  let Z := normalizedScore s f
  let W := normalizedScore s (sourceScore g (toSource center))
  let A := sourceInformation g center
  have hx : ∀ᶠ i in highProbability P, ¬ ∃ v : V, ‖v‖ ≤ 4*R+1 ∧ ε/2 ≤
      |L i.1 i.2 (toSource center + (sqrt i.1)⁻¹ • v) - L i.1 i.2 (toSource center) -
        ⟪W i.1 i.2,v⟫ + ⟪op A v,v⟫/2| := by
    rw [highProbability_iff]
    simp only [not_not]
    exact SupportConcaveQuadratic.uniform_quadratic H _ _ (by positivity) (half_pos he)
  have hw (n ω h) : ⟪W n ω, rotate h⟫ = ⟪Z n ω,h⟫ := by
    simp only [W,Z,normalizedScore,real_inner_smul_left,sum_inner,hrot]
  have ha (h : V) : ⟪op A (rotate h),rotate h⟫ = ⟪op J h,h⟫ := by
    rw [← hmom.variance, ← H.variance]
    simp_rw [hrot]
  have ht : Tendsto (fun n : ℕ ↦ R / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  suffices ∀ᶠ i in highProbability P, ¬ ∃ m σ : ℝ, |m| ≤ R / sqrt i.1 ∧ |σ-1| ≤ R / sqrt i.1 ∧
      ε ≤ |sharpGain g s i.1 i.2 m σ - quadratic J (Z i.1 i.2) (localParam i.1 m σ)| by
    simpa only [not_not] using highProbability_iff.mp this
  apply highProbability_of_bounded (boundedInProbability_of_limit (hmom.clt s))
  intro K _
  obtain ⟨δ,hd,hδ⟩ := Metric.eventually_nhds_iff.mp (uniform_scale J R K (half_pos he))
  filter_upwards [hx,highProbability_atTop P (eventually_gt_atTop (0:ℕ)),
    highProbability_atTop P (ht.eventually (gt_mem_nhds (lt_min hd (by norm_num : (0:ℝ)<1/2))))]
    with i hi hn hd' hz
  rintro ⟨m,σ,hm,hσ,hbad⟩
  have hs := lt_min_iff.mp (hσ.trans_lt hd')
  have hσ' : 1/2 ≤ σ := by linarith [(abs_lt.mp hs.2).1]
  have hp : 0 < σ := by linarith
  let u := localParam i.1 m σ
  have hu : ‖u‖ ≤ 2*R := local_bound hn hR hm hσ
  have hh := hδ (y := σ) (by rw [Real.dist_eq]; exact hs.1) (Z i.1 i.2) u hz hu
  have hv : ‖rotate (σ⁻¹ • u)‖ ≤ 4*R+1 := by
    have hr (v : V) : ‖rotate v‖ = ‖v‖ := by
      simp [rotate,EuclideanSpace.norm_eq,Fin.sum_univ_two,add_comm]
    rw [hr,norm_smul,Real.norm_of_nonneg (by positivity),inv_mul_le_iff₀ hp]
    nlinarith
  apply hi
  refine ⟨_,hv,?_⟩
  unfold L
  rw [sharp_identity g s hn _ _ _ hp,hw,ha]
  have h := hbad.trans (abs_sub_le _ (quadratic J (Z i.1 i.2) (σ⁻¹ • u)) _)
  rw [show ∀ a b c : ℝ, a-b+c=a-(b-c) by intros; ring]
  unfold quadratic at h hh
  linarith only [h,hh]

private theorem normalLaw : gaussianReal 0 1 = law Normal.loss center := by
  rw [gaussianReal_of_var_ne_zero _ one_ne_zero]
  unfold law
  congr 1
  funext x
  rw [exp_logDensity center_mem]
  have hd := Normal.density_eq x
  unfold baseDensity at hd
  simp [gaussianPDF,gaussianPDFReal,center,hd]
  ring_nf

theorem normalLAN (s : IIDSample P (gaussianReal 0 1)) {R ε : ℝ} (hR : 0 ≤ R) (he : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ m σ : ℝ, |m| ≤ R / sqrt n ∧ |σ-1| ≤ R / sqrt n ∧
      ε ≤ |sharpGain Normal.loss s n ω m σ -
        quadratic normalInfo (normalizedScore s normalScore n ω) (localParam n m σ)|})
      atTop (𝓝 0) := by
  apply sharpLAN s normalMoments _ _ hR he
  · revert s
    rw [normalLaw]
    intro s
    let := Normal.isProbabilityMeasure_law center_mem
    have h := scoreMoments_and_curvature Normal.contDiff_loss center_mem
      Normal.integrable_score_weight (fun z ↦ by simp [Normal.second_deriv])
      (by simp [Normal.second_deriv])
    apply regular center_mem Normal.convex_loss s h.1
    exact remainderMoments_of_bounded_second_deriv Normal.contDiff_loss center_mem (C := 1)
      (fun z ↦ by simp [Normal.second_deriv])
      (affine_sq_memLp_of_fourth_moment center_mem Normal.contDiff_loss.continuous
        (Normal.integrable_density_mul_pow 4)) h.2
  · intro z h
    simp [normalScore,sourceScore,rotate,toSource,center,Normal.deriv_loss,
      PiLp.inner_apply, Fin.sum_univ_two]
    ring

end
end Asymptotics.HuberFaceScore
end

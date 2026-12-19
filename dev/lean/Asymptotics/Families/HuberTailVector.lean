module

public import Asymptotics.Families.HuberTailFDD
public import Asymptotics.Families.RateupFiniteVector
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic

set_option linter.style.header false

/-! # Joint Gaussian likelihood limits over finite sets of Huber cutoffs

The Lyapunov projection theorem gives a Cramér–Wold argument for
unbounded contributions. The Huber application adds back the
normalizing constants to recover the actual likelihood vector.

## Deviations

The location and scale are fixed at standard normal truth.
The shifts are fixed in advance, with no restriction on ties.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
namespace Asymptotics.RareProjection

variable {Ω X ι : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [Fintype ι] [DecidableEq ι]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ ι

theorem vector_limit (sample : IIDSample P ν) (D : ℕ → ι → X → ℝ)
    (h3 : ∀ t, Small ν (fun n ↦ D n t))
    (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (h0 : ∀ n t, (∫ x, D n t x ∂ν) = 0)
    (C : ι → ι → ℝ) (hC : (Matrix.of C).PosSemidef)
    (hc : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n s x*D n t x ∂ν) atTop (𝓝 (C s t))) :
    TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 (fun t ↦ ∑ i ∈ Finset.range n, D n t (sample.obs i w)))
      atTop id (fun _ ↦ P) (multivariateGaussian (0:V) (Matrix.of C)) := by
  let Q := multivariateGaussian (0:V) (Matrix.of C)
  let F (n : ℕ) (w : Ω) : V := WithLp.toLp 2 (fun t ↦ ∑ i ∈ Finset.range n, D n t (sample.obs i w))
  have hFm (n : ℕ) : AEMeasurable (F n) P := by
    apply ((PiLp.continuous_toLp 2 (fun _ : ι ↦ ℝ)).measurable).comp_aemeasurable
    exact AEMeasurable.of_eval fun t ↦ Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((h3 t).meas n).comp_aemeasurable (sample.law i).aemeasurable
  apply TendstoInDistribution.of_inner (X':=id) (P':=Q) aemeasurable_id hFm
  intro a
  let I := ∑ s,∑ t,a s*a t*C s t
  have hIeq : WithLp.ofLp a ⬝ᵥ (Matrix.of C) *ᵥ WithLp.ofLp a=I := by
    simp only [dotProduct, mulVec, of_apply, Finset.mul_sum, I]
    apply Finset.sum_congr rfl
    intro s _
    apply Finset.sum_congr rfl
    intro t _
    ring
  let L : V →L[ℝ] ℝ := innerSL ℝ a
  have hL (x : V) : L x=⟪x,a⟫ := by rw [show L x=⟪a,x⟫ from rfl,real_inner_comm]
  have hG : HasGaussianLaw (fun x : V ↦ ⟪x,a⟫) Q := by
    have H : HasGaussianLaw id Q := IsGaussian.hasGaussianLaw_id
    have he : (fun x : V ↦ ⟪x,a⟫)=L ∘ id := funext fun x ↦ (hL x).symm
    rw [he]
    exact H.map_of_measurable L L.continuous.measurable
  have hproj : Q.map (fun x : V ↦ ⟪x,a⟫)=gaussianReal 0 I.toNNReal := by
    rw [hG.map_eq_gaussianReal]
    have hmean : (∫ x : V, ⟪x,a⟫ ∂Q)=0 := by
      simp_rw [← hL]
      have hh := L.integral_comp_comm (IsGaussian.integrable_id (μ:=Q))
      change (∫ x : V,L x ∂Q)=_ at hh
      rw [hh]
      simp [Q]
    have hv : Var[fun x : V ↦ ⟪x,a⟫;Q]=I := by
      rw [show (fun x : V ↦ ⟪x,a⟫)=(fun x : V ↦ ⟪a,x⟫) from funext fun x ↦ real_inner_comm _ _,
        ← covarianceBilin_self (IsGaussian.memLp_id Q 2 (by norm_num)) a,
        covarianceBilin_multivariateGaussian hC,hIeq]
    rw [hmean,hv]
  have H : TendstoInDistribution (fun n w ↦ ⟪F n w,a⟫) atTop id (fun _ ↦ P)
      (gaussianReal 0 I.toNNReal) := by
    refine (projection sample D h3 h2 h0 C hc (WithLp.ofLp a)).congr
      (fun n ↦ ae_of_all _ fun w ↦ ?_) .rfl
    simp [F,PiLp.inner_apply]
  refine ⟨fun n ↦ (hFm n).inner aemeasurable_const,
    (show Measurable (fun x : V ↦ ⟪x,a⟫) by fun_prop).aemeasurable,?_⟩
  simpa [Q,hproj] using H.tendsto

end Asymptotics.RareProjection

namespace Asymptotics.HuberTail
open LeftHuberNormalMoments LeftHuberNormalNoise UnivariateML.LocScaleHuber
variable {Ω ι : Type*} [MeasurableSpace Ω] [Fintype ι] [DecidableEq ι]
  {P : Measure Ω} [IsProbabilityMeasure P] {b : ℕ → ℝ}

theorem kernel_psd (hb : Base b) (I : Finset ℝ) :
    (Matrix.of (fun s t : I ↦ kernel s t)).PosSemidef :=
  RateupGaussianProcess.kernel_posSemidef_of_moments (noise b) (noise_two b)
    kernel (noise_cov hb) I

theorem finite_vector (hb : Base b) (t : ι → ℝ) (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (fun n ω ↦ WithLp.toLp 2 (fun j ↦ ∑ i ∈ Finset.range n,
        (bump (level b n (t j)) (sample.obs i ω) -
          log (normalizer (level b n (t j)) / sqrt (2*π)))))
      atTop (fun z : EuclideanSpace ℝ ι ↦ z + WithLp.toLp 2 (fun j ↦ -6 * exp (-(t j))))
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.of (fun i j ↦ kernel (t i) (t j)))) := by
  let I := Finset.univ.image t
  let e : ι → I := fun i ↦ ⟨t i,Finset.mem_image_of_mem _ (Finset.mem_univ i)⟩
  have hN := RareProjection.vector_limit sample (fun n i ↦ noise b n (t i))
    (fun i ↦ noise_small hb (t i)) (fun n i ↦ noise_two b n (t i))
    (fun n i ↦ noise_zero b n (t i)) (fun i j ↦ kernel (t i) (t j))
    ((kernel_psd hb I).submatrix e) (fun i j ↦ noise_cov hb (t i) (t j))
  have hD : Tendsto (fun n ↦ WithLp.toLp 2 (fun j ↦ drift b n (t j))) atTop
      (𝓝 (WithLp.toLp 2 (fun j ↦ -6 * exp (-(t j))))) :=
    (PiLp.continuous_toLp 2 (fun _ : ι ↦ ℝ)).continuousAt.tendsto.comp
      (tendsto_pi_nhds.mpr fun j ↦ shift_drift hb (t j))
  have hM : TendstoInMeasure P (fun (n:ℕ) (_:Ω) ↦ WithLp.toLp 2 (fun j ↦ drift b n (t j)))
      atTop (fun _ ↦ WithLp.toLp 2 (fun j ↦ -6 * exp (-(t j)))) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ hD)
  refine (hN.add_of_tendstoInMeasure_const hM (fun _ ↦ aemeasurable_const)).congr
    (fun n ↦ ae_of_all _ fun ω ↦ ?_) .rfl
  ext j
  simp [noise,drift,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  ring

end Asymptotics.HuberTail
end

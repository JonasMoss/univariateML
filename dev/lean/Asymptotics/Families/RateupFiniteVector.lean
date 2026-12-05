module

public import Asymptotics.Families.RateupGaussianProcess
public import Asymptotics.Families.RateupDegenerateProjection
import all Asymptotics.Families.CuspFiniteDimensional
import all Asymptotics.Families.CuspNormalizedContrast
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal
namespace Asymptotics.RateupFiniteVector
open Cusp

variable {Ω X ι : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [Fintype ι] [DecidableEq ι]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ ι

/-- The finite-dimensional Gaussian limit in vector form, including
singular covariance matrices. -/
theorem finite_vector_limit (sample : IIDSample P ν)
    (D : ℕ→ι→X→ℝ) (hm : ∀ n t, Measurable (D n t))
    (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (C : ι→ι→ℝ) (hC : (Matrix.of C).PosSemidef)
    (hc : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n s x*D n t x ∂ν) atTop (𝓝 (C s t)))
    (B : ℕ→ℝ) (hB : Tendsto B atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ t x, |D n t x|≤B n)
    (hnorm : ∀ n t,(∫ x,exp (D n t x) ∂ν)=1) :
    TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 (fun t ↦ ∑ i ∈ Finset.range n,
        (D n t (sample.obs i w)-∫ x,D n t x ∂ν)))
      atTop id (fun _ ↦ P) (multivariateGaussian (0:V) (Matrix.of C)) := by
  let Q := multivariateGaussian (0:V) (Matrix.of C)
  let F (n : ℕ) (w : Ω) : V := WithLp.toLp 2 (fun t ↦ ∑ i ∈ Finset.range n,
    (D n t (sample.obs i w)-∫ x,D n t x ∂ν))
  have hFm (n : ℕ) : AEMeasurable (F n) P := by
    apply ((PiLp.continuous_toLp 2 (fun _ : ι ↦ ℝ)).measurable).comp_aemeasurable
    exact AEMeasurable.of_eval fun t ↦ Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((hm n t).comp_aemeasurable (sample.law i).aemeasurable).sub_const _
  have hC0 (t : ι) : 0≤C t t := ge_of_tendsto (hc t t) (Eventually.of_forall fun n ↦
    mul_nonneg (Nat.cast_nonneg _) (integral_nonneg fun _ ↦ mul_self_nonneg _))
  have hM (t : ι) : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n t x ∂ν) atTop (𝓝 (-C t t/2)) :=
    normalized_row_mean (hC0 t) (fun n ↦ D n t) (fun n ↦ h2 n t)
      (by simpa [pow_two] using hc t t) B hB (hb.mono fun _ h x ↦ h t x) (Eventually.of_forall fun n ↦ hnorm n t)
  apply TendstoInDistribution.of_inner (X':=id) (P':=Q) aemeasurable_id hFm
  intro a
  let I := ∑ s,∑ t,a s*a t*C s t
  have hIeq : WithLp.ofLp a ⬝ᵥ (Matrix.of C) *ᵥ WithLp.ofLp a=I := by
    simp [I,dotProduct,Matrix.mulVec,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro s _
    apply Finset.sum_congr rfl
    intro t _
    ring
  have hI : 0≤I := by
    rw [← hIeq]
    simpa using (Matrix.posSemidef_iff_dotProduct_mulVec.mp hC).2 (WithLp.ofLp a)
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
  let A (n : ℕ) (w : Ω) := ∑ t,a t*(∑ i ∈ Finset.range n,D n t (sample.obs i w))
  let E (n : ℕ) := ∑ t,a t*((n:ℝ)*∫ x,D n t x ∂ν)
  let d := -(∑ t,a t*C t t)/2
  have hE : Tendsto E atTop (𝓝 d) := by
    have H := tendsto_finsetSum Finset.univ (fun t _ ↦ (hM t).const_mul (a t))
    have he : (∑ t,a t*(-C t t/2))=d := by
      unfold d
      rw [← Finset.sum_neg_distrib,Finset.sum_div]
      apply Finset.sum_congr rfl
      intro t _
      ring
    rwa [he] at H
  have hAE : ∀ n w, ⟪F n w,a⟫=A n w-E n := by
    intro n w
    simp [F,A,E,PiLp.inner_apply,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
      mul_sub,mul_comm]
  have hAm (n : ℕ) : AEMeasurable (A n) P :=
    Finset.aemeasurable_fun_sum _ fun t _ ↦ (Finset.aemeasurable_fun_sum _ fun i _ ↦
      (hm n t).comp_aemeasurable (sample.law i).aemeasurable).const_mul _
  have herror : TendstoInMeasure P (fun n (_ : Ω) ↦ -E n) atTop (fun _ ↦ -d) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ hE.neg)
  have hlim : TendstoInDistribution A atTop (fun z : ℝ ↦ z+d)
      (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
    rcases eq_or_lt_of_le hI with h0|hpos
    · have H := RateupDegenerateProjection.finite_projection_degenerate sample D hm h2 C hc B hB hb hnorm a h0.symm rfl
      have Hd : TendstoInDistribution A atTop (fun _ : Ω ↦ d) (fun _ ↦ P) P :=
        H.tendstoInDistribution hAm
      refine ⟨hAm,by fun_prop,?_⟩
      have he : (gaussianReal 0 I.toNNReal).map (fun z : ℝ ↦ z+d) = P.map (fun _ : Ω ↦ d) := by
        rw [← h0,Real.toNNReal_zero,gaussianReal_zero_var,Measure.map_dirac' (by fun_prop),Measure.map_const]
        simp
      have he' : (⟨(gaussianReal 0 I.toNNReal).map (fun z : ℝ ↦ z+d),inferInstance⟩ : ProbabilityMeasure ℝ) =
          ⟨P.map (fun _ : Ω ↦ d),inferInstance⟩ := Subtype.ext he
      rw [he']
      exact Hd.tendsto
    · simpa [A,d,sub_eq_add_neg,neg_div] using finite_projection_gaussian sample D hm h2 C hc B hB hb hnorm a hpos rfl
  have H := hlim.add_of_tendstoInMeasure_const herror (fun _ ↦ aemeasurable_const)
  have H' : TendstoInDistribution (fun n w ↦ ⟪F n w,a⟫) atTop id (fun _ ↦ P) (gaussianReal 0 I.toNNReal) :=
    H.congr (fun n ↦ ae_of_all _ fun w ↦ by change A n w + -E n=⟪F n w,a⟫; rw [hAE,sub_eq_add_neg]) (ae_of_all _ fun z ↦ by simp)
  refine ⟨fun n ↦ ((hFm n).inner aemeasurable_const), (show Measurable (fun x : V ↦ ⟪x,a⟫) by fun_prop).aemeasurable,?_⟩
  simpa [Q,hproj] using H'.tendsto

end Asymptotics.RateupFiniteVector
end

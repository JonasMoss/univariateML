module

public import Asymptotics.Families.RateupJointFunctional
public import Asymptotics.Families.RateupCompactCusp
import all Asymptotics.Families.CuspNormalizedContrast

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.RateupJointContrast
open Cusp
variable {T X Ω : Type*} [MetricSpace T] [CompactSpace T] [DecidableEq T]
  [MeasurableSpace X] [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure X} [IsProbabilityMeasure ν]

/-- All finite linear projections of a local contrast are jointly
Gaussian with the ordinary score, with a vanishing cross block. -/
theorem weighted_projection (sample : IIDSample P ν) (D : ℕ→T→X→ℝ)
    (hm : ∀ n t, Measurable (D n t)) (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (C : T→T→ℝ) (hC : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n s x*D n t x ∂ν) atTop (𝓝 (C s t)))
    (B : ℕ→ℝ) (hB : Tendsto B atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ t x, |D n t x|≤B n)
    (hnorm : ∀ n t,(∫ x,exp (D n t x) ∂ν)=1)
    (S : X→ℝ) (hs : Measurable S) (hS : MemLp S 2 ν) (hS0 : (∫ x,S x ∂ν)=0)
    {I : ℝ} (hI : 0≤I) (hSv : (∫ x,S x^2 ∂ν)=I)
    (hcross : ∀ t, Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*D n t x*S x| ∂ν) atTop (𝓝 0))
    (A : Finset T) (a : A→ℝ) :
    ∃ (J M : ℝ), 0≤J ∧ TendstoInDistribution
      (fun n w ↦ (∑ t : A,a t*(∑ i ∈ Finset.range n,D n t (sample.obs i w)),
        normalizedScore sample S n w)) atTop id (fun _ ↦ P)
      ((gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)) := by
  let F (n : ℕ) (x : X) := ∑ t : A,a t*D n t x
  let J := ∑ s : A,∑ t : A,a s*a t*C s t
  let M := ∑ t : A,a t*(-C t t/2)
  have hFm (n : ℕ) : Measurable (F n) := Finset.measurable_fun_sum _ fun t _ ↦ (hm n t).const_mul _
  have hF2 (n : ℕ) : MemLp (F n) 2 ν := memLp_finsetSum _ fun t _ ↦ (h2 n t).const_mul _
  have hJ (n : ℕ) : (∫ x,F n x^2 ∂ν) =
        ∑ s : A,∑ t : A,a s*a t*(∫ x,D n s x*D n t x ∂ν) := by
    have he (x : X) : F n x^2 = ∑ s : A,∑ t : A,a s*a t*(D n s x*D n t x) := by
      unfold F
      rw [pow_two,Finset.sum_mul]
      apply Finset.sum_congr rfl
      intro s _
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro t _
      ring
    simp_rw [he]
    have hprod (s t : A) : Integrable (fun x ↦ D n s x*D n t x) ν := (h2 n s).integrable_mul (h2 n t)
    rw [integral_finsetSum (Finset.univ : Finset A) (fun s _ ↦ integrable_finsetSum (Finset.univ : Finset A) (fun t _ ↦
      (hprod s t).const_mul (a s*a t)))]
    apply Finset.sum_congr rfl
    intro s _
    rw [integral_finsetSum (Finset.univ : Finset A) (fun t _ ↦ (hprod s t).const_mul (a s*a t))]
    simp_rw [integral_const_mul]
  have hv : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,F n x^2 ∂ν) atTop (𝓝 J) := by
    have H := tendsto_finsetSum Finset.univ (fun s : A ↦ fun _ ↦ tendsto_finsetSum Finset.univ
      (fun t : A ↦ fun _ ↦ (hC s t).const_mul (a s*a t)))
    apply H.congr
    intro n
    rw [hJ,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro s _
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro t _
    ring
  have hJ0 : 0≤J := ge_of_tendsto hv (Eventually.of_forall fun n ↦
    mul_nonneg (Nat.cast_nonneg n) (integral_nonneg fun x ↦ sq_nonneg _))
  have hmean (t : T) : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n t x ∂ν) atTop (𝓝 (-C t t/2)) := by
    have hcc : 0≤C t t := ge_of_tendsto (hC t t) (Eventually.of_forall fun n ↦
      mul_nonneg (Nat.cast_nonneg n) (integral_nonneg fun x ↦ mul_self_nonneg _))
    exact normalized_row_mean hcc (fun n ↦ D n t) (fun n ↦ h2 n t)
      (by simpa [pow_two] using hC t t) B hB (hb.mono fun _ h x ↦ h t x) (Eventually.of_forall fun n ↦ hnorm n t)
  have hM : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,F n x ∂ν) atTop (𝓝 M) := by
    apply (tendsto_finsetSum Finset.univ fun t : A ↦ fun _ ↦ (hmean t).const_mul (a t)).congr
    intro n
    unfold F
    rw [integral_finsetSum (Finset.univ : Finset A) (fun t _ ↦ ((h2 n t).integrable (by norm_num)).const_mul (a t)),Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro t _
    rw [integral_const_mul]
    ring
  have hsmall : ∀ ε>0,∀ᶠ n in atTop,∀ x,|F n x|≤ε := by
    intro ε hε
    let K := ∑ t : A, |a t|
    have hK : 0≤K := Finset.sum_nonneg fun t _ ↦ abs_nonneg _
    filter_upwards [hb,hB.eventually (Iio_mem_nhds (show 0<ε/(K+1) by positivity))] with n hn hn' x
    refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
    simp_rw [abs_mul]
    calc
      _ ≤ ∑ t : A,|a t| *(ε/(K+1)) := Finset.sum_le_sum fun t _ ↦ mul_le_mul_of_nonneg_left ((hn t x).trans hn'.le) (abs_nonneg _)
      _ = K*(ε/(K+1)) := by rw [Finset.sum_mul]
      _ ≤ ε := by rw [← mul_div_assoc]; apply (div_le_iff₀ (by positivity)).mpr; nlinarith
  have hcrossF : Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*F n x*S x| ∂ν) atTop (𝓝 0) := by
    have H := tendsto_finsetSum Finset.univ (fun t : A ↦ fun _ ↦ (hcross t).const_mul |a t|)
    simp only [mul_zero,Finset.sum_const_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
      (Eventually.of_forall fun n ↦ integral_nonneg fun _ ↦ abs_nonneg _)
    apply Eventually.of_forall
    intro n
    have hi (t : A) : Integrable (fun x ↦ |a t| * |sqrt (n:ℝ)*D n t x*S x|) ν :=
      ((((h2 n t).const_mul _).integrable_mul hS).abs).const_mul _
    simp_rw [← integral_const_mul]
    rw [← integral_finsetSum (Finset.univ : Finset A) (fun t _ ↦ hi t)]
    apply integral_mono (((hF2 n).const_mul _).integrable_mul hS).abs
      (integrable_finsetSum _ fun t _ ↦ hi t)
    intro x
    have he : sqrt (n:ℝ)*F n x*S x=∑ t : A,a t*(sqrt (n:ℝ)*D n t x*S x) := by
      unfold F
      rw [Finset.mul_sum,Finset.sum_mul]
      apply Finset.sum_congr rfl
      intro t _
      ring
    change |sqrt (n:ℝ)*F n x*S x|≤∑ t : A,|a t| * |sqrt (n:ℝ)*D n t x*S x|
    rw [he]
    exact (Finset.abs_sum_le_sum_abs _ _).trans_eq (by simp_rw [abs_mul])
  have H := RateupMixedCLT.mixed_raw_clt sample F S hFm hs hF2 hS hS0 hJ0 hI hv hM hSv hcrossF hsmall
  let g (v : EuclideanSpace ℝ (Fin 2)) : ℝ×ℝ := (v 0,v 1)
  have hg : Continuous g := (PiLp.continuous_apply 2 _ 0).prodMk (PiLp.continuous_apply 2 _ 1)
  have H' := H.continuous_comp hg
  let Q := (gaussianReal 0 J.toNNReal).prod (gaussianReal 0 I.toNNReal)
  have H₀ : TendstoInDistribution
      (fun n w ↦ (∑ i ∈ Finset.range n,(F n (sample.obs i w)-∫ x,F n x ∂ν),normalizedScore sample S n w))
      atTop id (fun _ ↦ P) Q := by
    refine ⟨fun n ↦ H'.forall_aemeasurable n,aemeasurable_id,?_⟩
    have he : (⟨Q.map id,inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
      ⟨(multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![J,I])).map g,
        by let := hg.measurable.aemeasurable (μ:=multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![J,I])); infer_instance⟩ := by
      apply Subtype.ext
      change Q.map id = (multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![J,I])).map g
      rw [Measure.map_id,RateupJointFunctional.diagonal_pair J I hJ0 hI]
    rw [he]
    exact H'.tendsto
  let u (n : ℕ) := (n:ℝ)*∫ x,F n x ∂ν
  have hu : TendstoInMeasure P (fun n (_ : Ω) ↦ u n) atTop (fun _ ↦ M) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ hM)
  have H₁ := TendstoInDistribution.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g:=fun z : (ℝ×ℝ)×ℝ ↦ (z.1.1+z.2,z.1.2))
    ((continuous_fst.fst.add continuous_snd).prodMk continuous_fst.snd) H₀ hu (fun _ ↦ aemeasurable_const)
  refine ⟨J,M,hJ0,?_⟩
  have he (n : ℕ) (w : Ω) : ∑ t : A,a t*(∑ i ∈ Finset.range n,D n t (sample.obs i w)) =
      (∑ i ∈ Finset.range n,(F n (sample.obs i w)-∫ x,F n x ∂ν))+u n := by
    simp [F,u,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,Finset.mul_sum]
    exact Finset.sum_comm.symm
  refine ⟨fun n ↦ by simp_rw [he]; exact H₁.forall_aemeasurable n,aemeasurable_id,?_⟩
  have hQ : Q.map (fun z : ℝ×ℝ ↦ (z.1+M,z.2)) =
      (gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal) := by
    change Q.map (Prod.map (fun x ↦ x+M) id) = _
    rw [← Measure.map_prod_map _ _ (by fun_prop) measurable_id,Measure.map_id,
      gaussianReal_map_add_const,zero_add]
  have hq : (⟨((gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)).map id,inferInstance⟩ :
      ProbabilityMeasure (ℝ×ℝ)) = ⟨Q.map (fun z : ℝ×ℝ ↦ (z.1+M,z.2)),by let := (show Measurable (fun z : ℝ×ℝ ↦ (z.1+M,z.2)) by fun_prop).aemeasurable (μ:=Q); infer_instance⟩ := by
    apply Subtype.ext
    change ((gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)).map id = Q.map (fun z : ℝ×ℝ ↦ (z.1+M,z.2))
    rw [Measure.map_id,hQ]
  rw [hq]
  have hh := H₁.tendsto
  simpa only [he,id_eq] using hh

/-- Compact path and ordinary score converge jointly to independent
limits. The path can already include its deterministic drift. -/
theorem joint_contrast_limit (sample : IIDSample P ν) (D : ℕ→T→X→ℝ)
    (hm : ∀ n t, Measurable (D n t)) (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (C : T→T→ℝ) (hC : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n s x*D n t x ∂ν) atTop (𝓝 (C s t)))
    (B : ℕ→ℝ) (hB : Tendsto B atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ t x, |D n t x|≤B n)
    (hnorm : ∀ n t,(∫ x,exp (D n t x) ∂ν)=1)
    (S : X→ℝ) (hs : Measurable S) (hS : MemLp S 2 ν) (hS0 : (∫ x,S x ∂ν)=0)
    {I : ℝ} (hI : 0≤I) (hSv : (∫ x,S x^2 ∂ν)=I)
    (hcross : ∀ t, Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*D n t x*S x| ∂ν) atTop (𝓝 0))
    (G : ℕ→Ω→C(T,ℝ)) (Q : ProbabilityMeasure C(T,ℝ))
    (hG : TendstoInDistribution G atTop id (fun _ ↦ P) (Q : Measure C(T,ℝ)))
    (he : ∀ n w t,G n w t=∑ i ∈ Finset.range n,D n t (sample.obs i w)) :
    TendstoInDistribution (fun n w ↦ (G n w,normalizedScore sample S n w))
      atTop id (fun _ ↦ P) ((Q : Measure C(T,ℝ)).prod (gaussianReal 0 I.toNNReal)) := by
  let N : ProbabilityMeasure ℝ := ⟨gaussianReal 0 I.toNNReal,inferInstance⟩
  have H (A : Finset T) (a : A→ℝ) := weighted_projection sample D hm h2 C hC B hB hb hnorm S hs hS hS0 hI hSv hcross A a
  have hS' : TendstoInDistribution (normalizedScore sample S) atTop id (fun _ ↦ P) (N : Measure ℝ) := by
    obtain ⟨J,M,hJ,h⟩ := H ∅ (fun _ ↦ 0)
    have hh := h.continuous_comp continuous_snd
    refine ⟨hh.forall_aemeasurable,aemeasurable_id,?_⟩
    have heq : (⟨(N : Measure ℝ).map id,inferInstance⟩ : ProbabilityMeasure ℝ) =
        ⟨((gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)).map (Prod.snd ∘ id),
          by let := measurable_snd.aemeasurable (μ:=(gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)); infer_instance⟩ := by
      apply Subtype.ext
      change (N : Measure ℝ).map id = ((gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)).map Prod.snd
      simp [N]
    rw [heq]
    exact hh.tendsto
  apply RateupJointFunctional.joint_functional_limit G _ Q N hG hS'
  intro A a
  obtain ⟨J,M,hJ,h⟩ := H A a
  let f (g : C(T,ℝ)) := ∑ t : A,a t*g t
  have hf : Continuous f := continuous_finsetSum (Finset.univ : Finset A) fun t _ ↦ (continuous_eval_const (t:T)).const_mul _
  have hp := hG.continuous_comp hf
  have hq := h.continuous_comp continuous_fst
  have hq' : TendstoInDistribution (fun n w ↦ f (G n w)) atTop id (fun _ ↦ P) (gaussianReal M J.toNNReal) := by
    refine ⟨fun n ↦ hf.measurable.comp_aemeasurable (hG.forall_aemeasurable n),aemeasurable_id,?_⟩
    have h1 : (⟨(gaussianReal M J.toNNReal).map id,inferInstance⟩ : ProbabilityMeasure ℝ) =
        ⟨((gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)).map (Prod.fst ∘ id),
         by let := measurable_fst.aemeasurable (μ:=(gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)); infer_instance⟩ := by
      apply Subtype.ext
      change (gaussianReal M J.toNNReal).map id = ((gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)).map Prod.fst
      simp
    rw [h1]
    have hh := hq.tendsto
    simpa [f,he,Function.comp_def] using hh
  have hlim : (Q : Measure C(T,ℝ)).map f = gaussianReal M J.toNNReal := by
    have H := tendsto_nhds_unique hp.tendsto hq'.tendsto
    have H' := congrArg (fun m : ProbabilityMeasure ℝ ↦ (m : Measure ℝ)) H
    simpa [Function.comp_def] using H'
  have hp' : ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map (fun z ↦ (f z.1,z.2)) =
      (gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal) := by
    change ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map (Prod.map f id)=_
    rw [← Measure.map_prod_map _ _ hf.measurable measurable_id,hlim,Measure.map_id]
    rfl
  refine ⟨fun n ↦ (hf.measurable.comp_aemeasurable (hG.forall_aemeasurable n)).prodMk (hS'.forall_aemeasurable n),
    (hf.measurable.comp measurable_fst |>.prodMk measurable_snd).aemeasurable,?_⟩
  have h1 : (⟨((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map (fun z ↦ (f z.1,z.2)),by
        let := (hf.measurable.comp measurable_fst |>.prodMk measurable_snd).aemeasurable (μ:=(Q : Measure C(T,ℝ)).prod (N : Measure ℝ)); infer_instance⟩ :
          ProbabilityMeasure (ℝ×ℝ)) =
      ⟨((gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)).map id,inferInstance⟩ := by
    apply Subtype.ext
    change ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map (fun z ↦ (f z.1,z.2)) = ((gaussianReal M J.toNNReal).prod (gaussianReal 0 I.toNNReal)).map id
    rw [hp',Measure.map_id]
  change Tendsto (β:=ProbabilityMeasure (ℝ×ℝ)) _ atTop (𝓝 (⟨((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map (fun z ↦ (f z.1,z.2)),_⟩ : ProbabilityMeasure (ℝ×ℝ)))
  rw [h1]
  have hh := h.tendsto
  simpa [he] using hh


end Asymptotics.RateupJointContrast
end

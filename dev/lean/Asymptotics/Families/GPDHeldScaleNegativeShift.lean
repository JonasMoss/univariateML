module

public import Asymptotics.Families.GPDHeldScaleProfile
public import Asymptotics.Families.GPDLogMajorant
import all Asymptotics.Families.GPDHeldScaleProfile
import all Asymptotics.Families.GPDLogMajorant
import all Asymptotics.Threshold.JumpScale
import all Asymptotics.Endpoint.GPDJointLimit
import all Asymptotics.Inference.Pivot
import all Asymptotics.Threshold.Extreme
import all Asymptotics.Confine.Basic
import all UnivariateML.Family.Endpoint
import all UnivariateML.Family.GPD

set_option linter.style.header false
public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped Matrix InnerProductSpace
open scoped ENNReal
namespace Asymptotics.Endpoint.GPDJoint
open Threshold

/-- A negative-shape profile in the absolute upper-width coordinate. -/
theorem heldScale_negative_logLik {n : ℕ} (x : Fin n→ℝ) {α b : ℝ}
    (hα : 0<α) (hb : 0<b) (hf : ∀ i,x i<b) :
    UnivariateML.GPD.logLik x (1/α) (-1/(α*b)) =
      -(n:ℝ)*Real.log (1/α)+(α*b-1)*logRatioSum x b := by
  have ht : -1/(α*b)≠0 := div_ne_zero (by norm_num) (mul_ne_zero hα.ne' hb.ne')
  have h (i : Fin n) : UnivariateML.GPD.logDensity (1/α) (-1/(α*b)) (x i)=
      -Real.log (1/α)+(α*b-1)*Real.log ((b-x i)/b) := by
    rw [UnivariateML.GPD.logDensity_of_ne_zero ht]
    rw [show 1+(-1/(α*b))*(x i/(1/α))=(b-x i)/b by field_simp; ring]
    field_simp [hα.ne',hb.ne']
    ring
  unfold UnivariateML.GPD.logLik logRatioSum
  simp only [h,Finset.sum_add_distrib,Finset.sum_const,Fintype.card_fin,Finset.card_univ,nsmul_eq_mul,←Finset.mul_sum]
  ring

/-- Exact random-centering contrast decomposition. The endpoint is
shifted together with the minimum, so the singular distances cancel. -/
theorem heldScale_negative_shift_contrast {n : ℕ} (x : Fin n→ℝ) {α b m : ℝ}
    (hα : 0<α) (hb : 0<b) (hbm : 0<b-m) (hm : m<1)
    (hx : ∀ i,x i<1) (hf : ∀ i,x i<b) :
    let y i := x i-m
    (UnivariateML.GPD.logLik y (1/α) (-1/(α*(b-m)))-
      UnivariateML.GPD.logLik y (1/α) (-1/(α*(1-m))))-
      (UnivariateML.GPD.logLik x (1/α) (-1/(α*b))-
        UnivariateML.GPD.logLik x (1/α) (-1/α)) =
      -α*m*(logRatioSum x b-logRatioSum x 1)+
      (n:ℝ)*((α*(b-m)-1)*(Real.log b-Real.log (b-m))-
        (α*(1-m)-1)*(Real.log 1-Real.log (1-m))) := by
  dsimp only
  rw [heldScale_negative_logLik _ hα hbm (fun i ↦ by linarith [hf i]),
    heldScale_negative_logLik _ hα (sub_pos.mpr hm) (fun i ↦ by linarith [hx i]),
    heldScale_negative_logLik x hα hb hf,
    show -1/α= -1/(α*1) by ring,
    heldScale_negative_logLik x hα one_pos hx,
    heldScale_shift_logRatio x hb hbm hf,
    heldScale_shift_logRatio x one_pos (sub_pos.mpr hm) hx]
  ring

/-- Uniform Lipschitz constant for the nonsingular correction from
the normalization term at a shifted width. -/
theorem heldScale_normalization_shift_bound {α b m : ℝ} (hα : 0<α)
    (hm : 0≤m) (hm' : m≤1/4) (hb : b∈Icc (1/2:ℝ) (3/2)) :
    |(α*(b-m)-1)*(Real.log b-Real.log (b-m))-
        (α*(1-m)-1)*(Real.log 1-Real.log (1-m))|≤
      (20*α+8)*m*|b-1| := by
  let K := Icc (1/2:ℝ) (3/2)
  let F (t : ℝ) := (α*(t-m)-1)*(Real.log t-Real.log (t-m))
  have hD (t : ℝ) (ht : t∈K) :
      HasDerivWithinAt F (α*(Real.log t-Real.log (t-m))+
        (α*(t-m)-1)*(t⁻¹-(t-m)⁻¹)) K t := by
    have ht0 : 0<t := by linarith [ht.1]
    have htm : 0<t-m := by linarith [ht.1]
    have h1 := (((hasDerivAt_id t).sub_const m).const_mul α).sub_const 1
    have h2 := ((hasDerivAt_id t).log ht0.ne').sub (((hasDerivAt_id t).sub_const m).log htm.ne')
    convert (h1.mul h2).hasDerivWithinAt using 1
    · funext v; rfl
    · simp [div_eq_mul_inv]
  have hB (t : ℝ) (ht : t∈K) :
      ‖α*(Real.log t-Real.log (t-m))+(α*(t-m)-1)*(t⁻¹-(t-m)⁻¹)‖≤(20*α+8)*m := by
    have ht0 : 0<t := by linarith [ht.1]
    have htm : 0<t-m := by linarith [ht.1]
    have hlog : |Real.log t-Real.log (t-m)|≤4*m := by
      rw [abs_of_nonneg (sub_nonneg.mpr (Real.log_le_log htm (by linarith))),←Real.log_div ht0.ne' htm.ne']
      apply (Real.log_le_sub_one_of_pos (div_pos ht0 htm)).trans
      have he : t/(t-m)-1=m/(t-m) := by field_simp; ring
      rw [he]
      apply (div_le_iff₀ htm).mpr
      have h := mul_le_mul_of_nonneg_left (show (1:ℝ)/4≤t-m by linarith [ht.1]) hm
      nlinarith only [h]
    have hinv : |t⁻¹-(t-m)⁻¹|≤8*m := by
      have h : t⁻¹-(t-m)⁻¹= -m/(t*(t-m)) := by field_simp; ring
      rw [h,abs_div,abs_neg,abs_of_nonneg hm,abs_of_pos (mul_pos ht0 htm)]
      apply (div_le_iff₀ (mul_pos ht0 htm)).mpr
      have h := mul_le_mul (show (1:ℝ)/2≤t from ht.1)
        (show (1:ℝ)/4≤t-m by linarith [ht.1]) (by norm_num) ht0.le
      have h' := mul_le_mul_of_nonneg_left h hm
      nlinarith only [h']
    have hcoef : |α*(t-m)-1|≤2*α+1 := by
      apply (abs_sub _ _).trans
      rw [abs_of_nonneg (mul_nonneg hα.le htm.le),abs_one]
      nlinarith [mul_le_mul_of_nonneg_left (show t-m≤2 by linarith [ht.2]) hα.le]
    rw [Real.norm_eq_abs]
    have h := abs_add_le (α*(Real.log t-Real.log (t-m))) ((α*(t-m)-1)*(t⁻¹-(t-m)⁻¹))
    simp only [abs_mul,abs_of_pos hα] at h
    have H1 := mul_le_mul_of_nonneg_left hlog hα.le
    have H2 := mul_le_mul hcoef hinv (abs_nonneg _) (show 0≤2*α+1 by positivity)
    exact h.trans (by nlinarith only [H1,H2])
  have hK : Convex ℝ K := convex_Icc _ _
  have h := hK.norm_image_sub_le_of_norm_hasDerivWithin_le hD hB
    (show (1:ℝ)∈K from ⟨by norm_num,by norm_num⟩) hb
  simpa [Real.norm_eq_abs,F] using h


theorem heldScale_negative_shift_bound {n : ℕ} (x : Fin n→ℝ) {α b m C : ℝ}
    (hα : 0<α) (hm : 0≤m) (hm' : m≤1/4)
    (hb : b∈Icc (1/2:ℝ) (3/2)) (hx : ∀ i,x i<1)
    (hclear : ∀ i,(1-x i)/2≤b-x i) (hC : 0≤C)
    (hinv : (∑ i,(1-x i)⁻¹)≤(n:ℝ)*C) :
    let y i := x i-m
    |(UnivariateML.GPD.logLik y (1/α) (-1/(α*(b-m)))-
      UnivariateML.GPD.logLik y (1/α) (-1/(α*(1-m))))-
      (UnivariateML.GPD.logLik x (1/α) (-1/(α*b))-
        UnivariateML.GPD.logLik x (1/α) (-1/α))| ≤
      (α*(3*C+3)+20*α+8)*((n:ℝ)*m)*|b-1| := by
  dsimp only
  have hb0 : 0<b := by linarith [hb.1]
  have hbm : 0<b-m := by linarith [hb.1]
  have hf (i : Fin n) : x i<b := by linarith [hclear i,hx i]
  rw [heldScale_negative_shift_contrast x hα hb0 hbm (by linarith) hx hf]
  have hL := logRatioSum_diff_bound x hb0 hf hx
  have hinv' : (∑ i,(b-x i)⁻¹)≤2*((n:ℝ)*C) := by
    apply le_trans _ (mul_le_mul_of_nonneg_left hinv (by norm_num))
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i _
    have H := inv_anti₀ (half_pos (sub_pos.mpr (hx i))) (hclear i)
    exact H.trans_eq (by field_simp)
  have hbi : b⁻¹≤2 := by
    rw [inv_eq_one_div]
    exact (div_le_iff₀ hb0).mpr (by linarith [hb.1])
  have hL' : |logRatioSum x b-logRatioSum x 1|≤|b-1| * ((n:ℝ)*(3*C+3)) := by
    apply hL.trans
    apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
    have H := mul_le_mul_of_nonneg_left hbi (Nat.cast_nonneg n : 0≤(n:ℝ))
    nlinarith only [hinv,hinv',H]
  have hN := heldScale_normalization_shift_bound hα hm hm' hb
  have h := abs_add_le (-α*m*(logRatioSum x b-logRatioSum x 1))
      ((n:ℝ)*((α*(b-m)-1)*(Real.log b-Real.log (b-m))-
        (α*(1-m)-1)*(Real.log 1-Real.log (1-m))))
  simp only [abs_mul,abs_neg,abs_of_nonneg hm,abs_of_pos hα,abs_of_nonneg (Nat.cast_nonneg n : 0≤(n:ℝ))] at h
  have h1 := mul_le_mul_of_nonneg_left hL' (mul_nonneg hα.le hm)
  have h2 := mul_le_mul_of_nonneg_left hN (Nat.cast_nonneg n : 0≤(n:ℝ))
  exact h.trans (by nlinarith only [h1,h2])

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def heldScaleWidthDirection (α : ℝ) : V := Lomax.report (1,α)
noncomputable def heldScaleWidthInfo (α : ℝ) := 2/((α-1)*(α-2))

theorem heldScaleWidthInfo_pos {α : ℝ} (hα : 2<α) : 0<heldScaleWidthInfo α := by
  unfold heldScaleWidthInfo
  exact div_pos (by norm_num) (mul_pos (by linarith) (by linarith))

theorem heldScaleWidthInfo_eq {α : ℝ} (hα : 2<α) :
    ⟪op (negativeInformation α) (heldScaleWidthDirection α),heldScaleWidthDirection α⟫_ℝ =
      heldScaleWidthInfo α := by
  rw [negativeInformation_quadratic]
  simp [heldScaleWidthDirection,Lomax.report,heldScaleWidthInfo]
  field_simp [show α≠0 by linarith,show α-1≠0 by linarith,show α-2≠0 by linarith]
  ring

noncomputable def heldScaleWidthInfluence (α x : ℝ) :=
  (heldScaleWidthInfo α)⁻¹*⟪negativeScore α x,heldScaleWidthDirection α⟫_ℝ

theorem heldScaleWidthInfluence_moments {α : ℝ} (hα : 2<α) :
    Measurable (heldScaleWidthInfluence α) ∧ MemLp (heldScaleWidthInfluence α) 2 (powerBetaLaw α) ∧
      (∫ x,heldScaleWidthInfluence α x ∂powerBetaLaw α)=0 ∧
      Var[heldScaleWidthInfluence α;powerBetaLaw α]=(heldScaleWidthInfo α)⁻¹ := by
  obtain ⟨h2,hm,hv⟩ := negativeScore_projection_moments hα (heldScaleWidthDirection α)
  rw [heldScaleWidthInfo_eq hα] at hv
  refine ⟨?_,h2.const_mul _,?_,?_⟩
  · unfold heldScaleWidthInfluence
    have h := negativeScore_measurable α
    fun_prop
  · unfold heldScaleWidthInfluence
    rw [integral_const_mul,hm,mul_zero]
  · unfold heldScaleWidthInfluence
    rw [variance_const_mul,hv]
    field_simp [(heldScaleWidthInfo_pos hα).ne']


theorem heldScale_negative_majorant_eq {α b x : ℝ} (hα : 0<α) (hb : 0<b)
    (hx : x<1) (hclear : (1-x)/2≤b-x) :
    negativeVUpper (heldScaleWidthDirection α) x (b • heldScaleWidthDirection α)=
      UnivariateML.GPD.logDensity (1/α) (-1/(α*b)) x := by
  have ht : -1/(α*b)≠0 := div_ne_zero (by norm_num) (mul_ne_zero hα.ne' hb.ne')
  have hbx : 0<b-x := (half_pos (sub_pos.mpr hx)).trans_le hclear
  rw [UnivariateML.GPD.logDensity_of_ne_zero ht,
    show 1+(-1/(α*b))*(x/(1/α))=(b-x)/b by field_simp; ring]
  unfold negativeVUpper negativeUpper
  have he : Lomax.toPair (b • heldScaleWidthDirection α)=(b,α*b) := by
    simp [heldScaleWidthDirection,Lomax.report,Lomax.toPair,PiLp.smul_apply,smul_eq_mul]
    ring
  rw [he,upperLogGap_eq hclear,Real.log_mul hα.ne' hb.ne',
    Real.log_div hbx.ne' hb.ne',Real.log_div (by norm_num) hα.ne',Real.log_one]
  field_simp [hα.ne',hb.ne']
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem heldScaleWidthInfluence_clt {α : ℝ} (hα : 2<α) (s : IIDSample P (powerBetaLaw α)) :
    TendstoInDistribution (normalizedScore s (heldScaleWidthInfluence α))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((heldScaleWidthInfo α)⁻¹).toNNReal) := by
  obtain ⟨hg,h2,hm,hv⟩ := heldScaleWidthInfluence_moments hα
  let g := heldScaleWidthInfluence α
  let Y i ω := g (s.obs i ω)
  have hmean : (∫ ω,Y 0 ω ∂P)=0 := ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hvar : Var[Y 0;P]=(heldScaleWidthInfo α)⁻¹ := by
    change Var[g∘s.obs 0;P]=_
    rw [←variance_map hg.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq,hv]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[Y 0;P].toNNReal)
      (gaussianReal 0 ((heldScaleWidthInfo α)⁻¹).toNNReal) :=
    ⟨measurable_id.aemeasurable,by simp [hvar]⟩
  have H := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ g) (fun _ ↦ hg)) (fun i ↦ (s.identDistrib i 0).comp hg)
  change TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹*
    (∑ i∈Finset.range n,Y i ω-(n:ℝ)*(∫ ω,Y 0 ω ∂P))) atTop id (fun _ ↦ P) _ at H
  rw [hmean] at H
  refine H.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,Y,g,smul_eq_mul]

theorem heldScale_negative_local_contrast {α : ℝ} (hα : 2<α) (s : IIDSample P (powerBetaLaw α))
    {ρ ε : ℝ} (hρ : 0<ρ) (hε : 0≤ε)
    (hsub : Metric.closedBall (heldScaleWidthDirection α) ρ⊆negativeVectorDomain)
    {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i∈Finset.range n,s.obs i ω<1)
    (hcurv : ∀ q∈Metric.closedBall (heldScaleWidthDirection α) ρ,∀ h : V,
        |empiricalMean s (fun k ↦ negativeVH (heldScaleWidthDirection α) k q h) n ω+
          ⟪op (negativeInformation α) h,h⟫_ℝ|≤ε*‖h‖^2)
    {b u : ℝ} (hb : b=1+u/Real.sqrt n) (hb0 : 0<b)
    (hbball : b • heldScaleWidthDirection α∈Metric.closedBall (heldScaleWidthDirection α) ρ)
    (hclear : ∀ i : Fin n,(1-s.obs i ω)/2≤b-s.obs i ω) :
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    |UnivariateML.GPD.logLik x (1/α) (-1/(α*b))-
      UnivariateML.GPD.logLik x (1/α) (-1/α)-
      (heldScaleWidthInfo α*(normalizedScore s (heldScaleWidthInfluence α) n ω)*u-
        heldScaleWidthInfo α*u^2/2)|≤ε*u^2*‖heldScaleWidthDirection α‖^2 := by
  dsimp only
  let p := heldScaleWidthDirection α
  have hp : p 0=1 ∧ 2<p 1 := ⟨rfl,hα⟩
  have H := negative_vector_relative_expansion (p:=p) hp s hρ hε hsub hn ω hobs hcurv
    (b • p) hbball
  dsimp only at H
  let r := Real.sqrt n
  have hr : 0<r := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have ha : r • (b • p-p)=u • p := by
    rw [show b • p-p=(b-1) • p by rw [sub_smul,one_smul],smul_smul,hb]
    rw [show r*(1+u/Real.sqrt n-1)=u by dsimp [r]; field_simp; ring]
  -- keep p unchanged in the sample contrast
  have ha' : Real.sqrt n • (b • p-p)=u • p := ha
  rw [ha'] at H
  have hquad : ⟪op (negativeInformation α) (u • p),u • p⟫_ℝ=heldScaleWidthInfo α*u^2 := by
    rw [map_smul,real_inner_smul_left,real_inner_smul_right,heldScaleWidthInfo_eq hα]
    ring
  have hscore : ⟪normalizedScore s (negativeScore α) n ω,u • p⟫_ℝ=
      heldScaleWidthInfo α*normalizedScore s (heldScaleWidthInfluence α) n ω*u := by
    unfold normalizedScore heldScaleWidthInfluence
    rw [real_inner_smul_left,real_inner_smul_right,sum_inner,smul_eq_mul,←Finset.mul_sum]
    field_simp [(heldScaleWidthInfo_pos hα).ne']
    rfl
  have hlik (v : ℝ) (hv : 0<v) (hc : ∀ i : Fin n,(1-s.obs i ω)/2≤v-s.obs i ω) :
      sampleLogLikelihood s (negativeVUpper p) n ω (v • p)=
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω) (1/α) (-1/(α*v)) := by
    unfold sampleLogLikelihood UnivariateML.GPD.logLik
    rw [←Fin.sum_univ_eq_sum_range]
    exact Finset.sum_congr rfl fun i _ ↦ heldScale_negative_majorant_eq (by linarith : 0<α)
      hv (hobs i (Finset.mem_range.mpr i.isLt)) (hc i)
  have h0 := hlik 1 one_pos (fun i ↦ by linarith [hobs i (Finset.mem_range.mpr i.isLt)])
  rw [one_smul,mul_one] at h0
  change |(sampleLogLikelihood s (negativeVUpper p) n ω p-
      sampleLogLikelihood s (negativeVUpper p) n ω (b • p))-
      (⟪op (negativeInformation α) (u • p),u • p⟫_ℝ/2-
        ⟪normalizedScore s (negativeScore α) n ω,u • p⟫_ℝ)|≤ε*‖u • p‖^2 at H
  rw [h0,hlik b hb0 hclear,hquad,hscore,norm_smul,Real.norm_eq_abs,mul_pow,sq_abs] at H
  rw [←abs_neg]
  convert H using 1 <;> ring


theorem heldScale_negative_quadratic_bracket {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    {α m Z τ J R ξ : ℝ} (hα : 0<α) (hτ : 0<τ) (hJ : 0<J)
    (hR : |Z|+τ≤R) {j : Fin n} (hj : 1/α<x j-m)
    (hξ : ξ∈UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) (1/α))
    (hm : IsMaxOn (UnivariateML.GPD.logLik (fun i ↦ x i-m) (1/α))
      (UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) (1/α)) ξ)
    (hdom : ∀ u,|u|≤R → 0<1+u/Real.sqrt n-m ∧
      -1/(α*(1+u/Real.sqrt n-m))∈UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) (1/α))
    (hLAN : ∀ u,|u|≤R →
      |UnivariateML.GPD.logLik (fun i ↦ x i-m) (1/α) (-1/(α*(1+u/Real.sqrt n-m)))-
        UnivariateML.GPD.logLik (fun i ↦ x i-m) (1/α) (-1/(α*(1-m)))-
          (J*Z*u-J*u^2/2)|<J*τ^2/4) :
    ξ<0 ∧ |Real.sqrt n*(-(1/α)/ξ+m-1)-Z|<τ := by
  let r := Real.sqrt n
  have hr : 0<r := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let y i := x i-m
  let b (u : ℝ) := 1+u/r-m
  let t u := -1/(α*b u)
  have ha : |Z-τ|≤R := (abs_sub _ _).trans (by rw [abs_of_pos hτ]; exact hR)
  have hb : |Z|≤R := by linarith
  have hc : |Z+τ|≤R := (abs_add_le _ _).trans (by rw [abs_of_pos hτ]; exact hR)
  have hmono (v w : ℝ) (hv : |v|≤R) (hw : |w|≤R) (hvw : v<w) : t v<t w := by
    have hv0 : 0<b v := (hdom v hv).1
    have hw0 : 0<b w := (hdom w hw).1
    have hbw : b v<b w := by
      have h := (div_lt_div_iff_of_pos_right hr).mpr hvw
      dsimp [b]; linarith
    have h := one_div_lt_one_div_of_lt (mul_pos hα hv0) (mul_lt_mul_of_pos_left hbw hα)
    dsimp [t]; rw [neg_div,neg_div]; exact neg_lt_neg h
  have hab : t (Z-τ)<t Z := hmono _ _ ha hb (by linarith)
  have hbc : t Z<t (Z+τ) := hmono _ _ hb hc (by linarith)
  have hLa := (abs_lt.mp (hLAN (Z-τ) ha)).2
  have hLb := (abs_lt.mp (hLAN Z hb)).1
  have hLc := (abs_lt.mp (hLAN (Z+τ) hc)).2
  have h1 : UnivariateML.GPD.logLik y (1/α) (t (Z-τ))<UnivariateML.GPD.logLik y (1/α) (t Z) := by
    change UnivariateML.GPD.logLik y (1/α) (t (Z-τ))-UnivariateML.GPD.logLik y (1/α) (-1/(α*(1-m)))-
      (J*Z*(Z-τ)-J*(Z-τ)^2/2)<J*τ^2/4 at hLa
    change -(J*τ^2/4)<UnivariateML.GPD.logLik y (1/α) (t Z)-UnivariateML.GPD.logLik y (1/α) (-1/(α*(1-m)))-
      (J*Z*Z-J*Z^2/2) at hLb
    nlinarith only [hLa,hLb]
  have h2 : UnivariateML.GPD.logLik y (1/α) (t (Z+τ))<UnivariateML.GPD.logLik y (1/α) (t Z) := by
    change UnivariateML.GPD.logLik y (1/α) (t (Z+τ))-UnivariateML.GPD.logLik y (1/α) (-1/(α*(1-m)))-
      (J*Z*(Z+τ)-J*(Z+τ)^2/2)<J*τ^2/4 at hLc
    nlinarith only [hLc,hLb]
  have hl := (heldScale_shape_bracket y (one_div_pos.mpr hα) hj hab
    (hdom _ ha).2 (hdom _ hb).2 hξ hm).1 h1
  have hu := (heldScale_shape_bracket y (one_div_pos.mpr hα) hj hbc
    (hdom _ hb).2 (hdom _ hc).2 hξ hm).2 h2
  have hξ0 : ξ<0 := hu.trans (div_neg_of_neg_of_pos (by norm_num) (mul_pos hα (hdom _ hc).1))
  have hlow : b (Z-τ)< -(1/α)/ξ := by
    have h := (div_lt_iff₀ (mul_pos hα (hdom _ ha).1)).mp hl
    have h' := (lt_div_iff₀ hα).mpr (show b (Z-τ)*(-ξ)*α<1 by nlinarith only [h])
    rw [show -(1/α)/ξ=(1/α)/(-ξ) by ring]
    exact (lt_div_iff₀ (neg_pos.mpr hξ0)).mpr h'
  have hhigh : -(1/α)/ξ<b (Z+τ) := by
    have h := (lt_div_iff₀ (mul_pos hα (hdom _ hc).1)).mp hu
    have h' := (div_lt_iff₀ hα).mpr (show 1<b (Z+τ)*(-ξ)*α by nlinarith only [h])
    rw [show -(1/α)/ξ=(1/α)/(-ξ) by ring]
    exact (div_lt_iff₀ (neg_pos.mpr hξ0)).mpr h'
  refine ⟨hξ0,?_⟩
  rw [abs_lt]
  have h1 := (div_lt_iff₀ hr).mp (show (Z-τ)/r< -(1/α)/ξ+m-1 by dsimp [b] at hlow; linarith)
  have h2 := (lt_div_iff₀ hr).mp (show -(1/α)/ξ+m-1<(Z+τ)/r by dsimp [b] at hhigh; linarith)
  exact ⟨by nlinarith only [h1],by nlinarith only [h2]⟩


noncomputable def heldScaleAbsoluteWidth (α : ℝ) (M X : EstimatorSequence Ω ℝ) : EstimatorSequence Ω ℝ where
  estimate n ω := -(1/α)/X.estimate n ω+M.estimate n ω
  measurable_estimate n := (measurable_const.div (X.measurable_estimate n)).add (M.measurable_estimate n)

theorem heldScaleNegative_span {α : ℝ} (hα : 2<α) (s : IIDSample P (powerBetaLaw α)) :
    Tendsto (fun n ↦ P {ω | ¬1/α<sampleMax s n ω-sampleMin s n ω}) atTop (𝓝 0) := by
  let := powerBetaLaw_probability (show 0<α by linarith)
  have hscale : 0<1/α := one_div_pos.mpr (by linarith)
  have hscale' : 1/α<1 := (div_lt_iff₀ (show 0<α by linarith)).mpr (by linarith)
  let A := (1-1/α)/4
  let B := 1-A
  have hA : 0<A := by dsimp [A]; linarith
  have hA1 : A<1 := by dsimp [A]; linarith
  have hB : 0<B := by dsimp [B]; linarith
  have hB1 : B<1 := by dsimp [B]; linarith
  have hAμ : 0<(powerBetaLaw α).real (Iic A) := by
    rw [←cdf_eq_real,lower_tail_cdf (show 1<α by linarith) hA hA1,sub_pos]
    simpa using Real.rpow_lt_rpow (show 0≤1-A by linarith) (show 1-A<1 by linarith) (show 0<α by linarith)
  have hBμ : 0<(powerBetaLaw α).real (Ioi B) := by
    rw [←compl_Iic,probReal_compl_eq_one_sub measurableSet_Iic,←cdf_eq_real,
      lower_tail_cdf (show 1<α by linarith) hB hB1,sub_sub_cancel]
    exact Real.rpow_pos_of_pos (by linarith) _
  let G n := {ω | 1/α<sampleMax s n ω-sampleMin s n ω}
  change Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0)
  apply nullEvent_failure
  · intro n
    have hmax : AEMeasurable (sampleMax s n) P := by unfold sampleMax; exact (aemeasurable_sampleMin (reflectedSample s) n).neg
    exact nullMeasurableSet_lt aemeasurable_const (hmax.sub (aemeasurable_sampleMin s n))
  · exact heldScale_span_eventually s hAμ
      (hBμ.trans_le (measureReal_mono Ioi_subset_Ici_self)) (by dsimp [A,B]; linarith)

theorem heldScaleNegative_inverse_control {α : ℝ} (hα : 2<α) (s : IIDSample P (powerBetaLaw α)) :
    ∃ C>0,Tendsto (fun n ↦ P {ω | C<empiricalMean s (fun x ↦ (1-x)⁻¹) n ω}) atTop (𝓝 0) := by
  let C := α/(α-1)+1
  have hC : 0<C := by
    dsimp [C]
    have ha : 0<α-1 := by linarith
    exact add_pos (div_pos (by linarith) ha) one_pos
  refine ⟨C,hC,?_⟩
  have he : (fun n ↦ P {ω | C<empiricalMean s (fun x ↦ (1-x)⁻¹) n ω}) =
      fun n ↦ P {ω | empiricalMean s (fun x ↦ (1-x)⁻¹) n ω≤C}ᶜ := by
    funext n; congr 1; ext ω; simp
  rw [he]
  apply nullEvent_failure
  · intro n
    unfold empiricalMean
    simp only [smul_eq_mul]
    exact nullMeasurableSet_le
      ((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
        (aemeasurable_const.sub (s.law i).aemeasurable).inv).const_mul (n:ℝ)⁻¹) aemeasurable_const
  · have h := s.empiricalMean_tendsto_ae (by fun_prop : Measurable (fun x : ℝ ↦ (1-x)⁻¹))
      (truth_inverse_integrable (by linarith : 1<α))
    rw [truth_inverse_mean (by linarith : 1<α)] at h
    filter_upwards [h] with ω hw
    exact (hw.eventually (Iio_mem_nhds (show α/(α-1)<C by dsimp [C]; linarith))).mono fun _ h ↦ h.le

set_option maxHeartbeats 600000 in
theorem heldScaleNegative_width_linearization {α : ℝ} (hα : 2<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    TendstoInMeasure P (fun n ω ↦ rootNError (heldScaleAbsoluteWidth α M X).estimate 1 n ω-
      normalizedScore s (heldScaleWidthInfluence α) n ω) atTop (fun _ ↦ 0) := by
  let := powerBetaLaw_probability (show 0<α by linarith)
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  have ha : 0<α := by linarith
  have hscale : 0<1/α := one_div_pos.mpr ha
  let J := heldScaleWidthInfo α
  have hJ : 0<J := heldScaleWidthInfo_pos hα
  let p := heldScaleWidthDirection α
  have hp : p 0=1 ∧ 2<p 1 := ⟨rfl,hα⟩
  have hpn : 0<‖p‖ := by
    apply norm_pos_iff.mpr
    intro h
    have hh := congrArg (fun q : V ↦ q 0) h
    change (1:ℝ)=0 at hh
    norm_num at hh
  let Z := normalizedScore s (heldScaleWidthInfluence α)
  have hZ := boundedInProbability_of_limit (heldScaleWidthInfluence_clt hα s)
  have hmT := boundedInProbability_of_limit (sample_min_limit (by linarith : 1<α) s)
  have hobs : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω ∧ s.obs i ω<1 :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ 0<x ∧ x<1) (by fun_prop)).mpr
      (powerBetaLaw_support ha)
  have hspan := heldScaleNegative_span hα s
  obtain ⟨C,hC,hCtail⟩ := heldScaleNegative_inverse_control hα s
  rw [tendstoInMeasure_iff_norm]
  intro τ hτ
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.half_pos hη.ne'
  have hη4 : 0<(η/2)/2 := ENNReal.half_pos hη2.ne'
  have hη8 : 0<((η/2)/2)/2 := ENNReal.half_pos hη4.ne'
  obtain ⟨R0,hR0,hRt⟩ := hZ ((η/2)/2) hη4
  obtain ⟨T,hT,hTt⟩ := hmT ((η/2)/2) hη4
  let R := R0+τ
  have hR : 0<R := by dsimp [R]; linarith
  let e := J*τ^2/(8*R^2*‖p‖^2)
  have he : 0<e := by dsimp [e]; positivity
  obtain ⟨ρ,hρ,hsub,G,hG,hcurv⟩ :=
    negative_vector_curvature_lln (p:=p) hp s he
  have hF := Asymptotics.Endpoint.regular_feasibility hα s (-(2*R+1))
  have hF' : Tendsto (fun n : ℕ ↦ P {w | ¬∀ i : Fin n,
      s.obs i w < 1+(-(2*R+1))/Real.sqrt (n:ℝ)}) atTop (𝓝 0) := by
    have hh := ENNReal.continuous_ofReal.continuousAt.tendsto.comp hF
    simpa [Asymptotics.Endpoint.regularRate,Function.comp_def,measureReal_def,
      ENNReal.ofReal_toReal (measure_ne_top _ _)] using hh
  let K := α*(3*C+3)+20*α+8
  have hK : 0<K := by dsimp [K]; positivity
  let D := K*T*R
  have hD : 0≤D := by dsimp [D]; positivity
  let γ := (1-1/α)/4
  have hγ : 0<γ := by
    have h := (div_lt_iff₀ ha).mpr (show (1:ℝ)<1*α by linarith)
    dsimp [γ]; linarith
  have hγ' : γ≤1/4 := by dsimp [γ]; linarith
  have hr := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hlarge : ∀ᶠ n : ℕ in atTop,0<n ∧ R/Real.sqrt n≤γ ∧
      R/Real.sqrt n*‖p‖≤ρ ∧ T/(n:ℝ)≤γ ∧ D/Real.sqrt n<J*τ^2/8 := by
    have h1 : Tendsto (fun n : ℕ ↦ (R:ℝ)/Real.sqrt n) atTop (𝓝 0) := by
      have h := hr.inv_tendsto_atTop.const_mul R
      rw [mul_zero] at h
      exact h.congr (fun n ↦ by rw [div_eq_mul_inv]; rfl)
    have h2 : Tendsto (fun n : ℕ ↦ R/Real.sqrt n*‖p‖) atTop (𝓝 0) := by simpa using h1.mul_const ‖p‖
    have h3 : Tendsto (fun n : ℕ ↦ T/(n:ℝ)) atTop (𝓝 0) := by
      have h := (tendsto_natCast_atTop_atTop (R:=ℝ)).inv_tendsto_atTop.const_mul T
      rw [mul_zero] at h
      exact h.congr (fun n ↦ by rw [div_eq_mul_inv]; rfl)
    have h4 : Tendsto (fun n : ℕ ↦ D/Real.sqrt n) atTop (𝓝 0) := by
      have h := hr.inv_tendsto_atTop.const_mul D
      rw [mul_zero] at h
      exact h.congr (fun n ↦ by rw [div_eq_mul_inv]; rfl)
    filter_upwards [eventually_gt_atTop (0:ℕ),h1.eventually (Iio_mem_nhds hγ),
      h2.eventually (Iio_mem_nhds hρ),h3.eventually (Iio_mem_nhds hγ),
      h4.eventually (Iio_mem_nhds (show 0<J*τ^2/8 by positivity))] with n hn h1' h2' h3' h4'
    exact ⟨hn,h1'.le,h2'.le,h3'.le,h4'⟩
  filter_upwards [hlarge,hRt,hTt,hspan.eventually (Iio_mem_nhds hη8),
    hCtail.eventually (Iio_mem_nhds hη8),hG.eventually (Iio_mem_nhds hη8),
    hF'.eventually (Iio_mem_nhds hη8)] with n hn hRt hTt hspan' hC' hG' hF''
  obtain ⟨hn0,hrγ,hrρ,hTγ,hD'⟩ := hn
  let B1 := {ω | R0<‖Z n ω‖}
  let B2 := {ω | T<‖(n:ℝ)*sampleMin s n ω‖}
  let B3 := {ω | ¬1/α<sampleMax s n ω-sampleMin s n ω}
  let B4 := {ω | C<empiricalMean s (fun x ↦ (1-x)⁻¹) n ω}
  let B5 := (G n)ᶜ
  let B6 := {w | ¬∀ i : Fin n,s.obs i w<1+(-(2*R+1))/Real.sqrt (n:ℝ)}
  have hsub_bad : {ω | τ≤‖rootNError (heldScaleAbsoluteWidth α M X).estimate 1 n ω-Z n ω-0‖} ≤ᵐ[P]
      (B1∪B2)∪((B3∪B4)∪(B5∪B6)) := by
    filter_upwards [hm n hn0,hobs] with ω hf hx
    intro hfail
    by_contra hbad
    have hg : ω∉B1 ∧ ω∉B2 ∧ ω∉B3 ∧ ω∉B4 ∧ ω∉B5 ∧ ω∉B6 := by
      simpa only [mem_union,not_or,and_assoc] using hbad
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    let m := sampleMin s n ω
    let y i := x i-m
    have hm' : m=UnivariateML.Endpoint.sampleMin hn0 x := sampleMin_eq_fin s hn0 ω
    have hmin (i : Fin n) : m≤x i := by rw [hm']; exact (UnivariateML.Endpoint.min_spec hn0 x).1 i
    have hm0 : 0≤m := by
      obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn0 x).2
      rw [hm',←hi]; exact (hx i).1.le
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
    have hrn : 0<Real.sqrt n := Real.sqrt_pos.mpr hn'
    have hT' : (n:ℝ)*m≤T := by
      have h := le_of_not_gt (show ¬T<‖(n:ℝ)*sampleMin s n ω‖ from hg.2.1)
      simpa [m,Real.norm_eq_abs,abs_of_nonneg hm0] using h
    have hmγ : m≤γ := ((le_div_iff₀ hn').mpr (by simpa [mul_comm] using hT')).trans hTγ
    have hss : 1/α<sampleMax s n ω-m := not_not.mp hg.2.2.1
    have hfit := heldScale_min_profile hn0 hscale s ω hss hf.1 hf.2
    obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.max_spec hn0 x).2
    have hj' : 1/α<y j := by dsimp [y]; rw [hj,←sampleMax_eq_fin s hn0 ω]; exact hss
    have hV : (∑ i : Fin n,(1-x i)⁻¹)≤(n:ℝ)*C := by
      have hh := le_of_not_gt (show ¬C<empiricalMean s (fun x ↦ (1-x)⁻¹) n ω from hg.2.2.2.1)
      unfold empiricalMean at hh
      rw [smul_eq_mul,←Fin.sum_univ_eq_sum_range] at hh
      exact (inv_mul_le_iff₀ hn').mp hh
    have hGood : ω∈G n := not_not.mp hg.2.2.2.2.1
    have hObs : ∀ i : Fin n,x i<1+(-(2*R+1))/Real.sqrt (n:ℝ) := not_not.mp hg.2.2.2.2.2
    have hZR : |Z n ω|+τ≤R := add_le_add_left (le_of_not_gt hg.1) τ
    have htrial (u : ℝ) (hu : |u|≤R) :
        let b := 1+u/Real.sqrt n
        b∈Icc (1/2:ℝ) (3/2) ∧ 0<b-m ∧ 1<α*(b-m) ∧
        b • p∈Metric.closedBall p ρ ∧ ∀ i : Fin n,(1-x i)/2≤b-x i := by
      dsimp only
      have hδ : |u/Real.sqrt n|≤γ := by
        rw [abs_div,abs_of_pos hrn]
        exact (div_le_div_of_nonneg_right hu hrn.le).trans hrγ
      have hδ' := abs_le.mp hδ
      have hb1 : 1/α<1+u/Real.sqrt n-m := by dsimp [γ] at *; linarith
      refine ⟨⟨by linarith,by linarith⟩,hscale.trans hb1,
        (by simpa only [mul_comm] using (div_lt_iff₀ ha).mp hb1),?_,?_⟩
      · rw [Metric.mem_closedBall,dist_eq_norm,
          show (1+u/Real.sqrt n) • p-p=(u/Real.sqrt n) • p by rw [add_smul,one_smul,add_sub_cancel_left],
          norm_smul,Real.norm_eq_abs,abs_div,abs_of_pos hrn]
        exact (mul_le_mul_of_nonneg_right (div_le_div_of_nonneg_right hu hrn.le) (norm_nonneg _)).trans hrρ
      · intro i
        have h := (div_le_div_iff_of_pos_right hrn).mpr ((neg_le_neg hu).trans (neg_abs_le u))
        have hi := hObs i
        rw [neg_div,add_div,mul_comm 2 R,mul_div_assoc] at hi
        rw [neg_div] at h
        have hpos : 0<1/Real.sqrt n := one_div_pos.mpr hrn
        rw [show R*(2/Real.sqrt n)=2*(R/Real.sqrt n) by ring] at hi
        linarith only [h,hi,hpos]
    have hdom (u : ℝ) (hu : |u|≤R) : 0<1+u/Real.sqrt n-m ∧
        -1/(α*(1+u/Real.sqrt n-m))∈UnivariateML.LocScaleGPD.shapeDomain y (1/α) := by
      have hh := htrial u hu
      exact ⟨hh.2.1,heldScale_negative_trial_mem x ha hh.2.1 hh.2.2.1 hmin
        (fun i ↦ by linarith [hh.2.2.2.2 i,(hx i).2])⟩
    have hLAN (u : ℝ) (hu : |u|≤R) :
        |UnivariateML.GPD.logLik y (1/α) (-1/(α*(1+u/Real.sqrt n-m)))-
        UnivariateML.GPD.logLik y (1/α) (-1/(α*(1-m)))-
          (J*Z n ω*u-J*u^2/2)|<J*τ^2/4 := by
      let b := 1+u/Real.sqrt n
      have hh := htrial u hu
      have hb0 : 0<b := by have h := hh.1.1; dsimp [b]; linarith
      have hU := heldScale_negative_local_contrast hα s hρ he.le hsub hn0 ω
        (fun i _ ↦ (hx i).2) (hcurv n ω hGood).2 rfl hb0 hh.2.2.2.1 hh.2.2.2.2
      have hshiftC := heldScale_negative_shift_bound x ha hm0 (hmγ.trans hγ') hh.1
        (fun i ↦ (hx i).2) hh.2.2.2.2 (show 0<C by exact hC).le hV
      have hC' : K*((n:ℝ)*m)*|b-1|≤D/Real.sqrt n := by
        have heq : b-1=u/Real.sqrt n := by dsimp [b]; ring
        rw [heq,abs_div,abs_of_pos hrn]
        apply (mul_le_mul (mul_le_mul_of_nonneg_left hT' hK.le)
          (div_le_div_of_nonneg_right hu hrn.le) (div_nonneg (abs_nonneg _) hrn.le) (by positivity : 0≤K*T)).trans_eq
        dsimp [D]; ring
      have hU' : e*u^2*‖p‖^2≤J*τ^2/8 := by
        have hu2 : u^2≤R^2 := by rw [←sq_abs]; exact pow_le_pow_left₀ (abs_nonneg _) hu 2
        calc
          _ ≤ e*R^2*‖p‖^2 := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hu2 he.le) (sq_nonneg _)
          _ = _ := by dsimp [e]; field_simp
      have htri := abs_add_le
        ((UnivariateML.GPD.logLik y (1/α) (-1/(α*(b-m)))-
          UnivariateML.GPD.logLik y (1/α) (-1/(α*(1-m))))-
          (UnivariateML.GPD.logLik x (1/α) (-1/(α*b))-
            UnivariateML.GPD.logLik x (1/α) (-1/α)))
        (UnivariateML.GPD.logLik x (1/α) (-1/(α*b))-
          UnivariateML.GPD.logLik x (1/α) (-1/α)-(J*Z n ω*u-J*u^2/2))
      rw [show _ + _ = UnivariateML.GPD.logLik y (1/α) (-1/(α*(b-m)))-
          UnivariateML.GPD.logLik y (1/α) (-1/(α*(1-m)))-(J*Z n ω*u-J*u^2/2) by ring] at htri
      exact htri.trans_lt (by linarith only [hU.trans hU',hshiftC.trans hC',hD'])
    have h := heldScale_negative_quadratic_bracket hn0 x ha hτ hJ hZR hj'
      hfit.2.2.1 hfit.2.2.2 hdom hLAN
    exact (not_lt_of_ge hfail) (by simpa [rootNError,heldScaleAbsoluteWidth,hfit.1,m,Real.norm_eq_abs] using h.2)
  apply (measure_mono_ae hsub_bad).trans
  apply (measure_union_le _ _).trans
  have h12 := (measure_union_le (μ:=P) B1 B2).trans (add_le_add hRt.le hTt.le)
  have h34 := (measure_union_le (μ:=P) B3 B4).trans (add_le_add hspan'.le hC'.le)
  have h56 := (measure_union_le (μ:=P) B5 B6).trans (add_le_add hG'.le hF''.le)
  have h3456 := (measure_union_le (μ:=P) (B3∪B4) (B5∪B6)).trans (add_le_add h34 h56)
  simpa only [ENNReal.add_halves] using add_le_add h12 h3456


theorem heldScaleNegative_width_joint {α : ℝ} (hα : 2<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,
      rootNError (heldScaleAbsoluteWidth α M X).estimate 1 n ω))
      atTop id (fun _ ↦ P) ((expMeasure α).prod (gaussianReal 0 ((heldScaleWidthInfo α)⁻¹).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  obtain ⟨hg,h2,hmean,hvar⟩ := heldScaleWidthInfluence_moments hα
  have hlin : HasDerivAt (fun t : ℝ ↦ 1-t) (-1) 0 := by
    simpa [Pi.sub_def,id] using (hasDerivAt_const (0:ℝ) (1:ℝ)).sub (hasDerivAt_id 0)
  have hd : HasDerivAt (fun t : ℝ ↦ 1-(1-t)^α) α 0 := by
    have hpow : HasDerivAt (fun x : ℝ ↦ x^α) (α*1^(α-1)) ((fun t : ℝ ↦ 1-t) 0) := by
      simpa using Real.hasDerivAt_rpow_const (x:=(1:ℝ)) (p:=α) (Or.inl one_ne_zero)
    have h := hpow.comp 0 hlin
    simpa [Function.comp_def,Pi.sub_def] using (hasDerivAt_const (0:ℝ) (1:ℝ)).sub h
  have hSlope : Tendsto (fun t : ℝ ↦ cdf (powerBetaLaw α) (0+t)/t) (𝓝[>] 0) (𝓝 α) := by
    apply hd.tendsto_slope_zero_right.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),eventually_nhdsWithin_of_eventually_nhds
      (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with t ht ht1
    simp [lower_tail_cdf (show 1<α by linarith) ht ht1,smul_eq_mul,div_eq_mul_inv,mul_comm]
  have H := jump_scalar_influence_joint s (show 0<α by linarith) hSlope
    (heldScaleWidthInfluence α) hg h2 hmean (heldScaleAbsoluteWidth α M X)
    (heldScaleNegative_width_linearization hα s M X hm)
  rw [hvar] at H
  have H' := H.2
  simp only [sub_zero] at H'
  have hM (n : ℕ) : AEMeasurable (fun ω ↦ (n:ℝ)*M.estimate n ω) P :=
    ((M.measurable_estimate n).const_mul _).aemeasurable
  have hX (n : ℕ) : AEMeasurable (fun ω ↦ rootNError (heldScaleAbsoluteWidth α M X).estimate 1 n ω) P := by
    unfold rootNError
    exact (((heldScaleAbsoluteWidth α M X).measurable_estimate n).sub_const 1 |>.const_smul (Real.sqrt n)).aemeasurable
  apply limit_of_sub_tendstoInMeasure H' (fun n ↦ (hM n).prodMk (hX n))
  apply tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (((hM n).prodMk (hX n)).sub (H'.forall_aemeasurable n)).aestronglyMeasurable)
  filter_upwards [heldScale_negative_profile_ae (show 1<α by linarith) s M X hm] with ω h
  apply tendsto_const_nhds.congr'
  filter_upwards [h] with n hn
  simp [hn.1]

theorem heldScaleNegative_min_sqrt_vanishes {α : ℝ} (hα : 2<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt n*M.estimate n ω) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  have hT := boundedInProbability_of_limit (heldScale_negative_threshold_limit (show 1<α by linarith) s M X hm)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  obtain ⟨R,hR,hRt⟩ := hT η hη
  have hr := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hRt,eventually_gt_atTop (0:ℕ),hr.eventually (eventually_gt_atTop (R/ε))] with n ht hn hnr
  apply (measure_mono ?_).trans ht.le
  intro ω hw
  change ε≤‖Real.sqrt n*M.estimate n ω-0‖ at hw
  rw [sub_zero,Real.norm_eq_abs] at hw
  rw [abs_mul,abs_of_nonneg (Real.sqrt_nonneg _)] at hw
  change R<‖(n:ℝ)*M.estimate n ω‖
  rw [Real.norm_eq_abs]
  rw [abs_mul,abs_of_nonneg (Nat.cast_nonneg _),←Real.sq_sqrt (Nat.cast_nonneg n)]
  have h := (div_lt_iff₀ hε).mp (show R/ε<Real.sqrt n from hnr)
  nlinarith only [h,mul_le_mul_of_nonneg_left hw (Real.sqrt_nonneg n)]

theorem heldScaleNegative_centered_joint {α : ℝ} (hα : 2<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,Real.sqrt n*(X.estimate n ω+1/α)))
      atTop (fun z : ℝ×ℝ ↦ (z.1,z.2/α)) (fun _ ↦ P) ((expMeasure α).prod (gaussianReal 0 ((heldScaleWidthInfo α)⁻¹).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  let Q := gaussianReal 0 ((heldScaleWidthInfo α)⁻¹).toNNReal
  let r (n : ℕ) := Real.sqrt (n:ℝ)
  let a n ω := -(1/α)/X.estimate n ω
  have hameas (n : ℕ) : Measurable (a n) := measurable_const.div (X.measurable_estimate n)
  have hv (n : ℕ) : AEMeasurable (fun ω ↦ r n*(a n ω-1)) P :=
    ((hameas n).sub_const 1).const_mul _ |>.aemeasurable
  have hu (n : ℕ) : AEMeasurable (fun ω ↦ (n:ℝ)*M.estimate n ω) P :=
    ((M.measurable_estimate n).const_mul _).aemeasurable
  have hj := heldScaleNegative_width_joint hα s M X hm
  have hdiff := heldScaleNegative_min_sqrt_vanishes hα s M X hm
  have hW : TendstoInMeasure P (fun n ω ↦ r n*(a n ω-1)-
    rootNError (heldScaleAbsoluteWidth α M X).estimate 1 n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at hdiff ⊢
    intro ε hε
    refine (hdiff ε hε).congr fun n ↦ ?_
    congr 1
    ext ω
    have he : r n*(a n ω-1)-rootNError (heldScaleAbsoluteWidth α M X).estimate 1 n ω =
        -(Real.sqrt n*M.estimate n ω) := by
      dsimp [a,r,rootNError,heldScaleAbsoluteWidth]; ring
    simp [he]
  have hj' : TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,r n*(a n ω-1)))
      atTop id (fun _ ↦ P) ((expMeasure α).prod Q) := by
    apply limit_of_sub_tendstoInMeasure hj (fun n ↦ (hu n).prodMk (hv n))
    apply pair_error_negligible
    · apply tendstoInMeasure_of_tendsto_ae
      · intro n; exact ((hu n).sub (hu n)).aestronglyMeasurable
      · exact ae_of_all _ fun ω ↦ by simpa using (tendsto_const_nhds (x:=(0:ℝ)) (f:=atTop))
    · exact hW
  have hw := hj'.continuous_comp continuous_snd
  have hwidth : TendstoInDistribution (fun n ω ↦ r n*(a n ω-1)) atTop id (fun _ ↦ P) Q := by
    refine ⟨hv,measurable_id.aemeasurable,?_⟩
    have he : ((expMeasure α).prod Q).map Prod.snd=Q := by simp
    simpa only [Function.comp_def,id_eq,Measure.map_id,he] using hw.tendsto
  have hc : Consistent P a 1 :=
    Inference.consistent_of_tight_rate (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop) (boundedInProbability_of_limit hwidth)
  have hi : Consistent P (fun n ω ↦ (a n ω)⁻¹) 1 := by
    simpa using consistent_map_real hc (continuousAt_inv₀ (by norm_num : (1:ℝ)≠0))
  have hl' : TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,(r n*(a n ω-1))*(a n ω)⁻¹/α))
      atTop (fun z : ℝ×ℝ ↦ (z.1,z.2/α)) (fun _ ↦ P) ((expMeasure α).prod Q) := by
    simpa only [Function.comp_def,mul_one,id_eq] using
      hj'.continuous_comp_prodMk_of_tendstoInMeasure_const
        (g:=fun p : (ℝ×ℝ)×ℝ ↦ (p.1.1,p.1.2*p.2/α)) (by fun_prop) hi
        (fun n ↦ (hameas n).inv.aemeasurable)
  apply limit_of_sub_tendstoInMeasure hl'
    (fun n ↦ (hu n).prodMk (((X.measurable_estimate n).add_const (1/α)).const_mul _ |>.aemeasurable))
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    ((tendstoInMeasure_iff_norm.mp hc) (1/2) (by norm_num)) (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro ω hw
  by_contra hh
  have ha : a n ω ≠ 0 := by
    intro hz
    apply hh
    change (1:ℝ)/2≤‖a n ω-1‖
    rw [hz]; norm_num
  have hx : X.estimate n ω ≠ 0 := by
    intro hz
    apply ha
    simp [a,hz]
  have hz : r n*(X.estimate n ω+1/α)-r n*(a n ω-1)*(a n ω)⁻¹/α=0 := by
    dsimp [a]
    field_simp [hx,show α≠0 by linarith]
    ring
  change ε≤‖((n:ℝ)*M.estimate n ω-(n:ℝ)*M.estimate n ω,
    r n*(X.estimate n ω+1/α)-r n*(a n ω-1)*(a n ω)⁻¹/α)-(0,0)‖ at hw
  rw [hz,sub_self,show ((0,0):ℝ×ℝ)=0 by rfl,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

end Asymptotics.Endpoint.GPDJoint
end

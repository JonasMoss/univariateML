module

public import Asymptotics.Families.SkewStudentClosure
import Mathlib.Analysis.InnerProductSpace.Dual
import Mathlib.Analysis.Calculus.FDeriv.CompCLM
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Skew Student local derivatives via compactified observation coordinates -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal ContDiff InnerProductSpace

namespace Asymptotics.SkewStudentCDF

abbrev W := V × (ℝ × ℝ)
local notation "inl" => ContinuousLinearMap.inl ℝ V (ℝ × ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

noncomputable def extendedLog (q : W) : ℝ :=
  UnivariateML.TDist.logNormalizer (q.1 3)-log (q.1 1)-
    (q.1 3+1)/2*log (denominator q/(q.1 3*(q.1 1)^2))+correction q

theorem extendedLog_smooth : ContDiffOn ℝ 2 extendedLog extendedDomain := by
  have hc (i : Fin 4) : ContDiff ℝ 2 (fun q : W ↦ q.1 i) :=
    ((pr i).contDiff).comp contDiff_fst
  have ht := normalizer_contDiff (n := 2) |>.comp (hc 3).contDiffOn (fun q (hq : q∈extendedDomain) ↦ hq.1.2)
  have hs := (hc 1).contDiffOn.log (fun q (hq : q∈extendedDomain) ↦ hq.1.1.ne')
  have hD : ContDiff ℝ 2 denominator := by
    have hu : ContDiff ℝ 2 (fun q : W↦q.2.1) := by fun_prop
    have hw : ContDiff ℝ 2 (fun q : W↦q.2.2) := by fun_prop
    exact ((hc 3).mul (((hc 1).mul hu).pow 2)).add ((hw.sub ((hc 0).mul hu)).pow 2)
  have hQ := hD.contDiffOn.div (((hc 3).mul ((hc 1).pow 2)).contDiffOn)
    (fun q (hq : q∈extendedDomain) ↦ by change q.1 3*(q.1 1)^2≠0; positivity [hq.1.1,hq.1.2])
  have hlog := hQ.log (fun q (hq : q∈extendedDomain) ↦ by
    change denominator q/(q.1 3*(q.1 1)^2)≠0
    positivity [hq.2,hq.1.1,hq.1.2])
  have hcoef : ContDiffOn ℝ 2 (fun q : W ↦ (q.1 3+1)/2) extendedDomain := ((hc 3).add (contDiff_const (c := (1:ℝ)))).contDiffOn.div_const 2
  exact ((ht.sub hs).sub (hcoef.mul hlog)).add (correction_contDiff (n := 2))

theorem extendedLog_eq (x : ℝ) {p : V} (hp : p∈physicalDomain) :
    logDensity x p = extendedLog (p,observation x)-(p 3+1)/2*log (1+x^2) := by
  have hs := hp.1
  have hv := hp.2
  have hD : denominator (p,observation x)/(p 3*(p 1)^2) =
      (1+(x-p 0)^2/(p 3*(p 1)^2))/(1+x^2) := by
    unfold denominator observation
    have hroot : 0<sqrt (1+x^2) := sqrt_pos.mpr (by positivity)
    change (p 3*(p 1*(1/sqrt (1+x^2)))^2+
      (x/sqrt (1+x^2)-p 0*(1/sqrt (1+x^2)))^2)/(p 3*(p 1)^2)=_
    rw [show p 1*(1/sqrt (1+x^2))=p 1/sqrt (1+x^2) by ring,
      show x/sqrt (1+x^2)-p 0*(1/sqrt (1+x^2))=(x-p 0)/sqrt (1+x^2) by ring,
      div_pow,div_pow,sq_sqrt (by positivity : 0≤1+x^2)]
    field_simp [hs.ne',hv.ne']
  rw [direct_log_formula x hp,extendedLog,hD,log_div (by positivity) (by positivity),correction,extendedArg_eq x hp]
  ring

noncomputable def axis : V := EuclideanSpace.single 3 1

noncomputable def jointGrad (q : W) : V :=
  (InnerProductSpace.toDual ℝ V).symm ((fderiv ℝ extendedLog q).comp inl)

noncomputable def jointHessian (q : W) : V →L[ℝ] V :=
  (fderiv ℝ jointGrad q).comp inl

noncomputable def gradient (x : ℝ) (p : V) : V :=
  jointGrad (p,observation x)-(log (1+x^2)/2) • axis

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V :=
  jointHessian (p,observation x)

theorem jointGrad_smooth : ContDiffOn ℝ 1 jointGrad extendedDomain := by
  have hd : ContDiffOn ℝ 1 (fderiv ℝ extendedLog) extendedDomain :=
    extendedLog_smooth.fderiv_of_isOpen extendedDomain_open (by norm_num)
  have hcomp : ContDiffOn ℝ 1 (fun q : W ↦ (fderiv ℝ extendedLog q).comp inl) extendedDomain :=
    hd.clm_comp contDiffOn_const
  exact (InnerProductSpace.toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.comp_contDiffOn hcomp

theorem jointHessian_continuousOn : ContinuousOn jointHessian extendedDomain :=
  (jointGrad_smooth.continuousOn_fderiv_of_isOpen extendedDomain_open (by norm_num)).clm_comp continuousOn_const

theorem jointGrad_inner (q : W) (v : V) :
    ⟪jointGrad q,v⟫_ℝ = fderiv ℝ extendedLog q (inl v) := by
  change (InnerProductSpace.toDual ℝ V (jointGrad q)) v=_
  rw [jointGrad,LinearIsometryEquiv.apply_symm_apply]
  rfl

theorem axis_inner (v : V) : ⟪axis,v⟫_ℝ=v 3 := by simp [axis,EuclideanSpace.inner_single_left]

theorem log_deriv (x : ℝ) {p : V} (hp : p∈physicalDomain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := by
  let w := observation x
  have hmem : (p,w)∈extendedDomain := ⟨hp,denominator_pos hp (observation_mem x)⟩
  have hf : HasFDerivAt (fun q : V ↦ (q,w)) inl p :=
    (hasFDerivAt_id p).prodMk (hasFDerivAt_const w p)
  have h := ((extendedLog_smooth.differentiableOn (by norm_num) _ hmem).differentiableAt
    (extendedDomain_open.mem_nhds hmem)).hasFDerivAt.comp p hf
  have hlin := (((pr 3).hasFDerivAt (x := p)).add_const 1).const_mul (log (1+x^2)/2)
  have h' := h.sub hlin
  apply (h'.congr_of_eventuallyEq ?_).congr_fderiv
  · ext v
    change (fderiv ℝ extendedLog (p,w) (inl v))-(log (1+x^2)/2)*v 3 =
      ⟪gradient x p,v⟫_ℝ
    rw [gradient,inner_sub_left,real_inner_smul_left,axis_inner,jointGrad_inner]
  · filter_upwards [physicalDomain_open.mem_nhds hp] with q hq
    change logDensity x q = extendedLog (q,w)-(log (1+x^2)/2)*(q 3+1)
    rw [extendedLog_eq x hq]
    ring

theorem gradient_deriv (x : ℝ) {p : V} (hp : p∈physicalDomain) :
    HasFDerivAt (gradient x) (hessian x p) p := by
  let w := observation x
  have hmem : (p,w)∈extendedDomain := ⟨hp,denominator_pos hp (observation_mem x)⟩
  have hf : HasFDerivAt (fun q : V ↦ (q,w)) inl p :=
    (hasFDerivAt_id p).prodMk (hasFDerivAt_const w p)
  have h := ((jointGrad_smooth.differentiableOn (by norm_num) _ hmem).differentiableAt
    (extendedDomain_open.mem_nhds hmem)).hasFDerivAt.comp p hf
  exact h.sub_const _

theorem observation_continuous : Continuous observation := by
  unfold observation
  exact (continuous_const.div (continuous_const.add (continuous_id.pow 2)).sqrt
    (fun x ↦ sqrt_ne_zero'.mpr (by change 0<1+x^2; positivity))).prodMk
    (continuous_id.div (continuous_const.add (continuous_id.pow 2)).sqrt
    (fun x ↦ sqrt_ne_zero'.mpr (by change 0<1+x^2; positivity)))

theorem gradient_continuous {p : V} (hp : p∈physicalDomain) :
    Continuous (fun x ↦ gradient x p) := by
  have hg : Continuous (fun x ↦ jointGrad (p,observation x)) :=
    jointGrad_smooth.continuousOn.comp_continuous (continuous_const.prodMk observation_continuous)
      (fun x ↦ ⟨hp,denominator_pos hp (observation_mem x)⟩)
  exact hg.sub (((continuous_const.add (continuous_id.pow 2)).log
    (fun x ↦ by change 1+x^2≠0; positivity)).div_const 2 |>.smul continuous_const)

theorem gradient_measurable {p : V} (hp : p∈physicalDomain) : Measurable (fun x ↦ gradient x p) :=
  (gradient_continuous hp).measurable

theorem hessian_measurable {p : V} (hp : p∈physicalDomain) : Measurable (fun x ↦ hessian x p) :=
  (jointHessian_continuousOn.comp_continuous (continuous_const.prodMk observation_continuous)
      (fun x ↦ ⟨hp,denominator_pos hp (observation_mem x)⟩)).measurable

theorem hessian_continuousAt (x : ℝ) {p : V} (hp : p∈physicalDomain) :
    ContinuousAt (hessian x) p := by
  have hmem : (p,observation x)∈extendedDomain := ⟨hp,denominator_pos hp (observation_mem x)⟩
  exact ((jointHessian_continuousOn _ hmem).continuousAt (extendedDomain_open.mem_nhds hmem)).comp'
    (f := fun q : V ↦ (q,observation x)) (continuous_id.prodMk continuous_const).continuousAt

theorem compact_joint_bounds {K : Set V} (hK : IsCompact K) (hKD : K⊆physicalDomain) :
    ∃ B≥(1:ℝ), ∀ p∈K, ∀ w∈obsCircle,
      ‖jointGrad (p,w)‖≤B ∧ ‖jointHessian (p,w)‖≤B := by
  have hsub : K ×ˢ obsCircle ⊆ extendedDomain := fun q hq ↦
    ⟨hKD hq.1,denominator_pos (hKD hq.1) hq.2⟩
  obtain ⟨C,hC⟩ := ((hK.prod obsCircle_compact).image_of_continuousOn
    (jointGrad_smooth.continuousOn.mono hsub)).isBounded.exists_norm_le
  obtain ⟨D,hD⟩ := ((hK.prod obsCircle_compact).image_of_continuousOn
    (jointHessian_continuousOn.mono hsub)).isBounded.exists_norm_le
  refine ⟨1+|C|+|D|,by linarith [abs_nonneg C,abs_nonneg D],fun p hp w hw ↦ ?_⟩
  exact ⟨(hC _ ⟨_,⟨hp,hw⟩,rfl⟩).trans (by linarith [le_abs_self C,abs_nonneg D]),
    (hD _ ⟨_,⟨hp,hw⟩,rfl⟩).trans (by linarith [le_abs_self D,abs_nonneg C])⟩

theorem axis_norm : ‖axis‖=1 := by simp [axis,PiLp.norm_single]

theorem compact_derivative_envelopes {K : Set V} (hK : IsCompact K) (hKD : K⊆physicalDomain)
    {b : ℝ} (hb : 0<b) :
    ∃ B>0, ∀ x q, q∈K →
      ‖hessian x q‖≤B*StudentSmallDf.weight b x ∧
      ‖gradient x q‖^2≤B*StudentSmallDf.weight b x := by
  obtain ⟨C,hC,hE⟩ := compact_joint_bounds hK hKD
  let B := C+(C+b⁻¹)^2
  have hB : 0<B := by dsimp [B]; linarith [sq_nonneg (C+b⁻¹)]
  refine ⟨B,hB,fun x q hq ↦ ?_⟩
  have hW := StudentSmallDf.weight_one hb.le x
  have hW' := StudentSmallDf.weight_one (half_pos hb).le x
  have hWsq : (StudentSmallDf.weight (b/2) x)^2=StudentSmallDf.weight b x := by
    unfold StudentSmallDf.weight
    rw [pow_two,← rpow_add (by positivity)]
    congr 1
    ring
  obtain ⟨hG,hH⟩ := hE q hq (observation x) (observation_mem x)
  constructor
  · change ‖jointHessian (q,observation x)‖≤_
    refine hH.trans ((le_add_of_nonneg_right (sq_nonneg (C+b⁻¹))).trans ?_)
    exact le_mul_of_one_le_right hB.le hW
  · have hlog : 0≤log (1+x^2) := log_nonneg (by linarith [sq_nonneg x])
    have hlogb : log (1+x^2)/2≤b⁻¹*StudentSmallDf.weight (b/2) x := by
      have hh := log_le_rpow_div (show 0≤1+x^2 by positivity) (half_pos hb)
      unfold StudentSmallDf.weight
      have he : (1+x^2)^(b/2)/(b/2) = 2*(b⁻¹*(1+x^2)^(b/2)) := by ring
      rw [he] at hh
      linarith
    have hg : ‖gradient x q‖≤(C+b⁻¹)*StudentSmallDf.weight (b/2) x := by
      unfold gradient
      refine (norm_sub_le _ _).trans ?_
      rw [norm_smul,axis_norm,mul_one,Real.norm_of_nonneg (by positivity : 0≤log (1+x^2)/2)]
      have hCe := le_mul_of_one_le_right (show 0≤C by linarith) hW'
      linarith only [hG,hlogb,hCe,show (C+b⁻¹)*StudentSmallDf.weight (b/2) x =
        C*StudentSmallDf.weight (b/2) x+b⁻¹*StudentSmallDf.weight (b/2) x by ring]
    have hh := pow_le_pow_left₀ (norm_nonneg _) hg 2
    rw [mul_pow,hWsq] at hh
    exact hh.trans (mul_le_mul_of_nonneg_right (by dsimp [B]; linarith) (by positivity [hW]))

theorem studentProject_continuousOn : ContinuousOn studentProject physicalDomain := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i
  · exact (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousOn
  · exact (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 1).continuousOn.log (fun p hp ↦ hp.1.ne')
  · exact (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).continuousOn.inv₀ (fun p hp ↦ hp.2.ne')

theorem compact_density_envelope {K : Set V} (hK : IsCompact K) (hKD : K⊆physicalDomain) :
    ∃ a> (1/2:ℝ), ∃ C>0, ∀ x q, q∈K → density x q≤C*(1+x^2)^(-a) := by
  have hK' := hK.image_of_continuousOn (studentProject_continuousOn.mono hKD)
  obtain ⟨a,ha,C,hC,hD⟩ := StudentSmallDf.compact_density_envelope hK'
    (show studentProject '' K ⊆ StudentSmallDf.posDomain from by
      rintro _ ⟨p,hp,rfl⟩; exact inv_pos.mpr (hKD hp).2)
  refine ⟨a,ha,2*C,by positivity,fun x q hq ↦ ?_⟩
  exact ((density_upper x (hKD hq)).trans
    (mul_le_mul_of_nonneg_left (hD x (studentProject q) ⟨q,hq,rfl⟩) (by norm_num))).trans_eq (by ring)

theorem weight_integrable_of_compact {K : Set V} {p : V} (hp : p∈physicalDomain) (hpK : p∈K)
    {a b C : ℝ} (hC : 0≤C) (hab : 1/2<a-b)
    (hD : ∀ x q, q∈K → density x q≤C*(1+x^2)^(-a)) :
    Integrable (StudentSmallDf.weight b) (law p) := by
  rw [integrable_law_iff hp]
  apply ((StudentSmallDf.weighted_kernel_integrable hab).const_mul C).mono'
    ((density_measurable hp).mul (StudentSmallDf.weight_continuous b).measurable).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*StudentSmallDf.weight b x‖≤C*(StudentSmallDf.weight b x*(1+x^2)^(-a))
  have hw : 0≤StudentSmallDf.weight b x := by unfold StudentSmallDf.weight; positivity
  rw [Real.norm_of_nonneg (mul_nonneg (density_pos x hp).le hw)]
  calc
    _ ≤ (C*(1+x^2)^(-a))*StudentSmallDf.weight b x := mul_le_mul_of_nonneg_right (hD x p hpK) hw
    _ = _ := by ring

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 4) : ℝ := gradient x p i

theorem scoreCoord_continuous {p : V} (hp : p∈physicalDomain) (i : Fin 4) :
    Continuous (fun x ↦ scoreCoord x p i) :=
  (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) i).comp (gradient_continuous hp)

end Asymptotics.SkewStudentCDF

module

public import Asymptotics.Families.TwoPieceStudentT2Limit
public import Asymptotics.Inference.Variance
import all Asymptotics.Families.TrGammaLocal
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.Measurable
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Mean-preserving chart through the ordinary-scale two-piece t2 face -/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TwoPieceStudentT2Mean

open TwoPieceStudentRegular (V S chartDomain halfOrd smooth_bounds)
open UnivariateML.TwoPieceStudent (halfMoment)
open TwoPieceStudentT2Local (domain domain_open natural_bounds)
open StudentSmallDf (weight weighted_kernel_integrable weight_continuous weight_one)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n := Fin 4)

theorem halfMoment_smooth : ContDiffOn ℝ 3 halfMoment (Ioi (1:ℝ)) := by
  intro v hv
  have h1 : AnalyticAt ℝ (fun v : ℝ ↦ Gamma ((v-1)/2)) v :=
    (TrGamma.analyticAt_Gamma (by linarith [show 1<v from hv])).comp
      ((analyticAt_id.sub analyticAt_const).div_const (c:=2))
  have h2 : AnalyticAt ℝ (fun v : ℝ ↦ sqrt π*Gamma (v/2)) v :=
    analyticAt_const.mul ((TrGamma.analyticAt_Gamma (by linarith [show 1<v from hv])).comp
      (analyticAt_id.div_const (c:=2)))
  exact (h1.div h2 (mul_ne_zero (sqrt_pos.2 pi_pos).ne'
    (Gamma_pos_of_pos (by linarith [show 1<v from hv])).ne')).contDiffAt.contDiffWithinAt

theorem halfOrd_smooth : ContDiffOn ℝ 3 halfOrd (Ioi (1:ℝ)) :=
  (contDiffOn_id.sqrt (fun v hv ↦ by change v≠0; linarith [show 1<v from hv])).mul halfMoment_smooth

/-- At zero use the actual half-normal mean; elsewhere outside the local
Student chart the value is immaterial. -/
noncomputable def H (t : ℝ) := if t∈Ioo (0:ℝ) 1 then halfOrd t⁻¹ else sqrt (2/π)

theorem H_smooth : ContDiffOn ℝ 3 H (Ioo (0:ℝ) 1) := by
  have hi : ContDiffOn ℝ 3 (fun t : ℝ ↦ t⁻¹) (Ioo 0 1) :=
    contDiffOn_id.inv (fun t ht ↦ ht.1.ne')
  exact (halfOrd_smooth.comp hi (fun t ht ↦ (one_lt_inv₀ ht.1).2 ht.2)).congr
    (fun t ht ↦ by simp [H,ht])

theorem H_measurable : Measurable H := by
  have hi : ContDiffOn ℝ 3 (fun t : ℝ ↦ t⁻¹) (Ioo 0 1) :=
    contDiffOn_id.inv (fun t ht ↦ ht.1.ne')
  have hc : ContinuousOn (fun t : ℝ ↦ halfOrd t⁻¹) (Ioo 0 1) :=
    (halfOrd_smooth.comp hi (fun t ht ↦ (one_lt_inv₀ ht.1).2 ht.2)).continuousOn
  exact hc.measurable_piecewise continuousOn_const measurableSet_Ioo

noncomputable def chart (p : V) : V := WithLp.toLp 2 ![p 0-H (p 3)*(p 2-p 1),p 1,p 2,p 3]
noncomputable def report (q : V) : V := WithLp.toLp 2 ![q 0+H (q 3)*(q 2-q 1),q 1,q 2,q 3]

theorem chart_mem {p : V} (hp : p∈domain) : chart p∈domain := hp
theorem report_mem {p : V} (hp : p∈domain) : report p∈domain := hp
theorem chart_closed_mem {p : V} (hp : p∈chartDomain) : chart p∈chartDomain := hp
theorem report_chart (p : V) : report (chart p)=p := by
  ext i; fin_cases i
  · change p 0-H (p 3)*(p 2-p 1)+H (p 3)*(p 2-p 1)=p 0
    ring
  all_goals rfl

theorem chart_report (p : V) : chart (report p)=p := by
  ext i; fin_cases i
  · change p 0+H (p 3)*(p 2-p 1)-H (p 3)*(p 2-p 1)=p 0
    ring
  all_goals rfl

theorem chart_smooth : ContDiffOn ℝ 3 chart domain := by
  have h (i : Fin 4) : ContDiffOn ℝ 3 (fun p : V ↦ p i) domain := (pr i).contDiff.contDiffOn
  have hh := H_smooth.comp (h 3) (fun p hp ↦ hp.2.2)
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro i; fin_cases i
  · exact (h 0).sub (hh.mul ((h 2).sub (h 1)))
  · exact h 1
  · exact h 2
  · exact h 3

theorem report_smooth : ContDiffOn ℝ 3 report domain := by
  have h (i : Fin 4) : ContDiffOn ℝ 3 (fun p : V ↦ p i) domain := (pr i).contDiff.contDiffOn
  have hh := H_smooth.comp (h 3) (fun p hp ↦ hp.2.2)
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro i; fin_cases i
  · exact (h 0).add (hh.mul ((h 2).sub (h 1)))
  · exact h 1
  · exact h 2
  · exact h 3

theorem chart_measurable : Measurable chart := by
  have h (i : Fin 4) : Measurable (fun p : V ↦ p i) := (pr i).continuous.measurable
  have hh : Measurable (fun p : V ↦ H (p 3)) := H_measurable.comp (h 3)
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
  apply measurable_pi_lambda
  intro i; fin_cases i
  · exact (h 0).sub (hh.mul ((h 2).sub (h 1)))
  · exact h 1
  · exact h 2
  · exact h 3

noncomputable def density (x : ℝ) (p : V) := TwoPieceStudentT2Local.density x (chart p)
noncomputable def logDensity (x : ℝ) (p : V) := TwoPieceStudentT2Local.logDensity x (chart p)

theorem density_pos (x : ℝ) (p : V) : 0<density x p := TwoPieceStudentT2Local.density_pos x _
theorem logDensity_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ logDensity x p) :=
  TwoPieceStudentT2Local.logDensity_continuous (chart_mem hp)
theorem density_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ density x p) :=
  TwoPieceStudentT2Local.density_continuous (chart_mem hp)
theorem density_integral {p : V} (hp : p∈domain) : (∫ x,density x p)=1 :=
  TwoPieceStudentT2Local.density_integral (chart_mem hp)

noncomputable def Dchart (p : V) : V →L[ℝ] V := fderiv ℝ chart p

theorem Dchart_smooth : ContDiffOn ℝ 2 Dchart domain :=
  chart_smooth.fderiv_of_isOpen domain_open (by norm_num)

theorem chart_deriv {p : V} (hp : p∈domain) : HasFDerivAt chart (Dchart p) p :=
  ((chart_smooth.differentiableOn (by norm_num) p hp).differentiableAt (domain_open.mem_nhds hp)).hasFDerivAt

noncomputable def gradient (x : ℝ) (p : V) : V :=
  (Dchart p).adjoint (TwoPieceStudentT2Local.gradient x (chart p))

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 4) : ℝ := gradient x p i

theorem log_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := by
  have h := (TwoPieceStudentT2Local.log_deriv x (chart_mem hp)).comp p (chart_deriv hp)
  refine h.congr_fderiv ?_
  ext v
  change ⟪TwoPieceStudentT2Local.gradient x (chart p),Dchart p v⟫_ℝ=
    ⟪(Dchart p).adjoint (TwoPieceStudentT2Local.gradient x (chart p)),v⟫_ℝ
  exact (ContinuousLinearMap.adjoint_inner_left _ _ _).symm

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := fderiv ℝ (gradient x) p

theorem gradient_deriv (x : ℝ) {p : V} (hp : p∈domain) (hx : x≠chart p 0) :
    HasFDerivAt (gradient x) (hessian x p) p := by
  have hD := ((Dchart_smooth.differentiableOn (by norm_num) p hp).differentiableAt
    (domain_open.mem_nhds hp))
  have hA : DifferentiableAt ℝ (fun q : V ↦ (Dchart q).adjoint) p :=
    (ContinuousLinearMap.adjoint (𝕜:=ℝ) (E:=V) (F:=V)).toContinuousLinearEquiv.differentiableAt.comp p hD
  have hG := ((TwoPieceStudentT2Local.gradient_deriv x (chart_mem hp) hx).differentiableAt).comp p (chart_deriv hp).differentiableAt
  exact (hA.clm_apply hG).hasFDerivAt

theorem chart_deriv_injective {p : V} (hp : p∈domain) : Function.Injective (Dchart p) := by
  have hq := chart_mem hp
  have h := ((report_smooth.differentiableOn (by norm_num) (chart p) hq).differentiableAt
    (domain_open.mem_nhds hq)).hasFDerivAt
  have h' := h.comp p (chart_deriv hp)
  have he : (report ∘ chart)=ᶠ[𝓝 p] id := by
    filter_upwards [domain_open.mem_nhds hp] with q hq'
    exact report_chart q
  have hid := (h'.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_id (𝕜:=ℝ) p)
  intro a b hab
  have ha := congrArg (fun A : V→L[ℝ] V ↦ A a) hid
  have hb := congrArg (fun A : V→L[ℝ] V ↦ A b) hid
  exact ha.symm.trans ((congrArg (fderiv ℝ report (chart p)) hab).trans hb)

theorem gradient_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ gradient x p) :=
  (Dchart p).adjoint.continuous.comp (TwoPieceStudentT2Local.gradient_continuous (chart_mem hp))
theorem gradient_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ gradient x p) := (gradient_continuous hp).measurable
theorem scoreCoord_continuous {p : V} (hp : p∈domain) (i : Fin 4) :
    Continuous (fun x ↦ scoreCoord x p i) :=
  (PiLp.continuous_apply 2 _ i).comp (gradient_continuous hp)
theorem gradient_independent {p v : V} (hp : p∈domain) {k : ℝ}
    (h : ∀ x : ℝ, ⟪gradient x p,v⟫_ℝ=k) : v=0 := by
  apply chart_deriv_injective hp
  rw [map_zero]
  apply TwoPieceStudentT2Local.gradient_independent (chart_mem hp) (k:=k)
  intro x
  simpa [gradient,ContinuousLinearMap.adjoint_inner_left] using h x
noncomputable def law (p : V) : Measure ℝ := volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem density_integrable {p : V} (hp : p∈domain) : Integrable (fun x ↦ density x p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)

theorem probability {p : V} (hp : p∈domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (density_pos x p).le),density_integral hp,ENNReal.ofReal_one]

theorem law_null_iff {p : V} (hp : p∈domain) (S : Set ℝ) : law p S=0 ↔ volume S=0 := by
  rw [law,withDensity_apply_eq_zero (density_continuous hp).measurable.ennreal_ofReal]
  have he : {x | ENNReal.ofReal (density x p)≠0}=univ := by
    ext x
    simp [density_pos x p]
  rw [he,univ_inter]

theorem integrable_law_iff {p : V} (hp : p∈domain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p*f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul]


theorem compact_density_envelope {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ a>(1/2:ℝ), ∃ C>0, ∀ x q,q∈K → density x q≤C*(1+x^2)^(-a) := by
  obtain ⟨a,ha,C,hC,hD⟩ := TwoPieceStudentT2Local.compact_density_envelope
    (hK.image_of_continuousOn (chart_smooth.continuousOn.mono hKD))
    (show chart '' K⊆domain by rintro _ ⟨p,hp,rfl⟩; exact chart_mem (hKD hp))
  exact ⟨a,ha,C,hC,fun x q hq ↦ hD x (chart q) (mem_image_of_mem _ hq)⟩

theorem weight_integrable {p : V} (hp : p∈domain) {a C b : ℝ}
    (hC : 0<C) (hab : 1/2<a-b) (hD : ∀ x,density x p≤C*(1+x^2)^(-a)) :
    Integrable (weight b) (law p) := by
  rw [integrable_law_iff hp]
  apply ((weighted_kernel_integrable hab).const_mul C).mono'
    ((density_continuous hp).mul (weight_continuous b)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*weight b x‖≤_
  rw [Real.norm_of_nonneg (mul_nonneg (density_pos x p).le (show 0≤weight b x from rpow_nonneg (by positivity) _))]
  calc
    _ ≤ (C*(1+x^2)^(-a))*weight b x := mul_le_mul_of_nonneg_right (hD x) (rpow_nonneg (by positivity) _)
    _ = _ := by ring


theorem local_score_envelopes {p : V} (hp : p∈domain) {b : ℝ} (hb : 0<b) :
    ∃ r>0, Metric.closedBall p r⊆domain ∧
      ∃ B>0, (∀ x q,q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight b x) ∧
        (∀ x q t,q∈Metric.closedBall p r → t∈Metric.closedBall p r →
          ‖gradient x q-gradient x t‖≤B*weight b x*‖q-t‖) := by
  obtain ⟨s,hs,hball⟩ := Metric.mem_nhds_iff.mp (domain_open.mem_nhds (chart_mem hp))
  let U := Metric.closedBall (chart p) (s/2)
  have hUD : U⊆domain := (Metric.closedBall_subset_ball (by linarith)).trans hball
  obtain ⟨B,hB,hBb,hBl⟩ := natural_bounds (isCompact_closedBall _ _) hUD (convex_closedBall _ _) hb
  have hnear : ∀ᶠ q in 𝓝 p, q∈domain ∧ chart q∈U := by
    have h := (chart_smooth.continuousOn p hp).continuousAt (domain_open.mem_nhds hp)
    have he : ∀ᶠ q in 𝓝 p, q∈domain := domain_open.mem_nhds hp
    have hf : ∀ᶠ q in 𝓝 p, chart q∈U := h (Metric.closedBall_mem_nhds _ (half_pos hs))
    exact he.and hf
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp hnear
  let K := Metric.closedBall p (r/2)
  have hK : IsCompact K := isCompact_closedBall _ _
  have hKD : K⊆domain := fun q hq ↦ (hsub (Metric.closedBall_subset_ball (by linarith) hq)).1
  have hKU (q : V) (hq : q∈K) : chart q∈U :=
    (hsub (Metric.closedBall_subset_ball (by linarith) hq)).2
  obtain ⟨A,hA,hAb,hAl⟩ := smooth_bounds domain_open hK hKD (convex_closedBall _ _)
    (chart_smooth.of_le (by norm_num))
  obtain ⟨D,hD,hDb,hDl⟩ := smooth_bounds domain_open hK hKD (convex_closedBall _ _)
    (Dchart_smooth.of_le (by norm_num))
  let C := D*B*(A+2)
  refine ⟨r/2,half_pos hr,hKD,C,by dsimp [C]; positivity,fun x q hq ↦ ?_,fun x q t hq ht ↦ ?_⟩
  · unfold gradient
    refine ((Dchart q).adjoint.le_opNorm _).trans ?_
    rw [LinearIsometryEquiv.norm_map]
    have h := mul_le_mul (hDb q hq) (hBb x (chart q) (hKU q hq)) (norm_nonneg _) hD.le
    change ‖Dchart q‖*‖TwoPieceStudentT2Local.gradient x (chart q)‖≤_ at h
    dsimp [C]
    nlinarith only [h,show 0≤D*B*(A+1)*weight b x by positivity [zero_le_one.trans (weight_one hb.le x)]]
  · let g := fun q : V ↦ TwoPieceStudentT2Local.gradient x (chart q)
    have he : gradient x q-gradient x t=
      (Dchart q).adjoint (g q-g t)+((Dchart q).adjoint-(Dchart t).adjoint) (g t) := by
      simp only [gradient,g,map_sub,ContinuousLinearMap.sub_apply]; abel
    rw [he]
    refine (norm_add_le _ _).trans ?_
    have h1 := (Dchart q).adjoint.le_opNorm (g q-g t)
    rw [LinearIsometryEquiv.norm_map] at h1
    have h2 := ((Dchart q).adjoint-(Dchart t).adjoint).le_opNorm (g t)
    rw [← map_sub,LinearIsometryEquiv.norm_map,map_sub] at h2
    have hgl := hBl x (chart q) (chart t) (hKU q hq) (hKU t ht)
    have hgb := hgl.trans (mul_le_mul_of_nonneg_left (hAl q t hq ht)
      (by positivity [zero_le_one.trans (weight_one hb.le x)]))
    have h1' := mul_le_mul (hDb q hq) hgb (norm_nonneg _) hD.le
    have h2' := mul_le_mul (hDl q t hq ht) (hBb x (chart t) (hKU t ht)) (norm_nonneg _) (by positivity)
    change ‖Dchart q‖*‖g q-g t‖≤_ at h1'
    change ‖Dchart q-Dchart t‖*‖g t‖≤_ at h2'
    dsimp [C]
    nlinarith only [h1,h2,h1',h2',show 0≤D*B*weight b x*‖q-t‖ by positivity [zero_le_one.trans (weight_one hb.le x)]]

theorem gradient_joint : ContinuousOn (fun q : ℝ×V ↦ gradient q.1 q.2) (univ ×ˢ domain) := by
  intro q hq
  have hp : q.2∈domain := hq.2
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp (b:=1) one_pos
  apply ContinuousAt.continuousWithinAt
  rw [Metric.continuousAt_iff]
  intro ε hε
  have hc : ContinuousAt (fun z : ℝ×V ↦ B*weight 1 z.1*‖z.2-q.2‖) q :=
    ((continuous_const.mul ((weight_continuous 1).comp continuous_fst)).mul
      (continuous_snd.sub continuous_const).norm).continuousAt
  have hh := hc (Iio_mem_nhds (show B*weight 1 q.1*‖q.2-q.2‖<ε/2 by simp [hε]))
  have hobs := ((gradient_continuous hp).comp continuous_fst).continuousAt (x:=q)
  have ho := hobs (Metric.ball_mem_nhds (gradient q.1 q.2) (half_pos hε))
  have hP := continuous_snd.continuousAt (x:=q) (Metric.closedBall_mem_nhds q.2 hr)
  have hAll : ∀ᶠ z : ℝ×V in 𝓝 q,
      dist (gradient z.1 z.2) (gradient q.1 q.2)<ε := by
    filter_upwards [hh,ho,hP] with z hz hzo hzp
    have h1 := hL z.1 z.2 q.2 hzp (Metric.mem_closedBall_self hr.le)
    have h2 : dist (gradient z.1 q.2) (gradient q.1 q.2)<ε/2 := hzo
    have hz' : B*weight 1 z.1*‖z.2-q.2‖<ε/2 := hz
    calc
      _ ≤ dist (gradient z.1 z.2) (gradient z.1 q.2)+dist (gradient z.1 q.2) (gradient q.1 q.2) :=
        dist_triangle _ _ _
      _ < ε := by simp only [dist_eq_norm] at *; linarith
  exact Metric.mem_nhds_iff.mp hAll


theorem weight_sq (b x : ℝ) : (weight b x)^2=weight (2*b) x := by
  unfold weight
  rw [pow_two,← Real.rpow_add (by positivity : 0<1+x^2)]
  congr 1 <;> ring

theorem joint_envelopes {p : V} (hp : p∈domain) :
    ∃ r>0, Metric.closedBall p r⊆domain ∧
      ∃ a b C B : ℝ, 0<C ∧ 0<B ∧ 0<b ∧ 1/2<a-2*b ∧
      (∀ x q, q∈Metric.closedBall p r → density x q≤C*(1+x^2)^(-a)) ∧
      (∀ x q, q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight b x) ∧
      (∀ x q u, q∈Metric.closedBall p r → u∈Metric.closedBall p r →
        ‖gradient x q-gradient x u‖≤B*weight b x*‖q-u‖) := by
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp (b:=1) one_pos
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope (isCompact_closedBall p r) hsub
  let b := (a-1/2)/4
  have hb : 0<b := by dsimp [b]; linarith
  obtain ⟨s,hs,hsub',D,hDpos,hE',hL'⟩ := local_score_envelopes hp hb
  have h1 : Metric.closedBall p (min r s)⊆Metric.closedBall p r :=
    Metric.closedBall_subset_closedBall (min_le_left _ _)
  have h2 : Metric.closedBall p (min r s)⊆Metric.closedBall p s :=
    Metric.closedBall_subset_closedBall (min_le_right _ _)
  exact ⟨min r s,lt_min hr hs,h1.trans hsub,a,b,C,D,hC,hDpos,hb,
    by dsimp [b]; linarith,fun x q hq ↦ hD x q (h1 hq),
    fun x q hq ↦ hE' x q (h2 hq),fun x q u hq hu ↦ hL' x q u (h2 hq) (h2 hu)⟩

theorem gradient_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hsub,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  exact ((weight_integrable hp hC (b:=b) (by linarith) (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul B).mono' (gradient_continuous hp).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hE x p (Metric.mem_closedBall_self hr.le))

theorem scoreCoord_square_integrable {p : V} (hp : p∈domain) (i : Fin 4) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hsub,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp hC (b:=2*b) hab (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul (B^2)).mono'
    ((scoreCoord_continuous hp i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖≤B^2*weight (2*b) x
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  have hh := pow_le_pow_left₀ (norm_nonneg _) (hi.trans (hE x p (Metric.mem_closedBall_self hr.le))) 2
  rw [Real.norm_eq_abs,sq_abs] at hh
  nlinarith only [hh,show (B*weight b x)^2=B^2*weight (2*b) x by rw [mul_pow,weight_sq]]

theorem scoreCoord_memLp {p : V} (hp : p∈domain) (i : Fin 4) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p :=
  (log_deriv x hp).exp

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private theorem scoreDensity_measurable {q : V} (hq : q∈domain) : Measurable (scoreDensity q) :=
  (density_continuous hq).measurable.smul (gradient_measurable hq)

theorem centered_score {p : V} (hp : p ∈ domain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm (q : V) (hq : q∈K) : Measurable (fun x ↦ density x q) := (density_continuous (hball hq)).measurable
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    (((density_continuous hp).measurable).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable hp))).aestronglyMeasurable
  let E (x : ℝ) := C*B*(weight b x*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable (b:=b) (a:=a) (by linarith)).const_mul (C*B)
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (density_pos x q).le,innerSL_apply_norm]
    calc
      _ ≤ (C*(1+x^2)^(-a))*(B*weight b x) :=
        mul_le_mul (hD x q hq) (hE x q hq) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ domain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Filter.eventually_of_mem (Metric.closedBall_mem_nhds p hr) fun q hq ↦ (hfm q hq).aestronglyMeasurable) (density_integrable hpD)
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hball hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact density_integral (hball hq)
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable hp).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law,integral_withDensity_eq_integral_toReal_smul ((density_continuous hp).measurable).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hE' (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
    ENNReal.toReal_ofReal (density_pos _ p).le
  simp only [hE']
  have hh := (innerSL ℝ).integral_comp_comm hweighted
  simp only [scoreDensity,map_smul] at hh
  change (∫ x,F' p x) = innerSL ℝ (∫ x,density x p • gradient x p) at hh
  rw [hz] at hh
  have hn := congrArg norm hh.symm
  rw [innerSL_apply_norm,norm_zero] at hn
  exact norm_eq_zero.mp hn

noncomputable def information (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ domain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ domain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (i : Fin 4) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [scoreCoord] using h

theorem score_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply]
  change covariance (fun x ↦ ∑ i : Fin 4, scoreCoord x p i*v i)
    (fun x ↦ ∑ j : Fin 4, scoreCoord x p j*v j) (law p) = _
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


theorem information_posDef {p : V} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪gradient y p,v⟫_ℝ; law p] by
    rw [score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc := gradient_continuous hp
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable hp,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ domain) (i j : Fin 4) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl



noncomputable def safe (p q : V) : V :=
  WithLp.toLp 2 ![q 0,max (q 1) (p 1/2),max (q 2) (p 2/2),min ((p 3+1)/2) (max (q 3) (p 3/2))]

theorem safe_continuous (p : V) : Continuous (safe p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact PiLp.continuous_apply 2 _ 0
  · exact (PiLp.continuous_apply 2 _ 1).max continuous_const
  · exact (PiLp.continuous_apply 2 _ 2).max continuous_const
  · exact continuous_const.min ((PiLp.continuous_apply 2 _ 3).max continuous_const)

theorem safe_mem {p : V} (hp : p∈domain) (q : V) : safe p q∈domain :=
  ⟨(_root_.half_pos hp.1).trans_le (le_max_right _ _), (_root_.half_pos hp.2.1).trans_le (le_max_right _ _),
    lt_min (by linarith [hp.2.2.1]) ((_root_.half_pos hp.2.2.1).trans_le (le_max_right _ _)),
    (min_le_left _ _).trans_lt (by linarith [hp.2.2.2])⟩

theorem safe_eventually {p : V} (hp : p∈domain) : safe p =ᶠ[𝓝 p] id := by
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 1).continuousAt.eventually
    (Ioi_mem_nhds (show p 1/2<p 1 by linarith [hp.1]))
  have h2 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 2).continuousAt.eventually
    (Ioi_mem_nhds (show p 2/2<p 2 by linarith [hp.2.1]))
  have h3 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).continuousAt.eventually
    (Ioi_mem_nhds (show p 3/2<p 3 by linarith [hp.2.2.1]))
  have h4 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).continuousAt.eventually
    (Iio_mem_nhds (show p 3<(p 3+1)/2 by linarith [hp.2.2.2]))
  filter_upwards [h1,h2,h3,h4] with q hq1 hq2 hq3 hq4
  ext i; fin_cases i
  · rfl
  · exact max_eq_left (le_of_lt hq1)
  · exact max_eq_left (le_of_lt hq2)
  · change min ((p 3+1)/2) (max (q 3) (p 3/2))=q 3
    rw [max_eq_left hq3.le,min_eq_right hq4.le]

theorem hessian_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ hessian x p) := by
  have hc : Continuous (Function.uncurry (fun x q ↦ gradient x (safe p q))) := by
    rw [← continuousOn_univ]
    have hmap : Continuous (fun q : ℝ×V ↦ (q.1,safe p q.2)) :=
      continuous_fst.prodMk ((safe_continuous p).comp continuous_snd)
    have hm : MapsTo (fun q : ℝ×V ↦ (q.1,safe p q.2)) univ (univ ×ˢ domain) :=
      fun q _ ↦ ⟨mem_univ _,safe_mem hp _⟩
    have hh : ContinuousOn ((fun q : ℝ×V ↦ gradient q.1 q.2) ∘
        (fun q : ℝ×V ↦ (q.1,safe p q.2))) univ :=
      ContinuousOn.comp gradient_joint hmap.continuousOn hm
    exact hh
  have hm : Measurable (fun x : ℝ ↦ fderiv ℝ (fun q : V ↦ gradient x (safe p q)) p) :=
    (measurable_fderiv_with_param ℝ hc).comp (measurable_id.prodMk (measurable_const (a:=p)))
  have heq : (fun x : ℝ ↦ hessian x p) = (fun x : ℝ ↦ fderiv ℝ (fun q : V ↦ gradient x (safe p q)) p) := by
    funext x
    have he := safe_eventually hp
    have he' : (fun q ↦ gradient x (safe p q)) =ᶠ[𝓝 p] gradient x := by
      filter_upwards [he] with q hq
      rw [hq]; rfl
    exact (he'.fderiv_eq).symm
  rw [heq]; exact hm

theorem ae_off_join {p : V} (hp : p∈domain) {μ : Measure ℝ}
    (hn : ∀ x : ℝ, μ {x}=0) :
    ∀ᵐ x ∂μ, x≠chart p 0 := by
  rw [ae_iff]
  simpa using hn (chart p 0)



noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

private theorem rankOne_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ rankOne x p) := by
  have hc := gradient_continuous hp
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp hC (b:=2*b) hab (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul (B^2)).mono'
    (rankOne_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  have h := pow_le_pow_left₀ (norm_nonneg _) (hE x p (Metric.mem_closedBall_self hr.le)) 2
  convert h using 1
  rw [mul_pow,weight_sq]

theorem hessian_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp hC (b:=b) (by linarith) (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul B).mono'
    (hessian_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  apply norm_fderiv_le_of_lip' ℝ (by positivity [show 0≤weight b x from Real.rpow_nonneg (by positivity) _] : 0≤B*weight b x)
  filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
  exact hL x q p hq (Metric.mem_closedBall_self hr.le)

theorem integral_rankOne_eq {p : V} (hp : p ∈ domain) :
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp) v]
  let prj := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have he := prj.integral_comp_comm hi
  change (∫ x, rankOne x p v i ∂law p) = (∫ x, rankOne x p v ∂law p) i at he
  rw [← he]
  have hright : (op (information p) v) i = ∑ j : Fin 4, information p i j*v j := by
    rw [show (op (information p) v) i = ((information p)*ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : ℝ) : rankOne x p v i =
      ∑ j : Fin 4, (scoreCoord x p i*scoreCoord x p j)*v j := by
    simp [rankOne,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      Real.inner_apply,scoreCoord,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _


theorem density_lip {p : V} {r C B a b : ℝ} (hr : 0<r)
    (hball : Metric.closedBall p r ⊆ domain) (hC : 0<C) (hB : 0<B)
    (hD : ∀ x q, q∈Metric.closedBall p r → density x q≤C*(1+x^2)^(-a))
    (hE : ∀ x q, q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight b x)
    (x : ℝ) (q : V) (hq : q∈Metric.closedBall p r) :
    |density x q-density x p|≤C*B*(weight b x*(1+x^2)^(-a))*‖q-p‖ := by
  have hbound (t : V) (ht : t∈Metric.closedBall p r) :
      ‖density x t • innerSL ℝ (gradient x t)‖ ≤ C*B*(weight b x*(1+x^2)^(-a)) := by
    rw [norm_smul,Real.norm_of_nonneg (density_pos x t).le,innerSL_apply_norm]
    calc
      _ ≤ (C*(1+x^2)^(-a))*(B*weight b x) :=
        mul_le_mul (hD x t ht) (hE x t ht) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun t ht ↦ (density_deriv x (hball ht)).hasFDerivWithinAt)
    hbound (convex_closedBall p r) (Metric.mem_closedBall_self hr.le) hq
  simpa [Real.norm_eq_abs] using h

noncomputable def weightedScore (q : V) (x : ℝ) := density x q • gradient x q
noncomputable def weightedDeriv (q : V) (x : ℝ) :=
  density x q • (hessian x q + rankOne x q)

theorem weightedScore_measurable {q : V} (hq : q∈domain) : Measurable (weightedScore q) :=
  (density_continuous hq).measurable.smul (gradient_measurable hq)

theorem weightedDeriv_measurable {q : V} (hq : q∈domain) : Measurable (weightedDeriv q) :=
  (density_continuous hq).measurable.smul ((hessian_measurable hq).add (rankOne_measurable hq))

theorem weightedScore_deriv (x : ℝ) {p : V} (hp : p∈domain)
    (hx : x≠chart p 0) :
    HasFDerivAt (fun q ↦ weightedScore q x) (weightedDeriv p x) p := by
  have h := (density_deriv x hp).smul (gradient_deriv x hp hx)
  refine h.congr_fderiv ?_
  ext v
  simp [weightedDeriv,rankOne,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul]

theorem weightedScore_centered {p : V} (hp : p∈domain) : (∫ x,weightedScore p x)=0 := by
  have h := centered_score hp
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
  simpa [weightedScore,ENNReal.toReal_ofReal (density_pos _ p).le] using h

theorem weightedScore_integrable {p : V} (hp : p∈domain) : Integrable (weightedScore p) := by
  have hh := gradient_integrable hp
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
  change Integrable (fun x ↦ density x p • gradient x p)
  simpa only [ENNReal.toReal_ofReal (density_pos _ p).le] using hh

theorem mean_hessian_rankOne {p : V} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  let K := Metric.closedBall p r
  have hpK : p∈K := Metric.mem_closedBall_self hr.le
  let E (x : ℝ) := C*(B+B^2)*(weight (2*b) x*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable hab).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q∈K) :
      ‖weightedScore q x-weightedScore p x‖≤E x*‖q-p‖ := by
    have he : weightedScore q x-weightedScore p x=
        (density x q-density x p) • gradient x q+
        density x p • (gradient x q-gradient x p) := by
      unfold weightedScore
      rw [sub_smul,smul_sub]; abel
    rw [he]
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,norm_smul,Real.norm_eq_abs,Real.norm_of_nonneg (density_pos x p).le]
    have h1 := mul_le_mul (density_lip hr hball hC hB hD hE x q hq)
      (hE x q hq) (norm_nonneg _) (by positivity [show 0≤weight b x from Real.rpow_nonneg (by positivity) _])
    have h2 := mul_le_mul (hD x p hpK) (hL x q p hq hpK) (norm_nonneg _) (by positivity)
    have hw : weight b x≤weight (2*b) x :=
      Real.rpow_le_rpow_of_exponent_le (by nlinarith [sq_nonneg x]) (by linarith)
    have h3 := mul_le_mul_of_nonneg_left hw
      (show 0≤C*B*(1+x^2)^(-a)*‖q-p‖ by positivity)
    have hh := weight_sq b x
    dsimp [E]
    calc
      _ ≤ C*B*((weight b x)*(1+x^2)^(-a))*‖q-p‖*(B*weight b x)+
          (C*(1+x^2)^(-a))*(B*weight b x*‖q-p‖) := add_le_add h1 h2
      _ = C*B^2*(weight (2*b) x*(1+x^2)^(-a))*‖q-p‖+
          C*B*(1+x^2)^(-a)*‖q-p‖*weight b x := by rw [← hh]; ring
      _ ≤ _ := by nlinarith only [h3]
  have hae := ae_off_join hp (μ := volume) (fun x ↦ measure_singleton x)
  obtain ⟨hi,hder⟩ := hasFDerivAt_integral_of_dominated_loc_of_lip'
    (F := weightedScore) (F' := weightedDeriv p) (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (fun q hq ↦ (weightedScore_measurable (hball hq)).aestronglyMeasurable)
    (weightedScore_integrable hp) (weightedDeriv_measurable hp).aestronglyMeasurable
    (ae_of_all _ hbound) hEi (hae.mono fun x hx ↦ weightedScore_deriv x hp hx)
  have hEq : (fun q ↦ ∫ x,weightedScore q x) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact weightedScore_centered (hball hq)
  have hz := (hder.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x,hessian x p+rankOne x p ∂law p)=0 := by
    rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous hp).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [weightedDeriv,ENNReal.toReal_ofReal (density_pos _ p).le] using hz
  rw [integral_add (hessian_integrable hp) (rankOne_integrable hp)] at hh
  exact eq_neg_of_add_eq_zero_left hh

theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ x,hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]

theorem information_symmetric {p : V} (hp : p∈domain) (v w : V) :
    ⟪op (information p) v,w⟫_ℝ=⟪op (information p) w,v⟫_ℝ := by
  rw [← integral_rankOne_eq hp,ContinuousLinearMap.integral_apply (rankOne_integrable hp) v,
    ContinuousLinearMap.integral_apply (rankOne_integrable hp) w]
  have hv := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have hw := (ContinuousLinearMap.apply ℝ V w).integrable_comp (rankOne_integrable hp)
  change Integrable (fun x ↦ rankOne x p v) (law p) at hv
  change Integrable (fun x ↦ rankOne x p w) (law p) at hw
  rw [real_inner_comm w (∫ x,rankOne x p v ∂law p),real_inner_comm v (∫ x,rankOne x p w ∂law p)]
  change (innerSL ℝ w) (∫ x,rankOne x p v ∂law p) =
    (innerSL ℝ v) (∫ x,rankOne x p w ∂law p)
  rw [← (innerSL ℝ w).integral_comp_comm hv,← (innerSL ℝ v).integral_comp_comm hw]
  apply integral_congr_ae
  filter_upwards [] with x
  simp [rankOne,ContinuousLinearMap.smulRight_apply,real_inner_smul_right,real_inner_comm w,
    real_inner_comm v, mul_comm]

theorem information_positive {p : V} (hp : p∈domain) (v : V) (hv : v≠0) :
    0<⟪op (information p) v,v⟫_ℝ := by
  rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
  exact (Matrix.posDef_iff_dotProduct_mulVec.mp (information_posDef hp)).2 (x := v.ofLp)
    (fun h ↦ hv (WithLp.ofLp_injective 2 h))


def parameter (p : V) (hp : p∈domain) : InteriorPoint V := ⟨domain,domain_open,p,hp⟩

noncomputable def relativeLikelihood {p : V} (hp : p∈domain) :
    RelativeScoreLLN.LocalData (law p) (parameter p hp) logDensity gradient (fun x ↦ hessian x p) := by
  classical
  apply Classical.choice
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  refine ⟨{
    radius := r
    radius_pos := hr
    ball_subset := hball
    deriv_log := fun x q hq ↦ log_deriv x (hball hq)
    continuous_score := ?_
    measurable_score := fun q hq ↦ gradient_measurable (hball hq)
    measurable_hessian := hessian_measurable hp
    integrable_hessian := hessian_integrable hp
    deriv_score_ae := ?_
    envelope := fun x ↦ B*weight b x
    integrable_envelope := (weight_integrable hp hC (b:=b) (by linarith)
      (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul B
    bound := ae_of_all _ fun x q hq ↦ hL x q p hq (Metric.mem_closedBall_self hr.le) }⟩
  · intro x
    exact (gradient_joint.comp (continuousOn_const.prodMk continuousOn_id)
      (fun q hq ↦ ⟨mem_univ _,hball hq⟩))
  · exact (ae_off_join hp (μ:=law p) (fun x ↦ (law_null_iff hp _).2 (measure_singleton x))).mono
      (fun x hx ↦ gradient_deriv x hp hx)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open Asymptotics.Face Asymptotics.FaceHessianCommon

theorem local_event {p : V} (hp : p∈domain) (sample : IIDSample P (law p)) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, Tendsto (fun n ↦ P {w | ¬ ∀ h : V, ‖h‖≤Face.scale n*r →
      |contrast sample logDensity p n w h -
        criterion (op (information p)) (normalizedScore sample (fun x ↦ gradient x p) n w) h|
        ≤ ε*‖h‖^2}) atTop (𝓝 0) := by
  letI := probability hp
  let H := relativeLikelihood hp
  obtain ⟨r,hr,hrH,hE⟩ := RelativeScoreLLN.uniform_score H sample (op (information p))
    (mean_hessian hp) hε
  refine ⟨r,hr,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw hgood
  apply hw
  intro h hh
  let q := Face.localMap p n h
  have hdiff : q-p=(Face.scale n)⁻¹ • h := by simp [q,add_sub_cancel_left]
  have hq : q∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,dist_eq_norm,hdiff,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le)]
    rw [← div_eq_inv_mul]
    exact (div_le_iff₀ (Face.scale_pos n)).2 (by simpa [mul_comm] using hh)
  have he : Real.sqrt (n:ℝ) • (q-p)=h := by
    rw [hdiff,← Face.scale_eq hn,smul_smul,mul_inv_cancel₀ (Face.scale_pos n).ne',one_smul]
  have hb := RelativeScoreLLN.sample_expansion H sample (op (information p))
    (information_symmetric hp) hn w hr hrH hε.le hgood hq
  simp only [parameter] at hb
  rw [he] at hb
  exact hb

theorem joint_expansions {p : V} (hp : p∈domain) (sample : IIDSample P (law p)) {D : Set V} :
    let I := matrixInformation (information_posDef hp)
    UniformExpansion P (Face.localDomain D p) (contrast sample logDensity p)
      (op (information p)) (normalizedScore sample (fun x ↦ gradient x p)) ∧
    RelativeExpansion P (Face.localDomain D p) (contrast sample logDensity p)
      (op (information p)) (normalizedScore sample (fun x ↦ gradient x p)) I.curvature := by
  dsimp only
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  constructor
  · intro R ε hε
    let R' := max 1 |R|
    have hR' : 0 < R' := zero_lt_one.trans_le (le_max_left _ _)
    let e := ε/(2*R'^2)
    have he : 0 < e := by positivity
    obtain ⟨r,hr,hE⟩ := local_event hp sample he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [hscale.eventually (eventually_gt_atTop (R'/r))] with n hnr
    apply measure_mono
    rintro w ⟨h,hh,hR,hbad⟩ hw
    have hR'' : ‖h‖ ≤ R' := hR.trans ((le_abs_self _).trans (le_max_right _ _))
    have hs : ‖h‖ ≤ Face.scale n*r := hR''.trans (le_of_lt ((div_lt_iff₀ hr).mp hnr))
    have hb := hw h hs
    have hsq := pow_le_pow_left₀ (norm_nonneg _) hR'' 2
    have hmul := mul_le_mul_of_nonneg_left hsq he.le
    have heq : e*R'^2 = ε/2 := by dsimp [e]; field_simp
    linarith [hbad.trans (hb.trans hmul),heq]
  · let I := matrixInformation (information_posDef hp)
    let κ := I.curvature
    have hk : 0 < κ := I.positive
    let e := κ/8
    have he : 0 < e := by positivity
    obtain ⟨r,hr,hE⟩ := local_event hp sample he
    refine ⟨r,hr,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
      (Eventually.of_forall fun _ ↦ zero_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    rintro w ⟨h,hh,hpos,hsmall,hbad⟩ hw
    have hb := hw h hsmall
    have hlt : e*‖h‖^2 < κ/4*‖h‖^2 :=
      mul_lt_mul_of_pos_right (by dsimp [e]; linarith) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) hlt


theorem chartLog_measurable : Measurable (fun z : ℝ×V ↦ logDensity z.1 z.2) :=
  TwoPieceStudentT2Local.chartLog_measurable.comp (measurable_fst.prodMk (chart_measurable.comp measurable_snd))

theorem sample_measurable {p : V} (s : IIDSample P (law p)) (f : Ω → V)
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s logDensity n ω (f ω)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦ chartLog_measurable.comp_aemeasurable
    ((s.law i).aemeasurable.prodMk hf)

theorem mle_limit_of_consistent {p : V} (hp : p∈domain) {D : Set V} (hd : Convex ℝ D) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m)
    (hc : Consistent P m.estimate p) :
    let I := matrixInformation (information_posDef hp)
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  letI := probability hp
  let I := matrixInformation (information_posDef hp)
  have h := joint_expansions hp s (D:=D)
  exact (Face.local_mle_limit (sample:=s) (ℓ:=logDensity) (p:=p) hd ht I
    (FaceHessianCommon.score_clt (scoreMoments hp) s) h.1 h.2 m hm hc
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ aemeasurable_const n))).1


theorem consistent {p : V} (hp : p∈domain)
    {D : Set V} (hD : D⊆chartDomain) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    Consistent P m.estimate p := by
  let mq : EstimatorSequence Ω V := ⟨fun n ↦ chart ∘ m.estimate n,
    fun n ↦ chart_measurable.comp (m.measurable_estimate n)⟩
  have hA : chart '' D⊆chartDomain := by
    rintro _ ⟨q,hq,rfl⟩; exact chart_closed_mem (hD hq)
  have hmax : MaximizesInProbability s TwoPieceStudentRegular.chartLog (chart '' D) mq := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hh
    apply hw
    refine ⟨⟨_,hh.1,rfl⟩,?_⟩
    rintro _ ⟨q,hq,rfl⟩
    exact hh.2 hq
  have hc := TwoPieceStudentFace.consistent (chart_closed_mem (hD ht)) hA
    (mem_image_of_mem chart ht) s mq hmax
  have hr : ContinuousAt report (chart p) := (report_smooth.continuousOn _ (chart_mem hp)).continuousAt
    (domain_open.mem_nhds (chart_mem hp))
  simpa [Consistent,mq,Function.comp_def,report_chart] using consistent_map hc hr

theorem mle_limit_restricted {p : V} (hp : p∈domain) (hshape : p 3=1/2)
    {D : Set V} (hD : D⊆chartDomain) (hd : Convex ℝ D) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    let I := matrixInformation (information_posDef hp)
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) := by
  have hc := consistent hp hD ht s m hm
  exact ⟨hc,mle_limit_of_consistent hp hd ht s m hm hc⟩

def heldMean (μ : ℝ) : Set V := chartDomain ∩ {p | p 0=μ}
def heldMeanSkew (μ k : ℝ) : Set V := heldMean μ ∩ TwoPieceStudentT2.heldSkew k

theorem heldMean_convex (μ : ℝ) : Convex ℝ (heldMean μ) :=
  TwoPieceStudentT2.chart_convex.inter
    ((convex_singleton μ).linear_preimage (pr 0).toLinearMap)

theorem tangent_heldMean {p : V} {μ : ℝ} (hp : p∈heldMean μ) (hshape : p 3=1/2) :
    tangent (heldMean μ) p={h | h 3≤0 ∧ h 0=0} := by
  apply Subset.antisymm
  · apply closure_minimal _ ((isClosed_le (PiLp.continuous_apply 2 _ 3) continuous_const).inter
      (isClosed_eq (PiLp.continuous_apply 2 _ 0) continuous_const))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap p n h∈heldMean μ := hn
    have hfirst : h∈tangent chartDomain p := subset_closure (mem_iUnion.mpr ⟨n,hq.1⟩)
    rw [TwoPieceStudentT2.tangent_t2 hp.1 hshape] at hfirst
    refine ⟨hfirst,?_⟩
    have he : p 0=μ := hp.2
    have hh' : p 0+(Face.scale n)⁻¹*h 0=μ := hq.2
    have hmul : (Face.scale n)⁻¹*h 0=0 := by rw [he] at hh'; linarith
    exact (mul_eq_zero.mp hmul).resolve_left (inv_ne_zero (Face.scale_pos n).ne')
  · intro h hh
    have hs : ∀ᶠ n in atTop, Face.localMap p n h∈domain :=
      (TwoPieceStudentT2.localMap_tends p h).eventually
        (domain_open.mem_nhds (TwoPieceStudentT2.ambient_truth hp.1 hshape))
    obtain ⟨n,hn⟩ := hs.exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap p n h∈heldMean μ from
      ⟨⟨hn.1,hn.2.1,hn.2.2.1.le,?_⟩,?_⟩⟩
    · change p 3+(Face.scale n)⁻¹*h 3≤1/2
      rw [hshape]
      exact add_le_of_nonpos_right (mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (Face.scale_pos n).le) hh.1)
    · change p 0+(Face.scale n)⁻¹*h 0=μ
      rw [show h 0=0 from hh.2,mul_zero,add_zero]
      exact hp.2

theorem tangent_heldMeanSkew {p : V} {μ k : ℝ} (hp : p∈heldMeanSkew μ k) (hshape : p 3=1/2) :
    tangent (heldMeanSkew μ k) p={h | h 3≤0 ∧ h 0=0 ∧ h 2=k^2*h 1} := by
  apply Subset.antisymm
  · apply closure_minimal _ ((isClosed_le (PiLp.continuous_apply 2 _ 3) continuous_const).inter
      ((isClosed_eq (PiLp.continuous_apply 2 _ 0) continuous_const).inter
        (isClosed_eq (PiLp.continuous_apply 2 _ 2) (continuous_const.mul (PiLp.continuous_apply 2 _ 1)))))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap p n h∈heldMeanSkew μ k := hn
    have hm : h∈tangent (heldMean μ) p := subset_closure (mem_iUnion.mpr ⟨n,hq.1⟩)
    have hk : h∈tangent (TwoPieceStudentT2.heldSkew k) p := subset_closure (mem_iUnion.mpr ⟨n,hq.2⟩)
    rw [tangent_heldMean hp.1 hshape] at hm
    rw [TwoPieceStudentT2.tangent_heldSkew hp.2 hshape] at hk
    exact ⟨hm.1,hm.2,hk.2⟩
  · intro h hh
    have hs : ∀ᶠ n in atTop, Face.localMap p n h∈domain :=
      (TwoPieceStudentT2.localMap_tends p h).eventually
        (domain_open.mem_nhds (TwoPieceStudentT2.ambient_truth hp.1.1 hshape))
    obtain ⟨n,hn⟩ := hs.exists
    have hq : Face.localMap p n h∈chartDomain := by
      refine ⟨hn.1,hn.2.1,hn.2.2.1.le,?_⟩
      change p 3+(Face.scale n)⁻¹*h 3≤1/2
      rw [hshape]
      exact add_le_of_nonpos_right (mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (Face.scale_pos n).le) hh.1)
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap p n h∈heldMeanSkew μ k from ⟨⟨hq,?_⟩,⟨hq,?_⟩⟩⟩
    · change p 0+(Face.scale n)⁻¹*h 0=μ
      rw [show h 0=0 from hh.2.1,mul_zero,add_zero]
      exact hp.1.2
    · change p 2+(Face.scale n)⁻¹*h 2=k^2*(p 1+(Face.scale n)⁻¹*h 1)
      rw [show p 2=k^2*p 1 from hp.2.2,show h 2=k^2*h 1 from hh.2.2]
      ring

theorem hold_mean {p : V} {μ : ℝ} (hp : p∈heldMean μ) (hshape : p 3=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity (heldMean μ) m) :
    let I := matrixInformation (information_posDef (TwoPieceStudentT2.ambient_truth hp.1 hshape))
    let b := argmax (C:=tangent (heldMean μ) p) isClosed_closure (zero_mem_tangent _ _ hp) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) :=
  mle_limit_restricted (TwoPieceStudentT2.ambient_truth hp.1 hshape) hshape
    inter_subset_left (heldMean_convex μ) hp s m hm

theorem hold_mean_skew {p : V} {μ k : ℝ} (hp : p∈heldMeanSkew μ k) (hshape : p 3=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity (heldMeanSkew μ k) m) :
    let I := matrixInformation (information_posDef (TwoPieceStudentT2.ambient_truth hp.1.1 hshape))
    let b := argmax (C:=tangent (heldMeanSkew μ k) p) isClosed_closure (zero_mem_tangent _ _ hp) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) :=
  mle_limit_restricted (TwoPieceStudentT2.ambient_truth hp.1.1 hshape) hshape
    (show heldMeanSkew μ k ⊆ chartDomain from fun _ hu ↦ hu.1.1) ((heldMean_convex μ).inter (TwoPieceStudentT2.heldSkew_convex k)) hp s m hm

/-- Transfer from the mean chart to ordinary public coefficients. -/
theorem reported_limit {p : V} (hp : p∈domain) (hshape : p 3=1/2)
    {D : Set V} (hD : D⊆chartDomain) (hd : Convex ℝ D) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    let I := matrixInformation (information_posDef hp)
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    let φ := TwoPieceStudentT2.report ∘ chart
    let A := (fderiv ℝ TwoPieceStudentT2.ordinaryReport (chart p)).comp (Dchart p)
    TendstoInDistribution (rootNError (fun n ↦ φ ∘ m.estimate n) (φ p)) atTop
      (A ∘ b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) :=
  Reparam.delta_method ((TwoPieceStudentT2.report_deriv (chart_mem hp)).comp p (chart_deriv hp))
    (TwoPieceStudentT2.report_measurable.comp chart_measurable)
    (mle_limit_restricted hp hshape hD hd ht s m hm).2

end Asymptotics.TwoPieceStudentT2Mean

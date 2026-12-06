module

public import Asymptotics.Families.TwoPieceStudentNormalScore
public import Asymptotics.Families.TwoPieceStudentFaceConfine
public import Asymptotics.Families.TwoPieceNormalLocal
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentNormalInformation

open TwoPieceStudentRegular (V chartDomain chartDensity chartLog normalFaceScore normalFaceScore_independent)
open TwoPieceStudentFace (law)
local notation "N" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 4)

noncomputable def natural (p : V) : N := WithLp.toLp 2 ![p 0,p 1,p 2]
noncomputable def report (p : V) := TwoPieceNormalRegular.report (natural p)

theorem natural_mem {p : V} (hp : p∈chartDomain) :
    natural p∈TwoPieceNormalRegular.domain := ⟨hp.1,hp.2.1⟩

theorem law_eq {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
    law p=TwoPieceNormalRegular.law (report p) := by
  have he : (WithLp.toLp 2 ![p 0,p 1,p 2,0] : V)=p := by
    ext i
    fin_cases i
    · rfl
    · rfl
    · rfl
    · exact ht.symm
  unfold law TwoPieceNormalRegular.law
  congr 1
  funext x
  unfold chartDensity TwoPieceNormalRegular.density report TwoPieceNormalRegular.naturalDensity
  rw [TwoPieceNormalRegular.chart_report (natural_mem hp)]
  change ENNReal.ofReal (exp (chartLog x p)) =
    ENNReal.ofReal (exp (TwoPieceNormalRegular.naturalLog x (natural p)))
  rw [← he, TwoPieceStudentRegular.chartLog_normal_face (p 0) (p 1) (p 2) x hp.1 hp.2.1]
  rfl

theorem weight_integrable {p : V} (hp : p∈chartDomain) (ht : p 3=0) (k : ℕ) :
    Integrable (fun x : ℝ ↦ (1+|x|)^k) (law p) := by
  rw [law_eq hp ht]
  exact TwoPieceNormalRegular.weight_integrable
    (TwoPieceNormalRegular.report_mem (natural_mem hp)) k

/-- Signed standardized residual written with continuous positive parts. -/
noncomputable def residual (p : V) (x : ℝ) :=
  max (x-p 0) 0/p 2-max (p 0-x) 0/p 1

theorem residual_eq (p : V) (x : ℝ) :
    residual p x=(x-p 0)/(if x<p 0 then p 1 else p 2) := by
  unfold residual
  by_cases h : x<p 0
  · rw [ite_eq_left h,max_eq_right (sub_nonpos.mpr h.le),max_eq_left (sub_nonneg.mpr h.le)]
    ring
  · have hh := le_of_not_gt h
    rw [ite_eq_right h,max_eq_left (sub_nonneg.mpr hh),max_eq_right (sub_nonpos.mpr hh)]
    ring

theorem residual_continuous (p : V) : Continuous (residual p) := by
  unfold residual
  fun_prop

noncomputable def score (p : V) (x : ℝ) : V := normalFaceScore (p 0) (p 1) (p 2) x
noncomputable def coord (p : V) (x : ℝ) (i : Fin 4) := score p x i

theorem coord_eq_natural (p : V) (x : ℝ) (i : Fin 3) :
    coord p x i.castSucc=TwoPieceNormalRegular.naturalCoord x (natural p) i := by
  by_cases h : x<p 0
  · fin_cases i <;> simp [coord,score,normalFaceScore,TwoPieceNormalRegular.naturalCoord,
      TwoPieceNormalRegular.leftPart,TwoPieceNormalRegular.rightPart,natural,h,
      max_eq_left (sub_nonneg.mpr h.le),max_eq_right (sub_nonpos.mpr h.le),div_eq_mul_inv] <;> ring
  · have hh := le_of_not_gt h
    fin_cases i <;> simp [coord,score,normalFaceScore,TwoPieceNormalRegular.naturalCoord,
      TwoPieceNormalRegular.leftPart,TwoPieceNormalRegular.rightPart,natural,h,
      max_eq_left (sub_nonneg.mpr hh),max_eq_right (sub_nonpos.mpr hh),div_eq_mul_inv] <;> ring

theorem coord_shape (p : V) (x : ℝ) :
    coord p x 3=((residual p x)^4-2*(residual p x)^2-1)/4 := by
  rw [residual_eq]
  rfl

theorem coord_continuous (p : V) (i : Fin 4) : Continuous (fun x ↦ coord p x i) := by
  refine Fin.lastCases ?_ (fun j ↦ ?_) i
  · simp_rw [show (Fin.last 3 : Fin 4)=3 from rfl,coord_shape]
    exact (((residual_continuous p).pow 4).sub (continuous_const.mul ((residual_continuous p).pow 2))).sub continuous_const |>.div_const 4
  · simp_rw [coord_eq_natural]
    exact TwoPieceNormalRegular.naturalCoord_continuous _ _

theorem score_continuous (p : V) : Continuous (score p) :=
  (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp (continuous_pi fun i ↦ coord_continuous p i)

theorem residual_bound {p : V} (hp : p∈chartDomain) :
    ∃ C>0, ∀ x, |residual p x|≤C*(1+|x|) := by
  let C := (1+|p 0|)*((p 1)⁻¹+(p 2)⁻¹)
  refine ⟨C,by dsimp [C]; positivity [hp.1,hp.2.1],fun x ↦ ?_⟩
  have h : |x-p 0|≤(1+|p 0|)*(1+|x|) := by
    have hh := abs_sub x (p 0)
    nlinarith [abs_nonneg x,abs_nonneg (p 0),mul_nonneg (abs_nonneg x) (abs_nonneg (p 0))]
  rw [residual_eq]
  by_cases hx : x<p 0
  · rw [ite_eq_left hx,abs_div,abs_of_pos hp.1,div_eq_mul_inv]
    have hb := mul_le_mul_of_nonneg_right h (inv_nonneg.mpr hp.1.le)
    dsimp [C]
    nlinarith only [hb,mul_nonneg (show 0≤(1+|p 0|)*(1+|x|) by positivity) (inv_nonneg.mpr hp.2.1.le)]
  · rw [ite_eq_right hx,abs_div,abs_of_pos hp.2.1,div_eq_mul_inv]
    have hb := mul_le_mul_of_nonneg_right h (inv_nonneg.mpr hp.2.1.le)
    dsimp [C]
    nlinarith only [hb,mul_nonneg (show 0≤(1+|p 0|)*(1+|x|) by positivity) (inv_nonneg.mpr hp.1.le)]

theorem shape_bound {p : V} (hp : p∈chartDomain) :
    ∃ B>0, ∀ x, |coord p x 3|≤B*(1+|x|)^4 := by
  obtain ⟨C,hC,hb⟩ := residual_bound hp
  refine ⟨(C^4+2*C^2+1)/4,by positivity,fun x ↦ ?_⟩
  let W := 1+|x|
  have hW : 1≤W := by dsimp [W]; linarith [abs_nonneg x]
  have h2 := pow_le_pow_left₀ (abs_nonneg (residual p x)) (hb x) 2
  have h4 := pow_le_pow_left₀ (abs_nonneg (residual p x)) (hb x) 4
  rw [sq_abs,mul_pow] at h2
  rw [show |residual p x|^4=(residual p x)^4 by calc |residual p x|^4 = (|residual p x|^2)^2 := by ring
      _ = (residual p x)^4 := by rw [sq_abs]; ring,mul_pow] at h4
  change (residual p x)^2≤C^2*W^2 at h2
  change (residual p x)^4≤C^4*W^4 at h4
  have h24 : W^2≤W^4 := pow_le_pow_right₀ hW (by omega)
  have h14 : 1≤W^4 := one_le_pow₀ hW
  rw [coord_shape,abs_div,abs_of_pos (by norm_num : (0:ℝ)<4)]
  apply (div_le_iff₀ (by norm_num : (0:ℝ)<4)).2
  rw [show (residual p x)^4-2*(residual p x)^2-1=(residual p x)^4-(2*(residual p x)^2+1) by ring]
  have he := abs_sub ((residual p x)^4) (2*(residual p x)^2+1)
  rw [abs_of_nonneg (by positivity : 0≤(residual p x)^4),abs_of_nonneg (by positivity : 0≤2*(residual p x)^2+1)] at he
  change |(residual p x)^4-(2*(residual p x)^2+1)|≤((C^4+2*C^2+1)/4)*W^4*4
  nlinarith only [he,h2,h4,h14,mul_le_mul_of_nonneg_left h24 (sq_nonneg C)]

theorem coord_square_integrable {p : V} (hp : p∈chartDomain) (ht : p 3=0) (i : Fin 4) :
    Integrable (fun x ↦ (coord p x i)^2) (law p) := by
  refine Fin.lastCases ?_ (fun j ↦ ?_) i
  · change Integrable (fun x ↦ (coord p x 3)^2) (law p)
    obtain ⟨B,hB,hb⟩ := shape_bound hp
    apply ((weight_integrable hp ht 8).const_mul (B^2)).mono'
      ((coord_continuous p 3).pow 2).aestronglyMeasurable
    filter_upwards [] with x
    change ‖(coord p x 3)^2‖≤B^2*(1+|x|)^8
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    have hh := pow_le_pow_left₀ (abs_nonneg (coord p x 3)) (hb x) 2
    rw [sq_abs,mul_pow,← pow_mul] at hh
    exact hh
  · obtain ⟨B,hB,hb,_⟩ := TwoPieceNormalRegular.natural_score_envelopes
      (K:={natural p}) isCompact_singleton (singleton_subset_iff.mpr (natural_mem hp))
    apply ((weight_integrable hp ht 4).const_mul (B^2)).mono'
      ((coord_continuous p j.castSucc).pow 2).aestronglyMeasurable
    filter_upwards [] with x
    change ‖(coord p x j.castSucc)^2‖≤B^2*(1+|x|)^4
    rw [Real.norm_of_nonneg (sq_nonneg _),coord_eq_natural]
    have hi := PiLp.norm_apply_le (TwoPieceNormalRegular.naturalGradient x (natural p)) j
    change ‖TwoPieceNormalRegular.naturalCoord x (natural p) j‖≤_ at hi
    have hh := pow_le_pow_left₀ (norm_nonneg _) (hi.trans (hb x (natural p) (mem_singleton _))) 2
    rw [Real.norm_eq_abs,sq_abs,mul_pow,← pow_mul] at hh
    exact hh

theorem coord_memLp {p : V} (hp : p∈chartDomain) (ht : p 3=0) (i : Fin 4) :
    MemLp (fun x ↦ coord p x i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (coord_continuous p i).aestronglyMeasurable).2
    (coord_square_integrable hp ht i)

noncomputable def information (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ coord p x i) (fun x ↦ coord p x j) (law p)

theorem score_projection_memLp {p : V} (hp : p∈chartDomain) (ht : p 3=0) (v : V) :
    MemLp (fun x ↦ ⟪score p x,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (coord_memLp hp ht i).mul_const (v i)

theorem score_variance {p : V} (hp : p∈chartDomain) (ht : p 3=0) (v : V) :
    Var[fun x ↦ ⟪score p x,v⟫_ℝ; law p]=⟪op (information p) v,v⟫_ℝ := by
  let := TwoPieceStudentFace.probability hp
  have h := coord_memLp hp ht
  rw [← covariance_self (score_projection_memLp hp ht v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  change covariance (fun x ↦ ∑ i : Fin 4, coord p x i*v i)
    (fun x ↦ ∑ j : Fin 4, coord p x j*v j) (law p)=_
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem projection_independent {p : V} (hp : p∈chartDomain) {v : V} {k : ℝ}
    (h : ∀ x, ⟪score p x,v⟫_ℝ=k) : v=0 := by
  apply normalFaceScore_independent (p 0) (p 1) (p 2) hp.1 hp.2.1 v k
  intro x
  have hh := h x
  simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_four,score] at hh
  linarith only [hh]

theorem information_posDef {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
    (information p).PosDef := by
  let := TwoPieceStudentFace.probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0<Var[fun y ↦ ⟪score p y,v⟫_ℝ;law p] by
    rw [score_variance hp ht,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp ht v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (TwoPieceStudentFace.law_null_iff hp A).mp hA
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae) ((score_continuous p).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (projection_independent hp (congrFun he)))

theorem naturalGradient_integrable {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
    Integrable (fun x ↦ TwoPieceNormalRegular.naturalGradient x (natural p)) (law p) := by
  obtain ⟨B,hB,hb,_⟩ := TwoPieceNormalRegular.natural_score_envelopes
    (K:={natural p}) isCompact_singleton (singleton_subset_iff.mpr (natural_mem hp))
  exact ((weight_integrable hp ht 2).const_mul B).mono'
    (TwoPieceNormalRegular.naturalGradient_continuous (natural p)).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hb x (natural p) (mem_singleton _))

theorem naturalGradient_mean {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
    (∫ x,TwoPieceNormalRegular.naturalGradient x (natural p) ∂law p)=0 := by
  let r := report p
  have hr := TwoPieceNormalRegular.report_mem (natural_mem hp)
  let A := TwoPieceNormalRegular.Dchart r
  have hs : Function.Surjective A := TwoPieceNormalRegular.chart_deriv_surjective hr
  have hchart : TwoPieceNormalRegular.chart r=natural p := TwoPieceNormalRegular.chart_report (natural_mem hp)
  have h := TwoPieceNormalRegular.centered_score hr
  change (∫ x,TwoPieceNormalRegular.gradient x r ∂TwoPieceNormalRegular.law (report p))=0 at h
  rw [← law_eq hp ht] at h
  simp only [TwoPieceNormalRegular.gradient,hchart] at h
  have h' : A.adjoint (∫ x,TwoPieceNormalRegular.naturalGradient x (natural p) ∂law p)=0 := by
    rw [← A.adjoint.integral_comp_comm (naturalGradient_integrable hp ht)]
    exact h
  let y := ∫ x,TwoPieceNormalRegular.naturalGradient x (natural p) ∂law p
  obtain ⟨v,hv⟩ := hs y
  have he : ⟪y,y⟫_ℝ=0 := by
    calc
      ⟪y,y⟫_ℝ = ⟪y,A v⟫_ℝ := by rw [hv]
      _ = ⟪A.adjoint y,v⟫_ℝ := (ContinuousLinearMap.adjoint_inner_left _ _ _).symm
      _ = 0 := by rw [show A.adjoint y=0 from h']; simp
  exact inner_self_eq_zero.mp he

theorem nuisance_mean {p : V} (hp : p∈chartDomain) (ht : p 3=0) (i : Fin 3) :
    (∫ x,coord p x i.castSucc ∂law p)=0 := by
  simp_rw [coord_eq_natural]
  let P := PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i
  change (∫ x,P (TwoPieceNormalRegular.naturalGradient x (natural p)) ∂law p)=0
  rw [P.integral_comp_comm (naturalGradient_integrable hp ht),naturalGradient_mean hp ht,map_zero]

open TwoPieceStudentRegular (kernel kernel_even sideDensity_eq)

theorem kernel_zero_pdf (x : ℝ) : kernel 0 x=gaussianPDFReal 0 1 x := by
  have he : (WithLp.toLp 2 ![0,0,0] : N)=0 := by ext i; fin_cases i <;> rfl
  unfold kernel StudentCommon.density
  rw [he]
  exact Face.StudentT.truth_density x

/-- The squared and fourth standardized residual moments are exactly the
standard normal moments, even when the two widths differ. -/
theorem residual_even_moment {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (k : ℕ) (hk : Even k) (hm : 0<∫ x : ℝ, x^k ∂gaussianReal 0 1) :
    (∫ x,residual p x^k ∂law p)=∫ x : ℝ,x^k ∂gaussianReal 0 1 := by
  let g (x : ℝ) := kernel 0 x*x^k
  let M := ∫ x : ℝ,x^k ∂gaussianReal 0 1
  have hg : (∫ x,g x)=M := by
    unfold g M
    rw [integral_gaussianReal_eq_integral_smul (by norm_num : (1:ℝ≥0)≠0)]
    simp_rw [kernel_zero_pdf,smul_eq_mul]
  have hM : 0<M := hm
  have hgi : Integrable g := Integrable.of_integral_ne_zero (hg.trans_ne hM.ne')
  have hge (x : ℝ) : g (-x)=g x := by
    unfold g
    rw [kernel_even, hk.neg_pow]
  have hhalf : (∫ x in Ioi (0:ℝ),g x)=M/2 := by
    have hs := integral_add_compl (s:=Ioi (0:ℝ)) measurableSet_Ioi hgi
    rw [compl_Ioi] at hs
    have he := integral_comp_neg_Ioi 0 g
    simp_rw [hge,neg_zero] at he
    linarith [hg]
  let f (x : ℝ) := g (x/(if x<0 then p 1 else p 2))
  have he (x : ℝ) : chartDensity x p*residual p x^k=2/(p 1+p 2)*f (x-p 0) := by
    rw [residual_eq]
    unfold chartDensity chartLog f g
    by_cases h : x<p 0
    · rw [ite_eq_left h,ite_eq_left (sub_neg.mpr h),sideDensity_eq hp 1 (Or.inl rfl),ht]
      simp only [ite_eq_left h]
      ring
    · rw [ite_eq_right h,ite_eq_right (not_lt_of_ge (sub_nonneg.mpr (le_of_not_gt h))),
        sideDensity_eq hp 2 (Or.inr rfl),ht]
      simp only [ite_eq_right h]
      ring
  have hscale (b : ℝ) (hb : 0<b) : (∫ x in Ioi (0:ℝ),g (x/b))=b*M/2 := by
    simp_rw [div_eq_mul_inv]
    rw [integral_comp_mul_right_Ioi _ _ (inv_pos.mpr hb),zero_mul,inv_inv,smul_eq_mul,hhalf]
    ring
  have hL : (∫ x in Iio (0:ℝ), f x)=p 1*M/2 := by
    rw [setIntegral_congr_fun measurableSet_Iio (fun x hx ↦ by unfold f; rw [ite_eq_left (show x<0 from hx)])]
    rw [← integral_Iic_eq_integral_Iio,← hscale (p 1) hp.1]
    have h := integral_comp_neg_Ioi 0 (fun x : ℝ ↦ g (x/p 1))
    simpa [neg_div,hge] using h.symm
  have hR : (∫ x in Ioi (0:ℝ),f x)=p 2*M/2 := by
    rw [setIntegral_congr_fun measurableSet_Ioi (fun x hx ↦ by unfold f; rw [ite_eq_right (not_lt_of_ge hx.le)])]
    exact hscale (p 2) hp.2.1
  have hiL : IntegrableOn f (Iio 0) :=
    Integrable.of_integral_ne_zero (by rw [hL]; positivity [hp.1])
  have hiR : IntegrableOn f (Ioi 0) :=
    Integrable.of_integral_ne_zero (by rw [hR]; positivity [hp.2.1])
  have hiR' : IntegrableOn f (Ici 0) := (integrableOn_Ici_iff_integrableOn_Ioi).2 hiR
  have hi : Integrable f := by
    rw [← integrableOn_univ,← union_compl_self (Iio (0:ℝ)),integrableOn_union,compl_Iio]
    exact ⟨hiL,hiR'⟩
  rw [law,integral_withDensity_eq_integral_toReal_smul
    (TwoPieceStudentFace.density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (TwoPieceStudentRegular.chartDensity_pos _ p).le,smul_eq_mul,he]
  rw [integral_const_mul,integral_sub_right_eq_self f (p 0),
    ← integral_add_compl measurableSet_Iio hi,compl_Iio,integral_Ici_eq_integral_Ioi,hL,hR]
  field_simp [(add_pos hp.1 hp.2.1).ne'] <;> ring

theorem residual_power_integrable {p : V} (hp : p∈chartDomain) (ht : p 3=0) (k : ℕ) :
    Integrable (fun x ↦ residual p x^k) (law p) := by
  obtain ⟨C,hC,hb⟩ := residual_bound hp
  apply ((weight_integrable hp ht k).const_mul (C^k)).mono'
    ((residual_continuous p).pow k).aestronglyMeasurable
  filter_upwards [] with x
  change ‖residual p x^k‖≤C^k*(1+|x|)^k
  rw [Real.norm_eq_abs,abs_pow]
  simpa only [mul_pow] using pow_le_pow_left₀ (abs_nonneg _) (hb x) k

theorem shape_mean {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
    (∫ x,coord p x 3 ∂law p)=0 := by
  let := TwoPieceStudentFace.probability hp
  obtain ⟨h2,h4,_,_⟩ := Face.StudentT.gaussian_even_moments
  have he2 := residual_even_moment hp ht 2 (by decide) (by rw [h2]; norm_num)
  have he4 := residual_even_moment hp ht 4 (by decide) (by rw [h4]; norm_num)
  simp_rw [coord_shape]
  have hi : Integrable (fun x ↦ 2*residual p x^2) (law p) := (residual_power_integrable hp ht 2).const_mul 2
  have hj : Integrable (fun x ↦ residual p x^4-2*residual p x^2) (law p) := (residual_power_integrable hp ht 4).sub hi
  rw [integral_div,integral_sub hj (integrable_const (1:ℝ)),
    integral_sub (residual_power_integrable hp ht 4) hi,
    integral_const_mul,he2,he4,h2,h4]
  norm_num

theorem coord_mean {p : V} (hp : p∈chartDomain) (ht : p 3=0) (i : Fin 4) :
    (∫ x,coord p x i ∂law p)=0 := by
  refine Fin.lastCases ?_ (fun j ↦ nuisance_mean hp ht j) i
  exact shape_mean hp ht

theorem score_projection_mean {p : V} (hp : p∈chartDomain) (ht : p 3=0) (v : V) :
    (∫ x,⟪score p x,v⟫_ℝ ∂law p)=0 := by
  let := TwoPieceStudentFace.probability hp
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum]
  · apply Finset.sum_eq_zero
    intro i _
    change (∫ x,coord p x i*v i ∂law p)=0
    rw [integral_mul_const,coord_mean hp ht,zero_mul]
  · intro i _
    exact ((coord_memLp hp ht i).integrable (by norm_num)).mul_const _

theorem scoreMoments {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
    ScoreMoments (law p) (score p) (information p) :=
  ⟨information_posDef hp ht,(score_continuous p).measurable,
    score_projection_memLp hp ht,score_projection_mean hp ht,score_variance hp ht⟩

end Asymptotics.TwoPieceStudentNormalInformation

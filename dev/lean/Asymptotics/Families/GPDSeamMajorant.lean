module

public import Asymptotics.Families.GPDPositiveJoint
public import Asymptotics.Families.MovingSupportSlack
public import Asymptotics.Families.FrechetMajorantVector
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

set_option linter.style.header false

/-! A polynomial upper comparison across the exponential seam. -/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix InnerProductSpace
open RealInnerProductSpace
namespace Asymptotics.Endpoint.GPDJoint

noncomputable def seamPoly (z : ℝ) : ℝ := 1-z/2+z^2/3-z^3/4

noncomputable def seamRemainder (z : ℝ) : ℝ :=
  log (1+z)-z*seamPoly z

theorem seamRemainder_deriv {z : ℝ} (hz : -1<z) :
    HasDerivAt seamRemainder (z^4/(1+z)) z := by
  have h : 1+z≠0 := by linarith
  have hlog := ((hasDerivAt_id z).const_add 1).log h
  have hpoly := ((((hasDerivAt_id z).div_const 2).const_sub 1).add
    (((hasDerivAt_id z).pow 2).div_const 3)).sub
    (((hasDerivAt_id z).pow 3).div_const 4)
  have hh := hlog.sub ((hasDerivAt_id z).mul hpoly)
  convert hh using 1
  · funext t; unfold seamRemainder seamPoly; rfl
  · simp only [id_eq,one_mul,Pi.add_apply,Pi.sub_apply,Pi.pow_apply]
    field_simp [h]
    ring

theorem seamRemainder_monotone : MonotoneOn seamRemainder (Ioi (-1:ℝ)) := by
  apply monotoneOn_of_deriv_nonneg (convex_Ioi _)
  · intro z hz; exact (seamRemainder_deriv hz).continuousAt.continuousWithinAt
  · intro z hz; exact (seamRemainder_deriv (interior_subset hz)).differentiableAt.differentiableWithinAt
  · intro z hz
    have h : -1<z := interior_subset hz
    rw [(seamRemainder_deriv h).deriv]
    exact div_nonneg (by positivity) (by linarith)

theorem seamRemainder_zero : seamRemainder 0=0 := by simp [seamRemainder]

theorem seamRatio_lower {y ξ : ℝ} (hy : 0≤y) (hf : 0<1+ξ*y) :
    y*seamPoly (ξ*y) ≤ UnivariateML.GPD.logRatio y ξ := by
  by_cases hξ : ξ=0
  · simp [hξ,UnivariateML.GPD.logRatio,seamPoly]
  rw [UnivariateML.GPD.logRatio,if_neg hξ]
  have hz : -1<ξ*y := by linarith
  rcases lt_or_gt_of_ne hξ with hn|hp
  · apply (le_div_iff_of_neg hn).mpr
    have hh := seamRemainder_monotone hz (show (0:ℝ)∈Ioi (-1) by norm_num)
      (mul_nonpos_of_nonpos_of_nonneg hn.le hy)
    rw [seamRemainder_zero] at hh
    unfold seamRemainder at hh
    nlinarith
  · apply (le_div_iff₀ hp).mpr
    have hh := seamRemainder_monotone (show (0:ℝ)∈Ioi (-1) by norm_num) hz
      (mul_nonneg hp.le hy)
    rw [seamRemainder_zero] at hh
    unfold seamRemainder at hh
    nlinarith

theorem seamRemainder_bound {z : ℝ} (hz : |z|≤1/2) :
    |seamRemainder z|≤2*|z|^5 := by
  let K := Icc (-|z|) |z|
  have hder (t : ℝ) (ht : t∈K) :
      HasDerivAt seamRemainder (t^4/(1+t)) t :=
    seamRemainder_deriv (by have h := ht.1; change -|z|≤t at h; linarith)
  have hb (t : ℝ) (ht : t∈K) : ‖t^4/(1+t)‖≤2*|z|^4 := by
    have h : |t|≤|z| := abs_le.mpr ht
    have hp : 1/2≤1+t := by linarith [ht.1]
    rw [Real.norm_eq_abs,abs_div,abs_pow,abs_of_nonneg (by linarith : 0≤1+t)]
    apply (div_le_iff₀ (by linarith : 0<1+t)).mpr
    have hh := pow_le_pow_left₀ (abs_nonneg t) h 4
    nlinarith [mul_nonneg (sq_nonneg (|z|^2)) (show 0≤t+1/2 by linarith)]
  have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun t ht ↦ (hder t ht).hasFDerivAt.hasFDerivWithinAt)
    (fun t ht ↦ by simpa using hb t ht)
    (convex_Icc (-|z|) |z|) (show (0:ℝ)∈K from ⟨neg_nonpos.mpr (abs_nonneg _),abs_nonneg _⟩)
    (show z∈K from ⟨neg_abs_le _,le_abs_self _⟩)
  simpa [seamRemainder_zero,Real.norm_eq_abs,pow_succ,mul_assoc] using h

theorem seamRatio_gap {y ξ : ℝ} (hy : 0≤y) (hz : |ξ*y|≤1/2) :
    |UnivariateML.GPD.logRatio y ξ-y*seamPoly (ξ*y)|≤2*|ξ|^4*y^5 := by
  by_cases hξ : ξ=0
  · simp [hξ,UnivariateML.GPD.logRatio,seamPoly]
  rw [UnivariateML.GPD.logRatio,if_neg hξ,show log (1+ξ*y)/ξ-y*seamPoly (ξ*y)=
      seamRemainder (ξ*y)/ξ by unfold seamRemainder; field_simp,abs_div]
  apply (div_le_iff₀ (abs_pos.mpr hξ)).mpr
  have h := seamRemainder_bound hz
  rw [abs_mul,abs_of_nonneg hy,mul_pow] at h
  convert h using 1 <;> ring

/-- Smooth majorant at the exponential seam, in reported coordinates. -/
noncomputable def seamUpper (x : ℝ) (q : V) : ℝ :=
  -log (q 0)-(1+q 1)*(x/q 0)*seamPoly (q 1*(x/q 0))

theorem seamUpper_majorizes {x : ℝ} {q : V}
    (hs : 0<q 0) (hx : 0≤x) (hξ : -1<q 1) (hf : 0<1+q 1*x/q 0) :
    log (density x (q 0) (q 1)) ≤ seamUpper x q := by
  rw [density_interior hs hx hξ.le hf,log_div (exp_pos _).ne' hs.ne',log_exp]
  have hh := mul_le_mul_of_nonneg_left
    (seamRatio_lower (div_nonneg hx hs.le) (by simpa [mul_div_assoc] using hf))
    (show 0≤1+q 1 by linarith)
  unfold seamUpper
  linarith

theorem seamUpper_gap {x : ℝ} {q : V} (hs : 0<q 0) (hx : 0≤x)
    (hξ : -1<q 1) (hz : |q 1*(x/q 0)|≤1/2) :
    |seamUpper x q-log (density x (q 0) (q 1))|≤
      |1+q 1| * (2 * |q 1|^4*(x/q 0)^5) := by
  have hf : 0<1+q 1*x/q 0 := by
    rw [mul_div_assoc]
    linarith [(abs_le.mp hz).1]
  rw [density_interior hs hx hξ.le hf,log_div (exp_pos _).ne' hs.ne',log_exp]
  unfold seamUpper
  rw [show -log (q 0)-(1+q 1)*(x/q 0)*seamPoly (q 1*(x/q 0))-
      (-((1+q 1)*UnivariateML.GPD.logRatio (x/q 0) (q 1))-log (q 0)) =
      (1+q 1)*(UnivariateML.GPD.logRatio (x/q 0) (q 1)-(x/q 0)*seamPoly (q 1*(x/q 0))) by ring,
    abs_mul]
  exact mul_le_mul_of_nonneg_left (seamRatio_gap (div_nonneg hx hs.le) hz) (abs_nonneg _)

theorem exponential_raw_moment {σ : ℝ} (hs : 0<σ) (k : ℕ) :
    (∫ x, x^k ∂expMeasure (1/σ))=σ^k*(k.factorial:ℝ) := by
  have hm : Measurable (exponentialPDF (1/σ)) :=
    (measurable_exponentialPDFReal _).ennreal_ofReal
  have ht : ∀ᵐ x ∂(volume : Measure ℝ), exponentialPDF (1/σ) x < ∞ :=
    ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  have he : expMeasure (1/σ)=volume.withDensity (exponentialPDF (1/σ)) := rfl
  rw [he,integral_withDensity_eq_integral_toReal_smul hm ht]
  have hfun : (fun x ↦ (exponentialPDF (1/σ) x).toReal • x^k) =ᵐ[volume]
      (Ioi 0).indicator (fun x ↦ (1/σ)*(x^k*exp (-(1/σ*x)))) := by
    filter_upwards [show ∀ᵐ x : ℝ ∂volume, x≠0 from by rw [ae_iff]; simp] with x hx
    rcases lt_or_gt_of_ne hx with hn|hp
    · rw [exponentialPDF_of_neg hn,Set.indicator_of_notMem (show x∉Ioi (0:ℝ) by exact not_lt.mpr hn.le)]
      simp
    · rw [exponentialPDF_of_nonneg hp.le,ENNReal.toReal_ofReal (by positivity),
        Set.indicator_of_mem hp,smul_eq_mul]
      ring
  rw [integral_congr_ae hfun,integral_indicator measurableSet_Ioi,integral_const_mul]
  have hG := integral_rpow_mul_exp_neg_mul_Ioi
    (a:=(k:ℝ)+1) (r:=1/σ) (by positivity) (one_div_pos.mpr hs)
  rw [show (k:ℝ)+1-1=k by ring] at hG
  simp only [Real.rpow_natCast,one_div_div,Real.Gamma_nat_eq_factorial,
    show (k:ℝ)+1=((k+1:ℕ):ℝ) by push_cast; ring,Real.rpow_natCast] at hG
  rw [hG,pow_succ]
  field_simp
  all_goals simpa [Nat.cast_add] using Real.Gamma_nat_eq_factorial k

theorem exponential_raw_integrable {σ : ℝ} (hs : 0<σ) (k : ℕ) :
    Integrable (fun x : ℝ ↦ x^k) (expMeasure (1/σ)) := by
  by_contra h
  have he := exponential_raw_moment hs k
  rw [integral_undef h] at he
  exact (ne_of_gt (by positivity : 0<σ^k*(k.factorial:ℝ))) he.symm

noncomputable def seamScore (σ x : ℝ) : V :=
  !₂[x/σ^2-1/σ,(x/σ)^2/2-x/σ]

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

theorem seamScore_measurable (σ : ℝ) : Measurable (seamScore σ) := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> simp [seamScore] <;> fun_prop

theorem seamScore_inner (σ x : ℝ) (v : V) :
    ⟪seamScore σ x,v⟫_ℝ =
      v 1/(2*σ^2)*x^2+(v 0/σ^2-v 1/σ)*x-v 0/σ := by
  simp [seamScore,PiLp.inner_apply,Fin.sum_univ_two]
  ring

theorem seamInformation_quadratic {σ : ℝ} (hs : 0<σ) (v : V) :
    ⟪op (reportedInformation σ 0) v,v⟫_ℝ =
      (v 0)^2/σ^2+2*v 0*v 1/σ+2*(v 1)^2 := by
  rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
  simp [reportedInformation,Matrix.mulVec,dotProduct,Fin.sum_univ_two]
  ring

theorem exponential_quadratic_moments {σ : ℝ} (hs : 0<σ) (A B C : ℝ) :
    MemLp (fun x ↦ A*x^2+B*x+C) 2 (expMeasure (1/σ)) ∧
    (∫ x, A*x^2+B*x+C ∂expMeasure (1/σ))=A*(2*σ^2)+B*σ+C ∧
    (∫ x, (A*x^2+B*x+C)^2 ∂expMeasure (1/σ))=
      24*A^2*σ^4+12*A*B*σ^3+2*(B^2+2*A*C)*σ^2+2*B*C*σ+C^2 := by
  letI := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
  have h1 : MemLp (fun x : ℝ ↦ x) 2 (expMeasure (1/σ)) :=
    (memLp_two_iff_integrable_sq (by fun_prop)).mpr (exponential_raw_integrable hs 2)
  have h2 : MemLp (fun x : ℝ ↦ x^2) 2 (expMeasure (1/σ)) :=
    (memLp_two_iff_integrable_sq (by fun_prop)).mpr (by
      convert exponential_raw_integrable hs 4 using 1
      funext x; ring)
  have hA := h2.const_mul A
  have hB := h1.const_mul B
  refine ⟨(hA.add hB).add (memLp_const C),?_,?_⟩
  · rw [integral_add (show Integrable (fun x ↦ A*x^2+B*x) _ from (hA.add hB).integrable (by norm_num)) (integrable_const _),
      integral_add (hA.integrable (by norm_num)) (hB.integrable (by norm_num)),
      integral_const_mul,integral_const_mul,exponential_raw_moment hs 2,
      show (fun x : ℝ ↦ x)=(fun x ↦ x^1) by funext x; simp,
      exponential_raw_moment hs 1,integral_const,probReal_univ,one_smul]
    norm_num
    try ring
    all_goals simp
  · have he : (fun x : ℝ ↦ (A*x^2+B*x+C)^2) =
        fun x ↦ A^2*x^4+2*A*B*x^3+(B^2+2*A*C)*x^2+2*B*C*x+C^2 := by
      funext x; ring
    rw [he]
    have hi (k : ℕ) (c : ℝ) : Integrable (fun x : ℝ ↦ c*x^k) (expMeasure (1/σ)) :=
      (exponential_raw_integrable hs k).const_mul c
    have h4 := hi 4 (A^2)
    have h3 := hi 3 (2*A*B)
    have h2 := hi 2 (B^2+2*A*C)
    have h1 : Integrable (fun x : ℝ ↦ 2*B*C*x) (expMeasure (1/σ)) := by simpa using hi 1 (2*B*C)
    rw [integral_add (show Integrable (fun x ↦ A^2*x^4+2*A*B*x^3+(B^2+2*A*C)*x^2+2*B*C*x) _
        from ((h4.add h3).add h2).add h1) (integrable_const _),
      integral_add (show Integrable (fun x ↦ A^2*x^4+2*A*B*x^3+(B^2+2*A*C)*x^2) _
        from (h4.add h3).add h2) h1,
      integral_add (show Integrable (fun x ↦ A^2*x^4+2*A*B*x^3) _ from h4.add h3) h2,
      integral_add h4 h3]
    simp only [integral_const_mul,exponential_raw_moment hs,integral_const,probReal_univ,one_smul]
    rw [show (fun x : ℝ ↦ 2*B*C*x)=(fun x ↦ (2*B*C)*x^1) by funext x; simp,integral_const_mul,exponential_raw_moment hs 1]
    norm_num
    ring

theorem seamScore_projection_moments {σ : ℝ} (hs : 0<σ) (v : V) :
    MemLp (fun x ↦ ⟪seamScore σ x,v⟫_ℝ) 2 (expMeasure (1/σ)) ∧
    (∫ x, ⟪seamScore σ x,v⟫_ℝ ∂expMeasure (1/σ))=0 ∧
    Var[fun x ↦ ⟪seamScore σ x,v⟫_ℝ;expMeasure (1/σ)]=
      ⟪op (reportedInformation σ 0) v,v⟫_ℝ := by
  letI := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
  let A := v 1/(2*σ^2)
  let B := v 0/σ^2-v 1/σ
  let C := -v 0/σ
  have h : (fun x ↦ ⟪seamScore σ x,v⟫_ℝ)=fun x ↦ A*x^2+B*x+C := by
    funext x
    rw [seamScore_inner]
    dsimp [A,B,C]
    ring
  rw [h]
  obtain ⟨hl,hm,hv⟩ := exponential_quadratic_moments hs A B C
  have hm0 : A*(2*σ^2)+B*σ+C=0 := by
    dsimp [A,B,C]; field_simp [hs.ne']; ring
  rw [hm0] at hm
  refine ⟨hl,hm,?_⟩
  rw [variance_eq_sub hl,hm]
  simp only [Pi.pow_apply]
  rw [hv,seamInformation_quadratic hs]
  dsimp [A,B,C]
  field_simp [hs.ne']
  ring

theorem seamScore_constant {σ : ℝ} (hs : 0<σ) (v : V) (c : ℝ)
    (h : (fun x ↦ ⟪seamScore σ x,v⟫_ℝ) =ᵐ[expMeasure (1/σ)] fun _ ↦ c) :
    v=0 := by
  let A := v 1/(2*σ^2)
  let B := v 0/σ^2-v 1/σ
  let C := -v 0/σ
  let F (x : ℝ) := A*x^2+B*x+C
  have he : (fun x ↦ ⟪seamScore σ x,v⟫_ℝ)=F := by
    funext x
    rw [seamScore_inner]
    dsimp [F,A,B,C]
    ring
  rw [he] at h
  have hpdf : expMeasure (1/σ)=volume.withDensity (exponentialPDF (1/σ)) := rfl
  have hm : Measurable (exponentialPDF (1/σ)) :=
    (measurable_exponentialPDFReal _).ennreal_ofReal
  rw [Filter.EventuallyEq,hpdf,ae_withDensity_iff hm] at h
  have hae : F =ᵐ[volume.restrict (Ioo (0:ℝ) 1)] fun _ ↦ c := by
    rw [Filter.EventuallyEq,ae_restrict_iff' measurableSet_Ioo]
    filter_upwards [h] with x hx hmem
    have hp : exponentialPDF (1/σ) x ≠ 0 := by
      rw [exponentialPDF_of_nonneg hmem.1.le]
      exact ENNReal.ofReal_ne_zero_iff.mpr (by positivity)
    exact hx hp
  have hF : Continuous F := by unfold F; fun_prop
  have hh := Measure.eqOn_Ioo_of_ae_eq volume hae hF.continuousOn continuousOn_const
  have h1 := hh (show (1/4:ℝ)∈Ioo 0 1 by norm_num)
  have h2 := hh (show (1/2:ℝ)∈Ioo 0 1 by norm_num)
  have h3 := hh (show (3/4:ℝ)∈Ioo 0 1 by norm_num)
  change F (1/4)=c at h1
  change F (1/2)=c at h2
  change F (3/4)=c at h3
  dsimp [F] at h1 h2 h3
  have hA : A=0 := by linarith
  have hB : B=0 := by linarith
  have hv1 : v 1=0 := by
    dsimp [A] at hA
    exact (div_eq_zero_iff.mp hA).resolve_right (by positivity)
  have hv0 : v 0=0 := by
    dsimp [B] at hB
    rw [hv1,zero_div,sub_zero] at hB
    exact (div_eq_zero_iff.mp hB).resolve_right (by positivity)
  ext i
  fin_cases i
  · exact hv0
  · exact hv1

theorem seamInformation_posDef {σ : ℝ} (hs : 0<σ) :
    (reportedInformation σ 0).PosDef := by
  letI := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    fin_cases i <;> fin_cases j <;> simp [reportedInformation,Matrix.conjTranspose_apply]
  intro x hx
  let v : V := WithLp.toLp 2 x
  obtain ⟨hl,_,hv⟩ := seamScore_projection_moments hs v
  suffices hpos : 0<Var[fun y ↦ ⟪seamScore σ y,v⟫_ℝ;expMeasure (1/σ)] by
    rw [hv,real_inner_comm,Matrix.inner_toEuclideanCLM] at hpos
    simpa [v] using hpos
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hh := ae_eq_integral_of_variance_eq_zero hl hzero
  exact hx (congrArg WithLp.ofLp (seamScore_constant hs v _ hh))

theorem seamScoreMoments {σ : ℝ} (hs : 0<σ) :
    ScoreMoments (expMeasure (1/σ)) (seamScore σ) (reportedInformation σ 0) :=
  ⟨seamInformation_posDef hs,seamScore_measurable σ,
    fun v ↦ (seamScore_projection_moments hs v).1,
    fun v ↦ (seamScore_projection_moments hs v).2.1,
    fun v ↦ (seamScore_projection_moments hs v).2.2⟩

noncomputable def seamPolyD (z : ℝ) : ℝ := -1/2+2*z/3-3*z^2/4
noncomputable def seamPolyDD (z : ℝ) : ℝ := 2/3-3*z/2

theorem seamPoly_deriv (z : ℝ) : HasDerivAt seamPoly (seamPolyD z) z := by
  convert (((((hasDerivAt_id z).div_const 2).const_sub 1).add
    (((hasDerivAt_id z).pow 2).div_const 3)).sub
    (((hasDerivAt_id z).pow 3).div_const 4)) using 1
  · rfl
  · simp [seamPolyD]
    ring

theorem seamPolyD_deriv (z : ℝ) : HasDerivAt seamPolyD (seamPolyDD z) z := by
  convert ((((hasDerivAt_id z).const_mul 2).div_const 3).const_add (-1/2)).sub
    ((((hasDerivAt_id z).pow 2).const_mul 3).div_const 4) using 1
  · rfl
  · simp [seamPolyDD]
    ring

noncomputable def seamUpperD (x : ℝ) (q h : V) : ℝ :=
  let y := x/q 0
  let dy := -y*h 0/q 0
  let z := q 1*y
  let dz := h 1*y+q 1*dy
  (-h 0/q 0)-(h 1*y+(1+q 1)*dy)*seamPoly z-(1+q 1)*y*seamPolyD z*dz

noncomputable def seamUpperDD (x : ℝ) (q h : V) : ℝ :=
  let y := x/q 0
  let dy := -y*h 0/q 0
  let ddy := 2*y*(h 0/q 0)^2
  let z := q 1*y
  let dz := h 1*y+q 1*dy
  let ddz := 2*h 1*dy+q 1*ddy
  (h 0/q 0)^2-(2*h 1*dy+(1+q 1)*ddy)*seamPoly z-
    2*(h 1*y+(1+q 1)*dy)*seamPolyD z*dz-
    (1+q 1)*y*(seamPolyDD z*dz^2+seamPolyD z*ddz)

theorem seamUpper_line_deriv (x : ℝ) (p h : V) (t : ℝ)
    (ha : (p+t • h) 0≠0) :
    HasDerivAt (fun u ↦ seamUpper x (p+u • h)) (seamUpperD x (p+t • h) h) t := by
  let a (u : ℝ) := p 0+u*h 0
  let b (u : ℝ) := p 1+u*h 1
  let y (u : ℝ) := x/a u
  let dy (u : ℝ) := -y u*h 0/a u
  let z (u : ℝ) := b u*y u
  let dz (u : ℝ) := h 1*y u+b u*dy u
  have ha' : a t≠0 := ha
  have had : HasDerivAt a (h 0) t := by simpa [a] using ((hasDerivAt_id t).mul_const (h 0)).const_add (p 0)
  have hbd : HasDerivAt b (h 1) t := by simpa [b] using ((hasDerivAt_id t).mul_const (h 1)).const_add (p 1)
  have hyd : HasDerivAt y (dy t) t := by
    convert (had.inv ha').const_mul x using 1
    · funext u; simp [y,div_eq_mul_inv,Pi.inv_def]
    · dsimp [dy,y]; field_simp [ha']
  have hzd : HasDerivAt z (dz t) t := hbd.mul hyd
  have hP := (seamPoly_deriv (z t)).comp t hzd
  have hh := (had.log ha').neg.sub (((hbd.const_add 1).mul hyd).mul hP)
  convert hh using 1
  · rfl
  · simp only [Function.comp_apply,Pi.mul_apply]
    change -h 0/a t-(h 1*y t+(1+b t)*dy t)*seamPoly (z t)-
      (1+b t)*y t*seamPolyD (z t)*dz t =
      -(h 0/a t)-((h 1*y t+(1+b t)*dy t)*seamPoly (z t)+
        (1+b t)*y t*(seamPolyD (z t)*dz t))
    ring

theorem seamUpperD_line_deriv (x : ℝ) (p h : V) (t : ℝ)
    (ha : (p+t • h) 0≠0) :
    HasDerivAt (fun u ↦ seamUpperD x (p+u • h) h) (seamUpperDD x (p+t • h) h) t := by
  let a (u : ℝ) := p 0+u*h 0
  let b (u : ℝ) := p 1+u*h 1
  let y (u : ℝ) := x/a u
  let dy (u : ℝ) := -y u*h 0/a u
  let ddy (u : ℝ) := 2*y u*(h 0/a u)^2
  let z (u : ℝ) := b u*y u
  let dz (u : ℝ) := h 1*y u+b u*dy u
  let ddz (u : ℝ) := 2*h 1*dy u+b u*ddy u
  have ha' : a t≠0 := ha
  have had : HasDerivAt a (h 0) t := by simpa [a] using ((hasDerivAt_id t).mul_const (h 0)).const_add (p 0)
  have hbd : HasDerivAt b (h 1) t := by simpa [b] using ((hasDerivAt_id t).mul_const (h 1)).const_add (p 1)
  have hyd : HasDerivAt y (dy t) t := by
    convert (had.inv ha').const_mul x using 1
    · funext u; simp [y,div_eq_mul_inv,Pi.inv_def]
    · dsimp [dy,y]; field_simp [ha']
  have hydd : HasDerivAt dy (ddy t) t := by
    convert ((hyd.neg.mul_const (h 0)).div had ha') using 1
    change 2*y t*(h 0/a t)^2 =
        (-dy t*h 0*a t-(-y t*h 0)*h 0)/(a t)^2
    dsimp [dy]
    field_simp [ha']
    ring
  have hzd : HasDerivAt z (dz t) t := hbd.mul hyd
  have hzdd : HasDerivAt dz (ddz t) t := by
    convert (hyd.const_mul (h 1)).add (hbd.mul hydd) using 1
    unfold ddz; ring
  have hP := (seamPoly_deriv (z t)).comp t hzd
  have hPD := (seamPolyD_deriv (z t)).comp t hzd
  have h1 := (hyd.const_mul (h 1)).add ((hbd.const_add 1).mul hydd)
  have h2 := ((hbd.const_add 1).mul hyd).mul hPD
  have hh := (((had.inv ha').const_mul (-h 0)).sub (h1.mul hP)).sub (h2.mul hzdd)
  convert hh using 1
  · funext u
    unfold seamUpperD
    simp [a,b,y,dy,z,dz,div_eq_mul_inv]
  · simp only [Function.comp_apply,Pi.mul_apply,Pi.add_apply]
    change (h 0/a t)^2-(2*h 1*dy t+(1+b t)*ddy t)*seamPoly (z t)-
        2*(h 1*y t+(1+b t)*dy t)*seamPolyD (z t)*dz t-
        (1+b t)*y t*(seamPolyDD (z t)*dz t^2+seamPolyD (z t)*ddz t) =
        (-h 0)*(-h 0/(a t)^2)-
          ((h 1*dy t+(h 1*dy t+(1+b t)*ddy t))*seamPoly (z t)+
            (h 1*y t+(1+b t)*dy t)*(seamPolyD (z t)*dz t))-
          (((h 1*y t+(1+b t)*dy t)*seamPolyD (z t)+
            (1+b t)*y t*(seamPolyDD (z t)*dz t))*dz t+
            (1+b t)*y t*seamPolyD (z t)*ddz t)
    field_simp [ha']
    ring

theorem seamUpperD_truth {p : V} (hp : p 0>0 ∧ p 1=0) (x : ℝ) (h : V) :
    seamUpperD x p h=⟪seamScore (p 0) x,h⟫_ℝ := by
  rw [seamScore_inner]
  unfold seamUpperD seamPoly seamPolyD
  simp [hp.2]
  field_simp [hp.1.ne']
  ring

theorem seamUpperDD_truth {p : V} (hp : p 0>0 ∧ p 1=0) (x : ℝ) (h : V) :
    seamUpperDD x p h =
      (1/(p 0)^2-2*x/(p 0)^3)*(h 0)^2+
      2*(x/(p 0)^2-x^2/(p 0)^3)*h 0*h 1+
      ((x/p 0)^2-2*(x/p 0)^3/3)*(h 1)^2 := by
  unfold seamUpperDD seamPoly seamPolyD seamPolyDD
  simp [hp.2]
  ring

def seamDomain : Set V := {q | 0<q 0 ∧ -1<q 1}

theorem seamUpperDD_smul (x : ℝ) (q h : V) (t : ℝ) :
    seamUpperDD x q (t • h)=t^2*seamUpperDD x q h := by
  unfold seamUpperDD
  simp only [PiLp.smul_apply,smul_eq_mul]
  ring

theorem seamUpperDD_measurable (q h : V) : Measurable (fun x ↦ seamUpperDD x q h) := by
  unfold seamUpperDD seamPoly seamPolyD seamPolyDD
  fun_prop

theorem seamUpperDD_continuousOn (x : ℝ) :
    ContinuousOn (fun v : V×V ↦ seamUpperDD x v.1 v.2) (seamDomain ×ˢ (univ : Set V)) := by
  intro v hv
  apply ContinuousAt.continuousWithinAt
  have h0 : v.1 0≠0 := hv.1.1.ne'
  unfold seamUpperDD seamPoly seamPolyD seamPolyDD
  fun_prop (disch := assumption)

noncomputable def seamDDCoeffs (q h : V) : EuclideanSpace ℝ (Fin 5) :=
  let y := 1/q 0
  let dy := -y*h 0/q 0
  let ddy := 2*y*(h 0/q 0)^2
  let z := q 1*y
  let dz := h 1*y+q 1*dy
  let ddz := 2*h 1*dy+q 1*ddy
  let A := 2*h 1*dy+(1+q 1)*ddy
  let B := 2*(h 1*y+(1+q 1)*dy)*dz+(1+q 1)*y*ddz
  let C := (1+q 1)*y*dz^2
  !₂[(h 0/q 0)^2,-A,A*z/2+B/2,-A*z^2/3-2*B*z/3-2*C/3,
    A*z^3/4+3*B*z^2/4+3*C*z/2]

theorem seamDDCoeffs_eq (x : ℝ) (q h : V) :
    seamUpperDD x q h=∑ i : Fin 5, seamDDCoeffs q h i*x^i.val := by
  unfold seamUpperDD seamDDCoeffs seamPoly seamPolyD seamPolyDD
  simp [Fin.sum_univ_succ]
  ring

theorem seamDDCoeffs_continuousOn :
    ContinuousOn (fun v : V×V ↦ seamDDCoeffs v.1 v.2)
      (seamDomain ×ˢ (univ : Set V)) := by
  intro v hv
  apply ContinuousAt.continuousWithinAt
  have h0 : v.1 0≠0 := hv.1.1.ne'
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 5 ↦ ℝ)).continuousAt.comp'
  apply continuousAt_pi.mpr
  intro i
  fin_cases i <;> simp [seamDDCoeffs] <;> fun_prop (disch := assumption)

theorem seamUpperDD_integral {p : V} (hp : p 0>0 ∧ p 1=0) (h : V) :
    (∫ x,seamUpperDD x p h ∂expMeasure (1/p 0))=
      -⟪op (reportedInformation (p 0) 0) h,h⟫_ℝ := by
  letI := isProbabilityMeasure_expMeasure (one_div_pos.mpr hp.1)
  let σ := p 0
  rw [show (fun x ↦ seamUpperDD x p h)=fun x ↦
      (h 0)^2/σ^2+(2*h 0*h 1/σ^2-2*(h 0)^2/σ^3)*x+
      ((h 1)^2/σ^2-2*h 0*h 1/σ^3)*x^2-
      (2*(h 1)^2/(3*σ^3))*x^3 by
    funext x
    rw [seamUpperDD_truth hp]
    dsimp [σ]; ring]
  have hi (k : ℕ) (c : ℝ) : Integrable (fun x : ℝ ↦ c*x^k) (expMeasure (1/σ)) :=
    (exponential_raw_integrable hp.1 k).const_mul c
  have h1 : Integrable (fun x : ℝ ↦ (2*h 0*h 1/σ^2-2*(h 0)^2/σ^3)*x) (expMeasure (1/σ)) := by
    simpa using hi 1 (2*h 0*h 1/σ^2-2*(h 0)^2/σ^3)
  have h2 := hi 2 ((h 1)^2/σ^2-2*h 0*h 1/σ^3)
  have h3 := hi 3 (2*(h 1)^2/(3*σ^3))
  have h0 : Integrable (fun _ : ℝ ↦ (h 0)^2/σ^2) (expMeasure (1/σ)) := integrable_const _
  rw [integral_sub (show Integrable (fun x ↦ (h 0)^2/σ^2+
      (2*h 0*h 1/σ^2-2*(h 0)^2/σ^3)*x+((h 1)^2/σ^2-2*h 0*h 1/σ^3)*x^2) _
      from (h0.add h1).add h2) h3,
    integral_add (show Integrable (fun x ↦ (h 0)^2/σ^2+
      (2*h 0*h 1/σ^2-2*(h 0)^2/σ^3)*x) _ from h0.add h1) h2,
    integral_add h0 h1,integral_const,probReal_univ,one_smul]
  have hm1 : (∫ x : ℝ,x ∂expMeasure (1/σ))=σ := by simpa using exponential_raw_moment hp.1 1
  rw [integral_const_mul,hm1,integral_const_mul,exponential_raw_moment hp.1 2,
    integral_const_mul,exponential_raw_moment hp.1 3,seamInformation_quadratic hp.1]
  norm_num
  change _ = _
  dsimp [σ]
  field_simp [hp.1.ne']
  ring

theorem seamUpperDD_local_envelope {p : V} (hp : p 0>0 ∧ p 1=0) :
    ∃ ρ>0, Metric.closedBall p ρ ⊆ seamDomain ∧
      ∃ E : ℝ→ℝ, Integrable E (expMeasure (1/p 0)) ∧
        ∀ x q, q∈Metric.closedBall p ρ → ∀ h : V, ‖h‖≤1 →
          ‖seamUpperDD x q h‖≤E x := by
  let ρ := min (p 0/2) (1/2:ℝ)
  have hρ : 0<ρ := lt_min (half_pos hp.1) (by norm_num)
  have hsub : Metric.closedBall p ρ ⊆ seamDomain := by
    intro q hq
    have hb (i : Fin 2) : |q i-p i|≤ρ :=
      (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    refine ⟨?_,?_⟩
    · linarith [(abs_le.mp (hb 0)).1,min_le_left (p 0/2) (1/2:ℝ),hp.1]
    · linarith [(abs_le.mp (hb 1)).1,min_le_right (p 0/2) (1/2:ℝ),hp.2]
  let S := Metric.closedBall p ρ ×ˢ Metric.closedBall (0:V) 1
  have hS : IsCompact S := (isCompact_closedBall _ _).prod (isCompact_closedBall _ _)
  have hSD : S ⊆ seamDomain ×ˢ (univ : Set V) := fun _ h ↦ ⟨hsub h.1,mem_univ _⟩
  obtain ⟨B,hB⟩ := hS.exists_bound_of_continuousOn (seamDDCoeffs_continuousOn.mono hSD)
  let C := max B 0
  let E (x : ℝ) := ∑ i : Fin 5, C*|x^i.val|
  have hE : Integrable E (expMeasure (1/p 0)) :=
    integrable_finsetSum Finset.univ (fun i _ ↦ ((exponential_raw_integrable hp.1 i.val).abs).const_mul C)
  refine ⟨ρ,hρ,hsub,E,hE,fun x q hq h hh ↦ ?_⟩
  have hs : (q,h)∈S := ⟨hq,by simpa [Metric.mem_closedBall,dist_zero_right] using hh⟩
  rw [seamDDCoeffs_eq]
  apply (norm_sum_le _ _).trans
  apply Finset.sum_le_sum
  intro i _
  rw [Real.norm_eq_abs,abs_mul]
  exact mul_le_mul_of_nonneg_right ((PiLp.norm_apply_le (seamDDCoeffs q h) i).trans
    ((hB (q,h) hs).trans (le_max_left _ _))) (abs_nonneg _)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem seam_vector_curvature_lln {p : V} (hp : p 0>0 ∧ p 1=0)
    (s : IIDSample P (expMeasure (1/p 0))) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, Metric.closedBall p r ⊆ seamDomain ∧
      ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈Metric.closedBall p r, ∀ h : V,
        |empiricalMean s (fun k ↦ seamUpperDD k q h) n w +
          ⟪op (reportedInformation (p 0) 0) h,h⟫_ℝ| ≤ ε*‖h‖^2 := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hp.1)
  obtain ⟨ρ,hρ,hKD,E,hi,hbound⟩ := seamUpperDD_local_envelope hp
  let K := Metric.closedBall p ρ
  let S := K ×ˢ Metric.closedBall (0:V) 1
  have hS : IsCompact S := (isCompact_closedBall _ _).prod (isCompact_closedBall _ _)
  let : CompactSpace S := isCompact_iff_compactSpace.mp hS
  let : Nonempty S := ⟨⟨(p,0),⟨Metric.mem_closedBall_self hρ.le,Metric.mem_closedBall_self zero_le_one⟩⟩⟩
  let f (k : ℝ) (v : S) := seamUpperDD k v.1.1 v.1.2
  have hSD : S ⊆ seamDomain ×ˢ (univ : Set V) := fun _ hv ↦ ⟨hKD hv.1,mem_univ _⟩
  have hfc : ∀ k, Continuous (f k) := fun k ↦ ((seamUpperDD_continuousOn k).mono hSD).domRestrict
  have hfm : ∀ v, Measurable (fun k ↦ f k v) := fun v ↦ seamUpperDD_measurable v.1.1 v.1.2
  have hb : ∀ᵐ k ∂expMeasure (1/p 0), ∀ v : S, ‖f k v‖≤E k := by
    exact ae_of_all _ fun x v ↦ hbound x v.1.1 v.2.1 v.1.2 (by simpa [Metric.mem_closedBall,dist_zero_right] using v.2.2)
  let M (v : S) := ∫ k,f k v ∂expMeasure (1/p 0)
  have hMc : Continuous M := continuous_of_dominated (bound:=E)
    (fun v ↦ (hfm v).aestronglyMeasurable) (fun v ↦ hb.mono fun x hx ↦ hx v)
    hi (ae_of_all _ hfc)
  obtain ⟨d,hd,hclose⟩ := Metric.uniformContinuous_iff.mp (CompactSpace.uniformContinuous_of_continuous hMc) (ε/2) (by positivity)
  let r := min ρ (d/2)
  have hr : 0<r := lt_min hρ (by positivity)
  have hrsub : Metric.closedBall p r ⊆ K := Metric.closedBall_subset_closedBall (min_le_left _ _)
  let A (k : ℝ) : C(S,ℝ) := ⟨f k,hfc k⟩
  let B : C(S,ℝ) := ⟨M,hMc⟩
  let D (n : ℕ) (w : Ω) := empiricalMean s A n w-B
  let G (n : ℕ) : Set Ω := {w | 0<n ∧ ‖D n w‖<ε/2}
  have hm : Measurable A := ContinuousMap.measurable_iff_eval.mpr hfm
  have hA : Integrable A (expMeasure (1/p 0)) := hi.mono' hm.aestronglyMeasurable
    (hb.mono fun x hx ↦ (ContinuousMap.norm_le _ ((norm_nonneg _).trans (hx (Classical.choice inferInstance)))).mpr hx)
  have heval (n : ℕ) (w : Ω) (v : S) :
      D n w v=empiricalMean s (fun k ↦ f k v) n w-M v := by
    let ev : C(S,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ v
    change ev (D n w)=_
    simp only [D,empiricalMean,map_sub,map_sum,map_smul]
    rfl
  refine ⟨r,hr,hrsub.trans hKD,G,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0<n
      · have hD : AEMeasurable (D n) P :=
          ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
            (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹).sub_const B
        simpa [G,hn,← Set.ofPred_and] using nullMeasurableSet_lt hD.norm aemeasurable_const
      · simp [G,hn]
    · have hmean : (∫ k,A k ∂expMeasure (1/p 0))=B := by
        ext v
        let ev : C(S,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ v
        exact (ev.integral_comp_comm hA).symm
      filter_upwards [s.empiricalMean_tendsto_ae hm hA] with w hw
      rw [hmean] at hw
      filter_upwards [eventually_gt_atTop (0:ℕ),Metric.tendsto_nhds.mp hw (ε/2) (by positivity)] with n hn hn'
      exact ⟨hn,by simpa [D,dist_eq_norm] using hn'⟩
  · intro n w hw
    refine ⟨hw.1,?_⟩
    intro q hq h
    have hqK := hrsub hq
    have hqD := hKD hqK
    have hu (u : V) (hu : ‖u‖≤1) :
        |empiricalMean s (fun k ↦ seamUpperDD k q u) n w+
          ⟪op (reportedInformation (p 0) 0) u,u⟫_ℝ| ≤ ε := by
      let v : S := ⟨(q,u),⟨hqK,by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      let v₀ : S := ⟨(p,u),⟨Metric.mem_closedBall_self hρ.le,
        by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      have hd' : dist v v₀<d := by
        change dist (q,u) (p,u)<d
        rw [Prod.dist_eq,dist_self,max_eq_left (dist_nonneg)]
        exact (Metric.mem_closedBall.mp hq).trans_lt ((min_le_right _ _).trans_lt (by linarith))
      have hm' := hclose hd'
      have hM : M v₀ = -⟪op (reportedInformation (p 0) 0) u,u⟫_ℝ := seamUpperDD_integral hp u
      have hD := ContinuousMap.norm_coe_le_norm (D n w) v
      rw [heval] at hD
      change |empiricalMean s (fun k ↦ seamUpperDD k q u) n w-M v|≤‖D n w‖ at hD
      rw [Real.dist_eq,hM] at hm'
      rw [sub_neg_eq_add] at hm'
      have htri := abs_add_le (empiricalMean s (fun k ↦ seamUpperDD k q u) n w-M v)
        (M v+⟪op (reportedInformation (p 0) 0) u,u⟫_ℝ)
      have hh := hw.2
      rw [show empiricalMean s (fun k ↦ seamUpperDD k q u) n w-M v+
        (M v+⟪op (reportedInformation (p 0) 0) u,u⟫_ℝ)=empiricalMean s (fun k ↦ seamUpperDD k q u) n w+⟪op (reportedInformation (p 0) 0) u,u⟫_ℝ by ring] at htri
      linarith
    by_cases hh : h=0
    · subst h
      have hz (k : ℝ) : seamUpperDD k q 0=0 := by
        simpa using seamUpperDD_smul k q (0:V) 0
      simp [hz,empiricalMean]
    · let u := ‖h‖⁻¹ • h
      have hn : 0<‖h‖ := norm_pos_iff.mpr hh
      have hu' : ‖u‖≤1 := by
        unfold u
        rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hn.le),inv_mul_cancel₀ hn.ne']
      have he : h=‖h‖ • u := by unfold u; rw [smul_smul,mul_inv_cancel₀ hn.ne',one_smul]
      have hb' := hu u hu'
      have hmean : empiricalMean s (fun k ↦ seamUpperDD k q h) n w =
          ‖h‖^2*empiricalMean s (fun k ↦ seamUpperDD k q u) n w := by
        unfold empiricalMean
        rw [show (fun k ↦ seamUpperDD k q h) = fun k ↦ ‖h‖^2*seamUpperDD k q u by
          funext k; conv_lhs => rw [he]; rw [seamUpperDD_smul k q]]
        rw [← Finset.mul_sum]
        simp [smul_eq_mul]
        ring
      have hi : ⟪op (reportedInformation (p 0) 0) h,h⟫_ℝ =
          ‖h‖^2*⟪op (reportedInformation (p 0) 0) u,u⟫_ℝ := by
        conv_lhs => rw [he]
        rw [map_smul,real_inner_smul_left,real_inner_smul_right]
        ring
      rw [hmean,hi,← mul_add,abs_mul,abs_of_nonneg (sq_nonneg _)]
      nlinarith [mul_le_mul_of_nonneg_left hb' (sq_nonneg ‖h‖)]

theorem seam_vector_relative_expansion {p : V} (hp : p 0>0 ∧ p 1=0)
    (s : IIDSample P (expMeasure (1/p 0))) {r ε : ℝ} (hr : 0<r) (hε : 0≤ε)
    (hsub : Metric.closedBall p r ⊆ seamDomain)
    {n : ℕ} (hn : 0<n) (w : Ω)
    (hcurv : ∀ q∈Metric.closedBall p r, ∀ h : V,
      |empiricalMean s (fun k ↦ seamUpperDD k q h) n w+
        ⟪op (reportedInformation (p 0) 0) h,h⟫_ℝ|≤ε*‖h‖^2)
    (θ : V) (hθ : θ∈Metric.closedBall p r) :
    let a := Real.sqrt (n:ℝ) • (θ-p)
    let u := normalizedScore s (seamScore (p 0)) n w
    |(sampleLogLikelihood s (seamUpper) n w p-sampleLogLikelihood s (seamUpper) n w θ)-
      (⟪op (reportedInformation (p 0) 0) a,a⟫_ℝ/2-⟪u,a⟫_ℝ)|≤ε*‖a‖^2 := by
  dsimp only
  let h := θ-p
  let f (t : ℝ) := empiricalMean s (fun k ↦ seamUpper k (p+t • h)) n w
  let g (t : ℝ) := empiricalMean s (fun x ↦ seamUpperD x (p+t • h) h) n w
  let H (t : ℝ) := empiricalMean s (fun k ↦ seamUpperDD k (p+t • h) h) n w
  let c := -⟪op (reportedInformation (p 0) 0) h,h⟫_ℝ
  have htmem (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : p+t • h∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left,norm_smul,Real.norm_of_nonneg ht.1]
    have hθ' : ‖h‖≤r := by simpa [h,dist_eq_norm] using Metric.mem_closedBall.mp hθ
    exact (mul_le_of_le_one_left (norm_nonneg _) ht.2).trans hθ'
  have hf (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt f (g t) t := by
    unfold f g empiricalMean
    have hD (i : ℕ) (hi : i∈Finset.range n) :
        HasDerivAt (fun u : ℝ ↦ seamUpper (s.obs i w) (p+u • h))
          (seamUpperD (s.obs i w) (p+t • h) h) t := by
      have hp' := hsub (htmem t ht)
      exact seamUpper_line_deriv (s.obs i w) p h t hp'.1.ne'
    exact (HasDerivAt.fun_sum hD).const_mul (n:ℝ)⁻¹
  have hg (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt g (H t) t := by
    unfold g H empiricalMean
    have hD (i : ℕ) (hi : i∈Finset.range n) :
        HasDerivAt (fun u : ℝ ↦ seamUpperD (s.obs i w) (p+u • h) h)
          (seamUpperDD (s.obs i w) (p+t • h) h) t := by
      have hp' := hsub (htmem t ht)
      exact seamUpperD_line_deriv (s.obs i w) p h t hp'.1.ne'
    exact (HasDerivAt.fun_sum hD).const_mul (n:ℝ)⁻¹
  have hb (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : |H t-c|≤ε*‖h‖^2 := by
    simpa [H,c,sub_neg_eq_add] using hcurv (p+t • h) (htmem t ht) h
  have hrem := MovingSupport.scalar_segment_remainder (mul_nonneg hε (sq_nonneg _)) hf hg hb
  have hf1 : f 1=empiricalMean s (fun k ↦ seamUpper k θ) n w := by
    unfold f h
    rw [one_smul,add_sub_cancel]
  have hf0 : f 0=empiricalMean s (fun k ↦ seamUpper k p) n w := by simp [f]
  have hg0 : g 0=(n:ℝ)⁻¹*⟪∑ i∈Finset.range n,seamScore (p 0) (s.obs i w),h⟫_ℝ := by
    unfold g empiricalMean
    simp only [zero_smul,add_zero]
    rw [sum_inner,smul_eq_mul]
    congr 1
    apply Finset.sum_congr rfl
    intro i hi
    exact seamUpperD_truth hp _ h
  rw [hf1,hf0,hg0] at hrem
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hnR
  have hs2 := Real.sq_sqrt hnR.le
  have hscaled := mul_le_mul_of_nonneg_left hrem hnR.le
  have hscaled' : |(n:ℝ)*(empiricalMean s (fun k ↦ seamUpper k θ) n w-empiricalMean s (fun k ↦ seamUpper k p) n w-(n:ℝ)⁻¹*⟪∑ i∈Finset.range n,seamScore (p 0) (s.obs i w),h⟫_ℝ-c/2)| ≤ (n:ℝ)*(ε*‖h‖^2) := by
    rw [abs_mul,abs_of_nonneg hnR.le]
    exact hscaled
  have he : (n:ℝ)*(empiricalMean s (fun k ↦ seamUpper k θ) n w-
      empiricalMean s (fun k ↦ seamUpper k p) n w-
      (n:ℝ)⁻¹*⟪∑ i∈Finset.range n,seamScore (p 0) (s.obs i w),h⟫_ℝ-c/2) =
      -(sampleLogLikelihood s (seamUpper) n w p-sampleLogLikelihood s (seamUpper) n w θ-
        (⟪op (reportedInformation (p 0) 0) (Real.sqrt (n:ℝ) • h),Real.sqrt (n:ℝ) • h⟫_ℝ/2-
          ⟪normalizedScore s (seamScore (p 0)) n w,Real.sqrt (n:ℝ) • h⟫_ℝ)) := by
    unfold empiricalMean sampleLogLikelihood normalizedScore c
    rw [map_smul,real_inner_smul_left,real_inner_smul_right,
      real_inner_smul_left,real_inner_smul_right]
    simp only [smul_eq_mul]
    field_simp [hnR.ne',hs.ne']
    rw [hs2]
    ring
  rw [he,abs_neg] at hscaled'
  rw [norm_smul,Real.norm_of_nonneg hs.le]
  have he' : (Real.sqrt (n:ℝ)*‖h‖)^2=n*‖h‖^2 := by rw [mul_pow,hs2]
  rw [he']
  exact hscaled'.trans_eq (by ring)

theorem seamOracle_good {p : V} (hp : p 0>0 ∧ p 1=0)
    (s : IIDSample P (expMeasure (1/p 0))) {b : ℕ→Ω→V}
    (hb : BoundedInProbability P b) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P {w | ¬ let q := p+(Real.sqrt (n:ℝ))⁻¹ • b n w
      q∈seamDomain ∧ (∀ i : Fin n, |q 1*(s.obs i w/q 0)|≤1/2) ∧
      ∑ i : Fin n, |seamUpper (s.obs i w) q-log (density (s.obs i w) (q 0) (q 1))|≤ε})
      atTop (𝓝 0) := by
  let σ := p 0
  let M := 1+σ^5*(Nat.factorial 5:ℝ)
  have hM : 0<M := by have h := hp.1; dsimp [M,σ]; positivity
  let E (n : ℕ) : Set Ω := {w | empiricalMean s (fun x : ℝ ↦ x^5) n w≤M}
  have hE : Tendsto (fun n ↦ P (E n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact nullMeasurableSet_le (by
        unfold empiricalMean
        exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦ ((s.law i).aemeasurable.pow_const 5)).const_mul _))
        aemeasurable_const
    · have h := s.empiricalMean_tendsto_ae (by fun_prop : Measurable (fun x : ℝ ↦ x^5))
        (exponential_raw_integrable hp.1 5)
      rw [exponential_raw_moment hp.1 5] at h
      filter_upwards [h] with w hw
      have ht := hw.eventually (eventually_lt_nhds (show σ^5*(Nat.factorial 5:ℝ)<M by dsimp [M]; linarith))
      exact ht.mono fun n hn ↦ hn.le
  let T : Set Ω := {w | ∀ i : ℕ, 0≤s.obs i w}
  have hT : P Tᶜ=0 := by
    have ha : ∀ᵐ x ∂expMeasure (1/σ), 0≤x := by
      rw [ae_iff]
      rw [show {x : ℝ | ¬0≤x}=Iio 0 by ext x; simp]
      rw [expMeasure,gammaMeasure,withDensity_apply _ measurableSet_Iio]
      exact lintegral_exponentialPDF_of_nonpos (r:=1/σ) le_rfl
    have ht : ∀ᵐ w ∂P,w∈T := ae_all_iff.mpr fun i ↦
      ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0≤x) (by fun_prop)).mpr ha
    exact mem_ae_iff.mp ht
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  have heta : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hb (η/2) heta
  let D := 2*R/σ
  have hD : 0≤D := by have h := hp.1; dsimp [D,σ]; positivity
  have hσ : 0<σ := hp.1
  have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hnLarge : ∀ᶠ n : ℕ in atTop, Real.sqrt (n:ℝ)>max (2*R/σ) (2*R+1) ∧
      (n:ℝ)>max (16*D^4*(1+M)) (4*D^4*(2/σ)*M/ε) ∧ 0<n := by
    filter_upwards [hsqrt.eventually (eventually_gt_atTop _),
      tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop
        (max (16*D^4*(1+M)) (4*D^4*(2/σ)*M/ε))),eventually_gt_atTop (0:ℕ)] with n h1 h2 h3
    exact ⟨h1,h2,h3⟩
  filter_upwards [hRt,hE.eventually (Iio_mem_nhds heta),hnLarge] with n hn hEn hnL
  let K : Set Ω := {w | let q := p+(Real.sqrt (n:ℝ))⁻¹ • b n w
      q∈seamDomain ∧ (∀ i : Fin n, |q 1*(s.obs i w/q 0)|≤1/2) ∧
      ∑ i : Fin n, |seamUpper (s.obs i w) q-log (density (s.obs i w) (q 0) (q 1))|≤ε}
  have hsub : Kᶜ ⊆ ({w | R<‖b n w‖} ∪ (E n)ᶜ) ∪ Tᶜ := by
    intro w hw
    by_contra! hh
    simp only [mem_union,not_or,mem_compl_iff,not_not,mem_ofPred_eq] at hh
    have hR' : ‖b n w‖≤R := le_of_not_gt hh.1.1
    have ht : ∀ i : ℕ, 0≤s.obs i w := hh.2
    have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hnL.2.2)
    have hnr : 0<(n:ℝ) := Nat.cast_pos.mpr hnL.2.2
    have hs2 := Real.sq_sqrt hnr.le
    have hs4 : (Real.sqrt (n:ℝ))^4=(n:ℝ)^2 := by calc
      _ = ((Real.sqrt (n:ℝ))^2)^2 := by ring
      _ = _ := by rw [hs2]
    let q := p+(Real.sqrt (n:ℝ))⁻¹ • b n w
    have hx (i : Fin 2) : |q i-p i|≤R/Real.sqrt (n:ℝ) := by
      have h := PiLp.norm_apply_le (b n w) i
      change |b n w i|≤‖b n w‖ at h
      simp only [q,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul,add_sub_cancel_left,abs_mul,
        abs_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
      rw [abs_div,abs_of_pos hs]
      exact div_le_div_of_nonneg_right (h.trans hR') hs.le
    have hsmall0 : R/Real.sqrt (n:ℝ)≤σ/2 := by
      have h := (div_le_iff₀ hσ).mp ((le_max_left _ _).trans hnL.1.le)
      exact (div_le_iff₀ hs).mpr (by nlinarith)
    have hsmall1 : R/Real.sqrt (n:ℝ)≤1/2 := by
      have h := (le_max_right (2*R/σ) (2*R+1)).trans hnL.1.le
      exact (div_le_iff₀ hs).mpr (by linarith)
    have hq0 : σ/2≤q 0 := by linarith [(abs_le.mp (hx 0)).1]
    have hq0p : 0<q 0 := (half_pos hσ).trans_le hq0
    have hq1 : |q 1|≤R/Real.sqrt (n:ℝ) := by simpa [hp.2] using hx 1
    have hq1' : |q 1|≤1/2 := hq1.trans hsmall1
    have hqdom : q∈seamDomain := ⟨hq0p,by linarith [(abs_le.mp hq1').1]⟩
    have hsum : (∑ i : Fin n,(s.obs i w)^5)≤(n:ℝ)*M := by
      have he : empiricalMean s (fun x : ℝ ↦ x^5) n w≤M := hh.1.2
      unfold empiricalMean at he
      rw [smul_eq_mul,← Fin.sum_univ_eq_sum_range] at he
      exact (inv_mul_le_iff₀ hnr).mp he
    have hx5 (i : Fin n) : (s.obs i w)^5≤(n:ℝ)*M :=
      (Finset.single_le_sum (f := fun j : Fin n ↦ (s.obs j w)^5) (fun j _ ↦ pow_nonneg (ht j) 5) (Finset.mem_univ i)).trans hsum
    have hx4 (i : Fin n) : (s.obs i w)^4≤(n:ℝ)*(1+M) := by
      have h0 : (s.obs i w)^4≤1+(s.obs i w)^5 := by
        by_cases h : s.obs i w≤1
        · have hpow := pow_le_pow_left₀ (ht i) h 4
          linarith [pow_nonneg (ht i) 5]
        · have hh := mul_le_mul_of_nonneg_left (le_of_not_ge h) (pow_nonneg (ht i) 4)
          rw [← pow_succ] at hh
          linarith
      have hn' : 1≤(n:ℝ) := by exact_mod_cast hnL.2.2
      linarith [hx5 i]
    have hzbound (i : Fin n) : |q 1*(s.obs i w/q 0)|≤D/Real.sqrt (n:ℝ)*s.obs i w := by
      rw [abs_mul,abs_div,abs_of_nonneg (ht i),abs_of_pos hq0p]
      have hdiv : s.obs i w/q 0≤(2/σ)*s.obs i w := by
        apply (div_le_iff₀ hq0p).mpr
        have h := mul_le_mul_of_nonneg_left hq0 (show 0≤(2/σ)*s.obs i w from mul_nonneg (div_nonneg (by norm_num) hσ.le) (ht i))
        have he : (2/σ)*s.obs i w*(σ/2)=s.obs i w := by field_simp [hσ.ne']
        linarith
      have h := mul_le_mul hq1 hdiv (div_nonneg (ht i) hq0p.le)
        (div_nonneg hR hs.le)
      dsimp [D]
      convert h using 1 <;> ring
    have hclear (i : Fin n) : |q 1*(s.obs i w/q 0)|≤1/2 := by
      have hh := pow_le_pow_left₀ (abs_nonneg _) (hzbound i) 4
      rw [mul_pow,div_pow,hs4] at hh
      have hv := mul_le_mul_of_nonneg_left (hx4 i) (div_nonneg (pow_nonneg hD 4) (sq_nonneg (n:ℝ)))
      have h4 : |q 1*(s.obs i w/q 0)|^4≤D^4*(1+M)/(n:ℝ) := by
        apply hh.trans (hv.trans_eq ?_)
        field_simp
      have hsmall : D^4*(1+M)/(n:ℝ)≤(1/2:ℝ)^4 := by
        apply (div_le_iff₀ hnr).mpr
        have hh := (le_max_left (16*D^4*(1+M)) (4*D^4*(2/σ)*M/ε)).trans hnL.2.1.le
        norm_num
        linarith
      exact le_of_not_gt fun hh ↦ (not_lt_of_ge (h4.trans hsmall))
        (pow_lt_pow_left₀ hh (by norm_num) (by decide : 4≠0))
    have hgap (i : Fin n) : |seamUpper (s.obs i w) q-log (density (s.obs i w) (q 0) (q 1))|≤
        (4*D^4*(2/σ)/(n:ℝ)^2)*(s.obs i w)^5 := by
      have hh := seamUpper_gap hq0p (ht i) hqdom.2 (hclear i)
      have h1 : |1+q 1|≤2 := (abs_add_le 1 (q 1)).trans (by simp; linarith)
      have h2 : |q 1|^4≤(R/Real.sqrt (n:ℝ))^4 :=
        pow_le_pow_left₀ (abs_nonneg _) hq1 4
      have h3 : (s.obs i w/q 0)^5≤((2/σ)*s.obs i w)^5 := by
        apply pow_le_pow_left₀ (div_nonneg (ht i) hq0p.le) _ 5
        apply (div_le_iff₀ hq0p).mpr
        have h := mul_le_mul_of_nonneg_left hq0 (show 0≤(2/σ)*s.obs i w from mul_nonneg (div_nonneg (by norm_num) hσ.le) (ht i))
        have he : (2/σ)*s.obs i w*(σ/2)=s.obs i w := by field_simp [hσ.ne']
        linarith
      refine hh.trans ?_
      calc
        _ ≤ 2*(2*(R/Real.sqrt (n:ℝ))^4*((2/σ)*s.obs i w)^5) := by
          have hh0 := pow_nonneg (div_nonneg (ht i) hq0p.le) 5
          gcongr <;> positivity
        _ = _ := by
          rw [div_pow,hs4]
          dsimp [D]; ring
    have hsumGap := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hgap i)
    rw [← Finset.mul_sum] at hsumGap
    have hv := mul_le_mul_of_nonneg_left hsum
      (show 0≤4*D^4*(2/σ)/(n:ℝ)^2 by positivity)
    have hfinal : 4*D^4*(2/σ)/(n:ℝ)^2*((n:ℝ)*M)≤ε := by
      have hlarge := (le_max_right (16*D^4*(1+M)) (4*D^4*(2/σ)*M/ε)).trans hnL.2.1.le
      have h := (div_le_iff₀ hε).mp hlarge
      rw [div_mul_eq_mul_div]
      apply (div_le_iff₀ (sq_pos_of_pos hnr)).mpr
      nlinarith [mul_le_mul_of_nonneg_left h hnr.le]
    exact hw ⟨hqdom,hclear,hsumGap.trans (hv.trans hfinal)⟩
  change P Kᶜ<η
  calc
    _ ≤ P (({w | R<‖b n w‖} ∪ (E n)ᶜ) ∪ Tᶜ) := measure_mono hsub
    _ ≤ P {w | R<‖b n w‖}+P (E n)ᶜ := (measure_union_le _ _).trans (by rw [hT,add_zero]; exact measure_union_le _ _)
    _ < η := by simpa [ENNReal.add_halves] using ENNReal.add_lt_add hn hEn

private theorem seam_good_inter {G H : ℕ→Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n∩H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

def seamFitDomain : Set V := Lomax.toPair ⁻¹' fitDomain

noncomputable def seamLikelihood {n : ℕ} (x : Fin n→ℝ) (q : V) :=
  fitLikelihood x (Lomax.toPair q)

def SeamFits {σ : ℝ} (s : IIDSample P (expMeasure (1/σ))) (m : EstimatorSequence Ω V) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ (m.estimate n w∈seamFitDomain ∧
    IsMaxOn (seamLikelihood (fun i : Fin n ↦ s.obs i w)) seamFitDomain (m.estimate n w))})
    atTop (𝓝 0)

theorem seam_density_pos_of_clear {x : ℝ} {q : V}
    (hq : q∈seamDomain) (hx : 0≤x) (h : |q 1*(x/q 0)|≤1/2) :
    0<density x (q 0) (q 1) := by
  have hf : 0<1+q 1*x/q 0 := by rw [mul_div_assoc]; linarith [(abs_le.mp h).1]
  rw [density_interior hq.1 hx hq.2.le hf]
  exact div_pos (exp_pos _) hq.1

theorem seam_density_pos_clear {x : ℝ} {q : V}
    (hq : q∈seamDomain) (h : 0<density x (q 0) (q 1)) :
    0<1+q 1*x/q 0 := by
  by_contra! hf
  have hξ : q 1≠0 := by intro hh; rw [hh,zero_mul,zero_div,add_zero] at hf; norm_num at hf
  have hcontact : ¬ (q 1 = -1 ∧ x=q 0) := fun hh ↦ hq.2.ne' hh.1
  unfold density at h
  split_ifs at h <;> simp_all <;> linarith

/-- Full local comparison at the exponential seam; no moving-support
restriction is imposed on fitted competitors. The oracle gap is o_P(1)
by the fourth-order ratio remainder. -/
theorem seam_vector_mle_limit {p : V} (hp : p 0>0 ∧ p 1=0)
    (s : IIDSample P (expMeasure (1/p 0))) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate p) (hm : SeamFits s m) :
    Efficient P m.estimate p (reportedInformation (p 0) 0) := by
  let I := reportedInformation (p 0) 0
  have M := seamScoreMoments hp.1
  let u := normalizedScore s (seamScore (p 0))
  let a := rootNError m.estimate p
  let b (n : ℕ) (w : Ω) := op I⁻¹ (u n w)
  have hCLT : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) :=
    M.inverse_information_clt s
  have hsym (x y : V) : ⟪op I x,y⟫_ℝ=⟪op I y,x⟫_ℝ :=
    (information_inner_comm M.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : V) (hx : x≠0) : 0<⟪op I x,x⟫_ℝ := by
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simpa using M.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp x≠0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))
  obtain ⟨k,hk,hbound⟩ := exists_quadratic_lower_bound (op I) hpos
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp M.posDef.isUnit
  have hmid (n : ℕ) (w : Ω) : op I (b n w)=u n w := by
    unfold b
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I hunit,map_one]
    rfl
  let θb (n : ℕ) (w : Ω) := p+(Real.sqrt (n:ℝ))⁻¹ • b n w
  let C (n : ℕ) (w : Ω) (z : V) :=
    sampleLogLikelihood s seamUpper n w p-sampleLogLikelihood s seamUpper n w z
  let q (n : ℕ) (w : Ω) (v : V) := ⟪op I v,v⟫_ℝ/2-⟪u n w,v⟫_ℝ
  refine ⟨M.posDef,(MovingSupport.limit_of_local_comparison_slack
    (a:=a) (b:=b) (fun n ↦ (((m.measurable_estimate n).sub_const p).const_smul
      (Real.sqrt (n:ℝ))).aemeasurable) hCLT hk
    (qa:=fun n w ↦ q n w (a n w)) (qb:=fun n w ↦ q n w (b n w))
    (Aa:=fun n w ↦ C n w (m.estimate n w)) (Ab:=fun n w ↦ C n w (θb n w)) ?_).2⟩
  intro ε hε
  obtain ⟨r,hr,hrsub,G,hG,hcurv⟩ := seam_vector_curvature_lln hp s hε
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) p<r}
  let J (n : ℕ) : Set Ω := {w | ‖b n w‖<Real.sqrt (n:ℝ)*r}
  let K (n : ℕ) : Set Ω := {w | m.estimate n w∈seamFitDomain ∧
    IsMaxOn (seamLikelihood (fun i : Fin n ↦ s.obs i w)) seamFitDomain (m.estimate n w)}
  let T : Set Ω := {w | ∀ i : ℕ, 0≤s.obs i w}
  let L (n : ℕ) : Set Ω := {w | θb n w∈seamDomain ∧
    (∀ i : Fin n, |θb n w 1*(s.obs i w/θb n w 0)|≤1/2) ∧
    ∑ i : Fin n, |seamUpper (s.obs i w) (θb n w)-
      log (density (s.obs i w) (θb n w 0) (θb n w 1))|≤ε}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hc) r hr
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    simpa only [J,compl_ofPred,not_lt] using MovingSupport.tight_shrinking_window
      (boundedInProbability_of_limit hCLT) (r:=fun _ ↦ r)
      ((Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).atTop_mul_const hr)
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := hm
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    have ha : ∀ᵐ x ∂expMeasure (1/p 0), 0≤x := by
      rw [ae_iff,show {x : ℝ | ¬0≤x}=Iio 0 by ext x; simp]
      rw [expMeasure,gammaMeasure,withDensity_apply _ measurableSet_Iio]
      exact lintegral_exponentialPDF_of_nonpos (r:=1/p 0) le_rfl
    have ht : ∀ᵐ w ∂P,w∈T := ae_all_iff.mpr fun i ↦
      ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0≤x) (by fun_prop)).mpr ha
    rw [show P Tᶜ=0 from mem_ae_iff.mp ht]
    exact tendsto_const_nhds
  have hL : Tendsto (fun n ↦ P (L n)ᶜ) atTop (𝓝 0) :=
    seamOracle_good hp s (boundedInProbability_of_limit hCLT) hε
  refine ⟨fun n ↦ ((((G n∩H n)∩J n)∩K n)∩T)∩L n,
    seam_good_inter (seam_good_inter (seam_good_inter
      (seam_good_inter (seam_good_inter hG hH) hJ) hK) hT) hL,?_⟩
  intro n w hw
  obtain ⟨⟨⟨⟨⟨hwG,hwH⟩,hwJ⟩,hwK⟩,hwT⟩,hwL⟩ := hw
  obtain ⟨hn,hcurv'⟩ := hcurv n w hwG
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hθb : θb n w∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,dist_eq_norm,show θb n w-p=(Real.sqrt (n:ℝ))⁻¹ • b n w by
      unfold θb; abel,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    exact (div_le_iff₀ hs).mpr (by rw [mul_comm]; exact hwJ.le)
  have hθa : m.estimate n w∈Metric.closedBall p r := Metric.mem_closedBall.mpr hwH.le
  have hbscale : Real.sqrt (n:ℝ) • (θb n w-p)=b n w := by
    unfold θb
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]
  have haexp := seam_vector_relative_expansion hp s hr hε.le hrsub hn w hcurv' _ hθa
  have hbexp := seam_vector_relative_expansion hp s hr hε.le hrsub hn w hcurv' _ hθb
  dsimp only at haexp hbexp
  rw [hbscale] at hbexp
  refine ⟨quadratic_growth (op I) hsym hbound (hmid n w) (a n w),?_,?_,?_⟩
  · exact haexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · exact hbexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · let qa := m.estimate n w
    let qb := θb n w
    have hqa := hrsub hθa
    have hqb := hrsub hθb
    have hqfit : qb∈seamFitDomain := ⟨hqb.1,hqb.2.le⟩
    have hbp (i : Fin n) : 0<density (s.obs i w) (qb 0) (qb 1) :=
      seam_density_pos_of_clear hqb (hwT i) (hwL.2.1 i)
    have hprod := hwK.2 hqfit
    change (∏ i : Fin n, density (s.obs i w) (qb 0) (qb 1)) ≤
      ∏ i : Fin n, density (s.obs i w) (qa 0) (qa 1) at hprod
    have hprodpos := (Finset.prod_pos (fun i _ ↦ hbp i)).trans_le hprod
    have hap (i : Fin n) : 0<density (s.obs i w) (qa 0) (qa 1) := by
      have hnz : density (s.obs i w) (qa 0) (qa 1)≠0 :=
        fun he ↦ hprodpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) he)
      exact lt_of_le_of_ne (density_nonneg _ _ _) (Ne.symm hnz)
    have hlog := log_le_log (Finset.prod_pos (fun i _ ↦ hbp i)) hprod
    rw [log_prod (fun i _ ↦ (hbp i).ne'),log_prod (fun i _ ↦ (hap i).ne')] at hlog
    have hA (i : Fin n) : log (density (s.obs i w) (qa 0) (qa 1))≤seamUpper (s.obs i w) qa :=
      seamUpper_majorizes hqa.1 (hwT i) hqa.2 (seam_density_pos_clear hqa (hap i))
    have hB (i : Fin n) : seamUpper (s.obs i w) qb-log (density (s.obs i w) (qb 0) (qb 1))≤
      |seamUpper (s.obs i w) qb-log (density (s.obs i w) (qb 0) (qb 1))| := le_abs_self _
    have hh := hlog.trans (Finset.sum_le_sum (fun i _ ↦ hA i))
    have hgap := (Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hB i)).trans hwL.2.2
    rw [Finset.sum_sub_distrib] at hgap
    change sampleLogLikelihood s seamUpper n w p-sampleLogLikelihood s seamUpper n w qa ≤
      sampleLogLikelihood s seamUpper n w p-sampleLogLikelihood s seamUpper n w qb+ε
    unfold sampleLogLikelihood
    rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
    linarith

theorem seam_joint_mle_limit {σ : ℝ} (hs : 0<σ)
    (s : IIDSample P (fittedLaw (σ,0))) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductFitsInProbability s fitDomain m) :
    Consistent P m.estimate (σ,0) ∧
      Efficient P (fun n w ↦ Lomax.report (m.estimate n w)) (Lomax.report (σ,0))
        (reportedInformation σ 0) := by
  have hp : (σ,0)∈fitDomain := ⟨hs,by norm_num⟩
  have hc := fitted_consistent hp s m hm
  let p := Lomax.report (σ,0)
  have hpt : p 0>0 ∧ p 1=0 := ⟨hs,rfl⟩
  have he : expMeasure (1/σ)=fittedLaw (σ,0) := zeroShapeLaw_density hs
  let t : IIDSample P (expMeasure (1/σ)) := ⟨s.obs,s.independent,fun i ↦ he.symm ▸ s.law i⟩
  let z : EstimatorSequence Ω V :=
    ⟨fun n w ↦ Lomax.report (m.estimate n w),fun n ↦ Lomax.continuous_report.measurable.comp (m.measurable_estimate n)⟩
  have hcz : Consistent P z.estimate p := by
    rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
    intro ε hε
    obtain ⟨δ,hδ,hf⟩ := Metric.continuousAt_iff.mp
      (Lomax.continuous_report.continuousAt (x:=(σ,0))) ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hc δ hδ)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
      change δ≤dist (m.estimate n w) (σ,0)
      by_contra! h
      exact (not_lt_of_ge hw) (hf h))
  have hz : SeamFits t z := by
    unfold SeamFits ProductFitsInProbability at *
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw
    by_contra h
    have hgood : m.estimate n w∈fitDomain ∧
        IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i w)) fitDomain (m.estimate n w) :=
      not_not.mp h
    apply hw
    refine ⟨?_,?_⟩
    · change Lomax.toPair (Lomax.report (m.estimate n w))∈fitDomain
      rw [Lomax.toPair_report]
      exact hgood.1
    · intro q hq
      have hq' : Lomax.toPair q∈fitDomain := hq
      have hh := hgood.2 hq'
      change fitLikelihood (fun i : Fin n ↦ s.obs i w) (Lomax.toPair q) ≤
        fitLikelihood (fun i : Fin n ↦ s.obs i w) (Lomax.toPair (Lomax.report (m.estimate n w)))
      rwa [Lomax.toPair_report]
  exact ⟨hc,seam_vector_mle_limit hpt t z hcz hz⟩

end Asymptotics.Endpoint.GPDJoint
